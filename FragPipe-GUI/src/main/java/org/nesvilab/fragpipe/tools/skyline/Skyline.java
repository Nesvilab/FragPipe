/*
 * This file is part of FragPipe.
 *
 * FragPipe is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * FragPipe is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with FragPipe. If not, see <https://www.gnu.org/licenses/>.
 */

package org.nesvilab.fragpipe.tools.skyline;

import static org.nesvilab.fragpipe.tabs.TabMsfragger.ENZYMES;
import static org.nesvilab.fragpipe.tabs.TabWorkflow.workflowExt;
import static org.nesvilab.utils.OsUtils.isWindows;

import java.io.BufferedReader;
import java.io.BufferedWriter;
import java.io.IOException;
import java.io.InputStream;
import java.io.InputStreamReader;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import org.apache.commons.lang3.exception.ExceptionUtils;
import org.apache.maven.artifact.versioning.DefaultArtifactVersion;
import org.jooq.lambda.Seq;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.api.PropsFile;
import org.nesvilab.fragpipe.cmd.PbiBuilder;
import org.nesvilab.fragpipe.cmd.ProcessBuilderInfo;
import org.nesvilab.fragpipe.exceptions.UnexpectedException;
import org.nesvilab.fragpipe.exceptions.ValidationException;
import org.nesvilab.fragpipe.process.ProcessResult;
import org.nesvilab.fragpipe.tools.fragger.MsfraggerEnzyme;
import org.nesvilab.utils.PathUtils;
import org.nesvilab.utils.ProcessUtils;
import org.nesvilab.utils.StringUtils;

public class Skyline {

  private static final String DOWNLOAD_URL = "https://skyline.ms/project/home/software/Skyline/begin.view";
  /** The bundled Skyline runners, by their paths in the installation. */
  public static final String SKYLINE_RUNNER = "tools/third-party/skyline/SkylineRunner.exe";
  public static final String SKYLINE_DAILY_RUNNER = "tools/third-party/skyline/SkylineDailyRunner.exe";
  private static final long OUTPUT_DRAIN_TIMEOUT_MS = 10_000;
  private static final Pattern versionWithSpacesPattern = Pattern.compile(" ([\\d.]+) ?");
  private static final Pattern versionNoSpacesPattern = Pattern.compile("([\\d.]+)");

  private static DefaultArtifactVersion skylineVersion = null;
  private static String skylineRunnerPath = null;
  private static DefaultArtifactVersion skylineDailyVersion = null;
  private static String skylineDailyRunnerPath = null;

  // convert our names to Skyline names
  // names from Skyline cmd documentation (version 24.0-daily, 7/19/2024)
  private final static Map<String, String> enzymesMap = new HashMap<>();
  static {
    enzymesMap.put("trypsin", "Trypsin");
    enzymesMap.put("stricttrypsin", "Trypsin/P");
    enzymesMap.put("argc", "ArgC");
    enzymesMap.put("aspn", "AspN");
    enzymesMap.put("chymotrypsin", "Chymotrypsin");
    enzymesMap.put("cnbr", "CNBr");
    enzymesMap.put("elastase", "Elastase");
    enzymesMap.put("formicacid", "Formic Acid");
    enzymesMap.put("gluc", "GluC");
    enzymesMap.put("gluc_bicarb", "GluC bicarb");
    enzymesMap.put("lysc", "LysC");
    enzymesMap.put("lysc-p", "LysC/P");
    enzymesMap.put("lysn", "LysN");
    enzymesMap.put("lysn_promisc", "LysN promisc");
    enzymesMap.put("trypsin/cnbr", "Trypsin-CNBr");
    enzymesMap.put("trypsin_gluc", "Trypsin-GluC");
    enzymesMap.put("trypsin_k", "LysC");
    enzymesMap.put("trypsin_r", "ArgC");
  }

  public static void main(String[] args) {
    Locale.setDefault(Locale.US);
    try {
      runSkyline(
          args[0],
          Paths.get(args[1]),
          args[2],
          Integer.parseInt(args[3]),
          args[4],
          Double.parseDouble(args[5]),
          args[6],
          Double.parseDouble(args[7]),
          Double.parseDouble(args[8]),
          Integer.parseInt(args[9]),
          Boolean.parseBoolean(args[10]));
    } catch (NoSearchResultsException e) {
      System.err.println(e.getMessage());
      System.exit(1);
    } catch (Exception e) {
      e.printStackTrace();
      System.exit(1);
    }
  }

  /**
   * The search results Skyline builds its document from are missing or hold no PSM. An expected stop, so the step
   * prints its message alone, without a stack trace.
   */
  static class NoSearchResultsException extends Exception {

    NoSearchResultsException(String message) {
      super(message);
    }
  }

  /**
   * The psm.tsv files under the output folder, in path order: those Philosopher's report writes in this run, or an
   * earlier run left. Skyline builds its document from them alone. None when the folder does not exist.
   */
  static Set<Path> psmTsvFiles(Path wd) throws IOException {
    if (!Files.isDirectory(wd)) {
      return new TreeSet<>();
    }
    try (Stream<Path> paths = Files.walk(wd)) {
      return paths.filter(Skyline::isPsmTsv).collect(Collectors.toCollection(TreeSet::new));
    }
  }

  /** Whether a psm.tsv sits under the output folder, as {@link #psmTsvFiles} finds them, stopping at the first. */
  public static boolean hasPsmTsv(Path wd) throws IOException {
    if (!Files.isDirectory(wd)) {
      return false;
    }
    try (Stream<Path> paths = Files.walk(wd)) {
      return paths.anyMatch(Skyline::isPsmTsv);
    }
  }

  private static boolean isPsmTsv(Path p) {
    return p.getFileName().toString().equals("psm.tsv");
  }

  /** Why the Skyline step stops when the output folder holds no psm.tsv. */
  static String noPsmTsvMessage(Path wd) {
    return "Skyline found no psm.tsv under " + wd.toAbsolutePath() + ". It builds its document from the search "
        + "results only, not from FragDIA's or DIA-NN's.";
  }

  /**
   * Why the Skyline step stops when its psm.tsv files hold no PSM it takes.
   *
   * @param files how many psm.tsv files it read
   * @param deNovoRows the rows FragNovo's merge appended, which it left out
   */
  static String noPsmsMessage(Path wd, int files, int deNovoRows) {
    return "The psm.tsv files under " + wd.toAbsolutePath() + " hold no PSMs (" + files + (files == 1 ? " file" : " files")
        + (deNovoRows > 0 ? "; " + deNovoRows + " de novo " + (deNovoRows == 1 ? "row" : "rows") + " left out" : "")
        + ").";
  }

  private static void runSkyline(String skylinePath, Path wd, String skylineVersion, int modsMode,
      String precursorMassAnalyzer, double precursorTolerance,
      String productMassAnalyzer, double fragmentTolerance,
      double rtTolerance, int libraryProductIons, boolean runSkylineQuant) throws Exception {
    if (skylinePath == null || skylinePath.isEmpty()) {
      throw new RuntimeException("Cannot find the Skyline executable file.");
    } else {
      Path workflowPath = wd.resolve("fragpipe" + workflowExt);
      PropsFile pf = new PropsFile(workflowPath, "for Skyline");
      pf.load();

      Map<String, String> manifestFiles = readManifest(wd.resolve("fragpipe-files.fp-manifest"));

      String dataType = "DDA";
      for (String fileDataType : manifestFiles.values()) {
        if (fileDataType.contains("DIA")) {
          dataType = "DIA";
        }
      }

      // the files Skyline imports: the DIA files of a DIA run, every file of a DDA run
      Set<String> lcmsFiles = new TreeSet<>();
      for (Map.Entry<String, String> e : manifestFiles.entrySet()) {
        if (!dataType.contentEquals("DIA") || e.getValue().contains("DIA")) {
          lcmsFiles.add(e.getKey());
        }
      }

      Set<Path> psmTsvFiles = psmTsvFiles(wd);
      // with no psm.tsv, psm.ssl would hold only its header, and BlibBuild would stop with "No spectra were found"
      if (psmTsvFiles.isEmpty()) {
        throw new NoSearchResultsException(noPsmTsvMessage(wd));
      }

      Path skylineFilesDir = wd.resolve("skyline_files");
      Files.createDirectories(skylineFilesDir);

      DefaultArtifactVersion v = new DefaultArtifactVersion(skylineVersion);
      boolean matchUnimod = v.compareTo(new DefaultArtifactVersion("23.1.1.418")) >= 0;

      Path peptideListPath = skylineFilesDir.resolve("peptide_list.txt").toAbsolutePath();
      WritePeptideList pepWriter = new WritePeptideList();
      Map<Float, Set<String>> addedMods = pepWriter.writePeptideList(psmTsvFiles, peptideListPath);

      Path sslPath = skylineFilesDir.resolve("psm.ssl").toAbsolutePath();
      boolean isPercolator = Boolean.parseBoolean(pf.getProperty("percolator.run-percolator"));
      boolean isDiaUmpire = Boolean.parseBoolean(pf.getProperty("diaumpire.run-diaumpire"));
      WriteSSL sslWriter = new WriteSSL();
      // psm.tsv refers to the DDA files of a DIA run too, so WriteSSL takes every file with its data type
      sslWriter.writeSSL(psmTsvFiles, sslPath, isPercolator, manifestFiles, isDiaUmpire);
      if (sslWriter.psms == 0) {
        throw new NoSearchResultsException(noPsmsMessage(wd, psmTsvFiles.size(), sslWriter.deNovoRows));
      }

        String mbgGlycans = null;
        if (pf.getProperty("mbg.run-mbg").equalsIgnoreCase("true")) {
            if (Files.exists(wd.resolve("mbg_added_glycans.txt"))) {
                mbgGlycans = Files.readString(wd.resolve("mbg_added_glycans.txt"));
            }
        }

      Path skylineTemplateXmlPath = wd.resolve("skyline_template.xml");
      // Resolve the precursor full-scan settings up front so the same values can be written into both
      // the Skyline settings template (below) and the command-line arguments. QIT supports only a
      // single MS1 isotope peak; every other analyzer uses 3.
      String precursorAnalyzerArg = toAnalyzerArg(precursorMassAnalyzer);
      int precursorIsotopeCount = "QIT".equalsIgnoreCase(precursorMassAnalyzer) ? 1 : 3;
      WriteSkylineTemplate writeSkylineTemplate = new WriteSkylineTemplate(skylineTemplateXmlPath, pf, modsMode, matchUnimod, addedMods, sslWriter.hasCv, mbgGlycans, precursorAnalyzerArg, precursorIsotopeCount, precursorTolerance);

      Path pp = wd.resolve("filelist_skyline.txt");

      BufferedWriter writer = Files.newBufferedWriter(pp);

      if (writeSkylineTemplate.needTemplate) {
        writer.write("--overwrite ");
        writer.write("--in=" + skylineTemplateXmlPath.toAbsolutePath() + " ");
        writer.write("--out=" + skylineFilesDir.resolve("fragpipe.sky").toAbsolutePath() + "\n");
        writer.write("--in=" + skylineFilesDir.resolve("fragpipe.sky").toAbsolutePath() + " ");
        writer.write("--save" + " ");
      } else {
        writer.write("--overwrite ");
        writer.write("--new=" + skylineFilesDir.resolve("fragpipe.sky").toAbsolutePath() + " ");
      }

      if (!writeSkylineTemplate.unimodMods.isEmpty()) {
        for (UnimodData unimodData : writeSkylineTemplate.unimodMods) {
          writer.write("--pep-add-mod=\"" + unimodData.name + "\" ");
        }
      }

      writer.write("--full-scan-acquisition-method=" + dataType + " ");

      // always import pep list (it replaces fasta import, not search result import)
      writer.write("--import-pep-list=" + peptideListPath.toAbsolutePath() + " ");
      writer.write("--import-search-file=" + sslPath.toAbsolutePath() + " ");
      writer.write("--import-search-include-ambiguous ");

      if (v.compareTo(new DefaultArtifactVersion("23.1.1.335")) >= 0) {
        writer.write("--pep-max-missed-cleavages=" + pf.getProperty("msfragger.allowed_missed_cleavage_1") + " ");
        writer.write("--pep-min-length=" + pf.getProperty("msfragger.digest_min_length") + " ");
        writer.write("--pep-max-length=" + pf.getProperty("msfragger.digest_max_length") + " ");
        writer.write("--pep-exclude-nterminal-aas=0 ");
        int maxVarmods = Integer.parseInt(pf.getProperty("msfragger.max_variable_mods_per_peptide"));
        if (maxVarmods != 3){
          writer.write(String.format("--pep-max-variable-mods=%s ", maxVarmods));
        }
        writer.write(getEnzyme(pf));
      }
      writer.write("--tran-precursor-ion-charges=\"2,3,4,5,6\" ");
      writer.write("--tran-product-ion-charges=\"1,2\" ");
      writer.write("--tran-product-ion-types=\"y,b,p\" ");
      writer.write("--tran-product-start-ion=\"ion 3\" ");
      writer.write("--tran-product-end-ion=\"last ion\" ");
      writer.write("--tran-product-clear-special-ions ");
      // Skyline's --library-match-tolerance accepts either ppm or mz units; pick the one
      // that matches the product analyzer so the user's resolution value is honored.
      String libraryMatchUnit = "QIT".equalsIgnoreCase(productMassAnalyzer) ? "mz" : "ppm";
      writer.write("--library-match-tolerance=" + fragmentTolerance + libraryMatchUnit + " ");
      writer.write("--library-product-ions=" + libraryProductIons + " ");
      writer.write("--library-min-product-ions=1 ");
      writer.write("--library-pick-product-ions=filter ");
      writer.write("--full-scan-precursor-analyzer=" + precursorAnalyzerArg + " ");
      writer.write("--full-scan-precursor-isotopes=Count ");
      writer.write("--full-scan-precursor-threshold=" + precursorIsotopeCount + " ");
      writer.write("--full-scan-product-analyzer=" + toAnalyzerArg(productMassAnalyzer) + " ");
      // --full-scan-precursor-res / --full-scan-product-res carries the resolution value for every analyzer
      // (ppm for centroided, m/z for QIT, resolving power for orbitrap/FT). The *-res-mz variants are only
      // meaningful for orbitrap/FT-ICR (m/z at which resolving power is measured) and Skyline rejects them
      // without the matching *-res argument.
      writer.write("--full-scan-precursor-res=" + precursorTolerance + " ");
      writer.write("--full-scan-product-res=" + fragmentTolerance + " ");
      writer.write("--full-scan-rt-filter=ms2_ids ");
      writer.write("--full-scan-rt-filter-tolerance=" + rtTolerance + " ");
      writer.write("--instrument-min-mz=50 ");
      writer.write("--instrument-max-mz=2000 ");

      if (dataType.contentEquals("DIA")) {
        writer.write("--full-scan-isolation-scheme=\"Results only\" ");
      }

      writer.write("--import-search-exclude-library-sources ");

      if (runSkylineQuant && dataType.contentEquals("DIA")) {
        writer.write("--decoys-add=reverse ");
      }

      for (String s : lcmsFiles) {
        writer.write("--import-file=" + s + " ");
      }

      if (runSkylineQuant) {
        writer.write("\n");
        writer.write("--in=" + skylineFilesDir.resolve("fragpipe.sky").toAbsolutePath() + " ");
        if (dataType.contentEquals("DIA")) {
          writer.write("--reintegrate-model-name=\"mProphet\" ");
          writer.write("--reintegrate-create-model ");
          writer.write("--reintegrate-overwrite-peaks ");
        }
        writer.write("--save");
      }

      writer.close();

      List<String> cmd = new ArrayList<>();
      cmd.add(skylinePath);
      cmd.add("--timestamp");
      cmd.add("--dir=" + wd.toAbsolutePath());
      cmd.add("--batch-commands=" + pp.toAbsolutePath());

      Process skylineProcess = null;
      try {
        System.out.println("Running command: " + String.join(" ", cmd));

        System.out.println("Content of " + pp.toAbsolutePath() + ":");
        System.out.println(new String(Files.readAllBytes(pp)));

        ProcessBuilder pb = new ProcessBuilder(cmd);
        // one stream, read as it comes: stderr read only at the end could fill its pipe and stall Skyline
        pb.redirectErrorStream(true);
        ProcessBuilderInfo pbi = new PbiBuilder().setPb(pb).setName(pb.toString()).setFnStdOut(null).setFnStdErr(null).setParallelGroup(null).create();
        ProcessResult pr = new ProcessResult(pbi);
        skylineProcess = pr.start();

        final Thread outputReader = redirectOutputToConsole(skylineProcess.getInputStream());

        int exitValue = skylineProcess.waitFor();
        // the last lines Skyline wrote (on a failure, usually the error) are printed before this JVM exits
        outputReader.join(OUTPUT_DRAIN_TIMEOUT_MS);
        if (exitValue != 0) {
          System.err.println("Process " + pb + " returned non zero value: " + exitValue);
          System.exit(exitValue);
        } else {
          Files.deleteIfExists(wd.resolve("mod.skyd"));
          System.out.println("DONE! The Skyline files locate in " + skylineFilesDir.toAbsolutePath());
        }
      } catch (Exception ex) {
        System.err.println(ExceptionUtils.getStackTrace(ex));
        if (skylineProcess != null && skylineProcess.isAlive()) {
          skylineProcess.destroyForcibly();
        }
        System.exit(1);
      } finally {
        if (skylineProcess != null && skylineProcess.isAlive()) {
          skylineProcess.destroyForcibly(); // todo: If clicking "stop", the Skyline process won't be killed.
        }
      }
    }
  }

  /**
   * The input files a manifest lists, each with its data type (DDA, DIA, GPF-DIA, DIA-Quant, DIA-Lib or DDA+). A file
   * listed more than once keeps the first of its data types with DIA in it, or its last one if none has, so the run is
   * DIA when any line is.
   */
  static Map<String, String> readManifest(Path manifest) throws IOException {
    Map<String, String> files = new TreeMap<>();
    try (BufferedReader reader = Files.newBufferedReader(manifest)) {
      String line;
      while ((line = reader.readLine()) != null) {
        line = line.trim();
        if (line.isEmpty()) {
          continue;
        }
        String[] parts = line.split("\t");
        files.merge(parts[0], parts[3], (kept, other) -> kept.contains("DIA") ? kept : other);
      }
    }
    return files;
  }

  /**
   * Map the UI display name ("Centroided" / "QIT") to the value Skyline's command line accepts
   * (FullScanMassAnalyzerType enum names: centroided, qit).
   */
  private static String toAnalyzerArg(String displayName) {
    if ("QIT".equalsIgnoreCase(displayName)) {
      return "qit";
    }
    return "centroided";
  }

  private static Thread redirectOutputToConsole(InputStream inputStream) {
    final Thread t = new Thread(() -> {
      try (BufferedReader reader = new BufferedReader(new InputStreamReader(inputStream))) {
        String line;
        while ((line = reader.readLine()) != null) {
          System.out.println(line);
        }
      } catch (IOException e) {
        System.err.println(ExceptionUtils.getStackTrace(e));
      }
    });
    t.start();
    return t;
  }

  public static String getSkylineRunnerPath() {
    if (skylineRunnerPath != null) {
      return skylineRunnerPath;
    }
    try {
      sub(SKYLINE_RUNNER);
    } catch (Exception e) {
      e.printStackTrace();
    }
    return skylineRunnerPath;
  }

  public static String getSkylineDailyRunnerPath() {
    if (skylineDailyRunnerPath != null) {
      return skylineDailyRunnerPath;
    }
    try {
      sub(SKYLINE_DAILY_RUNNER);
    } catch (Exception e) {
      e.printStackTrace();
    }
    return skylineDailyRunnerPath;
  }

  public static DefaultArtifactVersion getSkylineVersion() {
    if (skylineVersion != null) {
      return skylineVersion;
    }
    try {
      sub(SKYLINE_RUNNER);
    } catch (Exception e) {
      e.printStackTrace();
    }
    return skylineVersion;
  }

  public static DefaultArtifactVersion getSkylineDailyVersion() {
    if (skylineDailyVersion != null) {
      return skylineDailyVersion;
    }
    try {
      sub(SKYLINE_DAILY_RUNNER);
    } catch (Exception e) {
      e.printStackTrace();
    }
    return skylineDailyVersion;
  }

  /**
   * Generate an enzyme parameter for Skyline. If either MSFragger enzyme is an allowed Skyline enzyme,
   * use it. If both are allowed, default to the first one (since Skyline only supports 1 on command line).
   *
   * Note: Matches enzymes using the search cuts/nocuts/sense rather than name to ensure match to the actual
   * search settings.
   */
  private static String getEnzyme(PropsFile pf) {
    String cuts1 = pf.getProperty("msfragger.search_enzyme_cut_1");
    String cuts2 = pf.getProperty("msfragger.search_enzyme_cut_2");
    String nocuts1 = pf.getProperty("msfragger.search_enzyme_nocut_1");
    String nocuts2 = pf.getProperty("msfragger.search_enzyme_nocut_2");
    String sense1 = pf.getProperty("msfragger.search_enzyme_sense_1");
    String sense2 = pf.getProperty("msfragger.search_enzyme_sense_2");

    List<MsfraggerEnzyme> enzymes = ENZYMES.stream()
            .map(e -> new MsfraggerEnzyme(e.name, StringUtils.sortedChars(e.cut),
                    StringUtils.sortedChars(e.nocuts), e.sense))
            .collect(Collectors.toList());
    List<MsfraggerEnzyme> matching1 = enzymes.stream()
            .filter(e -> e.cut.equals(cuts1) && e.nocuts.equals(nocuts1) && e.sense.equals(sense1))
            .collect(Collectors.toList());
    List<MsfraggerEnzyme> matching2 = enzymes.stream()
            .filter(e -> e.cut.equals(cuts2) && e.nocuts.equals(nocuts2) && e.sense.equals(sense2))
            .collect(Collectors.toList());

    // return the first enzyme with a matching name, since Skyline only supports a single enzyme via cmd
    for (MsfraggerEnzyme enzyme : matching1) {
      if (enzymesMap.containsKey(enzyme.name)) {
        return String.format("--pep-digest-enzyme=%s ", enzymesMap.get(enzyme.name));
      }
    }
    for (MsfraggerEnzyme enzyme : matching2) {
      if (enzymesMap.containsKey(enzyme.name)) {
        return String.format("--pep-digest-enzyme=%s ", enzymesMap.get(enzyme.name));
      }
    }
    // no known mapping, do not specify parameter to avoid crashing Skyline
    System.out.println("Warning: no enzyme from MSFragger search matched a Skyline-supported enzyme. Skyline will default to trypsin.");
    return "";
  }

  private static void sub(String s) throws Exception {
    List<Path> classpathJars = FragpipeLocations.checkMissing(Seq.of(s));
    if (classpathJars != null && !classpathJars.isEmpty()) {
      Version version = validate(classpathJars.get(0).toAbsolutePath().normalize().toString());
      if (version != null) {
        if (s.contentEquals(SKYLINE_RUNNER)) {
          skylineVersion = new DefaultArtifactVersion(version.strippedVersion);
          skylineRunnerPath = classpathJars.get(0).toAbsolutePath().normalize().toString();
        } else if (s.contentEquals(SKYLINE_DAILY_RUNNER)) {
          skylineDailyVersion = new DefaultArtifactVersion(version.strippedVersion);
          skylineDailyRunnerPath = classpathJars.get(0).toAbsolutePath().normalize().toString();
        } else {
          throw new RuntimeException("Unknown Skyline runner: " + s);
        }
      }
    }
  }

  /** The version of the Skyline runner at {@code s}, a path the user typed (relative ones are in tools/). */
  public static String sub2(String s) throws Exception {
    Path runner = FragpipeLocations.checkMissing(FragpipeLocations.get().getDirTools().resolve(s));
    if (runner != null) {
      Version version = validate(runner.toAbsolutePath().normalize().toString());
      if (version != null) {
        return version.strippedVersion;
      }
    }
    return null;
  }

  public static Version validate(String path) throws ValidationException, UnexpectedException {
    if (!isWindows()) {
      return null;
    }

    String binPath = PathUtils.testBinaryPath(path);
    if (binPath == null) {
      throw new ValidationException("Does not appear to be an executable file: \"" + path + "\"");
    }

    StringBuilder sbVer = new StringBuilder();

    ProcessBuilder pb = new ProcessBuilder(binPath, "--version");
    pb.redirectErrorStream(true);
    ProcessUtils.consumeLines(pb, line -> {
      String trimmed = line.trim();
      if (trimmed.toLowerCase().startsWith("skyline")) {
        sbVer.setLength(0);
        sbVer.append(trimmed);
        return false;
      }
      return true;
    });

    if (sbVer.length() == 0 || sbVer.toString().startsWith("Error")) {
      return null;
    }

    return new Version(sbVer.toString(), false, DOWNLOAD_URL);
  }

  public static class Version {

    public final String versionStr;
    public final String strippedVersion;
    public final boolean isNewVersionFound;
    public final String downloadUrl;

    public Version(String versionStr, boolean isNewVersionFound, String downloadUrl) {
      this.versionStr = versionStr;
      this.isNewVersionFound = isNewVersionFound;
      this.downloadUrl = downloadUrl;
      this.strippedVersion = getStrippedVersion(versionStr);
    }

    private String getStrippedVersion(String version) {
      Matcher match;
      if (version.contains(" ")) {
        match = versionWithSpacesPattern.matcher(version);
      } else {
        match = versionNoSpacesPattern.matcher(version);
      }
      if (match.find()) {
        return match.group(1);
      } else {
        return version;
      }
    }
  }
}
