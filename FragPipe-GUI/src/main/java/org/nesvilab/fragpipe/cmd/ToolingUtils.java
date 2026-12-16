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

package org.nesvilab.fragpipe.cmd;

import org.apache.commons.io.FilenameUtils;
import org.jooq.lambda.Seq;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.Version;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.fragpipe.tabs.TabWorkflow;
import org.nesvilab.fragpipe.tools.diann.PlexDiaHelper;
import org.nesvilab.fragpipe.tools.diann.Propagation;
import org.nesvilab.utils.*;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import javax.swing.*;
import java.awt.*;
import java.io.*;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.*;
import java.util.List;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;

import static org.apache.commons.lang3.StringUtils.getCommonPrefix;
import static org.nesvilab.utils.PathUtils.testBinaryPath;

public class ToolingUtils {
  private static final Logger log = LoggerFactory.getLogger(ToolingUtils.class);
  private ToolingUtils() {}

  // The jars tools share. They ship once, in lib/ beside the FragPipe jar, and are found there by version
  // pattern with FragpipeLocations.checkMissing (in the IDE and in tests, on the class path).
  public static final String BATMASS_IO_JAR = "lib/batmass-io-*.jar";
  public static final String JFREECHART_JAR = "lib/jfreechart-*.jar";
  public static final String COMMONS_MATH3_JAR = "lib/commons-math3-*.jar";
  public static final String HIPPARCHUS_CORE_JAR = "lib/hipparchus-core-*.jar";
  public static final String HIPPARCHUS_STAT_JAR = "lib/hipparchus-stat-*.jar";
  /**
   * The jars IonQuant needs to read philosopher filter's peptide_target_decoy.parquet with parquet-hadoop's
   * {@code ParquetReader} and {@code GroupReadSupport} from the local file system, as ParquetToTsv reads: Parquet, the
   * parts of Hadoop the reader loads, and the Snappy and zstd codecs. They come with the GUI's parquet-hadoop and
   * hadoop-common. Woodstox, stax2 and SLF4J, which the reader loads too, are not listed, because IonQuant's jar holds
   * its own copies, which a jar ahead of it on the class path would replace.
   */
  public static final String[] PARQUET_READER_JARS = {
      "lib/parquet-hadoop-*.jar",
      "lib/parquet-column-*.jar",
      "lib/parquet-common-*.jar",
      "lib/parquet-encoding-*.jar",
      "lib/parquet-format-structures-*.jar",
      "lib/parquet-jackson-*.jar",
      "lib/hadoop-common-*.jar",
      "lib/hadoop-auth-*.jar",
      "lib/hadoop-mapreduce-client-core-*.jar",
      "lib/hadoop-shaded-guava-*.jar",
      "lib/commons-lang3-*.jar",
      "lib/commons-collections4-*.jar",
      "lib/commons-configuration2-*.jar",
      "lib/jts-core-*.jar",
      "lib/snappy-java-*.jar",
      "lib/zstd-jni-*.jar",
  };
  /** FragPipe's copy of unimod.obo, by its path in the installation (see {@link FragpipeLocations#tryLocate}). */
  public static final String UNIMOD_OBO = "resources/unimod/unimod.obo";

  /** @param unimodName the path of unimod.obo in the installation, {@link #UNIMOD_OBO} */
  public static Path getUnimodOboPath(String unimodName) throws Exception {
    final List<Path> tt = FragpipeLocations.checkMissing(Seq.of(unimodName));
    if (tt == null || tt.size() != 1) {
      throw new FileNotFoundException("Could not find unimod.obo file in " + FragpipeLocations.get().getDirResources().resolve("unimod"));
    }
    return tt.get(0);
  }

  /**
   * @return Full absolute normalized path to the output combined protein file.
   */
  public static Path getCombinedProtFilePath(String combinedProtFn, Path workingDir) {
    combinedProtFn = combinedProtFn.trim();
    final String ext = ".prot.xml";
    if (!combinedProtFn.toLowerCase().endsWith(ext)) {
      combinedProtFn = combinedProtFn + ext;
    }
    return workingDir.resolve(combinedProtFn).normalize().toAbsolutePath();
  }

  private enum Op {COPY, MOVE, DELETE, RENAME}

  /**
   * @param jarFragpipe Use {@link JarUtils#getCurrentJarUri()} to get that from the current Jar.
   */
  public static List<ProcessBuilder> pbsCopyFiles(Path jarFragpipe, Path dest, List<Path> files) {
    return pbsCopyMoveDeleteRenameFiles(jarFragpipe, Op.COPY, dest, false, files);
  }

  /**
   * Copies {@code origin} to {@code destination}, a file of any name, replacing one there and making the folder it
   * goes into; when {@code origin} does not exist, it copies nothing and succeeds.
   *
   * @param jarFragpipe Use {@link JarUtils#getCurrentJarUri()} to get that from the current Jar.
   */
  public static ProcessBuilder pbCopyFileIfExists(Path jarFragpipe, Path origin, Path destination) {
    final List<String> cmd = new ArrayList<>(Fragpipe.getJavaCmd());
    cmd.add("-cp");
    cmd.add(jarFragpipe.toAbsolutePath().toString());
    cmd.add(FileCopy.class.getCanonicalName());
    cmd.add(FileCopy.NO_ERR);
    cmd.add(FileCopy.MAKE_DIRS);
    cmd.add(origin.toAbsolutePath().normalize().toString());
    cmd.add(destination.toAbsolutePath().normalize().toString());
    return new ProcessBuilder(cmd);
  }

  /**
   * @param jarFragpipe Use {@link JarUtils#getCurrentJarUri()} to get that from the current Jar.
   */
  public static List<ProcessBuilder> pbsMoveFiles(Path jarFragpipe, Path dest,
      boolean ignoreMissingFiles, List<Path> files) {
    return pbsCopyMoveDeleteRenameFiles(jarFragpipe, Op.MOVE, dest, ignoreMissingFiles, files);
  }

  /**
   * The classpath of a step that runs a class of FragPipe's with its libraries (Parquet, Hadoop):
   * every jar in FragPipe's {@code lib} folder, or, in a run from an IDE, where {@code jarFragpipe}
   * is a folder of classes, in {@code build/install}'s.
   */
  public static String fragpipeLibsClasspath(Path jarFragpipe) {
    Path libsDir = FragpipeLocations.get().getDirFragpipeRoot().resolve("lib").toAbsolutePath().normalize();
    if (Files.isDirectory(jarFragpipe)) {
      libsDir = jarFragpipe.toAbsolutePath().getParent().getParent().getParent().getParent()
          .resolve("build/install/fragpipe-" + Version.version() + "/lib").toAbsolutePath().normalize();
    }
    return libsDir + File.separator + "*";
  }

  /**
   * @param jarFragpipe Use {@link JarUtils#getCurrentJarUri()} to get that from the current Jar.
   */
  public static List<ProcessBuilder> pbsDeleteFiles(Path jarFragpipe, List<Path> files) {
    return pbsCopyMoveDeleteRenameFiles(jarFragpipe, Op.DELETE, null, false, files);
  }

  /**
   * @param jarFragpipe Use {@link JarUtils#getCurrentJarUri()} to get that from the current Jar.
   */
  public static List<ProcessBuilder> pbsDeleteFiles(Path jarFragpipe, boolean ignoreMissingFiles, List<Path> files) {
    return pbsCopyMoveDeleteRenameFiles(jarFragpipe, Op.DELETE, null, ignoreMissingFiles, files);
  }

  /**
   * DIA-NN's propagation step, run once its precursor report exists:
   * {@link org.nesvilab.fragpipe.tools.diann.Propagation} reads the run's {@code psm.tsv} and
   * carries what only FragPipe's own search knows — {@code All Mapped Proteins},
   * {@code All Mapped Genes}, and a localized peptide / best localization / best scan triple per
   * modification — into whichever of {@code report.tsv}, {@code report.pr_matrix.tsv} and
   * {@code report.pg_matrix.tsv} exist under {@code dia-quant-output}, plus a
   * {@code Protein.Names} / {@code First.Protein.Description} fill-in for reports that carry
   * those columns. Files that are absent are skipped, so an engine writing fewer of the three
   * needs no special case here.
   * <p>
   * DIA-NN only: FragDIA annotates its own reports from the FASTA and psm.tsv it is given. It
   * reads {@code wd/dia-quant-output}, where DIA-NN puts a single group's output.
   *
   * @param jarFragpipe used only to detect a run from an IDE, where the libs sit under
   *     {@code build/install} instead of the release {@code lib} folder
   * @param lightString plexDIA channel definitions, or null/empty when not a plex run — the
   *     worker takes {@code -} for an absent channel
   * @return the process builder, or null when batmass-io is missing, which
   *     {@code checkMissing} has already reported
   */
  public static ProcessBuilder pbPropagate(Path wd, Path jarFragpipe,
      String lightString, String mediumString, String heavyString) {
    Path root = FragpipeLocations.get().getDirFragpipeRoot();
    String libsDir = root.resolve("lib").toAbsolutePath().normalize() + "/*";
    if (Files.isDirectory(jarFragpipe)) {
      libsDir = jarFragpipe.toAbsolutePath().getParent().getParent().getParent().getParent().resolve("build/install/fragpipe-" + Version.version() + "/lib").toAbsolutePath().normalize() + "/*";
    }

    List<Path> classpathJars = FragpipeLocations.checkMissing(Seq.of(BATMASS_IO_JAR));
    if (classpathJars == null) {
      return null;
    }

    Set<String> toJoin = classpathJars.stream().map(p -> p.toAbsolutePath().normalize().toString()).collect(Collectors.toSet());
    toJoin.add(libsDir);
    final String classpath = OsUtils.asSingleArgument(String.join(System.getProperties().getProperty("path.separator"), toJoin));

    List<String> cmd = new ArrayList<>();
    cmd.addAll(Fragpipe.getJavaCmd());
    cmd.add("-cp");
    cmd.add(classpath);
    cmd.add(Propagation.class.getCanonicalName());
    cmd.add(wd.toAbsolutePath().normalize().toString());
    cmd.add((lightString == null || lightString.isEmpty()) ? "-" : lightString);
    cmd.add((mediumString == null || mediumString.isEmpty()) ? "-" : mediumString);
    cmd.add((heavyString == null || heavyString.isEmpty()) ? "-" : heavyString);
    ProcessBuilder pb = new ProcessBuilder(cmd);
    pb.directory(wd.resolve(CmdFragDia.OUTPUT_DIR).toFile());
    return pb;
  }

  /**
   * DIA-NN's plexDIA library step, {@link PlexDiaHelper}: makes the TSV spectral library
   * {@code library} light-only into the TSV file {@code out}, which DIA-NN reads. Its precursors that
   * carry the light label are kept, the medium and heavy ones are converted to light unless the
   * library has that light precursor already, and those with no label or a mix of labels are
   * dropped. Those with two modifications on one site are left out, with a warning. FragDIA needs no
   * such step: it searches a library labelled as several channels as it is.
   * Relative paths are taken from {@code workDir}, where the step runs.
   *
   * @param jarFragpipe used only to detect a run from an IDE, where the libs sit under
   *     {@code build/install} instead of the release {@code lib} folder
   * @param lightString plexDIA channel definitions, such as {@code K0;R0}; a null or empty one is
   *     left out
   * @return the process builder, or null when batmass-io is missing, which
   *     {@code checkMissing} has already reported
   */
  public static ProcessBuilder pbPlexDiaHelper(Path jarFragpipe, Path workDir, int nThreads,
      String lightString, String mediumString, String heavyString, String library, String out) {
    final List<Path> classpathJars = FragpipeLocations.checkMissing(Seq.of(BATMASS_IO_JAR));
    if (classpathJars == null) {
      return null;
    }

    Path root = FragpipeLocations.get().getDirFragpipeRoot();
    String libsDir = root.resolve("lib").toAbsolutePath().normalize() + "/*";
    if (Files.isDirectory(jarFragpipe)) {
      libsDir = jarFragpipe.toAbsolutePath().getParent().getParent().getParent().getParent().resolve("build/install/fragpipe-" + Version.version() + "/lib").toAbsolutePath().normalize() + "/*";
    }

    Set<String> toJoin = classpathJars.stream().map(p -> p.toAbsolutePath().normalize().toString()).collect(Collectors.toSet());
    toJoin.add(libsDir);
    final String classpath = OsUtils.asSingleArgument(String.join(System.getProperties().getProperty("path.separator"), toJoin));

    List<String> cmd = new ArrayList<>();
    cmd.addAll(Fragpipe.getJavaCmd());
    cmd.add("-cp");
    cmd.add(classpath);
    cmd.add(PlexDiaHelper.class.getCanonicalName());
    cmd.add("--threads");
    cmd.add(String.valueOf(nThreads));
    if (lightString != null && !lightString.isEmpty()) {
      cmd.add("--light");
      cmd.add(lightString);
    }
    if (mediumString != null && !mediumString.isEmpty()) {
      cmd.add("--medium");
      cmd.add(mediumString);
    }
    if (heavyString != null && !heavyString.isEmpty()) {
      cmd.add("--heavy");
      cmd.add(heavyString);
    }
    cmd.add("--library");
    cmd.add(library);
    cmd.add("--out");
    cmd.add(out);
    ProcessBuilder pb = new ProcessBuilder(cmd);
    pb.directory(workDir.toFile());
    return pb;
  }

  private static List<ProcessBuilder> pbsCopyMoveDeleteRenameFiles(Path jarFragpipe, Op operation, Path dest, boolean ignoreMissingFiles, List<Path> files) {
    if (jarFragpipe == null) {
      throw new IllegalArgumentException("jar can't be null");
    }

    List<ProcessBuilder> pbs = new LinkedList<>();
    for (Path file : files) {
      if (Objects.equals(file.toAbsolutePath().getParent(), (dest))) {
        continue;
      }
      List<String> cmd = new ArrayList<>();
      cmd.addAll(Fragpipe.getJavaCmd());
      cmd.add("-cp");
      final String commons_io_jar_path = org.apache.commons.io.FileUtils.class.getProtectionDomain().getCodeSource().getLocation().getPath();
      cmd.add(jarFragpipe.toAbsolutePath() +
              (operation == Op.MOVE ?
                      File.pathSeparator + commons_io_jar_path :
                      ""));
      switch (operation) {
        case COPY:
          cmd.add(FileCopy.class.getCanonicalName());
          break;
        case MOVE:
        case RENAME:
          cmd.add(FileMove.class.getCanonicalName());
          break;
        case DELETE:
          cmd.add(FileDelete.class.getCanonicalName());
          break;
        default:
          throw new IllegalStateException("Unknown enum value: " + operation.toString());
      }
      if (ignoreMissingFiles) {
        cmd.add(FileMove.NO_ERR);
      }
      cmd.add(file.toAbsolutePath().normalize().toString());
      if (dest != null) {
        if (operation != Op.RENAME) {
          cmd.add(dest.resolve(file.getFileName()).toString());
        } else {
          cmd.add(dest.toString());
        }
      }
      ProcessBuilder pb = new ProcessBuilder(cmd);
      pbs.add(pb);
    }
    return pbs;
  }

  public static String getBinJava(Component errroDialogParent, String programsDir) {
    String binJava = "java";
    synchronized (ToolingUtils.class) {
      binJava = testBinaryPath(binJava, programsDir);
      if (binJava != null) {
        return binJava;
      }
    }
    if (Fragpipe.headless) {
      log.error("Java could not be found.");
    } else {
      JOptionPane.showMessageDialog(errroDialogParent, "Java could not be found.\n"
          + "please make sure you have it installed \n"
          + "and that java.exe can be found on PATH", "Error", JOptionPane.ERROR_MESSAGE);
    }

    return null;
  }

  public static List<Image> loadIcon() {
    // FragPipe's window icon, icons/fragpipe-<size>.png. The Freepik credit that stood here was for icons/bolt-*.png,
    // the icon this loaded before; fragpipeParts in build.gradle now credit it in FRAGPIPE-GUI-THIRD-PARTY.md.
    List<Image> images = new ArrayList<>();
    int[] sizes = {16, 24, 32, 64, 128, 256};
    final String path = "icons/";
    final String baseName = "fragpipe-";
    final String ext = ".png";
    for (int size : sizes) {
      String location = path + baseName + size + ext;
      Image icon = Toolkit.getDefaultToolkit().getImage(Fragpipe.class.getResource(location));
      images.add(icon);
    }
    return images;
  }

  /**
   * IonQuant's rule for the condition and replicate of an experiment folder, {@code groupPattern} in
   * IonQuant's {@code ionquant.modules.CombineExperiments}, which names the conditions and BioReplicates
   * of its MSstats output and the groups of its reprint output. Greedy, so the condition is everything
   * before the last {@code _<digits>}.
   */
  private static final Pattern CONDITION_REPLICATE_PATTERN = Pattern.compile("^(.+)_([0-9]+)$");

  /** The condition and replicate columns of a row of the LFQ experiment_annotation.tsv. */
  record ConditionReplicate(String condition, String replicate) {}

  /**
   * The condition and replicate of the runs in the experiment folder {@code group}
   * ({@link InputLcmsFile#getGroup2()}), by the rule of IonQuant's {@code CombineExperiments.groupPattern}
   * ({@link #CONDITION_REPLICATE_PATTERN}), so experiment_annotation.tsv agrees with IonQuant's MSstats
   * output. A name that ends in {@code _<digits>} is split there: "WT_day1_2" is condition WT_day1 and
   * replicate 2, and "WT_01" is WT and 01 (the digits are kept as written). Any other name is the
   * condition, with replicate 1. IonQuant numbers those by their position among all experiments instead,
   * but FragPipe-Analyst reads the replicate column, so here each is replicate 1.
   */
  static ConditionReplicate conditionReplicate(String group) {
    final Matcher matcher = CONDITION_REPLICATE_PATTERN.matcher(group);
    if (matcher.matches()) {
      return new ConditionReplicate(matcher.group(1).trim(), matcher.group(2));
    }
    return new ConditionReplicate(group, "1");
  }

  static void generateLFQExperimentAnnotation(Path wd, int type) throws Exception {
    TabWorkflow tabWorkflow = Bus.getStickyEvent(TabWorkflow.class);
    generateLFQExperimentAnnotation(wd, type, tabWorkflow.getLcmsFileGroups2().values());
  }

  /**
   * Writes experiment_annotation.tsv for {@code ttt}, the Workflow tab's groups by folder name
   * ({@link TabWorkflow#getLcmsFileGroups2()}).
   */
  static void generateLFQExperimentAnnotation(Path wd, int type, Collection<LcmsFileGroup> ttt) throws Exception {
    BufferedWriter bufferedWriter = new BufferedWriter(new FileWriter(wd.resolve("experiment_annotation.tsv").toFile()));
    bufferedWriter.write("file\tsample\tsample_name\tcondition\treplicate\n");

    boolean hasDia = false;
    Set<String> fileNameSet = new HashSet<>();
    for (LcmsFileGroup lcmsFileGroup : ttt) {
      for (InputLcmsFile inputLcmsFile : lcmsFileGroup.lcmsFiles) {
        String baseName = FilenameUtils.getBaseName(inputLcmsFile.getPath().getFileName().toString());
        fileNameSet.add(baseName);
        if (inputLcmsFile.getDataType().contentEquals("DIA") || inputLcmsFile.getDataType().contentEquals("DIA-Quant")) {
          hasDia = true;
        }
      }
    }
    String commonPrefix = getCommonPrefix(fileNameSet.toArray(new String[0]));
    int a = commonPrefix.length();

    if (ttt.size() == 1 && ttt.iterator().next().name.isEmpty()) { // There is no group info from the manifest. Parse from the file name.
      for (LcmsFileGroup lcmsFileGroup : ttt) {
        for (InputLcmsFile inputLcmsFile : lcmsFileGroup.lcmsFiles) {
          if (filterRun(hasDia, inputLcmsFile)) {
            continue;
          }
          String baseName = FilenameUtils.getBaseName(inputLcmsFile.getPath().getFileName().toString());
          String sampleName = baseName.substring(a);
          String[] tt = sampleName.split("_");
          if (tt.length == 3) {
            try {
              int replicate = Integer.parseInt(tt[2]);
              bufferedWriter.write(inputLcmsFile.getPath().toAbsolutePath() + "\t" + inputLcmsFile.getPath().toAbsolutePath() + "\t" + sampleName + "\t" + tt[0] + "_" + tt[1] + "\t" + replicate + "\n");
            } catch (Exception ex) {
              bufferedWriter.write(inputLcmsFile.getPath().toAbsolutePath() + "\t" + inputLcmsFile.getPath().toAbsolutePath() + "\t" + sampleName + "\t" + tt[1] + "_" + tt[2] + "\t1\n");
            }
          } else if (tt.length == 2) {
            try {
              int replicate = Integer.parseInt(tt[1]);
              bufferedWriter.write(inputLcmsFile.getPath().toAbsolutePath() + "\t" + inputLcmsFile.getPath().toAbsolutePath() + "\t" + sampleName + "\t" + tt[0] + "\t" + replicate + "\n");
            } catch (Exception ex) {
              bufferedWriter.write(inputLcmsFile.getPath().toAbsolutePath() + "\t" + inputLcmsFile.getPath().toAbsolutePath() + "\t" + sampleName + "\t" + tt[1] + "\t1\n");
            }
          } else {
            bufferedWriter.write(inputLcmsFile.getPath().toAbsolutePath() + "\t" + inputLcmsFile.getPath().toAbsolutePath() + "\t" + sampleName + "\t" + sampleName + "\t1\n");
          }
        }
      }
    } else { // There is group info from the manifest.
      for (LcmsFileGroup lcmsFileGroup : ttt) {
        for (InputLcmsFile inputLcmsFile : lcmsFileGroup.lcmsFiles) {
          if (filterRun(hasDia, inputLcmsFile)) {
            continue;
          }
          ConditionReplicate conditionReplicate = conditionReplicate(inputLcmsFile.getGroup2());
          if (type == 0) {
            bufferedWriter.write(inputLcmsFile.getPath().toAbsolutePath() + "\t" + inputLcmsFile.getGroup2() + "\t" + inputLcmsFile.getGroup2() + "\t" + conditionReplicate.condition() + "\t" + conditionReplicate.replicate() + "\n");
          } else if (type == 1) {
            bufferedWriter.write(inputLcmsFile.getPath().toAbsolutePath() + "\t" + inputLcmsFile.getPath().toAbsolutePath() + "\t" + inputLcmsFile.getGroup2() + "\t" + conditionReplicate.condition() + "\t" + conditionReplicate.replicate() + "\n");
          }
        }
      }
    }
    bufferedWriter.close();
  }

  private static boolean filterRun(boolean hasDia, InputLcmsFile inputLcmsFile) {
    if (inputLcmsFile.getDataType().contentEquals("GPF-DIA") || inputLcmsFile.getDataType().contentEquals("DIA-Lib")) {
      return true;
    }
    if (hasDia && !(inputLcmsFile.getDataType().contentEquals("DIA") || inputLcmsFile.getDataType().contentEquals("DIA-Quant"))) {
      return true;
    }
    return false;
  }

  /**
   * The condition and replicate of the sample {@code sample} of an isobaric annotation file, by its name, as the
   * experiment_annotation.tsv of TMT, iTRAQ and MS1 labeling runs and the Condition of MSstatsTMT_annotation.csv give
   * them. Split at "_": with three parts, the second is the condition and the third the replicate ("plex1_WT_2" is
   * WT, 2); with two, the first and the second ("WT_2" is WT, 2). A last part that is no number is the condition, with
   * replicate 1 ("WT_ctrl" is ctrl). Any other name is the condition, with replicate 1.
   */
  static ConditionReplicate isobaricConditionReplicate(String sample) {
    final String[] parts = sample.trim().split("_");
    if (parts.length == 3 || parts.length == 2) {
      final String last = parts[parts.length - 1].trim();
      try {
        return new ConditionReplicate(parts[parts.length - 2].trim(), String.valueOf(Integer.parseInt(last)));
      } catch (NumberFormatException ex) {
        return new ConditionReplicate(last, "1");
      }
    }
    return new ConditionReplicate(sample.trim(), "1");
  }

  public static void writeIsobaricQuantExperimentAnnotation(Path wd, Map<LcmsFileGroup, Path> annotations) throws Exception {
    String line;
    BufferedWriter bufferedWriter = new BufferedWriter(new FileWriter(wd.resolve("experiment_annotation.tsv").toFile()));
    bufferedWriter.write("plex\tchannel\tsample\tsample_name\tcondition\treplicate\n");
    for (Map.Entry<LcmsFileGroup, Path> e : annotations.entrySet()) {
      BufferedReader bufferedReader = new BufferedReader(new FileReader(e.getValue().toFile()));
      while ((line = bufferedReader.readLine()) != null) {
        line = line.trim();
        if (!line.isEmpty()) {
          String[] parts = line.split("\\s");
          if (parts.length < 2 || parts[1].trim().equalsIgnoreCase("na")) {
            continue;
          }
          final String sample = parts[1].trim();
          final ConditionReplicate cr = isobaricConditionReplicate(sample);
          bufferedWriter.write(e.getKey().name + "\t" + parts[0].trim() + "\t" + sample + "\t" + sample + "\t" + cr.condition() + "\t" + cr.replicate() + "\n");
        }
      }
      bufferedReader.close();
    }
    bufferedWriter.close();
  }

}
