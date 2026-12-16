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

import static org.nesvilab.utils.PathUtils.testFilePath;

import org.nesvilab.fragpipe.Features;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.fragpipe.tabs.TabRun;
import org.nesvilab.fragpipe.tabs.ToolsFolder;
import org.nesvilab.fragpipe.tools.dbsplit.DbSplit2;
import org.nesvilab.fragpipe.tools.diatracer.DiaTracerOutput;
import org.nesvilab.fragpipe.tools.enums.FraggerOutputType;
import org.nesvilab.fragpipe.tools.enums.MassTolUnits;
import org.nesvilab.fragpipe.tools.enums.PrecursorMassTolUnits;
import org.nesvilab.fragpipe.tools.fragger.Mod;
import org.nesvilab.fragpipe.tools.fragger.MsfraggerParams;
import org.nesvilab.utils.OsUtils;
import org.nesvilab.utils.StringUtils;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.UsageTrigger;
import java.awt.Component;
import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Optional;
import java.util.TreeMap;
import java.util.function.Predicate;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import javax.swing.JOptionPane;
import javax.swing.filechooser.FileFilter;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class CmdMsfragger extends CmdBase {

  private static final Logger log = LoggerFactory.getLogger(CmdMsfragger.class);
  private static final Pattern pattern = Pattern.compile("[A-Znc\\[\\]\\^\\*]+");
  public static final Pattern extendedAminoAcidPattern = Pattern.compile("\\((\\w+)\\)");
  public static final String NAME = "MSFragger";

  /**
   * Whether a variable modification's sites are valid: residues and termini, or, in a build with extended amino acids
   * ({@link Features#EXTENDED_AMINO_ACIDS}), one {@code (name)}.
   */
  static boolean validVariableModSites(String sites, boolean extendedAminoAcids) {
    return pattern.matcher(sites).matches() || (extendedAminoAcids && extendedAminoAcidPattern.matcher(sites).matches());
  }

  private static volatile FileFilter ff = null;
  private static volatile Predicate<File> supportedFilePredicate = null;
  private static final Path PATH_NONE = Paths.get("");
  private static volatile Path pathThermo = PATH_NONE;
  private static volatile Path pathBruker = PATH_NONE;
  private static final List<String> timsdataPattern = Arrays.asList("^timsdata.*\\.dll", "^libtimsdata.*\\.so");
  private final FraggerOutputType fraggerOutputType;
  private final int outputReportTopNDda;
  private final int outputReportTopNDia1;
  private final int outputReportTopNDdaPlus;
  private MsfraggerParams paramsDda;
  private MsfraggerParams paramsDdaPlus;
  private MsfraggerParams paramsDia;
  private MsfraggerParams paramsGpfDia;

  public CmdMsfragger(boolean isRun, Path workDir, FraggerOutputType fraggerOutputType, int outputReportTopNDda, int outputReportTopNDia1, int outputReportTopNDdaPlus) {
    super(isRun, workDir);
    this.fraggerOutputType = fraggerOutputType;
    this.outputReportTopNDda = outputReportTopNDda;
    this.outputReportTopNDia1 = outputReportTopNDia1;
    this.outputReportTopNDdaPlus = outputReportTopNDdaPlus;
  }

  @Override
  public String getCmdName() {
    return NAME;
  }

  /**
   * The params file in {@code wd} that MSBooster and FragSpecLib read the search settings from, or
   * {@code null} when there are no DDA, DIA, GPF-DIA, DIA-Lib, or DDA+ data.
   */
  public static Path searchParamsFile(Path wd, boolean hasDda, boolean hasDia, boolean hasGpfDia,
      boolean hasDiaLib, boolean hasDdaPlus, boolean isRunDiaU, boolean isRunDiaTracer) {
    if (hasDda || isRunDiaU || isRunDiaTracer) {
      if (hasDia || hasDiaLib || hasGpfDia) {
        return wd.resolve("fragger_dda.params").toAbsolutePath().normalize();
      } else {
        return wd.resolve("fragger.params").toAbsolutePath().normalize();
      }
    } else if (hasDia || hasDiaLib) {
      return wd.resolve("fragger_dia.params").toAbsolutePath().normalize();
    } else if (hasGpfDia) {
      return wd.resolve("fragger_gpfdia.params").toAbsolutePath().normalize();
    } else if (hasDdaPlus) {
      return wd.resolve("fragger_dda_plus.params").toAbsolutePath().normalize();
    } else {
      return null;
    }
  }

  private String getPepxmlFn(InputLcmsFile f, String ext, int rank) {
    if (rank > 0) {
      return StringUtils.upToLastDot(f.getPath().getFileName().toString()) + "_rank" + rank + "." + ext;
    } else {
      return StringUtils.upToLastDot(f.getPath().getFileName().toString()) + "." + ext;
    }
  }

  public Map<InputLcmsFile, List<Path>> outputs(List<InputLcmsFile> inputs, String ext, Path workDir) {
    Map<InputLcmsFile, List<Path>> m = new HashMap<>();
    for (InputLcmsFile f : inputs) {
      if (!f.getDataType().contentEquals("DDA") && !ext.contentEquals("tsv") && !ext.contentEquals("pin")) {
        int maxRank = 5;
        if (f.getDataType().contentEquals("DIA") || f.getDataType().contentEquals("DIA-Lib")) {
          if (paramsDia == null) {
            maxRank = outputReportTopNDia1;
          } else {
            maxRank = paramsDia.getOutputReportTopN();
          }
        } else if (f.getDataType().contentEquals("GPF-DIA")) {
          if (paramsGpfDia == null) {
            maxRank = outputReportTopNDia1;
          } else {
            maxRank = paramsGpfDia.getOutputReportTopN();
          }
        } else if (f.getDataType().contentEquals("DDA+")) {
          if (paramsDdaPlus == null) {
            maxRank = outputReportTopNDdaPlus;
          } else {
            maxRank = paramsDdaPlus.getOutputReportTopN();
          }
        }

        for (int rank = 1; rank <= maxRank; ++rank) {
          String pepxmlFn = getPepxmlFn(f, ext, rank);
          List<Path> t = m.get(f);
          if (t == null) {
            t = new ArrayList<>();
            t.add(f.outputDir(workDir).resolve(pepxmlFn));
            m.put(f, t);
          } else {
            t.add(f.outputDir(workDir).resolve(pepxmlFn));
          }
        }
      } else {
        String pepxmlFn = getPepxmlFn(f, ext, 0);
        List<Path> tempList = new ArrayList<>(1);
        tempList.add(f.outputDir(workDir).resolve(pepxmlFn));
        m.put(f, tempList);
      }
    }
    return m;
  }

//  public static Predicate<String> getRawLcmsFnPredicate(List<Path> searchPaths) {
//    final List<String> exts = new ArrayList<>(Arrays.asList(".mzml", ".mzxml", ".mgf"));
//    if (searchExtLibsBruker(searchPaths) != null) {
//      exts.add(".d");
//    }
//    if (searchExtLibsThermo(searchPaths) != null) {
//      exts.add(".raw");
//    }
//    return fn -> {
//      for (String ext : exts) {
//        if (fn.endsWith(ext)) {
//          return true;
//        }
//      }
//      return false;
//    };
//  }

  public static FileFilter getFileChooserFilter() {
    FileFilter local = ff;
    if (local == null) {
      synchronized (CmdMsfragger.class) {
        local = ff;
        if (local == null) {
          ff = local = createFileChooserFilter();
        }
      }
    }
    return local;
  }

  public static Predicate<File> getSupportedFilePredicate() {
    Predicate<File> local;
    synchronized (CmdMsfragger.class) {
      final GetSupportedExts exts = new GetSupportedExts().invoke();
      supportedFilePredicate = local = file -> {
        String fnLoCase = file.getName().toLowerCase();
        // generated next to an input, so never loaded, even when dropped or picked under "All files"
        if (fnLoCase.endsWith("_calibrated.mzml")) {
          return false;
        }
        for (String ext : exts.exts) {
          if (fnLoCase.endsWith(ext)) {
            return true;
          }
        }
        return false;
      };
    }
    return local;
  }

  private static javax.swing.filechooser.FileFilter createFileChooserFilter() {
    GetSupportedExts getSupportedExts = new GetSupportedExts().invoke();
    List<String> desc = getSupportedExts.getDesc();
    List<String> exts = getSupportedExts.getExts();
    List<String> ignoredSuffixes = getSupportedExts.getIgnoredSuffixes();

    javax.swing.filechooser.FileFilter filter = new javax.swing.filechooser.FileFilter() {
      @Override
      public boolean accept(File f) {
        if (f.isDirectory()) {
          return true;
        }
        String fnLoCase = f.getName().toLowerCase();
        for (String ext : exts) {
          if (fnLoCase.endsWith(ext)) {
            for (String s : ignoredSuffixes) {
              if (fnLoCase.endsWith(s)) {
                return false;
              }
            }
            return true;
          }
        }
        return false;
      }

      @Override
      public String getDescription() {
        return String.format("LCMS files (%s)", String.join(", ", desc));
      }
    };

    return filter;
  }

  /**
   * Search for the presence of library files in relative paths.
   *
   * @return Path where the 'ext' folder with needed libraries was found, otherwise null.
   */
  private static Path searchExtLibsByPath(List<Path> searchLocations, List<Path> anyPresent) {
    Optional<Path> found = searchLocations.stream()
        .filter(loc -> anyPresent.stream()
            .anyMatch(rel -> loc.resolve(rel).toFile().exists())).findFirst();
    return found.orElse(null);
  }

  /**
   * Search for the presence of library files in relative paths.
   *
   * @return Path where the 'ext' folder with needed libraries was found, otherwise null.
   */
  private static Path searchExtLibsByPattern(List<Path> searchLocations, List<Pattern> fileNamePattern) {
    Optional<Path> found = searchLocations.stream()
        .filter(loc -> fileNamePattern.stream().allMatch(re -> {
          try {
            return Files.list(loc).anyMatch(file ->
                re.matcher(file.getFileName().toString()).find());
          } catch (IOException ignored) {
            return false;
          }
        }))
        .findFirst();
    return found.orElse(null);
  }

  public static Path searchExtLibsBruker(List<Path> searchLocations) {
    synchronized (CmdMsfragger.class) {
      Path rel = Paths.get("ext/bruker");
      List<Path> dirs = searchLocations.stream()
          .map(path -> Files.isDirectory(path) ? path : path.toAbsolutePath().getParent()).distinct().collect(
              Collectors.toList());
      List<Path> locs = createRelSearchPaths(dirs, rel);
      pathBruker = searchExtLibsByPattern(locs, timsdataPattern.stream().map(Pattern::compile).collect(Collectors.toList()));
    }
    return pathBruker;
  }

  /**
   * Locate the Bruker timsdata library <i>file</i> for the current OS ({@code timsdata*.dll} on
   * Windows, {@code libtimsdata*.so} on Linux) inside the directory returned by
   * {@link #searchExtLibsBruker}, MSFragger's {@code ext/bruker} in tools/engines/msfragger. The Java
   * tools load it from that directory via {@code -Dlibs.bruker.dir}; the native diaTracer and FragDIA
   * need the file path itself (passed with {@code --lib} and {@code --lib-path}) and must get the
   * library matching the running platform.
   *
   * @return the library file, or null if the directory is null or contains no match.
   */
  public static Path findBrukerTimsdataLib(Path extLibsBrukerDir) {
    return findBrukerTimsdataLib(extLibsBrukerDir, OsUtils.isWindows());
  }

  /**
   * The input files as DIA-NN reads them when MSFragger searched them in this run: a Thermo
   * {@code .raw} is read from the {@code <name>_uncalibrated.mzML} MSFragger wrote beside it. A
   * DIA-Quant file is never sent to MSFragger, so it is kept as it is, and so is every file that is
   * not a {@code .raw}. FragDIA does not use this: it reads the input files as they are.
   */
  public static List<LcmsFileGroup> readFromUncalibratedMzml(Collection<LcmsFileGroup> groups) {
    final List<LcmsFileGroup> resolved = new ArrayList<>(groups.size());
    for (LcmsFileGroup group : groups) {
      final List<InputLcmsFile> files = new ArrayList<>(group.lcmsFiles.size());
      for (InputLcmsFile f : group.lcmsFiles) {
        if (f.getDataType().contentEquals("DIA-Quant")) {
          files.add(f);
        } else {
          final Path mzml = Paths.get(f.getPath().toString().replaceAll("(?i)\\.raw$", "_uncalibrated.mzML"));
          files.add(new InputLcmsFile(mzml, f.getExperiment(), f.getReplicate(), f.getDataType()));
        }
      }
      resolved.add(new LcmsFileGroup(group.name, files));
    }
    return resolved;
  }

  /** {@link #findBrukerTimsdataLib(Path)} for Windows ({@code windows}: the .dll) or Linux (the .so). */
  public static Path findBrukerTimsdataLib(Path extLibsBrukerDir, boolean windows) {
    if (extLibsBrukerDir == null || !Files.isDirectory(extLibsBrukerDir)) {
      return null;
    }
    // timsdataPattern is [Windows .dll, Linux .so]; pick the one for the platform. The
    // ext/bruker folder ships both, so matching either would risk handing the Rust binary the
    // wrong-platform library, which its libloading (LoadLibrary/dlopen) call then rejects.
    final Pattern re = Pattern.compile(windows ? timsdataPattern.get(0) : timsdataPattern.get(1));
    try (Stream<Path> s = Files.list(extLibsBrukerDir)) {
      return s.filter(Files::isRegularFile)
          .filter(p -> re.matcher(p.getFileName().toString()).find())
          .findFirst().orElse(null);
    } catch (IOException e) {
      log.warn("Error listing Bruker ext libs directory {}", extLibsBrukerDir, e);
      return null;
    }
  }

  /**
   * MSFragger's {@code ext/thermo}, found next to the jar or the folder in {@code searchLocations}
   * (tools/engines/msfragger), by the Thermo reader of the running platform; null where there is none.
   */
  public static Path searchExtLibsThermo(List<Path> searchLocations) {
    // MSFragger ships the Thermo reader for Windows and Linux only; on macOS it would find the Linux
    // program and fail when it runs, so report no Thermo support there instead.
    if (OsUtils.isMac()) {
      return null;
    }
    return searchExtLibsThermo(searchLocations, OsUtils.isWindows());
  }

  /**
   * {@link #searchExtLibsThermo(List)} for Windows ({@code windows}) or Linux. Each platform's
   * MSFragger zip holds only its own reader, so the other platform's zip has no Thermo folder for it.
   */
  public static Path searchExtLibsThermo(List<Path> searchLocations, boolean windows) {
    synchronized (CmdMsfragger.class) {
      Path rel = Paths.get("ext/thermo");
      // batmass-io reads Thermo .raw files with a native BatmassIoThermoServer program, one per OS.
      Path server = Paths.get(windows ? "BatmassIoThermoServer.exe" : "BatmassIoThermoServer");
      List<Path> dirs = searchLocations.stream()
          .map(path -> Files.isDirectory(path) ? path : path.toAbsolutePath().getParent()).distinct().collect(
              Collectors.toList());
      List<Path> locs = createRelSearchPaths(dirs, rel);
      pathThermo = searchExtLibsByPath(locs, Collections.singletonList(server));
    }
    return pathThermo;
  }

  private static List<Path> createRelSearchPaths(List<Path> searchLocations, Path rel) {
    List<Path> locs = new ArrayList<>(searchLocations);
    searchLocations.forEach(p -> {
      if (p != null) {
        if (Files.isDirectory(p)) {
          locs.add(p.resolve(rel));
        } else {
          Path parent = p.toAbsolutePath().getParent();
          if (parent != null)
          locs.add(parent.resolve(rel));
        }
      }
    });
    return locs;
  }

  public boolean configure(Component comp,
      boolean isDryRun,
      Path jarFragpipe,
      UsageTrigger binFragger,
      String pathFasta,
      MsfraggerParams params,
      int numSlices,
      int ramGb,
      List<InputLcmsFile> lcmsFiles,
      final String decoyTag,
      boolean hasDda,
      boolean hasDia,
      boolean hasGpfDia,
      boolean hasDiaLib,
      boolean hasDdaPlus,
      boolean isRunDiaU,
      boolean isRunDiaTracer,
      boolean writeMzbinAll) {

    initPreConfig();

    for (Mod mod : params.getVariableMods()) {
      if (mod.isEnabled && !validVariableModSites(mod.sites, Features.EXTENDED_AMINO_ACIDS)) {
        SwingUtils.showErrorDialog(null, "Invalid variable modification sites: " + mod.sites + ".\nPlease check the tooltip or documentations.", "Variable modification sites error");
        return false;
      }
    }

    final String mzRangeProblem = params.precursorMzRangeProblem();
    if (mzRangeProblem != null) {
      SwingUtils.showErrorDialog(comp, mzRangeProblem, "Precursor m/z range");
      return false;
    }

    final boolean isSlicing = numSlices > 1;
    if (isSlicing) {
      if (params.getShiftedIons()) {
        SwingUtils.showErrorDialog(comp, "<html><code>Split database</code> is incompatible with <code>localize mass shift</code>.", "Incompatible options");
        return false;
      }
    }

    if (StringUtils.isNullOrWhitespace(binFragger.getBin())) {
      if (Fragpipe.headless) {
        log.error("Binary for running MSFragger can not be an empty string.");
      } else {
        JOptionPane.showMessageDialog(comp, "Binary for running MSFragger can not be an empty string.\n", "Error", JOptionPane.ERROR_MESSAGE);
      }
      return false;
    }
    if (testFilePath(binFragger.getBin(), "") == null) {
      if (Fragpipe.headless) {
        log.error("Binary for running MSFragger not found or could not be run. Neither on PATH, nor in the working directory");
      } else {
        JOptionPane.showMessageDialog(comp, "Binary for running MSFragger not found or could not be run.\nNeither on PATH, nor in the working directory", "Error", JOptionPane.ERROR_MESSAGE);
      }
      return false;
    }

    boolean isThermoRaw = lcmsFiles.stream().anyMatch(f -> f.getPath().toString().toLowerCase().endsWith(".raw"));
    if (isThermoRaw) {
      if (OsUtils.isMac()) {
        if (Fragpipe.headless) {
          log.error("Thermo RAW files were used as input, but they are not supported on macOS. Please convert them to mzML, or run FragPipe on Windows or Linux.");
        } else {
          JOptionPane.showMessageDialog(comp, "Thermo RAW files were used as input, but they are not supported on macOS.\n"
                  + "Please convert them to mzML, or run FragPipe on Windows or Linux.\n",
              "Thermo RAW not supported", JOptionPane.ERROR_MESSAGE);
        }
        return false;
      }
      Path fraggerJarLoc = Paths.get(binFragger.getBin()).toAbsolutePath().getParent();
      Path libs = searchExtLibsThermo(Collections.singletonList(fraggerJarLoc));
      if (libs == null) {
        if (Fragpipe.headless) {
          log.error(ToolsFolder.withReinstallAdvice("Thermo RAW files were used as input. 'ext/thermo' folder was not found next to MSFragger jar file."));
        } else {
          JOptionPane.showMessageDialog(comp, "Thermo RAW files were used as input.\n"
                  + "'ext/thermo' folder was not found next to MSFragger jar file.\n"
                  + ToolsFolder.reinstallAdvice() + "\n",
              "Libraries missing", JOptionPane.ERROR_MESSAGE);
        }
        return false;
      }
    }

    // Fasta file
    if (pathFasta == null) {
      if (Fragpipe.headless) {
        log.error("Fasta file path can't be empty");
      } else {
        JOptionPane.showMessageDialog(comp, "FASTA file path can't be empty", "Error", JOptionPane.ERROR_MESSAGE);
      }
      return false;
    }

    // localize delta mass is required for fragment remainder ions (other than 0, which only marks an offset labile)
    if (params.hasSearchedFragmentRemainders() && !params.getShiftedIons()) {
      String msg = "Mass offsets have fragment remainders, but 'Localize mass shift (LOS)' (localize_delta_mass) is disabled. "
          + "Please enable it to continue (it is required for fragment remainders other than 0).";
      if (Fragpipe.headless) {
        log.error(msg);
      } else {
        JOptionPane.showMessageDialog(comp, msg, "Error", JOptionPane.ERROR_MESSAGE);
      }
      return false;
    }

    // Search parameter file
    params.setDatabaseName(pathFasta);
    params.setDecoyPrefix(decoyTag);
    params.setWriteMzbinAll(writeMzbinAll);
    Path savedDdaParamsPath = (hasDia || hasGpfDia || hasDiaLib) ? wd.resolve("fragger_dda.params") : wd.resolve("fragger.params");
    Path savedDdaPlusParamsPath = wd.resolve("fragger_dda_plus.params");
    Path savedDiaParamsPath = wd.resolve("fragger_dia.params");
    Path savedGpfDiaParamsPath = wd.resolve("fragger_gpfdia.params");

    paramsDda = new MsfraggerParams(params);
    paramsDia = new MsfraggerParams(params);
    paramsGpfDia = new MsfraggerParams(params);
    paramsDdaPlus = new MsfraggerParams(params);

    paramsDda.setDataType(0);
    adjustMSFraggerParams(params, paramsDia, "DIA");
    adjustMSFraggerParams(params, paramsGpfDia, "GPF-DIA");
    adjustMSFraggerParams(params, paramsDdaPlus, "DDA+");

    if (!isDryRun) {
      try {
        if (hasDda || isRunDiaU || isRunDiaTracer) {
          paramsDda.save(Files.newOutputStream(savedDdaParamsPath));
        }
        if ((hasDia || hasDiaLib) && !isRunDiaU && !isRunDiaTracer) {
          paramsDia.save(Files.newOutputStream(savedDiaParamsPath));
        }
        if (hasGpfDia && !isRunDiaU && !isRunDiaTracer) {
          paramsGpfDia.save(Files.newOutputStream(savedGpfDiaParamsPath));
        }
        if (hasDdaPlus) {
          paramsDdaPlus.save(Files.newOutputStream(savedDdaPlusParamsPath));
        }

        // cache the params
        params.save();
      } catch (IOException ex) {
        if (Fragpipe.headless) {
          log.error("Could not save fragger_*.params file to working dir.");
        } else {
          JOptionPane.showMessageDialog(comp, "Could not save fragger_*.params file to working dir.\n", "Error", JOptionPane.ERROR_MESSAGE);
        }
        return false;
      }
    }

    // 32k symbols splitting for regular command.
    // But for slicing it's all up to FragDbSplitter.
    // final int commandLenLimit = isSlicing ? Integer.MAX_VALUE : 32000;
    final int commandLenLimit = 30000; // Make is a little bit smaller than 1 << 15 to make sure that it won't crash.

    /* disable deletion of temp dir when error occurs
    if (isSlicing) {
      // schedule to always try to delete the temp dir when FragPipe finishes execution
      final String tempDirName = "split_peptide_index_tempdir";
      Path toDelete = wd.resolve(tempDirName).toAbsolutePath().normalize();
      toDelete.toFile().deleteOnExit();
      ProcessManager.addFilesToDelete(Collections.singleton(toDelete));
      try {
        if (Files.exists(toDelete)) {
          FileUtils.deleteDirectory(toDelete.toFile());
        }
      } catch (IOException e) {
        log.error("Could not delete leftover temporary directory from DB Splitting", e);
      }
    }
    */

    StringBuilder sb = new StringBuilder();

    Map<InputLcmsFile, List<Path>> mapLcmsToPepxml = outputs(lcmsFiles, "pepXML", wd);
    Map<InputLcmsFile, List<Path>> mapLcmsToTsv = outputs(lcmsFiles, "tsv", wd);
    Map<InputLcmsFile, List<Path>> mapLcmsToPin = outputs(lcmsFiles, "pin", wd);

    final List<String> javaCmd = new ArrayList<>(Fragpipe.getJavaCmd());
    javaCmd.addAll(Arrays.asList("-jar", "-Dfile.encoding=UTF-8", "-Xmx" + ramGb + "G"));
    final List<String> slicingCmd;

    if (!isSlicing) {
      slicingCmd = null;
    } else {
      // Invoke FragDbSplitter Java jar to perform MSFragger split database search.
      List<String> slicingCmdBuilder = new ArrayList<>();
      slicingCmdBuilder.addAll(Fragpipe.getJavaCmd());
      slicingCmdBuilder.add("-Dfile.encoding=UTF-8");
      slicingCmdBuilder.add("-Xmx" + ramGb + "G");
      slicingCmdBuilder.add("-jar");
      slicingCmdBuilder.add(DbSplit2.getScriptDbslicingPath().toAbsolutePath().normalize().toString());
      slicingCmdBuilder.add(Integer.toString(numSlices));
      slicingCmdBuilder.add(OsUtils.asSingleArgument(String.join(" ", javaCmd)));
      slicingCmd = slicingCmdBuilder;
    }

    Map<String, List<InputLcmsFile>> t = new TreeMap<>();

    for (InputLcmsFile inputLcmsFile : lcmsFiles) {
      if (inputLcmsFile.getDataType().contentEquals("DDA")) {
        sub(t, inputLcmsFile, "DDA");
      } else if (inputLcmsFile.getDataType().contentEquals("DIA") || inputLcmsFile.getDataType().contentEquals("DIA-Lib")) { // searching DIA and DIA-Lib together
        sub(t, inputLcmsFile, "DIA");
      } else if (inputLcmsFile.getDataType().contentEquals("GPF-DIA")) {
        sub(t, inputLcmsFile, "GPF-DIA");
      } else if (inputLcmsFile.getDataType().contentEquals("DDA+")) {
        sub(t, inputLcmsFile, "DDA+");
      } else {
        throw new IllegalStateException("Unknown data type: " + inputLcmsFile.getDataType());
      }
    }

    String extraPath = isSlicing ? "/split_peptide_index_tempdir/" : "";

    for (Map.Entry<String, List<InputLcmsFile>> e : t.entrySet()) {
      int fileIndex = 0;
      while (fileIndex < e.getValue().size()) {
        List<String> cmd = new ArrayList<>();
        if (isSlicing) {
          cmd.addAll(slicingCmd);
        } else {
          cmd.addAll(javaCmd);
        }
        cmd.add(binFragger.useBin());

        // Execution order after sorting: DDA, DIA, GPF-DIA, DDA+. MSFragger would stop if there were wide isolation windows in DDA mode, which makes it better to let DDA be executed first.
        if (e.getKey().contentEquals("DDA")) {
          cmd.add(savedDdaParamsPath.toString());
        } else if (e.getKey().contentEquals("DIA")) {
          cmd.add(savedDiaParamsPath.toString());
        } else if (e.getKey().contentEquals("GPF-DIA")) {
          cmd.add(savedGpfDiaParamsPath.toString());
        } else if (e.getKey().contentEquals("DDA+")) {
          cmd.add(savedDdaPlusParamsPath.toString());
        }

        Path licensePath = FragpipeLocations.locateLicense();
        if (licensePath != null) {
          cmd.add("--license");
          cmd.add(licensePath.toAbsolutePath().normalize().toString());
        }

        final TabRun tabRun = Bus.getStickyEvent(TabRun.class);
        boolean addNoPtmScoreInPin = tabRun.isWriteSubMzml();

        // check if the command length is ok so far
        sb.append(String.join(" ", cmd));
        if (sb.length() > commandLenLimit) {
          if (Fragpipe.headless) {
            log.error("MSFragger command line length too large even for a single file.");
          } else {
            JOptionPane.showMessageDialog(comp, "MSFragger command line length too large even for a single file.", "Error", JOptionPane.ERROR_MESSAGE);
          }
          return false;
        }

        List<InputLcmsFile> addedLcmsFiles = new ArrayList<>();
        while (fileIndex < e.getValue().size()) {
          InputLcmsFile f = e.getValue().get(fileIndex);
          // if adding this file to the command line will make the command length
          // longer than the allowed maximum, stop adding files
          if (sb.length() + f.getPath().toString().length() + extraPath.length() > commandLenLimit) {
            break;
          }
          sb.append(f.getPath().toString() + extraPath).append(" ");
          cmd.add(f.getPath().toString());
          addedLcmsFiles.add(f);
          fileIndex++;

          // Check if this is a _sub.mzML file with a corresponding _percolator.weights file
          if (!addNoPtmScoreInPin && f.getPath().getFileName().toString().endsWith("_sub.mzML")) {
            String weightsFileName = f.getPath().getFileName().toString().replaceFirst("_sub\\.mzML$", "_percolator.weights");
            try {
              List<Path> weightsList = Files.walk(f.getPath().toAbsolutePath().getParent()).filter(p -> {
                String s = p.getFileName().toString();
                return s.endsWith("_percolator.weights") && s.contentEquals(weightsFileName);
              }).collect(Collectors.toList());
              if (!weightsList.isEmpty()) {
                addNoPtmScoreInPin = true;
              }
            } catch (IOException ignored) {
            }
          }
        }

        if (addNoPtmScoreInPin) {
          cmd.add("--no-ptm-score-in-pin");
        }

        ProcessBuilder pb = new ProcessBuilder(cmd);

        pb.directory(wd.toFile());

        pbis.add(PbiBuilder.from(pb));
        sb.setLength(0);

        // move the pepxml files if the output directory is not the same as where
        // the lcms files were
        for (InputLcmsFile f : addedLcmsFiles) {
          if (fraggerOutputType.valueInParamsFile().contains("pepXML")) {
            List<Path> pepxmlWhereItShouldBeList = mapLcmsToPepxml.get(f);
            if (pepxmlWhereItShouldBeList == null || pepxmlWhereItShouldBeList.isEmpty())
              throw new IllegalStateException("LCMS file mapped to no pepxml file");
            for (Path pepxmlWhereItShouldBe : pepxmlWhereItShouldBeList) {
              String pepxmlFn = pepxmlWhereItShouldBe.getFileName().toString();
              Path pepxmlAsCreatedByFragger = f.getPath().toAbsolutePath().getParent().resolve(pepxmlFn);
              if (!pepxmlAsCreatedByFragger.equals(pepxmlWhereItShouldBe)) {
                List<ProcessBuilder> pbsMove = ToolingUtils
                    .pbsMoveFiles(jarFragpipe, pepxmlWhereItShouldBe.toAbsolutePath().getParent(), true,
                        Collections.singletonList(pepxmlAsCreatedByFragger));
                pbis.addAll(PbiBuilder.from(pbsMove, NAME + " move pepxml"));
              }
            }
          }

          if (params.getShiftedIons() || fraggerOutputType.valueInParamsFile().contains("tsv")) {
            List<Path> tsvWhereItShouldBeList = mapLcmsToTsv.get(f);
            for (Path tsvWhereItShouldBe : tsvWhereItShouldBeList) {
              String tsvFn = tsvWhereItShouldBe.getFileName().toString();
              Path tsvAsCreatedByFragger = f.getPath().toAbsolutePath().getParent().resolve(tsvFn);
              if (!tsvAsCreatedByFragger.equals(tsvWhereItShouldBe)) {
                List<ProcessBuilder> pbsMove = ToolingUtils
                    .pbsMoveFiles(jarFragpipe, tsvWhereItShouldBe.toAbsolutePath().getParent(), true,
                        Collections.singletonList(tsvAsCreatedByFragger));
                pbis.addAll(PbiBuilder.from(pbsMove, NAME + " move tsv"));
              }
            }
          }

          if (!f.getDataType().contentEquals("DDA") || fraggerOutputType.valueInParamsFile().contains("pin")) {
            List<Path> pinWhereItShouldBeList = mapLcmsToPin.get(f);
            for (Path pinWhereItShouldBe : pinWhereItShouldBeList) {
              String pinFn = pinWhereItShouldBe.getFileName().toString();
              Path pinAsCreatedByFragger = f.getPath().toAbsolutePath().getParent().resolve(pinFn);
              if (!pinAsCreatedByFragger.equals(pinWhereItShouldBe)) {
                List<ProcessBuilder> pbsMove = ToolingUtils
                    .pbsMoveFiles(jarFragpipe, pinWhereItShouldBe.toAbsolutePath().getParent(), true,
                        Collections.singletonList(pinAsCreatedByFragger));
                pbis.addAll(PbiBuilder.from(pbsMove, NAME + " move pin"));
              }
            }
          }
        }
      }
    }

    isConfigured = true;
    return true;
  }

  private void sub(Map<String, List<InputLcmsFile>> t, InputLcmsFile inputLcmsFile, String dataType) {
    List<InputLcmsFile> tt = t.get(dataType);
    if (tt == null) {
      tt = new ArrayList<>(1);
      tt.add(inputLcmsFile);
      t.put(dataType, tt);
    } else {
      tt.add(inputLcmsFile);
    }
  }

  private void adjustMSFraggerParams(MsfraggerParams params, MsfraggerParams paramsNew, String dataType) {
    paramsNew.setReportAlternativeProteins(true);
    paramsNew.setIsotopeError("0");
    paramsNew.setIntensityTransform(1);
    paramsNew.setRemovePrecursorPeak(1);

    if (dataType.contentEquals("DIA")) {
      paramsNew.setDataType(1);
      paramsNew.setUseTopNPeaks(Math.max(300, params.getUseTopNPeaks()));
      paramsNew.setMinimumRatio(0);
      paramsNew.setOutputReportTopN(outputReportTopNDia1);
    } else if (dataType.contentEquals("GPF-DIA")) {
      paramsNew.setDataType(2);
      paramsNew.setOutputReportTopN(outputReportTopNDia1);
    } else if (dataType.contentEquals("DDA+")) {
      paramsNew.setDataType(3);
      paramsNew.setOutputReportTopN(outputReportTopNDdaPlus);
      paramsNew.setShiftedIons(false);
    }
  }


  private static class GetSupportedExts {

    private List<String> desc;
    private List<String> exts;
    private List<String> ignoredSuffixes;

    public GetSupportedExts() {}

    public List<String> getDesc() {
      return desc;
    }

    public List<String> getExts() {
      return exts;
    }

    public List<String> getIgnoredSuffixes() {
      return ignoredSuffixes;
    }

    public GetSupportedExts invoke() {
      // mzBIN is never loaded: it is generated next to the inputs, like _calibrated.mzML
      desc = new ArrayList<>(Arrays.asList("mzML", "mzXML", "mgf", "Thermo RAW", "Bruker PASEF .d"));
      exts = new ArrayList<>(Arrays.asList(".mgf", ".mzml", ".mzxml", ".raw", ".d"));
      // diaTracer output is never loaded: its .d is, and the run reuses the output next to it
      ignoredSuffixes = new ArrayList<>(Arrays.asList("_uncalibrated.mzml", "_calibrated.mzml", "_uncalibrated.mgf", "_calibrated.mgf", DiaTracerOutput.SUFFIX.toLowerCase(Locale.ROOT)));
      return this;
    }
  }
}
