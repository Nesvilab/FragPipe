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

import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.Version;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.fragpipe.messages.NoteConfigDiann;
import org.nesvilab.fragpipe.tools.diann.*;
import org.nesvilab.utils.OsUtils;
import org.nesvilab.utils.StringUtils;
import org.nesvilab.utils.SwingUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import javax.swing.*;
import java.awt.*;
import java.io.BufferedWriter;
import java.io.File;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.*;
import java.util.List;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;

import static org.nesvilab.fragpipe.Version.PROGRAM_TITLE;
import static org.nesvilab.fragpipe.cmd.ToolingUtils.generateLFQExperimentAnnotation;
import static org.nesvilab.fragpipe.tabs.TabWorkflow.manifestExt;
import static org.nesvilab.utils.OsUtils.isUnix;
import static org.nesvilab.utils.OsUtils.isWindows;
import static org.nesvilab.utils.SwingUtils.createClickableHtml;
import static org.nesvilab.utils.SwingUtils.showErrorDialogWithStacktrace;

public class CmdDiann extends CmdBase {

  private static final Logger log = LoggerFactory.getLogger(CmdDiann.class);
  private static final String NAME = "DIA-Quant";
  private static final List<String> SUPPORTED_FORMATS_WIN = Arrays.asList("mzML", "d", "dia", "wiff", "raw");
  private static final List<String> SUPPORTED_FORMATS_LINUX = Arrays.asList("mzML", "d", "dia", "raw");
  public static final Pattern labelPattern = Pattern.compile("([A-Znc*]+)([\\d.+-]+)");

  /**
   * The DIA-NN executable set in the Quant tab ({@link NoteConfigDiann}); null when none is. FragPipe does not
   * include DIA-NN, and a run that would start it without a usable executable is refused before this is configured.
   */
  private final String diannPath;

  /**
   * Whether DIA-NN's {@code --lib} holds the predicted spectral library's entries: the Predicted
   * Library step runs, and either plexDIA is on - its library_2.tsv is built from the
   * predicted library, and a library named on the panel is not used - or no library is named on the
   * panel, as {@code configure} picks them.
   */
  public static boolean searchesPredictedLibrary(boolean isPredSpecLibRun, String libraryPath, boolean isRunPlex) {
    return isPredSpecLibRun && (isRunPlex || libraryPath == null || libraryPath.isEmpty());
  }

  /**
   * Whether DIA-NN reads the empirical spectral library, {@value CmdFragSpecLib#LIBRARY_TSV}:
   * the Predicted Library step does not run, and either plexDIA is on - its library_2.tsv
   * is built from the EmpLib - or no library is named on the panel, as {@code configure} picks them.
   * FragPipe then writes it from FragSpecLib's Parquet library ({@link CmdFragSpecLib#isTsvRead}).
   */
  public static boolean searchesEmpLib(boolean isPredSpecLibRun, String libraryPath, boolean isRunPlex) {
    return !isPredSpecLibRun && (isRunPlex || libraryPath == null || libraryPath.isEmpty());
  }

  public CmdDiann(boolean isRun, Path workDir) {
    super(isRun, workDir);
    NoteConfigDiann noteConfigDiann = Bus.getStickyEvent(NoteConfigDiann.class);
    diannPath = noteConfigDiann == null ? null : noteConfigDiann.path;
  }

  @Override
  public String getCmdName() {
    return NAME;
  }

  public boolean configure(Component comp,
      Collection<LcmsFileGroup> lcmsFileGroups,
      int nThreads,
      Set<String> quantificationStrategy,
      String channelNormalizationStrategy,
      boolean unrelatedRuns,
      boolean diannNormalizeIntensity,
      boolean useMbr,
      boolean redoProteinInference,
      String fastaFile,
      String libraryPath,
      boolean isRunExpSpecLib,
      boolean isYIonSearch,
      String additionalCmdOpts,
      boolean isDryRun,
      boolean isRunPlex,
      boolean generateMsstats,
      String lightString,
      String mediumString,
      String heavyString,
      Path jarFragpipe,
      NoteConfigDiann noteConfigDiann,
      boolean isUncalibratedMzmlWritten,
      float runSpecificPrecursorQvalue,
      float globalPrecursorQvalue,
      float runSpecificProteinQvalue,
      float globalProteinQvalue,
      boolean isTransferLearningPrediction,
      String transferLearningOutputFormat,
      String predictedLibraryPath,
      String decoyTag) {
    initPreConfig();

    // "Skip quantification, run FragReporter only" is not handled here: it simply leaves this
    // node switched off while CmdFragReporter still runs.

    // Which library this engine is fed, in order: a library named on its own panel; then the
    // predicted library whenever the Predicted Library step runs, whether or not the
    // Transfer Learning step fine-tuned the model, where the Predicted Library panel's "Save
    // library as" puts it, resolved as the prediction step resolves it (predictedLibraryPath, blank
    // for the work directory); then library.tsv, the empirical spectral library that the Empirical
    // Library step builds.
    String predictedSpeclibPath = null;
    final PredictedLibrary predicted = isTransferLearningPrediction
        ? PredictedLibrary.forDiann(wd, predictedLibraryPath, transferLearningOutputFormat)
        : null;
    if (predicted != null) {
      Path predictedSpeclib = predicted.library();
      if (predictedSpeclib == null) {
        SwingUtils.showErrorDialog(comp,
            "<b>Predicted Library</b> in the <b>Library Builder</b> tab is set to write a library in <b>"
                + transferLearningOutputFormat + "</b> format, which cannot be used as a spectral library here.<br>"
                + "Please choose tsv or parquet.",
            "Unusable predicted library format");
        return false;
      }
      predictedSpeclibPath = predictedSpeclib.toString();
    }
    // the library the Predicted Library step writes in this run, or null when that step does not run
    final Path predictedLibrary = predictedSpeclibPath == null ? null
        : Paths.get(predictedSpeclibPath).toAbsolutePath().normalize();
    // A library named on the panel has to stay where it is: with a path in "Save library as", the
    // Predicted Library step deletes an earlier library of the name before predicting, so DIA-NN
    // would find it gone only after the prediction; and under plexDIA, which does not read it, it
    // would be deleted without a word (CmdTransferLearning#deletedLibraryRefusal).
    final String deletedRefusal = predicted == null || libraryPath == null || libraryPath.trim().isEmpty()
        ? null : CmdTransferLearning.deletedLibraryRefusal(predicted, libraryPath);
    if (deletedRefusal != null) {
      SwingUtils.showErrorDialog(comp, deletedRefusal, libraryPath.trim() + " is deleted before predicting");
      return false;
    }

    if (libraryPath != null && !libraryPath.trim().isEmpty()) {
      System.out.println("There are external spectral library. Will not generate the MSstats file.");
      generateMsstats = false;
    }

    if (isRunPlex) {
      if ((lightString == null || lightString.isEmpty()) && (mediumString == null || mediumString.isEmpty()) && (heavyString == null || heavyString.isEmpty())) {
        SwingUtils.showErrorDialog(comp, "All light, medium, and heavy labels are empty.<br>Please disable/uncheck <b>plexDIA</b> in the <b>DIA-NN</b> panel of the <b>Quant</b> tab or provide label info.", "No label info");
        return false;
      }

      if (predictedSpeclibPath != null && !predictedSpeclibPath.toLowerCase().endsWith(".tsv")) {
        SwingUtils.showErrorDialog(comp, "plexDIA requires the predicted spectral library in TSV format.", "Incompatible library format");
        return false;
      }

      for (LcmsFileGroup group : lcmsFileGroups) {
        ProcessBuilder pb = ToolingUtils.pbPlexDiaHelper(jarFragpipe, group.outputDir(wd), nThreads,
            lightString, mediumString, heavyString,
            predictedSpeclibPath != null ? predictedSpeclibPath : CmdFragSpecLib.LIBRARY_TSV, "library_2.tsv");
        if (pb == null) {
          return false;
        }
        pbis.add(new PbiBuilder().setPb(pb).setName(getCmdName() + " prepare plex library").create());
      }
    }

    List<String> sup;
    if (isWindows()) {
      sup = SUPPORTED_FORMATS_WIN;
    } else if (isUnix()) {
      sup = SUPPORTED_FORMATS_LINUX;
    } else {
      System.err.println("DIA-NN only works in Windows and Linux.");
      return false;
    }

    // A Thermo .raw MSFragger searched in this run is read from the _uncalibrated.mzML it wrote; any
    // other .raw is given to DIA-NN as it is.
    final Collection<LcmsFileGroup> lcmsFileGroups2 = isUncalibratedMzmlWritten
        ? CmdMsfragger.readFromUncalibratedMzml(lcmsFileGroups) : lcmsFileGroups;

    String fastaForDiann = fastaFile;
    if (redoProteinInference) {
      fastaForDiann = wd.resolve("edited.fasta").toAbsolutePath().normalize().toString();

      Path root = FragpipeLocations.get().getDirFragpipeRoot();
      String libsDir = root.resolve("lib").toAbsolutePath().normalize() + "/*";
      if (Files.isDirectory(jarFragpipe)) {
        libsDir = jarFragpipe.toAbsolutePath().getParent().getParent().getParent().getParent().resolve("build/install/fragpipe-" + Version.version() + "/lib").toAbsolutePath().normalize() + "/*";
      }

      List<String> editFastaCmd = new ArrayList<>();
      editFastaCmd.addAll(Fragpipe.getJavaCmd());
      editFastaCmd.add("-cp");
      editFastaCmd.add(libsDir);
      editFastaCmd.add(EditFastaForDiann.class.getCanonicalName());
      editFastaCmd.add(fastaFile);
      editFastaCmd.add(fastaForDiann);
      editFastaCmd.add(decoyTag);
      ProcessBuilder pbEditFasta = new ProcessBuilder(editFastaCmd);
      pbEditFasta.directory(wd.toFile());
      pbis.add(new PbiBuilder().setPb(pbEditFasta).setName(getCmdName() + " edit FASTA for DIA-NN").create());
    }

    final boolean needsBuiltLibrary = searchesEmpLib(isTransferLearningPrediction, libraryPath, isRunPlex);
    for (LcmsFileGroup group : lcmsFileGroups2) {
      final Path groupWd = group.outputDir(wd);

      Set<Path> inputLcmsPaths = group.lcmsFiles.stream().filter(f -> !f.getDataType().contentEquals("DDA") && !f.getDataType().contentEquals("GPF-DIA") && !f.getDataType().contentEquals("DIA-Lib") && !f.getDataType().contentEquals("DDA+")).map(InputLcmsFile::getPath).collect(Collectors.toSet());

      if (inputLcmsPaths.isEmpty()) {
        continue;
      }

      List<InputLcmsFile> inputLcmsFiles = group.lcmsFiles.stream().filter(f -> !f.getDataType().contentEquals("DDA") && !f.getDataType().contentEquals("GPF-DIA") && !f.getDataType().contentEquals("DIA-Lib") && !f.getDataType().contentEquals("DDA+")).collect(Collectors.toList());

      if (!checkCompatibleFormats(comp, inputLcmsFiles, sup)) {
        return false;
      }

      List<String> exts = inputLcmsFiles.stream().map(f -> StringUtils.afterLastDot(f.getPath().getFileName().toString().toLowerCase())).distinct().filter(ext -> ext.equalsIgnoreCase("raw")).collect(Collectors.toList());
      if (!exts.isEmpty()) {
        if (Fragpipe.headless) {
          log.warn("Running DIA-NN with Thermo raw files requires Thermo MS File Reader is installed. If you do not have it installed, please convert to mzML prior to running " + PROGRAM_TITLE + ".");
        } else {
          int res = JOptionPane.showConfirmDialog(comp, createClickableHtml("Running DIA-NN with Thermo raw files requires <a href=\"https://thermo.flexnetoperations.com/control/thmo/login?nextURL=%2Fcontrol%2Fthmo%2Fdownload%3Felement%3D6306677\">Thermo MS File Reader</a> is installed.<br>If you do not have it installed, please convert to mzML prior to running " + PROGRAM_TITLE + ".<br>\"Yes\" to continue. \"No\" to cancel."), "Data format warning", JOptionPane.YES_NO_OPTION, JOptionPane.WARNING_MESSAGE);
          if (JOptionPane.YES_OPTION != res) {
            return false;
          }
        }
      }

      exts = inputLcmsFiles.stream().map(f -> StringUtils.afterLastDot(f.getPath().getFileName().toString().toLowerCase())).distinct().filter(ext -> ext.equals("wiff")).collect(Collectors.toList());
      if (!exts.isEmpty()) {
        if (Fragpipe.headless) {
          log.warn("Running DIA-NN with WIFF files requires additional library is installed. If you do not have it installed, please convert to mzML prior to running " + PROGRAM_TITLE + ".");
        } else {
          int res = JOptionPane.showConfirmDialog(comp, createClickableHtml("Running DIA-NN with WIFF files requires <a href=\"https://github.com/vdemichev/DiaNN/blob/master/README.md#raw-data-formats\">additional library</a> is installed.<br>If you do not have it installed, please convert to mzML prior to running " + PROGRAM_TITLE + ".<br>\"Yes\" to continue. \"No\" to cancel."), "Data format warning", JOptionPane.YES_NO_OPTION, JOptionPane.WARNING_MESSAGE);
          if (JOptionPane.YES_OPTION != res) {
            return false;
          }
        }
      }

      TreeMap<Long, List<Path>> sizeInputLcms = new TreeMap<>(Comparator.reverseOrder());
      for (Path inputLcmsPath : inputLcmsPaths) {
        long size = 0;
        try {
          if (Files.exists(inputLcmsPath) && Files.isReadable(inputLcmsPath)) {
            if (Files.isDirectory(inputLcmsPath)) {
              for (Path p : Files.walk(inputLcmsPath).collect(Collectors.toList())) {
                if (Files.isReadable(p) && Files.isRegularFile(p)) {
                  size += Files.size(p);
                }
              }
            } else if (Files.isRegularFile(inputLcmsPath)) {
              size = Files.size(inputLcmsPath);
            }
          }
        } catch (Exception e) {
          e.printStackTrace();
        }
        List<Path> t = sizeInputLcms.get(size);
        if (t == null) {
          t = new ArrayList<>(1);
          t.add(inputLcmsPath);
          sizeInputLcms.put(size, t);
        } else {
          sizeInputLcms.get(size).add(inputLcmsPath);
        }
      }

      try {
        final Path diannOutputDirectory = groupWd.resolve("dia-quant-output");
        if (Files.exists(diannOutputDirectory.toAbsolutePath().getParent())) { // Dry run does not make directories, so does not write the file.
          Files.createDirectories(diannOutputDirectory);
        }
      } catch (IOException ex) {
        throw new UncheckedIOException(ex);
      }

      // A library named on the panel has to be there, but for the library the Predicted Library
      // step writes in this run, which that step writes over before DIA-NN runs, and which in a
      // first run is not there yet. That it stays there is checked above.
      if (!isRunPlex && libraryPath != null && !libraryPath.isEmpty()
          && !PredictedLibrary.isSameLibrary(predictedLibrary, libraryPath)) {
        Path tt = Paths.get(libraryPath);
        if (!Files.exists(tt) || !Files.isRegularFile(tt) || !Files.isReadable(tt)) {
          SwingUtils.showErrorDialog(comp, "The custom library file does not exist or is not readable: " + libraryPath + "<br>Please double check the <b>spectral library (optinal)</b> box in the <b>DIA-NN</b> panel of the <b>Quant</b> tab.", libraryPath + " is not readable");
          return false;
        }
      }

      // Everything else falls back to the empirical spectral library FragSpecLib builds -
      // including plexDIA, whose library_2.tsv is derived from it. Left unchecked, a run with the
      // Empirical Library step off names a file nothing writes, and only finds out after
      // the whole search has already run.
      if (needsBuiltLibrary && !CmdFragSpecLib.libraryTsvWillExist(groupWd, isRunExpSpecLib)) {
        SwingUtils.showErrorDialog(comp,
            "<b>DIA-NN</b> has no spectral library to run against: the empirical spectral library "
                + CmdFragSpecLib.libraryTsv(groupWd)
                + " does not exist and nothing in this run writes it.<br>"
                + (Files.isReadable(CmdFragSpecLib.libraryParquet(groupWd))
                    ? "The " + CmdFragSpecLib.LIBRARY_PARQUET + " an earlier run left there is Parquet, which DIA-NN does not read.<br>"
                    : "")
                + "Please check <b>Empirical Library</b> in the <b>Library Builder</b> tab to build "
                + "it, or check <b>Predicted Library</b> there"
                + (isRunPlex ? "." : ", or select a file in the <b>Spectral library (optional)</b> box."),
            "No spectral library for " + NAME);
        return false;
      }

      List<String> cmd = new ArrayList<>();
      cmd.add(diannPath);
      cmd.add("--lib");
      String libraryToUse;
      if (!isRunPlex && libraryPath != null && !libraryPath.isEmpty()) {
        libraryToUse = libraryPath;
      } else if (isRunPlex) {
        libraryToUse = "library_2.tsv";
      } else if (predictedSpeclibPath != null) {
        libraryToUse = predictedSpeclibPath;
      } else {
        libraryToUse = CmdFragSpecLib.LIBRARY_TSV;
      }
      cmd.add(libraryToUse);
      cmd.add("--threads");
      cmd.add(String.valueOf(nThreads));
      cmd.add("--verbose");
      cmd.add("1");
      cmd.add("--out");
      cmd.add("dia-quant-output" + File.separator + "report.tsv");
      cmd.add("--qvalue");
      cmd.add(String.valueOf(runSpecificPrecursorQvalue));
      if (useMbr) {
        cmd.add("--reanalyse");
      }
      cmd.add("--matrix-spec-q");
      cmd.add(String.valueOf(runSpecificProteinQvalue));
      cmd.add("--matrix-qvalue");
      cmd.add(String.valueOf(runSpecificPrecursorQvalue));
      cmd.add("--matrices");
      if (noteConfigDiann.compareVersion("2.0") < 0) {
        if (redoProteinInference) {
          cmd.add("--relaxed-prot-inf");
          cmd.add("--fasta");
          cmd.add(fastaForDiann);
        } else {
          cmd.add("--no-prot-inf");
        }
      } else {
        if (redoProteinInference) {
          cmd.add("--fasta");
          cmd.add(fastaForDiann);
        } else {
          cmd.add("--no-prot-inf");
        }
      }
      cmd.add("--smart-profiling");
      cmd.addAll(quantificationStrategy);
      if (unrelatedRuns) {
        cmd.add("--individual-mass-acc");
        cmd.add("--individual-windows");
      }
      if (!diannNormalizeIntensity) {
        cmd.add("--no-norm");
      }
      if (generateMsstats) {
        if (noteConfigDiann.compareVersion("2.0") < 0) {
          cmd.add("--report-lib-info");
        } else {
          cmd.add("--export-quant");
        }
      }
      if (isRunPlex) {
        try {
          cmd.addAll(getPlexDiannFlags(lightString, mediumString, heavyString));
        } catch (Exception e) {
          SwingUtils.showErrorDialog(comp, e.getMessage(), "Error parsing plex settings");
          return false;
        }
        if (noteConfigDiann.compareVersion("1.9") >= 0) {
          cmd.add(channelNormalizationStrategy);
        }
      }
      if (!additionalCmdOpts.isEmpty()) {
        // Split into separate argv entries. The list is the child's argv verbatim, so passing
        // the whole string as one element hands DIA-NN a single unrecognized option: on Windows
        // ProcessBuilder quotes the element to preserve its boundaries, and on Linux execve
        // passes it through untouched, so neither platform re-splits it.
        cmd.addAll(StringUtils.splitCommandLine(additionalCmdOpts));
      }

      try {
        final Path filelist = groupWd.resolve("filelist_diann.txt");
        if (Files.exists(filelist.toAbsolutePath().getParent())) { // Dry run does not make directories, so does not write the file.
          BufferedWriter bufferedWriter = Files.newBufferedWriter(filelist);
          for (Path p : sizeInputLcms.values().stream().flatMap(List::stream).collect(Collectors.toList())) {
            bufferedWriter.write("--f " + p.toAbsolutePath() + "\n");
          }
          bufferedWriter.close();
        }
        cmd.add("--cfg");
        cmd.add(isUnix() ? (filelist.toAbsolutePath() + "--") : filelist.toAbsolutePath().normalize().toString()); // https://github.com/vdemichev/DiaNN/issues/641#issuecomment-1479416716
      } catch (IOException ex) {
        throw new UncheckedIOException(ex);
      }

      // FragDIA's reports from an earlier run, which DIA-NN does not overwrite and which would sit
      // next to DIA-NN's looking just as current. Listed now and deleted before DIA-NN runs, so a
      // dry run leaves them in place; non-fatal, as a file open elsewhere cannot be deleted on
      // Windows. The library DIA-NN is given is never among them, nor the predicted library, which
      // "Save library as" can put in this folder.
      final List<Path> staleFragDiaFiles =
          CmdFragDia.staleFilesBeforeDiann(groupWd.resolve(CmdFragDia.OUTPUT_DIR), libraryPath).stream()
              .filter(f -> predictedLibrary == null || !predictedLibrary.startsWith(f.toAbsolutePath().normalize()))
              .collect(Collectors.toList());
      if (!staleFragDiaFiles.isEmpty()) {
        for (ProcessBuilder pbDelete : ToolingUtils.pbsDeleteFiles(jarFragpipe, true, staleFragDiaFiles)) {
          pbis.add(new PbiBuilder().setPb(pbDelete).setName(getCmdName() + " delete FragDIA reports")
              .setIgnoreNonZeroExit(true).create());
        }
      }

      ProcessBuilder pb = new ProcessBuilder(cmd);
      pb.directory(groupWd.toFile());
      pbis.add(new PbiBuilder().setPb(pb).setName(getCmdName() + " run DIA-NN").create());

      List<Path> quantFilesToDelete = new ArrayList<>();
      for (Path inputLcmsPath : inputLcmsPaths) {
        Path quantFilePath = Paths.get(inputLcmsPath.toAbsolutePath().normalize() + ".quant");
        quantFilesToDelete.add(quantFilePath);
      }
      List<ProcessBuilder> pbsDeleteQuant = ToolingUtils.pbsDeleteFiles(jarFragpipe, true, quantFilesToDelete);
      pbis.addAll(PbiBuilder.from(pbsDeleteQuant, getCmdName() + " delete .quant file"));

      if (isWindows()) {
        // Plotting. The plotting helper is optional and is not shipped with every DIA-NN release
        // (e.g. DIA-NN 2.5+ has no diann-stats.exe), so only add the step if it is actually there.
        List<String> cmd2 = new ArrayList<>();
        if (noteConfigDiann.compareVersion("2.0") < 0) {
          cmd2.add(diannPath.replaceAll("DiaNN\\.exe$", "dia-nn-plotter.exe"));
          cmd2.add("dia-quant-output" + File.separator + "report.stats.tsv");
          cmd2.add("dia-quant-output" + File.separator + "report.tsv");
          cmd2.add("dia-quant-output" + File.separator + "report.pdf");
        } else {
          cmd2.add(diannPath.replaceAll("(?i)diann\\.exe$", "diann-stats.exe"));
          cmd2.add("dia-quant-output" + File.separator + "report.parquet");
        }
        if (new File(cmd2.get(0)).isFile()) {
          ProcessBuilder pb2 = new ProcessBuilder(cmd2);
          pb2.directory(groupWd.toFile());
          pbis.add(new PbiBuilder().setPb(pb2).setName(getCmdName() + " plot DIA-NN output").setIgnoreNonZeroExit(true).create());
        } else {
          log.warn("Skipping the '{} plot DIA-NN output' step because {} does not exist.", getCmdName(), cmd2.get(0));
        }
      }
    }

    if (noteConfigDiann.compareVersion("2.0") >= 0) {
      Path root = FragpipeLocations.get().getDirFragpipeRoot();
      Path libsDir = root.resolve("lib").toAbsolutePath().normalize();
      if (Files.isDirectory(jarFragpipe)) {
        libsDir = jarFragpipe.toAbsolutePath().getParent().getParent().getParent().getParent().resolve("build/install/fragpipe-" + Version.version() + "/lib").toAbsolutePath().normalize();
      }

      List<String> cmd = new ArrayList<>();
      cmd.addAll(Fragpipe.getJavaCmd());
      cmd.add("-cp");
      cmd.add(libsDir + File.separator + "*");
      cmd.add(ParquetToTsv.class.getCanonicalName());
      cmd.add(wd.resolve("dia-quant-output").resolve("report.parquet").toAbsolutePath().normalize().toString());
      cmd.add(wd.resolve("dia-quant-output").resolve("report.tsv").toAbsolutePath().normalize().toString());
      ProcessBuilder pb = new ProcessBuilder(cmd);
      pb.directory(wd.resolve("dia-quant-output").toFile());
      pbis.add(new PbiBuilder().setPb(pb).setName(getCmdName() + " convert Parquet to Tsv").create());
    }

    // Skipped for plexDIA, whose report is channel-resolved and does not line up with psm.tsv
    // precursors, and for a predicted library, whose precursors have no psm.tsv behind them.
    // DIA-NN only: FragDIA annotates its own reports from the FASTA and psm.tsv.
    if (!isRunPlex && predictedSpeclibPath == null) {
      ProcessBuilder pb = ToolingUtils.pbPropagate(wd, jarFragpipe, lightString, mediumString, heavyString);
      if (pb == null) {
        return false;
      }
      pbis.add(new PbiBuilder().setPb(pb).setName(getCmdName() + " propagate information").create());
    }

    if (!isRunPlex && generateMsstats && noteConfigDiann.compareVersion("2.0") < 0) {
      Path root = FragpipeLocations.get().getDirFragpipeRoot();
      String libsDir = root.resolve("lib").toAbsolutePath().normalize() + "/*";
      if (Files.isDirectory(jarFragpipe)) {
        libsDir = jarFragpipe.toAbsolutePath().getParent().getParent().getParent().getParent().resolve("build/install/fragpipe-" + Version.version() + "/lib").toAbsolutePath().normalize() + "/*";
      }

      Set<String> toJoin = new TreeSet<>();
      toJoin.add(libsDir);
      final String classpath = OsUtils.asSingleArgument(String.join(System.getProperties().getProperty("path.separator"), toJoin));

      List<String> cmd = new ArrayList<>();
      cmd.addAll(Fragpipe.getJavaCmd());
      cmd.add("-cp");
      cmd.add(classpath);
      cmd.add(DiannToMsstats.class.getCanonicalName());
      cmd.add("report.tsv");
      cmd.add("./");
      cmd.add(wd.resolve("psm.tsv").toAbsolutePath().normalize().toString());
      cmd.add(String.valueOf(globalProteinQvalue));
      cmd.add(String.valueOf(runSpecificProteinQvalue));
      cmd.add(String.valueOf(globalPrecursorQvalue));
      cmd.add(String.valueOf(runSpecificPrecursorQvalue));
      cmd.add(wd.resolve("fragpipe-files" + manifestExt).toAbsolutePath().normalize().toString());
      ProcessBuilder pb = new ProcessBuilder(cmd);
      pb.directory(wd.resolve("dia-quant-output").toFile());
      pbis.add(new PbiBuilder().setPb(pb).setName(getCmdName() + " convert DIA-NN output to MSstats.csv").create());
    }

//    if (isRunPlex) {
//      final List<Path> classpathJars = FragpipeLocations.checkMissing(Seq.of(BATMASS_IO_JAR));
//      if (classpathJars == null) {
//        return false;
//      }
//
//      Path root = FragpipeLocations.get().getDirFragpipeRoot();
//      Path libsDir = root.resolve("lib");
//      if (Files.isDirectory(jarFragpipe)) {
//        libsDir = jarFragpipe.getParent().getParent().getParent().getParent().resolve("build/install/fragpipe-" + Version.version() + "/lib");
//        log.debug("Dev message: Looks like FragPipe was run from IDE, changing libs directory to: {}", libsDir);
//      }
//
//      Set<String> toJoin = classpathJars.stream().map(p -> p.toAbsolutePath().normalize().toString()).collect(Collectors.toSet());
//      try {
//        toJoin.addAll(Files.walk(libsDir).
//            filter(p -> p.getFileName().toString().endsWith(".jar")).
//            filter(p -> p.getFileName().toString().startsWith("fragpipe-")).
//            map(p -> p.toAbsolutePath().normalize().toString()).collect(Collectors.toList())
//        );
//      } catch (IOException ex) {
//        ex.printStackTrace();
//        return false;
//      }
//
//      toJoin.add(jarFragpipe.toAbsolutePath().normalize().toString());
//      final String classpath = OsUtils.asSingleArgument(String.join(System.getProperties().getProperty("path.separator"), toJoin));
//
//      for (LcmsFileGroup group : lcmsFileGroups) {
//        final Path groupWd = group.outputDir(wd);
//        List<String> cmd = new ArrayList<>();
//        cmd.addAll(Fragpipe.getJavaCmd());
//        cmd.add("-cp");
//        cmd.add(classpath);
//        cmd.add(PlexDiaHelper.class.getCanonicalName());
//        cmd.add("--threads");
//        cmd.add(String.valueOf(nThreads));
//        if (lightString != null && !lightString.isEmpty()) {
//          cmd.add("--light");
//          cmd.add(lightString);
//        }
//        if (mediumString != null && !mediumString.isEmpty()) {
//          cmd.add("--medium");
//          cmd.add(mediumString);
//        }
//        if (heavyString != null && !heavyString.isEmpty()) {
//          cmd.add("--heavy");
//          cmd.add(heavyString);
//        }
//        cmd.add("--library");
//        cmd.add("library_2.tsv");
//        cmd.add("--diann-report");
//        cmd.add("dia-quant-output" + File.separator + "report.tsv");
//        cmd.add("--output-dir");
//        cmd.add(groupWd.toAbsolutePath().normalize().toString());
//        ProcessBuilder pb = new ProcessBuilder(cmd);
//        pb.directory(groupWd.toFile());
//        pbis.add(new PbiBuilder().setPb(pb).setName(getCmdName() + " process DIA-NN output").create());
//      }
//    }

    if (!isDryRun) {
      try {
        generateLFQExperimentAnnotation(wd, 1);
      } catch (Exception ex) {
        showErrorDialogWithStacktrace(ex, comp);
        return false;
      }
    }

    // FragSpecLib writes the intact-peptide Y ions of a glyco/labile search into the empirical
    // spectral library as fragments of type "Y" with series number 0. FragDIA reads them
    // as such, DIA-NN may not, but the run can still go ahead, so this only warns - and only after
    // every check above has passed, so a run that is refused anyway does not show it first.
    if (needsBuiltLibrary && isYIonSearch) {
      final String msg = "The MSFragger search matches intact-peptide Y ions, so the empirical spectral library FragSpecLib builds ("
          + CmdFragSpecLib.LIBRARY_TSV + ") contains these glyco/labile Y ions, which DIA-NN may misread. "
          + "FragDIA is the supported quantification engine for such libraries; select it in the Quant tab.";
      if (Fragpipe.headless) {
        log.warn(msg);
      } else {
        SwingUtils.showWarningDialog(comp, msg, NAME + " warning");
      }
    }

    isConfigured = true;
    return true;
  }

  private static List<String> getPlexDiannFlags(String lightString, String mediumString, String heavyString) throws Exception {
    List<String> cmds = new ArrayList<>(6);

    if (lightString == null || lightString.isEmpty()) {
      throw new Exception("Light string must not be empty in plexDIA mode.");
    }

    Map<Character, Float> lightAaMap = parseLabel(lightString);
    Map<Character, Float> mediumAaMap = null;
    Map<Character, Float> heavyAaMap = null;

    if (lightAaMap == null) {
      throw new Exception("Light string must not be empty in plexDIA mode.");
    }

    if (mediumString != null && !mediumString.isEmpty()) {
      mediumAaMap = parseLabel(mediumString);
      if (mediumAaMap == null) {
        throw new Exception("Medium label setting is not empty but could not parse it: " + mediumString);
      }
      if (!lightAaMap.keySet().equals(mediumAaMap.keySet())) {
        throw new Exception("Light and medium labels must have the same amino acids.");
      }
    }

    if (heavyString != null && !heavyString.isEmpty()) {
      heavyAaMap = parseLabel(heavyString);
      if (heavyAaMap == null) {
        throw new Exception("Heavy label setting is not empty but could not parse it: " + heavyString);
      }
      if (!lightAaMap.keySet().equals(heavyAaMap.keySet())) {
        throw new Exception("Light and heavy labels must have the same amino acids.");
      }
    }

    Matcher matcher = labelPattern.matcher(lightString.trim());
    while (matcher.find()) {
      cmds.add("--fixed-mod");
      cmds.add("label," + matcher.group(2) + "," + matcher.group(1) + ",label");
    }

    cmds.add("--channels");
    cmds.add(getChannel(lightAaMap, mediumAaMap, heavyAaMap));

    cmds.add("--peak-translation");
    cmds.add("--original-mods");

    return cmds;
  }

  private static String getChannel(Map<Character, Float> lightAaMap, Map<Character, Float> mediumAaMap, Map<Character, Float> heavyAaMap) {
    List<String> channelList = new ArrayList<>();

    channelList.add(buildChannelString("L", lightAaMap, lightAaMap));

    if (mediumAaMap != null && !mediumAaMap.isEmpty()) {
      channelList.add(buildChannelString("M", mediumAaMap, lightAaMap));
    }

    if (heavyAaMap != null && !heavyAaMap.isEmpty()) {
      channelList.add(buildChannelString("H", heavyAaMap, lightAaMap));
    }

    return String.join(";", channelList);
  }

  private static String buildChannelString(String label, Map<Character, Float> labelAaMap, Map<Character, Float> lightAaMap) {
    String aaKeys = labelAaMap.keySet().stream().map(String::valueOf).collect(Collectors.joining());
    String deltaMasses = labelAaMap.entrySet().stream()
        .map(entry -> {
          if (!lightAaMap.containsKey(entry.getKey())) {
            throw new NullPointerException("The " + label + " labeled amino acid " + entry.getKey() + " with delta mass" + entry.getValue() + " was not found in the base labels.");
          }
          return String.valueOf(entry.getValue() - lightAaMap.get(entry.getKey()));
        })
        .collect(Collectors.joining(":"));

    return String.format("label,%s,%s,%s", label, aaKeys, deltaMasses);
  }

  private static Map<Character, Float> parseLabel(String inputStr) {
    Map<Character, Float> outputMap = new TreeMap<>();
    Matcher matcher = labelPattern.matcher(inputStr.trim());
    while (matcher.find()) {
      char[] aas = matcher.group(1).toCharArray();
      float modMass = Float.parseFloat(matcher.group(2));
      for (char aa : aas) {
        if (aa == '*') {
          for (int i = 65; i < 91; ++i) {
            outputMap.put((char) i, modMass);
          }
          outputMap.put('n', modMass);
          outputMap.put('c', modMass);
        } else {
          outputMap.put(aa, modMass);
        }
      }
    }

    if (outputMap.isEmpty()) {
      return null;
    } else {
      return outputMap;
    }
  }

  private boolean checkCompatibleFormats(Component comp, List<InputLcmsFile> inputLcmsFiles, List<String> supportedFormats) {
    List<String> notSupportedExts = getNotSupportedExts(inputLcmsFiles, supportedFormats);
    if (!notSupportedExts.isEmpty()) {
      if (Fragpipe.headless) {
        log.error(String.format("%s can't work with '.%s' files. You can convert files using msconvert from ProteoWizard.", getCmdName(), String.join(", ", notSupportedExts)));
      } else {
        StringBuilder sb = new StringBuilder();
        sb.append(String.format("<html>%s can't work with '.%s' files.<br/>", getCmdName(), String.join(", ", notSupportedExts)));
        if (notSupportedExts.contains(".raw") || notSupportedExts.contains("raw")) {
          sb.append("Support for raw files requires Windows and <a href=\"https://thermo.flexnetoperations.com/control/thmo/login?nextURL=%2Fcontrol%2Fthmo%2Fdownload%3Felement%3D6306677\">Thermo MS File Reader</a> to be installed.<br/>It is essential to use specifically the version by the link above (3.0 SP3).<br/>");
        }
        if (notSupportedExts.contains(".wiff") || notSupportedExts.contains("wiff")) {
          sb.append("Support for wiff files requires Windows.<br>");
        }
        sb.append(String.format("Compatible formats are: %s<br/>", String.join(", ", supportedFormats)));
        sb.append(String.format("Either remove files from input or disable %s<br/>", getCmdName()));
        sb.append("You can also convert files using <i>msconvert</i> from ProteoWizard.");

        JOptionPane.showMessageDialog(comp, sb.toString(), getCmdName() + " error", JOptionPane.WARNING_MESSAGE);
      }
      return false;
    }
    return true;
  }
}
