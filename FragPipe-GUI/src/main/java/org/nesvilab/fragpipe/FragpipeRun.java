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

package org.nesvilab.fragpipe;

import com.google.common.collect.Table;
import com.google.common.collect.TreeBasedTable;
import org.apache.commons.lang3.exception.ExceptionUtils;
import org.apache.maven.artifact.versioning.DefaultArtifactVersion;
import org.jgrapht.Graph;
import org.jgrapht.graph.DirectedAcyclicGraph;
import org.jgrapht.traverse.ClosestFirstIterator;
import org.jgrapht.traverse.TopologicalOrderIterator;
import org.jooq.lambda.Seq;
import org.jooq.lambda.function.Consumer1;
import org.jooq.lambda.function.Consumer2;
import org.jooq.lambda.tuple.Tuple2;
import org.nesvilab.fragpipe.api.BackgroundQueue;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.IConfig;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.fragpipe.cmd.*;
import org.nesvilab.fragpipe.exceptions.NoStickyException;
import org.nesvilab.fragpipe.internal.DefEdge;
import org.nesvilab.fragpipe.messages.*;
import org.nesvilab.fragpipe.params.ThisAppProps;
import org.nesvilab.fragpipe.process.ProcessDescription;
import org.nesvilab.fragpipe.process.ProcessDescription.Builder;
import org.nesvilab.fragpipe.process.ProcessManager;
import org.nesvilab.fragpipe.process.RunProgress;
import org.nesvilab.fragpipe.process.RunToken;
import org.nesvilab.fragpipe.process.RunnableDescription;
import org.nesvilab.fragpipe.tabs.*;
import org.nesvilab.fragpipe.tabs.TabWorkflow.InputDataType;
import org.nesvilab.fragpipe.tools.DiaQuantification;
import org.nesvilab.fragpipe.tools.dbsplit.DbSplit2;
import org.nesvilab.fragpipe.tools.diann.DiannPanel;
import org.nesvilab.fragpipe.tools.diann.FragReporterPanel;
import org.nesvilab.fragpipe.tools.diatracer.DiaTracerOutput;
import org.nesvilab.fragpipe.tools.diatracer.DiaTracerPanel;
import org.nesvilab.fragpipe.tools.fpopreporter.FpopReporterPanel;
import org.nesvilab.fragpipe.tools.fpopreporter.FpopReporterParams;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetSearch;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetsCheck;
import org.nesvilab.fragpipe.tools.fragger.Mod;
import org.nesvilab.fragpipe.tools.fragger.MsfraggerParams;
import org.nesvilab.fragpipe.tools.fragviz.FragVizAnnotateParams;
import org.nesvilab.fragpipe.tools.fragviz.FragVizSummary;
import org.nesvilab.fragpipe.tools.ionquant.QuantPanelLabelfree;
import org.nesvilab.fragpipe.tools.mbg.MBGPanel;
import org.nesvilab.fragpipe.tools.glycoreporter.GlycoReporterPanel;
import org.nesvilab.fragpipe.tools.glycoreporter.GlycoReporterParams;
import org.nesvilab.fragpipe.tools.msbooster.MSBoosterPanel;
import org.nesvilab.fragpipe.tools.msbooster.MSBoosterSettings;
import org.nesvilab.fragpipe.tools.opair.OPairPanel;
import org.nesvilab.fragpipe.tools.opair.OPairParams;
import org.nesvilab.fragpipe.tools.pepproph.PepProphPanel;
import org.nesvilab.fragpipe.tools.percolator.PercolatorPanel;
import org.nesvilab.fragpipe.tools.philosopher.GroupFdr;
import org.nesvilab.fragpipe.tools.philosopher.ReportPanel;
import org.nesvilab.fragpipe.tools.protproph.ProtProphPanel;
import org.nesvilab.fragpipe.tools.ptmprophetrs.PtmProphetRsPanel;
import org.nesvilab.fragpipe.tools.glycoshepherd.GlycoShepherdPanel;
import org.nesvilab.fragpipe.tools.ptmshepherd.PtmshepherdPanel;
import org.nesvilab.fragpipe.tools.fragdia.FragDia;
import org.nesvilab.fragpipe.tools.fragdia.FragDiaPanel;
import org.nesvilab.fragpipe.tools.fragspeclib.FragSpecLibPanel;
import org.nesvilab.fragpipe.tools.skyline.Skyline;
import org.nesvilab.fragpipe.tools.skyline.SkylinePanel;
import org.nesvilab.fragpipe.tools.tmtintegrator.QuantLabel;
import org.nesvilab.fragpipe.tools.tmtintegrator.TmtiPanel;
import org.nesvilab.fragpipe.tools.denovo.DeNovoPanel;
import org.nesvilab.fragpipe.tools.denovo.FragNovoLocal;
import org.nesvilab.fragpipe.tools.fragcast.FragCast;
import org.nesvilab.fragpipe.tools.transferlearning.PredSpecLibPanel;
import org.nesvilab.fragpipe.tools.transferlearning.PredictionServerPanel;
import org.nesvilab.fragpipe.tools.transferlearning.TransferLearningPanel;
import org.nesvilab.fragpipe.tools.umpire.UmpirePanel;
import org.nesvilab.fragpipe.tools.umpire.UmpireParams;
import org.nesvilab.fragpipe.util.BatchRun;
import org.nesvilab.fragpipe.util.ExtendedAAFastaEdit;
import org.nesvilab.fragpipe.util.JobFiles;
import org.nesvilab.fragpipe.util.LocaleCheck;
import org.nesvilab.fragpipe.util.RunTempFiles;
import org.nesvilab.fragpipe.util.SDRFtable;
import org.nesvilab.fragpipe.util.HeadlessLogAppender;
import org.nesvilab.fragpipe.util.StreamingLogWriter;
import org.nesvilab.utils.*;
import org.nesvilab.utils.swing.Dialogs;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.TextConsole;
import org.nesvilab.utils.swing.UiText;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import javax.swing.*;
import java.io.BufferedReader;
import java.io.BufferedWriter;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.lang.reflect.InvocationTargetException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.InvalidPathException;
import java.nio.file.LinkOption;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.nio.file.attribute.FileTime;
import java.text.DecimalFormat;
import java.util.*;
import java.util.Map.Entry;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import static org.nesvilab.fragpipe.FragPipeMain.PHILOSOPHER_VERSION;
import static org.nesvilab.fragpipe.Fragpipe.philosopherBinPath;
import static org.nesvilab.fragpipe.Version.PROGRAM_TITLE;
import static org.nesvilab.fragpipe.messages.MessagePrintToConsole.toConsole;
import static org.nesvilab.fragpipe.tabs.TabDatabase.databaseSizeLimit;
import static org.nesvilab.fragpipe.tabs.TabWorkflow.manifestExt;
import static org.nesvilab.fragpipe.tabs.TabWorkflow.workflowExt;
import static org.nesvilab.utils.FileDelete.deleteFileOrFolder;
import static org.nesvilab.utils.SwingUtils.wrapInScrollForDialog;

public class FragpipeRun {

  private static final Logger log = LoggerFactory.getLogger(FragpipeRun.class);
  /** The warning a run with MGF input files shows, until its check box ({@link #MGF_WARNING_CHECK}) is ticked once. */
  static final String MGF_WARNING = "The list of input files contains MGF entries.\n"
      + "MSFragger has limited MGF support (ProteoWizard output is OK).\n"
      + "The search might fail unexpectedly with errors.\n"
      + "Please consider converting files to mzML/mzXML with ProteoWizard.";
  static final String MGF_WARNING_CHECK = "Do not show this message again.";

  /** The message of the MGF warning: {@link #MGF_WARNING}, a line to a sentence, then {@code dontShowAgain} under it. */
  static JPanel createMgfWarning(JCheckBox dontShowAgain) {
    final FormGroup g = new FormGroup(1);
    g.span(Dialogs.message(MGF_WARNING.replace("\n", "<br>")), false);
    g.unrel().span(dontShowAgain, false);
    return g;
  }

  /** The bundled tools found by a version pattern. A run warns about any that tools/ holds more than one version of. */
  static final List<String> VERSIONED_TOOLS = Arrays.asList(CmdMSBooster.JAR_MSBOOSTER_NAME,
      UmpireParams.JAR_UMPIRESE_NAME, CmdPtmshepherd.JAR_SHEPHERD_NAME,
      CmdTmtIntegrator.JAR_NAME, CmdGlycoShepherd.JAR_GLYCOSHEPHERD_NAME,
      CmdGlycoReporter.JAR_NAME, CmdFpopReporter.JAR_NAME, CmdFragReporter.JAR,
      DbSplit2.DBSPLIT_JAR_NAME, CmdMBGMatch.JAR_MBG_NAME,
      CmdDeNovo.JAR_FRAGNOVO_CLIENT);
  private FragpipeRun() {
  }

  public static int run(MessageRun m) {
    final TabWorkflow tabWorkflow = Bus.getStickyEvent(TabWorkflow.class);
    if (tabWorkflow == null) {
      throw new IllegalStateException("TabWorkflow has not been posted to the bus");
    }

    // Update the number of threads before running everything.
    ProcessManager processManager = Bus.getStickyEvent(ProcessManager.class);
    if (processManager == null) {
      throw new IllegalStateException("ProcessManager has not been posted to the bus");
    }
    processManager.setThreads(tabWorkflow.getThreads());

    log.debug("Started main FragpipeRun.run() method");
    Thread.setDefaultUncaughtExceptionHandler(Fragpipe::uncaughtExceptionHandler);

    final TabRun tabRun = Bus.getStickyEvent(TabRun.class);
    if (tabRun == null) {
      throw new IllegalStateException("TabRun has not been posted to the bus");
    }

    final RunToken runToken = processManager.tryBeginRun(tabRun.console);
    if (runToken == null) {
      return 1; // another run is live; said so on the console
    }
    Bus.post(new MessageSaveCache());
    Bus.post(new MessageClearConsole());
    Bus.post(new MessageRunButtonEnabled(false));

    boolean runConfigurationDone = false;

    try {
      final boolean isDryRun = m.isDryRun;
      // as set when Run was pressed
      final boolean deleteTempFiles = tabRun.isDeleteTempFiles();
      final boolean saveSdrf = tabRun.isSaveSDRF();
      final SDRFtable.SDRFtypes sdrfType = tabRun.getSDRFtype();
      final boolean writeSubMzml = tabRun.isWriteSubMzml();
      // Every run writes the summary report once the finalizer has saved the run's log, which it
      // reads, so it is no step of the graph; its FragViz binary is found here, before anything runs,
      // as a step's tool would be. A run without it runs on, and says at its end that it wrote none.
      final Path summaryBinary = isDryRun ? null : FragVizSummary.locate();
      // the glycan types the summary report is given, as set when Run was pressed
      final String summaryGlycanTypes = summaryBinary == null ? null : fragVizGlycanTypes();

      // FragPipe's external tools rely on '.' as the decimal separator.
      final String localeError = LocaleCheck.validateDecimalSeparator();
      if (localeError != null) {
        if (Fragpipe.headless) {
          log.error(localeError.replace("\n", " "));
        } else {
          JOptionPane.showMessageDialog(tabRun, localeError, "Invalid regional settings", JOptionPane.ERROR_MESSAGE);
        }
        return 1;
      }

      final TabMsfragger tabMsf = Fragpipe.getStickyStrict(TabMsfragger.class);
      final PercolatorPanel percolatorPanel = Fragpipe.getStickyStrict(PercolatorPanel.class);
      final PepProphPanel peptideProphetPanel = Fragpipe.getStickyStrict(PepProphPanel.class);
      if (percolatorPanel.isRun() && (!tabMsf.getOutputType().valueInParamsFile().toLowerCase().contains("pin") || !tabMsf.getOutputType().valueInParamsFile().toLowerCase().contains("pepxml"))) {
        if (Fragpipe.headless) {
          log.error("Percolator was enabled but MSFragger's output formats did not contain pin or pepXML.");
        } else {
          JOptionPane.showMessageDialog(tabRun, "Percolator was enabled but MSFragger's output formats did not contain pin or pepXML.", "Errors", JOptionPane.ERROR_MESSAGE);
        }
        return 1;
      }
      if (peptideProphetPanel.isRun() && !tabMsf.getOutputType().valueInParamsFile().toLowerCase().contains("pepxml")) {
        if (Fragpipe.headless) {
          log.error("PeptideProphet was enabled but MSFragger's output formats did not contain pepXML.");
        } else {
          JOptionPane.showMessageDialog(tabRun, "PeptideProphet was enabled but MSFragger's output formats did not contain pepXML.", "Errors", JOptionPane.ERROR_MESSAGE);
        }
        return 1;
      }
      if (!checkTmtMassSearched(tabRun, tabMsf)) {
        log.debug("checkTmtMassSearched() failed");
        return 1;
      }

      // workdir
      String wdStr = tabRun.getWorkdirText();
      Fragpipe.propsVarSet(ThisAppProps.PROP_FILE_OUT, wdStr);
      final Path wd = validateWd(tabRun, wdStr);
      if (wd == null) {
        log.debug("validateWd() failed");
        return 1;
      }
      if (runToken.isCancelled()) {
        return 1;
      }
      runToken.setWorkDir(wd); // where Stop saves the log: not the field, which may change meanwhile

      // A resumed run skips the steps the run before it in this folder finished, as it recorded them.
      final List<RunProgress.Step> recordedSteps;
      if (m.resume) {
        try {
          recordedSteps = RunProgress.read(wd);
        } catch (IOException | RuntimeException e) {
          final String problem = "Cannot resume the run: could not read which steps finished from " + RunProgress.file(wd) + ": " + e.getMessage();
          if (Fragpipe.headless) {
            log.error(problem);
          } else {
            JOptionPane.showMessageDialog(tabRun, problem, "Cannot resume", JOptionPane.ERROR_MESSAGE);
          }
          return 1;
        }
      } else {
        recordedSteps = Collections.emptyList();
      }

      if (!isDryRun) {
        Path preparedWd = prepareWd(tabRun, wd, tabWorkflow);
        if (preparedWd == null) {
          log.debug("prepareWd() failed");
          return 1;
        }
        if (runToken.isCancelled()) {
          return 1; // before deleting anything in the output dir
        }

        // In headless mode, stream the console log to disk incrementally so it is never lost (a
        // SIGKILL / crash / power loss can no longer wipe out the whole log) and so the shutdown
        // hook can flush+close without touching the console monitor (see Fragpipe.headless()).
        // The notes on the tools folder and the loaded workflow (Fragpipe.runNotes) wait for the log: the console
        // was cleared when the run started, and the log takes only what is printed after it opened.
        // What the run logs, which goes to stdout, goes into the log as well, from what it logged before the log
        // opened on: a check below that stops the run says why only with log.error.
        if (Fragpipe.headless) {
          try {
            Path logPath = preparedWd.resolve("log_" + org.nesvilab.utils.TimeUtils.dateTimeNoSpaces() + ".txt");
            Fragpipe.streamingLog = startConsoleLog(logPath, tabRun.console,
                "Headless log is being written live to: " + logPath + "  (use `tail -f` to follow)", Fragpipe.runNotes());
            HeadlessLogAppender.openLog(HeadlessLogAppender.consoleSink(tabRun.console, Fragpipe.COLOR_RED));
          } catch (Exception e) {
            log.error("Could not open streaming log writer", e);   // fall through; run continues
          }
        } else {
          // the GUI saves its log from the console when the run ends
          Fragpipe.runNotes().forEach(note -> toConsole(note, tabRun.console));
        }
      } else {
        // a dry run opens no log: what it prints is all there is
        Fragpipe.runNotes().forEach(note -> toConsole(note, tabRun.console));
      }

      // check input LCMS files
      final Map<String, LcmsFileGroup> lcmsFileGroups = tabWorkflow.getLcmsFileGroups();
      if (lcmsFileGroups == null) {
        log.debug("checkInputLcmsFiles1() failed");
        return 1;
      }
      final List<InputLcmsFile> inputLcmsFiles = checkInputLcmsFiles2(tabRun, lcmsFileGroups);
      if (inputLcmsFiles == null) {
        log.debug("checkInputLcmsFiles2() failed");
        return 1;
      }
      if (Fragpipe.headless && inputLcmsFiles.isEmpty()) {
        // not an error: a workflow that reads no LC-MS files, such as MSFragger's digestion only, runs without them
        toConsole(Fragpipe.COLOR_RED, "WARNING: The manifest " + Fragpipe.manifestFile + " lists no LC-MS files.", true, tabRun.console);
      }

      if (!checkBrukerDotDWalShm(tabRun, inputLcmsFiles, runToken)) {
        log.debug("checkBrukerDotDWalShm() aborted by user");
        return 1;
      }

      final Path jarPath = FragpipeLocations.get().getJarPath();
      if (jarPath == null) {
        if (Fragpipe.headless) {
          log.error("Could not get the URI of the currently running jar");
        } else {
          JOptionPane.showMessageDialog(tabRun, "Could not get the URI of the currently running jar", "Errors", JOptionPane.ERROR_MESSAGE);
        }
        return 1;
      }

      // check fasta file
      NoteConfigDatabase configDb = Bus.getStickyEvent(NoteConfigDatabase.class);
      if (configDb == null) {
        throw new IllegalStateException("NoteConfigDatabase has not been posted to the bus");
      }

      // A missing or unusable FASTA is let through here: some tools, such as FragNovo, run without
      // one. configureTaskGraph() reports it once it knows which tools will run.
      final String fastaPath = FastaRequirement.usableFastaPath(configDb);

      if (fastaPath != null && !configDb.isBigDatabase && tabMsf.getNumDbSlices() > configDb.numEntries) {
        if (Fragpipe.headless) {
          log.error("Number of split database is larger than total proteins.");
        } else {
          JOptionPane.showMessageDialog(tabRun, "Number of split database is larger than total proteins.", "Errors", JOptionPane.ERROR_MESSAGE);
        }
        return 1;
      }

      final DiannPanel diannPanel = Bus.getStickyEvent(DiannPanel.class);
      final FragReporterPanel fragReporterPanelSticky = Bus.getStickyEvent(FragReporterPanel.class);
      final boolean skipQuant = fragReporterPanelSticky != null && fragReporterPanelSticky.isSkipQuant();

      // Warn when DIA quantification is on but no input file can reach it. Read from the box the
      // user checked, not from isRun(): the DIA panel of the Quant tab greys out
      // in exactly this case, and isRun() is then false for both engines.
      final DiaQuantification diaQuantSticky = Bus.getStickyEvent(DiaQuantification.class);
      final String diaQuantWarning = diaQuantDataTypeWarning(
          diaQuantSticky != null && diaQuantSticky.getCheckRun().isSelected(),
          inputLcmsFiles.stream().map(InputLcmsFile::getDataType).collect(Collectors.toList()));
      if (diaQuantWarning != null) {
        if (Fragpipe.headless) {
          toConsole(Fragpipe.COLOR_RED, "WARNING: " + diaQuantWarning.replace("\n", " "), true, tabRun.console);
        } else {
          int confirm = JOptionPane.showConfirmDialog(tabRun, diaQuantWarning + "\n\nDo you want to continue anyway?",
              "DIA analysis data type check", JOptionPane.YES_NO_OPTION, JOptionPane.WARNING_MESSAGE);
          if (confirm != JOptionPane.YES_OPTION) {
            return 1;
          }
        }
      }

      // FragPipe does not include DIA-NN: a run that would start it stops here without a usable DIA-NN
      // executable, before the questions below about DIA-NN's settings.
      final String diannRefusal = diannNotSetRefusal(diannPanel != null && diannPanel.isRun(), skipQuant,
          inputLcmsFiles.stream().map(InputLcmsFile::getDataType).collect(Collectors.toList()),
          Bus.getStickyEvent(NoteConfigDiann.class), Fragpipe.headless);
      if (diannRefusal != null) {
        if (Fragpipe.headless) {
          log.error(diannRefusal);
        } else {
          JOptionPane.showMessageDialog(tabRun, diannRefusal, "DIA-NN not set", JOptionPane.ERROR_MESSAGE);
        }
        return 1;
      }

      // FragDIA, FragNovo and FragCast are greyed out where they cannot be used, but a workflow or the UI cache can
      // still turn on a step that runs one: such a run stops here, before anything runs. Read from the boxes the
      // user checked rather than from isRun(), which a greyed-out box can turn off on the way, so the step would be
      // left out without a word. De novo sequencing on the server starts FragNovo here only for some steps.
      final DeNovoPanel deNovoSticky = Bus.getStickyEvent(DeNovoPanel.class);
      final ReportPanel reportSticky = Bus.getStickyEvent(ReportPanel.class);
      final String engineRefusal = engineRefusal(
          fragDiaRefusal(diaQuantSticky != null && diaQuantSticky.getCheckRun().isSelected()
                  && Bus.getStickyEvent(FragDiaPanel.class) != null
                  && Bus.getStickyEvent(FragDiaPanel.class).getCheckRun().isSelected(),
              inputLcmsFiles.stream().map(InputLcmsFile::getDataType).collect(Collectors.toList()),
              Bus.getStickyEvent(NoteConfigFragDia.class), Fragpipe.headless),
          fragNovoRefusal(deNovoSticky != null && deNovoSticky.isRunSelected(),
              deNovoSticky == null || deNovoSticky.isLocalMode(),
              deNovoSticky == null ? Collections.emptyList() : CmdDeNovo.serverRunLocalSteps(deNovoSticky.getSource(),
                  fastaPath != null, CmdDeNovoMerge.runs(true, deNovoSticky.isMergePsmSelected(),
                      deNovoSticky.getSource(), reportSticky != null && reportSticky.isRun())),
              Bus.getStickyEvent(NoteConfigFragNovo.class), Fragpipe.headless),
          fragCastRefusal(msBoosterFragCastModel(Bus.getStickyEvent(MSBoosterPanel.class), CmdMSBooster.hasIonMobility(
                  inputLcmsFiles.stream().map(InputLcmsFile::getPath).collect(Collectors.toList()))),
              Bus.getStickyEvent(TransferLearningPanel.class) != null
                  && Bus.getStickyEvent(TransferLearningPanel.class).isRunSelected(),
              Bus.getStickyEvent(PredSpecLibPanel.class) != null
                  && Bus.getStickyEvent(PredSpecLibPanel.class).isRunSelected(),
              Bus.getStickyEvent(PredictionServerPanel.class) == null
                  || Bus.getStickyEvent(PredictionServerPanel.class).isLocalBackend(),
              Bus.getStickyEvent(NoteConfigFragCast.class), Edition.CURRENT, Fragpipe.headless));
      if (engineRefusal != null) {
        if (Fragpipe.headless) {
          log.error(engineRefusal);
        } else {
          JOptionPane.showMessageDialog(tabRun, engineRefusal, "Engine cannot be used", JOptionPane.ERROR_MESSAGE);
        }
        return 1;
      }

      // The spinner keeps any site probability a workflow edited by hand loads, but FragCast and the
      // transfer learning filter take one from 0 to 1: a run that trains stops here.
      final TransferLearningPanel transferLearningSticky = Bus.getStickyEvent(TransferLearningPanel.class);
      final String siteProbRefusal = transferLearningSticky == null || !transferLearningSticky.isRun() ? null
          : TransferLearningPanel.minSiteProbRefusal(transferLearningSticky.getMinSiteProb(), Fragpipe.headless);
      if (siteProbRefusal != null) {
        if (Fragpipe.headless) {
          log.error(siteProbRefusal);
        } else {
          JOptionPane.showMessageDialog(tabRun, siteProbRefusal, "Invalid site probability", JOptionPane.ERROR_MESSAGE);
        }
        return 1;
      }

      // Check MBR and redo protein inference settings when using a user-specified or predicted library
      // Skipped without a FASTA: if DIA-NN does run, the run stops at the FASTA check anyway.
      if (fastaPath != null && diannPanel != null && diannPanel.isRun() && !skipQuant) {
        final String libraryPath = diannPanel.getLibraryPath();
        final PredSpecLibPanel predSpecLibPanel = Bus.getStickyEvent(PredSpecLibPanel.class);
        final boolean hasUserLibrary = libraryPath != null && !libraryPath.isEmpty();
        final boolean hasPredictedLibrary = predSpecLibPanel != null && predSpecLibPanel.isRun();

        if (hasUserLibrary || hasPredictedLibrary) {
          final boolean mbrChecked = diannPanel.useMbr();
          final boolean redoProteinInferenceChecked = diannPanel.redoProteinInference();

          if (!mbrChecked || !redoProteinInferenceChecked) {
            final String librarySource = hasUserLibrary ? "a user-specified spectral library" : "a predicted spectral library";
            final List<String> uncheckedOptions = new ArrayList<>();
            if (!mbrChecked) {
              uncheckedOptions.add("MBR");
            }
            if (!redoProteinInferenceChecked) {
              uncheckedOptions.add("Redo protein inference");
            }
            final String warningMessage = "You are using " + librarySource + ", but " + String.join(" and ", uncheckedOptions)
                + " in the DIA panel of the Quant tab "
                + (uncheckedOptions.size() == 1 ? "is" : "are") + " not enabled.\n\n"
                + "It is recommended to enable " + (uncheckedOptions.size() == 1 ? "it" : "them") + " for better results.\n\n"
                + "Do you want to continue anyway?";

            if (Fragpipe.headless) {
              log.warn(warningMessage.replace("\n", " "));
            } else {
              int confirm = JOptionPane.showConfirmDialog(tabRun, warningMessage, "DIA quantification settings check", JOptionPane.YES_NO_OPTION, JOptionPane.WARNING_MESSAGE);
              if (confirm != JOptionPane.YES_OPTION) {
                return 1;
              }
            }
          }
        }
      }

      // DIA-NN is given a predicted library as it is: with "Keep decoys" on, the decoy entries go in
      // too, and nothing marks them as decoys for DIA-NN, which generates decoys of its own.
      // Skipped without a FASTA, like the check above.
      if (fastaPath != null && diannPanel != null && diannPanel.isRun() && !skipQuant) {
        final PredSpecLibPanel predSpecLibPanel = Bus.getStickyEvent(PredSpecLibPanel.class);
        if (predSpecLibPanel != null && predSpecLibPanel.isKeepDecoys()
            && CmdDiann.searchesPredictedLibrary(predSpecLibPanel.isRun(), diannPanel.getLibraryPath(), diannPanel.isRunPlex())) {
          final String warningMessage = "DIA-NN will search the predicted spectral library"
              + (diannPanel.isRunPlex() ? " (through plexDIA's library_2.tsv, built from it)" : "")
              + ", which keeps decoys: \"Keep decoys\" is checked under Predicted Library in the "
              + "Library Builder tab. DIA-NN is given the decoy entries without being told they are "
              + "decoys, and it generates decoys of its own.\n\n"
              + "It is recommended to uncheck \"Keep decoys\", or to quantify with FragDIA, whose "
              + "\"Use library decoys\" uses them for the FDR.\n\n"
              + "Do you want to continue anyway?";
          if (Fragpipe.headless) {
            log.warn(warningMessage.replace("\n", " "));
          } else {
            int confirm = JOptionPane.showConfirmDialog(tabRun, warningMessage, "DIA quantification settings check", JOptionPane.YES_NO_OPTION, JOptionPane.WARNING_MESSAGE);
            if (confirm != JOptionPane.YES_OPTION) {
              return 1;
            }
          }
        }
      }

      final Graph<CmdBase, DefEdge> dag = new DirectedAcyclicGraph<>(DefEdge.class);
      // main call to generate all the process builders
      final Set<String> finishedBefore = recordedSteps.subList(0, RunProgress.firstUnfinished(recordedSteps)).stream()
          .map(s -> s.name).collect(Collectors.toSet());
      if (!configureTaskGraph(tabRun, wd, jarPath, isDryRun, fastaPath, dag, runToken, finishedBefore)) {
        log.debug("createProcessBuilders() failed");
        return 1;
      }

      if (log.isDebugEnabled()) {
        TopologicalOrderIterator<CmdBase, DefEdge> it =
            new TopologicalOrderIterator<>(dag);
        String s = Seq.seq(it)
            .map(cmd -> String.format("Cmd: [%s], IsRun: [%s]", cmd.getCmdName(), cmd.isRun()))
            .toString("\n");
        log.debug("Ordered tasks:\n{}", s);
      }

      // the steps of the run, in the order they run; a resumed run skips the first that finished before
      final List<CmdBase> steps = Seq.seq(new TopologicalOrderIterator<>(dag)).filter(CmdBase::isRun).toList();
      final List<String> stepNames = steps.stream().map(CmdBase::getCmdName).collect(Collectors.toList());
      // ... except a step that left output this run reads and does not find, and every step after it
      final Set<String> runAgain = steps.stream().filter(s -> !s.runAgainReason().isEmpty())
          .map(CmdBase::getCmdName).collect(Collectors.toSet());
      final int skippedSteps = RunProgress.toSkip(recordedSteps, stepNames, runAgain);
      final List<ProcessBuildersDescriptor> pbDescsBuilderDescs = steps.subList(skippedSteps, steps.size()).stream()
          .map(CmdBase::getBuilderDescriptor).collect(Collectors.toList());

      // =========================================================================================================
      toConsole(OsUtils.OsInfo() + "\n" + OsUtils.JavaInfo() + "\n" + Fragpipe.processorInfo() + "\n" + OsUtils.NetCoreInfo() + "\n", tabRun.console);
      toConsole("", tabRun.console);
      toConsole("Version info:\n" + createVersionsString(), tabRun.console);
      toConsole("", tabRun.console);
      final String severalVersions = FragpipeLocations.severalVersionsWarning(FragpipeLocations.get().getDirTools(), VERSIONED_TOOLS);
      if (!severalVersions.isEmpty()) {
        toConsole(Fragpipe.COLOR_RED, severalVersions, true, tabRun.console);
        toConsole("", tabRun.console);
      }
      toConsole("LCMS files:\n" + createLcmsFilesString(lcmsFileGroups), tabRun.console);
      toConsole("", tabRun.console);
      for (CmdDiaTracer cmdDiaTracer : Seq.seq(dag.vertexSet()).ofType(CmdDiaTracer.class)) {
        final String reuseNote = cmdDiaTracer.reuseNote();
        if (!reuseNote.isEmpty()) {
          toConsole(reuseNote, tabRun.console);
        }
      }
      // where the Predicted Library step writes the library it predicts, the file or the folder of
      // a prediction server's chunks that FragDIA or DIA-NN is given
      for (CmdTransferLearning cmdTransferLearning : Seq.seq(dag.vertexSet()).ofType(CmdTransferLearning.class)) {
        if (!cmdTransferLearning.libraryNote().isEmpty()) {
          toConsole(cmdTransferLearning.libraryNote(), tabRun.console);
        }
      }
      // the DIA-Lib files FragDIA's search leaves out, without two-pass or with "Multiplexed DIA" checked
      for (CmdFragDia cmdFragDia : Seq.seq(dag.vertexSet()).ofType(CmdFragDia.class)) {
        if (!cmdFragDia.diaLibNote().isEmpty()) {
          toConsole(cmdFragDia.diaLibNote(), tabRun.console);
        }
      }

      if (runToken.isCancelled()) {
        return 1;
      }

      final TabDatabase tabDatabase = Fragpipe.getStickyStrict(TabDatabase.class);
      // A dry run writes none of them: it would make the output folder (the manifest's write makes its parents) or
      // overwrite the copies an earlier run left there, which record what that run did.
      if (!isDryRun) {
        saveRunFiles(tabRun, tabWorkflow, tabDatabase, wd);
      }

      // Converting process builders descriptors to process builder infos, and the step of each
      final List<ProcessBuilderInfo> pbis = new ArrayList<>();
      final List<Integer> pbiSteps = new ArrayList<>();
      final int[] stepTasks = new int[steps.size()];
      for (int i = skippedSteps; i < steps.size(); i++) {
        final ProcessBuildersDescriptor pbd = pbDescsBuilderDescs.get(i - skippedSteps);
        for (ProcessBuilderInfo pbi : pbd.pbis) {
          pbis.add(PbiBuilder.withDescriptorDefaults(pbi, pbd));
          pbiSteps.add(i);
        }
        stepTasks[i] = pbd.pbis.size();
      }

      if (m.resume) {
        toConsole(Fragpipe.COLOR_RED_DARKEST, resumeNote(recordedSteps, stepNames, skippedSteps), true, tabRun.console);
        for (CmdBase step : steps) {
          if (!step.runAgainReason().isEmpty()) {
            toConsole(Fragpipe.COLOR_RED_DARKEST, step.getCmdName() + " runs again: " + step.runAgainReason() + ".", true, tabRun.console);
          }
        }
        toConsole("", tabRun.console);
      }

      toConsole(String.format(Locale.ROOT, "%d commands to execute:", pbis.size()), tabRun.console);
      for (final ProcessBuilderInfo pbi : pbis) {
        printProcessDescription(pbi, tabRun.console);
      }
      toConsole("~~~~~~~~~~~~~~~~~~~~~~", tabRun.console);
      toConsole("", tabRun.console);

      // execution order
//      String execOrder = Seq.seq(new TopologicalOrderIterator<>(dag)).map(o -> (CmdBase) o)
//          .filter(CmdBase::isRun)
//          .map(cmd -> String.format("Cmd: [%s], WorkDir: [%s]", cmd.getCmdName(), cmd.getWd()))
//          .toString("\n    ");
      toConsole("Execution order:\n", tabRun.console);
      for (int i = 0; i < steps.size(); i++) {
        final CmdBase cmd = steps.get(i);
        toConsole(Fragpipe.COLOR_TOOL, String.format("    Cmd: [%s], ", cmd.getCmdName()), false, tabRun.console);
        toConsole(Fragpipe.COLOR_WORKDIR, String.format("Work dir: [%s]", cmd.getWd()), i >= skippedSteps, tabRun.console);
        if (i < skippedSteps) {
          toConsole(Fragpipe.COLOR_RED_DARKEST, " (finished before: skipped)", true, tabRun.console);
        }
      }

      toConsole("", tabRun.console);
      toConsole("~~~~~~~~~~~~~~~~~~~~~~", tabRun.console);

      // Write top 20 lines of the fasta file to the console. Skipped when the run uses no FASTA.
      List<String> proteinHeaders = new ArrayList<>();
      if (fastaPath != null) {
        toConsole("", tabRun.console);
        toConsole("~~~~~~Sample of " + tabDatabase.getFastaPath() + "~~~~~~~", tabRun.console);
        try {
          Path p = Paths.get(tabDatabase.getFastaPath());
          if (Files.size(p) < databaseSizeLimit) {
            proteinHeaders = Files.lines(p).filter(e -> e.startsWith(">")).sorted().collect(Collectors.toList());
            int gap = proteinHeaders.size() < 21 ? 1 : (proteinHeaders.size() - 1) / 20;    // make sure gap is always at least 1 to prevent an infinite loop
            int idx = 0;
            while (idx < proteinHeaders.size()) {
              toConsole(proteinHeaders.get(idx).trim(), tabRun.console);
              idx += gap;
            }
          } else {
            toConsole("The fasta file " + p.toAbsolutePath() + " is very large.\nSkip printing the head samples.", tabRun.console);
          }
        } catch (Exception e) {
          toConsole("Cannot get the sample of " + tabDatabase.getFastaPath(), tabRun.console);
          toConsole(ExceptionUtils.getStackTrace(e), tabRun.console);
        }
        toConsole("~~~~~~~~~~~~~~~~~~~~~~", tabRun.console);
        toConsole("", tabRun.console);
      }
      if (runToken.isCancelled()) {
        return 1;
      }

      // Write top annotation files to the console.
      final TmtiPanel tmtiPanel = Fragpipe.getStickyStrict(TmtiPanel.class);
      final QuantLabel sdrfLabel = tmtiPanel.isRun() ? tmtiPanel.getSelectedLabel() : null;
      // What the end of the run writes and prints about its settings is read from the GUI now: the
      // settings can be changed for the next run, in the queue, while this one runs.
      final List<InputLcmsFile> sdrfFiles = saveSdrf ? tabWorkflow.getLcmsFiles() : null;
      final TabMsfragger.SdrfSearch sdrfSearch = saveSdrf ? tabMsf.getSdrfSearch() : null;
      final List<Citation> citations = citations();
      if (tmtiPanel.isRun()) {
        toConsole("~~~~~~annotation files~~~~~~~", tabRun.console);
        for (Path p : tmtiPanel.getAnnotations(wd, isDryRun).values()) {
          try {
            toConsole(p.toFile().getCanonicalPath() + ":", tabRun.console);
            Files.lines(p.toFile().getCanonicalFile().toPath()).forEach(e -> toConsole(e.trim(), tabRun.console));
          } catch (Exception e) {
            toConsole("Cannot read " + p.toAbsolutePath(), tabRun.console);
            toConsole(ExceptionUtils.getStackTrace(e), tabRun.console);
          }
        }
        toConsole("~~~~~~~~~~~~~~~~~~~~~~", tabRun.console);
        toConsole("", tabRun.console);
      }

      if (isDryRun) {
        toConsole(Fragpipe.COLOR_RED_DARKEST, "\nIt's a dry-run, not running the commands.\n", true, tabRun.console);
        printReference(citations, tabRun.console);
        return 0;
      }

      // save all the options to output dir
      // saveRuntimeConfig(wd);

      // print all the options to the screen as well
      ByteArrayOutputStream baos = new ByteArrayOutputStream();
      try {
        Fragpipe.propsUi().save(baos);
        toConsole("~~~~~~~~~ fragpipe.config ~~~~~~~~~", tabRun.console);
        toConsole(baos.toString(StandardCharsets.UTF_8.name()), tabRun.console);
        toConsole("~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~", tabRun.console);
      } catch (IOException e) {
        log.error("Could not collect form text representation for printing to console");
      }

      // record the steps as they finish, for a later run to resume this one
      RunProgress recordedProgress = null;
      try {
        recordedProgress = RunProgress.start(wd, stepNames, skippedSteps, stepTasks);
      } catch (IOException e) {
        log.warn("Could not record the steps of the run in {}", RunProgress.file(wd), e);
        toConsole(Fragpipe.COLOR_RED, "Could not write " + RunProgress.file(wd) + ": the run cannot be resumed if it fails. " + e.getMessage(), true, tabRun.console);
      }
      final RunProgress progress = recordedProgress;

      // run everything
      long startTime = System.nanoTime();
      final List<RunnableDescription> toRun = new ArrayList<>();
      final Table<String, String, Float> taskRuntimes = TreeBasedTable.create();
      final Set<String> taskNames = new LinkedHashSet<>();

      for (int pbiIndex = 0; pbiIndex < pbis.size(); pbiIndex++) {
        final ProcessBuilderInfo pbi = pbis.get(pbiIndex);
        final int step = pbiSteps.get(pbiIndex);
        Runnable runnable = ProcessBuilderInfo.toRunnable(pbi, wd, FragpipeRun::printProcessDescription, tabRun.console, false, runToken,
            progress == null ? null : () -> progress.taskFinished(step));
        ProcessDescription.Builder b = new ProcessDescription.Builder().setName(pbi.name);
        if (pbi.pb.directory() != null) {
          b.setWorkDir(pbi.pb.directory().toString());
        }
        if (pbi.pb.command() != null && !pbi.pb.command().isEmpty()) {
          b.setCommand(String.join(" ", pbi.pb.command()));
        }
        
        Runnable timedRunnable = () -> {
          long taskStartTime = System.nanoTime();
          try {
            runnable.run();
          } finally {
            long taskEndTime = System.nanoTime();
            float durationMinutes = (taskEndTime - taskStartTime) / 60_000_000_000.0f;
            // the tasks of a parallel group end on threads of their own
            synchronized (taskRuntimes) {
              if (pbi.parallelGroup == null || pbi.parallelGroup.equals(ProcessBuilderInfo.GROUP_SEQUENTIAL)) {
                Float t = taskRuntimes.get(pbi.name, ProcessBuilderInfo.GROUP_SEQUENTIAL);
                if (t == null) {
                  t = 0f;
                }
                t += durationMinutes;
                taskRuntimes.put(pbi.name, ProcessBuilderInfo.GROUP_SEQUENTIAL, t);
                taskNames.add(pbi.name);
              } else {
                Float t = taskRuntimes.get(pbi.name, pbi.parallelGroup);
                if (t == null) {
                  t = 0f;
                }
                t = Math.max(t, durationMinutes);
                taskRuntimes.put(pbi.name, pbi.parallelGroup, t);
                taskNames.add(pbi.name);
              }
            }
          }
        };
        
        toRun.add(new RunnableDescription(b.create(), timedRunnable, pbi.parallelGroup, pbi));
      }

      // add finalizer process
      List<String> finalProteinHeaders = proteinHeaders;
      final Runnable finalizerRun = () -> {
        long finalizerStartTime = System.nanoTime();

        // What the tools leave behind: always the temp files, and with "Delete temp files" ticked the pepXML, pin
        // and per-run .tsv files too (RunTempFiles). All are found before any is deleted, as a whole .meta folder
        // goes at once.
        try {
          final List<Path> tempFiles = RunTempFiles.find(wd,
              inputLcmsFiles.stream().map(InputLcmsFile::getPath).collect(Collectors.toList()),
              deleteTempFiles, runToken::isCancelled);
          if (!tempFiles.isEmpty() && !runToken.isCancelled()) {
            toConsole(Fragpipe.COLOR_TOOL, "\nDelete temp files", true, tabRun.console);
          }
          for (Path path : tempFiles) {
            if (runToken.isCancelled()) {
              break;
            }
            toConsole(Fragpipe.COLOR_TOOL, "Delete ", false, tabRun.console);
            toConsole(Fragpipe.COLOR_BLACK, path.toString(), true, tabRun.console);
            try {
              deleteFileOrFolder(path);
            } catch (Exception ex) {
              log.debug("Could not delete {}", path, ex);
            }
            // deleteFileOrFolder stops at a file it cannot delete without saying so
            if (Files.exists(path, LinkOption.NOFOLLOW_LINKS)) {
              toConsole(Fragpipe.COLOR_RED, "Could not delete " + path + ". It won't affect the result.", true, tabRun.console);
            }
          }
        } catch (Exception ex) {
          toConsole(Fragpipe.COLOR_RED, ExceptionUtils.getStackTrace(ex), true, tabRun.console);
        }
        if (runToken.isCancelled()) {
          return; // stopped: Stop has re-enabled Run already
        }

        // save SDRF after run to be able to check MSFragger optimized params from log
        if (saveSdrf) {
          Path sdrfPath = wd.resolve("sdrf.tsv");
          Bus.post(new MessageSDRFsave(sdrfPath, true, sdrfType, sdrfLabel, tabRun.console.getText(), finalProteinHeaders, sdrfFiles, sdrfSearch));
        }

        if (writeSubMzml) { // write sub workflow and manifest files for the second-pass
          try {
            Float newFragmentMassTolerance = null;
            Integer newUseTopNPeaks = null;
            Float newMinimumRatio = null;
            Integer newIntensityTransform = null;
            Integer newRemovePrecursorPeak = null;
            Integer newMaxFragmentCharge = null;
            Float newPrecursorTrueTolerance = null;

            final String text = org.nesvilab.fragpipe.util.StreamingLogWriter.collapseProgressLines(tabRun.console.getText());
            Matcher matcher = Pattern.compile("New fragment_mass_tolerance = ([\\d.]+) PPM").matcher(text);
            if (matcher.find()) {
              newFragmentMassTolerance = Float.parseFloat(matcher.group(1));
            }

            matcher = Pattern.compile("New use_topN_peaks = (\\d+)").matcher(text);
            if (matcher.find()) {
              newUseTopNPeaks = Integer.parseInt(matcher.group(1));
            }

            matcher = Pattern.compile("New minimum_ratio = ([\\d.]+)").matcher(text);
            if (matcher.find()) {
              newMinimumRatio = Float.parseFloat(matcher.group(1));
            }

            matcher = Pattern.compile("New intensity_transform = (\\d+)").matcher(text);
            if (matcher.find()) {
              newIntensityTransform = Integer.parseInt(matcher.group(1));
            }

            matcher = Pattern.compile("New remove_precursor_peak = (\\d+)").matcher(text);
            if (matcher.find()) {
              newRemovePrecursorPeak = Integer.parseInt(matcher.group(1));
            }

            matcher = Pattern.compile("New max_fragment_charge = (\\d+)").matcher(text);
            if (matcher.find()) {
              newMaxFragmentCharge = Integer.parseInt(matcher.group(1));
            }

            matcher = Pattern.compile("New precursor_true_tolerance = ([\\d.]+) PPM").matcher(text);
            if (matcher.find()) {
              newPrecursorTrueTolerance = Float.parseFloat(matcher.group(1));
            }

            Path workflowFilePath = wd.resolve("fragpipe" + workflowExt);
            Path workflowFileSecondPassPath = wd.resolve("fragpipe-second-pass" + workflowExt);
            if (Files.exists(workflowFilePath) && Files.isRegularFile(workflowFilePath) && Files.isReadable(workflowFilePath)) {
              BufferedReader reader = Files.newBufferedReader(workflowFilePath);
              BufferedWriter writer = Files.newBufferedWriter(workflowFileSecondPassPath);
              String line;
              while ((line = reader.readLine()) != null) {
                line = line.trim();
                if (line.startsWith("tab-run.write_sub_mzml")) {
                  line = "tab-run.write_sub_mzml=false";
                } else if (line.startsWith("percolator.run-percolator")) {
                  line = "percolator.run-percolator=true";
                } else if (line.startsWith("peptide-prophet.run-peptide-prophet")) {
                  line = "peptide-prophet.run-peptide-prophet=false";
                } else if (line.startsWith("phi-report.print-decoys")) {
                  line = "phi-report.print-decoys=false";
                } else if (line.startsWith("msfragger.calibrate_mass")) {
                  line = "msfragger.calibrate_mass=0";
                } else if (newFragmentMassTolerance != null && line.startsWith("msfragger.fragment_mass_tolerance")) {
                  line = "msfragger.fragment_mass_tolerance=" + newFragmentMassTolerance;
                } else if (newFragmentMassTolerance != null && line.startsWith("msfragger.fragment_mass_units")) {
                  line = "msfragger.fragment_mass_units=1";
                } else if (newUseTopNPeaks != null && line.startsWith("msfragger.use_topN_peaks")) {
                  line = "msfragger.use_topN_peaks=" + newUseTopNPeaks;
                } else if (newMinimumRatio != null && line.startsWith("msfragger.minimum_ratio")) {
                  line = "msfragger.minimum_ratio=" + newMinimumRatio;
                } else if (newIntensityTransform != null && line.startsWith("msfragger.intensity_transform")) {
                  line = "msfragger.intensity_transform=" + newIntensityTransform;
                } else if (newRemovePrecursorPeak != null && line.startsWith("msfragger.remove_precursor_peak")) {
                  line = "msfragger.remove_precursor_peak=" + newRemovePrecursorPeak;
                } else if (newMaxFragmentCharge != null && line.startsWith("msfragger.max_fragment_charge")) {
                  line = "msfragger.max_fragment_charge=" + newMaxFragmentCharge;
                } else if (newPrecursorTrueTolerance != null && line.startsWith("msfragger.precursor_true_tolerance")) {
                  line = "msfragger.precursor_true_tolerance=" + newPrecursorTrueTolerance;
                } else if (newPrecursorTrueTolerance != null && line.startsWith("msfragger.precursor_true_units")) {
                  line = "msfragger.precursor_true_units=1";
                } else if (line.startsWith("database.db-path")) {
                  line = "database.db-path=" + FragpipeLocations.get().getDirDatabases().toString().replace("\\", "\\\\");
                } else if (line.startsWith("database.decoy-tag")) {
                  line = "database.decoy-tag=";
                } else if (line.startsWith("workdir=")) {
                  line = "workdir=";
                }
                
                writer.write(line + "\n");
              }
              writer.close();
              reader.close();
            }

            Path manifestFilePath = wd.resolve("fragpipe-files" + manifestExt);
            Path manifestFileSecondPassPath = wd.resolve("fragpipe-files-second-pass" + manifestExt);
            if (Files.exists(manifestFilePath) && Files.isRegularFile(manifestFilePath) && Files.isReadable(manifestFilePath)) {
              BufferedReader reader = Files.newBufferedReader(manifestFilePath);
              BufferedWriter writer = Files.newBufferedWriter(manifestFileSecondPassPath);
              String line;
              while ((line = reader.readLine()) != null) {
                line = line.trim();
                String[] parts = line.split("\t");
                parts[0] = wd.resolve(StringUtils.upToLastDot(Paths.get(parts[0]).getFileName().toString()) + "_sub.mzML").toAbsolutePath().normalize().toString();
                writer.write(String.join("\t", parts) + "\n");
              }
              writer.close();
              reader.close();
            }
          } catch (Exception ex) {
            ex.printStackTrace();
          }
        }
        if (runToken.isCancelled()) {
          return; // stopped: no "ALL JOBS DONE", and no late re-enabling of Run
        }

        printReference(citations, tabRun.console);

        long finalizerEndTime = System.nanoTime();
        float finalizerDuration = (finalizerEndTime - finalizerStartTime) / 60_000_000_000.0f;
        taskRuntimes.put("Finalizer Task", ProcessBuilderInfo.GROUP_SEQUENTIAL, finalizerDuration);
        taskNames.add("Finalizer Task");
        
        // Print task runtimes and total runtime
        toConsole("\nTask Runtimes:", tabRun.console);
        for (String key : taskNames) {
          float total = 0f;
          for (String parallelGroup : taskRuntimes.columnKeySet()) {
            Float t = taskRuntimes.get(key, parallelGroup);
            if (t != null) {
              total += t;
            }
          }
          toConsole(String.format("  %s: %.2f minutes", key, total), tabRun.console);
        }
            
        String totalTime = String.format("%.1f", (System.nanoTime() - startTime) * 1e-9 / 60);
        toConsole(Fragpipe.COLOR_RED_DARKEST, "\n=============================================================ALL JOBS DONE IN " + totalTime + " MINUTES=============================================================", true, tabRun.console);

        // Every result is written, so a Stop from now on stops only the summary report. A Stop that came first
        // saves the log, unless it no longer finds the run running, which ends here: then the run saves it. Such a
        // run writes no report. The report reads the run's log, which ends here; what is printed from now on goes to
        // the end of the same file once the report has ended.
        if (!runToken.markResultsWritten()) {
          if (runToken.claimStoppedLog() && Files.isDirectory(wd)) {
            Bus.post(MessageSaveLog.saveInDir(wd, tabRun.console));
          }
          return;
        }
        final StreamingLogWriter reportLog = holdRunLog(wd, tabRun.console);
        try {
          writeSummaryReport(summaryBinary, wd, summaryGlycanTypes, tabRun.console, runToken);
        } finally {
          releaseRunLog(reportLog, tabRun.console);
        }
        if (runToken.isCancelled()) {
          return; // stopped as it wrote the report: the Stop has ended the run, and Run is enabled
        }

        Bus.post(new MessageRunButtonEnabled(true));
        Bus.post(new MessageRunSucceeded(runToken, tabRun.console)); // the queue starts its next run once this one has ended
      };
      toRun.add(new RunnableDescription(new Builder().setName("Finalizer Task").create(), finalizerRun));

      Bus.post(new MessageStartProcesses(runToken, toRun));

      // =========================================================================================================

      runConfigurationDone = true;
    } finally {
      if (!runConfigurationDone) {
        if (processManager.endRun(runToken)) {
          Bus.post(new MessageRunButtonEnabled(true));
        }
      }
    }
    return 0;
  }

  /**
   * What a resumed run says it does: which steps of the run before it, {@code recorded}, it skips, the
   * first {@code skipped} of its own steps {@code stepNames}, and where it starts.
   */
  static String resumeNote(List<RunProgress.Step> recorded, List<String> stepNames, int skipped) {
    if (recorded.isEmpty()) {
      return "Resuming: no earlier run in this folder recorded its steps (" + RunProgress.FILE_NAME + "), so the run starts from the beginning.";
    }
    if (skipped == 0) {
      return "Resuming: the earlier run in this folder finished none of these steps, so the run starts from the beginning.";
    }
    final String skippedNames = String.join(", ", stepNames.subList(0, skipped));
    if (skipped == stepNames.size()) {
      return "Resuming: the earlier run in this folder finished all " + skipped + " steps (" + skippedNames + "); only the end of the run is done again.";
    }
    return "Resuming: skipping the " + (skipped == 1 ? "step" : skipped + " steps") + " the earlier run in this folder finished (" + skippedNames
        + "); running from step " + (skipped + 1) + " of " + stepNames.size() + ", " + stepNames.get(skipped) + ".";
  }

  /** A work to cite, after what it is cited for, if anything. */
  static final class Citation {
    final String usage;
    final String reference;

    Citation(String usage, String reference) {
      this.usage = usage;
      this.reference = reference;
    }
  }

  private static void printReference(List<Citation> citations, TextConsole console) {
    toConsole(Fragpipe.COLOR_RED_DARKEST, "\nPlease cite:", true, console);
    for (Citation c : citations) {
      if (c.usage != null) {
        toConsole(Fragpipe.COLOR_CMDLINE, c.usage, false, console);
      }
      toConsole(Fragpipe.COLOR_BLACK, c.reference, true, console);
    }
  }

  /**
   * Whether a step that reads diaTracer's output is on: MSFragger searches it, MSBooster rescores
   * with it and the Empirical Library step builds from it. FragDIA and DIA-NN read a .d itself. A
   * panel that is not posted counts as off.
   */
  static boolean isDiaTracerOutputRead(TabMsfragger tabMsf, MSBoosterPanel msBoosterPanel,
      FragSpecLibPanel fragSpecLibPanel) {
    return (tabMsf != null && tabMsf.isRun()) || (msBoosterPanel != null && msBoosterPanel.isRun())
        || (fragSpecLibPanel != null && fragSpecLibPanel.isRun());
  }

  /**
   * The works to cite for the tools the run uses, from the GUI's settings: read as the run is
   * configured, as the settings can be changed for the next run before this one ends.
   */
  static List<Citation> citations() {
    final List<Citation> citations = new ArrayList<>();

    UmpirePanel umpirePanel = Bus.getStickyEvent(UmpirePanel.class);
    TabWorkflow tabWorkflowForReference = Bus.getStickyEvent(TabWorkflow.class);
    if (umpirePanel != null && umpirePanel.isRun()
        && (tabWorkflowForReference == null || !CmdUmpireSe.converted(tabWorkflowForReference.getLcmsFiles()).isEmpty())) {
      citations.add(new Citation("(pseudo-MS/MS generation with DIA-Umpire) ", "DIA-Umpire: comprehensive computational framework for data-independent acquisition proteomics. Nat Methods. 12:258 (2015)"));
    }

    // diaTracer's output is used only when MSFragger, MSBooster or the Empirical Library is on
    // (configureTaskGraph).
    DiaTracerPanel diaTracerPanel = Bus.getStickyEvent(DiaTracerPanel.class);
    if (diaTracerPanel != null && diaTracerPanel.isRun()
        && isDiaTracerOutputRead(Bus.getStickyEvent(TabMsfragger.class), Bus.getStickyEvent(MSBoosterPanel.class),
            Bus.getStickyEvent(FragSpecLibPanel.class))) {
      citations.add(new Citation("(pseudo-MS/MS generation with diaTracer) ", "diaTracer enables spectrum-centric analysis of diaPASEF proteomics data. Nat Commun. 16:95 (2025)"));
    }

    TabMsfragger tabMsfragger = Bus.getStickyEvent(TabMsfragger.class);
    if (tabMsfragger != null && tabMsfragger.isRun()) {
      citations.add(new Citation("(Any searches) ", "MSFragger: ultrafast and comprehensive peptide identification in mass spectrometry–based proteomics. Nat Methods. 14:513 (2017)"));
      citations.add(new Citation("(Any searches) ", "Fast deisotoping algorithm and its implementation in the MSFragger search engine. J Proteome Res. 20:498 (2021)"));
      citations.add(new Citation("(timsTOF ddaPASEF) ", "Fast quantitative analysis of timsTOF PASEF data with MSFragger and IonQuant. Mol Cell Proteomics. 19:1575 (2020)"));
      citations.add(new Citation("(Open search) ", "Identification of modified peptides using localization-aware open search. Nat Commun. 11:4065 (2020)"));
      citations.add(new Citation("(Glyco search) ", "Fast and comprehensive N- and O-glycoproteomics analysis with MSFragger-Glyco. Nat Methods. 17:1125 (2020)"));
      citations.add(new Citation("(Labile search) ", "MSFragger-Labile: A Flexible Method to Improve Labile PTM Analysis in Proteomics. Mol Cell Proteomics. 22:100538 (2023)"));
      citations.add(new Citation("(DDA+ search) ", "MSFragger-DDA+ enhances peptide identification sensitivity with full isolation window search. Nat Commun. 16:3329 (2025)"));
    }

    if (tabMsfragger != null && tabMsfragger.isRun() && tabWorkflowForReference != null
        && removesOpenSearchArtifacts(tabMsfragger.isOpenSearch(), tabMsfragger.isMassOffsetSearch(),
        tabWorkflowForReference.getLcmsFiles(), umpirePanel != null && umpirePanel.isRun())) {
      citations.add(new Citation("(Open search) ", "Crystal-C: A Computational tool for refinement of open search results. J Proteome Res. 19.6:2511 (2020)"));
    }

    MSBoosterPanel msBoosterPanel = Bus.getStickyEvent(MSBoosterPanel.class);
    if (msBoosterPanel != null && msBoosterPanel.isRun()) {
      citations.add(new Citation("(MSBooster) ", "MSBooster: improving peptide identification rates using deep learning-based features. Nat Commun. 14:4539 (2023)"));
    }

    PepProphPanel pepProphPanel = Bus.getStickyEvent(PepProphPanel.class);
    if (pepProphPanel != null && pepProphPanel.isRun()) {
      citations.add(new Citation("(PSM validation with PeptideProphet)", "Empirical statistical model to estimate the accuracy of peptide identifications made by MS/MS and database search. Anal Chem. 74:5383 (2002)"));
    }

    PercolatorPanel percolatorPanel = Bus.getStickyEvent(PercolatorPanel.class);
    if (percolatorPanel != null && percolatorPanel.isRun()) {
      citations.add(new Citation("(PSM validation with Percolator) ", "Semi-supervised learning for peptide identification from shotgun proteomics datasets. Nat Methods. 4:923 (2007)"));
    }

    PtmProphetRsPanel ptmProphetRsPanel = Bus.getStickyEvent(PtmProphetRsPanel.class);
    if (ptmProphetRsPanel != null && ptmProphetRsPanel.isRun()) {
      citations.add(new Citation("(PTM localization with PTMProphet-rs, a Rust port of PTMProphet) ", "Shteynberg DD, et al. PTMProphet: fast and accurate mass modification localization for the trans-proteomic pipeline. J Proteome Res. 18:4262 (2019)"));
    }

    ProtProphPanel protProphPanel = Bus.getStickyEvent(ProtProphPanel.class);
    if (protProphPanel != null && protProphPanel.isRun()) {
      citations.add(new Citation("(Protein inference with ProteinProphet)", "A statistical model for identifying proteins by tandem mass spectrometry. Anal Chem. 75:4646 (2003)"));
    }

    ReportPanel reportPanel = Bus.getStickyEvent(ReportPanel.class);
    if (reportPanel != null && reportPanel.isRun()) {
      citations.add(new Citation("(FDR filtering and reporting) ", "Philosopher: a versatile toolkit for shotgun proteomics data analysis. Nat Methods. 17:869 (2020)"));
    }

    PtmshepherdPanel ptmshepherdPanel = Bus.getStickyEvent(PtmshepherdPanel.class);
    if (ptmshepherdPanel != null && ptmshepherdPanel.isRun()) {
      citations.add(new Citation("(Open search) ", "PTM-Shepherd: analysis and summarization of post-translational and chemical modifications from open search results. Mol Cell Proteomics. 20:100018 (2021)"));
      citations.add(new Citation("(Diagnostic ion mining) ", "Detecting diagnostic features in MS/MS spectra of post-translationally modified peptides. Nat Commun. 14:4132 (2023)"));
    }

    GlycoShepherdPanel glycoShepherdPanel = Bus.getStickyEvent(GlycoShepherdPanel.class);
    if (glycoShepherdPanel != null && glycoShepherdPanel.isRun()) {
      citations.add(new Citation("(Glycan identification and FDR control) ", "Multiattribute glycan identification and FDR control for Glycoproteomics. Mol Cell Proteomics. 21:100205 (2022)"));
    }

    OPairPanel oPairPanel = Bus.getStickyEvent(OPairPanel.class);
    if (oPairPanel != null && oPairPanel.isRun()) {
      citations.add(new Citation("(O-Glycan localization) ", "Quantitative proteome-wide O-glycoproteomics analysis with FragPipe. Anal Bioanal Chem. 417:921 (2025)"));
      citations.add(new Citation(null, "O-Pair Search with MetaMorpheus for O-glycopeptide characterization. Nat Methods. 17:1133 (2020)"));
    }

    QuantPanelLabelfree quantPanelLabelfree = Bus.getStickyEvent(QuantPanelLabelfree.class);
    if (quantPanelLabelfree != null && quantPanelLabelfree.isRunIonQuant()) {
      citations.add(new Citation("(Label-free/isotopic-labeling quantification) ", "IonQuant Enables Accurate and Sensitive Label-Free Quantification With FDR-Controlled Match-Between-Runs. Mol Cell Proteomics. 20:100077 (2021)"));
    }

    TmtiPanel tmtiPanel = Bus.getStickyEvent(TmtiPanel.class);
    if (tmtiPanel != null && tmtiPanel.isRun()) {
      citations.add(new Citation("(Isobaric-labeling quantification) ", "Analysis of isobaric quantitative proteomic data using TMT-Integrator and FragPipe computational platform. Nat Commun. 17:4010 (2026)"));
    }

    FragSpecLibPanel fragSpecLibPanel = Bus.getStickyEvent(FragSpecLibPanel.class);
    DiannPanel diannPanel = Bus.getStickyEvent(DiannPanel.class);
    FragDiaPanel fragDiaPanel = Bus.getStickyEvent(FragDiaPanel.class);

    if ((fragSpecLibPanel != null && fragSpecLibPanel.isRun()) || (diannPanel != null && diannPanel.isRun()) || (fragDiaPanel != null && fragDiaPanel.isRun())) {
      citations.add(new Citation("(Spectral library generation and DIA analysis) ", "Analysis of DIA proteomics data using MSFragger-DIA and FragPipe computational platform. Nat Commun. 14:4154 (2023)"));
    }

    if (diannPanel != null && diannPanel.isRun()) {
      citations.add(new Citation("(DIA quantification with DIA-NN) ", "dia-PASEF data analysis using FragPipe and DIA-NN for deep proteomics of low sample amounts. Nat Commun. 13:3944 (2022)"));
    }

    if (fragDiaPanel != null && fragDiaPanel.isRun()) {
      citations.add(new Citation("(DIA quantification with FragDIA) ", "Analysis of DIA proteomics data using MSFragger-DIA and FragPipe computational platform. Nat Commun. 14:4154 (2023)"));
    }

    FpopReporterPanel fpopPanel = Bus.getStickyEvent(FpopReporterPanel.class);
    if (fpopPanel != null && fpopPanel.isRun()) {
      citations.add(new Citation("(FPOP) ", "Efficient Analysis of Proteome-Wide FPOP Data by FragPipe. Anal Chem. 95:16131 (2023)"));
    }

    SkylinePanel skylinePanel = Bus.getStickyEvent(SkylinePanel.class);
    if (skylinePanel != null && skylinePanel.isRun()) {
      citations.add(new Citation("(Visualization with Skyline) ", "Skyline: an open source document editor for creating and analyzing targeted proteomics experiments. Bioinformatics. 26(7):966 (2010)"));
    }
    return citations;
  }

  /**
   * Whether MSFragger removes open search artifacts with the Crystal-C algorithm, which it does in an
   * open search that is not a mass-offset search, on DDA data. MSFragger gets DDA data from a file typed
   * DDA, from a file DIA-Umpire converts when it runs, and from a .d diaTracer converts.
   */
  static boolean removesOpenSearchArtifacts(boolean openSearch, boolean massOffsetSearch, List<InputLcmsFile> lcmsFiles, boolean umpireRuns) {
    if (!openSearch || massOffsetSearch) {
      return false;
    }
    return lcmsFiles.stream().anyMatch(f -> f.getDataType().contentEquals("DDA")
        || (umpireRuns && CmdUmpireSe.isConverted(f))
        || DiaTracerOutput.isConverted(f));
  }


  /**
   * Saves, in the output folder {@code wd}, the run's manifest (fragpipe-files.fp-manifest), its workflow
   * ({@link #saveRuntimeConfig}) and the job of both (fragpipe.job, {@link #runtimeJob}), in the GUI and headless.
   */
  private static void saveRunFiles(TabRun tabRun, TabWorkflow tabWorkflow, TabDatabase tabDatabase, Path wd) {
    Path pp = wd.resolve("fragpipe-files" + manifestExt);
    Bus.post(new MessageManifestSave(pp, true));

    saveRuntimeConfig(wd);

    // save job to wd with the manifest and workflow files that were just saved
    final TabConfig tabConfig = Fragpipe.getStickyStrict(TabConfig.class);
    final int ramGb = tabWorkflow.getRamGb() > 0 ? tabWorkflow.getRamGb() : OsUtils.getDefaultXmx();
    final int threads = tabWorkflow.getThreads();
    BatchRun job = runtimeJob(wd, pp, tabConfig.uiTextToolsFolder, tabDatabase.getFastaPath(), ramGb, threads);
    ArrayList<BatchRun> jobs = new ArrayList<>();
    jobs.add(job);
    try {
      JobFiles.saveJobsToFile(jobs, wd.resolve("fragpipe.job"));
    } catch (IOException e) {
      if (Fragpipe.headless) {
        log.error("Error saving runtime job to file: {}", e.getMessage());
      } else {
        JOptionPane.showMessageDialog(tabRun, "Error saving runtime job to file: " + e.getMessage(), "Errors", JOptionPane.ERROR_MESSAGE);
      }
    }
  }

  public static void saveRuntimeConfig(Path wd) {
    Bus.post(new MessageSaveUiState(runtimeWorkflowPath(wd)));
  }

  /** The workflow file {@link #saveRuntimeConfig} writes into the output folder {@code wd}. */
  public static Path runtimeWorkflowPath(Path wd) {
    return wd.resolve("fragpipe" + workflowExt);
  }

  /**
   * The job a run saves in its output folder {@code wd} as {@code fragpipe.job}, for the Run tab's
   * queue to run the analysis again. It names the manifest at {@code manifestPath} and the workflow file
   * {@link #saveRuntimeConfig} writes, which are saved in {@code wd} before it, and the tools folder
   * the run found MSFragger, IonQuant and diaTracer in: the one in the Config tab's
   * {@code toolsFolder} field, which holds the installation's tools folder in every edition, in a
   * headless run as well as in the GUI, whatever --config-tools-folder, a workflow or the UI cache
   * says ({@link org.nesvilab.fragpipe.tabs.ToolsFolder#choose ToolsFolder.choose}).
   */
  static BatchRun runtimeJob(Path wd, Path manifestPath, UiText toolsFolder, String fastaPath, int ramGb, int threads) {
    return new BatchRun("runtime-save", runtimeWorkflowPath(wd).toString(), manifestPath.toString(), wd.toString(), toolsFolder.getNonGhostText(), fastaPath, ramGb, threads);
  }

  /**
   * Starts writing what {@code console} prints from now on to the log file {@code logPath}, prints
   * {@code header} to say so, and then the {@code notes}: lines held back until the log was open, so
   * that it has them as well as the console. A run clears its console when it starts, and the log
   * takes nothing printed before it opened. The notes are printed even when the log cannot be opened,
   * before the {@link IOException} is thrown.
   */
  public static StreamingLogWriter startConsoleLog(Path logPath, TextConsole console, String header, List<String> notes) throws IOException {
    try {
      final StreamingLogWriter streamingLog = new StreamingLogWriter(logPath);
      console.setTap(streamingLog::accept);
      toConsole(Fragpipe.COLOR_BLACK, header, true, console);
      return streamingLog;
    } finally {
      notes.forEach(note -> toConsole(note, console));
    }
  }

  /** How long the end of a run waits for the console to print what the run printed, to save its log. */
  static final long LOG_WAIT_SECONDS = 60;

  /**
   * Writes the run's log as the summary report reads it, ending with what the console has printed, and returns the
   * writer that holds what the console prints from now on, until {@link #releaseRunLog} adds it to the end of the
   * same file. A headless run's log is on disk already, written as the run printed it; the GUI saves its log from the
   * console here. Null when there is no log to add to.
   * <p>
   * It is done on the console's queue, once the console has printed every line before and before it prints any that
   * follows, so that no line falls between the saved log and what is held, and a Stop, which interrupts this thread,
   * cannot close the file as it is written. If the console has not printed them in {@link #LOG_WAIT_SECONDS}, nothing
   * is held: a headless run's log goes on as it was written, and the GUI saves its log once the console has.
   */
  static StreamingLogWriter holdRunLog(Path wd, TextConsole console) {
    return BackgroundQueue.callAfterQueued(() -> holdRunLogNow(wd, console), LOG_WAIT_SECONDS, () -> {
      if (Fragpipe.headless) {
        return Fragpipe.streamingLog;
      }
      if (Files.isDirectory(wd)) {
        Bus.post(MessageSaveLog.saveInDir(wd, console));
      }
      return null;
    });
  }

  private static StreamingLogWriter holdRunLogNow(Path wd, TextConsole console) {
    if (Fragpipe.headless) {
      final StreamingLogWriter streamed = Fragpipe.streamingLog;
      if (streamed != null) {
        streamed.hold();
      }
      return streamed;
    }
    final Path logFile;
    try {
      logFile = TabRun.saveLogToFile(console, MessageSaveLog.saveInDir(wd, console).workDir);
    } catch (IllegalArgumentException e) { // the output dir is gone
      log.warn("Could not save the run's log in {}", wd, e);
      return null;
    }
    if (logFile == null) {
      return null;
    }
    try {
      final StreamingLogWriter appended = StreamingLogWriter.appendingTo(logFile);
      appended.hold();
      console.setTap(appended::accept);
      return appended;
    } catch (IOException e) {
      log.warn("Could not reopen the run's log {}: what follows it stays on the console only", logFile, e);
      return null;
    }
  }

  /**
   * Adds what the console printed since {@link #holdRunLog} to the end of the run's log, and closes it: on the
   * console's queue once it has printed the last lines, or on this thread if it has not in {@link #LOG_WAIT_SECONDS}.
   */
  static void releaseRunLog(StreamingLogWriter held, TextConsole console) {
    BackgroundQueue.callAfterQueued(() -> releaseRunLogNow(held, console), LOG_WAIT_SECONDS, () -> releaseRunLogNow(held, console));
    if (Fragpipe.headless) {
      Fragpipe.headlessLogSaved = true;
    }
  }

  private static Void releaseRunLogNow(StreamingLogWriter held, TextConsole console) {
    if (!Fragpipe.headless) {
      console.setTap(null);
    }
    if (held != null) {
      // A Stop interrupts the run's thread, which would close the file as it is written; the log is written all the same.
      final boolean interrupted = Thread.interrupted();
      try {
        held.finish();
      } finally {
        if (interrupted) {
          Thread.currentThread().interrupt();
        }
      }
    }
    return null;
  }

  /**
   * Writes the run's summary report with FragViz ({@link FragVizSummary}), from the saved log and the finished
   * results, or says on the console why it did not: FragViz is not in the tools folder ({@code binary} null), it
   * failed, or Stop was pressed. None of these fails the run.
   */
  private static void writeSummaryReport(Path binary, Path wd, String glycanTypes, TextConsole console, RunToken runToken) {
    if (binary == null) {
      toConsole(Fragpipe.COLOR_RED, "\n" + FragVizSummary.notFoundNote(), true, console);
      return;
    }
    toConsole(Fragpipe.COLOR_TOOL, "\nWriting the summary report", true, console);
    final FileTime before = FragVizSummary.reportTime(wd);
    ProcessBuilderInfo.toRunnable(FragVizSummary.processInfo(binary, wd, glycanTypes), wd, FragpipeRun::printProcessDescription,
        console, false, runToken).run();
    if (runToken.isCancelled()) {
      // FragViz replaces the report whole: a report it wrote has a time of its own, even if Stop came as it ended
      final FileTime after = FragVizSummary.reportTime(wd);
      final boolean written = after != null && !after.equals(before);
      toConsole(Fragpipe.COLOR_RED, written ? FragVizSummary.STOPPED_AFTER_NOTE : FragVizSummary.STOPPED_NOTE, true, console);
    }
  }

  /**
   * The output folder {@code workingDir} names, or null, once a dialog (a log line, headless) has said
   * why it cannot be used: it is empty, not a path, or has whitespace in it.
   */
  public static Path validateWd(JComponent parent, String workingDir) {
    if (StringUtils.isBlank(workingDir)) {
      if (Fragpipe.headless){
        log.error("Output directory can't be left empty.");
      } else {
        JOptionPane.showMessageDialog(parent, "Output directory can't be left empty.\n"
                + "Please select an existing directory for the output.", "Bad output directory path",
            JOptionPane.WARNING_MESSAGE);
      }
      return null;
    }
    Path testWdPath;
    try {
      testWdPath = Paths.get(workingDir);
    } catch (InvalidPathException e) {
      if (Fragpipe.headless){
        log.error("Output directory path is not a valid path: {}", workingDir);
      } else {
        JOptionPane.showMessageDialog(parent, "Output directory path is not a valid path:\n"
                + workingDir + "\n"
                + "Please select a directory for the output.", "Bad output directory path",
            JOptionPane.WARNING_MESSAGE);
      }
      return null;
    }
    Pattern reWhitespace = Pattern.compile("\\s");
    if (reWhitespace.matcher(testWdPath.toString()).find()) {
      if (Fragpipe.headless) {
        log.error("Output directory path contains whitespace characters. Some programs in the pipeline might not work properly in this case. Please change output directory to one without spaces. Path: {}", testWdPath);
      } else {
        JOptionPane.showMessageDialog(parent,
            "Output directory path contains whitespace characters.\n"
                + "Path: " + testWdPath + "\n"
                + "Some programs in the pipeline might not work properly in this case.\n\n"
                + "Please change output directory to one without spaces.",
            "Bad output directory path", JOptionPane.ERROR_MESSAGE);
      }
      return null;
    }
    return testWdPath;
  }

  private static Path prepareWd(JComponent parent, Path wd, TabWorkflow tabWorkflow) {
    if (!Files.exists(wd)) {
      if (Fragpipe.headless){
        log.warn("Output directory doesn't exist. Creating it.");
      } else {
        int confirmCreation = JOptionPane.showConfirmDialog(parent, "Output directory doesn't exist. Create?", "Create output directory?", JOptionPane.OK_CANCEL_OPTION);
        if (JOptionPane.OK_OPTION != confirmCreation) {
          return null;
        }
      }

      try {
        Files.createDirectories(wd);
      } catch (Exception e) {
        // something went not right during creation of directory structure
        if (Fragpipe.headless) {
          log.error("Could not create directory structure. " + e.getMessage());
        } else {
          JOptionPane.showMessageDialog(parent, "Could not create directory structure.\n" + e.getMessage(), "Error", JOptionPane.ERROR_MESSAGE);
        }
        return null;
      }
    } else {
      try (Stream<Path> inWd = Files.list(wd)) {
        if (inWd.findAny().isPresent()) {
          if (Fragpipe.headless) {
            log.warn("The output directory is not empty. Some files might be overwritten in: " + wd);
          } else {
            int confirm = JOptionPane.showConfirmDialog(parent, "The output directory is not empty.\n\n"
                + "Some files might be overwritten in:\n"
                + " > " + wd + "\n\n"
                + "Do you want to proceed?", "Confirmation", JOptionPane.YES_NO_OPTION);
            if (JOptionPane.YES_OPTION != confirm) {
              return null;
            }
          }
        }
      } catch (Exception e) {
        if (Fragpipe.headless) {
          log.error(e.getMessage());
        } else {
          JOptionPane.showMessageDialog(parent, e.getMessage(), "Error", JOptionPane.ERROR_MESSAGE);
        }
        return null;
      }
    }

    // make sure subdirs for experiments are created
    Set<Path> subdirs = tabWorkflow.getLcmsFileGroups().values().stream().map(g -> g.outputDir(wd)).collect(Collectors.toSet());
    for (Path subdir : subdirs) {
      if (!Files.exists(subdir)) {
        try {
          Files.createDirectories(subdir);
        } catch (IOException e) {
          if (Fragpipe.headless) {
            log.error("Could not create directory structure. " + e.getMessage());
          } else {
            JOptionPane.showMessageDialog(parent, "Could not create directory structure.\n" + e.getMessage(), "Error", JOptionPane.ERROR_MESSAGE);
          }
          return null;
        }
      }
    }

    return wd;
  }

  private static List<InputLcmsFile> checkInputLcmsFiles2(JComponent parent,
      Map<String, LcmsFileGroup> lcmsFileGroups) {
    final List<InputLcmsFile> lcmsFilesAll = lcmsFileGroups.values().stream()
        .flatMap(group -> group.lcmsFiles.stream())
        .collect(Collectors.toCollection(ArrayList::new));

    if (!lcmsFilesAll.isEmpty()) {
      // check that all input LCMS files have unique filenames
      Map<String, List<Path>> inputFnMap = new HashMap<>();
      for (LcmsFileGroup group : lcmsFileGroups.values()) {
        for (InputLcmsFile inputLcmsFile : group.lcmsFiles) {
          Path path = inputLcmsFile.getPath();
          String fn = path.getFileName().toString();
          inputFnMap.computeIfAbsent(fn, s -> new LinkedList<>()).add(path);
        }
      }

      // check LCMS files only have one dot in the name
      List<Entry<String, List<Path>>> collect = inputFnMap.entrySet().stream()
          .filter(kv -> kv.getValue().size() > 1).collect(Collectors.toList());
      if (!collect.isEmpty()) {
        final StringBuilder sb = new StringBuilder();
        sb.append("<html>Some input LCMS files have the same name, "
            + "even though located in different folders:\n");
        collect.forEach(kv -> {
          sb.append("\n<html>File Name - <b>").append(kv.getKey()).append("</b>:");
          kv.getValue().forEach(path -> sb.append("\n    - ").append(path.toString()));
          sb.append("\n");
        });
        sb.append("\nFiles might get overwritten and results might be not what's expected.\n"
            + "Consider renaming input files.");

        if (Fragpipe.headless) {
          log.error(sb.toString());
        } else {
          JOptionPane.showMessageDialog(parent, sb.toString(), "Input files with same names", JOptionPane.WARNING_MESSAGE);
        }

        return null;
      }
    }
    return lcmsFilesAll;
  }

  /**
   * Warn if any Bruker .d folder contains stale SQLite WAL/SHM sidecar files
   * (analysis.tdf-wal, analysis.tdf-shm). Opening the .tdf with these present
   * causes SQLite to flush the WAL into the main db, which can truncate or
   * corrupt analysis.tdf when the WAL belongs to a different acquisition
   * (e.g. left over from a partial backup copy).
   */
  private static boolean checkBrukerDotDWalShm(JComponent parent, List<InputLcmsFile> inputLcmsFiles, RunToken runToken) {
    final List<Path> affected = new ArrayList<>();
    for (InputLcmsFile f : inputLcmsFiles) {
      final Path p = f.getPath();
      if (p == null || p.getFileName() == null) {
        continue;
      }
      if (!p.getFileName().toString().toLowerCase().endsWith(".d")) {
        continue;
      }
      if (!Files.isDirectory(p)) {
        continue;
      }
      try (Stream<Path> listing = Files.list(p)) {
        final boolean hasWalOrShm = listing
            .filter(q -> q.getFileName() != null)
            .map(q -> q.getFileName().toString().toLowerCase())
            .anyMatch(n -> n.endsWith(".tdf-wal") || n.endsWith(".tdf-shm"));
        if (hasWalOrShm) {
          affected.add(p);
        }
      } catch (IOException e) {
        log.warn("Could not list contents of .d folder {}", p, e);
      }
    }

    if (runToken.isCancelled()) {
      return false; // listing can be slow: a stopped run asks nothing
    }
    if (affected.isEmpty()) {
      return true;
    }

    final String fileList = affected.stream()
        .map(p -> "- " + p.toString())
        .collect(Collectors.joining("\n"));

    final String plainMsg = "Stale .tdf-wal or .tdf-shm files found in:\n" + fileList + "\n"
        + "The data might have been corrupted.\n"
        + "Continue anyway?";

    if (Fragpipe.headless) {
      log.warn("Stale .tdf-wal/.tdf-shm files in .d folder(s): {}. The data might have been corrupted.",
          affected.stream().map(Path::toString).collect(Collectors.joining(", ")));
      return true;
    }

    final int confirm = JOptionPane.showConfirmDialog(parent, plainMsg,
        "Stale .tdf-wal/.tdf-shm files detected",
        JOptionPane.YES_NO_OPTION, JOptionPane.WARNING_MESSAGE);
    return confirm == JOptionPane.YES_OPTION;
  }

  /**
   * Isobaric quant of TMT 6/10/11/16/18/35 needs the TMT tag mass in the MSFragger search, as a fixed or
   * variable mod, or no TMT-labeled peptide is identified. In the GUI, offers to set it as a fixed mod on K
   * and peptide N-term; in headless mode, stops the run.
   *
   * @return false to stop the run
   */
  private static boolean checkTmtMassSearched(TabRun tabRun, TabMsfragger tabMsf) {
    final TmtiPanel tmtiPanel = Fragpipe.getStickyStrict(TmtiPanel.class);
    if (!tmtiPanel.isRun() || !tabMsf.isRun()) {
      return true;
    }
    final String labelName = tmtiPanel.getSelectedLabel().getName();
    final Float tmtMass = QuantLabel.TMT_SEARCH_MASSES.get(labelName);
    if (tmtMass == null
        || isTmtMassSearched(tmtMass, tabMsf.getFixedModsTable())
        || isTmtMassSearched(tmtMass, tabMsf.getVarModsTable())) {
      return true;
    }

    final String fixedSiteK = MsfraggerParams.ADDON_MAP_NAME2HUMAN.get("K_lysine");
    final String fixedSiteNterm = MsfraggerParams.ADDON_MAP_NAME2HUMAN.get("Nterm_peptide");
    final String problem = String.format("%s is selected in the DDA Isobaric (TMT-Integrator) panel of the Quant tab, "
        + "but the TMT mass (%s) is not a fixed or variable modification in the MSFragger tab. TMT needs to be "
        + "included in the MSFragger search space for TMT-labeled peptides to be identified and quantified.",
        labelName, tmtMass);
    // a variable mod left over from another TMT label would be searched together with the added fixed mods
    final String otherTmtVarMods = otherTmtMassMods(tmtMass, tabMsf.getVarModsTable()).stream()
        .map(mod -> mod.massDelta + " " + mod.sites).collect(Collectors.joining(", "));

    if (Fragpipe.headless) {
      log.error("{} Please update the MSFragger modifications in the workflow, e.g. set {} as a fixed modification on "
              + "K and peptide N-term (the entries '{},{},true,-1' and '{},{},true,-1' of msfragger.table.fix-mods){}, and re-run.",
          problem, tmtMass, tmtMass, fixedSiteK, tmtMass, fixedSiteNterm,
          otherTmtVarMods.isEmpty() ? "" : " and disable the variable modifications with the other TMT mass (" + otherTmtVarMods + ")");
      return false;
    }

    final String[] options = {"Add TMT fixed mods (Recommended)", "Stop run", "Continue anyway"};
    final String msg = String.format("<html><body style='width: 500px'>%s<br/><br/>"
        + "<b>%s</b>: sets %s as a fixed modification on K and peptide N-term in the MSFragger tab, replacing the fixed "
        + "modifications on those sites%s, and stops the run. Click Run again to start it.<br/><br/>"
        + "<b>%s</b>: stops the run so that you can edit the modifications in the MSFragger tab yourself.<br/><br/>"
        + "<b>%s</b>: runs with the current modifications.", problem, options[0], tmtMass,
        otherTmtVarMods.isEmpty() ? "" : ", disables the variable modifications with the other TMT mass (" + otherTmtVarMods + ")",
        options[1], options[2]);
    final int choice = JOptionPane.showOptionDialog(tabRun, msg, "TMT mass not in the MSFragger search",
        JOptionPane.DEFAULT_OPTION, JOptionPane.WARNING_MESSAGE, null, options, options[0]);
    if (choice == 2) {
      return true;
    }
    if (choice == 0) {
      final Runnable addFixedMods = () -> {
        tabMsf.setFixedMod(tmtMass, fixedSiteK, fixedSiteNterm);
        QuantLabel.TMT_SEARCH_MASSES.values().stream().distinct().filter(m -> !m.equals(tmtMass))
            .forEach(m -> tabMsf.disableVarMods(m, QuantLabel.TMT_SEARCH_MASS_TOLERANCE));
      };
      try {
        if (SwingUtilities.isEventDispatchThread()) {
          addFixedMods.run();
        } else {
          SwingUtilities.invokeAndWait(addFixedMods);
        }
      } catch (InterruptedException | InvocationTargetException e) {
        throw new RuntimeException("Could not add the TMT fixed modifications in the MSFragger tab", e);
      }
      toConsole(String.format("Set %s as a fixed modification on K and peptide N-term in the MSFragger tab for %s%s. "
              + "Click Run to start the analysis.", tmtMass, labelName,
          otherTmtVarMods.isEmpty() ? "" : ", and disabled the variable modifications " + otherTmtVarMods), tabRun.console);
    }
    return false;
  }

  /** Whether an enabled mod has the TMT mass, within {@link QuantLabel#TMT_SEARCH_MASS_TOLERANCE}. */
  static boolean isTmtMassSearched(float tmtMass, List<Mod> mods) {
    return mods.stream().anyMatch(mod -> hasTmtMass(mod, tmtMass));
  }

  /** The enabled mods with a TMT mass other than the given one, e.g. the TMT10 mass when TMT16 is selected. */
  static List<Mod> otherTmtMassMods(float tmtMass, List<Mod> mods) {
    return mods.stream()
        .filter(mod -> !hasTmtMass(mod, tmtMass)
            && QuantLabel.TMT_SEARCH_MASSES.values().stream().anyMatch(otherMass -> hasTmtMass(mod, otherMass)))
        .collect(Collectors.toList());
  }

  private static boolean hasTmtMass(Mod mod, float tmtMass) {
    return mod.isEnabled && Math.abs(mod.massDelta - tmtMass) <= QuantLabel.TMT_SEARCH_MASS_TOLERANCE;
  }

  private static String checkFasta(JComponent parent, NoteConfigDatabase configDb) {
    if (configDb == null || configDb.path == null || StringUtils.isBlank(configDb.path.toString())) {
      if (Fragpipe.headless) {
        log.error("FASTA file path is empty or the file is corrupted");
      } else {
        JOptionPane.showMessageDialog(parent, "FASTA file path is empty or the file is corrupted", "Warning", JOptionPane.WARNING_MESSAGE);
      }
      return null;
    }
    final Path existing = PathUtils.existing(configDb.path.toString());
    if (existing == null) {
      if (Fragpipe.headless) {
        log.error(String.format("Could not find fasta file at: %s", configDb.path));
      } else {
        JOptionPane.showMessageDialog(parent, String.format("Could not find fasta file (Database) at:\n%s", configDb.path), "Errors", JOptionPane.ERROR_MESSAGE);
      }
      return null;
    }
    return existing.toString();
  }

  public static String createVersionsString() {

    // N/A without a usable DIA-NN executable set in the Quant tab: FragPipe does not include DIA-NN.
    final NoteConfigDiann noteConfigDiann = Bus.getStickyEvent(NoteConfigDiann.class);
    final String diannVersion = noteConfigDiann != null && noteConfigDiann.isValid() ? noteConfigDiann.version : "N/A";

    DefaultArtifactVersion skylineVersion  = Skyline.getSkylineVersion();
    if (skylineVersion == null) {
      skylineVersion = Skyline.getSkylineDailyVersion();
    }

    StringBuilder sb = new StringBuilder();
    sb.append(Version.PROGRAM_TITLE).append(" version ").append(Version.version()).append("\n");
    sb.append("DIA-Umpire version ").append(FragpipeLocations.versionOf(UmpireParams.JAR_UMPIRESE_NAME)).append("\n");
    sb.append("diaTracer version ").append(NoteConfigDiaTracer.version == null ? "N/A" : NoteConfigDiaTracer.version).append("\n");
    sb.append("MSFragger version ").append(NoteConfigMsfragger.version == null ? "N/A" : NoteConfigMsfragger.version).append("\n");
    sb.append("MSBooster version ").append(FragpipeLocations.versionOf(CmdMSBooster.JAR_MSBOOSTER_NAME)).append("\n");
    sb.append("Percolator version ").append(FragpipeLocations.get().componentVersion(CmdPercolator.COMPONENT)).append("\n");
    sb.append("FragCast version ").append(NoteConfigFragCast.version == null ? "N/A" : NoteConfigFragCast.version).append("\n");
    sb.append("FragDIA version ").append(NoteConfigFragDia.version == null ? "N/A" : NoteConfigFragDia.version).append("\n");
    sb.append("PTMProphet-rs version ").append(FragpipeLocations.get().componentVersion(CmdPtmProphetRs.COMPONENT)).append("\n");
    sb.append("FragMeta version ").append(FragpipeLocations.get().componentVersion(CmdFragMeta.COMPONENT)).append("\n");
    sb.append("FragNovo version ").append(NoteConfigFragNovo.version == null ? "N/A" : NoteConfigFragNovo.version).append("\n");
    sb.append("Philosopher version ").append(PHILOSOPHER_VERSION == null ? "N/A" : PHILOSOPHER_VERSION).append("\n");
    sb.append("PTM-Shepherd version ").append(FragpipeLocations.versionOf(CmdPtmshepherd.JAR_SHEPHERD_NAME)).append("\n");
    sb.append("IonQuant version ").append(NoteConfigIonQuant.version == null ? "N/A" : NoteConfigIonQuant.version).append("\n");
    sb.append("TMT-Integrator version ").append(FragpipeLocations.versionOf(CmdTmtIntegrator.JAR_NAME)).append("\n");
    sb.append("DIA-NN version ").append(diannVersion).append("\n");
    sb.append("Skyline version ").append(skylineVersion == null ? "N/A" : skylineVersion.toString()).append("\n");

    return sb.toString();
  }

  private static String createLcmsFilesString(Map<String, LcmsFileGroup> lcmsFileGroups) {
    StringBuilder sb = new StringBuilder();
    for (Entry<String, LcmsFileGroup> e : lcmsFileGroups.entrySet()) {
      sb.append(String.format(Locale.ROOT, "  Experiment/Group: %s", e.getValue().name))
          .append("\n  (if empirical spectral library generation is enabled, all files will be analyzed together)\n");
      for (InputLcmsFile f : e.getValue().lcmsFiles) {
        sb.append(String.format(Locale.ROOT, "  - %s\t%s", f.getPath().toString(), f.getDataType())).append("\n");
      }
    }
    return sb.toString();
  }

  public synchronized static void printProcessDescription(ProcessBuilderInfo pbi, TextConsole console) {
    if (!StringUtils.isNullOrWhitespace(pbi.name)) {
      toConsole(Fragpipe.COLOR_TOOL, pbi.name, false, console);
    }
    if (pbi.pb.directory() != null) {
      toConsole(Fragpipe.COLOR_WORKDIR, " [Work dir: " + pbi.pb.directory() + "]", false, console);
    }
    toConsole("", true, console);
    
    final String cmd = ProcessBuilderInfo.getMaskedCommand(pbi.pb.command()).stream()
            .map(e -> OsUtils.isUnix() && Pattern.matches(".*\\s.*", e) ? "\"" + e + "\"" : e)
            .collect(Collectors.joining(" "));
    toConsole(Fragpipe.COLOR_CMDLINE, cmd, true, console);
  }

  private static enum DIRECTION {IN, OUT, BOTH}

  private static void addToGraph(Graph<? super CmdBase, DefEdge> graph, CmdBase node, DIRECTION direction,
      CmdBase... deps) {
    if (!graph.containsVertex(node)) {
      graph.addVertex(node);
    }
    for (CmdBase dep : deps) {
      if (!graph.containsVertex(dep)) {
        log.debug("Source node was not present when adding ordering edge, addint it: [{}]", dep);
        graph.addVertex(dep);
      }
      if (!graph.containsEdge(dep, node)) {
        switch (direction) {
          case IN:
            graph.addEdge(dep, node);
            break;
          case OUT:
            graph.addEdge(node, dep);
            break;
          case BOTH:
          default:
            throw new IllegalArgumentException("Direction both not allowed in this code");
        }
      }
    }
  }

  /**
   * The tools after Philosopher's report that read psm.tsv, rewrite it, or read a report built from
   * it, so they run after the FragNovo merge ({@link #addDeNovoMergeToGraph}) and before FragViz's
   * annotation of psm.tsv ({@link #addPsmTsvAnnotationToGraph}). Every command of
   * these classes is ordered, which covers the three IonQuant instances (label-free, MS1 for TMT,
   * isobaric) and both FragReporter ones (DIA, Skyline). iProphet, Abacus, PairScans, AppendFile,
   * MSFragger digest, transfer learning and FragMeta do not open psm.tsv.
   */
  static final Set<Class<? extends CmdBase>> PSM_TSV_READERS = Set.of(
      CmdPtmshepherd.class, CmdGlycoShepherd.class, CmdMBGMatch.class, CmdOPair.class,
      CmdIonquant.class, CmdTmtIntegrator.class,
      CmdFragSpecLib.class, CmdDiann.class, CmdFragDia.class,
      CmdFragReporter.class, // reads report.tsv or the Skyline CSV, both built from psm.tsv
      CmdGlycoReporter.class, CmdFpopReporter.class, CmdSkyline.class,
      CmdWriteSubMzml.class, CmdExportMatchedFragments.class, CmdExtendedAAResultsEdit.class);

  /**
   * Orders the FragNovo merge into psm.tsv ({@link CmdDeNovoMerge}): after FragNovo, whose
   * predictions it reads, and before every command in {@code graph} whose class is in
   * {@link #PSM_TSV_READERS}, since it rewrites psm.tsv in place. The topological order runs a
   * vertex as soon as its predecessors have run, so a reader without an edge here could open
   * psm.tsv before the merge. Call it once the readers are in the graph.
   */
  static void addDeNovoMergeToGraph(Graph<CmdBase, DefEdge> graph, CmdBase cmdDeNovo, CmdBase cmdDeNovoMerge) {
    addToGraph(graph, cmdDeNovoMerge, DIRECTION.IN, cmdDeNovo);
    final List<CmdBase> readers = Seq.seq(graph.vertexSet())
        .filter(cmd -> PSM_TSV_READERS.contains(cmd.getClass()))
        .toList();
    for (CmdBase reader : readers) {
      addToGraph(graph, reader, DIRECTION.IN, cmdDeNovoMerge);
    }
  }

  /**
   * Orders FragViz's annotation of psm.tsv ({@link CmdExportMatchedFragments}) after Philosopher's
   * report and after every other command in {@code graph} whose class is in
   * {@link #PSM_TSV_READERS}, except the restore of extended-AA names, which runs after it. The
   * annotation rewrites psm.tsv in place and appends list-valued columns ({@code ions},
   * {@code ion_mz}, ...) that no other tool reads and some cannot parse: IonQuant's isobaric quant
   * takes every column after Mapped Proteins as a channel intensity. Call it once the readers are
   * in the graph.
   */
  static void addPsmTsvAnnotationToGraph(Graph<CmdBase, DefEdge> graph, CmdBase cmdReport,
      CmdBase cmdAnnotate) {
    addToGraph(graph, cmdAnnotate, DIRECTION.IN, cmdReport);
    addToGraph(graph, cmdAnnotate, DIRECTION.IN, Seq.seq(graph.vertexSet())
        .filter(cmd -> cmd != cmdAnnotate && cmd.getClass() != CmdExtendedAAResultsEdit.class
            && PSM_TSV_READERS.contains(cmd.getClass()))
        .toArray(CmdBase[]::new));
  }

  /**
   * Orders {@code append}, which appends masses to IonQuant's modification mass list ({@link CmdIonquant#MOD_MASS_LIST_FILE},
   * its --modlist): after {@code writer}, the tool that writes those masses, and before each of {@code ionQuants},
   * which read the list. IonQuant fails on a mass in Assigned Modifications that the list lacks.
   */
  static void addModMassListAppendToGraph(Graph<CmdBase, DefEdge> graph, CmdBase append, CmdBase writer,
      CmdBase... ionQuants) {
    addToGraph(graph, append, DIRECTION.IN, writer);
    for (CmdBase ionQuant : ionQuants) {
      addToGraph(graph, ionQuant, DIRECTION.IN, append);
    }
  }

  /** Orders {@code last} after every other command in {@code graph}. Call it once they are all in. */
  static void addAfterEveryOther(Graph<CmdBase, DefEdge> graph, CmdBase last) {
    addToGraph(graph, last, DIRECTION.IN, Seq.seq(graph.vertexSet())
        .filter(cmd -> cmd != last).toArray(CmdBase[]::new));
  }

  /**
   * The Glyco tab's glycan types FragViz is given ({@code --glycan-types}) for the summary report and
   * the project: null while they are the defaults. Types with errors are not given (GlycoReporter,
   * which wrote the tables FragViz shows them from, refuses to run with them) and the log says so.
   */
  static String fragVizGlycanTypes() {
    try {
      return Fragpipe.getStickyStrict(TabGlyco.class).getGlycanTypesArgument();
    } catch (IllegalArgumentException ex) {
      log.warn("FragViz is not given the glycan types of the Glyco tab, which have errors: {}", ex.getMessage());
      return null;
    }
  }

  /**
   * Whether FragReporter and, over DIA-NN output, GlycoReporter's DIA mode read the normalized
   * quantities rather than the raw ones, under the same rule DIA-NN's Reports group locks its option
   * by: raw for DIA-NN run with {@code --no-norm}. Worked out from what DIA-NN is told rather than
   * read off the box, so it cannot depend on the lock being current.
   */
  static boolean resolveDiaNormalizeIntensity(FragReporterPanel fragReporterPanel,
      DiannPanel diannPanel) {
    return fragReporterPanel.effectiveNormalizeIntensity(diannPanel.isRun(),
        diannPanel.isDiannNormalizeIntensity());
  }

  /**
   * The message refusing GlycoReporter's DIA mode on FragDIA's multiplexed DIA output, or null when it
   * is not refused. GlycoReporter reads FragDIA's combined_precursor.tsv, whose run columns are then the
   * channels of each file, {@code <file>@L}, {@code <file>@M} and {@code <file>@H}. Refused with
   * FragDIA's "Reuse existing precursor.parquet" too, whose reports keep the channels of the
   * multiplexed DIA search that wrote precursor.parquet. That greys "Multiplexed DIA" out, so the
   * message does not ask to uncheck it then.
   *
   * @param isFragDiaMultiplexed "Multiplexed DIA" is checked in the FragDIA panel
   * @param isFragDiaSkipQuant "Reuse existing precursor.parquet" is checked in the FragDIA panel
   */
  static String glycoReporterPlexRefusal(boolean isDiaMode, boolean isFragDia, boolean isFragDiaMultiplexed,
      boolean isFragDiaSkipQuant) {
    if (!isDiaMode || !isFragDia || !isFragDiaMultiplexed) {
      return null;
    }
    final String refusal = "GlycoReporter's DIA mode does not support FragDIA's multiplexed DIA channels "
        + "yet: FragDIA reports each channel as a run of its own, named after its file with @L, @M or @H.";
    if (isFragDiaSkipQuant) {
      return refusal + " With \"Reuse existing precursor.parquet\" and \"Multiplexed DIA\" checked in the "
          + "FragDIA panel of the Quant tab, the reports are written from the precursor.parquet of "
          + "an earlier multiplexed DIA search, which keeps those runs. Please turn GlycoReporter off. If "
          + "that search was not multiplexed DIA, clear \"Reuse existing precursor.parquet\", uncheck "
          + "\"Multiplexed DIA\", and check \"Reuse existing precursor.parquet\" again.";
    }
    return refusal + " Please uncheck \"Multiplexed DIA\" in the FragDIA panel of the Quant tab, or "
        + "turn GlycoReporter off.";
  }

  /**
   * The warning that GlycoReporter's DIA mode will mislabel FragDIA's raw quantities, or null when
   * there is nothing to warn about. With "Cross-run normalization" cleared, FragDIA writes raw
   * quantities and GlycoReporter is given {@code --normalize false}, but GlycoReporter 0.1.10 treats
   * a FragDIA precursor table as normalized whatever {@code --normalize} says, so its DIA reports
   * are named {@code _Norm}. The run goes ahead: the quantities themselves are right.
   */
  static String glycoReporterRawFragDiaWarning(boolean isDiaMode, boolean isFragDia,
      boolean fragDiaNormalization) {
    if (!isDiaMode || !isFragDia || fragDiaNormalization) {
      return null;
    }
    return "FragDIA's \"Cross-run normalization\" is cleared, so its quantities are raw, but "
        + "GlycoReporter treats FragDIA's precursor table as normalized: its DIA reports will be "
        + "named _Norm though they hold raw intensities.";
  }

  /**
   * The warning that FragReporter will not run on Skyline's quant report because no input file is DIA data, or null
   * when it runs or is not set to run. Skyline adds decoys and an mProphet model only for DIA data (Skyline.java), so
   * its report of DDA data has no Detection Z Score or Q Value, and FragReporter, which filters on them, would keep no
   * precursor and fail the run. The data is DIA when a file's data type has DIA in it, as Skyline.java decides. An
   * empty file list is left out.
   *
   * @param isRun whether Skyline, its quant report and FragReporter on it are all set to run
   * @param dataTypes the data type of each input LC-MS file
   */
  static String skylineFragReporterDdaWarning(boolean isRun, Collection<String> dataTypes) {
    if (!isRun || dataTypes.isEmpty() || dataTypes.stream().anyMatch(t -> t.contains("DIA"))) {
      return null;
    }
    return "FragReporter on Skyline's quant report is skipped: no input file is DIA data, and for DDA data Skyline "
        + "scores no decoys, which FragReporter needs to filter precursors. Skyline's report is still written.";
  }

  /**
   * The message refusing a run in which Skyline would build its document without search results, or null when it is
   * not refused. Skyline builds the document from psm.tsv alone (Skyline.java), which only Philosopher's report writes;
   * it reads none of FragDIA's or DIA-NN's output. Without one, psm.ssl holds only its header and BlibBuild stops with
   * "No spectra were found for the new library". A psm.tsv an earlier run left in the output folder is used, so a run
   * that redoes only Skyline is not refused.
   *
   * @param isDocumentBuilt Skyline runs and "Use existing Skyline document" is not checked
   * @param isReportChecked "FDR filter and report" is checked in the Validation tab
   * @param isReportRun Philosopher's report runs: it is checked and an input file is searched
   * @param hasPsmTsv a psm.tsv sits under the output folder
   * @param isDiaEngineRun FragDIA or DIA-NN runs, whose results a user may expect Skyline to read
   */
  static String skylineNoSearchResultsRefusal(boolean isDocumentBuilt, boolean isReportChecked,
      boolean isReportRun, boolean hasPsmTsv, boolean isDiaEngineRun) {
    if (!isDocumentBuilt || isReportRun || hasPsmTsv) {
      return null;
    }
    return "Skyline builds its document from the search results (psm.tsv), but this run writes none and the output "
        + "folder has none from an earlier run: "
        + (isReportChecked ? "\"FDR filter and report\" in the Validation tab is checked, but no input file is "
            + "searched." : "\"FDR filter and report\" in the Validation tab is off.")
        + (isDiaEngineRun ? "\nSkyline does not read FragDIA's or DIA-NN's results." : "")
        + "\n\nPlease turn on the search and validation steps, or uncheck Skyline in the Skyline tab.";
  }

  /**
   * The warning that DIA quantification is on but no input file can reach it, or null when there
   * is nothing to warn about. DIA-NN and FragDIA read only files typed DIA or DIA-Quant. Without
   * one, the DIA panel of the Quant tab greys out and nothing in it runs,
   * whichever engine is selected, DIA-NN's "Skip quantification, run FragReporter only" included. An
   * empty file list is left out.
   *
   * @param isDiaQuantChecked whether "Run DIA Analysis" is checked, its panel greyed
   *     out or not
   * @param dataTypes the data type of each input LC-MS file
   */
  static String diaQuantDataTypeWarning(boolean isDiaQuantChecked, Collection<String> dataTypes) {
    if (!isDiaQuantChecked || dataTypes.isEmpty()) {
      return null;
    }
    for (String dataType : dataTypes) {
      if ("DIA".equals(dataType) || "DIA-Quant".equals(dataType)) {
        return null;
      }
    }
    return "\"Run DIA Analysis\" is checked in the Quant tab, but no input file has data type DIA "
        + "or DIA-Quant, so its panel is greyed out and DIA analysis will be skipped.\n\n"
        + "Please set the data type in the Workflow tab, or uncheck \"Run DIA Analysis\" in the Quant tab.";
  }

  /** A step that is on, named by its check box and the tab the check box is in. */
  record StepOn(String tab, String checkBox) {}

  /**
   * The message refusing a run in which FragDIA is set to search the spectral library named in its
   * "Spectral library (optional)" box while steps whose output FragDIA does not use are on, or null when
   * it is not refused. FragDIA searches that file as it is ({@link CmdFragDia}), so it uses no library the
   * Library Builder steps build, nor the results of the search and validation steps behind them. These
   * are refused unless a step that reads the search results for its own sake is on. "Reuse existing
   * precursor.parquet" makes no exception.
   *
   * @param isFragDiaRun FragDIA runs: "Run DIA Analysis" is checked with FragDIA as its engine,
   *     and an input file is typed DIA or DIA-Quant
   * @param libraryPath the FragDIA panel's "Spectral library (optional)", blank for the library this
   *     run builds
   * @param libraryBuilderSteps the Library Builder steps that are on
   * @param isLibraryBuilt Empirical Library or Predicted Library is on, so with the box cleared FragDIA
   *     would search the library this run builds; Transfer Learning alone builds none. Only then does the
   *     message offer clearing the box
   * @param searchSteps the search and validation steps that are on, and the Run tab's options that work
   *     on the search's psm.tsv
   * @param isSearchReadElsewhere Skyline, PTM-Shepherd, O-Pair, GlycoShepherd, MBG or FragNovo is on,
   *     which reads the search results
   */
  static String fragDiaLibraryRefusal(boolean isFragDiaRun, String libraryPath,
      List<StepOn> libraryBuilderSteps, boolean isLibraryBuilt, List<StepOn> searchSteps,
      boolean isSearchReadElsewhere) {
    if (!isFragDiaRun || libraryPath == null || libraryPath.isBlank()) {
      return null;
    }
    final boolean listsSearch = !isSearchReadElsewhere && !searchSteps.isEmpty();
    final List<StepOn> unused = new ArrayList<>(libraryBuilderSteps);
    if (listsSearch) {
      unused.addAll(searchSteps);
    }
    if (unused.isEmpty()) {
      return null;
    }
    final Map<String, List<String>> byTab = new LinkedHashMap<>();
    for (StepOn step : unused) {
      byTab.computeIfAbsent(step.tab(), tab -> new ArrayList<>()).add("\"" + step.checkBox() + "\"");
    }
    final StringBuilder sb = new StringBuilder();
    sb.append("FragDIA is set to search the spectral library in its \"Spectral library (optional)\" box (")
        .append(TabQuant.TAB_NAME).append(" tab):\n").append(libraryPath.trim()).append("\n\n")
        .append("FragDIA does not use what these steps produce:\n");
    byTab.forEach((tab, boxes) -> sb.append("- ").append(tab).append(" tab: ")
        .append(String.join(", ", boxes)).append("\n"));
    sb.append(isLibraryBuilt ? "\nUncheck them, or clear the box to search the library this run builds."
        : "\nUncheck them.");
    if (listsSearch) {
      sb.append(" No other step that is on reads the search results; to keep them, run the search as a "
          + "separate job.");
    }
    return sb.toString();
  }

  /**
   * The message refusing a run that would start DIA-NN without a usable DIA-NN executable, or null when it is not
   * refused. FragPipe does not include DIA-NN: the user sets its executable in the Quant tab, and a headless run's
   * workflow file can set it with {@code diann.executable-path}. DIA-NN runs when "Run DIA Analysis" is checked
   * with DIA-NN as its engine, "Skip quantification, run FragReporter only" is not checked, and an input file is typed
   * DIA or DIA-Quant, as {@link DiaLibraryFormats} has it.
   *
   * <p>The first line is always the same sentence. A headless run, which shows no Quant tab, gets a line on the
   * workflow key; an executable that is set but cannot be used gets a line with the reason, which names its path.
   *
   * @param isDiannPanelRun "Run DIA Analysis" is checked with DIA-NN as its engine
   * @param isSkipQuant "Skip quantification, run FragReporter only" is checked in the DIA-NN panel
   * @param dataTypes the data type of each input LC-MS file
   * @param note the DIA-NN executable the Quant tab checked; null when it checked none
   * @param headless whether the run is headless, which is told how a workflow file sets the executable
   */
  static String diannNotSetRefusal(boolean isDiannPanelRun, boolean isSkipQuant, Collection<String> dataTypes,
      NoteConfigDiann note, boolean headless) {
    if (!isDiannPanelRun || isSkipQuant || (note != null && note.isValid())
        || !(dataTypes.contains("DIA") || dataTypes.contains("DIA-Quant"))) {
      return null;
    }
    final StringBuilder sb = new StringBuilder("DIA-NN is selected in the Quant tab, but no DIA-NN executable "
        + "is set. Download DIA-NN, then set its executable in the Quant tab.");
    if (headless) {
      sb.append("\nIn a headless run, set it in the workflow file instead: ")
          .append(DiannPanel.KEY_EXECUTABLE_PATH).append("=<path>");
    }
    if (note != null && note.ex != null && note.path != null && !note.path.isEmpty()) {
      final String message = note.ex.getMessage() == null ? note.ex.toString() : note.ex.getMessage();
      sb.append("\nReason: ").append(message.contains(note.path) ? message
          : "The DIA-NN executable \"" + note.path + "\" cannot be used: " + message);
    }
    return sb.toString();
  }

  /** The refusals that are not null, one paragraph each, or null when there is none. */
  static String engineRefusal(String... refusals) {
    final String joined = Stream.of(refusals).filter(Objects::nonNull).collect(Collectors.joining("\n\n"));
    return joined.isEmpty() ? null : joined;
  }

  /** Why {@code note}'s engine cannot be used, or null when it can; a note never posted is not usable. */
  private static String engineProblem(String name, String problem, boolean isPosted) {
    return isPosted ? problem : name + " was not checked on the Config tab.";
  }

  /**
   * The message refusing a run that would start FragDIA while it cannot be used here
   * ({@link NoteConfigFragDia#problem()}), or null when it is not refused. FragDIA runs when
   * "Run DIA Analysis" is checked with FragDIA as its engine and an input file is typed DIA
   * or DIA-Quant, also with "Reuse existing precursor.parquet", which still reads the results with
   * FragDIA.
   *
   * @param isChosen "Run DIA Analysis" is checked and FragDIA is the engine selected under it
   * @param note what the Config tab found out about FragDIA; null when it checked nothing
   */
  static String fragDiaRefusal(boolean isChosen, Collection<String> dataTypes, NoteConfigFragDia note,
      boolean headless) {
    if (!isChosen || !(dataTypes.contains("DIA") || dataTypes.contains("DIA-Quant"))) {
      return null;
    }
    final String problem = engineProblem(FragDia.NAME, note == null ? null : note.problem(), note != null);
    if (problem == null) {
      return null;
    }
    return "FragDIA is selected in the Quant tab, but it cannot be used: " + problem
        + "\nSelect DIA-NN in the Quant tab instead, or uncheck \"Run DIA Analysis\" there."
        + (headless ? "\nIn a headless run, set it in the workflow file instead: diann.run-diann=true, or "
        + "dia.run-dia-quant=false" : "");
  }

  /**
   * The message refusing a run with de novo sequencing that would start FragNovo on this computer while it
   * cannot be used here ({@link NoteConfigFragNovo#problem()}), or null when it is not refused. A run in local
   * mode always starts it. A run on the server starts it only for {@code serverRunLocalSteps}
   * ({@link CmdDeNovo#serverRunLocalSteps}); without any, such as with the built-in model, no FASTA and no
   * merge into psm.tsv, FragNovo-client alone does the work, and the run is not refused.
   *
   * @param isChosen "De novo sequencing (FragNovo)" is checked
   * @param isLocalMode the run predicts on this computer ({@link DeNovoPanel#isLocalMode})
   * @param serverRunLocalSteps what FragNovo does on this computer when the run predicts on the server
   * @param note what the Config tab found out about FragNovo; null when it checked nothing
   */
  static String fragNovoRefusal(boolean isChosen, boolean isLocalMode, List<String> serverRunLocalSteps,
      NoteConfigFragNovo note, boolean headless) {
    if (!isChosen || (!isLocalMode && serverRunLocalSteps.isEmpty())) {
      return null;
    }
    final String problem = engineProblem(FragNovoLocal.NAME, note == null ? null : note.problem(), note != null);
    if (problem == null) {
      return null;
    }
    final String what = isLocalMode ? "De novo sequencing is checked in the De Novo tab, but FragNovo cannot be used"
        : "De novo sequencing on the remote server is checked in the De Novo tab, and FragNovo runs on this computer "
            + "to " + andList(serverRunLocalSteps) + ", but it cannot be used here";
    return what + ": " + problem
        + "\nUncheck \"De novo sequencing (FragNovo)\" in the De Novo tab."
        + (headless ? "\nIn a headless run, set it in the workflow file instead: fragnovo.run-fragnovo=false" : "");
  }

  /** {@code a}, {@code a and b}, {@code a, b and c}. */
  private static String andList(List<String> items) {
    if (items.size() < 2) {
      return String.join("", items);
    }
    return String.join(", ", items.subList(0, items.size() - 1)) + " and " + items.get(items.size() - 1);
  }

  /**
   * The license file to hand FragDIA, FragNovo or FragCast ({@link FragpipeLocations#locateLicense}), or null: only a
   * commercial build checks a license, so only it is told of one. {@code probedLicense} is the license type the Config
   * tab's probe found ({@code NoteConfigFragDia.license} and the like), {@link Edition#COMMERCIAL_LICENSE} for a
   * commercial build. An academic build is started as it was before these tools took a license: an older one stops on
   * --license, which it does not know, as MSBooster 1.8.0, which starts FragCast, stops on FragCastLicense.
   *
   * @param license asked for only for a commercial build; it gives null when FragPipe found no license file
   */
  static Path engineLicense(String probedLicense, java.util.function.Supplier<Path> license) {
    return Edition.COMMERCIAL_LICENSE.equals(probedLicense) ? license.get() : null;
  }

  /**
   * The model MSBooster would predict with when FragCast runs it, or null when MSBooster is off or FragCast does
   * not run. {@link MSBoosterPanel#MODEL_KOINA} means the Koina box uses FragCast: a dropdown names it, or it is
   * among the candidates of a search for the best model.
   *
   * @param hasIonMobility whether the run's data carries ion mobility, the only data the IM model and the search for
   *     the best one are used for ({@link CmdMSBooster#hasIonMobility})
   */
  static String msBoosterFragCastModel(MSBoosterPanel panel, boolean hasIonMobility) {
    if (panel == null || !panel.isRun()) {
      return null;
    }
    final MSBoosterSettings settings = panel.settings();
    return CmdMSBooster.usesFragCast(settings, hasIonMobility) ? settings.model() : null;
  }

  /**
   * The message refusing a run that would start FragCast while it cannot be used here
   * ({@link NoteConfigFragCast#problem()}), or null when it is not refused: MSBooster predicting with
   * {@code msBoosterModel}, or transfer learning or spectral library prediction on this computer, which
   * they use unless the Config tab's checkbox selects a prediction server.
   *
   * @param msBoosterModel the model MSBooster predicts with when FragCast runs it, null when it does not;
   *     {@link MSBoosterPanel#MODEL_KOINA} when the Koina box uses FragCast, from a dropdown or among the candidates
   *     of a search for the best model
   * @param note what the Config tab found out about FragCast; null when it checked nothing
   */
  static String fragCastRefusal(String msBoosterModel, boolean isTransferLearning, boolean isPredSpecLib,
      boolean isLocalBackend, NoteConfigFragCast note, Edition edition, boolean headless) {
    final boolean predicts = isLocalBackend && (isTransferLearning || isPredSpecLib);
    if (msBoosterModel == null && !predicts) {
      return null;
    }
    final String problem = engineProblem(FragCast.NAME, note == null ? null : note.problem(), note != null);
    if (problem == null) {
      return null;
    }
    final List<String> refusals = new ArrayList<>();
    if (MSBoosterPanel.MODEL_KOINA.equals(msBoosterModel)) {
      refusals.add("MSBooster in the Validation tab uses FragCast in its Koina box, but FragCast cannot be used: "
          + problem
          + "\nChoose a Koina model in place of FragCast in the RT, MS2, and IM dropdowns of MSBooster's Koina box, "
          + "and untick FragCast among the \"Find best\" candidates, or uncheck \"Rescoring (MSBooster)\"."
          + (headless ? "\nIn a headless run, set it in the workflow file instead: msbooster.rt-model, "
          + "msbooster.spectra-model and msbooster.im-model to Koina models, and msbooster.rt-search-models, "
          + "msbooster.spectra-search-models and msbooster.im-search-models without FragCast, or "
          + "msbooster.run-msbooster=false" : ""));
    } else if (msBoosterModel != null) {
      refusals.add("MSBooster in the Validation tab predicts with " + msBoosterModel + ", which FragCast runs, but "
          + "FragCast cannot be used: " + problem + "\nChoose " + MSBoosterPanel.MODEL_KOINA
          + " as MSBooster's model, or uncheck \"Rescoring (MSBooster)\"."
          + (headless ? "\nIn a headless run, set it in the workflow file instead: msbooster.model="
          + MSBoosterPanel.MODEL_KOINA + ", or msbooster.run-msbooster=false" : ""));
    }
    if (predicts) {
      final String what = isTransferLearning && isPredSpecLib
          ? "\"Transfer Learning\" and \"Predicted Library\" are"
          : isTransferLearning ? "\"Transfer Learning\" is" : "\"Predicted Library\" is";
      final String them = isTransferLearning && isPredSpecLib ? "them" : "it";
      final List<String> keys = new ArrayList<>();
      if (isTransferLearning) {
        keys.add("transfer-learning.run-transfer-learning=false");
      }
      if (isPredSpecLib) {
        keys.add("pred-spec-lib.run-pred-spec-lib=false");
      }
      refusals.add(what + " checked in the Library Builder tab, and FragCast runs " + them
          + " on this computer, but FragCast cannot be used: " + problem
          + "\nUncheck " + them
          + edition.onlyWithRemoteServices(", or check \"" + PredictionServerPanel.NAME_USE_SERVER
          + "\" in the Config tab") + "."
          + (headless ? "\nIn a headless run, set it in the workflow file instead: " + String.join(" and ", keys) : ""));
    }
    return String.join("\n\n", refusals);
  }

  /**
   * Which engine quantifies the DIA files of a run, FragDIA or DIA-NN, and the format the predicted
   * library is then written in. FragDIA takes no digestion flag: it reads the rule from the footer
   * of a Parquet library, which the library builders write from the MSFragger tab on every run. So
   * FragDIA is handed FragSpecLib's library.parquet, which it always writes,
   * and the predicted library is written in Parquet whatever the Predicted Library panel's output
   * format says. When DIA-NN quantifies a library a prediction server predicts, it is written in
   * TSV, which the server writes as one file however many peptides it predicts
   * ({@link CmdTransferLearning#predictedLibraryFormat}). The two engines are radios of one group,
   * so at most one quantifies.
   */
  record DiaLibraryFormats(boolean isFragDiaQuant, boolean isDiannQuant,
      String predictedLibraryFormat) {

    /**
     * @param isFragDiaPanelRun "Run DIA Analysis" is checked with FragDIA as its engine
     * @param isDiannPanelRun "Run DIA Analysis" is checked with DIA-NN as its engine,
     *     and "Skip quantification, run FragReporter only" is not checked
     * @param hasDia an input file is typed DIA
     * @param hasDiaQuant an input file is typed DIA-Quant
     * @param panelFormat the Predicted Library panel's output format
     * @param isLocalPrediction FragCast predicts on this machine rather than a prediction server
     */
    static DiaLibraryFormats of(boolean isFragDiaPanelRun, boolean isDiannPanelRun, boolean hasDia,
        boolean hasDiaQuant, String panelFormat, boolean isLocalPrediction) {
      final boolean isFragDiaQuant = isFragDiaPanelRun && (hasDia || hasDiaQuant);
      final boolean isDiannQuant = isDiannPanelRun && (hasDia || hasDiaQuant);
      return new DiaLibraryFormats(isFragDiaQuant, isDiannQuant,
          CmdTransferLearning.predictedLibraryFormat(panelFormat, isFragDiaQuant, isDiannQuant,
              isLocalPrediction));
    }
  }

  private static class TaskGraphNode {

    CmdBase cmd;
    IConfig config = () -> true;

    public TaskGraphNode(CmdBase cmd, IConfig config) {
      this.cmd = cmd;
      if (config != null) {
        this.config = config;
      }
    }
  }

  /**
   * @param finishedBefore the names of the steps a resumed run may skip, as the run before it finished
   *     them: their configuration must not delete what they wrote. Empty for a run that does not resume.
   */
  private static boolean configureTaskGraph(JComponent parent, Path wd, Path jarPath,
      boolean isDryRun, String fastaFile, final Graph<CmdBase, DefEdge> graphOrder, RunToken runToken,
      Set<String> finishedBefore) {

    // Collect input LCMS files
    final TabWorkflow tabWorkflow = Fragpipe.getStickyStrict(TabWorkflow.class);

    // confirm with user that multi-experiment report is not needed
    final UsageTrigger usePhi = new UsageTrigger(philosopherBinPath, "Philosopher");

    // all the configurations are aggregated before being executed
    // because some commands might require others to run
    // (even though those commands might be turned off)
    final List<IConfig> checks = new ArrayList<>();
    final List<CmdBase> commands = new ArrayList<>();
    final Consumer1<IConfig> addCheck = (check) -> {
      if (check != null)
        checks.add(check);
    };
    final Consumer2<CmdBase, IConfig> addConfig = (cmd, config) -> {
      //new TaskGraphNode(cmd, config);
      commands.add(cmd);
      if (config != null) {
        cmd.setConfig(config);
      }
    };

    final Map<String, LcmsFileGroup> sharedLcmsFileGroups = new LinkedHashMap<>();
    final List<InputLcmsFile> sharedLcmsFiles = new ArrayList<>();
    final Map<String, LcmsFileGroup> sharedLcmsFileGroupsAll = new LinkedHashMap<>();
    final List<InputLcmsFile> sharedLcmsFilesAll = new ArrayList<>();

    // Add LCMS files
    final CmdStart cmdStart = new CmdStart(true, wd);
    addConfig.accept(cmdStart, () -> {
      MapUtils.refill(sharedLcmsFileGroupsAll, tabWorkflow.getLcmsFileGroups());
      sharedLcmsFilesAll.clear();
      sharedLcmsFilesAll.addAll(Seq.seq(sharedLcmsFileGroupsAll.values()).flatMap(group -> group.lcmsFiles.stream()).toList());

      if (sharedLcmsFileGroupsAll.size() > 1) {
        for (String s : sharedLcmsFileGroupsAll.keySet()) {
          if (s.isEmpty()) {
            SwingUtils.showErrorDialog(parent, "There are multiple experimental groups, but one of them has empty name.", "Empty group name");
            return false;
          }
        }
      }

      // Don't include DIA-Quant.
      for (Entry<String, LcmsFileGroup> e : tabWorkflow.getLcmsFileGroups().entrySet()) {
        List<InputLcmsFile> ttt = e.getValue().lcmsFiles.stream().filter(f -> !f.getDataType().contentEquals("DIA-Quant")).collect(Collectors.toList());
        if (!ttt.isEmpty()) {
          sharedLcmsFileGroups.put(e.getKey(), new LcmsFileGroup(e.getValue().name, ttt));
        }
      }
      sharedLcmsFiles.clear();
      sharedLcmsFiles.addAll(Seq.seq(sharedLcmsFileGroups.values()).flatMap(group -> group.lcmsFiles.stream()).toList());

      return true;
    });

    final UmpirePanel umpirePanel = Fragpipe.getStickyStrict(UmpirePanel.class);
    final DiaTracerPanel diaTracerPanel = Fragpipe.getStickyStrict(DiaTracerPanel.class);
    final TabMsfragger tabMsf = Fragpipe.getStickyStrict(TabMsfragger.class);
    final MSBoosterPanel msBoosterPanel = Fragpipe.getStickyStrict(MSBoosterPanel.class);
    final PepProphPanel pepProphPanel = Fragpipe.getStickyStrict(PepProphPanel.class);
    final PercolatorPanel percolatorPanel = Fragpipe.getStickyStrict(PercolatorPanel.class);
    final PtmProphetRsPanel ptmProphetRsPanel = Fragpipe.getStickyStrict(PtmProphetRsPanel.class);
    final ProtProphPanel protProphPanel = Fragpipe.getStickyStrict(ProtProphPanel.class);
    final ReportPanel reportPanel = Fragpipe.getStickyStrict(ReportPanel.class);
    final PtmshepherdPanel ptmshepherdPanel = Fragpipe.getStickyStrict(PtmshepherdPanel.class);
    final GlycoShepherdPanel glycoShepherdPanel = Fragpipe.getStickyStrict(GlycoShepherdPanel.class);
    final OPairPanel oPairPanel = Fragpipe.getStickyStrict(OPairPanel.class);
    final MBGPanel mbgPanel = Fragpipe.getStickyStrict(MBGPanel.class);
    final QuantPanelLabelfree quantPanelLabelfree = Fragpipe.getStickyStrict(QuantPanelLabelfree.class);
    final TmtiPanel tmtiPanel = Fragpipe.getStickyStrict(TmtiPanel.class);
    final FragSpecLibPanel fragSpecLibPanel = Fragpipe.getStickyStrict(FragSpecLibPanel.class);
    final TransferLearningPanel transferLearningPanel = Fragpipe.getStickyStrict(TransferLearningPanel.class);
    final PredSpecLibPanel predSpecLibPanel = Fragpipe.getStickyStrict(PredSpecLibPanel.class);
    final PredictionServerPanel predictionServerPanel = Fragpipe.getStickyStrict(PredictionServerPanel.class);
    final DeNovoPanel deNovoPanel = Fragpipe.getStickyStrict(DeNovoPanel.class);
    final DiannPanel diannPanel = Fragpipe.getStickyStrict(DiannPanel.class);
    final FragDiaPanel fragDiaPanel = Fragpipe.getStickyStrict(FragDiaPanel.class);
    final FragReporterPanel fragReporterPanel = Fragpipe.getStickyStrict(FragReporterPanel.class);
    final SkylinePanel skylinePanel = Fragpipe.getStickyStrict(SkylinePanel.class);
    final GlycoReporterPanel glycoReporterPanel = Fragpipe.getStickyStrict(GlycoReporterPanel.class);
    final FpopReporterPanel fpopReporterPanel = Fragpipe.getStickyStrict(FpopReporterPanel.class);

    // Check if the scans are centroided.
    final int ramGb = tabWorkflow.getRamGb() > 0 ? tabWorkflow.getRamGb() : OsUtils.getDefaultXmx();
    final int threads = tabWorkflow.getThreads();

    // When extended AAs are enabled, downstream tools (PeptideProphet, ProteinProphet, etc.)
    // use a modified FASTA with extended AA names replaced by X. MSFragger itself always uses
    // the original FASTA.
    // Without a FASTA there is nothing to edit.
    final boolean useExtendedAAs = tabMsf.isUseExtendedAAs() && fastaFile != null;
    final String downstreamFastaFile = useExtendedAAs ? ExtendedAAFastaEdit.getOutputPath(fastaFile) : fastaFile;
    
    boolean onlyTransferLearning = (transferLearningPanel.isRun() || predSpecLibPanel.isRun())
        && !tabMsf.isRun() 
        && !umpirePanel.isRun() 
        && !diaTracerPanel.isRun()
        && !msBoosterPanel.isRun()
        && !pepProphPanel.isRun() 
        && !percolatorPanel.isRun() 
        && !ptmProphetRsPanel.isRun()
        && !protProphPanel.isRun()
        && !reportPanel.isRun() 
        && !ptmshepherdPanel.isRun() 
        && !glycoShepherdPanel.isRun()
        && !oPairPanel.isRun() 
        && !mbgPanel.isRun() 
        && !quantPanelLabelfree.isRunIonQuant()
        && !tmtiPanel.isRun()
        && !fragSpecLibPanel.isRun()
        && !diannPanel.isRun()
        && !fragDiaPanel.isRun()
        && !skylinePanel.isRun()
        && !glycoReporterPanel.isRun()
        && !fpopReporterPanel.isRun();

    CmdCheckCentroid cmdCheckCentroid = new CmdCheckCentroid(true, wd);
    addConfig.accept(cmdCheckCentroid, () -> {
      cmdCheckCentroid.setRun(cmdCheckCentroid.isRun() && !sharedLcmsFiles.isEmpty() && !onlyTransferLearning);;
      if (cmdCheckCentroid.isRun()) {
        return cmdCheckCentroid.configure(jarPath, ramGb, threads, sharedLcmsFiles);
      }
      return true;
    });

    NoteConfigMsfragger configMsfragger = null;
    try {
      configMsfragger = Fragpipe.getSticky(NoteConfigMsfragger.class);
    } catch (NoStickyException ignored) {}

    final UsageTrigger binMsfragger;
    final Path extLibsThermo;
    final Path extLibsBruker;
    if (configMsfragger != null && configMsfragger.isValid()) {
      binMsfragger = new UsageTrigger(configMsfragger.path, "MSFragger");
      extLibsThermo = CmdMsfragger.searchExtLibsThermo(Collections.singletonList(Paths.get(configMsfragger.path).toAbsolutePath().getParent()));
      extLibsBruker = CmdMsfragger.searchExtLibsBruker(Collections.singletonList(Paths.get(configMsfragger.path).toAbsolutePath().getParent()));
    } else {
      binMsfragger = new UsageTrigger("", "MSFragger");
      extLibsThermo = null;
      extLibsBruker = null;
    }

    final CmdUmpireSe cmdUmpire = new CmdUmpireSe(umpirePanel.isRun(), wd);
    addConfig.accept(cmdUmpire, () -> {
      // DIA-Umpire converts the files typed DIA, GPF-DIA or DIA-Lib that are not timsTOF .d, and diaTracer
      // converts the .d, so DIA-Umpire runs only when some file other than a .d is left to convert.
      cmdUmpire.setRun(cmdUmpire.isRun() && !CmdUmpireSe.converted(sharedLcmsFiles).isEmpty());
      if (cmdUmpire.isRun()) {
        if (!cmdUmpire.configure(parent,
            isDryRun,
            jarPath,
            ramGb,
            extLibsThermo,
            umpirePanel,
            sharedLcmsFiles)) {
          return false;
        }
        List<InputLcmsFile> outputs = cmdUmpire.outputs(sharedLcmsFiles, umpirePanel.generateQ1(), umpirePanel.generateQ2(), umpirePanel.generateQ3());
        sharedLcmsFiles.clear();
        sharedLcmsFiles.addAll(outputs);
      }
      return true;
    });

    final UsageTrigger binDiaTracer = new UsageTrigger(NoteConfigDiaTracer.path, "diaTracer");

    final CmdDiaTracer cmdDiaTracer = new CmdDiaTracer(diaTracerPanel.isRun(), wd);
    addConfig.accept(cmdDiaTracer, () -> {
      // diaTracer converts every .d typed DIA, GPF-DIA or DIA-Lib when a step that reads its output is
      // on (isDiaTracerOutputRead). FragDIA and DIA-NN read the .d itself, so with none of those steps
      // on, as in DIA-PredLib, it converts nothing. A .d with output from an earlier run next to it is
      // not converted again, so diaTracer runs, and has to be available, only when some .d is left to
      // convert.
      final List<InputLcmsFile> toConvert = cmdDiaTracer.reuseExistingOutput(sharedLcmsFiles);
      cmdDiaTracer.setRun(isDiaTracerOutputRead(tabMsf, msBoosterPanel, fragSpecLibPanel)
          && !toConvert.isEmpty());
      if (cmdDiaTracer.isRun() && !diaTracerPanel.isAvailable()) {
        SwingUtils.showErrorDialog(parent, CmdDiaTracer.unavailableMessage(NoteConfigDiaTracer.isUnsupportedPlatform), "diaTracer not available");
        return false;
      }

      final String inputProblem = cmdDiaTracer.inputProblem(sharedLcmsFiles);
      if (inputProblem != null) {
        SwingUtils.showErrorDialog(parent, inputProblem, "Invalid configurations");
        return false;
      }

      if (cmdDiaTracer.isRun()) {
        if (!cmdDiaTracer.configure(
            parent,
            ramGb,
            threads,
            extLibsBruker,
            Paths.get(binDiaTracer.getBin()),
            diaTracerPanel.writeIntermediateFiles(),
            diaTracerPanel.imTolerance(),
            diaTracerPanel.apexScanDeltaRange(),
            diaTracerPanel.massDefectFilter(),
            diaTracerPanel.massDefectOffset(),
            diaTracerPanel.ms1MS2Corr(),
            diaTracerPanel.topNPeaks(),
            toConvert)) {
          return false;
        }
      }
      List<InputLcmsFile> outputs = cmdDiaTracer.outputs(sharedLcmsFiles);
      sharedLcmsFiles.clear();
      sharedLcmsFiles.addAll(outputs);
      return true;
    });

    final TabRun tabRun = Bus.getStickyEvent(TabRun.class);
    if (tabRun == null) {
      throw new IllegalStateException("TabRun has not been posted to the bus");
    }

    // run MsFragger
    final TabDatabase tabDatabase = Fragpipe.getStickyStrict(TabDatabase.class);

    String ss = tabDatabase.checkFastaPath();
    if (ss != null) {
      SwingUtils.showErrorDialog(parent, ss, "Invalid FASTA file path");
      return false;
    }

    final String decoyTag = tabDatabase.getDecoyTag();

    if (decoyTag.trim().isEmpty()) {
      SwingUtils.showErrorDialog(parent, "<b>Decoy protein prefix</b> is empty. Please fix it in <b>Database</b> tab.", "Decoy tag is empty");
      return false;
    }

    MsfraggerParams p = tabMsf.getParams();

    if (tabMsf.isChecked() && !tabMsf.isEnabled()) {
      SwingUtils.showErrorDialog(parent, "<b>MSFragger</b> is not valid but it is enabled in the workflow. Please disable MSFragger or fix it in the <b>Config</b> tab.", "MSFragger not available");
      return false;
    }

    final CmdMsfragger cmdMsfragger = new CmdMsfragger(tabMsf.isRun(), wd, p.getOutputFormat(), tabMsf.getOutputReportTopNDda(), tabMsf.getOutputReportTopNDia1(), tabMsf.getOutputReportTopNDdaPlus());

    final Map<InputLcmsFile, List<Path>> sharedPepxmlFilesFromMsfragger = new TreeMap<>();
    final TreeMap<InputLcmsFile, List<Path>> sharedPepxmlFiles = new TreeMap<>();

    addConfig.accept(cmdMsfragger, () -> {
      cmdMsfragger.setRun(cmdMsfragger.isRun() && !sharedLcmsFiles.isEmpty());
      if (cmdMsfragger.isRun()) {
        // an open search takes only the zero offset (MSFragger refuses others)
        MassOffsetSearch offsetSearch = tabMsf.getMassOffsetSearch();
        String openSearchOffsetsError = MassOffsetsCheck.openSearchOffsetsError(offsetSearch.isOpenSearch(), offsetSearch.getSearched());
        if (openSearchOffsetsError != null) {
          SwingUtils.showErrorDialog(parent, openSearchOffsetsError.replace(". ", ".\n") + "\nChange the mass offsets or the precursor "
              + "mass tolerance on the MSFragger tab.", "Mass offsets in an open search");
          return false;
        }
        if (!cmdMsfragger.configure(parent,
            isDryRun,
            jarPath,
            binMsfragger,
            fastaFile,
            tabMsf.getParams(),
            tabMsf.getNumDbSlices(),
            ramGb,
            sharedLcmsFiles,
            decoyTag,
            tabWorkflow.hasDataType("DDA"),
            tabWorkflow.hasDataType("DIA"),
            tabWorkflow.hasDataType("GPF-DIA"),
            tabWorkflow.hasDataType("DIA-Lib"),
            tabWorkflow.hasDataType("DDA+"),
            cmdUmpire.isRun(),
            cmdDiaTracer.replacesInputs(),
            tabRun.isWriteSubMzml())) {
          return false;
        }

        if (!tabMsf.isLocalizeDeltaMass() && (tabMsf.isMassOffsetSearch() || tabMsf.isOpenSearch()) && !tabWorkflow.hasDataType("DIA") && !tabWorkflow.hasDataType("GPF-DIA") && !tabWorkflow.hasDataType("DDA+")) {
          if (Fragpipe.headless) {
            log.error("Mass-offset or open search with 'Localize mass shift (LOS)` was disabled. It is recommended to enable 'Localize mass shift (LOS)`.");
          } else {
            int confirmCreation = SwingUtils.showChoiceDialog(parent, "Warning",
                wrapInScrollForDialog(new JLabel("<html>Mass-offset or open search with <b>Localize mass shift (LOS)</b> disabled.<br>"
                + "It is recommended to enable it.<br><br>"
                + "Do you want to continue?")), new String[]{"Yes", "No"}, 1);
            if (confirmCreation == JOptionPane.NO_OPTION) {
              return false;
            }
          }
        }

        String warn = Fragpipe.propsVarGet(ThisAppProps.PROP_MGF_WARNING, Boolean.TRUE.toString());
        if (!Fragpipe.headless && Boolean.parseBoolean(warn)) {
          for (InputLcmsFile f : sharedLcmsFiles) {
            if (f.getPath().toString().toLowerCase().endsWith(".mgf")) {
              JCheckBox checkbox = new JCheckBox(MGF_WARNING_CHECK);
              JOptionPane.showMessageDialog(parent, createMgfWarning(checkbox), "Warning", JOptionPane.WARNING_MESSAGE);
              if (checkbox.isSelected()) {
                Fragpipe.propsVarSet(ThisAppProps.PROP_MGF_WARNING, Boolean.FALSE.toString());
              }
              break;
            }
          }
        }
      }

      Map<InputLcmsFile, List<Path>> outputs = cmdMsfragger.outputs(sharedLcmsFiles, tabMsf.getOutputFileExt(), wd);
      MapUtils.refill(sharedPepxmlFilesFromMsfragger, outputs);
      MapUtils.refill(sharedPepxmlFiles, outputs);

      return true;
    });

    // Run ExtendedAAFastaEdit to create a modified FASTA for downstream tools when using extended AAs
    final CmdExtendedAAFastaEdit cmdExtendedAAFastaEdit = new CmdExtendedAAFastaEdit(useExtendedAAs, wd);
    addConfig.accept(cmdExtendedAAFastaEdit, () -> {
      if (cmdExtendedAAFastaEdit.isRun()) {
        if (!cmdExtendedAAFastaEdit.configure(parent, jarPath, ramGb, fastaFile)) {
          return false;
        }
      }
      return true;
    });

    // Restore extended-AA names in all result files, as the very last step of the run (inverse of
    // cmdExtendedAAFastaEdit above). fastaFile is the original parenthesized FASTA, downstreamFastaFile
    // is the "_toX" edited one; the tool auto-detects which is which.
    final CmdExtendedAAResultsEdit cmdExtendedAAResultsEdit = new CmdExtendedAAResultsEdit(useExtendedAAs, wd);
    addConfig.accept(cmdExtendedAAResultsEdit, () -> {
      if (cmdExtendedAAResultsEdit.isRun()) {
        if (!cmdExtendedAAResultsEdit.configure(parent, jarPath, ramGb,
                fastaFile, downstreamFastaFile, wd.toString())) {
          return false;
        }
      }
      return true;
    });

    // Run MSBooster
    final CmdMSBooster cmdMSBooster = new CmdMSBooster(msBoosterPanel.isRun(), wd);
    addConfig.accept(cmdMSBooster, () -> {
      cmdMSBooster.setRun(cmdMSBooster.isRun() && !sharedPepxmlFilesFromMsfragger.isEmpty());
      if (cmdMSBooster.isRun()) {
        return cmdMSBooster.configure(parent,
            ramGb,
            threads,
            sharedPepxmlFilesFromMsfragger,
            tabWorkflow.hasDataType("DDA"),
            tabWorkflow.hasDataType("DIA"),
            tabWorkflow.hasDataType("GPF-DIA"),
            tabWorkflow.hasDataType("DIA-Lib"),
            tabWorkflow.hasDataType("DDA+"),
            cmdUmpire.isRun(),
            cmdDiaTracer.replacesInputs(),
            tabMsf.isOpenSearch(),
            msBoosterPanel.settings(),
            engineLicense(NoteConfigFragCast.license, FragpipeLocations::locateLicense));
      }
      return true;
    });

    // run PeptideProphet
    final boolean isRunPeptideProphet = pepProphPanel.isRun();
    final boolean isCombinedPepxml = pepProphPanel.isCombinePepxml();

    final CmdPeptideProphet cmdPeptideProphet = new CmdPeptideProphet(isRunPeptideProphet, wd);

    addCheck.accept(() -> {
      if (cmdPeptideProphet.isRun()) {
        return checkDbConfig(parent, percolatorPanel.isRun(), isRunPeptideProphet, reportPanel.isRun());
      }
      return true;
    });

    final Map<InputLcmsFile, List<Path>> sharedPepxmlFilesBeforePeptideValidation = new HashMap<>();
    addConfig.accept(cmdPeptideProphet, () -> {
      cmdPeptideProphet.setRun(cmdPeptideProphet.isRun() && !sharedPepxmlFiles.isEmpty());
      sharedPepxmlFilesBeforePeptideValidation.putAll(sharedPepxmlFiles);
      if (cmdPeptideProphet.isRun()) {
        final String pepProphCmd = pepProphPanel.getCmdOpts();
        final String enzymeName = tabMsf.getEnzymeName();
        if (!cmdPeptideProphet.configure(parent, usePhi, jarPath, isDryRun,
            downstreamFastaFile, decoyTag, pepProphCmd, isCombinedPepxml, enzymeName, sharedPepxmlFiles, tabMsf.isWriteCalMzml() && tabMsf.getMassCalibration() > 0, threads, useExtendedAAs ? downstreamFastaFile : "")) {
          return false;
        }
      }
      if(pepProphPanel.isSelected()) {
        Map<InputLcmsFile, List<Path>> pepProphOutputs = cmdPeptideProphet
                .outputs(sharedPepxmlFiles, tabMsf.getOutputFileExt(), isCombinedPepxml);
        sharedPepxmlFiles.clear();
        sharedPepxmlFiles.putAll(pepProphOutputs);
      }
      return true;
    });

    // run Percolator
    final boolean isRunPercolator = percolatorPanel.isRun();
    final boolean isCombinedPepxml_percolator = percolatorPanel.isCombinePepxml();

    final CmdPercolator cmdPercolator = new CmdPercolator(isRunPercolator, wd);

    addCheck.accept(() -> {
      if (cmdPercolator.isRun()) {
        return checkDbConfig(parent, percolatorPanel.isRun(), isRunPeptideProphet, reportPanel.isRun());
      }
      return true;
    });

    addConfig.accept(cmdPercolator, () -> {
      cmdPercolator.setRun(cmdPercolator.isRun() && !sharedPepxmlFilesBeforePeptideValidation.isEmpty());
      if (cmdPercolator.isRun()) {
        final String percolatorCmd = percolatorPanel.getCmdOpts();
        if (!cmdPercolator.configure(parent, jarPath, percolatorCmd, isCombinedPepxml_percolator, sharedPepxmlFilesBeforePeptideValidation, percolatorPanel.getMinProb(), decoyTag, tabMsf.isWriteCalMzml() && tabMsf.getMassCalibration() > 0, tabRun.isWriteSubMzml(), tabDatabase.isRunFragMeta(), useExtendedAAs ? downstreamFastaFile : "")) {
          return false;
        }
      }
      if (percolatorPanel.isSelected()) {
        Map<InputLcmsFile, List<Path>> percolatorOutputs = cmdPercolator.outputs(sharedPepxmlFilesBeforePeptideValidation, tabMsf.getOutputFileExt(), isCombinedPepxml_percolator);
        sharedPepxmlFilesBeforePeptideValidation.putAll(sharedPepxmlFiles);
        sharedPepxmlFiles.clear();
        sharedPepxmlFiles.putAll(percolatorOutputs);
      }
      return true;
    });

    // Run PTM site localization with PTMProphet-rs.
    final CmdPtmProphetRs cmdPtmProphetRs = new CmdPtmProphetRs(ptmProphetRsPanel.isRun(), wd);
    addConfig.accept(cmdPtmProphetRs, () -> {
      List<Tuple2<InputLcmsFile, Path>> lcmsToPepxml = Seq.seq(sharedPepxmlFiles)
          .flatMap(tuple -> tuple.v2.stream().map(o -> new Tuple2<>(tuple.v1, o)))
          .toList();

      cmdPtmProphetRs.setRun(cmdPtmProphetRs.isRun() && !lcmsToPepxml.isEmpty());
      if (cmdPtmProphetRs.isRun()) {
        return cmdPtmProphetRs.configure(parent, ptmProphetRsPanel.getCmdLineOpts(), ptmProphetRsPanel.getCleavageBlock(), lcmsToPepxml, threads, tabMsf.isWriteCalMzml() && tabMsf.getMassCalibration() > 0, isDryRun);
      }
      return true;
    });

    // run ProteinProphet
    final boolean isRunProteinProphet = protProphPanel.isRun();
    final TreeMap<LcmsFileGroup, Path> sharedMapGroupsToProtxml = new TreeMap<>();

    final CmdProteinProphet cmdProteinProphet = new CmdProteinProphet(isRunProteinProphet, wd);

    addConfig.accept(cmdProteinProphet, () -> {
      cmdProteinProphet.setRun(cmdProteinProphet.isRun() && !sharedPepxmlFiles.isEmpty());
      if (cmdProteinProphet.isRun()) {
        final String protProphCmdStr = protProphPanel.getCmdOpts();
        if (!cmdProteinProphet.configure(parent, usePhi, protProphCmdStr, sharedPepxmlFiles)) {
          return false;
        }
      }
      Map<LcmsFileGroup, Path> outputs = cmdProteinProphet.outputs(sharedPepxmlFiles);
      MapUtils.refill(sharedMapGroupsToProtxml, outputs);
      return true;
    });

    // run Report - DbAnnotate
    final CmdPhilosopherDbAnnotate cmdPhilosopherDbAnnotate = new CmdPhilosopherDbAnnotate(reportPanel.isRun(), wd);

    addConfig.accept(cmdPhilosopherDbAnnotate, () -> {
      cmdPhilosopherDbAnnotate.setRun(cmdPhilosopherDbAnnotate.isRun() && !sharedPepxmlFiles.isEmpty());
      if (cmdPhilosopherDbAnnotate.isRun()) {
        return cmdPhilosopherDbAnnotate
            .configure(parent, ramGb, threads, usePhi, downstreamFastaFile, decoyTag, sharedPepxmlFiles.firstKey());
      }
      return true;
    });

    // run Report - Filter
    final CmdPhilosopherFilter cmdPhilosopherFilter = new CmdPhilosopherFilter(reportPanel.isRun(), wd);

    addCheck.accept(() -> {
      if (cmdPhilosopherFilter.isRun()) {
        return checkDbConfig(parent, percolatorPanel.isRun(), isRunPeptideProphet, reportPanel.isRun());
      }
      return true;
    });

    addConfig.accept(cmdPhilosopherFilter, () -> {
      cmdPhilosopherFilter.setRun(cmdPhilosopherFilter.isRun() && !sharedPepxmlFiles.isEmpty());
      if (cmdPhilosopherFilter.isRun()) {
        final boolean isCheckFilterNoProtxml = reportPanel.isNoProtXml();

        // if ProteinProphet is not run but prot.xml is there - query the user
        boolean dontUseProtxmlInFilter;
        if (!isRunProteinProphet) {
          dontUseProtxmlInFilter = true; // default, but we will ask the user if the files are already there
          boolean allProtxmlsExist = true;
          String paths = sharedMapGroupsToProtxml.values().stream()
              .map(path -> "- " + path.toString()).collect(Collectors.joining("\n"));
          log.debug("Checking for existence of all protxml files:\n{}\n", paths);
          for (Entry<LcmsFileGroup, Path> kv : sharedMapGroupsToProtxml.entrySet()) {
            Path protxml = kv.getValue();
            try {
              if (protxml == null || !Files.exists(protxml)) {
                allProtxmlsExist = false;
                break;
              }
            } catch (Exception e) {
              allProtxmlsExist = false;
              break;
            }
          }
          if (allProtxmlsExist) {
            // ProteinProphet is not run, but all prot.xml are there
            if (Fragpipe.headless) {
              log.warn("ProteinProphet is not run, but prot.xml files for all groups do already exist: " + paths);
              dontUseProtxmlInFilter = false;
            } else {
              int confirm = JOptionPane.showConfirmDialog(parent,
                  "ProteinProphet is not run, but prot.xml files for all groups do already exist:\n\n"
                      + paths
                      + "\n\n"
                      + "Do you want to use them for the Filter command?\n",
                  "Use previously existing prot.xml files?\n", JOptionPane.YES_NO_OPTION);
              if (JOptionPane.YES_OPTION == confirm) {
                dontUseProtxmlInFilter = false;
              }
            }
          }
        } else {
          // ProteinProphet is run, respect the checkFilterNoProtxml checkbox
          dontUseProtxmlInFilter = isCheckFilterNoProtxml;
        }

        final CmdPhilosopherFilter.Flags filterFlags = CmdPhilosopherFilter.flags(
            reportPanel.getFilterCmdText(), reportPanel.getMethod(), reportPanel.isPickedFdr(),
            reportPanel.getFdrThresholds(), dontUseProtxmlInFilter, reportPanel.getGroupFdr());
        final String ignoredFlagsWarning = CmdPhilosopherFilter.ignoredWarning(filterFlags.ignored());
        if (ignoredFlagsWarning != null) {
          toConsole(Fragpipe.COLOR_RED, ignoredFlagsWarning, true, tabRun.console);
        }
        final String replacedFlagsWarning = CmdPhilosopherFilter.replacedWarning(filterFlags.replaced());
        if (replacedFlagsWarning != null) {
          toConsole(Fragpipe.COLOR_RED, replacedFlagsWarning, true, tabRun.console);
        }
        final String alternativeProteinsWarning = GroupFdr.alternativeProteinsWarning(reportPanel.getGroupFdr(),
            tabMsf.isRun(), tabMsf.getParams().getReportAlternativeProteins());
        if (alternativeProteinsWarning != null) {
          toConsole(Fragpipe.COLOR_RED, alternativeProteinsWarning, true, tabRun.console);
        }
        return cmdPhilosopherFilter.configure(parent, ramGb, threads, usePhi,
            decoyTag, filterFlags.args(), dontUseProtxmlInFilter,
            sharedMapGroupsToProtxml, sharedPepxmlFiles.firstKey());
      }
      return true;
    });

    // run Report - Report command itself
    final CmdPhilosopherReport cmdPhilosopherReport = new CmdPhilosopherReport(reportPanel.isRun(), wd);
    boolean philosopherGenerateMSstats = tmtiPanel.isRun() && tmtiPanel.isMsstats();

    if (philosopherGenerateMSstats && tmtiPanel.getIntensityExtractionTool() == 0) {
      SwingUtils.showErrorDialog(parent, "<b>Generate MSstats files (using Philosopher)</b> was enabled but Philosopher was not selected as <b>Intensity extraction tool</b>.", "Parameter incompatibility");
      return false;
    }

    addConfig.accept(cmdPhilosopherReport, () -> {
      cmdPhilosopherReport.setRun(cmdPhilosopherReport.isRun() && !sharedMapGroupsToProtxml.isEmpty());
      if (cmdPhilosopherReport.isRun()) {
        return cmdPhilosopherReport.configure(parent, ramGb, threads, usePhi, reportPanel.isPrintDecoys(), philosopherGenerateMSstats, sharedLcmsFileGroups.size() > 1, reportPanel.isRemoveContaminants(), sharedMapGroupsToProtxml);
      }
      return true;
    });

    // run Report - Multi-Experiment report
    final CmdPhilosopherAbacus cmdPhilosopherAbacus = new CmdPhilosopherAbacus(false, wd);
    addConfig.accept(cmdPhilosopherAbacus, () -> {
      final boolean doRunAbacus = cmdPhilosopherReport.isRun() &&
          (sharedLcmsFileGroups.size() > 1) &&
          !quantPanelLabelfree.isRunIonQuant() &&
          !(tmtiPanel.isRun() && tmtiPanel.getIntensityExtractionTool() == 0) &&
          (philosopherGenerateMSstats || (!reportPanel.isNoProtXml() && reportPanel.isProtSummary()) || reportPanel.isPepSummary());
      cmdPhilosopherAbacus.setRun(doRunAbacus);
      if (cmdPhilosopherAbacus.isRun()) {
        int plex = 0;
        if (tmtiPanel.isRun() && tmtiPanel.getIntensityExtractionTool() == 1) {
          QuantLabel label = tmtiPanel.getSelectedLabel();
          plex = label.getReagentNames().size();
        }
        return cmdPhilosopherAbacus.configure(parent, usePhi, reportPanel.getFilterCmdText(), reportPanel.isPickedFdr(), reportPanel.isProtSummary(), reportPanel.isPepSummary(), reportPanel.isNoProtXml(), decoyTag, plex, sharedMapGroupsToProtxml);
      }
      return true;
    });

    final CmdIprophet cmdIprophet = new CmdIprophet(false, wd);
    addConfig.accept(cmdIprophet, () -> {
      cmdIprophet.setRun(cmdPhilosopherAbacus.isRun() && !quantPanelLabelfree.isRunIonQuant() && reportPanel.isPepSummary());
      if (cmdIprophet.isRun()) {
        return cmdIprophet.configure(parent, usePhi, decoyTag, threads, sharedPepxmlFiles);
      }
      return true;
    });

    // An IonQuant runs: label-free, or the MS1 and isobaric runs that extract intensities for TMT-Integrator
    final boolean isRunIonQuant = quantPanelLabelfree.isRunIonQuant() || (tmtiPanel.isRun() && tmtiPanel.getIntensityExtractionTool() == 0);

    // Glycan assignment can assign additional masses to PSMs. Append those masses to the mass list file after GlycoShepherd is run for IonQuant (including IonQuant for MS2 quant extraction)
    final CmdAppendFile cmdAppendFile = new CmdAppendFile(glycoShepherdPanel.isRun() && isRunIonQuant, wd);
    addConfig.accept(cmdAppendFile,  () -> {
      cmdAppendFile.setRun(cmdAppendFile.isRun() && !sharedPepxmlFilesFromMsfragger.isEmpty());
      if (cmdAppendFile.isRun()) {
        return cmdAppendFile.configure(parent, jarPath, CmdIonquant.MOD_MASS_LIST_FILE, "glyco-shepherd-output/glyco_masses_list.txt");
      }
      return true;
    });

    // PTM-Shepherd's "Prepare PSM tables for IonQuant" writes each mass shift into Assigned Modifications, and IonQuant
    // fails on an assigned mass its --modlist lacks: append the masses PTM-Shepherd wrote to the list after it runs.
    // Configured here, before the IonQuants, which learn from it that their list is not complete yet. PTM-Shepherd runs
    // only with groups to report (its config below), and without it there is no list to append.
    final CmdAppendFile cmdAppendFilePtmShepherd = new CmdAppendFile(ptmshepherdPanel.isPrepForIonquant() && isRunIonQuant, wd);
    cmdAppendFilePtmShepherd.setTitle(CmdAppendFile.NAME + " (PTM-Shepherd)");
    addConfig.accept(cmdAppendFilePtmShepherd, () -> {
      cmdAppendFilePtmShepherd.setRun(cmdAppendFilePtmShepherd.isRun() && !sharedPepxmlFilesFromMsfragger.isEmpty() && !sharedMapGroupsToProtxml.isEmpty());
      if (cmdAppendFilePtmShepherd.isRun()) {
        return cmdAppendFilePtmShepherd.configure(parent, jarPath, CmdIonquant.MOD_MASS_LIST_FILE, CmdPtmshepherd.IONQUANT_MOD_MASS_LIST);
      }
      return true;
    });

    final UsageTrigger binIonQuant = new UsageTrigger(NoteConfigIonQuant.path, "IonQuant");

    // match-between-glycans (aka glycoform inference) - first part
    TabGlyco tabGlyco = Fragpipe.getStickyStrict(TabGlyco.class);
    final CmdMBGMatch cmdMBGMatch = new CmdMBGMatch(mbgPanel.isRun(), wd);
    addConfig.accept(cmdMBGMatch, () -> {
      cmdMBGMatch.setRun(cmdMBGMatch.isRun() && !sharedMapGroupsToProtxml.isEmpty());
      if (cmdMBGMatch.isRun()) {
        return cmdMBGMatch.configure(parent, wd, sharedMapGroupsToProtxml, mbgPanel.getMBGParams(), isDryRun, threads, tabWorkflow.getInputDataType(), quantPanelLabelfree.toMap(), tabGlyco.glycanDBloader, wd.resolve("fragpipe-files" + manifestExt), Paths.get(binIonQuant.getBin()), extLibsThermo, extLibsBruker, sharedLcmsFiles, tmtiPanel.isRun());
      }
      return true;
    });

    // run Report - IonQuant (Labelfree)
    final CmdIonquant cmdIonquant = new CmdIonquant(quantPanelLabelfree.isRunIonQuant(), wd);
    if (quantPanelLabelfree.isIonQuantChecked() && !quantPanelLabelfree.isIonQuantEnabled()) {
      SwingUtils.showErrorDialog(parent,  "<b>IonQuant</b> is not valid but it is enabled in the workflow. Please disable IonQuant or fix it in the <b>Config</b> tab.", "IonQuant not available");
      return false;
    }

    Set<Float> modMassSet = CmdIonquant.modMasses(tabMsf.getParams().getFixedMods(), tabMsf.getVarModMassSet(), tabMsf.getMassOffsetSet(), tabMsf.getExtendedAAMassSet());

    if (cmdIonquant.isRun() || (glycoShepherdPanel.isRun() && glycoShepherdPanel.needsIonQuant())) {
      final NoteConfigIonQuant configIonQuant;
      try {
        configIonQuant = Fragpipe.getSticky(NoteConfigIonQuant.class);
      } catch (NoStickyException e) {
        SwingUtils.showErrorDialog(parent,  "<b>IonQuant</b> is not valid but it is enabled in the workflow. Please disable IonQuant or fix it in the <b>Config</b> tab.", "IonQuant not available");
        return false;
      }

      if (!configIonQuant.isValid()) {
        SwingUtils.showErrorDialog(parent,  "<b>IonQuant</b> is not valid but it is enabled in the workflow. Please disable IonQuant or fix it in the <b>Config</b> tab.", "IonQuant not available");
        return false;
      }

      addConfig.accept(cmdIonquant,  () -> {
        cmdIonquant.setRun(cmdIonquant.isRun() && !sharedPepxmlFilesFromMsfragger.isEmpty());
        if (cmdIonquant.isRun()) {
          // The combined tables get the peptide-level FDR of philosopher filter across experiments. Not the TMT IonQuants below.
          cmdIonquant.setPhilosopherFilter(cmdPhilosopherFilter.isRun(), reportPanel.getFdrThresholds().pep());

          return cmdIonquant.configure(parent,
              extLibsThermo,
              extLibsBruker,
              Paths.get(binIonQuant.getBin()),
              ramGb,
              quantPanelLabelfree.toMap(),
              tabWorkflow.getInputDataType(),
              sharedPepxmlFilesFromMsfragger,
              sharedMapGroupsToProtxml,
              threads,
              oPairPanel.isRun() ? null : modMassSet,
              cmdAppendFile.isRun() || cmdAppendFilePtmShepherd.isRun() || cmdMBGMatch.isRun(),
              isDryRun,
              true,
              true,
              true,
              useExtendedAAs);
        }
        return true;
      });
    }

    // run TMT-Integrator
    final CmdTmtIntegrator cmdTmt = new CmdTmtIntegrator(
        tmtiPanel.isRun() &&
        !tabWorkflow.hasDataType("DIA") &&
        !tabWorkflow.hasDataType("DIA-Lib") &&
        !tabWorkflow.hasDataType("DIA-Quant") &&
        !tabWorkflow.hasDataType("GPF-DIA"), wd);

    addConfig.accept(cmdTmt, () -> {
      cmdTmt.setRun(cmdTmt.isRun() && !sharedMapGroupsToProtxml.isEmpty());
      if (cmdTmt.isRun()) {
        if (sharedLcmsFiles.stream().anyMatch(f ->
            !f.getPath().getFileName().toString().toLowerCase().endsWith(".mzml") &&
                !f.getPath().getFileName().toString().toLowerCase().endsWith(".raw") &&
                !f.getPath().getFileName().toString().toLowerCase().endsWith(".d"))) {
          SwingUtils.showWarningDialog(parent, CmdTmtIntegrator.NAME + " only supports mzML, raw, and .d files.\nPlease remove other files from the input list.", CmdTmtIntegrator.NAME + " error");
          return false;
        }
        if (reportPanel.isRun() && tmtiPanel.getIntensityExtractionTool() == 2) {
          SwingUtils.showErrorDialog(parent, "'Intensity extraction tool' in the 'DDA Isobaric (TMT-Integrator)' panel "
              + "of the 'Quant' tab was set to 'Skip extraction. Run TMT-Integrator only'. Please change it to "
              + "'IonQuant'.", "TMT-Integrator error");
          return false;
        }
        Map<LcmsFileGroup, Path> annotations = tmtiPanel.getAnnotations(wd, isDryRun);
        if (annotations.isEmpty()) {
          return false;
        }
        int hyperCount = tmtiPanel.getHyperplexLabelCount();
        if (hyperCount == 1) {
          SwingUtils.showErrorDialog(parent, "Hyperplexing requires at least two labels (light, medium, heavy).\nPlease fill in at least two fields or leave all empty for non-hyperplexing mode.", "Hyperplexing error");
          return false;
        }
        cmdTmt.setKeepOutput(finishedBefore.contains(cmdTmt.getCmdName())); // a resumed run that skips it keeps its report
        return cmdTmt.configure(tmtiPanel, isDryRun, ramGb, sharedMapGroupsToProtxml, philosopherGenerateMSstats, annotations, tmtiPanel.getNumChannels(), tmtiPanel.isHyperplexing());
      }
      return true;
    });

    final boolean isHyperplexing = tmtiPanel.isHyperplexing();
    final String hyperLight = isHyperplexing ? tmtiPanel.getHyperLight() : null;
    final String hyperMedium = isHyperplexing ? tmtiPanel.getHyperMedium() : null;
    final String hyperHeavy = isHyperplexing ? tmtiPanel.getHyperHeavy() : null;

    final CmdIonquant cmdTmtIonquant = new CmdIonquant(tmtiPanel.isRun() && tmtiPanel.getIntensityExtractionTool() == 0, wd);
    cmdTmtIonquant.setTitle(CmdIonquant.NAME + " MS1 (TMT)");

    final CmdIonquant cmdTmtIonquantIsobaric = new CmdIonquant(tmtiPanel.isRun() && tmtiPanel.getIntensityExtractionTool() == 0, wd);
    cmdTmtIonquantIsobaric.setTitle(CmdIonquant.NAME + " Isobaric (TMT)");

    final CmdFreequant cmdTmtFreequant = new CmdFreequant(tmtiPanel.isRun() && tmtiPanel.getIntensityExtractionTool() == 1, wd);
    cmdTmtFreequant.setTitle(CmdFreequant.NAME + " (TMT)");

    final CmdLabelquant cmdTmtLabelQuant = new CmdLabelquant(tmtiPanel.isRun() && tmtiPanel.getIntensityExtractionTool() == 1, wd);
    cmdTmtLabelQuant.setTitle(CmdLabelquant.NAME + " (TMT)");

    if (tmtiPanel.isRun()) {
      addCheck.accept(() -> {
        if (!tmtiPanel.isRun()) {
          return true;
        }
        Map<LcmsFileGroup, Path> annotations = tmtiPanel.getAnnotations(wd, isDryRun);
        boolean hasMissing = Seq.seq(annotations.values()).map(PathUtils::existing).anyMatch(Objects::isNull);
        if (hasMissing) {
          SwingUtils.showErrorDialog(parent,
              "Not all TMT groups have annotation files set.\n"
                  + "Check the <b>DDA Isobaric (TMT-Integrator)</b> panel of the <b>Quant</b> tab or "
                  + "<b>TMT-Integrator config</b>.", "TMT-Integrator config error");
          return false;
        }
        return true;
      });

      QuantLabel label = tmtiPanel.getSelectedLabel();
      String quantLevel = tmtiPanel.getQuantLevel();
      int tolerance = tmtiPanel.getTolerance();
      double minprob = tmtiPanel.getMinprob();
      double purity = tmtiPanel.getPurity();
      double minIntensityPercant = tmtiPanel.getMinIntensityPercent();
      Map<LcmsFileGroup, Path> annotations = tmtiPanel.getAnnotations(wd, isDryRun);
      if (annotations.isEmpty()) {
        return false;
      }

      if (tmtiPanel.getIntensityExtractionTool() == 0) {
        if (quantPanelLabelfree.isIonQuantChecked() && !quantPanelLabelfree.isIonQuantEnabled()) {
          SwingUtils.showErrorDialog(parent, "<b>IonQuant</b> is not valid but it is enabled in the workflow. Please disable IonQuant or fix it in the <b>Config</b> tab.", "IonQuant not available");
          return false;
        }

        addConfig.accept(cmdTmtIonquant, () -> {
          cmdTmtIonquant.setRun(cmdTmtIonquant.isRun() && !sharedPepxmlFilesFromMsfragger.isEmpty());
          if (cmdTmtIonquant.isRun()) {
            return cmdTmtIonquant.configure(parent,
                extLibsThermo,
                extLibsBruker,
                Paths.get(binIonQuant.getBin()),
                ramGb,
                null,
                tabWorkflow.getInputDataType(),
                sharedPepxmlFilesFromMsfragger,
                sharedMapGroupsToProtxml,
                threads,
                oPairPanel.isRun() ? null : modMassSet,
                cmdAppendFile.isRun() || cmdAppendFilePtmShepherd.isRun() || cmdMBGMatch.isRun(),
                isDryRun,
                false,
                false,
                false,
                useExtendedAAs);
          }
          return true;
        });

        if (quantPanelLabelfree.isIonQuantChecked() && !quantPanelLabelfree.isIonQuantEnabled()) {
          SwingUtils.showErrorDialog(parent, "<b>IonQuant</b> is not valid but it is enabled in the workflow. Please disable IonQuant or fix it in the <b>Config</b> tab.", "IonQuant not available");
          return false;
        }

        addConfig.accept(cmdTmtIonquantIsobaric, () -> {
          cmdTmtIonquantIsobaric.setRun(cmdTmtIonquantIsobaric.isRun() && !sharedPepxmlFilesFromMsfragger.isEmpty());
          if (cmdTmtIonquantIsobaric.isRun()) {
            return cmdTmtIonquantIsobaric.configure(parent,
                extLibsThermo,
                extLibsBruker,
                Paths.get(binIonQuant.getBin()),
                ramGb,
                null,
                tabWorkflow.getInputDataType(),
                sharedPepxmlFilesFromMsfragger,
                sharedMapGroupsToProtxml,
                threads,
                oPairPanel.isRun() ? null : modMassSet,
                cmdAppendFile.isRun() || cmdAppendFilePtmShepherd.isRun() || cmdMBGMatch.isRun(),
                isDryRun,
                false,
                true,
                false,
                false,
                tolerance,
                quantLevel,
                label.getName(),
                annotations,
                true,
                hyperLight,
                hyperMedium,
                hyperHeavy,
                useExtendedAAs);
          }
          return true;
        });
      } else if (tmtiPanel.getIntensityExtractionTool() == 1) {
        addConfig.accept(cmdTmtFreequant, () -> {
          cmdTmtFreequant.setRun(cmdTmtFreequant.isRun() && !sharedMapGroupsToProtxml.isEmpty());
          if (cmdTmtFreequant.isRun()) {
            return cmdTmtFreequant.configure(parent, usePhi, sharedMapGroupsToProtxml);
          }
          return true;
        });

        addConfig.accept(cmdTmtLabelQuant, () -> {
          cmdTmtLabelQuant.setRun(cmdTmtLabelQuant.isRun() && !sharedMapGroupsToProtxml.isEmpty());
          if (cmdTmtLabelQuant.isRun()) {
            return cmdTmtLabelQuant.configure(parent, isDryRun, usePhi, quantLevel, tolerance, minprob, purity, minIntensityPercant, label, annotations, sharedMapGroupsToProtxml);
          }
          return true;
        });
      }
    }

    // Run scan pairing - make scan pair files if O-Pair is run
    CmdPairScans cmdPairScans = new CmdPairScans(oPairPanel.isRun() && !oPairPanel.getOPairParams().isSingleScanType(), wd);
    addConfig.accept(cmdPairScans, () -> {
      cmdPairScans.setRun(cmdPairScans.isRun() && !sharedLcmsFiles.isEmpty());
      if (cmdPairScans.isRun()) {
        return cmdPairScans.configure(parent,
            extLibsThermo,
            extLibsBruker,
            jarPath,
            ramGb,
            threads,
            sharedLcmsFiles,
            oPairPanel.getOPairParams());
      }
      return true;
    });

    // run O-Pair
    CmdOPair cmdOPair = new CmdOPair(oPairPanel.isRun(), wd);
    OPairParams oPairParams = oPairPanel.getOPairParams();
    addConfig.accept(cmdOPair, () -> {
      cmdOPair.setRun(cmdOPair.isRun() && !sharedMapGroupsToProtxml.isEmpty());
      if (cmdOPair.isRun()) {
        return cmdOPair.configure(parent, wd, sharedMapGroupsToProtxml, oPairParams, isDryRun, tabMsf.isWriteCalMzml() && tabMsf.getMassCalibration() > 0, threads);
      }
      return true;
    });

    // run PTMShepherd
    final boolean isRunShepherd = ptmshepherdPanel.isRun();
    final CmdPtmshepherd cmdPtmshepherd = new CmdPtmshepherd(isRunShepherd, wd);

    // do not allow O-Pair and PTM-S to run in the same workflow
    addCheck.accept(() -> {
      if (oPairPanel.isRun() && isRunShepherd) {
        if (Fragpipe.headless) {
          log.error("O-Pair and PTM-Shepherd (including glycan composition assignment) cannot be run in the same workflow. Please disable one or the other to continue.");
        } else {
          JOptionPane.showMessageDialog(parent, "O-Pair and PTM-Shepherd (including glycan composition assignment) cannot be run in the same workflow. Please disable one or the other to continue.", "Workflow Configuration Error", JOptionPane.ERROR_MESSAGE);
        }
        return false;
      } else {
        return true;
      }
    });

    addCheck.accept(() -> {
      if (!ptmshepherdPanel.validateForm()) {
        if (Fragpipe.headless) {
          log.error("There are errors in PTM-Shepherd configuration panel on Report tab.");
        } else {
          JOptionPane.showMessageDialog(parent, "There are errors in PTM-Shepherd configuration panel on Report tab.", "PTMShepherd Error", JOptionPane.ERROR_MESSAGE);
        }
        return false;
      }
      return true;
    });
    addConfig.accept(cmdPtmshepherd, () -> {
      cmdPtmshepherd.setRun(cmdPtmshepherd.isRun() && !sharedMapGroupsToProtxml.isEmpty());
      if (cmdPtmshepherd.isRun()) {
        Path fastaPath = Paths.get(downstreamFastaFile);
        Map<String, String> additionalShepherdParams = ptmshepherdPanel.toPtmsParamsMap();
        if (threads > 0) {
          additionalShepherdParams.put("threads", Integer.toString(threads));
        }
        String massOffsets = tabMsf.getMassOffsets();
        if (!StringUtils.isNullOrWhitespace(massOffsets)) {
          additionalShepherdParams.put("mass_offsets", massOffsets);
        }
        additionalShepherdParams.put("msfragger_massdiff_to_varmod", Integer.toString(tabMsf.getMassDiffToVariableMod()));
        Optional.ofNullable(tabMsf.getUiTextIsoErr().getNonGhostText())
            .filter(StringUtils::isNotBlank)
            .ifPresent(v -> additionalShepherdParams.put("isotope_error", v));
        if (ptmshepherdPanel.isPrepForIonquant()) {
          // the sites that can carry a label take no mass shift: TMT and iTRAQ for TMT-Integrator, and the MS1 labels
          // of IonQuant, label-free or the hyperplexing labels of the MS1 run for TMT
          final List<String> ms1Labels = new ArrayList<>();
          if (quantPanelLabelfree.isRunIonQuant()) {
            ms1Labels.addAll(quantPanelLabelfree.getLabels());
          }
          if (tmtiPanel.isRun()) {
            Seq.of(hyperLight, hyperMedium, hyperHeavy).filter(StringUtils::isNotBlank).forEach(ms1Labels::add);
          }
          additionalShepherdParams.put(CmdPtmshepherd.PROP_IONQUANT_PREP_LABEL_SITES,
              CmdPtmshepherd.ionquantPrepLabelSites(tmtiPanel.isRun(), ms1Labels));
        }
        return cmdPtmshepherd.configure(parent,
                isDryRun,
                extLibsThermo,
                extLibsBruker,
                ramGb,
                fastaPath,
                sharedMapGroupsToProtxml,
                additionalShepherdParams,
                sharedLcmsFiles);
      }
      return true;
    });

    // run GlycoShepherd
    final boolean isRunGlycoShepherd = glycoShepherdPanel.isRun();
    final CmdGlycoShepherd cmdGlycoShepherd = new CmdGlycoShepherd(isRunGlycoShepherd, wd);

    addConfig.accept(cmdGlycoShepherd, () -> {
      cmdGlycoShepherd.setRun(cmdGlycoShepherd.isRun() && !sharedMapGroupsToProtxml.isEmpty());
      if (cmdGlycoShepherd.isRun()) {
        // Tolerances, spectrum conditioning and the isotope range come from MSFragger, and the MS1
        // feature detection settings from IonQuant, rather than from duplicate controls on the panel.
        Map<String, String> glycoShepherdParamsMap = glycoShepherdPanel.getGlycanAssignParams(tabMsf.getParams(), quantPanelLabelfree.toMap());
        if (threads > 0) {
          glycoShepherdParamsMap.put("threads", Integer.toString(threads));
        }
        glycoShepherdParamsMap.put("msfragger_massdiff_to_varmod", Integer.toString(tabMsf.getMassDiffToVariableMod()));
        return cmdGlycoShepherd.configure(parent,
                isDryRun,
                extLibsThermo,
                extLibsBruker,
                ramGb,
                sharedMapGroupsToProtxml,
                glycoShepherdParamsMap,
                Paths.get(binIonQuant.getBin()),
                sharedLcmsFiles);
      }
      return true;
    });

    // Which engine quantifies the DIA files, and so whether the library builders below write the
    // Parquet libraries FragDIA reads the digestion rule from, or a prediction server a TSV library
    // DIA-NN can read (DiaLibraryFormats).
    final DiaLibraryFormats diaLibraryFormats = DiaLibraryFormats.of(fragDiaPanel.isRun(),
        diannPanel.isRun() && !fragReporterPanel.isSkipQuant(),
        tabWorkflow.hasDataType("DIA"), tabWorkflow.hasDataType("DIA-Quant"),
        predSpecLibPanel.getOutputFormat(),
        predictionServerPanel.isLocalBackend());
    final boolean isFragDiaQuant = diaLibraryFormats.isFragDiaQuant();
    final String predictedLibraryFormat = diaLibraryFormats.predictedLibraryFormat();

    // FragDIA searches a library named on its panel as it is: such a run is refused, before anything
    // runs, while a step whose output FragDIA does not use is on (fragDiaLibraryRefusal). MSFragger
    // and DIA-Umpire count only when they have a file to work on.
    addCheck.accept(() -> {
      final List<InputLcmsFile> searchable = tabWorkflow.getLcmsFiles().stream()
          .filter(f -> !f.getDataType().contentEquals("DIA-Quant"))
          .collect(Collectors.toList());
      final List<StepOn> libraryBuilderSteps = new ArrayList<>();
      if (fragSpecLibPanel.isRun()) {
        libraryBuilderSteps.add(new StepOn(TabLibraryBuilder.TAB_NAME, "Empirical Library"));
      }
      if (transferLearningPanel.isRun()) {
        libraryBuilderSteps.add(new StepOn(TabLibraryBuilder.TAB_NAME, "Transfer Learning"));
      }
      if (predSpecLibPanel.isRun()) {
        libraryBuilderSteps.add(new StepOn(TabLibraryBuilder.TAB_NAME, "Predicted Library"));
      }
      final List<StepOn> searchSteps = new ArrayList<>();
      if (umpirePanel.isRun() && !CmdUmpireSe.converted(searchable).isEmpty()) {
        searchSteps.add(new StepOn("DIA Pseudo MS2",
            "DIA spectrum deconvolution for non-timsTOF data (DIA-Umpire SE)"));
      }
      if (tabDatabase.isRunFragMeta()) {
        searchSteps.add(new StepOn("Database", "Metaproteomics database preparation (FragMeta, beta)"));
      }
      if (tabMsf.isRun() && !searchable.isEmpty()) {
        searchSteps.add(new StepOn(Fragpipe.TAB_NAME_MSFRAGGER, "Run MSFragger"));
      }
      if (msBoosterPanel.isRun()) {
        searchSteps.add(new StepOn("Validation", "Rescoring (MSBooster)"));
      }
      if (percolatorPanel.isRun() || pepProphPanel.isRun()) {
        searchSteps.add(new StepOn("Validation", "PSM validation"));
      }
      if (ptmProphetRsPanel.isRun()) {
        searchSteps.add(new StepOn("Validation", PtmProphetRsPanel.TITLE));
      }
      if (protProphPanel.isRun()) {
        searchSteps.add(new StepOn("Validation", "Protein inference (ProteinProphet)"));
      }
      if (reportPanel.isRun()) {
        searchSteps.add(new StepOn("Validation", "FDR filter and report"));
      }
      if (tabRun.isWriteSubMzml()) {
        searchSteps.add(new StepOn("Run", "Write sub mzML"));
      }
      if (tabRun.isExportMatchedFragments()) {
        searchSteps.add(new StepOn("Run", "Export matched fragments"));
      }
      final boolean isSearchReadElsewhere = skylinePanel.isRun() || ptmshepherdPanel.isRun()
          || oPairPanel.isRun() || glycoShepherdPanel.isRun() || mbgPanel.isRun() || deNovoPanel.isRun();
      final String refusal = fragDiaLibraryRefusal(isFragDiaQuant, fragDiaPanel.getLibraryPath(),
          libraryBuilderSteps, fragSpecLibPanel.isRun() || predSpecLibPanel.isRun(), searchSteps,
          isSearchReadElsewhere);
      if (refusal != null) {
        SwingUtils.showErrorDialog(parent, refusal, "Steps FragDIA does not use");
        return false;
      }
      return true;
    });

    // run FragSpecLib to build the empirical spectral library
    final CmdFragSpecLib cmdFragSpecLib = new CmdFragSpecLib(fragSpecLibPanel.isRun(), wd);

    addConfig.accept(cmdFragSpecLib, () -> {
      cmdFragSpecLib.setRun(cmdFragSpecLib.isRun() && !sharedMapGroupsToProtxml.isEmpty());
      if (cmdFragSpecLib.isRun()) {
        // FragSpecLib reads the search settings from the same params file MSBooster does.
        final Path fraggerParams = CmdMsfragger.searchParamsFile(wd,
            tabWorkflow.hasDataType("DDA"),
            tabWorkflow.hasDataType("DIA"),
            tabWorkflow.hasDataType("GPF-DIA"),
            tabWorkflow.hasDataType("DIA-Lib"),
            tabWorkflow.hasDataType("DDA+"),
            cmdUmpire.isRun(),
            cmdDiaTracer.replacesInputs());
        // FragSpecLib writes the library in Parquet, which FragDIA and FragCast training here read;
        // FragPipe writes it in TSV too for DIA-NN. Training on a prediction server is given a TSV
        // library of its own, which the Transfer Learning step writes from the Parquet.
        final List<String> namedLibraries = new ArrayList<>();
        if (diaLibraryFormats.isDiannQuant()) {
          namedLibraries.add(diannPanel.getLibraryPath());
        }
        if (isFragDiaQuant) {
          namedLibraries.add(fragDiaPanel.getLibraryPath());
        }
        if (transferLearningPanel.isRun()) {
          namedLibraries.add(transferLearningPanel.getLibraryPath());
        }
        final boolean isTsvRead = CmdFragSpecLib.isTsvRead(
            diaLibraryFormats.isDiannQuant()
                && CmdDiann.searchesEmpLib(predSpecLibPanel.isRun(), diannPanel.getLibraryPath(), diannPanel.isRunPlex()),
            wd, namedLibraries);
        return cmdFragSpecLib.configure(parent, isDryRun, sharedMapGroupsToProtxml, tabWorkflow.getInputDataType(), threads,
            fraggerParams, cmdMsfragger.isRun(), LibraryMeta.of(p, downstreamFastaFile),
            isTsvRead, finishedBefore.contains(CmdFragSpecLib.NAME), jarPath);
      }
      return true;
    });


    // run transfer learning
    final CmdMsfraggerDigest cmdMSFraggerDigest = new CmdMsfraggerDigest(predSpecLibPanel.isRun() && predSpecLibPanel.getPeptidesToPredict() == PredSpecLibPanel.PEPTIDES_FROM_FASTA, wd);
    final CmdTransferLearning cmdTransferLearning = new CmdTransferLearning(transferLearningPanel.isRun() || predSpecLibPanel.isRun(), wd);

    addConfig.accept(cmdMSFraggerDigest, () -> {
      if (cmdMSFraggerDigest.isRun()) {
        return cmdMSFraggerDigest.configure(parent,
          isDryRun,
          jarPath,
          binMsfragger,
          fastaFile,
          tabMsf.getParams(),
          ramGb,
          decoyTag,
          predSpecLibPanel.isKeepDecoys());
      }
      return true;
    });

    addConfig.accept(cmdTransferLearning, () -> {
      if (cmdTransferLearning.isRun()) {
        return cmdTransferLearning.configure(parent,
          isDryRun,
          ramGb,
          threads,
          sharedPepxmlFilesFromMsfragger,
          predictionServerPanel.isLocalBackend(),
          predictionServerPanel.getCredentialPath(),
          predictionServerPanel.remoteRequests(),
          transferLearningPanel.isRun(),
          predSpecLibPanel.isRun(),
          fragSpecLibPanel.isRun(),
          transferLearningPanel.getLibraryPath(),
          // the filter is used only by training, and only then is its site probability checked
          // before the run (minSiteProbRefusal)
          transferLearningPanel.isRun() ? transferLearningPanel.getTrainingFilter() : null,
          transferLearningPanel.getOutputPath(),
          predSpecLibPanel.getModelPath(),
          predictedLibraryFormat,
          predSpecLibPanel.getOutputPath(),
          sharedLcmsFileGroupsAll.values(),
          isFragDiaQuant,
          predSpecLibPanel.getPeptidesToPredict(),
          predSpecLibPanel.getMinCharge(),
          predSpecLibPanel.getMaxCharge(),
          predSpecLibPanel.getMinPrecursorMz(),
          predSpecLibPanel.getMaxPrecursorMz(),
          predictionServerPanel.getInstrument(),
          predictionServerPanel.getNce(),
          transferLearningPanel.getCustomMods(),
          predSpecLibPanel.isKeepDecoys(),
          transferLearningPanel.getCmdOpts(),
          predSpecLibPanel.getCmdOpts(),
          downstreamFastaFile,
          decoyTag,
          LibraryMeta.of(p, downstreamFastaFile),
          finishedBefore.contains(CmdTransferLearning.NAME),
          jarPath,
          engineLicense(NoteConfigFragCast.license, FragpipeLocations::locateLicense));
      }
      return true;
    });

    // run de novo sequencing; a run that merges the predictions into psm.tsv augments the FASTA after the merge
    final boolean deNovoMerges = CmdDeNovoMerge.runs(deNovoPanel.isRun(), deNovoPanel.isMergePsm(),
        deNovoPanel.getSource(), reportPanel.isRun());
    final CmdDeNovo cmdDeNovo = new CmdDeNovo(deNovoPanel.isRun(), wd);
    addConfig.accept(cmdDeNovo, () -> {
      if (cmdDeNovo.isRun()) {
        // "Use RT" reads the calibration curve MSBooster writes this run; its folder and name depend on
        // the experiment layout and the search type, so ask CmdMSBooster rather than guess.
        final Path msboosterCalFile = cmdMSBooster.isRun()
            ? CmdMSBooster.rtCalibrationFile(wd,
                sharedPepxmlFilesFromMsfragger.values().stream().flatMap(List::stream).collect(Collectors.toList()), p)
            : null;
        return cmdDeNovo.configure(parent, FragpipeLocations.get().getDirTools(), deNovoPanel.isLocalMode(),
            msboosterCalFile, deNovoPanel.getCredentialPath(), deNovoPanel.remoteRequests(),
            sharedLcmsFileGroupsAll.values(), deNovoPanel.getSource(),
            deNovoPanel.getPrecursorMassTol(),
            deNovoPanel.getIsotopeErrorMin(), deNovoPanel.getIsotopeErrorMax(),
            deNovoPanel.isUseIrt(), deNovoPanel.getNewTokens(),
            deNovoPanel.getLoraWeightsPath(), deNovoPanel.getCalFilePath(),
            deNovoPanel.getModelName(), deNovoPanel.getTimeout(),
            deNovoPanel.getScoreThreshold(),
            downstreamFastaFile, decoyTag, deNovoMerges,
            threads, p.getFragmentMassTolerance(), p.getFragmentMassUnits(),
            p.getDigestMinLength(), p.getDigestMaxLength(),
            engineLicense(NoteConfigFragNovo.license, FragpipeLocations::locateLicense));
      }
      return true;
    });

    // merge the de novo predictions into psm.tsv, with the binary here whichever mode predicted, then
    // augment the FASTA with the differ and denovo_only rows of the merged psm.tsv files
    final CmdDeNovoMerge cmdDeNovoMerge = new CmdDeNovoMerge(deNovoMerges, wd);
    addConfig.accept(cmdDeNovoMerge, () -> {
      if (cmdDeNovoMerge.isRun()) {
        // the IonQuants get a --modlist unless O-Pair runs; the appended rows' masses must be in it
        final boolean ionQuantModList = !oPairPanel.isRun()
            && (cmdIonquant.isRun() || cmdTmtIonquant.isRun() || cmdTmtIonquantIsobaric.isRun());
        // appended rows are mapped to the proteins of the FASTA FragNovo augments, by MSFragger's digestion rules
        return cmdDeNovoMerge.configure(parent, FragpipeLocations.get().getDirTools(),
            sharedLcmsFileGroupsAll.values(), deNovoPanel.getScoreThreshold(), downstreamFastaFile, decoyTag, p,
            ionQuantModList ? wd.resolve(CmdIonquant.MOD_MASS_LIST_FILE) : null,
            engineLicense(NoteConfigFragNovo.license, FragpipeLocations::locateLicense));
      }
      return true;
    });


    // run DIA-NN. "Skip quantification, run FragReporter only" switches this node off and
    // leaves cmdFragReporter to run on its own. Without a usable DIA-NN executable the run was
    // refused before this if DIA-NN would run (diannNotSetRefusal), so the note is read only then.
    final NoteConfigDiann stickyDiann = Bus.getStickyEvent(NoteConfigDiann.class);
    final NoteConfigDiann noteConfigDiann = stickyDiann == null ? new NoteConfigDiann() : stickyDiann;
    final CmdDiann cmdDiann = new CmdDiann(diaLibraryFormats.isDiannQuant(), wd);
    addConfig.accept(cmdDiann,  () -> {
      cmdDiann.setRun(cmdDiann.isRun() && !sharedLcmsFileGroupsAll.isEmpty());
      if (cmdDiann.isRun()) {
        return cmdDiann.configure(parent,
            sharedLcmsFileGroupsAll.values(),
            threads,
            diannPanel.getDiannQuantificationStrategy(noteConfigDiann),
            diannPanel.getDiannChannelNormalizationStrategy(),
            diannPanel.unrelatedRuns(),
            diannPanel.isDiannNormalizeIntensity(),
            diannPanel.useMbr(),
            diannPanel.redoProteinInference(),
            downstreamFastaFile,
            diannPanel.getLibraryPath(),
            fragSpecLibPanel.isRun(),
            p.isYIonSearch(),
            diannPanel.getCmdOpts(),
            isDryRun,
            diannPanel.isRunPlex(),
            diannPanel.generateMsstats(),
            diannPanel.getLight(),
            diannPanel.getMedium(),
            diannPanel.getHeavy(),
            jarPath,
            noteConfigDiann,
            cmdMsfragger.isRun() && !cmdUmpire.isRun(),
            fragReporterPanel.getRunSpecificPrecursorQvalue(),
            fragReporterPanel.getGlobalPrecursorQvalue(),
            fragReporterPanel.getRunSpecificProteinQvalue(),
            fragReporterPanel.getGlobalProteinQvalue(),
            predSpecLibPanel.isRun(),
            predictedLibraryFormat,
            predSpecLibPanel.getOutputPath(),
            decoyTag);
      }
      return true;
    });


    // run FragDIA: a search, or with its own "Reuse existing precursor.parquet" box,
    // report-from-parquet over the precursor table an earlier run left. FragDIA writes its own
    // reports, so neither the DIA-NN propagation step nor FragReporter follows it.
    final CmdFragDia cmdFragDia = new CmdFragDia(isFragDiaQuant, wd);
    addConfig.accept(cmdFragDia, () -> {
      // No engine-conflict check needed: the two run controls are radios in one ButtonGroup,
      // so at most one can be selected, and a hand-edited workflow setting both is repaired
      // by the group as the second value is loaded.
      cmdFragDia.setRun(cmdFragDia.isRun() && !sharedLcmsFileGroupsAll.isEmpty());
      if (cmdFragDia.isRun()) {
        return cmdFragDia.configure(parent,
            sharedLcmsFileGroupsAll.values(),
            threads,
            fragDiaPanel.getLibraryPath(),
            fragSpecLibPanel.isRun(),
            extLibsBruker,
            extLibsThermo,
            predSpecLibPanel.isRun(),
            predictionServerPanel.isLocalBackend(),
            predSpecLibPanel.getOutputPath(),
            downstreamFastaFile,
            decoyTag,
            p,
            jarPath,
            isDryRun,
            fragDiaPanel.getSettings(),
            fragDiaPanel.isSkipQuant(),
            engineLicense(NoteConfigFragDia.license, FragpipeLocations::locateLicense));
      }
      return true;
    });


    // run FragReporter over DIA-NN's precursor report in dia-quant-output. Its own node rather
    // than a step inside DIA-NN: that is what lets "skip quantification" be nothing more than the
    // engine node being off while this one still runs. DIA-NN only: FragDIA writes its own
    // reports and no report.tsv.
    final CmdFragReporter cmdFragReporter = new CmdFragReporter(diannPanel.isRun(), wd);
    // Worked out once, so that GlycoReporter's DIA mode below is given the same value.
    final boolean diaNormalizeIntensity =
        resolveDiaNormalizeIntensity(fragReporterPanel, diannPanel);
    addConfig.accept(cmdFragReporter, () -> {
      if (cmdFragReporter.isRun()) {
        return cmdFragReporter.configureDiaReport(jarPath, ramGb, downstreamFastaFile, decoyTag,
            fragReporterPanel, diaNormalizeIntensity, predSpecLibPanel.isRun());
      }
      return true;
    });


    // run GlycoReporter (glyco report generation) - after all quant tools, before Skyline
    final CmdGlycoReporter cmdGlycoReporter = new CmdGlycoReporter(glycoReporterPanel.isRun(), wd);
    addConfig.accept(cmdGlycoReporter, () -> {
      if (cmdGlycoReporter.isRun()) {
        final GlycoReporterParams grParams = glycoReporterPanel.getParams();
        // Auto mode: detect the concrete mode from whichever quant tool is enabled (TMT > DIA > LFQ).
        // Either DIA engine counts as DIA.
        final boolean anyDiaEngine = diannPanel.isRun() || fragDiaPanel.isRun();
        grParams.setMode(GlycoReporterParams.resolveAutoMode(grParams.getMode(),
            quantPanelLabelfree.isRunIonQuant(), tmtiPanel.isRun(), anyDiaEngine));
        log.info("GlycoReporter mode: {}", grParams.getMode());
        final String plexRefusal = glycoReporterPlexRefusal(
            grParams.getMode() == GlycoReporterParams.Mode.DIA, fragDiaPanel.isRun(), fragDiaPanel.isPlex(),
            fragDiaPanel.isSkipQuant());
        if (plexRefusal != null) {
          SwingUtils.showErrorDialog(parent, plexRefusal, "GlycoReporter");
          return false;
        }
        final String glycanTypes;
        try {
          glycanTypes = tabGlyco.getGlycanTypesArgument();
        } catch (IllegalArgumentException ex) {
          SwingUtils.showErrorDialog(parent, "The glycan types on the Glyco tab have errors. Click Edit Glycan Types "
              + "to fix them.\n" + ex.getMessage(), "GlycoReporter");
          return false;
        }
        // Whether the quant tool matching the selected mode is enabled, and its settings GlycoReporter mirrors.
        final boolean sourceToolRunning;
        final Map<String, String> tmtConfig;
        switch (grParams.getMode()) {
          case TMT:
            sourceToolRunning = tmtiPanel.isRun();
            tmtConfig = tmtiPanel.formToConfig(wd.toString(), tmtiPanel.getSelectedLabel());
            break;
          case DIA:
            sourceToolRunning = anyDiaEngine;
            tmtConfig = null;
            break;
          case LFQ:
          default:
            sourceToolRunning = quantPanelLabelfree.isRunIonQuant();
            tmtConfig = null;
            break;
        }
        // DIA mode is given the dia-quant-output folder and reads whichever engine's input it holds:
        // FragDIA's precursor table or DIA-NN's report.tsv. It mirrors that engine's settings.
        final CmdGlycoReporter.DiaSettings diaSettings = fragDiaPanel.isRun()
            ? CmdGlycoReporter.DiaSettings.ofFragDia(fragDiaPanel.getSettings())
            : CmdGlycoReporter.DiaSettings.ofFragReporter(fragReporterPanel, diaNormalizeIntensity);
        final String rawFragDiaWarning = glycoReporterRawFragDiaWarning(
            grParams.getMode() == GlycoReporterParams.Mode.DIA, fragDiaPanel.isRun(),
            diaSettings.normalize());
        if (rawFragDiaWarning != null) {
          toConsole(Fragpipe.COLOR_RED, "WARNING: " + rawFragDiaWarning, true, tabRun.console);
        }
        return cmdGlycoReporter.configure(parent, wd, ramGb, grParams, sourceToolRunning,
            quantPanelLabelfree.toMap(), tmtConfig, diaSettings,
            wd.resolve(CmdFragDia.OUTPUT_DIR), downstreamFastaFile, glycanTypes);
      }
      return true;
    });

    // run FPOP-Reporter (extent-of-modification report generation) - after all quant tools, before Skyline
    final CmdFpopReporter cmdFpopReporter = new CmdFpopReporter(fpopReporterPanel.isRun(), wd);
    addConfig.accept(cmdFpopReporter, () -> {
      if (cmdFpopReporter.isRun()) {
        final FpopReporterParams frParams = fpopReporterPanel.getParams();
        // Auto mode: detect the concrete mode from whichever quant tool is enabled (TMT > DIA > LFQ).
        // Either DIA engine counts as DIA.
        final boolean anyDiaEngine = diannPanel.isRun() || fragDiaPanel.isRun();
        frParams.setMode(FpopReporterParams.resolveAutoMode(frParams.getMode(),
            quantPanelLabelfree.isRunIonQuant(), tmtiPanel.isRun(), anyDiaEngine));
        log.info("FPOP-Reporter mode: {}", frParams.getMode());
        // Whether the quant tool whose output the selected mode reads is enabled.
        final boolean sourceToolRunning;
        switch (frParams.getMode()) {
          case TMT:
            sourceToolRunning = tmtiPanel.isRun();
            break;
          case DIA:
            sourceToolRunning = anyDiaEngine;
            break;
          case LFQ:
          default:
            sourceToolRunning = quantPanelLabelfree.isRunIonQuant();
            break;
        }
        final Path diaReport = CmdFpopReporter.diaInput(wd, fragDiaPanel.isRun());
        return cmdFpopReporter.configure(parent, wd, ramGb, frParams, sourceToolRunning,
            diaReport, downstreamFastaFile);
      }
      return true;
    });

    // run Skyline
    final CmdSkyline cmdSkyline = new CmdSkyline(skylinePanel.isRun(), wd);
    addConfig.accept(cmdSkyline, () -> {
      if (cmdSkyline.isRun()) {
        // the report's config ran before this one, so its isRun() says whether it runs
        final boolean isDocumentBuilt = !skylinePanel.isSkipSkylineDocumentGeneration();
        boolean hasPsmTsv = false;
        if (isDocumentBuilt && !cmdPhilosopherReport.isRun()) {
          try {
            hasPsmTsv = Skyline.hasPsmTsv(wd);
          } catch (IOException | UncheckedIOException ex) {
            // the Skyline step searches the folder again, and stops with a message of its own if it finds none
            log.warn("Could not look for psm.tsv under {}: {}", wd, ex.toString());
            hasPsmTsv = true;
          }
        }
        final String refusal = skylineNoSearchResultsRefusal(isDocumentBuilt, reportPanel.isRun(),
            cmdPhilosopherReport.isRun(), hasPsmTsv, cmdFragDia.isRun() || cmdDiann.isRun());
        if (refusal != null) {
          SwingUtils.showErrorDialog(parent, refusal, "Skyline has no search results");
          return false;
        }
        return cmdSkyline.configure(parent,
            skylinePanel.getSkylinePath(),
            skylinePanel.getSkylineVersion(),
            jarPath,
            ramGb,
            skylinePanel.getModsMode(),
            skylinePanel.getPrecursorMassAnalyzer(),
            skylinePanel.getPrecursorTolerance(),
            skylinePanel.getProductMassAnalyzer(),
            skylinePanel.getFragmentTolerance(),
            skylinePanel.getRtTolerance(),
            skylinePanel.getLibraryProductIons(),
            skylinePanel.isRunSkylineQuant(),
            skylinePanel.isSkipSkylineDocumentGeneration(),
            isDryRun);
      }
      return true;
    });

    // run FragReporter over Skyline's exported quant CSV. A second node of the same type as the
    // DIA one: same tool, different input file and its own three settings from the Skyline panel.
    final CmdFragReporter cmdFragReporterSkyline = new CmdFragReporter(
        skylinePanel.isRun() && skylinePanel.isRunSkylineQuant() && skylinePanel.isRunFragReporter(),
        wd, CmdFragReporter.NAME_SKYLINE);
    addConfig.accept(cmdFragReporterSkyline, () -> {
      final String ddaWarning = skylineFragReporterDdaWarning(cmdFragReporterSkyline.isRun(),
          sharedLcmsFilesAll.stream().map(InputLcmsFile::getDataType).collect(Collectors.toList()));
      if (ddaWarning != null) {
        toConsole(Fragpipe.COLOR_RED, "WARNING: " + ddaWarning, true, tabRun.console);
        cmdFragReporterSkyline.setRun(false);
      }
      if (cmdFragReporterSkyline.isRun()) {
        return cmdFragReporterSkyline.configureSkylineReport(ramGb, skylinePanel.getModTag(),
            skylinePanel.getSiteProb(), skylinePanel.getFdr());
      }
      return true;
    });

    // run FragMeta
    final CmdFragMeta cmdFragMeta = new CmdFragMeta(tabDatabase.isRunFragMeta(), wd);
    addConfig.accept(cmdFragMeta, () -> {
      if (cmdFragMeta.isRun()) {
        return cmdFragMeta.configure(parent, 
            threads, 
            tabDatabase.getFastaPath(), 
            decoyTag, 
            tabDatabase.getFragMetaDbType(),
            tabDatabase.getFragMetaTaxonomyFile(),
            tabDatabase.getFragMetaMinUniqPeptCnt(),
            tabDatabase.getFragMetaMinDominanceRatio(),
            tabDatabase.getFragMetaHostName(),
            tabDatabase.getFragMetaIterations(),
            tabDatabase.getFragMetaCmdLineOpts());
      }
      return true;
    });


    // write sub mzML files
    final CmdWriteSubMzml cmdWriteSubMzml = new CmdWriteSubMzml(tabRun.isWriteSubMzml(), wd);
    addConfig.accept(cmdWriteSubMzml, () -> {
      cmdWriteSubMzml.setRun(cmdWriteSubMzml.isRun() && !sharedLcmsFileGroups.isEmpty());
      if (cmdWriteSubMzml.isRun()) {
        return cmdWriteSubMzml.configure(parent,
            extLibsThermo,
            extLibsBruker,
            jarPath,
            ramGb,
            threads,
            sharedLcmsFileGroups,
            tabRun.getSubMzmlProbThreshold(),
            tabMsf.isRun(),
            tabWorkflow.hasDataType("DIA"),
            tabWorkflow.hasDataType("GPF-DIA"),
            tabWorkflow.hasDataType("DIA-Lib"),
            tabWorkflow.hasDataType("DDA+"));
      }
      return true;
    });


    // export matched fragments: FragViz annotates each experiment's psm.tsv in place
    final CmdExportMatchedFragments cmdExportMatchedFragments = new CmdExportMatchedFragments(tabRun.isExportMatchedFragments(), wd);
    addConfig.accept(cmdExportMatchedFragments, () -> {
      if (cmdExportMatchedFragments.isRun()) {
        final List<String> unreadable = new ArrayList<>();
        final FragVizAnnotateParams annotateParams = tabRun.getFragVizAnnotateParams(unreadable);
        return cmdExportMatchedFragments.configure(parent, wd, threads, annotateParams, unreadable);
      }
      return true;
    });


    // package the results into a FragViz project (the summary report is written by the finalizer, once the log is saved)
    final CmdFragViz cmdFragViz = new CmdFragViz(tabRun.isSaveFragVizProject(), wd);
    addConfig.accept(cmdFragViz, () -> {
      if (cmdFragViz.isRun()) {
        return cmdFragViz.configure(wd, tabRun.isFragVizProjectIncludeRaw(), fragVizGlycanTypes());
      }
      return true;
    });


    // check if any incompatible tools are requested
    addCheck.accept(() -> {
      if (InputDataType.ImMsTimsTof == tabWorkflow.getInputDataType()) {
        // timsTOF data compatibility check
        List<CmdBase> incompatible = Seq.seq(graphOrder.vertexSet())
            .filter(CmdBase::isRun)
            .filter(cmd -> (cmd instanceof CmdFreequant) || (cmd instanceof CmdLabelquant)).toList();
        if (!incompatible.isEmpty()) {
          String s = Seq.seq(incompatible).map(CmdBase::getCmdName).distinct().toString(", ");
          if (Fragpipe.headless) {
            log.error("timsTOF data is currently not compatible with some of tools to be run: " + s);
            return false;
          } else {
            int confirmation = SwingUtils.showConfirmDialog(parent, new JLabel(SwingUtils.makeHtml(
                "timsTOF data is currently not compatible with some of tools to be run:\n"
                    + s + "\nTurn them off and continue?")));
            if (JOptionPane.YES_OPTION != confirmation) {
              return false;
            }
          }
          incompatible.forEach(cmd -> cmd.setRun(false));
        }
      }
      return true;
    });


    addToGraph(graphOrder, cmdStart, DIRECTION.IN);
    addToGraph(graphOrder, cmdCheckCentroid, DIRECTION.IN, cmdStart);
    addToGraph(graphOrder, cmdExtendedAAFastaEdit, DIRECTION.IN, cmdCheckCentroid);
    addToGraph(graphOrder, cmdUmpire, DIRECTION.IN, cmdCheckCentroid);
    addToGraph(graphOrder, cmdDiaTracer, DIRECTION.IN, cmdCheckCentroid);
    addToGraph(graphOrder, cmdMsfragger, DIRECTION.IN, cmdCheckCentroid, cmdUmpire);
    addToGraph(graphOrder, cmdMsfragger, DIRECTION.IN, cmdCheckCentroid, cmdDiaTracer);

    addToGraph(graphOrder, cmdDeNovo, DIRECTION.IN, cmdPhilosopherReport);
    addToGraph(graphOrder, cmdMSBooster, DIRECTION.IN, cmdMsfragger);
    addToGraph(graphOrder, cmdPeptideProphet, DIRECTION.IN, cmdMsfragger, cmdExtendedAAFastaEdit);
    addToGraph(graphOrder, cmdPercolator, DIRECTION.IN, cmdMsfragger, cmdMSBooster, cmdExtendedAAFastaEdit);
    addToGraph(graphOrder, cmdFragMeta, DIRECTION.IN, cmdPercolator);
    for (final CmdBase cmdPeptideValidation : new CmdBase[]{cmdPeptideProphet, cmdPercolator}) {
      addToGraph(graphOrder, cmdPtmProphetRs, DIRECTION.IN, cmdPeptideValidation);
      addToGraph(graphOrder, cmdProteinProphet, DIRECTION.IN, cmdPeptideValidation, cmdPtmProphetRs);
    }
    addToGraph(graphOrder, cmdPhilosopherDbAnnotate, DIRECTION.IN, cmdProteinProphet, cmdExtendedAAFastaEdit);
    addToGraph(graphOrder, cmdPhilosopherFilter, DIRECTION.IN, cmdPhilosopherDbAnnotate, cmdProteinProphet);
    for (final CmdBase cmdPeptideValidation : new CmdBase[]{cmdPeptideProphet, cmdPercolator})
      addToGraph(graphOrder, cmdIprophet, DIRECTION.IN, cmdPhilosopherReport, cmdPeptideValidation);
    addToGraph(graphOrder, cmdPhilosopherAbacus, DIRECTION.IN, cmdPhilosopherReport, cmdIprophet, cmdProteinProphet);
    addToGraph(graphOrder, cmdTmtFreequant, DIRECTION.IN, cmdPhilosopherFilter);
    addToGraph(graphOrder, cmdTmtLabelQuant, DIRECTION.IN, cmdPhilosopherFilter, cmdTmtFreequant);
    addToGraph(graphOrder, cmdPhilosopherReport, DIRECTION.IN, cmdPhilosopherFilter, cmdTmtFreequant, cmdTmtLabelQuant);
    addToGraph(graphOrder, cmdPtmshepherd, DIRECTION.IN, cmdPhilosopherReport, cmdPhilosopherAbacus, cmdExtendedAAFastaEdit);
    addToGraph(graphOrder, cmdPairScans, DIRECTION.IN, cmdPhilosopherReport, cmdPhilosopherAbacus);
    addToGraph(graphOrder, cmdOPair, DIRECTION.IN, cmdPairScans);
    addToGraph(graphOrder, cmdGlycoShepherd, DIRECTION.IN, cmdPhilosopherReport, cmdPhilosopherAbacus, cmdExtendedAAFastaEdit);
    // The glycan masses GlycoShepherd assigns, and the mass shifts PTM-Shepherd writes into Assigned Modifications,
    // go into IonQuant's --modlist after the tool that writes them and before every IonQuant.
    addModMassListAppendToGraph(graphOrder, cmdAppendFile, cmdGlycoShepherd, cmdIonquant, cmdTmtIonquant, cmdTmtIonquantIsobaric);
    addModMassListAppendToGraph(graphOrder, cmdAppendFilePtmShepherd, cmdPtmshepherd, cmdIonquant, cmdTmtIonquant, cmdTmtIonquantIsobaric);
    addToGraph(graphOrder, cmdMBGMatch, DIRECTION.IN, cmdPhilosopherReport, cmdPhilosopherAbacus, cmdGlycoShepherd, cmdOPair, cmdAppendFile);
    addToGraph(graphOrder, cmdIonquant, DIRECTION.IN, cmdPhilosopherReport, cmdPhilosopherAbacus, cmdPtmshepherd, cmdGlycoShepherd, cmdMBGMatch);
    // O-Pair and MBG rewrite psm.tsv, and with O-Pair on IonQuant reads the glycan masses from it
    // (no --modlist), so the MS1 run for TMT follows them as the label-free one does.
    addToGraph(graphOrder, cmdTmtIonquant, DIRECTION.IN, cmdPhilosopherReport, cmdPhilosopherAbacus, cmdPtmshepherd, cmdGlycoShepherd, cmdOPair, cmdMBGMatch);
    addToGraph(graphOrder, cmdTmtIonquantIsobaric, DIRECTION.IN, cmdPhilosopherReport, cmdPhilosopherAbacus, cmdPtmshepherd, cmdGlycoShepherd, cmdIonquant);
    addToGraph(graphOrder, cmdTmt, DIRECTION.IN, cmdPhilosopherReport, cmdTmtFreequant, cmdTmtLabelQuant, cmdPhilosopherAbacus, cmdPtmshepherd, cmdGlycoShepherd, cmdTmtIonquant, cmdTmtIonquantIsobaric);
    // GlycoShepherd and PTM-Shepherd can rewrite psm.tsv (glycan assignment puts the glycan into
    // Assigned Modifications), and FragSpecLib places labile modifications by what that file says,
    // so it reads psm.tsv after them, as IonQuant does.
    addToGraph(graphOrder, cmdFragSpecLib, DIRECTION.IN, cmdPhilosopherReport, cmdOPair, cmdExtendedAAFastaEdit, cmdGlycoShepherd, cmdPtmshepherd);
    addToGraph(graphOrder, cmdMSFraggerDigest, DIRECTION.IN, cmdFragSpecLib);
    addToGraph(graphOrder, cmdTransferLearning, DIRECTION.IN, cmdFragSpecLib, cmdMSFraggerDigest, cmdExtendedAAFastaEdit);
    addToGraph(graphOrder, cmdDiann, DIRECTION.IN, cmdFragSpecLib, cmdTransferLearning, cmdExtendedAAFastaEdit);
    // FragDIA is the alternative DIA quantification engine, so it sits where DIA-NN sits: after
    // the spectral library is built, and before everything that consumes dia-quant-output.
    addToGraph(graphOrder, cmdFragDia, DIRECTION.IN, cmdFragSpecLib, cmdTransferLearning, cmdExtendedAAFastaEdit);
    // FragReporter reads the precursor report DIA-NN wrote.
    addToGraph(graphOrder, cmdFragReporter, DIRECTION.IN, cmdDiann);
    addToGraph(graphOrder, cmdGlycoReporter, DIRECTION.IN, cmdPhilosopherReport, cmdPhilosopherAbacus, cmdGlycoShepherd, cmdMBGMatch, cmdOPair, cmdIonquant, cmdTmt, cmdTmtIonquant, cmdTmtIonquantIsobaric, cmdTmtFreequant, cmdTmtLabelQuant, cmdDiann, cmdFragDia, cmdFragReporter);     // GlycoReporter rolls up the quant tool outputs, so it must run after all of them.
    addToGraph(graphOrder, cmdFpopReporter, DIRECTION.IN, cmdPhilosopherReport, cmdPhilosopherAbacus, cmdGlycoShepherd, cmdMBGMatch, cmdOPair, cmdIonquant, cmdTmt, cmdTmtIonquant, cmdTmtIonquantIsobaric, cmdTmtFreequant, cmdTmtLabelQuant, cmdDiann, cmdFragDia, cmdFragReporter);     // FPOP-Reporter computes EOM from the quant tool outputs, so it must run after all of them.
    addToGraph(graphOrder, cmdSkyline, DIRECTION.IN, cmdDiann, cmdFragDia, cmdFragReporter, cmdFragSpecLib, cmdPhilosopherReport, cmdGlycoReporter, cmdFpopReporter);
    addToGraph(graphOrder, cmdFragReporterSkyline, DIRECTION.IN, cmdSkyline);   // reads the CSV Skyline exports
    addToGraph(graphOrder, cmdWriteSubMzml, DIRECTION.IN, cmdPhilosopherReport);
    // Restore extended-AA names must run at the end, after every tool that writes or reads result files.
    addToGraph(graphOrder, cmdExtendedAAResultsEdit, DIRECTION.IN, cmdPhilosopherReport, cmdPhilosopherAbacus, cmdIonquant, cmdTmt, cmdTmtIonquant, cmdTmtIonquantIsobaric, cmdTmtFreequant, cmdTmtLabelQuant, cmdDiann, cmdFragDia, cmdFragReporter, cmdGlycoReporter, cmdFpopReporter, cmdGlycoShepherd, cmdOPair, cmdMBGMatch, cmdPtmshepherd, cmdFragSpecLib, cmdSkyline, cmdFragReporterSkyline, cmdExportMatchedFragments, cmdWriteSubMzml);
    // FragViz annotates psm.tsv in place, after the report and every tool that reads or rewrites
    // psm.tsv (PSM_TSV_READERS): the columns it appends break IonQuant's isobaric quant. It goes
    // after the readers are in the graph. The FragViz project runs after every vertex (below), so it
    // packs the annotated psm.tsv.
    addPsmTsvAnnotationToGraph(graphOrder, cmdPhilosopherReport, cmdExportMatchedFragments);
    // The FragNovo merge rewrites psm.tsv, so it runs after FragNovo and before every tool after
    // Philosopher's report that reads psm.tsv, rewrites it, or reads a report built from it
    // (PSM_TSV_READERS); it goes last so that all of them are in the graph.
    // O-Pair, when it rewrites psm.tsv, keys the rows by scan alone, so a de novo row that shares a scan
    // with a database PSM at another charge loses one of the two rows: an accepted limitation.
    addDeNovoMergeToGraph(graphOrder, cmdDeNovo, cmdDeNovoMerge);

    // compose graph of required dependencies
    final Graph<CmdBase, DefEdge> graphDeps = new DirectedAcyclicGraph<>(DefEdge.class);
    addToGraph(graphDeps, cmdPhilosopherFilter, DIRECTION.OUT, cmdPhilosopherDbAnnotate);
    addToGraph(graphDeps, cmdTmtFreequant, DIRECTION.OUT, cmdPhilosopherFilter, cmdPhilosopherReport);
    addToGraph(graphDeps, cmdTmtLabelQuant, DIRECTION.OUT, cmdPhilosopherFilter, cmdPhilosopherReport);
    //addToGraph(graphDeps, cmdTmt, DIRECTION.OUT, cmdPhilosopherFilter);


    // run pre-checks (after both graphs are built
    for (IConfig preConfig : checks) {
      if (runToken.isCancelled() || !preConfig.config()) {
        return false;
      }
    }

    // turn on all required dependencies
    List<CmdBase> origins = Seq.seq(graphDeps.vertexSet())
        .filter(CmdBase::isRun) // those that are run
        .filter(cmd -> graphDeps.outDegreeOf(cmd) > 0) // and are dependent on something
        .toList();
    log.debug("Starting points:\n\t{}", Seq.seq(origins).toString("\n\t"));

    for (CmdBase origin : origins) {
      log.debug("Traversing from starting point: [{}]", origin);
      ClosestFirstIterator<CmdBase, DefEdge> it = new ClosestFirstIterator<>(graphDeps, origin);
      while (it.hasNext()) {
        CmdBase next = it.next();
        log.debug("Next traversal node: [{}]", next);
        if (!next.isRun()) {
          log.warn(
              "Command [{}] is a required dependency of [{}]. Will be run despite being switched off.",
              next.getCmdName(), origin.getCmdName());
          next.setRun(true);
        }
      }
    }

    // run() let a missing or unusable FASTA through because some tools work without one. Stop here,
    // with the usual FASTA message, if any tool that will run needs it, including dependencies
    // switched on above.
    if (fastaFile == null) {
      if (FastaRequirement.isRequired(commands)) {
        if (checkFasta(parent, Bus.getStickyEvent(NoteConfigDatabase.class)) != null) {
          log.error("The FASTA file became available while the run was being set up. Please run again.");
        }
        return false;
      }
      log.info("No usable FASTA file is set; none of the enabled tools needs one.");
    }

    // run all configs, this will determine which commadns use Phi and in which directories
    for (CmdBase cmd : commands) {
      IConfig config = cmd.getConfig();
//      if (config != null && cmd.isRun()) {
      if (config != null) { // each config action takes care by itself about checking if isRun is true
        if (runToken.isCancelled() || !config.config()) {
          return false;
        }
      }
    }
    // now the shared `usePhi` object should have all the paths where Phi is invoked.

    // special treatment of phi workspace
    // run Philosopher clean/init in all directories where Philosopher will be invoked

    CmdBase firstPhiDependentCmd = null;
    CmdBase lastPhiDependentCmd = null;
    for (TopologicalOrderIterator<CmdBase, DefEdge> it = new TopologicalOrderIterator<>(
        graphOrder); it.hasNext(); ) {
      CmdBase cmd = it.next();
      if (cmd.usesPhi()) {
        if (firstPhiDependentCmd == null) {
          firstPhiDependentCmd = cmd;
        }
        lastPhiDependentCmd = cmd;
      }
    }

    if (usePhi != null && usePhi.isUsed()) {
      for (Path pathPhiIsRunIn : usePhi.getWorkDirs()) {

        CmdPhilosopherWorkspaceCleanInit cmdPhiCleanInit = new CmdPhilosopherWorkspaceCleanInit(
            usePhi.isUsed(), "Phi wrk clean, init", pathPhiIsRunIn);
        cmdPhiCleanInit.configure(usePhi);
        addToGraph(graphOrder, cmdPhiCleanInit, DIRECTION.IN, cmdStart); // needs to run at start
        if (firstPhiDependentCmd != null) {
          addToGraph(graphOrder, firstPhiDependentCmd, DIRECTION.IN, cmdPhiCleanInit); // and before first command that uses phi
        }
//      for (CmdBase cmd : commands) {
//        if (cmd.usesPhi()) {
//          graphOrder.addEdge(cmdPhiCleanInit, cmd);
//        }
//      }

        CmdPhilosopherWorkspaceClean cmdPhiClean = new CmdPhilosopherWorkspaceClean(
            usePhi.isUsed(), "Phi wrk clean", pathPhiIsRunIn);
        cmdPhiClean.configure(usePhi);

        if (lastPhiDependentCmd != null) {
          // clean runs after last command that uses Phi
          log.debug("Determined that the last command in graph to use Phi is: [{}]",
              lastPhiDependentCmd.getCmdName());
          addToGraph(graphOrder, cmdPhiClean, DIRECTION.IN, lastPhiDependentCmd);
        } else {
          log.warn("No command was found to use Philosopher.");
        }
      }
    }

    // The FragViz project packs what every other step wrote, so it runs last: after every vertex,
    // including the Philosopher workspace steps just added and FragViz's annotation of psm.tsv, so
    // the project carries the matched fragments.
    addAfterEveryOther(graphOrder, cmdFragViz);


    // all graphs are constructed
//    if (Version.isDevBuild()) {
//      // org.jgrapht.nio.graphml.GraphMLExporter
//
//      final JGraphXAdapter2<CmdBase, DefEdge> adapter = new JGraphXAdapter2<>(graphOrder);
//
//      mxGraph mxGraph = new mxGraph(adapter.getModel()) {
//        @Override public String convertValueToString(Object cell) {
////          log.info("convertValueToString called for type: {}", cell.getClass().getCanonicalName());
//          if (cell instanceof mxCell) {
//            Object value = ((mxCell) cell).getValue();
//            if (value instanceof CmdBase) {
//              CmdBase cmd = (CmdBase) value;
//              String relWd = wd.relativize(cmd.getWd()).toString();
//              //return StringUtils.isBlank(relWd) ? String.format("%s", value.toString()) : String.format("%s\n[%s]", value.toString(), relWd);
//              return String.format("%s", cmd.getTitle());
//            }
////            log.info("Object cell mxCell getValue is type: {}", value.getClass().getCanonicalName());
//          }
//
//          return super.convertValueToString(cell);
//        }
//
//        /**
//         * Returns an array of key, value pairs representing the cell style for the
//         * given cell. If no string is defined in the model that specifies the style,
//         * then the default style for the cell is returned or <EMPTY_ARRAY>, if not
//         * style can be found.
//         *
//         * @param cell Cell whose style should be returned.
//         * @return Returns the style of the cell.
//         */
//        @Override
//        public Map<String, Object> getCellStyle(Object cell) {
//          Map<String, Object> cellStyle = super.getCellStyle(cell);
//          if (cell instanceof mxCell) {
//            Object value = ((mxCell) cell).getValue();
//            if (value instanceof CmdBase) {
//              CmdBase cmd = (CmdBase) value;
//              // example: fillColor=green
//              cellStyle = new HashMap<>(cellStyle);
//              String color = cmd.isRun() ? "#d5f7de" : "#f5e7d5";
//              cellStyle.put("fillColor", color);
//            }
//          }
//          return cellStyle;
//        }
//      };
//      mxGraph.setAutoSizeCells(true);
//
//
//      // Overrides method to create the editing value
//      final mxGraphComponent graphComponent = new mxGraphComponent(mxGraph) {
//
//      };
//
//      ActionListener actionLayout = e -> {
//        mxHierarchicalLayout layout = new mxHierarchicalLayout(adapter);
//        Object cell = adapter.getSelectionCell();
//        if (cell == null || adapter.getModel().getChildCount(cell) == 0) {
//          cell = adapter.getDefaultParent();
//        }
//        adapter.getModel().beginUpdate();
//        try {
//          long t0 = System.currentTimeMillis();
//          layout.execute(cell);
//        } finally {
//          mxMorphing morph = new mxMorphing(graphComponent, 20, 1.2, 20);
//          morph.addListener(mxEvent.DONE, (sender, evt) -> adapter.getModel().endUpdate());
//          morph.startAnimation();
//        }
//      };
//
//      JFrame graphFrame = new JFrame("Graph");
//      Fragpipe.decorateFrame(graphFrame);
//      graphFrame.setLayout(new BorderLayout());
//
//      mxHierarchicalLayout layout = new mxHierarchicalLayout(adapter);
//      layout.execute(adapter.getDefaultParent());
//
//      graphFrame.add(UiUtils.createButton("Layout", actionLayout), BorderLayout.NORTH);
//      graphFrame.add(graphComponent, BorderLayout.CENTER);
//
//      graphFrame.setDefaultCloseOperation(JFrame.DISPOSE_ON_CLOSE);
//      graphFrame.pack();
//      graphFrame.setVisible(true);
//    }


    // make sure that all subfolders are created for groups/experiments
    if (!isDryRun) {
      List<Path> paths = Stream
          .concat(sharedPepxmlFiles.values().stream().flatMap(List::stream),
              sharedMapGroupsToProtxml.values().stream())
          .map(Path::getParent).collect(Collectors.toList());
      try {
        for (Path path : paths) {
          if (!Files.exists(path)) {
            Files.createDirectories(path);
          }
        }
      } catch (IOException e) {
        if (Fragpipe.headless) {
          log.error("Not all directories could be created: " + e.getMessage());
        } else {
          JOptionPane.showMessageDialog(parent, "Not all directories could be created:\n" + e.getMessage());
        }
        return false;
      }
    }

    return true;
  }

  private static boolean checkDbConfig(JComponent parent, boolean runPerconator, boolean runPeptideProphet, boolean runReport) {
    NoteConfigDatabase n;
    try {
      n = Fragpipe.getSticky(NoteConfigDatabase.class);
    } catch (NoStickyException e) {
      SwingUtils.showErrorDialog(parent, "Database not configured", "Database config error");
      return false;
    }

    String fastaPath = checkFasta(parent, n);
    if (fastaPath == null) {
      return false;
    }

    if (n.numEntries == 0) {
      SwingUtils.showErrorDialog(parent, "Database looks to be empty", "Database config error");
      return false;
    }

    if (!n.isBigDatabase) {
      double decoysPercentage = (n.decoysCnt / (double) n.numEntries);
      if (decoysPercentage <= 0) {
        if (Fragpipe.headless) {
          log.error("No decoys found in the FASTA file.");
          return false;
        } else {
          if (runPerconator) {
            SwingUtils.showErrorDialog(parent, "No decoys found in the FASTA file.<br>Percolator was enabled.<br>Please check protein database tab.", "No decoys");
            return false;
          } else if (runPeptideProphet || runReport) {
            int confirm = SwingUtils.showConfirmDialog(parent, new JLabel(
                "<html>No decoys found in the FASTA file.<br>PeptideProphet or FDR filter and report was enabled.<br>Please check protein database tab.<br><br>You can also continue as-is, but FDR analysis will fail. Do you want to continue?"));
            return JOptionPane.YES_OPTION == confirm;
          }
        }
      } else if (decoysPercentage >= 1) {
        if (Fragpipe.headless) {
          log.error("All FASTA entries seem to be decoys.");
          return false;
        } else {
          int confirm = SwingUtils.showConfirmDialog(parent, new JLabel(
              "<html>All FASTA entries seem to be decoys.<br>\n" +
                  "Please check protein database tab.<br><br><br>\n" +
                  "You can also continue as-is, but FDR analysis will fail. Do you want to continue?"));
          return JOptionPane.YES_OPTION == confirm;
        }
      } else if (decoysPercentage < 0.4 || decoysPercentage > 0.6) {
        DecimalFormat dfPct = new DecimalFormat("##.#'%'");
        if (Fragpipe.headless) {
          log.error("FASTA file contains " + dfPct.format(decoysPercentage * 100) + " decoys.");
          return false;
        } else {
          int confirm = SwingUtils.showConfirmDialog(parent, new JLabel(
              "<html>FASTA file contains " + dfPct.format(decoysPercentage * 100) + " decoys.<br>\n" +
                  "Please check protein database tab.<br><br><br>\n" +
                  "You can also continue as-is, if that's what you're expected.<br>\n"
                  + "Do you want to continue?"));
          return JOptionPane.YES_OPTION == confirm;
        }
      }
    }

    return true;
  }
}
