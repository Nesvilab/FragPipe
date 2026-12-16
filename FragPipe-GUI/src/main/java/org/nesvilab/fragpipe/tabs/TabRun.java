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

package org.nesvilab.fragpipe.tabs;

import static org.nesvilab.fragpipe.Fragpipe.getStickyStrict;
import static org.nesvilab.fragpipe.Version.PROGRAM_TITLE;
import static org.nesvilab.fragpipe.tabs.TabWorkflow.loadCustomWorkflow;
import static org.nesvilab.fragpipe.tabs.TabWorkflow.manifestLoad;

import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.HeadlessStep;
import org.nesvilab.fragpipe.PlatformBinary;
import org.nesvilab.fragpipe.FragpipeRun;
import org.nesvilab.fragpipe.Version;
import org.nesvilab.fragpipe.api.BackgroundQueue;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.PropsFile;
import org.nesvilab.fragpipe.cmd.PbiBuilder;
import org.nesvilab.fragpipe.cmd.ProcessBuilderInfo;
import org.nesvilab.fragpipe.messages.*;
import org.nesvilab.fragpipe.process.ProcessResult;
import org.nesvilab.fragpipe.runqueue.QueueEntry;
import org.nesvilab.fragpipe.runqueue.QueueLauncher;
import org.nesvilab.fragpipe.runqueue.QueueStore;
import org.nesvilab.fragpipe.runqueue.RunQueue;
import org.nesvilab.fragpipe.runqueue.RunQueueModel;
import org.nesvilab.fragpipe.runqueue.RunQueuePanel;
import org.nesvilab.fragpipe.theme.Spacing;
import org.nesvilab.fragpipe.tools.fragviz.FragVizAnnotateDialog;
import org.nesvilab.fragpipe.tools.fragviz.FragVizAnnotateParams;
import org.nesvilab.fragpipe.tools.fragviz.FragVizAnnotateStore;
import org.nesvilab.fragpipe.tools.philosopher.ReportPanel;
import org.nesvilab.fragpipe.util.BatchRun;
import org.nesvilab.fragpipe.util.JobFiles;
import org.nesvilab.fragpipe.util.SDRFtable;
import org.nesvilab.utils.PathUtils;
import org.nesvilab.utils.StringUtils;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.*;
import org.nesvilab.utils.swing.FileChooserUtils.FcMode;

import java.awt.Color;
import java.awt.Component;
import java.awt.Desktop;
import java.awt.Dimension;
import java.awt.Font;
import java.awt.event.ActionEvent;
import java.awt.event.MouseAdapter;
import java.awt.event.MouseEvent;
import java.io.BufferedWriter;
import java.io.File;
import java.io.IOException;
import java.net.URI;
import java.nio.file.FileAlreadyExistsException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.nio.file.StandardOpenOption;
import java.text.SimpleDateFormat;
import java.util.*;
import java.util.function.IntSupplier;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import javax.swing.JButton;
import javax.swing.JCheckBox;
import javax.swing.JFileChooser;
import javax.swing.JMenuItem;
import javax.swing.JOptionPane;
import javax.swing.JPanel;
import javax.swing.JPopupMenu;
import javax.swing.JScrollPane;
import javax.swing.JSplitPane;
import javax.swing.SwingUtilities;
import javax.swing.UIManager;
import javax.swing.border.TitledBorder;

import com.formdev.flatlaf.util.UIScale;
import net.miginfocom.layout.AC;
import net.miginfocom.layout.CC;
import net.miginfocom.layout.LC;
import net.miginfocom.swing.MigLayout;
import org.apache.commons.lang3.exception.ExceptionUtils;
import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.ThreadMode;
import org.jooq.lambda.Seq;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class TabRun extends JPanelWithEnablement {

  private static final Logger log = LoggerFactory.getLogger(TabRun.class);
  public static final MigUtils mu = MigUtils.get();
  public static final String TAB_PREFIX = "tab-run.";
  private static final String LAST_WORK_DIR = "workdir.last-path";
  private static final String PROP_FILECHOOSER_LAST_PATH = TAB_PREFIX + "filechooser.last-path";
  // FragViz: the native Tauri result viewer. Per-OS binaries live under tools/supporting/fragviz/{windows,linux}/.
  // On Linux this is the command-line FragViz, which needs only glibc; it hands a window request to
  // fragviz-gui-linux-x86_64 beside it, so the viewer button and the headless steps call the same file.
  public static final PlatformBinary FRAGVIZ = new PlatformBinary(
      "tools/supporting/fragviz/windows/fragviz-windows-x86_64.exe", "tools/supporting/fragviz/linux/fragviz-linux-x86_64");

  public final TextConsole console;
  Color defTextColor;
  public UiText uiTextWorkdir;
  private UiCheck uiCheckDryRun;
  private UiCheck uiCheckDeleteTempFiles;
  public UiCheck uiCheckWriteSubMzml;
  public UiSpinnerDouble uiSpinnerProbThreshold;
  private JButton btnRun;
  private JButton btnStop;
  private JButton btnSaveJob;
  private UiCheck uiCheckExportMatchedFragments;
  private JButton btnAnnotationSettings;
  /** The annotation settings dialog's values, saved and loaded with the tab's controls. */
  private FragVizAnnotateStore fragVizAnnotateStore;
  private UiCheck uiCheckSaveFragVizProject;
  private UiCheck uiCheckFragVizProjectIncludeRaw;
  private JPanel pTop;
  private JPanel pConsole;
  private UiCheck uiCheckWordWrap;
  /** Whether the viewer the Downstream tab's FragViz button opened is open: the button waits for it to close. */
  private volatile boolean fragVizOpen;
  private TabDownstream tabDownstream;
  private UiCheck uiCheckSaveSDRF;
  private UiCombo uiComboSDRFtype;
  private UiText uiTextJobName;
  /** The runs Run starts or adds, one at a time; the console shows the one running, or the one that ran last. */
  private RunQueue runQueue;
  private QueueLauncher queueLauncher;
  private RunQueuePanel queuePanel;
  private TitledBorder consoleBorder;
  /** Whether a run is live, as {@link MessageRunButtonEnabled} says: a run of the queue, a dry run or a Downstream run. */
  private volatile boolean runLive;
  /** When Run was last pressed, in ms since the epoch: a double click adds one run. */
  private long lastRunClick;

  public TabRun(TextConsole console, TabDownstream tabDownstream) {
    this.console = console;
    this.tabDownstream = tabDownstream;
    init();
    initMore();
  }

  private void initMore() {
    //SwingUtils.renameDeep(this, false, TAB_PREFIX, null);
    Bus.registerQuietly(this);
    if (!Fragpipe.headless) {
      Bus.register(queueLauncher);
    }
    Bus.postSticky(this);
  }

  private void clearConsole() {
    console.setText("");
  }

  public String getWorkdirText() {
    return uiTextWorkdir.getNonGhostText();
  }

  @Subscribe(threadMode = ThreadMode.BACKGROUND)
  public void on(MessageClearConsole m) {
    clearConsole();
  }

  @Subscribe(threadMode = ThreadMode.BACKGROUND)
  public void on(MessageRunButtonEnabled m) {
    runLive = !m.isEnabled;
    if (!Fragpipe.headless) { // nothing is shown, and the event thread would keep the JVM alive
      SwingUtilities.invokeLater(this::updateRunControls);
    }
  }

  /**
   * While a run of the queue runs, Run adds the next run to the queue, and Stop stops the running run.
   * Another run, such as a dry run or a run of the Downstream tab, greys out Run until it ends. The
   * Downstream tab's FragViz button and Run wait until no run is live.
   */
  private void updateRunControls() {
    final boolean queueBusy = runQueue.isBusy();
    final boolean idle = !queueBusy && !runLive;
    btnRun.setEnabled(queueBusy || !runLive);
    btnStop.setEnabled(!idle);
    tabDownstream.btnOpenFragViz.setEnabled(idle && !fragVizOpen);
    tabDownstream.btnRun.setEnabled(idle);
    btnRun.setToolTipText(runQueue.wouldRunInWindow()
        ? "Run with these settings. Pressed again during the run, Run adds the next run to the queue."
        : "<html>Add a run with these settings to the end of the queue.<br/>It runs as a headless FragPipe once the runs ahead of it have run,<br/>so the settings can be changed for the next run meanwhile.");
  }

  /** Run: runs the settings now, in this window, or adds them to the queue if a run of the queue is running or waiting. */
  private void actionRun() {
    final long now = System.currentTimeMillis();
    if (now - lastRunClick < 600) {
      return; // a double click must not add the run twice
    }
    lastRunClick = now;
    if (isDryRun()) {
      if (runQueue.isBusy()) {
        SwingUtils.showInfoDialog(this, "A dry run cannot start while a run of the queue is running.\nUncheck Dry run to add the run to the queue.", "Dry run");
        return;
      }
      consoleBorder.setTitle("Console");
      pConsole.repaint();
      Bus.post(new MessageRun(true)); // greys out Run until it ends, once it has begun
      return;
    }
    final Path wd = FragpipeRun.validateWd(this, getWorkdirText()); // says why not, as the run would
    if (wd == null) {
      return;
    }
    final QueueEntry entry;
    if (runQueue.wouldRunInWindow()) {
      entry = QueueEntry.inWindow(wd);
      runQueue.runInWindow(entry);
    } else {
      final BatchRun job = snapshotForQueue(wd);
      if (job == null) {
        return;
      }
      entry = QueueEntry.headless(job);
      runQueue.addAndRun(entry);
    }
    queuePanel.reveal(entry);
  }

  @Subscribe(threadMode = ThreadMode.BACKGROUND)
  public void on(MessagePrintToConsole m) {
    if (Fragpipe.headless) {
      synchronized (System.out) {
        // Wrap over-long lines before writing to stdout too (symmetric with the console wrap done
        // inside TextConsole.append below). Without this, echoing the fragpipe.config of a large
        // glycan database issues a single multi-hundred-KB write to the process's stdout pipe; in
        // batch mode each job is a `fragpipe --headless` subprocess whose stdout is a finite OS pipe,
        // so if the parent ever drains slowly that one giant write can block on pipe backpressure.
        // wrapLongLines is O(n) and a no-op (no copy) for the common short-line case.
        System.out.print(TextConsole.wrapLongLines(m.text, TextConsole.MAX_LINE_LENGTH));
        if (m.addNewline) {
          System.out.println();
        }
      }
      // Still append to the (never-displayed) console document: the headless log file is produced
      // from console.getText() in saveLogToFile(). But skip the revalidate()/repaint below - it is
      // pure display work that is useless with no visible window and it needlessly drives the
      // non-daemon AWT Event Dispatch Thread that otherwise keeps the JVM alive after the run ends.
      m.console.append(m.color, m.text);
      if (m.addNewline) {
        m.console.append("\n");
      }
      return;
    }

    m.console.append(m.color, m.text);
    if (m.addNewline) {
      m.console.append("\n");
    }
    m.console.getParent().getParent().revalidate();
  }

  @Subscribe(threadMode = ThreadMode.ASYNC)
  public void on(MessageRun m) {
    final int returnCode = runReportingFailure(() -> FragpipeRun.run(m), console);
    if (Fragpipe.headless && returnCode != 0) {
      BackgroundQueue.awaitQueued(); // so that stdout and the log get why the run failed
      System.exit(returnCode);
    }
    // FragpipeRun.run() only configures the pipeline and hands the processes off to ProcessManager,
    // which runs them asynchronously; for a real run the work is NOT finished when run() returns.
    // ProcessManager.submit() counts down runDone when its queue fully drains (the true end of the
    // run), so releasing the latch here too would let headless mode exit before the pipeline
    // finishes (it would quit right after the first task starts). Only release it here for a dry
    // run, where no processes are started and there is nothing for ProcessManager to signal.
    if (m.isDryRun) {
      if (Fragpipe.headless) {
        BackgroundQueue.awaitQueued(); // the commands it printed, before the JVM exits
      }
      Fragpipe.runDone.countDown();
    }
  }

  /** If the run throws, says so, and returns 1 in headless mode (which would otherwise wait forever) or rethrows in the GUI. */
  static int runReportingFailure(IntSupplier run, TextConsole console) {
    try {
      return run.getAsInt();
    } catch (RuntimeException | Error e) {
      log.error("The run failed", e);
      MessagePrintToConsole.toConsole(Fragpipe.COLOR_RED, "The run failed: " + e, true, console);
      if (!Fragpipe.headless) {
        throw e;
      }
      return 1;
    }
  }

  private JPanel createPanelTop(TextConsole console) {
    uiTextWorkdir = FieldWidth.set(UiUtils.uiTextBuilder().cols(30).create(), FieldWidth.FILL);
    FormEntry feWorkdir = mu.feb("workdir", uiTextWorkdir).label("Output dir").tooltip("Processing results will be stored in this directory").create();
    JButton btnBrowse = feWorkdir.browseButton(() -> FileChooserUtils.builder("Select output directory").mode(FcMode.DIRS_ONLY).multi(false).paths(Stream.of(uiTextWorkdir.getNonGhostText(), Fragpipe.propsVar().getProperty(LAST_WORK_DIR))).create(), "Select output directory", selected -> {
      uiTextWorkdir.setText(selected.get(0).toString());
    });
    JButton btnOpenInFileManager = UiUtils.createButton("Open in file manager", e -> {
      String text = uiTextWorkdir.getNonGhostText();
      if (StringUtils.isBlank(text)) {
        SwingUtils.showInfoDialog(TabRun.this, "Empty path", "Does not exist");
        return;
      }
      Path existing = PathUtils.existing(text);
      if (existing == null) {
        SwingUtils.showInfoDialog(TabRun.this, "Path:\n'" + text + "'\nDoes not exist", "Does not exist");
        return;
      }
      try {
        Desktop.getDesktop().open(existing.toFile());
      } catch (IOException ex) {
        SwingUtils.showErrorDialog(TabRun.this, "Could not open path in system file browser.", "Error");
        return;
      }
    });

    if (Fragpipe.headless) {
      uiTextWorkdir.setText(Fragpipe.workdir);
    }

    uiCheckDryRun = UiUtils.createUiCheck("Dry run", false);
    uiCheckDryRun.setToolTipText("<html>Check the settings and print the commands of the run's steps in the console, without running them.<br/>"
        + "It does not save the run's manifest, workflow or job file in the output directory.");

    uiCheckDeleteTempFiles = UiUtils.createUiCheck("Delete temp files", false);
    uiCheckDeleteTempFiles.setName(TAB_PREFIX + "delete_temp_files");
    uiCheckDeleteTempFiles.setToolTipText(SwingUtils.makeHtml( // what RunTempFiles deletes
        "When the run has finished, also delete MSFragger's pepXML and pin files, and the .tsv files named after\n"
            + "a searched file, in the output directory.\n"
            + "Every run deletes the calibrated spectra (_calibrated.mzML and _calibrated.mzBIN), Philosopher's .meta\n"
            + "folders, and the db.bin, temp-psm.tsv and .pair files, whether or not this is checked."));

    uiCheckWriteSubMzml = UiUtils.createUiCheck("Write sub mzML", false);
    FormEntry feWriteSubMzml = mu.feb(uiCheckWriteSubMzml).name(TAB_PREFIX + "write_sub_mzml").label("Write sub mzML").tooltip(
        "Write the scans that were not identified to an mzML file per input (&lt;input&gt;_sub.mzML) in the output directory.\n"
            + "Needs MSFragger, and mzML, mzXML or Thermo .raw input.\n"
            + "Checking it also checks Print decoys (Validation tab), so that the scans of decoy PSMs that pass\n"
            + "the FDR filter count as identified; unchecking it unchecks Print decoys.").create();

    uiCheckExportMatchedFragments = UiUtils.createUiCheck("Export matched fragments", false);
    mu.feb(uiCheckExportMatchedFragments)
        .name(TAB_PREFIX + "export_matched_fragments")
        .label("Export matched fragments")
        .tooltip("FragViz writes each PSM's matched fragment ions into the psm.tsv files: the ions, their observed\n"
            + "and theoretical m/z, intensities and ppm errors.\n"
            + "By default it annotates all ions using the search's ion series and fragment tolerance.\n"
            + "Use Annotation settings... to change them, or to match the ions using MSFragger's settings.")
        .create();

    fragVizAnnotateStore = new FragVizAnnotateStore();
    btnAnnotationSettings = new JButton("Annotation settings...") {
      @Override
      public String getToolTipText(MouseEvent event) {
        return SwingUtils.makeHtml("How FragViz annotates the matched fragments.\nNow: "
            + fragVizAnnotateStore.get(new ArrayList<>()).describe());
      }
    };
    btnAnnotationSettings.setToolTipText("How FragViz annotates the matched fragments."); // registers it for tooltips
    btnAnnotationSettings.addActionListener(e -> actionBtnAnnotationSettings());
    btnAnnotationSettings.setEnabled(uiCheckExportMatchedFragments.isSelected());
    uiCheckExportMatchedFragments.addItemListener(e -> btnAnnotationSettings.setEnabled(uiCheckExportMatchedFragments.isSelected()));

    uiCheckSaveFragVizProject = UiUtils.createUiCheck("Save FragViz project", false);
    mu.feb(uiCheckSaveFragVizProject)
        .name(TAB_PREFIX + "save_fragviz_project")
        .label("Save FragViz project")
        .tooltip("After the run, package the results into a FragViz project file in the output directory,\n"
            + "named after it (&lt;output dir name&gt;.fragviz), to open in FragViz on another computer.\n"
            + "Without raw data, the project records where the raw files are, and the spectra can be\n"
            + "viewed only where those files can be found.")
        .create();

    uiCheckFragVizProjectIncludeRaw = UiUtils.createUiCheck("Include raw data", false);
    mu.feb(uiCheckFragVizProjectIncludeRaw)
        .name(TAB_PREFIX + "fragviz_project_include_raw")
        .label("Include raw data")
        .tooltip("Embed the raw data in the FragViz project, so the spectra can be viewed without the original files.\n"
            + "Each run's spectra are converted to FragViz's mzBIN format, and Bruker .d folders are stored whole,\n"
            + "so the project can be much larger.")
        .create();
    uiCheckFragVizProjectIncludeRaw.setEnabled(uiCheckSaveFragVizProject.isSelected());
    uiCheckSaveFragVizProject.addItemListener(e -> uiCheckFragVizProjectIncludeRaw.setEnabled(uiCheckSaveFragVizProject.isSelected()));

    uiSpinnerProbThreshold = UiUtils.spinnerDouble(0.5, 0.0, 1.0, 0.01).setCols(4).setFormat("#.##").create();
    FormEntry feProbThreshold = mu.feb(uiSpinnerProbThreshold).name(TAB_PREFIX + "sub_mzml_prob_threshold").label("Probability threshold").tooltip(
        "Used for writing the sub mzML files of unidentified scans.\n"
            + "An MS2 scan is left out of them if its PSM passes the FDR filter (it is in psm.tsv) <b>and</b> has a probability\n"
            + "above the threshold, and so are the MS3 scans of a scan left out. Every other scan is written.").create();

    ReportPanel reportPanel = Bus.getStickyEvent(ReportPanel.class);
    if (reportPanel == null) {
      throw new NullPointerException("Sticky note not on the bus: ReportPanel");
    }

    uiSpinnerProbThreshold.setEnabled(uiCheckWriteSubMzml.isSelected());
    uiCheckWriteSubMzml.addItemListener(e -> {
      uiSpinnerProbThreshold.setEnabled(uiCheckWriteSubMzml.isSelected());
      reportPanel.setPrintDecoys(uiCheckWriteSubMzml.isSelected());
    });

    btnRun = UiUtils.createButton("<html><b>RUN", e -> actionRun());

    btnStop = UiUtils.createButton("Stop", e -> runQueue.stop()); // the run's log goes into its output folder
    btnStop.setToolTipText("Stop the running run. The runs waiting in the queue wait until Start queue or Run.");
    btnStop.setEnabled(false);

    btnSaveJob = UiUtils.createButton("Save as job", this::actionBtnSaveJob);
    btnSaveJob.setToolTipText("<html>Save the current configuration as a job in the jobs folder,<br/>" +
        "to load into the run queue later with Load jobs.");

    JButton btnLoadJob = UiUtils.createButton("Load previous job", this::actionLoadJob);

    JButton btnExport = UiUtils.createButton("Export log", e -> Bus.post(new MessageExportLog()));
    JButton btnReportErrors = UiUtils.createButton("Report errors", e -> {
      final String prop = Version.isDevBuild() ? Version.PROP_ISSUE_TRACKER_URL_DEV : Version.PROP_ISSUE_TRACKER_URL;
      final String issueTrackerAddress = Fragpipe.getPropFix(prop);
      try {
        Desktop.getDesktop().browse(URI.create(issueTrackerAddress));
      } catch (IOException ex) {
        log.error("Exception while trying to open default browser: {}", ex.getMessage());
        SwingUtils.showErrorDialogWithStacktrace(ex, TabRun.this);
      }
    });
    JButton btnClearConsole = UiUtils.createButton("Clear console", e -> clearConsole() );
    uiCheckWordWrap = UiUtils
        .createUiCheck("Word wrap", true, e -> {
          console.setScrollableTracksViewportWidth(uiCheckWordWrap.isSelected());
          console.setVisible(false);
          console.setVisible(true);
        });

    console.setScrollableTracksViewportWidth(true);

    uiCheckSaveSDRF = new UiCheck("Save SDRF template", null,true);
    uiCheckSaveSDRF.setName("workflow.misc.save-sdrf");
    uiCheckSaveSDRF.setToolTipText("Save a template SDRF file with technical columns (search parameters) for this " + PROGRAM_TITLE + " run. \n" +
        "NOTE: this is not a complete SDRF file, information about the samples needs to be added to complete it.");

    List<String> sdrfTypes =  Arrays.stream(SDRFtable.SDRFtypes.values()).map(Enum::name).collect(Collectors.toList());
    uiComboSDRFtype = UiUtils.createUiCombo(sdrfTypes);
    FormEntry feComboSDRFtype = new FormEntry("workflow.misc.sdrf-type", "SDRF type", uiComboSDRFtype, "SDRF template type to use");

    uiTextJobName = UiUtils.uiTextBuilder().ghost("Job name (optional)").cols(25).create();
    uiTextJobName.setToolTipText("The name Save as job saves the job under; without one, job_ and the time.");

    // The output folder, then the run's options under one label column: a row of what the run writes or deletes in
    // the output folder, and a row of what FragViz makes of the results. The pairs of the two rows line up in
    // columns, each led by a check box, with what depends on it right after it. FragViz's summary report has no
    // check box: every run writes it (FragVizSummary).
    final FormGroup form = new FormGroup(3);
    form.row(feWorkdir, btnBrowse, btnOpenInFileManager);
    form.row("Files", uiCheckDeleteTempFiles,
        FormGroup.label(feWriteSubMzml.comp), feProbThreshold.label(), feProbThreshold.comp,
        FormGroup.label(uiCheckSaveSDRF), feComboSDRFtype.label(), feComboSDRFtype.comp);
    form.row("FragViz", uiCheckSaveFragVizProject, uiCheckFragVizProjectIncludeRaw,
        FormGroup.label(uiCheckExportMatchedFragments), btnAnnotationSettings);
    // hidden, and taking no room: it is here only to be saved and loaded with the tab
    form.span(fragVizAnnotateStore);

    // The bar of actions over the run queue: running and jobs at the left; the log and the console at the right.
    final JPanel bar = new JPanel(new MigLayout(new LC().insets("0").fillX().hideMode(3).gridGap("rel", "0"),
        new AC(), new AC().align("center")));
    bar.setOpaque(false);
    bar.add(btnRun);
    bar.add(btnStop);
    bar.add(uiCheckDryRun);
    bar.add(btnSaveJob, new CC().gapLeft("para"));
    bar.add(uiTextJobName, FieldWidth.apply(new CC(), uiTextJobName)); // a name: a short field
    bar.add(btnLoadJob);
    bar.add(btnExport, new CC().gapLeft("para").pushX().alignX("right"));
    bar.add(btnReportErrors);
    bar.add(btnClearConsole);
    bar.add(uiCheckWordWrap, new CC().gapLeft("para"));

    return FormLayouts.stack(form, bar);
  }

  public boolean isDryRun() {
    return SwingUtils.isEnabledAndChecked(uiCheckDryRun);
  }

  /**
   * The Downstream tab's FragViz button: opens the output folder in FragViz, the result viewer. The
   * button stays greyed out until that viewer is closed.
   */
  public void openFragVizViewer() {
    openFragViz(uiTextWorkdir.getNonGhostText(), true);
  }

  /**
   * Opens the result folder {@code folder} in FragViz, which loads it as it starts; without a folder,
   * FragViz opens empty. With {@code fromButton}, the FragViz button stays greyed out until that viewer
   * is closed.
   */
  private void openFragViz(String folder, boolean fromButton) {
    List<Path> fragVizPath = FragpipeLocations.checkMissing(Seq.of(FRAGVIZ.forThisPlatform()));
    if (fragVizPath == null || fragVizPath.isEmpty()) {
      SwingUtils.showErrorDialog(this, "Cannot find the FragViz executable file.", "No FragViz executable");
      return;
    }
    List<String> cmd = new ArrayList<>();
    cmd.add(fragVizPath.get(0).toAbsolutePath().normalize().toString());
    if (!StringUtils.isBlank(folder)) {
      cmd.add(folder); // FragViz auto-loads it on startup
    }
    log.debug("Executing: " + String.join(" ", cmd));
    if (fromButton) {
      fragVizOpen = true;
      updateRunControls();
    }
    final Thread viewer = new Thread(() -> {
      Process process = null;
      try {
        ProcessBuilder pb = new ProcessBuilder(cmd);
        pb.redirectErrorStream(true).redirectOutput(ProcessBuilder.Redirect.DISCARD); // nobody reads it: a full pipe would block the viewer
        ProcessBuilderInfo pbi = new PbiBuilder().setPb(pb).setName(pb.toString()).setFnStdOut(null).setFnStdErr(null).setParallelGroup(null).create();
        ProcessResult pr = new ProcessResult(pbi);
        process = pr.start();
        if (process.waitFor() != 0) {
          String errStr = pr.appendErr(pr.pollStdErr());
          log.debug("Process " + pb + " returned non zero value. Message:\n " + (errStr == null ? "" : errStr));
        }
        String outStr = pr.appendOut(pr.pollStdOut());
        log.debug("Process output: {}", (outStr == null ? "" : outStr));
        pr.close();
      } catch (Exception ex) {
        log.error(ExceptionUtils.getStackTrace(ex));
        if (process != null) {
          process.destroyForcibly();
        }
      } finally {
        if (fromButton) {
          fragVizOpen = false;
          SwingUtilities.invokeLater(this::updateRunControls);
        }
      }
    }, "FragViz");
    viewer.setDaemon(true);
    viewer.start();
  }

  public boolean isDeleteTempFiles() {
    return SwingUtils.isEnabledAndChecked(uiCheckDeleteTempFiles);
  }

  public boolean isWriteSubMzml() {
    return SwingUtils.isEnabledAndChecked(uiCheckWriteSubMzml);
  }

  public boolean isExportMatchedFragments() {
    return SwingUtils.isEnabledAndChecked(uiCheckExportMatchedFragments);
  }

  /**
   * How FragViz annotates the matched fragments: the settings the annotation settings dialog saved.
   * A saved value that cannot be read (from a workflow edited by hand) is its default, and
   * {@code unreadable} gets a line naming it.
   */
  public FragVizAnnotateParams getFragVizAnnotateParams(List<String> unreadable) {
    return fragVizAnnotateStore.get(unreadable);
  }

  private void actionBtnAnnotationSettings() {
    // a value that cannot be read opens as its default, and OK saves the settings the dialog shows
    final FragVizAnnotateDialog dialog = new FragVizAnnotateDialog(SwingUtils.findParentFrame(this),
        fragVizAnnotateStore.get(new ArrayList<>()));
    dialog.setVisible(true);
    if (dialog.getDialogResult() == JOptionPane.OK_OPTION) {
      fragVizAnnotateStore.set(dialog.getParams());
    }
  }

  public boolean isSaveFragVizProject() {
    return SwingUtils.isEnabledAndChecked(uiCheckSaveFragVizProject);
  }

  public boolean isFragVizProjectIncludeRaw() {
    return SwingUtils.isEnabledAndChecked(uiCheckFragVizProjectIncludeRaw);
  }

  public float getSubMzmlProbThreshold() {
    return ((Double) uiSpinnerProbThreshold.getValue()).floatValue();
  }
  public SDRFtable.SDRFtypes getSDRFtype() {
    return SDRFtable.SDRFtypes.valueOf(uiComboSDRFtype.getSelectedItem().toString());
  }

  public boolean isSaveSDRF() {
    return uiCheckSaveSDRF.isSelected();
  }

  protected void init() {
    defTextColor = UIManager.getColor("TextField.foreground");
    if (defTextColor == null) {
      defTextColor = Color.BLACK;
    }

    pTop = createPanelTop(console);
    initConsole(console);
    pConsole = createPanelConsole(console);
    consoleBorder = (TitledBorder) pConsole.getBorder();
    createQueue();

    // the queue above the console, which takes the height the queue does not need; the divider is the gap between
    // two cards
    final JSplitPane split = new JSplitPane(JSplitPane.VERTICAL_SPLIT, queuePanel, pConsole);
    split.setResizeWeight(0);
    split.setContinuousLayout(true);
    split.setBorder(null);
    split.setDividerSize(UIScale.scale(Spacing.PARA));

    // the output folder and options, the bar of actions, then the queue and the console, which take the height left
    setLayout(FormLayouts.page());
    add(pTop);
    add(split, new CC().grow().push());
  }

  private void createQueue() {
    queueLauncher = new QueueLauncher(console, this,
        () -> runReportingFailure(() -> FragpipeRun.run(new MessageRun(false)), console));
    runQueue = new RunQueue(new RunQueueModel(System::currentTimeMillis), queueLauncher, SwingUtilities::invokeLater, System::currentTimeMillis);
    queuePanel = new RunQueuePanel(runQueue, this::loadJobSettings, dir -> openFragViz(dir.toString(), false));
    runQueue.addListener(() -> {
      final QueueEntry running = runQueue.current();
      if (running != null) { // the console shows this run from now on
        consoleBorder.setTitle("Console: " + running.outputDir());
        pConsole.repaint();
      }
      updateRunControls();
    });
  }

  /**
   * The runs of the queue that have not finished: waiting, or running, which closing FragPipe stops. A
   * run in this window is given by the job it saved in its output folder, if it got that far. A run that
   * writes its summary report has all its results: it is not among them.
   */
  private List<QueueEntry> unfinishedRuns() {
    return runQueue.unfinished();
  }

  /**
   * What closing FragPipe does to the queue, for the question whether to exit: "" when no run is
   * waiting or running.
   */
  public String queueExitNote() {
    final List<QueueEntry> unfinished = unfinishedRuns();
    final String reportNote = runQueue.writesOnlyItsReport()
        ? "The running run has all its results, and writes its summary report: closing stops the report." : "";
    if (unfinished.isEmpty()) {
      return reportNote;
    }
    final int n = unfinished.size();
    final boolean running = unfinished.stream().anyMatch(e -> e.status() == QueueEntry.Status.RUNNING);
    final int waiting = n - (running ? 1 : 0);
    final StringBuilder sb = new StringBuilder("The run queue has ");
    if (running && waiting > 0) {
      sb.append("1 run running and ").append(waiting).append(" waiting.");
    } else if (running) {
      sb.append("1 run running.");
    } else {
      sb.append(waiting == 1 ? "1 run waiting." : waiting + " runs waiting.");
    }
    sb.append(n == 1 ? "\nIt is saved: the next time " : "\nThey are saved: the next time ").append(PROGRAM_TITLE)
        .append(n == 1 ? " starts, it waits in the queue." : " starts, they wait in the queue.");
    if (running) {
      final boolean resumes = unfinished.stream().anyMatch(e -> e.status() == QueueEntry.Status.RUNNING && e.resumes());
      final String again = resumes ? "resume from the first step that did not finish." : "start over from the beginning.";
      sb.append(n == 1 ? "\nIt is stopped now, and will " + again : "\nThe running run is stopped now, and will " + again);
    }
    if (!reportNote.isEmpty()) {
      sb.append('\n').append(reportNote);
    }
    return sb.toString();
  }

  /**
   * Saves the runs of the queue that have not finished, in order, for the next start of FragPipe
   * ({@link #restoreQueue}): FragPipe is closing, which stops the running run. On the Swing event thread.
   */
  public void saveQueueForNextStart() {
    final List<BatchRun> jobs = new ArrayList<>();
    final List<BatchRun> resuming = new ArrayList<>();
    BatchRun running = null;
    for (QueueEntry e : unfinishedRuns()) {
      final BatchRun job = e.runsInWindow() ? savedJobOf(e.outputDir()) : e.job();
      if (job == null) {
        log.warn("Not keeping the run of {} for the next start: it had saved no settings yet", e.outputDir());
        continue;
      }
      jobs.add(job);
      if (e.status() == QueueEntry.Status.RUNNING) {
        running = job;
      }
      if (e.resumes()) {
        resuming.add(job);
      }
    }
    try {
      QueueStore.save(FragpipeLocations.get().getPathRunQueue(), jobs, running, resuming);
    } catch (IOException | RuntimeException ex) {
      log.error("Could not save the run queue for the next start", ex);
    }
  }

  /** The job a run in this window saved in its output folder {@code wd}, or null; read without asking anything. */
  private static BatchRun savedJobOf(Path wd) {
    final Path file = wd.resolve("fragpipe.job");
    if (!Files.isRegularFile(file)) {
      return null;
    }
    try {
      final List<BatchRun> jobs = JobFiles.readJobFile(file, problem -> log.warn("{}", problem));
      return jobs.isEmpty() ? null : jobs.get(0);
    } catch (IOException ex) {
      log.warn("Could not read {}", file, ex);
      return null;
    }
  }

  /**
   * Puts the runs that had not finished when FragPipe last closed ({@link #saveQueueForNextStart}) back
   * in the queue, where they wait for Start queue or Run. Called once, as the GUI starts. On the Swing
   * event thread.
   */
  public void restoreQueue() {
    final List<QueueStore.Saved> saved;
    try {
      saved = QueueStore.take(FragpipeLocations.get().getPathRunQueue());
    } catch (IOException | RuntimeException ex) {
      log.error("Could not read the run queue saved as " + PROGRAM_TITLE + " last closed", ex);
      return;
    }
    if (saved.isEmpty()) {
      return;
    }
    final List<QueueEntry> entries = saved.stream().map(s -> QueueEntry.restored(s.job, (s.wasRunning
        ? "Was running when " + PROGRAM_TITLE + " closed: it " + (s.resumes ? "resumes from the first step that did not finish." : "runs again from the beginning.")
        : "Was waiting when " + PROGRAM_TITLE + " closed." + (s.resumes ? " It resumes the run before it." : "")), s.resumes)).collect(Collectors.toList());
    runQueue.add(entries);
    MessagePrintToConsole.toConsole(Fragpipe.COLOR_RED_DARKEST, (entries.size() == 1 ? "1 run that had" : entries.size() + " runs that had")
        + " not finished when " + PROGRAM_TITLE + " closed " + (entries.size() == 1 ? "is" : "are")
        + " back in the run queue, waiting: press Start queue to run " + (entries.size() == 1 ? "it." : "them."), true, console);
  }

  /** The folder in the jobs folder where the queue saves the settings of the runs it adds. */
  private static Path queueJobsDir() {
    return FragpipeLocations.get().getDirJobs().resolve("queue");
  }

  /**
   * The job that runs the GUI's settings later, in the queue, writing into {@code wd}: its workflow and
   * manifest are saved now, in {@link #queueJobsDir()}. Null, once a dialog has said why, if the
   * settings cannot make a job or the user does not want it added.
   */
  private BatchRun snapshotForQueue(Path wd) {
    final TabConfig tabConfig = Fragpipe.getStickyStrict(TabConfig.class);
    if (tabConfig.uiTextToolsFolder.getNonGhostText().isEmpty()) {
      SwingUtils.showErrorDialog(this, "The tools folder on the Config tab is not set. Cannot add the run to the queue.", "No tools folder");
      return null;
    }
    final Path dir = wd.toAbsolutePath().normalize();
    final boolean sameFolder = runQueue.model().entries().stream().anyMatch(e ->
        (e.status() == QueueEntry.Status.QUEUED || e.status() == QueueEntry.Status.RUNNING) && e.outputDir().equals(dir));
    if (sameFolder) {
      if (JOptionPane.YES_OPTION != JOptionPane.showConfirmDialog(this, "A run in the queue already writes into this output folder:\n"
          + " > " + dir + "\n\nThis run would overwrite its results. Add it to the queue anyway?", "Same output folder", JOptionPane.YES_NO_OPTION, JOptionPane.WARNING_MESSAGE)) {
        return null;
      }
    } else if (isNonEmptyDir(dir)) {
      if (JOptionPane.YES_OPTION != JOptionPane.showConfirmDialog(this, "The output directory is not empty.\n\n"
          + "Some files might be overwritten in:\n > " + dir + "\n\nAdd the run to the queue anyway?", "Confirmation", JOptionPane.YES_NO_OPTION)) {
        return null;
      }
    }
    try {
      return persistSettings(queueJobsDir(), snapshotName(dir), "", false);
    } catch (IOException | RuntimeException ex) {
      log.error("Could not save the settings of the run to add to the queue", ex);
      SwingUtils.showErrorDialog(this, "Could not save the settings of the run to add to the queue: " + ex.getMessage(), "Error");
      return null;
    }
  }

  private static boolean isNonEmptyDir(Path dir) {
    if (!Files.isDirectory(dir)) {
      return false;
    }
    try (Stream<Path> inDir = Files.list(dir)) {
      return inDir.findAny().isPresent();
    } catch (IOException e) {
      return false;
    }
  }

  /** A name for the files of a run added to the queue: its output folder's, and the time, unused in {@link #queueJobsDir()}. */
  private static String snapshotName(Path wd) {
    final Path leaf = wd.getFileName();
    final String folder = (leaf == null ? "run" : leaf.toString()).replaceAll("[^A-Za-z0-9._-]", "_");
    final String base = folder + "_" + new SimpleDateFormat("yyyy-MM-dd_HH-mm-ss").format(new Date());
    String name = base;
    for (int i = 2; Files.exists(queueJobsDir().resolve(name + TabWorkflow.workflowExt)); i++) {
      name = base + "_" + i;
    }
    return name;
  }

  private JPanel createPanelConsole(TextConsole tc) {
    // a card that holds its room itself (BoldTitledBorder.padded), as the run queue's: the console 12 px inside it
    final JPanel p = new JPanel(new MigLayout(new LC().insets("0").fill()));
    p.setBorder(BoldTitledBorder.padded("Console"));

    JScrollPane scroll = SwingUtils.wrapInScroll(tc);
    scroll.setMinimumSize(new Dimension(400, 50));
    // the editor does not originally occupy the whole width of the viewport
    // so we mask it off with the same color as the console
    scroll.getViewport().setBackground(tc.getBackground());

    p.add(scroll, new CC().grow().push());
    return p;
  }

  private void initConsole(TextConsole console) {
    final Font currentFont = console.getFont();

    console.setFont(new Font(Font.MONOSPACED, currentFont.getStyle(), currentFont.getSize()));
    console.setContentType("text/plain; charset=UTF-8");
    console.addMouseListener(new MouseAdapter() {

      @Override
      public void mouseReleased(MouseEvent e) {
        if (e.isPopupTrigger()) {
          doPop(e);
        }
      }

      private void doPop(MouseEvent e) {
        JPopupMenu menu = new JPopupMenu();
        JMenuItem ctxItemExport = new JMenuItem("Export log to text file");
        ctxItemExport.addActionListener(e1 -> {
          Bus.post(new MessageExportLog());
        });
        menu.add(ctxItemExport);
        menu.show(e.getComponent(), e.getX(), e.getY());
      }
    });
  }

  @Subscribe(threadMode = ThreadMode.BACKGROUND)
  public void on(MessageSaveLog m) {
    log.debug("Got MessageSaveLog, trying to save log");
    saveLogToFile(m.console, m.workDir);
  }

  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageExportLog m) {
    log.debug("Got MessageExportLog, trying to save log");
    exportLogToFile(console, uiTextWorkdir.getNonGhostText());
  }

  private void actionBtnSaveJob(ActionEvent e) {
    try {
      if (saveJob(uiTextJobName.getNonGhostText()) != null) {
        uiTextJobName.setText("");
      }
    } catch (IOException ex) {
      log.error("IO Error while saving job", ex);
      JOptionPane.showMessageDialog(this, "IO Error while saving job: " + ex.getMessage(), "Error", JOptionPane.ERROR_MESSAGE);
    }
  }

  /**
   * Saves the GUI's settings as the job {@code jobName} (or job_ and the time) in the jobs folder: its
   * workflow, manifest and job file. Returns the job, or null if a dialog said why it was not saved.
   */
  public BatchRun saveJob(String jobName) throws IOException {
    if (getWorkdirText().isEmpty()) {
      JOptionPane.showMessageDialog(this, "The output directory is empty. Cannot save the job.", "Cannot save the job", JOptionPane.ERROR_MESSAGE);
      return null;
    }
    if (Fragpipe.getStickyStrict(TabConfig.class).uiTextToolsFolder.getNonGhostText().isEmpty()) {
      JOptionPane.showMessageDialog(this, "Tools folder on the config tab is not configured! Cannot save job.", "Cannot save the job", JOptionPane.ERROR_MESSAGE);
      return null;
    }
    final String name = jobName == null || jobName.isEmpty() ? "job_" + new SimpleDateFormat("yyyy-MM-dd_HH-mm-ss").format(new Date()) : jobName;
    final BatchRun job = persistSettings(FragpipeLocations.get().getDirJobs(), name, Fragpipe.getStickyStrict(TabDatabase.class).getFastaPath(), true);
    final Path savePath = FragpipeLocations.get().getDirJobs().resolve(name + ".job");
    SwingUtils.showInfoDialog(this, String.format("Saved the job to %s.\nLoad it into the run queue with Load jobs.", savePath), "Job saved");
    return job;
  }

  /**
   * Saves the GUI's settings in {@code dir} as {@code name}.workflow and {@code name}.fp-manifest, and
   * the UI cache the job reads ({@link Fragpipe#saveCacheNow}), and returns the job that runs them,
   * writing into the output directory field's folder; also saved as {@code name}.job if
   * {@code writeJobFile}. {@code fastaPath} is the job's FASTA column: empty for the workflow's FASTA.
   */
  private BatchRun persistSettings(Path dir, String name, String fastaPath, boolean writeJobFile) throws IOException {
    final TabWorkflow tabWorkflow = Fragpipe.getStickyStrict(TabWorkflow.class);
    final TabConfig tabConfig = Fragpipe.getStickyStrict(TabConfig.class);
    Files.createDirectories(dir);

    final Path workflowPath = dir.resolve(name + TabWorkflow.workflowExt);
    final Properties uiProps = TabWorkflow.workflowPropsFromUi(getStickyStrict(Fragpipe.class).tabs, false);
    TabWorkflow.saveWorkflow(workflowPath, String.format("Saved automatically during creation of %s", name), uiProps);
    final Path manifestPath = dir.resolve(name + TabWorkflow.manifestExt);
    tabWorkflow.manifestSave(manifestPath);

    // The job runs as a headless FragPipe that reads the UI cache from disk for what its workflow leaves out, such as the
    // DIA-NN executable: save the cache as the GUI has it now.
    Fragpipe.saveCacheNow();

    final BatchRun job = new BatchRun(name, workflowPath.toString(), manifestPath.toString(), getWorkdirText(),
        tabConfig.uiTextToolsFolder.getNonGhostText(), fastaPath == null ? "" : fastaPath, tabWorkflow.getRamGb(), tabWorkflow.getThreads());
    if (writeJobFile) {
      JobFiles.saveJobsToFile(Collections.singletonList(job), dir.resolve(name + ".job"));
    }
    return job;
  }

  // load all settings from a previous saved job
  private void actionLoadJob(ActionEvent e) {
    // choose and load job file
    FileNameEndingFilter filter = new FileNameEndingFilter("Job file (.job)", "job");
    JFileChooser fc = FileChooserUtils.builder("Select the Job file to load").multi(false).mode(FcMode.FILES_ONLY).approveButton("Select Job").paths(Stream.of(FragpipeLocations.get().getDirJobs().toString())).create();
    fc.setFileFilter(filter);
    if (fc.showOpenDialog(this) != JFileChooser.APPROVE_OPTION) {
      log.debug("User cancelled job loading");
      return;
    }
    Path jobPath = fc.getSelectedFile().toPath();
    List<BatchRun> jobs = JobFiles.parseJobFile(this, jobPath.toAbsolutePath().normalize().toString());
    if (jobs.isEmpty()) {
      SwingUtils.showErrorDialog(this, "No job found in file: " + jobPath, "Job loading error");
      return;
    } else if (jobs.size() > 1) {
      SwingUtils.showWarningDialog(this, "Warning: Multiple jobs found in file: " + jobPath + ". The first job will be loaded.", "Multiple jobs in file");
    }
    loadJobSettings(jobs.get(0));
  }

  /**
   * Loads the settings of {@code job} into the GUI: its workflow, manifest, output folder, FASTA, RAM and threads. A job
   * whose workflow turns on more than one quantification step loads nothing ({@link TabQuant#refuseWorkflow}).
   */
  public void loadJobSettings(BatchRun job) {
    final PropsFile workflow = FragpipeLocations.get().tryLoadSilently(job.workflowPath, "user");
    if (workflow != null && TabQuant.refuseWorkflow(this, workflow, job.workflowPath)) {
      return;
    }

    // load workflow
    TabWorkflow tabWorkflow = Fragpipe.getStickyStrict(TabWorkflow.class);
    loadCustomWorkflow(tabWorkflow, job.workflowPath, "Custom");

    // load manifest
    try {
      Bus.post(new MessageLcmsClearFiles());
      manifestLoad(tabWorkflow, job.manifestPath);
      // Clearing the files adjusted the tools to an empty list, which greys out DIA quantification in
      // the Quant tab among others; adjust them again to the job's files.
      tabWorkflow.adjustToolsBasedOnDataTypes();
    } catch (IOException | RuntimeException ex) { // a malformed manifest can make it throw anything
      SwingUtils.showErrorDialog(this, "Could not load the manifest file " + job.manifestPath + ": " + HeadlessStep.describe(ex), "Error Loading Manifest");
      log.error("Error loading manifest file", ex);
      return;
    }

    // load output dir
    uiTextWorkdir.setText(job.outputPath.toAbsolutePath().normalize().toString());

    // load fasta if provided
    if (job.fastaPath != null) {
      Bus.post(new MessageDbNewPath(job.fastaPath.toString()));
    }

    // load ram and threads
    tabWorkflow.uiSpinnerRam.setValue(job.ram);
    tabWorkflow.uiSpinnerThreads.setValue(job.threads);
  }

  private void exportLogToFile(TextConsole console, String savePathHint) {
    JFileChooser fc = FileChooserUtils.builder("Export log to").approveButton("Save")
        .acceptAll(true).mode(FcMode.FILES_ONLY).multi(false)
        .paths(Seq.of(savePathHint, Fragpipe.propsVarGet(TabRun.PROP_FILECHOOSER_LAST_PATH))).create();
    SimpleDateFormat df = new SimpleDateFormat("yyyy-MM-dd_HH-mm-ss");
    Date now = new Date();
    fc.setSelectedFile(new File(String.format("log_%s.txt", df.format(now))));

    final Component parent = SwingUtils.findParentFrameForDialog(this);
    if (JFileChooser.APPROVE_OPTION == fc.showSaveDialog(parent)) {
      File selectedFile = fc.getSelectedFile();
      Path path = Paths.get(selectedFile.getAbsolutePath());
      Fragpipe.propsVarSet(TabRun.PROP_FILECHOOSER_LAST_PATH, path.toString());

      // if exists, overwrite
      if (Files.exists(path)) {
        int overwrite = JOptionPane.showConfirmDialog(parent, "<html>File exists, overwrtie?<br/><br/>" + path, "Overwrite", JOptionPane.OK_CANCEL_OPTION);
        if (JOptionPane.OK_OPTION == overwrite) {
          try {
            Files.delete(path);
          } catch (IOException ex) {
            JOptionPane.showMessageDialog(parent, "Could not overwrite", "Overwrite", JOptionPane.ERROR_MESSAGE);
            return;
          }
        }
      }
      saveLogToFile(console, path);
    }
  }

  /** Writes {@code text} to the new file {@code path}; returns whether it could. */
  private static boolean saveLogToFileCreateNew(final String text, final Path path) throws FileAlreadyExistsException {
    try (BufferedWriter bufferedWriter = Files.newBufferedWriter(path, StandardOpenOption.CREATE_NEW)) {
      bufferedWriter.write(text);
      return true;
    } catch (FileAlreadyExistsException e) {
      throw e;
    } catch (IOException e) {
      log.error("Error writing log to file", e);
      e.printStackTrace();
      return false;
    }
  }

  /**
   * Saves the console's text in {@code path}, or, if that file exists, in the first of its {@link #numberedLog
   * numbered} names that does not. Returns the file written, or null if it could not be written.
   */
  public static Path saveLogToFile(final TextConsole console, final Path path) {
    // getText() ends lines with the OS's line separator; the log ends them with '\n', as the lines added to it
    // (StreamingLogWriter) and its progress lines, which it leaves out, do.
    final String text = org.nesvilab.fragpipe.util.StreamingLogWriter.collapseProgressLines(console.getText().replace("\r\n", "\n"));
    Path pathNew = path;
    for (int i = 1; ; ++i) {
      try {
        return saveLogToFileCreateNew(text, pathNew) ? pathNew : null;
      } catch (FileAlreadyExistsException e) {
        pathNew = numberedLog(path, i);
      }
    }
  }

  /**
   * The {@code i}th name for a log saved where {@code path} exists: log_x_1.txt for log_x.txt, so that it still ends
   * in .txt, which the queue's Open log looks for and the system opens; path_1 for a name without an extension.
   */
  static Path numberedLog(Path path, int i) {
    final String name = path.getFileName().toString();
    final int dot = name.lastIndexOf('.');
    final String numbered = dot > 0 ? name.substring(0, dot) + "_" + i + name.substring(dot) : name + "_" + i;
    return path.resolveSibling(numbered);
  }
}
