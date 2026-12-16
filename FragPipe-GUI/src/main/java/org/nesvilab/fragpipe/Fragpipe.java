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

import static org.nesvilab.fragpipe.Version.PROGRAM_TITLE;
import static org.nesvilab.fragpipe.Version.PROP_LAST_RELEASE_VER;
import static org.nesvilab.fragpipe.Version.version;
import static org.nesvilab.fragpipe.messages.MessagePrintToConsole.toConsole;
import static org.nesvilab.fragpipe.tabs.TabWorkflow.maxProcessors;

import com.formdev.flatlaf.util.UIScale;
import com.sun.management.HotSpotDiagnosticMXBean;
import java.awt.Color;
import java.awt.Component;
import java.awt.Dimension;
import java.awt.Font;
import java.awt.HeadlessException;
import java.awt.Rectangle;
import java.awt.Window;
import java.awt.event.MouseAdapter;
import java.awt.event.MouseEvent;
import java.awt.event.WindowAdapter;
import java.awt.event.WindowEvent;
import java.io.IOException;
import java.io.OutputStream;
import java.lang.management.ManagementFactory;
import java.nio.file.Files;
import java.nio.file.InvalidPathException;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Map.Entry;
import java.util.NoSuchElementException;
import java.util.Objects;
import java.util.Properties;
import java.util.function.Function;
import java.util.stream.Collectors;
import javax.swing.JComponent;
import javax.swing.JFrame;
import javax.swing.JLabel;
import javax.swing.JMenuItem;
import javax.swing.JOptionPane;
import javax.swing.JPopupMenu;
import javax.swing.JScrollPane;
import javax.swing.JTabbedPane;
import javax.swing.JTextArea;
import net.miginfocom.layout.CC;
import net.miginfocom.layout.LC;
import net.miginfocom.swing.MigLayout;
import org.apache.commons.io.FileUtils;
import org.apache.commons.lang3.exception.ExceptionUtils;
import org.greenrobot.eventbus.NoSubscriberEvent;
import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.SubscriberExceptionEvent;
import org.greenrobot.eventbus.ThreadMode;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.DataTypeDetector;
import org.nesvilab.fragpipe.api.FragpipeCacheUtils;
import org.nesvilab.fragpipe.api.Notifications;
import org.nesvilab.fragpipe.api.PropsFile;
import org.nesvilab.fragpipe.api.UiTab;
import org.nesvilab.fragpipe.api.UpdatePackage;
import org.nesvilab.fragpipe.cmd.ToolingUtils;
import org.nesvilab.fragpipe.exceptions.NoStickyException;
import org.nesvilab.fragpipe.messages.MessageClearCache;
import org.nesvilab.fragpipe.messages.MessageExportLog;
import org.nesvilab.fragpipe.messages.MessageLoadUi;
import org.nesvilab.fragpipe.messages.MessageManifestLoad;
import org.nesvilab.fragpipe.messages.MessageOpenInExplorer;
import org.nesvilab.fragpipe.messages.MessageRun;
import org.nesvilab.fragpipe.messages.MessageSaveCache;
import org.nesvilab.fragpipe.messages.MessageSaveUiState;
import org.nesvilab.fragpipe.messages.MessageShowAboutDialog;
import org.nesvilab.fragpipe.messages.MessageUiRevalidate;
import org.nesvilab.fragpipe.messages.NoteConfigMsfragger;
import org.nesvilab.fragpipe.messages.NoteConfigTips;
import org.nesvilab.fragpipe.messages.NoteFragpipeCache;
import org.nesvilab.fragpipe.messages.NoteFragpipeProperties;
import org.nesvilab.fragpipe.messages.NoteFragpipeUpdate;
import org.nesvilab.fragpipe.params.ThisAppProps;
import org.nesvilab.fragpipe.process.ProcessManager;
import org.nesvilab.fragpipe.tabs.TabConfig;
import org.nesvilab.fragpipe.tabs.TabDatabase;
import org.nesvilab.fragpipe.tabs.TabDiaPseudoMs2;
import org.nesvilab.fragpipe.tabs.TabDownstream;
import org.nesvilab.fragpipe.tabs.TabGlyco;
import org.nesvilab.fragpipe.tabs.TabMsfragger;
import org.nesvilab.fragpipe.tabs.TabQuant;
import org.nesvilab.fragpipe.tabs.TabReports;
import org.nesvilab.fragpipe.tabs.TabRun;
import org.nesvilab.fragpipe.tabs.TabSkyline;
import org.nesvilab.fragpipe.tabs.TabLibraryBuilder;
import org.nesvilab.fragpipe.tabs.TabDeNovo;
import org.nesvilab.fragpipe.tabs.TabValidation;
import org.nesvilab.fragpipe.tabs.TabWorkflow;
import org.nesvilab.fragpipe.tabs.ToolsFolder;
import org.nesvilab.fragpipe.tools.diann.DiannPanel;
import org.nesvilab.fragpipe.tools.fragger.RemovedDigestMassRange;
import org.nesvilab.fragpipe.tools.philosopher.GroupFdr;
import org.nesvilab.fragpipe.tools.philosopher.PhilosopherFilterSettings;
import org.nesvilab.fragpipe.tools.ptmprophetrs.PtmProphetRsPanel;
import org.nesvilab.fragpipe.tools.ptmprophetrs.RemovedPtmProphet;
import org.nesvilab.utils.OsUtils;
import org.nesvilab.utils.PathUtils;
import org.nesvilab.utils.PropertiesUtils;
import org.nesvilab.utils.ScreenUtils;
import org.nesvilab.utils.StringUtils;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.VersionComparator;
import org.nesvilab.utils.swing.Dialogs;
import org.nesvilab.utils.swing.FormEntry;
import org.nesvilab.utils.swing.FormEntry.Builder;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.HtmlStyledJEditorPane;
import org.nesvilab.utils.swing.LogbackJTextPaneAppender;
import org.nesvilab.utils.swing.TextConsole;
import org.nesvilab.utils.swing.WorkArea;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class Fragpipe extends JFrameHeadless {

  /** The title of the question "Clear cache and close" asks ({@link #createClearCacheMessage}). */
  static final String CLEAR_CACHE_TITLE = "Clear cache";
  /** The title of the message FragPipe shows at startup on macOS ({@link #createUnsupportedOsMessage}). */
  static final String UNSUPPORTED_OS_TITLE = "Unsupported OS";
  /** The width of the About dialog's text, in characters ({@link Dialogs#charWidth}). */
  static final int ABOUT_CHARS = 84;
  public static boolean headless = false;
  public static boolean printCommandsInDetail = false;
  public static Path manifestFile = null;
  public static Path workflowFile = null;
  public static java.util.concurrent.CountDownLatch initDone = new java.util.concurrent.CountDownLatch(1);
  /** Loading the --workflow file of a headless run ({@link MessageLoadUi#headlessWorkflow}); the run stops if it fails. */
  public static HeadlessStep loadWorkflowStep = new HeadlessStep("workflow");
  /** Loading a manifest, the --manifest file of a headless run; the run stops if it fails. */
  public static HeadlessStep loadManifestStep = new HeadlessStep("manifest");
  public static java.util.concurrent.CountDownLatch runDone = new java.util.concurrent.CountDownLatch(1);
  public static volatile boolean headlessLogSaved = false;
  public static volatile org.nesvilab.fragpipe.util.StreamingLogWriter streamingLog = null;
  public static boolean dryRun = false;
  /** --resume: a headless run that resumes the run before it in --workdir, skipping the steps it finished ({@link org.nesvilab.fragpipe.process.RunProgress}). */
  public static boolean resume = false;
  public static Integer ram = null;
  static Integer nThreadsHeadlessOnly = null; // Note: this variable is only for headless mode. For the GUI mode, please get the number of threads using TabWorkflow:getThreads().
  public static String workdir = null;
  /** The folder given with --config-tools-folder, null without one. Every edition ignores it ({@link ToolsFolder#choose}). */
  public static String toolsFolderPath = null;
  /** What a headless run says about its tools folder ({@link #headlessToolsFolderNotes}); empty in the GUI. */
  static List<String> toolsFolderNotes = Collections.emptyList();
  /**
   * What the last workflow loaded, in the GUI or headless, set that this build ignores ({@link #workflowNotesOf}:
   * {@link Features#ignoredWorkflowSettings},
   * {@link RemovedPtmProphet#workflowNotes}, {@link RemovedDigestMassRange#workflowNotes},
   * {@link PhilosopherFilterSettings#workflowNotes});
   * a run prints it on its console and in its log, and the GUI also shows it in a dialog when the workflow loads
   * ({@link #workflowNotesMessage}).
   * Loading the UI cache leaves it as it is.
   */
  static volatile List<String> workflowNotes = Collections.emptyList();

  /** What a run prints on its console and in its log before anything else: {@link #toolsFolderNotes}, then {@link #workflowNotes}. */
  static List<String> runNotes() {
    final List<String> notes = new ArrayList<>(toolsFolderNotes);
    final PtmProphetRsPanel ptmProphetRsPanel = Bus.getStickyEvent(PtmProphetRsPanel.class);
    notes.addAll(RemovedPtmProphet.runNotes(workflowNotes, ptmProphetRsPanel != null && ptmProphetRsPanel.isRun()));
    return notes;
  }

  public static String philosopherBinPath = null;
  /**
   * The key under which the Config tab saved the DIA-NN executable in the UI cache, before FragPipe stopped including
   * DIA-NN and the DIA panel of the Quant tab took the setting ({@code diann.executable-path}).
   * Dropped from the UI cache when it loads; the path it holds is not carried over.
   */
  static final String OLD_DIANN_BIN_KEY = "fragpipe-config.bin-diann";
  /**
   * The keys of the Workflow tab's MS data type radio buttons (Regular MS, IM-MS), which are gone: a {@code .d} input
   * makes a run an ion mobility one. Dropped from the UI cache when it loads.
   */
  static final List<String> OLD_MS_DATA_TYPE_KEYS = List.of("workflow.input.data-type.im-ms", "workflow.input.data-type.regular-ms");
  /**
   * The key of the Run tab's "Write summary report" check box, which is gone: every run writes the summary report
   * ({@link org.nesvilab.fragpipe.tools.fragviz.FragVizSummary}). Dropped from the UI cache when it loads; a workflow
   * that has it loads as if it had not.
   */
  static final String OLD_WRITE_SUMMARY_REPORT_KEY = "tab-run.write_summary_report";
  /**
   * The keys of the DDA MS1 panel's FreeQuant radio and windows and of its IonQuant radio, which are gone: IonQuant is
   * the only DDA MS1 quantification, run by the panel's run check box. Dropped from the UI cache when it loads; a
   * workflow that has them loads as if it had not, so one that picked FreeQuant runs IonQuant.
   */
  static final List<String> OLD_FREEQUANT_KEYS = List.of("freequant.run-freequant", "freequant.rt-tol",
      "freequant.mz-tol", "ionquant.run-ionquant");
  /**
   * The key of the custom modifications field of MSBooster's panel on the Validation tab, which is gone: rescoring
   * hands FragCast none, as a model FragCast fine-tuned stores the modifications it was trained with. Dropped from the
   * UI cache when it loads; a workflow that has it loads as if it had not, and nothing says so.
   */
  static final String OLD_MSBOOSTER_CUSTOM_MODS_KEY = "msbooster.custom-mods";
  /**
   * The key of the FragNovo tab's Fragmentation (Auto, HCD, EThcD), which is gone: FragNovo after 0.9.1 scores
   * AA_post_score with b and y ions only and rejects a config that names a fragmentation. Dropped from the UI cache
   * when it loads; a workflow that has it loads as if it had not, and nothing says so.
   */
  static final String OLD_FRAGNOVO_FRAGMENTATION_KEY = "fragnovo.fragmentation";

  public static final String UI_STATE_CACHE_FN = "fragpipe-ui.cache";
  private static final Logger log = LoggerFactory.getLogger(Fragpipe.class);
  public static final Color COLOR_GREEN = new Color(105, 193, 38);
  public static final Color COLOR_GREEN_DARKER = new Color(104, 184, 55);
  public static final Color COLOR_GREEN_DARKEST = new Color(82, 140, 26);
  public static final Color COLOR_RED = new Color(236, 99, 80);
  public static final Color COLOR_RED_DARKER = new Color(166, 56, 68);
  public static final Color COLOR_RED_DARKEST = new Color(155, 35, 29);
  public static final Color COLOR_BLACK = new Color(0, 0, 0);

  public static final Color COLOR_TOOL = new Color(140, 3, 89);
  public static final Color COLOR_WORKDIR = new Color(6, 2, 140);
  public static final Color COLOR_CMDLINE = new Color(0, 107, 109);

  public static final String TAB_NAME_LCMS = "Workflow";
  /** The least height the main window can be resized to. Its least width is set by its tabs ({@link MainWindowWidth}). */
  private static final int MIN_HEIGHT = 480;
  public static final String TAB_NAME_MSFRAGGER = "MSFragger";
  public static final String TAB_NAME_UMPIRE = "DIA-Umpire";
  public static final String PREFIX_FRAGPIPE = "fragpipe.";
  public static final String PROP_NOCACHE = "do-not-cache";

  public static final Function<String, String> PREPEND_FRAGPIPE = (name) -> {
    if (name == null)
      return PREFIX_FRAGPIPE;
    return name.startsWith(PREFIX_FRAGPIPE) ? name : PREFIX_FRAGPIPE + name;
  };
  public static final Function<String, String> APPEND_NO_CACHE = (name) -> {
    if (name == null)
      return PROP_NOCACHE;
    return name.contains(PROP_NOCACHE) ? name : name + "." + PROP_NOCACHE;
  };

  public final Notifications tips = new Notifications();
  private static final FragpipeUpdater updater;

  public JTabbedPane tabs;
  public TextConsole console;
  public JLabel defFont;
  private boolean dontSaveCacheOnExit;
  /** The tabs' settings as built, which a workflow loads for the settings it lacks ({@link WorkflowDefaults}). */
  private Map<String, String> uiDefaults = Collections.emptyMap();

  static {
    updater = new FragpipeUpdater();
    Bus.registerQuietly(updater);
  }

  private UiTab uiTabConfig;
  private UiTab uiTabWorkflow;
  private UiTab uiTabDiaPseudoMS2;
  private UiTab uiTabDb;
  private UiTab uiTabFragger;
  private UiTab uiTabValidation;
  private UiTab uiTabGlyco;
  private UiTab uiTabLibraryBuilder;
  private UiTab uiTabQuant;
  private UiTab uiTabSkyline;
  private UiTab uiTabReports;
  private UiTab uiTabDeNovo;
  private UiTab uiTabRun;
  private UiTab uiTabDownstream;

  public Fragpipe() throws HeadlessException {
    super(headless);
    init();
    initUi();
    initMore();
  }

  private void init() {
    log.debug("Start init()");
    addWindowListener(new WindowAdapter() {
      @Override
      public void windowClosing(WindowEvent e) {
        if (!dontSaveCacheOnExit) {
          try {
            saveCache();
          } catch (IllegalStateException ex) {
            log.error("Error while trying to save cache on exit", ex);
          }
        }
      }
    });

    Thread.setDefaultUncaughtExceptionHandler(Fragpipe::uncaughtExceptionHandler);

    log.debug("Done init()");
  }

  static void addTab(JTabbedPane tabPane, UiTab tab, int insertionIndex) {
    final Component comp = tab.isWrapTabInScroll()
            ? SwingUtils.wrapInScrollFollowingWidth(tab.getComponent())
            : tab.getComponent();
    if (insertionIndex < 0) {
      tabPane.addTab(tab.getTitle(), tab.getIcon(), comp, tab.getTooltip());
    } else {
      tabPane.insertTab(tab.getTitle(), tab.getIcon(), comp, tab.getTooltip(), insertionIndex);
    }
  }

  static void addTab(JTabbedPane tabPane, UiTab tab) {
    addTab(tabPane, tab, -1);
  }

  public static void uncaughtExceptionHandler(Thread t, Throwable e) {
    final String stacktrace = ExceptionUtils.getStackTrace(e);
    log.error("Something unexpected happened!", e);
    if (!Fragpipe.headless) {
      SwingUtils.userShowError(null, stacktrace);
    }
  }

  public static String getBinJava() {
    if (OsUtils.isWindows()) {
      Path dirApp = FragpipeLocations.get().getDirFragpipeRoot();
      Path p = dirApp.resolve("jre/bin/java.exe");
      log.debug("Getting java binary, dirApp [{}], resolved path: {}", dirApp, p);
      Path java = PathUtils.existing(p.toString());
      if (java != null) {
        log.debug("Embedded java binary found: {}", java);
        return java.toString();
      }
      log.debug("Embedded java binary NOT found");
    }
    return "java";
  }

  /** Lets a JVM on Windows 11 / Windows Server 2022 and later count the processors of all processor groups. */
  static final String USE_ALL_WINDOWS_PROCESSOR_GROUPS = "-XX:+UseAllWindowsProcessorGroups";
  private static volatile Boolean javaUsesAllProcessorGroups = null;

  /**
   * The java binary ({@link #getBinJava()}) followed by the JVM options every tool process gets: the
   * start of a Java tool's command.
   * <p>
   * The options hold {@code -XX:+UseAllWindowsProcessorGroups} when {@link #javaUsesAllProcessorGroups()}.
   * Windows 11 runs a process's threads on all processor groups, but without the option Java counts
   * the processors of one group. That sizes its garbage collector and compiler threads, and any pool a
   * tool sizes by the processor count, to one group, and it prints a warning each time it starts in a
   * job object that spans several groups.
   */
  public static List<String> getJavaCmd() {
    final String binJava = getBinJava();
    return javaUsesAllProcessorGroups() ? List.of(binJava, USE_ALL_WINDOWS_PROCESSOR_GROUPS) : List.of(binJava);
  }

  /**
   * Whether the tools' Java gets {@code -XX:+UseAllWindowsProcessorGroups}. Of the Java 17 builds, only
   * Microsoft's has the option, a JVM without it does not start, and Windows older than Windows 11 /
   * Windows Server 2022 makes the JVM warn that it ignores it. So it is used only when the tools run on
   * the bundled JRE, FragPipe itself runs on that JRE and finds the option in it, and Windows is new
   * enough. Worked out once.
   */
  public static boolean javaUsesAllProcessorGroups() {
    Boolean b = javaUsesAllProcessorGroups;
    if (b == null) {
      b = OsUtils.isWindows()
          && OsUtils.schedulesAllProcessorGroups(System.getProperty("os.name"), System.getProperty("os.version"))
          && runsOnBundledJre()
          && jvmHasOption("UseAllWindowsProcessorGroups");
      javaUsesAllProcessorGroups = b;
    }
    return b;
  }

  /** Whether the bundled JRE, whose java.exe {@link #getBinJava()} gives the tools, is the one FragPipe runs on. */
  private static boolean runsOnBundledJre() {
    try {
      final Path jre = FragpipeLocations.get().getDirFragpipeRoot().resolve("jre");
      return Files.isRegularFile(jre.resolve("bin/java.exe")) && Files.isSameFile(jre, Paths.get(System.getProperty("java.home")));
    } catch (IOException | RuntimeException e) {
      log.debug("Could not tell whether FragPipe runs on the bundled JRE", e);
      return false;
    }
  }

  private static boolean jvmHasOption(String name) {
    try {
      ManagementFactory.getPlatformMXBean(HotSpotDiagnosticMXBean.class).getVMOption(name);
      return true;
    } catch (RuntimeException | LinkageError e) { // IllegalArgumentException when the JVM has no such option
      return false;
    }
  }

  /** The log's line on the processors: how many the computer has, and whether the Java tools use all processor groups. */
  public static String processorInfo() {
    return "Logical processors: " + OsUtils.logicalProcessors() + (javaUsesAllProcessorGroups() ? " (Java tools use all processor groups)" : "");
  }

  /** What the UI cache saves of the {@code tabs} in {@code edition} ({@link ToolsFolder#forUiCache}). */
  static Properties uiCacheProps(Edition edition, JTabbedPane tabs) {
    return ToolsFolder.forUiCache(edition, FragpipeCacheUtils.tabsSave(tabs));
  }

  /**
   * Saves the UI cache now, on the calling thread, where {@link MessageSaveCache} saves it in the background. A queued
   * run is a headless FragPipe that reads the UI cache from disk for the settings its workflow leaves out, such as the
   * DIA-NN executable ({@link DiannPanel#KEY_EXECUTABLE_PATH}), and the GUI otherwise saves the cache only when a run
   * starts or the window closes. Does nothing before the main window is built; a cache that cannot be saved is logged.
   */
  public static void saveCacheNow() {
    final Fragpipe fp = Bus.getStickyEvent(Fragpipe.class);
    if (fp == null) {
      return;
    }
    try {
      fp.saveCache();
    } catch (IllegalStateException ex) {
      log.error("Error while trying to save cache", ex);
    }
  }

  /** Synchronized: the window's closing, a run's start ({@link MessageSaveCache}) and {@link #saveCacheNow} may overlap. */
  private synchronized void saveCache() {
    log.debug("Saving cache started");
    NoteFragpipeCache cache = Bus.getStickyEvent(NoteFragpipeCache.class);
    if (cache == null)
      throw new IllegalStateException("cache NoteFragpipeCache can't be null");

    Properties tabsAsProps = uiCacheProps(Edition.CURRENT, tabs);
    PropertiesUtils.merge(cache.propsUiState, Collections.singletonList(tabsAsProps));

    log.debug("Saving ui cache: collected {} properties from UI. Size after merging with cached object: {}.",
        tabsAsProps.size(), cache.propsUiState.size());
    try {
      cache.propsUiState.setPath(FragpipeLocations.get().getPathUiCache(true));
      // Replaced in one step: a queued run may be reading it (PropsFile.saveReplacing).
      cache.propsUiState.saveReplacing();
    } catch (IOException ex) {
      log.error("Error saving ui cache. It won't affect the results.");
    }
    try {
      cache.propsRuntime.setPath(FragpipeLocations.get().getPathRuntimeCache(true));
      cache.propsRuntime.saveReplacing();
    } catch (IOException ex) {
      log.error("Error saving runtime cache. It won't affect the results.");
    }

    // saving workflows
    Path dirWorkflows = FragpipeLocations.get().getDirWorkflows();
    Path lts = FragpipeLocations.get().getPathLongTermStorage().resolve(dirWorkflows.getFileName());
    log.debug("Trying to save workflows between sessions. From: {}, To: {}", dirWorkflows, lts);
    try {
      FileUtils.copyDirectory(dirWorkflows.toFile(), lts.toFile());
    } catch (IOException e) {
      log.error("Error saving workflows between sessions.");
      throw new IllegalStateException(e);
    }
  }

  public static FormEntry.Builder fe(JComponent comp, String compName) {
    return FormEntry.builder(comp, StringUtils.prependOnce(compName, PREFIX_FRAGPIPE));
  }

  public static FormEntry.Builder fe(JComponent comp, String compName, String prefix) {
    return FormEntry.builder(comp, StringUtils.prependOnce(compName, prefix));
  }

  public static Builder feNoCache(JComponent comp, String compName) {
    return feNoCache(comp, compName, PREFIX_FRAGPIPE);
  }

  public static FormEntry.Builder feNoCache(JComponent comp, String compName, String prefix) {
    return FormEntry.builder(comp, StringUtils.prependOnce(StringUtils.appendOnce(compName, PROP_NOCACHE), prefix));
  }

  static void main0() {
    if (!headless && (workflowFile != null || manifestFile != null || workdir != null)) {
      System.err.println("It looks like you want to run " + PROGRAM_TITLE + " in headless mode, but you did not add --headless flag. Please double check your command.");
      System.exit(1);
    }

    if (!headless) {
      SwingUtils.setLaf();
    }

    FragpipeLoader fragpipeLoader = new FragpipeLoader();
    Bus.register(fragpipeLoader);
    if (headless) {
      if (workflowFile == null || !Files.exists(workflowFile) || !Files.isReadable(workflowFile) || !Files.isRegularFile(workflowFile)) {
        System.err.println("Please provide --workflow <path to workflow file> in the headless mode.");
        System.exit(1);
      } else if (manifestFile == null || !Files.exists(manifestFile) || !Files.isReadable(manifestFile) || !Files.isRegularFile(manifestFile)) {
        System.err.println("Please provide --manifest <path to manifest file> in the headless mode.");
        System.exit(1);
      } else if (ram != null && ram < 0) {
        System.err.println("ram is smaller than 0.");
        System.exit(1);
      } else if (nThreadsHeadlessOnly != null && nThreadsHeadlessOnly < 0) {
        System.err.println("Number of threads is smaller than 0.");
        System.exit(1);
      } else if (workdir == null || workdir.isEmpty()) {
        System.err.println("The path to workdir does not look right.");
        System.exit(1);
      } else if (philosopherBinPath != null && !isReadableFile(philosopherBinPath)) {
        System.err.println("Philosopher binary file path " + philosopherBinPath + " does not seem right.");
        System.exit(1);
      } else {
        workdir = Paths.get(workdir).toAbsolutePath().normalize().toString();
        if (philosopherBinPath != null) {
          philosopherBinPath = Paths.get(philosopherBinPath).toAbsolutePath().normalize().toString();
        }
        if (nThreadsHeadlessOnly != null && nThreadsHeadlessOnly == 0) {
          nThreadsHeadlessOnly = Math.max(1, Math.min(OsUtils.logicalProcessors(), maxProcessors));
        }
        headless(workflowFile);
      }
    }
  }

  /**
   * What {@code edition} has to say about the tools folders a headless run was given
   * ({@link ToolsFolder#notes}): a warning that it ignores --config-tools-folder ({@code flag}, null
   * without one), and a note on the folder that the {@code workflow} or else the UI cache
   * ({@code cache}, may be null) names, which it ignores as well. The workflow is left as it is; the
   * Config tab's field ignores its folder when it loads. The run prints the notes once its log is
   * open ({@link FragpipeRun#startConsoleLog}), since it clears the console when it starts.
   */
  static List<String> headlessToolsFolderNotes(Edition edition, Properties workflow, Properties cache, String flag, String installation) {
    return ToolsFolder.choose(edition, true, flag, ToolsFolder.loaded(workflow, cache), installation).notes();
  }

  public static void headless(final Path workflowFile) {
    // Add shutdown hook to flush+close the streaming log when the user presses Ctrl+C / sends
    // SIGTERM. The log is written incrementally to disk during the run (see StreamingLogWriter), so
    // the hook only needs to flush and close - it does NOT call console.getText(), and finish()
    // never touches the TextConsole monitor. This is the crux of the hang fix: a run thread stuck
    // while holding that monitor can no longer block shutdown.
    Runtime.getRuntime().addShutdownHook(new Thread(() -> {
      if (headlessLogSaved || streamingLog == null) {
        return;
      }
      // Run finish() on a daemon thread with a bounded wait so that even a hung disk (NFS stall,
      // full disk) cannot make the process unkillable by SIGTERM. accept() already flushes on every
      // chunk, so giving up after the timeout loses at most the final partial (newline-less) line.
      Thread t = new Thread(() -> streamingLog.finish(), "FragPipe-LogSaver-worker");
      t.setDaemon(true);
      t.start();
      try {
        t.join(5000);   // give up after 5s; file already flushed live
      } catch (InterruptedException ignored) {
      }
    }, "FragPipe-LogSaver-ShutdownHook"));

    try {
      initDone.await();
    } catch (InterruptedException ex) {
      throw new RuntimeException(ex);
    }

    final FragpipeLocations fpl = FragpipeLocations.get();

    PropsFile propsFile = fpl.tryLoadSilently(workflowFile, "user");

    // If there are parameters from command, they have the higher priority than those in the workflow file.
    if (Fragpipe.ram != null) {
      propsFile.setProperty("workflow.ram", Fragpipe.ram + "");
    } else if (propsFile.getProperty("workflow.ram") == null) {
      propsFile.setProperty("workflow.ram", "0");
    }
    if (Fragpipe.nThreadsHeadlessOnly != null) {
      propsFile.setProperty("workflow.threads", Fragpipe.nThreadsHeadlessOnly + "");
    } else if (propsFile.getProperty("workflow.threads") == null) {
      propsFile.setProperty("workflow.threads", Math.max(1, Math.min(OsUtils.logicalProcessors() - 1, maxProcessors)) + "");
    }
    propsFile.setProperty("workdir", Fragpipe.workdir);
    final NoteFragpipeCache cache = Bus.getStickyEvent(NoteFragpipeCache.class);
    toolsFolderNotes = headlessToolsFolderNotes(Edition.CURRENT, propsFile, cache == null ? null : cache.propsUiState,
        toolsFolderPath, ToolsFolder.installation());
    toolsFolderNotes.stream().filter(note -> note.startsWith("WARNING: ")).forEach(note -> log.warn(note.substring("WARNING: ".length())));

    // Load the workflow, then the manifest; either one that fails to load stops the run. Unlike a workflow loaded in
    // the GUI, this one keeps the DIA-NN executable it may set (diann.executable-path). The DIA
    // panel of the Quant tab checks the executable once the workflow is in: the workflow's, or the UI cache's when the
    // workflow sets none or a blank one.
    removeBlankDiannExecutable(propsFile);
    // The Quant tab runs one quantification step at most, and nobody is there to pick one.
    final String quantRefusal = TabQuant.headlessWorkflowRefusal(propsFile, workflowFile);
    if (quantRefusal != null) {
      log.error("{} Stopping.", quantRefusal);
      System.exit(1);
    }
    stopIfFailed(loadWorkflowStep, MessageLoadUi.headlessWorkflow(propsFile), workflowFile);
    stopIfFailed(loadManifestStep, new MessageManifestLoad(), manifestFile);

    try {
      Thread.sleep(500);
    } catch (InterruptedException ex) {
      throw new RuntimeException(ex);
    }

    Bus.post(new MessageRun(dryRun, resume));

    try {
      runDone.await();
    } catch (InterruptedException e) {
      throw new RuntimeException(e);
    }

    // runDone is released only when the run is truly finished: for a real run when ProcessManager's
    // queue fully drains (ProcessManager.submit()), and for a dry run / no-op run from
    // TabRun.on(MessageRun). Every failure path calls System.exit() earlier, so reaching here means
    // the run completed; exit explicitly. In headless mode the AWT Event Dispatch Thread is still a
    // live non-daemon thread (Swing components are constructed and the console document is appended
    // to even when headless) and AWT auto-shutdown of that thread is unreliable - without this the
    // JVM can hang for a long time after "ALL JOBS DONE" waiting for the EDT to terminate on its own.
    System.exit(0);
  }

  /**
   * Removes a blank DIA-NN executable ({@link DiannPanel#KEY_EXECUTABLE_PATH}) from a headless run's workflow, so that the
   * workflow sets none and the UI cache's stays. A run's own fragpipe.workflow records the setting blank when no DIA-NN
   * executable was set.
   */
  static void removeBlankDiannExecutable(Properties workflow) {
    final String path = workflow.getProperty(DiannPanel.KEY_EXECUTABLE_PATH);
    if (path != null && path.isBlank()) {
      workflow.remove(DiannPanel.KEY_EXECUTABLE_PATH);
    }
  }

  /** Whether {@code path} is a readable regular file; a path that is not even a path, such as {@code <path>}, is not. */
  static boolean isReadableFile(String path) {
    try {
      final Path p = Paths.get(path);
      return !path.isEmpty() && Files.exists(p) && Files.isReadable(p) && Files.isRegularFile(p);
    } catch (InvalidPathException e) {
      return false;
    }
  }

  /**
   * Posts the message that runs a step of a headless run, waits for the step and stops the run with
   * exit code 1 if it failed. What it threw is already logged with its stack trace ({@link HeadlessStep#run},
   * or the bus for what a subscriber threw), except a bad input, which is described here.
   */
  private static void stopIfFailed(HeadlessStep step, Object message, Path file) {
    final Throwable failure;
    try {
      failure = step.postAndAwait(message);
    } catch (InterruptedException ex) {
      throw new RuntimeException(ex);
    }
    if (failure != null) {
      log.error("Could not load the {} file {}: {}. Stopping.", step.what(), file, HeadlessStep.describe(failure));
      System.exit(1);
    }
  }

  static void displayMainWindow() {
    log.debug("Entered displayMainWindow");
    java.awt.EventQueue.invokeLater(() -> {
      log.debug("Creating Fragpipe instance");
      final Fragpipe fp0 = new Fragpipe();
      log.debug("Done creating Fragpipe instance");
      if (headless) {
        initDone.countDown();
        return;
      }
      final JFrame fp = fp0.toJFrame();

      fp.pack();
      // no narrower than the row of tabs, nor than any tab can be laid out without being cut
      MainWindowWidth.setMinimum(fp, fp0.tabs, MIN_HEIGHT);
      decorateFrame(fp);
      log.debug("Showing Fragpipe frame");

      final TabRun tabRun = Bus.getStickyEvent(TabRun.class);
      fp.addWindowListener(new WindowAdapter() {
        public void windowClosing(WindowEvent we) {
          final String queueNote = tabRun == null ? "" : tabRun.queueExitNote();
          int result = JOptionPane.showConfirmDialog(fp, queueNote.isEmpty() ? "Do you want to exit now?" : "Do you want to exit now?\n\n" + queueNote,
              PROGRAM_TITLE, JOptionPane.YES_NO_OPTION);
          if (result == JOptionPane.YES_OPTION) {
            if (tabRun != null) {
              tabRun.saveQueueForNextStart(); // so that closing loses no run of the queue
            }
            fp.setDefaultCloseOperation(JFrame.EXIT_ON_CLOSE);
          } else {
            fp.setDefaultCloseOperation(JFrame.DO_NOTHING_ON_CLOSE);
          }
        }
      });

      if (tabRun != null) {
        tabRun.restoreQueue(); // the runs that had not finished when FragPipe last closed
      }
      fp.setVisible(true);

      Rectangle screen = ScreenUtils.getScreenTotalArea(fp);
      // no wider than the screen: its minimum width is no wider either (MainWindowWidth)
      final int width = Math.min(ScreenUtils.getScreenWorkingArea(fp).width, fp.getWidth());
      fp.setSize(width, Math.min((int)(screen.height * 0.8), fp.getHeight()));
      SwingUtils.centerFrame(fp);

      // Export all workflows (for development use)
      // devExportAllWorkflows("G:\\1");
    });
  }

  private static void devExportAllWorkflows(String outputDirStr) {
    System.out.println("=== Starting workflow export ===");
    Path outputDir = java.nio.file.Paths.get(outputDirStr);
    int exported = WorkflowExporter.exportAllWorkflows(outputDir);
    System.out.println("=== Workflow export complete: " + exported + " workflows ===");
  }

  private TextConsole createConsole() {
    TextConsole c = new TextConsole(false);
    final Font currentFont = c.getFont();
    c.setFont(new Font(Font.MONOSPACED, currentFont.getStyle(), currentFont.getSize()));
    c.setContentType("text/plain; charset=UTF-8");
    c.addMouseListener(new MouseAdapter() {

      @Override
      public void mouseReleased(MouseEvent e) {
        if (e.isPopupTrigger()) {
          doPop(e);
        }
      }

      private void doPop(MouseEvent e) {
        JPopupMenu menu = new JPopupMenu();
        JMenuItem menuItem = new JMenuItem("Export to text file");
        menuItem.addActionListener(e1 -> Bus.post(new MessageExportLog()));
        menu.add(menuItem);
        menu.show(e.getComponent(), e.getX(), e.getY());
      }
    });

    LogbackJTextPaneAppender appender = new LogbackJTextPaneAppender();
    appender.start();
    log.debug("Started LogbackJTextPaneAppender logger");
    appender.setTextPane(c);

    return c;
  }

  /**
   * Use to name all the components that need to save state between runs. Will prepend their name
   * with "fragpipe." prefix.
   */
  public static Component rename(Component comp, String name) {
    return rename(comp, name, false);
  }

  /**
   * Use to name all the components that need to save state between runs.
   * Will prepend their name with "fragpipe." prefix.
   */
  public static Component rename(Component comp, String name, boolean isNoCache) {
    String s = PREPEND_FRAGPIPE.apply(name);
    comp.setName(isNoCache ? APPEND_NO_CACHE.apply(s) : s);
    return comp;
  }

  /**
   * Use to name all the components that need to save state between runs.
   * Will prepend their name with provided prefix.
   */
  public static Component rename(Component comp, String name, String prefix) {
    return rename(comp, name, prefix, false);
  }

  /**
   * Use to name all the components that need to save state between runs.
   * Will prepend their name with provided prefix.
   * @param isNoCache Also append name with 'no-cache' tag. Useful if you want to have a unique name
   *                  for an element, but don't want it to be saved to cache file.
   */
  public static Component rename(Component comp, String name, String prefix, boolean isNoCache) {
    String s = StringUtils.prependOnce(name, prefix);
    comp.setName(isNoCache ? APPEND_NO_CACHE.apply(s) : s);
    return comp;
  }

  /** Same as calling {@link #rename(Component, String, boolean)} with True as last arg. */
  public static Component renameNoCache(Component comp, String name) {
    return rename(comp, name, true);
  }

  public static Component renameNoCache(Component comp) {
    String name = comp.getName();
    if (StringUtils.isBlank(name))
      return comp;
    comp.setName(APPEND_NO_CACHE.apply(name));
    return comp;
  }

  /** Same as calling {@link #rename(Component, String, boolean)} with True as last arg. */
  public static Component renameNoCache(Component comp, String name, String prefix) {
    return rename(comp, name, prefix, true);
  }

  /**
   * The main window's row of tabs, empty. Their titles are bold, at the usual size; the sub-tabs of the Quant and
   * Special Reports tabs, beneath them, have only their method's line in bold.
   */
  static JTabbedPane createMainTabs() {
    final JTabbedPane tp = new JTabbedPane(JTabbedPane.TOP, JTabbedPane.SCROLL_TAB_LAYOUT);
    tp.setFont(tp.getFont().deriveFont(Font.BOLD));
    return tp;
  }

  private JTabbedPane createTabs(TextConsole console) {
    log.debug("Start createTabs()");
    final JTabbedPane tp = createMainTabs();

    TabConfig tabConfig = new TabConfig(console);
    TabWorkflow tabWorkflow = new TabWorkflow();
    TabDiaPseudoMs2 tabDiaPseudoMs2 = new TabDiaPseudoMs2();
    TabDatabase tabDatabase = new TabDatabase();
    TabMsfragger tabMsfragger = new TabMsfragger();
    TabValidation tabValidation = new TabValidation();
    TabGlyco tabGlyco = new TabGlyco();
    TabLibraryBuilder tabLibraryBuilder = new TabLibraryBuilder();
    TabQuant tabQuant = new TabQuant();
    TabDeNovo tabDeNovo = new TabDeNovo();
    TabSkyline tabSkyline = new TabSkyline();
    TabReports tabReports = new TabReports();
    TabDownstream tabDownstream = new TabDownstream();
    TabRun tabRun = new TabRun(console, tabDownstream);

    uiTabConfig = new UiTab(TabConfig.TAB_NAME, tabConfig, "/org/nesvilab/fragpipe/icons/150-cogs.png", null, true);
    uiTabWorkflow = new UiTab(TAB_NAME_LCMS, tabWorkflow,
      "/org/nesvilab/fragpipe/icons/icon-workflow-16.png", null, true);
    uiTabDiaPseudoMS2 = new UiTab("DIA Pseudo MS2", tabDiaPseudoMs2,
        "/org/nesvilab/fragpipe/icons/dia-umpire-16x16.png", null, true);
    uiTabDb = new UiTab("Database", tabDatabase,
        "/org/nesvilab/fragpipe/icons/icon-dna-helix-16.png", null, true);
    uiTabFragger = new UiTab(TAB_NAME_MSFRAGGER, tabMsfragger,
        "/org/nesvilab/fragpipe/icons/bolt-outlined-16.png", null, true);
    uiTabValidation = new UiTab("Validation", tabValidation,
      "/org/nesvilab/fragpipe/icons/icon-filtration-16.png", null, true);
    uiTabGlyco = new UiTab("Glyco", tabGlyco, "/org/nesvilab/fragpipe/icons/glyco-16.png", null, true);
    uiTabLibraryBuilder = new UiTab(TabLibraryBuilder.TAB_NAME, tabLibraryBuilder, "/org/nesvilab/fragpipe/icons/icon-library-16.png",
        "Empirical, transfer-learned and predicted spectral libraries", false); // its panels scroll beneath its bar
    uiTabQuant = new UiTab(TabQuant.TAB_NAME, tabQuant, "/org/nesvilab/fragpipe/icons/icon-scales-balance-color-2-16.png",
        "DDA MS1, DDA isobaric and DIA quantification", false); // its pages scroll beneath its sub-tabs
    uiTabDeNovo = new UiTab("De Novo", tabDeNovo, "/org/nesvilab/fragpipe/icons/bolt-outlined-16.png", null, true);
    uiTabSkyline = new UiTab("Skyline", tabSkyline, "/org/nesvilab/fragpipe/icons/icon-skyline-16.png", null, true);
    // Not wrapped in a scroll pane: each sub-tab scrolls on its own, so the sub-tab strip stays in view.
    uiTabReports = new UiTab("Special Reports", tabReports, "/org/nesvilab/fragpipe/icons/185-clipboard.png", null, false);
    uiTabRun = new UiTab("Run", tabRun, "/org/nesvilab/fragpipe/icons/video-play-16.png", null, false);
    uiTabDownstream = new UiTab("Downstream", tabDownstream, "/org/nesvilab/fragpipe/icons/icon-saint-20.png", null, false);

    addTab(tp, uiTabConfig);
    addTab(tp, uiTabWorkflow);
    addTab(tp, uiTabDiaPseudoMS2);
    addTab(tp, uiTabDb);
    addTab(tp, uiTabFragger);
    addTab(tp, uiTabValidation);
    addTab(tp, uiTabDeNovo);
    addTab(tp, uiTabGlyco);
    addTab(tp, uiTabLibraryBuilder);
    addTab(tp, uiTabQuant);
    addTab(tp, uiTabSkyline);
    addTab(tp, uiTabReports);
    addTab(tp, uiTabRun);
    addTab(tp, uiTabDownstream);

    log.debug("Done createTabs()");
    return tp;
  }

  public static void decorateFrame(Window frame) {
    frame.setIconImages(ToolingUtils.loadIcon());
  }

  private synchronized void initUi() {
    log.debug("Start Fragpipe.initUi()");
    final JFrame fp = this.toJFrame();
    if (!headless) {
      fp.setDefaultCloseOperation(JFrame.EXIT_ON_CLOSE);
      fp.setTitle(PROGRAM_TITLE + " (v" + Version.version() + ")");
      fp.setLocale(Locale.ROOT);
      // Scaled as the UI is: on Linux, where Java itself does not scale, FlatLaf scales the UI to the screen's DPI
      // (the X server's, over X forwarding). Unscaled, the window was as wide as its scaled row of tabs but no taller.
      fp.setPreferredSize(UIScale.scale(new Dimension(1700, 1300)));
      fp.setLayout(new MigLayout(new LC().fill()));
    }
    defFont = new JLabel("dummy label to get default font from");
    console = createConsole();
    tabs = createTabs(console);
    if (!headless) {
      fp.add(tabs, new CC().grow());
    }
    if (OsUtils.isMac()) {
      JComponent message = createUnsupportedOsMessage();
      if (!headless) {
        JOptionPane.showMessageDialog(this.toJFrame(), Dialogs.asMessage(message, false), UNSUPPORTED_OS_TITLE,
            JOptionPane.INFORMATION_MESSAGE);
      }
    }

    log.debug("Done Fragpipe.initUi()");
  }

  /** The message FragPipe shows at startup on macOS, under the title {@link #UNSUPPORTED_OS_TITLE}. */
  static JComponent createUnsupportedOsMessage() {
    final String notes = PROGRAM_TITLE + " is not supported on Mac. Some software used by " + PROGRAM_TITLE + " do not work on Mac.";
    return Dialogs.message(notes);
  }

  private void initMore() {
    // Taken before subscribing: registering delivers the UI cache (NoteFragpipeCache) to this at once, and the
    // workflows load after it.
    uiDefaults = settingsOf(tabs);
    log.debug("Fragpipe.initMore() started, subscribing to bus");
    Bus.register(this);
    Bus.register(tips);
    Bus.postSticky(new NoteConfigTips(tips));
    Bus.postSticky(this);

    // initialize singletons (mainly to subscribe them to the bus)
    ProcessManager.get();

    if (!headless) {
      // so that the first files added are read at once; only with the Detect data types box checked
      if (TabWorkflow.isDetectingDataTypes()) {
        DataTypeDetector.warmUpInBackground();
      }
    }
  }

  @Subscribe(threadMode = ThreadMode.ASYNC)
  public void on(MessageSaveCache m) {
    saveCache();
  }

  @Subscribe(threadMode = ThreadMode.POSTING)
  public void on(MessageSaveUiState m) {
    log.debug("Writing ui state cache to: {}", m.path.toString());
    try (OutputStream os = Files.newOutputStream(m.path)) {
      PropertiesUtils.storeSorted(TabWorkflow.workflowPropsFromUi(tabs, false), os, ThisAppProps.cacheComments(), true);
    } catch (IOException e) {
      log.error("Could not write fragpipe cache to: {}", m.path.toString());
    }
    log.debug("Done writing ui state cache to: {}", m.path.toString());
  }

  // On the thread that posts it: the Config tab's button posts it on the EDT, which makes and shows the question.
  @Subscribe(threadMode = ThreadMode.POSTING)
  public void on(MessageClearCache m) {
    log.debug("Got message MessageClearCache");
    List<Path> paths = FragpipeLocations.get().getCachePaths();

    JComponent msg = createClearCacheMessage(paths);

    int answer = JOptionPane.showConfirmDialog(this.toJFrame(), Dialogs.asMessage(msg, true), CLEAR_CACHE_TITLE,
        JOptionPane.YES_NO_CANCEL_OPTION);
    if (JOptionPane.OK_OPTION != answer) {
      log.debug("User cancelled cache cleaning");
    } else {
      try {
        log.info("Deleting cache files:\n\t" + paths.stream().map(Path::toString)
            .collect(Collectors.joining("\n\t")));
        FragpipeLocations.get().delete(paths);
      } catch (IOException e) {
        log.error("Error deleting cache files", e);
        SwingUtils.showErrorDialogWithStacktrace(e, this.toJFrame());
      }
    }

    if (m.doClose) {
      dontSaveCacheOnExit = true;
      System.exit(0);
    }
  }

  /**
   * The question "Clear cache and close" asks, under the title {@link #CLEAR_CACHE_TITLE}, for a resizable option pane:
   * whether to delete {@code paths}, listed under it one to a line in a text that can be selected and copied, not
   * edited, in its own scroll pane, capped to the screen's work area, which takes the room the window gains.
   */
  static JComponent createClearCacheMessage(List<Path> paths) {
    final JTextArea list = new JTextArea(paths.stream().map(p -> p.toAbsolutePath().normalize().toString())
        .collect(Collectors.joining("\n")));
    list.setEditable(false);
    list.setRows(paths.size());
    list.setCaretPosition(0); // the scroll pane opens at the first path
    final FormGroup g = new FormGroup(1);
    g.span(Dialogs.message("Delete the following files?"), false);
    g.unrel().spanToBottom(WorkArea.capScroll(new JScrollPane(list)));
    return g;
  }

  @Subscribe(sticky = true, threadMode = ThreadMode.MAIN_ORDERED)
  public void on(NoteFragpipeCache m) {
    log.debug("Got NoteFragpipeCache, updating UI");
    dropRemovedSettings(m.propsUiState);
    // An older FragPipe could save more than one quantification step turned on; the Quant tab runs one.
    final String quantNote = TabQuant.keepMostSpecific(m.propsUiState);
    if (quantNote != null) {
      log.warn(quantNote.substring("WARNING: ".length()));
      if (!headless && console != null) {
        toConsole(quantNote, console);
      }
    }
    loadUi(m.propsUiState, true, !headless, false);
  }

  /**
   * Drops from the UI cache the settings of what was removed, which it keeps otherwise, as saving the cache only adds
   * to it: PTMProphet's, the DIA-NN executable the Config tab held ({@link #OLD_DIANN_BIN_KEY}), the Workflow tab's
   * MS data type ({@link #OLD_MS_DATA_TYPE_KEYS}), the MSFragger tab's peptide mass range
   * ({@link RemovedDigestMassRange#KEYS}), the Run tab's summary report check box
   * ({@link #OLD_WRITE_SUMMARY_REPORT_KEY}), the DDA MS1 panel's FreeQuant and IonQuant radios and FreeQuant's
   * windows ({@link #OLD_FREEQUANT_KEYS}), MSBooster's custom modifications ({@link #OLD_MSBOOSTER_CUSTOM_MODS_KEY}),
   * the FragNovo tab's Fragmentation ({@link #OLD_FRAGNOVO_FRAGMENTATION_KEY}), and the MSFragger tab's group
   * variable, once the Group FDR row is set as it grouped ({@link GroupFdr#migrateCache}).
   */
  static void dropRemovedSettings(Properties uiCache) {
    uiCache.keySet().removeIf(k -> k.toString().startsWith(RemovedPtmProphet.KEY_PREFIX));
    uiCache.remove(OLD_DIANN_BIN_KEY);
    OLD_MS_DATA_TYPE_KEYS.forEach(uiCache::remove);
    RemovedDigestMassRange.KEYS.forEach(uiCache::remove);
    uiCache.remove(OLD_WRITE_SUMMARY_REPORT_KEY);
    OLD_FREEQUANT_KEYS.forEach(uiCache::remove);
    uiCache.remove(OLD_MSBOOSTER_CUSTOM_MODS_KEY);
    uiCache.remove(OLD_FRAGNOVO_FRAGMENTATION_KEY);
    GroupFdr.migrateCache(uiCache);
  }

  /**
   * The notes of a workflow as it loads, in the GUI or headless ({@link #workflowNotes}). A removed setting that loads
   * as if the workflow did not set it, MSBooster's custom modifications ({@link #OLD_MSBOOSTER_CUSTOM_MODS_KEY}) among
   * them, makes none.
   */
  static List<String> workflowNotesOf(Properties workflow) {
    final List<String> notes = new ArrayList<>(Features.ignoredWorkflowSettings(Features.EXTENDED_AMINO_ACIDS, Edition.CURRENT.programTitle(), workflow));
    notes.addAll(RemovedPtmProphet.workflowNotes(Edition.CURRENT.programTitle(), workflow));
    notes.addAll(RemovedDigestMassRange.workflowNotes(workflow));
    notes.addAll(PhilosopherFilterSettings.workflowNotes(workflow));
    return notes;
  }

  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageLoadUi m) {
    workflowNotes = Collections.unmodifiableList(workflowNotesOf(m.props));
    workflowNotes.forEach(note -> log.warn(note.substring("WARNING: ".length())));
    if (m.isHeadlessWorkflow) {
      loadWorkflowStep.run(() -> loadUi(m.props, m.validateFasta, m.updateBins, true), null);
    } else {
      loadUi(m.props, m.validateFasta, m.updateBins, true);
    }
    // Shown when the workflow loads too: a saved job, or a run added to the queue, saves the workflow without the
    // setting, so its run cannot warn. In a dialog, not on the console, which shows the output of the run going on, if
    // any, and goes into its log. A headless run prints them once, when it starts.
    final JComponent notesMessage = headless ? null : workflowNotesMessage(workflowNotes);
    if (notesMessage != null) {
      JOptionPane.showMessageDialog(this.toJFrame(), Dialogs.asMessage(notesMessage, false), WORKFLOW_NOTES_TITLE,
          JOptionPane.WARNING_MESSAGE);
    }
  }

  /** The title of the dialog that shows the settings of a loaded workflow that this build ignores. */
  static final String WORKFLOW_NOTES_TITLE = "Workflow settings ignored";

  /**
   * The message of the dialog that shows the notes of a workflow loaded in the GUI ({@link #workflowNotes}): one
   * paragraph each, without its "WARNING: ". Null when there are none.
   */
  static JComponent workflowNotesMessage(List<String> notes) {
    if (notes.isEmpty()) {
      return null;
    }
    return Dialogs.message(notes.stream()
        .map(note -> note.startsWith("WARNING: ") ? note.substring("WARNING: ".length()) : note)
        .map(note -> note.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;"))
        .collect(Collectors.joining("<br><br>")));
  }

  /** Loads {@code props} into the tabs: a workflow ({@code workflow}) or else the UI cache. */
  private void loadUi(Properties props, boolean validateFasta, boolean updateBins, boolean workflow) {
    log.debug("loadUi() called");
    final Map<String, String> propsWorkflowOnly = settingsToLoad(props, workflow, uiDefaults);
    FragpipeCacheUtils.tabsLoad(propsWorkflowOnly, tabs);
    getStickyStrict(TabGlyco.class).importAddedGlycanDefinitions(propsWorkflowOnly);
    Bus.post(new MessageUiRevalidate(validateFasta, updateBins));
  }

  /**
   * The settings {@link #loadUi} puts in the tabs from {@code props}, those for the UI. Settings an earlier FragPipe
   * saved, a workflow's or the UI cache's, are converted first ({@link FragpipeCacheUtils#migrateSettings}), the Group
   * FDR row among them. A workflow ({@code workflow}) then loads with PTM site localization off when it has settings of
   * PTMProphet ({@link RemovedPtmProphet#turnOffLocalization}), then with each setting it lacks at its value in
   * {@code defaults} ({@link WorkflowDefaults#fillMissing}). The UI cache loads as it is otherwise.
   */
  @SuppressWarnings("unchecked")
  static Map<String, String> settingsToLoad(Properties props, boolean workflow, Map<String, String> defaults) {
    final Map<String, String> settings = (Map) props.entrySet().stream().filter(e -> TabWorkflow.filterPropsForUi((String) e.getKey())).collect(Collectors.toMap(Entry::getKey, Entry::getValue));
    // before the defaults fill in the keys that tell a converted workflow from an earlier one
    FragpipeCacheUtils.migrateSettings(settings);
    if (workflow) {
      RemovedPtmProphet.turnOffLocalization(settings);
      WorkflowDefaults.fillMissing(settings, defaults);
    }
    return settings;
  }

  /**
   * The settings of {@code tabs} as a workflow holds them: their defaults when the tabs are as built. None when they
   * cannot be read, so that FragPipe still starts and a workflow loads only the settings it has.
   */
  static Map<String, String> settingsOf(JTabbedPane tabs) {
    try {
      return PropertiesUtils.toMap(FragpipeCacheUtils.tabsSave(tabs));
    } catch (RuntimeException e) {
      log.error("Could not read the default settings. A workflow will load only the settings it has.", e);
      return Collections.emptyMap();
    }
  }

  @Subscribe(sticky = true, threadMode = ThreadMode.MAIN_ORDERED)
  public void on(NoteFragpipeProperties m) {
    if (m.propsFix == null) {
      log.debug("Got NoteFragpipeProperties with null props");
      return;
    }
    String remoteVer = m.propsFix.getProperty(PROP_LAST_RELEASE_VER);
    int cmp = VersionComparator.cmp(Version.version(), remoteVer);
    log.debug("Got NoteFragpipeProperties, property {}={}. Current version: {}, their comparison = {}", PROP_LAST_RELEASE_VER, remoteVer, Version.version(), cmp);
    String announcement = m.propsFix.getProperty(Version.PROP_ANNOUNCE);
    if (cmp < 0) {
      Bus.postSticky(new NoteFragpipeUpdate(remoteVer, m.propsFix.getProperty("fragpipe.download-url"), announcement));
    }

    if (StringUtils.isNotBlank(announcement) && cmp >= 0) {
      Bus.postSticky(new NoteFragpipeUpdate("", "", announcement));
    }

    // check for potential new update packages
    List<UpdatePackage> updates = FragpipeUpdater.checkNewUpdatePackages(m.propsFix);
    FragpipeUpdater.askToDownloadUpdates(this.toJFrame(), updates);
  }



  @Subscribe
  public void on(SubscriberExceptionEvent m) {
    // a headless run stops if this happened while it loaded its workflow or its manifest
    loadWorkflowStep.subscriberThrew(m.throwable);
    loadManifestStep.subscriberThrew(m.throwable);
    log.error("Error delivering events through the bus", m.throwable);
    SwingUtils.showErrorDialogWithStacktrace(m.throwable, this.toJFrame());
  }

  @Subscribe
  public void on(MessageShowAboutDialog m) {
    showAboutDialog(this.toJFrame());
  }

  private static String createAboutBody() {
    final Properties p = ThisAppProps.getRemotePropertiesWithLocalDefaults();
    String linkSite = p.getProperty(ThisAppProps.PROP_LAB_SITE_URL, "https://www.nesvilab.org/");

    return PROGRAM_TITLE + " Proteomics Platform (v" + Version.version() + ")<br>"
        + "<a href=\"" + linkSite + "\">Alexey Nesvizhskii lab</a><br/>"
        + "University of Michigan<br><br>"
        + "<a href='https://fragpipe.nesvilab.org/'>FragPipe GUI</a>: Fengchao Yu, Dmitry Avtonomov, Daniel Polasky, Guo Ci Teo<br><br>"
        + "Engines (software developers):<br>"
        + "<a href='https://msfragger.nesvilab.org/'>MSFragger</a>: Andy Kong, Fengchao Yu, Daniel Polasky, Guo Ci Teo, Dmitry Avtonomov<br>"
        + "<a href='https://ionquant.nesvilab.org/'>IonQuant</a>: Fengchao Yu<br>"
        + "<a href='https://diatracer.nesvilab.org/'>diaTracer</a>: Kai Li<br>"
        + "FragCast: Junkang Wei, Fengchao Yu<br>"
        + "FragNovo: Junkang Wei, Fengchao Yu<br>"
        + "FragDIA: Kai Li, Fengchao Yu<br><br>"
        + "Supporting tools (software developers):<br>"
        + "FragSpecLib: Fengchao Yu, Guo Ci Teo<br>"
        + "FragViz: Daniel Polasky, Kai Li, Yi Hsiao, Fengchao Yu<br>"
        + "FragReporter: Yamei Deng, Fengchao Yu<br>"
        + "FragDbSplitter: Fengchao Yu, Guo Ci Teo<br>"
        + "FragMeta: Yamei Deng, Fengchao Yu<br>"
        + "Glyco-Shepherd: Daniel Polasky<br>"
        + "FPOP-Reporter: Daniel Polasky<br>"
        + "GlycoReporter: Daniel Polasky<br>"
        + "<a href='https://github.com/Nesvilab/PTMProphet-rs'>PTMProphet-rs</a>: Fengchao Yu, a Rust port of <a href='http://www.tppms.org/tools/ptm/'>PTMProphet</a> (PTMProphet: David Shteynberg)<br>"
        + "<a href='https://philosopher.nesvilab.org/'>Philosopher</a>: Felipe Leprevost, Yamei Deng<br>"
        + "Philosopher (TPP components): <a href='http://tools.proteomecenter.org/wiki/index.php?title=Software:TPP'>TPP developers with link to the TPP site</a><br>"
        + "<a href='https://tmt-integrator.nesvilab.org/'>TMT-Integrator</a>: Hui-Yin Chang, Yamei Deng, Ruohong Li, Fengchao Yu<br>"
        + "<a href='https://diaumpire.nesvilab.org/'>DIA-Umpire</a>: Chih-Chiang Tsou, Guo Ci Teo<br>"
        + "<a href='https://github.com/Nesvilab/MSBooster'>MSBooster</a>: Kevin Yang, Fengchao Yu<br>"
        + "<a href='https://github.com/Nesvilab/PTM-Shepherd'>PTM-Shepherd</a>: Daniel Geiszler, Daniel Polasky, Andy Kong<br>"
        + "<a href='https://github.com/Nesvilab/MBG'>MBG</a>: Jiechen Shen, Daniel Polasky<br>"
        + "<a href='https://saint-apms.sourceforge.net/Main.html'>SAINT</a>: Hyungwon Choi, Guo Ci Teo<br><br>"
        + "Third-party tools (software developers):<br>"
        + "<a href='https://skyline.ms/project/home/software/Skyline/begin.view'>Skyline</a>: Brendan MacLean, Matthew Chambers (Mike MacCoss Lab)<br>"
        + "<a href='https://github.com/lonelu/PTMLocalization'>O-Pair</a>: Lei Lu, Michael Shortreed, Daniel Polasky<br>"
        + "<a href='http://percolator.ms/'>Percolator</a>: Lukas Käll<br>"
        + "Websites and tutorials: Sarah Haynes<br><br>"
        + "RawFileReader reading tool: Copyright (c) 2016 by Thermo Fisher Scientific, Inc. All rights reserved.<br>"
        + "Bruker SDK library: Included software components: Copyright (c) 2022 by Bruker Daltonics GmbH & Co. KG. All rights reserved.”<br>";
  }

  /** The title of the dialog the Config tab's Credits button opens: who made FragPipe and the tools it runs. */
  public static final String CREDITS_TITLE = "Credits";

  public void showAboutDialog(Component parent) {
    log.debug("Showing the Credits dialog");
    JOptionPane.showMessageDialog(parent, Dialogs.asMessage(createAboutMessage(), true), CREDITS_TITLE,
        JOptionPane.INFORMATION_MESSAGE);
  }

  /**
   * The message of the About dialog: its text, with its links, {@value #ABOUT_CHARS} characters wide, in a scroll pane
   * capped to the screen's work area, which takes the room the window gains.
   */
  static JScrollPane createAboutMessage() {
    HtmlStyledJEditorPane ep = SwingUtils.createClickableHtml(createAboutBody());
    return WorkArea.capScroll(Dialogs.scrollText(ep, ABOUT_CHARS, 0));
  }

  @Subscribe
  public void onNoSubscriberEvent(NoSubscriberEvent m) {
    String message = String.format("No subscribers for message type [%s]", m.originalEvent.getClass().getSimpleName());
    log.debug(message);
    //System.err.println(message);
  }

  /** Places to search for ext folder with reader libs. */
  public static List<Path> getExtBinSearchPaths() {
    NoteConfigMsfragger conf = Bus.getStickyEvent(NoteConfigMsfragger.class);
    if (conf == null || !conf.isValid())
      return Collections.emptyList();
    return Collections.singletonList(Paths.get(conf.path));
  }

  public static void getPropsFixAndSetVal(String prop, Component comp) {
    String v = propsFix().getProperty(prop);
    if (v == null) {
      log.warn("No property in bundle: {}", prop);
    } else {
      SwingUtils.valueSet(comp, v);
    }
  }

  public static String getPropFix(String prop) {
    return getPropFix(prop, null);
  }

  public static String getPropFix(String prop, String dotSuffix) {
    String dotted = StringUtils.isBlank(dotSuffix) ? prop : prop + "." + dotSuffix;
    return propsFix().getProperty(dotted);
  }

  public static Properties propsFix() {
    NoteFragpipeProperties p = Bus.getStickyEvent(NoteFragpipeProperties.class);
    if (p != null && p.propsFix != null) {
      return p.propsFix;
    }
    log.error("Message to developers. Fragpipe properties sticky note was empty, but should have been loaded at startup");
    return ThisAppProps.getLocalProperties();
  }

  public static PropsFile propsVar() {
    NoteFragpipeCache p = Bus.getStickyEvent(NoteFragpipeCache.class);
    if (p != null && p.propsRuntime != null) {
      return p.propsRuntime;
    }
    throw new IllegalStateException("Runtime properties should always at least be initialized to empty Properties object");
  }

  public static void propsVarSet(String name, String value) {
    Objects.requireNonNull(name);
    if (value == null) {
      propsVar().remove(name);
    } else {
      propsVar().setProperty(name, value);
    }
  }
  public static String propsVarGet(String name) {
    return propsVar().getProperty(name);
  }
  public static String propsVarGet(String name, String defaultVal) {
    String v = propsVar().getProperty(name);
    return v == null ? defaultVal : v;
  }

  public static PropsFile propsUi() {
    NoteFragpipeCache p = Bus.getStickyEvent(NoteFragpipeCache.class);
    if (p != null && p.propsUiState != null) {
      return p.propsUiState;
    }
    throw new IllegalStateException("UI State properties should always at least be initialized to empty Properties object");
  }

  /**
   * @throws NoSuchElementException in case a sticky of given class is not on the Bus.
   */
  public static <T> T getStickyStrict(Class<T> clazz) {
    T sticky = Bus.getStickyEvent(clazz);
    if (sticky == null) {
      throw new NoSuchElementException("Sticky note not on the bus: " + clazz.getCanonicalName());
    }
    return sticky;
  }

  public static <T> T getSticky(Class<T> clazz) throws NoStickyException {
    T sticky = Bus.getStickyEvent(clazz);
    if (sticky == null) {
      throw new NoStickyException("Sticky note not on the bus: " + clazz.getCanonicalName());
    }
    return sticky;
  }

  @Subscribe(threadMode = ThreadMode.ASYNC)
  public void on(MessageOpenInExplorer m) {
    if (!headless)
      FragpipeUtils.openInExplorer(this.toJFrame(), m.path.toString());
  }

  static String help() {
    StringBuilder sb = new StringBuilder();
    sb.append(PROGRAM_TITLE).append(" v").append(version()).append("\n");
    sb.append("(c) University of Michigan").append("\n");
    sb.append(OsUtils.OsInfo()).append("\n");
    sb.append(OsUtils.JavaInfo()).append("\n");
    sb.append(OsUtils.NetCoreInfo()).append("\n");
    sb.append("Running without GUI. Usage:\n");
    sb.append("\tWindows: fragpipe.bat --headless --workflow <path to workflow file> --manifest <path to manifest file> --workdir <path to result directory>\n");
    sb.append("\tLinux: fragpipe --headless --workflow <path to workflow file> --manifest <path to manifest file> --workdir <path to result directory>\n");
    sb.append("Options:\n");
    sb.append("\t-h\n");
    sb.append("\t--help                          # Print this help message.\n");
    sb.append("\t--headless                      # Running in headless mode.\n");
    sb.append("\t--workflow <string>             # Specify path to workflow file.\n");
    sb.append("\t--manifest <string>             # Specify path to manifest file.\n");
    sb.append("\t--workdir <string>              # Specify the result directory.\n");
    sb.append("\t--dry-run                       # (optional) Dry run, not really run " + PROGRAM_TITLE + ".\n");
    sb.append("\t--resume                        # (optional) Resume the run before in the result directory: skip the steps it finished, as its "
        + org.nesvilab.fragpipe.process.RunProgress.FILE_NAME + " records them.\n");
    // the defaults as headless() sets them: the option, else the workflow's workflow.ram and workflow.threads
    sb.append("\t--ram <integer>                 # (optional) Specify the maximum allowed memory size. The unit is GB. Set it to 0 to let " + PROGRAM_TITLE + " decide.\n"
        + "\t                                #   Default: the workflow's workflow.ram, else 0.\n");
    sb.append("\t--threads <integer>             # (optional) Specify the number of threads. Set it to 0 to use all logical processors.\n"
        + "\t                                #   Default: the workflow's workflow.threads, else the number of logical processors - 1.\n");
    sb.append("\t--config-tools-folder <string>  # ").append(configToolsFolderHelp(Edition.CURRENT)).append("\n");
    sb.append("To let " + PROGRAM_TITLE + " find the TMT annotation file, put the spectral files (such as mzML, raw or .d) from the same experiment in the same folder. "
        + "Then, create the annotation file with the name ending with annotation.txt in the folder.\n");
    sb.append("Note: There must be only one annotation file in each folder.\n");
    return sb.toString();
  }

  /**
   * What {@link #help()} says about {@code --config-tools-folder} in {@code edition}: that it is
   * ignored, and where the run looks instead ({@link ToolsFolder#choose}).
   */
  static String configToolsFolderHelp(Edition edition) {
    return edition.locksToolsFolder()
        ? "(ignored) " + edition.programTitle() + " always uses the tools folder in its installation. A run given this flag warns and ignores it."
        : "(optional) specify the folder containing MSFragger, IonQuant, and diaTracer. If not specified, using the one in the cache.";
  }
}
