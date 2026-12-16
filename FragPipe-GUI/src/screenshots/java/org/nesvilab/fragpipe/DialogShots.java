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

import java.awt.Component;
import java.awt.Container;
import java.awt.Dialog;
import java.awt.Dimension;
import java.awt.Frame;
import java.awt.GridBagConstraints;
import java.awt.GridBagLayout;
import java.awt.Insets;
import java.awt.Rectangle;
import java.awt.Window;
import java.awt.image.BufferedImage;
import java.io.IOException;
import java.io.Reader;
import java.lang.reflect.Field;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Properties;
import java.util.Set;
import java.util.function.Consumer;
import java.util.stream.Collectors;
import javax.swing.AbstractButton;
import javax.swing.CellRendererPane;
import javax.swing.JCheckBox;
import javax.swing.JComboBox;
import javax.swing.JComponent;
import javax.swing.JDialog;
import javax.swing.JFrame;
import javax.swing.JLabel;
import javax.swing.JList;
import javax.swing.JOptionPane;
import javax.swing.JPanel;
import javax.swing.JProgressBar;
import javax.swing.JRadioButton;
import javax.swing.JRootPane;
import javax.swing.JScrollBar;
import javax.swing.JScrollPane;
import javax.swing.JSpinner;
import javax.swing.JTabbedPane;
import javax.swing.JTable;
import javax.swing.JTree;
import javax.swing.RepaintManager;
import javax.swing.RootPaneContainer;
import javax.swing.SwingConstants;
import javax.swing.border.Border;
import javax.swing.border.CompoundBorder;
import javax.swing.border.TitledBorder;
import javax.swing.plaf.UIResource;
import net.miginfocom.layout.CC;
import net.miginfocom.layout.ConstraintParser;
import net.miginfocom.layout.UnitValue;
import net.miginfocom.swing.MigLayout;
import org.apache.commons.lang3.exception.ExceptionUtils;
import org.nesvilab.fragpipe.ScreenshotWindow.Counts;
import org.nesvilab.fragpipe.ScreenshotWindow.Screen;
import org.nesvilab.fragpipe.api.ApiDialogShots;
import org.nesvilab.fragpipe.api.UpdatePackage;
import org.nesvilab.fragpipe.cmd.CmdDialogShots;
import org.nesvilab.fragpipe.dialogs.DbUniprotIdPanel;
import org.nesvilab.fragpipe.dialogs.EditorDialogShots;
import org.nesvilab.fragpipe.dialogs.GlycanDatabaseSaveDialog;
import org.nesvilab.fragpipe.dialogs.GlycanLoaderFollowupPanel;
import org.nesvilab.fragpipe.dialogs.MBGchooseResiduesDialog;
import org.nesvilab.fragpipe.dialogs.MassOffsetsEditorDialog;
import org.nesvilab.fragpipe.dialogs.QuantLabelAnnotationDialog;
import org.nesvilab.fragpipe.dialogs.SetExpDialog;
import org.nesvilab.fragpipe.dialogs.SetRepDialog;
import org.nesvilab.fragpipe.dialogs.UndefinedGlycanElementsDialog;
import org.nesvilab.fragpipe.tabs.TabDialogShots;
import org.nesvilab.fragpipe.tabs.TabGlyco;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetsCheck.Context;
import org.nesvilab.fragpipe.tools.fragger.Mod;
import org.nesvilab.fragpipe.tools.fragviz.FragVizAnnotateDialog;
import org.nesvilab.fragpipe.tools.fragviz.FragVizAnnotateParams;
import org.nesvilab.fragpipe.tools.glyco.GlycanDatabaseFile;
import org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader;
import org.nesvilab.fragpipe.tools.modtag.ModTagModel;
import org.nesvilab.fragpipe.tools.modtag.ModTagTool;
import org.nesvilab.fragpipe.tools.ptmprophetrs.PtmModsUtils;
import org.nesvilab.fragpipe.tools.tmtintegrator.QuantLabel;
import org.nesvilab.fragpipe.tools.tmtintegrator.QuantLabelAnnotation;
import org.nesvilab.fragpipe.tools.tmtintegrator.TmtAnnotationTable.ExpNameToAnnotationFile;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel;
import org.nesvilab.fragpipe.util.MassOffsetUtils;
import org.nesvilab.fragpipe.util.MassOffsetUtils.MassOffset;
import org.nesvilab.utils.FileUtils;
import org.nesvilab.utils.OsUtils;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.UtilsDialogShots;
import org.nesvilab.utils.swing.Dialogs;
import org.nesvilab.utils.swing.WorkArea;
import umich.ms.glyco.Glycan;

/**
 * Renders FragPipe's dialogs to PNG files for {@link Screenshots}, after the tabs. Each dialog is built as the code
 * that opens it builds it, with sample data as a user first sees it, and is packed but never shown, so nothing opens
 * on screen or waits for a click. Dialogs whose code builds the panel and shows it in one method have their panel
 * built by a package-private factory of that code, which the method calls too; the classes {@code *DialogShots} in
 * the screenshots source set reach those from their packages. A message goes through the wrapper its show call uses,
 * {@link Dialogs#asMessage} (no dialog pictured here goes through {@link SwingUtils#wrapInScrollForDialog}). A dialog
 * with other states (another mode, tab, enablement or content) has a picture of each of them too.
 *
 * <p>A dialog is built for each screen, with that screen's work area set as the one the dialog opens on
 * ({@link WorkArea#simulate}), as a dialog that caps its long content to its work area packs for its screen. For each
 * screen, a dialog is laid out at its packed size, or at the screen's size where it is larger (Windows
 * lets a window grow to about the size of its screen, taskbar included), and its root pane is painted, with FlatLaf's
 * title bar where FlatLaf draws one (Windows). A dialog taller than the work area opens at the top of the screen
 * ({@link Window#setLocationRelativeTo} keeps a window on the screen, not in the work area), with its bottom under the
 * taskbar, so its picture shows only the rows above the taskbar, as the user sees it. The pictures go in
 * {@code <W>x<H>/dialogs/NN-<id>[-<state>].png}, and {@code <W>x<H>/dialogs-metrics.tsv} has a row for each
 * ({@link #COLUMNS}).
 */
final class DialogShots {

  /**
   * The columns of dialogs-metrics.tsv. Sizes are in pixels.
   * <ul>
   *   <li>{@code file}, {@code title}: the picture's file name in {@code dialogs/}, and the window's title.</li>
   *   <li>{@code pref_WxH}: the window's size as its code leaves it, packed (or sized, for a window the code sizes),
   *   title bar included; {@code png_WxH}: the picture's size, the root pane's at that size (or at the screen's, where
   *   the window is larger) cut at the taskbar; {@code min_W}: the window's minimum width.</li>
   *   <li>{@code fits_screen}: yes when the packed window is at least {@value #FIT_MARGIN} px smaller than the
   *   screen's work area in both directions.</li>
   *   <li>{@code hidden_V}: how many px at the bottom of the root pane, such as its buttons, are under the taskbar as
   *   the window opens (at the top of the screen, for a window taller than the work area), and are left out of the
   *   picture; 0 when the window fits in the work area.</li>
   *   <li>{@code overflow_V}, {@code overflow_H}: how much of the content does not show in the window at its size
   *   ({@code png_WxH} plus {@code hidden_V}): how far the views of the outermost scroll panes are larger than their
   *   viewports (a long list or text scrolls on any screen), or how far the content's minimum size is larger than the
   *   window, whichever is more. 0 when it all shows.</li>
   *   <li>{@code inner_boxes}: titled borders in the content, bold or plain (a dialog has no cards); {@code labels}:
   *   labels with text; {@code controls} and {@code controls_disabled}: as metrics.tsv counts them
   *   ({@link ScreenshotWindow#COLUMNS}), the option pane's buttons included; {@code colon_labels}: labels, check
   *   boxes, radio buttons and box titles whose text ends in a colon; {@code right_aligned_labels}: labels aligned
   *   to the right of their cell (MigLayout {@code alignx right} or {@code trailing}, a GridBagLayout anchor at the
   *   end, or a label wider than its text aligned right).</li>
   * </ul>
   */
  static final List<String> COLUMNS = List.of("file", "title", "pref_WxH", "png_WxH", "min_W", "fits_screen",
      "hidden_V", "overflow_V", "overflow_H", "inner_boxes", "labels", "controls", "controls_disabled", "colon_labels",
      "right_aligned_labels");
  /** How much smaller than the work area a window has to be to fit: room to move it and to see what is behind. */
  static final int FIT_MARGIN = 40;
  /** The folder of the pictures in each screen's folder. */
  static final String FOLDER = "dialogs";
  static final String METRICS = "dialogs-metrics.tsv";
  /** FragPipe's sample of mass offsets (a built-in workflow), and a glycan database it ships. */
  private static final String OFFSETS_WORKFLOW = "Mass-Offset-CommonPTMs";
  private static final String GLYCAN_DATABASE = "Human_N-glycans-Reference-144.glyc";
  /** The name of the sample glycan database with residue names FragPipe does not define. */
  private static final String SAMPLE_GLYCAN_FILE = "my-glycans.glyc";
  private static final UnitValue RIGHT = ConstraintParser.parseUnitValueOrAlign("right", true, null);
  private static final UnitValue TRAILING = ConstraintParser.parseUnitValueOrAlign("trailing", true, null);

  /** Builds a dialog, on the EDT, as its code does before showing it. */
  interface Builder {

    Window build() throws Exception;
  }

  /**
   * Thrown by a {@link Builder} for a dialog that cannot be rendered here; the message says why, and the run counts it
   * as skipped. No builder throws it on this commit: it is for rendering an older commit with this class, whose code
   * may have no factory for a dialog yet, to compare with.
   */
  static final class Skip extends Exception {

    Skip(String why) {
      super(why);
    }
  }

  /** Writes a picture and checks its size, as {@link Screenshots} writes the tabs'. */
  interface Pictures {

    void write(BufferedImage image, Path file, Dimension expected, String what) throws IOException;
  }

  /** A picture to take: the dialog's number and id, the state ("" for as it opens), and how to build it. */
  private record Entry(int number, String id, String state, Builder builder) {

    /** {@code NN-<id>[-<state>]}. */
    String file() {
      return String.format(Locale.ROOT, "%02d-%s", number, id) + (state.isEmpty() ? "" : "-" + state);
    }
  }

  /** The picture of a dialog on one screen, its row of dialogs-metrics.tsv, and what is wrong with it. */
  private record Shot(Screen screen, BufferedImage image, List<String> metrics, List<String> problems) {
  }

  private final Path out;
  private final List<Screen> screens;
  private final String workflowName;
  private final Consumer<String> event;
  private final Consumer<String> problem;
  private final Pictures pictures;
  private final List<Entry> entries = new ArrayList<>();
  private final Map<Screen, List<String>> rows = new LinkedHashMap<>();
  /** The startup workflow's settings, which the dialogs that show one of them start from. */
  private Properties workflow;
  private GlycoMassLoader loader;
  private int rendered;
  private int skipped;

  /**
   * @param workflowName the workflow FragPipe loads at startup, which the dialogs that show a setting start from
   */
  DialogShots(Path out, List<Screen> screens, String workflowName, Consumer<String> event, Consumer<String> problem,
      Pictures pictures) {
    this.out = out;
    this.screens = screens;
    this.workflowName = workflowName;
    this.event = event;
    this.problem = problem;
    this.pictures = pictures;
  }

  /** Renders every dialog on every screen, and writes dialogs-metrics.tsv for each. Call off the EDT. */
  void run() throws Exception {
    workflow = workflowProperties(workflowName);
    define();
    for (Screen screen : screens) {
      Files.createDirectories(out.resolve(screen.folder()).resolve(FOLDER));
      rows.put(screen, new ArrayList<>());
    }
    for (Entry entry : entries) {
      render(entry);
    }
    for (Map.Entry<Screen, List<String>> e : rows.entrySet()) {
      final List<String> lines = new ArrayList<>();
      lines.add(String.join("\t", COLUMNS));
      lines.addAll(e.getValue());
      Files.write(out.resolve(e.getKey().folder()).resolve(METRICS), lines, StandardCharsets.UTF_8);
    }
    event.accept("dialogs: " + rendered + " pictures on each screen, of "
        + entries.stream().map(Entry::id).distinct().count() + " dialogs" + (skipped > 0 ? ", " + skipped
        + " skipped (see above)" : "") + "; in <W>x<H>/" + FOLDER + ", and " + METRICS);
  }

  // ------------------------------------------------------------------------------------------------------------
  // the dialogs, in the order of the tabs that open them, then those of a run and of FragPipe itself

  private void define() {
    // Config
    dialog("credits", () -> optionPane(Dialogs.asMessage(Fragpipe.createAboutMessage(), true),
        JOptionPane.INFORMATION_MESSAGE, JOptionPane.DEFAULT_OPTION, null, Fragpipe.CREDITS_TITLE));
    dialog("clear-cache", () -> optionPane(Dialogs.asMessage(Fragpipe.createClearCacheMessage(sampleCachePaths()),
        true), JOptionPane.QUESTION_MESSAGE, JOptionPane.YES_NO_CANCEL_OPTION, null, Fragpipe.CLEAR_CACHE_TITLE));

    // Workflow
    dialog("set-experiment", () -> new SetExpDialog((Frame) null));
    dialog("set-replicate", () -> new SetRepDialog((Frame) null));
    final String description = workflow.getProperty("workflow.description", "Description not present");
    dialog("save-workflow", () -> optionPane(Dialogs.asMessage(TabDialogShots.saveWorkflow(workflowName,
        description, true), true), JOptionPane.QUESTION_MESSAGE, JOptionPane.OK_CANCEL_OPTION, null,
        TabDialogShots.SAVE_WORKFLOW_TITLE));
    state("custom-folder", () -> optionPane(Dialogs.asMessage(TabDialogShots.saveWorkflow("my-search.workflow",
        description, false), true), JOptionPane.QUESTION_MESSAGE, JOptionPane.OK_CANCEL_OPTION, null,
        TabDialogShots.SAVE_WORKFLOW_TITLE));
    dialog("cannot-add-files", () -> {
      final JPanel panel = TabDialogShots.badPaths(sampleAddedFiles());
      if (panel == null) {
        throw new IllegalStateException("FragPipe would add every sample file, so it shows no dialog");
      }
      return optionPane(panel, JOptionPane.WARNING_MESSAGE, JOptionPane.DEFAULT_OPTION, null,
          "Cannot add these files");
    });
    dialog("skipped-missing-files", () -> optionPane(Dialogs.asMessage(TabDialogShots.missingFiles(List.of(
        sample("data", "HeLa_01.mzML"), sample("data", "HeLa_02.mzML"))), true),
        JOptionPane.INFORMATION_MESSAGE, JOptionPane.DEFAULT_OPTION, null, TabDialogShots.MISSING_FILES_TITLE));
    dialog("skipped-diatracer-outputs", () -> optionPane(Dialogs.asMessage(TabDialogShots.skippedDiaTracerOutputs(
        List.of(sample("timsTOF", "HeLa_DIA_01_diatracer.mzML"), sample("timsTOF", "HeLa_DIA_02_diatracer.mzML"))),
        true), JOptionPane.INFORMATION_MESSAGE, JOptionPane.DEFAULT_OPTION, null, TabDialogShots.DIATRACER_TITLE));
    dialog("detecting-data-types", () -> {
      final List<Path> files = new ArrayList<>();
      for (int i = 1; i <= 40; i++) {
        files.add(sample("data", String.format("HeLa_%02d.raw", i)));
      }
      return TabDialogShots.dataTypeProgress(files, 12);
    });

    // Database
    dialog("download-db-options", () -> optionPane(Dialogs.asMessage(new DbUniprotIdPanel(), false),
        JOptionPane.QUESTION_MESSAGE, JOptionPane.OK_CANCEL_OPTION, null, "Download options"));
    dialog("db-progress", () -> ApiDialogShots.databaseDownloadProgress());

    // MSFragger
    dialog("mass-offsets-editor", () -> EditorDialogShots.massOffsets(sampleOffsets(), false, sampleContext()));
    dialog("mass-offsets-assign", () -> {
      final Set<String> existing = sampleOffsets().stream().map(o -> MassOffsetUtils.formatMass(o.mass))
          .collect(Collectors.toCollection(LinkedHashSet::new));
      existing.add(MassOffsetUtils.formatMass(0));
      return EditorDialogShots.pasteMassOffsets(existing,
          "79.96633\n203.07937\t{N[^P][ST]}\t204.08667, 366.13949\n15.9949\n42.01057\n");
    });
    state("set-sites-and-ions", () -> EditorDialogShots.assignMassOffsets(3, sampleOffsets().size() + 1));
    dialog("mass-offsets-help", () -> EditorDialogShots.massOffsetsHelp(MassOffsetsEditorDialog.HELP_TITLE));

    // Glyco
    dialog("glycan-database-options", () -> okCancel(new GlycanLoaderFollowupPanel(loader()),
        GlycanLoaderFollowupPanel.TITLE));
    dialog("undefined-glycan-residues", () -> new UndefinedGlycanElementsDialog(null, SAMPLE_GLYCAN_FILE,
        GlycanDatabaseFile.read(sampleGlycanFile()).findUndefinedElements(loader().glycanResidues),
        loader().glycanResidues));
    dialog("glycan-database-save", () -> {
      final GlycanDatabaseFile db = GlycanDatabaseFile.read(glycanDir().resolve(GLYCAN_DATABASE));
      final List<Glycan> glycans = db.parse(loader().glycanResidues);
      // loaded with the default options, which add no combinations: what is loaded is what the file holds
      return new GlycanDatabaseSaveDialog(null, glycans, glycans, db.getGlyTouCanIds(loader().glycanResidues));
    });
    dialog("glycan-definitions-editor", () -> EditorDialogShots.glycanDefinitions(glycanDir(), 0));
    state("modifications", () -> EditorDialogShots.glycanDefinitions(glycanDir(), 1));
    state("oxonium-ions", () -> EditorDialogShots.glycanDefinitions(glycanDir(), 2));
    dialog("glycan-help", () -> EditorDialogShots.help(TabGlyco.HELP_TITLE,
        privateString(TabGlyco.class, "HELP_GLYCAN_DATABASE")));
    dialog("mbg-choose-residues", () -> new MBGchooseResiduesDialog(null, loader(),
        workflow.getProperty("mbg.residues_to_add", "")));

    // Quant › DDA Isobaric
    final String labelName = workflow.getProperty("tmtintegrator.channel_num", "TMT-6");
    final ExpNameToAnnotationFile plex = new ExpNameToAnnotationFile("plex1", List.of(), "");
    dialog("quant-label-annotation", () -> new QuantLabelAnnotationDialog(null, plex, labelName, null));
    state("stubs-loaded", () -> {
      // what "Load into table" fills in for the label
      final QuantLabel label = QuantLabel.LABELS.stream().filter(l -> l.getName().equalsIgnoreCase(labelName))
          .findFirst().orElseThrow(() -> new IllegalStateException("No label " + labelName));
      final List<QuantLabelAnnotation> stubs = label.getReagentNames().stream()
          .map(r -> new QuantLabelAnnotation(r, plex.expName + "_" + r)).collect(Collectors.toList());
      return new QuantLabelAnnotationDialog(null, plex, labelName, stubs);
    });

    // Validation, Quant and Library Builder: the "Choose mods..." button beside a mod tag
    dialog("mod-tag-editor", () -> EditorDialogShots.modTagEditor(sampleModTagModel(), "STY:79.9663,K:114.0429"));

    // Validation and Library Builder: the "Edit mods..." button beside the custom modifications
    dialog("custom-mods-editor", () -> EditorDialogShots.customModsEditor(CustomModsModel.Field.LIBRARY_BUILDER,
        "Man5@N,C(46)H(76)N(2)O(35),,1216.42286;D_to_pyrogluE@n,C(1)O(-1),,-3.9949;SEE-CITE@STY,"
            + "C(20)H(32)N(6)O(3)S(1),,436.2", List.of(
            new CustomModsModel.Suggestion("436.22565", 436.22565, "STY", null),
            new CustomModsModel.Suggestion("79.96633", 79.96633, "STY", "Phospho"))));
    // its Add chemoproteomics mod menu's Choose several... (none ticked) and its Load... (all ticked): the checklist of
    // a file's mods, here an editor holding one of the probes and a mod of another's mass
    dialog("custom-mods-pick", () -> EditorDialogShots.customModsPick(CustomModsModel.Field.LIBRARY_BUILDER,
        "SEE-CITE-C3-L@*,C(20)H(32)N(6)O(3)S(1),,436.22565;Mod_618.36@C,,,618.36018", false));
    state("load", () -> EditorDialogShots.customModsPick(CustomModsModel.Field.LIBRARY_BUILDER,
        "SEE-CITE-C3-L@*,C(20)H(32)N(6)O(3)S(1),,436.22565;Mod_618.36@C,,,618.36018", true));

    // Run
    dialog("fragviz-annotation-settings", () -> new FragVizAnnotateDialog(null, new FragVizAnnotateParams()));
    state("override", () -> new FragVizAnnotateDialog(null, overrideParams()));
    dialog("mgf-warning", () -> optionPane(FragpipeRun.createMgfWarning(new JCheckBox(FragpipeRun.MGF_WARNING_CHECK)),
        JOptionPane.WARNING_MESSAGE, JOptionPane.DEFAULT_OPTION, null, "Warning"));
    dialog("delete-old-files", () -> {
      final JPanel panel = CmdDialogShots.deleteFiles(List.of(
          sample("results", "LFQ", "exp1", "interact-HeLa_01.pep.xml"),
          sample("results", "LFQ", "exp1", "interact-HeLa_02.pep.xml"),
          sample("results", "LFQ", "exp2", "interact-HeLa_03.pep.xml"),
          sample("results", "LFQ", "exp2", "interact-HeLa_04.pep.xml")), "pep.xml");
      Dialogs.resizable(panel); // as CmdPeptideProphet.deleteFiles
      return optionPane(panel, JOptionPane.WARNING_MESSAGE, JOptionPane.DEFAULT_OPTION,
          CmdDialogShots.deleteFilesOptions(), "Delete the files?");
    });

    // anywhere
    final Throwable error = sampleError();
    dialog("error-with-stacktrace", () -> errorDialog(UtilsDialogShots.errorPanel(error, null, true)));
    state("notification", () -> errorDialog(UtilsDialogShots.errorPanel(error, ApiDialogShots.exceptionMessage(error),
        true)));
    state("message-only", () -> errorDialog(UtilsDialogShots.errorPanel(error, null, false)));
    dialog("uncaught-exception", () -> {
      final JPanel panel = UtilsDialogShots.userErrorPanel(ExceptionUtils.getStackTrace(sampleNullPointer()));
      Dialogs.resizable(panel); // as userShowError, which shows it with the option pane's defaults
      return optionPane(panel, JOptionPane.INFORMATION_MESSAGE, JOptionPane.DEFAULT_OPTION, null,
          UtilsDialogShots.ERROR_TITLE);
    });

    // FragPipe's startup
    dialog("unsupported-os", () -> optionPane(Dialogs.asMessage(Fragpipe.createUnsupportedOsMessage(), false),
        JOptionPane.INFORMATION_MESSAGE, JOptionPane.DEFAULT_OPTION, null, Fragpipe.UNSUPPORTED_OS_TITLE));
    final String updateUrl = "https://fragpipe.info/updates/tmt-integrator-update-2023-12-20.zip";
    dialog("updates-available", () -> optionPane(Dialogs.asMessage(FragpipeUpdater.createUpdatesForm(List.of(
            new UpdatePackage(updateUrl, "update-package.tmt-integrator-update-2023-12-20.ver[21.0,21.0]",
                "Fix a bug in TMT-Integrator that in the single/multi-site reports, the site, protein start, and "
                    + "protein end are off by one.", "21.0", "21.0"))).panel(), true),
        JOptionPane.QUESTION_MESSAGE, JOptionPane.OK_CANCEL_OPTION, null, "Updates available"));
    dialog("download-progress", () -> {
      final JProgressBar bar = new JProgressBar();
      final JFrame frame = ApiDialogShots.downloadProgress(updateUrl, bar);
      // a progress message, as the window's sampling of them sets it
      final long total = 25_000_000;
      final long downloaded = 9_400_000;
      bar.setString(String.format("%s / %s", FileUtils.fileSize(downloaded), FileUtils.fileSize(total)));
      bar.setIndeterminate(false);
      bar.setMinimum(0);
      bar.setMaximum((int) total);
      bar.setValue((int) downloaded);
      return frame;
    });
  }

  private void dialog(String id, Builder builder) {
    final int number = entries.isEmpty() ? 1 : entries.get(entries.size() - 1).number() + 1;
    entries.add(new Entry(number, id, "", builder));
  }

  /** Another state of the dialog added last. */
  private void state(String state, Builder builder) {
    final Entry last = entries.get(entries.size() - 1);
    entries.add(new Entry(last.number(), last.id(), state, builder));
  }

  /**
   * The confirm box of {@code JOptionPane.showConfirmDialog} with OK and Cancel, as FragPipe shows one: {@code c} as
   * its message ({@link Dialogs#asMessage}), the dialog resizable, its long content taking the room the window gains.
   */
  private static JDialog okCancel(Component c, String title) {
    return optionPane(Dialogs.asMessage(c, true), JOptionPane.QUESTION_MESSAGE, JOptionPane.OK_CANCEL_OPTION, null,
        title);
  }

  /** The error dialog of {@code SwingUtils.showErrorDialogWithStacktrace}: its panel, resizable, as the message. */
  private static JDialog errorDialog(JPanel panel) {
    return optionPane(Dialogs.asMessage(panel, true), JOptionPane.INFORMATION_MESSAGE, JOptionPane.DEFAULT_OPTION,
        null, UtilsDialogShots.ERROR_TITLE);
  }

  /** What {@code JOptionPane.show...Dialog} shows, packed and not shown. */
  private static JDialog optionPane(Object message, int messageType, int optionType, Object[] options, String title) {
    final JOptionPane pane = new JOptionPane(message, messageType, optionType, null, options,
        options == null ? null : options[0]);
    return pane.createDialog(null, title);
  }

  // ------------------------------------------------------------------------------------------------------------
  // sample data

  /** A path under a drive's root (the file system's root off Windows), as a user's data or results might be. */
  private static Path sample(String first, String... more) {
    return Paths.get(OsUtils.isWindows() ? "C:\\" : "/").resolve(Paths.get(first, more));
  }

  /** Twelve files added at once, three of them with a folder or a file name the tools may not read. */
  private static List<Path> sampleAddedFiles() {
    final List<Path> files = new ArrayList<>();
    files.add(sample("Data", "HeLa run", "HeLa_01.raw")); // a space in the folder
    files.add(sample("Data", "HeLa", "HeLa.01.rep1.raw")); // dots in the file name
    files.add(sample("Data", "HeLa", "HeLa_02 copy.mzML")); // a space in the file name
    for (int i = 3; i <= 11; i++) {
      files.add(sample("Data", "HeLa", String.format(Locale.ROOT, "HeLa_%02d.raw", i)));
    }
    return files;
  }

  /**
   * FragPipe's cache files as a user's FragPipe lists them, in the system's temporary folder: this run keeps them in
   * its own, whose long path would widen the dialog.
   */
  private static List<Path> sampleCachePaths() {
    final Path temp = Paths.get(System.getProperty("java.io.tmpdir")).toAbsolutePath().normalize();
    final Path userTemp = OsUtils.isWindows() ? sample("Users", "me", "AppData", "Local", "Temp") : Paths.get("/tmp");
    final List<Path> paths = new ArrayList<>();
    for (Path p : FragpipeLocations.get().getCachePaths()) {
      final Path abs = p.toAbsolutePath().normalize();
      paths.add(abs.startsWith(temp) ? userTemp.resolve(temp.relativize(abs)) : abs);
    }
    return paths;
  }

  /** The first offsets of FragPipe's sample of common modifications, with their sites, ions and remainders. */
  private List<MassOffset> sampleOffsets() throws IOException {
    final String offsets = workflowProperties(OFFSETS_WORKFLOW).getProperty("msfragger.mass_offsets_detailed", "");
    final List<MassOffset> all = MassOffsetUtils.parseList(offsets);
    if (all.size() < 6) {
      throw new IllegalStateException(OFFSETS_WORKFLOW + " has " + all.size() + " mass offsets, not 6 or more");
    }
    return new ArrayList<>(all.subList(0, 6));
  }

  /**
   * FragDIA's mod tag rows for a phospho search with GG and a glycan offset: the MSFragger tab's variable mods and mass
   * offsets, with names as Unimod gives them.
   */
  private static ModTagModel sampleModTagModel() {
    final List<Mod> varMods = List.of(new Mod(15.9949f, "M", true, 3), new Mod(42.0106f, "[^", true, 1),
        new Mod(79.96633f, "ST", true, 3), new Mod(114.04293f, "K", true, 2), new Mod(0.98402f, "NQ", true, 1));
    final List<Mod> offsets = List.of(new Mod(79.96633f, "Y", true, 1), new Mod(203.07937f, "N", true, 1));
    final Map<Float, String> names = Map.of(15.9949f, "Oxidation", 42.0106f, "Acetyl", 79.96633f, "Phospho",
        114.04293f, "GG", 0.98402f, "Deamidated", 203.07937f, "HexNAc");
    return ModTagModel.of(ModTagTool.FRAGDIA, PtmModsUtils.entries(varMods, offsets), Map.of('C', 57.02146),
        List.of(), e -> names.get(e.mass()));
  }

  /** The search those offsets are checked against: carbamidomethyl C fixed, mass shifts localized. */
  private static Context sampleContext() {
    final Context c = new Context();
    c.fixedMods = Map.of('C', 57.02146);
    c.localizeDeltaMass = true;
    c.openSearch = false;
    c.extendedAas = Set.of();
    return c;
  }

  /** The glycan definitions FragPipe reads at startup (not the Glyco tab's, which these dialogs leave alone). */
  private GlycoMassLoader loader() {
    if (loader == null) {
      loader = new GlycoMassLoader(false);
    }
    return loader;
  }

  private static Path glycanDir() {
    return FragpipeLocations.get().getDirGlycanDatabases();
  }

  /**
   * A small glycan database, in this run's temporary folder, that uses residue names FragPipe does not define: an
   * alternate name (Man), one FragPipe suggests a formula for (Kdo), and an unknown one (Foo).
   */
  private static Path sampleGlycanFile() throws IOException {
    final Path dir = Files.createTempDirectory("dialog-shots");
    final Path file = dir.resolve(SAMPLE_GLYCAN_FILE);
    Files.write(file, List.of("HexNAc(2)Hex(5)", "HexNAc(2)Man(5)", "HexNAc(4)Hex(5)Fuc(1)", "HexNAc(2)Hex(3)Kdo(1)",
        "HexNAc(1)Foo(1)"), StandardCharsets.UTF_8);
    return file;
  }

  /** FragViz settings that override its defaults, without matching MSFragger: every section enabled. */
  private static FragVizAnnotateParams overrideParams() {
    final FragVizAnnotateParams p = new FragVizAnnotateParams();
    p.setOverride(true);
    p.setIonsFromSearch(false);
    p.setIons(List.of("b", "y", "c", "z"));
    p.setToleranceFromSearch(false);
    p.setTolerance(20);
    p.setToleranceUnit("ppm");
    p.setMaxCharge("2");
    p.setLosses(List.of("H2O", "NH3"));
    p.setGlycoBackbone(List.of("bare", "hexnac"));
    p.setPairedIons(List.of("c", "z"));
    return p;
  }

  /** A real exception, thrown and caught, so that its stack trace has frames. */
  private static Throwable sampleError() {
    try {
      writeWorkflow(sample("results", "fragpipe.workflow"));
      throw new IllegalStateException("not thrown");
    } catch (IOException e) {
      return e;
    }
  }

  private static void writeWorkflow(Path path) throws IOException {
    throw new IOException("Could not write " + path + ": Access is denied");
  }

  @SuppressWarnings({"ConstantConditions", "DataFlowIssue"})
  private static Throwable sampleNullPointer() {
    try {
      final String name = Map.<String, String>of().get("workflow");
      return new IllegalStateException("not thrown: " + name.length());
    } catch (NullPointerException e) {
      return e;
    }
  }

  private static Properties workflowProperties(String name) throws IOException {
    final Properties p = new Properties();
    try (Reader r = Files.newBufferedReader(FragpipeLocations.get().getDirWorkflows().resolve(name + ".workflow"),
        StandardCharsets.UTF_8)) {
      p.load(r);
    }
    return p;
  }

  /** A private static String of {@code type}, such as a help text that only its button shows. */
  private static String privateString(Class<?> type, String name) throws ReflectiveOperationException {
    final Field f = type.getDeclaredField(name);
    f.setAccessible(true);
    return (String) f.get(null);
  }

  // ------------------------------------------------------------------------------------------------------------
  // rendering

  /**
   * Renders {@code entry} on each screen. The dialog is built for each screen with that screen's work area
   * ({@link WorkArea#simulate}), as a dialog that caps its long content to the work area of its screen
   * ({@link WorkArea#capScroll}) is packed for the screen it opens on.
   */
  private void render(Entry entry) throws Exception {
    final String file = entry.file();
    final List<Shot> shots = new ArrayList<>();
    try {
      for (Screen screen : screens) {
        WorkArea.simulate(new Rectangle(0, 0, screen.width(), screen.height() - screen.taskbar()));
        final Window window;
        try {
          window = Screenshots.edt(entry.builder()::build);
        } catch (Skip e) {
          skipped++;
          event.accept("dialog " + file + ": skipped, " + e.getMessage());
          return;
        } catch (Exception e) {
          problem.accept("dialog " + file + " could not be built: " + e);
          event.accept("dialog " + file + " could not be built: " + ExceptionUtils.getStackTrace(e));
          return;
        }
        try {
          for (int i = 0; i < 4; i++) {
            Screenshots.edt(() -> null); // what the dialog queued as it was built, such as a column's width
          }
          shots.add(Screenshots.edt(() -> capture(window, file, screen)));
        } finally {
          Screenshots.edt(() -> {
            window.dispose();
            return null;
          });
        }
      }
    } finally {
      WorkArea.simulate(null);
    }
    final List<String> sizes = new ArrayList<>();
    for (Shot shot : shots) {
      final Path folder = out.resolve(shot.screen().folder()).resolve(FOLDER);
      final String where = shot.screen().folder() + "/" + FOLDER + "/" + file;
      pictures.write(shot.image(), folder.resolve(file + ".png"),
          new Dimension(shot.image().getWidth(), shot.image().getHeight()), where);
      rows.get(shot.screen()).add(String.join("\t", shot.metrics()));
      for (String p : shot.problems()) {
        problem.accept(where + ": " + p);
      }
      final String hidden = shot.metrics().get(6);
      sizes.add(shot.screen().folder() + " " + shot.metrics().get(3) + " (packed " + shot.metrics().get(2)
          + ", fits: " + shot.metrics().get(5) + (hidden.equals("0") ? "" : ", " + hidden + " px under the taskbar")
          + ")");
    }
    rendered++;
    event.accept("dialog " + file + " '" + shots.get(0).metrics().get(1) + "': " + String.join(", ", sizes));
  }

  /** The picture of {@code window} on {@code screen}. Call on the EDT. */
  private Shot capture(Window window, String file, Screen screen) {
    if (!window.isDisplayable()) {
      window.addNotify(); // a window its code sizes instead of packing: displayable, its insets are known
    }
    window.validate();
    final JRootPane root = ((RootPaneContainer) window).getRootPane();
    final Insets insets = window.getInsets();
    final int edgesW = insets.left + insets.right;
    final int edgesH = insets.top + insets.bottom;
    final Dimension packed = window.getSize();
    final int minWidth = root.getMinimumSize().width + edgesW;
    final String title = window instanceof Dialog ? ((Dialog) window).getTitle()
        : window instanceof Frame ? ((Frame) window).getTitle() : "";
    final RepaintManager repaintManager = RepaintManager.currentManager(root);
    final boolean doubleBuffered = repaintManager.isDoubleBufferingEnabled();
    repaintManager.setDoubleBufferingEnabled(false); // paint straight into the image
    try {
      final int workHeight = screen.height() - screen.taskbar();
      // the window as it opens: packed, no larger than the screen (see the class's Javadoc)
      final int width = Math.min(packed.width, screen.width()) - edgesW;
      final int height = Math.min(packed.height, screen.height()) - edgesH;
      ScreenshotWindow.layOut(root, width, height);
      // a window taller than the work area opens at the top of the screen: the root pane's rows above the taskbar
      final int shown = packed.height > workHeight ? Math.min(height, workHeight - insets.top) : height;
      final BufferedImage image = ScreenshotWindow.paint(root, width, shown);
      final List<String> problems = new ArrayList<>();
      if (ScreenshotWindow.fewColors(image, new Rectangle(image.getWidth(), image.getHeight()))) {
        problems.add("the picture is blank");
      }
      final Dimension over = overflow(root, width, height);
      final Counts counts = new Counts();
      ScreenshotWindow.count(root.getContentPane(), counts);
      final LabelCounts labels = new LabelCounts();
      countLabels(root.getContentPane(), labels);
      final boolean fits = packed.width <= screen.width() - FIT_MARGIN && packed.height <= workHeight - FIT_MARGIN;
      return new Shot(screen, image, List.of(file, title, wxh(packed), width + "x" + shown,
          String.valueOf(minWidth), fits ? "yes" : "no", String.valueOf(height - shown),
          String.valueOf(over.height), String.valueOf(over.width),
          String.valueOf(counts.cards + counts.innerBoxes), String.valueOf(labels.labels),
          String.valueOf(counts.checkboxes + counts.radios + counts.textFields + counts.spinners + counts.combos
              + counts.buttons + counts.tables),
          String.valueOf(counts.disabled), String.valueOf(labels.colons), String.valueOf(labels.rightAligned)),
          problems);
    } finally {
      repaintManager.setDoubleBufferingEnabled(doubleBuffered);
    }
  }

  /** How much of the content does not show with the root pane at {@code width} by {@code height}: {@link #COLUMNS}. */
  private static Dimension overflow(JRootPane root, int width, int height) {
    final Dimension min = root.getMinimumSize();
    int over = Math.max(0, min.height - height);
    int overW = Math.max(0, min.width - width);
    for (JScrollPane scroll : outerScrolls(root.getContentPane(), new ArrayList<>())) {
      final Component view = scroll.getViewport().getView();
      if (view == null) {
        continue;
      }
      over = Math.max(over, view.getHeight() - scroll.getViewport().getHeight());
      overW = Math.max(overW, view.getWidth() - scroll.getViewport().getWidth());
    }
    return new Dimension(overW, over);
  }

  private static List<JScrollPane> outerScrolls(Component c, List<JScrollPane> found) {
    if (!c.isVisible()) {
      return found;
    }
    if (c instanceof JScrollPane) {
      found.add((JScrollPane) c);
    } else if (c instanceof Container) {
      for (Component child : ((Container) c).getComponents()) {
        outerScrolls(child, found);
      }
    }
    return found;
  }

  /** The visible labels of a dialog: those with text, those ending in a colon, those aligned right. */
  private static final class LabelCounts {

    int labels;
    int colons;
    int rightAligned;
  }

  /**
   * Counts the labels under {@code c} as {@link ScreenshotWindow#count} walks it: visible components, the selected
   * page of a tabbed pane, not the cells of a table or list.
   */
  private static void countLabels(Component c, LabelCounts n) {
    if (!c.isVisible() || c instanceof CellRendererPane || c instanceof JScrollBar) {
      return;
    }
    if (c instanceof JComponent) {
      countColonTitles(((JComponent) c).getBorder(), n);
    }
    if (c instanceof JLabel) {
      final String text = Screenshots.plain(((JLabel) c).getText());
      if (!text.isEmpty()) {
        n.labels++;
        if (text.endsWith(":")) {
          n.colons++;
        }
        if (rightAligned((JLabel) c)) {
          n.rightAligned++;
        }
      }
    } else if (c instanceof JCheckBox || c instanceof JRadioButton) {
      if (Screenshots.plain(((AbstractButton) c).getText()).endsWith(":")) {
        n.colons++;
      }
    } else if (c instanceof JTabbedPane) {
      final Component page = ((JTabbedPane) c).getSelectedComponent();
      if (page != null) {
        countLabels(page, n);
      }
    } else if (c instanceof Container && !(c instanceof AbstractButton || c instanceof JComboBox
        || c instanceof JSpinner || c instanceof JTable || c instanceof JList || c instanceof JTree)) {
      for (Component child : ((Container) c).getComponents()) {
        countLabels(child, n);
      }
    }
  }

  private static void countColonTitles(Border b, LabelCounts n) {
    if (b instanceof CompoundBorder) {
      countColonTitles(((CompoundBorder) b).getOutsideBorder(), n);
      countColonTitles(((CompoundBorder) b).getInsideBorder(), n);
    } else if (b instanceof TitledBorder && !(b instanceof UIResource)
        && Screenshots.plain(((TitledBorder) b).getTitle()).endsWith(":")) {
      n.colons++;
    }
  }

  /** Whether {@code label} sits at the right of its cell: see {@link #COLUMNS}. */
  private static boolean rightAligned(JLabel label) {
    final Container parent = label.getParent();
    if (parent != null && parent.getLayout() instanceof MigLayout) {
      final Object constraints = ((MigLayout) parent.getLayout()).getComponentConstraints(label);
      final CC cc = constraints instanceof CC ? (CC) constraints : constraints instanceof String
          ? ConstraintParser.parseComponentConstraint(ConstraintParser.prepare((String) constraints)) : null;
      final UnitValue align = cc == null ? null : cc.getHorizontal().getAlign();
      if (align != null && (align == RIGHT || align == TRAILING)) {
        return true;
      }
    }
    if (parent != null && parent.getLayout() instanceof GridBagLayout) {
      final GridBagConstraints g = ((GridBagLayout) parent.getLayout()).getConstraints(label);
      final boolean filled = g.fill == GridBagConstraints.HORIZONTAL || g.fill == GridBagConstraints.BOTH;
      if (!filled && (g.anchor == GridBagConstraints.EAST || g.anchor == GridBagConstraints.NORTHEAST
          || g.anchor == GridBagConstraints.SOUTHEAST || g.anchor == GridBagConstraints.LINE_END
          || g.anchor == GridBagConstraints.FIRST_LINE_END || g.anchor == GridBagConstraints.LAST_LINE_END
          || g.anchor == GridBagConstraints.BASELINE_TRAILING
          || g.anchor == GridBagConstraints.ABOVE_BASELINE_TRAILING
          || g.anchor == GridBagConstraints.BELOW_BASELINE_TRAILING)) {
        return true;
      }
    }
    final int h = label.getHorizontalAlignment();
    return (h == SwingConstants.RIGHT || h == SwingConstants.TRAILING)
        && label.getWidth() > label.getPreferredSize().width;
  }

  private static String wxh(Dimension d) {
    return d.width + "x" + d.height;
  }
}
