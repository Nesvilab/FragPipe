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

package org.nesvilab.fragpipe.tools.diann;

import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.ThreadMode;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.Notifications;
import org.nesvilab.fragpipe.messages.MessageBalloon;
import org.nesvilab.fragpipe.messages.MessageDiannNewBin;
import org.nesvilab.fragpipe.messages.MessageUiRevalidate;
import org.nesvilab.fragpipe.messages.NoteConfigDiaQuant;
import org.nesvilab.fragpipe.messages.NoteConfigDiann;
import org.nesvilab.fragpipe.params.ThisAppProps;
import org.nesvilab.fragpipe.tools.DiaQuantification;
import org.nesvilab.fragpipe.messages.NoteConfigTransferLearning;
import org.nesvilab.utils.JarUtils;
import org.nesvilab.utils.OsUtils;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.*;
import org.nesvilab.utils.swing.FileChooserUtils.FcMode;

import javax.imageio.ImageIO;
import javax.swing.*;
import javax.swing.filechooser.FileNameExtensionFilter;
import java.awt.*;
import java.awt.image.BufferedImage;
import java.nio.file.Path;
import java.util.*;
import java.util.List;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import static org.nesvilab.fragpipe.Version.PROGRAM_TITLE;
import static org.nesvilab.utils.SwingUtils.isEnabledAndChecked;


/**
 * The DIA-NN engine of the DIA panel of the Quant tab. FragPipe does not include DIA-NN: the user
 * downloads it and sets its executable in the row under the engine radio ({@link #KEY_EXECUTABLE_PATH}).
 */
public class DiannPanel extends JPanelBase {

  private static final String PREFIX = "diann.";
  /** The engine radio's label, the title of the DIA-NN card. */
  static final String RUN_LABEL = "DIA-NN";
  /** The engine radio's label before it titled the card, the first line of its tooltip. */
  static final String RUN_LABEL_BEFORE = "Quantify with DIA-NN";
  /**
   * The engine radio's tooltip, its label before it titled the card ({@link #RUN_LABEL_BEFORE}) on the first line, which
   * carries the note the hidden panel shows while DIA-NN is selected.
   */
  static final String RUN_TOOLTIP = SwingUtils.makeHtml(RUN_LABEL_BEFORE + "\n"
      + "Quantify with DIA-NN instead of FragDIA.\n"
      + "DIA-NN is not included in " + PROGRAM_TITLE + ". External download is required. A separate license applies.\n"
      + "Select its executable (DiaNN.exe on Windows, the diann-linux binary on Linux; not the installer).");
  /**
   * The DIA-NN executable's field. It names a file on this computer, so it is saved in the UI cache like the other
   * fields but left out of saved workflows ({@code TabWorkflow.filterPropsForWorkflow}), and a workflow loaded in the
   * GUI does not set it ({@code TabWorkflow.removeDiannExecutable}). A headless run's workflow file can set it.
   */
  public static final String KEY_EXECUTABLE_PATH = PREFIX + "executable-path";
  /** The balloon on the DIA-NN executable's field that says why the executable cannot be used. */
  public static final String TIP_DIANN_BIN = "tip.diann.bin";

  /**
   * @param radioGroup the engine group owned by {@link DiaQuantification}; joining it is what
   *     makes this panel and the FragDIA panel mutually exclusive.
   */
  public DiannPanel(ButtonGroup radioGroup) {
    radioGroup.add(checkRun);
  }

  private UiRadio checkRun;
  private UiText uiTextExecutable;
  private HtmlStyledJEditorPane epVersion;
  private JCheckBox checkRunPlex;
  private JPanel pContent;
  private JPanel pTop;
  /**
   * The note that DIA-NN is not included, the executable's row, the options and the Reports group: shown only while
   * DIA-NN is selected ({@link #updateShownWithRadio()}).
   */
  private Note messagePane;
  private FormGroup panelExecutable;
  private JPanel pReports;
  private UiCombo uiComboQuantificationStrategy;
  private UiCombo uiComboQuantificationStrategy2;
  private JLabel labelQuantificationStrategy;
  private JLabel labelQuantificationStrategy2;
  private UiCombo uiComboChannelNormalizationStrategy;
  private JLabel labelChannelNormalizationStrategy;
  private UiText uiTextCmdOpts;
  private UiText uiTextLibrary;
  private FormGroup panelBasic;
  private FormGroup panelBasic2;
  private FormGroup panelPlex;
  private UiCheck uiCheckUnrelatedRuns;
  private UiCheck uiCheckDiannNormalizeIntensity;
  private UiCheck uiCheckGenerateMsstats;
  private UiCheck uiCheckMbr;
  private UiCheck uiCheckRedoProteinInference;
  private UiText uiTextLight;
  private UiText uiTextMedium;
  private UiText uiTextHeavy;
  /**
   * FragReporter's report generation, the Reports and Q-value filters groups at the bottom of this
   * panel's card. It sits outside {@link #pContent}, so that its "Skip quantification" box greys
   * out the DIA-NN options above it and not itself. Whether it runs at all also takes "Run DIA
   * Analysis", which this panel does not hold, so {@link DiaQuantification} drives its
   * enablement.
   */
  private FragReporterPanel panelFragReporter;

  /**
   * Adds rules on top of what {@link JPanelBase} already does ({@link #pContent} follows the
   * engine radio).
   * <p>
   * The three option groups inside {@link #pContent} follow the Reports group's "Skip
   * quantification, run FragReporter only" the other way round: with quantification skipped
   * there is nothing for them to configure. The rule sits on those groups rather than on
   * {@code pContent}, which the radio's updater writes, so that the two compose in
   * {@code JPanelWithEnablement}'s per-component map: re-selecting the DIA-NN radio does not
   * bring the options back while the skip box is checked. The updaters apply their rule once at
   * construction, and loading a workflow reaches the check boxes through {@code setSelected}, which
   * fires the item event the rules listen to.
   * <p>
   * The Reports group's normalized-intensity option follows DIA-NN's own normalization box; see
   * {@link FragReporterPanel#setDiannNormalizes(boolean)}. Settings are loaded after
   * construction, so it takes its initial state from the event queue.
   */
  @Override
  protected void initMore() {
    super.initMore();
    final JCheckBox skip = panelFragReporter.getCheckSkipQuant();
    for (JPanel options : List.of(panelBasic, panelPlex, panelBasic2)) {
      SwingUtils.setDisablementUpdater(this, options, skip);
    }

    final Runnable syncNormalize = () -> panelFragReporter.setDiannNormalizes(
        uiCheckDiannNormalizeIntensity.isSelected());
    uiCheckDiannNormalizeIntensity.addItemListener(e -> syncNormalize.run());
    SwingUtilities.invokeLater(syncNormalize);
  }

  /**
   * The MSstats box is offered for DIA-NN before 2.0 without a predicted library, and is live only
   * without plexDIA. Both conditions are applied here together because they write the same box:
   * applied apart, whichever ran last would win, and turning plexDIA off would bring back the box
   * that is hidden for DIA-NN 2.x, and with it {@code --export-quant}.
   */
  private void updateMsstats() {
    if (uiCheckGenerateMsstats == null || checkRunPlex == null) {
      return;
    }
    NoteConfigDiann diannConfig = Bus.getStickyEvent(NoteConfigDiann.class);
    boolean isOldVersion = diannConfig != null && diannConfig.isValid() && diannConfig.compareVersion("2.0") < 0;
    NoteConfigTransferLearning transferConfig = Bus.getStickyEvent(NoteConfigTransferLearning.class);
    boolean isRunPrediction = transferConfig != null && transferConfig.isRunPrediction();
    final boolean offered = isOldVersion && !isRunPrediction;
    updateEnabledStatus(uiCheckGenerateMsstats, offered && !checkRunPlex.isSelected());
    FormLayouts.setShown(uiCheckGenerateMsstats, offered);
  }

  /**
   * The settings that follow plexDIA: the library field, the channel fields, the channel
   * normalization strategy and the MSstats box. They follow the plex box's selection, not
   * {@link #isRunPlex()}, which also takes its enablement: a workflow loaded while the DIA
   * page of the Quant tab is greyed out, with no DIA or DIA-Quant input, would otherwise lay
   * them out as if plexDIA were off, and nothing would correct them once the panel came back.
   */
  private void updatePlexDependents() {
    final boolean plex = checkRunPlex.isSelected();
    updateEnabledStatus(uiTextLibrary, !plex);
    updateEnabledStatus(uiTextLight, plex);
    updateEnabledStatus(uiTextMedium, plex);
    updateEnabledStatus(uiTextHeavy, plex);
    updateEnabledStatus(uiComboChannelNormalizationStrategy, plex);
    updateEnabledStatus(labelChannelNormalizationStrategy, plex);
    updateMsstats();
  }

  /**
   * Shows what {@link Diann#configNote} found for the DIA-NN executable: the version it printed,
   * or a balloon on the field saying why it cannot be used ({@link #showExecutableBalloon}).
   * DIA-NN not set shows no balloon. The panel stays editable either way, so that DIA-NN can be
   * selected and set up before its executable is: a run that would start DIA-NN without a usable
   * one is refused when it starts ({@code FragpipeRun.diannNotSetRefusal}). Whether any input file
   * can reach DIA-NN is a different rule, on the panel holding both engines: see
   * {@link DiaQuantification#on(NoteConfigDiaQuant)}.
   * <p>
   * The balloon is posted from the event queue. When the GUI starts, the cached executable is
   * checked while the UI cache loads, before {@link Notifications}, which draws the balloons, is
   * subscribed, and a balloon posted then would be lost. Each note's balloon, or close, is queued
   * in the order the notes came, so the balloon follows the latest note: a usable or unset
   * executable checked after an unusable one closes its balloon.
   */
  @Subscribe(sticky = true, threadMode = ThreadMode.MAIN_ORDERED)
  public void on(NoteConfigDiann m) {
    epVersion.setText("DIA-NN version: " + (m.isValid() ? m.version : "N/A"));
    SwingUtilities.invokeLater(() -> showExecutableBalloon(m));
    layoutForVersion(m);
  }

  /**
   * Posts the balloon on the DIA-NN executable's field with the reason {@code m} gives that the
   * executable cannot be used, or closes it when {@code m} gives none: DIA-NN usable or not set.
   * The reason is shown as text: a path or a message holding {@code <...>}, such as a placeholder
   * left in a workflow, would otherwise be read as HTML and not shown.
   */
  private void showExecutableBalloon(NoteConfigDiann m) {
    if (m.ex != null) {
      final String reason = m.ex.getMessage() == null ? m.ex.toString() : m.ex.getMessage();
      Bus.post(new MessageBalloon(TIP_DIANN_BIN, uiTextExecutable, escapeHtml(reason), false));
    } else {
      Notifications.tryClose(TIP_DIANN_BIN);
    }
  }

  /** {@code s} as HTML text: its {@code &}, {@code <} and {@code >} written as entities. */
  static String escapeHtml(String s) {
    return s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;");
  }

  /**
   * Checks the DIA-NN executable {@code m} names ({@link Diann#configNote}) and posts the result
   * as the sticky {@link NoteConfigDiann} the run reads.
   */
  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageDiannNewBin m) {
    Bus.postSticky(Diann.configNote(m.path));
  }

  /**
   * Checks the DIA-NN executable that was loaded into the field when the load asks for the tools
   * to be checked: the UI cache when the GUI starts, and a headless run's workflow, whose non-blank
   * {@link #KEY_EXECUTABLE_PATH} replaces the cached path, or else leaves it in place. Loading the
   * UI cache in a headless run asks for no check, so the cached path is checked only once the
   * workflow has had its say. A workflow loaded in the GUI does not set the field and asks for no
   * check.
   */
  @Subscribe
  public void on(MessageUiRevalidate m) {
    if (m.updateBins) {
      Bus.post(new MessageDiannNewBin(uiTextExecutable.getNonGhostText()));
    }
  }

  /**
   * Lays out the settings that differ by DIA-NN version: the quantification strategies of DIA-NN
   * before 1.9, or those of 1.9 and later with the channel normalization strategy, and the
   * MSstats box ({@link #updateMsstats}). Without a usable DIA-NN, whose version is then not
   * known, they are laid out as for DIA-NN 2.x.
   */
  private void layoutForVersion(NoteConfigDiann note) {
    final boolean isNewVersion = note == null || !note.isValid() || note.compareVersion("1.9") >= 0;
    FormLayouts.setShown(uiComboQuantificationStrategy, !isNewVersion);
    FormLayouts.setShown(uiComboQuantificationStrategy2, isNewVersion);
    FormLayouts.setShown(labelQuantificationStrategy, !isNewVersion);
    FormLayouts.setShown(labelQuantificationStrategy2, isNewVersion);
    FormLayouts.setShown(uiComboChannelNormalizationStrategy, isNewVersion);
    FormLayouts.setShown(labelChannelNormalizationStrategy, isNewVersion);
    updateMsstats();
  }

  @Subscribe(sticky = true, threadMode = ThreadMode.POSTING)
  public void on(NoteConfigTransferLearning m) {
    boolean isRunPrediction = m.isRunPrediction();
    if (uiCheckMbr != null && uiCheckRedoProteinInference != null) {
      uiCheckMbr.setSelected(isRunPrediction && (m.peptidesToPredict == 1));
      uiCheckRedoProteinInference.setSelected(isRunPrediction);
    }
    updateMsstats();
  }

  @Override
  protected ItemSelectable getRunCheckbox() {
    return checkRun;
  }

  @Override
  protected Component getEnablementToggleComponent() {
    return pContent;
  }

  @Override
  protected String getComponentNamePrefix() {
    return PREFIX;
  }

  /**
   * The engine radio, the card's title, and under it the note that DIA-NN is not included and the
   * executable's row, 6 px apart; while DIA-NN is not selected, the hidden note and row take no
   * room.
   */
  private JPanel createPanelTop() {
    // `dia.run-dia-quant` names DiaQuantification's run checkbox, "Run DIA Analysis", so the
    // engine radio takes its own key. It starts cleared: FragDIA is the default engine. A workflow
    // that names neither radio loads both at these values (WorkflowDefaults.fillMissing), so FragDIA
    // is selected. A workflow saved before FragDIA existed carries diann.run-dia-nn, which nothing
    // reads, and lacks dia.run-dia-quant, so it loads with "Run DIA Analysis" unchecked.
    checkRun = new UiRadio(RUN_LABEL, null, false);
    checkRun.setName("run-diann");
    checkRun.setToolTipText(RUN_TOOLTIP);

    // The icon's tooltip gives its address.
    messagePane = new Note("DIA-NN is not included in " + PROGRAM_TITLE + ". External download is required. "
        + "A separate license applies. Select its executable below (<b>DiaNN.exe</b> on Windows, the "
        + "<b>diann-linux</b> binary on Linux; not the installer).",
        "DIA-NN is not included in " + PROGRAM_TITLE + ". External download is required. A separate license "
            + "applies. Select its executable below (DiaNN.exe on Windows, the diann-linux binary on Linux; not "
            + "the installer).")
        .followLinks();
    panelExecutable = createPanelExecutable();

    final FormGroup p = new FormGroup(1);
    p.span(messagePane);
    p.span(panelExecutable);
    return p;
  }

  /**
   * Shows the whole panel while DIA-NN is selected, and only its radio otherwise: FragDIA is the
   * engine users are pointed to. The hidden settings keep their values, which are saved as before.
   */
  private void updateShownWithRadio() {
    final boolean shown = checkRun.isSelected();
    FormLayouts.setShown(messagePane, shown);
    FormLayouts.setShown(panelExecutable, shown);
    FormLayouts.setShown(pContent, shown);
    FormLayouts.setShown(pReports, shown);
    revalidate();
    repaint();
  }

  /**
   * The DIA-NN executable's row under the engine radio, with the version the executable printed
   * under the field. The field is checked when it loses focus after an edit, when Browse picks a
   * file, and when a load asks for it ({@link #on(MessageUiRevalidate)}). It sits outside
   * {@link #pContent}, so the engine radio does not grey it out; it is shown only while DIA-NN is
   * selected ({@link #updateShownWithRadio()}), and keeps its value while hidden.
   */
  private FormGroup createPanelExecutable() {
    final String tip = "DIA-NN's command-line program: DiaNN.exe on Windows, the diann-linux binary on Linux.";
    uiTextExecutable = FieldWidth.set(UiUtils.uiTextBuilder().create(), FieldWidth.FILL);
    uiTextExecutable.addFocusListener(new ContentChangedFocusAdapter(uiTextExecutable,
        (before, after) -> Bus.post(new MessageDiannNewBin(after))));
    FormEntry feExecutable = new FormEntry(KEY_EXECUTABLE_PATH, "DIA-NN executable", uiTextExecutable, tip);
    JButton btnBrowse = feExecutable.browseButton("Browse", "Select the DIA-NN executable",
        this::createExecutableChooser, paths -> paths.stream().findFirst().ifPresent(this::useExecutable));
    JButton btnDownload = UiUtils.createButton("Download", "Open DIA-NN's GitHub releases page in the browser.",
        e -> Diann.downloadDiannManually());
    epVersion = new HtmlStyledJEditorPane("DIA-NN version: N/A");

    final FormGroup p = new FormGroup(1);
    p.row(feExecutable, btnBrowse, btnDownload);
    // under the field: an empty label keeps the label column
    p.row(FormGroup.label(new JLabel()), epVersion);
    return p;
  }

  private JFileChooser createExecutableChooser() {
    JFileChooser fc = FileChooserUtils.create("Select the DIA-NN executable", "Select", false, FcMode.FILES_ONLY, true);
    if (OsUtils.isWindows()) {
      fc.addChoosableFileFilter(new FileNameExtensionFilter("Executables", "exe"));
    }
    FileChooserUtils.setPath(fc, Stream.of(Diann.unquote(uiTextExecutable.getNonGhostText()),
        Fragpipe.propsVarGet(ThisAppProps.PROP_BINARIES_IN), JarUtils.getCurrentJarPath()));
    return fc;
  }

  /** Puts the file Browse picked in the field and checks it. */
  private void useExecutable(Path picked) {
    final String bin = picked.toAbsolutePath().normalize().toString();
    uiTextExecutable.setText(bin);
    Fragpipe.propsVarSet(ThisAppProps.PROP_BINARIES_IN, bin);
    Bus.post(new MessageDiannNewBin(bin));
  }

  /**
   * DIA-NN's options: the Quantification group beside the plexDIA group, and under them, across
   * the card, the library and command-line options.
   */
  private JPanel createPanelContent() {
    panelBasic = createPanelBasic();
    panelBasic2 = createPanelBasic2();
    panelPlex = createPanelPlex();
    return FormLayouts.stack(FormLayouts.columns(panelBasic, panelPlex), panelBasic2);
  }

  /**
   * The quantification strategy, of DIA-NN before 1.9 or of 1.9 and later, one of the two shown
   * ({@link #layoutForVersion}), and DIA-NN's check boxes in two columns.
   */
  private FormGroup createPanelBasic() {
    uiComboQuantificationStrategy = UiUtils.createUiCombo(Arrays.asList("Any LC (high accuracy)", "Any LC (high precision)", "Robust LC (high accuracy)", "Robust LC (high precision)"));
    FormEntry feQuantificationStrategy = new FormEntry("quantification-strategy", "Quantification strategy", uiComboQuantificationStrategy);
    uiComboQuantificationStrategy.setSelectedIndex(3);
    labelQuantificationStrategy = feQuantificationStrategy.label();

    uiComboQuantificationStrategy2 = UiUtils.createUiCombo(Arrays.asList("Legacy (direct)", "QuantUMS (high accuracy)", "QuantUMS (high precision)"));
    FormEntry feQuantificationStrategy2 = new FormEntry("quantification-strategy-2", "Quantification strategy", uiComboQuantificationStrategy2);
    uiComboQuantificationStrategy2.setSelectedIndex(2);
    labelQuantificationStrategy2 = feQuantificationStrategy2.label();

    uiCheckGenerateMsstats = UiUtils.createUiCheck("Generate MSstats input", false);
    FormEntry feGenerateMsstats = new FormEntry("generate-msstats", "Generate MSstats input", uiCheckGenerateMsstats, "Convert the DIA-NN output to MSstats format.");

    uiCheckUnrelatedRuns = UiUtils.createUiCheck("Unrelated runs", false);
    FormEntry feUnrelatedRuns = new FormEntry("unrelated-runs", "Unrelated runs", uiCheckUnrelatedRuns, "Different runs will be treated as unrelated, i.e. mass accuracy (when automatic) will be determined separately, as well as the retention time scan window.");

    uiCheckDiannNormalizeIntensity = UiUtils.createUiCheck("DIA-NN normalize intensity across runs", true);
    FormEntry feDiannNormalizeIntensity = new FormEntry("diann-normalize-intensity", "Normalize intensity across runs performed by DIA-NN", uiCheckDiannNormalizeIntensity, "");

    uiCheckMbr = UiUtils.createUiCheck("MBR", false);
    FormEntry feMbr = new FormEntry("mbr", "MBR", uiCheckMbr, "Enable DIA-NN's MBR functionality. Only used when the input spectral library is the full FASTA-based predicted library.");

    uiCheckRedoProteinInference = UiUtils.createUiCheck("Redo protein inference", false);
    FormEntry feRedoProteinInference = new FormEntry("redo-protein-inference", "Redo protein inference", uiCheckRedoProteinInference, "Let DIA-NN redo the protein inference.");

    final FormGroup p = new FormGroup("Quantification", 1);
    // one of the two rows is shown, by DIA-NN version; a row whose components are all hidden takes no room
    p.row(FormGroup.label(labelQuantificationStrategy), feQuantificationStrategy.comp);
    p.row(FormGroup.label(labelQuantificationStrategy2), feQuantificationStrategy2.comp);
    p.span(FormLayouts.grid(2, feUnrelatedRuns.comp, feDiannNormalizeIntensity.comp, feMbr.comp,
        feRedoProteinInference.comp, feGenerateMsstats.comp), false);

    updateEnabledStatus(p, true);
    return p;
  }

  /** The spectral library, the command-line options and the note on {@code --mod}. */
  private FormGroup createPanelBasic2() {
    uiTextLibrary = FieldWidth.set(UiUtils.uiTextBuilder().create(), FieldWidth.FILL);
    FormEntry feLibrary = new FormEntry("library", "Spectral library (optional)", uiTextLibrary,
        "Alternative spectral library file.\n"
        + "If blank, " + PROGRAM_TITLE + " uses the predicted spectral library when Predicted Library "
        + "is checked in the Library Builder tab, and otherwise the empirical spectral library "
        + "built by the Empirical Library step (library.tsv).");
    JButton jButtonLibrary = feLibrary.browseButton("Browse", "Select library file", () -> {
      final FileNameExtensionFilter fileNameExtensionFilter = new FileNameExtensionFilter("Library files", "csv", "tsv", "xls", "txt", "sptxt", "msp");
      JFileChooser fc = FileChooserUtils.create("Library file", "Select", false, FcMode.FILES_ONLY, true, fileNameExtensionFilter);
      fc.setFileFilter(fileNameExtensionFilter);
      // The home folder for a blank box or a library no longer there.
      FileChooserUtils.setPath(fc, uiTextLibrary.getNonGhostText(), FileChooserUtils.userHome());
      return fc;
      }, paths -> {
      Path path = paths.get(0); // we only allowed selection of a single file in the file chooser
      uiTextLibrary.setText(path.toString());
    });

    uiTextCmdOpts = FieldWidth.set(UiUtils.uiTextBuilder().cols(20).text("").create(), FieldWidth.FILL);
    FormEntry feCmdOpts = new FormEntry("cmd-opts", "Cmd line opts", uiTextCmdOpts, "These options will be passed on to DIA-NN.\n"
        + "This set will be merged with other options in this panel.\n"
        + "To set --threads, please adjust the Parallelism setting in the Workflow tab.\n"
        + "See output log (e.g. dry-run results) for the complete command.");

    final FormGroup p = new FormGroup("Library and options", 1);
    p.row(feLibrary, jButtonLibrary);
    p.row(feCmdOpts);
    p.span(new Note(
        "Add --mod UniMod:&lt;id&gt;,&lt;mass&gt; for uncommon UniMod modifications, or --mod &lt;name&gt;,&lt;mass&gt; for "
            + "others, named as the library writes the mass, sign included: --mod +42.0106,42.0106.",
        "Note: Add --mod UniMod:&lt;id&gt;,&lt;mass&gt; for uncommon UniMod modifications, or --mod "
            + "&lt;name&gt;,&lt;mass&gt; for non-UniMod modifications. DIA-NN takes the exact text of a mass token in "
            + "the spectral library as the modification's name, so the name is that text, sign included: FragPipe's "
            + "libraries write [+42.0106], so it is --mod +42.0106,42.0106."));

    updateEnabledStatus(p, true);
    return p;
  }

  /**
   * plexDIA, its check box the group's title: the three channels' mass deltas and the channel
   * normalization strategy, which follow the check box ({@link #updatePlexDependents}).
   */
  private FormGroup createPanelPlex() {
    // "plexDIA", as FragDIA's group beside it; its text until then is its tooltip
    checkRunPlex = new UiCheck("plexDIA", null, false);
    checkRunPlex.setToolTipText("plex DIA");
    checkRunPlex.setName("run-dia-plex");

    // mass deltas of any length, such as K8.014199;R10.008269: as wide as the group
    uiTextLight = FieldWidth.set(UiUtils.uiTextBuilder().cols(40).create(), FieldWidth.FILL);
    uiTextMedium = FieldWidth.set(UiUtils.uiTextBuilder().cols(40).create(), FieldWidth.FILL);
    uiTextHeavy = FieldWidth.set(UiUtils.uiTextBuilder().cols(40).create(), FieldWidth.FILL);

    uiComboChannelNormalizationStrategy = UiUtils.createUiCombo(new String[]{"Run specific", "Channel specific"});
    uiComboChannelNormalizationStrategy.setSelectedIndex(0);

    FormEntry feLight = new FormEntry("light", "Light", uiTextLight,
        "String description of mass deltas. <b>A-Z</b> for amino acids and <b>n</b> for N-terminus.<br>"
            + "E.g. (1) for SILAC: <b>K0;R0</b> (2) for dimethyl labeling: <b>Kn28.0313</b><br>"
            + "If the amino acid has both fixed and variable modifications, should sum up the <b>both</b> masses.");
    FormEntry feMedium = new FormEntry("medium", "Medium", uiTextMedium,
        "String description of mass deltas. <b>A-Z</b> for amino acids and <b>n</b> for N-terminus.<br>"
            + "E.g. for SILAC: <b>K4.025107;R6.020129</b><br>"
            + "If the amino acid has both fixed and variable modifications, should sum up the <b>both</b> masses.");
    FormEntry feHeavy = new FormEntry("heavy", "Heavy", uiTextHeavy,
        "String description of mass deltas. <b>A-Z</b> for amino acids and <b>n</b> for N-terminus.<br>"
            + "E.g. (1) for SILAC: <b>K8.014199;R10.008269</b> (2) for dimethyl labeling: <b>Kn36.075670</b><br>"
            + "If the amino acid has both fixed and variable modifications, should sum up the <b>both</b> masses.");

    FormEntry feChannelNormalizationStrategy = new FormEntry("channel-normalization-strategy", "Channel normalization strategy", uiComboChannelNormalizationStrategy,
        "Run specific: Normalization of multiplexed samples will be performed in run-specific manner.<br>"
            + "To perform normalization, for each precursor ion DIA-NN will sum the respective channels within each run and normalize these sums across runs.<br>"
            + "Used, for example, for protein turnover SILAC experiments.<br>"
            + "Channel specific: Normalization of multiplexed samples will be performed in channel-specific manner.<br>"
            + "Each channel in each run is treated as a separate sample to be normalised.<br>"
            + "Used, for example, to analyse experiments wherein multiplexing of independent samples is used to boost throughput.");
    labelChannelNormalizationStrategy = feChannelNormalizationStrategy.label();

    updatePlexDependents();
    checkRunPlex.addItemListener(e -> updatePlexDependents());

    final FormGroup p = new FormGroup(checkRunPlex, 1);
    p.row(feLight);
    p.row(feMedium);
    p.row(feHeavy);
    p.row(FormGroup.label(labelChannelNormalizationStrategy), feChannelNormalizationStrategy.comp);

    updateEnabledStatus(p, true);
    return p;
  }

  /**
   * One card, titled by the engine radio: the note and the executable's row, DIA-NN's options
   * ({@link #pContent}), and FragReporter's groups ({@link #pReports}), 16 px apart.
   */
  @Override
  protected void init() {
    pTop = createPanelTop();
    pContent = createPanelContent();
    panelFragReporter = new FragReporterPanel();
    pReports = FormLayouts.stack(panelFragReporter);
    // one field edge down each side of the card: at the left the executable's row, Quantification,
    // Library and options, and FragReporter's Reports group; at the right plexDIA and the Q-value
    // filters
    FormGroup.alignLabels(panelExecutable, panelBasic, panelBasic2, panelFragReporter.form());
    FormGroup.alignLabels(panelPlex, panelFragReporter.qValueForm());

    final Card card = new Card(checkRun);
    card.add(pTop);
    card.add(pContent);
    card.add(pReports);
    FormLayouts.fill(this, card);

    // Laid out before a note arrives too: until the DIA-NN executable is checked, none is known.
    layoutForVersion(Bus.getStickyEvent(NoteConfigDiann.class));

    updateShownWithRadio();
    checkRun.addItemListener(e -> {
      if (SwingUtilities.isEventDispatchThread()) {
        updateShownWithRadio();
      } else {
        SwingUtilities.invokeLater(this::updateShownWithRadio); // a workflow load can set it off the EDT
      }
    });
  }

  @Override
  public boolean isRun() {
    DiaQuantification parent = Fragpipe.getStickyStrict(DiaQuantification.class);
    return parent.isRun() && SwingUtils.isEnabledAndChecked(checkRun);
  }

  /** The engine radio, exposed so {@link DiaQuantification} can react to the choice changing. */
  public UiRadio getCheckRun() {
    return checkRun;
  }

  /** FragReporter's groups, exposed so {@link DiaQuantification} can tie its enablement to its run checkbox. */
  public FragReporterPanel getPanelFragReporter() {
    return panelFragReporter;
  }

  public boolean isRunPlex() {
    return SwingUtils.isEnabledAndChecked(checkRunPlex);
  }

  public String getLight() {
    return uiTextLight.getNonGhostText().trim();
  }

  public String getMedium() {
    return uiTextMedium.getNonGhostText().trim();
  }

  public String getHeavy() {
    return uiTextHeavy.getNonGhostText().trim();
  }

  public boolean generateMsstats() {
    return SwingUtils.isEnabledAndChecked(uiCheckGenerateMsstats);
  }

  public String getLibraryPath() {
    return uiTextLibrary.getNonGhostText().trim();
  }

  public String getCmdOpts() {
    return uiTextCmdOpts.getNonGhostText().trim();
  }

  public Set<String> getDiannQuantificationStrategy(NoteConfigDiann noteConfigDiann) {
    if (noteConfigDiann.compareVersion("1.9") >= 0) {
      switch (uiComboQuantificationStrategy2.getSelectedIndex()) {
        case 0:
          return Stream.of("--direct-quant").collect(Collectors.toSet());
        case 1:
          return Stream.of("--high-acc").collect(Collectors.toSet());
        default:
          return new HashSet<>();
      }
    } else {
      switch (uiComboQuantificationStrategy.getSelectedIndex()) {
        case 1:
          return Stream.of("--no-ifs-removal").collect(Collectors.toSet());
        case 2:
          return Stream.of("--peak-center").collect(Collectors.toSet());
        case 3:
          return Stream.of("--peak-center", "--no-ifs-removal").collect(Collectors.toSet());
        default:
          return new HashSet<>();
      }
    }
  }

  public String getDiannChannelNormalizationStrategy() {
    switch (uiComboChannelNormalizationStrategy.getSelectedIndex()) {
      case 0:
        return "--channel-run-norm";
      case 1:
        return "--channel-spec-norm";
      default:
        return "";
    }
  }

  public boolean unrelatedRuns() {
    return isEnabledAndChecked(uiCheckUnrelatedRuns);
  }

  public boolean isDiannNormalizeIntensity() {
    return isEnabledAndChecked(uiCheckDiannNormalizeIntensity);
  }

  public boolean useMbr() {
    return isEnabledAndChecked(uiCheckMbr);
  }

  public boolean redoProteinInference() {
    return isEnabledAndChecked(uiCheckRedoProteinInference);
  }
}
