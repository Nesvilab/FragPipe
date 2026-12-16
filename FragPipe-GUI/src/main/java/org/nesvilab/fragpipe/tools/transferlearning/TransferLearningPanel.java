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

package org.nesvilab.fragpipe.tools.transferlearning;

import java.awt.Component;
import java.awt.ItemSelectable;
import java.math.BigDecimal;
import java.math.RoundingMode;
import java.nio.file.Files;
import java.nio.file.InvalidPathException;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.stream.Stream;
import javax.swing.JButton;
import javax.swing.JFileChooser;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.filechooser.FileNameExtensionFilter;
import javax.swing.text.Document;
import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.ThreadMode;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.cmd.CmdTransferLearning;
import org.nesvilab.fragpipe.messages.NoteConfigFragCast;
import org.nesvilab.fragpipe.messages.NoteConfigPredictionBackend;
import org.nesvilab.fragpipe.tools.EngineGate;
import org.nesvilab.fragpipe.tools.fragspeclib.TrainingFilter;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Card;
import org.nesvilab.utils.swing.FieldWidth;
import org.nesvilab.utils.swing.FileChooserUtils;
import org.nesvilab.utils.swing.FileChooserUtils.FcMode;
import org.nesvilab.utils.swing.FormEntry;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.JPanelBase;
import org.nesvilab.utils.swing.Note;
import org.nesvilab.utils.swing.UiCheck;
import org.nesvilab.utils.swing.UiSpinnerDouble;
import org.nesvilab.utils.swing.UiText;
import org.nesvilab.utils.swing.UiUtils;

/**
 * The <b>Transfer Learning</b> panel of the <b>Library Builder</b> tab: fine-tunes a spectral
 * prediction model on a spectral library with MSBooster. Predicting a library with the model is the
 * <b>Predicted Library</b> panel's job ({@link PredSpecLibPanel}, {@code pred-spec-lib.}
 * keys), and the optional prediction server is configured on the <b>Config</b> tab
 * ({@link PredictionServerPanel}, {@code fragpipe-config.} keys). This panel's keys carry the
 * {@code transfer-learning.} prefix.
 *
 * <p>Custom modifications are taken by the trainer, on this computer and on a prediction server, and
 * by the predictor on a prediction server, so the Predicted Library panel has the same field, backed
 * by the same {@link Document}, which it shows while a prediction server is selected. FragCast
 * predicting on this computer is not handed them: a model it fine-tuned stores the modifications it
 * was trained with, and FragCast reads them from the model. Both panels sit in the Library Builder
 * tab; while this one is shown, the Predicted Library panel's copy is hidden, so the field appears
 * once. Each copy greys out with its own panel's run checkbox.
 *
 * <p>"Save model as (optional)" names where a copy of the fine-tuned model is saved, blank for none: the
 * trainer writes the model into the output directory whatever it names, and prediction reads it there
 * ({@link CmdTransferLearning#savedModel}). The run is refused when it starts if the model cannot be
 * copied there ({@link CmdTransferLearning#modelOutputPathRefusal}). With the box blank, its Browse starts in
 * the user's home folder ({@link #outputPathChooser}).
 *
 * <p>The panel is one card, titled "Transfer learning", with one left-aligned label column: the
 * training library and its note, where to save the model, the custom modifications and their note,
 * the site localization probability training takes ({@link #getTrainingFilter}), and the command line
 * options.
 */
public class TransferLearningPanel extends JPanelBase {

  public static final String PREFIX = "transfer-learning.";
  /** The workflow key of "Min site localization probability". */
  public static final String KEY_MIN_SITE_PROB = PREFIX + "min-site-prob";
  /** The label of the model's path, which the run's refusals of that path quote. */
  public static final String NAME_OUTPUT_PATH = "Save model as (optional)";

  private UiCheck checkRun;
  private JPanel pContent;
  // No initializers: JPanelBase's constructor builds the panel and registers it on the bus, which
  // delivers the sticky notes, before field initializers would run and reset these.
  private JPanel pBody;
  private EngineGate fragCastGate;
  private String fragCastProblem;
  private boolean usesServer;
  private FormGroup pCustomMods;
  private UiText uiTextLibrary;
  private UiText uiTextOutputPath;
  private JLabel labelCmdOpts;
  private UiText uiTextCmdOpts;
  private UiText uiTextCustomMods;
  private UiSpinnerDouble uiSpinnerMinSiteProb;

  @Override
  protected ItemSelectable getRunCheckbox() {
    return checkRun;
  }

  /**
   * The run checkbox, which the Library Builder tab moves into its row of step checkboxes. It
   * keeps its name, {@code transfer-learning.run-transfer-learning}, wherever it sits.
   */
  public UiCheck getCheckRun() {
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
   * The run checkbox at the top, until the Library Builder tab moves it into its bar, which leaves the
   * card alone in the panel. The card sits inside {@link #pContent}, which the run checkbox enables, so
   * its title greys out with the settings.
   */
  @Override
  protected void init() {
    checkRun = new UiCheck("Transfer Learning", null, false);
    checkRun.setName("run-transfer-learning");
    // Set before the EngineGate is built: the gate keeps this as the tooltip to restore.
    checkRun.setToolTipText("Train prediction models using the empirical library.");

    final Card card = new Card("Transfer learning");
    card.add(createGroupTraining());
    pContent = new JPanel();
    pContent.setOpaque(false);
    FormLayouts.fill(pContent, card);
    // The settings, in a panel of their own that greys out when FragCast would run them and cannot.
    pBody = new JPanel();
    pBody.setOpaque(false);
    FormLayouts.fill(pBody, pContent);

    FormLayouts.fill(this, checkRun, pBody);
    fragCastGate = new EngineGate(this, checkRun, pBody);
  }

  /**
   * Greys the panel out, but for its checkbox while it is checked, when FragCast would run it, which it
   * does unless the Config tab's checkbox selects a prediction server, and FragCast cannot be used here
   * ({@link EngineGate}). A run with the box checked is then refused when it starts.
   */
  @Subscribe(sticky = true, threadMode = ThreadMode.POSTING)
  public void on(NoteConfigFragCast m) {
    fragCastProblem = m.problem();
    updateFragCastGate();
  }

  @Subscribe(sticky = true, threadMode = ThreadMode.POSTING)
  public void on(NoteConfigPredictionBackend m) {
    usesServer = !m.isLocal;
    updateFragCastGate();
    updateCmdOptsEnablement();
  }

  private void updateFragCastGate() {
    // Null-guarded: a sticky note is delivered the moment JPanelBase registers on the bus.
    if (fragCastGate != null) {
      fragCastGate.setProblem(usesServer ? null : fragCastProblem);
    }
  }

  /**
   * The command line options go to the FragCast that fine-tunes on this computer, so they grey out
   * while the Config tab's checkbox selects a prediction server, which is never handed them. The
   * condition is recorded with {@code updateEnabledStatus}, so the run checkbox's sweep and the
   * {@link EngineGate}'s keep it.
   */
  private void updateCmdOptsEnablement() {
    updateEnabledStatus(labelCmdOpts, !usesServer);
    updateEnabledStatus(uiTextCmdOpts, !usesServer);
  }

  /** Whether the run checkbox is checked, whether or not the panel is greyed out. */
  public boolean isRunSelected() {
    return checkRun.isSelected();
  }

  /**
   * The card's rows, in one label column: the training library, with Browse, and its note; where to
   * save the model, with Browse, which opens a Save dialog ({@link #outputPathChooser}); the custom
   * modifications ({@link #pCustomMods}) and their note; the site localization probability; the
   * command line options.
   */
  private FormGroup createGroupTraining() {
    uiTextLibrary = FieldWidth.set(new UiText("", ""), FieldWidth.FILL);
    uiTextLibrary.setColumns(20);
    FormEntry feLibrary = mu.feb("spectral-library-path", uiTextLibrary)
        .label("Load custom spectral library for training (library.tsv or library.parquet, optional)")
        .tooltip(libraryTooltip(Edition.CURRENT))
        .create();

    // The placeholder, shortened to fit the field at 1280 px wide; the field's tooltip (libraryTooltip) says it all.
    // Not a plain file name: UiText.getNonGhostText removes the placeholder from anywhere in the value.
    JButton jButtonLibrary = feLibrary.browseButton("Browse", LIBRARY_PLACEHOLDER, () -> {
      final FileNameExtensionFilter fileNameExtensionFilter = new FileNameExtensionFilter("Library files", "tsv", "parquet");
      JFileChooser fc = FileChooserUtils.create("Library file", "Select", false, FcMode.FILES_ONLY, true, fileNameExtensionFilter);
      fc.setFileFilter(fileNameExtensionFilter);
      FileChooserUtils.setPath(fc, Stream.of(uiTextLibrary.getNonGhostText()));
      return fc;
    }, paths -> {
      Path path = paths.get(0);
      uiTextLibrary.setText(path.toString());
    });

    // Nothing validates this before the run starts: with the field left blank the training step is
    // simply pointed at the run's own EmpLib (CmdTransferLearning.empLibForTraining), and a run with
    // no Empirical Library step fails once the trainer opens a file that was never written.
    final Note libraryNote = new Note(LIBRARY_NOTE, LIBRARY_NOTE_FULL);

    // Saved and cached like the training library; refused when the run starts if the model cannot be copied there.
    uiTextOutputPath = FieldWidth.set(new UiText("", ""), FieldWidth.FILL);
    uiTextOutputPath.setColumns(20);
    FormEntry feOutputPath = mu.feb("output-path", uiTextOutputPath)
        .label(NAME_OUTPUT_PATH)
        .tooltip(OUTPUT_PATH_TOOLTIP)
        .create();
    // Not browseButton, which opens an Open dialog: the chooser is a Save dialog, which showDialog keeps.
    final JButton jButtonOutputPath = feOutputPath.button("Browse", null, e -> {
      final JFileChooser fc = outputPathChooser(uiTextOutputPath.getNonGhostText(), FileChooserUtils.userHome());
      if (fc.showDialog(uiTextOutputPath, null) == JFileChooser.APPROVE_OPTION && fc.getSelectedFile() != null) {
        uiTextOutputPath.setText(fc.getSelectedFile().getAbsolutePath());
      }
    });

    // Handed to MSBooster in its parameter file (CmdTransferLearning); MSBooster splits the text and
    // appends it to every fine-tune command it starts.
    uiTextCmdOpts = FieldWidth.set(UiUtils.uiTextBuilder().cols(20).text("").create(), FieldWidth.FILL);
    FormEntry feCmdOpts = new FormEntry("cmd-opts", "Cmd line opts", uiTextCmdOpts,
        "These options will be passed on to FragCast when it fine-tunes on this computer,\n"
            + "after the flags MSBooster sets: --task, --train, --onnx, --save-onnx, --threads and --license.\n"
            + "A flag given here overrides MSBooster's value.\n"
            + "The same options go to each of the RT, IM and MS2 fine-tunes, so give only flags all three\n"
            + "accept: --fast, for example, is refused by the RT and IM tasks.\n"
            + "If a fine-tune fails while options are given here, the step stops.\n"
            + "Common ones: --epochs [30], --patience [RT/IM: 0, MS2: 3], --lr [3e-4], --batch [256], --topk [50000].\n"
            + "To set --threads, please adjust the Parallelism setting in the Workflow tab.\n"
            + "Not used with a prediction server. See the output log for FragCast's commands.");
    labelCmdOpts = feCmdOpts.label();

    pCustomMods = createPanelCustomMods();

    // Taken by FragCast on this computer and a prediction server alike, so never greyed out for either.
    uiSpinnerMinSiteProb = UiUtils.spinnerDouble(TrainingFilter.DEFAULT_MIN_SITE_PROB, 0, 1, 0.01)
        .setCols(5).setFormat("#.##").create();
    FormEntry feMinSiteProb = mu.feb(KEY_MIN_SITE_PROB, uiSpinnerMinSiteProb)
        .label("Min site localization probability")
        .tooltip(SwingUtils.makeHtml(minSiteProbTooltip(Edition.CURRENT))).create();

    final FormGroup g = new FormGroup(1);
    g.row(FormGroup.label(feLibrary, "Training library"), uiTextLibrary, jButtonLibrary);
    g.span(libraryNote);
    g.row(feOutputPath, jButtonOutputPath);
    g.unrel().span(pCustomMods);
    g.unrel().row(feMinSiteProb);
    g.row(FormGroup.label(labelCmdOpts), uiTextCmdOpts);
    FormGroup.alignLabels(g, pCustomMods);
    return g;
  }

  /** The tooltip of "Save model as (optional)". */
  static final String OUTPUT_PATH_TOOLTIP = "<html>Where to save a copy of the fine-tuned model, a zip of the RT, IM "
      + "and MS2 models.<br>"
      + "Blank: the model is kept only as " + CmdTransferLearning.MODEL_BASENAME + ".zip in the output directory, "
      + "which is written whatever is given here.<br>"
      + "The extension is always .zip, and a file of that name there is replaced: it is deleted before training, so a "
      + "run that produces no model leaves none.<br>"
      + "Load the model as the custom model of <b>Predicted Library</b>, or in the <b>Validation</b> tab for "
      + "rescoring, in a later run.<br>"
      + "With the box blank, Browse starts in your home folder.</html>";

  /**
   * The Save dialog of "Save model as (optional)": model zips, opened at the path in the box, its file name filled
   * in, or at the nearest folder above it that exists. With the box blank, or text that is no full path here, it
   * opens in {@code defaultDir} with no file name; where Java opens it when that is null or no folder. Nothing is
   * made. It is a Save dialog by its type, which {@link JFileChooser#showDialog} with no button text keeps.
   *
   * @param defaultDir the user's home folder ({@link FileChooserUtils#userHome()}), or null
   */
  static JFileChooser outputPathChooser(String current, Path defaultDir) {
    final FileNameExtensionFilter models = new FileNameExtensionFilter("Model files (.zip)", "zip");
    final JFileChooser save = new JFileChooser();
    save.setDialogType(JFileChooser.SAVE_DIALOG);
    final JFileChooser fc = FileChooserUtils.create(save, "Save the fine-tuned model as", "Save",
        false, FcMode.FILES_ONLY, true, models);
    fc.setFileFilter(models);
    final String text = current == null ? "" : current.trim();
    if (!text.isEmpty()) {
      try {
        final Path path = Paths.get(text);
        if (path.isAbsolute()) {
          FileChooserUtils.setPath(fc, path);
          if (path.getFileName() != null && !Files.isDirectory(path)) {
            fc.setSelectedFile(path.toFile());
          }
          return fc;
        }
      } catch (InvalidPathException ignored) {
        // opened as with the box blank
      }
    }
    if (defaultDir != null && Files.isDirectory(defaultDir)) {
      fc.setCurrentDirectory(defaultDir.toFile());
    }
    return fc;
  }

  /** The training library's placeholder: see {@link #createGroupTraining()}. */
  static final String LIBRARY_PLACEHOLDER = "library.tsv or library.parquet; if blank, this run's empirical library";
  /** The note under the training library, shortened; its icon's tooltip holds {@link #LIBRARY_NOTE_FULL}. */
  static final String LIBRARY_NOTE = "Unless a file is given, training uses this run's empirical library, so check "
      + "<b>Empirical Library</b> to build it. The fine-tuned model is used by <b>Predicted Library</b> and can be "
      + "loaded in the <b>Validation</b> tab for rescoring.";
  /** The note's wording before it was shortened. */
  static final String LIBRARY_NOTE_FULL = "Transfer learning trains on a spectral library. Unless a file is given "
      + "above, it uses the empirical spectral library from this run's output directory, so Empirical Library has "
      + "to be checked in the Library Builder tab to build it. The fine-tuned model is used by Predicted Library "
      + "when it predicts a library, and can be loaded in the Validation tab for rescoring.";

  /**
   * Says what a prediction server trains on, and that a Parquet library needs the local backend, only
   * in an edition that can use a prediction server; without remote services every run is local, and
   * every format the field takes works.
   */
  static String libraryTooltip(Edition edition) {
    return "<html>Load a custom spectral library for training, e.g. library.tsv or library.parquet.<br>"
        + "If not provided, the empirical spectral library is used, which this run builds "
        + "when <b>Empirical Library</b> is checked in the <b>Library Builder</b> tab, less its decoys, "
        + "its in-source fragments, and the precursors <b>Min site localization probability</b> leaves "
        + "out. The run stops before training when fewer than 2 precursors are left. FragCast leaves "
        + "the same precursors out of a library given here, but those a library.tsv cannot tell, as it "
        + "has no in-source fragment flag and no localization."
        + edition.onlyWithRemoteServices(
            "<br>A prediction server trains on a library given here as it is."
                + "<br>A Parquet library needs the local FragCast backend - the run stops if <b>"
                + PredictionServerPanel.NAME_USE_SERVER + "</b> is checked in the <b>Config</b> tab.")
        + "</html>";
  }

  /**
   * "Min site localization probability": which sites it tests, and which libraries. The library a
   * prediction server trains on is mentioned only in an edition that can use one.
   */
  static String minSiteProbTooltip(Edition edition) {
    return "Leave out of training the precursors with a site localized below this probability "
        + "(<code>--min-site-prob</code>).\n"
        + "Only the sites PTMProphet-rs localized are tested: for each modification \"PTM site "
        + "localization\" in the Validation tab localizes, library.parquet holds the best "
        + "localization of a precursor's PSMs (Localization), and a precursor that carries the "
        + "modification but has none fails any threshold above 0. Without PTMProphet-rs, every "
        + "precursor passes.\n"
        + "FragCast tests the precursors of any library.parquet it trains on"
        + edition.onlyWithRemoteServices(", and FragPipe those of this run's empirical spectral "
        + "library before a prediction server is given it")
        + ". 0 leaves none out. The decoys and the in-source fragments are left out whatever it is.";
  }

  /**
   * The message refusing a run whose "Min site localization probability" is not from 0 to 1, or null
   * when it is: a workflow edited by hand can set any number, which the spinner keeps as it is
   * loaded, but FragCast and the training filter ({@link TrainingFilter}) take a probability. A
   * headless run, which shows no panel, is told the workflow key.
   */
  public static String minSiteProbRefusal(double minSiteProb, boolean headless) {
    if (minSiteProb >= 0 && minSiteProb <= 1) {
      return null;
    }
    final String value = Double.isFinite(minSiteProb)
        ? BigDecimal.valueOf(minSiteProb).stripTrailingZeros().toPlainString() : String.valueOf(minSiteProb);
    return "\"Min site localization probability\" in the Transfer Learning panel of the Library Builder tab is "
        + value + ", but it has to be from 0 to 1.\nSet it to a probability from 0 to 1 there."
        + (headless ? "\nIn a headless run, set it in the workflow file instead: " + KEY_MIN_SITE_PROB
        + ", from 0 to 1" : "");
  }

  /**
   * Inside {@link #pContent}, so it greys out with this panel's run checkbox. The value reaches the
   * predictor on a prediction server as well as the trainer, which is why the Predicted Library panel
   * has the same field, shown only with a prediction server, greyed out by its own checkbox and hidden
   * while this panel is shown; being one {@link Document}, the two never disagree, and the text is
   * read regardless of which panel's copy is live. This is the field that is saved and loaded, shown
   * on either backend; the Predicted Library panel's mirror is bound through
   * {@link #getCustomModsDocument()}.
   */
  private FormGroup createPanelCustomMods() {
    uiTextCustomMods = new UiText("", "");
    return CustomModsBox.build(mu, "custom-mods", uiTextCustomMods);
  }

  /** The text model behind the custom modifications field, for a mirror field in another panel. */
  public Document getCustomModsDocument() {
    return uiTextCustomMods.getDocument();
  }

  @Override
  public boolean isRun() {
    return SwingUtils.isEnabledAndChecked(checkRun);
  }

  public String getLibraryPath() {
    return uiTextLibrary.getNonGhostText();
  }

  /**
   * The path in "Save model as (optional)", as typed: blank to keep the model in the output directory alone, as
   * before ({@link CmdTransferLearning#savedModel}).
   */
  public String getOutputPath() {
    return uiTextOutputPath.getNonGhostText();
  }

  /** The user's own FragCast options for the fine-tunes, trimmed; empty for none. */
  public String getCmdOpts() {
    return uiTextCmdOpts.getNonGhostText().trim();
  }

  public String getCustomMods() {
    return uiTextCustomMods.getNonGhostText();
  }

  /**
   * "Min site localization probability" as the workflow saves it: rounded to the spinner's two
   * decimals as its {@code #.##} format rounds, half-even on the exact binary value, so that the run
   * uses the number its saved workflow records. The model itself can hold more, as the
   * 0.09999999999999999 that stepping up from 0.09 leaves (0.1), or a typed 0.165 (0.17, which is
   * 0.16500000000000000777 in binary). A workflow edited by hand can load a number outside 0 to 1,
   * which the spinner keeps and this returns, NaN and infinities as they are, for
   * {@link #minSiteProbRefusal} to refuse.
   */
  public double getMinSiteProb() {
    final double value = uiSpinnerMinSiteProb.getActualValue();
    if (!Double.isFinite(value)) {
      return value;
    }
    return new BigDecimal(value).setScale(2, RoundingMode.HALF_EVEN).doubleValue();
  }

  /**
   * What transfer learning leaves out of a library it fine-tunes on: the in-source fragments, and the
   * precursors with a site localized below the panel's probability, besides the decoys
   * ({@link TrainingFilter#isDecoy}). It throws with a site probability that is not from 0 to 1,
   * which a run refuses before it starts ({@link #minSiteProbRefusal}).
   */
  public TrainingFilter getTrainingFilter() {
    return new TrainingFilter(getMinSiteProb());
  }
}
