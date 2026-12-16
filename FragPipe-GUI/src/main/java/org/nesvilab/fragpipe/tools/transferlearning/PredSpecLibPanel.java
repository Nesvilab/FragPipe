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
import java.awt.event.ItemEvent;
import java.awt.event.ItemListener;
import java.nio.file.Files;
import java.nio.file.InvalidPathException;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.text.DecimalFormat;
import javax.swing.ButtonGroup;
import javax.swing.JButton;
import javax.swing.JFileChooser;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.SwingUtilities;
import javax.swing.filechooser.FileNameExtensionFilter;
import javax.swing.text.Document;
import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.ThreadMode;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.cmd.CmdTransferLearning;
import org.nesvilab.fragpipe.cmd.PredictedLibrary;
import org.nesvilab.fragpipe.messages.NoteConfigFragCast;
import org.nesvilab.fragpipe.messages.NoteConfigPredictedLibraryDecoys;
import org.nesvilab.fragpipe.messages.NoteConfigPredictionBackend;
import org.nesvilab.fragpipe.messages.NoteConfigTransferLearning;
import org.nesvilab.fragpipe.tools.EngineGate;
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
import org.nesvilab.utils.swing.StringRepresentable;
import org.nesvilab.utils.swing.UiCheck;
import org.nesvilab.utils.swing.UiCombo;
import org.nesvilab.utils.swing.UiRadio;
import org.nesvilab.utils.swing.UiSpinnerDouble;
import org.nesvilab.utils.swing.UiSpinnerInt;
import org.nesvilab.utils.swing.UiText;
import org.nesvilab.utils.swing.UiUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * The <b>Predicted Library</b> panel of the <b>Library Builder</b> tab: predicts a
 * spectral library with MSBooster, from either the model fine-tuned by the <b>Transfer Learning</b>
 * panel ({@link TransferLearningPanel}) in the same run, a model zip named here, or the pretrained
 * model.
 * The backend - FragCast on this machine, or an AlphaPeptDeep prediction server - is chosen on the
 * <b>Config</b> tab ({@link PredictionServerPanel}).
 *
 * <p>The peptides to predict come from one of two sources, picked with two radios: all peptides
 * from digesting the FASTA, for the full FASTA-based predicted library, or the candidate
 * peptides of a permissive MSFragger search, for the predicted library of MSFragger-screened
 * peptide candidates.
 *
 * <p>Posts {@link NoteConfigTransferLearning} whenever the run checkbox or the peptide source
 * changes; the DIA-NN panel follows it to pre-select MBR and "Redo protein inference", since the
 * predicted library is what DIA-NN is fed whenever this step is on, and to withdraw "Generate
 * MSstats input" while it is on; the FragDIA panel follows it to grey out "FragDIA site
 * localization", which a predicted library turns on.
 * Posts {@link NoteConfigPredictedLibraryDecoys} whenever the run checkbox or "Keep decoys"
 * changes; the FragDIA panel follows it with its "Use library decoys" box, unless FragDIA names a
 * library of its own.
 *
 * <p>Picking the Screened PredLib checks "Keep decoys" and posts that note again, so FragDIA's box
 * is checked even when "Keep decoys" already was (unless FragDIA names a library); going back to
 * the PredLib puts "Keep decoys"
 * back as it was, unless it was changed in between. Both boxes stay editable. A workflow load
 * moves the radios without any of this, leaving both boxes as the file has them - see
 * {@link #followPeptideSource(boolean)}.
 *
 * <p>The precursor charge and m/z ranges depend only on the peptide source, so that is the one
 * condition recorded for them ("Keep decoys" applies to both sources): whether the step is running is
 * applied by the enclosing sweep, which honours the recorded condition on its way through.
 *
 * <p>Custom modifications are shown here as well while the Config tab selects a prediction server, the
 * one backend library prediction hands them to, as a mirror of the Transfer Learning panel's field
 * bound to the same {@link Document} - see {@link #shareCustomMods(Document)}. FragCast on this
 * computer is not handed them: a model it fine-tuned stores the modifications it was trained with, and
 * FragCast reads them from the model ({@link CmdTransferLearning#customModsParams}). The Library
 * Builder tab hides the mirror while the Transfer Learning panel is shown, so the field appears once.
 *
 * <p>"Save library as (optional)" names the file the library is written to, blank for the output
 * directory as before; whatever it names, the extension is the format's, and FragDIA or DIA-NN is
 * given the library there ({@link PredictedLibrary}). The run is refused when it starts if the
 * library cannot go there ({@link CmdTransferLearning}). With the box blank, its Browse starts in the
 * user's home folder ({@link #outputPathChooser}), as does the custom model's.
 *
 * <p>The panel is one card, titled "Spectral library prediction", with one left-aligned label column:
 * the custom model and its note; the output format; where to save the library, with Browse; the
 * peptides to predict, the charge range on the second radio's row and the m/z range under it, "Keep
 * decoys" and the note on peptide generation; the custom modifications mirror and its note, with a
 * prediction server; the command line options.
 */
public class PredSpecLibPanel extends JPanelBase {

  private static final Logger log = LoggerFactory.getLogger(PredSpecLibPanel.class);

  public static final String PREFIX = "pred-spec-lib.";
  /** Index of "MSFragger-screened peptides" among the peptide sources. */
  public static final int PEPTIDES_FROM_SEARCH = 0;
  /** Index of "All FASTA-derived peptides" among the peptide sources. */
  public static final int PEPTIDES_FROM_FASTA = 1;
  /**
   * What {@code peptides-to-predict} saves for {@link #PEPTIDES_FROM_SEARCH}: the label it had in
   * the dropdown the radios replaced, so that every workflow saved before still loads.
   */
  static final String SAVED_FROM_SEARCH = "MSFragger search results";
  /** What {@code peptides-to-predict} saves for {@link #PEPTIDES_FROM_FASTA}, likewise. */
  static final String SAVED_FROM_FASTA = "Whole FASTA file";
  /** The label of the library's path, which the run's refusals of that path quote. */
  public static final String NAME_OUTPUT_PATH = "Save library as (optional)";

  private UiCheck checkRun;
  private JPanel pContent;
  // No initializers: JPanelBase's constructor builds the panel and registers it on the bus, which
  // delivers the sticky notes, before field initializers would run and reset these.
  private JPanel pBody;
  private EngineGate fragCastGate;
  private String fragCastProblem;
  private boolean usesServer;
  private UiText uiTextModelPath;
  private UiCombo uiComboOutputFormat;
  private UiText uiTextOutputPath;
  private PeptideSource pPeptideSource;
  private UiCheck uiCheckKeepDecoys;
  /**
   * "Keep decoys" as it was before picking the Screened PredLib checked it, for going back to the
   * PredLib to restore; null when there is nothing to restore: once the user has changed "Keep
   * decoys" since, and after any load of either value, whether or not the load changed anything.
   */
  private Boolean keepDecoysBeforeScreened;
  /** True while {@link #setKeepDecoys(boolean)} sets the box, so its listener can tell. */
  private boolean settingKeepDecoys;
  private UiSpinnerInt uiSpinnerMinCharge;
  private JLabel labelMinCharge;
  private UiSpinnerInt uiSpinnerMaxCharge;
  private JLabel labelMaxCharge;
  private UiSpinnerDouble uiSpinnerMinMz;
  private JLabel labelMinMz;
  private UiSpinnerDouble uiSpinnerMaxMz;
  private JLabel labelMaxMz;
  private JLabel labelCmdOpts;
  private UiText uiTextCmdOpts;
  private FormGroup pCustomMods;
  private UiText uiTextCustomMods;
  /**
   * Whether the Library Builder tab hides this panel's copies of what the Transfer Learning panel shows
   * ({@link #setTransferLearningCopiesVisible}), as it does while that panel is shown.
   */
  private boolean transferLearningCopiesHidden;

  @Override
  protected void initMore() {
    super.initMore();

    checkRun.addItemListener(e -> {
      postConfig();
      postDecoys();
    });
    // Both radios fire on a change, the one losing the selection first: act once, on the winner.
    final ItemListener onPeptideSource = e -> {
      if (e.getStateChange() == ItemEvent.SELECTED) {
        updatePeptideFieldsEnablement();
        postConfig();
        if (!pPeptideSource.isLoading()) {
          followPeptideSource(e.getSource() == pPeptideSource.radioFromSearch);
        }
      }
    };
    pPeptideSource.radioFromSearch.addItemListener(onPeptideSource);
    pPeptideSource.radioFromFasta.addItemListener(onPeptideSource);
    uiCheckKeepDecoys.addItemListener(e -> {
      if (!settingKeepDecoys) {
        keepDecoysBeforeScreened = null;
      }
      postDecoys();
    });

    updatePeptideFieldsEnablement();
    postConfig();
    postDecoys();
  }

  /**
   * The charge and m/z ranges only matter for the PredLib, whose peptides come from the FASTA digest.
   * "Keep decoys" applies to both sources: it keeps the decoy candidates in the Screened PredLib's
   * input, and it puts the decoy proteins into the PredLib's digest. Neither condition mentions
   * the run checkbox: {@code updateEnabledStatus} records the wish per component, and the sweep the
   * checkbox starts re-reads it instead of overriding it.
   */
  private void updatePeptideFieldsEnablement() {
    final int peptidesToPredict = getPeptidesToPredict();
    final boolean fromFasta = peptidesToPredict == PEPTIDES_FROM_FASTA;
    updateEnabledStatus(labelMinCharge, fromFasta);
    updateEnabledStatus(uiSpinnerMinCharge, fromFasta);
    updateEnabledStatus(labelMaxCharge, fromFasta);
    updateEnabledStatus(uiSpinnerMaxCharge, fromFasta);
    updateEnabledStatus(labelMinMz, fromFasta);
    updateEnabledStatus(uiSpinnerMinMz, fromFasta);
    updateEnabledStatus(labelMaxMz, fromFasta);
    updateEnabledStatus(uiSpinnerMaxMz, fromFasta);
  }

  /**
   * What picking a peptide source does to "Keep decoys". The Screened PredLib's targets are the
   * candidates a search picked, so its FDR wants decoys screened the same way: picking it checks
   * "Keep decoys" and posts {@link NoteConfigPredictedLibraryDecoys} even when the box was checked
   * already, so FragDIA's "Use library decoys" is checked too, unless FragDIA names a library of its
   * own. Picking the PredLib puts back what
   * that replaced, unless "Keep decoys" was changed since. Not called for a workflow load: the
   * file's own "Keep decoys" and {@code fragdia.lib-decoys} decide then, whatever order the keys
   * are applied in.
   */
  private void followPeptideSource(boolean screened) {
    if (screened) {
      final boolean wasKeepingDecoys = isKeepDecoys();
      keepDecoysBeforeScreened = wasKeepingDecoys;
      setKeepDecoys(true);
      if (wasKeepingDecoys) {
        postDecoys(); // no item event to post it
      }
    } else if (keepDecoysBeforeScreened != null) {
      final boolean restore = keepDecoysBeforeScreened;
      keepDecoysBeforeScreened = null;
      setKeepDecoys(restore);
    }
  }

  private void setKeepDecoys(boolean keepDecoys) {
    settingKeepDecoys = true;
    try {
      uiCheckKeepDecoys.setSelected(keepDecoys);
    } finally {
      settingKeepDecoys = false;
    }
  }

  private void postConfig() {
    Bus.postSticky(new NoteConfigTransferLearning(isRun(), getPeptidesToPredict()));
  }

  private void postDecoys() {
    Bus.postSticky(new NoteConfigPredictedLibraryDecoys(isRun() && isKeepDecoys()));
  }

  @Override
  protected ItemSelectable getRunCheckbox() {
    return checkRun;
  }

  /**
   * The run checkbox, which the Library Builder tab moves into its row of step checkboxes. It
   * keeps its name, {@code pred-spec-lib.run-pred-spec-lib}, wherever it sits.
   */
  public UiCheck getCheckRun() {
    return checkRun;
  }

  /**
   * Whether this panel may show its copy of what the Transfer Learning panel shows as well: the custom
   * modifications field. The Library Builder tab hides it while the Transfer Learning panel is shown
   * above this one, so it appears once; allowed, it shows while a prediction server is selected
   * ({@link #updateCustomModsShown}). Hiding the field changes nothing else: it is a mirror of the same
   * text, and it is not saved.
   */
  public void setTransferLearningCopiesVisible(boolean visible) {
    transferLearningCopiesHidden = !visible;
    updateCustomModsShown();
  }

  /**
   * Shows the custom modifications mirror ({@link #pCustomMods}) while the Config tab selects a prediction
   * server and the Library Builder tab lets it show ({@link #setTransferLearningCopiesVisible}), and hides it
   * otherwise: FragCast on this computer predicts with none handed to it, reading them from a model it
   * fine-tuned, so the field means nothing to library prediction there. On the event dispatch thread, as a
   * workflow load can select the prediction server off it.
   */
  private void updateCustomModsShown() {
    final Runnable show = () -> FormLayouts.setShown(pCustomMods, usesServer && !transferLearningCopiesHidden);
    if (SwingUtilities.isEventDispatchThread()) {
      show.run();
    } else {
      SwingUtilities.invokeLater(show);
    }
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
    checkRun = new UiCheck("Predicted Library", null, false);
    checkRun.setName("run-pred-spec-lib");
    // Set before the EngineGate is built: the gate keeps this as the tooltip to restore.
    checkRun.setToolTipText("Generate a predicted spectral library using default or transfer-learned models.");

    final Card card = new Card("Spectral library prediction");
    card.add(createGroupPrediction());
    pContent = new JPanel();
    pContent.setOpaque(false);
    FormLayouts.fill(pContent, card);
    // The settings, in a panel of their own that greys out when FragCast would run them and cannot.
    pBody = new JPanel();
    pBody.setOpaque(false);
    FormLayouts.fill(pBody, pContent);

    FormLayouts.fill(this, checkRun, pBody);
    fragCastGate = new EngineGate(this, checkRun, pBody);
    updateCustomModsShown(); // hidden until a prediction server is selected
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
    updateCustomModsShown();
  }

  private void updateFragCastGate() {
    // Null-guarded: a sticky note is delivered the moment JPanelBase registers on the bus.
    if (fragCastGate != null) {
      fragCastGate.setProblem(usesServer ? null : fragCastProblem);
    }
  }

  /**
   * The command line options go to the FragCast that builds the library on this computer, so they
   * grey out while the Config tab's checkbox selects a prediction server, which is never handed them.
   * The condition is recorded with {@code updateEnabledStatus}, so the run checkbox's sweep and the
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
   * A mirror of the Transfer Learning panel's custom modifications field: inside
   * {@link #pContent}, so it greys out with this panel's run checkbox, and carrying a no-cache name
   * so that only the original is saved and loaded. Shown only with a prediction server
   * ({@link #updateCustomModsShown}). Until {@link #shareCustomMods(Document)} binds it to the
   * original's text model it is a field of its own, which is what a panel built on its own gets.
   */
  private FormGroup createPanelCustomMods() {
    uiTextCustomMods = new UiText("", "");
    return CustomModsBox.build(mu, "custom-mods." + Fragpipe.PROP_NOCACHE, uiTextCustomMods);
  }

  /**
   * Binds this panel's custom modifications field to {@code document}, the Transfer Learning
   * panel's ({@link TransferLearningPanel#getCustomModsDocument()}), so the two fields are one
   * value.
   */
  public void shareCustomMods(Document document) {
    uiTextCustomMods.setDocument(document);
  }

  /**
   * The card's rows, in one label column: the custom model, with Browse, and its note; the output
   * format; where to save the library, with Browse, which opens a Save dialog
   * ({@link #outputPathChooser}); the peptides to predict ({@link #pPeptideSource}, which lines its
   * label up with the card's) with the charge range on the second radio's row and the m/z range
   * under it; "Keep decoys" and the note on peptide generation; the custom modifications mirror
   * ({@link #pCustomMods}), shown only with a prediction server and without Transfer Learning; the
   * command line options.
   */
  private FormGroup createGroupPrediction() {
    // tsv stays first: a value the combo does not offer, such as an older workflow's speclib, loads
    // as the first one.
    uiComboOutputFormat = UiUtils.createUiCombo(new String[]{"tsv", "parquet"});
    uiComboOutputFormat.setSelectedItem("parquet");
    FormEntry feOutputFormat = mu.feb("output-format", uiComboOutputFormat)
        .label("Output format")
        .tooltip("<html>Output format for the predicted spectral library.<br>"
            + "When FragDIA is the DIA quantification engine, the library is written in parquet "
            + "whatever is chosen here:<br>FragDIA takes the digestion rule from the footer of a "
            + "parquet library, and a TSV library carries none.<br>"
            + "When DIA-NN is the DIA quantification engine and a prediction server predicts the "
            + "library, it is written in tsv:<br>the server writes a parquet library of more than "
            + "500,000 peptides as several files, which DIA-NN cannot read.</html>")
        .create();

    // Saved and cached like the custom model; resolved for the predictor and the engines alike by
    // PredictedLibrary, and refused when the run starts if the library cannot go there.
    uiTextOutputPath = FieldWidth.set(new UiText("", ""), FieldWidth.FILL);
    uiTextOutputPath.setColumns(20);
    FormEntry feOutputPath = mu.feb("output-path", uiTextOutputPath)
        .label(NAME_OUTPUT_PATH)
        .tooltip(OUTPUT_PATH_TOOLTIP)
        .create();
    // Not browseButton, which opens an Open dialog: the chooser is a Save dialog, which showDialog
    // keeps.
    final JButton jButtonOutputPath = feOutputPath.button("Browse", null, e -> {
      final JFileChooser fc = outputPathChooser(uiTextOutputPath.getNonGhostText(), FileChooserUtils.userHome());
      if (fc.showDialog(uiTextOutputPath, null) == JFileChooser.APPROVE_OPTION && fc.getSelectedFile() != null) {
        uiTextOutputPath.setText(fc.getSelectedFile().getAbsolutePath());
      }
    });

    uiTextModelPath = FieldWidth.set(new UiText("", ""), FieldWidth.FILL);
    uiTextModelPath.setColumns(20);
    FormEntry feModelPath = mu.feb("model-path", uiTextModelPath)
        .label("Load custom model for prediction (optional)")
        .tooltip(modelPathTooltip(Edition.CURRENT))
        .create();

    JButton jButtonModelPath = feModelPath.browseButton("Browse",
        "Select model file. If blank, this run's fine-tuned model is used when transfer "
            + "learning is on, and the pretrained model otherwise.", () -> {
      final FileNameExtensionFilter fileNameExtensionFilter = new FileNameExtensionFilter("Model files", "zip");
      JFileChooser fc = FileChooserUtils.create("Model file", "Select", false, FcMode.FILES_ONLY, true, fileNameExtensionFilter);
      fc.setFileFilter(fileNameExtensionFilter);
      // The home folder for a blank box or a model no longer there.
      FileChooserUtils.setPath(fc, uiTextModelPath.getNonGhostText(), FileChooserUtils.userHome());
      return fc;
    }, paths -> {
      Path path = paths.get(0);
      uiTextModelPath.setText(path.toString());
    });

    final Note modelNote = new Note(MODEL_NOTE, MODEL_NOTE_FULL);

    final UiRadio radioFromSearch = new UiRadio("MSFragger-screened peptides", null, false);
    radioFromSearch.setName("peptides-from-search." + Fragpipe.PROP_NOCACHE);
    radioFromSearch.setToolTipText("Build a predicted library using candidate peptides from a "
        + "permissive MSFragger search (e.g., top 5 hits per spectrum, including targets and decoys; "
        + "no 1% FDR filtering).");
    final UiRadio radioFromFasta = new UiRadio("All FASTA-derived peptides", null, true);
    radioFromFasta.setName("peptides-from-fasta." + Fragpipe.PROP_NOCACHE);
    radioFromFasta.setToolTipText("Build a predicted library from all peptides generated by "
        + "digesting the FASTA database, without search-based screening.");
    // A load forgets what going back to the PredLib would restore, even one that changes nothing
    // and so fires no item event: the file decides "Keep decoys" from then on.
    pPeptideSource = new PeptideSource(radioFromSearch, radioFromFasta, () -> keepDecoysBeforeScreened = null);
    pPeptideSource.setName("peptides-to-predict");

    uiCheckKeepDecoys = new UiCheck("Keep decoys", null, false) {
      @Override
      public void fromString(String s) {
        keepDecoysBeforeScreened = null;
        super.fromString(s);
      }
    };
    uiCheckKeepDecoys.setName("keep-decoys");
    uiCheckKeepDecoys.setToolTipText("<html>Keep decoys in the predicted spectral library.<br>"
        + "MSFragger-screened peptides: keep the decoy candidates from the search.<br>"
        + "All FASTA-derived peptides: also digest the decoy proteins.<br>"
        + "Checked automatically on picking MSFragger-screened peptides, and set "
        + "back on returning to All FASTA-derived peptides unless changed in between.</html>");

    uiSpinnerMinCharge = new UiSpinnerInt(2, 1, 7, 1);
    FormEntry feMinCharge = mu.feb("min-charge", uiSpinnerMinCharge)
        .label("Min precursor charge")
        .tooltip("Min precursor charge of the predicted library. Available when 'All FASTA-derived peptides' is selected.")
        .create();
    labelMinCharge = feMinCharge.label();

    uiSpinnerMaxCharge = new UiSpinnerInt(3, 1, 7, 1);
    FormEntry feMaxCharge = mu.feb("max-charge", uiSpinnerMaxCharge)
        .label("Max precursor charge")
        .tooltip("Max precursor charge of the predicted library. Available when 'All FASTA-derived peptides' is selected.")
        .create();
    labelMaxCharge = feMaxCharge.label();

    uiSpinnerMinMz = new UiSpinnerDouble(300, 0, 10000, 100, new DecimalFormat("0.#"));
    FormEntry feMinMz = mu.feb("min-precursor-mz", uiSpinnerMinMz)
        .label("Min precursor m/z")
        .tooltip("Min precursor m/z (Th) of the predicted library: a peptide is left out at each charge whose m/z is "
            + "below it. Must be below the max. Available when 'All FASTA-derived peptides' is selected.")
        .create();
    labelMinMz = feMinMz.label();

    uiSpinnerMaxMz = new UiSpinnerDouble(1800, 0, 10000, 100, new DecimalFormat("0.#"));
    FormEntry feMaxMz = mu.feb("max-precursor-mz", uiSpinnerMaxMz)
        .label("Max precursor m/z")
        .tooltip("Max precursor m/z (Th) of the predicted library: a peptide is left out at each charge whose m/z is "
            + "above it. Available when 'All FASTA-derived peptides' is selected.")
        .create();
    labelMaxMz = feMaxMz.label();

    final Note peptideNote = new Note(PEPTIDE_NOTE, PEPTIDE_NOTE_FULL);

    // Handed to MSBooster in its parameter file (CmdTransferLearning); MSBooster splits the text and
    // appends it to the build-library command it starts, and to no rescoring command.
    uiTextCmdOpts = FieldWidth.set(UiUtils.uiTextBuilder().cols(20).text("").create(), FieldWidth.FILL);
    FormEntry feCmdOpts = new FormEntry("cmd-opts", "Cmd line opts", uiTextCmdOpts,
        "These options will be passed on to FragCast when it builds the library on this computer,\n"
            + "after the flags MSBooster sets: --task, --in, --out, --format, --threads, --top-n, --min-frag-mz,\n"
            + "--min-rel-intensity, --min-frag-size, --decoy-prefix, --keep-decoys, --min-precursor-mz,\n"
            + "--max-precursor-mz, the model files, --license and --meta.\n"
            + "A flag given here overrides MSBooster's value. Do not change --in, --out, --format or --meta:\n"
            + "MSBooster reads the library from where it asked FragCast to write it.\n"
            + "Common ones: --max-memory [GiB, 0 = 80% of available RAM], --write-chunk-size [0 = automatic],\n"
            + "--top-n [20], --min-frag-mz [200], --min-rel-intensity [0.01], --no-im (data without ion mobility).\n"
            + "To set --threads, please adjust the Parallelism setting in the Workflow tab.\n"
            + "Not used with a prediction server. See the output log for FragCast's command.");
    labelCmdOpts = feCmdOpts.label();

    pCustomMods = createPanelCustomMods();

    // The label of the radios, and the charge range, which applies to the PredLib only, on that radio's row, with the
    // m/z range under it: the min ends in one column, the max ends in the next.
    pPeptideSource.row("Peptides to predict", radioFromSearch);
    pPeptideSource.row("", radioFromFasta, FormGroup.label(labelMinCharge), uiSpinnerMinCharge,
        FormGroup.label(labelMaxCharge), uiSpinnerMaxCharge);
    pPeptideSource.row("", FormGroup.label(labelMinMz), uiSpinnerMinMz, FormGroup.label(labelMaxMz), uiSpinnerMaxMz);

    final FormGroup g = new FormGroup(1);
    g.row(FormGroup.label(feModelPath, "Custom model"), uiTextModelPath, jButtonModelPath);
    g.span(modelNote);
    g.unrel().row(feOutputFormat);
    g.row(feOutputPath, jButtonOutputPath);
    g.span(pPeptideSource);
    g.row("", uiCheckKeepDecoys); // under the radios, as it applies to either source
    g.span(peptideNote);
    g.unrel().span(pCustomMods);
    g.unrel().row(FormGroup.label(labelCmdOpts), uiTextCmdOpts);
    FormGroup.alignLabels(g, pPeptideSource, pCustomMods);
    return g;
  }

  /** The tooltip of "Save library as (optional)". */
  static final String OUTPUT_PATH_TOOLTIP = "<html>Where to save the predicted library that FragDIA or "
      + "DIA-NN searches.<br>"
      + "Blank: " + CmdTransferLearning.SPECLIB_BASENAME + " in the output directory.<br>"
      + "The extension follows the format FragPipe writes; &lt;name&gt;.parquet and &lt;name&gt;.tsv "
      + "there are replaced.<br>"
      + "On a prediction server with FragDIA, the library is a folder &lt;name&gt; of Parquet chunks.<br>"
      + "In the output directory or a folder FragPipe makes in it, the name must start with "
      + CmdTransferLearning.SPECLIB_BASENAME + ".<br>"
      + "With the box blank, Browse starts in your home folder.</html>";

  /**
   * The Save dialog of "Save library as (optional)": spectral libraries in parquet or TSV, opened at
   * the path in the box, its file name filled in, or at the nearest folder above it that exists.
   * With the box blank, or text that is no full path here, it opens in {@code defaultDir} with no
   * file name; where Java opens it when that is null or no folder. Nothing is made. It is a Save
   * dialog by its type, which {@link JFileChooser#showDialog} with no button text keeps.
   *
   * @param defaultDir the user's home folder ({@link FileChooserUtils#userHome()}), or null
   */
  static JFileChooser outputPathChooser(String current, Path defaultDir) {
    final FileNameExtensionFilter libraries =
        new FileNameExtensionFilter("Spectral libraries (.parquet, .tsv)", "parquet", "tsv");
    final JFileChooser save = new JFileChooser();
    save.setDialogType(JFileChooser.SAVE_DIALOG);
    final JFileChooser fc = FileChooserUtils.create(save, "Save the predicted spectral library as", "Save",
        false, FcMode.FILES_ONLY, true, libraries);
    fc.setFileFilter(libraries);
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

  /** The note under the custom model; its icon's tooltip holds {@link #MODEL_NOTE_FULL}. */
  static final String MODEL_NOTE = "With no model file given, the model fine-tuned in this run is used when "
      + "<b>Transfer Learning</b> is checked in the <b>Library Builder</b> tab, and the pretrained model otherwise.";
  /** The note's wording, with no markup. */
  static final String MODEL_NOTE_FULL = "With no model file given, the model fine-tuned in this run is used when "
      + "Transfer Learning is checked in the Library Builder tab, and the pretrained model otherwise.";
  /** The note on peptide generation, shortened; its icon's tooltip holds {@link #PEPTIDE_NOTE_FULL}. */
  static final String PEPTIDE_NOTE = "Digestion, peptide length limits and modifications are set in the "
      + "<b>MSFragger</b> tab, even when MSFragger is not run. MSFragger-screened peptides come from the .pin files "
      + "in the output directory, even ones from earlier runs.";
  /** The note's wording before it was shortened. */
  static final String PEPTIDE_NOTE_FULL = "Peptide generation parameters (digestion, peptide length limits, "
      + "modifications, etc.) are configured in the MSFragger tab and apply to library generation even when "
      + "MSFragger itself is not run. Screened PredLib takes its peptides from the MSFragger search results "
      + "(.pin files), including ones an earlier run left in the output directory.";

  /**
   * The two peptide-source radios, saved together as one value under {@code peptides-to-predict}:
   * {@link #SAVED_FROM_SEARCH} or {@link #SAVED_FROM_FASTA}, the labels of the dropdown the radios
   * replaced, so that a workflow saved with that dropdown loads the same choice. The radios
   * themselves carry no-cache names. A value that names neither source leaves the choice as it is.
   * While a value is being loaded {@link #isLoading()} is true, which is how the panel tells a
   * workflow load from a user's pick, and every load runs {@code onLoad} first, whether or not it
   * moves the radios.
   *
   * <p>It holds the radios, their label and the charge and m/z ranges in rows of a {@link FormGroup}
   * of three pairs, whose first label column lines up with the rest of the card's: the radios in the
   * first pair, the min ends of the ranges in the second and the max ends in the third, so the m/z
   * range lines up under the charge range.
   */
  static final class PeptideSource extends FormGroup implements StringRepresentable {

    final UiRadio radioFromSearch;
    final UiRadio radioFromFasta;
    private final Runnable onLoad;
    private boolean loading;

    PeptideSource(UiRadio radioFromSearch, UiRadio radioFromFasta, Runnable onLoad) {
      super(3); // the radios, then the min and the max ends of the charge and m/z ranges
      this.radioFromSearch = radioFromSearch;
      this.radioFromFasta = radioFromFasta;
      this.onLoad = onLoad;
      final ButtonGroup group = new ButtonGroup();
      group.add(radioFromSearch);
      group.add(radioFromFasta);
    }

    /** {@link #PEPTIDES_FROM_SEARCH} or {@link #PEPTIDES_FROM_FASTA}. */
    int getSelectedIndex() {
      return radioFromSearch.isSelected() ? PEPTIDES_FROM_SEARCH : PEPTIDES_FROM_FASTA;
    }

    @Override
    public String asString() {
      return getSelectedIndex() == PEPTIDES_FROM_SEARCH ? SAVED_FROM_SEARCH : SAVED_FROM_FASTA;
    }

    boolean isLoading() {
      return loading;
    }

    @Override
    public void fromString(String s) {
      loading = true;
      try {
        onLoad.run();
        if (SAVED_FROM_SEARCH.equals(s)) {
          radioFromSearch.setSelected(true);
        } else if (SAVED_FROM_FASTA.equals(s)) {
          radioFromFasta.setSelected(true);
        } else {
          log.warn("Unknown peptide source '{}', keeping '{}'", s, asString());
        }
      } finally {
        loading = false;
      }
    }
  }

  /**
   * Names AlphaPeptDeep's pretrained model only in an edition that can reach a prediction server;
   * without remote services the pretrained model is always FragCast's.
   */
  static String modelPathTooltip(Edition edition) {
    return "<html>Load a custom model (.zip) to predict with.<br>"
        + "If blank and <b>Transfer Learning</b> is checked in the <b>Library Builder</b> "
        + "tab, this run's own fine-tuned model is used.<br>"
        + "If blank and transfer learning is off, prediction uses "
        + (edition.allowsRemoteServices()
            ? "the pretrained model - FragCast's locally,<br>or AlphaPeptDeep's when <b>"
                + PredictionServerPanel.NAME_USE_SERVER + "</b> is checked in the <b>Config</b> tab."
            : "FragCast's pretrained model.")
        + "</html>";
  }

  @Override
  public boolean isRun() {
    return SwingUtils.isEnabledAndChecked(checkRun);
  }

  public String getModelPath() {
    return uiTextModelPath.getNonGhostText();
  }

  public String getOutputFormat() {
    return uiComboOutputFormat.getSelectedItem().toString();
  }

  /**
   * The path in "Save library as (optional)", as typed: blank to write the library into the output
   * directory as before. The predictor, FragDIA and DIA-NN are all given it, and each resolves it
   * the same way ({@link PredictedLibrary}).
   */
  public String getOutputPath() {
    return uiTextOutputPath.getNonGhostText();
  }

  /**
   * {@link #PEPTIDES_FROM_SEARCH} for the Screened PredLib or {@link #PEPTIDES_FROM_FASTA} for the
   * PredLib.
   */
  public int getPeptidesToPredict() {
    return pPeptideSource.getSelectedIndex();
  }

  public int getMinCharge() {
    return uiSpinnerMinCharge.getActualValue();
  }

  public int getMaxCharge() {
    return uiSpinnerMaxCharge.getActualValue();
  }

  /** The low end of the precursor m/z range of the PredLib, in Th. */
  public double getMinPrecursorMz() {
    return uiSpinnerMinMz.getActualValue();
  }

  /** The high end of the precursor m/z range of the PredLib, in Th. */
  public double getMaxPrecursorMz() {
    return uiSpinnerMaxMz.getActualValue();
  }

  public boolean isKeepDecoys() {
    return uiCheckKeepDecoys.isSelected();
  }

  /** The user's own FragCast options for the build-library, trimmed; empty for none. */
  public String getCmdOpts() {
    return uiTextCmdOpts.getNonGhostText().trim();
  }

  /** The custom modifications, the same text the Transfer Learning panel shows once the two are bound. */
  public String getCustomMods() {
    return uiTextCustomMods.getNonGhostText();
  }
}
