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

package org.nesvilab.fragpipe.tools.msbooster;

import static org.nesvilab.utils.SwingUtils.createClickableHtml;
import static org.nesvilab.utils.swing.UiUtils.createUiCombo;

import java.awt.Component;
import java.awt.Dimension;
import java.awt.Insets;
import java.awt.ItemSelectable;
import java.nio.file.Path;
import java.util.Collection;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import javax.swing.DefaultComboBoxModel;
import javax.swing.DefaultListCellRenderer;
import javax.swing.JButton;
import javax.swing.JCheckBox;
import javax.swing.JEditorPane;
import javax.swing.JFileChooser;
import javax.swing.JList;
import javax.swing.JPanel;
import javax.swing.JScrollPane;
import javax.swing.ListCellRenderer;
import javax.swing.ScrollPaneConstants;
import javax.swing.SwingUtilities;
import javax.swing.filechooser.FileNameExtensionFilter;
import net.miginfocom.layout.AC;
import net.miginfocom.layout.LC;
import net.miginfocom.swing.MigLayout;
import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.ThreadMode;
import org.nesvilab.fragpipe.messages.NoteConfigFragCast;
import org.nesvilab.fragpipe.tools.EngineGate;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.FileChooserUtils;
import org.nesvilab.utils.swing.FileChooserUtils.FcMode;
import org.nesvilab.utils.swing.Card;
import org.nesvilab.utils.swing.FieldWidth;
import org.nesvilab.utils.swing.FormEntry;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.JPanelBase;
import org.nesvilab.utils.swing.MigUtils;
import org.nesvilab.utils.swing.Note;
import org.nesvilab.utils.swing.UiCheck;
import org.nesvilab.utils.swing.UiCombo;
import org.nesvilab.utils.swing.UiText;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * Rescoring settings for MSBooster. One dropdown chooses what supplies the predicted retention time,
 * ion mobility and MS2 spectra. FragCast ships with FragPipe and predicts all three in one pass, and
 * {@link #MODEL_CUSTOM} loads a model a user fine-tuned with the <b>Transfer Learning</b>
 * step; both run on this machine. {@link #MODEL_KOINA} is the one entry that reaches a prediction
 * server: it takes a model per property, a Koina model, for which MSBooster sends the peptides to the
 * server the user names, or the bundled FragCast, which runs on this machine. For each property,
 * <b>Find best</b> has MSBooster try the ticked candidates instead, the Koina models and the bundled
 * FragCast, and predict with the one that fits the run's PSMs best.
 *
 * <p>Each entry that needs more than its name has a box of its own below the dropdown, hidden
 * unless that entry is chosen. Ion mobility features only reach Percolator when the run actually has
 * ion mobility data.
 *
 * <p>The card has no custom modifications: FragCast rescores with none handed to it. A {@link #MODEL_CUSTOM} model
 * fine-tuned with FragCast stores the modifications it was trained with, which FragCast reads from it; with the
 * bundled model, a mass shift that is no UniMod modification is predicted as if unmodified, its mass still counted in
 * the m/z. The field the card had, {@code msbooster.custom-mods}, is gone, and a workflow that still sets it loads as
 * if it did not.
 *
 * <p>The dropdown no longer offers DIA-NN, which FragPipe stopped bundling. A workflow or UI cache
 * naming it ({@link #REMOVED_MODEL_DIANN}) shows FragCast, but the request is kept, so the run stops
 * rather than predicting with a model the workflow did not ask for ({@link ModelCombo}).
 */
public class MSBoosterPanel extends JPanelBase {

  private static final Logger log = LoggerFactory.getLogger(MSBoosterPanel.class);
  private static final String PREFIX = "msbooster.";

  /** Bundled FragCast, Conformer MS2 weights. Matches MSBooster's {@code FragCastModels.CONFORMER}. */
  public static final String MODEL_FRAGCAST = "FragCast";
  /**
   * The DIA-NN entry the dropdown had while FragPipe bundled DIA-NN. It is not offered any more, and
   * {@link #settings()} names it only for a request a workflow or the UI cache made
   * ({@link ModelCombo}), which the run refuses.
   */
  public static final String REMOVED_MODEL_DIANN = "DIA-NN";
  /**
   * Predict with a user-supplied model archive instead of a bundled one. This name never reaches
   * MSBooster: the archive is passed separately, and the archive itself records which engine and
   * which base weights it was fine-tuned from.
   */
  public static final String MODEL_CUSTOM = "Custom";
  /**
   * Choose the RT, MS2 and IM models separately, each a Koina server's model or the bundled FragCast.
   * This name never reaches MSBooster either: the three chosen models do.
   */
  public static final String MODEL_KOINA = "Koina";

  /** The dropdown's entries, in order. */
  public static final List<String> MODELS = List.of(MODEL_FRAGCAST, MODEL_CUSTOM, MODEL_KOINA);

  /** Shown in the Koina box and its tooltip; never filled in for the user. */
  public static final String PUBLIC_KOINA_URL = "https://koina.wilhelmlab.org:443/v2/models/";

  /**
   * The Koina models the Koina box offers for each property, in dropdown order: the name shown, then
   * the name MSBooster knows it by, which is also what a workflow file stores (ui.translations). Every
   * one is served by Koina. The bundled FragCast, which the box offers too, comes before them in
   * {@link #RT_CHOICES}.
   */
  public static final Map<String, String> RT_MODELS = orderedMap(
      "DeepLC HeLa HF", "Deeplc_hela_hf",
      "AlphaPept RT Generic", "AlphaPept_rt_generic",
      "Prosit 2019 iRT", "Prosit_2019_irt",
      "Prosit 2020 iRT TMT", "Prosit_2020_irt_TMT",
      "Prosit 2024 iRT CIT", "Prosit_2024_irt_cit",
      "Prosit 2025 iRT 22PTM", "Prosit_2025_irt_22PTM",
      "Prosit 2025 iRT Lac", "Prosit_2025_irt_lac",
      "Chronologer RT", "Chronologer_RT");

  /** See {@link #RT_MODELS}. */
  public static final Map<String, String> SPECTRA_MODELS = orderedMap(
      "MS2PIP 2021 HCD", "ms2pip_2021_hcd",
      "MS2PIP timsTOF 2024", "ms2pip_timsTOF2024",
      "MS2PIP TTOF 5600", "ms2pip_ttof5600",
      "MS2PIP Immuno HCD", "ms2pip_Immuno_HCD",
      "MS2PIP CID TMT", "ms2pip_CID_TMT",
      "MS2PIP iTRAQ Phospho", "ms2pip_iTRAQphospho",
      "AlphaPept MS2 Generic", "AlphaPept_ms2_generic",
      "Prosit 2019 Intensity", "Prosit_2019_intensity",
      "Prosit 2023 Intensity timsTOF", "Prosit_2023_intensity_timsTOF",
      "Prosit 2020 Intensity CID", "Prosit_2020_intensity_CID",
      "Prosit 2020 Intensity TMT", "Prosit_2020_intensity_TMT",
      "Prosit 2020 Intensity HCD", "Prosit_2020_intensity_HCD",
      "UniSpec", "UniSpec",
      "Prosit 2024 Intensity CIT", "Prosit_2024_intensity_cit",
      "Prosit 2025 Intensity MultiFrag", "Prosit_2025_intensity_MultiFrag",
      "Prosit 2025 Intensity 22PTM", "Prosit_2025_intensity_22PTM",
      "Prosit 2025 Intensity 40PTM", "Prosit_2025_intensity_40PTM",
      "Prosit 2025 Intensity Lac", "Prosit_2025_intensity_lac",
      "Altimeter 2024 Intensity", "Altimeter_2024_intensities",
      "MS2PIP timsTOF 2023", "ms2pip_timsTOF2023");

  /** See {@link #RT_MODELS}. */
  public static final Map<String, String> IM_MODELS = orderedMap(
      "AlphaPept CCS Generic", "AlphaPept_ccs_generic",
      "IM2Deep", "IM2Deep");

  /**
   * What the Koina box offers for each property, both in its dropdown and among the models MSBooster
   * may try when it searches for the best one, in order, shown name first as in {@link #RT_MODELS}:
   * the bundled FragCast, which runs on this machine, then every Koina model of the property. A workflow
   * file stores FragCast as it is shown. DIA-NN, which FragPipe no longer bundles, and a
   * {@link #MODEL_CUSTOM} model are never offered.
   */
  public static final Map<String, String> RT_CHOICES = withFragCast(RT_MODELS);
  /** See {@link #RT_CHOICES}. */
  public static final Map<String, String> SPECTRA_CHOICES = withFragCast(SPECTRA_MODELS);
  /** See {@link #RT_CHOICES}. */
  public static final Map<String, String> IM_CHOICES = withFragCast(IM_MODELS);

  /**
   * The candidates ticked at the start, by MSBooster's names: MSBooster's own "general" collections
   * ({@code ModelCollections}) without DIA-NN, in list order.
   */
  public static final List<String> DEFAULT_RT_CANDIDATES =
      List.of(MODEL_FRAGCAST, "Deeplc_hela_hf", "AlphaPept_rt_generic", "Prosit_2019_irt");
  /** See {@link #DEFAULT_RT_CANDIDATES}. */
  public static final List<String> DEFAULT_SPECTRA_CANDIDATES = List.of(MODEL_FRAGCAST, "ms2pip_2021_hcd",
      "ms2pip_ttof5600", "AlphaPept_ms2_generic", "Prosit_2020_intensity_CID", "Prosit_2020_intensity_HCD");
  /** See {@link #DEFAULT_RT_CANDIDATES}. */
  public static final List<String> DEFAULT_IM_CANDIDATES =
      List.of(MODEL_FRAGCAST, "AlphaPept_ccs_generic", "IM2Deep");

  /**
   * The tooltip of FragCast in a Koina box dropdown and among the candidates; the Koina models show their
   * {@link #KOINA_MODEL_MODS} text.
   */
  static final String FRAGCAST_TOOLTIP =
      "The bundled FragCast model. It runs on this machine, so these peptides are not sent anywhere.";

  /**
   * The first line of a Koina box dropdown's tooltip while its <b>Find best</b> is checked: the dropdown, greyed out,
   * still shows its model, kept for when the search is unchecked, but MSBooster tries only the ticked candidates.
   */
  static final String NOT_USED_UNDER_FIND_BEST =
      "Not used: Find best is checked, so MSBooster predicts with the best of the models ticked below.";

  /** How many candidates a list shows before it scrolls. */
  static final int CANDIDATE_ROWS_SHOWN = 3;

  // the texts of KOINA_MODEL_MODS that more than one model shares
  private static final String UP_TO_30 = "Predicts peptides of up to 30 residues.";
  private static final String UP_TO_30_CHARGE_6 = "Predicts peptides of up to 30 residues, up to charge 6.";
  private static final String MODS_ALPHAPEPT =
      "Mods: any Unimod mod in AlphaPeptDeep's modification table, at the sites it lists.\n"
          + "Other mods are ignored.";
  private static final String MODS_TERMINAL_ON_RESIDUES =
      "An N-term mod is sent on the first residue and a C-term mod on the last,\n"
          + "each ignored when that residue has a mod of its own.\n";
  private static final String MODS_PROSIT =
      "Mods: oxidation (M), carbamidomethyl (C).\n"
          + "Other mods are ignored, and every C is sent as carbamidomethyl.\n";
  private static final String MODS_PROSIT_TMT =
      "Mods: TMT (N-term, K), oxidation (M), carbamidomethyl (C).\n"
          + "TMTpro and iTRAQ are sent as TMT, and an N-term without a label is sent with TMT.\n"
          + "Other mods are ignored, and every C is sent as carbamidomethyl.\n";
  private static final String MODS_PROSIT_CIT =
      "Mods: citrullination (R), deamidation (N, Q), oxidation (M), carbamidomethyl (C).\n"
          + "Other mods are ignored, and every C is sent as carbamidomethyl.\n";
  private static final String MODS_PROSIT_PTM =
      "Mods: those in Koina's Prosit PTM table, and other mods of AlphaPeptDeep's modification table\n"
          + "on C, D, H, I, K, L, M, Q, R, S, T, W, Y or the N-term whose Unimod composition Koina can encode:\n"
          + "only H, C, N, O, P, S and Hex, HexNAc, Pent, HexA, NeuAc, NeuGc or Kdn (dHex is not read),\n"
          + "removing no more atoms than the residue's side group or the N-term amine has\n"
          + "(dehydration is refused). Every mod must be in Koina's Unimod list.\n"
          + "One mod per residue; C-term and other mods are ignored. An unmodified C is free Cys.\n";
  private static final String MODS_PROSIT_LAC =
      "Mods: lactylation (K, N-term), oxidation (M), carbamidomethyl (C). Other mods are ignored.\n"
          + "Every C is taken as carbamidomethyl, so peptides with an unmodified C are skipped.\n";
  private static final String MODS_MS2PIP =
      "Mods: oxidation (M), carbamidomethyl (C). Other mods are ignored.\n" + UP_TO_30;
  private static final String MODS_IM2DEEP =
      "Mods: any mod in AlphaPeptDeep's modification table whose composition in Koina's Unimod list\n"
          + "has only C, H, N, O, S and P atoms, and no 13C, 15N, 2H or 18O.\n"
          + MODS_TERMINAL_ON_RESIDUES
          + "Other mods are ignored. Predicts peptides of up to 60 residues.\n";

  /**
   * What each Koina model does with modifications, keyed by the name MSBooster knows it by: every
   * value of {@link #RT_MODELS}, {@link #SPECTRA_MODELS} and {@link #IM_MODELS}. Shown as the
   * tooltip of the model, in the open list and on the combo once chosen. The texts follow the rules
   * MSBooster applies before it sends a peptide to Koina: a mod the model cannot encode is left out
   * of the request (the fragment m/z still account for it), and a peptide the model cannot take is not
   * predicted. They are written by hand, as the GUI does not load MSBooster's code, so a change to
   * those rules in MSBooster is a change here too. Shown as HTML, so no {@code <}, {@code >} or
   * {@code &}.
   */
  public static final Map<String, String> KOINA_MODEL_MODS = orderedMap(
      "Deeplc_hela_hf",
      "Mods: any mod in AlphaPeptDeep's modification table whose composition in Koina's Unimod list\n"
          + "has only C, H, N, O, S and P atoms, 13C, 15N, 2H and 18O included.\n"
          + MODS_TERMINAL_ON_RESIDUES
          + "Other mods are ignored. Predicts peptides of up to 60 characters,\n"
          + "mods written as [UNIMOD:n] included.",
      "AlphaPept_rt_generic", MODS_ALPHAPEPT,
      "Prosit_2019_irt", MODS_PROSIT + UP_TO_30_CHARGE_6,
      "Prosit_2020_irt_TMT", MODS_PROSIT_TMT + UP_TO_30_CHARGE_6,
      "Prosit_2024_irt_cit", MODS_PROSIT_CIT + UP_TO_30_CHARGE_6,
      "Prosit_2025_irt_22PTM", MODS_PROSIT_PTM + UP_TO_30_CHARGE_6,
      "Prosit_2025_irt_lac", MODS_PROSIT_LAC + UP_TO_30_CHARGE_6,
      "Chronologer_RT",
      "Mods: carbamidomethyl and pyro-carbamidomethyl (C), oxidation (M), phospho (S, T, Y),\n"
          + "acetyl (K, N-term), GlyGly (K), methyl and dimethyl (K, R), trimethyl (K),\n"
          + "TMT6plex and TMTzero (K, N-term), pyro-Glu (Q, E). TMTpro and iTRAQ are sent as TMT6plex.\n"
          + "Other mods are ignored, and an unmodified C is free Cys. Predicts peptides of up to 50 residues.",
      "ms2pip_2021_hcd", MODS_MS2PIP,
      "ms2pip_timsTOF2024", MODS_MS2PIP,
      "ms2pip_ttof5600", MODS_MS2PIP,
      "ms2pip_Immuno_HCD", MODS_MS2PIP,
      "ms2pip_CID_TMT",
      "Mods: oxidation (M), carbamidomethyl (C). Other mods, TMT included, are ignored.\n" + UP_TO_30,
      "ms2pip_iTRAQphospho",
      "Mods: oxidation (M), carbamidomethyl (C). Other mods, iTRAQ and phospho included, are ignored.\n"
          + UP_TO_30,
      "AlphaPept_ms2_generic", MODS_ALPHAPEPT,
      "Prosit_2019_intensity", MODS_PROSIT + UP_TO_30_CHARGE_6,
      "Prosit_2023_intensity_timsTOF", MODS_PROSIT + UP_TO_30_CHARGE_6,
      "Prosit_2020_intensity_CID", MODS_PROSIT + UP_TO_30_CHARGE_6,
      "Prosit_2020_intensity_TMT", MODS_PROSIT_TMT + UP_TO_30_CHARGE_6,
      "Prosit_2020_intensity_HCD", MODS_PROSIT + UP_TO_30_CHARGE_6,
      "UniSpec",
      "Mods: acetyl (N-term), carbamidomethyl and pyro-carbamidomethyl (C), oxidation (M),\n"
          + "phospho (S, T, Y), pyro-Glu (Q, E). Other mods are ignored.\n"
          + "Predicts peptides of up to 40 residues, up to charge 5.",
      "Prosit_2024_intensity_cit", MODS_PROSIT_CIT + UP_TO_30_CHARGE_6,
      "Prosit_2025_intensity_MultiFrag", MODS_PROSIT + UP_TO_30_CHARGE_6,
      "Prosit_2025_intensity_22PTM", MODS_PROSIT_PTM + UP_TO_30_CHARGE_6,
      "Prosit_2025_intensity_40PTM", MODS_PROSIT_PTM + UP_TO_30_CHARGE_6,
      "Prosit_2025_intensity_lac", MODS_PROSIT_LAC + UP_TO_30_CHARGE_6,
      "Altimeter_2024_intensities",
      "Mods: oxidation (M), carbamidomethyl (C); pyro-carbamidomethyl C is sent as carbamidomethyl.\n"
          + "Terminal and other mods are ignored, and peptides with an unmodified C are skipped.\n"
          + "Predicts peptides of 6 to 40 residues, up to charge 7.",
      "ms2pip_timsTOF2023", MODS_MS2PIP,
      "AlphaPept_ccs_generic", MODS_ALPHAPEPT,
      "IM2Deep",
      MODS_IM2DEEP + "MSBooster stops on a search with a TMT or iTRAQ label; AlphaPept CCS Generic takes those.");

  /**
   * The candidate texts that differ from {@link #KOINA_MODEL_MODS}, keyed the same way. MSBooster stops
   * on a dropdown's model that cannot encode the search's isobaric label, but leaves such a candidate
   * out of the search for the best model ({@code ModelCollectionDecider}), and stops only when no
   * candidate is left. FragCast takes the label, so a search with FragCast ticked never stops on it.
   */
  static final Map<String, String> CANDIDATE_MODS = Map.of(
      "IM2Deep",
      MODS_IM2DEEP + "A search with a TMT or iTRAQ label leaves it out, and stops if it is the only IM model ticked.");

  /** What the Koina box starts on. */
  static final String DEFAULT_RT_MODEL = "Prosit 2019 iRT";
  static final String DEFAULT_SPECTRA_MODEL = "Prosit 2020 Intensity HCD";
  static final String DEFAULT_IM_MODEL = "IM2Deep";

  /** MSBooster's {@code FragmentationType} values; {@code auto} reads it from the spectra. */
  public static final List<String> FRAGMENTATION_TYPES =
      List.of("auto", "HCD", "CID", "ETD", "UVPD", "ECD", "EID", "ETCID");

  private JPanel pContent;
  private JPanel pCustomModel;
  private JPanel pKoina;
  private static final MigUtils mu = MigUtils.get();
  private UiCheck checkRun;
  private ModelCombo uiComboModel;
  private UiCombo uiComboFragmentationType;
  private UiText uiTextCustomModel;
  private UiText uiTextKoinaUrl;
  private ModelColumn rtColumn;
  private ModelColumn spectraColumn;
  private ModelColumn imColumn;

  public MSBoosterPanel() {
    super();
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

  public void setRunStatus(boolean status) {
    checkRun.setSelected(status);
  }

  /**
   * The Rescoring card: the run check box as its title, "Rescoring (MSBooster)" (until now "Run MSBooster", which its
   * tooltip keeps), with step number 1, then a note and what the check box enables ({@link #pContent}): the model and
   * fragmentation type, and the box of the model chosen, Custom model or Koina, each a group of its own under them.
   */
  @Override
  protected void init() {
    checkRun = new UiCheck("Rescoring (MSBooster)", null, false);
    checkRun.setToolTipText("Run MSBooster");
    checkRun.setName("run-msbooster");
    // "Require ... in PSM validation panel." reads "Requires ... in PSM validation."; the icon keeps today's text
    final Note info = new Note("Rescoring using deep learning prediction. Requires <b>Run Percolator</b> in PSM "
        + "validation.", "Rescoring using deep learning prediction. Require Run Percolator in PSM validation panel.");

    uiComboModel = new ModelCombo(MODELS);
    FormEntry feModel = mu.feb("model", uiComboModel)
        .label("Model")
        .tooltip("What supplies the predicted RT, spectra, and IM.\n"
            + MODEL_FRAGCAST + ": the bundled FragCast model.\n"
            + MODEL_CUSTOM + ": a model you fine-tuned yourself, given below as a single zip file.\n"
            + MODEL_KOINA + ": an RT, MS2, and IM model chosen separately below, each a Koina model,\n"
            + "predicted by a Koina server, which receives the peptide sequences, or the bundled FragCast.\n"
            + "Every model but a Koina one runs on this machine.")
        .create();

    uiComboFragmentationType = createUiCombo(FRAGMENTATION_TYPES);
    FormEntry feFragmentationType = mu.feb("fragmentation-type", uiComboFragmentationType)
        .label("Fragmentation type")
        .tooltip("The fragmentation type of the MS2 spectra. It applies to every model: it decides which\n"
            + "fragment ions are matched, and Koina models predict spectra for it.\n"
            + "auto reads it from the first spectrum's filter string, and falls back to HCD when there is none.")
        .create();

    pCustomModel = createPanelCustomModel();
    pKoina = createPanelKoina();

    final FormGroup models = new FormGroup(2);
    models.row(feModel, feFragmentationType);
    // the box of each model 16 px below, as groups are; a hidden box takes no room, its gap included
    pContent = FormLayouts.stack(models, pCustomModel, pKoina);

    // the note, then what the run check box enables 6 px below it: the note stays enabled, as beside the check box
    final FormGroup block = new FormGroup(1);
    block.span(info);
    block.span(pContent);
    final Card card = new Card(checkRun, 1);
    card.add(block);
    FormLayouts.fill(this, card);
    showModelBox();
  }

  /**
   * The zip a fine-tuned model travels in. One file rather than the separate RT, IM and MS2 ONNX
   * files it holds: MSBooster writes the archive when it fine-tunes and opens it again when it
   * predicts, so the three weights files never have to be tracked, moved or named individually.
   */
  private JPanel createPanelCustomModel() {
    final FormGroup p = new FormGroup("Custom model");

    uiTextCustomModel = FieldWidth.set(new UiText("",
        "path to a zipped model produced by Transfer Learning in the Library Builder tab"), FieldWidth.FILL);
    uiTextCustomModel.setColumns(20);
    FormEntry feCustomModel = mu.feb("custom-model-path", uiTextCustomModel)
        .label("Model file")
        .tooltip("A single zip file holding a fine-tuned model.\n"
            + "Transfer Learning in the Library Builder tab writes one. The zip records\n"
            + "which engine and which base weights it was fine-tuned from, so nothing else has to be\n"
            + "selected here.")
        .create();

    JButton jButtonCustomModel = feCustomModel.browseButton("Browse", "Select the zipped model file", () -> {
      final FileNameExtensionFilter fileNameExtensionFilter = new FileNameExtensionFilter("Model archives", "zip");
      JFileChooser fc = FileChooserUtils.create("Model file", "Select", false, FcMode.FILES_ONLY, true, fileNameExtensionFilter);
      fc.setFileFilter(fileNameExtensionFilter);
      // The home folder for a blank box or a model no longer there.
      FileChooserUtils.setPath(fc, uiTextCustomModel.getNonGhostText(), FileChooserUtils.userHome());
      return fc;
    }, paths -> {
      Path path = paths.get(0); // we only allowed selection of a single file in the file chooser
      uiTextCustomModel.setText(path.toString());
    });

    p.row(feCustomModel, jButtonCustomModel);
    return p;
  }

  /**
   * The server and the three models, each in a column of its own: the model's dropdown, then
   * <b>Find best</b> and the candidates MSBooster tries in its place. The URL starts empty: a Koina
   * model sends peptide sequences off this machine, so the server they go to is one the user names,
   * never a default. Only a Koina model needs it: FragCast, which each dropdown offers too, runs here.
   */
  private JPanel createPanelKoina() {
    final FormGroup p = new FormGroup("Koina");

    final String modelTooltip = "A Koina model is predicted by the Koina server above, which receives the peptide"
        + " sequences;\nFragCast runs on this machine.";
    final String imOnly = "\nUsed only for data that carries ion mobility.";
    final String imModelTooltip = modelTooltip + imOnly;

    uiTextKoinaUrl = FieldWidth.set(new UiText("", "put your Koina server URL"), FieldWidth.FILL);
    uiTextKoinaUrl.setColumns(20);
    FormEntry feKoinaUrl = mu.feb("koina-url", uiTextKoinaUrl)
        .label("Koina server URL")
        .tooltip("The Koina server MSBooster sends the peptide sequences to, for the Koina models chosen below.\n"
            + "Not needed when every model used is FragCast. The public one is " + PUBLIC_KOINA_URL)
        .create();

    JEditorPane note = createClickableHtml("Fill in your Koina server URL to use the models in "
        + "<a href=\"https://koina.wilhelmlab.org/\">Koina</a>. The public one is " + PUBLIC_KOINA_URL);

    rtColumn = createModelColumn("rt", "RT model", "RT", RT_CHOICES, DEFAULT_RT_MODEL, modelTooltip,
        DEFAULT_RT_CANDIDATES, "");
    spectraColumn = createModelColumn("spectra", "MS2 model", "MS2", SPECTRA_CHOICES, DEFAULT_SPECTRA_MODEL,
        modelTooltip, DEFAULT_SPECTRA_CANDIDATES, "");
    imColumn = createModelColumn("im", "IM model (timsTOF only)", "IM", IM_CHOICES, DEFAULT_IM_MODEL,
        imModelTooltip, DEFAULT_IM_CANDIDATES, imOnly);

    p.row(feKoinaUrl);
    p.span(note);
    // the three models side by side, 16 px apart, each column under its label
    final JPanel columns = new JPanel(new MigLayout(new LC().insets("0").gridGapX("para"), new AC(),
        new AC().align("top")));
    columns.setOpaque(false);
    columns.add(rtColumn.panel);
    columns.add(spectraColumn.panel);
    columns.add(imColumn.panel);
    p.span(columns, false);
    return p;
  }

  /**
   * One property's column of the Koina box: its model dropdown, <b>Find best</b>, and the candidates
   * MSBooster tries when that is checked. A checked <b>Find best</b> greys the dropdown out, whose
   * model is then not used, which its tooltip says, and the candidates are live only while it is checked.
   */
  private static final class ModelColumn {

    final JPanel panel;
    final PropertyCombo combo;
    final UiCheck findBest;
    final ModelCandidates candidates;
    final JScrollPane candidatesScroll;
    /** What the dropdown and the candidates offer, as {@link #RT_CHOICES}. */
    final Map<String, String> choices;
    final String defaultModel;

    ModelColumn(JPanel panel, PropertyCombo combo, UiCheck findBest, ModelCandidates candidates,
        JScrollPane candidatesScroll, Map<String, String> choices, String defaultModel) {
      this.panel = panel;
      this.combo = combo;
      this.findBest = findBest;
      this.candidates = candidates;
      this.candidatesScroll = candidatesScroll;
      this.choices = choices;
      this.defaultModel = defaultModel;
    }

    MSBoosterSettings.ModelSearch search() {
      return new MSBoosterSettings.ModelSearch(findBest.isSelected(), candidates.ticked());
    }

    /** MSBooster's name of the model the dropdown shows, or of the default one when it shows none. */
    String model() {
      final String name = choices.get((String) combo.getSelectedItem());
      return name == null ? choices.get(defaultModel) : name;
    }
  }

  /**
   * @param key the stem of the saved names: {@code <key>-model}, {@code find-best-<key>-model} and
   *     {@code <key>-search-models}
   * @param property the property as <b>Find best</b> names it
   * @param models what the dropdown and the candidates offer, as {@link #RT_CHOICES}
   * @param findBestNote appended to the tooltip of <b>Find best</b>
   */
  private static ModelColumn createModelColumn(String key, String label, String property,
      Map<String, String> models, String defaultModel, String modelTooltip, List<String> defaultCandidates,
      String findBestNote) {
    final PropertyCombo combo = new PropertyCombo(models.keySet());
    combo.setSelectedItem(defaultModel);
    final FormEntry feModel = mu.feb(key + "-model", combo)
        .label(label)
        .tooltip(modelTooltip)
        .create();

    final UiCheck findBest = new UiCheck("Find best " + property + " model", null, false);
    findBest.setName("find-best-" + key + "-model");
    findBest.setToolTipText(SwingUtils.makeHtml("MSBooster tries each " + property + " model ticked below on this"
        + " search's PSMs and predicts with the one that fits\nthem best, in place of the model chosen above."
        + " Every Koina model tried receives the peptide sequences;\nFragCast runs on this machine."
        + " A model that cannot encode the search's TMT or iTRAQ label is left out."
        + findBestNote));
    // after the form entry, which sets the combo's tooltip to the shared sentence alone
    showModelMods(combo, models, modelTooltip, findBest);

    final ModelCandidates candidates = new ModelCandidates(models, defaultCandidates,
        MSBoosterPanel::candidateTooltip);
    candidates.setName(key + "-search-models");
    final JScrollPane scroll = new JScrollPane(candidates,
        ScrollPaneConstants.VERTICAL_SCROLLBAR_AS_NEEDED, ScrollPaneConstants.HORIZONTAL_SCROLLBAR_NEVER);
    final int rowHeight = Math.max(1, candidates.rowHeight());
    final Insets insets = scroll.getInsets();
    scroll.setPreferredSize(new Dimension(
        candidates.getPreferredSize().width + scroll.getVerticalScrollBar().getPreferredSize().width
            + insets.left + insets.right,
        rowHeight * Math.min(CANDIDATE_ROWS_SHOWN, candidates.rowCount()) + insets.top + insets.bottom));
    scroll.getVerticalScrollBar().setUnitIncrement(rowHeight);

    // the label over the dropdown, so that the three columns fit side by side in the card
    final JPanel column = new JPanel(new MigLayout(new LC().insets("0").wrapAfter(1).gridGapY("rel"),
        new AC().fill()));
    column.setOpaque(false);
    column.add(feModel.label());
    column.add(feModel.comp);
    column.add(findBest);
    column.add(scroll);
    return new ModelColumn(column, combo, findBest, candidates, scroll, models, defaultModel);
  }

  /** The plain-text tooltip of a candidate, by MSBooster's name. */
  static String candidateTooltip(String model) {
    return CANDIDATE_MODS.getOrDefault(model, choiceTooltip(model));
  }

  /**
   * The plain-text tooltip of a Koina box dropdown entry, by MSBooster's name: {@link #FRAGCAST_TOOLTIP}, or the
   * {@link #KOINA_MODEL_MODS} text of a Koina model. Null for no model.
   */
  static String choiceTooltip(String model) {
    return MODEL_FRAGCAST.equals(model) ? FRAGCAST_TOOLTIP : KOINA_MODEL_MODS.get(model);
  }

  /**
   * Shows what each model of a Koina box combo is ({@link #choiceTooltip}): each entry of the open list
   * carries its own text, and the combo carries the shared sentence followed by the text of the model
   * it shows. That one follows the selection through the action event, which fires for every
   * selection, picked by hand or set by a workflow or the UI cache. While {@code findBest} is checked,
   * the combo, greyed out, first says that its model is not used ({@link #NOT_USED_UNDER_FIND_BEST}),
   * following the check box through its item event, which a workflow or the UI cache fires too. While
   * FragCast cannot be used here ({@link PropertyCombo#fragCastProblem()}), its entry greys out and says why.
   */
  private static void showModelMods(PropertyCombo combo, Map<String, String> models, String sharedTooltip,
      UiCheck findBest) {
    combo.setRenderer(new DefaultListCellRenderer() {
      @Override
      public Component getListCellRendererComponent(JList<?> list, Object value, int index, boolean isSelected,
          boolean cellHasFocus) {
        Component c = super.getListCellRendererComponent(list, value, index, isSelected, cellHasFocus);
        final String problem = combo.fragCastProblem();
        if (problem != null && MODEL_FRAGCAST.equals(value)) {
          // After super, which enables every entry with the list; the value the combo shows (index -1) stays so.
          if (index >= 0) {
            c.setEnabled(false);
          }
          setToolTipText(EngineGate.unavailableTooltip(MODEL_FRAGCAST + ": " + problem));
          return c;
        }
        final String mods = modelMods(models, value);
        setToolTipText(mods == null ? null : SwingUtils.makeHtml(mods));
        return c;
      }
    });
    final Runnable showSelected = () -> {
      final String selection = selectionTooltip(sharedTooltip, models, combo.getSelectedItem());
      combo.setToolTipText(SwingUtils.makeHtml(
          findBest.isSelected() ? NOT_USED_UNDER_FIND_BEST + "\n" + selection : selection));
    };
    combo.addActionListener(e -> showSelected.run());
    findBest.addItemListener(e -> showSelected.run());
    showSelected.run();
  }

  /** The tooltip of a Koina box combo showing the entry {@code shown}, as plain text with line breaks. */
  private static String selectionTooltip(String sharedTooltip, Map<String, String> models, Object shown) {
    final String mods = modelMods(models, shown);
    return mods == null ? sharedTooltip : sharedTooltip + "\n" + mods;
  }

  /** The {@link #choiceTooltip} text of the model a combo entry names, or null for no model. */
  private static String modelMods(Map<String, String> models, Object shown) {
    final String name = shown == null ? null : models.get(shown.toString());
    return name == null ? null : choiceTooltip(name);
  }

  public boolean isRun() {
    return SwingUtils.isEnabledAndChecked(checkRun);
  }

  /**
   * The selected dropdown entry, which is the MSBooster model name for FragCast only. It is what the
   * dropdown shows, also while a request for {@link #REMOVED_MODEL_DIANN} is kept. Callers needing
   * names MSBooster understands, or the model the run is asked for, read {@link #settings()}.
   */
  public String model() {
    final Object selected = uiComboModel.getSelectedItem();
    return selected == null ? MODEL_FRAGCAST : (String) selected;
  }

  public boolean isCustomModel() {
    return MODEL_CUSTOM.equals(model());
  }

  public String customModelPath() {
    return uiTextCustomModel.getNonGhostText().trim();
  }

  /**
   * Everything the run needs from this panel; see {@link MSBoosterSettings}. The model is
   * {@link #REMOVED_MODEL_DIANN} while a workflow's or the UI cache's request for it is kept, so the
   * run can refuse it, and the dropdown entry otherwise.
   */
  public MSBoosterSettings settings() {
    final Object fragmentationType = uiComboFragmentationType.getSelectedItem();
    return new MSBoosterSettings(
        uiComboModel.isDiannRequested() ? REMOVED_MODEL_DIANN : model(),
        customModelPath(),
        uiTextKoinaUrl.getNonGhostText().trim(),
        rtColumn.model(),
        spectraColumn.model(),
        imColumn.model(),
        rtColumn.search(),
        spectraColumn.search(),
        imColumn.search(),
        fragmentationType == null ? FRAGMENTATION_TYPES.get(0) : (String) fragmentationType);
  }

  @Override
  public void initMore() {
    super.initMore();
    uiComboModel.addItemListener(e -> updateModelEnablement());
    for (ModelColumn column : List.of(rtColumn, spectraColumn, imColumn)) {
      column.findBest.addItemListener(e -> updateModelEnablement());
      if (column.candidates.fragCastBox() != null) {
        column.candidates.fragCastBox().addItemListener(e -> updateModelEnablement());
      }
    }
    SwingUtilities.invokeLater(() -> SwingUtilities.invokeLater(() -> {
      updateEnabledStatus(pContent, checkRun.isSelected());
      updateModelEnablement();
    }));
  }

  /**
   * Each box only means anything to its own dropdown entry, so it is hidden under every other, and
   * greyed out too, so that the enclosing tab's sweep leaves it greyed out. The Custom model box
   * greys out when FragCast, which runs custom models, cannot be used. In the Koina box, a checked
   * <b>Find best</b> greys out its dropdown, and its candidates grey out while it is unchecked.
   */
  private void updateModelEnablement() {
    showModelBox();
    final String model = model();
    final String fragCastProblem = uiComboModel.fragCastProblem();
    updateEnabledStatus(pCustomModel, MODEL_CUSTOM.equals(model) && fragCastProblem == null);
    updateEnabledStatus(pKoina, MODEL_KOINA.equals(model));
    for (ModelColumn column : List.of(rtColumn, spectraColumn, imColumn)) {
      final boolean findBest = column.findBest.isSelected();
      updateEnabledStatus(column.combo, !findBest);
      updateEnabledStatus(column.candidatesScroll, findBest);
      final JCheckBox fragCast = column.candidates.fragCastBox();
      if (fragCast != null) {
        // Greyed out where FragCast cannot be used, but only while unticked: a workflow or the UI
        // cache may tick it there, and the run is then refused until it is unticked by hand.
        updateEnabledStatus(fragCast, fragCastProblem == null || fragCast.isSelected());
      }
    }
  }

  /**
   * Shows the box of the dropdown entry chosen, Custom model or Koina, and hides the other. A hidden
   * box keeps its values, which workflows and the UI cache still save. The model dropdown, each
   * <b>Find best</b> and each FragCast candidate call this when they change ({@link #initMore()}),
   * whether by hand, from a workflow or from the UI cache.
   */
  private void showModelBox() {
    final String model = model();
    FormLayouts.setShown(pCustomModel, MODEL_CUSTOM.equals(model));
    FormLayouts.setShown(pKoina, MODEL_KOINA.equals(model));
  }

  /**
   * Greys out the dropdown entries that run FragCast, {@link #MODEL_FRAGCAST} and {@link #MODEL_CUSTOM},
   * when FragCast cannot be used here; {@link #MODEL_KOINA} stays. An entry that is greyed out cannot
   * be picked by hand, but one a workflow or the UI cache selects stays selected, and a run with
   * MSBooster on is then refused when it starts. In the Koina box, FragCast greys out the same way in each
   * dropdown, and each FragCast candidate while it is unticked.
   */
  @Subscribe(sticky = true, threadMode = ThreadMode.POSTING)
  public void on(NoteConfigFragCast m) {
    // Null-guarded: a sticky note is delivered the moment JPanelBase registers on the bus.
    if (uiComboModel != null) {
      uiComboModel.setFragCastProblem(m.problem());
      for (ModelColumn column : List.of(rtColumn, spectraColumn, imColumn)) {
        column.combo.setFragCastProblem(m.problem());
        column.candidates.setFragCastProblem(m.problem());
      }
      updateModelEnablement();
    }
  }

  /** Whether {@code model}, a dropdown entry, is run by FragCast. */
  static boolean runsFragCast(Object model) {
    return MODEL_FRAGCAST.equals(model) || MODEL_CUSTOM.equals(model);
  }

  /** Whether the run checkbox is checked, whether or not the panel is greyed out. */
  public boolean isRunSelected() {
    return checkRun.isSelected();
  }

  /**
   * The model dropdown. Like any {@link UiCombo}, it loads a name it does not offer as its first
   * entry, so {@link #REMOVED_MODEL_DIANN} shows {@link #MODEL_FRAGCAST}. Unlike the others it keeps
   * the request for DIA-NN: {@link #settings()} hands it to the run, which stops while MSBooster is on
   * ({@code CmdMSBooster.settingsProblem}), and saving the UI cache or a workflow writes DIA-NN again,
   * so a workflow that asked for DIA-NN never turns into one that quietly predicts with FragCast.
   * <p>
   * The request is dropped when a model is picked by hand, re-picking the FragCast already shown
   * included, and when a load names any other model. Every pick, from the popup or the keyboard,
   * goes through {@link #setSelectedItem}, which fires an action event whether or not the selection
   * changed; a load selects through the same method, so the action listener ignores the events
   * {@link #fromString} causes.
   */
  static final class ModelCombo extends UiCombo {

    private boolean loading;
    private boolean diannRequested;
    /** Why FragCast cannot be used, or null when it can or nothing has said yet. */
    private volatile String fragCastProblem;
    private String tooltip;
    private boolean isTooltipKept;

    ModelCombo(List<String> models) {
      setModel(new DefaultComboBoxModel<>(models.toArray(new String[0])));
      addActionListener(e -> {
        if (!loading) {
          diannRequested = false;
        }
      });
      final ListCellRenderer<? super String> renderer = getRenderer();
      setRenderer((list, value, index, isSelected, cellHasFocus) -> {
        final Component c = renderer.getListCellRendererComponent(list, value, index, isSelected, cellHasFocus);
        // Set for every entry and the shown value alike: the renderer hands out one component for all of them.
        c.setEnabled(index < 0 || fragCastProblem == null || !runsFragCast(value));
        return c;
      });
    }

    /** Why FragCast cannot be used, or null when it can or nothing has said yet. */
    String fragCastProblem() {
      return fragCastProblem;
    }

    /** Greys out the entries FragCast runs, and says why in the tooltip, when {@code problem} is not null. */
    void setFragCastProblem(String problem) {
      fragCastProblem = problem;
      SwingUtilities.invokeLater(() -> {
        if (!isTooltipKept) {
          tooltip = getToolTipText();
          isTooltipKept = true;
        }
        setToolTipText(problem == null ? tooltip
            : EngineGate.unavailableTooltip(MODEL_FRAGCAST + " and " + MODEL_CUSTOM + ": " + problem));
        repaint();
      });
    }

    /** A pick by hand of an entry FragCast runs is ignored while FragCast cannot be used; a load is not. */
    @Override
    public void setSelectedItem(Object item) {
      if (!loading && fragCastProblem != null && runsFragCast(item)) {
        return;
      }
      super.setSelectedItem(item);
    }

    /** Whether a load asked for DIA-NN and no model has been picked or loaded since. */
    boolean isDiannRequested() {
      return diannRequested;
    }

    @Override
    public void fromString(String s) {
      loading = true;
      try {
        super.fromString(s);
      } finally {
        loading = false;
      }
      diannRequested = REMOVED_MODEL_DIANN.equals(s);
    }

    @Override
    public String asString() {
      return diannRequested ? REMOVED_MODEL_DIANN : super.asString();
    }
  }

  /**
   * A Koina box dropdown, offering a property's {@link #RT_CHOICES}: FragCast, then the property's Koina models.
   * Like {@link ModelCombo}, a pick by hand of FragCast is ignored while FragCast cannot be used here, and its
   * entry then greys out ({@link #showModelMods}); a load still selects it, and a run that uses it is refused when
   * it starts. Like any {@link UiCombo}, it loads a name it does not offer as its first entry, FragCast.
   */
  static final class PropertyCombo extends UiCombo {

    private boolean loading;
    /** Why FragCast cannot be used, or null when it can or nothing has said yet. */
    private volatile String fragCastProblem;

    PropertyCombo(Collection<String> entries) {
      setModel(new DefaultComboBoxModel<>(entries.toArray(new String[0])));
    }

    /** Why FragCast cannot be used, or null when it can or nothing has said yet. */
    String fragCastProblem() {
      return fragCastProblem;
    }

    /** Greys out the FragCast entry, and says why in its tooltip, when {@code problem} is not null. */
    void setFragCastProblem(String problem) {
      fragCastProblem = problem;
      SwingUtilities.invokeLater(this::repaint);
    }

    /** A pick by hand of FragCast is ignored while FragCast cannot be used; a load is not. */
    @Override
    public void setSelectedItem(Object item) {
      if (!loading && fragCastProblem != null && MODEL_FRAGCAST.equals(item)) {
        return;
      }
      super.setSelectedItem(item);
    }

    @Override
    public void fromString(String s) {
      loading = true;
      try {
        super.fromString(s);
      } finally {
        loading = false;
      }
    }
  }

  /** FragCast, shown and known by the same name, followed by {@code models}. */
  private static Map<String, String> withFragCast(Map<String, String> models) {
    final Map<String, String> map = new LinkedHashMap<>();
    map.put(MODEL_FRAGCAST, MODEL_FRAGCAST);
    map.putAll(models);
    return Collections.unmodifiableMap(map);
  }

  private static Map<String, String> orderedMap(String... keysAndValues) {
    final Map<String, String> map = new LinkedHashMap<>();
    for (int i = 0; i < keysAndValues.length; i += 2) {
      map.put(keysAndValues[i], keysAndValues[i + 1]);
    }
    return Collections.unmodifiableMap(map);
  }
}
