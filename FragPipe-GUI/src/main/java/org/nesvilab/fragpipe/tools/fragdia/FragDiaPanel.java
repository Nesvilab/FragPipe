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

package org.nesvilab.fragpipe.tools.fragdia;

import static org.nesvilab.fragpipe.Version.PROGRAM_TITLE;

import com.formdev.flatlaf.FlatClientProperties;
import java.awt.BorderLayout;
import java.awt.Component;
import java.awt.ItemSelectable;
import java.awt.event.ItemEvent;
import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.Stream;
import javax.swing.ButtonGroup;
import javax.swing.JButton;
import javax.swing.JFileChooser;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JSeparator;
import javax.swing.JSpinner;
import javax.swing.event.DocumentEvent;
import javax.swing.event.DocumentListener;
import javax.swing.filechooser.FileNameExtensionFilter;
import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.ThreadMode;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.cmd.CmdFragDia;
import org.nesvilab.fragpipe.messages.NoteConfigFragDia;
import org.nesvilab.fragpipe.messages.NoteConfigPredictedLibraryDecoys;
import org.nesvilab.fragpipe.tools.DiaQuantification;
import org.nesvilab.fragpipe.tools.EngineGate;
import org.nesvilab.fragpipe.tools.modtag.ModTagButton;
import org.nesvilab.fragpipe.tools.modtag.ModTagTool;
import org.nesvilab.fragpipe.tools.ptmprophetrs.PtmProphetRsPanel;
import org.nesvilab.fragpipe.tools.transferlearning.PredSpecLibPanel;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.*;
import org.nesvilab.utils.swing.FileChooserUtils.FcMode;

/**
 * Panel for the Rust <b>FragDIA</b> DIA search &amp; quantification engine, one of the two
 * engines under {@link DiaQuantification}. Its run control is a radio in that panel's shared
 * group, so selecting it deselects {@link org.nesvilab.fragpipe.tools.diann.DiannPanel}.
 * <p>
 * Only the settings a normal run actually needs are exposed, on top of the inputs FragPipe
 * supplies itself (the spectra, the spectral library, the FASTA, the output folder, the thread
 * count). The digestion rule is not among them: FragDIA reads it from the footer of the Parquet
 * library it searches, where the library builders record the MSFragger tab's rule. The settings
 * come in six groups of the panel's card, in two columns, and a row under them; the card's title
 * row holds the engine radio and, beside it, "Reuse existing precursor.parquet".
 * At the left, the Search group: the spectral library, the two mass tolerances and automatic
 * tolerance, whether the library's own decoys are the FDR null with two-pass library refinement
 * beside it, and the mods affecting cleavage. FragDIA
 * always runs its modification-form check, but under multiplexed DIA, so no setting is offered for
 * it. Nor is one offered for protein inference,
 * which a search always runs; a {@code --protein-inference} in the free-text options replaces
 * FragPipe's, and only so can it be turned off ({@link CmdFragDia#proteinInferenceArgs}). A
 * workflow or UI cache saved with the "Protein inference" box this panel had loads that setting
 * nowhere, cleared or not. Under the Search group, at the bottom of the column, level with the
 * Reports group at the right, the "Multiplexed DIA" group: the light, medium
 * and heavy labels FragDIA quantifies the channels of multiplexed runs by, a preset that fills them,
 * how the channels are normalized and their q-value threshold.
 * At the right, the counterpart of the DIA-NN panel's FragReporter group, in four groups. Quantification:
 * which quantity the combined files hold (the MS1/fragment blend, MS2 or MS1), whether MaxLFQ
 * runs, and whether the quantities are normalized across runs. FDR filters: the six thresholds
 * every report is filtered at. PTM site reporting: the target modifications FragDIA writes site
 * reports for, whose sites it localizes itself, and their localization probability. Reports:
 * whether the decoy matches are reported and whether FragDIA writes the MSstats input from
 * FragPipe's manifest. FragDIA always writes every report level and has no q-value recalculation,
 * so the panel offers neither. "Generate MSstats input" starts cleared
 * and, unlike DIA-NN's box, is offered with every spectral library; it is greyed out while
 * "Multiplexed DIA" is checked, as FragDIA writes no MSstats input for the channels. Under both
 * columns, across the card and under a rule, "Additional command-line options", the free-text
 * options field through which every other FragDIA knob, each with a measured default, is
 * reachable; its label, longer than the others, has a column of its own.
 * <p>
 * "Reuse existing precursor.parquet" writes the reports again from the {@code precursor.parquet} an
 * earlier run left, with FragDIA's {@code report-from-parquet}; it greys out the Search and
 * "Multiplexed DIA" groups, cross-run normalization and the free-text options, which that mode does
 * not take, and leaves the rest of the right column live. It sits on the title row, in line with the
 * search settings' fields, outside the content the engine radio and {@link EngineGate} grey out, so
 * it follows them on its own ({@link #initMore}).
 * <p>
 * The defaults below match FragDIA's own, and a value control left untouched still emits its
 * flag — harmless, since the value is identical. Two-pass
 * library refinement is the exception: checked, it runs the {@code two-pass} mode, whose search is
 * given the DIA-Lib files too, for Pass 1 only, unless "Multiplexed DIA" is checked, and cleared,
 * it leaves the mode off and the DIA-Lib files out. Two-pass library refinement starts
 * checked, as every built-in workflow but the glyco DIA ones has it, and only a loaded workflow, the UI cache and the
 * user set it, with every spectral library, predicted or empirical: unlike DIA-NN's MBR, it does
 * not follow the Predicted Library step. So it is already
 * checked when FragDIA is turned on after loading a built-in workflow that does not run it.
 * "Use library decoys"
 * follows whether the predicted library keeps decoys, unless a library is named — see
 * {@link #on(NoteConfigPredictedLibraryDecoys)}. Automatic tolerance and "Use library decoys"
 * each emit their flag only when checked. Cross-run
 * normalization is the other way round: cleared, it emits {@code --normalization 0}, and checked,
 * it emits nothing, leaving FragDIA's default level. The "Multiplexed DIA" group emits nothing
 * unless "Multiplexed DIA" is checked; then each channel with labels, the channel normalization
 * with cross-run normalization checked, and the channel q-value threshold unless the run-specific
 * precursor threshold is 1. Its preset is not saved: it fills the three label fields, which are,
 * and shows the preset they hold.
 */
public class FragDiaPanel extends JPanelBase {

  private static final String PREFIX = "fragdia.";
  /**
   * Room between the left column, Search and "Multiplexed DIA", and the right one, Quantification to Reports,
   * 32 px: twice the 16 px between columns.
   */
  private static final String COLUMN_GAP = "32";
  /** The hint under the FDR filters grid, in three short lines, so it does not widen the column. */
  static final String FDR_HINT = "<html>0.01 = 1% FDR; 1 turns a filter off.<br/>"
      + "Run-specific thresholds blank a value in one run;<br/>global thresholds remove the whole row.";
  /**
   * The digits the target modifications field grows to at most: room for three, as in
   * STY:79.96633,K:114.04293,M:15.9949.
   */
  static final int MOD_TAG_MAX_CHARS = 40;
  /** The two protein thresholds' note: what the peptide-centred workflows set them to. */
  private static final String PROTEIN_Q_NOTE = "The immunopeptidomics and peptidomics workflows (Nonspecific-HLA, "
      + "Nonspecific-peptidome) set both protein thresholds to 1, as the peptides are the result there; a "
      + "recommendation, not a requirement.";
  /** The engine radio's label, the title of the FragDIA card. */
  public static final String RUN_LABEL = "FragDIA";
  /** The engine radio's label before it titled the card, the first line of its tooltip. */
  static final String RUN_LABEL_BEFORE = "Run FragDIA";

  private UiRadio checkRun;
  private JPanel pContent;
  // No initializers: JPanelBase's constructor builds the panel and registers it on the bus, which
  // delivers the sticky notes, before field initializers would run and reset these.
  private JPanel pBody;
  private EngineGate gate;
  /**
   * The Search group, which "Reuse existing precursor.parquet" greys out.
   */
  private JPanel pSearch;
  /** The free-text options under both columns, which "Reuse existing precursor.parquet" greys out too. */
  private JPanel pOpts;
  /** The "Multiplexed DIA" settings, which "Reuse existing precursor.parquet" greys out too. */
  private JPanel pPlex;
  /**
   * Holds "Reuse existing precursor.parquet" on the card's title row, on its baseline: the box follows the engine radio
   * and this panel follows {@link EngineGate}, two rules on two components, as {@link #pContent} and {@link #pBody}.
   */
  private JPanel pReuse;

  private UiCheck uiCheckSkipQuant;

  private UiText uiTextLibrary;
  private UiCheck uiCheckLibDecoys;
  private UiCheck uiCheckAutoTol;
  private UiSpinnerDouble uiSpinnerPrecursorTol;
  private UiSpinnerDouble uiSpinnerFragmentTol;
  private UiCheck uiCheckTwoPass;
  private UiCheck uiCheckNormalization;
  private UiText uiTextCmdOpts;
  private UiText uiTextModTag;
  private UiSpinnerDouble uiSpinnerMinSiteProb;
  /** {@code --cleavage-block}: one of {@link PtmProphetRsPanel#CLEAVAGE_BLOCK_MODES}, shown by its label. */
  private UiCombo uiComboCleavageBlock;
  private UiCombo uiComboIntensityMode;
  private UiCheck uiCheckMaxLfq;
  private UiCheck uiCheckReportDecoys;
  private UiCheck uiCheckGenerateMsstats;
  private UiSpinnerDouble uiSpinnerRunPrecursorQ;
  private UiSpinnerDouble uiSpinnerGlobalPrecursorQ;
  private UiSpinnerDouble uiSpinnerRunPeptideQ;
  private UiSpinnerDouble uiSpinnerGlobalPeptideQ;
  private UiSpinnerDouble uiSpinnerRunProteinQ;
  private UiSpinnerDouble uiSpinnerGlobalProteinQ;
  private UiCheck uiCheckRunPlex;
  /** Fills the three label fields; not saved, it shows the preset they hold. */
  private UiCombo uiComboPlexPreset;
  private UiText uiTextLight;
  private UiText uiTextMedium;
  private UiText uiTextHeavy;
  private UiCombo uiComboChannelNormalization;
  private JLabel labelChannelNormalization;
  private UiSpinnerDouble uiSpinnerChannelQ;
  /** The "Multiplexed DIA" group's controls that follow its checkbox, with their labels. */
  private List<Component> plexDependents;
  /** Set while a preset fills the label fields, which then do not pick the preset in turn. */
  private boolean isFillingFromPreset;
  /** Set while the preset combo is set to what the label fields hold, which then fills nothing. */
  private boolean isShowingPreset;

  /** The preset entry that fills nothing, shown when the label fields hold no preset. */
  static final String PRESET_CUSTOM = "Custom";
  /**
   * The multiplexed DIA presets, in the combo's order after {@link #PRESET_CUSTOM}: the Light, Medium
   * and Heavy labels each fills in, as FragDIA takes them, empty for no such channel.
   */
  static final Map<String, List<String>> PLEX_PRESETS;
  static {
    final Map<String, List<String>> presets = new LinkedHashMap<>();
    presets.put("mTRAQ Δ0/4/8",
        List.of("nK140.0949630177", "nK144.1020624177", "nK148.1091618309"));
    presets.put("Dimethyl light/medium/heavy", List.of("nK28.0313", "nK32.056407", "nK36.07567"));
    presets.put("SILAC 2-plex (K8R10)", List.of("K0;R0", "", "K8.014199;R10.008269"));
    presets.put("SILAC 3-plex (K4R6, K8R10)",
        List.of("K0;R0", "K4.025107;R6.020129", "K8.014199;R10.008269"));
    PLEX_PRESETS = Collections.unmodifiableMap(presets);
  }
  /** The channel normalization entries, as the workflow saves them through ui.translations. */
  static final String CHANNEL_NORMALIZATION_CHANNEL = "Channel specific";
  static final String CHANNEL_NORMALIZATION_RUN = "Per file";
  /** The intensity mode entries, as the workflow saves them through ui.translations. */
  static final String INTENSITY_MODE_BLEND = "MS1+MS2 blend";
  static final String INTENSITY_MODE_MS2 = "MS2";
  static final String INTENSITY_MODE_MS1 = "MS1";

  /**
   * @param radioGroup the engine group owned by {@link DiaQuantification}; joining it is what
   *     makes this panel and the DIA-NN panel mutually exclusive.
   */
  public FragDiaPanel(ButtonGroup radioGroup) {
    radioGroup.add(checkRun);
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
   * Adds rules on top of what {@link JPanelBase} already does (pContent follows the engine
   * radio). "Reuse existing precursor.parquet", on the card's title row and so outside pContent,
   * follows the engine radio on its own. The Search and "Multiplexed DIA" groups, the free-text
   * options and cross-run normalization follow "Reuse existing precursor.parquet" the other way
   * round, because {@code report-from-parquet} refuses them; the rest of the right column stays
   * live. No initial sync is needed: each updater applies its rule once at construction, and loading
   * a workflow reaches the boxes through {@code setSelected}, which fires the item event the rule
   * listens to.
   * <p>
   * {@code JPanelWithEnablement} keeps a per-component map rather than a single flag, so the
   * rules compose — re-selecting the engine radio does not resurrect the search settings
   * "Reuse existing precursor.parquet" has switched off. Each component holds one rule, so
   * cross-run normalization's is its own, and the box's {@link EngineGate} rule is on
   * {@link #pReuse}, around it ({@link #on(NoteConfigFragDia)}).
   */
  @Override
  protected void initMore() {
    super.initMore();
    SwingUtils.setEnablementUpdater(this, uiCheckSkipQuant, checkRun);
    SwingUtils.setDisablementUpdater(this, pSearch, uiCheckSkipQuant);
    SwingUtils.setDisablementUpdater(this, pPlex, uiCheckSkipQuant);
    SwingUtils.setDisablementUpdater(this, pOpts, uiCheckSkipQuant);
    SwingUtils.setDisablementUpdater(this, uiCheckNormalization, uiCheckSkipQuant);
  }

  /**
   * Checks "Use library decoys" when the Predicted Library step writes a library with
   * "Keep decoys", and clears it otherwise: that library is what this engine is fed whenever the
   * step is on, and its decoy rows carry FragPipe's decoy tag, which is what the box names to
   * FragDIA.
   * <p>
   * This writes over whatever the workflow file set, but only outside of loading one: the note is
   * posted when the Predicted Library panel's controls change, and on a workflow load those sit on
   * the Library Builder tab, earlier than this panel's ({@code tabPaneFromMap} walks tabs in index
   * order), so the file's {@code fragdia.lib-decoys} is applied afterwards and wins. A headless run,
   * which never touches the controls, is therefore driven by the file alone. A file without that
   * key loads the box at its default, cleared, as it loads every setting it lacks
   * ({@link org.nesvilab.fragpipe.WorkflowDefaults}), so a workflow that relied on "Keep decoys"
   * alone no longer uses the library's decoys. Picking the Screened PredLib posts the note again
   * even when "Keep decoys" was checked already, so that pick checks this box whatever it had been
   * set to by hand.
   * <p>
   * While "Spectral library (optional)" names a library, FragDIA searches that file and not the
   * predicted one, so the note leaves the box as it is: turning Predicted Library off, as a run naming
   * a library must, does not clear the box for a library that has its own decoys. Clearing the
   * library by hand sets the box from the note again.
   */
  @Subscribe(sticky = true, threadMode = ThreadMode.POSTING)
  public void on(NoteConfigPredictedLibraryDecoys m) {
    // Null-guarded: a sticky note is delivered the moment `super.initMore()` registers on the bus,
    // so this can fire mid-construction.
    if (uiCheckLibDecoys != null && (uiTextLibrary == null || getLibraryPath().isEmpty())) {
      uiCheckLibDecoys.setSelected(m.hasDecoys);
    }
  }

  /**
   * The FragDIA card: the engine radio as its title, "FragDIA" (until now "Run FragDIA", which its tooltip keeps), with
   * "Reuse existing precursor.parquet" beside it, in line with the search settings' fields, then the settings in two
   * columns: Search and "Multiplexed DIA" at the left, Quantification, FDR filters, PTM site reporting and Reports at
   * the right. The radio enables {@link #pContent}, inside {@link #pBody}, which {@link EngineGate} greys out; neither
   * holds the radio, nor the box beside it, which follows both on its own ({@link #initMore}).
   */
  @Override
  protected void init() {
    createRunRadio();
    pContent = createPanelContent();
    // The settings, in a panel of their own that greys out when FragDIA cannot be used.
    pBody = new JPanel(new BorderLayout());
    pBody.setOpaque(false);
    pBody.add(pContent, BorderLayout.CENTER);
    // On the title row, a panel around the box for the EngineGate rule, the box itself holding the radio's; it gives
    // the card the box's baseline, which a plain panel has none of.
    pReuse = new JPanel(new BorderLayout()) {
      @Override
      public int getBaseline(int width, int height) {
        return uiCheckSkipQuant.getBaseline(width, height);
      }

      @Override
      public BaselineResizeBehavior getBaselineResizeBehavior() {
        return uiCheckSkipQuant.getBaselineResizeBehavior();
      }
    };
    pReuse.setOpaque(false);
    pReuse.add(uiCheckSkipQuant, BorderLayout.CENTER);

    final Card card = new Card(checkRun);
    card.titleTrailing(pReuse, uiTextLibrary);
    card.add(pBody);
    FormLayouts.fill(this, card);
    // while FragDIA cannot be used, the radio's tooltip says why, under its label before it titled the card
    gate = new EngineGate(this, checkRun, pBody,
        (tip, problem) -> EngineGate.tooltipWithReason(RUN_LABEL_BEFORE, "Unavailable: " + problem));
  }

  /**
   * Greys the settings out when FragDIA cannot be used here, "Reuse existing precursor.parquet" on
   * the title row with them, and its radio too once DIA-NN is selected ({@link EngineGate}). A run
   * that would start FragDIA is then refused when it starts.
   */
  @Subscribe(sticky = true, threadMode = ThreadMode.POSTING)
  public void on(NoteConfigFragDia m) {
    // Null-guarded for the same mid-construction delivery as above.
    if (gate != null) {
      gate.setProblem(m.problem());
    }
    if (pReuse != null) {
      updateEnabledStatus(pReuse, m.problem() == null);
    }
  }

  /** The engine radio, the title of the FragDIA card. */
  private void createRunRadio() {
    // Selected at construction: FragDIA is the default engine, and DiannPanel's radio starts
    // cleared. A workflow that names neither radio loads this value (WorkflowDefaults.fillMissing),
    // so FragDIA is selected.
    checkRun = new UiRadio(RUN_LABEL, null, true);
    checkRun.setName("run-fragdia");
    checkRun.setToolTipText(SwingUtils.makeHtml(RUN_LABEL_BEFORE + "\n"
        + "Search and quantify DIA data with FragDIA: spectral-library search with automatic "
            + "calibration, target-decoy FDR, two-pass library refinement, protein inference, PTM site "
            + "localization, and quantification across runs."));
  }

  private JPanel createPanelContent() {
    uiCheckSkipQuant = UiUtils.createUiCheck(
        "Reuse existing precursor.parquet (skip search and quantification)", false);
    // On the card's title row (init()), not in a group: the FormEntry names the box and gives its tooltip.
    new FormEntry("skip-quant", "Reuse existing precursor.parquet", uiCheckSkipQuant,
        "Rebuild the reports from the precursor.parquet of an earlier FragDIA run in this output "
            + "folder, without searching again, e.g. to try other FDR or quantification settings.\n"
            + "Settings can change only in the stricter direction: a tighter run-specific precursor "
            + "threshold, fewer target modifications, decoys off. Search settings, normalization and "
            + "additional options stay as they were.\n"
            + "A precursor.parquet from an older FragDIA may be refused. "
            + "(<code>report-from-parquet</code>)");

    uiTextLibrary = FieldWidth.set(UiUtils.uiTextBuilder().create(), FieldWidth.FILL);
    FormEntry feLibrary = new FormEntry("library", "Spectral library (optional)", uiTextLibrary,
        "A spectral library made earlier, to search instead of building one in this run.\n"
        + "Build it once in the Library Builder tab and save it with \""
        + PredSpecLibPanel.NAME_OUTPUT_PATH + "\": a predicted library for each species, enzyme and "
        + "set of modifications, or one predicted with a model fine-tuned on a few of your runs "
        + "(Transfer Learning + Predicted Library), which better matches your instrument and LC "
        + "method. An empirical library from an earlier run works too. Both Browse buttons start in "
        + "your home folder.\n"
        + "The search uses the library's own enzyme and modifications, not the MSFragger tab's. If "
        + "the library was saved with \"Keep decoys\", check \"Use library decoys\".\n"
        + "Leave blank when this run builds the library (Library Builder steps on); when you name a "
        + "library here, turn those steps off. (<code>--spectral-library</code>)");
    JButton btnLibrary = feLibrary.browseButton("Browse", "Select library file", () -> {
      final FileNameExtensionFilter filter = new FileNameExtensionFilter("Library files", "tsv", "parquet", "txt");
      JFileChooser fc = FileChooserUtils.create("Library file", "Select", false, FcMode.FILES_ONLY, true, filter);
      fc.setFileFilter(filter);
      // The home folder for a blank box or a library no longer there.
      FileChooserUtils.setPath(fc, uiTextLibrary.getNonGhostText(), FileChooserUtils.userHome());
      return fc;
    }, paths -> paths.stream().findFirst().ifPresent(path -> uiTextLibrary.setText(path.toString())));
    // While a library is named, Predicted Library's "Keep decoys" does not set "Use library decoys"
    // (on(NoteConfigPredictedLibraryDecoys)), so clearing the box by hand sets it from Predicted Library
    // again. Only an edit by hand: a workflow load sets the box and "Use library decoys" in no fixed
    // order, and the file's value must win.
    SwingUtils.addOnFocusLostAndContentChanged(uiTextLibrary, (before, after) -> {
      if (before != null && !before.trim().isEmpty() && getLibraryPath().isEmpty()) {
        final NoteConfigPredictedLibraryDecoys note = Bus.getStickyEvent(NoteConfigPredictedLibraryDecoys.class);
        if (note != null) {
          uiCheckLibDecoys.setSelected(note.hasDecoys);
        }
      }
    });

    uiCheckLibDecoys = UiUtils.createUiCheck("Use library decoys", false);
    FormEntry feLibDecoys = new FormEntry("lib-decoys", "Use library decoys", uiCheckLibDecoys,
        "Use the decoys already in the spectral library for FDR, instead of decoys FragDIA makes.\n"
            + "An entry is a decoy when all its proteins start with the decoy tag from the Database tab "
            + "(e.g. rev_); decoys tagged any other way are counted as targets, making the FDR too "
            + "optimistic. A Decoy column, if present, decides instead.\n"
            + "Set automatically from \"Keep decoys\" in Predicted Library; for a library named in "
            + "\"Spectral library (optional)\", set it yourself.\n"
            + "With two-pass library refinement, the library decoys that pass the first pass stay in "
            + "the refined library, FragDIA adds its own, and the second-pass FDR uses both.\n"
            + "Not with \"Multiplexed DIA\" and the predicted library, whose decoys are labelled as "
            + "several channels, which FragDIA refuses: uncheck \"Keep decoys\" in Predicted Library "
            + "instead. "
            + "(<code>--lib-decoys</code>)");

    uiCheckAutoTol = UiUtils.createUiCheck("Automatic mass tolerance", true);
    FormEntry feAutoTol = new FormEntry("auto-tol", "Automatic mass tolerance", uiCheckAutoTol,
        "Let FragDIA measure the mass errors and set the precursor and fragment tolerances itself, "
            + "never wider than the two values.\n"
            + "Clear it to use the two values as they are. (<code>--auto-tol</code>)");

    // FragDIA validates both tolerances at > 0 and <= 200 ppm, so the spinners cannot offer
    // a value it would reject.
    uiSpinnerPrecursorTol = UiUtils.spinnerDouble(10, 0.1, 200, 1).setCols(5).setFormat("#.##").create();
    FormEntry fePrecursorTol = mu.feb("precursor-tol", uiSpinnerPrecursorTol).label("Precursor tolerance (ppm)")
        .tooltip(SwingUtils.makeHtml(
            "The precursor mass tolerance. With automatic tolerance on, it is the starting and "
                + "maximum value: FragDIA narrows it after calibration but never widens it. Widen it "
                + "for poorly calibrated data. With automatic tolerance off, it is the tolerance used.\n"
                + "On timsTOF data, FragDIA's own default is 20 ppm (30 for fragments); this field "
                + "starts at 10. (<code>--ms1-tol</code>)")).create();

    uiSpinnerFragmentTol = UiUtils.spinnerDouble(20, 0.1, 200, 1).setCols(5).setFormat("#.##").create();
    FormEntry feFragmentTol = mu.feb("fragment-tol", uiSpinnerFragmentTol).label("Fragment tolerance (ppm)")
        .tooltip(SwingUtils.makeHtml(
            "The fragment mass tolerance, with the same two roles as the precursor tolerance.\n"
                + "On timsTOF data, FragDIA's own default is 30 ppm; this field starts at 20. "
                + "(<code>--ms2-tol</code>)")).create();

    uiCheckTwoPass = UiUtils.createUiCheck("Two-pass library refinement", true);
    FormEntry feTwoPass = new FormEntry("two-pass", "Two-pass library refinement", uiCheckTwoPass,
        "Two-pass library refinement searches the runs twice; it is on in every built-in workflow but the glyco DIA ones.\n"
            + "The first pass searches all runs against the spectral library and keeps the precursors "
            + "it finds as a smaller, experiment-specific library (pass_2_library.tsv), with retention "
            + "times and ion mobilities observed in your runs. The second pass searches every run "
            + "against this refined library, so a precursor found in some runs can be found in the "
            + "others; each run must still pass its own FDR.\n"
            + "Recommended with any library, empirical included; most important with a predicted "
            + "library (all FASTA-derived or MSFragger-screened peptides), which is large and has "
            + "only predicted retention times.\n"
            + "Needs at least two runs, DIA-Lib runs included (each FAIMS CV and plex channel counts "
            + "as a run). Runs typed DIA-Lib in the Workflow tab (e.g. GPF runs) are searched in the "
            + "first pass only: they help build the refined library and are not searched in the "
            + "second pass, quantified or reported. With this box cleared, FragDIA does not use them.");

    // In the Quantification group, but FragDIA's report-from-parquet refuses --normalization, so
    // "Reuse existing precursor.parquet" greys the box out on its own (initMore()), unlike the rest of
    // the group.
    uiCheckNormalization = UiUtils.createUiCheck("Cross-run normalization", true);
    FormEntry feNormalization = new FormEntry("normalization", "Cross-run normalization",
        uiCheckNormalization,
        "Normalize quantities across runs. Clear it when whole-run differences are real, e.g. a "
            + "two-proteome spike-in benchmark.\n"
            + "With target modifications set, if at least a quarter of the precursors carry one in "
            + "most runs (e.g. phospho-enriched samples), FragDIA normalizes on the modified "
            + "precursors alone. A single run is never normalized.\n"
            + "For other levels (<code>fragdia --help</code>), keep it checked and give "
            + "--normalization in Additional command-line options. (<code>--normalization</code>)");

    // Fills the row, with the button that edits it right after it, but stops at MOD_TAG_MAX_CHARS
    // digits, room for three target modifications, so that it does not stretch across a wide window.
    uiTextModTag = FieldWidth.setMaxChars(
        FieldWidth.set(UiUtils.uiTextBuilder().cols(20).create(), FieldWidth.FILL), MOD_TAG_MAX_CHARS);
    FormEntry feModTag = new FormEntry("mod-tag", "Target modifications", uiTextModTag,
        "Modifications to report at site level, as residues:mass, comma-separated, e.g. "
            + "STY:79.96633 (phospho), K:114.04293 (ubiquitin GG); \"Choose mods...\" picks them from "
            + "the MSFragger tab.\n"
            + "FragDIA localizes the sites itself from the DIA data, with any library (its calls are "
            + "in site_localization.tsv), and builds two reports from the precursors in "
            + "combined_precursor.tsv.\n"
            + "combined_site.tsv: one row per protein site localized at \"Min localization "
            + "probability\" or more, quantified from the precursors localized there; precursors with "
            + "several sites are left out of a site's row when single-site precursors cover it.\n"
            + "combined_multi_site.tsv: one row per peptide's combination of sites, e.g. "
            + "P12345_123_128_2_1_S123 (residues 123–128, 2 modifications, 1 localized: S123); "
            + "precursors with no site localized are kept, in _0 rows.\n"
            + "A precursor is reported as the positional isomer the localization supports, when the "
            + "library holds that isomer. A mass that matches no library modification gets no rows, "
            + "with a warning in log.txt. Leave empty for no site reports. (<code>--mod-tag</code>)");

    uiSpinnerMinSiteProb = UiUtils.spinnerDouble(0.75, 0.01, 1.0, 0.01).setCols(5).setFormat("#.###").create();
    FormEntry feMinSiteProb = mu.feb("min-site-prob", uiSpinnerMinSiteProb).label("Min localization probability")
        .tooltip(SwingUtils.makeHtml(
            "Minimum localization probability for a site to count as localized in the site reports "
                + "(default 0.75). It also decides which positional isomer a precursor is reported as "
                + "when the runs give no consensus.\n"
                + "Probabilities stop at 0.999 when a peptide has more than one possible site, so 1.0 "
                + "keeps only peptides with a single possible site. Used only with target "
                + "modifications. (<code>--min-site-prob</code>)")).create();

    uiComboCleavageBlock = PtmProphetRsPanel.createCleavageBlockCombo();
    FormEntry feCleavageBlock = mu.feb("cleavage-block", uiComboCleavageBlock)
        .label(PtmProphetRsPanel.CLEAVAGE_BLOCK_LABEL)
        .tooltip(SwingUtils.makeHtml(
            "Whether a modification may sit on the residue the enzyme cut at (e.g. a C-terminal K "
                + "in a tryptic peptide), where most modifications would have blocked cleavage.\n"
                + "Block cleavage: never. Block unless confident (default): only on very strong "
                + "evidence. Allow cleavage: the fragments alone decide.\n"
                + "Labels the enzyme still cuts after (TMT, iTRAQ, mTRAQ, SILAC, monomethyl-R) are "
                + "never blocked. A modification with no other possible site stays where it is. "
                + "Affects site localization and the second-pass library. "
                + "(<code>--cleavage-block</code>)")).create();

    uiComboIntensityMode = UiUtils.createUiCombo(
        new String[]{INTENSITY_MODE_BLEND, INTENSITY_MODE_MS2, INTENSITY_MODE_MS1});
    FormEntry feIntensityMode = new FormEntry("intensity-mode", "Intensity mode",
        uiComboIntensityMode,
        "The quantity written to the combined reports and MSstats input.\n"
            + "MS1+MS2 blend (default): MS1 and fragment quantities combined; with fewer than three "
            + "runs or too few usable precursors, the fragment quantity is written instead, without "
            + "a warning.\n"
            + "MS2: fragment quantity. MS1: MS1 isotope peak area. (<code>--intensity-mode</code>)");

    uiCheckMaxLfq = UiUtils.createUiCheck("Use MaxLFQ", true);
    FormEntry feMaxLfq = new FormEntry("maxlfq", "Use MaxLFQ", uiCheckMaxLfq,
        "Fill the MaxLFQ Intensity columns of the peptide, protein, gene and site reports. Cleared, "
            + "those columns stay blank and nothing else changes. Needs at least two runs. "
            + "(<code>--maxlfq</code>)");

    uiCheckReportDecoys = UiUtils.createUiCheck("Include decoys in reports", false);
    FormEntry feReportDecoys = new FormEntry("report-decoys", "Include decoys in reports", uiCheckReportDecoys,
        "Also write decoy matches into precursor.parquet and the combined precursor, peptide, "
            + "protein and gene reports, marked in an Is Decoy column, with rev_ (or the library's "
            + "decoy tag) on their proteins and no intensities.\n"
            + "Decoys pass the same FDR filters as targets; to recompute FDR at other thresholds, set "
            + "those filters to 1. Site reports and MSstats input never include decoys. "
            + "(<code>--include-decoys</code>)");

    uiCheckGenerateMsstats = UiUtils.createUiCheck("Generate MSstats input", false);
    FormEntry feGenerateMsstats = new FormEntry("generate-msstats", "Generate MSstats input",
        uiCheckGenerateMsstats,
        "Write msstats.csv for MSstats: one row per precursor and run reported in "
            + "combined_precursor.tsv, with the same quantity.\n"
            + "Condition and BioReplicate come from the Experiment and Bioreplicate columns in the "
            + "Workflow tab, so every DIA and DIA-Quant file needs an experiment.\n"
            + "With target modifications, also msstats_ptm.csv for MSstatsPTM, with each run's site "
            + "localization. Not available with Multiplexed DIA. (<code>--msstats</code>)");

    uiSpinnerRunPrecursorQ = qSpinner(0.01);
    qEntry("run-precursor-q", "Run-specific precursor", uiSpinnerRunPrecursorQ,
        "Precursor FDR within each run. Filters precursor.parquet, and trims the peptide, protein, "
            + "gene and site reports, which are built from the precursors that pass. Under \"Reuse "
            + "existing precursor.parquet\", it can only be tightened.", "");
    uiSpinnerGlobalPrecursorQ = qSpinner(0.01);
    qEntry("global-precursor-q", "Global precursor", uiSpinnerGlobalPrecursorQ,
        "Precursor FDR across the whole experiment; also trims every other report.", "");
    uiSpinnerRunPeptideQ = qSpinner(0.01);
    qEntry("run-peptide-q", "Run-specific peptide", uiSpinnerRunPeptideQ,
        "Peptide FDR within each run.", "");
    uiSpinnerGlobalPeptideQ = qSpinner(0.01);
    qEntry("global-peptide-q", "Global peptide", uiSpinnerGlobalPeptideQ,
        "Peptide FDR across the whole experiment.", "");
    uiSpinnerRunProteinQ = qSpinner(0.05);
    qEntry("run-protein-q", "Run-specific protein", uiSpinnerRunProteinQ,
        "Protein FDR within each run.", PROTEIN_Q_NOTE);
    uiSpinnerGlobalProteinQ = qSpinner(0.01);
    qEntry("global-protein-q", "Global protein", uiSpinnerGlobalProteinQ,
        "Protein FDR across the whole experiment.", PROTEIN_Q_NOTE);

    uiCheckRunPlex = UiUtils.createUiCheck("Multiplexed DIA", false);
    FormEntry feRunPlex = new FormEntry("run-plex", "Multiplexed DIA", uiCheckRunPlex,
        "Quantify the channels of multiplexed DIA runs: FragDIA searches each run for the "
            + "light, medium and heavy forms of every precursor, named by the labels below "
            + "(<code>--light</code>, <code>--medium</code>, <code>--heavy</code>), and reports each "
            + "channel as a run of its own: &lt;file&gt;@L, &lt;file&gt;@M and &lt;file&gt;@H.\n"
            + "At least two of Light, Medium and Heavy must have labels.\n"
            + "FragDIA searches the library as it is, the one " + PROGRAM_TITLE + " builds or the one "
            + "named in \"Spectral library (optional)\". A library holding the precursors of several "
            + "channels, as the one " + PROGRAM_TITLE + " builds does, is searched once per peptide "
            + "form, the channels' entries of the form merged into one, in every channel at that "
            + "channel's masses. In such a library, precursors with no label are searched in every "
            + "channel but assigned to none, and those that mix channels are dropped, with a warning; "
            + "its own decoys must be labelled as the channel FragDIA searches the library from, so "
            + "\"Use library decoys\" is refused with the predicted library, whose decoys are labelled "
            + "as every channel. An unlabelled library is searched in every channel.\n"
            + "FragDIA localizes the sites of the target modifications in each channel itself, mostly "
            + "at that channel's own masses.\n"
            + "The channels are searched without the modification-form check, which FragDIA does "
            + "not run on them.\n"
            + "Not with GlycoReporter's DIA mode, which does not read channels.\n"
            + "With \"Reuse existing precursor.parquet\", which greys it out, no channel is passed, "
            + "as precursor.parquet keeps the channels of the earlier run; but it still tells "
            + "whether that run was multiplexed DIA, which decides that GlycoReporter's DIA mode is "
            + "refused.");

    uiComboPlexPreset = UiUtils.createUiCombo(Stream.concat(Stream.of(PRESET_CUSTOM),
        PLEX_PRESETS.keySet().stream()).toArray(String[]::new));
    // Not saved, so a workflow carries the labels alone: the combo shows the preset they hold.
    FormEntry fePlexPreset = new FormEntry("plex-preset." + Fragpipe.PROP_NOCACHE, "Preset",
        uiComboPlexPreset,
        "Fill Light, Medium and Heavy with the labels of a common set; you can edit them afterwards. "
            + "Shows Custom when the fields hold anything else.");

    // Lists of site groups: they fill the row.
    uiTextLight = FieldWidth.set(UiUtils.uiTextBuilder().cols(16).create(), FieldWidth.FILL);
    FormEntry feLight = new FormEntry("light", "Light", uiTextLight,
        labelTooltip("light", "--light", "K0;R0", "nK140.0949630177"));
    uiTextMedium = FieldWidth.set(UiUtils.uiTextBuilder().cols(16).create(), FieldWidth.FILL);
    FormEntry feMedium = new FormEntry("medium", "Medium", uiTextMedium,
        labelTooltip("medium", "--medium", "K4.025107;R6.020129", "nK144.1020624177"));
    uiTextHeavy = FieldWidth.set(UiUtils.uiTextBuilder().cols(16).create(), FieldWidth.FILL);
    FormEntry feHeavy = new FormEntry("heavy", "Heavy", uiTextHeavy,
        labelTooltip("heavy", "--heavy", "K8.014199;R10.008269", "nK148.1091618309"));

    uiComboChannelNormalization = UiUtils.createUiCombo(
        new String[]{CHANNEL_NORMALIZATION_CHANNEL, CHANNEL_NORMALIZATION_RUN});
    FormEntry feChannelNormalization = new FormEntry("channel-normalization",
        "Channel normalization", uiComboChannelNormalization,
        "How the channels of multiplexed runs are normalized.\n"
            + CHANNEL_NORMALIZATION_CHANNEL + ": each channel is normalized as a sample of its own, "
            + "so the channels of a file are brought to one level and their ratios pulled toward 1; "
            + "for channels that hold independent samples (e.g. mixed 1:1).\n"
            + CHANNEL_NORMALIZATION_RUN + ": one correction per file, shared by its channels, so the "
            + "ratios between them stay as measured; e.g. for a dilution series or a spike-in.\n"
            + "Needs Cross-run normalization. (<code>--channel-normalization</code>)");
    labelChannelNormalization = feChannelNormalization.label();

    uiSpinnerChannelQ = qSpinner(0.01);
    FormEntry feChannelQ = mu.feb("channel-q", uiSpinnerChannelQ).label("Channel q-value")
        .tooltip(SwingUtils.makeHtml(
            "FDR threshold for calling a precursor present in a given channel; the run-specific "
                + "precursor threshold calls it present in the file, and a reported row must pass "
                + "both.\n"
                + "Set on its own: with the run-specific threshold at 0.05, channels are still held "
                + "to " + uiSpinnerChannelQ.getActualValue() + " unless you change this too. A higher "
                + "value reports more precursors in weak channels, with more of them wrongly placed "
                + "in a channel. Each row's value is in the Channel Q Value column.\n"
                + "Not used when the run-specific threshold is 1. (<code>--channel-q</code>)"))
            .create();

    uiTextCmdOpts = FieldWidth.set(UiUtils.uiTextBuilder().cols(20).text("").create(), FieldWidth.FILL);
    FormEntry feCmdOpts = new FormEntry("cmd-opts", "Additional command-line options", uiTextCmdOpts,
        "Extra FragDIA options, for advanced use (see <code>fragdia --help</code>).\n"
            + "Don't repeat a setting " + PROGRAM_TITLE + " already passes, such as the thresholds, "
            + "tolerances or modifications: with two-pass library refinement FragDIA warns and uses "
            + "your value, and without it FragDIA stops. Threads are set by "
            + "Parallelism in the Workflow tab.\n"
            + "<code>--protein-inference 0</code> keeps the library's own protein groups. Ignored with "
            + "\"Reuse existing precursor.parquet\". The full command is in the log.");

    // The Search group, which "Reuse existing precursor.parquet" greys out: the library, the
    // tolerances with automatic tolerance beside them, the library decoys with two-pass refinement
    // beside them, in line with automatic tolerance, and last the mods affecting cleavage, which
    // FragDIA applies while it searches (report-from-parquet refuses --cleavage-block).
    final FormGroup search = new FormGroup("Search", 2);
    search.row(feLibrary, btnLibrary);
    search.row(fePrecursorTol, FormGroup.NEXT, feAutoTol.comp);
    search.row(feFragmentTol);
    search.row(FormGroup.label(feLibDecoys.comp), FormGroup.NEXT, feTwoPass.comp);
    search.row(feCleavageBlock);
    pSearch = search;

    // The free-text options, untitled, in a row of their own under both columns, which "Reuse
    // existing precursor.parquet" greys out too. Their label, longer than the search settings',
    // has a column of its own, so that it does not push the search settings' fields to the right.
    final FormGroup opts = new FormGroup(1);
    opts.row(feCmdOpts);
    pOpts = opts;

    // "Multiplexed DIA", a search setting too, in a group of its own under the Search group, which
    // "Reuse existing precursor.parquet" greys out as well. Its check box, which the box's rows
    // follow, is the group's title, in place of the box's title "Multiplexed DIA".
    final JLabel labelPlexPreset = fePlexPreset.label();
    final JLabel labelLight = feLight.label();
    final JLabel labelMedium = feMedium.label();
    final JLabel labelHeavy = feHeavy.label();
    final JLabel labelChannelQ = feChannelQ.label();
    // One label column, lined up with the search settings' above it: the channel q-value follows
    // the channel normalization on its row, 16 px after it, so that it opens no second label column,
    // which would push the search settings' check boxes to the right.
    final FormGroup plex = new FormGroup(feRunPlex.comp, 1);
    plex.row(FormGroup.label(labelPlexPreset), fePlexPreset.comp);
    plex.row(FormGroup.label(labelLight), feLight.comp);
    plex.row(FormGroup.label(labelMedium), feMedium.comp);
    plex.row(FormGroup.label(labelHeavy), feHeavy.comp);
    plex.row(FormGroup.label(labelChannelNormalization), feChannelNormalization.comp, labelChannelQ,
        feChannelQ.comp);
    plex.gapBefore(labelChannelQ, "para");
    FormGroup.alignLabels(search, plex);
    pPlex = plex;

    plexDependents = List.of(labelPlexPreset, uiComboPlexPreset, labelLight, uiTextLight,
        labelMedium, uiTextMedium, labelHeavy, uiTextHeavy, labelChannelQ, uiSpinnerChannelQ);

    uiComboPlexPreset.addItemListener(e -> {
      if (e.getStateChange() == ItemEvent.SELECTED && !isShowingPreset) {
        fillFromPreset((String) e.getItem());
      }
    });
    final DocumentListener showPreset = new DocumentListener() {
      @Override
      public void insertUpdate(DocumentEvent e) {
        showMatchingPreset();
      }

      @Override
      public void removeUpdate(DocumentEvent e) {
        showMatchingPreset();
      }

      @Override
      public void changedUpdate(DocumentEvent e) {
        showMatchingPreset();
      }
    };
    for (UiText labels : List.of(uiTextLight, uiTextMedium, uiTextHeavy)) {
      labels.getDocument().addDocumentListener(showPreset);
    }

    uiCheckRunPlex.addItemListener(e -> updatePlexDependents());
    uiCheckNormalization.addItemListener(e -> updatePlexDependents());
    updatePlexDependents();

    // The settings FragDIA is given for the reports it writes itself, the counterpart of the DIA-NN
    // panel's FragReporter group, in four groups, their labels in one column. No report levels to
    // pick, since FragDIA writes every level, and no q-value recalculation, which FragDIA has no
    // option for.
    // Quantification: the quantity with MaxLFQ beside it, then cross-run normalization, which
    // "Reuse existing precursor.parquet" greys out on its own (initMore()).
    final FormGroup quant = new FormGroup("Quantification", 2);
    quant.row(feIntensityMode, FormGroup.NEXT, feMaxLfq.comp);
    quant.row(feNormalization.comp);
    // FDR filters: a grid of the run-specific and global thresholds at the precursor, peptide and
    // protein levels, its row labels in the label column under their header, then a hint in a
    // smaller font.
    final FormGroup fdr = new FormGroup("FDR filters", 1);
    fdr.span(new HeaderGrid(new String[] {"Q-value thresholds", "Precursor", "Peptide", "Protein"},
        new Object[] {"Run-specific", uiSpinnerRunPrecursorQ, uiSpinnerRunPeptideQ, uiSpinnerRunProteinQ},
        new Object[] {"Global", uiSpinnerGlobalPrecursorQ, uiSpinnerGlobalPeptideQ, uiSpinnerGlobalProteinQ}),
        false);
    final JLabel fdrHint = HeaderGrid.secondary(FDR_HINT);
    fdrHint.putClientProperty(FlatClientProperties.STYLE_CLASS, "medium");
    fdr.span(fdrHint, false);
    // PTM site reporting: the target modifications, the editor's button right after the field it
    // fills, and their localization probability.
    final FormGroup ptm = new FormGroup("PTM site reporting", 1);
    ptm.row(feModTag, ModTagButton.forField(ModTagTool.FRAGDIA, uiTextModTag));
    ptm.row(feMinSiteProb);
    // Reports: the extra outputs, side by side.
    final FormGroup reports = new FormGroup("Reports", 2);
    reports.row(FormGroup.label(feReportDecoys.comp), FormGroup.NEXT, feGenerateMsstats.comp);
    FormGroup.alignLabels(quant, fdr, ptm, reports);

    // Two columns: Search and "Multiplexed DIA" at the left, which "Reuse existing precursor.parquet"
    // greys out, and the four report groups at the right. The columns are as tall as each other, and
    // the left one's spare height goes above "Multiplexed DIA", which ends level with Reports. Under
    // both, across the card, a rule, then the free-text options.
    final JPanel p = FormLayouts.stack(
        FormLayouts.columns(FormLayouts.stackToBottom(pSearch, pPlex),
            FormLayouts.stack(quant, fdr, ptm, reports), true, COLUMN_GAP),
        new JSeparator(), pOpts);
    updateEnabledStatus(p, true);
    return p;
  }

  /**
   * A q-value threshold starting at FragDIA's default for it; 1 turns the filter off. Shown with two
   * decimals at least, as 0.01 and 1.00, and three at most, as 0.005; saved as before, as 0.01, 1 and
   * 0.005, so that a workflow saved again keeps its lines.
   */
  private static UiSpinnerDouble qSpinner(double fragDiaDefault) {
    final UiSpinnerDouble spinner = UiUtils.spinnerDouble(fragDiaDefault, 0.001, 1.0, 0.01).setCols(5)
        .setFormat("#.###").create();
    if (spinner.getEditor() instanceof JSpinner.NumberEditor) {
      final JSpinner.NumberEditor editor = (JSpinner.NumberEditor) spinner.getEditor();
      editor.getFormat().setMinimumFractionDigits(2);
      editor.getFormat().setMaximumFractionDigits(3);
      editor.getTextField().setValue(spinner.getValue()); // shown again, in the format just set
    }
    return spinner;
  }

  /**
   * Names the spinner of a cell of the FDR filters grid. Its tooltip starts with the threshold's
   * name, {@code label}, which the grid's row and column headers split; then {@code what}, the
   * spinner's starting value as the default (FragDIA's own), {@code note} when not empty, and the
   * FragDIA flag, which is {@code name}.
   */
  private FormEntry qEntry(String name, String label, UiSpinnerDouble spinner, String what, String note) {
    return mu.feb(name, spinner).tooltip(SwingUtils.makeHtml(label + ": " + what
        + " Default " + spinner.getActualValue() + "." + (note.isEmpty() ? "" : "\n" + note)
        + " (<code>--" + name + "</code>)"))
        .create();
  }

  /** The syntax of a channel's labels, with a SILAC and an mTRAQ example of that channel. */
  private static String labelTooltip(String channel, String flag, String silac, String mtraq) {
    return "The labels of the " + channel + " channel (<code>" + flag + "</code>): site groups "
        + "separated by <b>;</b>, each a run of sites followed by the <b>full</b> mass the label "
        + "adds there, not its difference from the light label. Sites are the residues <b>A-Z</b>, "
        + "<b>n</b> for the peptide N-terminus and <b>c</b> for its C-terminus.\n"
        + "E.g. SILAC: <b>" + silac + "</b>; mTRAQ: <b>" + mtraq + "</b>.\n"
        + "SILAC must still write its light channel, as <b>K0;R0</b>, which names the labelled "
        + "residues.\n"
        + "Leave empty for no " + channel + " channel. At least two channels are needed, which "
        + "FragDIA names L, M and H.";
  }

  /**
   * The "Multiplexed DIA" group follows its checkbox: its preset, labels and channel q-value are live
   * only with "Multiplexed DIA" checked, and its channel normalization only with cross-run
   * normalization checked too, as it is not passed without it.
   * "Generate MSstats input" greys out while "Multiplexed DIA" is checked, as FragDIA writes no
   * MSstats input for the channels, and keeps its value: the command asks for none under
   * multiplexed DIA, checked or not ({@link CmdFragDia.Settings#writesMsstats}). They follow the
   * boxes' selection rather than their enablement, as
   * {@link org.nesvilab.fragpipe.tools.diann.DiannPanel}'s plex fields do; "Reuse existing
   * precursor.parquet" greying them out is a rule of its own, which {@code JPanelWithEnablement}'s
   * per-component map composes with these.
   */
  private void updatePlexDependents() {
    // A listener can fire mid-construction, before the box is built.
    if (plexDependents == null) {
      return;
    }
    final boolean plex = uiCheckRunPlex.isSelected();
    for (Component c : plexDependents) {
      updateEnabledStatus(c, plex);
    }
    final boolean channelNormalization = plex && uiCheckNormalization.isSelected();
    updateEnabledStatus(labelChannelNormalization, channelNormalization);
    updateEnabledStatus(uiComboChannelNormalization, channelNormalization);
    updateEnabledStatus(uiCheckGenerateMsstats, !plex);
  }

  /** Fills Light, Medium and Heavy with the preset picked; "Custom" leaves them as they are. */
  private void fillFromPreset(String preset) {
    final List<String> labels = PLEX_PRESETS.get(preset);
    if (labels == null) {
      return;
    }
    isFillingFromPreset = true;
    try {
      uiTextLight.setText(labels.get(0));
      uiTextMedium.setText(labels.get(1));
      uiTextHeavy.setText(labels.get(2));
    } finally {
      isFillingFromPreset = false;
    }
    // Looked at once all three are in: midway, the fields held a mix of the old labels and the new.
    showMatchingPreset();
  }

  /**
   * Shows the preset whose labels the three fields hold, compared trimmed, or "Custom" when they
   * hold none: after an edit by hand, and after a workflow load, which sets the fields one by one.
   */
  private void showMatchingPreset() {
    if (isFillingFromPreset) {
      return;
    }
    final String preset = presetOf(getLight(), getMedium(), getHeavy());
    if (!preset.equals(uiComboPlexPreset.getSelectedItem())) {
      isShowingPreset = true;
      try {
        uiComboPlexPreset.setSelectedItem(preset);
      } finally {
        isShowingPreset = false;
      }
    }
  }

  /** The preset these labels are, or {@link #PRESET_CUSTOM}. */
  static String presetOf(String light, String medium, String heavy) {
    final List<String> labels = List.of(light, medium, heavy);
    return PLEX_PRESETS.entrySet().stream().filter(e -> e.getValue().equals(labels))
        .map(Map.Entry::getKey).findFirst().orElse(PRESET_CUSTOM);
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

  /**
   * User-supplied spectral library, or an empty string to use the library this run builds: the
   * predicted spectral library, in Parquet, when the Predicted Library step is on,
   * otherwise the empirical spectral library in {@code library.parquet}, or a
   * {@code library.tsv} an earlier run left.
   */
  public String getLibraryPath() {
    return uiTextLibrary.getNonGhostText().trim();
  }

  /**
   * Whether to emit {@code --lib-decoys} with FragPipe's decoy tag, making the library's own
   * decoy rows the FDR null.
   *
   * @see #isTwoPass() for why this reads {@code isSelected} rather than the enabled state
   */
  public boolean isLibDecoys() {
    return uiCheckLibDecoys.isSelected();
  }

  /** Whether to emit {@code --auto-tol}, making the two tolerances ceilings rather than final. */
  public boolean isAutoTol() {
    return uiCheckAutoTol.isSelected();
  }

  public double getPrecursorTol() {
    return asSaved(uiSpinnerPrecursorTol, 2);
  }

  public double getFragmentTol() {
    return asSaved(uiSpinnerFragmentTol, 2);
  }

  /**
   * Whether to run FragDIA's {@code two-pass} mode. There is no flag for it: with the box
   * cleared, the {@code two-pass} subcommand is left off the command line entirely. The q-value
   * the two-pass library is formed at is FragDIA's default. It also decides whether the search is
   * given the DIA-Lib files, which multiplexed DIA leaves out too
   * ({@link org.nesvilab.fragpipe.cmd.CmdFragDia.Settings#searchesDiaLib}).
   * <p>
   * Plainly {@code isSelected}, not {@code isEnabledAndChecked} as the run radio uses. The only
   * thing that greys this box is the engine radio, and if that is not selected the panel is never
   * asked to configure a run — so the enabled bit adds no information, while reading it would
   * make the answer depend on an enablement cascade that {@code updateEnabledStatus} defers to
   * the EDT. In headless mode only a {@code Thread.sleep(500)} stands between that cascade and
   * the run, and losing that race here would silently drop two-pass library refinement from a
   * run that asked for it.
   */
  public boolean isTwoPass() {
    return uiCheckTwoPass.isSelected();
  }

  /**
   * Whether FragDIA normalizes the reported quantities across runs at its default level. On emits
   * nothing; off emits {@code --normalization 0}, for raw quantities. A search alone is given it:
   * {@code report-from-parquet} refuses the flag, and its reports keep the normalization of the
   * search that wrote {@code precursor.parquet}.
   *
   * @see #isTwoPass() for why this reads {@code isSelected} rather than the enabled state
   */
  public boolean isNormalization() {
    return uiCheckNormalization.isSelected();
  }

  public String getCmdOpts() {
    return uiTextCmdOpts.getNonGhostText().trim();
  }

  /**
   * Whether to write the reports again from an earlier run's precursor table instead of searching.
   *
   * @see #isTwoPass() for why this reads {@code isSelected} rather than the enabled state
   */
  public boolean isSkipQuant() {
    return uiCheckSkipQuant.isSelected();
  }

  /** The target modifications as typed, trimmed, FragDIA's {@code --mod-tag}; empty for no site reports. */
  public String getModTag() {
    return uiTextModTag.getNonGhostText().trim();
  }

  public double getMinSiteProb() {
    return asSaved(uiSpinnerMinSiteProb, 3);
  }

  /**
   * FragDIA's {@code --cleavage-block}: {@code hard} for "Block cleavage (hard)", {@code soft} for
   * "Block unless confident (soft)", the panel's default and FragDIA's, and {@code off} for
   * "Allow cleavage (off)". A workflow saves the same three words.
   */
  public String getCleavageBlock() {
    return uiComboCleavageBlock.asString();
  }

  /**
   * FragDIA's {@code --intensity-mode}: {@code blend} for "MS1+MS2 blend", the default, {@code ms2}
   * for "MS2" and {@code ms1} for "MS1". A workflow saves the same three words (ui.translations).
   */
  public String getIntensityMode() {
    final Object mode = uiComboIntensityMode.getSelectedItem();
    if (INTENSITY_MODE_MS2.equals(mode)) {
      return CmdFragDia.INTENSITY_MODE_MS2;
    }
    if (INTENSITY_MODE_MS1.equals(mode)) {
      return CmdFragDia.INTENSITY_MODE_MS1;
    }
    return CmdFragDia.INTENSITY_MODE_BLEND;
  }

  /**
   * Whether the decoy matches are reported, emitted as {@code --include-decoys 1} or {@code 0} in
   * a search, which writes them into precursor.parquet and the combined files, and in
   * {@code report-from-parquet}, which writes the combined files again.
   *
   * @see #isTwoPass() for why this reads {@code isSelected} rather than the enabled state
   */
  public boolean isReportDecoys() {
    return uiCheckReportDecoys.isSelected();
  }

  /**
   * Whether to quantify the multiplexed DIA channels, with {@code --light}, {@code --medium} and
   * {@code --heavy}. Read with "Reuse existing
   * precursor.parquet" too, which greys the box out: no channel is passed then, but "Multiplexed DIA"
   * still keeps FragDIA from writing the MSstats input.
   *
   * @see #isTwoPass() for why this reads {@code isSelected} rather than the enabled state
   */
  public boolean isPlex() {
    return uiCheckRunPlex.isSelected();
  }

  /** The light channel's labels as typed, trimmed; empty for no light channel. */
  public String getLight() {
    return uiTextLight.getNonGhostText().trim();
  }

  /** The medium channel's labels as typed, trimmed; empty for no medium channel. */
  public String getMedium() {
    return uiTextMedium.getNonGhostText().trim();
  }

  /** The heavy channel's labels as typed, trimmed; empty for no heavy channel. */
  public String getHeavy() {
    return uiTextHeavy.getNonGhostText().trim();
  }

  /**
   * FragDIA's {@code --channel-normalization}: {@code file} for "Per file", {@code channel}
   * for "Channel specific", the default. A workflow saves the same two words (ui.translations).
   */
  public String getChannelNormalization() {
    return CHANNEL_NORMALIZATION_RUN.equals(uiComboChannelNormalization.getSelectedItem())
        ? CmdFragDia.CHANNEL_NORMALIZATION_FILE : CmdFragDia.CHANNEL_NORMALIZATION_CHANNEL;
  }

  public double getChannelQ() {
    return asSaved(uiSpinnerChannelQ, 3);
  }

  /** Everything a FragDIA command line is built from, read off the panel in one go. */
  public CmdFragDia.Settings getSettings() {
    return new CmdFragDia.Settings(getPrecursorTol(), getFragmentTol(), isAutoTol(), isTwoPass(),
        isLibDecoys(), isNormalization(), getCmdOpts(),
        getModTag(), getMinSiteProb(), getCleavageBlock(), asSaved(uiSpinnerRunPrecursorQ, 3),
        asSaved(uiSpinnerGlobalPrecursorQ, 3), asSaved(uiSpinnerRunPeptideQ, 3),
        asSaved(uiSpinnerGlobalPeptideQ, 3), asSaved(uiSpinnerRunProteinQ, 3),
        asSaved(uiSpinnerGlobalProteinQ, 3), getIntensityMode(), uiCheckMaxLfq.isSelected(),
        isReportDecoys(), uiCheckGenerateMsstats.isSelected(), isPlex(), getLight(), getMedium(),
        getHeavy(), getChannelNormalization(), getChannelQ());
  }

  /**
   * A spinner's value as the workflow saves it and the panel shows it: rounded, half-even as
   * {@code DecimalFormat} rounds, to the decimals of the spinner's format. The model itself can
   * hold more: a typed 0.0015, or the 0.09999999999999999 that stepping up from 0.09 leaves. Sent
   * as is, that value would be recorded in precursor.parquet, and a later "Reuse existing
   * precursor.parquet" run, which passes the saved value, would be refused as looser than it.
   */
  private static double asSaved(UiSpinnerDouble spinner, int decimals) {
    return BigDecimal.valueOf(spinner.getActualValue()).setScale(decimals, RoundingMode.HALF_EVEN)
        .doubleValue();
  }
}
