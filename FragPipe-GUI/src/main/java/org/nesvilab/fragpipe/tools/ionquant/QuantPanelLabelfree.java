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

package org.nesvilab.fragpipe.tools.ionquant;

import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.FragpipeCacheUtils;
import org.nesvilab.fragpipe.messages.MessageIsUmpireRun;
import org.nesvilab.fragpipe.messages.NoteConfigIonQuant;
import org.nesvilab.fragpipe.tabs.TabQuant;
import org.nesvilab.fragpipe.tools.EngineGate;
import org.nesvilab.fragpipe.tools.philosopher.ReportPanel;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Card;
import org.nesvilab.utils.swing.FieldWidth;
import org.nesvilab.utils.swing.FormEntry;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.GroupHeader;
import org.nesvilab.utils.swing.JPanelBase;
import org.nesvilab.utils.swing.UiCheck;
import org.nesvilab.utils.swing.UiCombo;
import org.nesvilab.utils.swing.UiRadio;
import org.nesvilab.utils.swing.UiSpinnerDouble;
import org.nesvilab.utils.swing.UiSpinnerInt;
import org.nesvilab.utils.swing.UiText;
import org.nesvilab.utils.swing.UiUtils;
import java.awt.Component;
import java.awt.ItemSelectable;
import java.awt.event.ItemEvent;
import java.text.DecimalFormat;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import javax.swing.ButtonGroup;
import javax.swing.JLabel;
import javax.swing.JPanel;
import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.ThreadMode;

public class QuantPanelLabelfree extends JPanelBase {
  /** The IonQuant card, which {@link NoteConfigIonQuant} greys out. */
  private JPanel pIonquant;
  /** Around the card: what the run checkbox enables. */
  private JPanel pContent;
  /** The label of the run checkbox, which the Quant tab shows at the top of this step's page. */
  public static final String RUN_LABEL = "Run IonQuant";
  /** The title of the panel's card: the tool. The run checkbox cannot title it, as the Quant tab moves it out. */
  static final String CARD_TITLE = "IonQuant";
  /** What the step does, which the Quant tab shows as the tooltip of this step's sub-tab. */
  public static final String DESCRIPTION =
      "Label-free or MS1-labeling quantification of DDA data from precursor intensities.";
  static final String RUN_TOOLTIP = DESCRIPTION + " " + TabQuant.ONE_STEP_ONLY;
  static final String UNAVAILABLE_WITH_UMPIRE = "Unavailable while DIA-Umpire runs in the DIA Pseudo MS2 tab.";
  private UiCheck checkRun;
  private EngineGate gate;
  private UiRadio uiRadioUseLfq;
  private UiRadio uiRadioUseLabeling;
  private UiText uiTextLight;
  private UiText uiTextMedium;
  private UiText uiTextHeavy;

  @Override
  protected ItemSelectable getRunCheckbox() {
    return checkRun;
  }

  /** The run checkbox, which the Quant tab moves to the top of this step's page, above this panel. */
  public UiCheck getCheckRun() {
    return checkRun;
  }

  @Override
  protected Component getEnablementToggleComponent() {
    return pContent;
  }

  @Override
  protected String getComponentNamePrefix() {
    return null; // 2 different prefixes are used on this panel, so automatic renaming is disabled
  }

  /** Whether MS1 quantification runs: checked, and not ruled out while DIA-Umpire runs. */
  public boolean isRun() {
    return SwingUtils.isEnabledAndChecked(checkRun) && gate.problem() == null;
  }

  /**
   * Whether MS1 quantification is checked and could run. A checked step that is ruled out while DIA-Umpire runs does
   * not count: it is skipped, and the IonQuant it would use greys out with the rest of the panel.
   */
  public boolean isIonQuantChecked() {
    return checkRun.isSelected() && gate.problem() == null;
  }

  /** Whether the IonQuant card is live: not greyed out by an IonQuant the Config tab found not valid. */
  public boolean isIonQuantEnabled() {
    return checkRun.isEnabled() && pIonquant.isEnabled();
  }

  public boolean isRunIonQuant() {
    return isRun() && pIonquant.isEnabled();
  }

  /**
   * The light, medium and heavy labels IonQuant is given (--light, --medium, --heavy) while Labeling is selected, each
   * as typed, e.g. K8.014199;R10.008269, the blank ones left out; none while LFQ is.
   */
  public List<String> getLabels() {
    final List<String> labels = new ArrayList<>();
    if (uiRadioUseLabeling.isSelected()) {
      for (UiText text : List.of(uiTextLight, uiTextMedium, uiTextHeavy)) {
        final String label = text.getNonGhostText().trim();
        if (!label.isEmpty()) {
          labels.add(label);
        }
      }
    }
    return labels;
  }

  @Subscribe(sticky = true, threadMode = ThreadMode.MAIN_ORDERED)
  public void on(NoteConfigIonQuant m) {
    updateEnabledStatus(pIonquant, m.isValid());
  }

  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageIsUmpireRun m) {
    gate.setProblem(m.isEnabled ? UNAVAILABLE_WITH_UMPIRE : null);
  }

  public Map<String, String> toMap() {
    Map<String, String> map = SwingUtils
        .valuesGet(this, (name) -> !name.startsWith("Spinner.formattedTextField"));
    Map<String, String> remapped = FragpipeCacheUtils.translateValuesFromUi(map);
    return remapped;
  }

  /**
   * The panel: the run check box, then the IonQuant card, titled "IonQuant", with Basic options and Advanced options
   * as groups. The Quant tab moves the run check box to a bar of its own above this panel, which leaves the card alone
   * in it. The check box enables {@link #pContent}, which holds the card; {@link NoteConfigIonQuant} greys out
   * {@link #pIonquant}, the card; {@link EngineGate} greys out the whole panel.
   */
  @Override
  protected void init() {
    // No title: the Quant tab's sub-tab names the panel.
    checkRun = new UiCheck(RUN_LABEL, null, false);
    checkRun.setName("quantitation.run-label-free-quant");
    checkRun.setToolTipText(RUN_TOOLTIP);

    checkRun.addItemListener(e -> {
      final ReportPanel reportPanel = Fragpipe.getStickyStrict(ReportPanel.class);
      if (isRunIonQuant()) {
        updateEnabledStatus(reportPanel.uiCheckPepSummary, false);
        updateEnabledStatus(reportPanel.uiCheckProtSummary, false);
      } else {
        updateEnabledStatus(reportPanel.uiCheckPepSummary, true);
        updateEnabledStatus(reportPanel.uiCheckProtSummary, true);
      }
    });

    pIonquant = createPanelIonquant();

    // The run checkbox's target, around the card: the card keeps a condition of its own, NoteConfigIonQuant's, so
    // the two do not overwrite each other.
    pContent = new JPanel();
    pContent.setOpaque(false);
    FormLayouts.fill(pContent, pIonquant);
    FormLayouts.fill(this, checkRun, pContent);

    // The whole panel is the body: while DIA-Umpire runs, MS1 quantification cannot run at all.
    gate = new EngineGate(this, checkRun, this, EngineGate::tooltipWithReason);
  }

  /**
   * The IonQuant card, titled "IonQuant", its settings in the order of the panel before the compact layout. Basic
   * options: LFQ beside Labeling, then Common on one row. Advanced options: Feature detection and peak tracing, Match
   * between runs (MBR), Intensity, then Other, each a section of rows of up to three label/control pairs. The user
   * asked for this order. The card is {@link #pIonquant}, which {@link NoteConfigIonQuant} greys out, as it did the
   * panel that held these settings. The card and its two groups are compact ({@link Card#compact}): its many rows sit
   * closer together than on the other pages, which keep their spacing.
   */
  private JPanel createPanelIonquant() {
    UiCombo uiComboPeptideProteinUniqueness = UiUtils.createUiCombo(Arrays.asList("unique+razor", "unique only"));
    FormEntry fePeptideProteinUniqueness = mu.feb(uiComboPeptideProteinUniqueness).name("ionquant.uniqueness").label("Peptide-protein uniqueness").tooltip("Unique only: use peptides that are unique or confidently assigned to a single protein\n Unique+Razor: use 'unique plus razor' approach, with each shared peptide assigned as razor to one protein (as classified by Philosopher and defined in psm.tsv file)\n").create();

    UiCombo uiComboMinIsotopes = UiUtils.createUiCombo(Arrays.asList("1", "2", "3"));
    UiSpinnerInt uiSpinnerMinScans = UiUtils.spinnerInt(3, 1, 10000, 1).setCols(5).create();

    UiSpinnerDouble uiSpinnerMzTol = UiUtils.spinnerDouble(10.0, 1.0, 1000.0, 1.0)
        .setFormat("0.#").setCols(5).create();
    UiSpinnerDouble uiSpinnerRtTol = UiUtils.spinnerDouble(0.4, 0.01, 100.0, 0.1)
        .setFormat("0.0").setCols(5).create();
    UiSpinnerDouble uiSpinnerImTol = UiUtils.spinnerDouble(0.05, 0.001, 0.5, 0.01)
        .setFormat("0.00").setCols(5).create();
    UiText uiTextFormula = FieldWidth.set(UiUtils.uiTextBuilder().cols(90).create(), FieldWidth.FILL);

    UiSpinnerDouble uiSpinnerMbrMinCorr = UiUtils.spinnerDouble(0.0, 0, 1, 0.1)
        .setCols(5).setFormat("#.##").create();
    UiSpinnerDouble uiSpinnerMbrRtTol = UiUtils.spinnerDouble(1.0, 0.01, 100, 0.1)
        .setCols(5).setFormat("#.##").create();
    UiSpinnerDouble uiSpinnerMbrImTol = UiUtils.spinnerDouble(0.05, 0.001, 0.5, 0.001)
        .setCols(5).setFormat("#.###").create();

    UiCombo uiComboIntensityMode = UiUtils.createUiCombo(Arrays.asList("apex", "area", "auto"));
    uiComboIntensityMode.setSelectedItem("auto");

    UiSpinnerDouble uiSpinnerMinFreq = UiUtils.spinnerDouble(0, 0, 1, 0.1)
        .setCols(5).setFormat("#.##").create();
    UiSpinnerInt uiSpinnerTopIons = UiUtils.spinnerInt(0, 0, 10000, 1).setCols(5).create();
    UiSpinnerInt uiSpinnerMaxLfqMinIons = UiUtils.spinnerInt(1, 1, 10000, 1).setCols(5).create();

    UiSpinnerDouble uiSpinnerMbrIonFdr = UiUtils.spinnerDouble(0.01, 0.001, 1.1, 0.01)
        .setCols(5).setFormat("#.###").create();
    UiSpinnerDouble uiSpinnerMbrPepFdr = UiUtils.spinnerDouble(1, 0.001, 1.1, 0.01)
        .setCols(5).setFormat("#.###").create();
    UiSpinnerDouble uiSpinnerMbrProtFdr = UiUtils.spinnerDouble(1, 0.001, 1.1, 0.01)
        .setCols(5).setFormat("#.###").create();

    UiSpinnerInt uiSpinnerMbrTopRuns = UiUtils.spinnerInt(10, 1, Integer.MAX_VALUE, 1).setCols(5).create();
    uiTextLight = FieldWidth.set(UiUtils.uiTextBuilder().cols(40).create(), FieldWidth.FILL);
    uiTextMedium = FieldWidth.set(UiUtils.uiTextBuilder().cols(40).create(), FieldWidth.FILL);
    uiTextHeavy = FieldWidth.set(UiUtils.uiTextBuilder().cols(40).create(), FieldWidth.FILL);
    UiText uiTextExcludemods = FieldWidth.set(UiUtils.uiTextBuilder().cols(90).create(), FieldWidth.FILL);

    FormEntry feMaxLfq = mu.feb("ionquant.maxlfq", UiUtils.createUiCheck("Add MaxLFQ", true)).tooltip("Calculate MaxLFQ intensity. Requires at least 3 experiment+bioreplicate combinations.").create();

    FormEntry feRequant = mu.feb("ionquant.requantify", UiUtils.createUiCheck("Re-quantify", true)).tooltip("Re-quantify unidentified ions in labeling quantification").create();

    FormEntry feMzTol = mu.feb(uiSpinnerMzTol).name("ionquant.mztol").label("m/z tolerance (ppm)").create();
    FormEntry feRtTol = mu.feb(uiSpinnerRtTol).name("ionquant.rttol").label("RT tolerance (minutes)").create();
    FormEntry feImTol = mu.feb(uiSpinnerImTol).name("ionquant.imtol").label("IM tolerance (1/k0)").create();
    FormEntry feFormula = mu.feb(uiTextFormula).name("ionquant.formula").label("Formula (optional)").tooltip("Optional. Chemical compositions of the modifications, used to calculate the theoretical isotope distributions of peptides.\nLeave it empty to estimate the distributions from the peptide mass. Isotope-labeling quantification does not need it.\nIf filled, it must cover every modification in the data, including fixed modifications and labels.\nFormat: <chemical composition>;<chemical composition>;...;<chemical composition>\nExample: C(2)H(2)O;HO(3)P;2H(4)C(2)").create();

    FormEntry feMaxLfqMinIons = mu.feb(uiSpinnerMaxLfqMinIons).name("ionquant.minions").label("MaxLFQ min ions").tooltip("Minimum ions required to quantify a protein. Only used in MaxLFQ intensity.").create();
    FormEntry feTopIons = mu.feb(uiSpinnerTopIons).name("ionquant.tp").label("Top N ions").tooltip("Number of ions to use in quantifying proteins").create();
    FormEntry feMinFreq = mu.feb(uiSpinnerMinFreq).name("ionquant.minfreq").label("Min freq").tooltip("Minimum proportion of experiments in which an ion must be found").create();

    UiCheck uiCheckMbr = UiUtils.createUiCheck("Match between runs (MBR)", true);
    uiCheckMbr.setName("ionquant.mbr");

    FormEntry feMbrMinCorr = mu.feb(uiSpinnerMbrMinCorr).name("ionquant.mbrmincorr").label("MBR min correlation").tooltip("Minimum correlation between two runs").create();
    FormEntry feMbrRtTol = mu.feb(uiSpinnerMbrRtTol).name("ionquant.mbrrttol").label("MBR RT tolerance (minutes)").create();
    FormEntry feMbrImTol = mu.feb(uiSpinnerMbrImTol).name("ionquant.mbrimtol").label("MBR IM tolerance (1/k0)").create();

    FormEntry feMbrIonFdr = mu.feb(uiSpinnerMbrIonFdr).name("ionquant.ionfdr").label("MBR ion FDR").create();
    FormEntry feMbrPepFdr = mu.feb(uiSpinnerMbrPepFdr).name("ionquant.peptidefdr").label("MBR peptide FDR").create();
    FormEntry feMbrProtFdr = mu.feb(uiSpinnerMbrProtFdr).name("ionquant.proteinfdr").label("MBR protein FDR").create();

    FormEntry feMbrTopRuns = mu.feb(uiSpinnerMbrTopRuns).name("ionquant.mbrtoprun").label("MBR top runs").tooltip("Maximum number of donor runs used for a given acceptor run.").create();
    FormEntry feMbrWithinGroup = mu.feb("ionquant.mbrwithingroup", UiUtils.createUiCheck("MBR only within the same Experiment", false)).tooltip("Take the donor runs of each run only from runs with the same Experiment in the Workflow tab.\nLibrary runs still donate to all runs.\nRequires IonQuant 1.12.7+.").create();
    FormEntry feLight = mu.feb(uiTextLight).name("ionquant.light").label("Light").tooltip("String description of mass deltas. A-Z for amino acids, n for N-terminus, c for C-terminus, and * for any amino acids.\nE.g. (1) for SILAC: K0;R0 (2) for dimethyl labeling: Kn28.0313\nOn a residue with a fixed mod, give the whole mass psm.tsv reports, e.g. C521.30742 for the isoTOP-ABPP probe on carbamidomethyl C.").create();
    FormEntry feMedium = mu.feb(uiTextMedium).name("ionquant.medium").label("Medium").tooltip("String description of mass deltas. A-Z for amino acids, n for N-terminus, c for C-terminus, and * for any amino acids.\nE.g. for SILAC: K4.025107;R6.020129").create();
    FormEntry feHeavy = mu.feb(uiTextHeavy).name("ionquant.heavy").label("Heavy").tooltip("String description of mass deltas. A-Z for amino acids, n for N-terminus, c for C-terminus, and * for any amino acids.\nE.g. (1) for SILAC: K8.014199;R10.008269 (2) for dimethyl labeling: Kn36.075670").create();

    FormEntry feNormalize = mu.feb("ionquant.normalization", UiUtils.createUiCheck("Normalize intensity across runs", true)).tooltip("Normalize ion intensities across all runs.").create();
    FormEntry feMinIsotopes = mu.feb(uiComboMinIsotopes).name("ionquant.minisotopes").label("Min isotopes").tooltip("Minimum number of isotopic peaks required for feature detection").create();
    FormEntry feMinScans = mu.feb(uiSpinnerMinScans).name("ionquant.minscans").label("Min scans").tooltip("Minimum scans required for feature detection").create();
    FormEntry feWriteIndex = mu.feb("ionquant.writeindex", UiUtils.createUiCheck("Keep index on disk", false)).tooltip("Keep built index on disk for further usage").create();
    UiSpinnerDouble uiSpinnerMinSiteProb = UiSpinnerDouble.builder(0.75, -1, 1.0, 0.01).setFormat(new DecimalFormat("#.##")).setCols(5).create();
    FormEntry feMinSiteProb = mu.feb(uiSpinnerMinSiteProb).name("ionquant.locprob").label("Min site localization probability").tooltip("Site localization confidence threshold: a site is localized at or above this probability.").create();

    FormEntry feIntensityMode = mu.feb(uiComboIntensityMode).name("ionquant.intensitymode").label("Intensity mode").tooltip("Intensity calculation mode: apex, area, or auto.").create();

    FormEntry feExcludemods = mu.feb(uiTextExcludemods).name("ionquant.excludemods").label("Excluded mods").tooltip("String specifying modifications to be excluded from protein quantification, e.g. M15.9949;STY79.96633").create();

    uiCheckMbr.addItemListener(e -> {
      if (e.getStateChange() == ItemEvent.DESELECTED) {
        updateEnabledStatus(uiSpinnerMbrRtTol, false);
        updateEnabledStatus(uiSpinnerMbrImTol, false);
        updateEnabledStatus(uiSpinnerMbrMinCorr, false);
        updateEnabledStatus(uiSpinnerMbrTopRuns, false);
        updateEnabledStatus(uiSpinnerMbrIonFdr, false);
        updateEnabledStatus(uiSpinnerMbrPepFdr, false);
        updateEnabledStatus(uiSpinnerMbrProtFdr, false);
        updateEnabledStatus(feMbrWithinGroup.comp, false);
      } else {
        updateEnabledStatus(uiSpinnerMbrRtTol, true);
        updateEnabledStatus(uiSpinnerMbrImTol, true);
        updateEnabledStatus(uiSpinnerMbrMinCorr, true);
        updateEnabledStatus(uiSpinnerMbrTopRuns, true);
        updateEnabledStatus(uiSpinnerMbrIonFdr, true);
        updateEnabledStatus(uiSpinnerMbrPepFdr, true);
        updateEnabledStatus(uiSpinnerMbrProtFdr, true);
        updateEnabledStatus(feMbrWithinGroup.comp, true);
      }
    });

    ButtonGroup radioBasicGroup = new ButtonGroup();

    uiRadioUseLfq = new UiRadio("LFQ", null, false);
    radioBasicGroup.add(uiRadioUseLfq);
    FormEntry feRadioLfq = new FormEntry("ionquant.use-lfq", "Not shown", uiRadioUseLfq);

    uiRadioUseLfq.addItemListener(e -> {
      if (e.getStateChange() == ItemEvent.SELECTED) {
        updateEnabledStatus(feRequant.comp, false);
        updateEnabledStatus(uiTextLight, false);
        updateEnabledStatus(uiTextMedium, false);
        updateEnabledStatus(uiTextHeavy, false);
      } else {
        updateEnabledStatus(feRequant.comp, true);
        updateEnabledStatus(uiTextLight, true);
        updateEnabledStatus(uiTextMedium, true);
        updateEnabledStatus(uiTextHeavy, true);
      }
    });

    uiRadioUseLabeling = new UiRadio("Labeling", null, false);
    radioBasicGroup.add(uiRadioUseLabeling);
    FormEntry feRadioLabeling = new FormEntry("ionquant.use-labeling", "Not shown", uiRadioUseLabeling);

    // Basic options, in the order of the panel before the compact layout: LFQ at the left and Labeling at the right,
    // each headed by its radio, 30% and 70% of the width with a vertical rule between them, then Common on one row
    // across both columns, at the controls' own widths: match between runs, the MBR ion FDR, normalization and the
    // uniqueness, 16 px apart.
    final FormGroup basic = new FormGroup("Basic options", 2).compact().pairWidths(3, 7);
    basic.row(uiRadioUseLfq, FormGroup.label(uiRadioUseLabeling), feRequant.comp);
    basic.row(feMaxLfq.comp, feLight);
    basic.row(feMaxLfqMinIons, feMedium);
    basic.row("", feHeavy);
    basic.ruleBefore(1, uiRadioUseLabeling, uiTextHeavy);
    basic.para().span(new GroupHeader("Common"));
    final JLabel labelMbrIonFdr = feMbrIonFdr.label();
    final JLabel labelUniqueness = fePeptideProteinUniqueness.label();
    basic.row(uiCheckMbr, labelMbrIonFdr, feMbrIonFdr.comp, feNormalize.comp, labelUniqueness,
        fePeptideProteinUniqueness.comp);
    basic.gapBefore(labelMbrIonFdr, "para");
    basic.gapBefore(feNormalize.comp, "para");
    basic.gapBefore(labelUniqueness, "para");

    // Advanced options, in the same old order: feature detection and peak tracing, match between runs, intensity,
    // then the other settings, each a section of rows of up to three label/control pairs.
    final FormGroup advanced = new FormGroup("Advanced options", 3).compact();
    advanced.span(new GroupHeader("Feature detection and peak tracing"));
    advanced.row(feMinScans, feMinIsotopes, feIntensityMode);
    advanced.row(feMzTol, feRtTol, feImTol);
    advanced.row(feFormula);
    advanced.para().span(new GroupHeader("Match between runs (MBR)"));
    advanced.row(feMbrRtTol, feMbrImTol, feMbrPepFdr);
    advanced.row(feMbrMinCorr, feMbrTopRuns, feMbrProtFdr);
    advanced.row(feMbrWithinGroup.comp);
    advanced.para().span(new GroupHeader("Intensity"));
    advanced.row(feTopIons, feMinFreq);
    advanced.para().span(new GroupHeader("Other"));
    advanced.row(feExcludemods);
    advanced.row(FormGroup.label(feMinSiteProb, "Min site probability"), feMinSiteProb.comp, FormGroup.NEXT,
        feWriteIndex.comp);

    // One label column down the left of the card: the controls of LFQ and of every advanced section's first pair
    // start at one edge.
    FormGroup.alignLabels(basic, advanced);

    final Card card = new Card(CARD_TITLE).compact();
    card.add(basic);
    card.add(advanced);
    return card;
  }
}
