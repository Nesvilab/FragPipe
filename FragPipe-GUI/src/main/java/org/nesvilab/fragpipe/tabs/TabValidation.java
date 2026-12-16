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

import java.awt.event.ItemEvent;
import java.text.DecimalFormat;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.function.Consumer;
import java.util.function.Supplier;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.tabs.StepFlow.Step;
import org.nesvilab.fragpipe.tools.PSMValidation;
import org.nesvilab.fragpipe.tools.fragspeclib.FragSpecLibPanel;
import org.nesvilab.fragpipe.tools.ionquant.QuantPanelLabelfree;
import org.nesvilab.fragpipe.tools.pepproph.PepProphPanel;
import org.nesvilab.fragpipe.tools.percolator.PercolatorPanel;
import org.nesvilab.fragpipe.tools.ptmprophetrs.PtmProphetRsPanel;
import org.nesvilab.fragpipe.tools.msbooster.MSBoosterPanel;
import org.nesvilab.fragpipe.tools.philosopher.ReportPanel;
import org.nesvilab.fragpipe.tools.protproph.ProtProphPanel;
import org.nesvilab.fragpipe.tools.tmtintegrator.TmtiPanel;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.JPanelWithEnablement;
import org.nesvilab.utils.swing.Note;
import org.nesvilab.utils.swing.UiCheck;
import org.nesvilab.utils.swing.UiCombo;
import org.nesvilab.utils.swing.UiUtils;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.SwingUtilities;
import net.miginfocom.layout.CC;
import net.miginfocom.swing.MigLayout;

/**
 * The Validation tab: a slim bar with "Run validation tools" and, after it, a diagram of the five steps in the order
 * they run ({@link StepFlow}), each lit while it will run; then the Preset row, whose presets set how much the tools
 * filter for a kind of analysis ({@link ValidationPreset}); then one card per tool in two fixed columns, in the same
 * order, which the step numbers on the cards and in the diagram follow: Rescoring (MSBooster) and PSM validation at
 * the left, PTM site localization, Protein inference (ProteinProphet) and FDR filter and report at the right. Each
 * card is its tool's own panel, whose Run check box is the card's title; each column is as tall as its cards, so a
 * card that grows moves only what is under it.
 */
public class TabValidation extends JPanelWithEnablement {

  /** Step 2's label while Percolator is picked. */
  static final String PERCOLATOR = "Percolator";
  /** Step 2's label while PeptideProphet is picked. */
  static final String PEPTIDE_PROPHET = "PeptideProphet";

  private static UiCheck checkRun;
  private MSBoosterPanel panelMSBooster;
  // the panels whose settings a preset sets
  private PepProphPanel pepProph;
  private PercolatorPanel percolator;
  private ProtProphPanel protProph;
  private ReportPanel report;
  /** The Preset combo box: the preset the settings are, or none; picking one applies it. */
  private UiCombo uiComboPreset;
  /** Set while {@link #showPreset} changes the Preset combo box, which then applies nothing. */
  private boolean isShowingPreset;
  /** Set while a {@link #showPreset} waits to run ({@link #schedulePresetShown}). */
  private boolean isPresetShowPending;
  /** Shows the warnings of a preset just picked ({@link #presetWarnings}), as a message; a test puts its own. */
  Consumer<String> presetWarner = message -> SwingUtils.showWarningDialog(this, message, "Validation preset");

  public TabValidation() {
    init();
  }

  /** The Rescoring (MSBooster) panel, step 1. */
  public MSBoosterPanel getPanelMSBooster() {
    return panelMSBooster;
  }

  public void init() {
    setLayout(FormLayouts.page());

    checkRun = new UiCheck("Run validation tools", null, true);
    checkRun.setName("run-validation-tab");
    checkRun.setToolTipText("Run the validation tools below (rescoring, PSM validation, PTM localization, "
        + "protein inference, reports)");

    PSMValidation psmValidation = new PSMValidation();
    MSBoosterPanel msboosterPanel = new MSBoosterPanel();
    panelMSBooster = msboosterPanel;
    PtmProphetRsPanel panelPtmProphetRs = new PtmProphetRsPanel();
    ProtProphPanel panelProtProph = new ProtProphPanel();
    ReportPanel panelReport = new ReportPanel();
    // the right column's command lines and filter start at one edge, also the one Override defaults shows
    FormGroup.alignLabels(panelPtmProphetRs.form(), panelProtProph.form(), panelReport.form());
    pepProph = psmValidation.getPanelPepProph();
    percolator = psmValidation.getPanelPercolator();
    protProph = panelProtProph;
    report = panelReport;

    final StepFlow flow = createStepFlow(msboosterPanel, psmValidation, panelPtmProphetRs, panelProtProph,
        panelReport);
    final JPanel pTop = FormLayouts.toggleBar(null, checkRun, flow);
    // The diagram's column takes the width left over, so the diagram stays 16 px after the check box; without it the
    // bar would share that width between the two columns.
    ((MigLayout) pTop.getLayout()).setComponentConstraints(flow, new CC().pushX());
    // the Preset row, then the cards, all of which Run validation tools enables; the bar with it stays above them
    final JPanel pContent = FormLayouts.stack(createPresetRow(),
        FormLayouts.columns(FormLayouts.stack(msboosterPanel, psmValidation),
            FormLayouts.stack(panelPtmProphetRs, panelProtProph, panelReport)));

    SwingUtils.setEnablementUpdater(this, pContent, checkRun);

    add(pTop);
    add(pContent);
  }

  /**
   * The Preset row: the Preset combo box, which sets the settings that decide how much the validation tools filter for
   * a kind of analysis ({@link ValidationPreset}), and a note that says so. The combo box shows the preset the
   * settings are, or none, however they change: a workflow loaded, a preset picked, the user's edits. It names no
   * component, so a workflow saves nothing of it, and it greys out with the cards.
   */
  private JPanel createPresetRow() {
    uiComboPreset = UiUtils.createUiCombo(ValidationPreset.labels());
    final StringBuilder tooltip = new StringBuilder("Sets how much the validation tools filter, for a kind of "
        + "analysis:\n");
    for (ValidationPreset p : ValidationPreset.values()) {
      tooltip.append("- ").append(p.label).append(": ").append(p.description).append('\n');
    }
    tooltip.append("A preset sets only the FDR row and 'Do not use ProteinProphet file' of 'FDR filter and report', "
        + "and the minimum probabilities of PeptideProphet (--minprob), Percolator (Min probability) and "
        + "ProteinProphet (--minprob).\nNo filtering sets them to 0; the other presets set back to the default a "
        + "minimum probability that is 0 and leave any other as it is.\n"
        + "No filtering also sets the Method of 'FDR filter and report' to Sequential, as 2D filters proteins at 1% "
        + "FDR whatever the protein FDR; the other presets leave the Method as it is.\n"
        + "Everything else stays as it is: the validator picked, the other options, the steps that run.\n"
        + "Blank: the settings are those of no preset.");
    uiComboPreset.setToolTipText(SwingUtils.makeHtml(tooltip.toString()));
    uiComboPreset.addItemListener(e -> {
      if (!isShowingPreset && e.getStateChange() == ItemEvent.SELECTED) {
        final ValidationPreset preset = ValidationPreset.ofLabel(String.valueOf(e.getItem()));
        if (preset != null) {
          applyPreset(preset);
        }
      }
    });
    final JLabel label = new JLabel("Update settings with a Preset");
    label.setLabelFor(uiComboPreset);
    label.setToolTipText(uiComboPreset.getToolTipText());
    // on one line, at a width of its own: filling, a note asks for at most 240 px and wraps there
    final Note note = new Note("Sets the FDR thresholds and minimum probabilities below, and No filtering the method; "
        + "nothing else changes.",
        tooltip.toString(), 520);

    report.addFdrSettingsListener(this::schedulePresetShown);
    pepProph.addCmdOptsListener(this::schedulePresetShown);
    percolator.addMinProbListener(this::schedulePresetShown);
    protProph.addCmdOptsListener(this::schedulePresetShown);
    showPreset();

    final FormGroup row = new FormGroup(1);
    row.row(FormGroup.label(label), uiComboPreset, note);
    return row;
  }

  /** The settings a preset sets, as the panels have them now. */
  private ValidationPreset.Settings presetSettings() {
    return new ValidationPreset.Settings(report.getFdrThresholds(), report.getMethod(), report.isNoProtXml(),
        pepProph.getCmdOpts(),
        percolator.getMinProb(), protProph.getCmdOpts());
  }

  /**
   * Sets the panels to {@code preset}'s settings ({@link ValidationPreset#applyTo}), each only if it changes, then
   * warns of what keeps the preset from doing all it is for with the other settings as they are.
   */
  private void applyPreset(ValidationPreset preset) {
    final ValidationPreset.Settings now = presetSettings();
    final ValidationPreset.Settings next = preset.applyTo(now);
    // the method first: choosing 2D sets the protein FDR, which the thresholds then set
    report.setMethod(next.method());
    report.setFdrThresholds(next.fdr());
    report.setNoProtXml(next.noProtXml());
    if (!next.pepProphOpts().equals(now.pepProphOpts())) {
      pepProph.setCmdOpts(next.pepProphOpts());
    }
    percolator.setMinProb(next.percolatorMinProb());
    if (!next.protProphOpts().equals(now.protProphOpts())) {
      protProph.setCmdOpts(next.protProphOpts());
    }
    final List<String> warnings = presetWarnings(preset);
    if (!warnings.isEmpty()) {
      // after the combo box's list has closed
      SwingUtilities.invokeLater(() -> presetWarner.accept("'" + preset.label + "' is set, but:\n- "
          + String.join("\n- ", warnings)));
    }
  }

  /**
   * What keeps {@code preset} from doing all it is for with the other settings as they are now, one line each; none
   * for nothing. Tools of other tabs that are not there, as in a test, are taken as not run.
   */
  List<String> presetWarnings(ValidationPreset preset) {
    final List<String> warnings = new ArrayList<>();
    if (!report.isRun()) {
      warnings.add("'FDR filter and report' does not run, so the FDR thresholds take effect only once it is checked.");
    }
    if (preset == ValidationPreset.DEFAULT && !protProph.isRun()) {
      warnings.add("'Protein inference (ProteinProphet)' does not run, so there is no protein list for the 1% protein "
          + "FDR, unless the prot.xml files of an earlier run are used.");
    }
    if (preset == ValidationPreset.NO_FILTERING) {
      final FragSpecLibPanel library = Bus.getStickyEvent(FragSpecLibPanel.class);
      if (library != null && library.isRun()) {
        warnings.add("The Empirical Library (" + TabLibraryBuilder.TAB_NAME + " tab) is built from the reported "
            + "PSMs, all of them now: it would hold every PSM, unfiltered.");
      }
      final TmtiPanel tmti = Bus.getStickyEvent(TmtiPanel.class);
      final boolean tmtiRun = tmti != null && tmti.isRun();
      if (tmtiRun) {
        warnings.add("TMT-Integrator (" + TabQuant.TAB_NAME + " tab) still keeps only the PSMs of at least its own Min "
            + "PSM probability, " + new DecimalFormat("0.###").format(tmti.getMinprob()) + ".");
      }
      // Philosopher's multi-experiment report (abacus) runs without IonQuant and without TMT-Integrator's Philosopher
      // intensities, and filters its proteins at a protein FDR of 1% it sets itself (CmdPhilosopherAbacus)
      final QuantPanelLabelfree lfq = Bus.getStickyEvent(QuantPanelLabelfree.class);
      if (report.isRun() && report.isProtSummary() && (lfq == null || !lfq.isRunIonQuant())
          && !(tmtiRun && tmti.getIntensityExtractionTool() == 0)) {
        warnings.add("With more than one experiment, combined_protein.tsv of 'Generate protein-level summary' still "
            + "holds only the proteins at 1% protein FDR: Philosopher's multi-experiment report sets that FDR itself.");
      }
    }
    return warnings;
  }

  /** Shows the preset the settings are once the change under way is done ({@link #showPreset}). */
  private void schedulePresetShown() {
    if (!isPresetShowPending) {
      isPresetShowPending = true;
      SwingUtilities.invokeLater(() -> {
        isPresetShowPending = false;
        showPreset();
      });
    }
  }

  /** Shows in the Preset combo box the preset the settings are, or none, without applying it. */
  private void showPreset() {
    final ValidationPreset match = ValidationPreset.matching(presetSettings());
    final Object shown = uiComboPreset.getSelectedItem();
    if (match == null ? shown == null : match.label.equals(shown)) {
      return;
    }
    isShowingPreset = true;
    try {
      if (match == null) {
        uiComboPreset.setSelectedIndex(-1);
      } else {
        uiComboPreset.setSelectedItem(match.label);
      }
    } finally {
      isShowingPreset = false;
    }
  }

  /**
   * The diagram of the five steps beside Run validation tools: each node lit while its panel's {@code isRun()} is
   * true, so all of them grey while Run validation tools is off, and step 2 naming the validator its radio buttons
   * pick. It follows the Run check boxes, the two radio buttons and Run validation tools.
   */
  private static StepFlow createStepFlow(MSBoosterPanel msbooster, PSMValidation psmValidation,
      PtmProphetRsPanel ptmProphetRs, ProtProphPanel protProph, ReportPanel report) {
    final PepProphPanel pepProph = psmValidation.getPanelPepProph();
    final PercolatorPanel percolator = psmValidation.getPanelPercolator();
    final Supplier<String> validator = () -> percolator.isSelected() ? PERCOLATOR : PEPTIDE_PROPHET;
    final StepFlow flow = new StepFlow(
        Step.of(1, "MSBooster", () -> msbooster.runButton().getText(), msbooster::isRun),
        Step.of(2, validator, Arrays.asList(PERCOLATOR, PEPTIDE_PROPHET),
            () -> psmValidation.runButton().getText() + " (" + validator.get() + ")",
            () -> pepProph.isRun() || percolator.isRun()),
        Step.of(3, "PTMProphet-rs", () -> ptmProphetRs.runButton().getText(), ptmProphetRs::isRun),
        Step.of(4, "ProteinProphet", () -> protProph.runButton().getText(), protProph::isRun),
        Step.of(5, "FDR filter and report", () -> report.runButton().getText(), report::isRun));
    flow.watch(checkRun, msbooster.runButton(), psmValidation.runButton(), pepProph.runButton(),
        percolator.runButton(), ptmProphetRs.runButton(), protProph.runButton(), report.runButton());
    return flow;
  }
}
