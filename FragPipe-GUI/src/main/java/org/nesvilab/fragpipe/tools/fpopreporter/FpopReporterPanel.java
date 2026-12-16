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

package org.nesvilab.fragpipe.tools.fpopreporter;

import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Card;
import org.nesvilab.utils.swing.FieldWidth;
import org.nesvilab.utils.swing.FormEntry;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.JPanelBase;
import org.nesvilab.utils.swing.UiCheck;
import org.nesvilab.utils.swing.UiCombo;
import org.nesvilab.utils.swing.UiSpinnerDouble;
import org.nesvilab.utils.swing.UiSpinnerInt;
import org.nesvilab.utils.swing.UiText;
import org.nesvilab.utils.swing.UiUtils;

import java.awt.Component;
import java.awt.ItemSelectable;
import java.text.DecimalFormat;
import javax.swing.JLabel;
import javax.swing.JPanel;

/**
 * The Special Reports tab's FPOP-Reporter panel: the extent-of-modification (EOM) report generator for FPOP
 * (fast photochemical oxidation of proteins) data. Exposes every FPOP-Reporter command-line option
 * that is a user choice; the paths (result folder, FragDIA precursor table, FASTA, output directory) come from the
 * run instead and are filled in by {@code CmdFpopReporter}.
 *
 * <p>Options that only apply in one mode have a group of their own (a title and a rule) rather than
 * being hidden, since the mode is auto-detected from the enabled quant tools and only resolved when the
 * run starts.
 */
public class FpopReporterPanel extends JPanelBase {

  public static final String PREFIX = "fpopreporter.";

  private JPanel pContent;
  private UiCheck checkRun;
  private UiCombo uiComboMods;
  private UiText uiTextCustomMods;
  private UiSpinnerInt uiSpinnerTopN;
  private UiCombo uiComboChargeStates;
  private UiCombo uiComboReportMetric;
  private UiSpinnerDouble uiSpinnerMinProb;
  private UiSpinnerDouble uiSpinnerMinPurity;
  private UiSpinnerDouble uiSpinnerMinChannelIntensity;
  private UiSpinnerDouble uiSpinnerMinSiteProb;
  private UiCombo uiComboSiteProbRuns;
  private UiSpinnerDouble uiSpinnerSiteProbRunsFraction;
  private UiCombo uiComboUnlocalizedMods;
  private UiText uiTextSampleLabel;
  private UiText uiTextBackgroundLabel;
  private UiText uiTextBackgroundMods;
  private UiText uiTextAdvancedOptions;

  private static final String PROP_run = "run-fpopreporter";
  private static final String PROP_fpop_mods = "fpop_mods";
  private static final String PROP_custom_mods = "custom_mods";
  private static final String PROP_top_n = "top_n";
  private static final String PROP_charge_states = "charge_states";
  private static final String PROP_report_metric = "report_metric";
  private static final String PROP_min_prob = "min_prob";
  private static final String PROP_min_purity = "min_purity";
  private static final String PROP_min_channel_intensity = "min_channel_intensity";
  private static final String PROP_min_site_prob = "min_site_prob";
  private static final String PROP_site_prob_runs = "site_prob_runs";
  private static final String PROP_site_prob_runs_fraction = "site_prob_runs_fraction";
  private static final String PROP_unlocalized_mods = "unlocalized_mods";
  private static final String PROP_sample_label = "sample_label";
  private static final String PROP_background_label = "background_label";
  private static final String PROP_background_mods = "background_mods";
  private static final String PROP_advanced_options = "advanced_options";

  public FpopReporterPanel() {
    super();
  }

  @Override
  protected ItemSelectable getRunCheckbox() {
    return checkRun;
  }

  /** The run checkbox, which the Special Reports tab reads to show this sub-tab after a load that checks it. */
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

  @Override
  public boolean isRun() {
    return SwingUtils.isEnabledAndChecked(checkRun);
  }

  /**
   * One card, titled by the Run check box: "FPOP report generation (FPOP-Reporter)" (until now "Run FPOP-Reporter",
   * the first line of its tooltip, and the box's title "FPOP report generation (using FPOP-Reporter)"). Under it
   * {@link #pContent}, which the check box enables and which does not hold it: the five groups, each a title and a
   * rule, in two columns (General beside Site localization filtering, then LFQ options beside TMT options with
   * Background subtraction under them); then Advanced Options across the card. The groups of the left column share
   * one label column with Advanced Options, and those of the right column another. DIA mode has no options of its
   * own: FragDIA's combined_precursor.tsv holds one intensity per run, already filtered by FragDIA, and DIA-NN's
   * report.tsv is read with FPOP-Reporter's defaults ({@code CmdFpopReporter.DIANN_REPORT}).
   */
  @Override
  protected void init() {
    createCheckRun();

    final FormGroup general = createGroupGeneral();
    final FormGroup site = createGroupSiteLocalization();
    final FormGroup lfq = createGroupLfq();
    final FormGroup tmt = createGroupTmt();
    final FormGroup background = createGroupBackground();

    // Free-form CLI options, appended last so they override every value derived from the controls.
    uiTextAdvancedOptions = FieldWidth.set(UiUtils.uiTextBuilder().ghost("--option value --option2 value2").create(),
        FieldWidth.FILL);
    uiTextAdvancedOptions.setName(PROP_advanced_options);
    uiTextAdvancedOptions.setToolTipText("<html>Additional FPOP-Reporter command-line options, written verbatim after all other options.<br>"
        + "Format: <b>--option value --flag</b> (space-separated, as on the command line).<br>"
        + "Anything set here <b>overrides</b> the corresponding value from the controls above.</html>");

    final FormGroup content = new FormGroup(1);
    content.span(FormLayouts.columns(general, site));
    content.para().span(FormLayouts.columns(lfq, FormLayouts.stack(tmt, background)));
    content.para().row("Advanced Options", uiTextAdvancedOptions);
    FormGroup.alignLabels(general, lfq, content);
    FormGroup.alignLabels(site, tmt, background);
    pContent = content;

    final Card card = new Card(checkRun);
    card.add(pContent);
    FormLayouts.fill(this, card);
  }

  /** The Run check box, the card's title. */
  private void createCheckRun() {
    checkRun = new UiCheck("FPOP report generation (FPOP-Reporter)", null, false);
    checkRun.setName(PROP_run);
    // its text until it titled the card is the tooltip's first line
    checkRun.setToolTipText("<html>Run FPOP-Reporter<br>"
        + "Compute the extent of modification (EOM) of FPOP data after all other quant tools have finished.<br>"
        + "EOM = modified intensity / (modified + unmodified intensity), reported per peptide and per modified protein site.<br>"
        + "Writes <b>fpop_eom_peptides.tsv</b> and <b>fpop_eom_sites.tsv</b> to the <b>fpop-reports</b> folder in the results directory.</html>");
  }

  /** The FPOP labels themselves, and the options that mean the same thing in every mode. */
  private FormGroup createGroupGeneral() {
    // Which modifications count as FPOP labels (--fpop-mods). The two bundled chemistries are named,
    // so the usual cases need no mass list; Custom hands over an arbitrary specification instead.
    uiComboMods = UiUtils.createUiCombo(FpopReporterParams.MODS_OPTIONS);
    FormEntry feMods = mu.feb(PROP_fpop_mods, uiComboMods)
        .label("FPOP modifications")
        .tooltip("<html>Which modifications are treated as FPOP labels &mdash; the numerator of the EOM.<br>"
            + "&nbsp;&nbsp;<b>Hydroxyl radical (OH)</b> &rarr; the mass offsets FragPipe's FPOP.workflow searches<br>"
            + "&nbsp;&nbsp;<b>Trifluoromethyl (TFM)</b> &rarr; +67.98739 on every residue but C and P, +10.965925 on C<br>"
            + "&nbsp;&nbsp;<b>Hydroxyl radical + TFM</b> &rarr; both chemistries at once: each is scored separately against the<br>"
            + "&nbsp;&nbsp;&nbsp;&nbsp;same peptide and site groups and gets its own block of report columns<br>"
            + "&nbsp;&nbsp;<b>Custom</b> &rarr; the specification typed alongside<br>"
            + "Any modification not declared here is a non-FPOP modification: it neither splits a group nor counts as modified.</html>")
        .create();

    uiTextCustomMods = FieldWidth.set(UiUtils.uiTextBuilder().ghost("15.9949@MWYFHILV,-30.0106@DE").create(),
        FieldWidth.FILL);
    FormEntry feCustomMods = mu.feb(PROP_custom_mods, uiTextCustomMods)
        .label("Custom modifications")
        .tooltip("<html>Custom FPOP label specification, used when <b>Custom</b> is selected above. One of:<br>"
            + "&nbsp;&nbsp;an inline list, <b>&lt;mass&gt;@&lt;residues&gt;</b> separated by commas &mdash; e.g. <b>15.9949@MWYFHILV,-30.0106@DE</b><br>"
            + "&nbsp;&nbsp;&nbsp;&nbsp;(<b>@*</b> accepts any residue)<br>"
            + "&nbsp;&nbsp;the path of a file holding one such specification per line<br>"
            + "&nbsp;&nbsp;a bundled chemistry name: <b>hydroxyl-radical</b> or <b>trifluoromethyl</b><br>"
            + "&nbsp;&nbsp;entries of the custom modification syntax FragCast and MSBooster read,"
            + " <b>name@residues,composition,loss_composition,mass</b> &mdash;<br>"
            + "&nbsp;&nbsp;&nbsp;&nbsp;e.g. <b>CF3@*,C(1)F(3),,67.98739</b> (<b>*</b> = all 20 residues); entries with the same"
            + " name make up one chemistry, labelled with the name<br>"
            + "Separate several labelling chemistries with <b>;</b>, optionally naming each with <b>&lt;label&gt;=</b> &mdash;<br>"
            + "e.g. <b>OH=hydroxyl-radical;CF3=67.98739@*</b>. Each is scored separately and gets its own report columns,<br>"
            + "prefixed with its label.</html>")
        .create();

    uiComboReportMetric = UiUtils.createUiCombo(FpopReporterParams.METRIC_OPTIONS);
    FormEntry feReportMetric = mu.feb(PROP_report_metric, uiComboReportMetric)
        .label("Report metric")
        .tooltip("<html>Which ratio the report's quant columns carry:<br>"
            + "&nbsp;&nbsp;<b>Extent of modification (EOM)</b> (default) = modified / (modified + unmodified)<br>"
            + "&nbsp;&nbsp;<b>Proportion unmodified</b> = 1 - EOM<br>"
            + "Only the ratio columns change; the grouping and the intensity/count columns are the same either way.</html>")
        .create();

    // FormEntry.label() mints a new JLabel on every call, so hold the one actually laid out:
    // greying a throw-away copy would leave the visible label looking active.
    final JLabel lblCustomMods = feCustomMods.label();
    final FormGroup g = new FormGroup("General");
    g.row(feMods);
    g.row(FormGroup.label(lblCustomMods), feCustomMods.comp);
    g.row(feReportMetric);

    // Custom modifications only mean something for the Custom preset.
    uiComboMods.addItemListener(e -> updateCustomModsEnablement(lblCustomMods));
    updateCustomModsEnablement(lblCustomMods);
    return g;
  }

  private void updateCustomModsEnablement(JLabel lblCustomMods) {
    boolean custom = FpopReporterParams.MODS_CUSTOM.equals(uiComboMods.getSelectedItem());
    updateEnabledStatus(lblCustomMods, custom);
    updateEnabledStatus(uiTextCustomMods, custom);
  }

  /**
   * Site-localization filtering of the site table (every mode). The threshold gates the other two
   * controls: FPOP-Reporter rejects them without it, since either alone can only mean the user
   * expected a filter that would not have been applied.
   */
  private FormGroup createGroupSiteLocalization() {
    uiSpinnerMinSiteProb = UiSpinnerDouble.builder(0, 0, 1.0, 0.05)
        .setFormat(new DecimalFormat("0.0##")).setCols(5).create();
    FormEntry feMinSiteProb = mu.feb(PROP_min_site_prob, uiSpinnerMinSiteProb)
        .label("Min site probability")
        .tooltip("<html>Minimum modification localization probability for a label to be credited to a site, e.g. 0.75.<br>"
            + "<b>0</b> (default) applies no filtering, and leaves the two controls beside it inactive.<br>"
            + "Affects the <b>site</b> table only: the peptide table does not depend on where a label sits.<br>"
            + "Requires PTMProphet-rs output. In DIA mode, FPOP-Reporter reads it from the psm.tsv of the search that built the empirical spectral library,<br>"
            + "one probability per precursor, so every run of a precursor agrees and <b>Runs must agree</b> makes no difference.</html>")
        .create();

    uiComboSiteProbRuns = UiUtils.createUiCombo(FpopReporterParams.RUNS_OPTIONS);
    FormEntry feSiteProbRuns = mu.feb(PROP_site_prob_runs, uiComboSiteProbRuns)
        .label("Runs must agree")
        .tooltip("<html>How the per-run probabilities of one label combine:<br>"
            + "&nbsp;&nbsp;<b>Any run (best)</b> (default) &rarr; the best run that localized it decides<br>"
            + "&nbsp;&nbsp;<b>All runs</b> &rarr; every run that localized it must pass<br>"
            + "&nbsp;&nbsp;<b>Per-run</b> &rarr; no pooling; each run's own probability decides whether that run's intensity counts<br>"
            + "&nbsp;&nbsp;<b>Fraction of runs</b> &rarr; at least the fraction beside it, of the runs that localized it, must pass</html>")
        .create();

    uiSpinnerSiteProbRunsFraction = UiSpinnerDouble.builder(0.5, 0.01, 1.0, 0.05)
        .setFormat(new DecimalFormat("0.0##")).setCols(5).create();
    FormEntry feSiteProbRunsFraction = mu.feb(PROP_site_prob_runs_fraction, uiSpinnerSiteProbRunsFraction)
        .label("Fraction")
        .tooltip("<html>The proportion of the runs that localized a modification which must meet the threshold,<br>"
            + "used when <b>Fraction of runs</b> is selected beside it.</html>")
        .create();

    uiComboUnlocalizedMods = UiUtils.createUiCombo(FpopReporterParams.UNLOCALIZED_OPTIONS);
    FormEntry feUnlocalizedMods = mu.feb(PROP_unlocalized_mods, uiComboUnlocalizedMods)
        .label("Unlocalized modifications")
        .tooltip("<html>What to do with a label no run localized:<br>"
            + "&nbsp;&nbsp;<b>Include</b> (default) &rarr; report it, so an unlocalized search reports what it always did<br>"
            + "&nbsp;&nbsp;<b>Exclude</b> &rarr; drop it, since absent evidence cannot meet the threshold</html>")
        .create();

    // Hold the laid-out labels: FormEntry.label() returns a fresh JLabel each call, so greying the
    // return value of a second call would leave the visible label looking active.
    final JLabel lblSiteProbRuns = feSiteProbRuns.label();
    final JLabel lblSiteProbRunsFraction = feSiteProbRunsFraction.label();
    final JLabel lblUnlocalizedMods = feUnlocalizedMods.label();

    // the fraction 16 px after the choice that uses it, a control of its row rather than a second label column
    final FormGroup g = new FormGroup("Site localization filtering");
    g.row(feMinSiteProb);
    g.row(FormGroup.label(lblSiteProbRuns), feSiteProbRuns.comp, lblSiteProbRunsFraction, feSiteProbRunsFraction.comp);
    g.gapBefore(lblSiteProbRunsFraction, "para");
    g.row(FormGroup.label(lblUnlocalizedMods), feUnlocalizedMods.comp);

    Runnable update = () -> updateSiteLocalizationEnablement(
        lblSiteProbRuns, lblSiteProbRunsFraction, lblUnlocalizedMods);
    uiSpinnerMinSiteProb.addChangeListener(e -> update.run());
    uiComboSiteProbRuns.addItemListener(e -> update.run());
    update.run();
    return g;
  }

  private void updateSiteLocalizationEnablement(JLabel lblSiteProbRuns,
      JLabel lblSiteProbRunsFraction, JLabel lblUnlocalizedMods) {
    boolean filtering = uiSpinnerMinSiteProb.getActualValue() > 0;
    updateEnabledStatus(lblSiteProbRuns, filtering);
    updateEnabledStatus(uiComboSiteProbRuns, filtering);
    updateEnabledStatus(lblUnlocalizedMods, filtering);
    updateEnabledStatus(uiComboUnlocalizedMods, filtering);
    boolean fraction = filtering
        && FpopReporterParams.RUNS_FRACTION.equals(uiComboSiteProbRuns.getSelectedItem());
    updateEnabledStatus(lblSiteProbRunsFraction, fraction);
    updateEnabledStatus(uiSpinnerSiteProbRunsFraction, fraction);
  }

  /** LFQ-only options: top N observations and charge-state handling. */
  private FormGroup createGroupLfq() {
    uiSpinnerTopN = UiUtils.spinnerInt(0, 0, 1000, 1).setCols(4).create();
    FormEntry feTopN = mu.feb(PROP_top_n, uiSpinnerTopN)
        .label("Top N observations")
        .tooltip("<html>Sum only the N most intense duplicate observations of a precursor.<br>"
            + "<b>0</b> (default) sums every observation.</html>")
        .create();

    uiComboChargeStates = UiUtils.createUiCombo(FpopReporterParams.CHARGE_OPTIONS);
    FormEntry feChargeStates = mu.feb(PROP_charge_states, uiComboChargeStates)
        .label("Charge states")
        .tooltip("<html>How the charge states of one precursor are treated:<br>"
            + "&nbsp;&nbsp;<b>Sum all charge states</b> (default) keeps every charge state and sums them<br>"
            + "&nbsp;&nbsp;<b>Most intense charge state only</b> keeps each precursor's best-quantified charge state and discards the rest<br>"
            + "A modified and an unmodified form of one sequence are different precursors, so they choose independently.</html>")
        .create();

    final FormGroup g = new FormGroup("LFQ options");
    g.row(feTopN);
    g.row(feChargeStates);
    return g;
  }

  /** TMT-only PSM filters. */
  private FormGroup createGroupTmt() {
    uiSpinnerMinProb = UiSpinnerDouble.builder(0, 0, 1.0, 0.05)
        .setFormat(new DecimalFormat("0.0##")).setCols(5).create();
    FormEntry feMinProb = mu.feb(PROP_min_prob, uiSpinnerMinProb)
        .label("Min PSM probability")
        .tooltip("<html>Drop PSMs below this PeptideProphet/Percolator probability. <b>0</b> (default) keeps them all.</html>")
        .create();

    uiSpinnerMinPurity = UiSpinnerDouble.builder(0, 0, 1.0, 0.05)
        .setFormat(new DecimalFormat("0.0##")).setCols(5).create();
    FormEntry feMinPurity = mu.feb(PROP_min_purity, uiSpinnerMinPurity)
        .label("Min purity")
        .tooltip("<html>Drop PSMs whose precursor isolation purity is below this value. <b>0</b> (default) keeps them all.</html>")
        .create();

    uiSpinnerMinChannelIntensity = UiSpinnerDouble.builder(0, 0, 1e9, 100)
        .setFormat(new DecimalFormat("0.###")).setCols(9).create();
    FormEntry feMinChannelIntensity = mu.feb(PROP_min_channel_intensity, uiSpinnerMinChannelIntensity)
        .label("Min channel intensity")
        .tooltip("<html>Treat a reporter-ion channel below this intensity as missing. <b>0</b> (default) keeps them all.</html>")
        .create();

    final FormGroup g = new FormGroup("TMT options");
    g.row(feMinProb);
    g.row(feMinPurity);
    g.row(feMinChannelIntensity);
    return g;
  }

  /** Background subtraction: pooled Sample / Background / Subtracted EOM columns. */
  private FormGroup createGroupBackground() {
    String labelTooltip = "<html>Comma-separated run / experiment / channel labels, matched exactly first and otherwise as a substring.<br>"
        + "Giving <b>both</b> the sample and the background labels adds pooled Sample / Background / Subtracted EOM columns;<br>"
        + "leave both empty for no background subtraction. One without the other is an error.</html>";

    uiTextSampleLabel = FieldWidth.set(UiUtils.uiTextBuilder().ghost("e.g. FPOP, laser").create(), FieldWidth.FILL);
    FormEntry feSampleLabel = mu.feb(PROP_sample_label, uiTextSampleLabel).label("Sample labels").tooltip(labelTooltip).create();

    uiTextBackgroundLabel = FieldWidth.set(UiUtils.uiTextBuilder().ghost("e.g. control, no_laser").create(),
        FieldWidth.FILL);
    FormEntry feBackgroundLabel = mu.feb(PROP_background_label, uiTextBackgroundLabel).label("Background labels").tooltip(labelTooltip).create();

    uiTextBackgroundMods = FieldWidth.set(UiUtils.uiTextBuilder().ghost("all declared sets").create(), FieldWidth.FILL);
    FormEntry feBackgroundMods = mu.feb(PROP_background_mods, uiTextBackgroundMods)
        .label("Subtract only these mod sets")
        .tooltip("<html>Comma-separated modification-set labels to background-subtract, for when several labelling chemistries<br>"
            + "are declared and only some have a matched control. Leave empty to subtract every declared set.</html>")
        .create();

    // Held for the same reason as above: FormEntry.label() is not idempotent.
    final JLabel lblBackgroundMods = feBackgroundMods.label();

    final FormGroup g = new FormGroup("Background subtraction (optional)");
    g.row(feSampleLabel);
    g.row(feBackgroundLabel);
    g.row(FormGroup.label(lblBackgroundMods), feBackgroundMods.comp);

    SwingUtils.addChangeListener(uiTextSampleLabel, e -> updateBackgroundModsEnablement(lblBackgroundMods));
    SwingUtils.addChangeListener(uiTextBackgroundLabel, e -> updateBackgroundModsEnablement(lblBackgroundMods));
    updateBackgroundModsEnablement(lblBackgroundMods);
    return g;
  }

  /** {@code --background-mods} narrows a background subtraction, so it needs both labels to mean anything. */
  private void updateBackgroundModsEnablement(JLabel lblBackgroundMods) {
    boolean subtracting = !uiTextSampleLabel.getNonGhostText().trim().isEmpty()
        && !uiTextBackgroundLabel.getNonGhostText().trim().isEmpty();
    updateEnabledStatus(lblBackgroundMods, subtracting);
    updateEnabledStatus(uiTextBackgroundMods, subtracting);
  }

  /** Collect the user-facing FPOP-Reporter options into a params object for the command builder. */
  public FpopReporterParams getParams() {
    FpopReporterParams params = new FpopReporterParams();
    params.setModsPreset((String) uiComboMods.getSelectedItem());
    params.setCustomMods(uiTextCustomMods.getNonGhostText().trim());
    params.setTopN(uiSpinnerTopN.getActualValue());
    params.setChargeStates((String) uiComboChargeStates.getSelectedItem());
    params.setReportMetric((String) uiComboReportMetric.getSelectedItem());
    params.setMinProbability(uiSpinnerMinProb.getActualValue());
    params.setMinPurity(uiSpinnerMinPurity.getActualValue());
    params.setMinChannelIntensity(uiSpinnerMinChannelIntensity.getActualValue());
    params.setMinSiteProb(uiSpinnerMinSiteProb.getActualValue());
    params.setSiteProbRuns((String) uiComboSiteProbRuns.getSelectedItem());
    params.setSiteProbRunsFraction(uiSpinnerSiteProbRunsFraction.getActualValue());
    params.setUnlocalizedMods((String) uiComboUnlocalizedMods.getSelectedItem());
    params.setSampleLabel(uiTextSampleLabel.getNonGhostText().trim());
    params.setBackgroundLabel(uiTextBackgroundLabel.getNonGhostText().trim());
    params.setBackgroundMods(uiTextBackgroundMods.getNonGhostText().trim());
    params.setAdvancedOptions(uiTextAdvancedOptions.getNonGhostText().trim());
    return params;
  }
}
