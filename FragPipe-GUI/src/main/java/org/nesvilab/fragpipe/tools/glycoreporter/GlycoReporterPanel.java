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

package org.nesvilab.fragpipe.tools.glycoreporter;

import org.nesvilab.fragpipe.tools.glycoreporter.GlycoReporterParams.DiaQuantChannel;
import org.nesvilab.fragpipe.tools.glycoreporter.GlycoReporterParams.Mode;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Card;
import org.nesvilab.utils.swing.FieldWidth;
import org.nesvilab.utils.swing.FormEntry;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.JPanelBase;
import org.nesvilab.utils.swing.UiCheck;
import org.nesvilab.utils.swing.UiCombo;
import org.nesvilab.utils.swing.UiRadio;
import org.nesvilab.utils.swing.UiSpinnerDouble;
import org.nesvilab.utils.swing.UiText;
import org.nesvilab.utils.swing.UiUtils;

import java.awt.Component;
import java.awt.ItemSelectable;
import java.text.DecimalFormat;
import javax.swing.ButtonGroup;
import javax.swing.JPanel;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class GlycoReporterPanel extends JPanelBase {
    private static final Logger log = LoggerFactory.getLogger(GlycoReporterPanel.class);
    public static final String PREFIX = "glycoreporter.";

    private JPanel pContent;
    private UiCheck checkRun;
    private UiRadio radioModeAuto;
    private UiRadio radioModeLFQ;
    private UiRadio radioModeTMT;
    private UiRadio radioModeDIA;
    private UiRadio radioDiaQuantMs2;
    private UiRadio radioDiaQuantMs1;
    private UiSpinnerDouble uiSpinnerGlycanQval;
    private UiCombo uiComboConfidence;
    private UiCombo uiComboMbg;
    private UiSpinnerDouble uiSpinnerMax138144;
    private UiCheck uiCheckNoNglycSequon;
    private UiSpinnerDouble uiSpinnerMinLocDelta;
    private UiSpinnerDouble uiSpinnerMinCompDelta;
    private UiText uiTextAdvancedOptions;

    private static final String PROP_run = "run-glycoreporter";
    private static final String PROP_mode_auto = "mode_auto";
    private static final String PROP_mode_lfq = "mode_lfq";
    private static final String PROP_mode_tmt = "mode_tmt";
    private static final String PROP_mode_dia = "mode_dia";
    private static final String PROP_dia_quant_ms2 = "dia_quant_ms2";
    private static final String PROP_dia_quant_ms1 = "dia_quant_ms1";
    private static final String PROP_glycan_qval = "additional_glycan_qval";
    private static final String PROP_confidence_filter = "confidence_filter";
    private static final String PROP_mbg_filter = "mbg_filter";
    private static final String PROP_max_138_144 = "max_138_144";
    private static final String PROP_no_nglyc_sequon = "no_nglyc_sequon";
    private static final String PROP_min_loc_delta = "min_loc_delta";
    private static final String PROP_min_comp_delta = "min_comp_delta";
    private static final String PROP_advanced_options = "advanced_options";

    public GlycoReporterPanel() {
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
     * One card, titled by the Run check box: "Glyco report generation (GlycoReporter)" (until now "Run GlycoReporter",
     * the first line of its tooltip, and the box's title "Glyco report generation (using GlycoReporter)"). Under it
     * {@link #pContent}, which the check box enables and which does not hold it: two columns, the mode, the DIA quant
     * channel and the q-value and MBG filters at the left, the O-Pair confidence filter and the O-glyco filters at the
     * right, each with one left-aligned label column; then Advanced Options across the card, its label in line with the
     * left column's.
     */
    @Override
    protected void init() {
        createCheckRun();

        // Mode radios. The corresponding quant tool must be run for the chosen mode; Auto detects it.
        radioModeAuto = new UiRadio("Auto", null, true);
        radioModeAuto.setName(PROP_mode_auto);
        radioModeLFQ = new UiRadio("LFQ", null, false);
        radioModeLFQ.setName(PROP_mode_lfq);
        radioModeTMT = new UiRadio("TMT", null, false);
        radioModeTMT.setName(PROP_mode_tmt);
        radioModeDIA = new UiRadio("DIA", null, false);
        radioModeDIA.setName(PROP_mode_dia);
        ButtonGroup modeGroup = new ButtonGroup();
        modeGroup.add(radioModeAuto);
        modeGroup.add(radioModeLFQ);
        modeGroup.add(radioModeTMT);
        modeGroup.add(radioModeDIA);
        String modeTooltip = "<html>Quantification mode for the glyco reports. The matching upstream quant tool must be run:<br>" +
                "&nbsp;&nbsp;<b>Auto</b> &rarr; detect the mode from whichever quant tool is enabled (TMT-Integrator &rarr; TMT, DIA-NN or FragDIA &rarr; DIA, otherwise IonQuant/LFQ)<br>" +
                "&nbsp;&nbsp;<b>LFQ</b> &rarr; IonQuant (label-free quantification)<br>" +
                "&nbsp;&nbsp;<b>TMT</b> &rarr; TMT-Integrator (isobaric labeling)<br>" +
                "&nbsp;&nbsp;<b>DIA</b> &rarr; DIA-NN (with FragReporter's settings) or FragDIA (with its own settings)<br>" +
                "GlycoReporter mirrors the selected tool's processing/filtering settings, then rolls the<br>" +
                "results up to glycoform, glycosite, glycopeptide, glycoprotein, and gene level reports.</html>";
        radioModeAuto.setToolTipText(modeTooltip);
        radioModeLFQ.setToolTipText(modeTooltip);
        radioModeTMT.setToolTipText(modeTooltip);
        radioModeDIA.setToolTipText(modeTooltip);

        // DIA quant channel radios (DIA mode only). Picks which DIA-NN quantity GlycoReporter rolls up.
        radioDiaQuantMs2 = new UiRadio("MS2 (fragment)", null, true);
        radioDiaQuantMs2.setName(PROP_dia_quant_ms2);
        radioDiaQuantMs1 = new UiRadio("MS1 (precursor)", null, false);
        radioDiaQuantMs1.setName(PROP_dia_quant_ms1);
        ButtonGroup diaQuantGroup = new ButtonGroup();
        diaQuantGroup.add(radioDiaQuantMs2);
        diaQuantGroup.add(radioDiaQuantMs1);
        String diaQuantTooltip = "<html>Which DIA-NN quantity GlycoReporter rolls up. Only applies to DIA mode with DIA-NN.<br>" +
                "&nbsp;&nbsp;<b>MS2</b> (default) &rarr; fragment-level quant (Precursor.Normalised / Precursor.Quantity)<br>" +
                "&nbsp;&nbsp;<b>MS1</b> &rarr; precursor-level quant (Ms1.Normalised / Ms1.Area, falling back to the raw<br>" +
                "&nbsp;&nbsp;&nbsp;&nbsp;Ms1.Area if Ms1.Normalised was not generated)<br>" +
                "With FragDIA, GlycoReporter reads FragDIA's combined_precursor.tsv, whatever FragDIA's Intensity mode.</html>";
        radioDiaQuantMs2.setToolTipText(diaQuantTooltip);
        radioDiaQuantMs1.setToolTipText(diaQuantTooltip);

        // Additional glycan q-value filter
        uiSpinnerGlycanQval = UiSpinnerDouble.builder(0.01, 0, 1.0, 0.01)
                .setFormat(new DecimalFormat("0.00#")).setCols(4).create();
        FormEntry feGlycanQval = new FormEntry(PROP_glycan_qval, "Additional glycan q-value filter", uiSpinnerGlycanQval,
                "<html>Apply an additional glycan q-value filter to the quant tables.<br>" +
                        "GlycoShepherd already applies glycan q-value filtering by default during composition assignment;<br>" +
                        "this filters the quant reports further to the specified glycan q-value if desired. Default 0.01 (1%).</html>");

        // Localization confidence filter (O-Pair only)
        uiComboConfidence = UiUtils.createUiCombo(GlycoReporterParams.CONFIDENCE_OPTIONS);
        FormEntry feConfidence = mu.feb(PROP_confidence_filter, uiComboConfidence)
                .label("Localization Confidence Filter (O-Pair searches only)")
                .tooltip("<html>Keep only glycoPSMs localized at least to the specified O-Pair confidence level for the glyco reports.<br>" +
                        "Lower levels are more confident (Level 1 most confident). Applies only to O-Pair searches that report a<br>" +
                        "Confidence Level; choose <b>None</b> for other workflows (otherwise glycoPSMs without a confidence level are removed).</html>")
                .create();

        // MBG confidence filter
        uiComboMbg = UiUtils.createUiCombo(GlycoReporterParams.MBG_OPTIONS);
        FormEntry feMbg = mu.feb(PROP_mbg_filter, uiComboMbg)
                .label("MBG Confidence Filter")
                .tooltip("<html>Filter MS1 glycoform inference (MBG) results by their MBG confidence level.<br>" +
                        "Keep only MBG-inferred glycoforms at least as confident as the chosen level (Level 1 most confident),<br>" +
                        "or choose <b>Exclude All</b> to drop every MBG-inferred glycoform from the reports.<br>" +
                        "Non-MBG glycoPSMs are always kept. Choose <b>None</b> to apply no MBG filtering. Only relevant when MBG was run.</html>")
                .create();

        // O-glyco specific filters (LFQ and TMT only)
        uiSpinnerMax138144 = UiSpinnerDouble.builder(-1.0, -1.0, 100.0, 0.1)
                .setFormat(new DecimalFormat("0.0#")).setCols(4).create();
        FormEntry feMax138144 = new FormEntry(PROP_max_138_144, "Max 138/144 Oxonium Ion Ratio", uiSpinnerMax138144,
                "<html>Keep only glycoPSMs where the 138/144 oxonium ion ratio is at most this value.<br>" +
                        "The 138 and 144 ions are diagnostic oxonium fragments: a high 138/144 ratio is characteristic of N-glycans,<br>" +
                        "so setting a low threshold retains O-glycan-enriched identifications. Set to -1 to disable (no filtering).<br>" +
                        "Only applies to LFQ and TMT modes.</html>");

        uiCheckNoNglycSequon = new UiCheck("Exclude N-glycan sequon sites", null, false);
        uiCheckNoNglycSequon.setName(PROP_no_nglyc_sequon);
        uiCheckNoNglycSequon.setToolTipText("<html>When checked, exclude glycosites that match the N-glycan sequon (N-X-S/T) from the reports.<br>" +
                "Useful when analyzing O-glycan data to remove ambiguous N-glycan sites. Only applies to LFQ and TMT modes.</html>");

        uiSpinnerMinLocDelta = UiSpinnerDouble.builder(0.0, 0.0, 1000.0, 1.0)
                .setFormat(new DecimalFormat("0.#")).setCols(4).create();
        FormEntry feMinLocDelta = new FormEntry(PROP_min_loc_delta, "Min Localization Delta Score", uiSpinnerMinLocDelta,
                "<html>Keep only glycoPSMs with a localization delta score at least this value.<br>" +
                        "A higher value requires better discrimination between the top-ranked localization and the next-best.<br>" +
                        "Set to 0 to disable (no filtering). Only applies to LFQ and TMT modes.</html>");

        uiSpinnerMinCompDelta = UiSpinnerDouble.builder(0.0, 0.0, 1000.0, 1.0)
                .setFormat(new DecimalFormat("0.#")).setCols(4).create();
        FormEntry feMinCompDelta = new FormEntry(PROP_min_comp_delta, "Min Composition Delta Score", uiSpinnerMinCompDelta,
                "<html>Keep only glycoPSMs with a composition delta score at least this value.<br>" +
                        "A higher value requires better discrimination between the top-ranked glycan composition and the next-best.<br>" +
                        "Set to 0 to disable (no filtering). Only applies to LFQ and TMT modes.</html>");

        // Advanced options: free-form CLI options that override all other parameter sources (a command line: fills)
        uiTextAdvancedOptions = FieldWidth.set(UiUtils.uiTextBuilder().ghost("--option value --option2 value2").create(),
                FieldWidth.FILL);
        uiTextAdvancedOptions.setName(PROP_advanced_options);
        uiTextAdvancedOptions.setToolTipText("<html>Additional GlycoReporter command-line options, written verbatim after all other options.<br>" +
                "Format: <b>--option value --flag</b> (space-separated, as on the command line).<br>" +
                "Anything set here <b>overrides</b> the corresponding value derived from the mode's quant-tool settings or the filters above.</html>");

        // the mode and its DIA quant channel, then the filters that apply to every mode, at the left; the O-Pair
        // confidence filter and the O-glyco filters (LFQ and TMT only) at the right, as the old rows grouped them
        final FormGroup left = new FormGroup(1);
        left.row("Mode", radioModeAuto, radioModeLFQ, radioModeTMT, radioModeDIA);
        left.row("DIA Quant Channel", radioDiaQuantMs2, radioDiaQuantMs1);
        left.row(feGlycanQval);
        left.row(feMbg);
        final FormGroup right = new FormGroup(1);
        right.row(feConfidence);
        right.row(feMax138144);
        right.row(feMinLocDelta);
        right.row(feMinCompDelta);
        right.row(uiCheckNoNglycSequon);

        // then the free-form options across the card, 16 px below the columns
        final FormGroup content = new FormGroup(1);
        content.span(FormLayouts.columns(left, right));
        content.para().row("Advanced Options", uiTextAdvancedOptions);
        FormGroup.alignLabels(left, content);
        pContent = content;

        final Card card = new Card(checkRun);
        card.add(pContent);
        FormLayouts.fill(this, card);
    }

    /** The Run check box, the card's title. */
    private void createCheckRun() {
        checkRun = new UiCheck("Glyco report generation (GlycoReporter)", null, false);
        checkRun.setName(PROP_run);
        // its text until it titled the card is the tooltip's first line
        checkRun.setToolTipText("<html>Run GlycoReporter<br>" +
                "Generate glyco-specific quantitative reports after all other quant tools have finished.<br>" +
                "Rolls up the FragPipe glyco results to glycoform, glycosite, glycopeptide, glycoprotein, and gene level tables.</html>");
    }

    /** Collect the user-facing GlycoReporter options into a params object for the command builder. */
    public GlycoReporterParams getParams() {
        GlycoReporterParams params = new GlycoReporterParams();
        if (radioModeLFQ.isSelected()) {
            params.setMode(Mode.LFQ);
        } else if (radioModeTMT.isSelected()) {
            params.setMode(Mode.TMT);
        } else if (radioModeDIA.isSelected()) {
            params.setMode(Mode.DIA);
        } else {
            params.setMode(Mode.AUTO);
        }
        params.setDiaQuantChannel(radioDiaQuantMs1.isSelected() ? DiaQuantChannel.MS1 : DiaQuantChannel.MS2);
        params.setAdditionalGlycanQval(uiSpinnerGlycanQval.getActualValue());
        params.setConfidenceFilter((String) uiComboConfidence.getSelectedItem());
        params.setMbgFilter((String) uiComboMbg.getSelectedItem());
        params.setMax138144(uiSpinnerMax138144.getActualValue());
        params.setNoNglycSequon(uiCheckNoNglycSequon.isSelected());
        params.setMinLocDelta(uiSpinnerMinLocDelta.getActualValue());
        params.setMinCompDelta(uiSpinnerMinCompDelta.getActualValue());
        params.setAdvancedOptions(uiTextAdvancedOptions.getNonGhostText().trim());
        return params;
    }
}
