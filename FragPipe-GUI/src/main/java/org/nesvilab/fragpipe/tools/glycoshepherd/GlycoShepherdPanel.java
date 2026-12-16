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

package org.nesvilab.fragpipe.tools.glycoshepherd;

import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.tools.enums.MassTolUnits;
import org.nesvilab.fragpipe.tools.fragger.MsfraggerParams;
import org.nesvilab.utils.MapUtils;
import org.nesvilab.utils.StringUtils;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Card;
import org.nesvilab.utils.swing.FieldWidth;
import org.nesvilab.utils.swing.FormEntry;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.JPanelBase;
import org.nesvilab.utils.swing.UiCheck;
import org.nesvilab.utils.swing.UiSpinnerDouble;
import org.nesvilab.utils.swing.UiSpinnerInt;
import org.nesvilab.utils.swing.UiText;
import org.nesvilab.utils.swing.UiUtils;

import java.awt.*;
import java.nio.file.Path;
import java.text.DecimalFormat;
import java.util.Map;
import javax.swing.JPanel;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class GlycoShepherdPanel extends JPanelBase {
    public static final String PREFIX = "glycoshepherd.";
    private static final Logger log = LoggerFactory.getLogger(GlycoShepherdPanel.class);

    /**
     * Reference peptide mass used to express a Da tolerance from MSFragger as the ppm tolerance
     * GlycoShepherd takes. Matches GlycoShepherd's own stand-in peptide mass (Params.DEFAULT_PEPTIDE_MASS),
     * which it uses for the reverse conversion, so a round trip through the two is a no-op.
     */
    private static final double DA_TO_PPM_REFERENCE_MASS = 1500.0;

    /** min_y_consensus in N-glycan mode: N-glycan spectra reliably produce Y ions, so require some. */
    private static final int MIN_Y_CONSENSUS_N_GLYCAN = 3;
    /** min_y_consensus outside N-glycan mode: O-glycan spectra often have no usable Y ions. */
    private static final int MIN_Y_CONSENSUS_OTHER = 0;

    private JPanel pGlycoAssignContent;
    private JPanel pGlycoAdvParams;
    private UiCheck checkRunGlycanAssignment;
    private UiCheck uiCheckGlycoAdvParams;
    private UiCheck checkNGlycanMode;
    private UiCheck checkSkipMS1Scoring;
    private UiText uiTextGlycanDBFile;
    private UiText uiTextAdvancedOptions;
    private UiSpinnerInt uiSpinnerMinYConsensus;

    private static final String PROP_run_glyco_shepherd = "run-glycoshepherd";
    private static final String PROP_adv_params = "adv_params";
    private static final String PROP_glycan_fdr = "glyco_fdr";
    private static final String PROP_glyco_no_filter = "glyco_no_filter";
    private static final String PROP_glycan_database = "glycodatabase";
    private static final String PROP_print_decoys = "print_decoys";
    private static final String PROP_nglyco_mode = "n_glyco";
    private static final String PROP_reduce_database_second_pass = "glyco_reduce_database_second_pass";
    private static final String PROP_min_y_consensus = "min_y_consensus";
    private static final String PROP_glyco_score_plots = "glyco_score_plots";
    private static final String PROP_skip_ms1_scoring = "glyco_skip_ms1";
    private static final String PROP_prebuild_ms1_indices = "prebuild_ms1_indices";
    private static final String PROP_advanced_options = "advanced_options";  // UI only; parsed into individual GlycoShepherd params

    /** UI-only keys that must not reach glycoshepherd.config - GlycoShepherd warns about params nothing reads. */
    private static final String[] UI_ONLY_PROPS = {PROP_run_glyco_shepherd, PROP_adv_params, PROP_advanced_options};

    public GlycoShepherdPanel() {
        super();
    }

    protected void init() {
        FormLayouts.fill(this, createCardGlycanAssignment());
    }

    @Override
    protected void initMore() {
        super.initMore();

        // enable/disable the Glycan Assignment sub-area specifically when the glycan assignment box is changed
        SwingUtils.setEnablementUpdater(this, pGlycoAssignContent, checkRunGlycanAssignment);
        SwingUtils.setEnablementUpdater(this, uiCheckGlycoAdvParams, checkRunGlycanAssignment);
        // enable/disable advanced params for glycan assignment when the corresponding checkbox is changed
        SwingUtils.setEnablementUpdater(this, pGlycoAdvParams, uiCheckGlycoAdvParams);
    }

    @Override
    protected ItemSelectable getRunCheckbox() {
        return checkRunGlycanAssignment;
    }

    @Override
    protected Component getEnablementToggleComponent() {
        return pGlycoAssignContent;
    }

    @Override
    protected String getComponentNamePrefix() {
        return PREFIX;
    }

    @Override
    public boolean isRun() {
        return SwingUtils.isEnabledAndChecked(checkRunGlycanAssignment);
    }

    public boolean needsIonQuant() {
        return !checkSkipMS1Scoring.isSelected();
    }

    /**
     * Params for GlycoShepherd, written verbatim to glycoshepherd.config.
     *
     * <p>Parameters that have an authoritative value elsewhere in FragPipe are taken from there rather
     * than duplicated on this panel: the search tolerances and spectrum conditioning come from MSFragger,
     * and the MS1 feature detection settings come from IonQuant. The free-form advanced
     * options box is parsed last so it can override anything above it.
     *
     * @param fraggerParams {@code tabMsf.getParams()} - the MSFragger search settings this run uses.
     * @param ionquantMap   {@code quantPanelLabelfree.toMap()}, keyed {@code ionquant.*}. May be null.
     */
    public Map<String, String> getGlycanAssignParams(MsfraggerParams fraggerParams, Map<String, String> ionquantMap) {
        Map<String, String> map0 = super.toMap();
        Map<String, String> map1 = MapUtils.remapKeys(map0, s -> StringUtils.stripLeading(s, PREFIX));

        for (String uiOnly : UI_ONLY_PROPS) {
            map1.remove(uiOnly);
        }

        // add glycan residue/mods databases to GlycoShepherd params
        final Path glycanDBfolder = FragpipeLocations.get().getDirGlycanDatabases();
        map1.put("glyco_residue_list", glycanDBfolder.resolve("glycan_residues.txt").toString());
        map1.put("glyco_mod_list", glycanDBfolder.resolve("glycan_mods.txt").toString());
        map1.put("glyco_oxonium_list", glycanDBfolder.resolve("oxonium_ion_list.txt").toString());

        // Y ions are only worth requiring where the spectra produce them (see MIN_Y_CONSENSUS_* above).
        map1.put(PROP_min_y_consensus, Integer.toString(minYConsensusForMode()));

        putMsfraggerDerivedParams(map1, fraggerParams);
        putIonQuantDerivedParams(map1, ionquantMap);

        // Parse free-form advanced options (format: "key=value; key=value; ...") last, so they win
        String advOpts = uiTextAdvancedOptions.getNonGhostText().trim();
        if (!advOpts.isEmpty()) {
            for (String pair : advOpts.split(";\\s*")) {
                String[] kv = pair.split("=", 2);
                if (kv.length == 2 && !kv[0].trim().isEmpty()) {
                    map1.put(kv[0].trim(), kv[1].trim());
                }
            }
        }

        return map1;
    }

    private int minYConsensusForMode() {
        return checkNGlycanMode.isSelected() ? MIN_Y_CONSENSUS_N_GLYCAN : MIN_Y_CONSENSUS_OTHER;
    }

    /**
     * Search settings GlycoShepherd shares with MSFragger. Taking them from MSFragger rather than from a
     * second set of controls means glycan assignment always considers the same candidates and peaks as
     * the search that produced the PSMs.
     *
     * <p>No isotope range is passed: since GlycoShepherd 0.3.0 each analysis chooses the precursor isotope
     * errors it searches from its own PSMs, and glyco_isotope_min/max are no longer read (a config that
     * sets them gets GlycoShepherd's warning about unread parameters).
     */
    private void putMsfraggerDerivedParams(Map<String, String> map, MsfraggerParams fraggerParams) {
        if (fraggerParams == null) {
            return;
        }
        map.put("ms1_ppm_tol", fmtTol(toPpm(fraggerParams.getPrecursorTrueTolerance(), fraggerParams.getPrecursorTrueUnits())));
        map.put("ms2_ppm_tol", fmtTol(toPpm(fraggerParams.getFragmentMassTolerance(), fraggerParams.getFragmentMassUnits())));
        map.put("spectra_condPeaks", Integer.toString(fraggerParams.getUseTopNPeaks()));
        map.put("spectra_condRatio", Double.toString(fraggerParams.getMinimumRatio()));
    }

    /**
     * MS1 feature detection settings, taken from the IonQuant panel. These decide how IonQuant detects
     * the peaks GlycoShepherd scores its MS1 features against, so they have to match the ones IonQuant
     * itself is run with.
     */
    private void putIonQuantDerivedParams(Map<String, String> map, Map<String, String> ionquantMap) {
        if (ionquantMap == null) {
            return;
        }
        putIfPresent(map, "ionquant_mz_tol", ionquantMap.get("ionquant.mztol"));
        putIfPresent(map, "ionquant_rt_tol", ionquantMap.get("ionquant.rttol"));
        putIfPresent(map, "ionquant_im_tol", ionquantMap.get("ionquant.imtol"));
        putIfPresent(map, "ionquant_min_isotopes", ionquantMap.get("ionquant.minisotopes"));
        putIfPresent(map, "ionquant_min_scans", ionquantMap.get("ionquant.minscans"));
    }

    /** Leaves the key out when the source has nothing for it, so GlycoShepherd falls back to its own default. */
    private static void putIfPresent(Map<String, String> map, String key, String value) {
        if (value != null && !value.trim().isEmpty()) {
            map.put(key, value.trim());
        }
    }

    private static double toPpm(double tolerance, MassTolUnits units) {
        return units == MassTolUnits.Da ? tolerance / DA_TO_PPM_REFERENCE_MASS * 1e6 : tolerance;
    }

    private static String fmtTol(double ppm) {
        return new DecimalFormat("0.###").format(ppm);
    }

    public void setGlycanDatabase(String glycanList) {
        uiTextGlycanDBFile.setText(glycanList);
    }

    /**
     * The card, titled by the Run check box: "Glycan composition assignment and FDR (GlycoShepherd)" (until now "Run
     * GlycoShepherd", the first line of its tooltip, and the box's title "Glycan composition assignment and FDR (using
     * GlycoShepherd)"). Under it, {@link #pGlycoAssignContent}, which the check box enables: the glycan FDR, Skip FDR
     * Filtering and N-Glycan mode, then the glycan database. Then a group titled by "Edit advanced parameters", which
     * the Run check box enables, and which enables {@link #pGlycoAdvParams} under it: the five options in one row, then
     * the free-form advanced options, and the hidden min_y_consensus. Neither content block holds the check box that
     * enables it; the two blocks share one label column.
     */
    private Card createCardGlycanAssignment() {
        checkRunGlycanAssignment = UiUtils.createUiCheck("Glycan composition assignment and FDR (GlycoShepherd)", false);
        checkRunGlycanAssignment.setName(PROP_run_glyco_shepherd);
        // its text until it titled the card is the tooltip's first line
        checkRunGlycanAssignment.setToolTipText("<html>Run GlycoShepherd<br>" +
                "Perform glycan composition assignment and estimate composition-level FDR on PSMs reported with a delta mass.<br>" +
                "Replaces delta mass values with assigned glycan compositions for PSMs passing glycan FDR, and removes unassigned PSMs from the output tables.<br>" +
                "Search tolerances and spectrum conditioning are taken from the MSFragger settings, and the MS1 feature<br>" +
                "detection settings from the DDA MS1 (IonQuant) panel of the Quant tab.<br>" +
                "Precursor isotope errors are chosen by GlycoShepherd from the PSMs of each analysis.</html>");
        uiCheckGlycoAdvParams = UiUtils.createUiCheck("Edit advanced parameters", false);
        uiCheckGlycoAdvParams.setName(PROP_adv_params);
        uiCheckGlycoAdvParams.setToolTipText("Enable/disable editing the advanced parameter options below. (This does not change their settings, just whether they are editable)");

        UiSpinnerDouble uiSpinnerGlycanFDR = UiSpinnerDouble.builder(0.01, 0, 1.0, 0.01)
                .setFormat(new DecimalFormat("0.00#")).setCols(3).create();
        FormEntry feGlycanFDR = new FormEntry(PROP_glycan_fdr, "Glycan FDR", uiSpinnerGlycanFDR,
                "<html>Target FDR for glycan composition assignments. Default 0.01 (1%).<br>" +
                        "Assignments that do not clear this threshold are removed from the output tables, and it also<br>" +
                        "gates which glycans reach the second pass consensus fragment library.<br>" +
                        "To report all PSMs (e.g., for open or exploratory searches), leave this at a filtering value and<br>" +
                        "check 'Skip FDR Filtering' rather than setting it to 1.</html>");

        FormEntry feGlycoNoFilter = mu.feb(PROP_glyco_no_filter, UiUtils.createUiCheck("Skip FDR Filtering", false))
                .tooltip("<html>Report every PSM instead of only the glycan assignments that clear the glycan FDR.<br><br>" +
                        "This is a <b>reporting</b> choice only. The glycan FDR determines which glycans reach the<br>" +
                        "second pass consensus library, so the analysis, the library, and q-values are identical to the same<br>" +
                        "run with filtering on. The q-value column still says which assignments would have been kept.<br><br>" +
                        "A PSM whose matching glycan(s) were all dropped from the second pass library is reported with that<br>" +
                        "composition but a blank score and q-value (an unscored assignment). In a filtered run those rows go to<br>" +
                        "&lt;dataset&gt;_unfiltered_psm.tsv instead.<br><br>" +
                        "Intended for <b>exploratory and open searches</b>, where the point is to see every delta mass and decide<br>" +
                        "later. <b>Not</b> intended for quantitative searches: an unfiltered or unscored assignment still goes into<br>" +
                        "Assigned Modifications and out of the delta mass, and so is carried into the quantification tables.<br><br>" +
                        "Leave the glycan FDR at a filtering value (e.g. 0.01) when using this. Setting the FDR to 1 as well<br>" +
                        "ungates the library too, and the reported q-values are then not comparable to a filtered run.</html>")
                .create();

        String tooltipGlycanDBFile = "Custom glycan database. Will use internal default N-glycan list if not provided.";
        uiTextGlycanDBFile = FieldWidth.set(UiUtils.uiTextBuilder().create(), FieldWidth.FILL);
        FormEntry feGlycanDBFile = mu.feb(PROP_glycan_database, uiTextGlycanDBFile)
                .label("Glycan database").tooltip(tooltipGlycanDBFile).create();

        checkNGlycanMode = UiUtils.createUiCheck("N-Glycan mode", false);
        checkNGlycanMode.setName(PROP_nglyco_mode);
        checkNGlycanMode.setToolTipText("<html>Restrict glycan localization to the N-X-S/T sequon, and use the default N-glycan database if no<br>" +
                "custom glycan database is provided. If disabled, localization is unrestricted and the default<br>" +
                "combined N-/O-glycan database is used.<br>" +
                "Also sets the minimum number of Y ions required to admit a PSM to the second pass consensus library:<br>" +
                MIN_Y_CONSENSUS_N_GLYCAN + " in N-glycan mode, " + MIN_Y_CONSENSUS_OTHER + " otherwise, since O-glycan spectra often have no usable Y ions.</html>");

        // min_y_consensus is derived from N-glycan mode rather than set by the user, but it is kept in the
        // component tree (and so in the workflow file) as a hidden control. getGlycanAssignParams() computes
        // the value that actually reaches the config; this listener keeps a saved workflow agreeing with it.
        uiSpinnerMinYConsensus = new UiSpinnerInt(MIN_Y_CONSENSUS_N_GLYCAN, 0, Integer.MAX_VALUE, 1, 5);
        uiSpinnerMinYConsensus.setName(PROP_min_y_consensus);
        uiSpinnerMinYConsensus.setVisible(false);
        checkNGlycanMode.addItemListener(e -> uiSpinnerMinYConsensus.setValue(minYConsensusForMode()));

        FormEntry feReduceDatabase2ndPass = mu.feb(PROP_reduce_database_second_pass,
                        UiUtils.createUiCheck("Reduce glycan database 2nd pass", true))
                .tooltip("<html>GlycoShepherd assigns glycans in two passes: PSMs passing the glycan FDR in the first pass build<br>" +
                        "a consensus library of glycan fragment ion intensities, which rescores all PSMs in the second pass.<br>" +
                        "Checked, the second pass searches only the glycans admitted to that library (default).<br>" +
                        "Uncheck to search the full first pass glycan database in the second pass instead. A glycan with no<br>" +
                        "library entry of its own is then scored against the library profile of its nearest composition.<br>" +
                        "Has no effect if 2 pass mode is turned off (glyco_two_pass_search=false in Advanced Options).</html>")
                .create();

        checkSkipMS1Scoring = UiUtils.createUiCheck("Skip MS1 scoring", false);
        checkSkipMS1Scoring.setName(PROP_skip_ms1_scoring);
        checkSkipMS1Scoring.setToolTipText("<html>Skip the MS1 (precursor) isotope scoring component of glycan assignment.<br>" +
                "MS1 scoring requires IonQuant to extract precursor feature intensities.<br>" +
                "Check this box to run glycan assignment without IonQuant: faster, but the MS1 features drop out of scoring.<br>" +
                "When unchecked, IonQuant must be available and is added to the GlycoShepherd classpath.</html>");

        FormEntry fePrebuildMs1Indices = mu.feb(PROP_prebuild_ms1_indices, UiUtils.createUiCheck("Pre-build MS1 indices", true))
                .tooltip("<html>Build the IonQuant MS1 indices for all raw files up front, before glycan assignment begins.<br>" +
                        "Uncheck to instead build each file's index when it is first needed.<br>" +
                        "Has no effect when MS1 scoring is skipped.</html>")
                .create();

        FormEntry fePrintGlycoDecoys = mu.feb(PROP_print_decoys, UiUtils.createUiCheck("Print decoy glycans", false))
                .tooltip("<html>By default, the best target glycan is printed to the PSM table for PSMs assigned to a decoy glycan (with q-value = 1).<br>" +
                        "Check this box to instead print the decoy glycan (identified by 'Decoy_[glycan name]').</html>")
                .create();

        FormEntry feGenerateDebugPlots = mu.feb(PROP_glyco_score_plots, UiUtils.createUiCheck("Generate debug plots", false))
                .tooltip("<html>Generate diagnostic score distribution plots for glycan assignment.<br>" +
                        "Useful for troubleshooting assignment quality or tuning scoring parameters.</html>")
                .create();

        // Advanced Options free-form text field
        uiTextAdvancedOptions = FieldWidth.set(UiUtils.uiTextBuilder().ghost("param_name=value; param_name2=value2").create(),
                FieldWidth.FILL);
        uiTextAdvancedOptions.setName(PROP_advanced_options);
        uiTextAdvancedOptions.setToolTipText("<html>Specify additional GlycoShepherd parameters not exposed in the UI.<br>" +
                "Format: <b>param_name=value; param_name2=value2</b> (semicolon-separated, spaces after semicolon are allowed).<br>" +
                "Parameter names and values are written directly to the GlycoShepherd config file.<br>" +
                "Values set here override the corresponding UI controls and any value taken from the MSFragger or IonQuant settings.</html>");

        // What the Run check box enables: the glycan FDR with Skip FDR Filtering and N-Glycan mode 16 px after it, then
        // the glycan database
        final FormGroup assign = new FormGroup(1);
        assign.row(feGlycanFDR, feGlycoNoFilter.comp, checkNGlycanMode);
        assign.gapBefore(feGlycoNoFilter.comp, "para");
        assign.gapBefore(checkNGlycanMode, "para");
        assign.row(feGlycanDBFile);
        pGlycoAssignContent = assign;

        // What "Edit advanced parameters" enables: the five options in one row, 16 px apart, then the free-form options
        final FormGroup adv = new FormGroup(1);
        adv.span(FormLayouts.grid(5, feReduceDatabase2ndPass.comp, checkSkipMS1Scoring,
                fePrebuildMs1Indices.comp, fePrintGlycoDecoys.comp, feGenerateDebugPlots.comp), false);
        adv.row("Advanced Options", uiTextAdvancedOptions);
        // hidden, and never shown: its row takes no room, its gap included
        adv.row(uiSpinnerMinYConsensus);
        pGlycoAdvParams = adv;
        FormGroup.alignLabels(assign, adv);

        // "Edit advanced parameters" titles the group in place of a row above the box it enabled
        final FormGroup advGroup = new FormGroup(uiCheckGlycoAdvParams, 1);
        advGroup.span(pGlycoAdvParams);

        final Card card = new Card(checkRunGlycanAssignment);
        card.add(pGlycoAssignContent);
        card.add(advGroup);
        return card;
    }
}
