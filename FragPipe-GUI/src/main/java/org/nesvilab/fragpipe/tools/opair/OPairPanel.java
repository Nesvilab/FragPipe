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

package org.nesvilab.fragpipe.tools.opair;

import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.tabs.TabMsfragger;
import org.nesvilab.fragpipe.tools.enums.ActivationTypes;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Card;
import org.nesvilab.utils.swing.FieldWidth;
import org.nesvilab.utils.swing.FileChooserUtils;
import org.nesvilab.utils.swing.FormEntry;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.JPanelBase;
import org.nesvilab.utils.swing.MigUtils;
import org.nesvilab.utils.swing.Note;
import org.nesvilab.utils.swing.UiCheck;
import org.nesvilab.utils.swing.UiCombo;
import org.nesvilab.utils.swing.UiSpinnerDouble;
import org.nesvilab.utils.swing.UiSpinnerInt;
import org.nesvilab.utils.swing.UiText;
import org.nesvilab.utils.swing.UiUtils;
import java.awt.Component;
import java.awt.ItemSelectable;
import java.text.DecimalFormat;
import java.util.ArrayList;
import java.util.List;
import java.util.stream.Stream;
import javax.swing.JButton;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.filechooser.FileFilter;
import javax.swing.filechooser.FileNameExtensionFilter;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class OPairPanel extends JPanelBase {
    private static final Logger log = LoggerFactory.getLogger(OPairPanel.class);
    private static final String PREFIX = "opair.";
    private JPanel pContent;
    private static final MigUtils mu = MigUtils.get();
    private UiCheck checkRun;
    private UiText uiTextOGlycanDBFile;
    private UiText uiTextOxoRuleFile;

    private static final String PROP_ms2TolPPM = "ms2_tol";
    private static final String PROP_ms1TolPPM = "ms1_tol";
    private static final String PROP_maxGlycan = "max_glycans";
    private static final String PROP_minIsotope = "min_isotope_error";
    private static final String PROP_maxIsotope = "max_isotope_error";
    private static final String PROP_glycoDB = "glyco_db";
    private static final String PROP_singleScanType = "single_scan_type";
    private static final String PROP_activation1 = "activation1";
    private static final String PROP_activation2 = "activation2";
    private static final String PROP_filterOxonium = "filterOxonium";
    private static final String PROP_oxoMinInt = "oxonium_minimum_intensity";
    private static final String PROP_oxoRulesFile = "oxonium_filtering_file";
    private static final String PROP_allowedSites = "allowed_sites";

    private UiSpinnerDouble uiSpinnerMS2Tol;
    private UiSpinnerDouble uiSpinnerMS1Tol;
    private UiSpinnerInt uiSpinnerMaxGlycans;
    private UiSpinnerInt uiSpinnerMinIsotope;
    private UiSpinnerInt uiSpinnerMaxIsotope;
    private UiCombo uiComboActivation1;
    private UiCombo uiComboActivation2;
    private UiCheck uiCheckSingleScanType;
    private UiCheck uiCheckFilterOxonium;
    private UiSpinnerDouble uiSpinnerOxoMinInt;
    private UiText uiTextAllowedSites;

    public OPairPanel() {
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

    /**
     * The card, titled by the Run check box: "O-glycan localization (O-Pair)" (until now "Run O-Pair", its tooltip, and
     * the box's title "O-glycan Localization (using O-Pair)"). Under it a note, which the check box has never enabled,
     * then {@link #pContent}, which it enables, 6 px below: two columns, the scan types, Max Glycans and Allowed sites
     * at the left, the tolerances and isotope errors at the right; then the O-Pair database, the oxonium filter with
     * its minimum abundance, and its custom rules file. The left column and the rows under the columns share one label
     * column.
     */
    @Override
    protected void init() {
        final Note info = createPanelTop();

        uiSpinnerMS2Tol = UiSpinnerDouble.builder(20.0, 1, 1000.0, 1)
                .setFormat(new DecimalFormat("0.#")).setCols(5).create();
        FormEntry feMS2SpectraTol = new FormEntry(PROP_ms2TolPPM, "Fragment mass tolerance (PPM)",
                uiSpinnerMS2Tol);
        uiSpinnerMS1Tol = UiSpinnerDouble.builder(20.0, 1, 1000.0, 1)
                .setFormat(new DecimalFormat("0.#")).setCols(5).create();
        FormEntry feMS1SpectraTol = new FormEntry(PROP_ms1TolPPM, "Precursor mass tolerance (PPM)",
                uiSpinnerMS1Tol);

        uiSpinnerMaxGlycans = new UiSpinnerInt(2, 1, 10, 1, 1);
        FormEntry feMaxGlycans = new FormEntry(PROP_maxGlycan, "Max Glycans", uiSpinnerMaxGlycans,
                "Maximum number of glycans per peptide. Increasing this value greatly increases search time");

        // To make sure that max isotope >= min isotope
        uiSpinnerMinIsotope = new UiSpinnerInt(0, -10, 0, 1, 1);
        FormEntry feMinIsotope = new FormEntry(PROP_minIsotope, "Min isotope error", uiSpinnerMinIsotope,
                "Precursor isotope error range lower bound");
        uiSpinnerMaxIsotope = new UiSpinnerInt(2, 0, 10, 1, 1);
        FormEntry feMaxIsotope = new FormEntry(PROP_maxIsotope, "Max isotope error", uiSpinnerMaxIsotope,
                "Precursor isotope error range upper bound");

        uiComboActivation1 = UiUtils.createUiCombo(ActivationTypes.values());
        FormEntry feActivation1 = new FormEntry(PROP_activation1, "First activation type (parent scan)", uiComboActivation1);
        uiComboActivation2 = UiUtils.createUiCombo(ActivationTypes.values());
        FormEntry feActivation2 = new FormEntry(PROP_activation2, "Second activation type (child scan)", uiComboActivation2);

        uiCheckSingleScanType = UiUtils.createUiCheck("Single scan type", false);
        uiCheckSingleScanType.setName(PROP_singleScanType);
        uiCheckSingleScanType.setToolTipText("Use if only one scan type (must be hybrid activation)");
        uiCheckFilterOxonium = UiUtils.createUiCheck("Oxonium filter", true);
        uiCheckFilterOxonium.setName(PROP_filterOxonium);
        uiCheckFilterOxonium.setToolTipText("Filter possible glycan groups by requiring monosaccharide-specific oxonium ions");
        uiSpinnerOxoMinInt = UiSpinnerDouble.builder(0.05, 0, 1, 0.05)
                .setFormat(new DecimalFormat("0.##")).setCols(4).create();
        FormEntry feOxoMinInt = new FormEntry(PROP_oxoMinInt, "Oxonium min. relative abundance", uiSpinnerOxoMinInt, "If using oxonium ion filtering, oxonium ions must be at least this intense. " +
                "Value is ratio of oxonium ion intensity to spectrum base peak intensity");

        String tooltipGlycanDBFile = "Glycan database file in Byonic or pGlyco formats (.txt or .pdb). Will use internal default O-glycan list if not provided.";
        uiTextOGlycanDBFile = FieldWidth.set(UiUtils.uiTextBuilder().cols(85).create(), FieldWidth.FILL);
        FormEntry feGlycanDBFile = mu.feb(PROP_glycoDB, uiTextOGlycanDBFile)
                .label("O-Pair database").tooltip(tooltipGlycanDBFile).create();

        uiTextAllowedSites = UiUtils.uiTextBuilder().cols(10).create();
        FormEntry feAllowedSites = mu.feb(PROP_allowedSites, uiTextAllowedSites)
                .label("Allowed sites").tooltip("Allowed residues. Default: ST").create();

        String tooltipOxoniumFilterFile = "(Optional) Load custom oxonium filter rules from file. Will use default filtering rules if not provided.";
        uiTextOxoRuleFile = FieldWidth.set(UiUtils.uiTextBuilder().cols(59).create(), FieldWidth.FILL);
        List<FileFilter> oxoFilters = new ArrayList<>();
        FileFilter oxoFilter = new FileNameExtensionFilter("Oxonium filtering rules file (tsv)", "tsv");
        oxoFilters.add(oxoFilter);
        FormEntry feOxoFiltersFile = mu.feb(PROP_oxoRulesFile, uiTextOxoRuleFile)
                .label("Custom oxonium filtering rules").tooltip(tooltipOxoniumFilterFile).create();
        JButton btnBrosweOxoRuleFile = feOxoFiltersFile.browseButton("Browse", tooltipOxoniumFilterFile,
                () -> FileChooserUtils.builder("Select custom oxonium filtering rules file")
                        .approveButton("Select").mode(FileChooserUtils.FcMode.FILES_ONLY).acceptAll(false).multi(false).filters(oxoFilters)
                        .paths(Stream.of(Fragpipe.propsVarGet(PROP_oxoRulesFile))).create(),
                paths -> {
                    if (paths != null && !paths.isEmpty()) {
                        String path = paths.get(0).toString();
                        Fragpipe.propsVarSet(PROP_oxoRulesFile, path);
                        uiTextOxoRuleFile.setText(path);
                    }
                });

        // the scan types (Single scan type 16 px after the second), Max Glycans and Allowed sites at the left; the
        // tolerances and isotope errors at the right
        final FormGroup left = new FormGroup(1);
        left.row(feActivation1);
        left.row(feActivation2, uiCheckSingleScanType);
        left.gapBefore(uiCheckSingleScanType, "para");
        final JLabel labelAllowedSites = feAllowedSites.label();
        left.row(feMaxGlycans, labelAllowedSites, feAllowedSites.comp);
        left.gapBefore(labelAllowedSites, "para");
        final FormGroup right = new FormGroup(1);
        right.row(feMS1SpectraTol);
        right.row(feMS2SpectraTol);
        final JLabel labelMaxIsotope = feMaxIsotope.label();
        right.row(feMinIsotope, labelMaxIsotope, feMaxIsotope.comp);
        right.gapBefore(labelMaxIsotope, "para");

        // then the files, across the card: the O-Pair database; the oxonium filter, with the minimum abundance it
        // applies beside it; the custom oxonium filtering rules
        final FormGroup content = new FormGroup(1);
        content.span(FormLayouts.columns(left, right));
        content.unrel().row(feGlycanDBFile);
        content.row(FormGroup.label(uiCheckFilterOxonium), feOxoMinInt.label(), feOxoMinInt.comp);
        content.row(feOxoFiltersFile, btnBrosweOxoRuleFile);
        FormGroup.alignLabels(left, content);
        pContent = content;

        // the note, then what the run check box enables 6 px below it: the note stays enabled, as beside the check box
        final FormGroup block = new FormGroup(1);
        block.span(info);
        block.span(pContent);
        final Card card = new Card(checkRun);
        card.add(block);
        FormLayouts.fill(this, card);
    }

    /** The Run check box, the card's title, and the note under it, which it does not enable. */
    private Note createPanelTop() {
        checkRun = new UiCheck("O-glycan localization (O-Pair)", null, false);
        checkRun.setToolTipText("Run O-Pair"); // its text until it titled the card
        checkRun.setName("run-opair");

        checkRun.addActionListener(e -> {
            if (isRun()) {
                TabMsfragger tabMsfragger = Fragpipe.getStickyStrict(TabMsfragger.class);
                tabMsfragger.setWriteCalMzml(true); // If mass calibration is enabled, let MSFragger write calibrated mzML. If mass calibration is not enable, the calibrated mzML is till not generated.
            }
        });

        // the title names the tool now; the icon keeps the old text
        return new Note("Requires <b>paired scan data</b>.", "O-glycan localization with O-Pair. Requires paired scan data.");
    }

    public boolean isRun() {
        return SwingUtils.isEnabledAndChecked(checkRun);
    }

    @Override
    public void initMore() {

        updateEnabledStatus(this, true);
        super.initMore();
    }

    public OPairParams getOPairParams() {
        OPairParams params = new OPairParams();
        params.setProductPPMtol(uiSpinnerMS2Tol.getActualValue());
        params.setPrecursorPPMtol(uiSpinnerMS1Tol.getActualValue());
        params.setMaxNumGlycans(uiSpinnerMaxGlycans.getActualValue());
        params.setMinIsotope(uiSpinnerMinIsotope.getActualValue());
        params.setMaxIsotope(uiSpinnerMaxIsotope.getActualValue());
        params.setOglycanDB(uiTextOGlycanDBFile.getNonGhostText());
        params.setSingleScanType(uiCheckSingleScanType.isSelected());
        params.setActivation1((String) uiComboActivation1.getSelectedItem());
        params.setActivation2((String) uiComboActivation2.getSelectedItem());
        params.setFilterOxonium(uiCheckFilterOxonium.isSelected());
        params.setOxoRulesFilePath(uiTextOxoRuleFile.getNonGhostText());
        params.setOxoMinInt(uiSpinnerOxoMinInt.getActualValue());
        params.setAllowedSites(uiTextAllowedSites.getNonGhostText());
        return params;
    }

    public void setGlycanDatabase(String glycanDatabase) {
        uiTextOGlycanDBFile.setText(glycanDatabase);
    }
    public void setMaxGlycans(int maxGlycans) {
        uiSpinnerMaxGlycans.setValue(maxGlycans);
    }
}
