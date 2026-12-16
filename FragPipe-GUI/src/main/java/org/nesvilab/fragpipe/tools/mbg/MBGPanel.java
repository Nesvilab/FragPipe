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

package org.nesvilab.fragpipe.tools.mbg;

import org.nesvilab.fragpipe.dialogs.MBGchooseResiduesDialog;
import org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Card;
import org.nesvilab.utils.swing.FieldWidth;
import org.nesvilab.utils.swing.FormEntry;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.JPanelBase;
import org.nesvilab.utils.swing.MigUtils;
import org.nesvilab.utils.swing.UiCheck;
import org.nesvilab.utils.swing.UiSpinnerDouble;
import org.nesvilab.utils.swing.UiSpinnerInt;
import org.nesvilab.utils.swing.UiText;
import org.nesvilab.utils.swing.UiUtils;

import java.awt.*;
import java.awt.event.ActionEvent;
import java.text.DecimalFormat;
import javax.swing.*;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import static org.nesvilab.fragpipe.tabs.TabGlyco.stopJTableEditing;

public class MBGPanel extends JPanelBase {
    private static final Logger log = LoggerFactory.getLogger(org.nesvilab.fragpipe.tools.opair.OPairPanel.class);
    private static final String PREFIX = "mbg.";
    private JPanel pContent;
    private static final MigUtils mu = MigUtils.get();
    private UiCheck checkRun;

    private static final String PROP_minPSMs = "min_psms";
    private static final String PROP_minGlycans = "min_glycans";
    private static final String PROP_maxGlycanQ = "max_glycan_q";
    private static final String PROP_residues_to_add = "residues_to_add";
    private static final String PROP_MBG_FDR = "fdr";
    private static final String PROP_MBG_expand_DB = "expand_db";
    private static final String PROP_MBG_max_skips = "max_skips";
    private static final String PROP_MBG_allow_chimeric = "allow_chimeric";

    private UiSpinnerDouble uiSpinnerMaxQ;
    private UiSpinnerDouble uiSpinnerFDR;
    private UiSpinnerInt uiSpinnerMinPSMs;
    private UiSpinnerInt uiSpinnerMinGlycans;
    private UiSpinnerInt uiSpinnerIntExpandDB;
    private UiText uiTextResiduesToAdd;
    private UiSpinnerInt uiSpinnerIntMaxSkips;
    private UiCheck uiCheckAllowChimeric;

    private final GlycoMassLoader glycoLoader;

    public MBGPanel(GlycoMassLoader glycoLoader) {
        super();
        this.glycoLoader = glycoLoader;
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
     * The card, titled by the Run check box: "MS1 glycoform inference (MBG)" (until now "Run Glycoform inference", its
     * tooltip, and the box's title "MS1 Glycoform Inference"). Under it {@link #pContent}, which the check box enables:
     * two columns of two pairs to a row, the glycan q-value and MBG FDR, then the PSMs and glycans a site needs at the
     * left, the inference steps and skips, then chimeric spectra at the right; then the residues to add, across the
     * card, with Pick residues. The left column and the residues share one label column.
     */
    @Override
    protected void init() {
        createCheckRun();

        uiSpinnerMaxQ = UiSpinnerDouble.builder(0.01, 0, 1.0, 0.01)
                .setFormat(new DecimalFormat("0.00#")).setCols(3).create();
        uiSpinnerMaxQ.setToolTipText("Maximum glycan q-value (from composition assignment) to consider a given glycoPSM as a starting point for glycoform inference");
        FormEntry feMaxQ = new FormEntry(PROP_maxGlycanQ, "Max Glycan q-value",
                uiSpinnerMaxQ);

        uiSpinnerFDR = UiSpinnerDouble.builder(0.01, 0, 1.0, 0.01)
                .setFormat(new DecimalFormat("0.000#")).setCols(4).create();
        uiSpinnerFDR.setToolTipText("FDR for matching between glycans");
        FormEntry feFDR = new FormEntry(PROP_MBG_FDR, "MBG FDR", uiSpinnerFDR);

        uiSpinnerMinPSMs = new UiSpinnerInt(5, 1, 10000, 1);
        uiSpinnerMinPSMs.setToolTipText("Minimum number of glycoPSMs for a given glycosite to perform glycan inference at that site");
        FormEntry feMinPSMs = new FormEntry(PROP_minPSMs, "Min PSMs", uiSpinnerMinPSMs);

        uiSpinnerMinGlycans = new UiSpinnerInt(2, 1, 10000, 1);
        uiSpinnerMinGlycans.setToolTipText("Minimum number of glycans observed at a given glycosite to perform glycan inference at that site");
        FormEntry feMinGlycans = new FormEntry(PROP_minGlycans, "Min Glycans", uiSpinnerMinGlycans);

        uiSpinnerIntExpandDB = new UiSpinnerInt(2, 1, 10, 1);
        uiSpinnerIntExpandDB.setToolTipText("Maximum rounds of inference to perform. If an inferred glycoform is found, allows continuing to further glycoforms from that peak up to this many times.");
        FormEntry feExpandDB = new FormEntry(PROP_MBG_expand_DB, "Max inference step", uiSpinnerIntExpandDB);

        uiSpinnerIntMaxSkips = new UiSpinnerInt(0, 0, 10, 1);
        uiSpinnerIntMaxSkips.setToolTipText("Number of missing glycoforms to allow while expanding database. For example, skips=1 allows one round of continued inference on a missed peak.");
        FormEntry feMaxSkips = new FormEntry(PROP_MBG_max_skips, "Max inference skips", uiSpinnerIntMaxSkips);

        uiCheckAllowChimeric = new UiCheck("Allow inferring chimeric spectra", null, false);
        uiCheckAllowChimeric.setName(PROP_MBG_allow_chimeric);

        // a free-text list: the built-in workflows give it up to 12 residues and mods
        uiTextResiduesToAdd = FieldWidth.set(UiUtils.uiTextBuilder().create(), FieldWidth.FILL);
        FormEntry feResiduesToAdd = mu.feb(PROP_residues_to_add, uiTextResiduesToAdd)
                .label("Residues to add").tooltip("Choose which glycan residues/mods are considered for MBG matching").create();

        JButton btnChooseMBGresidues = new JButton("Pick residues");
        btnChooseMBGresidues.addActionListener(this::actionBtnChooseMBGresidues);
        btnChooseMBGresidues.setToolTipText("Define the glycans and/or mods from the reference tables to search with MBG.\n" +
                "Multi-residue glycan differences are allowed (e.g., HexNAc(1)Hex(1)NeuAc(1) for a LacNAc unit).\n" +
                "The selected glycan differences from parent glycans will be considered for glycan matching.");

        // two pairs to a row in each column
        final FormGroup left = new FormGroup(2);
        left.row(feMaxQ, feFDR);
        left.row(feMinPSMs, feMinGlycans);
        final FormGroup right = new FormGroup(2);
        right.row(feExpandDB, feMaxSkips);
        right.row(uiCheckAllowChimeric);

        final FormGroup content = new FormGroup(1);
        content.span(FormLayouts.columns(left, right));
        content.unrel().row(feResiduesToAdd, btnChooseMBGresidues);
        FormGroup.alignLabels(left, content);
        pContent = content;

        final Card card = new Card(checkRun);
        card.add(pContent);
        FormLayouts.fill(this, card);
    }

    /** The Run check box, the card's title. */
    private void createCheckRun() {
        checkRun = new UiCheck("MS1 glycoform inference (MBG)", null, false);
        checkRun.setToolTipText("Run Glycoform inference"); // its text until it titled the card
        checkRun.setName("run-mbg");
    }

    /**
     * Open the table editor to modify the glycan residue definitions file
     * @param actionEvent
     */
    private void actionBtnChooseMBGresidues(ActionEvent actionEvent) {
        MBGchooseResiduesDialog tableDialog = new MBGchooseResiduesDialog(SwingUtils.findParentFrame(this), glycoLoader, uiTextResiduesToAdd.getNonGhostText());

        tableDialog.setVisible(true);
        if (tableDialog.getDialogResult() != JOptionPane.OK_OPTION) {
            return;
        }

        // get new data
        stopJTableEditing(tableDialog.tableGlycoMods);
        String enabledResidues = tableDialog.tableGlycoMods.model.getMBGresidues();
        uiTextResiduesToAdd.setText(enabledResidues);
    }

    public boolean isRun() {
        return SwingUtils.isEnabledAndChecked(checkRun);
    }

    @Override
    public void initMore() {

        updateEnabledStatus(this, true);
        super.initMore();
    }

    public MBGParams getMBGParams() {
        MBGParams params = new MBGParams();
        params.setFdr(uiSpinnerFDR.getActualValue());
        params.setMaxGlycanQ(uiSpinnerMaxQ.getActualValue());
        params.setMinPSMs(uiSpinnerMinPSMs.getActualValue());
        params.setIntGlycans(uiSpinnerMinGlycans.getActualValue());
        params.setResiduesToAdd(uiTextResiduesToAdd.getNonGhostText());
        params.setExpandDB(uiSpinnerIntExpandDB.getActualValue());
        params.setMaxSkips(uiSpinnerIntMaxSkips.getActualValue());
        params.setAllowChimeric(uiCheckAllowChimeric.isSelected());
        return params;
    }

}
