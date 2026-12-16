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

package org.nesvilab.fragpipe.dialogs;

import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.GlycoModsTable;
import org.nesvilab.fragpipe.api.GlycoModsTableModel;
import org.nesvilab.fragpipe.tabs.TabMsfragger;
import org.nesvilab.fragpipe.tools.fragger.MsfraggerParams;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.*;
import umich.ms.glyco.GlycanMod;
import org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader;
import org.nesvilab.utils.swing.renderers.TableCellDoubleRenderer;
import org.nesvilab.utils.swing.renderers.TableCellIntRenderer;
import org.nesvilab.utils.swing.renderers.TableCellIntSpinnerEditor;
import net.miginfocom.layout.AC;
import net.miginfocom.layout.CC;
import net.miginfocom.layout.LC;
import net.miginfocom.swing.MigLayout;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import javax.swing.*;
import java.text.DecimalFormat;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * The message of the option pane "Glycan database options", shown after a glycan database is read
 * ({@code GlycoMassLoader.loadGlycansHelper}): the glycan modifications to add, the combinations and the mass filter,
 * and the sites and ions each glycan offset gets. The controls are remembered between loads ({@link #saveSettings}).
 */
public class GlycanLoaderFollowupPanel extends JPanelWithEnablement {
    private UiSpinnerDouble maxOffsetMass;
    private UiSpinnerDouble minOffsetMass;
    private UiSpinnerInt maxOffsetCombos;
    private UiSpinnerInt maxModsCombos;
    private UiCheck filterMass;
    private UiCheck useDetailedOffsets;
    private UiCheck uiChecknGlycan;
    private UiText uiTextAllowedSites;
    private UiRadio uiRadioCommonYIons;
    private UiSpinnerInt uiSpinnerIntNumCommonYIons;
    private UiRadio uiRadioMaxYMass;
    private UiSpinnerDouble uiSpinnerDoubleMaxYMass;
    private UiRadio uiRadioNoYIons;
    private List<JCheckBox> fragmentMassChecks;
    private JCheckBox fragmentCheck0;
    private JCheckBox fragmentCheck203;
    public GlycoModsTable tableGlycoMods;
    private final GlycoMassLoader glycoLoader;
    private JPanel pDetailedOffsets;
    /** Controls remembered between glycan database loads, by their key (after {@link #PROP_PREFIX}), in restore order */
    private final Map<String, JComponent> persistedControls = new LinkedHashMap<>();

    private static final Logger log = LoggerFactory.getLogger(GlycanLoaderFollowupPanel.class);
    private static final String[] TABLE_MODS_COL_NAMES = {"Enabled", "Name", "Mass", "Site(s)", "is variable?", "Max occurrences"};
    public static final String TAB_PREFIX = "glycan-database.";
    /** The title of the option pane the panel is the message of. */
    public static final String TITLE = "Glycan database options";
    /**
     * The rows the table of glycan modifications shows where the screen has the room; on a smaller screen it gives up
     * rows so that the window fits the work area ({@link WorkArea#capScroll}).
     */
    static final int MODS_ROWS = 8;
    /** Prefix of the runtime cache properties holding the settings from the last glycan database load */
    private static final String PROP_PREFIX = "glycoloader.options.";
    private static final String PROP_MODS = PROP_PREFIX + "mods";
    private static final String DEFAULT_SITES_NGLYCAN = "{N[^P][ST]}";
    private static final String DEFAULT_SITES_OGLYCAN = "ST";
    /** Key of the "None" Y-ion choice; settings saved before it existed keep the glycan type's default Y-ion choice */
    private static final String KEY_NO_Y_IONS = "y-ions-none";
    private static final List<String> Y_ION_CHOICE_KEYS = java.util.Arrays.asList("y-ions-most-common", "y-ions-below-mass", KEY_NO_Y_IONS);

    public GlycanLoaderFollowupPanel(GlycoMassLoader loader) {
        this.glycoLoader = loader;
        init();
    }

    /**
     * One surface, the message of an option pane (GUI-LAYOUT.md, section 1, Dialogs), in three groups: the table of
     * glycan modifications, which takes the room the window gains; the combinations and the mass filter; and the group
     * that "Give each glycan offset its sites and ions" titles and enables, its rows (N-glycan, Allowed sites, Y ions,
     * Fragment remainder mass) in {@link #pDetailedOffsets}. The last two groups share one label column.
     */
    private void init() {
        maxOffsetCombos = new UiSpinnerInt(1, 1, 100, 1, 2);
        String maxOffsetsTooltip = "Generates combinations of provided glycans up to the max number (if >1)." +
                "\nUse to search for multiple glycans per peptide." +
                "\nNOT recommended for N-glycans." +
                "\nWARNING: modifications must be labile for >1 offset per peptide to be found!";
        FormEntry feMaxCombos = Fragpipe.feNoCache(maxOffsetCombos, "Max Combinations of Glycans", Fragpipe.PROP_NOCACHE)
                .label("Max combinations of glycans").tooltip(maxOffsetsTooltip).create();

        maxModsCombos = new UiSpinnerInt(1, 1, 100, 1, 2);
        String maxModsTooltip = "Allow up to this many modifications to be combined (if mods are enabled)." +
                "\nNote: modifications are applied after glycan combinations are calculated.";
        FormEntry feMaxModsCombos = Fragpipe.feNoCache(maxModsCombos, "Max Combinations of Glycan Mods", Fragpipe.PROP_NOCACHE)
                .label("Max combinations of glycan mods").tooltip(maxModsTooltip).create();

        minOffsetMass = new UiSpinnerDouble(100, -10000, 10000, 1,0, new DecimalFormat("0") );
        maxOffsetMass = new UiSpinnerDouble(3000, -10000, 10000, 1,0, new DecimalFormat("0") );
        String maxMassTooltip = "Filter loaded glycans and combinations to the specified mass range (if enabled).";
        FormEntry feMinMass = Fragpipe.feNoCache(minOffsetMass, "Min Mass", Fragpipe.PROP_NOCACHE)
                .label("Min mass").tooltip(maxMassTooltip).create();
        FormEntry feMaxMass = Fragpipe.feNoCache(maxOffsetMass, "Max Mass", Fragpipe.PROP_NOCACHE)
                .label("Max mass").tooltip(maxMassTooltip).create();
        filterMass = UiUtils.createUiCheck("Filter glycans by mass", false);

        // detailed offsets section
        useDetailedOffsets = UiUtils.createUiCheck("Give each glycan offset its sites and ions", true);
        useDetailedOffsets.setToolTipText(SwingUtils.makeHtml("Checked: each glycan's MSFragger mass offset is limited to the allowed sites\n"
                + "and gets the glycan's diagnostic (oxonium) ions, Y ions, and fragment remainders, set below, for a labile glycan search.\n"
                + "Unchecked: the glycans are added as plain mass offsets, allowed anywhere and without ions.\n"
                + "Either way, they can be edited afterwards in the MSFragger tab's mass offsets."));
        uiChecknGlycan = UiUtils.createUiCheck("N-glycan", true);
        uiTextAllowedSites = new UiText(DEFAULT_SITES_NGLYCAN);
        uiTextAllowedSites.setColumns(6);
        FormEntry feAllowedSites = Fragpipe.feNoCache(uiTextAllowedSites, "Allowed glycan sites", Fragpipe.PROP_NOCACHE)
                .label("Allowed sites").tooltip("Residues where glycan attachment is allowed.").create();
        String yIonsTooltip = "Y ions (peptide + part of the glycan) to consider when matching glycan fragments during MSFragger only " +
                "(all Y ions are considered during downstream composition assignment).\nY0 (the intact peptide) is always included.";
        uiRadioCommonYIons = new UiRadio("Most common", null, true);
        uiSpinnerIntNumCommonYIons = new UiSpinnerInt(GlycoMassLoader.getDefaultNumCommonYIons(true), 0, GlycoMassLoader.getCommonYIons(true).size(), 1, 3);
        String commonYIonsTooltip = yIonsTooltip + "\n\nUse this many of the most common Y ions, keeping only those each glycan can produce." +
                "\nN-glycans (default " + GlycoMassLoader.DEFAULT_NUM_COMMON_Y_IONS_NGLYCAN + "), in order: " + String.join(", ", GlycoMassLoader.COMMON_Y_IONS_NGLYCAN) +
                "\nOther glycans, e.g. O-glycans (default " + GlycoMassLoader.DEFAULT_NUM_COMMON_Y_IONS_OGLYCAN + "), in order: " + String.join(", ", GlycoMassLoader.COMMON_Y_IONS_OGLYCAN);
        uiRadioCommonYIons.setToolTipText(SwingUtils.makeHtml(commonYIonsTooltip));
        uiSpinnerIntNumCommonYIons.setToolTipText(SwingUtils.makeHtml(commonYIonsTooltip));
        uiRadioMaxYMass = new UiRadio("All below mass", null, false);
        uiSpinnerDoubleMaxYMass = new UiSpinnerDouble(900, 0, 10000, 100, 0, new DecimalFormat("0"));
        String maxYMassTooltip = yIonsTooltip + "\n\nUse all Y ions each glycan can produce that are lighter than this mass." +
                "\nLarge values (>1000) here will generally reduce search speed and sensitivity.";
        uiRadioMaxYMass.setToolTipText(SwingUtils.makeHtml(maxYMassTooltip));
        uiSpinnerDoubleMaxYMass.setToolTipText(SwingUtils.makeHtml(maxYMassTooltip));
        uiRadioNoYIons = new UiRadio("None", null, false);
        uiRadioNoYIons.setToolTipText(SwingUtils.makeHtml("No Y ions: the glycan offsets get no peptide remainders, so MSFragger does not search Y ions"
                + "\n(it searches them for every offset with peptide remainders). They still get their diagnostic ions and fragment remainders."
                + "\nDefault for glycans other than N-glycans, e.g. O-glycans."));
        ButtonGroup yIonsGroup = new ButtonGroup();
        yIonsGroup.add(uiRadioCommonYIons);
        yIonsGroup.add(uiRadioMaxYMass);
        yIonsGroup.add(uiRadioNoYIons);
        uiChecknGlycan.addItemListener(e -> updateDefaultsForGlycanType());
        JLabel labelYIons = new JLabel("Y ions");
        labelYIons.setToolTipText(SwingUtils.makeHtml(yIonsTooltip));
        fragmentCheck0 = new JCheckBox("0");
        fragmentCheck203 = new JCheckBox("203.07937");
        fragmentCheck203.setSelected(true);
        fragmentMassChecks = new java.util.ArrayList<>();
        fragmentMassChecks.add(fragmentCheck0);
        fragmentMassChecks.add(fragmentCheck203);

        tableGlycoMods = createTableGlycoMods();
        // the Enabled column's least and most width, then every column as wide as its widest cell (the table is as wide
        // as the groups under it)
        TabMsfragger.setJTableColSize(tableGlycoMods, 0, 20, 150, 50);
        Dialogs.visibleRows(tableGlycoMods, MODS_ROWS);
        final FormGroup mods = new FormGroup("Define glycan modifications (optional)");
        mods.spanToBottom(WorkArea.capScroll(new JScrollPane(tableGlycoMods, JScrollPane.VERTICAL_SCROLLBAR_AS_NEEDED,
                JScrollPane.HORIZONTAL_SCROLLBAR_AS_NEEDED)));

        final FormGroup combos = new FormGroup("Glycan combinations and filtering");
        combos.row(feMaxCombos);
        combos.row(feMaxModsCombos);
        final JLabel labelMaxMass = feMaxMass.label();
        combos.row(FormGroup.label(filterMass), feMinMass.label(), minOffsetMass, labelMaxMass, maxOffsetMass);
        combos.gapBefore(labelMaxMass, "para");

        // the container the check box enables, which does not hold it: the check box titles its group
        final FormGroup detailed = new FormGroup(1);
        detailed.row(uiChecknGlycan);
        detailed.row(feAllowedSites);
        detailed.row(FormGroup.label(labelYIons), uiRadioCommonYIons, uiSpinnerIntNumCommonYIons, uiRadioMaxYMass,
                uiSpinnerDoubleMaxYMass, uiRadioNoYIons);
        detailed.gapBefore(uiRadioMaxYMass, "para");
        detailed.gapBefore(uiRadioNoYIons, "para");
        detailed.row("Fragment remainder mass", fragmentCheck0, fragmentCheck203);
        pDetailedOffsets = detailed;
        final FormGroup detailedGroup = new FormGroup(useDetailedOffsets, 1);
        detailedGroup.span(pDetailedOffsets);
        FormGroup.alignLabels(combos, detailed);

        // the table takes the room the window gains; the groups are 16 px apart
        setLayout(new MigLayout(new LC().insets("0").fill().wrapAfter(1).hideMode(3), new AC().grow().fill(),
                new AC().grow().fill().gap("para").gap("para")));
        add(mods, new CC().grow().push());
        add(combos);
        add(detailedGroup);

        initMore();
    }

    private void initMore() {
        SwingUtils.setEnablementUpdater(this, pDetailedOffsets, useDetailedOffsets);

        // N-glycan mode first: changing it resets the glycan type-specific controls, which are then restored after it
        persistedControls.put("n-glycan", uiChecknGlycan);
        persistedControls.put("max-glycan-combos", maxOffsetCombos);
        persistedControls.put("max-mod-combos", maxModsCombos);
        persistedControls.put("filter-mass", filterMass);
        persistedControls.put("min-mass", minOffsetMass);
        persistedControls.put("max-mass", maxOffsetMass);
        persistedControls.put("detailed-offsets", useDetailedOffsets);
        persistedControls.put("allowed-sites", uiTextAllowedSites);
        // both radios: deselecting a radio in a ButtonGroup does nothing, so the selected one is what gets restored
        persistedControls.put("y-ions-most-common", uiRadioCommonYIons);
        persistedControls.put("num-common-y-ions", uiSpinnerIntNumCommonYIons);
        persistedControls.put("y-ions-below-mass", uiRadioMaxYMass);
        persistedControls.put("max-y-mass", uiSpinnerDoubleMaxYMass);
        persistedControls.put(KEY_NO_Y_IONS, uiRadioNoYIons);
        for (JCheckBox cb : fragmentMassChecks) {
            persistedControls.put("fragment-remainder." + cb.getText(), cb);
        }
        loadSavedSettings();
    }

    /**
     * Remember the current settings to initialize the panel with at the next glycan database load (including in later
     * FragPipe sessions). Call when the user accepts the panel.
     */
    public void saveSettings() {
        for (Map.Entry<String, JComponent> e : persistedControls.entrySet()) {
            Fragpipe.propsVarSet(PROP_PREFIX + e.getKey(), SwingUtils.valueGet(e.getValue()));
        }
        Fragpipe.propsVarSet(PROP_MODS, tableGlycoMods.model.getModSettings());
    }

    /**
     * Initialize the controls with the settings saved at the last glycan database load, if any. Controls without a saved
     * value keep their defaults.
     */
    private void loadSavedSettings() {
        boolean savedYIonChoice = Fragpipe.propsVarGet(PROP_PREFIX + KEY_NO_Y_IONS) != null;
        for (Map.Entry<String, JComponent> e : persistedControls.entrySet()) {
            if (!savedYIonChoice && Y_ION_CHOICE_KEYS.contains(e.getKey())) {
                continue;
            }
            String value = Fragpipe.propsVarGet(PROP_PREFIX + e.getKey());
            if (value != null) {
                try {
                    SwingUtils.valueSet(e.getValue(), value);
                } catch (IllegalArgumentException ex) {
                    log.warn("Could not restore saved glycan database option {} from value [{}]", e.getKey(), value, ex);
                }
            }
        }
        String mods = Fragpipe.propsVarGet(PROP_MODS);
        if (mods != null) {
            try {
                tableGlycoMods.model.applyModSettings(mods);
            } catch (NumberFormatException ex) {
                log.warn("Could not restore saved glycan mods table settings", ex);
            }
        }
    }

    /**
     * N-glycan and other glycans have their own defaults for allowed sites, Y ions (most common for N-glycans, none for
     * others), common Y ions, and fragment remainder masses. Switch each setting to the new type's default unless it was
     * changed from the previous type's default.
     */
    private void updateDefaultsForGlycanType() {
        boolean nGlycan = uiChecknGlycan.isSelected();

        String prevDefaultSites = nGlycan ? DEFAULT_SITES_OGLYCAN : DEFAULT_SITES_NGLYCAN;
        if (uiTextAllowedSites.getNonGhostText().trim().equals(prevDefaultSites)) {
            uiTextAllowedSites.setText(nGlycan ? DEFAULT_SITES_NGLYCAN : DEFAULT_SITES_OGLYCAN);
        }

        // N-glycan default: the most common Y ions. Others: no Y ions
        if (nGlycan ? uiRadioNoYIons.isSelected() : uiRadioCommonYIons.isSelected()) {
            (nGlycan ? uiRadioCommonYIons : uiRadioNoYIons).setSelected(true);
        }

        // N-glycan default: 203 (HexNAc) only. O-glycan default: 0 only
        if (fragmentCheck0.isSelected() == nGlycan && fragmentCheck203.isSelected() == !nGlycan) {
            fragmentCheck0.setSelected(!nGlycan);
            fragmentCheck203.setSelected(nGlycan);
        }

        int maxCommonYs = GlycoMassLoader.getCommonYIons(nGlycan).size();
        int numCommonYs = uiSpinnerIntNumCommonYIons.getActualValue();
        numCommonYs = numCommonYs == GlycoMassLoader.getDefaultNumCommonYIons(!nGlycan) ? GlycoMassLoader.getDefaultNumCommonYIons(nGlycan) : Math.min(numCommonYs, maxCommonYs);
        SpinnerNumberModel model = (SpinnerNumberModel) uiSpinnerIntNumCommonYIons.getModel();
        model.setMaximum(maxCommonYs);
        model.setValue(numCommonYs);
    }

    private GlycoModsTable createTableGlycoMods() {
        Object[][] data = convertGlycoModsToData(glycoLoader.glycanModDefinitions);
        GlycoModsTableModel m = new GlycoModsTableModel(
                TABLE_MODS_COL_NAMES,
                new Class<?>[]{Boolean.class, String.class, Float.class, String.class, Boolean.class, Integer.class},
                new boolean[]{true, false, false, true, true, true},
                data);
        final GlycoModsTable t = new GlycoModsTable(m, TABLE_MODS_COL_NAMES, GlycanLoaderFollowupPanel::convertGlycoModsToData);
        Fragpipe.rename(t, "table.glyco-mods", TAB_PREFIX);

        t.setToolTipText("");
        t.setDefaultRenderer(Float.class, new TableCellDoubleRenderer());
        t.setDefaultRenderer(Integer.class, new TableCellIntRenderer());

        // set cell editor for max occurs for var mods
        DefaultCellEditor cellEditorMaxOccurs = new TableCellIntSpinnerEditor(0, 5, 1);
        t.setDefaultEditor(Integer.class, cellEditorMaxOccurs);
        t.setFillsViewportHeight(true);

        return t;
    }

    private static Object[][] convertGlycoModsToData(List<GlycanMod> mods) {
        Object[][] data = new Object[MsfraggerParams.VAR_MOD_COUNT_MAX][TABLE_MODS_COL_NAMES.length];
        for (int i = 0; i < data.length; i++) {
            data[i][0] = false;
            for (int j = 1; j < TABLE_MODS_COL_NAMES.length; j++) {
                data[i][j] = null;
            }
        }
        if (mods.size() > data.length) {
            throw new IllegalStateException("loaded mods list length is longer than currently supported");
        }

        for (int i = 0; i < mods.size(); i++) {
            GlycanMod m = mods.get(i);
            String[] reqResStrs = new String[m.requiredRes.size()];
            for (int k = 0; k < m.requiredRes.size(); k++) {
                reqResStrs[k] = m.requiredRes.get(k).name;
            }
            data[i][0] = m.isEnabled;
            data[i][1] = m.name;
            data[i][2] = m.mass;
            data[i][3] = String.join(",", reqResStrs);
            data[i][4] = m.isVariable;
            data[i][5] = m.maxAllowed;
        }
        return data;
    }

    // Check if any glycan mods have been enabled in the table
    public boolean isGlycanModsChanged() {
        List<GlycanMod> tableMods = tableGlycoMods.model.getModifications(glycoLoader);
        for (GlycanMod mod: tableMods) {
            if (mod.isEnabled) {
                return true;
            }
        }
        return false;
    }

    public int getMaxCombos() {
        return maxOffsetCombos.getActualValue();
    }
    public int getMaxModCombos() {
        return maxModsCombos.getActualValue();
    }
    public boolean useMassFilter() { return filterMass.isSelected(); }
    public boolean useDetailedOffests() { return useDetailedOffsets.isSelected(); }
    public double getMaxMass() {
        return maxOffsetMass.getActualValue();
    }
    public double getMinMass() {
        return minOffsetMass.getActualValue();
    }

    public boolean isNglycanMode() {
        return uiChecknGlycan.isSelected();
    }

    public String getUiTextAllowedSites() {
        // todo: string checking
        return uiTextAllowedSites.getNonGhostText();
    }

    /** @return false if the glycan offsets get no Y ions (peptide remainders) */
    public boolean searchYIons() {
        return !uiRadioNoYIons.isSelected();
    }

    /**
     * @return true to use the most common Y ions ({@link #getNumCommonYIons()}), false for all below {@link #getMaxYmass()}
     */
    public boolean useCommonYIons() {
        return uiRadioCommonYIons.isSelected();
    }

    public int getNumCommonYIons() {
        return uiSpinnerIntNumCommonYIons.getActualValue();
    }

    public double getMaxYmass() {
        return uiSpinnerDoubleMaxYMass.getActualValue();
    }

    /**
     * @return comma-separated list of all selected fragment remainder masses, or an empty string if none are selected
     */
    public String getFragmentMassesFromChecks() {
        List<String> selected = new java.util.ArrayList<>();
        for (JCheckBox cb : fragmentMassChecks) {
            if (cb.isSelected()) {
                selected.add(cb.getText());
            }
        }
        return String.join(",", selected);
    }
}
