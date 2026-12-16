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

import static org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.COL_ALTERNATE_NAMES;
import static org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.COL_COMMENT;
import static org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.COL_COMPOSITION;
import static org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.COL_DIAGNOSTIC;
import static org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.COL_ELEMENTAL;
import static org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.COL_INTRINSIC_CHARGE;
import static org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.COL_LABILE;
import static org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.COL_MASS;
import static org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.COL_MASS_ADJUSTMENT;
import static org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.COL_MZ;
import static org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.COL_NAME;
import static org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.COL_OXONIUM_IONS;
import static org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.COL_REQUIRED_RESIDUES;
import static org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.COL_REQUIREMENT;

import java.awt.Component;
import java.awt.Desktop;
import java.awt.Window;
import java.awt.event.KeyEvent;
import java.awt.event.WindowAdapter;
import java.awt.event.WindowEvent;
import java.io.IOException;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.stream.Collectors;
import javax.swing.AbstractCellEditor;
import javax.swing.DefaultCellEditor;
import javax.swing.DefaultComboBoxModel;
import javax.swing.JButton;
import javax.swing.JCheckBox;
import javax.swing.JComboBox;
import javax.swing.JComponent;
import javax.swing.JDialog;
import javax.swing.JLabel;
import javax.swing.JOptionPane;
import javax.swing.JPanel;
import javax.swing.JPopupMenu;
import javax.swing.JTabbedPane;
import javax.swing.JTable;
import javax.swing.KeyStroke;
import javax.swing.SwingConstants;
import javax.swing.SwingUtilities;
import javax.swing.event.PopupMenuEvent;
import javax.swing.event.PopupMenuListener;
import javax.swing.table.DefaultTableCellRenderer;
import javax.swing.table.TableCellEditor;
import net.miginfocom.layout.CC;
import net.miginfocom.swing.MigLayout;
import org.nesvilab.fragpipe.api.GlycanDefinitionsTableModel;
import org.nesvilab.fragpipe.api.GlycanDefinitionsTableModel.Column;
import org.nesvilab.fragpipe.cmd.ToolingUtils;
import org.nesvilab.fragpipe.theme.Spacing;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinition;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.Issue;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.Severity;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.Table;
import org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader;
import org.nesvilab.fragpipe.tools.glyco.OxoniumIonDefinition;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Dialogs;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.Note;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * Editor for the three glycan definition tables used by all glyco tools: residues (monosaccharides), modifications,
 * and oxonium ions. The tables are checked against each other as they are edited (see
 * {@link GlycanDefinitionsCheck}); oxonium ions are paired with their residue or mod, renaming a residue or mod
 * updates the references to it, and removing one offers to remove its oxonium ions. Saving writes the internal
 * definition files.
 */
public class GlycanDefinitionsEditorDialog extends JDialog {

    private static final Logger log = LoggerFactory.getLogger(GlycanDefinitionsEditorDialog.class);
    /** The window's title. */
    static final String TITLE = "Glycan definitions";
    /** The title of the help window of the editor as a whole ({@link #HELP_OVERVIEW}). */
    static final String HELP_TITLE = "Glycan definitions help";

    private final Path dir;
    private final List<GlycanDefinition> initialResidues;
    private final List<GlycanDefinition> initialMods;
    private final List<OxoniumIonDefinition> initialOxoniumIons;
    private final GlycanDefinitionsTableModel<GlycanDefinition> residuesModel;
    private final GlycanDefinitionsTableModel<GlycanDefinition> modsModel;
    private final GlycanDefinitionsTableModel<OxoniumIonDefinition> oxoniumModel;
    private GlycanDefinitionsTablePanel<GlycanDefinition> residuesPanel;
    private GlycanDefinitionsTablePanel<GlycanDefinition> modsPanel;
    private GlycanDefinitionsTablePanel<OxoniumIonDefinition> oxoniumPanel;
    private GlycanDefinitionsCheck check;
    private final JTabbedPane tabs = new JTabbedPane();
    private final JLabel summaryLabel = new JLabel();
    /** What the last action did: one line or two, so a new text lays the dialog out again ({@link #setStatus}). */
    private final JLabel statusLabel = GlycanEditorUi.status("");
    private boolean saved;

    /**
     * Edit the definition files in {@code dir}.
     * @param initialTab the table to show first
     * @return true if changes were saved
     */
    public static boolean edit(Component parent, Path dir, Table initialTab) {
        List<GlycanDefinition> residues;
        List<GlycanDefinition> mods;
        List<OxoniumIonDefinition> oxoniumIons;
        try {
            residues = GlycanDefinition.readResidues(dir.resolve(GlycoMassLoader.GLYCAN_RESIDUES_NAME));
            mods = GlycanDefinition.readMods(dir.resolve(GlycoMassLoader.GLYCAN_MODS_NAME));
            oxoniumIons = OxoniumIonDefinition.read(dir.resolve(GlycoMassLoader.OXONIUM_IONS_NAME));
        } catch (IOException ex) {
            log.error("Could not read the glycan definition files in {}", dir, ex);
            SwingUtils.showErrorDialog(parent, "Could not read the glycan definition files in " + dir + ":\n" + ex.getMessage(),
                    "Glycan definitions");
            return false;
        }
        GlycanDefinitionsEditorDialog d = new GlycanDefinitionsEditorDialog(SwingUtils.findParentFrame(parent), dir, residues, mods, oxoniumIons);
        d.tabs.setSelectedIndex(initialTab.ordinal());
        d.setVisible(true);
        return d.saved;
    }

    GlycanDefinitionsEditorDialog(Window owner, Path dir, List<GlycanDefinition> residues, List<GlycanDefinition> mods,
                                  List<OxoniumIonDefinition> oxoniumIons) {
        super(owner, TITLE, ModalityType.APPLICATION_MODAL);
        this.dir = dir;
        this.initialResidues = residues;
        this.initialMods = mods;
        this.initialOxoniumIons = oxoniumIons;
        residuesModel = new GlycanDefinitionsTableModel<>(GlycanDefinition::copy, definitionColumns(false));
        modsModel = new GlycanDefinitionsTableModel<>(GlycanDefinition::copy, definitionColumns(true));
        oxoniumModel = new GlycanDefinitionsTableModel<>(OxoniumIonDefinition::copy, oxoniumColumns());
        residuesModel.setRows(residues);
        modsModel.setRows(mods);
        oxoniumModel.setRows(oxoniumIons);
        recheck();
        init();
        refresh();
        // packed once the summary, the tab titles and the issues have their text, which gives them their height
        pack();
        setLocationRelativeTo(getOwner());
    }

    boolean isSaved() {
        return saved;
    }

    GlycanDefinitionsTableModel<GlycanDefinition> getResiduesModel() {
        return residuesModel;
    }

    GlycanDefinitionsTableModel<GlycanDefinition> getModsModel() {
        return modsModel;
    }

    GlycanDefinitionsTableModel<OxoniumIonDefinition> getOxoniumModel() {
        return oxoniumModel;
    }

    GlycanDefinitionsCheck getCheck() {
        return check;
    }

    /**
     * One surface in the page insets (GUI-LAYOUT.md, section 1, Dialogs): the explanation and the help button, the
     * three tables' tabs, which take the room the window has, then the summary and the status line, and Open folder,
     * Save and Cancel at the right. Each tab's table shows {@value GlycanDefinitionsTablePanel#VISIBLE_ROWS} rows where
     * the screen has the room; on a smaller screen it gives up rows so that the window fits the work area.
     */
    private void init() {
        setIconImages(ToolingUtils.loadIcon());

        final Note intro = new Note("These tables define the building blocks of glycan compositions and the oxonium ions "
                + "they produce, for MSFragger glyco searches, GlycoShepherd, O-Pair, MBG, GlycoReporter, and Skyline export. "
                + "Hover over a column header for what it means, and over a highlighted cell for what is wrong with it.");
        final JButton help = GlycanEditorUi.helpButton("How the glycan definitions work", HELP_TITLE, HELP_OVERVIEW);

        residuesPanel = new GlycanDefinitionsTablePanel<>(Table.RESIDUES, residuesModel, () -> check,
                "Monosaccharide residues that glycan compositions are built from, e.g. HexNAc and Hex in HexNAc(2)Hex(5). "
                        + "Every residue a glycan database uses must be defined here (or as a modification).",
                helpTitle(Table.RESIDUES), HELP_RESIDUES);
        residuesPanel.newRowFactory = selected -> new GlycanDefinition();
        residuesPanel.beforeRemove = rows -> confirmRemove(Table.RESIDUES, rows);
        residuesPanel.addToolbarButton("Add oxonium ion", "Add an oxonium ion for each selected residue to the Oxonium ions table, "
                + "for example after adding a new residue.", () -> addOxoniumIons(Table.RESIDUES));

        modsPanel = new GlycanDefinitionsTablePanel<>(Table.MODS, modsModel, () -> check,
                "Modifications of glycans (e.g. phosphorylation, sulfation) and adducts (e.g. Na+). When loading a glycan database, "
                        + "the modifications you enable are added to its glycans as extra residues, e.g. HexNAc(2)Hex(5)Phospho(1).",
                helpTitle(Table.MODS), HELP_MODS);
        modsPanel.newRowFactory = selected -> new GlycanDefinition();
        modsPanel.beforeRemove = rows -> confirmRemove(Table.MODS, rows);
        modsPanel.addToolbarButton("Add oxonium ion", "Add an oxonium ion for each selected modification to the Oxonium ions table.",
                () -> addOxoniumIons(Table.MODS));

        oxoniumPanel = new GlycanDefinitionsTablePanel<>(Table.OXONIUM, oxoniumModel, () -> check,
                "Oxonium ions: small glycan fragment ions (e.g. HexNAc at m/z 204.087) seen in glycopeptide spectra. Each belongs "
                        + "to a residue or modification and is only expected for glycans containing it. Diagnostic ions show "
                        + "that their residue is present and are used in MSFragger glyco searches and GlycoShepherd scoring.",
                helpTitle(Table.OXONIUM), HELP_OXONIUM);
        oxoniumPanel.newRowFactory = selected -> {
            OxoniumIonDefinition ion = new OxoniumIonDefinition();
            if (selected >= 0) {
                ion.requirement = oxoniumModel.getRow(selected).requirement;
            }
            return ion;
        };

        setUpEditors();
        tabs.addTab(Table.RESIDUES.title, residuesPanel);
        tabs.addTab(Table.MODS.title, modsPanel);
        tabs.addTab(Table.OXONIUM.title, oxoniumPanel);

        final JPanel body = new JPanel(new MigLayout("insets 0, fill, wrap 1, hidemode 3", "[grow, fill]",
                "[]unrel[grow, fill]unrel[]"));
        body.setOpaque(false);
        body.add(MassOffsetsEditorDialog.noteAndButton(intro, help));
        body.add(tabs, new CC().grow().push());
        body.add(MassOffsetsEditorDialog.beside(summaryLabel, statusLabel));

        JButton openFolder = SwingUtils.createButtonOpenInFileManager(this, "Open folder", () -> dir);
        openFolder.setToolTipText(SwingUtils.makeHtml("Open the folder with the definition files:\n" + dir));
        JButton save = new JButton("Save");
        save.setToolTipText("Save all three tables to the internal definition files");
        save.addActionListener(e -> onSave());
        JButton cancel = new JButton("Cancel");
        cancel.addActionListener(e -> onCancel());
        // Open folder, Save, Cancel on every platform: the old footer tagged Save "ok" and Cancel "cancel" but gave each a
        // cell of its own, and MigLayout puts tagged buttons in the platform's order only within one cell
        final JPanel content = Dialogs.resizable(Dialogs.content(body, openFolder, save, cancel));

        setContentPane(content);
        getRootPane().setDefaultButton(null);
        setDefaultCloseOperation(DO_NOTHING_ON_CLOSE);
        addWindowListener(new WindowAdapter() {
            @Override
            public void windowClosing(WindowEvent e) {
                onCancel();
            }
        });
        content.registerKeyboardAction(e -> onCancel(), KeyStroke.getKeyStroke(KeyEvent.VK_ESCAPE, 0), JComponent.WHEN_IN_FOCUSED_WINDOW);

        residuesModel.addTableModelListener(e -> refreshAfterEdit());
        modsModel.addTableModelListener(e -> refreshAfterEdit());
        oxoniumModel.addTableModelListener(e -> refreshAfterEdit());
        residuesModel.addEditListener((row, column, oldValue, newValue) -> onDefinitionEdited(Table.RESIDUES, row, column, oldValue, newValue));
        modsModel.addEditListener((row, column, oldValue, newValue) -> onDefinitionEdited(Table.MODS, row, column, oldValue, newValue));
    }

    /** The title of the help window of {@code table}'s tab. */
    private static String helpTitle(Table table) {
        return table.title + " help";
    }

    private void setUpEditors() {
        for (GlycanDefinitionsTablePanel<GlycanDefinition> p : Arrays.asList(residuesPanel, modsPanel)) {
            JTable t = p.getTable();
            t.getColumnModel().getColumn(p.getModel().indexOf(COL_OXONIUM_IONS)).setCellRenderer(new OxoniumCountRenderer());
        }
        JTable mods = modsPanel.getTable();
        mods.getColumnModel().getColumn(modsModel.indexOf(COL_REQUIRED_RESIDUES)).setCellEditor(new RequiredResiduesEditor());

        JTable oxonium = oxoniumPanel.getTable();
        oxonium.getColumnModel().getColumn(oxoniumModel.indexOf(COL_REQUIREMENT)).setCellEditor(new NameComboEditor());
        oxonium.getColumnModel().getColumn(oxoniumModel.indexOf(COL_REQUIREMENT)).setCellRenderer(new RequirementRenderer());
        oxonium.getColumnModel().getColumn(oxoniumModel.indexOf(COL_MZ)).setCellRenderer(new MzRenderer());
    }

    private Column<GlycanDefinition>[] definitionColumns(boolean isMod) {
        String what = isMod ? "modification" : "residue";
        List<Column<GlycanDefinition>> columns = new ArrayList<>();
        columns.add(new Column<>(COL_NAME, "Name", String.class, 110, isMod
                ? "Required. The name glycan compositions use for this modification, e.g. Phospho in HexNAc(2)Hex(5)Phospho(1).\n"
                + "Letters, digits, and underscores only. Names are matched ignoring case and must be unique."
                : "Required. The name glycan compositions use for this residue, e.g. HexNAc in HexNAc(2)Hex(5).\n"
                + "Letters, digits, and underscores only. Names are matched ignoring case and must be unique.",
                (i, d) -> d.name, (d, v) -> d.name = clean(v)));
        columns.add(new Column<>(COL_MASS, "Mass (Da)", Double.class, 95, isMod
                ? "Required. Monoisotopic mass the modification adds to a glycan (can be negative).\n"
                + "For a charged adduct that replaces protons, the adduct minus that many H, e.g. Na: 22.98977 - 1.00783 = 21.98194.\n"
                + "Filled in from the elemental composition and intrinsic charge if left empty."
                : "Required. Monoisotopic mass of the residue as part of a glycan, i.e. the free monosaccharide minus H2O,\n"
                + "e.g. 162.05282 for Hex. Filled in from the elemental composition if left empty.",
                (i, d) -> d.mass, (d, v) -> d.mass = (Double) v));
        columns.add(new Column<>(COL_LABILE, "Labile", Boolean.class, 55,
                "Check if this " + what + " is usually lost from glycopeptide fragment ions (e.g. sialic acids, sulfation).\n"
                        + "Y ions (peptide plus part of the glycan) are generated without labile residues.",
                (i, d) -> d.labile, (d, v) -> d.labile = Boolean.TRUE.equals(v)));
        columns.add(new Column<>(COL_ALTERNATE_NAMES, "Alternate names", String.class, 210,
                "Optional, comma-separated. Other names glycan databases and oxonium ions may use for this " + what + ",\n"
                        + (isMod ? "e.g. P, phosphate for Phospho. " : "e.g. N, GlcNAc, GalNAc for HexNAc. ")
                        + "Matched ignoring case; a name of another entry takes precedence.",
                (i, d) -> d.alternateNames, (d, v) -> d.alternateNames = String.join(",", GlycanDefinition.splitAlternateNames(clean(v)))));
        columns.add(new Column<>(COL_ELEMENTAL, "Elemental composition", String.class, 140,
                "Recommended. Chemical formula of the " + what + (isMod ? " (e.g. HPO3 for Phospho, Na for a sodium adduct).\n"
                        : " as part of a glycan (e.g. C6H10O5 for Hex).\n")
                        + "Used for glycan chemical formulas, e.g. in Skyline export, and checked against the mass.",
                (i, d) -> d.elementalComposition, (d, v) -> d.elementalComposition = clean(v).replace(" ", "")));
        if (isMod) {
            columns.add(new Column<>(COL_REQUIRED_RESIDUES, "Required residues", String.class, 130,
                    "Optional. Residues this modification can be attached to, e.g. Hex for Phospho. When it is enabled while loading\n"
                            + "a glycan database, it is only added to glycans containing them (at most once per such residue).\n"
                            + "Empty: any glycan. Click the cell to choose.",
                    (i, d) -> d.requiredResidues, (d, v) -> d.requiredResidues = String.join(",", GlycanDefinition.splitRequiredResidues(clean(v)))));
            columns.add(new Column<>(COL_INTRINSIC_CHARGE, "Intrinsic charge", Integer.class, 95,
                    "Optional. Positive charge the modification carries in place of protons, e.g. 1 for Na+ or NH4+, 3 for Fe3+.\n"
                            + "Used to compute ion formulas correctly. Leave empty for uncharged modifications.",
                    (i, d) -> d.intrinsicCharge, (d, v) -> d.intrinsicCharge = (Integer) v));
        }
        columns.add(new Column<>(COL_OXONIUM_IONS, "Oxonium ions", Integer.class, 85,
                "Number of oxonium ions in the Oxonium ions table that belong to this " + what + " (read-only).\n"
                        + "Select rows and click \"Add oxonium ion\" to add one.",
                (i, d) -> check == null ? 0 : check.getOxoniumRows(isMod ? Table.MODS : Table.RESIDUES, i).size(), null));
        @SuppressWarnings("unchecked")
        Column<GlycanDefinition>[] array = columns.toArray(new Column[0]);
        return array;
    }

    @SuppressWarnings("unchecked")
    private Column<OxoniumIonDefinition>[] oxoniumColumns() {
        return new Column[]{
                new Column<OxoniumIonDefinition>(COL_REQUIREMENT, "Belongs to", String.class, 125,
                        "Required. The residue or modification this ion belongs to (its name or an alternate name):\n"
                                + "the ion is only expected for glycans containing it. Shown as \"alternate name → name\" when an alternate name is used.",
                        (i, d) -> d.requirement, (d, v) -> d.requirement = clean(v)),
                new Column<OxoniumIonDefinition>(COL_COMPOSITION, "Ion composition", String.class, 210,
                        "Required. The residues the ion is made of, as Name(count), e.g. HexNAc(1)Hex(1)NeuAc(1).",
                        (i, d) -> d.composition, (d, v) -> d.composition = clean(v).replace(" ", "")),
                new Column<OxoniumIonDefinition>(COL_MASS_ADJUSTMENT, "Mass adjustment", Double.class, 105,
                        "Added to the mass of the composition, e.g. -18.0106 for the loss of water. 0 for none.",
                        (i, d) -> d.massAdjustment, (d, v) -> d.massAdjustment = (Double) v),
                new Column<OxoniumIonDefinition>(COL_COMMENT, "Comment", String.class, 110,
                        "Optional note, e.g. the loss (-H2O) or the ion's m/z.",
                        (i, d) -> d.comment, (d, v) -> d.comment = clean(v)),
                new Column<OxoniumIonDefinition>(COL_DIAGNOSTIC, "Diagnostic", Boolean.class, 75,
                        "Check if the ion shows that its residue or modification is present (e.g. sialic acid ions).\n"
                                + "Diagnostic ions become the diagnostic ions of MSFragger detailed glycan mass offsets and are scored in\n"
                                + "GlycoShepherd. Glycans without any get the first 10 non-diagnostic (common) ions in this table instead.",
                        (i, d) -> d.diagnostic, (d, v) -> d.diagnostic = Boolean.TRUE.equals(v)),
                new Column<OxoniumIonDefinition>(COL_MZ, "m/z (1+)", Double.class, 85,
                        "Singly charged m/z of the ion (read-only): mass of the composition + mass adjustment + proton,\n"
                                + "from the current residue and modification masses.",
                        (i, d) -> check == null ? null : check.getOxoniumMz(i), null),
        };
    }

    /** Text as stored in the tab-separated files: no tabs or line breaks, trimmed */
    private static String clean(Object value) {
        return value == null ? "" : value.toString().replaceAll("[\\t\\r\\n]+", " ").trim();
    }

    private void recheck() {
        check = GlycanDefinitionsCheck.run(residuesModel.getRows(), modsModel.getRows(), oxoniumModel.getRows());
    }

    private void refreshAfterEdit() {
        recheck();
        refresh();
    }

    private void refresh() {
        if (residuesPanel == null) {
            return;
        }
        residuesPanel.refreshIssues();
        modsPanel.refreshIssues();
        oxoniumPanel.refreshIssues();
        for (Table t : Table.values()) {
            int index = t.ordinal();
            long errors = check.count(t, Severity.ERROR);
            long warnings = check.count(t, Severity.WARNING);
            int rows = (int) (t == Table.RESIDUES ? residuesModel.getRows().stream().filter(r -> !r.isBlank()).count()
                    : t == Table.MODS ? modsModel.getRows().stream().filter(r -> !r.isBlank()).count()
                    : oxoniumModel.getRows().stream().filter(r -> !r.isBlank()).count());
            tabs.setTitleAt(index, t.title + " (" + rows + ")");
            tabs.setIconAt(index, errors > 0 ? GlycanEditorUi.icon(Severity.ERROR) : warnings > 0 ? GlycanEditorUi.icon(Severity.WARNING) : null);
            tabs.setToolTipTextAt(index, errors + " errors, " + warnings + " warnings");
        }
        long errors = check.count(Severity.ERROR);
        long warnings = check.count(Severity.WARNING);
        if (errors > 0) {
            summaryLabel.setIcon(GlycanEditorUi.icon(Severity.ERROR));
            summaryLabel.setText(errors + (errors == 1 ? " error" : " errors") + " to fix before saving"
                    + (warnings > 0 ? ", " + warnings + (warnings == 1 ? " warning" : " warnings") : ""));
        } else if (warnings > 0) {
            summaryLabel.setIcon(GlycanEditorUi.icon(Severity.WARNING));
            summaryLabel.setText("Ready to save, " + warnings + (warnings == 1 ? " warning" : " warnings"));
        } else {
            summaryLabel.setIcon(null);
            summaryLabel.setText("Ready to save");
        }
    }

    private void setStatus(String text) {
        final String html = SwingUtils.makeHtml(GlycanDefinitionsTablePanel.escape(text));
        if (html.equals(statusLabel.getText())) {
            return;
        }
        statusLabel.setText(html);
        FormLayouts.relayout(statusLabel); // one line or two: the tables give up or take the room
    }

    /** Keep the other tables in step with an edit: fill in a missing mass, and follow a rename */
    private void onDefinitionEdited(Table table, int row, Column<GlycanDefinition> column, Object oldValue, Object newValue) {
        GlycanDefinitionsTableModel<GlycanDefinition> model = table == Table.RESIDUES ? residuesModel : modsModel;
        GlycanDefinition d = model.getRow(row);
        if (COL_ELEMENTAL.equals(column.key) && d.mass == null && !d.elementalComposition.isEmpty()
                && GlycanDefinitionsCheck.elementalCompositionError(d.elementalComposition) == null) {
            double mass = GlycanDefinitionsCheck.elementalMass(d.elementalComposition, d.intrinsicCharge == null ? 0 : d.intrinsicCharge);
            model.setValueQuietly(row, COL_MASS, Math.round(mass * 1e5) / 1e5);
            setStatus(String.format(Locale.ROOT, "Mass of %s filled in from its elemental composition: %.5f", d.name.isEmpty() ? "the new row" : d.name, mass));
        } else if (COL_NAME.equals(column.key) && oldValue != null && !oldValue.toString().isEmpty() && !newValue.toString().isEmpty()) {
            renameReferences(table, oldValue.toString(), newValue.toString());
        }
    }

    /** Replace references to a renamed residue or mod by its new name: mods' required residues, oxonium ion requirements and compositions */
    private void renameReferences(Table table, String oldName, String newName) {
        int mods = 0;
        int ions = 0;
        if (table == Table.RESIDUES) {
            for (int i = 0; i < modsModel.getRowCount(); i++) {
                List<String> required = modsModel.getRow(i).requiredResidueList();
                if (required.stream().anyMatch(oldName::equalsIgnoreCase)) {
                    List<String> renamed = required.stream().map(r -> r.equalsIgnoreCase(oldName) ? newName : r).collect(Collectors.toList());
                    modsModel.setValueQuietly(i, COL_REQUIRED_RESIDUES, String.join(",", renamed));
                    mods++;
                }
            }
        }
        for (int i = 0; i < oxoniumModel.getRowCount(); i++) {
            OxoniumIonDefinition ion = oxoniumModel.getRow(i);
            boolean changed = false;
            if (ion.requirement.equalsIgnoreCase(oldName)) {
                oxoniumModel.setValueQuietly(i, COL_REQUIREMENT, newName);
                changed = true;
            }
            Map<String, Integer> composition = GlycanDefinitionsCheck.parseComposition(ion.composition);
            if (composition != null && composition.keySet().stream().anyMatch(oldName::equalsIgnoreCase)) {
                StringBuilder sb = new StringBuilder();
                composition.forEach((name, count) -> sb.append(name.equalsIgnoreCase(oldName) ? newName : name).append('(').append(count).append(')'));
                oxoniumModel.setValueQuietly(i, COL_COMPOSITION, sb.toString());
                changed = true;
            }
            if (changed) {
                ions++;
            }
        }
        if (mods + ions > 0) {
            List<String> parts = new ArrayList<>();
            if (mods > 0) {
                parts.add(mods + (mods == 1 ? " modification" : " modifications"));
            }
            if (ions > 0) {
                parts.add(ions + (ions == 1 ? " oxonium ion" : " oxonium ions"));
            }
            setStatus("Renamed " + oldName + " to " + newName + " in " + String.join(" and ", parts) + ".");
        }
    }

    /** Before removing residues or mods: offer to remove the oxonium ions that belong to them too */
    private boolean confirmRemove(Table table, int[] rows) {
        Set<Integer> ionRows = new LinkedHashSet<>();
        List<String> names = new ArrayList<>();
        GlycanDefinitionsTableModel<GlycanDefinition> model = table == Table.RESIDUES ? residuesModel : modsModel;
        for (int row : rows) {
            List<Integer> ions = check.getOxoniumRows(table, row);
            if (!ions.isEmpty()) {
                ionRows.addAll(ions);
                names.add(model.getRow(row).name);
            }
        }
        if (ionRows.isEmpty()) {
            return true;
        }
        String[] options = {"Remove them too", "Keep them", "Cancel"};
        int choice = JOptionPane.showOptionDialog(this, SwingUtils.makeHtml(String.format(
                        "%d oxonium %s belong to %s.\nRemove them too? If kept, they will not be paired with anything and all tools will ignore them.",
                        ionRows.size(), ionRows.size() == 1 ? "ion" : "ions", String.join(", ", names))),
                "Remove " + table.noun + (rows.length > 1 ? "s" : ""), JOptionPane.DEFAULT_OPTION, JOptionPane.QUESTION_MESSAGE, null, options, options[0]);
        if (choice == 0) {
            oxoniumModel.removeRows(ionRows.stream().mapToInt(Integer::intValue).toArray());
            setStatus("Removed " + ionRows.size() + " oxonium " + (ionRows.size() == 1 ? "ion" : "ions") + " of " + String.join(", ", names) + ".");
            return true;
        }
        return choice == 1;
    }

    /** Add an oxonium ion for each selected residue or mod, and show them in the oxonium ion table */
    private void addOxoniumIons(Table table) {
        GlycanDefinitionsTablePanel<GlycanDefinition> panel = table == Table.RESIDUES ? residuesPanel : modsPanel;
        List<OxoniumIonDefinition> ions = new ArrayList<>();
        for (int row : panel.getSelectedRows()) {
            GlycanDefinition d = panel.getModel().getRow(row);
            if (!d.name.isEmpty()) {
                List<String> required = d.requiredResidueList();
                String composition = (required.isEmpty() ? "" : required.get(0) + "(1)") + d.name + "(1)";
                ions.add(new OxoniumIonDefinition(d.name, composition, 0.0, "", true));
            }
        }
        if (ions.isEmpty()) {
            SwingUtils.showInfoDialog(this, "Select one or more named rows first.", "Add oxonium ion");
            return;
        }
        oxoniumPanel.stopEditing();
        int first = oxoniumModel.getRowCount();
        for (OxoniumIonDefinition ion : ions) {
            oxoniumModel.insertRow(oxoniumModel.getRowCount(), ion);
        }
        tabs.setSelectedComponent(oxoniumPanel);
        oxoniumPanel.selectRows(first, oxoniumModel.getRowCount() - 1);
        setStatus("Added " + ions.size() + " diagnostic oxonium " + (ions.size() == 1 ? "ion" : "ions")
                + " at the end of the table: check the composition, mass adjustment, and Diagnostic setting.");
    }

    private boolean isChanged() {
        return !nonBlank(residuesModel.getRows()).equals(nonBlank(initialResidues))
                || !nonBlank(modsModel.getRows()).equals(nonBlank(initialMods))
                || !nonBlankIons(oxoniumModel.getRows()).equals(nonBlankIons(initialOxoniumIons));
    }

    private static List<GlycanDefinition> nonBlank(List<GlycanDefinition> rows) {
        return rows.stream().filter(r -> !r.isBlank()).collect(Collectors.toList());
    }

    private static List<OxoniumIonDefinition> nonBlankIons(List<OxoniumIonDefinition> rows) {
        return rows.stream().filter(r -> !r.isBlank()).collect(Collectors.toList());
    }

    private boolean stopEditing() {
        return residuesPanel.stopEditing() && modsPanel.stopEditing() && oxoniumPanel.stopEditing();
    }

    void onSave() {
        if (!stopEditing()) {
            return;
        }
        recheck();
        refresh();
        List<Issue> errors = check.getIssues().stream().filter(i -> i.severity == Severity.ERROR).collect(Collectors.toList());
        if (!errors.isEmpty()) {
            Issue first = errors.get(0);
            StringBuilder sb = new StringBuilder("Fix these before saving:\n");
            for (Issue issue : errors.subList(0, Math.min(errors.size(), 6))) {
                sb.append("• ").append(issue.table.title).append(", row ").append(issue.row + 1).append(": ")
                        .append(GlycanDefinitionsTablePanel.escape(issue.message)).append('\n');
            }
            if (errors.size() > 6) {
                sb.append("... and ").append(errors.size() - 6).append(" more.\n");
            }
            SwingUtils.showErrorDialog(this, sb.toString(), "Cannot save glycan definitions");
            tabs.setSelectedIndex(first.table.ordinal());
            panel(first.table).selectCell(first.row, first.column);
            return;
        }
        try {
            boolean definitionsChanged = !nonBlank(residuesModel.getRows()).equals(nonBlank(initialResidues))
                    || !nonBlank(modsModel.getRows()).equals(nonBlank(initialMods));
            if (definitionsChanged) {
                GlycanDefinition.writeTables(dir.resolve(GlycoMassLoader.GLYCAN_RESIDUES_NAME), dir.resolve(GlycoMassLoader.GLYCAN_MODS_NAME),
                        residuesModel.getRows(), modsModel.getRows());
            }
            if (!nonBlankIons(oxoniumModel.getRows()).equals(nonBlankIons(initialOxoniumIons))) {
                OxoniumIonDefinition.write(dir.resolve(GlycoMassLoader.OXONIUM_IONS_NAME), oxoniumModel.getRows());
            }
        } catch (IOException ex) {
            log.error("Could not save the glycan definitions to {}", dir, ex);
            SwingUtils.showErrorDialog(this, "Could not save the glycan definitions to " + dir + ":\n" + ex.getMessage(), "Error saving glycan definitions");
            return;
        }
        saved = true;
        dispose();
    }

    private void onCancel() {
        stopEditing();
        if (isChanged()) {
            int choice = JOptionPane.showConfirmDialog(this, "Discard your changes to the glycan definitions?", "Discard changes",
                    JOptionPane.YES_NO_OPTION, JOptionPane.WARNING_MESSAGE);
            if (choice != JOptionPane.YES_OPTION) {
                return;
            }
        }
        dispose();
    }

    private GlycanDefinitionsTablePanel<?> panel(Table table) {
        return table == Table.RESIDUES ? residuesPanel : table == Table.MODS ? modsPanel : oxoniumPanel;
    }

    /** Names of the defined residues, and of the mods if requested, in table order */
    private List<String> definedNames(boolean includeMods) {
        List<String> names = new ArrayList<>();
        residuesModel.getRows().stream().map(d -> d.name).filter(n -> !n.isEmpty()).forEach(names::add);
        if (includeMods) {
            modsModel.getRows().stream().map(d -> d.name).filter(n -> !n.isEmpty()).forEach(names::add);
        }
        return names;
    }

    /** "none" (highlighted) for residues and mods without oxonium ions */
    private static final class OxoniumCountRenderer extends DefaultTableCellRenderer {
        OxoniumCountRenderer() {
            setHorizontalAlignment(SwingConstants.CENTER);
        }

        @Override
        public Component getTableCellRendererComponent(JTable table, Object value, boolean isSelected, boolean hasFocus, int row, int column) {
            int count = value == null ? 0 : (Integer) value;
            super.getTableCellRendererComponent(table, count == 0 ? "none" : String.valueOf(count), isSelected, hasFocus, row, column);
            if (!isSelected) {
                setForeground(count == 0 ? GlycanEditorUi.INFO_COLOR : table.getForeground());
            }
            return this;
        }
    }

    /** The requirement as entered, followed by the residue it refers to if that is through an alternate name */
    private final class RequirementRenderer extends DefaultTableCellRenderer {
        @Override
        public Component getTableCellRendererComponent(JTable table, Object value, boolean isSelected, boolean hasFocus, int row, int column) {
            String text = value == null ? "" : value.toString();
            String paired = check.getPairedName(row);
            if (paired != null && !paired.equalsIgnoreCase(text)) {
                text = "<html>" + GlycanDefinitionsTablePanel.escape(text) + " <span style='color:#6B6B6B'>→ "
                        + GlycanDefinitionsTablePanel.escape(paired) + "</span></html>";
            }
            return super.getTableCellRendererComponent(table, text, isSelected, hasFocus, row, column);
        }
    }

    private static final class MzRenderer extends DefaultTableCellRenderer {
        MzRenderer() {
            setHorizontalAlignment(SwingConstants.RIGHT);
            setForeground(GlycanEditorUi.HINT_COLOR);
        }

        @Override
        protected void setValue(Object value) {
            setText(value == null ? "" : String.format(Locale.ROOT, "%.4f", (Double) value));
        }
    }

    /** Editable drop-down of the defined residue and mod names */
    private final class NameComboEditor extends DefaultCellEditor {
        private final JComboBox<String> combo;

        @SuppressWarnings("unchecked")
        NameComboEditor() {
            super(new JComboBox<String>());
            combo = (JComboBox<String>) getComponent();
            combo.setEditable(true);
        }

        @Override
        public Component getTableCellEditorComponent(JTable table, Object value, boolean isSelected, int row, int column) {
            combo.setModel(new DefaultComboBoxModel<>(definedNames(true).toArray(new String[0])));
            return super.getTableCellEditorComponent(table, value, isSelected, row, column);
        }
    }

    /**
     * Checkbox list of the defined residues, in a popup under the cell. The checkboxes do not take focus, so the
     * table keeps editing while they are clicked, and the value is updated on every click.
     */
    private final class RequiredResiduesEditor extends AbstractCellEditor implements TableCellEditor {
        private final JLabel label = new JLabel();
        private final List<JCheckBox> checks = new ArrayList<>();
        private JPopupMenu popup;
        private String value = "";

        @Override
        public Object getCellEditorValue() {
            return value;
        }

        @Override
        public boolean stopCellEditing() {
            hidePopup();
            return super.stopCellEditing();
        }

        @Override
        public void cancelCellEditing() {
            hidePopup();
            super.cancelCellEditing();
        }

        private void hidePopup() {
            JPopupMenu p = popup;
            popup = null;
            if (p != null && p.isVisible()) {
                p.setVisible(false);
            }
        }

        @Override
        public Component getTableCellEditorComponent(JTable table, Object v, boolean isSelected, int row, int column) {
            value = v == null ? "" : v.toString();
            label.setText(value);
            label.setOpaque(true);
            label.setBackground(table.getSelectionBackground());
            label.setForeground(table.getSelectionForeground());
            List<String> current = GlycanDefinition.splitRequiredResidues(value);
            Set<String> names = new LinkedHashSet<>(definedNames(false));
            current.stream().filter(c -> names.stream().noneMatch(c::equalsIgnoreCase)).forEach(names::add);
            JPanel p = new JPanel(new MigLayout("insets " + Spacing.REL + ", gap 0 rel"));
            p.add(new JLabel("Attach only to glycans containing"), new CC().wrap()); // the check boxes' label
            checks.clear();
            for (String name : names) {
                JCheckBox cb = new JCheckBox(name, current.stream().anyMatch(name::equalsIgnoreCase));
                cb.setFocusable(false);
                cb.addActionListener(e -> value = checks.stream().filter(JCheckBox::isSelected).map(JCheckBox::getText).collect(Collectors.joining(",")));
                checks.add(cb);
                p.add(cb, new CC().wrap());
            }
            p.add(new Note("None checked: any glycan."), new CC().wrap());
            JPopupMenu menu = new JPopupMenu();
            menu.setFocusable(false);
            menu.add(p);
            menu.addPopupMenuListener(new PopupMenuListener() {
                @Override
                public void popupMenuWillBecomeVisible(PopupMenuEvent e) {
                }

                @Override
                public void popupMenuWillBecomeInvisible(PopupMenuEvent e) {
                    // later, and only if this popup's edit is still the current one: the click that closed it may have started another
                    SwingUtilities.invokeLater(() -> {
                        if (popup == menu) {
                            stopCellEditing();
                        }
                    });
                }

                @Override
                public void popupMenuCanceled(PopupMenuEvent e) {
                }
            });
            popup = menu;
            SwingUtilities.invokeLater(() -> {
                if (popup == menu && label.isShowing()) {
                    menu.show(label, 0, label.getHeight());
                }
            });
            return label;
        }
    }

    private static final String HELP_OVERVIEW = "<h2>Glycan definitions</h2>"
            + "<p>Glycans are described by their <b>composition</b>: how many of each residue they contain, written "
            + "<code>Name(count)</code>, e.g. <code>HexNAc(4)Hex(5)Fuc(1)NeuAc(2)</code>. Three tables define what those "
            + "names mean. They are shared by all glyco tools: loading glycan databases into MSFragger mass offsets, "
            + "GlycoShepherd glycan assignment, O-Pair, MBG, GlycoReporter, and Skyline export.</p>"
            + "<ul>"
            + "<li><b>Residues</b>: the monosaccharides (HexNAc, Hex, Fuc, NeuAc, ...) with their masses.</li>"
            + "<li><b>Modifications</b>: additions to glycans, such as phosphorylation, sulfation, or metal adducts. A loaded "
            + "glycan database contains only residues; the modifications you enable when loading it are added to its glycans.</li>"
            + "<li><b>Oxonium ions</b>: glycan fragment ions found in glycopeptide spectra. Each belongs to a residue or "
            + "modification. Diagnostic ions are used to tell which residues a glycan has.</li>"
            + "</ul>"
            + "<h3>Adding a new monosaccharide</h3>"
            + "<ol>"
            + "<li>On the Residues tab, click <b>Add row</b> and enter its name (as your glycan database writes it) and its "
            + "elemental composition as part of a glycan (the monosaccharide minus H2O). The mass is filled in from the "
            + "composition, or enter it directly.</li>"
            + "<li>Add other spellings used by your databases in <b>Alternate names</b>.</li>"
            + "<li>With the row selected, click <b>Add oxonium ion</b> to define its oxonium ion, and check it on the Oxonium ions tab.</li>"
            + "<li>Click <b>Save</b>, then reload your glycan database.</li>"
            + "</ol>"
            + "<p>Loading a glycan database that uses names not defined here also offers to add them.</p>"
            + "<h3>Checks</h3>"
            + "<p>The tables are checked as you edit. Cells with an <span style='color:#C62828'><b>error</b></span> (red) must be "
            + "fixed before saving, e.g. a missing mass or a name used twice. <span style='color:#E69100'><b>Warnings</b></span> "
            + "(yellow) are saved, but something will be ignored or misread, e.g. an oxonium ion that belongs to an undefined "
            + "residue. <span style='color:#1E6FD9'><b>Notes</b></span>, such as residues without oxonium ions, are for information. "
            + "Hover over a cell for details, or click an entry in the list under the table to go to its cell.</p>"
            + "<h3>Where they are saved</h3>"
            + "<p>Saving writes <code>glycan_residues.txt</code>, <code>glycan_mods.txt</code>, and <code>oxonium_ion_list.txt</code> "
            + "in FragPipe's glycan database folder (<b>Open folder</b>). Definitions that differ from the built-in defaults are "
            + "also recorded in workflows saved while a glyco tool is enabled, and are added back when such a workflow is loaded. "
            + "<b>Restore Default Glycan Definitions</b> on the Glyco tab replaces all three files with the built-in defaults.</p>"
            + "<p>Changes apply to glycan databases loaded after saving: reload a database that is already loaded.</p>";

    private static final String HELP_RESIDUES = "<h2>Residues</h2>"
            + "<p>Each row defines one monosaccharide residue that glycan compositions can contain.</p>"
            + "<table border='0' cellpadding='3'>"
            + "<tr><td valign='top'><b>Name</b></td><td>Required. How compositions write the residue, e.g. <code>HexNAc</code> in "
            + "<code>HexNAc(2)Hex(5)</code>. Letters, digits, and underscores only; unique, ignoring case.</td></tr>"
            + "<tr><td valign='top'><b>Mass</b></td><td>Required. Monoisotopic mass in Da of the residue <i>as part of a glycan</i>: the "
            + "free monosaccharide minus water, e.g. 162.05282 for Hex (C6H12O6 minus H2O). Filled in from the elemental composition if empty.</td></tr>"
            + "<tr><td valign='top'><b>Labile</b></td><td>Check for residues that are usually lost from glycopeptide fragment ions, "
            + "like sialic acids. Y ions (peptide plus part of the glycan) are generated without labile residues.</td></tr>"
            + "<tr><td valign='top'><b>Alternate names</b></td><td>Optional, comma-separated. Other names for the residue in glycan "
            + "databases and oxonium ions, e.g. <code>N, GlcNAc, GalNAc</code> for HexNAc, or <code>dHex</code> for Fuc. "
            + "Names are matched ignoring case, and a residue's name takes precedence over another's alternate name.</td></tr>"
            + "<tr><td valign='top'><b>Elemental composition</b></td><td>Recommended. The residue's chemical formula as part of a glycan, "
            + "e.g. <code>C6H10O5</code>. Used for chemical formulas of glycans (e.g. in Skyline export), and checked against the mass.</td></tr>"
            + "<tr><td valign='top'><b>Oxonium ions</b></td><td>How many oxonium ions belong to the residue. Select rows and click "
            + "<b>Add oxonium ion</b> to add one.</td></tr>"
            + "</table>"
            + "<h3>Editing</h3>"
            + "<p>Double-click a cell or start typing to edit it; press Enter to finish. The order of the rows is the order residues "
            + "are written in compositions. Renaming a residue also renames it in the modifications that require it and in its "
            + "oxonium ions. Removing a residue offers to remove its oxonium ions too.</p>";

    private static final String HELP_MODS = "<h2>Modifications</h2>"
            + "<p>Each row defines a modification or adduct that can be added to glycans. When you load a glycan database, the "
            + "modifications you enable in the database options are added to its glycans as extra composition entries, e.g. "
            + "<code>HexNAc(2)Hex(5)Phospho(1)</code>. Glycan databases can also contain them directly.</p>"
            + "<table border='0' cellpadding='3'>"
            + "<tr><td valign='top'><b>Name, Labile, Alternate names</b></td><td>As for residues.</td></tr>"
            + "<tr><td valign='top'><b>Mass</b></td><td>Required. The monoisotopic mass the modification adds, in Da (can be negative). "
            + "For an adduct carrying charge in place of protons, use the adduct mass minus the hydrogens it replaces: "
            + "Na is 22.98977 - 1.00783 = 21.98194.</td></tr>"
            + "<tr><td valign='top'><b>Elemental composition</b></td><td>Recommended: the formula of the added group, e.g. "
            + "<code>HPO3</code> for phosphorylation, <code>Na</code> for a sodium adduct (with an intrinsic charge of 1).</td></tr>"
            + "<tr><td valign='top'><b>Required residues</b></td><td>Optional. The residues the modification can be attached to. "
            + "It is then only added to glycans containing them, at most once per such residue. Click the cell to choose from the "
            + "defined residues; none means any glycan.</td></tr>"
            + "<tr><td valign='top'><b>Intrinsic charge</b></td><td>Optional. Charge the modification carries in place of protons, "
            + "e.g. 1 for Na+, K+, or NH4+, 2 for Ca2+, 3 for Fe3+. Used to compute ion formulas. Empty for uncharged modifications.</td></tr>"
            + "</table>";

    private static final String HELP_OXONIUM = "<h2>Oxonium ions</h2>"
            + "<p>Oxonium ions are small glycan fragment ions, such as HexNAc at m/z 204.087 or NeuAc at m/z 292.103, that are "
            + "common in glycopeptide spectra. Each row defines one ion.</p>"
            + "<table border='0' cellpadding='3'>"
            + "<tr><td valign='top'><b>Belongs to</b></td><td>Required. The residue or modification the ion belongs to, by name or "
            + "alternate name (shown as <code>dHex → Fuc</code>). The ion is only expected for glycans containing it. "
            + "Ions that belong to nothing defined are ignored by all tools and are flagged.</td></tr>"
            + "<tr><td valign='top'><b>Ion composition</b></td><td>Required. The residues the ion is made of, e.g. "
            + "<code>HexNAc(1)Hex(1)NeuAc(1)</code>.</td></tr>"
            + "<tr><td valign='top'><b>Mass adjustment</b></td><td>Added to the mass of the composition, e.g. -18.0106 for a water "
            + "loss. 0 for none.</td></tr>"
            + "<tr><td valign='top'><b>Comment</b></td><td>Optional note.</td></tr>"
            + "<tr><td valign='top'><b>Diagnostic</b></td><td>Check if the ion shows that its residue is present. For each glycan, "
            + "the diagnostic ions of its residues (up to 10, in table order) become the diagnostic ions of its MSFragger detailed "
            + "mass offset, and GlycoShepherd scores them during composition assignment. Glycans with no residues that have "
            + "diagnostic ions get the first 10 non-diagnostic (common) ions in the table instead, so keep the most informative "
            + "common ions, such as HexNAc and Hex ions, near the top.</td></tr>"
            + "<tr><td valign='top'><b>m/z (1+)</b></td><td>The ion's singly charged m/z: composition mass + mass adjustment + "
            + "proton, from the current residue and modification masses.</td></tr>"
            + "</table>"
            + "<h3>Pairing with residues and modifications</h3>"
            + "<p>The Oxonium ions column of the Residues and Modifications tabs counts each entry's ions. Entries without any are "
            + "listed as notes: glycans with them get no ions specific to them. Use <b>Add oxonium ion</b> there to add one, "
            + "then adjust it here.</p>";
}
