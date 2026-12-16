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

import java.awt.Color;
import java.awt.Component;
import java.awt.Dimension;
import java.awt.Window;
import java.awt.event.KeyEvent;
import java.awt.event.WindowAdapter;
import java.awt.event.WindowEvent;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import javax.swing.DefaultCellEditor;
import javax.swing.JButton;
import javax.swing.JCheckBox;
import javax.swing.JComboBox;
import javax.swing.JComponent;
import javax.swing.JDialog;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JScrollPane;
import javax.swing.JTable;
import javax.swing.KeyStroke;
import javax.swing.ListSelectionModel;
import javax.swing.table.DefaultTableCellRenderer;
import javax.swing.table.JTableHeader;
import javax.swing.table.TableCellRenderer;
import net.miginfocom.layout.CC;
import net.miginfocom.swing.MigLayout;
import org.nesvilab.fragpipe.api.GlycanDefinitionsTableModel;
import org.nesvilab.fragpipe.api.GlycanDefinitionsTableModel.Column;
import org.nesvilab.fragpipe.cmd.ToolingUtils;
import org.nesvilab.fragpipe.tools.glyco.GlycanDatabaseFile.UndefinedElement;
import org.nesvilab.fragpipe.tools.glyco.GlycanDatabaseFile.UndefinedElements;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinition;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck;
import org.nesvilab.fragpipe.tools.glyco.OxoniumIonDefinition;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Dialogs;
import org.nesvilab.utils.swing.Note;
import org.nesvilab.utils.swing.WorkArea;
import umich.ms.glyco.GlycanResidue;

/**
 * Shown when a glycan database to load uses residue names that are not in the glycan definitions: the parser would
 * skip every glycan containing one. Each name can be added as a new residue or modification, added as an alternate
 * name of an existing one, or left out. Masses and elemental compositions are pre-filled for some common names.
 */
public class UndefinedGlycanElementsDialog extends JDialog {

    public enum Result {
        /** Add the chosen definitions (see the getters), then load */
        ADD,
        /** Load without the glycans that use undefined names */
        SKIP,
        CANCEL
    }

    /** What to do with one undefined name */
    static final class Action {
        enum Kind {RESIDUE, MOD, ALIAS, SKIP}

        final Kind kind;
        /** ALIAS: the residue or mod the name becomes an alternate name of */
        final String target;

        Action(Kind kind, String target) {
            this.kind = kind;
            this.target = target;
        }

        boolean isNew() {
            return kind == Kind.RESIDUE || kind == Kind.MOD;
        }

        @Override
        public String toString() {
            switch (kind) {
                case RESIDUE:
                    return "New residue";
                case MOD:
                    return "New modification";
                case ALIAS:
                    return "Alternate name of " + target;
                default:
                    return "Don't add (skip its glycans)";
            }
        }

        @Override
        public boolean equals(Object o) {
            return o instanceof Action && ((Action) o).kind == kind && String.valueOf(((Action) o).target).equals(String.valueOf(target));
        }

        @Override
        public int hashCode() {
            return kind.hashCode();
        }
    }

    /** One undefined name and what to do with it */
    static final class Row {
        final String name;
        final int numGlycans;
        final String example;
        Action action;
        Double mass;
        String elementalComposition = "";
        boolean labile;

        Row(String name, int numGlycans, String example) {
            this.name = name;
            this.numGlycans = numGlycans;
            this.example = example;
        }

        Row copy() {
            Row r = new Row(name, numGlycans, example);
            r.action = action;
            r.mass = mass;
            r.elementalComposition = elementalComposition;
            r.labile = labile;
            return r;
        }
    }

    /** A known name: either another name of a standard residue or mod, or a residue or mod with a known formula */
    private static final class Suggestion {
        final String aliasOf;
        final String formula;
        final boolean isMod;
        final boolean labile;

        Suggestion(String aliasOf, String formula, boolean isMod, boolean labile) {
            this.aliasOf = aliasOf;
            this.formula = formula;
            this.isMod = isMod;
            this.labile = labile;
        }
    }

    private static final Map<String, Suggestion> SUGGESTIONS = new HashMap<>();
    /** The window's title. */
    static final String TITLE = "Undefined glycan residues";
    /** The title of the window the help button opens ({@link #HELP}). */
    static final String HELP_TITLE = "Undefined glycan residues help";
    /**
     * The most rows the table shows before it scrolls, where the screen has the room; on a smaller screen it gives up
     * rows so that the window fits the work area ({@link WorkArea#capScroll}).
     */
    static final int MAX_ROWS = 10;

    static {
        for (String s : new String[]{"man", "mannose", "hexose"}) {
            SUGGESTIONS.put(s, new Suggestion("Hex", null, false, false));
        }
        for (String s : new String[]{"mannac", "hexnac", "glcnac", "galnac"}) {
            SUGGESTIONS.put(s, new Suggestion("HexNAc", null, false, false));
        }
        for (String s : new String[]{"dhex", "fucose", "fuc"}) {
            SUGGESTIONS.put(s, new Suggestion("Fuc", null, false, false));
        }
        for (String s : new String[]{"neu5ac", "sia", "neuac"}) {
            SUGGESTIONS.put(s, new Suggestion("NeuAc", null, false, false));
        }
        SUGGESTIONS.put("neu5gc", new Suggestion("NeuGc", null, false, false));
        for (String s : new String[]{"xyl", "xylose", "ara", "pen"}) {
            SUGGESTIONS.put(s, new Suggestion("Pent", null, false, false));
        }
        for (String s : new String[]{"glca", "idoa", "gala", "hexa"}) {
            SUGGESTIONS.put(s, new Suggestion("HexA", null, false, false));
        }
        SUGGESTIONS.put("kdn", new Suggestion("KDN", null, false, false));
        SUGGESTIONS.put("pse", new Suggestion("pseudaminic", null, false, false));
        for (String s : new String[]{"phos", "phosphate", "phosphorylation"}) {
            SUGGESTIONS.put(s, new Suggestion("Phospho", null, false, false));
        }
        for (String s : new String[]{"sulfate", "sulfation", "so3"}) {
            SUGGESTIONS.put(s, new Suggestion("Sulfo", null, false, false));
        }
        for (String s : new String[]{"hep", "heptose"}) {
            SUGGESTIONS.put(s, new Suggestion(null, "C7H12O6", false, false));
        }
        for (String s : new String[]{"hexn", "glcn", "galn", "hexosamine"}) {
            SUGGESTIONS.put(s, new Suggestion(null, "C6H11N1O4", false, false));
        }
        SUGGESTIONS.put("kdo", new Suggestion(null, "C8H12O7", false, false));
        for (String s : new String[]{"dhexnac", "fucnac", "quinac"}) {
            SUGGESTIONS.put(s, new Suggestion(null, "C8H13N1O4", false, false));
        }
        for (String s : new String[]{"methyl", "me", "methylation"}) {
            SUGGESTIONS.put(s, new Suggestion(null, "C1H2", true, false));
        }
        for (String s : new String[]{"pyruvyl", "pyr", "pyruvate"}) {
            SUGGESTIONS.put(s, new Suggestion(null, "C3H2O2", true, false));
        }
    }

    private final GlycanDefinitionsTableModel<Row> model;
    private final JTable table;
    private final List<Action> actionChoices = new ArrayList<>();
    private final JCheckBox addOxoniumIons = new JCheckBox("Also add a diagnostic oxonium ion, Name(1), for each new residue", true);
    private Result result = Result.CANCEL;

    /**
     * @param residuesAndMods the current residue and mod definitions, to offer as alias targets
     */
    public UndefinedGlycanElementsDialog(Window owner, String databaseName, UndefinedElements undefined,
                                         Map<String, GlycanResidue> residuesAndMods) {
        super(owner, TITLE, ModalityType.APPLICATION_MODAL);
        List<GlycanResidue> defined = new ArrayList<>(residuesAndMods.values());
        defined.removeIf(r -> r.name == null);
        defined.sort(GlycanResidue::compareTo);
        actionChoices.add(new Action(Action.Kind.RESIDUE, null));
        actionChoices.add(new Action(Action.Kind.MOD, null));
        for (GlycanResidue r : defined) {
            actionChoices.add(new Action(Action.Kind.ALIAS, r.name));
        }
        actionChoices.add(new Action(Action.Kind.SKIP, null));

        List<Row> rows = new ArrayList<>();
        for (UndefinedElement e : undefined.elements.values()) {
            rows.add(suggest(new Row(e.name, e.numGlycans, e.exampleGlycan), residuesAndMods));
        }
        model = new GlycanDefinitionsTableModel<>(Row::copy, columns());
        model.setRows(rows);
        model.addEditListener((row, column, oldValue, newValue) -> {
            Row r = model.getRow(row);
            if (GlycanDefinitionsCheck.COL_ELEMENTAL.equals(column.key) && r.mass == null && !r.elementalComposition.isEmpty()
                    && GlycanDefinitionsCheck.elementalCompositionError(r.elementalComposition) == null) {
                model.setValueQuietly(row, GlycanDefinitionsCheck.COL_MASS, roundMass(GlycanDefinitionsCheck.elementalMass(r.elementalComposition, 0)));
            }
        });
        table = createTable();
        init(databaseName, undefined);
    }

    public Result getResult() {
        return result;
    }

    private static double roundMass(double mass) {
        return Math.round(mass * 1e5) / 1e5;
    }

    /** Pre-fill a row from {@link #SUGGESTIONS}, or as a new residue to fill in */
    private Row suggest(Row row, Map<String, GlycanResidue> residuesAndMods) {
        row.action = actionChoices.get(0);
        Suggestion s = SUGGESTIONS.get(row.name.toLowerCase(Locale.ROOT));
        if (s != null && s.aliasOf != null) {
            GlycanResidue target = residuesAndMods.values().stream().filter(r -> r.name != null && r.name.equalsIgnoreCase(s.aliasOf))
                    .findFirst().orElse(null);
            if (target != null) {
                row.action = new Action(Action.Kind.ALIAS, target.name);
            }
        } else if (s != null) {
            row.action = actionChoices.get(s.isMod ? 1 : 0);
            row.elementalComposition = s.formula;
            row.mass = roundMass(GlycanDefinitionsCheck.elementalMass(s.formula, 0));
            row.labile = s.labile;
        }
        return row;
    }

    @SuppressWarnings("unchecked")
    private Column<Row>[] columns() {
        return new Column[]{
                new Column<Row>("element", "Name in database", String.class, 115,
                        "The residue name used by the database's glycan compositions.", (i, r) -> r.name, null),
                new Column<Row>("used", "Used in", String.class, 230,
                        "How many of the database's glycans contain it, with an example.",
                        (i, r) -> String.format("%d %s, e.g. %s", r.numGlycans, r.numGlycans == 1 ? "glycan" : "glycans", r.example), null),
                new Column<Row>("action", "Add as", Action.class, 190,
                        "New residue: a monosaccharide. New modification: e.g. a substituent or adduct.\n"
                                + "Alternate name of an existing residue or modification: the name is another spelling of it.\n"
                                + "Don't add: glycans using the name are not loaded.",
                        (i, r) -> r.action, (r, v) -> r.action = (Action) v),
                new Column<Row>(GlycanDefinitionsCheck.COL_MASS, "Mass (Da)", Double.class, 95,
                        "Required for a new residue or modification. Monoisotopic mass as part of a glycan (for a residue:\n"
                                + "the free monosaccharide minus H2O). Filled in from the elemental composition if empty.",
                        (i, r) -> r.mass, (r, v) -> r.mass = (Double) v).editableIf(r -> r.action.isNew()),
                new Column<Row>(GlycanDefinitionsCheck.COL_ELEMENTAL, "Elemental composition", String.class, 140,
                        "Recommended for a new residue or modification: its chemical formula as part of a glycan, e.g. C6H10O5.",
                        (i, r) -> r.elementalComposition, (r, v) -> r.elementalComposition = v == null ? "" : v.toString().replace(" ", "").trim())
                        .editableIf(r -> r.action.isNew()),
                new Column<Row>(GlycanDefinitionsCheck.COL_LABILE, "Labile", Boolean.class, 55,
                        "Check if usually lost from glycopeptide fragment ions (e.g. sialic acids).",
                        (i, r) -> r.labile, (r, v) -> r.labile = Boolean.TRUE.equals(v)).editableIf(r -> r.action.isNew()),
        };
    }

    private JTable createTable() {
        JTable t = new JTable(model) {
            @Override
            public Component prepareRenderer(TableCellRenderer renderer, int row, int column) {
                Component c = super.prepareRenderer(renderer, row, column);
                Row r = model.getRow(row);
                String key = model.getColumn(column).key;
                boolean inactive = !r.action.isNew() && model.getColumn(column).isEditable() && !"action".equals(key);
                if (!isRowSelected(row)) {
                    String error = cellError(r, key);
                    c.setBackground(error != null ? GlycanEditorUi.ERROR_BACKGROUND : getBackground());
                    c.setForeground(inactive ? new Color(0xB0B0B0) : getForeground());
                }
                if (c instanceof JComponent) {
                    String error = cellError(r, key);
                    ((JComponent) c).setToolTipText(error != null ? SwingUtils.makeHtml(error) : inactive
                            ? "Only needed for a new residue or modification" : null);
                }
                return c;
            }

            @Override
            protected JTableHeader createDefaultTableHeader() {
                return new JTableHeader(columnModel) {
                    @Override
                    public String getToolTipText(java.awt.event.MouseEvent e) {
                        int col = columnAtPoint(e.getPoint());
                        return col < 0 ? null : SwingUtils.makeHtml(model.getColumn(col).tooltip);
                    }
                };
            }
        };
        t.setRowHeight(Math.max(t.getRowHeight(), t.getFontMetrics(t.getFont()).getHeight() + 8));
        t.setShowHorizontalLines(true);
        t.setGridColor(new Color(0xE3E3E3));
        t.setFillsViewportHeight(true);
        t.setSurrendersFocusOnKeystroke(true);
        t.getSelectionModel().setSelectionMode(ListSelectionModel.SINGLE_SELECTION);
        t.putClientProperty("terminateEditOnFocusLost", Boolean.TRUE);
        t.getTableHeader().setReorderingAllowed(false);
        t.setDefaultRenderer(Double.class, new GlycanDefinitionsTablePanel.NumberRenderer());
        t.setDefaultRenderer(Action.class, new DefaultTableCellRenderer());
        t.setDefaultEditor(Action.class, new DefaultCellEditor(new JComboBox<>(actionChoices.toArray(new Action[0]))));
        for (int i = 0; i < model.getColumnCount(); i++) {
            t.getColumnModel().getColumn(i).setPreferredWidth(model.getColumn(i).preferredWidth);
        }
        return t;
    }

    /** Why this cell's value cannot be added, or null */
    private static String cellError(Row r, String key) {
        if (!r.action.isNew()) {
            return null;
        }
        if (GlycanDefinitionsCheck.COL_MASS.equals(key)) {
            if (r.mass == null) {
                return "Enter the mass, or an elemental composition to compute it from.";
            }
            if (r.action.kind == Action.Kind.RESIDUE && r.mass <= 0) {
                return "Residue mass must be greater than 0.";
            }
        }
        if (GlycanDefinitionsCheck.COL_ELEMENTAL.equals(key) && !r.elementalComposition.isEmpty()) {
            return GlycanDefinitionsCheck.elementalCompositionError(r.elementalComposition);
        }
        return null;
    }

    /**
     * One surface in the page insets (GUI-LAYOUT.md, section 1, Dialogs): the note on the database's undefined names,
     * with the help button at the right of its first line; the table, a row per name, up to {@value #MAX_ROWS} before
     * it scrolls, which takes the room the window gains; the note on the mass; the oxonium ion check box; the note on
     * where the new definitions are saved; then Add and load, Load without them and Cancel at the right.
     */
    private void init(String databaseName, UndefinedElements undefined) {
        setIconImages(ToolingUtils.loadIcon());
        int n = undefined.elements.size();
        // the heading this note replaces said what the title does, and how many names
        String heading = n == 1 ? "The glycan database uses a residue that is not defined"
                : "The glycan database uses " + n + " residues that are not defined";
        String hint = String.format("%s: %d of its %d glycans contain %s and cannot be loaded unless %s defined. "
                        + "Choose how to add each below. Suggestions are filled in for known names; hover over a column header for help.",
                databaseName, undefined.numAffectedGlycans, undefined.numGlycans, n == 1 ? "it" : "at least one of them",
                n == 1 ? "it is" : "they are");
        Note intro = new Note(String.format("%s uses %s that %s not defined: %d of its %d glycans contain %s and cannot be "
                        + "loaded unless %s defined. Choose how to add each below; hover over a column header for help.",
                databaseName, n == 1 ? "a residue" : n + " residues", n == 1 ? "is" : "are", undefined.numAffectedGlycans,
                undefined.numGlycans, n == 1 ? "it" : "at least one of them", n == 1 ? "it is" : "they are"),
                heading + ".\n" + hint);
        JButton help = GlycanEditorUi.helpButton("About adding glycan residues", HELP_TITLE, HELP);

        // a row per name, the columns at their own widths
        table.setPreferredScrollableViewportSize(new Dimension(table.getPreferredSize().width,
                Math.max(1, Math.min(n, MAX_ROWS)) * table.getRowHeight()));
        JScrollPane scroll = WorkArea.capScroll(new JScrollPane(table));

        Note mass = new Note("<b>Mass</b>: the monoisotopic mass of the residue as part of a glycan, i.e. the free monosaccharide "
                + "minus H2O (e.g. 162.05282 for a hexose). Entering an elemental composition (e.g. C6H10O5) fills it in.");
        Note saved = new Note("New residues and modifications are saved to the glycan definitions, where you can refine them "
                + "later (e.g. a modification's required residues or intrinsic charge): Glyco tab, Edit Glycan Definitions.");

        JPanel body = new JPanel(new MigLayout("insets 0, fill, wrap 1, hidemode 3", "[grow, fill]",
                "[]unrel[grow, fill]rel[]unrel[]unrel[]"));
        body.setOpaque(false);
        body.add(MassOffsetsEditorDialog.noteAndButton(intro, help));
        body.add(scroll, new CC().grow().push());
        body.add(mass);
        body.add(addOxoniumIons, new CC().growX(0));
        body.add(saved);

        JButton add = new JButton("Add and load");
        add.setToolTipText("Add the definitions chosen above, then load the glycan database");
        add.addActionListener(e -> onAdd());
        JButton skip = new JButton("Load without them");
        skip.setToolTipText(String.format("Load the database without adding definitions: the %d glycans using undefined names are skipped",
                undefined.numAffectedGlycans));
        skip.addActionListener(e -> close(Result.SKIP));
        JButton cancel = new JButton("Cancel");
        cancel.setToolTipText("Do not load the glycan database");
        cancel.addActionListener(e -> close(Result.CANCEL));
        JPanel p = Dialogs.resizable(Dialogs.content(body, add, skip, cancel));

        setContentPane(p);
        getRootPane().setDefaultButton(add);
        setDefaultCloseOperation(DO_NOTHING_ON_CLOSE);
        addWindowListener(new WindowAdapter() {
            @Override
            public void windowClosing(WindowEvent e) {
                close(Result.CANCEL);
            }
        });
        p.registerKeyboardAction(e -> close(Result.CANCEL), KeyStroke.getKeyStroke(KeyEvent.VK_ESCAPE, 0), JComponent.WHEN_IN_FOCUSED_WINDOW);
        pack();
        setLocationRelativeTo(getOwner());
    }

    private void close(Result r) {
        if (table.getCellEditor() != null) {
            table.getCellEditor().cancelCellEditing();
        }
        result = r;
        dispose();
    }

    private void onAdd() {
        if (table.getCellEditor() != null && !table.getCellEditor().stopCellEditing()) {
            return;
        }
        for (int i = 0; i < model.getRowCount(); i++) {
            Row r = model.getRow(i);
            for (String key : new String[]{GlycanDefinitionsCheck.COL_MASS, GlycanDefinitionsCheck.COL_ELEMENTAL}) {
                String error = cellError(r, key);
                if (error != null) {
                    table.setRowSelectionInterval(i, i);
                    SwingUtils.showErrorDialog(this, r.name + ": " + error, "Cannot add " + r.name);
                    return;
                }
            }
        }
        result = Result.ADD;
        dispose();
    }

    List<Row> getRows() {
        return model.getRows();
    }

    GlycanDefinitionsTableModel<Row> getModel() {
        return model;
    }

    /** Definitions of the names chosen to become residues */
    public List<GlycanDefinition> getNewResidues() {
        return newDefinitions(Action.Kind.RESIDUE);
    }

    /** Definitions of the names chosen to become modifications */
    public List<GlycanDefinition> getNewMods() {
        return newDefinitions(Action.Kind.MOD);
    }

    private List<GlycanDefinition> newDefinitions(Action.Kind kind) {
        List<GlycanDefinition> defs = new ArrayList<>();
        for (Row r : model.getRows()) {
            if (r.action.kind == kind) {
                defs.add(new GlycanDefinition(r.name, r.mass, r.labile, "", r.elementalComposition));
            }
        }
        return defs;
    }

    /** Names chosen to become alternate names, by the name of the residue or mod they are added to */
    public Map<String, List<String>> getNewAlternateNames() {
        Map<String, List<String>> alternateNames = new LinkedHashMap<>();
        for (Row r : model.getRows()) {
            if (r.action.kind == Action.Kind.ALIAS) {
                alternateNames.computeIfAbsent(r.action.target, k -> new ArrayList<>()).add(r.name);
            }
        }
        return alternateNames;
    }

    /** Oxonium ions to add for the new residues, if requested */
    public List<OxoniumIonDefinition> getNewOxoniumIons() {
        List<OxoniumIonDefinition> ions = new ArrayList<>();
        if (addOxoniumIons.isSelected()) {
            for (GlycanDefinition d : getNewResidues()) {
                ions.add(new OxoniumIonDefinition(d.name, d.name + "(1)", 0.0, "", true));
            }
        }
        return ions;
    }

    private static final String HELP = "<h2>Undefined glycan residues</h2>"
            + "<p>Glycan databases list compositions such as <code>HexNAc(2)Hex(5)Kdo(1)</code>. Every name in them must be a "
            + "residue or modification in FragPipe's glycan definitions, by its name or an alternate name (ignoring case). "
            + "A glycan containing an undefined name cannot be loaded, because its mass is unknown.</p>"
            + "<p>For each undefined name, choose:</p>"
            + "<ul>"
            + "<li><b>New residue</b>: a monosaccharide. Enter its monoisotopic mass <i>as part of a glycan</i>, i.e. the free "
            + "monosaccharide minus H2O (e.g. 162.05282 for a hexose), or its elemental composition (e.g. C6H10O5) to compute the mass.</li>"
            + "<li><b>New modification</b>: a substituent or adduct, e.g. a methyl group (CH2, 14.01565).</li>"
            + "<li><b>Alternate name of ...</b>: the name is another spelling of a residue or modification that is already "
            + "defined, e.g. <code>Man</code> for <code>Hex</code>. It is added to that entry's alternate names.</li>"
            + "<li><b>Don't add</b>: glycans containing the name are not loaded.</li>"
            + "</ul>"
            + "<p>Check <b>Labile</b> for residues usually lost from fragment ions, like sialic acids.</p>"
            + "<p>The new definitions are saved to the internal glycan definition files and used by all glyco tools. With the "
            + "oxonium ion option checked, each new residue also gets an oxonium ion made of one of it, marked diagnostic. "
            + "Review and refine them on the Glyco tab with <b>Edit Glycan Definitions</b>: for example, add more oxonium ions, "
            + "or restrict a modification to certain residues.</p>";
}
