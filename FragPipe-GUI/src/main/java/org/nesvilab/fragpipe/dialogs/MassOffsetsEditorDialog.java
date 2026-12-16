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

import static org.nesvilab.fragpipe.dialogs.GlycanDefinitionsTablePanel.escape;
import static org.nesvilab.fragpipe.tools.fragger.MassOffsetsCheck.COL_DIAGNOSTIC;
import static org.nesvilab.fragpipe.tools.fragger.MassOffsetsCheck.COL_FRAGMENT;
import static org.nesvilab.fragpipe.tools.fragger.MassOffsetsCheck.COL_MASS;
import static org.nesvilab.fragpipe.tools.fragger.MassOffsetsCheck.COL_PEPTIDE;
import static org.nesvilab.fragpipe.tools.fragger.MassOffsetsCheck.COL_SEARCHED;
import static org.nesvilab.fragpipe.tools.fragger.MassOffsetsCheck.COL_SITES;

import java.awt.Color;
import java.awt.Component;
import java.awt.Dimension;
import java.awt.Point;
import java.awt.Toolkit;
import java.awt.Window;
import java.awt.datatransfer.DataFlavor;
import java.awt.event.ActionEvent;
import java.awt.event.KeyEvent;
import java.awt.event.MouseAdapter;
import java.awt.event.MouseEvent;
import java.awt.event.WindowAdapter;
import java.awt.event.WindowEvent;
import java.io.IOException;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import javax.swing.AbstractAction;
import javax.swing.AbstractButton;
import javax.swing.BorderFactory;
import javax.swing.DefaultListCellRenderer;
import javax.swing.DefaultListModel;
import javax.swing.JButton;
import javax.swing.JCheckBox;
import javax.swing.JComboBox;
import javax.swing.JComponent;
import javax.swing.JDialog;
import javax.swing.JFileChooser;
import javax.swing.JLabel;
import javax.swing.JList;
import javax.swing.JMenuItem;
import javax.swing.JOptionPane;
import javax.swing.JPanel;
import javax.swing.JPopupMenu;
import javax.swing.JScrollPane;
import javax.swing.JTable;
import javax.swing.KeyStroke;
import javax.swing.ListSelectionModel;
import javax.swing.SwingConstants;
import javax.swing.table.DefaultTableCellRenderer;
import javax.swing.table.JTableHeader;
import javax.swing.table.TableCellRenderer;
import javax.swing.table.TableColumn;
import net.miginfocom.layout.CC;
import net.miginfocom.swing.MigLayout;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.GlycanDefinitionsTableModel;
import org.nesvilab.fragpipe.api.GlycanDefinitionsTableModel.Column;
import org.nesvilab.fragpipe.cmd.ToolingUtils;
import org.nesvilab.fragpipe.tabs.TabWorkflow;
import org.nesvilab.fragpipe.tools.fragger.CommonMassOffsets;
import org.nesvilab.fragpipe.tools.fragger.CommonModsCombo;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetRow;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetSearch;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetsCheck;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetsCheck.Context;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetsCheck.Issue;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetsFile;
import org.nesvilab.fragpipe.tools.fragger.OffsetSites;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.Severity;
import org.nesvilab.fragpipe.util.MassOffsetUtils;
import org.nesvilab.fragpipe.util.MassOffsetUtils.MassOffset;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Dialogs;
import org.nesvilab.utils.swing.FieldWidth;
import org.nesvilab.utils.swing.FileChooserUtils;
import org.nesvilab.utils.swing.FileNameEndingFilter;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.Note;
import org.nesvilab.utils.swing.WorkArea;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * Editor for MSFragger's mass offsets: one row per offset, with its mass, sites, and the ions of labile
 * modifications. Rows are checked as they are edited ({@link MassOffsetsCheck}: problems are highlighted, explained in
 * the cell tooltips, and listed under the table), and the offsets are shown as they will be searched after the
 * adjustment for fixed modifications. Masses can be pasted, sites and ions set for many rows at once, and the table
 * loaded from and saved to files.
 */
public class MassOffsetsEditorDialog extends JDialog {

    private static final Logger log = LoggerFactory.getLogger(MassOffsetsEditorDialog.class);
    public static final String PROP_FILECHOOSER_LAST_PATH = "msfragger.mass-offsets.filechooser.path";
    /** The window's title: what the heading over the table said, which it replaces. */
    static final String TITLE = "MSFragger mass offsets";
    /** The title of the mass offsets help window ({@link #HELP}), which the editor, its helpers and the MSFragger tab open. */
    public static final String HELP_TITLE = "Mass offsets help";
    /** The rows the table shows where the screen has the room. */
    static final int VISIBLE_ROWS = 14;
    /**
     * The table's width, in digits, where the screen has the room: about the least width the window had (1150 px), so
     * that the columns, which share it, show four masses of Diagnostic ions as before.
     */
    static final int TABLE_CHARS = 184;
    /** The rows the list of issues shows before it scrolls. */
    static final int ISSUE_ROWS = 3;

    /** What the editor saved */
    public static final class Result {
        public final List<MassOffset> offsets;
        public final boolean adjustForFixedMods;

        Result(List<MassOffset> offsets, boolean adjustForFixedMods) {
            this.offsets = offsets;
            this.adjustForFixedMods = adjustForFixedMods;
        }
    }

    private final Context context;
    private final List<MassOffsetRow> initialRows;
    private final boolean initialAdjust;
    private final GlycanDefinitionsTableModel<MassOffsetRow> model;
    private final OffsetsTable table;
    private final JCheckBox adjustCheck;
    private final DefaultListModel<Issue> issuesModel = new DefaultListModel<>();
    private final JList<Issue> issuesList = new JList<>(issuesModel);
    private final JLabel issuesLabel = new JLabel();
    private final JLabel summaryLabel = new JLabel();
    /** What the last action did: one line or two, so a new text lays the dialog out again ({@link #setStatus}). */
    private final JLabel statusLabel = GlycanEditorUi.status("");
    private MassOffsetsCheck check;
    private boolean navigating;
    private Result result;

    /**
     * Edit the offsets.
     * @return the edited offsets, or null if cancelled
     */
    public static Result edit(Component parent, List<MassOffset> offsets, boolean adjustForFixedMods, Context context) {
        MassOffsetsEditorDialog d = new MassOffsetsEditorDialog(SwingUtils.findParentFrame(parent), offsets, adjustForFixedMods, context);
        d.setVisible(true);
        return d.result;
    }

    /**
     * Edit the offsets after loading offsets from a file into the table (asking whether to replace the current ones),
     * so they can be reviewed before they are used.
     * @return the edited offsets, or null if cancelled (also if nothing could be loaded)
     */
    public static Result editLoaded(Component parent, List<MassOffset> offsets, boolean adjustForFixedMods, Context context,
                                    MassOffsetsFile.ReadResult loaded, String fileName) {
        MassOffsetsEditorDialog d = new MassOffsetsEditorDialog(SwingUtils.findParentFrame(parent), offsets, adjustForFixedMods, context);
        if (!d.loadOffsets(loaded, fileName)) {
            d.dispose();
            return null;
        }
        d.setVisible(true);
        return d.result;
    }

    MassOffsetsEditorDialog(Window owner, List<MassOffset> offsets, boolean adjustForFixedMods, Context context) {
        super(owner, TITLE, ModalityType.APPLICATION_MODAL);
        this.context = context;
        this.initialAdjust = adjustForFixedMods;
        List<MassOffsetRow> rows = offsets.stream().map(MassOffsetRow::of).collect(Collectors.toList());
        if (rows.stream().noneMatch(MassOffsetRow::isZero)) {
            rows.add(0, new MassOffsetRow(0.0, "", "", "", ""));
        }
        this.initialRows = rows;
        model = new GlycanDefinitionsTableModel<>(MassOffsetRow::copy, columns());
        model.setRows(rows);
        adjustCheck = new JCheckBox("Adjust offset masses for fixed modifications", adjustForFixedMods);
        table = new OffsetsTable();
        recheck();
        init();
        refresh();
    }

    GlycanDefinitionsTableModel<MassOffsetRow> getModel() {
        return model;
    }

    JTable getTable() {
        return table;
    }

    MassOffsetsCheck getCheck() {
        return check;
    }

    JCheckBox getAdjustCheck() {
        return adjustCheck;
    }

    Result getResult() {
        return result;
    }

    // ------------------------------------------------------------------------------------------------------------
    // layout

    /**
     * One surface in the page insets (GUI-LAYOUT.md, section 1, Dialogs): the explanation and the help button, the
     * toolbar in two rows (the rows' own buttons; then adding offsets, and the file), the table, which takes the room
     * the window has, then the Sites syntax, the adjustment for fixed modifications, the issues and the summary, and OK
     * and Cancel at the right, in that order on every platform. The table shows {@value #VISIBLE_ROWS} rows where the
     * screen has the room; on a smaller screen it gives up rows so that the window fits the work area
     * ({@link WorkArea#capScroll}).
     */
    private void init() {
        setIconImages(ToolingUtils.loadIcon());

        final Note intro = new Note("Each row is a precursor mass shift MSFragger searches for besides unmodified peptides "
                + "(the zero offset): a modification too large, varied, or labile for a variable modification, such as a glycan. "
                + "Hover over a column header for what goes in it, and over a highlighted cell for what is wrong with it.",
                "Each row is a precursor mass shift MSFragger searches for, in addition to unmodified peptides (the zero offset):\n"
                        + "a modification, such as a glycan, that is too large, varied, or labile for a variable modification.\n"
                        + "Limit an offset to sites, and give labile modifications the ions they produce.\n"
                        + "Hover over a column header for what goes in it, and over a highlighted cell for what is wrong with it.");
        final JButton help = GlycanEditorUi.helpButton("How mass offsets work, with examples of sites and sequons",
                HELP_TITLE, HELP);

        final JButton addRow = button("Add row", "Add an empty row below the selected row (or at the end)", this::addRow);
        final JButton duplicate = button("Duplicate", "Copy the selected rows, e.g. to give a similar offset other sites", this::duplicateRows);
        final JButton remove = button("Remove", "Remove the selected rows (Delete)", this::removeRows);
        final JButton moveUp = button("Move up", "Move the selected rows up", () -> moveRows(-1));
        final JButton moveDown = button("Move down", "Move the selected rows down", () -> moveRows(1));
        final JButton sort = button("Sort by mass", "Sort the rows by mass, the zero offset first", this::sortByMass);
        final String commonPrompt = "Add common offset(s)...";
        JComboBox<Object> commonOffsets = CommonModsCombo.create(commonPrompt, CommonMassOffsets.ALL, SwingUtils.makeHtml(
                "Add a common mass offset at the end of the table, with its usual sites and ions: the offsets of the "
                        + CommonMassOffsets.WORKFLOW + " workflow.\n"
                        + "That workflow has carbamidomethyl C fixed, and its offsets on C are shifts from it. They are entered so that\n"
                        + "they are searched the same way with the current fixed modifications and 'Adjust offset masses' setting\n"
                        + "(some, such as deamidation of NQ and carboxymethylation of C, are then two offsets).\n"
                        + "An offset already in the table (same mass and sites) is not added again."),
                CommonMassOffsets.Entry::definition, this::addCommonOffset);
        commonOffsets.setMaximumRowCount(20);
        // as wide as its prompt, not as its longest name: its popup still widens to fit the names
        FieldWidth.setPx(commonOffsets, new JComboBox<>(new Object[]{commonPrompt}).getPreferredSize().width);
        final JButton paste = button("Paste masses...", "Add offsets from a list of masses, or from rows copied from a spreadsheet (Ctrl+V in the table)",
                () -> pasteMasses(clipboardText()));
        final JButton assign = button("Set sites and ions...", "Set the sites and ions of the selected rows, or of all rows, at once", this::assign);
        final JButton load = button("Load...", "Load offsets from a file (.tsv, .csv, or a .txt list of masses), replacing the table or adding to it", this::load);
        final JButton save = button("Save...", "Save the table to a .tsv or .csv file", this::save);
        final JButton clear = button("Clear", "Remove all offsets except the zero offset", this::clear);

        final FormGroup top = new FormGroup(1);
        top.span(noteAndButton(intro, help));
        top.unrel().row(addRow, duplicate, remove, moveUp, moveDown, sort);
        top.row(commonOffsets, paste, assign, load, save, clear);
        top.gapBefore(load, "para");

        // as many rows as fit, the columns sharing the width
        table.setPreferredScrollableViewportSize(new Dimension(Math.max(table.getPreferredSize().width,
                Dialogs.width(table, TABLE_CHARS)), VISIBLE_ROWS * table.getRowHeight()));
        final JScrollPane scroll = WorkArea.capScroll(new JScrollPane(table));

        adjustCheck.setToolTipText(SwingUtils.makeHtml(TOOLTIP_ADJUST));
        adjustCheck.addActionListener(e -> refreshAfterEdit());

        final IssueRenderer issueRenderer = new IssueRenderer();
        issuesList.setCellRenderer(issueRenderer);
        issuesList.setFixedCellHeight(issueRenderer.rowHeight(issuesList));
        issuesList.setSelectionMode(ListSelectionModel.SINGLE_SELECTION);
        issuesList.setVisibleRowCount(ISSUE_ROWS);
        issuesList.addListSelectionListener(e -> {
            Issue issue = issuesList.getSelectedValue();
            if (!e.getValueIsAdjusting() && issue != null && !navigating) {
                selectCell(issue.row, issue.column);
            }
        });

        final FormGroup bottom = new FormGroup(1);
        bottom.span(new Note("<b>Sites</b>: residues (<b>STY</b>), any residue (<b>*</b>), termini "
                        + "(<b>n^</b> <b>c^</b> peptide, <b>[^</b> <b>]^</b> protein; <b>nK</b> = K at a "
                        + "peptide N-terminus), and <b>{regex}</b> sequons such as <b>{N[^P][ST]}</b>. Add <b>-</b> "
                        + "to also allow unlocalized matches. Blank: anywhere. Several ion masses in a cell are separated by commas or spaces.",
                "Sites: residues (STY), any residue (*), termini (n^ c^ peptide, [^ ]^ protein; nK = K at a peptide N-terminus),\n"
                        + "and {regex} sequons such as {N[^P][ST]} (the offset goes on the first residue matched, or on capture group 1,\n"
                        + "e.g. T in {[A-Z](T)P[A-Z]P}). Add - to also allow unlocalized matches. Blank: anywhere.\n"
                        + "Several ion masses in a cell are separated by commas or spaces."));
        bottom.unrel().span(beside(adjustCheck, new Note(fixedModsHint())));
        bottom.unrel().span(issuesLabel);
        bottom.span(new JScrollPane(issuesList));
        bottom.unrel().span(beside(summaryLabel, statusLabel));

        final JPanel body = new JPanel(new MigLayout("insets 0, fill, wrap 1, hidemode 3",
                "[grow, fill]", "[]rel[grow, fill]rel[]"));
        body.setOpaque(false);
        body.add(top);
        body.add(scroll, new CC().grow().push());
        body.add(bottom);

        JButton ok = new JButton("OK");
        ok.setToolTipText("Use these offsets in the MSFragger search");
        ok.addActionListener(e -> onSave());
        JButton cancel = new JButton("Cancel");
        cancel.addActionListener(e -> onCancel());
        // OK, Cancel on every platform: the old footer tagged OK "ok" and Cancel "cancel" but gave each a cell of its
        // own, and MigLayout puts tagged buttons in the platform's order only within one cell
        final JPanel content = Dialogs.resizable(Dialogs.content(body, ok, cancel));

        setContentPane(content);
        setDefaultCloseOperation(DO_NOTHING_ON_CLOSE);
        addWindowListener(new WindowAdapter() {
            @Override
            public void windowClosing(WindowEvent e) {
                onCancel();
            }
        });
        content.registerKeyboardAction(e -> onCancel(), KeyStroke.getKeyStroke(KeyEvent.VK_ESCAPE, 0), JComponent.WHEN_IN_FOCUSED_WINDOW);
        model.addTableModelListener(e -> refreshAfterEdit());

        pack();
        setLocationRelativeTo(getOwner());
    }

    /** {@code note}, taking the row, then {@code button} at the right, 16 px after it: an explanation and its help. */
    static JPanel noteAndButton(Note note, JButton button) {
        final JPanel p = new JPanel(new MigLayout("insets 0, fillx, hidemode 3", "[grow, fill]para[]"));
        p.setOpaque(false);
        p.add(note, new CC().width("0:pref:").alignY("top"));
        p.add(button, new CC().alignY("top"));
        return p;
    }

    /**
     * {@code first} at its own width, then {@code second}, 16 px after it, taking the rest of the row, both at the top:
     * a check box or a label, and the note or text that goes with it, which may take two lines. A check box's text
     * and the first line of its note share a baseline.
     */
    static JPanel beside(JComponent first, JComponent second) {
        final JPanel p = new JPanel(new MigLayout("insets 0, fillx, hidemode 3", "[]para[grow, fill]"));
        p.setOpaque(false);
        final int below = first instanceof AbstractButton && second instanceof Note
                ? baseline(((Note) second).text()) - baseline(first) : 0;
        p.add(first, new CC().alignY("top").gapTop(Math.max(0, below) + "px"));
        p.add(second, new CC().width("0:pref:").alignY("top").gapTop(Math.max(0, -below) + "px"));
        return p;
    }

    /** The baseline of {@code c}'s first line at its preferred size, 0 if it has none. */
    private static int baseline(JComponent c) {
        final Dimension d = c.getPreferredSize();
        return Math.max(0, c.getBaseline(d.width, d.height));
    }

    private JButton button(String text, String tooltip, Runnable action) {
        JButton b = new JButton(text);
        b.setToolTipText(SwingUtils.makeHtml(tooltip));
        b.addActionListener(e -> {
            stopEditing();
            action.run();
        });
        return b;
    }

    private String fixedModsHint() {
        if (context.fixedMods.isEmpty()) {
            return "There are no fixed modifications on residues, so no offsets are adjusted.";
        }
        String mods = context.fixedMods.entrySet().stream().map(e -> e.getKey() + " " + signed(e.getValue())).collect(Collectors.joining(", "));
        return "Fixed modifications on residues: " + mods + ". Checked, the masses are the full modification of the unmodified "
                + "residue, and offsets on these residues are searched relative to the fixed modification (see the Searched as column).";
    }

    private static String signed(double v) {
        String s = MassOffsetUtils.formatMass(v);
        return v >= 0 ? "+" + s : s;
    }

    // ------------------------------------------------------------------------------------------------------------
    // columns

    @SuppressWarnings("unchecked")
    private Column<MassOffsetRow>[] columns() {
        return new Column[]{
                new Column<MassOffsetRow>(COL_MASS, "Mass (Da)", Double.class, 95,
                        "Required. The mass shift of the precursor, e.g. 79.96633 for phosphorylation or 203.07937 for HexNAc.\n"
                                + "Can be negative. With 'Adjust offset masses for fixed modifications' checked, enter the full\n"
                                + "modification of the unmodified residue. 0 is the zero offset: unmodified peptides (always searched).",
                        (i, r) -> r.mass, (r, v) -> r.mass = (Double) v),
                new Column<MassOffsetRow>(COL_SITES, "Sites", String.class, 165, TOOLTIP_SITES,
                        (i, r) -> r.sites, (r, v) -> r.sites = OffsetSites.clean(v == null ? "" : v.toString())),
                new Column<MassOffsetRow>(COL_DIAGNOSTIC, "Diagnostic ions (m/z)", String.class, 210,
                        "Optional, for labile modifications. Singly charged fragment ions of the modification itself, such as\n"
                                + "glycan oxonium ions (e.g. 204.08667, 366.13949). Spectra are searched for the offset only if their\n"
                                + "summed intensity reaches the 'Diagnostic ion minimum intensity' (0 to always search it).",
                        (i, r) -> r.diagnostic, (r, v) -> r.diagnostic = clean(v)),
                new Column<MassOffsetRow>(COL_PEPTIDE, "Peptide remainders (Da)", String.class, 175,
                        "Optional, for labile modifications. Masses of the parts of the modification that can stay on the intact\n"
                                + "peptide, matched as Y ions (peptide + remainder), e.g. 0, 203.07937 for a glycan losing all but\n"
                                + "a HexNAc. Include 0 for the bare peptide. Y ions are searched for every offset with peptide remainders.",
                        (i, r) -> r.peptide, (r, v) -> r.peptide = clean(v)),
                new Column<MassOffsetRow>(COL_FRAGMENT, "Fragment remainders (Da)", String.class, 165,
                        "Optional, for labile modifications. Masses of the parts of the modification that stay on fragment ions\n"
                                + "(of the 'Labile fragment ion series') containing the site, e.g. 203.07937 for N-glycans, or -18.01056\n"
                                + "(water loss) and 79.96633 (intact) for phosphorylation. 0 alone: the modification is lost from fragments.\n"
                                + "Values other than 0 need 'Localize mass shift (LOS)'.",
                        (i, r) -> r.fragment, (r, v) -> r.fragment = clean(v)),
                new Column<MassOffsetRow>(COL_SEARCHED, "Searched as", String.class, 170,
                        "How MSFragger searches the offset (read-only), if not as entered: with 'Adjust offset masses for fixed\n"
                                + "modifications' checked, residues with a fixed modification get an offset of their own, shifted by it.",
                        (i, r) -> {
                            MassOffsetSearch.Row s = check == null ? null : check.getSearchedRow(i);
                            return s != null && s.isAdjusted() ? s.describeSearched() : "";
                        }, null),
        };
    }

    private static String clean(Object v) {
        return v == null ? "" : v.toString().replaceAll("[\\t\\r\\n]+", " ").trim();
    }

    // ------------------------------------------------------------------------------------------------------------
    // checking

    private void recheck() {
        check = MassOffsetsCheck.run(model.getRows(), adjustCheck != null && adjustCheck.isSelected(), context);
    }

    private void refreshAfterEdit() {
        recheck();
        refresh();
    }

    private void refresh() {
        if (summaryLabel == null) {
            return;
        }
        List<Issue> issues = check.getIssues();
        navigating = true;
        issuesModel.clear();
        issues.forEach(issuesModel::addElement);
        navigating = false;
        long errors = check.count(Severity.ERROR);
        long warnings = check.count(Severity.WARNING);
        long notes = issues.size() - errors - warnings;
        if (issues.isEmpty()) {
            issuesLabel.setText("No problems found.");
            issuesLabel.setIcon(null);
        } else {
            List<String> parts = new ArrayList<>();
            if (errors > 0) {
                parts.add(errors + (errors == 1 ? " error (must be fixed before saving)" : " errors (must be fixed before saving)"));
            }
            if (warnings > 0) {
                parts.add(warnings + (warnings == 1 ? " warning" : " warnings"));
            }
            if (notes > 0) {
                parts.add(notes + (notes == 1 ? " note" : " notes"));
            }
            issuesLabel.setText(String.join(", ", parts) + "  (click one to go to its cell)");
            issuesLabel.setIcon(GlycanEditorUi.icon(errors > 0 ? Severity.ERROR : warnings > 0 ? Severity.WARNING : Severity.INFO));
        }

        MassOffsetSearch search = check.getSearch();
        long offsets = check.getOffsets().stream().filter(o -> !o.isZero()).count();
        String summary = offsets == 0 ? "No mass offsets: a regular search"
                : offsets + (offsets == 1 ? " mass offset" : " mass offsets") + " · labile search: " + search.getLabileMode().label;
        summaryLabel.setText(summary);
        summaryLabel.setToolTipText(SwingUtils.makeHtml("Labile search mode (set automatically): " + search.describeLabileMode()
                + (search.countAdjusted() > 0 ? "\n" + search.countAdjusted() + " offsets adjusted for fixed modifications" : "")
                + "\n" + search.getSearched().size() + " offsets searched, including the zero offset."));
        summaryLabel.setIcon(errors > 0 ? GlycanEditorUi.icon(Severity.ERROR) : warnings > 0 ? GlycanEditorUi.icon(Severity.WARNING) : null);
        table.repaint();
    }

    private void setStatus(String text) {
        final String html = SwingUtils.makeHtml(escape(text));
        if (html.equals(statusLabel.getText())) {
            return;
        }
        statusLabel.setText(html);
        FormLayouts.relayout(statusLabel); // one line or two: the table gives up or takes the room
    }

    // ------------------------------------------------------------------------------------------------------------
    // actions

    private boolean stopEditing() {
        return table.getCellEditor() == null || table.getCellEditor().stopCellEditing();
    }

    void addRow() {
        int selected = table.getSelectedRow();
        int index = selected >= 0 ? table.getSelectionModel().getMaxSelectionIndex() + 1 : model.getRowCount();
        model.insertRow(index, new MassOffsetRow());
        selectCell(index, null);
        if (table.editCellAt(index, 0)) {
            Component editor = table.getEditorComponent();
            if (editor != null) {
                editor.requestFocusInWindow();
            }
        }
    }

    private void duplicateRows() {
        int[] rows = table.getSelectedRows();
        if (rows.length == 0) {
            SwingUtils.showInfoDialog(this, "Select the rows to duplicate first.", "Duplicate");
            return;
        }
        List<MassOffsetRow> copies = model.copyRows();
        int insertAt = rows[rows.length - 1] + 1;
        for (int i = 0; i < rows.length; i++) {
            model.insertRow(insertAt + i, copies.get(rows[i]));
        }
        selectRows(insertAt, insertAt + rows.length - 1);
    }

    void removeRows() {
        int[] rows = table.getSelectedRows();
        if (rows.length == 0) {
            return;
        }
        model.removeRows(rows);
        if (model.getRowCount() > 0) {
            int next = Math.min(rows[0], model.getRowCount() - 1);
            table.setRowSelectionInterval(next, next);
        }
        setStatus("Removed " + rows.length + (rows.length == 1 ? " row." : " rows."));
    }

    private void moveRows(int by) {
        int[] rows = table.getSelectedRows();
        if (rows.length == 0) {
            return;
        }
        int first = rows[0];
        int last = rows[rows.length - 1];
        if (last - first + 1 != rows.length) {
            SwingUtils.showInfoDialog(this, "Select a block of adjacent rows to move them.", "Move rows");
            return;
        }
        if (model.moveRows(first, last, by)) {
            selectRows(first + by, last + by);
        }
    }

    void sortByMass() {
        List<MassOffsetRow> rows = model.copyRows();
        rows.sort(Comparator.comparing((MassOffsetRow r) -> r.mass == null).thenComparing(r -> !r.isZero())
                .thenComparing(r -> r.mass == null ? 0 : r.mass));
        model.setRows(rows);
        setStatus("Sorted by mass.");
    }

    private void clear() {
        long n = model.getRows().stream().filter(r -> !r.isBlank() && !r.isZero()).count();
        if (n > 0 && JOptionPane.showConfirmDialog(this, "Remove all " + n + " offsets (the zero offset is kept)?", "Clear",
                JOptionPane.OK_CANCEL_OPTION, JOptionPane.WARNING_MESSAGE) != JOptionPane.OK_OPTION) {
            return;
        }
        List<MassOffsetRow> rows = new ArrayList<>();
        rows.add(zeroRow());
        model.setRows(rows);
        setStatus("Cleared.");
    }

    /**
     * Add a common offset at the end of the table, entered for the fixed modifications and the 'Adjust offset masses'
     * setting ({@link CommonMassOffsets#toEnter}), unless the table already has it (same mass and sites)
     */
    void addCommonOffset(CommonMassOffsets.Entry entry) {
        stopEditing();
        List<MassOffset> current = new ArrayList<>();
        for (MassOffsetRow r : model.getRows()) {
            if (r.mass != null) {
                current.add(new MassOffset(r.mass, r.sites, null, null, null));
            }
        }
        List<MassOffset> missing = CommonMassOffsets.missing(current,
                CommonMassOffsets.toEnter(entry, adjustCheck.isSelected(), context.fixedMods));
        if (missing.isEmpty()) {
            setStatus(entry.name + " is already in the table.");
            return;
        }
        int first = model.getRowCount();
        for (MassOffset o : missing) {
            model.insertRow(model.getRowCount(), MassOffsetRow.of(o));
        }
        selectRows(first, model.getRowCount() - 1);
        setStatus("Added " + entry.name + (missing.size() == 1 ? "" : " (" + missing.size() + " offsets)")
                + " at the end of the table (selected).");
    }

    private MassOffsetRow zeroRow() {
        return model.getRows().stream().filter(MassOffsetRow::isZero).findFirst().map(MassOffsetRow::copy)
                .orElse(new MassOffsetRow(0.0, "", "", "", ""));
    }

    private static String clipboardText() {
        try {
            Object data = Toolkit.getDefaultToolkit().getSystemClipboard().getData(DataFlavor.stringFlavor);
            return data == null ? "" : data.toString();
        } catch (Exception e) {
            return "";
        }
    }

    /** The masses in the table, formatted with {@link MassOffsetUtils#formatMass} */
    private Set<String> existingKeys() {
        Set<String> keys = new LinkedHashSet<>();
        for (MassOffsetRow r : model.getRows()) {
            if (r.mass != null) {
                keys.add(MassOffsetUtils.formatMass(r.mass));
            }
        }
        return keys;
    }

    void pasteMasses(String text) {
        String initial = text != null && MassOffsetsFile.parse(text, false).offsets.size() > 0 ? text : "";
        MassOffsetsAssignDialog d = MassOffsetsAssignDialog.paste(this, existingKeys(), initial);
        if (d != null) {
            addPasted(d);
        }
    }

    /** Add the offsets of a confirmed paste dialog */
    void addPasted(MassOffsetsAssignDialog d) {
        List<MassOffsetRow> newRows = d.getPastedRows();
        if (d.isReplaceTable()) {
            MassOffsetRow zero = zeroRow();
            List<MassOffsetRow> rows = new ArrayList<>();
            if (newRows.stream().noneMatch(MassOffsetRow::isZero)) {
                rows.add(zero);
            }
            rows.addAll(newRows);
            model.setRows(rows);
            selectRows(0, Math.max(0, rows.size() - 1));
            setStatus("Replaced the table with " + newRows.size() + " pasted offsets.");
        } else {
            int first = model.getRowCount();
            for (MassOffsetRow r : newRows) {
                model.insertRow(model.getRowCount(), r);
            }
            if (!newRows.isEmpty()) {
                selectRows(first, model.getRowCount() - 1);
            }
            setStatus("Added " + newRows.size() + " pasted offsets at the end of the table (selected).");
        }
    }

    private void assign() {
        MassOffsetsAssignDialog d = MassOffsetsAssignDialog.assign(this, table.getSelectedRows().length,
                (int) model.getRows().stream().filter(r -> !r.isBlank()).count());
        if (d != null) {
            applyAssign(d, table.getSelectedRows());
        }
    }

    /** Apply a confirmed assign dialog to the selected rows (or all rows, as it says) */
    void applyAssign(MassOffsetsAssignDialog d, int[] selected) {
        if (!d.changesAnything()) {
            return;
        }
        List<MassOffsetRow> rows = model.copyRows();
        Set<Integer> targets = new LinkedHashSet<>();
        if (d.isAllRows()) {
            for (int i = 0; i < rows.size(); i++) {
                targets.add(i);
            }
        } else {
            for (int i : selected) {
                targets.add(i);
            }
        }
        int changed = 0;
        for (int i : targets) {
            MassOffsetRow r = rows.get(i);
            if (r.isBlank() || (d.isKeepZero() && r.isZero())) {
                continue;
            }
            MassOffsetRow before = r.copy();
            d.applyTo(r);
            if (!before.equals(r)) {
                changed++;
            }
        }
        model.setRows(rows);
        if (!d.isAllRows() && selected.length > 0) {
            table.getSelectionModel().clearSelection();
            for (int i : selected) {
                table.getSelectionModel().addSelectionInterval(i, i);
            }
        }
        setStatus("Changed " + changed + (changed == 1 ? " offset." : " offsets."));
    }

    private void load() {
        String loc = Fragpipe.propsVarGet(PROP_FILECHOOSER_LAST_PATH);
        JFileChooser fc = FileChooserUtils.builder("Load mass offsets").approveButton("Load").mode(FileChooserUtils.FcMode.FILES_ONLY)
                .acceptAll(true).multi(false)
                .filters(java.util.Collections.singletonList(new javax.swing.filechooser.FileNameExtensionFilter(
                        "Mass offset tables and lists (.tsv, .csv, .txt)", "tsv", "csv", "txt")))
                .paths(Stream.of(loc)).create();
        if (fc.showOpenDialog(this) != JFileChooser.APPROVE_OPTION) {
            return;
        }
        Path path = fc.getSelectedFile().toPath();
        Fragpipe.propsVarSet(PROP_FILECHOOSER_LAST_PATH, path.toString());
        MassOffsetsFile.ReadResult r;
        try {
            r = MassOffsetsFile.read(path);
        } catch (IOException ex) {
            log.error("Could not read mass offsets from {}", path, ex);
            SwingUtils.showErrorDialog(this, "Could not read " + path + ":\n" + ex.getMessage(), "Load mass offsets");
            return;
        }
        loadOffsets(r, path.getFileName().toString());
    }

    /**
     * Put offsets read from a file into the table, asking whether to replace it or add to it.
     * @return false if nothing was loaded
     */
    boolean loadOffsets(MassOffsetsFile.ReadResult r, String name) {
        if (r.offsets.isEmpty()) {
            SwingUtils.showErrorDialog(this, "No mass offsets found in " + name + "."
                    + (r.problems.isEmpty() ? "" : "\n" + String.join("\n", r.problems.subList(0, Math.min(8, r.problems.size())))), "Load mass offsets");
            return false;
        }
        if (!r.problems.isEmpty()) {
            int choice = JOptionPane.showConfirmDialog(this, SwingUtils.makeHtml(escape(r.problems.size() + " lines of " + name
                            + " could not be read:\n" + String.join("\n", r.problems.subList(0, Math.min(8, r.problems.size())))
                            + (r.problems.size() > 8 ? "\n..." : "") + "\n\nLoad the " + r.offsets.size() + " offsets that could be read?")),
                    "Load mass offsets", JOptionPane.OK_CANCEL_OPTION, JOptionPane.WARNING_MESSAGE);
            if (choice != JOptionPane.OK_OPTION) {
                return false;
            }
        }
        boolean replace = true;
        if (model.getRows().stream().anyMatch(row -> !row.isBlank() && !row.isZero())) {
            String[] options = {"Replace the table", "Add to the table", "Cancel"};
            int choice = JOptionPane.showOptionDialog(this, String.format("Load %d offsets from %s:", r.offsets.size(), name),
                    "Load mass offsets", JOptionPane.DEFAULT_OPTION, JOptionPane.QUESTION_MESSAGE, null, options, options[0]);
            if (choice != 0 && choice != 1) {
                return false;
            }
            replace = choice == 0;
        }
        List<MassOffsetRow> loaded = r.offsets.stream().map(MassOffsetRow::of).collect(Collectors.toList());
        List<MassOffsetRow> rows = replace ? new ArrayList<>() : model.copyRows();
        if (replace && loaded.stream().noneMatch(MassOffsetRow::isZero)) {
            rows.add(zeroRow());
        }
        rows.addAll(loaded);
        model.setRows(rows);
        setStatus((replace ? "Loaded " : "Added ") + loaded.size() + " offsets from " + name + "."
                + (r.massList ? " The file was a list of masses: set their sites and ions with Set sites and ions." : ""));
        return true;
    }

    private void save() {
        if (!stopEditing()) {
            return;
        }
        recheck();
        if (check.hasErrors()) {
            SwingUtils.showErrorDialog(this, "Fix the errors in the table before saving it (see the list under the table).", "Save mass offsets");
            return;
        }
        FileNameEndingFilter filter = new FileNameEndingFilter("Mass offset table (.tsv, .csv)", "tsv", "csv");
        Path path = TabWorkflow.getSaveFilePath(null, PROP_FILECHOOSER_LAST_PATH, filter, ".tsv", false, this);
        if (path == null) {
            return;
        }
        if (!path.getFileName().toString().toLowerCase().endsWith(".tsv") && !path.getFileName().toString().toLowerCase().endsWith(".csv")) {
            path = path.resolveSibling(path.getFileName() + ".tsv");
        }
        try {
            MassOffsetsFile.write(path, check.getOffsets());
            setStatus("Saved " + check.getOffsets().size() + " offsets to " + path.getFileName() + ".");
        } catch (IOException ex) {
            log.error("Could not save mass offsets to {}", path, ex);
            SwingUtils.showErrorDialog(this, "Could not save to " + path + ":\n" + ex.getMessage(), "Save mass offsets");
        }
    }

    void onSave() {
        if (!stopEditing()) {
            return;
        }
        refreshAfterEdit();
        List<Issue> errors = check.getIssues().stream().filter(i -> i.severity == Severity.ERROR).collect(Collectors.toList());
        if (!errors.isEmpty()) {
            Issue first = errors.get(0);
            StringBuilder sb = new StringBuilder("Fix these before saving:\n");
            for (Issue issue : errors.subList(0, Math.min(errors.size(), 6))) {
                sb.append(issue.row < 0 ? "• " : "• Row " + (issue.row + 1) + ": ").append(escape(issue.message)).append('\n');
            }
            if (errors.size() > 6) {
                sb.append("... and ").append(errors.size() - 6).append(" more.\n");
            }
            SwingUtils.showErrorDialog(this, sb.toString(), "Cannot save mass offsets");
            selectCell(first.row, first.column);
            return;
        }
        List<MassOffset> offsets = new ArrayList<>(check.getOffsets());
        if (offsets.stream().noneMatch(MassOffset::isZero)) {
            offsets.add(0, new MassOffset(0));
        }
        result = new Result(offsets, adjustCheck.isSelected());
        dispose();
    }

    private boolean isChanged() {
        List<MassOffsetRow> now = model.getRows().stream().filter(r -> !r.isBlank()).collect(Collectors.toList());
        return !now.equals(initialRows) || adjustCheck.isSelected() != initialAdjust;
    }

    private void onCancel() {
        stopEditing();
        if (isChanged()) {
            int choice = JOptionPane.showConfirmDialog(this, "Discard your changes to the mass offsets?", "Discard changes",
                    JOptionPane.YES_NO_OPTION, JOptionPane.WARNING_MESSAGE);
            if (choice != JOptionPane.YES_OPTION) {
                return;
            }
        }
        dispose();
    }

    void selectCell(int row, String columnKey) {
        if (row < 0 || row >= model.getRowCount()) {
            return;
        }
        int col = columnKey == null ? -1 : model.indexOf(columnKey);
        table.setRowSelectionInterval(row, row);
        if (col >= 0) {
            table.setColumnSelectionInterval(col, col);
        }
        table.scrollRectToVisible(table.getCellRect(row, Math.max(col, 0), true));
        table.requestFocusInWindow();
    }

    void selectRows(int first, int last) {
        if (model.getRowCount() == 0) {
            return;
        }
        table.setRowSelectionInterval(first, last);
        table.scrollRectToVisible(table.getCellRect(last, 0, true));
        table.scrollRectToVisible(table.getCellRect(first, 0, true));
    }

    // ------------------------------------------------------------------------------------------------------------
    // table

    /** Table that colors cells with problems and explains them, and columns, in tooltips */
    private final class OffsetsTable extends JTable {

        OffsetsTable() {
            super(model);
            setAutoResizeMode(AUTO_RESIZE_SUBSEQUENT_COLUMNS);
            setRowHeight(Math.max(getRowHeight(), getFontMetrics(getFont()).getHeight() + 8));
            setShowHorizontalLines(true);
            setShowVerticalLines(true);
            setGridColor(new Color(0xE3E3E3));
            setFillsViewportHeight(true);
            setSurrendersFocusOnKeystroke(true);
            setCellSelectionEnabled(false);
            setRowSelectionAllowed(true);
            getSelectionModel().setSelectionMode(ListSelectionModel.MULTIPLE_INTERVAL_SELECTION);
            putClientProperty("terminateEditOnFocusLost", Boolean.TRUE);
            getTableHeader().setReorderingAllowed(false);
            setDefaultRenderer(Double.class, new GlycanDefinitionsTablePanel.NumberRenderer());
            for (int i = 0; i < model.getColumnCount(); i++) {
                TableColumn c = getColumnModel().getColumn(i);
                c.setPreferredWidth(model.getColumn(i).preferredWidth);
            }
            getColumnModel().getColumn(model.indexOf(COL_SITES)).setCellRenderer(new SitesRenderer());
            getColumnModel().getColumn(model.indexOf(COL_SEARCHED)).setCellRenderer(new SearchedRenderer());

            getInputMap(WHEN_FOCUSED).put(KeyStroke.getKeyStroke(KeyEvent.VK_V, Toolkit.getDefaultToolkit().getMenuShortcutKeyMaskEx()), "pasteOffsets");
            getActionMap().put("pasteOffsets", new AbstractAction() {
                @Override
                public void actionPerformed(ActionEvent e) {
                    pasteMasses(clipboardText());
                }
            });
            getInputMap(WHEN_FOCUSED).put(KeyStroke.getKeyStroke(KeyEvent.VK_DELETE, 0), "removeOffsets");
            getActionMap().put("removeOffsets", new AbstractAction() {
                @Override
                public void actionPerformed(ActionEvent e) {
                    if (stopEditing()) {
                        removeRows();
                    }
                }
            });
            addMouseListener(new MouseAdapter() {
                @Override
                public void mousePressed(MouseEvent e) {
                    maybePopup(e);
                }

                @Override
                public void mouseReleased(MouseEvent e) {
                    maybePopup(e);
                }
            });
        }

        private void maybePopup(MouseEvent e) {
            if (!e.isPopupTrigger()) {
                return;
            }
            int row = rowAtPoint(e.getPoint());
            if (row >= 0 && !isRowSelected(row)) {
                setRowSelectionInterval(row, row);
            }
            JPopupMenu menu = new JPopupMenu();
            menu.add(item("Set sites and ions...", MassOffsetsEditorDialog.this::assign));
            menu.add(item("Duplicate", MassOffsetsEditorDialog.this::duplicateRows));
            menu.add(item("Remove", MassOffsetsEditorDialog.this::removeRows));
            menu.addSeparator();
            menu.add(item("Add row", MassOffsetsEditorDialog.this::addRow));
            menu.add(item("Paste masses...", () -> pasteMasses(clipboardText())));
            menu.show(this, e.getX(), e.getY());
        }

        private JMenuItem item(String text, Runnable action) {
            JMenuItem item = new JMenuItem(text);
            item.addActionListener(ev -> {
                stopEditing();
                action.run();
            });
            return item;
        }

        @Override
        protected JTableHeader createDefaultTableHeader() {
            return new JTableHeader(columnModel) {
                @Override
                public String getToolTipText(MouseEvent e) {
                    int col = columnAtPoint(e.getPoint());
                    if (col < 0) {
                        return null;
                    }
                    Column<MassOffsetRow> c = model.getColumn(convertColumnIndexToModel(col));
                    return "<html><div style='width:420px'><b>" + escape(c.title) + "</b><br/>" + htmlTooltip(c.tooltip) + "</div></html>";
                }
            };
        }

        @Override
        public Component prepareRenderer(TableCellRenderer renderer, int row, int column) {
            Component c = super.prepareRenderer(renderer, row, column);
            if (!isRowSelected(row)) {
                Severity severity = worstSeverity(row, model.getColumn(convertColumnIndexToModel(column)).key);
                c.setBackground(severity == Severity.ERROR ? GlycanEditorUi.ERROR_BACKGROUND
                        : severity == Severity.WARNING ? GlycanEditorUi.WARNING_BACKGROUND : getBackground());
            }
            return c;
        }

        @Override
        public String getToolTipText(MouseEvent e) {
            Point p = e.getPoint();
            int row = rowAtPoint(p);
            int col = columnAtPoint(p);
            if (row < 0 || col < 0) {
                return null;
            }
            Column<MassOffsetRow> column = model.getColumn(convertColumnIndexToModel(col));
            StringBuilder sb = new StringBuilder();
            for (Issue issue : check.getIssues(row)) {
                if (issue.column == null || issue.column.equals(column.key)) {
                    sb.append(issueHtml(issue)).append("<br/>");
                }
            }
            if (COL_SITES.equals(column.key)) {
                sb.append("<b>Allowed on:</b> ").append(escape(OffsetSites.describe(model.getRow(row).sites))).append("<br/>");
            }
            if (sb.length() > 0) {
                sb.append("<br/>");
            }
            sb.append("<b>").append(escape(column.title)).append("</b><br/>").append(htmlTooltip(column.tooltip));
            return "<html><div style='width:420px'>" + sb + "</div></html>";
        }
    }

    private static String htmlTooltip(String tooltip) {
        return tooltip.startsWith("<html>") ? tooltip.substring(6).replace("</html>", "") : escape(tooltip).replace("\n", "<br/>");
    }

    private Severity worstSeverity(int row, String columnKey) {
        Severity worst = null;
        for (Issue issue : check.getIssues(row)) {
            if ((issue.column == null || issue.column.equals(columnKey)) && issue.severity != Severity.INFO
                    && (worst == null || issue.severity.compareTo(worst) < 0)) {
                worst = issue.severity;
            }
        }
        return worst;
    }

    private static String issueHtml(Issue issue) {
        String color = String.format("#%06X", GlycanEditorUi.color(issue.severity).getRGB() & 0xFFFFFF);
        String label = issue.severity == Severity.ERROR ? "Error" : issue.severity == Severity.WARNING ? "Warning" : "Note";
        return "<span style='color:" + color + "'><b>" + label + ":</b></span> " + escape(issue.message);
    }

    /** The sites as entered, "anywhere" (grey) if blank */
    private static final class SitesRenderer extends DefaultTableCellRenderer {
        @Override
        public Component getTableCellRendererComponent(JTable table, Object value, boolean isSelected, boolean hasFocus, int row, int column) {
            String text = value == null ? "" : value.toString();
            super.getTableCellRendererComponent(table, text.isEmpty() ? "anywhere" : text, isSelected, hasFocus, row, column);
            if (!isSelected) {
                setForeground(text.isEmpty() ? GlycanEditorUi.HINT_COLOR : table.getForeground());
            }
            return this;
        }
    }

    private static final class SearchedRenderer extends DefaultTableCellRenderer {
        SearchedRenderer() {
            setHorizontalAlignment(SwingConstants.LEFT);
        }

        @Override
        public Component getTableCellRendererComponent(JTable table, Object value, boolean isSelected, boolean hasFocus, int row, int column) {
            super.getTableCellRendererComponent(table, value, isSelected, hasFocus, row, column);
            if (!isSelected) {
                setForeground(GlycanEditorUi.INFO_COLOR);
            }
            return this;
        }
    }

    private final class IssueRenderer extends DefaultListCellRenderer {
        @Override
        public Component getListCellRendererComponent(JList<?> list, Object value, int index, boolean isSelected, boolean cellHasFocus) {
            Issue issue = (Issue) value;
            int col = issue.column == null ? -1 : model.indexOf(issue.column);
            String where = issue.row < 0 ? "All offsets" : "Row " + (issue.row + 1) + (col >= 0 ? ", " + model.getColumn(col).title : "");
            JLabel l = row(list, "<html><b>" + escape(where) + ":</b> " + escape(issue.message) + "</html>", issue.severity,
                    index, isSelected, cellHasFocus);
            l.setToolTipText("<html><div style='width:420px'>" + issueHtml(issue) + "</div></html>");
            return l;
        }

        /** The height of a row of the list, a line of text beside its icon, whether or not the list has issues. */
        int rowHeight(JList<?> list) {
            return row(list, "<html><b>Row 1:</b> -</html>", Severity.ERROR, 0, false, false).getPreferredSize().height;
        }

        private JLabel row(JList<?> list, String html, Severity severity, int index, boolean isSelected, boolean cellHasFocus) {
            JLabel l = (JLabel) super.getListCellRendererComponent(list, html, index, isSelected, cellHasFocus);
            l.setIcon(GlycanEditorUi.icon(severity));
            l.setIconTextGap(6);
            l.setBorder(BorderFactory.createEmptyBorder(2, 4, 2, 4));
            return l;
        }
    }

    // ------------------------------------------------------------------------------------------------------------
    // help

    public static final String TOOLTIP_SITES = "<html>Optional. Where the offset can be placed. Blank: anywhere (any residue, or not localized).<br/>"
            + "<table border='0' cellpadding='1'>"
            + "<tr><td><b>STY</b></td><td>residues S, T, or Y</td></tr>"
            + "<tr><td><b>*</b></td><td>any residue</td></tr>"
            + "<tr><td><b>n^ c^</b></td><td>any peptide N- / C-terminus</td></tr>"
            + "<tr><td><b>[^ ]^</b></td><td>any protein N- / C-terminus</td></tr>"
            + "<tr><td><b>nQ ]K</b></td><td>Q at a peptide N-terminus; K at a protein C-terminus</td></tr>"
            + "<tr><td><b>{N[^P][ST]}</b></td><td>sequon: N followed by any residue but P, then S or T (N-glycans)</td></tr>"
            + "<tr><td><b>{[A-Z](T)P[A-Z]P}</b></td><td>sequon with a capture group: T of X-T-P-X-P</td></tr>"
            + "<tr><td><b>ST{N[^P][ST]}</b></td><td>residues and sequons together</td></tr>"
            + "<tr><td><b>ST-</b></td><td>S or T, and also allowed unlocalized</td></tr>"
            + "<tr><td><b>(t1)</b></td><td>an extended amino acid defined under Non-natural Amino Acids</td></tr>"
            + "</table>"
            + "Sequons are Java regular expressions in braces, matched to the protein sequence around the peptide. The offset<br/>"
            + "goes on the residue matched by capture group 1, or, without a group, on the first residue of the match.<br/>"
            + "They cannot use the ^ or $ anchors (use n, c, [ or ] for termini), ';', or more than 64 characters.</html>";

    public static final String TOOLTIP_ADJUST = "Checked (default): enter each offset as the full modification of the unmodified residue.\n"
            + "MSFragger searches peptides with the fixed modifications applied, so an offset on a residue with a fixed\n"
            + "modification is searched as the difference: an offset of +100 on A and C, with C +57.02146 fixed, is searched as\n"
            + "+100 on A and +42.97854 on C. Peptide and fragment remainders of that residue shift the same way; diagnostic ions do not.\n"
            + "Only residue sites are adjusted: terminal sites, sequons, offsets allowed anywhere, and the zero offset are searched as entered.\n"
            + "Unchecked: the masses are searched as entered, as shifts from the residue with its fixed modification.";

    public static final String HELP = "<h2>Mass offsets</h2>"
            + "<p>A mass offset search looks for peptides whose precursor mass is shifted by one of a list of masses, in addition to "
            + "unmodified peptides (the <b>zero offset</b>, always searched). It suits modifications that are too large, too "
            + "varied, or too labile to search as variable modifications, such as glycans, ADP-ribosylation, or chemical probes. "
            + "Unlike an open search, only the listed masses are searched, each within the precursor mass tolerance.</p>"
            + "<p>Each offset can be limited to <b>sites</b>, and labile modifications, which fall apart in the mass spectrometer, "
            + "can be given the <b>ions</b> they produce. MSFragger then localizes each offset to a site and scores the "
            + "modification's own fragment ions.</p>"
            + "<h3>Columns</h3>"
            + "<table border='0' cellpadding='3'>"
            + "<tr><td valign='top'><b>Mass</b></td><td>Required. The shift of the precursor mass, in Da. See <i>Fixed modifications</i> below.</td></tr>"
            + "<tr><td valign='top'><b>Sites</b></td><td>Optional; blank allows the offset anywhere. See <i>Sites</i> below.</td></tr>"
            + "<tr><td valign='top'><b>Diagnostic ions</b></td><td>m/z values (1+) of fragment ions of the modification itself, e.g. "
            + "the oxonium ions 204.08667 (HexNAc) and 366.13949 (HexHexNAc) of glycans. With a <b>Diagnostic ion minimum "
            + "intensity</b> above 0, a spectrum is only searched for the offset if the summed intensity of its diagnostic ions "
            + "reaches that fraction of the base peak; the ions are also removed from the spectrum before matching.</td></tr>"
            + "<tr><td valign='top'><b>Peptide remainders</b></td><td>Masses of the parts of the modification that can stay on the "
            + "intact peptide, matched as Y ions (peptide + remainder). Include 0 for the bare peptide. MSFragger searches Y ions "
            + "for every offset with peptide remainders, whatever the <b>Fragment ion series</b>; <b>Min sequence-specific ions</b>, "
            + "under <i>Peak matching (advanced)</i>, sets how many other (b, y, ...) ions a match must have.</td></tr>"
            + "<tr><td valign='top'><b>Fragment remainders</b></td><td>Masses of the parts of the modification that stay on fragment "
            + "ions containing the site, for the ion types in the <b>Labile fragment ion series</b>: these fragments are matched with "
            + "the remainders instead of the full offset. 0 alone means the modification is lost from fragments entirely. Values other "
            + "than 0 need <b>Localize mass shift (LOS)</b>.</td></tr>"
            + "<tr><td valign='top'><b>Searched as</b></td><td>How the offset is searched, when the fixed-modification adjustment changes it.</td></tr>"
            + "</table>"
            + "<h3>Sites</h3>"
            + "<table border='0' cellpadding='3'>"
            + "<tr><td valign='top'><code>STY</code></td><td>Residues: the offset can be on S, T, or Y.</td></tr>"
            + "<tr><td valign='top'><code>*</code></td><td>Any residue (the offset must be localized to one).</td></tr>"
            + "<tr><td valign='top'><code>n^</code> <code>c^</code></td><td>Any peptide N-terminus / C-terminus.</td></tr>"
            + "<tr><td valign='top'><code>[^</code> <code>]^</code></td><td>Any protein N-terminus / C-terminus.</td></tr>"
            + "<tr><td valign='top'><code>nQ</code> <code>[M</code> <code>cK</code></td><td>A residue at a terminus: Q at a peptide "
            + "N-terminus, M at a protein N-terminus, K at a peptide C-terminus.</td></tr>"
            + "<tr><td valign='top'><code>{regex}</code></td><td>A <b>sequon</b>: a Java regular expression matched to the protein "
            + "sequence (uppercase one-letter codes) around the peptide. The offset is placed on the residue matched by the first "
            + "capture group, or, without a group, on the first residue of the match.</td></tr>"
            + "<tr><td valign='top'><code>-</code></td><td>Also allow matches with the offset not localized to any site. Offsets "
            + "with diagnostic or remainder ions are always allowed unlocalized.</td></tr>"
            + "<tr><td valign='top'><code>(name)</code></td><td>An extended amino acid defined under <b>Non-natural Amino Acids</b>.</td></tr>"
            + "</table>"
            + "<p>These can be combined, e.g. <code>ST{N[^P][ST]}</code> or <code>K[^</code>.</p>"
            + "<h3>Sequon examples</h3>"
            + "<table border='0' cellpadding='3'>"
            + "<tr><td valign='top'><code>{N[^P][ST]}</code></td><td>N-glycosylation: N, then any residue except P, then S or T. The offset goes on N.</td></tr>"
            + "<tr><td valign='top'><code>{N[^P][STC]}</code></td><td>As above, also allowing N-X-C.</td></tr>"
            + "<tr><td valign='top'><code>{[A-Z](T)P[A-Z]P}</code></td><td>T of an X-T-P-X-P motif: the capture group <code>(T)</code> marks T, not the first residue.</td></tr>"
            + "<tr><td valign='top'><code>{[ST].(N)}</code></td><td>N two residues after S or T. Use a capture group rather than a look-behind, "
            + "which cannot see residues before the match.</td></tr>"
            + "<tr><td valign='top'><code>{(K)(?!P)}</code></td><td>K not followed by P (a look-ahead).</td></tr>"
            + "<tr><td valign='top'><code>{C[^C]{0,2}C}</code></td><td>The first C of C-X-C or C-X-X-C (quantifier braces are allowed).</td></tr>"
            + "</table>"
            + "<p>Sequons cannot use the <code>^</code> or <code>$</code> anchors (to negate a class, as in <code>[^P]</code>, is fine): "
            + "use <code>n</code>, <code>c</code>, <code>[</code>, or <code>]</code> for termini. They cannot contain <code>;</code> "
            + "and are at most 64 characters long. Matching ignores case.</p>"
            + "<h3>Labile search mode (automatic)</h3>"
            + "<p>Offsets with diagnostic or remainder ions are searched as labile modifications. MSFragger's labile search mode is "
            + "set from the offsets: <b>off</b> if no offset has such ions, <b>labile</b> if every offset has them, and "
            + "<b>partial labile</b> if only some do, so that each offset is searched as labile or not by its own ions. For an offset "
            + "that is labile but has no other ions, enter a fragment remainder of 0.</p>"
            + "<h3>Fixed modifications</h3>"
            + "<p>MSFragger searches peptides with the fixed modifications applied, e.g. carbamidomethylated C (+57.02146). With "
            + "<b>Adjust offset masses for fixed modifications</b> checked (the default), enter each mass as the full modification of "
            + "the unmodified residue: offsets on residues with a fixed modification are searched relative to it. For example, a "
            + "+100 offset on A and C is searched as +100 on A and +42.97854 on C. The peptide and fragment remainders of those "
            + "residues shift the same way (a remainder of 0 means the bare residue); diagnostic ions do not. Only residue sites are "
            + "adjusted: terminal sites, sequons, offsets allowed anywhere, and the zero offset are searched as entered. Uncheck it "
            + "if your masses already are shifts from the residues with their fixed modifications.</p>"
            + "<h3>Entering many offsets</h3>"
            + "<ul>"
            + "<li><b>Paste masses</b> (or Ctrl+V in the table) adds a list of masses, e.g. a column copied from a spreadsheet, or rows "
            + "with tab-separated columns in the order of the table.</li>"
            + "<li><b>Set sites and ions</b> sets the sites or ions of the selected rows, or of all rows, at once: replacing, adding "
            + "to, or clearing them.</li>"
            + "<li><b>Load</b> reads a table (.tsv or .csv, with the columns in the order of the table or named in a header row) or a "
            + "list of masses (.txt). <b>Save</b> writes a .tsv or .csv table that can be loaded again or edited in a spreadsheet.</li>"
            + "<li>Glycan databases loaded on the Glyco tab are put here as offsets with their sites and ions.</li>"
            + "</ul>";
}
