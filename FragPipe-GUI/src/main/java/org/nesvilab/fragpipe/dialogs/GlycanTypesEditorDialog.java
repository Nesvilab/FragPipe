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

import static org.nesvilab.fragpipe.tools.glyco.GlycanTypesCheck.COL_NAME;
import static org.nesvilab.fragpipe.tools.glyco.GlycanTypesCheck.COL_REQUIREMENTS;
import static org.nesvilab.fragpipe.tools.glyco.GlycanTypesCheck.COL_SITES;

import java.awt.Color;
import java.awt.Component;
import java.awt.Dimension;
import java.awt.Point;
import java.awt.Window;
import java.awt.event.KeyEvent;
import java.awt.event.MouseEvent;
import java.awt.event.WindowAdapter;
import java.awt.event.WindowEvent;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.function.Predicate;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import javax.swing.BorderFactory;
import javax.swing.DefaultListCellRenderer;
import javax.swing.DefaultListModel;
import javax.swing.JButton;
import javax.swing.JComponent;
import javax.swing.JDialog;
import javax.swing.JFileChooser;
import javax.swing.JLabel;
import javax.swing.JList;
import javax.swing.JOptionPane;
import javax.swing.JPanel;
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
import org.nesvilab.fragpipe.theme.FragPipeTheme;
import org.nesvilab.fragpipe.theme.Spacing;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.Severity;
import org.nesvilab.fragpipe.tools.glyco.GlycanTypes;
import org.nesvilab.fragpipe.tools.glyco.GlycanTypes.GlycanType;
import org.nesvilab.fragpipe.tools.glyco.GlycanTypesCheck;
import org.nesvilab.fragpipe.tools.glyco.GlycanTypesCheck.Issue;
import org.nesvilab.fragpipe.tools.glyco.GlycanTypesField;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Dialogs;
import org.nesvilab.utils.swing.FileChooserUtils;
import org.nesvilab.utils.swing.FileNameEndingFilter;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.Note;
import org.nesvilab.utils.swing.WorkArea;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * Editor for the glycan types GlycoReporter sorts glycans into ({@link GlycanTypes}): one row per type, in the order
 * they are tried, checked as they are edited ({@link GlycanTypesCheck}), each row also said in words. The types can be
 * cleared, set back to the defaults, and saved to or loaded from a file. OK gives the new value of the Glyco tab's
 * glycan types parameter.
 */
public class GlycanTypesEditorDialog extends JDialog {

    private static final Logger log = LoggerFactory.getLogger(GlycanTypesEditorDialog.class);
    /** The window's title. */
    static final String TITLE = "Glycan types";
    /** The title of the help window. */
    static final String HELP_TITLE = "Glycan types help";
    /** The rows the table shows where the screen has the room. */
    static final int VISIBLE_ROWS = 12;
    /** The table's width, in digits, where the screen has the room: its columns share it. */
    static final int TABLE_CHARS = 150;
    /** The rows the list of issues shows before it scrolls. */
    static final int ISSUE_ROWS = 3;
    /** The folder the file choosers of Load and Save open in. */
    static final String PROP_FILECHOOSER_LAST_PATH = "glycantypes.filechooser.path";
    static final String COL_ORDER = "order";
    static final String COL_MEANING = "meaning";
    /** The extension of a saved glycan types file. */
    static final String FILE_EXTENSION = "txt";

    private final List<GlycanType> initialTypes;
    private final Predicate<String> isDefined;
    private final String definedNamesText;
    private final GlycanDefinitionsTableModel<GlycanType> model;
    private final TypesTable table;
    private GlycanTypesCheck check;
    private final DefaultListModel<Issue> issuesModel = new DefaultListModel<>();
    private final JList<Issue> issuesList = new JList<>(issuesModel);
    private final JLabel issuesLabel = new JLabel();
    private final JLabel summaryLabel = new JLabel();
    /** What the last action did: one line or two, so a new text lays the dialog out again ({@link #setStatus}). */
    private final JLabel statusLabel = GlycanEditorUi.status("");
    private boolean navigating;
    /** The value OK gives; null until then. */
    private String result;

    /**
     * Edit the glycan types of a {@code glyco.glycan_types} value (empty: the defaults).
     *
     * @param isDefined    whether a residue or modification name is in the glycan definitions; null to skip that check
     * @param residueNames the defined residues, in order, for the tips; may be empty
     * @param modNames     the defined modifications, in order, for the tips; may be empty
     * @return the new value, empty for the default types, or null if the dialog was canceled
     */
    public static String edit(Component parent, String value, Predicate<String> isDefined, List<String> residueNames,
                              List<String> modNames) {
        List<GlycanType> types;
        try {
            types = GlycanTypes.isDefault(value) ? GlycanTypes.defaults() : GlycanTypes.parse(value);
        } catch (IllegalArgumentException ex) {
            log.warn("Could not read the glycan types {}: {}", value, ex.getMessage());
            SwingUtils.showErrorDialog(parent, "The glycan types could not be read, so the editor starts with the default "
                    + "types:\n" + ex.getMessage(), TITLE);
            types = GlycanTypes.defaults();
        }
        GlycanTypesEditorDialog d = new GlycanTypesEditorDialog(SwingUtils.findParentFrame(parent), types, isDefined,
                residueNames, modNames);
        d.setVisible(true);
        return d.result;
    }

    GlycanTypesEditorDialog(Window owner, List<GlycanType> types, Predicate<String> isDefined, List<String> residueNames,
                            List<String> modNames) {
        super(owner, TITLE, ModalityType.APPLICATION_MODAL);
        final List<GlycanType> shown = forDisplay(types);
        this.initialTypes = copies(shown);
        this.isDefined = isDefined;
        this.definedNamesText = definedNamesText(residueNames, modNames);
        model = new GlycanDefinitionsTableModel<>(GlycanType::copy, columns());
        model.setRows(shown);
        recheck();
        table = new TypesTable();
        init();
        refresh();
        // packed once the summary and the issues have their text, which gives them their height
        pack();
        setLocationRelativeTo(getOwner());
    }

    GlycanDefinitionsTableModel<GlycanType> getModel() {
        return model;
    }

    GlycanTypesCheck getCheck() {
        return check;
    }

    JTable getTable() {
        return table;
    }

    String getResult() {
        return result;
    }

    /**
     * One surface in the page insets (GUI-LAYOUT.md, section 1, Dialogs): the explanation and the help button, the
     * toolbar, the table, which takes the room the window has, the tip on writing requirements, the issues and their
     * list, then the summary and the status line, and OK and Cancel at the right. The table shows
     * {@value #VISIBLE_ROWS} rows where the screen has the room; on a smaller screen it gives up rows so that the window
     * fits the work area.
     */
    private void init() {
        setIconImages(ToolingUtils.loadIcon());

        final Note intro = new Note("Glycan types are the categories GlycoReporter sorts glycans into, such as Sialylated "
                + "or O-glycan, and FragViz shows. Each glycan takes the <b>first</b> type, from the top, whose residues and "
                + "composition it matches. Hover over a column header for what it means, and over a highlighted cell for "
                + "what is wrong with it.");
        final JButton help = GlycanEditorUi.helpButton("How glycan types work", HELP_TITLE, helpHtml());

        final JPanel toolbar = new JPanel(new MigLayout("insets 0, hidemode 3, gap rel 0"));
        toolbar.setOpaque(false);
        toolbar.add(button("Add row", "Add an empty row below the selected row (or at the end)", this::addRow));
        toolbar.add(button("Duplicate", "Copy the selected rows, e.g. to define a similar type", this::duplicateRows));
        toolbar.add(button("Remove", "Remove the selected rows", this::removeRows));
        toolbar.add(button("Move up", "Move the selected rows up. Types higher in the table are tried first.", () -> moveRows(-1)));
        toolbar.add(button("Move down", "Move the selected rows down. Types higher in the table are tried first.", () -> moveRows(1)));
        toolbar.add(button("Clear", "Remove every row, to define your own types from scratch", this::clearRows),
                new CC().gapBefore("para"));
        toolbar.add(button("Restore defaults", "Replace the table with the built-in glycan types", this::restoreDefaults));
        toolbar.add(button("Load from file...", "Replace the table with glycan types saved to a file with Save to file",
                this::loadFromFile), new CC().gapBefore("para"));
        toolbar.add(button("Save to file...", "Save the glycan types to a text file, one per line, to use them in other "
                + "workflows (Load from file)", this::saveToFile));

        // as many rows as fit, the columns sharing the width
        table.setPreferredScrollableViewportSize(new Dimension(Math.max(table.getPreferredSize().width,
                Dialogs.width(table, TABLE_CHARS)), VISIBLE_ROWS * table.getRowHeight()));

        final Note syntax = new Note("Requirements: <b>Fuc(1+)</b> 1 or more Fuc, <b>Hex(0-3)</b> at most 3 Hex, "
                + "<b>HexNAc(2)</b> exactly 2, <b>NeuAc+NeuGc(1+)</b> both counted together, <b>*(0)</b> nothing else. "
                + "Separate requirements with spaces; leave empty for any composition.",
                "Composition requirements: a residue or modification name, then a count range in brackets.\n"
                        + "Fuc(1+): 1 or more Fuc. Hex(0-3): at most 3 Hex. HexNAc(2): exactly 2 HexNAc. Hex(5-9): 5 to 9 Hex.\n"
                        + "NeuAc+NeuGc(1+): NeuAc and NeuGc counted together, at least 1.\n"
                        + "*(0): * counts every residue and modification the other requirements of the type do not name, so "
                        + "*(0) allows nothing else.\nA glycan must meet every requirement of a type. Empty: any composition."
                        + (definedNamesText.isEmpty() ? "" : "\n" + definedNamesText));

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

        // the extra width and height go to the table; the list of issues follows the width the table gives, so that a
        // long issue never makes the window wide (it scrolls in its own pane)
        final JPanel body = new JPanel(new MigLayout("insets 0, fill, wrap 1, hidemode 3", "[grow, fill]",
                "[]unrel[]rel[grow, fill]rel[]unrel[]rel[]unrel[]"));
        body.setOpaque(false);
        body.add(MassOffsetsEditorDialog.noteAndButton(intro, help));
        body.add(toolbar, new CC().growX(0).alignX("left"));
        body.add(WorkArea.capScroll(new JScrollPane(table)), new CC().grow().push());
        body.add(syntax, new CC().width("0:pref:"));
        body.add(issuesLabel);
        body.add(new JScrollPane(issuesList), new CC().growX().width("0:0:"));
        body.add(MassOffsetsEditorDialog.beside(summaryLabel, statusLabel));

        final JButton ok = new JButton("OK");
        ok.setToolTipText("Use these glycan types in the workflow");
        ok.addActionListener(e -> onOk());
        final JButton cancel = new JButton("Cancel");
        cancel.addActionListener(e -> onCancel());
        final JPanel content = Dialogs.resizable(Dialogs.content(body, Dialogs.okCancel(ok, cancel)));

        setContentPane(content);
        // Enter finishes a cell edit or moves down the table: it never closes the window
        getRootPane().setDefaultButton(null);
        setDefaultCloseOperation(DO_NOTHING_ON_CLOSE);
        addWindowListener(new WindowAdapter() {
            @Override
            public void windowClosing(WindowEvent e) {
                onCancel();
            }
        });
        content.registerKeyboardAction(e -> onCancel(), KeyStroke.getKeyStroke(KeyEvent.VK_ESCAPE, 0), JComponent.WHEN_IN_FOCUSED_WINDOW);

        model.addTableModelListener(e -> {
            recheck();
            refresh();
        });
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

    @SuppressWarnings("unchecked")
    private Column<GlycanType>[] columns() {
        return new Column[]{
                new Column<GlycanType>(COL_ORDER, "#", Integer.class, 32,
                        "The order the types are tried in (read-only): a glycan takes the first type it matches.\n"
                                + "Select rows and click Move up or Move down to change it.",
                        (i, t) -> i + 1, null),
                new Column<GlycanType>(COL_NAME, "Glycan type", String.class, 150,
                        "Required. The name reports give glycans of this type, e.g. Sialylated. Unique, ignoring case.\n"
                                + "It cannot contain ; [ ] or \", and cannot be " + GlycanTypes.UNKNOWN + " (glycans that match "
                                + "no type) or " + GlycanTypes.UNMODIFIED + " (peptides without a glycan).",
                        (i, t) -> t.name, (t, v) -> t.name = clean(v)),
                new Column<GlycanType>(COL_SITES, "Attached to", String.class, 80,
                        "The amino acids the glycans are attached to, as one-letter codes: N for N-glycans, ST for O-glycans "
                                + "on S or T.\nEmpty: any residue. A glycan whose site is not known is matched on its "
                                + "composition alone.",
                        (i, t) -> t.sites, (t, v) -> t.sites = sites(clean(v))),
                new Column<GlycanType>(COL_REQUIREMENTS, "Composition requirements", String.class, 250,
                        "Optional. Counts of residues and modifications the glycan must have, all of them, separated by spaces.\n"
                                + "Fuc(1+): 1 or more Fuc. Hex(0-3): at most 3 Hex. HexNAc(2): exactly 2. Hex(5-9): 5 to 9.\n"
                                + "NeuAc+NeuGc(1+): NeuAc and NeuGc counted together, at least 1.\n"
                                + "*(0): no residues or modifications other than those named in this row.\n"
                                + "Empty: any composition."
                                + (definedNamesText.isEmpty() ? "" : "\n" + definedNamesText),
                        (i, t) -> t.requirements, (t, v) -> t.requirements = requirements(clean(v))),
                new Column<GlycanType>(COL_MEANING, "Meaning", String.class, 360,
                        "The row in words (read-only), to check what it says.",
                        (i, t) -> meaning(t), null),
        };
    }

    /** The defined names, for the tips: "Defined residues: HexNAc, Hex, ... Modifications: Phospho, ..." */
    private static String definedNamesText(List<String> residueNames, List<String> modNames) {
        List<String> parts = new ArrayList<>();
        if (residueNames != null && !residueNames.isEmpty()) {
            parts.add("Defined residues: " + String.join(", ", residueNames) + ".");
        }
        if (modNames != null && !modNames.isEmpty()) {
            parts.add("Modifications: " + String.join(", ", modNames) + ".");
        }
        return String.join(" ", parts);
    }

    /** Text as it can be stored: no tabs or line breaks, trimmed */
    private static String clean(Object value) {
        return value == null ? "" : value.toString().replaceAll("[\\t\\r\\n]+", " ").trim();
    }

    /** The sites as letters ({@link GlycanTypes#parseSites}), or as typed if they cannot be read */
    private static String sites(String text) {
        try {
            return GlycanTypes.parseSites(text);
        } catch (IllegalArgumentException ex) {
            return text;
        }
    }

    /** The requirements in their canonical form, a space apart, or as typed if they cannot be read */
    private static String requirements(String text) {
        try {
            return GlycanTypes.requirementsText(GlycanTypes.parseRequirements(text));
        } catch (IllegalArgumentException ex) {
            return text;
        }
    }

    private static String meaning(GlycanType t) {
        if (t.isBlank()) {
            return "";
        }
        final String meaning = GlycanTypes.describe(t);
        return meaning == null ? "Fix the highlighted cells to see what this row means" : meaning;
    }

    /** The types as the editor shows them: sites and requirements in their canonical form where they can be read */
    private static List<GlycanType> forDisplay(List<GlycanType> types) {
        return types.stream().map(t -> new GlycanType(t.name.trim(), sites(t.sites.trim()), requirements(t.requirements.trim())))
                .collect(Collectors.toList());
    }

    private static List<GlycanType> copies(List<GlycanType> types) {
        return types.stream().map(GlycanType::copy).collect(Collectors.toList());
    }

    private static List<GlycanType> nonBlank(List<GlycanType> rows) {
        return rows.stream().filter(r -> !r.isBlank()).collect(Collectors.toList());
    }

    private void recheck() {
        check = GlycanTypesCheck.run(model.getRows(), isDefined);
    }

    private void refresh() {
        List<Issue> issues = check.getIssues();
        navigating = true;
        issuesModel.clear();
        issues.forEach(issuesModel::addElement);
        navigating = false;
        final long errors = check.count(Severity.ERROR);
        final long warnings = check.count(Severity.WARNING);
        final long notes = issues.size() - errors - warnings;
        if (issues.isEmpty()) {
            issuesLabel.setText("No problems found.");
            issuesLabel.setIcon(null);
        } else {
            List<String> parts = new ArrayList<>();
            if (errors > 0) {
                parts.add(errors + (errors == 1 ? " error (must be fixed before OK)" : " errors (must be fixed before OK)"));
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

        final int types = nonBlank(model.getRows()).size();
        if (errors > 0) {
            summaryLabel.setIcon(GlycanEditorUi.icon(Severity.ERROR));
            summaryLabel.setText(errors + (errors == 1 ? " error" : " errors") + " to fix before OK");
        } else if (types == 0) {
            summaryLabel.setIcon(GlycanEditorUi.icon(Severity.ERROR));
            summaryLabel.setText("No glycan types: add one, or restore the defaults");
        } else {
            summaryLabel.setIcon(warnings > 0 ? GlycanEditorUi.icon(Severity.WARNING) : null);
            summaryLabel.setText("Ready: " + types + (isDefaultTable() ? " default" : " custom")
                    + (types == 1 ? " glycan type" : " glycan types")
                    + (warnings > 0 ? ", " + warnings + (warnings == 1 ? " warning" : " warnings") : ""));
        }
        table.repaint();
    }

    /** Whether the table holds the built-in types, as {@link GlycanTypes#isDefault} reads them */
    private boolean isDefaultTable() {
        try {
            return GlycanTypes.DEFAULT.equals(GlycanTypes.format(model.getRows()));
        } catch (IllegalArgumentException ex) {
            return false;
        }
    }

    private void setStatus(String text) {
        final String html = SwingUtils.makeHtml(GlycanDefinitionsTablePanel.escape(text));
        if (html.equals(statusLabel.getText())) {
            return;
        }
        statusLabel.setText(html);
        FormLayouts.relayout(statusLabel); // one line or two: the table gives up or takes the room
    }

    private boolean stopEditing() {
        return table.getCellEditor() == null || table.getCellEditor().stopCellEditing();
    }

    /** Select a row, and the column with this key if not null, and scroll it into view */
    void selectCell(int row, String columnKey) {
        if (row < 0 || row >= model.getRowCount()) {
            return;
        }
        final int col = columnKey == null ? -1 : model.indexOf(columnKey);
        table.setRowSelectionInterval(row, row);
        if (col >= 0) {
            table.setColumnSelectionInterval(col, col);
        }
        table.scrollRectToVisible(table.getCellRect(row, Math.max(col, 0), true));
        table.requestFocusInWindow();
    }

    private void selectRows(int first, int last) {
        table.setRowSelectionInterval(first, last);
        table.scrollRectToVisible(table.getCellRect(last, 0, true));
        table.scrollRectToVisible(table.getCellRect(first, 0, true));
    }

    void addRow() {
        final int selected = table.getSelectedRow();
        final int index = selected >= 0 ? table.getSelectionModel().getMaxSelectionIndex() + 1 : model.getRowCount();
        model.insertRow(index, new GlycanType());
        selectCell(index, null);
        if (table.editCellAt(index, model.indexOf(COL_NAME))) {
            Component editor = table.getEditorComponent();
            if (editor != null) {
                editor.requestFocusInWindow();
            }
        }
        setStatus("Added a row: name the type, then enter the residues it is attached to and its composition "
                + "requirements. Its place in the table decides which glycans reach it.");
    }

    private void duplicateRows() {
        final int[] rows = table.getSelectedRows();
        if (rows.length == 0) {
            SwingUtils.showInfoDialog(this, "Select one or more rows first.", "Duplicate");
            return;
        }
        final List<GlycanType> copies = model.copyRows();
        final int insertAt = rows[rows.length - 1] + 1;
        for (int i = 0; i < rows.length; i++) {
            model.insertRow(insertAt + i, copies.get(rows[i]));
        }
        selectRows(insertAt, insertAt + rows.length - 1);
        setStatus("Copied " + rows.length + (rows.length == 1 ? " row" : " rows") + ": give each copy a name of its own.");
    }

    private void removeRows() {
        final int[] rows = table.getSelectedRows();
        if (rows.length == 0) {
            SwingUtils.showInfoDialog(this, "Select one or more rows first.", "Remove");
            return;
        }
        model.removeRows(rows);
        if (model.getRowCount() > 0) {
            final int next = Math.min(rows[0], model.getRowCount() - 1);
            table.setRowSelectionInterval(next, next);
        }
        setStatus("Removed " + rows.length + (rows.length == 1 ? " row." : " rows."));
    }

    private void moveRows(int by) {
        final int[] rows = table.getSelectedRows();
        if (rows.length == 0) {
            SwingUtils.showInfoDialog(this, "Select one or more rows first.", "Move rows");
            return;
        }
        final int first = rows[0];
        final int last = rows[rows.length - 1];
        if (last - first + 1 != rows.length) {
            SwingUtils.showInfoDialog(this, "Select a block of adjacent rows to move them.", "Move rows");
            return;
        }
        if (model.moveRows(first, last, by)) {
            selectRows(first + by, last + by);
        }
    }

    void clearRows() {
        final int types = nonBlank(model.getRows()).size();
        model.setRows(Collections.emptyList());
        setStatus("Removed all " + types + (types == 1 ? " glycan type" : " glycan types") + ". Add your own with Add row, "
                + "load them with Load from file, or click Restore defaults. Cancel keeps the types you had.");
    }

    void restoreDefaults() {
        model.setRows(forDisplay(GlycanTypes.defaults()));
        setStatus("Restored the " + model.getRowCount() + " default glycan types.");
    }

    private void loadFromFile() {
        final String loc = Fragpipe.propsVarGet(PROP_FILECHOOSER_LAST_PATH);
        final JFileChooser fc = FileChooserUtils.builder("Load glycan types")
                .approveButton("Load").mode(FileChooserUtils.FcMode.FILES_ONLY)
                .acceptAll(true).multi(false).filters(Collections.singletonList(fileFilter()))
                .paths(Stream.of(loc)).create();
        if (fc.showOpenDialog(this) != JFileChooser.APPROVE_OPTION) {
            return;
        }
        final Path path = fc.getSelectedFile().toPath();
        Fragpipe.propsVarSet(PROP_FILECHOOSER_LAST_PATH, path.toString());
        final List<GlycanType> types;
        try {
            types = readFile(path);
        } catch (IOException | IllegalArgumentException ex) {
            log.error("Could not load glycan types from {}", path, ex);
            SwingUtils.showErrorDialog(this, "Could not load glycan types from " + path + ":\n" + ex.getMessage(),
                    "Load glycan types");
            return;
        }
        if (types.isEmpty()) {
            SwingUtils.showInfoDialog(this, "No glycan types found in " + path + ".", "Load glycan types");
            return;
        }
        model.setRows(forDisplay(types));
        setStatus("Loaded " + types.size() + (types.size() == 1 ? " glycan type" : " glycan types") + " from "
                + path.getFileName() + ".");
    }

    private void saveToFile() {
        recheck();
        refresh();
        if (check.hasErrors()) {
            showErrors("Fix these before saving the glycan types:");
            return;
        }
        if (nonBlank(model.getRows()).isEmpty()) {
            SwingUtils.showInfoDialog(this, "There are no glycan types to save.", "Save glycan types");
            return;
        }
        final Path path = TabWorkflow.getSaveFilePath(null, PROP_FILECHOOSER_LAST_PATH, fileFilter(), "." + FILE_EXTENSION,
                false, this);
        if (path == null) {
            return;
        }
        try {
            writeFile(path, model.getRows());
        } catch (IOException ex) {
            log.error("Could not save glycan types to {}", path, ex);
            SwingUtils.showErrorDialog(this, "Could not save the glycan types to " + path + ":\n" + ex.getMessage(),
                    "Save glycan types");
            return;
        }
        setStatus("Saved " + nonBlank(model.getRows()).size() + " glycan types to " + path + ".");
    }

    private static FileNameEndingFilter fileFilter() {
        return new FileNameEndingFilter("Glycan types (." + FILE_EXTENSION + ")", FILE_EXTENSION);
    }

    /** The lines of a glycan types file: a comment, then each type in its compact form */
    static List<String> fileLines(List<GlycanType> types) {
        List<String> lines = new ArrayList<>();
        lines.add("# FragPipe glycan types, tried in order: a glycan takes the first type it matches.");
        lines.add("# One type per line: Name[sites]requirements. Sites are amino acid letters, [] for any residue.");
        lines.add("# Requirements are Residue(n), Residue(n-m) or Residue(n+); A+B(n+) counts A and B together;");
        lines.add("# *(n) counts every residue and modification the type's other requirements do not name.");
        for (GlycanType t : nonBlank(types)) {
            lines.add(GlycanTypes.format(t));
        }
        return lines;
    }

    static void writeFile(Path path, List<GlycanType> types) throws IOException {
        Files.write(path, fileLines(types), StandardCharsets.UTF_8);
    }

    /** The types of a file {@link #writeFile} wrote, or of a compact value: lines starting with # are comments */
    static List<GlycanType> readFile(Path path) throws IOException {
        final String value = Files.readAllLines(path, StandardCharsets.UTF_8).stream()
                .map(l -> l.startsWith("﻿") ? l.substring(1) : l)
                .filter(l -> !l.trim().startsWith("#"))
                .collect(Collectors.joining("\n"));
        return GlycanTypes.parse(value);
    }

    /** An error message listing the first errors, and the first error's cell selected */
    private void showErrors(String heading) {
        final List<Issue> errors = check.getIssues().stream().filter(i -> i.severity == Severity.ERROR)
                .collect(Collectors.toList());
        StringBuilder sb = new StringBuilder(heading).append('\n');
        for (Issue issue : errors.subList(0, Math.min(errors.size(), 6))) {
            sb.append("• Row ").append(issue.row + 1).append(": ").append(GlycanDefinitionsTablePanel.escape(issue.message))
                    .append('\n');
        }
        if (errors.size() > 6) {
            sb.append("... and ").append(errors.size() - 6).append(" more.\n");
        }
        SwingUtils.showErrorDialog(this, sb.toString(), "Glycan types have errors");
        selectCell(errors.get(0).row, errors.get(0).column);
    }

    void onOk() {
        if (!stopEditing()) {
            return;
        }
        recheck();
        refresh();
        if (check.hasErrors()) {
            showErrors("Fix these before using the glycan types:");
            return;
        }
        if (nonBlank(model.getRows()).isEmpty()) {
            SwingUtils.showErrorDialog(this, "There are no glycan types: every glycan would be reported as "
                    + GlycanTypes.UNKNOWN + ".\nAdd at least one, or click Restore defaults.", "No glycan types");
            return;
        }
        final String value = GlycanTypes.format(model.getRows());
        result = GlycanTypes.DEFAULT.equals(value) ? "" : value;
        dispose();
    }

    private void onCancel() {
        stopEditing();
        if (!nonBlank(model.getRows()).equals(nonBlank(initialTypes))) {
            final int choice = JOptionPane.showConfirmDialog(this, "Discard your changes to the glycan types?",
                    "Discard changes", JOptionPane.YES_NO_OPTION, JOptionPane.WARNING_MESSAGE);
            if (choice != JOptionPane.YES_OPTION) {
                return;
            }
        }
        dispose();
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
        final String color = String.format("#%06X", GlycanEditorUi.color(issue.severity).getRGB() & 0xFFFFFF);
        final String label = issue.severity == Severity.ERROR ? "Error" : issue.severity == Severity.WARNING ? "Warning" : "Note";
        return "<span style='color:" + color + "'><b>" + label + ":</b></span> " + GlycanDefinitionsTablePanel.escape(issue.message);
    }

    /** Table that colors cells with problems and explains them, and its columns, in tooltips */
    private final class TypesTable extends JTable {

        TypesTable() {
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
            for (int i = 0; i < model.getColumnCount(); i++) {
                final TableColumn c = getColumnModel().getColumn(i);
                c.setPreferredWidth(model.getColumn(i).preferredWidth);
            }
            final TableColumn order = getColumnModel().getColumn(model.indexOf(COL_ORDER));
            order.setMaxWidth(model.getColumn(model.indexOf(COL_ORDER)).preferredWidth + 20);
            final DefaultTableCellRenderer centered = new DefaultTableCellRenderer();
            centered.setHorizontalAlignment(SwingConstants.CENTER);
            order.setCellRenderer(centered);
            final DefaultTableCellRenderer secondary = new DefaultTableCellRenderer() {
                @Override
                public Component getTableCellRendererComponent(JTable t, Object value, boolean isSelected, boolean hasFocus,
                                                               int row, int column) {
                    super.getTableCellRendererComponent(t, value, isSelected, hasFocus, row, column);
                    if (!isSelected) {
                        setForeground(FragPipeTheme.secondaryForeground(GlycanEditorUi.HINT_COLOR));
                    }
                    return this;
                }
            };
            getColumnModel().getColumn(model.indexOf(COL_MEANING)).setCellRenderer(secondary);
        }

        @Override
        protected JTableHeader createDefaultTableHeader() {
            return new JTableHeader(columnModel) {
                @Override
                public String getToolTipText(MouseEvent e) {
                    final int col = columnAtPoint(e.getPoint());
                    if (col < 0) {
                        return null;
                    }
                    final Column<GlycanType> column = model.getColumn(convertColumnIndexToModel(col));
                    return "<html><div style='width:420px'><b>" + column.title + "</b><br/>"
                            + GlycanDefinitionsTablePanel.escape(column.tooltip).replace("\n", "<br/>") + "</div></html>";
                }
            };
        }

        @Override
        public Component prepareRenderer(TableCellRenderer renderer, int row, int column) {
            final Component c = super.prepareRenderer(renderer, row, column);
            if (!isRowSelected(row)) {
                final Severity severity = worstSeverity(row, model.getColumn(convertColumnIndexToModel(column)).key);
                c.setBackground(severity == Severity.ERROR ? GlycanEditorUi.ERROR_BACKGROUND
                        : severity == Severity.WARNING ? GlycanEditorUi.WARNING_BACKGROUND : getBackground());
            }
            return c;
        }

        @Override
        public String getToolTipText(MouseEvent e) {
            final Point p = e.getPoint();
            final int row = rowAtPoint(p);
            final int col = columnAtPoint(p);
            if (row < 0 || col < 0) {
                return null;
            }
            final Column<GlycanType> column = model.getColumn(convertColumnIndexToModel(col));
            final StringBuilder sb = new StringBuilder();
            for (Issue issue : check.getIssues(row)) {
                if (issue.column == null || issue.column.equals(column.key)) {
                    sb.append(issueHtml(issue)).append("<br/>");
                }
            }
            if (COL_MEANING.equals(column.key)) {
                final Object meaning = model.getValueAt(row, convertColumnIndexToModel(col));
                if (meaning != null && !meaning.toString().isEmpty()) {
                    sb.append(GlycanDefinitionsTablePanel.escape(meaning.toString())).append("<br/>");
                }
            }
            if (sb.length() > 0) {
                sb.append("<br/>");
            }
            sb.append("<b>").append(column.title).append("</b><br/>")
                    .append(GlycanDefinitionsTablePanel.escape(column.tooltip).replace("\n", "<br/>"));
            return "<html><div style='width:420px'>" + sb + "</div></html>";
        }
    }

    private final class IssueRenderer extends DefaultListCellRenderer {
        @Override
        public Component getListCellRendererComponent(JList<?> list, Object value, int index, boolean isSelected, boolean cellHasFocus) {
            final Issue issue = (Issue) value;
            final int col = issue.column == null ? -1 : model.indexOf(issue.column);
            final String where = "Row " + (issue.row + 1) + (col >= 0 ? ", " + model.getColumn(col).title : "");
            final JLabel l = row(list, "<html><b>" + GlycanDefinitionsTablePanel.escape(where) + ":</b> "
                    + GlycanDefinitionsTablePanel.escape(issue.message) + "</html>", issue.severity, index, isSelected, cellHasFocus);
            l.setToolTipText("<html><div style='width:420px'>" + issueHtml(issue) + "</div></html>");
            return l;
        }

        /** The height of a row of the list, a line of text beside its icon, with issues or without. */
        int rowHeight(JList<?> list) {
            return row(list, "<html><b>Row 1:</b> -</html>", Severity.ERROR, 0, false, false).getPreferredSize().height;
        }

        private JLabel row(JList<?> list, String html, Severity severity, int index, boolean isSelected, boolean cellHasFocus) {
            final JLabel l = (JLabel) super.getListCellRendererComponent(list, html, index, isSelected, cellHasFocus);
            l.setIcon(GlycanEditorUi.icon(severity));
            l.setIconTextGap(6);
            l.setBorder(BorderFactory.createEmptyBorder(2, 4, 2, 4));
            return l;
        }
    }

    /** The help text, with a table of the default types */
    static String helpHtml() {
        StringBuilder defaults = new StringBuilder("<table border='0' cellpadding='3'>"
                + "<tr><td><b>#</b></td><td><b>Glycan type</b></td><td><b>Attached to</b></td>"
                + "<td><b>Composition requirements</b></td><td><b>Meaning</b></td></tr>");
        final List<GlycanType> types = GlycanTypes.defaults();
        for (int i = 0; i < types.size(); i++) {
            final GlycanType t = types.get(i);
            defaults.append("<tr><td valign='top'>").append(i + 1).append("</td><td valign='top'>")
                    .append(GlycanDefinitionsTablePanel.escape(t.name)).append("</td><td valign='top'>")
                    .append(t.sites).append("</td><td valign='top'><code>")
                    .append(GlycanDefinitionsTablePanel.escape(requirements(t.requirements))).append("</code></td><td valign='top'>")
                    .append(GlycanDefinitionsTablePanel.escape(GlycanTypes.describe(t))).append("</td></tr>");
        }
        defaults.append("</table>");
        return "<h2>Glycan types</h2>"
                + "<p>GlycoReporter sorts every glycan into a <b>glycan type</b>, such as Sialylated or O-glycan, and reports "
                + "how much of each type each site, peptide and protein has. FragViz shows the same types in its Glyco tab "
                + "and its summary report. This table defines the types: which glycans belong to each one, and the order "
                + "they are tried in.</p>"
                + "<h3>How a glycan gets its type</h3>"
                + "<ol>"
                + "<li>The types are tried from the top of the table down.</li>"
                + "<li>A glycan matches a type when it is <b>attached to</b> one of the type's amino acids and its "
                + "composition meets <b>every</b> composition requirement of the type.</li>"
                + "<li>It takes the <b>first</b> type it matches. So put specific types above general ones: "
                + "Sialofucosylated (sialic acid and fucose) comes before Sialylated (sialic acid), and a type without "
                + "requirements, such as Complex/Hybrid, takes all the glycans the types above it left. A type below such "
                + "a type, on the same amino acids, is never reached, and is flagged.</li>"
                + "<li>A glycan that matches no type is reported as <b>" + GlycanTypes.UNKNOWN + "</b>, and peptides "
                + "without a glycan as <b>" + GlycanTypes.UNMODIFIED + "</b>. Both names are reserved.</li>"
                + "</ol>"
                + "<h3>The columns</h3>"
                + "<table border='0' cellpadding='3'>"
                + "<tr><td valign='top'><b>#</b></td><td>The order the types are tried in. Select rows and click "
                + "<b>Move up</b> or <b>Move down</b> to change it.</td></tr>"
                + "<tr><td valign='top'><b>Glycan type</b></td><td>The name reports give the type. Unique, ignoring case; "
                + "it cannot contain <code>; [ ]</code> or <code>\"</code>.</td></tr>"
                + "<tr><td valign='top'><b>Attached to</b></td><td>The one-letter codes of the amino acids the glycans are "
                + "attached to: <code>N</code> for N-glycans, <code>ST</code> for O-glycans on serine or threonine. Empty: "
                + "any residue. A glycan whose site is not known is matched on its composition alone.</td></tr>"
                + "<tr><td valign='top'><b>Composition requirements</b></td><td>Counts of residues and modifications the "
                + "glycan must have (below). Empty: any composition.</td></tr>"
                + "<tr><td valign='top'><b>Meaning</b></td><td>The row in words, to check what you entered.</td></tr>"
                + "</table>"
                + "<h3>Writing composition requirements</h3>"
                + "<p>Each requirement is a residue or modification name, as in glycan compositions, then a count range "
                + "in brackets. Separate requirements with spaces. A glycan must meet all of them.</p>"
                + "<table border='0' cellpadding='3'>"
                + "<tr><td valign='top'><code>Fuc(1+)</code></td><td>1 or more Fuc</td></tr>"
                + "<tr><td valign='top'><code>NeuAc(0)</code></td><td>no NeuAc</td></tr>"
                + "<tr><td valign='top'><code>HexNAc(2)</code></td><td>exactly 2 HexNAc</td></tr>"
                + "<tr><td valign='top'><code>Hex(0-3)</code></td><td>at most 3 Hex</td></tr>"
                + "<tr><td valign='top'><code>Hex(5-9)</code></td><td>5 to 9 Hex</td></tr>"
                + "<tr><td valign='top'><code>NeuAc+NeuGc(1+)</code></td><td>NeuAc and NeuGc counted together: at least "
                + "one sialic acid of either kind</td></tr>"
                + "<tr><td valign='top'><code>*(0)</code></td><td><code>*</code> counts every residue and modification the "
                + "type's other requirements do not name; <code>*(0)</code> allows nothing else, <code>*(0-1)</code> one "
                + "more at most</td></tr>"
                + "</table>"
                + "<p>Names are those of the glycan definitions (<b>Edit Glycan Definitions</b> on the Glyco tab): residues "
                + "such as HexNAc, Hex, Fuc, NeuAc and NeuGc, and modifications such as Phospho and Sulfo, or their "
                + "alternate names, matched ignoring case. A name that is not defined counts 0, and is flagged.</p>"
                + "<h3>The default types</h3>"
                + defaults
                + "<h3>Examples</h3>"
                + "<table border='0' cellpadding='3'>"
                + "<tr><td><b>Glycan type</b></td><td><b>Attached to</b></td><td><b>Composition requirements</b></td></tr>"
                + "<tr><td>Paucimannose</td><td>N</td><td><code>HexNAc(2) Hex(1-3) Fuc(0-1) *(0)</code></td></tr>"
                + "<tr><td>Sulfated</td><td>N</td><td><code>Sulfo(1+)</code></td></tr>"
                + "<tr><td>Tn antigen</td><td>ST</td><td><code>HexNAc(1) *(0)</code></td></tr>"
                + "<tr><td>Sialylated O-glycan</td><td>ST</td><td><code>NeuAc+NeuGc(1+)</code></td></tr>"
                + "</table>"
                + "<p>Order matters: Paucimannose must go above Fucosylated and Truncated, which would otherwise take its "
                + "glycans first. To split O-glycans, add rows such as Tn antigen and Sialylated O-glycan above O-glycan, "
                + "which then takes the O-glycans neither of them matches.</p>"
                + "<h3>Saving and sharing</h3>"
                + "<p>The types are saved in the workflow as <code>" + GlycanTypesField.NAME
                + "</code>, empty while they are the defaults. When they differ from the defaults, FragPipe gives them to "
                + "GlycoReporter and FragViz in a compact form: each type as <code>Name[sites]requirements</code>, the "
                + "types separated by <code>;</code>, e.g. <code>Sialylated[N]NeuAc+NeuGc(1+);O-glycan[ST]</code>.</p>"
                + "<p><b>Save to file</b> writes the types to a text file, one per line in that form, and <b>Load from "
                + "file</b> reads such a file (lines starting with # are comments), to use the same types in other "
                + "workflows. <b>Restore defaults</b> puts back the built-in types, and <b>Clear</b> empties the table to "
                + "define your own. Nothing changes until you click <b>OK</b>.</p>";
    }
}
