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
import java.awt.Point;
import java.awt.event.MouseEvent;
import java.util.ArrayList;
import java.util.List;
import java.util.function.Function;
import java.util.function.Predicate;
import java.util.function.Supplier;
import javax.swing.BorderFactory;
import javax.swing.DefaultListCellRenderer;
import javax.swing.DefaultListModel;
import javax.swing.JButton;
import javax.swing.JLabel;
import javax.swing.JList;
import javax.swing.JPanel;
import javax.swing.JScrollPane;
import javax.swing.JTable;
import javax.swing.ListSelectionModel;
import javax.swing.SwingConstants;
import javax.swing.table.DefaultTableCellRenderer;
import javax.swing.table.JTableHeader;
import javax.swing.table.TableCellRenderer;
import javax.swing.table.TableColumn;
import net.miginfocom.layout.CC;
import net.miginfocom.swing.MigLayout;
import org.nesvilab.fragpipe.api.GlycanDefinitionsTableModel;
import org.nesvilab.fragpipe.api.GlycanDefinitionsTableModel.Column;
import org.nesvilab.fragpipe.theme.Spacing;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.Issue;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.Severity;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.Table;
import org.nesvilab.fragpipe.tools.glyco.OxoniumIonDefinition;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Dialogs;
import org.nesvilab.utils.swing.Note;
import org.nesvilab.utils.swing.WorkArea;

/**
 * One tab of the glycan definitions editor: a description with its help button, a toolbar for adding, removing, and
 * reordering rows, the table (cells with problems highlighted, explained in their tooltips), and the list of the
 * table's issues, each of which selects its cell when clicked.
 */
public class GlycanDefinitionsTablePanel<T> extends JPanel {

    /** The rows a table shows where the screen has the room. */
    static final int VISIBLE_ROWS = 14;
    /**
     * A table's width, in digits, where the screen has the room: about the width the window had (1100 px), so that the
     * columns, which share it, show as much as before.
     */
    static final int TABLE_CHARS = 176;
    /** The rows the list of issues shows before it scrolls. */
    static final int ISSUE_ROWS = 3;

    private final Table table;
    private final GlycanDefinitionsTableModel<T> model;
    private final DefinitionsTable jTable;
    private final Supplier<GlycanDefinitionsCheck> check;
    private final DefaultListModel<Issue> issuesModel = new DefaultListModel<>();
    private final JList<Issue> issuesList = new JList<>(issuesModel);
    private final JLabel issuesLabel = new JLabel();
    private final JPanel toolbar;
    private boolean navigating;

    /** Creates the row for "Add row", given the selected row (-1 if none) */
    Function<Integer, T> newRowFactory;
    /** Asked before removing rows; false cancels */
    Predicate<int[]> beforeRemove = rows -> true;

    /**
     * One tab of the editor, laid out as a part of the dialog's one surface (GUI-LAYOUT.md, section 1, Dialogs): 12 px
     * under the tab strip, the description and the help button at the right of its first line, the toolbar, the table,
     * which takes the room the window has, then the issues and their list. The table shows {@value #VISIBLE_ROWS} rows
     * where the screen has the room, and on a smaller screen gives up rows so that the window fits the work area
     * ({@link WorkArea#capScroll}); the list of issues shows {@value #ISSUE_ROWS}.
     *
     * @param helpTitle the title of the window the help button opens
     */
    public GlycanDefinitionsTablePanel(Table table, GlycanDefinitionsTableModel<T> model, Supplier<GlycanDefinitionsCheck> check,
                                       String descriptionHtml, String helpTitle, String helpHtml) {
        this.table = table;
        this.model = model;
        this.check = check;
        this.jTable = new DefinitionsTable();
        // the extra width and height go to the table; the list of issues follows the width the table gives, so that a
        // long issue never makes the window wide (it scrolls in its own pane)
        setLayout(new MigLayout("insets " + Spacing.UNREL + " 0 0 0, fill, wrap 1, hidemode 3", "[grow, fill]",
                "[]unrel[]rel[grow, fill]unrel[]rel[]"));

        JButton help = GlycanEditorUi.helpButton("How to edit this table", helpTitle, helpHtml);
        add(MassOffsetsEditorDialog.noteAndButton(new Note(descriptionHtml), help));

        toolbar = Dialogs.buttonRow();
        addToolbarButton("Add row", "Add an empty row below the selected row (or at the end)", this::addRow);
        addToolbarButton("Duplicate", "Copy the selected rows, e.g. to define a similar entry", this::duplicateRows);
        addToolbarButton("Remove", "Remove the selected rows", this::removeRows);
        addToolbarButton("Move up", "Move the selected rows up. " + orderHint(table), () -> moveRows(-1));
        addToolbarButton("Move down", "Move the selected rows down. " + orderHint(table), () -> moveRows(1));
        add(toolbar, new CC().growX(0).alignX("left"));

        // as many rows as fit, the columns sharing the width
        jTable.setPreferredScrollableViewportSize(new Dimension(Math.max(jTable.getPreferredSize().width,
                Dialogs.width(jTable, TABLE_CHARS)), VISIBLE_ROWS * jTable.getRowHeight()));
        add(WorkArea.capScroll(new JScrollPane(jTable)), new CC().grow().push());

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
        add(issuesLabel);
        add(new JScrollPane(issuesList), new CC().growX().width("0:0:"));
    }

    private static String orderHint(Table table) {
        switch (table) {
            case RESIDUES:
                return "Residues are written in glycan compositions in this order, e.g. HexNAc(2)Hex(5).";
            case MODS:
                return "Modifications are written in glycan compositions after the residues, in this order.";
            default:
                return "When there are more diagnostic ions than are used per glycan, those higher in the table are used first.";
        }
    }

    public JButton addToolbarButton(String text, String tooltip, Runnable action) {
        JButton b = new JButton(text);
        b.setToolTipText(SwingUtils.makeHtml(tooltip));
        b.addActionListener(e -> {
            stopEditing();
            action.run();
        });
        toolbar.add(b);
        return b;
    }

    public JTable getTable() {
        return jTable;
    }

    public GlycanDefinitionsTableModel<T> getModel() {
        return model;
    }

    public boolean stopEditing() {
        return jTable.getCellEditor() == null || jTable.getCellEditor().stopCellEditing();
    }

    public int[] getSelectedRows() {
        return jTable.getSelectedRows();
    }

    /** Update the issues list and cell highlighting from the current check */
    public void refreshIssues() {
        List<Issue> issues = check.get().getIssues(table);
        navigating = true;
        issuesModel.clear();
        issues.forEach(issuesModel::addElement);
        navigating = false;
        long errors = issues.stream().filter(i -> i.severity == Severity.ERROR).count();
        long warnings = issues.stream().filter(i -> i.severity == Severity.WARNING).count();
        long notes = issues.size() - errors - warnings;
        if (issues.isEmpty()) {
            issuesLabel.setText("No problems found in this table.");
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
        jTable.repaint();
    }

    /** Select a row, and the column with this key if not null, and scroll it into view */
    public void selectCell(int row, String columnKey) {
        if (row < 0 || row >= model.getRowCount()) {
            return;
        }
        int col = columnKey == null ? -1 : model.indexOf(columnKey);
        jTable.setRowSelectionInterval(row, row);
        if (col >= 0) {
            jTable.setColumnSelectionInterval(col, col);
        }
        jTable.scrollRectToVisible(jTable.getCellRect(row, Math.max(col, 0), true));
        jTable.requestFocusInWindow();
    }

    public void selectRows(int first, int last) {
        jTable.setRowSelectionInterval(first, last);
        jTable.scrollRectToVisible(jTable.getCellRect(last, 0, true));
        jTable.scrollRectToVisible(jTable.getCellRect(first, 0, true));
    }

    private void addRow() {
        int selected = jTable.getSelectedRow();
        int index = selected >= 0 ? jTable.getSelectionModel().getMaxSelectionIndex() + 1 : model.getRowCount();
        model.insertRow(index, newRowFactory.apply(selected));
        selectCell(index, null);
        int firstEditable = 0;
        while (firstEditable < model.getColumnCount() && !model.isCellEditable(index, firstEditable)) {
            firstEditable++;
        }
        if (jTable.editCellAt(index, firstEditable)) {
            Component editor = jTable.getEditorComponent();
            if (editor != null) {
                editor.requestFocusInWindow();
            }
        }
    }

    private void duplicateRows() {
        int[] rows = jTable.getSelectedRows();
        if (rows.length == 0) {
            return;
        }
        List<T> copies = model.copyRows();
        int insertAt = rows[rows.length - 1] + 1;
        for (int i = 0; i < rows.length; i++) {
            model.insertRow(insertAt + i, copies.get(rows[i]));
        }
        selectRows(insertAt, insertAt + rows.length - 1);
    }

    private void removeRows() {
        int[] rows = jTable.getSelectedRows();
        if (rows.length == 0 || !beforeRemove.test(rows)) {
            return;
        }
        model.removeRows(rows);
        if (model.getRowCount() > 0) {
            int next = Math.min(rows[0], model.getRowCount() - 1);
            jTable.setRowSelectionInterval(next, next);
        }
    }

    private void moveRows(int by) {
        int[] rows = jTable.getSelectedRows();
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

    /** Table that colors cells with problems and explains them, and columns, in tooltips */
    private final class DefinitionsTable extends JTable {

        DefinitionsTable() {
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
            setDefaultRenderer(Double.class, new NumberRenderer());
            setDefaultRenderer(Integer.class, new NumberRenderer());
            for (int i = 0; i < model.getColumnCount(); i++) {
                TableColumn c = getColumnModel().getColumn(i);
                c.setPreferredWidth(model.getColumn(i).preferredWidth);
                if (model.getColumn(i).type == Boolean.class) {
                    c.setMaxWidth(model.getColumn(i).preferredWidth + 30);
                }
            }
        }

        @Override
        protected JTableHeader createDefaultTableHeader() {
            return new JTableHeader(columnModel) {
                @Override
                public String getToolTipText(MouseEvent e) {
                    int col = columnAtPoint(e.getPoint());
                    return col < 0 ? null : SwingUtils.makeHtml("<b>" + model.getColumn(convertColumnIndexToModel(col)).title + "</b>\n"
                            + model.getColumn(convertColumnIndexToModel(col)).tooltip);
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
            Column<T> column = model.getColumn(convertColumnIndexToModel(col));
            StringBuilder sb = new StringBuilder();
            for (Issue issue : check.get().getIssues(table, row)) {
                if (issue.column == null || issue.column.equals(column.key)) {
                    sb.append(issueHtml(issue)).append("<br/>");
                }
            }
            if (sb.length() > 0) {
                sb.append("<br/>");
            }
            sb.append("<b>").append(column.title).append("</b><br/>").append(column.tooltip.replace("\n", "<br/>"));
            return "<html><div style='width:360px'>" + sb + "</div></html>";
        }
    }

    private Severity worstSeverity(int row, String columnKey) {
        Severity worst = null;
        for (Issue issue : check.get().getIssues(table, row)) {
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

    static String escape(String s) {
        return s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;");
    }

    /** Numbers as entered: no rounding to a few decimals, no grouping. Blank for none. */
    static final class NumberRenderer extends DefaultTableCellRenderer {
        NumberRenderer() {
            setHorizontalAlignment(SwingConstants.RIGHT);
        }

        @Override
        protected void setValue(Object value) {
            if (value instanceof Double) {
                setText(OxoniumIonDefinition.formatNumber((Double) value));
            } else {
                setText(value == null ? "" : value.toString());
            }
        }
    }

    private final class IssueRenderer extends DefaultListCellRenderer {
        @Override
        public Component getListCellRendererComponent(JList<?> list, Object value, int index, boolean isSelected, boolean cellHasFocus) {
            Issue issue = (Issue) value;
            int col = issue.column == null ? -1 : model.indexOf(issue.column);
            String where = "Row " + (issue.row + 1) + (col >= 0 ? ", " + model.getColumn(col).title : "");
            JLabel l = row(list, "<html><b>" + escape(where) + ":</b> " + escape(issue.message) + "</html>", issue.severity,
                    index, isSelected, cellHasFocus);
            l.setToolTipText("<html><div style='width:420px'>" + issueHtml(issue) + "</div></html>");
            return l;
        }

        /**
         * The height of a row of the list, a line of text beside its icon, whether or not the list has issues: every
         * tab's list is as tall, with issues or without.
         */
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
}
