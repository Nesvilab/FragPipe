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
import java.awt.Point;
import java.awt.Window;
import java.awt.event.ActionEvent;
import java.awt.event.KeyEvent;
import java.awt.event.MouseEvent;
import java.awt.event.WindowAdapter;
import java.awt.event.WindowEvent;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import javax.swing.AbstractAction;
import javax.swing.JButton;
import javax.swing.JComponent;
import javax.swing.JDialog;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JScrollPane;
import javax.swing.JTable;
import javax.swing.KeyStroke;
import javax.swing.ListSelectionModel;
import javax.swing.SwingConstants;
import javax.swing.SwingUtilities;
import javax.swing.table.AbstractTableModel;
import javax.swing.table.DefaultTableCellRenderer;
import javax.swing.table.JTableHeader;
import javax.swing.table.TableCellRenderer;
import net.miginfocom.layout.CC;
import net.miginfocom.swing.MigLayout;
import org.nesvilab.fragpipe.cmd.ToolingUtils;
import org.nesvilab.fragpipe.theme.FragPipeTheme;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.Row;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Dialogs;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.Note;
import org.nesvilab.utils.swing.WorkArea;

/**
 * The checklist of a file's custom modifications, which the custom modifications editor
 * ({@link CustomModsEditorDialog}) opens to load a file, and to choose several of the chemoproteomics probes FragPipe
 * ships: one row per modification, a box to include it, then its name, sites, mass and composition. <b>Add</b> gives
 * the included ones to put after the editor's rows, <b>Replace rows</b>, shown only when the editor has rows, to put
 * in their place. A modification the editor's rows have as written, or whose mass one of them has, says so in a last
 * column, shown only then: the first is greyed, as Add leaves it out, though it can be included for Replace rows; the
 * second is added, beside the row of its mass, as the status line says.
 */
public class CustomModsPickDialog extends JDialog {

  static final int COL_INCLUDE = 0;
  static final int COL_NAME = 1;
  static final int COL_SITES = 2;
  static final int COL_MASS = 3;
  static final int COL_COMPOSITION = 4;
  static final int COL_NOTE = 5;
  private static final String[] COLUMNS = {"Include", "Name", "Sites", "Mass (Da)", "Composition", "Note"};
  /** The most rows the table shows before it scrolls, where the screen has the room. */
  static final int VISIBLE_ROWS = 15;

  /**
   * What the window gives: the modifications included, in the file's order, and whether they replace the editor's rows
   * rather than go after them.
   */
  public record Choice(List<Row> rows, boolean replace) {
  }

  private final List<Row> mods;
  private final boolean[] included;
  /** What the editor's rows have of each modification, for the last column; empty for nothing. */
  private final String[] notes;
  /** Whether the editor's rows have each modification as written: Add leaves those out. */
  private final boolean[] inRows;
  /** Whether the editor's row that has each modification as written is inactive: Add makes it active. */
  private final boolean[] inInactiveRow;
  private final boolean editorHasRows;
  private final RowsModel rowsModel = new RowsModel();
  private final PickTable table;
  private final JButton add = new JButton("Add");
  private final JButton replace = new JButton("Replace rows");
  private final JLabel status = GlycanEditorUi.status("");
  /** What OK gave; null until then, and when cancelled. */
  private Choice choice;

  /**
   * Shows the checklist of {@code mods}, read from {@code source}, and waits for the choice.
   *
   * @param title the window's title
   * @param source the file the modifications are from, as the window names it, e.g. its file name
   * @param editor the editor's rows, which a modification may be in already
   * @param includeAll whether every modification starts included; else none does
   * @return the modifications included and where they go, or null if the window was cancelled
   */
  public static Choice pick(Component parent, String title, String source, List<Row> mods, CustomModsModel editor,
      boolean includeAll) {
    final Window owner = parent == null ? null
        : parent instanceof Window ? (Window) parent : SwingUtilities.getWindowAncestor(parent);
    final CustomModsPickDialog d = new CustomModsPickDialog(owner, title, source, mods, editor, includeAll);
    d.setVisible(true);
    return d.choice;
  }

  CustomModsPickDialog(Window owner, String title, String source, List<Row> mods, CustomModsModel editor,
      boolean includeAll) {
    super(owner, title, ModalityType.APPLICATION_MODAL);
    this.mods = List.copyOf(mods);
    this.included = new boolean[mods.size()];
    this.notes = new String[mods.size()];
    this.inRows = new boolean[mods.size()];
    this.inInactiveRow = new boolean[mods.size()];
    Arrays.fill(included, includeAll);
    final List<Row> rows = editor.rows();
    this.editorHasRows = rows.stream().anyMatch(r -> !r.isBlank());
    final Map<String, Integer> rowOfEntry = new HashMap<>();
    for (int i = 0; i < rows.size(); i++) {
      if (!rows.get(i).isBlank()) {
        rowOfEntry.putIfAbsent(rows.get(i).entry(), i);
      }
    }
    for (int i = 0; i < this.mods.size(); i++) {
      final Row m = this.mods.get(i);
      final Integer at = rowOfEntry.get(m.entry());
      final Double mass = m.massValue();
      final Row sameMass = at != null || mass == null ? null : editor.rowOfMass(mass);
      inRows[i] = at != null;
      inInactiveRow[i] = at != null && !rows.get(at).isActive();
      notes[i] = at != null ? "row " + (at + 1) + " has it" + (inInactiveRow[i] ? " (inactive)" : "")
          : sameMass != null ? "row " + (rows.indexOf(sameMass) + 1) + " has its mass"
              + (sameMass.isActive() ? "" : " (inactive)") : "";
    }
    table = new PickTable();
    init(source);
    refresh();
    pack();
    setLocationRelativeTo(getOwner());
  }

  JTable getTable() {
    return table;
  }

  Choice getChoice() {
    return choice;
  }

  /** Whether each modification is included, in the file's order. */
  List<Boolean> included() {
    final List<Boolean> out = new ArrayList<>();
    for (boolean b : included) {
      out.add(b);
    }
    return out;
  }

  /** The last column of each modification, in the file's order. */
  List<String> notes() {
    return List.of(notes);
  }

  boolean isAddEnabled() {
    return add.isEnabled();
  }

  String getStatusText() {
    return status.getText();
  }

  private void init(String source) {
    setIconImages(ToolingUtils.loadIcon());

    final String where = editorHasRows ? "Add puts them after the rows, Replace rows in their place." :
        "Add puts them in the rows.";
    final boolean anyNote = Arrays.stream(notes).anyMatch(n -> !n.isEmpty());
    final Note intro = new Note("Include the modifications of <b>" + escape(source) + "</b> to use. " + where,
        escape("Include the modifications of " + source + " to use. " + where) + (anyNote ? "\nA modification the "
            + "rows have already, or of a mass a row has, says so in the Note column. Add does not add one the rows "
            + "have again." : ""));
    final JButton all = button("Include all", "Include every modification", () -> includeAll(true));
    final JButton none = button("Include none", "Include no modification", () -> includeAll(false));
    final FormGroup tools = new FormGroup(1);
    tools.row(all, none);

    if (!anyNote) {
      // the rows have none of them, nor of their masses: the last column would stay empty
      table.removeColumn(table.getColumnModel().getColumn(COL_NOTE));
    }
    Dialogs.visibleRows(table, Math.min(VISIBLE_ROWS, Math.max(1, mods.size())));
    table.getColumnModel().getColumn(COL_INCLUDE).setMaxWidth(
        table.getColumnModel().getColumn(COL_INCLUDE).getPreferredWidth() + 24);
    final JScrollPane scroll = WorkArea.capScroll(new JScrollPane(table));

    final Note hint = new Note("Click a box to include a modification, or select rows and press <b>Space</b>.",
        "Click a box in the Include column to include a modification or leave it out.\nSelect rows (Shift or Ctrl "
            + "and click, or Ctrl+A) and press Space to switch them all.");

    final JPanel body = new JPanel(new MigLayout("insets 0, fill, wrap 1, hidemode 3", "[grow, fill]",
        "[]unrel[]rel[grow, fill]rel[]unrel[]"));
    body.setOpaque(false);
    body.add(intro, new CC().width("0:pref:"));
    body.add(tools);
    body.add(scroll, new CC().grow().push());
    body.add(hint, new CC().width("0:pref:"));
    body.add(status, new CC().width("0:pref:"));

    add.setToolTipText(SwingUtils.makeHtml(editorHasRows ? "Put the included modifications after the rows; the ones "
        + "the rows have already are not added again" : "Put the included modifications in the rows"));
    add.addActionListener(e -> onAdd());
    replace.setToolTipText("Put the included modifications in place of the rows");
    replace.addActionListener(e -> onReplace());
    final JButton cancel = new JButton("Cancel");
    cancel.setToolTipText("Close, adding nothing");
    cancel.addActionListener(e -> dispose());
    final Component[] okCancel = Dialogs.okCancel(add, cancel);
    final JPanel content = editorHasRows
        ? Dialogs.resizable(Dialogs.content(body, replace, okCancel[0], okCancel[1]))
        : Dialogs.resizable(Dialogs.content(body, okCancel));
    setContentPane(content);
    getRootPane().setDefaultButton(null);
    setDefaultCloseOperation(DO_NOTHING_ON_CLOSE);
    addWindowListener(new WindowAdapter() {
      @Override
      public void windowClosing(WindowEvent e) {
        dispose();
      }
    });
    content.registerKeyboardAction(e -> dispose(), KeyStroke.getKeyStroke(KeyEvent.VK_ESCAPE, 0),
        JComponent.WHEN_IN_FOCUSED_WINDOW);
    rowsModel.addTableModelListener(e -> refresh());
  }

  private JButton button(String text, String tooltip, Runnable action) {
    final JButton b = new JButton(text);
    b.setToolTipText(tooltip);
    b.addActionListener(e -> action.run());
    return b;
  }

  /** Ends an edit of an Include box (F2 opens one), so that it cannot write an old value back over a change. */
  private void stopEditing() {
    if (table.isEditing()) {
      table.getCellEditor().stopCellEditing();
    }
  }

  void includeAll(boolean include) {
    stopEditing();
    Arrays.fill(included, include);
    rowsModel.fireTableRowsUpdated(0, Math.max(0, mods.size() - 1));
  }

  /** Includes the selected rows, or, when all of them are included, leaves them out. */
  void switchSelected() {
    stopEditing();
    final int[] rows = table.getSelectedRows();
    if (rows.length == 0) {
      return;
    }
    final boolean include = Arrays.stream(rows).anyMatch(r -> !included[r]);
    for (int r : rows) {
      included[r] = include;
    }
    rowsModel.fireTableRowsUpdated(rows[0], rows[rows.length - 1]);
  }

  void onAdd() {
    finish(false);
  }

  void onReplace() {
    if (editorHasRows) {
      finish(true);
    }
  }

  private void finish(boolean replaceRows) {
    stopEditing();
    final List<Row> out = new ArrayList<>();
    for (int i = 0; i < mods.size(); i++) {
      if (included[i]) {
        out.add(mods.get(i));
      }
    }
    if (out.isEmpty()) {
      return;
    }
    choice = new Choice(out, replaceRows);
    dispose();
  }

  /** The count included, which of them Add would leave out, and which would give two rows of one mass. */
  private void refresh() {
    int count = 0;
    int had = 0;
    int inactive = 0;
    int sameMass = 0;
    for (int i = 0; i < mods.size(); i++) {
      if (included[i]) {
        count++;
        had += inRows[i] && !inInactiveRow[i] ? 1 : 0;
        inactive += inInactiveRow[i] ? 1 : 0;
        sameMass += !inRows[i] && !notes[i].isEmpty() ? 1 : 0;
      }
    }
    add.setEnabled(count > 0);
    replace.setEnabled(count > 0);
    String text = count + " of " + mods.size() + (mods.size() == 1 ? " modification" : " modifications")
        + " included.";
    if (had > 0) {
      text += " " + (had == 1 ? "1 of them is" : had + " of them are") + " in the rows already: Add does not add "
          + (had == 1 ? "it" : "them") + " again.";
    }
    if (inactive > 0) {
      text += " " + (inactive == 1 ? "1 of them is in an inactive row: Add makes it active."
          : inactive + " of them are in inactive rows: Add makes them active.");
    }
    if (sameMass > 0) {
      text += " " + (sameMass == 1 ? "1 of them has the mass of a row: after Add, two rows have that mass."
          : sameMass + " of them have the mass of a row: after Add, two rows have each of those masses.");
    }
    final String html = SwingUtils.makeHtml(escape(text));
    if (!html.equals(status.getText())) {
      status.setText(html);
      FormLayouts.relayout(status);
    }
    table.repaint();
  }

  private static String escape(String s) {
    return GlycanDefinitionsTablePanel.escape(s);
  }

  /** The table's model: the modifications in the file's order, only the Include box editable. */
  private final class RowsModel extends AbstractTableModel {

    @Override
    public int getRowCount() {
      return mods.size();
    }

    @Override
    public int getColumnCount() {
      return COLUMNS.length;
    }

    @Override
    public String getColumnName(int column) {
      return COLUMNS[column];
    }

    @Override
    public Class<?> getColumnClass(int column) {
      return column == COL_INCLUDE ? Boolean.class : String.class;
    }

    @Override
    public boolean isCellEditable(int row, int column) {
      return column == COL_INCLUDE;
    }

    @Override
    public Object getValueAt(int row, int column) {
      final Row r = mods.get(row);
      switch (column) {
        case COL_INCLUDE:
          return included[row];
        case COL_NAME:
          return r.name();
        case COL_SITES:
          return r.sites();
        case COL_MASS:
          return r.mass();
        case COL_COMPOSITION:
          return r.composition();
        case COL_NOTE:
          return notes[row];
        default:
          throw new IllegalArgumentException("No column " + column);
      }
    }

    @Override
    public void setValueAt(Object value, int row, int column) {
      if (column == COL_INCLUDE && value instanceof Boolean && included[row] != (Boolean) value) {
        included[row] = (Boolean) value;
        fireTableRowsUpdated(row, row);
      }
    }
  }

  /**
   * The table: the masses at the right, a modification the editor's rows have as written greyed; Space
   * switches the selected rows; tooltips with the entry and what each column holds.
   */
  private final class PickTable extends JTable {

    private final Color secondary = FragPipeTheme.secondaryForeground(GlycanEditorUi.HINT_COLOR);

    PickTable() {
      super(rowsModel);
      setAutoResizeMode(AUTO_RESIZE_SUBSEQUENT_COLUMNS);
      setRowHeight(Math.max(getRowHeight(), getFontMetrics(getFont()).getHeight() + 8));
      setShowHorizontalLines(true);
      setShowVerticalLines(true);
      setGridColor(new Color(0xE3E3E3));
      setFillsViewportHeight(true);
      setRowSelectionAllowed(true);
      setCellSelectionEnabled(false);
      getSelectionModel().setSelectionMode(ListSelectionModel.MULTIPLE_INTERVAL_SELECTION);
      putClientProperty("terminateEditOnFocusLost", Boolean.TRUE);
      getTableHeader().setReorderingAllowed(false);
      getColumnModel().getColumn(COL_MASS).setCellRenderer(new DefaultTableCellRenderer() {
        @Override
        public Component getTableCellRendererComponent(JTable t, Object value, boolean isSelected,
            boolean hasFocus, int row, int column) {
          super.getTableCellRendererComponent(t, value, isSelected, hasFocus, row, column);
          setHorizontalAlignment(SwingConstants.RIGHT);
          return this;
        }
      });
      getInputMap(WHEN_FOCUSED).put(KeyStroke.getKeyStroke(KeyEvent.VK_SPACE, 0), "switchSelected");
      getActionMap().put("switchSelected", new AbstractAction() {
        @Override
        public void actionPerformed(ActionEvent e) {
          switchSelected();
        }
      });
    }

    @Override
    public Component prepareRenderer(TableCellRenderer renderer, int row, int column) {
      final Component c = super.prepareRenderer(renderer, row, column);
      if (!isRowSelected(row) && convertColumnIndexToModel(column) != COL_INCLUDE) {
        c.setForeground(inRows[row] ? secondary : getForeground());
      }
      return c;
    }

    @Override
    protected JTableHeader createDefaultTableHeader() {
      return new JTableHeader(columnModel) {
        @Override
        public String getToolTipText(MouseEvent e) {
          final int col = columnAtPoint(e.getPoint());
          return col < 0 ? null : tooltip("<b>" + COLUMNS[convertColumnIndexToModel(col)] + "</b><br/>"
              + columnHelp(convertColumnIndexToModel(col)));
        }
      };
    }

    @Override
    public String getToolTipText(MouseEvent e) {
      final Point p = e.getPoint();
      final int row = rowAtPoint(p);
      final int col = columnAtPoint(p);
      if (row < 0 || col < 0) {
        return null;
      }
      final StringBuilder sb = new StringBuilder("<code>").append(escape(mods.get(row).entry())).append("</code>");
      if (!notes[row].isEmpty()) {
        sb.append("<br/>").append(escape(inInactiveRow[row] ? "The editor's " + notes[row] + " as written: Add "
            + "makes the row active." : inRows[row] ? "The editor's " + notes[row] + " as written: Add does not "
            + "add it again." : "The editor's " + notes[row] + ": adding it gives two rows of one mass."));
      }
      return tooltip(sb.toString());
    }
  }

  private static String tooltip(String html) {
    return "<html><div style='width:420px'>" + html + "</div></html>";
  }

  /** What a column holds, in HTML. */
  static String columnHelp(int column) {
    switch (column) {
      case COL_INCLUDE:
        return "Whether to use the modification: click the box, or select rows and press Space.";
      case COL_NAME:
        return "The modification's name.";
      case COL_SITES:
        return "The residues it is on; n and c for the peptide N- and C-terminus; * for all 20 residues.";
      case COL_MASS:
        return "The monoisotopic mass shift in Da.";
      case COL_COMPOSITION:
        return "The elemental composition of the mass shift, which FragCast's models take as its features.";
      case COL_NOTE:
        return "Whether the editor's rows have the modification already, greyed (Add does not add it again), or "
            + "a modification of its mass (Add puts it beside that row).";
      default:
        return "";
    }
  }
}
