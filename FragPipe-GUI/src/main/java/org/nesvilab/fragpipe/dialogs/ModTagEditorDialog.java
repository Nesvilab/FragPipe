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

import com.formdev.flatlaf.FlatClientProperties;
import java.awt.Color;
import java.awt.Component;
import java.awt.Dimension;
import java.awt.Font;
import java.awt.Point;
import java.awt.Rectangle;
import java.awt.Window;
import java.awt.event.ActionEvent;
import java.awt.event.KeyEvent;
import java.awt.event.MouseAdapter;
import java.awt.event.MouseEvent;
import java.awt.event.WindowAdapter;
import java.awt.event.WindowEvent;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.stream.Collectors;
import javax.swing.AbstractAction;
import javax.swing.JButton;
import javax.swing.JCheckBox;
import javax.swing.JComboBox;
import javax.swing.JComponent;
import javax.swing.JDialog;
import javax.swing.JLabel;
import javax.swing.JMenuItem;
import javax.swing.JOptionPane;
import javax.swing.JPanel;
import javax.swing.JPopupMenu;
import javax.swing.JScrollPane;
import javax.swing.JTable;
import javax.swing.JTextField;
import javax.swing.KeyStroke;
import javax.swing.ListSelectionModel;
import javax.swing.SwingConstants;
import javax.swing.SwingUtilities;
import javax.swing.UIManager;
import javax.swing.event.DocumentEvent;
import javax.swing.event.DocumentListener;
import javax.swing.table.AbstractTableModel;
import javax.swing.table.DefaultTableCellRenderer;
import javax.swing.table.JTableHeader;
import javax.swing.table.TableCellRenderer;
import javax.swing.table.TableColumn;
import net.miginfocom.layout.CC;
import net.miginfocom.swing.MigLayout;
import org.nesvilab.fragpipe.cmd.ToolingUtils;
import org.nesvilab.fragpipe.theme.FragPipeTheme;
import org.nesvilab.fragpipe.tools.modtag.ModTagModel;
import org.nesvilab.fragpipe.tools.modtag.ModTagRow;
import org.nesvilab.fragpipe.tools.modtag.ModTagTool;
import org.nesvilab.fragpipe.tools.modtag.ModTagTool.Syntax;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Dialogs;
import org.nesvilab.utils.swing.FieldWidth;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.Note;
import org.nesvilab.utils.swing.WorkArea;

/**
 * The mod tag editor: the MSFragger tab's variable modifications and mass offsets in a table ({@link ModTagModel}),
 * the ones in a tool's mod tag ticked, the sites each puts there editable. Rows are ticked one by one, by dragging down
 * the boxes, with Space on the selected rows, all or none, or as found by their sites and mass. The window shows the
 * tag the field holds and the one OK gives, in the tool's syntax ({@link ModTagTool}).
 */
public class ModTagEditorDialog extends JDialog {

  /** The rows the table shows where the screen has the room. */
  static final int VISIBLE_ROWS = 8;
  /** The table's width, in digits, where the screen has the room: its columns share it. */
  static final int TABLE_CHARS = 124;
  static final int COL_INCLUDE = 0;
  static final int COL_MASS = 1;
  static final int COL_NAME = 2;
  static final int COL_FROM = 3;
  static final int COL_MSFRAGGER = 4;
  static final int COL_SITES = 5;
  static final int COL_TAG = 6;
  private static final String[] COLUMNS = {"Include", "Mass (Da)", "Likely name", "From", "MSFragger sites",
      "Tag sites", "Adds to the tag"};
  private static final int[] COLUMN_WIDTHS = {56, 80, 110, 140, 150, 90, 180};
  static final String MASS_ANY = "any mass";
  static final String MASS_BETWEEN = "between";
  static final String MASS_AT_LEAST = "at least";
  static final String MASS_AT_MOST = "at most";
  /** The background of the rows the filter finds, over the table's own. */
  private static final Color MATCH_BACKGROUND = new Color(0xFFF1C2);

  private final ModTagModel model;
  private final ModTagTool tool;
  /** The value the field held. */
  private final String fieldValue;
  /** The value the table made of it as it opened: Cancel asks before it drops a change from it. */
  private final String startValue;
  private final RowsModel rowsModel = new RowsModel();
  private final RowsTable table;
  final JTextField uiFilterSites = new JTextField(8);
  final JComboBox<String> uiMassMode = new JComboBox<>(new String[] {MASS_ANY, MASS_BETWEEN, MASS_AT_LEAST,
      MASS_AT_MOST});
  final JTextField uiMassFrom = new JTextField(7);
  private final JLabel lblAnd = new JLabel("and");
  final JTextField uiMassTo = new JTextField(7);
  private final JLabel lblMatches = new JLabel();
  private JButton btnIncludeMatching;
  private JButton btnLeaveOutMatching;
  private final JTextField uiNow = new JTextField();
  private final JTextField uiNew = new JTextField();
  /** The totals, and what the last action did. */
  private final JLabel status = GlycanEditorUi.status("");
  /** What the last action did, shown after the totals until the next change; null for nothing. */
  private String note;
  /** The rows the filter finds, by row of the model. */
  private boolean[] matching = new boolean[0];
  /** The value OK gives; null until then. */
  private String result;

  /**
   * Edit a mod tag with the rows of {@code model}.
   *
   * @param value the field's value, which the table starts with ({@link ModTagModel#read})
   * @return the new value, or null if the dialog was cancelled
   */
  public static String edit(Component parent, ModTagModel model, String value) {
    final Window owner = parent == null ? null
        : parent instanceof Window ? (Window) parent : SwingUtilities.getWindowAncestor(parent);
    final ModTagEditorDialog d = new ModTagEditorDialog(owner, model, value);
    d.setVisible(true);
    return d.result;
  }

  ModTagEditorDialog(Window owner, ModTagModel model, String value) {
    super(owner, title(model.tool()), ModalityType.APPLICATION_MODAL);
    this.model = model;
    this.tool = model.tool();
    this.fieldValue = value == null ? "" : value.trim();
    model.read(fieldValue);
    this.startValue = model.value();
    table = new RowsTable();
    init();
    refreshMatches();
    refresh();
    pack();
    setLocationRelativeTo(getOwner());
  }

  /** The window's title: "Choose mods for" the field's place. */
  static String title(ModTagTool tool) {
    return "Choose mods for " + tool.place;
  }

  ModTagModel getModel() {
    return model;
  }

  JTable getTable() {
    return table;
  }

  String getResult() {
    return result;
  }

  /** The text of the field that shows the new value. */
  String getNewText() {
    return uiNew.getText();
  }

  /**
   * One surface in the page insets (GUI-LAYOUT.md, section 1, Dialogs): the explanation and the help button, the rows
   * that find modifications by sites and mass with the buttons that set them, the table, which takes the room the
   * window has, a hint on clicking and dragging, the tag now and the new one, the totals, then OK and Cancel at the
   * right. The table shows {@value #VISIBLE_ROWS} rows where the screen has the room; on a smaller screen it gives up
   * rows so that the window fits the work area.
   */
  private void init() {
    setIconImages(ToolingUtils.loadIcon());

    final String field = tool.fieldName();
    final Note intro = new Note("The " + field + " lists " + tool.purposeHtml + ". Tick them below, from the "
        + "MSFragger tab's variable modifications and mass offsets: OK writes them as " + tool.toolName
        + " reads them, e.g. <b>" + tool.example + "</b>.",
        "The " + field + " lists " + plain(tool.purposeHtml) + ".\nTick them below, from the MSFragger tab's variable "
            + "modifications and mass offsets: OK writes them as " + tool.toolName + " reads them, e.g. "
            + tool.example + ".\nClick ? for how to choose them and what " + tool.toolName + " does with them.");
    final JButton help = GlycanEditorUi.helpButton("How to choose the modifications, and what " + tool.toolName
        + " does with them", "Mod tag help", helpHtml(tool, model));

    // --- finding rows: by sites, by mass, or both ---
    uiFilterSites.putClientProperty(FlatClientProperties.PLACEHOLDER_TEXT, "e.g. STY");
    uiFilterSites.setToolTipText(SwingUtils.makeHtml("Find the rows on any of these sites, e.g. STY or K.\n"
        + "Residues as one-letter codes; n and c (lower case) for the peptide N- and C-terminus."));
    final JLabel lblSites = new JLabel("On sites");
    lblSites.setToolTipText(uiFilterSites.getToolTipText());
    lblSites.setLabelFor(uiFilterSites);
    uiMassMode.setToolTipText(SwingUtils.makeHtml("Find the rows by mass: between two masses, at least one, or at "
        + "most one, in Da. Combined with On sites, a row must match both."));
    final JLabel lblMass = new JLabel("Mass (Da)");
    lblMass.setToolTipText(uiMassMode.getToolTipText());
    lblMass.setLabelFor(uiMassMode);
    for (JTextField f : List.of(uiMassFrom, uiMassTo)) {
      FieldWidth.set(f, FieldWidth.NUMBER);
      f.setToolTipText("A mass in Da, e.g. 79.966 or -18.01");
      f.getDocument().addDocumentListener(onChange(this::refreshMatches));
    }
    FieldWidth.set(uiFilterSites, FieldWidth.SHORT);
    uiFilterSites.getDocument().addDocumentListener(onChange(this::refreshMatches));
    uiMassMode.addActionListener(e -> {
      showMassFields();
      refreshMatches();
    });
    showMassFields();

    btnIncludeMatching = button("Include matching", "Put every highlighted row in the tag", () -> setMatching(true));
    btnLeaveOutMatching = button("Leave out matching", "Take every highlighted row out of the tag",
        () -> setMatching(false));
    lblMatches.setForeground(FragPipeTheme.secondaryForeground(GlycanEditorUi.HINT_COLOR));
    final JButton btnAll = button("Include all", "Put every row in the tag (the grey ones cannot be)",
        () -> setAll(true));
    final JButton btnNone = button("Include none", "Take every row out of the tag, the ones kept from the field too",
        () -> setAll(false));
    final JButton btnResetSites = button("Reset sites", "Put back the sites of every row as the MSFragger tab has "
        + "them, undoing the changes to Tag sites", this::resetAllSites);
    btnResetSites.setVisible(tool.sitesEditable());

    final FormGroup find = new FormGroup(2);
    find.row(FormGroup.label(lblSites), uiFilterSites, FormGroup.label(lblMass), uiMassMode, uiMassFrom, lblAnd,
        uiMassTo);
    find.row(btnIncludeMatching, btnLeaveOutMatching, lblMatches, btnAll, btnNone, btnResetSites);
    find.gapBefore(lblMatches, "para");
    find.gapBefore(btnAll, "para:push");

    // --- the table: as many rows as fit, the columns sharing the width ---
    table.setPreferredScrollableViewportSize(new Dimension(Math.max(table.getPreferredSize().width,
        Dialogs.width(table, TABLE_CHARS)), VISIBLE_ROWS * table.getRowHeight()));
    final JScrollPane scroll = WorkArea.capScroll(new JScrollPane(table));

    final Note hint = tool.sitesEditable()
        ? new Note("Click a box to include a row; drag down the boxes to set several. <b>Space</b> switches the "
            + "selected rows; right-click for more. Double-click <b>Tag sites</b> to change a row's residues.",
        "Click a box in the Include column to put a row in the tag or take it out.\nDrag down (or up) the boxes to set "
            + "every row you pass the way the first one went.\nSelect rows (click, Shift+click, Ctrl+click) and press "
            + "Space to switch them, or right-click to include them, leave them out or reset their sites.\n"
            + "Double-click a Tag sites cell to change the residues the row puts in the tag.")
        : new Note("Click a box to include a row; drag down the boxes to set several. <b>Space</b> switches the "
            + "selected rows; right-click for more.",
        "Click a box in the Include column to put a row in the tag or take it out.\nDrag down (or up) the boxes to set "
            + "every row you pass the way the first one went.\nSelect rows (click, Shift+click, Ctrl+click) and press "
            + "Space to switch them, or right-click to include them or leave them out.\n" + tool.toolName
            + "'s tags are the names of PTMProphet-rs's localization columns, so their sites are not chosen here.");

    // --- the tag now, and the one OK gives ---
    for (JTextField f : List.of(uiNow, uiNew)) {
      f.setEditable(false);
      FieldWidth.set(f, FieldWidth.FILL);
      f.putClientProperty(FlatClientProperties.PLACEHOLDER_TEXT, emptyMeaning(tool));
    }
    uiNow.setText(fieldValue);
    uiNow.setCaretPosition(0);
    uiNow.setToolTipText("The " + field + " as the field holds it now");
    uiNew.setToolTipText("The " + field + " OK writes into the field, from the rows included above");
    final JLabel lblNow = new JLabel(field.equals("--mods") ? "--mods now" : "Mod tag now");
    lblNow.setLabelFor(uiNow);
    final JLabel lblNew = new JLabel(field.equals("--mods") ? "New --mods" : "New mod tag");
    lblNew.setLabelFor(uiNew);
    final FormGroup tags = new FormGroup(1);
    tags.row(FormGroup.label(lblNow), uiNow);
    tags.row(FormGroup.label(lblNew), uiNew);
    FormGroup.alignLabels(find, tags);

    // the extra width and height go to the table; the notes and the totals follow the width the table gives
    final JPanel body = new JPanel(new MigLayout("insets 0, fill, wrap 1, hidemode 3", "[grow, fill]",
        "[]unrel[]unrel[grow, fill]rel[]unrel[]rel[]"));
    body.setOpaque(false);
    body.add(MassOffsetsEditorDialog.noteAndButton(intro, help));
    body.add(find);
    body.add(scroll, new CC().grow().push());
    body.add(hint, new CC().width("0:pref:"));
    body.add(tags);
    body.add(status, new CC().width("0:pref:"));

    final JButton ok = new JButton("OK");
    ok.setToolTipText("Write the new " + field + " into the field");
    ok.addActionListener(e -> onOk());
    final JButton cancel = new JButton("Cancel");
    cancel.setToolTipText("Close, leaving the field as it was");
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
    content.registerKeyboardAction(e -> onCancel(), KeyStroke.getKeyStroke(KeyEvent.VK_ESCAPE, 0),
        JComponent.WHEN_IN_FOCUSED_WINDOW);

    rowsModel.addTableModelListener(e -> refresh());
  }

  private JButton button(String text, String tooltip, Runnable action) {
    final JButton b = new JButton(text);
    b.setToolTipText(SwingUtils.makeHtml(tooltip));
    b.addActionListener(e -> {
      stopEditing();
      note = null;
      action.run();
    });
    return b;
  }

  private static DocumentListener onChange(Runnable r) {
    return new DocumentListener() {
      @Override
      public void insertUpdate(DocumentEvent e) {
        r.run();
      }

      @Override
      public void removeUpdate(DocumentEvent e) {
        r.run();
      }

      @Override
      public void changedUpdate(DocumentEvent e) {
        r.run();
      }
    };
  }

  /** What an empty tag means, as the empty fields say it. */
  private static String emptyMeaning(ModTagTool tool) {
    switch (tool.syntax) {
      case PTMPROPHET:
        return "empty: PTMProphet-rs needs at least one";
      case TMT:
        return "none: no site-level reports";
      default:
        return "empty: no site reports";
    }
  }

  /** The mass fields the mode needs: none for any mass, one for at least and at most, two for between. */
  private void showMassFields() {
    final Object mode = uiMassMode.getSelectedItem();
    FormLayouts.setShown(uiMassFrom, !MASS_ANY.equals(mode));
    FormLayouts.setShown(lblAnd, MASS_BETWEEN.equals(mode));
    FormLayouts.setShown(uiMassTo, MASS_BETWEEN.equals(mode));
  }

  /** A mass typed in a field, null if it is empty or cannot be read (then outlined as an error). */
  private static Double mass(JTextField f) {
    final String t = f.getText().trim();
    Double m = null;
    boolean error = false;
    if (!t.isEmpty()) {
      try {
        m = Double.parseDouble(t);
        error = !Double.isFinite(m);
      } catch (NumberFormatException e) {
        error = true;
      }
    }
    f.putClientProperty(FlatClientProperties.OUTLINE, error ? FlatClientProperties.OUTLINE_ERROR : null);
    return error ? null : m;
  }

  /** Find the rows the sites and mass typed match, highlight them, and say how many. */
  void refreshMatches() {
    final String sites = ModTagModel.normalizeSites(uiFilterSites.getText(), true).sites();
    final Object mode = uiMassMode.getSelectedItem();
    Double min = null;
    Double max = null;
    if (MASS_BETWEEN.equals(mode)) {
      min = mass(uiMassFrom);
      max = mass(uiMassTo);
      if (min != null && max != null && min > max) {
        final Double t = min;
        min = max;
        max = t;
      }
    } else if (MASS_AT_LEAST.equals(mode)) {
      min = mass(uiMassFrom);
    } else if (MASS_AT_MOST.equals(mode)) {
      max = mass(uiMassFrom);
    }
    final List<ModTagRow> rows = model.rows();
    matching = new boolean[rows.size()];
    int count = 0;
    for (int i = 0; i < rows.size(); i++) {
      matching[i] = ModTagModel.matches(rows.get(i), sites, min, max);
      if (matching[i]) {
        count++;
      }
    }
    final boolean criteria = !sites.isEmpty() || min != null || max != null;
    lblMatches.setText(!criteria ? "Type sites or pick a mass to find rows"
        : count == 0 ? "No row matches" : count + (count == 1 ? " row matches" : " rows match") + ", highlighted");
    btnIncludeMatching.setEnabled(count > 0);
    btnLeaveOutMatching.setEnabled(count > 0);
    table.repaint();
  }

  /** The new value, the totals and what the last action did. */
  private void refresh() {
    final String value = model.value();
    if (!value.equals(uiNew.getText())) {
      uiNew.setText(value);
      uiNew.setCaretPosition(0);
    }
    final List<ModTagRow> rows = model.rows();
    final long fromMsfragger = rows.stream().filter(ModTagRow::isFromMsfragger).count();
    final long included = rows.stream().filter(r -> r.isFromMsfragger() && r.isIncluded()).count();
    final long unusable = rows.stream().filter(r -> !model.isUsable(r)).count();
    final long fromField = rows.stream().filter(r -> !r.isFromMsfragger()).count();
    final long fromFieldKept = rows.stream().filter(r -> !r.isFromMsfragger() && r.isIncluded()).count();
    final List<String> parts = new ArrayList<>();
    if (fromMsfragger == 0) {
      parts.add("The MSFragger tab has no variable modification or mass offset with a mass enabled.");
    } else {
      parts.add(included + " of " + fromMsfragger + (fromMsfragger == 1 ? " modification" : " modifications")
          + " in the " + tool.fieldName() + ".");
    }
    if (unusable > 0) {
      parts.add(unusable + (unusable == 1 ? " row is" : " rows are") + " grey: " + tool.toolName
          + " cannot take " + (unusable == 1 ? "it" : "them") + " (hover over one for why).");
    }
    if (fromField > 0) {
      parts.add(fromFieldKept + " of " + fromField + (fromField == 1 ? " tag" : " tags") + " from the field "
          + "that match no modification kept as written.");
    }
    if (note != null) {
      parts.add(note);
    }
    setStatus(String.join(" ", parts));
    table.repaint();
  }

  private void setStatus(String text) {
    final String html = SwingUtils.makeHtml(GlycanDefinitionsTablePanel.escape(text));
    if (html.equals(status.getText())) {
      return;
    }
    status.setText(html);
    FormLayouts.relayout(status); // one line or two: the table gives up or takes the room
  }

  private boolean stopEditing() {
    return table.getCellEditor() == null || table.getCellEditor().stopCellEditing();
  }

  private ModTagRow rowAtView(int viewRow) {
    return model.rows().get(table.convertRowIndexToModel(viewRow));
  }

  /** Put the highlighted rows in the tag, or take them out. */
  void setMatching(boolean include) {
    final List<ModTagRow> rows = model.rows();
    int changed = 0;
    for (int i = 0; i < rows.size(); i++) {
      if (matching[i] && rows.get(i).isIncluded() != include) {
        model.setIncluded(rows.get(i), include);
        changed += rows.get(i).isIncluded() == include ? 1 : 0;
      }
    }
    note = (include ? "Included " : "Left out ") + changed + (changed == 1 ? " row." : " rows.");
    rowsModel.fireTableRowsUpdated(0, Math.max(0, rows.size() - 1));
  }

  /** Put every row in the tag, or take every row out. */
  void setAll(boolean include) {
    model.rows().forEach(r -> model.setIncluded(r, include));
    rowsModel.fireTableRowsUpdated(0, Math.max(0, model.rows().size() - 1));
  }

  private void resetAllSites() {
    model.rows().forEach(model::resetSites);
    note = "Put back the sites the MSFragger tab gives.";
    rowsModel.fireTableRowsUpdated(0, Math.max(0, model.rows().size() - 1));
  }

  /** Switch the selected rows: all in the tag if one of them is not, else all out. */
  void toggleSelected() {
    final List<ModTagRow> selected = selectedRows();
    if (selected.isEmpty()) {
      return;
    }
    final boolean include = selected.stream().anyMatch(r -> model.isUsable(r) && !r.isIncluded());
    setRows(selected, include);
  }

  private List<ModTagRow> selectedRows() {
    final List<ModTagRow> rows = new ArrayList<>();
    for (int v : table.getSelectedRows()) {
      rows.add(rowAtView(v));
    }
    return rows;
  }

  private void setRows(List<ModTagRow> rows, boolean include) {
    note = null;
    rows.forEach(r -> model.setIncluded(r, include));
    rowsModel.fireTableRowsUpdated(0, Math.max(0, model.rows().size() - 1));
  }

  private void resetSites(List<ModTagRow> rows) {
    note = null;
    rows.forEach(model::resetSites);
    rowsModel.fireTableRowsUpdated(0, Math.max(0, model.rows().size() - 1));
  }

  void onOk() {
    if (!stopEditing()) {
      return;
    }
    if (tool.syntax == Syntax.PTMPROPHET && model.value().isEmpty()) {
      SwingUtils.showErrorDialog(this, "PTMProphet-rs localizes the modifications --mods lists: include at least "
          + "one.", "No modifications");
      return;
    }
    result = model.value();
    dispose();
  }

  private void onCancel() {
    stopEditing();
    if (!model.value().equals(startValue)) {
      final int choice = JOptionPane.showConfirmDialog(this, "Discard your changes to the " + tool.fieldName() + "?",
          "Discard changes", JOptionPane.YES_NO_OPTION, JOptionPane.WARNING_MESSAGE);
      if (choice != JOptionPane.YES_OPTION) {
        return;
      }
    }
    dispose();
  }

  /** The table's model: the rows of {@link #model}, by its order. */
  private final class RowsModel extends AbstractTableModel {

    @Override
    public int getRowCount() {
      return model.rows().size();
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
      return column == COL_INCLUDE ? Boolean.class : column == COL_MASS ? Double.class : String.class;
    }

    /**
     * Only Tag sites is edited in place: the Include boxes are set by the mouse and keys ({@link RowsTable}), so
     * that a drag over them sets each row once.
     */
    @Override
    public boolean isCellEditable(int row, int column) {
      return column == COL_SITES && tool.sitesEditable() && model.rows().get(row).isFromMsfragger();
    }

    @Override
    public Object getValueAt(int row, int column) {
      final ModTagRow r = model.rows().get(row);
      switch (column) {
        case COL_INCLUDE:
          return r.isIncluded();
        case COL_MASS:
          return r.mass;
        case COL_NAME:
          return r.name;
        case COL_FROM:
          return r.kind.label;
        case COL_MSFRAGGER:
          return r.isFromMsfragger() ? r.msfraggerSites : "";
        case COL_SITES:
          return r.getSites();
        case COL_TAG:
          return model.tagText(r);
        default:
          return null;
      }
    }

    @Override
    public void setValueAt(Object value, int row, int column) {
      if (column != COL_SITES) {
        return;
      }
      final ModTagRow r = model.rows().get(row);
      final boolean wasIncluded = r.isIncluded();
      final String dropped = model.setSites(r, value == null ? "" : value.toString());
      final List<String> notes = new ArrayList<>();
      if (!dropped.isEmpty()) {
        notes.add("Dropped \"" + dropped + "\" from the sites: " + (tool.allowsTermini()
            ? "sites are one-letter residues, and n and c for the termini."
            : tool.toolName + "'s tags take one-letter residues only, never a terminus (n, c)."));
      }
      if (wasIncluded && !r.isIncluded()) {
        notes.add("The row has no site left, so it is out of the tag.");
      }
      note = notes.isEmpty() ? null : String.join(" ", notes);
      fireTableRowsUpdated(row, row);
    }
  }

  /**
   * The table: the rows that cannot be in the tag grey, the ones the filter finds highlighted, the sites changed from
   * the MSFragger tab's in bold; tooltips that explain each column and why a row is grey. The Include boxes are set
   * by a click, a drag down them, Space on the selected rows, or the right-click menu.
   */
  private final class RowsTable extends JTable {

    private final Color secondary = FragPipeTheme.secondaryForeground(GlycanEditorUi.HINT_COLOR);

    RowsTable() {
      super(rowsModel);
      setAutoResizeMode(AUTO_RESIZE_SUBSEQUENT_COLUMNS);
      setRowHeight(Math.max(getRowHeight(), getFontMetrics(getFont()).getHeight() + 8));
      setShowHorizontalLines(true);
      setShowVerticalLines(true);
      setGridColor(new Color(0xE3E3E3));
      setFillsViewportHeight(true);
      setSurrendersFocusOnKeystroke(true);
      setRowSelectionAllowed(true);
      setCellSelectionEnabled(false);
      getSelectionModel().setSelectionMode(ListSelectionModel.MULTIPLE_INTERVAL_SELECTION);
      putClientProperty("terminateEditOnFocusLost", Boolean.TRUE);
      getTableHeader().setReorderingAllowed(false);
      setAutoCreateRowSorter(true);
      for (int i = 0; i < COLUMNS.length; i++) {
        getColumnModel().getColumn(i).setPreferredWidth(COLUMN_WIDTHS[i]);
      }
      final TableColumn include = getColumnModel().getColumn(COL_INCLUDE);
      include.setMaxWidth(COLUMN_WIDTHS[COL_INCLUDE] + 24);
      // the mass as the tag writes it, at the right as numbers are
      getColumnModel().getColumn(COL_MASS).setCellRenderer(new DefaultTableCellRenderer() {
        @Override
        public Component getTableCellRendererComponent(JTable t, Object value, boolean isSelected, boolean hasFocus,
            int row, int column) {
          super.getTableCellRendererComponent(t, value, isSelected, hasFocus, row, column);
          setText(rowAtView(row).massText);
          setHorizontalAlignment(SwingConstants.RIGHT);
          return this;
        }
      });
      installMouse();
      installKeys();
    }

    private void installMouse() {
      final MouseAdapter painter = new MouseAdapter() {
        /** What a drag sets the boxes it passes to; null when no drag started on a box. */
        private Boolean paintValue;
        private int lastRow = -1;

        @Override
        public void mousePressed(MouseEvent e) {
          paintValue = null;
          if (!SwingUtilities.isLeftMouseButton(e) || e.isShiftDown() || e.isControlDown()) {
            return;
          }
          final int viewRow = rowAtPoint(e.getPoint());
          final int viewCol = columnAtPoint(e.getPoint());
          if (viewRow < 0 || viewCol < 0 || convertColumnIndexToModel(viewCol) != COL_INCLUDE) {
            return;
          }
          stopEditing();
          final ModTagRow r = rowAtView(viewRow);
          if (!model.isUsable(r)) {
            note = "This row cannot be in the tag: " + model.whyNotUsable(r);
            refresh();
            return;
          }
          note = null;
          paintValue = !r.isIncluded();
          lastRow = viewRow;
          set(viewRow);
          rowsModel.fireTableRowsUpdated(0, Math.max(0, model.rows().size() - 1));
        }

        @Override
        public void mouseDragged(MouseEvent e) {
          if (paintValue == null) {
            return;
          }
          int viewRow = rowAtPoint(new Point(0, e.getY()));
          if (viewRow < 0) {
            viewRow = e.getY() < 0 ? 0 : getRowCount() - 1;
          }
          if (viewRow == lastRow || viewRow < 0) {
            return;
          }
          // every row between the last one and this one, so that a fast drag misses none
          final int step = viewRow > lastRow ? 1 : -1;
          for (int v = lastRow + step; v != viewRow + step; v += step) {
            set(v);
          }
          lastRow = viewRow;
          scrollRectToVisible(new Rectangle(e.getX(), e.getY(), 1, 1));
          rowsModel.fireTableRowsUpdated(0, Math.max(0, model.rows().size() - 1));
        }

        @Override
        public void mouseReleased(MouseEvent e) {
          paintValue = null;
          lastRow = -1;
        }

        private void set(int viewRow) {
          model.setIncluded(rowAtView(viewRow), paintValue);
        }
      };
      addMouseListener(painter);
      addMouseMotionListener(painter);

      // the right-click menu acts on the selected rows: a right click on a row not selected selects it alone
      final JPopupMenu menu = new JPopupMenu();
      final JMenuItem include = new JMenuItem("Include selected rows");
      include.addActionListener(e -> setRows(selectedRows(), true));
      final JMenuItem leaveOut = new JMenuItem("Leave out selected rows");
      leaveOut.addActionListener(e -> setRows(selectedRows(), false));
      final JMenuItem reset = new JMenuItem("Reset sites of selected rows");
      reset.addActionListener(e -> resetSites(selectedRows()));
      menu.add(include);
      menu.add(leaveOut);
      if (tool.sitesEditable()) {
        menu.addSeparator();
        menu.add(reset);
      }
      addMouseListener(new MouseAdapter() {
        @Override
        public void mousePressed(MouseEvent e) {
          popup(e);
        }

        @Override
        public void mouseReleased(MouseEvent e) {
          popup(e);
        }

        private void popup(MouseEvent e) {
          if (!e.isPopupTrigger()) {
            return;
          }
          final int viewRow = rowAtPoint(e.getPoint());
          if (viewRow >= 0 && !isRowSelected(viewRow)) {
            setRowSelectionInterval(viewRow, viewRow);
          }
          if (getSelectedRowCount() > 0) {
            stopEditing();
            menu.show(RowsTable.this, e.getX(), e.getY());
          }
        }
      });
    }

    private void installKeys() {
      getInputMap(WHEN_FOCUSED).put(KeyStroke.getKeyStroke(KeyEvent.VK_SPACE, 0), "toggleIncluded");
      getActionMap().put("toggleIncluded", new AbstractAction() {
        @Override
        public void actionPerformed(ActionEvent e) {
          note = null;
          toggleSelected();
        }
      });
    }

    @Override
    public Component prepareRenderer(TableCellRenderer renderer, int row, int column) {
      final Component c = super.prepareRenderer(renderer, row, column);
      final int modelRow = convertRowIndexToModel(row);
      final ModTagRow r = model.rows().get(modelRow);
      final int col = convertColumnIndexToModel(column);
      final boolean usable = model.isUsable(r);
      if (!isRowSelected(row)) {
        c.setBackground(modelRow < matching.length && matching[modelRow] ? MATCH_BACKGROUND : getBackground());
        c.setForeground(!usable || (col == COL_TAG && !r.isIncluded()) || col == COL_FROM && !r.isFromMsfragger()
            ? secondary : getForeground());
      }
      if (c instanceof JCheckBox) {
        c.setEnabled(usable);
      }
      c.setFont(col == COL_SITES && r.sitesChanged() ? getFont().deriveFont(Font.BOLD) : getFont());
      return c;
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
          final int m = convertColumnIndexToModel(col);
          return tooltip("<b>" + COLUMNS[m] + "</b><br/>" + columnHelp(m) + "<br/><i>Click to sort the rows by it.</i>");
        }
      };
    }

    @Override
    public String getToolTipText(MouseEvent e) {
      final Point p = e.getPoint();
      final int viewRow = rowAtPoint(p);
      final int viewCol = columnAtPoint(p);
      if (viewRow < 0 || viewCol < 0) {
        return null;
      }
      final ModTagRow r = rowAtView(viewRow);
      final int col = convertColumnIndexToModel(viewCol);
      final StringBuilder sb = new StringBuilder();
      if (!model.isUsable(r)) {
        sb.append("<b>Cannot be in the tag:</b> ").append(escape(model.whyNotUsable(r))).append("<br/>");
      }
      if (!r.isFromMsfragger()) {
        sb.append("In the field, but matches no modification of the MSFragger tab: kept as written while it is "
            + "included. Clear its box to drop it.<br/>");
      }
      if (col == COL_SITES && r.sitesChanged()) {
        sb.append("Changed from <b>").append(escape(r.getDefaultSites()))
            .append("</b>, as the MSFragger tab gives it. Right-click › Reset sites to undo.<br/>");
      }
      if (col == COL_TAG && tool.syntax == Syntax.TMT && r.isFromMsfragger()) {
        final String fixed = r.getSites().chars().filter(ch -> model.fixedMass((char) ch) != 0)
            .mapToObj(ch -> (char) ch + " +" + String.format(Locale.ROOT, "%.4f", model.fixedMass((char) ch)))
            .collect(Collectors.joining(", "));
        if (!fixed.isEmpty()) {
          sb.append("With the fixed modification of its residue added, as psm.tsv reports it: ").append(fixed)
              .append("<br/>");
        }
      }
      final Object value = getValueAt(viewRow, viewCol);
      if (col == COL_TAG || col == COL_MSFRAGGER) {
        if (value != null && !value.toString().isEmpty()) {
          sb.append("<code>").append(escape(value.toString())).append("</code><br/>");
        }
      }
      if (sb.length() > 0) {
        sb.append("<br/>");
      }
      sb.append("<b>").append(COLUMNS[col]).append("</b><br/>").append(columnHelp(col));
      return tooltip(sb.toString());
    }
  }

  private static String tooltip(String html) {
    return "<html><div style='width:420px'>" + html + "</div></html>";
  }

  private static String escape(String s) {
    return GlycanDefinitionsTablePanel.escape(s);
  }

  /** HTML as plain text, for a note's full text. */
  private static String plain(String html) {
    return html.replaceAll("<[^>]+>", "");
  }

  /** What a column holds, in HTML. */
  private String columnHelp(int column) {
    switch (column) {
      case COL_INCLUDE:
        return "Whether the row is in the tag. Click to switch it; drag down the boxes to set several. A grey box "
            + "cannot be ticked.";
      case COL_MASS:
        return "The mass shift, as MSFragger's table holds it.";
      case COL_NAME:
        return "The Unimod modification of this mass on these sites, where only one fits: a guide, not part of the "
            + "tag.";
      case COL_FROM:
        return "Where the row comes from: a variable modification of the MSFragger tab, a mass offset, both (an offset "
            + "of a variable modification's mass), or a tag the field held that matches none of them.";
      case COL_MSFRAGGER:
        return "The sites on the MSFragger tab: residues, n/c the peptide and [/] the protein termini, ^ any residue "
            + "there, * any residue.";
      case COL_SITES:
        return tool.sitesEditable()
            ? "The sites the row puts in the tag. Double-click to change them, e.g. ST to leave out Y: one-letter "
                + "residues" + (tool.allowsTermini() ? ", n and c for the peptide termini." : " only.")
                + " Bold: changed from the MSFragger tab's."
            : "The residues of the PTMProphet-rs localization column of this mass, which " + tool.toolName
                + " finds the localization by: not chosen here.";
      case COL_TAG:
        return "What the row adds to the " + tool.fieldName() + ", in " + tool.toolName + "'s format. Grey while the "
            + "row is not included.";
      default:
        return "";
    }
  }

  /** The help text: what the tag is, how it is written for this tool, and how the editor is used. */
  static String helpHtml(ModTagTool tool, ModTagModel model) {
    final String field = tool.fieldName();
    final StringBuilder fixed = new StringBuilder();
    for (Map.Entry<Character, Double> e : model.fixedMasses().entrySet()) {
      fixed.append(fixed.length() == 0 ? "" : ", ").append(e.getKey()).append(" +")
          .append(String.format(Locale.ROOT, "%.4f", e.getValue()));
    }
    final String format;
    final String toolNotes;
    switch (tool.syntax) {
      case PTMPROPHET:
        format = "<p><b>Format:</b> <code>sites:mass</code> for each modification, separated by commas, e.g. "
            + "<code>" + tool.example + "</code>. Sites are one-letter residues, and <code>n</code> and <code>c</code> "
            + "(lower case) for the peptide N- and C-terminus. The mass is written as MSFragger's table holds it.</p>";
        toolNotes = "<p>PTMProphet-rs localizes each modification <code>--mods</code> lists, and psm.tsv gets a "
            + "localization column for each mass, named after its entry, such as <code>STY:79.96633</code>. The site "
            + "reports of the empirical library, FragReporter and TMT-Integrator read those columns, so a "
            + "modification left out here has no localization for them. FragDIA localizes the sites itself.</p>"
            + "<p>This command line is used only with <b>Override defaults</b> checked: otherwise PTMProphet-rs gets "
            + "every row of this table, with the sites shown. OK changes only the <code>--mods</code> value of the "
            + "command line (adding <code>--mods</code> if it had none); its other options stay as they are.</p>";
        break;
      case RESIDUES:
        format = "<p><b>Format:</b> <code>residues:mass</code> for each modification, separated by commas, e.g. "
            + "<code>" + tool.example + "</code>. Residues are one-letter codes in upper case; a tag never names a "
            + "terminus.</p>";
        toolNotes = tool == ModTagTool.FRAGDIA
            ? "<p>Each tag must match a modification of the spectral library within 0.01 Da on one of its residues. "
                + "The residues decide which sites are reported: <code>STY:79.96633</code> reports phosphorylation of "
                + "S, T and Y, <code>ST:79.96633</code> of S and T only. Each tag gets its own rows in "
                + "combined_site.tsv and combined_multi_site.tsv, named after it. FragDIA localizes the sites "
                + "itself, with any spectral library; no localization comes from psm.tsv or the library.</p>"
            : "<p>For each tag a precursor carries, library.parquet records the best PTMProphet-rs localization of its "
                + "PSMs. This needs <b>PTM site localization (PTMProphet-rs)</b> on the Validation tab, with the "
                + "modification in its <code>--mods</code>.</p>";
        break;
      case FRAGREPORTER:
        format = "<p><b>Format:</b> <code>residues:mass</code> for each modification, separated by commas, e.g. "
            + "<code>" + tool.example + "</code>.</p>";
        toolNotes = "<p>FragReporter finds the localization of a tag in psm.tsv by the column PTMProphet-rs wrote for "
            + "it, whose name must start with the tag's residues and the first digits of its mass. So each tag here "
            + "is the name of that column: its residues are the ones PTMProphet-rs is given, those of every "
            + "modification of that mass, and they cannot be changed. Modifications of one mass share one tag. The "
            + "columns are those of the PTM site localization command line, or, without one, of its default.</p>";
        break;
      default:
        format = "<p><b>Format:</b> <code>residue(mass)</code> for each residue, separated by commas, e.g. "
            + "<code>" + tool.example + "</code>, the mass with 4 decimals; <code>none</code> for no tag.</p>";
        toolNotes = "<p>TMT-Integrator matches each tag to the modifications psm.tsv lists, by residue and by mass "
            + "within 0.01 Da. psm.tsv gives a residue that also carries a fixed modification the sum of both "
            + "masses, so a tag on such a residue adds the fixed mass: on TMT-labelled K, GG (114.0429) is "
            + "<code>K(343.2059)</code>. The editor adds it for you"
            + (fixed.length() == 0 ? " (the MSFragger tab has no fixed modification on a residue now)."
                : "; the MSFragger tab's fixed modifications now: " + fixed + ".")
            + " Special values such as <code>N-glyco</code> are kept as rows from the field.</p>";
    }
    return "<h2>Choosing the modifications of a mod tag</h2>"
        + "<p>A <b>mod tag</b> tells a tool which modifications to report or localize site by site. Each tool reads it "
        + "in a format of its own. This editor lists the modifications MSFragger searches for: tick the ones you want, "
        + "and it writes the tag in the format of the tool.</p>"
        + "<h3>This " + escape(field) + "</h3>"
        + "<p>The " + escape(field) + " of <b>" + escape(tool.place) + "</b> lists " + tool.purposeHtml + ".</p>"
        + format + toolNotes
        + "<h3>The rows</h3>"
        + "<p>One row per modification of the MSFragger tab: each enabled variable modification with a mass, then each "
        + "mass offset, in the order PTMProphet-rs is given them. A mass offset of a variable modification's mass is "
        + "one row with it. Fixed modifications are not listed: every residue they are on carries them, so they have "
        + "no site to localize. Rows from the <b>Mod tag field</b> are parts of the tag the field held that match no "
        + "modification of the MSFragger tab: they are kept as written while their box is ticked.</p>"
        + "<p>When the editor opens, it ticks the rows the field's tag names: a part names the closest modification "
        + "within 0.01 Da on one of its sites, and gives it its sites.</p>"
        + "<table border='0' cellpadding='3'>"
        + helpRow("Include", "Whether the row is in the tag.")
        + helpRow("Mass (Da)", "The mass shift, as MSFragger's table holds it.")
        + helpRow("Likely name", "The Unimod modification of this mass on these sites, where only one fits: a guide "
            + "only.")
        + helpRow("From", "Variable mod, Mass offset, both, or Mod tag field.")
        + helpRow("MSFragger sites", "The sites as the MSFragger tab writes them: residues, <code>n</code>/"
            + "<code>c</code> the peptide termini, <code>[</code>/<code>]</code> the protein termini, <code>^</code> "
            + "any residue there, <code>*</code> any residue.")
        + helpRow("Tag sites", tool.sitesEditable()
            ? "The sites the row puts in the tag; double-click to change them. Bold when changed."
            : "The residues of the PTMProphet-rs column; fixed.")
        + helpRow("Adds to the tag", "What the row writes, in this tool's format. Grey while it is not included.")
        + "</table>"
        + "<h3>Choosing rows</h3>"
        + "<ul>"
        + "<li><b>Click</b> a box in the Include column to put its row in the tag or take it out.</li>"
        + "<li><b>Drag</b> down (or up) the Include column to set every row you pass the way the first one went: start "
        + "on a ticked box to clear a run of rows, on a clear one to tick them.</li>"
        + "<li><b>Select</b> rows in the other columns (click, Shift+click, Ctrl+click, or drag) and press "
        + "<b>Space</b> to switch them, or right-click them: <i>Include selected rows</i>, <i>Leave out selected "
        + "rows</i>" + (tool.sitesEditable() ? ", <i>Reset sites of selected rows</i>" : "") + ".</li>"
        + "<li><b>Include all</b> and <b>Include none</b> set every row.</li>"
        + "<li><b>Find rows</b> by their sites, their mass, or both: type residues in <b>On sites</b> (e.g. "
        + "<code>STY</code>; <code>n</code> and <code>c</code> for the termini) to find the rows on any of them, and "
        + "pick <b>between</b>, <b>at least</b> or <b>at most</b> under <b>Mass (Da)</b> and type the masses. The rows "
        + "found are highlighted; <b>Include matching</b> and <b>Leave out matching</b> set them all. For example, "
        + "to keep only the mass offsets above 1000 Da: Include none, then Mass at least 1000, then Include "
        + "matching.</li>"
        + "<li>Click a column header to sort the rows by it.</li>"
        + "</ul>"
        + "<h3>Sites</h3>"
        + (tool.sitesEditable()
            ? "<p>Each row starts with the sites the MSFragger tab searches it on"
                + (tool.allowsTermini() ? "" : ", residues only") + ". To narrow a tag, double-click its "
                + "<b>Tag sites</b> cell and type the residues, e.g. <code>ST</code> to report phosphorylation of S and "
                + "T but not Y. Residues are one-letter codes; lower-case letters are made upper case"
                + (tool.allowsTermini() ? ", except <code>n</code> and <code>c</code>, the peptide termini"
                    : "; the termini (<code>n</code>, <code>c</code>) are dropped, as " + tool.toolName
                        + "'s tags never name one")
                + ". Changed sites are bold. <b>Reset sites</b> (or right-click › <i>Reset sites of selected rows</i>) "
                + "puts back the MSFragger tab's.</p>"
            : "<p>The sites of each tag are those of its PTMProphet-rs column, as explained above, and cannot be "
                + "changed.</p>")
        + "<p>A <b>grey</b> row cannot be in this tag: hover over it for why. "
        + (tool.allowsTermini() ? "A row with no site left is grey until you type its sites."
            : "A modification on a terminus only, such as protein N-terminal acetylation, has no residue a "
                + tool.toolName + " tag can name.")
        + "</p>"
        + "<h3>Saving</h3>"
        + "<p>The bottom of the window shows the " + escape(field) + " the field holds now and the new one. "
        + "<b>OK</b> writes the new one into the field; <b>Cancel</b> (or Escape) leaves the field as it was. The "
        + "workflow saves the field as usual.</p>";
  }

  private static String helpRow(String name, String text) {
    return "<tr><td valign='top'><b>" + name + "</b></td><td>" + text + "</td></tr>";
  }
}
