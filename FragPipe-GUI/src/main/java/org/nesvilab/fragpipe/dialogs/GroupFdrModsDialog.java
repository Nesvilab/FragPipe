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
import java.awt.Point;
import java.awt.Window;
import java.awt.datatransfer.StringSelection;
import java.awt.datatransfer.Transferable;
import java.awt.event.ActionEvent;
import java.awt.event.KeyEvent;
import java.awt.event.MouseAdapter;
import java.awt.event.MouseEvent;
import java.awt.event.WindowAdapter;
import java.awt.event.WindowEvent;
import java.util.ArrayList;
import java.util.Collection;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.function.Predicate;
import javax.swing.AbstractAction;
import javax.swing.DropMode;
import javax.swing.JButton;
import javax.swing.JComboBox;
import javax.swing.JComponent;
import javax.swing.JDialog;
import javax.swing.JLabel;
import javax.swing.JOptionPane;
import javax.swing.JPanel;
import javax.swing.JScrollPane;
import javax.swing.JTable;
import javax.swing.JTextField;
import javax.swing.KeyStroke;
import javax.swing.ListSelectionModel;
import javax.swing.SwingConstants;
import javax.swing.SwingUtilities;
import javax.swing.TransferHandler;
import javax.swing.UIManager;
import javax.swing.event.DocumentEvent;
import javax.swing.event.DocumentListener;
import javax.swing.table.AbstractTableModel;
import javax.swing.table.DefaultTableCellRenderer;
import javax.swing.table.JTableHeader;
import javax.swing.table.TableCellRenderer;
import net.miginfocom.layout.CC;
import net.miginfocom.swing.MigLayout;
import org.nesvilab.fragpipe.cmd.ToolingUtils;
import org.nesvilab.fragpipe.theme.FragPipeTheme;
import org.nesvilab.fragpipe.tools.modtag.ModTagModel;
import org.nesvilab.fragpipe.tools.modtag.ModTagRow;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Dialogs;
import org.nesvilab.utils.swing.FieldWidth;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.GroupHeader;
import org.nesvilab.utils.swing.Note;
import org.nesvilab.utils.swing.WorkArea;

/**
 * The Common and Rare modifications of philosopher filter's modification group FDR, from the FDR filter and report
 * panel (Validation tab). The MSFragger tab's variable modifications and mass offsets are listed as the mod tag editor
 * lists them ({@link ModTagModel}, a mass offset of a variable modification's mass one row with it), split between
 * two tables: Common, the sites the model includes each row on, and Rare, the others. A table line is an
 * {@link Entry}: a row on the sites it has in that table, or with Split sites one line per site, so that a
 * modification can be Common on some sites and Rare on the others. A line moves to the other table by a double-click,
 * by dragging the selected lines there, with Space or the arrow buttons on the selected lines, with Swap selected, or
 * as found by its sites and mass (only the sites typed move). The window shows the Common list the field holds and the
 * one OK gives, as Philosopher reads it.
 */
public class GroupFdrModsDialog extends JDialog {

  /** The rows each table shows where the screen has the room. */
  static final int VISIBLE_ROWS = 10;
  /** Each table's width, in digits, where the screen has the room: its columns share it. */
  static final int TABLE_CHARS = 58;
  static final int COL_MASS = 0;
  static final int COL_SITES = 1;
  static final int COL_MSFRAGGER_SITES = 2;
  static final int COL_FROM = 3;
  private static final String[] COLUMNS = {"Mass (Da)", "Sites", "MSFragger sites", "From"};
  private static final int[] COLUMN_WIDTHS = {80, 60, 100, 140};
  static final String MASS_ANY = ModTagEditorDialog.MASS_ANY;
  static final String MASS_BETWEEN = ModTagEditorDialog.MASS_BETWEEN;
  static final String MASS_AT_LEAST = ModTagEditorDialog.MASS_AT_LEAST;
  static final String MASS_AT_MOST = ModTagEditorDialog.MASS_AT_MOST;
  /** The background of the rows the filter finds, over the table's own: the mod tag editor's. */
  private static final Color MATCH_BACKGROUND = new Color(0xFFF1C2);
  /** What the From column says of a row that matches no modification of the MSFragger tab. */
  static final String FROM_FIELD = "Not on MSFragger tab";

  private final ModTagModel model;
  /** The Common list the field held. */
  private final String fieldValue;
  /** The Common list the tables made of it as they opened: Cancel asks before it drops a change from it. */
  private final String startValue;
  final SideTable commonTable;
  final SideTable rareTable;
  private final JLabel lblCommon = GroupHeader.titleLabel("Common");
  private final JLabel lblRare = GroupHeader.titleLabel("Rare");
  final JTextField uiFilterSites = new JTextField(8);
  final JComboBox<String> uiMassMode = new JComboBox<>(new String[] {MASS_ANY, MASS_BETWEEN, MASS_AT_LEAST,
      MASS_AT_MOST});
  final JTextField uiMassFrom = new JTextField(7);
  private final JLabel lblAnd = new JLabel("and");
  final JTextField uiMassTo = new JTextField(7);
  private final JLabel lblMatches = new JLabel();
  private JButton btnMatchingToCommon;
  private JButton btnMatchingToRare;
  JButton btnToRare;
  JButton btnToCommon;
  JButton btnSwap;
  JButton btnSplit;
  JButton btnJoin;
  private final JTextField uiNow = new JTextField();
  private final JTextField uiNew = new JTextField();
  /** The totals, and what the last action did. */
  private final JLabel status = GlycanEditorUi.status("");
  /** What the last action did, shown after the totals until the next change; null for nothing. */
  private String note;
  /** The sites the filter finds, as {@link ModTagModel#normalizeSites} gives them; empty for any. */
  private String filterSites = "";
  /** The filter's mass bounds; null for none. */
  private Double filterMin;
  private Double filterMax;
  /** The rows shown one line per site in each table (Split sites), until Join sites. */
  private final Set<ModTagRow> split = new HashSet<>();
  /** The table a drag started in, while it lasts; null otherwise. */
  private SideTable dragSource;
  /** The value OK gives; null until then. */
  private String result;

  /**
   * Split the rows of {@code model} between Common and Rare.
   *
   * @param value the Common list the field holds, which the tables start with ({@link ModTagModel#read})
   * @return the new Common list, or null if the dialog was cancelled
   */
  public static String edit(Component parent, ModTagModel model, String value) {
    final Window owner = parent == null ? null
        : parent instanceof Window ? (Window) parent : SwingUtilities.getWindowAncestor(parent);
    final GroupFdrModsDialog d = new GroupFdrModsDialog(owner, model, value);
    d.setVisible(true);
    return d.result;
  }

  GroupFdrModsDialog(Window owner, ModTagModel model, String value) {
    super(owner, "Choose Common and Rare modifications for group FDR", ModalityType.APPLICATION_MODAL);
    this.model = model;
    this.fieldValue = value == null ? "" : value.trim();
    model.read(fieldValue);
    this.startValue = model.value();
    commonTable = new SideTable(true);
    rareTable = new SideTable(false);
    init();
    reloadTables();
    refreshMatches();
    refresh();
    pack();
    setLocationRelativeTo(getOwner());
  }

  ModTagModel getModel() {
    return model;
  }

  String getResult() {
    return result;
  }

  /** The text of the field that shows the new Common list. */
  String getNewText() {
    return uiNew.getText();
  }

  /**
   * One surface in the page insets: the explanation and the help button, the rows that find modifications by sites
   * and mass with the buttons that move them, the Common and Rare tables side by side with the arrow buttons between
   * them, which take the room the window has, the selection buttons and a hint on moving rows, the Common list now and
   * the new one, the totals, then OK and Cancel at the right. Each table shows {@value #VISIBLE_ROWS} rows where the
   * screen has the room; on a smaller screen it gives up rows so that the window fits the work area.
   */
  private void init() {
    setIconImages(ToolingUtils.loadIcon());

    final Note intro = new Note("Philosopher estimates the FDR separately for unmodified PSMs, PSMs with "
        + "<b>Common</b> modifications only, and PSMs with any <b>Rare</b> modification. Put each modification of the "
        + "MSFragger tab in one of the two lists.",
        "Philosopher estimates the FDR separately for unmodified PSMs, PSMs with Common modifications only, and PSMs "
            + "with any Rare modification.\nSplit the MSFragger tab's variable modifications and mass offsets between "
            + "them: OK writes the Common ones as Philosopher reads them, e.g. M:15.9949,n:42.0106.\nEvery modification "
            + "is in one of the two lists.\nClick ? for how to move them.");
    final JButton help = GlycanEditorUi.helpButton("How to split the modifications between Common and Rare",
        "Group FDR modifications help", helpHtml());

    // --- finding rows: by sites, by mass, or both, as in the mod tag editor ---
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

    btnMatchingToCommon = button("Matching to Common", "Move every highlighted Rare row to Common: with On sites, "
        + "only the sites typed, so a modification can be Common on them and stay Rare on its others",
        () -> moveMatching(true));
    btnMatchingToRare = button("Matching to Rare", "Move every highlighted Common row to Rare: with On sites, only the "
        + "sites typed", () -> moveMatching(false));
    lblMatches.setForeground(FragPipeTheme.secondaryForeground(GlycanEditorUi.HINT_COLOR));

    final FormGroup find = new FormGroup(2);
    find.row(FormGroup.label(lblSites), uiFilterSites, FormGroup.label(lblMass), uiMassMode, uiMassFrom, lblAnd,
        uiMassTo);
    find.row(btnMatchingToCommon, btnMatchingToRare, lblMatches);
    find.gapBefore(lblMatches, "para");

    // --- the two tables, the arrows between them ---
    btnToRare = button("→", "Move the selected Common rows to Rare (Space in the Common table)",
        () -> moveEntries(commonTable.selectedEntries(), false));
    btnToCommon = button("←", "Move the selected Rare rows to Common (Space in the Rare table)",
        () -> moveEntries(rareTable.selectedEntries(), true));
    final JPanel arrows = new JPanel(new MigLayout("insets 0, wrap 1, gap 0 rel", "[fill]"));
    arrows.setOpaque(false);
    arrows.add(btnToRare);
    arrows.add(btnToCommon);

    final JScrollPane scrollCommon = WorkArea.capScroll(new JScrollPane(commonTable));
    final JScrollPane scrollRare = WorkArea.capScroll(new JScrollPane(rareTable));
    // a drop on the room under a short table lands on it too
    scrollCommon.setTransferHandler(commonTable.getTransferHandler());
    scrollRare.setTransferHandler(rareTable.getTransferHandler());
    final JPanel lists = new JPanel(new MigLayout("insets 0, fill, hidemode 3",
        "[grow, fill, sg list]rel[]rel[grow, fill, sg list]", "[]rel[grow, fill]"));
    lists.setOpaque(false);
    lists.add(new GroupHeader(lblCommon), new CC().growX());
    lists.add(new JLabel(), new CC());
    lists.add(new GroupHeader(lblRare), new CC().growX().wrap());
    lists.add(scrollCommon, new CC().grow().push());
    lists.add(arrows, new CC().alignY("center"));
    lists.add(scrollRare, new CC().grow().push());

    btnSwap = button("Swap selected", "Move every selected row to the other list: the selected Common rows to "
        + "Rare and the selected Rare rows to Common", this::swapSelected);
    final JButton btnSelectAll = button("Select all", "Select every row of both lists", this::selectAll);
    final JButton btnSelectNone = button("Select none", "Clear the selection of both lists", this::selectNone);
    btnSplit = button("Split sites", "Show each selected modification one row per site, in both lists, so that "
        + "each site moves on its own: e.g. oxidation Common on M and Rare on W", this::splitSelected);
    btnJoin = button("Join sites", "Show each selected modification one row per list again: its sites in each list "
        + "together, where they are", this::joinSelected);
    final FormGroup selection = new FormGroup(1);
    selection.row(btnSelectAll, btnSelectNone, btnSwap, btnSplit, btnJoin);
    selection.gapBefore(btnSwap, "para").gapBefore(btnSplit, "para");

    final Note hint = new Note("Select rows by click, <b>Shift</b>+click, <b>Ctrl</b>+click or a drag over them; "
        + "drag the selected rows to the other list, or press <b>Space</b>, to move them. <b>Split sites</b> moves "
        + "the sites of a modification one by one.",
        "Select rows by click, Shift+click, Ctrl+click, or a drag from an unselected row over the others.\nDrag the "
            + "selected rows (press on one of them) to the other list, press Space, or click the arrow between the "
            + "lists to move them.\nDouble-click a row to move it alone.\nSwap selected moves the selected rows of "
            + "both lists, each to the other one.\nSplit sites shows a modification one row per site, so that it can be "
            + "Common on some sites and Rare on the others; Join sites puts its rows in each list together again.");

    // --- the Common list now, and the one OK gives ---
    for (JTextField f : List.of(uiNow, uiNew)) {
      f.setEditable(false);
      FieldWidth.set(f, FieldWidth.FILL);
      f.putClientProperty(FlatClientProperties.PLACEHOLDER_TEXT, "none: every modification is Rare");
    }
    uiNow.setText(fieldValue);
    uiNow.setCaretPosition(0);
    uiNow.setToolTipText("The Common modifications as the field holds them now");
    uiNew.setToolTipText("The Common modifications OK writes into the field, from the Common list above");
    final JLabel lblNow = new JLabel("Common now");
    lblNow.setLabelFor(uiNow);
    final JLabel lblNew = new JLabel("New Common");
    lblNew.setLabelFor(uiNew);
    final FormGroup tags = new FormGroup(1);
    tags.row(FormGroup.label(lblNow), uiNow);
    tags.row(FormGroup.label(lblNew), uiNew);
    FormGroup.alignLabels(find, tags);

    // the extra width and height go to the tables; the notes and the totals follow the width the tables give
    final JPanel body = new JPanel(new MigLayout("insets 0, fill, wrap 1, hidemode 3", "[grow, fill]",
        "[]unrel[]unrel[grow, fill]rel[]rel[]unrel[]rel[]"));
    body.setOpaque(false);
    body.add(MassOffsetsEditorDialog.noteAndButton(intro, help));
    body.add(find);
    body.add(lists, new CC().grow().push());
    body.add(selection);
    body.add(hint, new CC().width("0:pref:"));
    body.add(tags);
    body.add(status, new CC().width("0:pref:"));

    final JButton ok = new JButton("OK");
    ok.setToolTipText("Write the new Common modifications into the field");
    ok.addActionListener(e -> onOk());
    final JButton cancel = new JButton("Cancel");
    cancel.setToolTipText("Close, leaving the field as it was");
    cancel.addActionListener(e -> onCancel());
    final JPanel content = Dialogs.resizable(Dialogs.content(body, Dialogs.okCancel(ok, cancel)));
    setContentPane(content);
    // Enter moves down a table: it never closes the window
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
  }

  private JButton button(String text, String tooltip, Runnable action) {
    final JButton b = new JButton(text);
    b.setToolTipText(SwingUtils.makeHtml(tooltip));
    b.addActionListener(e -> {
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

  /** Find the lines the sites and mass typed match, highlight them in both tables, and say how many. */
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
    filterSites = sites;
    filterMin = min;
    filterMax = max;
    final List<Entry> inCommon = matchingEntries(commonTable);
    final List<Entry> inRare = matchingEntries(rareTable);
    final int count = inCommon.size() + inRare.size();
    final boolean criteria = !sites.isEmpty() || min != null || max != null;
    lblMatches.setText(!criteria ? "Type sites or pick a mass to find rows"
        : count == 0 ? "No row matches" : count + (count == 1 ? " row matches" : " rows match") + ", highlighted");
    btnMatchingToCommon.setEnabled(!inRare.isEmpty());
    btnMatchingToRare.setEnabled(!inCommon.isEmpty());
    commonTable.repaint();
    rareTable.repaint();
  }

  /**
   * Whether the filter finds a line: on any of the filter's sites, and within its mass bounds. A line with no site (a
   * row Philosopher cannot match) is found by its mass only. With no sites and no bound, none is found.
   */
  boolean matches(Entry e) {
    if (filterSites.isEmpty() && filterMin == null && filterMax == null) {
      return false;
    }
    if (!filterSites.isEmpty() && filterSites.chars().noneMatch(c -> e.sites().indexOf(c) >= 0)) {
      return false;
    }
    final Double mass = e.row().mass;
    if (filterMin != null || filterMax != null) {
      if (mass == null || filterMin != null && mass < filterMin - 1e-9 || filterMax != null && mass > filterMax + 1e-9) {
        return false;
      }
    }
    return true;
  }

  private List<Entry> matchingEntries(SideTable table) {
    return table.sideModel.entries.stream().filter(this::matches).toList();
  }

  /**
   * Move the lines the filter finds in the other table to Common ({@code toCommon}) or Rare: with On sites, only the
   * sites typed, which leaves a modification's other sites where they are.
   */
  void moveMatching(boolean toCommon) {
    final List<Entry> moves = new ArrayList<>();
    for (Entry e : matchingEntries(toCommon ? rareTable : commonTable)) {
      moves.add(filterSites.isEmpty() || !e.row().isFromMsfragger() ? e
          : new Entry(e.row(), ModTagModel.minusSites(e.sites(), ModTagModel.minusSites(e.sites(), filterSites))));
    }
    moveEntries(moves, toCommon);
  }

  /** Each table's lines again, from the sites the model includes each row on, keeping the selected sites selected. */
  private void reloadTables() {
    final List<Entry> selectedCommon = commonTable.selectedEntries();
    final List<Entry> selectedRare = rareTable.selectedEntries();
    commonTable.sideModel.reload();
    rareTable.sideModel.reload();
    commonTable.select(e -> overlapsAny(e, selectedCommon));
    rareTable.select(e -> overlapsAny(e, selectedRare));
  }

  /** Whether {@code e} is a line of the same row as one of {@code entries}, on one of its sites. */
  private static boolean overlapsAny(Entry e, Collection<Entry> entries) {
    for (Entry o : entries) {
      if (o.row() == e.row() && (o.sites().isEmpty() || e.sites().isEmpty()
          || o.sites().chars().anyMatch(c -> e.sites().indexOf(c) >= 0))) {
        return true;
      }
    }
    return false;
  }

  /**
   * The lines of {@code r} in Common ({@code common}) or Rare: one with the sites it has there, or one per site while
   * it is split. A row from the field is a line in one table, whole; a row with no site at all, one line in Rare.
   */
  List<Entry> entriesOf(ModTagRow r, boolean common) {
    if (!r.isFromMsfragger()) {
      return r.isIncluded() == common ? List.of(new Entry(r, r.getSites())) : List.of();
    }
    if (r.getDefaultSites().isEmpty()) {
      return common ? List.of() : List.of(new Entry(r, ""));
    }
    final String sites = common ? model.includedSites(r) : model.excludedSites(r);
    if (sites.isEmpty()) {
      return List.of();
    }
    if (!split.contains(r) || sites.length() == 1) {
      return List.of(new Entry(r, sites));
    }
    final List<Entry> entries = new ArrayList<>();
    for (char c : sites.toCharArray()) {
      entries.add(new Entry(r, String.valueOf(c)));
    }
    return entries;
  }

  /** The new value, the titles' counts, the totals and what the last action did. */
  private void refresh() {
    final String value = model.value();
    if (!value.equals(uiNew.getText())) {
      uiNew.setText(value);
      uiNew.setCaretPosition(0);
    }
    final int common = commonTable.sideModel.entries.size();
    final int rare = rareTable.sideModel.entries.size();
    lblCommon.setText("Common (" + common + ")");
    lblRare.setText("Rare (" + rare + ")");
    final List<ModTagRow> rows = model.rows();
    final long fromMsfragger = rows.stream().filter(ModTagRow::isFromMsfragger).count();
    final long unusable = rows.stream().filter(r -> !model.isUsable(r)).count();
    final long fromField = rows.stream().filter(r -> !r.isFromMsfragger() && r.isIncluded()).count();
    final List<String> parts = new ArrayList<>();
    if (fromMsfragger == 0) {
      parts.add("The MSFragger tab has no variable modification or mass offset with a mass enabled.");
    } else {
      parts.add(common + " Common, " + rare + " Rare.");
    }
    if (unusable > 0) {
      parts.add(unusable + (unusable == 1 ? " row is" : " rows are") + " grey: Philosopher cannot match "
          + (unusable == 1 ? "it" : "them") + ", so " + (unusable == 1 ? "it stays" : "they stay") + " Rare.");
    }
    if (fromField > 0) {
      parts.add(fromField + (fromField == 1 ? " Common modification matches" : " Common modifications match")
          + " nothing on the MSFragger tab: kept as written while Common, dropped when moved to Rare.");
    }
    if (note != null) {
      parts.add(note);
    }
    setStatus(String.join(" ", parts));
    updateButtons();
    // the lines found are in other tables now: Matching to Common moves the ones in Rare, Matching to Rare the others
    refreshMatches();
  }

  private void setStatus(String text) {
    final String html = SwingUtils.makeHtml(GlycanDefinitionsTablePanel.escape(text));
    if (html.equals(status.getText())) {
      return;
    }
    status.setText(html);
    FormLayouts.relayout(status); // one line or two: the tables give up or take the room
  }

  /**
   * The arrows and Swap selected act on the selected lines: enabled while there are some to act on. Split sites, while
   * a selected line has several sites; Join sites, while one is a split row's.
   */
  private void updateButtons() {
    if (btnToRare == null) {
      return;
    }
    final boolean common = commonTable.getSelectedRowCount() > 0;
    final boolean rare = rareTable.getSelectedRowCount() > 0;
    btnToRare.setEnabled(common);
    btnToCommon.setEnabled(rare);
    btnSwap.setEnabled(common || rare);
    final List<Entry> selected = new ArrayList<>(commonTable.selectedEntries());
    selected.addAll(rareTable.selectedEntries());
    btnSplit.setEnabled(selected.stream().anyMatch(GroupFdrModsDialog::splittable));
    btnJoin.setEnabled(selected.stream().anyMatch(e -> split.contains(e.row())));
  }

  /** Whether Split sites can show a line one row per site: a modification of the MSFragger tab on several sites. */
  private static boolean splittable(Entry e) {
    return e.row().isFromMsfragger() && e.sites().length() > 1;
  }

  /**
   * Move {@code rows} to Common ({@code toCommon}) or to Rare on all their sites, and select them in the table they
   * move to ({@link #moveEntries}).
   */
  void moveRows(Collection<ModTagRow> rows, boolean toCommon) {
    final List<Entry> entries = new ArrayList<>();
    for (ModTagRow r : rows) {
      entries.add(new Entry(r, !r.isFromMsfragger() ? r.getSites()
          : toCommon ? model.excludedSites(r) : model.includedSites(r)));
    }
    moveEntries(entries, toCommon);
  }

  /**
   * Move the sites of {@code entries} to Common ({@code toCommon}) or to Rare, and select them in the table they move
   * to. A row from the field moves whole; a row that cannot be Common stays Rare, which the totals say.
   */
  void moveEntries(Collection<Entry> entries, boolean toCommon) {
    final List<Entry> moved = new ArrayList<>();
    int refused = 0;
    for (Entry e : entries) {
      if (move(e, toCommon)) {
        moved.add(e);
      } else if (toCommon && !model.isUsable(e.row())) {
        refused++;
      }
    }
    reloadTables();
    final SideTable to = toCommon ? commonTable : rareTable;
    final SideTable from = toCommon ? rareTable : commonTable;
    if (!moved.isEmpty()) {
      from.clearSelection();
      to.select(e -> overlapsAny(e, moved));
    }
    note = (moved.isEmpty() ? "Moved no row." : "Moved " + moved.size() + (moved.size() == 1 ? " row" : " rows")
        + " to " + (toCommon ? "Common." : "Rare."))
        + refusedNote(refused);
    refresh();
  }

  /** Move the sites of {@code e} to Common ({@code toCommon}) or Rare in the model: whether anything moved. */
  private boolean move(Entry e, boolean toCommon) {
    final ModTagRow r = e.row();
    if (!r.isFromMsfragger()) {
      if (r.isIncluded() == toCommon) {
        return false;
      }
      model.setIncluded(r, toCommon);
      return true;
    }
    if (!model.isUsable(r)) {
      return false;
    }
    final String in = model.includedSites(r);
    final String next = toCommon ? in + ModTagModel.minusSites(e.sites(), in) : ModTagModel.minusSites(in, e.sites());
    if (next.length() == in.length()) {
      return false;
    }
    model.setIncludedSites(r, next);
    return true;
  }

  private static String refusedNote(int refused) {
    return refused == 0 ? "" : " " + refused + (refused == 1 ? " row cannot" : " rows cannot")
        + " be Common: no site for Philosopher to match.";
  }

  /** Move every selected line to the other table: the selected Common lines to Rare, the selected Rare ones to Common. */
  void swapSelected() {
    final List<Entry> fromCommon = commonTable.selectedEntries();
    final List<Entry> fromRare = rareTable.selectedEntries();
    if (fromCommon.isEmpty() && fromRare.isEmpty()) {
      return;
    }
    // the Common lines leave first: a row's sites in Rare are then still the ones selected there, and more
    final List<Entry> toRare = fromCommon.stream().filter(e -> move(e, false)).toList();
    final List<Entry> toCommon = new ArrayList<>();
    int refused = 0;
    for (Entry e : fromRare) {
      if (move(e, true)) {
        toCommon.add(e);
      } else if (!model.isUsable(e.row())) {
        refused++;
      }
    }
    commonTable.clearSelection();
    rareTable.clearSelection();
    reloadTables();
    commonTable.select(e -> overlapsAny(e, toCommon));
    rareTable.select(e -> overlapsAny(e, toRare));
    note = "Moved " + toRare.size() + " to Rare and " + toCommon.size() + " to Common." + refusedNote(refused);
    refresh();
  }

  /** Show the modifications of the selected lines one row per site, in both tables: their sites stay selected. */
  void splitSelected() {
    final List<Entry> selected = new ArrayList<>(commonTable.selectedEntries());
    selected.addAll(rareTable.selectedEntries());
    int count = 0;
    for (Entry e : selected) {
      if (splittable(e) && split.add(e.row())) {
        count++;
      }
    }
    if (count == 0) {
      return;
    }
    reloadTables();
    note = "Split " + count + (count == 1 ? " modification" : " modifications") + " by site: each site moves on its "
        + "own.";
    refresh();
  }

  /** Show the modifications of the selected lines one row per table again: their sites in each table together. */
  void joinSelected() {
    final List<Entry> selected = new ArrayList<>(commonTable.selectedEntries());
    selected.addAll(rareTable.selectedEntries());
    int count = 0;
    for (Entry e : selected) {
      if (split.remove(e.row())) {
        count++;
      }
    }
    if (count == 0) {
      return;
    }
    reloadTables();
    note = "Joined the sites of " + count + (count == 1 ? " modification" : " modifications") + " in each list.";
    refresh();
  }

  /** Select every row of both tables. */
  void selectAll() {
    commonTable.selectAll();
    rareTable.selectAll();
  }

  /** Clear the selection of both tables. */
  void selectNone() {
    commonTable.clearSelection();
    rareTable.clearSelection();
  }

  void onOk() {
    result = model.value();
    dispose();
  }

  private void onCancel() {
    if (!model.value().equals(startValue)) {
      final int choice = JOptionPane.showConfirmDialog(this, "Discard your changes to the Common modifications?",
          "Discard changes", JOptionPane.YES_NO_OPTION, JOptionPane.WARNING_MESSAGE);
      if (choice != JOptionPane.YES_OPTION) {
        return;
      }
    }
    dispose();
  }

  /** What a line puts in Philosopher's list as Common: each of its sites with the row's mass, or the field's part. */
  String tags(Entry e) {
    final ModTagRow r = e.row();
    if (!r.isFromMsfragger()) {
      return model.tagText(r);
    }
    if (r.mass == null || !model.isUsable(r)) {
      return "";
    }
    final List<String> tags = new ArrayList<>();
    for (char c : e.sites().toCharArray()) {
      tags.add(c + ":" + ModTagModel.philosopherMass(r.mass));
    }
    return String.join(",", tags);
  }

  /** What the From column says of a row. */
  static String from(ModTagRow r) {
    return r.isFromMsfragger() ? r.kind.label : FROM_FIELD;
  }

  /**
   * A line of a table: a row of the model on {@code sites}, the sites it has in that table (all of them, or one while
   * the row is split); empty for a row with no site at all.
   */
  record Entry(ModTagRow row, String sites) {
  }

  /** The lines of one table: the rows of {@link #model} on the sites they have in it, by the model's order. */
  final class SideModel extends AbstractTableModel {

    private final boolean common;
    List<Entry> entries = new ArrayList<>();

    SideModel(boolean common) {
      this.common = common;
    }

    void reload() {
      final List<Entry> list = new ArrayList<>();
      for (ModTagRow r : model.rows()) {
        list.addAll(entriesOf(r, common));
      }
      entries = list;
      fireTableDataChanged();
    }

    @Override
    public int getRowCount() {
      return entries.size();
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
      return column == COL_MASS ? Double.class : String.class;
    }

    @Override
    public boolean isCellEditable(int row, int column) {
      return false;
    }

    @Override
    public Object getValueAt(int row, int column) {
      final Entry e = entries.get(row);
      final ModTagRow r = e.row();
      switch (column) {
        case COL_MASS:
          return r.mass;
        case COL_SITES:
          return e.sites();
        case COL_MSFRAGGER_SITES:
          return r.isFromMsfragger() ? r.msfraggerSites : "";
        case COL_FROM:
          return from(r);
        default:
          return null;
      }
    }
  }

  /**
   * One of the two tables: the rows that cannot be Common grey, the ones the filter finds highlighted. Its rows move
   * to the other table by a double-click, a drag of the selected rows, or Space on them.
   */
  final class SideTable extends JTable {

    final boolean common;
    final SideModel sideModel;
    private final Color secondary = FragPipeTheme.secondaryForeground(GlycanEditorUi.HINT_COLOR);

    SideTable(boolean common) {
      super(new SideModel(common));
      this.common = common;
      this.sideModel = (SideModel) getModel();
      setName(common ? "common" : "rare");
      setAutoResizeMode(AUTO_RESIZE_SUBSEQUENT_COLUMNS);
      setRowHeight(Math.max(getRowHeight(), getFontMetrics(getFont()).getHeight() + 8));
      setShowHorizontalLines(true);
      setShowVerticalLines(true);
      setGridColor(new Color(0xE3E3E3));
      setFillsViewportHeight(true);
      // whole rows: setCellSelectionEnabled(false) would turn row selection off too, and with it the highlight of the
      // selected rows and the drag that starts on them
      setColumnSelectionAllowed(false);
      setRowSelectionAllowed(true);
      getSelectionModel().setSelectionMode(ListSelectionModel.MULTIPLE_INTERVAL_SELECTION);
      getTableHeader().setReorderingAllowed(false);
      setAutoCreateRowSorter(true);
      for (int i = 0; i < COLUMNS.length; i++) {
        getColumnModel().getColumn(i).setPreferredWidth(COLUMN_WIDTHS[i]);
      }
      // the mass as MSFragger's table holds it, at the right as numbers are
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
      setPreferredScrollableViewportSize(new Dimension(Math.max(getPreferredSize().width,
          Dialogs.width(this, TABLE_CHARS)), VISIBLE_ROWS * getRowHeight()));
      getSelectionModel().addListSelectionListener(e -> updateButtons());

      // a press on a selected row and a drag moves the selected rows; a drag from an unselected row selects rows
      setDragEnabled(true);
      setDropMode(DropMode.ON);
      setTransferHandler(new MoveHandler(this));
      addMouseListener(new MouseAdapter() {
        @Override
        public void mouseClicked(MouseEvent e) {
          if (!SwingUtilities.isLeftMouseButton(e) || e.getClickCount() != 2) {
            return;
          }
          final int viewRow = rowAtPoint(e.getPoint());
          if (viewRow >= 0) {
            note = null;
            moveEntries(List.of(entryAtView(viewRow)), !common);
          }
        }
      });
      getInputMap(WHEN_FOCUSED).put(KeyStroke.getKeyStroke(KeyEvent.VK_SPACE, 0), "moveSelected");
      getActionMap().put("moveSelected", new AbstractAction() {
        @Override
        public void actionPerformed(ActionEvent e) {
          note = null;
          final List<Entry> selected = selectedEntries();
          if (!selected.isEmpty()) {
            moveEntries(selected, !common);
          }
        }
      });
    }

    Entry entryAtView(int viewRow) {
      return sideModel.entries.get(convertRowIndexToModel(viewRow));
    }

    ModTagRow rowAtView(int viewRow) {
      return entryAtView(viewRow).row();
    }

    /** The selected lines, in the table's order. */
    List<Entry> selectedEntries() {
      final List<Entry> entries = new ArrayList<>();
      for (int v : getSelectedRows()) {
        entries.add(entryAtView(v));
      }
      return entries;
    }

    /** The rows of the selected lines, each once, in the table's order. */
    List<ModTagRow> selectedRows() {
      final List<ModTagRow> rows = new ArrayList<>();
      for (Entry e : selectedEntries()) {
        if (!rows.contains(e.row())) {
          rows.add(e.row());
        }
      }
      return rows;
    }

    /** Select the lines of {@code rows} in this table, and nothing else; scroll to the first. */
    void selectRows(Collection<ModTagRow> rows) {
      select(e -> rows.contains(e.row()));
    }

    /** Select the lines {@code which} accepts, and nothing else; scroll to the first. */
    void select(Predicate<Entry> which) {
      clearSelection();
      int first = -1;
      for (int v = 0; v < getRowCount(); v++) {
        if (which.test(entryAtView(v))) {
          addRowSelectionInterval(v, v);
          if (first < 0) {
            first = v;
          }
        }
      }
      if (first >= 0) {
        scrollRectToVisible(getCellRect(first, 0, true));
      }
    }

    @Override
    public Component prepareRenderer(TableCellRenderer renderer, int row, int column) {
      final Component c = super.prepareRenderer(renderer, row, column);
      final Entry e = entryAtView(row);
      final ModTagRow r = e.row();
      if (isRowSelected(row)) {
        // a focused table's selection colors in both tables: Swap selected and the arrows move the selection of the
        // table without the focus too, and the inactive colors hardly show it
        c.setBackground(color("Table.selectionBackground", getSelectionBackground()));
        c.setForeground(color("Table.selectionForeground", getSelectionForeground()));
      } else {
        c.setBackground(matches(e) ? MATCH_BACKGROUND : getBackground());
        c.setForeground(!model.isUsable(r) || convertColumnIndexToModel(column) == COL_FROM && !r.isFromMsfragger()
            ? secondary : getForeground());
      }
      return c;
    }

    private static Color color(String key, Color fallback) {
      final Color c = UIManager.getColor(key);
      return c != null ? c : fallback;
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
      final Entry entry = entryAtView(viewRow);
      final ModTagRow r = entry.row();
      final StringBuilder sb = new StringBuilder();
      if (!model.isUsable(r)) {
        sb.append("<b>Cannot be Common:</b> ").append(escape(model.whyNotUsable(r))).append("<br/>");
      }
      if (!r.isFromMsfragger()) {
        sb.append("In the field, but matches no modification of the MSFragger tab: kept as written while it is Common, "
            + "dropped when moved to Rare.<br/>");
      }
      final String tags = tags(entry);
      if (!tags.isEmpty()) {
        sb.append("As Common, Philosopher's list gets <code>").append(escape(tags)).append("</code><br/>");
      }
      final String elsewhere = r.isFromMsfragger() && model.isUsable(r)
          ? (common ? model.excludedSites(r) : model.includedSites(r)) : "";
      if (!elsewhere.isEmpty()) {
        sb.append("Its other sites, ").append(escape(elsewhere)).append(", are ").append(common ? "Rare" : "Common")
            .append(".<br/>");
      }
      sb.append("Double-click to move it to ").append(common ? "Rare" : "Common").append(".");
      if (splittable(entry)) {
        sb.append(" Split sites to move its sites one by one.");
      }
      sb.append("<br/><br/>");
      final int col = convertColumnIndexToModel(viewCol);
      sb.append("<b>").append(COLUMNS[col]).append("</b><br/>").append(columnHelp(col));
      return tooltip(sb.toString());
    }
  }

  /**
   * Drags the selected rows of a table to the other one: a drop on the other table moves them there. Nothing else can
   * be dropped, and a table takes no drop of its own rows.
   */
  private final class MoveHandler extends TransferHandler {

    private final SideTable table;

    MoveHandler(SideTable table) {
      this.table = table;
    }

    @Override
    public int getSourceActions(JComponent c) {
      return MOVE;
    }

    @Override
    protected Transferable createTransferable(JComponent c) {
      if (table.getSelectedRowCount() == 0) {
        return null;
      }
      dragSource = table;
      return new StringSelection(table.common ? "Common" : "Rare");
    }

    @Override
    public boolean canImport(TransferSupport support) {
      if (!support.isDrop() || dragSource == null || dragSource == table) {
        return false;
      }
      support.setShowDropLocation(false);
      support.setDropAction(MOVE);
      return true;
    }

    @Override
    public boolean importData(TransferSupport support) {
      if (!canImport(support)) {
        return false;
      }
      note = null;
      moveEntries(dragSource.selectedEntries(), table.common);
      return true;
    }

    @Override
    protected void exportDone(JComponent source, Transferable data, int action) {
      dragSource = null;
    }
  }

  private static String tooltip(String html) {
    return "<html><div style='width:420px'>" + html + "</div></html>";
  }

  private static String escape(String s) {
    return GlycanDefinitionsTablePanel.escape(s);
  }

  /** What a column holds, in HTML. */
  private static String columnHelp(int column) {
    switch (column) {
      case COL_MASS:
        return "The mass shift, as MSFragger's table holds it. Philosopher's list writes it to 4 decimals.";
      case COL_SITES:
        return "The sites of the modification in this list, as Philosopher's list names them: residues, and n and c "
            + "(lower case) for the peptide N- and C-terminus. A modification can be Common on some sites and Rare on "
            + "the others: Split sites shows it one row per site, so that each site moves on its own.";
      case COL_MSFRAGGER_SITES:
        return "The sites on the MSFragger tab: residues, n/c the peptide and [/] the protein termini, ^ any residue "
            + "there, * any residue.";
      case COL_FROM:
        return "Where the row comes from: a variable modification of the MSFragger tab, a mass offset, both (an offset "
            + "of a variable modification's mass), or a Common modification the field held that matches none of them.";
      default:
        return "";
    }
  }

  /** The help text: what the two lists are, how Philosopher reads them, and how the dialog is used. */
  static String helpHtml() {
    return "<h2>Common and Rare modifications</h2>"
        + "<p>With <b>Group FDR</b> set to <b>Modifications</b>, philosopher filter estimates the FDR separately for "
        + "three groups of PSMs, then puts them together:</p>"
        + "<ul>"
        + "<li>PSMs with no modification (fixed modifications aside);</li>"
        + "<li>PSMs whose modifications are all <b>Common</b>;</li>"
        + "<li>PSMs with any <b>Rare</b> modification.</li>"
        + "</ul>"
        + "<p>Rare modifications are usually fewer and less certain, so they get an FDR of their own rather than "
        + "borrow the confidence of the common ones.</p>"
        + "<h3>The list Philosopher reads</h3>"
        + "<p>OK writes the Common modifications as Philosopher reads them: <code>residue:mass</code> for each site, "
        + "separated by commas, <code>n</code> and <code>c</code> (lower case) for the peptide N- and C-terminus, the "
        + "mass to 4 decimals, e.g. <code>M:15.9949,n:42.0106</code>. A variable modification is Common on the sites "
        + "the list names it on, and Rare on any other.</p>"
        + "<p>A mass offset counts as a variable modification where MSFragger writes it on a residue or terminus: with "
        + "<b>Report mass shift as a variable mod</b> on the MSFragger tab. Where MSFragger leaves it as the PSM's "
        + "delta mass, it has no site, so only its mass counts: below -1.5 Da or above 3.5 Da, it is Common if it is "
        + "within 0.01 Da of the mass of any Common modification, and Rare if not. A delta mass from -1.5 to 3.5 Da "
        + "counts as no modification, since isotope errors give one too; a mass offset in that range, such as 0.984 "
        + "Da, counts only where MSFragger writes it on a residue or terminus.</p>"
        + "<h3>The rows</h3>"
        + "<p>One row per modification of the MSFragger tab, as the mod tag editor lists them: each enabled variable "
        + "modification with a mass, then each mass offset. A mass offset of a variable modification's mass is one row "
        + "with it. Fixed modifications are not listed. A Common modification the field held that matches nothing on "
        + "the MSFragger tab is a row of its own, kept as written while it is Common, dropped when moved to Rare.</p>"
        + "<p>When the dialog opens, a modification is Common on the sites the field's list names it on, within "
        + "0.01 Da, and Rare on its other sites.</p>"
        + "<h3>Splitting a modification's sites</h3>"
        + "<p>A modification can be Common on some of its sites and Rare on the others, e.g. oxidation Common on M "
        + "and Rare on W. The <b>Sites</b> column shows the sites a row has in its list: such a modification is a row "
        + "in each list. To move its sites one by one, select it and click <b>Split sites</b>: it shows one row per "
        + "site, in both lists, and each moves as any row does. <b>Join sites</b> puts its rows in each list "
        + "together again; the sites stay where they are. Finding by <b>On sites</b> (below) splits a modification "
        + "too, without Split sites: e.g. <code>M</code>, then <b>Matching to Common</b>, makes oxidation Common on M "
        + "only.</p>"
        + "<h3>Moving rows</h3>"
        + "<ul>"
        + "<li><b>Double-click</b> a row to move it to the other list.</li>"
        + "<li><b>Select</b> rows by click, Shift+click or Ctrl+click, by a drag from an unselected row over the "
        + "others, or Ctrl+A for every row of a list. The selected rows are highlighted in both lists. Then press on "
        + "one of them and <b>drag</b> them to the other list, press <b>Space</b>, or click the arrow between the "
        + "lists.</li>"
        + "<li><b>Select all</b> and <b>Select none</b> select every row of both lists, or none. <b>Swap selected</b> "
        + "moves the selected rows of both lists, each to the other one: with Select all, Common and Rare change "
        + "places.</li>"
        + "<li><b>Find rows</b> by their sites, their mass, or both: type residues in <b>On sites</b> (e.g. "
        + "<code>STY</code>; <code>n</code> and <code>c</code> for the termini), and pick <b>between</b>, <b>at "
        + "least</b> or <b>at most</b> under <b>Mass (Da)</b>. The rows found are highlighted in both lists; "
        + "<b>Matching to Common</b> and <b>Matching to Rare</b> move them all, and with On sites only the sites typed: "
        + "a modification's other sites stay where they are. For example, to make the mass offsets above 100 Da Rare: "
        + "Mass at least 100, then Matching to Rare.</li>"
        + "<li>Click a column header to sort a list by it.</li>"
        + "</ul>"
        + "<p>A <b>grey</b> row has no residue or peptide terminus for Philosopher to match, and stays Rare.</p>"
        + "<h3>Saving</h3>"
        + "<p>The bottom of the window shows the Common list the field holds now and the new one. <b>OK</b> writes "
        + "the new one into the field; <b>Cancel</b> (or Escape) leaves the field as it was. The workflow saves the "
        + "field as usual.</p>";
  }
}
