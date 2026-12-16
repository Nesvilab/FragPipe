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
import java.awt.EventQueue;
import java.awt.Font;
import java.awt.Point;
import java.awt.Window;
import java.awt.event.ActionEvent;
import java.awt.event.KeyEvent;
import java.awt.event.MouseAdapter;
import java.awt.event.MouseEvent;
import java.awt.event.WindowAdapter;
import java.awt.event.WindowEvent;
import java.io.IOException;
import java.nio.file.NoSuchFileException;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.function.Supplier;
import java.util.stream.Collectors;
import java.util.stream.IntStream;
import java.util.stream.Stream;
import javax.swing.AbstractAction;
import javax.swing.JButton;
import javax.swing.JCheckBox;
import javax.swing.JComponent;
import javax.swing.JDialog;
import javax.swing.JFileChooser;
import javax.swing.JLabel;
import javax.swing.JMenu;
import javax.swing.JMenuItem;
import javax.swing.JOptionPane;
import javax.swing.JPanel;
import javax.swing.JPopupMenu;
import javax.swing.JScrollPane;
import javax.swing.JSpinner;
import javax.swing.JTable;
import javax.swing.JTextField;
import javax.swing.KeyStroke;
import javax.swing.ListSelectionModel;
import javax.swing.SpinnerNumberModel;
import javax.swing.SwingConstants;
import javax.swing.SwingUtilities;
import javax.swing.UIManager;
import javax.swing.table.AbstractTableModel;
import javax.swing.table.DefaultTableCellRenderer;
import javax.swing.table.JTableHeader;
import javax.swing.table.TableCellRenderer;
import net.miginfocom.layout.CC;
import net.miginfocom.swing.MigLayout;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.ModsTableModel;
import org.nesvilab.fragpipe.cmd.ToolingUtils;
import org.nesvilab.fragpipe.tabs.TabWorkflow;
import org.nesvilab.fragpipe.theme.FragPipeTheme;
import org.nesvilab.fragpipe.tools.fragger.CommonMods;
import org.nesvilab.fragpipe.tools.fragger.CommonMods.VarAction;
import org.nesvilab.fragpipe.tools.fragger.CommonMods.VarMod;
import org.nesvilab.fragpipe.tools.fragger.CommonMods.VarPlan;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.Severity;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModSyntax;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsFile;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.Field;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.MsfraggerMod;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.Problem;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.Row;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.Suggestion;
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
 * The custom modifications editor: the entries of a custom modifications field ({@link CustomModsModel}) in a table,
 * one row each, every cell editable: name, sites, composition, loss composition and mass. Rows are added empty, as
 * copies, or from the MSFragger tab's variable modifications and mass offsets, which come with their sites and mass;
 * a composition typed fills in the mass. The chemoproteomics probes FragPipe ships ({@link
 * CustomModsFile#chemoproteomics()}) are added in full, one from a menu, or several ticked in a checklist
 * ({@link CustomModsPickDialog}). Each cell FragCast would refuse, or likely not take as meant, is highlighted, with
 * the reason in its tooltip. Each row has an Active box: OK writes the active rows into the field, and an inactive one
 * stays in the table, unchecked; OK keeps the rows in FragPipe's cache ({@link Memory}), and the window brings the
 * inactive ones back the next time it opens. The active rows are tinted; the buttons act on the selected
 * rows, several at once. The window shows the field's text OK gives. The rows are saved to a file and loaded from one
 * ({@link CustomModsFile}), the ones to load ticked in the same checklist, to keep them for other runs, and added to
 * the MSFragger tab's variable modifications, so that a file loaded sets both.
 */
public class CustomModsEditorDialog extends JDialog {

  private static final Logger log = LoggerFactory.getLogger(CustomModsEditorDialog.class);

  /** The rows the table shows where the screen has the room. */
  static final int VISIBLE_ROWS = 8;
  /** The table's width, in digits, where the screen has the room: its columns share it. */
  static final int TABLE_CHARS = 130;
  /** The column of the boxes that say which rows OK writes into the field. */
  static final int COL_ACTIVE = 0;
  /** The read-only column: the entry the row writes. */
  static final int COL_ENTRY = 6;
  private static final String[] COLUMNS = {"Active", "Name", "Sites", "Composition", "Loss composition",
      "Mass (Da)", "Entry"};
  private static final int[] COLUMN_WIDTHS = {50, 120, 70, 200, 120, 95, 270};
  /** The tint of an active row: the field gets its entry. */
  static final Color ACTIVE_BACKGROUND = new Color(0xE6F4EA);
  /** The most modifications of one kind the Add from MSFragger tab menu lists, one item each. */
  static final int MENU_ITEMS = 25;
  public static final String HELP_TITLE = "Custom modifications help";
  /** The file Load and Save last used: their file choosers start in its folder. */
  static final String PROP_FILECHOOSER_LAST_PATH = "custom-mods.filechooser.path";
  /** The most occurrences of one variable modification on a peptide MSFragger takes. */
  static final int MAX_OCCURRENCES = 7;
  static final String ADD_TO_MSFRAGGER_TITLE = "Add to MSFragger tab";
  static final String CHEMOPROTEOMICS_BUTTON = "Add chemoproteomics mod ▾";
  static final String CHOOSE_SEVERAL = "Choose several...";
  static final String CHOOSE_SEVERAL_TITLE = "Add chemoproteomics mods";
  static final String LOAD_TITLE = "Load custom modifications";
  /** The start of the key of FragPipe's runtime cache that keeps the rows of a field between openings. */
  static final String PROP_ROWS = "custom-mods.rows.";

  private final CustomModsModel model;
  private final Field field;
  /** The MSFragger tab's modifications, as the menu offers them when it opens. */
  private final Supplier<List<Suggestion>> suggestions;
  /** The MSFragger tab's variable modifications table, which Add to MSFragger tab writes; null without the tab. */
  private final Supplier<ModsTableModel> varMods;
  /** Where the rows are kept between openings, so that the inactive ones come back. */
  private final Memory memory;
  /** The rows as they opened ({@link CustomModsModel#table}): Cancel asks before it drops a change from them. */
  private final String startTable;
  private final RowsModel rowsModel = new RowsModel();
  private final RowsTable table;
  private final JTextField uiNew = new JTextField();
  /** The totals, and what the last action did. */
  private final JLabel status = GlycanEditorUi.status("");
  /** What the last action did, shown after the totals until the next change; null for nothing. */
  private String note;
  private List<Problem> problems = List.of();
  /** The value OK gives; null until then. */
  private String result;
  /**
   * The chemoproteomics probes the menu lists; null for the ones FragPipe ships
   * ({@link CustomModsFile#chemoproteomics()}).
   */
  private Path chemoproteomicsFile;
  /** Opens the checklist of a file's modifications: {@link CustomModsPickDialog#pick}, unless a test set another. */
  private Picker picker = CustomModsPickDialog::pick;

  /**
   * Where the editor keeps the rows of a field between openings ({@link CustomModsModel#table}): OK puts them there
   * while some are inactive, and removes them when none is; the window opens on the field and the inactive rows kept
   * ({@link CustomModsModel#read(String, String)}). The field holds only the active ones.
   */
  interface Memory {

    /** The rows kept for {@code field}; null for none. */
    String get(Field field);

    /** Keeps {@code table} for {@code field}; null to keep nothing. */
    void set(Field field, String table);
  }

  /**
   * FragPipe's runtime cache, which FragPipe saves when it closes, so that the rows are kept on this computer, for any
   * workflow. Where FragPipe has not set the cache up, as in tests, nothing is kept.
   */
  static final Memory FRAGPIPE_MEMORY = new Memory() {
    @Override
    public String get(Field field) {
      try {
        return Fragpipe.propsVarGet(PROP_ROWS + field.name().toLowerCase(Locale.ROOT));
      } catch (IllegalStateException ex) {
        log.debug("No runtime cache to read the custom modifications kept from", ex);
        return null;
      }
    }

    @Override
    public void set(Field field, String table) {
      try {
        Fragpipe.propsVarSet(PROP_ROWS + field.name().toLowerCase(Locale.ROOT), table);
      } catch (IllegalStateException ex) {
        log.debug("No runtime cache to keep the custom modifications in", ex);
      }
    }
  };

  /** What opens the checklist of a file's modifications: {@link CustomModsPickDialog#pick}'s parameters. */
  interface Picker {

    CustomModsPickDialog.Choice pick(Component parent, String title, String source, List<Row> mods,
        CustomModsModel editor, boolean includeAll);
  }

  /**
   * Edit the custom modifications of {@code field}.
   *
   * @param value the field's value, which the rows start with
   * @param suggestions the MSFragger tab's modifications, which the Add from MSFragger tab menu lists
   * @param varMods the MSFragger tab's variable modifications table, which Add to MSFragger tab writes at once; it
   *     gives null without the tab
   * @return the new value, or null if the dialog was cancelled
   */
  public static String edit(Component parent, Field field, String value, Supplier<List<Suggestion>> suggestions,
      Supplier<ModsTableModel> varMods) {
    final Window owner = parent == null ? null
        : parent instanceof Window ? (Window) parent : SwingUtilities.getWindowAncestor(parent);
    final CustomModsEditorDialog d = new CustomModsEditorDialog(owner, field, value, suggestions, varMods);
    d.setVisible(true);
    return d.result;
  }

  CustomModsEditorDialog(Window owner, Field field, String value, Supplier<List<Suggestion>> suggestions,
      Supplier<ModsTableModel> varMods) {
    this(owner, field, value, suggestions, varMods, FRAGPIPE_MEMORY);
  }

  /** The editor of the field's {@code value} and the inactive rows {@code memory} kept. */
  CustomModsEditorDialog(Window owner, Field field, String value, Supplier<List<Suggestion>> suggestions,
      Supplier<ModsTableModel> varMods, Memory memory) {
    super(owner, title(field), ModalityType.APPLICATION_MODAL);
    this.field = field;
    this.model = new CustomModsModel(field);
    this.suggestions = suggestions == null ? List::of : suggestions;
    this.varMods = varMods == null ? () -> null : varMods;
    this.memory = memory;
    final int kept = model.read(value == null ? "" : value.trim(), memory.get(field));
    this.startTable = model.table();
    if (kept > 0) {
      note = kept + (kept == 1 ? " inactive row is" : " inactive rows are") + " back from the last time: tick Active "
          + "to use " + (kept == 1 ? "it." : "them.");
    }
    table = new RowsTable();
    init();
    refresh();
    pack();
    setLocationRelativeTo(getOwner());
  }

  /** The window's title: "Custom modifications for" the field's place. */
  static String title(Field field) {
    return "Custom modifications for " + field.place;
  }

  /** The table's column of {@code field}, a column of {@link CustomModsModel}, {@code COL_NAME} to {@code COL_MASS}. */
  static int column(int field) {
    return field + 1;
  }

  /** The column of {@link CustomModsModel} of the table's column {@code column}, one of a modification's cells. */
  static int field(int column) {
    return column - 1;
  }

  /** Whether the table's column {@code column} is one of a modification's cells, which {@link Problem}s are of. */
  static boolean isField(int column) {
    return column != COL_ACTIVE && column != COL_ENTRY;
  }

  CustomModsModel getModel() {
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

  /** The status line's text: the totals, and what the last action did. */
  String getStatusText() {
    return status.getText();
  }

  void setPicker(Picker picker) {
    this.picker = picker;
  }

  /**
   * One surface in the page insets (GUI-LAYOUT.md, section 1, Dialogs): the explanation and the help button, the
   * toolbar, the table, which takes the room the window has, a hint on editing, the field's text OK gives, the totals,
   * then OK and Cancel at the right. The table shows {@value #VISIBLE_ROWS} rows where the screen has the room; on a
   * smaller screen it gives up rows so that the window fits the work area.
   */
  private void init() {
    setIconImages(ToolingUtils.loadIcon());

    final Note intro = new Note("Each row is a modification outside UniMod: " + field.usedBy + ". Give its name, the "
        + "sites it is on, its elemental composition, which FragCast's models see, and its mass, which m/z is computed "
        + "with; a composition fills in the mass. OK writes the active rows into the field as FragCast reads them, "
        + "e.g. <b>Man5@N,C(46)H(76)N(2)O(35),,1216.42286</b>.",
        "Each row is a modification outside UniMod: " + field.usedBy + ".\nGive its name, the sites it is on, its "
            + "elemental composition, which FragCast's models see, and its mass, which m/z is computed with.\nTyping a "
            + "composition fills in the mass. OK writes the active rows (Active ticked) into the field as FragCast "
            + "reads them, e.g.\nMan5@N,C(46)H(76)N(2)O(35),,1216.42286.\nClick ? for the format and how FragCast uses "
            + "each part.");
    final JButton help = GlycanEditorUi.helpButton("The format of each part, and how FragCast uses it", HELP_TITLE,
        helpHtml(field));

    final JButton addRow = button("Add row", "Add an empty row below the selected rows (or at the end)",
        this::addRow);
    final JButton duplicate = button("Duplicate", "Copy the selected rows, e.g. to give a modification other sites "
        + "under another name", this::duplicateRows);
    final JButton remove = button("Remove", "Remove the selected rows (Delete)", this::removeRows);
    final JButton moveUp = button("Move up", "Move each selected row up one place", () -> moveRows(-1));
    final JButton moveDown = button("Move down", "Move each selected row down one place", () -> moveRows(1));
    final JButton activate = button("Activate", "Make the selected rows (or every row, with none selected) active: "
        + "OK writes them into the field.\nSpace toggles the selected rows; ticking the box of one of several "
        + "selected rows ticks them all.", () -> setActive(true));
    final JButton deactivate = button("Deactivate", "Make the selected rows (or every row, with none selected) "
        + "inactive: OK leaves them out of the field, and their problems do not hold OK back.\nThey stay in the "
        + "table, and come back the next time the window opens.", () -> setActive(false));
    final JButton fromMsfragger = new JButton("Add from MSFragger tab ▾");
    fromMsfragger.setToolTipText(SwingUtils.makeHtml("Add a row for a variable modification or mass offset of the "
        + "MSFragger tab, with its sites and mass: then type its composition.\nThe ones FragCast finds in UniMod, "
        + "which need no row, are in a menu of their own."));
    fromMsfragger.addActionListener(e -> {
      stopEditing();
      final JPopupMenu menu = msfraggerMenu();
      menu.show(fromMsfragger, 0, fromMsfragger.getHeight());
    });
    final JButton fromChemoproteomics = new JButton(CHEMOPROTEOMICS_BUTTON);
    fromChemoproteomics.setToolTipText(SwingUtils.makeHtml("Add a chemoproteomics probe FragPipe ships, defined in "
        + "full: sites, composition and mass.\nChoose several... at the bottom of the menu lists them with a box each, "
        + "to add several at once.\nThe list is " + CustomModsFile.CHEMOPROTEOMICS_PATH + " in FragPipe's folder."));
    fromChemoproteomics.addActionListener(e -> {
      stopEditing();
      final JPopupMenu menu = chemoproteomicsMenu();
      menu.show(fromChemoproteomics, 0, fromChemoproteomics.getHeight());
    });
    final JButton massFromComposition = button("Mass from composition", "Set the mass of the selected rows (or of "
        + "every row, with none selected) to the monoisotopic mass of its composition", this::massFromComposition);
    final JButton toMsfragger = button("Add to MSFragger tab...", "Add the selected rows (or every active row, with "
        + "none selected) to the MSFragger tab's variable modifications, one per mass, with their sites.\nShows where "
        + "each goes first. The tab changes at once: Cancel here does not undo it.", this::addToMsfragger);
    final JButton load = button("Load...", "Load custom modifications saved with Save...: tick the ones to add "
        + "to the rows, or to replace the rows with", this::load);
    final JButton save = button("Save...", "Save the rows, active or not, to a text file, one modification per line, "
        + "to use them in other workflows and runs (Load...)", this::save);

    final FormGroup tools = new FormGroup(1);
    tools.row(activate, deactivate, addRow, duplicate, remove, moveUp, moveDown, massFromComposition);
    tools.gapBefore(addRow, "para");
    tools.gapBefore(massFromComposition, "para");
    tools.row(fromMsfragger, fromChemoproteomics, toMsfragger, load, save);
    tools.gapBefore(load, "para");

    // the table: as many rows as fit, the columns sharing the width
    table.setPreferredScrollableViewportSize(new Dimension(Math.max(table.getPreferredSize().width,
        Dialogs.width(table, TABLE_CHARS)), VISIBLE_ROWS * table.getRowHeight()));
    final JScrollPane scroll = WorkArea.capScroll(new JScrollPane(table));

    final Note hint = new Note("Tick Active to write a row into the field (green rows). Double-click a cell, or "
        + "select it and type, to change it. A red or yellow cell has a problem: hover over it for what. Right-click "
        + "rows for more.",
        "Tick a row's Active box to write it into the field: active rows are green. Select several rows (Ctrl- or "
            + "Shift-click) for the buttons to act on them all; Space toggles them.\nDouble-click a cell, or select it "
            + "and start typing, to change it; Enter or a click elsewhere keeps the change, Escape drops it.\nA red "
            + "cell is one FragCast would refuse, a yellow one one it would take but likely not as meant: hover over "
            + "it for why.\nRight-click rows to compute their mass from the composition, copy or remove them.");

    // the field's text OK gives
    uiNew.setEditable(false);
    FieldWidth.set(uiNew, FieldWidth.FILL);
    uiNew.putClientProperty(FlatClientProperties.PLACEHOLDER_TEXT, "empty: no active custom modifications");
    uiNew.setToolTipText("The custom modifications OK writes into the field: the active rows above");
    final JLabel lblNew = new JLabel("New field");
    lblNew.setLabelFor(uiNew);
    final FormGroup texts = new FormGroup(1);
    texts.row(FormGroup.label(lblNew), uiNew);

    // the extra width and height go to the table; the notes and the totals follow the width the table gives
    final JPanel body = new JPanel(new MigLayout("insets 0, fill, wrap 1, hidemode 3", "[grow, fill]",
        "[]unrel[]rel[grow, fill]rel[]unrel[]rel[]"));
    body.setOpaque(false);
    body.add(MassOffsetsEditorDialog.noteAndButton(intro, help));
    body.add(tools);
    body.add(scroll, new CC().grow().push());
    body.add(hint, new CC().width("0:pref:"));
    body.add(texts);
    body.add(status, new CC().width("0:pref:"));

    final JButton ok = new JButton("OK");
    ok.setToolTipText("Write the new custom modifications into the field");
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
      if (stopEditing()) {
        note = null;
        action.run();
      }
    });
    return b;
  }

  /**
   * The menu of the MSFragger tab's modifications, as it is now: first the ones FragCast finds in no UniMod entry,
   * which need a row, with Add all at the top when there are several; then, in a submenu, the ones it does find. A
   * modification of a mass a row already has is greyed out, saying which.
   */
  JPopupMenu msfraggerMenu() {
    final JPopupMenu menu = new JPopupMenu();
    final List<Suggestion> all = suggestions.get();
    if (all.isEmpty()) {
      menu.add(disabled("The MSFragger tab has no variable modification or mass offset with a mass enabled."));
      return menu;
    }
    final List<Suggestion> needed = new ArrayList<>();
    final List<Suggestion> known = new ArrayList<>();
    for (Suggestion s : all) {
      (s.inUnimod() ? known : needed).add(s);
    }
    final List<Suggestion> missing = needed.stream().filter(s -> model.rowOfMass(s.mass()) == null).toList();
    if (needed.isEmpty()) {
      menu.add(disabled("FragCast finds every modification of the MSFragger tab in UniMod: none needs a row."));
    } else {
      menu.add(disabled("Not in UniMod: FragCast needs their compositions"));
      if (missing.size() > 1) {
        final JMenuItem addAll = new JMenuItem("Add all " + missing.size() + " not defined yet");
        addAll.addActionListener(e -> addSuggestions(missing));
        menu.add(addAll);
      }
      for (int i = 0; i < needed.size() && i < MENU_ITEMS; i++) {
        menu.add(suggestionItem(needed.get(i)));
      }
      if (needed.size() > MENU_ITEMS) {
        menu.add(disabled("... and " + (needed.size() - MENU_ITEMS) + " more"
            + (missing.size() > 1 ? ", which Add all adds too" : "")));
      }
    }
    if (!known.isEmpty()) {
      menu.addSeparator();
      final JMenu sub = new JMenu("In UniMod: FragCast knows their compositions");
      sub.setToolTipText(SwingUtils.makeHtml("FragCast takes the composition of these from UniMod, so they need no "
          + "row.\nAdd one only to give it another composition."));
      for (int i = 0; i < known.size() && i < MENU_ITEMS; i++) {
        sub.add(suggestionItem(known.get(i)));
      }
      if (known.size() > MENU_ITEMS) {
        sub.add(disabled("... and " + (known.size() - MENU_ITEMS) + " more"));
      }
      menu.add(sub);
    }
    return menu;
  }

  private JMenuItem suggestionItem(Suggestion s) {
    final Row defined = model.rowOfMass(s.mass());
    final String text = s.massText() + " Da on " + s.sites() + (s.inUnimod() ? " (" + s.unimodName() + ")" : "")
        + (defined == null ? "" : ": " + rowHasMass(defined));
    final JMenuItem item = new JMenuItem(text);
    item.setEnabled(defined == null);
    item.addActionListener(e -> addSuggestions(List.of(s)));
    return item;
  }

  /** "row N has its mass", for a menu item of the mass of {@code r}, saying when the row is inactive. */
  private String rowHasMass(Row r) {
    return "row " + (model.rows().indexOf(r) + 1) + " has its mass" + (r.isActive() ? "" : " (inactive)");
  }

  private static JMenuItem disabled(String text) {
    final JMenuItem item = new JMenuItem(text);
    item.setEnabled(false);
    return item;
  }

  /** A greyed-out item, {@code tooltip} in its tooltip. */
  private static JMenuItem disabled(String text, String tooltip) {
    final JMenuItem item = disabled(text);
    item.setToolTipText(tooltip);
    return item;
  }

  /** Adds a row for each of {@code added} at the end, selects them, and edits the composition of a single one. */
  void addSuggestions(List<Suggestion> added) {
    if (!stopEditing() || added.isEmpty()) {
      return;
    }
    final int first = model.rows().size();
    for (Suggestion s : added) {
      model.rows().add(CustomModsModel.row(s));
    }
    note = "Added " + added.size() + (added.size() == 1 ? " row" : " rows") + " from the MSFragger tab: type "
        + (added.size() == 1 ? "its composition" : "their compositions") + ".";
    rowsModel.fireTableRowsInserted(first, model.rows().size() - 1);
    selectRows(first, model.rows().size() - 1);
    if (added.size() == 1) {
      editCell(first, column(CustomModsModel.COL_COMPOSITION));
    }
  }

  /** The chemoproteomics probes the menu lists: the file FragPipe ships, unless a test set another. */
  Path chemoproteomicsFile() {
    return chemoproteomicsFile != null ? chemoproteomicsFile : CustomModsFile.chemoproteomics();
  }

  void setChemoproteomicsFile(Path file) {
    chemoproteomicsFile = file;
  }

  /**
   * The menu of the chemoproteomics probes FragPipe ships, read when it opens: one item each, its entry in its
   * tooltip; one of a mass a row already has is greyed out, saying which. Choose several... at the bottom opens them in
   * a checklist. A file that is missing, cannot be read, or holds none, is said in a greyed-out item, its path in the
   * item's tooltip.
   */
  JPopupMenu chemoproteomicsMenu() {
    final JPopupMenu menu = new JPopupMenu();
    final Path file;
    try {
      file = chemoproteomicsFile();
    } catch (RuntimeException ex) {
      log.warn("Could not locate the chemoproteomics probes", ex);
      menu.add(disabled("Could not locate FragPipe's " + CustomModsFile.CHEMOPROTEOMICS_PATH + ": " + ex.getMessage()));
      return menu;
    }
    final String source = String.valueOf(file.getFileName());
    final List<Row> mods;
    try {
      mods = CustomModsFile.readRows(file);
    } catch (NoSuchFileException ex) {
      log.warn("The chemoproteomics probes are missing: {}", file);
      menu.add(disabled("The chemoproteomics probes are missing: FragPipe's folder has no " + source + " in "
          + "resources/" + CustomModsFile.BUNDLED_DIR + ".", file.toString()));
      return menu;
    } catch (IOException | RuntimeException ex) {
      log.warn("Could not read the chemoproteomics probes in {}", file, ex);
      menu.add(disabled("Could not read " + source + ": " + ex.getMessage(), file.toString()));
      return menu;
    }
    if (mods.isEmpty()) {
      menu.add(disabled("No custom modifications in " + source + ".", file.toString()));
      return menu;
    }
    for (Row r : mods) {
      final Row defined = model.rowOfMass(r.massValue() == null ? Double.NaN : r.massValue());
      final JMenuItem item = new JMenuItem(r.name() + " on " + r.sites() + ", " + r.mass() + " Da"
          + (defined == null ? "" : ": " + rowHasMass(defined)));
      item.setToolTipText(r.entry());
      item.setEnabled(defined == null);
      item.addActionListener(e -> {
        if (stopEditing()) {
          addRows(List.of(r), source, false);
        }
      });
      menu.add(item);
    }
    menu.addSeparator();
    final JMenuItem several = new JMenuItem(CHOOSE_SEVERAL);
    several.setToolTipText("Tick several of them in a list, to add them at once or to replace the rows with them");
    several.addActionListener(e -> chooseSeveral(mods, source));
    menu.add(several);
    return menu;
  }

  /**
   * Opens the chemoproteomics probes in the checklist, none ticked, and puts the ones ticked after the rows, or in
   * their place.
   */
  private void chooseSeveral(List<Row> mods, String source) {
    if (!stopEditing()) {
      return;
    }
    final CustomModsPickDialog.Choice choice = picker.pick(this, CHOOSE_SEVERAL_TITLE, source, mods, model, false);
    if (choice != null) {
      addRows(choice.rows(), source, choice.replace());
    }
  }

  /** The totals, the problems, the new value and what the last action did. */
  private void refresh() {
    problems = model.problems();
    final String value = model.value();
    if (!value.equals(uiNew.getText())) {
      uiNew.setText(value);
      uiNew.setCaretPosition(0);
    }
    final long mods = model.rows().stream().filter(r -> !r.isBlank()).count();
    final long active = model.rows().stream().filter(r -> !r.isBlank() && r.isActive()).count();
    final long errors = problems.stream().filter(p -> p.severity() == Severity.ERROR).count();
    final long warnings = problems.stream().filter(p -> p.severity() == Severity.WARNING).count();
    final List<String> parts = new ArrayList<>();
    parts.add(mods == 0 ? "No custom modifications."
        : active == mods ? mods + (mods == 1 ? " modification, active." : " modifications, all active.")
        : active + " of " + mods + " modifications active: OK leaves the other " + (mods - active) + " out of the "
            + "field.");
    if (errors + warnings > 0) {
      final List<String> counts = new ArrayList<>();
      if (errors > 0) {
        counts.add(errors + (errors == 1 ? " error" : " errors") + " (red, to fix before OK)");
      }
      if (warnings > 0) {
        counts.add(warnings + (warnings == 1 ? " warning" : " warnings") + " (yellow)");
      }
      parts.add(String.join(", ", counts) + ": hover over a highlighted cell for what is wrong.");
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

  private void selectRows(int first, int last) {
    if (first < 0 || last < first || last >= table.getRowCount()) {
      return;
    }
    table.setRowSelectionInterval(first, last);
    table.scrollRectToVisible(table.getCellRect(last, 0, true));
    table.scrollRectToVisible(table.getCellRect(first, 0, true));
  }

  /** Selects the rows {@code rows}, and only them, which need not be together, and scrolls to them. */
  private void selectRows(List<Integer> rows) {
    table.clearSelection();
    final List<Integer> sorted = rows.stream().filter(i -> i >= 0 && i < table.getRowCount()).sorted().toList();
    if (sorted.isEmpty()) {
      return;
    }
    for (int i : sorted) {
      table.addRowSelectionInterval(i, i);
    }
    table.scrollRectToVisible(table.getCellRect(sorted.get(sorted.size() - 1), 0, true));
    table.scrollRectToVisible(table.getCellRect(sorted.get(0), 0, true));
  }

  private void editCell(int row, int column) {
    table.requestFocusInWindow();
    if (table.editCellAt(row, column)) {
      final Component editor = table.getEditorComponent();
      if (editor != null) {
        editor.requestFocusInWindow();
      }
    }
  }

  void addRow() {
    final int index = table.getSelectedRowCount() > 0 ? table.getSelectionModel().getMaxSelectionIndex() + 1
        : model.rows().size();
    model.rows().add(index, new Row());
    rowsModel.fireTableRowsInserted(index, index);
    selectRows(index, index);
    editCell(index, column(CustomModsModel.COL_NAME));
  }

  private void duplicateRows() {
    final int[] rows = table.getSelectedRows();
    if (rows.length == 0) {
      note = "Select the rows to copy first.";
      refresh();
      return;
    }
    final int insertAt = rows[rows.length - 1] + 1;
    final List<Row> copies = new ArrayList<>();
    for (int r : rows) {
      copies.add(model.rows().get(r).copy());
    }
    model.rows().addAll(insertAt, copies);
    note = "Copied " + rows.length + (rows.length == 1 ? " row" : " rows") + ": give the copies other sites, or "
        + "another name.";
    rowsModel.fireTableRowsInserted(insertAt, insertAt + rows.length - 1);
    selectRows(insertAt, insertAt + rows.length - 1);
  }

  void removeRows() {
    final int[] rows = table.getSelectedRows();
    if (rows.length == 0) {
      return;
    }
    for (int i = rows.length - 1; i >= 0; i--) {
      model.rows().remove(rows[i]);
    }
    note = "Removed " + rows.length + (rows.length == 1 ? " row." : " rows.");
    rowsModel.fireTableDataChanged();
    if (!model.rows().isEmpty()) {
      final int next = Math.min(rows[0], model.rows().size() - 1);
      selectRows(next, next);
    }
  }

  /**
   * Moves each selected row one place up ({@code by} -1) or down (1), past the row beside it that is not selected, so
   * that rows apart stay apart; rows held at the top or bottom by the edge, or by selected rows held there, stay.
   */
  void moveRows(int by) {
    final int n = model.rows().size();
    final boolean[] selected = new boolean[n];
    for (int r : table.getSelectedRows()) {
      selected[r] = true;
    }
    boolean moved = false;
    for (int k = 0; k < n; k++) {
      final int i = by < 0 ? k : n - 1 - k;
      final int to = i + (by < 0 ? -1 : 1);
      if (selected[i] && to >= 0 && to < n && !selected[to]) {
        Collections.swap(model.rows(), i, to);
        selected[i] = false;
        selected[to] = true;
        moved = true;
      }
    }
    if (!moved) {
      return;
    }
    final List<Integer> now = new ArrayList<>();
    for (int i = 0; i < n; i++) {
      if (selected[i]) {
        now.add(i);
      }
    }
    rowsModel.fireTableDataChanged();
    selectRows(now);
  }

  /** Makes the selected rows, or every row with none selected, active ({@code on}) or inactive. */
  void setActive(boolean on) {
    final List<Integer> rows = selectedOrAll();
    int changed = 0;
    for (int i : rows) {
      final Row r = model.rows().get(i);
      if (r.isActive() != on) {
        r.setActive(on);
        changed++;
      }
    }
    note = rows.isEmpty() ? "There are no rows."
        : changed == 0 ? (rows.size() == 1 ? "The row is " : "The rows are ") + (on ? "active" : "inactive")
            + " already."
        : "Made " + changed + (changed == 1 ? " row " : " rows ") + (on ? "active." : "inactive.");
    if (rows.isEmpty()) {
      refresh();
    } else {
      // updated, not changed, so that the selection stays
      rowsModel.fireTableRowsUpdated(rows.get(0), rows.get(rows.size() - 1));
    }
  }

  /** Toggles the selected rows: makes them all active if one of them is inactive, else all inactive. */
  void toggleActive() {
    final int[] rows = table.getSelectedRows();
    if (rows.length > 0) {
      setActive(Arrays.stream(rows).anyMatch(i -> !model.rows().get(i).isActive()));
    }
  }

  /** Sets the mass of the selected rows, or of all with none selected, to their composition's. */
  void massFromComposition() {
    final int[] selected = table.getSelectedRows();
    final List<Row> rows = new ArrayList<>();
    if (selected.length == 0) {
      rows.addAll(model.rows());
    } else {
      for (int r : selected) {
        rows.add(model.rows().get(r));
      }
    }
    int set = 0;
    int without = 0;
    for (Row r : rows) {
      if (r.isBlank()) {
        continue;
      }
      if (model.massFromComposition(r)) {
        set++;
      } else {
        without++;
      }
    }
    note = "Set " + set + (set == 1 ? " mass" : " masses") + " from the composition."
        + (without == 0 ? "" : " " + without + (without == 1 ? " row has" : " rows have") + " no composition with a "
        + "known mass, so " + (without == 1 ? "its mass is" : "their masses are") + " as they were.");
    rowsModel.fireTableRowsUpdated(0, Math.max(0, model.rows().size() - 1));
  }

  /** The indexes of the selected rows, or of every row with none selected. */
  private List<Integer> selectedOrAll() {
    final int[] selected = table.getSelectedRows();
    return selected.length > 0 ? Arrays.stream(selected).boxed().toList()
        : IntStream.range(0, model.rows().size()).boxed().toList();
  }

  /** The indexes of the selected rows, or of every active row with none selected. */
  private List<Integer> selectedOrActive() {
    final int[] selected = table.getSelectedRows();
    return selected.length > 0 ? Arrays.stream(selected).boxed().toList()
        : IntStream.range(0, model.rows().size()).filter(i -> model.rows().get(i).isActive()).boxed().toList();
  }

  private static FileNameEndingFilter fileFilter() {
    return new FileNameEndingFilter("Custom modifications (." + CustomModsFile.EXTENSION + ")",
        CustomModsFile.EXTENSION);
  }

  /** Asks for a file Save wrote, and loads it ({@link #load(Path)}). */
  private void load() {
    final String loc = Fragpipe.propsVarGet(PROP_FILECHOOSER_LAST_PATH);
    final JFileChooser fc = FileChooserUtils.builder(LOAD_TITLE).approveButton("Load")
        .mode(FileChooserUtils.FcMode.FILES_ONLY).acceptAll(true).multi(false)
        .filters(Collections.singletonList(fileFilter())).paths(Stream.of(loc)).create();
    if (fc.showOpenDialog(this) != JFileChooser.APPROVE_OPTION) {
      return;
    }
    final Path path = fc.getSelectedFile().toPath();
    Fragpipe.propsVarSet(PROP_FILECHOOSER_LAST_PATH, path.toString());
    load(path);
  }

  /**
   * Loads the file {@code path}: its modifications in the checklist, all ticked, to put the ones ticked after the rows,
   * or in their place.
   */
  void load(Path path) {
    final String value;
    try {
      value = CustomModsFile.read(path);
    } catch (IOException ex) {
      log.error("Could not read custom modifications from {}", path, ex);
      SwingUtils.showErrorDialog(this, "Could not read " + escape(path.toString()) + ":\n"
          + escape(String.valueOf(ex.getMessage())), LOAD_TITLE);
      return;
    }
    final String name = path.getFileName().toString();
    final List<Row> mods = CustomModsModel.rowsOf(value);
    if (mods.isEmpty()) {
      SwingUtils.showInfoDialog(this, "No custom modifications in " + escape(name) + ".", LOAD_TITLE);
      return;
    }
    final CustomModsPickDialog.Choice choice = picker.pick(this, LOAD_TITLE, name, mods, model, true);
    if (choice != null) {
      addRows(choice.rows(), name, choice.replace());
    }
  }

  /**
   * Puts copies of {@code mods}, from the file {@code from}, active, in place of the rows, or after them, the ones a
   * row already has as written left out, and selects them. A row that has one as written but is inactive is made
   * active, and selected too. An entry {@code mods} repeats is put once. Rows that are all blank, such as one Add row
   * left empty, go as well: there is nothing in them to keep.
   */
  void addRows(List<Row> mods, String from, boolean replace) {
    if (replace || model.rows().stream().allMatch(Row::isBlank)) {
      model.rows().clear();
    }
    final Map<String, Integer> rowOfEntry = new HashMap<>();
    for (int i = 0; i < model.rows().size(); i++) {
      if (!model.rows().get(i).isBlank()) {
        rowOfEntry.putIfAbsent(model.rows().get(i).entry(), i);
      }
    }
    final Set<String> seen = new HashSet<>();
    final List<Row> added = new ArrayList<>();
    final List<Integer> activated = new ArrayList<>();
    int had = 0;
    int repeated = 0;
    for (Row r : mods) {
      final Integer at = rowOfEntry.get(r.entry());
      if (!seen.add(r.entry())) {
        repeated++;
      } else if (at != null && !model.rows().get(at).isActive()) {
        model.rows().get(at).setActive(true);
        activated.add(at);
      } else if (at != null) {
        had++;
      } else {
        final Row copy = r.copy();
        copy.setActive(true);
        added.add(copy);
      }
    }
    final int first = model.rows().size();
    model.rows().addAll(added);
    final String what = added.size() == 1 ? added.get(0).name() : added.size() + " modifications";
    note = (replace ? "Replaced the rows with " : "Added ") + what + " from " + from + "."
        + (activated.isEmpty() ? "" : " Made " + activated.size() + " inactive " + (activated.size() == 1 ? "row that "
        + "had one active." : "rows that had them active."))
        + (had == 0 ? "" : " " + had + (had == 1 ? " was" : " were") + " in the rows already.")
        + (repeated == 0 ? "" : " " + repeated + (repeated == 1 ? " repeat" : " repeats") + " of an entry in " + from
        + " left out.")
        + (added.isEmpty() ? "" : " Add to MSFragger tab... makes " + (added.size() == 1 ? "it a variable "
        + "modification" : "them variable modifications") + " of the search too.");
    rowsModel.fireTableDataChanged();
    final List<Integer> select = new ArrayList<>(activated);
    for (int i = first; i < model.rows().size(); i++) {
      select.add(i);
    }
    if (!select.isEmpty()) {
      selectRows(select);
    }
  }

  /**
   * Saves the rows to a file, asking first when FragCast would refuse some. A name starting with {@code #}, which the
   * file would read as a comment, is refused.
   */
  private void save() {
    final List<Row> rows = model.rows().stream().filter(r -> !r.isBlank()).toList();
    if (rows.isEmpty()) {
      SwingUtils.showInfoDialog(this, "There are no custom modifications to save.", "Save custom modifications");
      return;
    }
    for (int i = 0; i < model.rows().size(); i++) {
      if (CustomModsFile.readsAsComment(model.rows().get(i))) {
        SwingUtils.showErrorDialog(this, "The name in row " + (i + 1) + " starts with " + CustomModsFile.COMMENT
            + ", which the file would read as a comment: rename it first.", "Save custom modifications");
        return;
      }
    }
    final long errors = problems.stream().filter(p -> p.severity() == Severity.ERROR).map(Problem::row).distinct()
        .count();
    if (errors > 0 && JOptionPane.showConfirmDialog(this, errors + (errors == 1 ? " row has" : " rows have")
            + " errors (red) FragCast would refuse. Save the rows as they are, to fix them after loading them?",
        "Save custom modifications", JOptionPane.YES_NO_OPTION, JOptionPane.WARNING_MESSAGE)
        != JOptionPane.YES_OPTION) {
      return;
    }
    final Path path = TabWorkflow.getSaveFilePath(null, PROP_FILECHOOSER_LAST_PATH, fileFilter(),
        "." + CustomModsFile.EXTENSION, false, this);
    if (path == null) {
      return;
    }
    try {
      CustomModsFile.write(path, rows);
    } catch (IOException ex) {
      log.error("Could not save custom modifications to {}", path, ex);
      SwingUtils.showErrorDialog(this, "Could not save to " + escape(path.toString()) + ":\n"
          + escape(String.valueOf(ex.getMessage())), "Save custom modifications");
      return;
    }
    note = "Saved " + rows.size() + (rows.size() == 1 ? " modification" : " modifications") + " to "
        + path.getFileName() + ".";
    refresh();
  }

  /**
   * Adds the selected rows, or every active row with none selected, to the MSFragger tab's variable modifications, one
   * per mass, after showing where each goes and asking for their max occurrences.
   */
  void addToMsfragger() {
    final ModsTableModel target = varMods.get();
    if (target == null) {
      note = "The MSFragger tab is not loaded: there is no table to add to.";
      refresh();
      return;
    }
    final List<String> skipped = new ArrayList<>();
    final List<MsfraggerMod> mods = model.msfraggerMods(selectedOrActive(), CommonMods.MASS_TOLERANCE, skipped);
    if (mods.isEmpty()) {
      SwingUtils.showInfoDialog(this, escape("No " + (table.getSelectedRowCount() > 0 ? "selected" : "active")
              + " row has a name, sites and a mass to add." + (skipped.isEmpty() ? "" : "\n" + String.join("\n",
              skipped))), ADD_TO_MSFRAGGER_TITLE);
      return;
    }
    final MsfraggerPreview preview = new MsfraggerPreview(target, mods, skipped);
    final String[] options = {"Add", "Cancel"};
    if (JOptionPane.showOptionDialog(this, preview.panel, ADD_TO_MSFRAGGER_TITLE, JOptionPane.DEFAULT_OPTION,
        JOptionPane.QUESTION_MESSAGE, null, options, options[0]) != 0) {
      return;
    }
    addToMsfragger(target, preview.varMods(), preview.replace());
  }

  /** Adds {@code mods} to {@code target} and says what was done. */
  void addToMsfragger(ModsTableModel target, List<VarMod> mods, boolean replace) {
    note = msfraggerSummary(CommonMods.addVariables(target, mods, replace), replace);
    refresh();
  }

  /** The variable modifications of {@code mods}, each {@code max} times at most on a peptide. */
  static List<VarMod> varMods(List<MsfraggerMod> mods, int max) {
    return mods.stream().map(m -> new VarMod(m.name(), m.mass(), m.sites(), max)).toList();
  }

  /**
   * The choices Add to MSFragger tab asks for, the max occurrences and whether to replace an enabled row defined
   * otherwise, and what it would do with them, tried on a copy of the table and shown again on each change.
   */
  static final class MsfraggerPreview {

    private final ModsTableModel target;
    private final List<MsfraggerMod> mods;
    final JSpinner max = new JSpinner(new SpinnerNumberModel(1, 1, MAX_OCCURRENCES, 1));
    final JCheckBox replace = new JCheckBox("Replace the enabled rows that have one of these masses defined "
        + "otherwise");
    final JLabel list = Dialogs.message("");
    final JPanel panel = new JPanel(new MigLayout("insets 0, wrap 1, hidemode 3", "[]", "[]unrel[]unrel[]rel[]"));

    MsfraggerPreview(ModsTableModel target, List<MsfraggerMod> mods, List<String> skipped) {
      this.target = target;
      this.mods = mods;
      final JLabel heading = Dialogs.message("Add " + (mods.size() == 1 ? "this" : "these " + mods.size())
          + " to the MSFragger tab's variable modifications? The tab changes at once: Cancel in the custom "
          + "modifications window does not undo it."
          + (skipped.isEmpty() ? "" : "<br/><br/>Left out: " + escape(String.join(" ", skipped))));
      max.setToolTipText("How many of each of these MSFragger places on a peptide at most: the table's max "
          + "occurrences, at most " + MAX_OCCURRENCES);
      final JLabel lblMax = new JLabel("Max occurrences on a peptide");
      lblMax.setLabelFor(max);
      final JPanel maxRow = new JPanel(new MigLayout("insets 0", "[]rel[]"));
      maxRow.setOpaque(false);
      maxRow.add(lblMax);
      maxRow.add(max);
      replace.setToolTipText(SwingUtils.makeHtml("An enabled row that has one of these masses on a site in common, "
          + "but other sites or another max, is left as it is unless this is checked."));
      panel.setOpaque(false);
      panel.add(heading);
      panel.add(list);
      panel.add(maxRow);
      panel.add(replace);
      max.addChangeListener(e -> update());
      replace.addActionListener(e -> update());
      update();
    }

    List<VarMod> varMods() {
      return CustomModsEditorDialog.varMods(mods, (Integer) max.getValue());
    }

    boolean replace() {
      return replace.isSelected();
    }

    /** What adding would do, on a copy of the table. */
    List<VarPlan> plans() {
      return CommonMods.addVariables(target.copy(), varMods(), replace());
    }

    private void update() {
      final List<VarPlan> plans = plans();
      final List<VarMod> varMods = varMods();
      final StringBuilder sb = new StringBuilder("<html>");
      for (int i = 0; i < plans.size(); i++) {
        sb.append(i == 0 ? "" : "<br/>").append("&bull; <b>").append(escape(varMods.get(i).name)).append("</b> ")
            .append(escape(varMods.get(i).definition())).append(": ")
            .append(escape(planText(plans.get(i), replace(), target.getRowCount())));
      }
      list.setText(sb.toString());
      replace.setVisible(plans.stream().anyMatch(p -> p.action == VarAction.REPLACE_ENABLED));
      final Window w = SwingUtilities.getWindowAncestor(panel);
      if (w != null) {
        w.pack();
      }
    }
  }

  /** What adding a variable modification by {@code p} does, to a table of {@code rows} rows. */
  static String planText(VarPlan p, boolean replace, int rows) {
    final String row = "row " + (p.row + 1);
    switch (p.action) {
      case ADD_TO_EMPTY_ROW:
        return "goes in empty " + row;
      case OVERWRITE_DISABLED:
      case REPLACE_DISABLED:
        return "goes in " + row + " in place of " + CommonMods.describe(p.current);
      case ENABLE_DISABLED:
        return "enables " + row + ", which has it disabled";
      case ALREADY_ENABLED:
        return row + " has it enabled already";
      case REPLACE_ENABLED:
        return replace ? "goes in " + row + " in place of " + CommonMods.describe(p.current)
            : row + " has " + CommonMods.describe(p.current) + ", left as it is";
      case TABLE_FULL:
        return "not added, as all " + rows + " rows hold enabled modifications";
      default:
        throw new IllegalStateException("Unknown action " + p.action);
    }
  }

  /** What adding variable modifications by {@code plans} did, for the status line. */
  static String msfraggerSummary(List<VarPlan> plans, boolean replace) {
    final List<Integer> rows = new ArrayList<>();
    int already = 0;
    int kept = 0;
    int full = 0;
    for (VarPlan p : plans) {
      if (p.action == VarAction.ALREADY_ENABLED) {
        already++;
      } else if (p.action == VarAction.REPLACE_ENABLED && !replace) {
        kept++;
      } else if (p.action == VarAction.TABLE_FULL) {
        full++;
      } else {
        rows.add(p.row + 1);
      }
    }
    Collections.sort(rows);
    final List<String> parts = new ArrayList<>();
    parts.add(rows.isEmpty() ? "Changed nothing in the MSFragger tab's variable modifications."
        : "Set " + rows.size() + " of the MSFragger tab's variable modifications, in " + (rows.size() == 1 ? "row "
            : "rows ") + rows.stream().map(String::valueOf).collect(Collectors.joining(", ")) + ".");
    if (already > 0) {
      parts.add(already + (already == 1 ? " was" : " were") + " enabled there already.");
    }
    if (kept > 0) {
      parts.add(kept == 1 ? "1 is in an enabled row defined otherwise, left as it is."
          : kept + " are in enabled rows defined otherwise, left as they are.");
    }
    if (full > 0) {
      parts.add(full + " could not be added: every row holds an enabled modification.");
    }
    return String.join(" ", parts);
  }

  void onOk() {
    if (!stopEditing()) {
      return;
    }
    final List<Problem> errors = problems.stream().filter(p -> p.severity() == Severity.ERROR).toList();
    if (!errors.isEmpty()) {
      final StringBuilder sb = new StringBuilder("FragCast would refuse these custom modifications. Fix the red "
          + "cells first, or untick Active on their rows, or Cancel to leave the field as it was.");
      for (int i = 0; i < errors.size() && i < 6; i++) {
        final Problem p = errors.get(i);
        sb.append("<br/><br/><b>Row ").append(p.row() + 1)
            .append(p.column() < 0 ? "" : ", " + COLUMNS[column(p.column())]).append(":</b> ")
            .append(escape(p.message()));
      }
      if (errors.size() > 6) {
        sb.append("<br/><br/>And ").append(errors.size() - 6).append(" more.");
      }
      JOptionPane.showMessageDialog(this, Dialogs.message(sb.toString()), "Custom modifications",
          JOptionPane.ERROR_MESSAGE);
      return;
    }
    // the rows' checks cover the syntax: this only guards against a gap between them
    final String problem = CustomModSyntax.problem(model.value(), CustomModSyntax.FIELD_LIBRARY_BUILDER);
    if (problem != null) {
      SwingUtils.showErrorDialog(this, problem, "Custom modifications");
      return;
    }
    result = model.value();
    memory.set(field, model.rows().stream().anyMatch(r -> !r.isBlank() && !r.isActive()) ? model.table() : null);
    dispose();
  }

  private void onCancel() {
    stopEditing();
    if (!model.table().equals(startTable)) {
      final int choice = JOptionPane.showConfirmDialog(this, "Discard your changes to the custom modifications?",
          "Discard changes", JOptionPane.YES_NO_OPTION, JOptionPane.WARNING_MESSAGE);
      if (choice != JOptionPane.YES_OPTION) {
        return;
      }
    }
    dispose();
  }

  /**
   * The table's model: the rows of {@link #model}, in its order, which is the field's; the Active box first, then the
   * cells of {@link CustomModsModel} ({@link #column}), then the entry.
   */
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
      return column == COL_ACTIVE ? Boolean.class : String.class;
    }

    @Override
    public boolean isCellEditable(int row, int column) {
      return column != COL_ENTRY;
    }

    @Override
    public Object getValueAt(int row, int column) {
      final Row r = model.rows().get(row);
      return column == COL_ACTIVE ? r.isActive()
          : column == COL_ENTRY ? (r.isBlank() ? "" : r.entry()) : r.get(field(column));
    }

    /** A box ticked or cleared in one of several selected rows ticks or clears them all. */
    @Override
    public void setValueAt(Object value, int row, int column) {
      if (column == COL_ENTRY) {
        return;
      }
      final Row r = model.rows().get(row);
      if (column == COL_ACTIVE) {
        final boolean on = Boolean.TRUE.equals(value);
        note = null;
        if (table.isRowSelected(row) && table.getSelectedRowCount() > 1) {
          setActive(on);
        } else if (r.isActive() != on) {
          r.setActive(on);
          fireTableRowsUpdated(row, row);
        }
        return;
      }
      final String text = value == null ? "" : value.toString();
      if (CustomModsModel.clean(text).equals(r.get(field(column)))) {
        return;
      }
      note = model.set(r, field(column), text);
      fireTableRowsUpdated(row, row);
    }
  }

  /**
   * The table: the active rows tinted green, the inactive ones in grey text, the cells with a problem red (FragCast
   * refuses them) or yellow (it likely takes them not as meant), the entries grey, a mass computed from the composition
   * in italics; the selected rows in the selection's color also while a button has the focus, so that it shows what
   * the buttons act on; tooltips that say what is wrong and what each column holds.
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
      for (int i = 0; i < COLUMNS.length; i++) {
        getColumnModel().getColumn(i).setPreferredWidth(COLUMN_WIDTHS[i]);
      }
      getColumnModel().getColumn(COL_ACTIVE).setCellRenderer(new ActiveRenderer());
      getColumnModel().getColumn(column(CustomModsModel.COL_MASS)).setCellRenderer(new DefaultTableCellRenderer() {
        @Override
        public Component getTableCellRendererComponent(JTable t, Object value, boolean isSelected,
            boolean hasFocus, int row, int column) {
          super.getTableCellRendererComponent(t, value, isSelected, hasFocus, row, column);
          setHorizontalAlignment(SwingConstants.RIGHT);
          return this;
        }
      });
      installKeys();
      installMenu();
    }

    private void installKeys() {
      getInputMap(WHEN_FOCUSED).put(KeyStroke.getKeyStroke(KeyEvent.VK_DELETE, 0), "removeRows");
      getActionMap().put("removeRows", new AbstractAction() {
        @Override
        public void actionPerformed(ActionEvent e) {
          if (stopEditing()) {
            removeRows();
          }
        }
      });
      getInputMap(WHEN_FOCUSED).put(KeyStroke.getKeyStroke(KeyEvent.VK_SPACE, 0), "toggleActive");
      getActionMap().put("toggleActive", new AbstractAction() {
        @Override
        public void actionPerformed(ActionEvent e) {
          if (stopEditing()) {
            note = null;
            toggleActive();
          }
        }
      });
    }

    /**
     * A plain click on the Active box of a row in a selection of several keeps the selection, so that the box sets
     * them all ({@link RowsModel#setValueAt}).
     */
    @Override
    public void changeSelection(int row, int column, boolean toggle, boolean extend) {
      if (!toggle && !extend && column >= 0 && convertColumnIndexToModel(column) == COL_ACTIVE && isRowSelected(row)
          && getSelectedRowCount() > 1 && EventQueue.getCurrentEvent() instanceof MouseEvent) {
        return;
      }
      super.changeSelection(row, column, toggle, extend);
    }

    /** The right-click menu acts on the selected rows: a right click on a row not selected selects it alone. */
    private void installMenu() {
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
          final int row = rowAtPoint(e.getPoint());
          if (row >= 0 && !isRowSelected(row)) {
            setRowSelectionInterval(row, row);
          }
          stopEditing();
          final JPopupMenu menu = new JPopupMenu();
          final boolean any = getSelectedRowCount() > 0;
          menu.add(item("Activate", () -> setActive(true), any));
          menu.add(item("Deactivate", () -> setActive(false), any));
          menu.addSeparator();
          menu.add(item("Mass from composition", CustomModsEditorDialog.this::massFromComposition, any));
          menu.add(item("Add to MSFragger tab...", CustomModsEditorDialog.this::addToMsfragger, any));
          menu.add(item("Duplicate", CustomModsEditorDialog.this::duplicateRows, any));
          menu.add(item("Remove", CustomModsEditorDialog.this::removeRows, any));
          menu.addSeparator();
          menu.add(item("Add row", CustomModsEditorDialog.this::addRow, true));
          menu.show(RowsTable.this, e.getX(), e.getY());
        }
      });
    }

    private JMenuItem item(String text, Runnable action, boolean enabled) {
      final JMenuItem item = new JMenuItem(text);
      item.setEnabled(enabled);
      item.addActionListener(ev -> {
        if (stopEditing()) {
          note = null;
          action.run();
        }
      });
      return item;
    }

    @Override
    public Component prepareRenderer(TableCellRenderer renderer, int row, int column) {
      final Component c = super.prepareRenderer(renderer, row, column);
      final int col = convertColumnIndexToModel(column);
      final Row r = model.rows().get(row);
      if (isRowSelected(row)) {
        // the focused selection's color: FlatLaf greys it out while a button has the focus
        c.setBackground(UIManager.getColor("Table.selectionBackground") != null
            ? UIManager.getColor("Table.selectionBackground") : getSelectionBackground());
        c.setForeground(!r.isActive() || col == COL_ENTRY ? secondary
            : UIManager.getColor("Table.selectionForeground") != null
                ? UIManager.getColor("Table.selectionForeground") : getSelectionForeground());
      } else {
        final Severity severity = isField(col) ? CustomModsModel.worst(problems, row, field(col)) : null;
        c.setBackground(severity == Severity.ERROR ? GlycanEditorUi.ERROR_BACKGROUND
            : severity == Severity.WARNING ? GlycanEditorUi.WARNING_BACKGROUND
            : r.isActive() ? ACTIVE_BACKGROUND : getBackground());
        c.setForeground(!r.isActive() || col == COL_ENTRY ? secondary : getForeground());
      }
      c.setFont(col == column(CustomModsModel.COL_MASS) && r.isMassFromComposition()
          ? getFont().deriveFont(Font.ITALIC) : getFont());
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
          return tooltip("<b>" + COLUMNS[m] + "</b><br/>" + columnHelp(m));
        }
      };
    }

    @Override
    public String getToolTipText(MouseEvent e) {
      final Point p = e.getPoint();
      final int row = rowAtPoint(p);
      final int viewCol = columnAtPoint(p);
      if (row < 0 || viewCol < 0) {
        return null;
      }
      final int col = convertColumnIndexToModel(viewCol);
      final Row r = model.rows().get(row);
      final StringBuilder sb = new StringBuilder();
      if (!r.isActive()) {
        sb.append("<b>Inactive:</b> OK leaves this row out of the field, and it is not checked.<br/>");
      }
      for (Problem problem : CustomModsModel.ofRow(problems, row)) {
        if (isField(col) && problem.column() == field(col)) {
          sb.append("<b>").append(problem.severity() == Severity.ERROR ? "Error" : "Warning").append(":</b> ")
              .append(escape(problem.message())).append("<br/>");
        }
      }
      if (col == column(CustomModsModel.COL_MASS) || col == column(CustomModsModel.COL_COMPOSITION)) {
        final Double m = CustomModsModel.compositionMass(r.composition());
        if (m != null) {
          sb.append("The composition weighs ").append(CustomModsModel.formatMass(m)).append(" Da")
              .append(col == column(CustomModsModel.COL_MASS) && r.isMassFromComposition()
                  ? ": the mass follows it while you change the composition (italics)." : ".").append("<br/>");
        }
      }
      if (col == COL_ENTRY && !r.isBlank()) {
        sb.append("<code>").append(escape(r.entry())).append("</code><br/>");
      }
      if (sb.length() > 0) {
        sb.append("<br/>");
      }
      sb.append("<b>").append(COLUMNS[col]).append("</b><br/>").append(columnHelp(col));
      return tooltip(sb.toString());
    }
  }

  /** The Active column's box, opaque, so that it takes the row's tint, which the table sets. */
  private static final class ActiveRenderer extends JCheckBox implements TableCellRenderer {

    ActiveRenderer() {
      setHorizontalAlignment(SwingConstants.CENTER);
      setOpaque(true);
      setBorderPainted(false);
    }

    @Override
    public Component getTableCellRendererComponent(JTable t, Object value, boolean isSelected, boolean hasFocus,
        int row, int column) {
      setSelected(Boolean.TRUE.equals(value));
      return this;
    }
  }

  private static String tooltip(String html) {
    return "<html><div style='width:420px'>" + html + "</div></html>";
  }

  private static String escape(String s) {
    return GlycanDefinitionsTablePanel.escape(s);
  }

  /** What the table's column {@code column} holds, in HTML. */
  static String columnHelp(int column) {
    if (column == COL_ACTIVE) {
      return "Ticked: OK writes the row into the field (an active row is green). Cleared: the field leaves the row "
          + "out, and its problems do not hold OK back, but it stays in the table, and comes back the next time the "
          + "window opens. Space, or Activate and Deactivate, set the selected rows; ticking the box of one of several "
          + "selected rows ticks them all.";
    }
    if (column == COL_ENTRY) {
      return "What the row writes into the field, in the format FragCast reads: name@sites,composition,"
          + "loss composition,mass.";
    }
    switch (field(column)) {
      case CustomModsModel.COL_NAME:
        return "Required. The modification's name, e.g. Glycan or MyLabel: FragCast's messages name it by it. One "
            + "name may be used on several rows for other sites, with the same composition and mass.";
      case CustomModsModel.COL_SITES:
        return "Required. The residues it is on, e.g. STY; n and c (lower case) for the peptide N- and C-terminus; "
            + "* for all 20 residues. FragCast finds a modification by its mass, so the sites only check it.";
      case CustomModsModel.COL_COMPOSITION:
        return "The elemental composition of the mass shift, which FragCast's models take as its features: each "
            + "element with its count in parentheses, e.g. C(2)H(2)O(1) or H(-1)N(-1)O(1); a count of 1 may be left "
            + "out. Isotopes as in UniMod, e.g. 13C(6) or 2H(6) (or D(6)). Typing one fills in the mass.";
      case CustomModsModel.COL_LOSS:
        return "Optional. The composition of a neutral loss from the modification, e.g. H(3)P(1)O(4). FragCast reads "
            + "it, but does not yet predict neutral-loss ions.";
      case CustomModsModel.COL_MASS:
        return "Required. The monoisotopic mass shift in Da, which m/z is computed with, e.g. 1216.42286 or -3.9949. "
            + "A mass shift within 0.01 Da of it is this modification. Italics: computed from the composition, "
            + "which it follows. Clear it to compute it again.";
      default:
        return "";
    }
  }

  /** The help text: what the field is, the format, how FragCast uses each part, and how the editor is used. */
  static String helpHtml(Field field) {
    return "<h2>Custom modifications</h2>"
        + "<p>FragCast predicts retention time, ion mobility and fragment intensities of peptides with modifications. "
        + "For each mass shift it needs the modification's <b>elemental composition</b>, which its models take as "
        + "features, and its exact <b>mass</b>, which m/z is computed with. It finds both in UniMod for a mass "
        + "within 0.003 Da of a UniMod modification. A modification outside UniMod, such as a glycan or a label of "
        + "your own, is defined here.</p>"
        + "<p>This field: " + escape(field.usedBy) + ". A model fine-tuned with FragCast stores the modifications it "
        + "was trained with, so FragCast is not handed this field when it predicts a library on this computer, nor "
        + "when MSBooster rescores with that model: it reads them from the model.</p>"
        + "<h3>The format</h3>"
        + "<p>Each modification is <code>name@sites,composition,loss_composition,mass</code>, and modifications are "
        + "separated by semicolons, e.g. <code>Man5@N,C(46)H(76)N(2)O(35),,1216.42286;"
        + "D_to_pyrogluE@n,C(1)O(-1),,-3.9949</code>. The editor writes it for you: each active row is one "
        + "modification.</p>"
        + "<table border='0' cellpadding='3'>"
        + helpRow("Active", columnHelp(COL_ACTIVE))
        + helpRow("Name", columnHelp(column(CustomModsModel.COL_NAME)))
        + helpRow("Sites", columnHelp(column(CustomModsModel.COL_SITES)))
        + helpRow("Composition", columnHelp(column(CustomModsModel.COL_COMPOSITION)))
        + helpRow("Loss composition", columnHelp(column(CustomModsModel.COL_LOSS)))
        + helpRow("Mass (Da)", columnHelp(column(CustomModsModel.COL_MASS)))
        + helpRow("Entry", columnHelp(COL_ENTRY))
        + "</table>"
        + "<h3>How FragCast uses them</h3>"
        + "<ul>"
        + "<li>A peptide's mass shift is the custom modification whose mass is within 0.01 Da of it, the closest; "
        + "a custom modification wins over UniMod. Two rows of masses that close with other compositions are "
        + "flagged: only the closer one is ever used.</li>"
        + "<li>The models see the counts of C, H, N, O, S and P; isotopes count as their element (13C as C, 2H and "
        + "D as H), so a label declared with its UniMod composition is featurized as the UniMod entry is. Other "
        + "elements count toward the mass alone.</li>"
        + "<li>The heavy atoms' extra mass reaches m/z through the mass, which is why it is given apart. The mass the "
        + "editor computes counts each isotope at its own mass.</li>"
        + "<li>A name and site defined twice must be defined the same way.</li>"
        + "</ul>"
        + "<h3>Adding rows</h3>"
        + "<ul>"
        + "<li><b>Add row</b> adds an empty row; type its name, sites and composition, and the mass fills in.</li>"
        + "<li><b>Add from MSFragger tab</b> lists the MSFragger tab's variable modifications and mass offsets. The "
        + "ones FragCast finds in no UniMod entry are listed first: each needs a row. Picking one adds it with its "
        + "sites and mass; then type its composition. The ones FragCast finds in UniMod are in a menu of their own: "
        + "add one only to give it another composition. A modification whose mass a row already has is greyed "
        + "out.</li>"
        + "<li><b>Add chemoproteomics mod</b> lists the chemoproteomics probes FragPipe ships, defined in full, from "
        + "<code>" + CustomModsFile.CHEMOPROTEOMICS_PATH + "</code> in FragPipe's folder. Picking one "
        + "adds its row with its sites, composition and mass, ready to use or to change; one whose mass a row already "
        + "has is greyed out. <b>Choose several...</b> at the bottom of the menu lists them with a box each: tick the "
        + "ones to add to the rows, or to replace the rows with.</li>"
        + "<li><b>Duplicate</b> copies the selected rows, e.g. to put a modification on other sites under another "
        + "name.</li>"
        + "</ul>"
        + "<h3>Editing</h3>"
        + "<ul>"
        + "<li>Untick a row's <b>Active</b> box to leave it out of the field while keeping it in the table, e.g. "
        + "to try the field without it: the active rows are green, the inactive ones grey, and an inactive row is "
        + "not checked. OK keeps the inactive rows on this computer, and the window brings them back the next time "
        + "it opens, for any workflow: after the field's modifications, or in their places if the field is as OK "
        + "left it. The field, and the workflow saved with it, hold only the active ones: <b>Save...</b> the rows "
        + "to share them. <b>Activate</b> and <b>Deactivate</b> set the "
        + "selected rows (or all, with none selected); Space toggles the selected rows, and ticking the box of one "
        + "of several selected rows ticks them all.</li>"
        + "<li>Select several rows with Ctrl- or Shift-click for the buttons and the right-click menu to act on them "
        + "all.</li>"
        + "<li>Double-click a cell, or select it and type, to change it. Sites are made upper case, but for n and "
        + "c.</li>"
        + "<li>The mass follows the composition (italics) until you type a mass of your own. <b>Mass from "
        + "composition</b> sets the mass of the selected rows (or of all) from their compositions; clearing a mass "
        + "does the same for its row.</li>"
        + "<li>A <b>red</b> cell is one FragCast would refuse: OK stays refused until it is fixed. A <b>yellow</b> "
        + "cell is one FragCast takes, but likely not as meant, such as a mass the composition does not weigh. "
        + "Hover over a cell for why.</li>"
        + "<li><b>Move up</b> and <b>Move down</b> move each selected row one place, which sets the order the field "
        + "lists them in, but does not change what they do. <b>Remove</b> (or Delete) removes the selected rows.</li>"
        + "</ul>"
        + "<h3>Keeping them for other runs</h3>"
        + "<ul>"
        + "<li><b>Save...</b> writes the rows, active or not, to a text file, one modification per line in the format "
        + "above; lines starting with # are comments. <b>Load...</b> reads such a file and lists its modifications "
        + "with a box each, all ticked: tick the ones to add to the rows, or to replace the rows with (a modification "
        + "a row already has is not added again, but made active if the row is inactive). A file holding the field's "
        + "text, the modifications separated by semicolons, loads too.</li>"
        + "<li><b>Add to MSFragger tab...</b> adds the selected rows (or every active row, with none selected) to the "
        + "MSFragger tab's variable modifications, so that the search finds the peptides FragCast is to predict: "
        + "one per mass, rows of one mass together with all their sites; n and c become n^ and c^. It shows where "
        + "each goes first, and asks for their max occurrences on a peptide. A row of the table that has the mass "
        + "disabled is enabled; one that has it enabled on other sites is left as it is, unless you choose to "
        + "replace it. The tab changes at once: Cancel here does not undo it.</li>"
        + "<li>So a file loaded, then added to the MSFragger tab, sets up both the search and FragCast.</li>"
        + "</ul>"
        + "<h3>Saving</h3>"
        + "<p>The bottom of the window shows the new field: the entries of the active rows. <b>OK</b> writes it into "
        + "the field; <b>Cancel</b> (or Escape) leaves the field as it was. The workflow saves the field as "
        + "usual.</p>";
  }

  private static String helpRow(String name, String text) {
    return "<tr><td valign='top'><b>" + name + "</b></td><td>" + text + "</td></tr>";
  }
}
