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

import java.awt.Component;
import java.awt.GraphicsEnvironment;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.EnumMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicReference;
import javax.swing.JMenu;
import javax.swing.JMenuItem;
import javax.swing.JPopupMenu;
import javax.swing.SwingUtilities;
import org.junit.After;
import org.junit.Assert;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.ModsTableModel;
import org.nesvilab.fragpipe.tools.fragger.CommonMods;
import org.nesvilab.fragpipe.tools.fragger.CommonMods.VarAction;
import org.nesvilab.fragpipe.tools.fragger.MsfraggerParams;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsFile;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.Field;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.Row;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.MsfraggerMod;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.Suggestion;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * The custom modifications editor: the field's entries as rows, every cell but the entry editable, rows added from the
 * MSFragger tab's modifications, and OK giving the rows' text.
 */
public class CustomModsEditorDialogTest {

  /** A label outside UniMod, a second one, and phospho, which FragCast finds in UniMod. */
  private static final List<Suggestion> SUGGESTIONS = List.of(
      new Suggestion("436.22565", 436.22565, "STY", null),
      new Suggestion("1216.4229", 1216.4229, "N", null),
      new Suggestion("79.96633", 79.96633, "STY", "Phospho"));

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();
  private CustomModsEditorDialog dialog;
  /** Where this test's editors keep their rows: its own, so that no test sees the rows another kept. */
  private final MapMemory memory = new MapMemory();

  private static final class MapMemory implements CustomModsEditorDialog.Memory {

    final Map<Field, String> tables = new EnumMap<>(Field.class);

    @Override
    public String get(Field field) {
      return tables.get(field);
    }

    @Override
    public void set(Field field, String table) {
      if (table == null) {
        tables.remove(field);
      } else {
        tables.put(field, table);
      }
    }
  }
  /** The MSFragger tab's variable modifications: oxidation enabled, the label disabled, the rest empty. */
  private final ModsTableModel varMods = varTable(new Object[]{true, "M", 15.9949f, 3},
      new Object[]{false, "STY", 436.22565f, 1});

  private static ModsTableModel varTable(Object[]... rows) {
    final Object[][] data = new Object[MsfraggerParams.VAR_MOD_COUNT_MAX][];
    for (int i = 0; i < data.length; i++) {
      data[i] = i < rows.length ? rows[i] : new Object[]{false, null, null, null};
    }
    return new ModsTableModel(new String[]{"Enabled", "Site", "Mass", "Max"},
        new Class<?>[]{Boolean.class, String.class, Float.class, Integer.class},
        new boolean[]{true, true, true, true}, new int[]{0, 1, 2, 3}, data);
  }

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  @After
  public void dispose() throws Exception {
    if (dialog != null) {
      SwingUtilities.invokeAndWait(dialog::dispose);
    }
  }

  private CustomModsEditorDialog open(String value) throws Exception {
    dialog = PanelTestSupport.build(() -> new CustomModsEditorDialog(null, Field.LIBRARY_BUILDER, value,
        () -> SUGGESTIONS, () -> varMods, memory));
    return dialog;
  }

  private static List<String> entries(CustomModsEditorDialog d) {
    return d.getModel().rows().stream().map(Row::entry).toList();
  }

  private static List<String> texts(JPopupMenu menu) {
    final List<String> out = new ArrayList<>();
    for (Component c : menu.getComponents()) {
      if (c instanceof JMenuItem) {
        out.add((((JMenuItem) c).isEnabled() ? "" : "-") + ((JMenuItem) c).getText());
      }
    }
    return out;
  }

  /** The rows are the field's entries; editing a cell rewrites the new text, a composition filling in the mass. */
  @Test
  public void editingACellRewritesTheNewText() throws Exception {
    final CustomModsEditorDialog d = open("X@K,C(1),,12.0");
    Assert.assertEquals(1, d.getTable().getRowCount());
    Assert.assertEquals("X@K,C(1),,12.0", d.getNewText());
    Assert.assertFalse(d.getTable().isCellEditable(0, CustomModsEditorDialog.COL_ENTRY));
    Assert.assertTrue(d.getTable().isCellEditable(0, CustomModsEditorDialog.COL_ACTIVE));
    for (int col = CustomModsModel.COL_NAME; col <= CustomModsModel.COL_MASS; col++) {
      Assert.assertTrue(d.getTable().isCellEditable(0, CustomModsEditorDialog.column(col)));
    }

    PanelTestSupport.settle(() -> {
      d.addRow();
      if (d.getTable().getCellEditor() != null) {
        d.getTable().getCellEditor().cancelCellEditing();
      }
      d.getTable().setValueAt("Acetyl2", 1, CustomModsEditorDialog.column(CustomModsModel.COL_NAME));
      d.getTable().setValueAt("k", 1, CustomModsEditorDialog.column(CustomModsModel.COL_SITES));
      d.getTable().setValueAt("C(2)H(2)O(1)", 1, CustomModsEditorDialog.column(CustomModsModel.COL_COMPOSITION));
    });
    Assert.assertEquals("X@K,C(1),,12.0;Acetyl2@K,C(2)H(2)O(1),,42.01056", d.getNewText());
    Assert.assertEquals("Acetyl2@K,C(2)H(2)O(1),,42.01056",
        d.getTable().getValueAt(1, CustomModsEditorDialog.COL_ENTRY));
  }

  /**
   * The menu lists the MSFragger tab's modifications outside UniMod first, Add all at the top, those inside in a
   * submenu; one whose mass a row has is greyed out. Picking one adds its row.
   */
  @Test
  public void theMsfraggerMenuAddsTheModificationsFragCastNeeds() throws Exception {
    final CustomModsEditorDialog d = open("Man5@N,C(46)H(76)N(2)O(35),,1216.42286");
    final AtomicReference<JPopupMenu> menu = new AtomicReference<>();
    SwingUtilities.invokeAndWait(() -> menu.set(d.msfraggerMenu()));
    final List<String> texts = texts(menu.get());
    Assert.assertEquals(List.of("-Not in UniMod: FragCast needs their compositions", "436.22565 Da on STY",
        "-1216.4229 Da on N: row 1 has its mass"), texts.subList(0, 3));
    final JMenu sub = (JMenu) menu.get().getComponent(menu.get().getComponentCount() - 1);
    Assert.assertEquals("79.96633 Da on STY (Phospho)", sub.getItem(0).getText());

    PanelTestSupport.settle(() -> {
      ((JMenuItem) menu.get().getComponent(1)).doClick();
      if (d.getTable().getCellEditor() != null) {
        d.getTable().getCellEditor().cancelCellEditing();
      }
    });
    Assert.assertEquals(2, d.getModel().rows().size());
    Assert.assertEquals("Mod_436.23@STY,,,436.22565", d.getModel().rows().get(1).entry());
  }

  /** With several modifications to add, Add all adds each that no row has the mass of. */
  @Test
  public void addAllAddsEachNotDefinedYet() throws Exception {
    final CustomModsEditorDialog d = open("");
    final AtomicReference<JPopupMenu> menu = new AtomicReference<>();
    SwingUtilities.invokeAndWait(() -> menu.set(d.msfraggerMenu()));
    Assert.assertEquals("Add all 2 not defined yet", ((JMenuItem) menu.get().getComponent(1)).getText());
    PanelTestSupport.settle(() -> ((JMenuItem) menu.get().getComponent(1)).doClick());
    Assert.assertEquals("Mod_436.23@STY,,,436.22565;Mod_1216.42@N,,,1216.4229", d.getNewText());
  }

  /**
   * The chemoproteomics menu lists the probes FragPipe ships, in the file's order, then Choose several...; picking one
   * adds its row in full, and greys it out.
   */
  @Test
  public void theChemoproteomicsMenuAddsAProbeInFull() throws Exception {
    final List<Row> probes = CustomModsFile.readRows(CustomModsFile.chemoproteomics());
    final CustomModsEditorDialog d = open("X@K,C(1),,12.0");
    final AtomicReference<JPopupMenu> menu = new AtomicReference<>();
    SwingUtilities.invokeAndWait(() -> menu.set(d.chemoproteomicsMenu()));
    final List<String> expected = new ArrayList<>();
    probes.forEach(r -> expected.add(r.name() + " on " + r.sites() + ", " + r.mass() + " Da"));
    expected.add(CustomModsEditorDialog.CHOOSE_SEVERAL);
    Assert.assertEquals(expected, texts(menu.get()));
    Assert.assertTrue(texts(menu.get()).contains("IA-alkyne-isoDTB-L on C, 618.36018 Da"));
    Assert.assertEquals("SEE-CITE-C3-L on *, 436.22565 Da", texts(menu.get()).get(0));
    Assert.assertEquals("SEE-CITE-C3-L@*,C(20)H(32)N(6)O(3)S(1),,436.22565",
        ((JMenuItem) menu.get().getComponent(0)).getToolTipText());

    PanelTestSupport.settle(() -> ((JMenuItem) menu.get().getComponent(0)).doClick());
    Assert.assertEquals("X@K,C(1),,12.0;SEE-CITE-C3-L@*,C(20)H(32)N(6)O(3)S(1),,436.22565", d.getNewText());
    Assert.assertArrayEquals(new int[]{1}, d.getTable().getSelectedRows());
    Assert.assertTrue(d.getStatusText(), d.getStatusText().contains("Added SEE-CITE-C3-L from "
        + CustomModsFile.CHEMOPROTEOMICS + "."));
    SwingUtilities.invokeAndWait(() -> menu.set(d.chemoproteomicsMenu()));
    Assert.assertEquals("-SEE-CITE-C3-L on *, 436.22565 Da: row 2 has its mass", texts(menu.get()).get(0));
    Assert.assertEquals("SEE-CITE-C3-H on *, 442.26332 Da", texts(menu.get()).get(1));
  }

  /** A probes file that is missing, or holds none, is said in the menu's one item, greyed out, its path its tooltip. */
  @Test
  public void theChemoproteomicsMenuSaysWhenItHasNoProbes() throws Exception {
    final CustomModsEditorDialog d = open("");
    final Path missing = tmp.getRoot().toPath().resolve("missing.txt");
    final AtomicReference<JPopupMenu> menu = new AtomicReference<>();
    SwingUtilities.invokeAndWait(() -> {
      d.setChemoproteomicsFile(missing);
      menu.set(d.chemoproteomicsMenu());
    });
    Assert.assertEquals(List.of("-The chemoproteomics probes are missing: FragPipe's folder has no missing.txt in "
        + "resources/" + CustomModsFile.BUNDLED_DIR + "."), texts(menu.get()));
    Assert.assertEquals(missing.toString(), ((JMenuItem) menu.get().getComponent(0)).getToolTipText());

    final Path empty = tmp.newFile("empty.txt").toPath();
    Files.write(empty, List.of("# no probes"));
    SwingUtilities.invokeAndWait(() -> {
      d.setChemoproteomicsFile(empty);
      menu.set(d.chemoproteomicsMenu());
    });
    Assert.assertEquals(List.of("-No custom modifications in empty.txt."), texts(menu.get()));
  }

  /** What the editor asked the checklist for. */
  private record Asked(String title, String source, List<String> mods, boolean includeAll) {
  }

  /**
   * Choose several... opens the bundled probes in the checklist with none ticked, Load... a file's modifications with
   * all ticked; what the checklist gives goes after the rows, or in their place.
   */
  @Test
  public void theChecklistOpensNoneTickedForProbesAndAllTickedForAFile() throws Exception {
    final CustomModsEditorDialog d = open("X@K,C(1),,12.0");
    final List<Asked> asked = new ArrayList<>();
    final AtomicReference<CustomModsPickDialog.Choice> give = new AtomicReference<>();
    d.setPicker((parent, title, source, mods, editor, includeAll) -> {
      asked.add(new Asked(title, source, mods.stream().map(Row::entry).toList(), includeAll));
      return give.get();
    });
    final List<String> probes = CustomModsFile.readRows(CustomModsFile.chemoproteomics()).stream().map(Row::entry)
        .toList();

    give.set(new CustomModsPickDialog.Choice(CustomModsModel.rowsOf(probes.get(1) + ";" + probes.get(2)), false));
    final AtomicReference<JPopupMenu> menu = new AtomicReference<>();
    SwingUtilities.invokeAndWait(() -> menu.set(d.chemoproteomicsMenu()));
    final JMenuItem several = (JMenuItem) menu.get().getComponent(menu.get().getComponentCount() - 1);
    Assert.assertEquals(CustomModsEditorDialog.CHOOSE_SEVERAL, several.getText());
    PanelTestSupport.settle(several::doClick);
    Assert.assertEquals(List.of(new Asked(CustomModsEditorDialog.CHOOSE_SEVERAL_TITLE, CustomModsFile.CHEMOPROTEOMICS,
        probes, false)), asked);
    Assert.assertEquals("X@K,C(1),,12.0;" + probes.get(1) + ";" + probes.get(2), d.getNewText());

    final Path file = tmp.newFile("mine.txt").toPath();
    Files.write(file, List.of("# mine", "A@K,C(1),,12.0", "B@S,H(2),,2.01565"));
    give.set(new CustomModsPickDialog.Choice(CustomModsModel.rowsOf("B@S,H(2),,2.01565"), true));
    PanelTestSupport.settle(() -> d.load(file));
    Assert.assertEquals(new Asked(CustomModsEditorDialog.LOAD_TITLE, "mine.txt",
        List.of("A@K,C(1),,12.0", "B@S,H(2),,2.01565"), true), asked.get(1));
    Assert.assertEquals("B@S,H(2),,2.01565", d.getNewText());
    Assert.assertTrue(d.getStatusText(), d.getStatusText().contains("Replaced the rows with B from mine.txt."));

    give.set(null);
    PanelTestSupport.settle(() -> d.load(file));
    Assert.assertEquals("cancelled: the rows stay", "B@S,H(2),,2.01565", d.getNewText());
  }

  /** Remove takes out the selected rows; OK gives the rows' text. */
  @Test
  public void okGivesTheRowsText() throws Exception {
    final CustomModsEditorDialog d = open("A@K,C(1),,12.0;B@S,H(2),,2.01565");
    PanelTestSupport.settle(() -> {
      d.getTable().setRowSelectionInterval(0, 0);
      d.removeRows();
      d.onOk();
    });
    Assert.assertEquals("B@S,H(2),,2.01565", d.getResult());
  }

  /**
   * The modifications ticked in a file replace the rows, or are added after them but for those the rows have as
   * written, an entry the file repeats once, as the status line says; the rows added are copies, so that changing
   * them leaves the file's as they were.
   */
  @Test
  public void addingRowsReplacesOrAddsTheRows() throws Exception {
    final CustomModsEditorDialog d = open("A@K,C(1),,12.0");
    final List<Row> mods = CustomModsModel.rowsOf("A@K,C(1),,12.0;B@S,H(2),,2.01565;B@S,H(2),,2.01565");
    PanelTestSupport.settle(() -> d.addRows(mods, "mods.txt", false));
    Assert.assertEquals("A@K,C(1),,12.0;B@S,H(2),,2.01565", d.getNewText());
    Assert.assertArrayEquals(new int[]{1}, d.getTable().getSelectedRows());
    Assert.assertNotSame(mods.get(1), d.getModel().rows().get(1));
    Assert.assertTrue(d.getStatusText(), d.getStatusText().contains("Added B from mods.txt. 1 was in the rows "
        + "already. 1 repeat of an entry in mods.txt left out."));
    PanelTestSupport.settle(() -> d.addRows(CustomModsModel.rowsOf("C@n,C(1)O(-1),,-3.9949"), "other.txt", true));
    Assert.assertEquals("C@n,C(1)O(-1),,-3.9949", d.getNewText());
    Assert.assertTrue(d.getStatusText(), d.getStatusText().contains("Replaced the rows with C from other.txt."));
  }

  /** Rows that are all blank, such as one Add row left empty, give way to the modifications added. */
  @Test
  public void addingRowsDropsRowsThatAreAllBlank() throws Exception {
    final CustomModsEditorDialog d = open("");
    PanelTestSupport.settle(() -> {
      d.addRow();
      if (d.getTable().getCellEditor() != null) {
        d.getTable().getCellEditor().cancelCellEditing();
      }
    });
    Assert.assertEquals(1, d.getTable().getRowCount());
    PanelTestSupport.settle(() -> d.addRows(CustomModsModel.rowsOf("A@K,C(1),,12.0;B@S,H(2),,2.01565"), "mods.txt",
        false));
    Assert.assertEquals(2, d.getTable().getRowCount());
    Assert.assertEquals("A@K,C(1),,12.0;B@S,H(2),,2.01565", d.getNewText());
    Assert.assertTrue(d.getStatusText(), d.getStatusText().contains("Added 2 modifications from mods.txt."));
  }

  /**
   * A row whose Active box is cleared stays in the table but leaves the new text, and its problems no longer hold OK
   * back; ticking it puts it back.
   */
  @Test
  public void anInactiveRowLeavesTheField() throws Exception {
    final CustomModsEditorDialog d = open("A@K,C(1),,12.0;B@S,H(2),,2.01565");
    Assert.assertEquals(Boolean.TRUE, d.getTable().getValueAt(0, CustomModsEditorDialog.COL_ACTIVE));
    Assert.assertEquals(Boolean.class, d.getTable().getColumnClass(CustomModsEditorDialog.COL_ACTIVE));
    PanelTestSupport.settle(() -> d.getTable().setValueAt(false, 0, CustomModsEditorDialog.COL_ACTIVE));
    Assert.assertEquals(2, d.getTable().getRowCount());
    Assert.assertEquals("B@S,H(2),,2.01565", d.getNewText());
    Assert.assertTrue(d.getStatusText(), d.getStatusText().contains("1 of 2 modifications active"));

    // a row FragCast would refuse holds OK back only while it is active
    PanelTestSupport.settle(() -> d.getTable().setValueAt("", 0,
        CustomModsEditorDialog.column(CustomModsModel.COL_SITES)));
    PanelTestSupport.settle(d::onOk);
    Assert.assertEquals("B@S,H(2),,2.01565", d.getResult());
  }

  /** Activate and Deactivate set the selected rows, or every row with none selected; Space toggles the selected. */
  @Test
  public void activateAndDeactivateSetTheSelectedRows() throws Exception {
    final CustomModsEditorDialog d = open("A@K,C(1),,12.0;B@S,H(2),,2.01565;C@n,C(1)O(-1),,-3.9949");
    PanelTestSupport.settle(() -> {
      d.getTable().setRowSelectionInterval(0, 0);
      d.getTable().addRowSelectionInterval(2, 2);
      d.setActive(false);
    });
    Assert.assertEquals("B@S,H(2),,2.01565", d.getNewText());
    Assert.assertArrayEquals("the selection stays", new int[]{0, 2}, d.getTable().getSelectedRows());
    Assert.assertTrue(d.getStatusText(), d.getStatusText().contains("Made 2 rows inactive"));

    // one inactive among the selected: Space makes them all active
    PanelTestSupport.settle(() -> {
      d.getTable().setRowSelectionInterval(1, 2);
      d.toggleActive();
    });
    Assert.assertEquals("B@S,H(2),,2.01565;C@n,C(1)O(-1),,-3.9949", d.getNewText());
    PanelTestSupport.settle(d::toggleActive);
    Assert.assertEquals("", d.getNewText());

    PanelTestSupport.settle(() -> {
      d.getTable().clearSelection();
      d.setActive(true);
    });
    Assert.assertEquals("A@K,C(1),,12.0;B@S,H(2),,2.01565;C@n,C(1)O(-1),,-3.9949", d.getNewText());
  }

  /** A box set in one of several selected rows sets them all; in a row alone, or one not selected, just that one. */
  @Test
  public void theBoxOfOneOfSeveralSelectedRowsSetsThemAll() throws Exception {
    final CustomModsEditorDialog d = open("A@K,C(1),,12.0;B@S,H(2),,2.01565;C@n,C(1)O(-1),,-3.9949");
    PanelTestSupport.settle(() -> {
      d.getTable().setRowSelectionInterval(0, 1);
      d.getTable().setValueAt(false, 1, CustomModsEditorDialog.COL_ACTIVE);
    });
    Assert.assertEquals("C@n,C(1)O(-1),,-3.9949", d.getNewText());
    PanelTestSupport.settle(() -> d.getTable().setValueAt(true, 0, CustomModsEditorDialog.COL_ACTIVE));
    Assert.assertEquals("A@K,C(1),,12.0;B@S,H(2),,2.01565;C@n,C(1)O(-1),,-3.9949", d.getNewText());
    PanelTestSupport.settle(() -> d.getTable().setValueAt(false, 2, CustomModsEditorDialog.COL_ACTIVE));
    Assert.assertEquals("a row not selected is set alone", "A@K,C(1),,12.0;B@S,H(2),,2.01565", d.getNewText());
  }

  /** Move up and down move each selected row one place, rows apart staying apart, rows at the edge staying. */
  @Test
  public void movingKeepsRowsApartApart() throws Exception {
    final CustomModsEditorDialog d = open("A@K,,,1;B@K,,,2;C@K,,,3;D@K,,,4;E@K,,,5");
    PanelTestSupport.settle(() -> {
      d.getTable().setRowSelectionInterval(1, 1);
      d.getTable().addRowSelectionInterval(3, 3);
      d.moveRows(-1);
    });
    Assert.assertEquals("B@K,,,2;A@K,,,1;D@K,,,4;C@K,,,3;E@K,,,5", d.getNewText());
    Assert.assertArrayEquals(new int[]{0, 2}, d.getTable().getSelectedRows());
    // the first is at the top: it stays, and the other moves up to it
    PanelTestSupport.settle(() -> d.moveRows(-1));
    Assert.assertEquals("B@K,,,2;D@K,,,4;A@K,,,1;C@K,,,3;E@K,,,5", d.getNewText());
    Assert.assertArrayEquals(new int[]{0, 1}, d.getTable().getSelectedRows());
    PanelTestSupport.settle(() -> d.moveRows(1));
    Assert.assertEquals("A@K,,,1;B@K,,,2;D@K,,,4;C@K,,,3;E@K,,,5", d.getNewText());
    Assert.assertArrayEquals(new int[]{1, 2}, d.getTable().getSelectedRows());
  }

  /**
   * OK keeps the inactive rows, and the window opens on them again: in their places while the field is as OK left it,
   * after the field's modifications once it changed; OK with none inactive keeps nothing.
   */
  @Test
  public void theInactiveRowsComeBackTheNextTime() throws Exception {
    final CustomModsEditorDialog first = open("A@K,C(1),,12.0;B@S,H(2),,2.01565;C@n,C(1)O(-1),,-3.9949");
    PanelTestSupport.settle(() -> {
      first.getTable().setValueAt(false, 1, CustomModsEditorDialog.COL_ACTIVE);
      first.onOk();
    });
    Assert.assertEquals("A@K,C(1),,12.0;C@n,C(1)O(-1),,-3.9949", first.getResult());

    final CustomModsEditorDialog same = open(first.getResult());
    Assert.assertEquals(List.of("A@K,C(1),,12.0", "B@S,H(2),,2.01565", "C@n,C(1)O(-1),,-3.9949"), entries(same));
    Assert.assertEquals(Boolean.FALSE, same.getTable().getValueAt(1, CustomModsEditorDialog.COL_ACTIVE));
    Assert.assertEquals("A@K,C(1),,12.0;C@n,C(1)O(-1),,-3.9949", same.getNewText());
    Assert.assertTrue(same.getStatusText(), same.getStatusText().contains("1 inactive row is back from the last "
        + "time"));
    PanelTestSupport.settle(same::dispose);

    final CustomModsEditorDialog changed = open("D@K,C(2),,24.0");
    Assert.assertEquals(List.of("D@K,C(2),,24.0", "B@S,H(2),,2.01565"), entries(changed));
    Assert.assertEquals("D@K,C(2),,24.0", changed.getNewText());
    PanelTestSupport.settle(() -> {
      changed.getTable().setValueAt(true, 1, CustomModsEditorDialog.COL_ACTIVE);
      changed.onOk();
    });
    Assert.assertEquals("D@K,C(2),,24.0;B@S,H(2),,2.01565", changed.getResult());
    Assert.assertTrue("none inactive: nothing kept", memory.tables.isEmpty());
  }

  /** A modification added that an inactive row has as written makes that row active, and selects it. */
  @Test
  public void addingAModificationOfAnInactiveRowMakesItActive() throws Exception {
    final CustomModsEditorDialog d = open("A@K,C(1),,12.0;B@S,H(2),,2.01565");
    PanelTestSupport.settle(() -> {
      d.getTable().setValueAt(false, 1, CustomModsEditorDialog.COL_ACTIVE);
      d.addRows(CustomModsModel.rowsOf("B@S,H(2),,2.01565"), "mods.txt", false);
    });
    Assert.assertEquals(2, d.getTable().getRowCount());
    Assert.assertEquals("A@K,C(1),,12.0;B@S,H(2),,2.01565", d.getNewText());
    Assert.assertArrayEquals(new int[]{1}, d.getTable().getSelectedRows());
    Assert.assertTrue(d.getStatusText(), d.getStatusText().contains("Made 1 inactive row that had one active."));
  }

  /**
   * Add to MSFragger tab shows what it would do, tried on a copy of the table, which stays as it was; adding writes
   * the table: one row per mass, a disabled row of the mass enabled, an empty row taken for a new one.
   */
  @Test
  public void addToMsfraggerWritesTheVariableModifications() throws Exception {
    final CustomModsEditorDialog d = open("Label@STY,C(1),,436.22565;Man5@N,C(46)H(76)N(2)O(35),,1216.42286;"
        + "Man5b@ST,C(46)H(76)N(2)O(35),,1216.42286;Pyro@n,C(1)O(-1),,-3.9949");
    final List<String> skipped = new ArrayList<>();
    final List<MsfraggerMod> mods = d.getModel().msfraggerMods(List.of(0, 1, 2, 3), CommonMods.MASS_TOLERANCE,
        skipped);
    final AtomicReference<CustomModsEditorDialog.MsfraggerPreview> preview = new AtomicReference<>();
    SwingUtilities.invokeAndWait(() -> preview.set(new CustomModsEditorDialog.MsfraggerPreview(varMods, mods,
        skipped)));
    Assert.assertEquals(List.of(VarAction.ENABLE_DISABLED, VarAction.ADD_TO_EMPTY_ROW, VarAction.ADD_TO_EMPTY_ROW),
        preview.get().plans().stream().map(p -> p.action).toList());
    Assert.assertTrue(preview.get().list.getText().contains("<b>Man5/Man5b</b> 1216.42286 NST, max 1: goes in "
        + "empty row 3"));
    Assert.assertTrue(preview.get().list.getText().contains("<b>Label</b> 436.22565 STY, max 1: enables row 2, "
        + "which has it disabled"));
    Assert.assertFalse(preview.get().replace.isVisible());
    Assert.assertEquals("Set 3 of the MSFragger tab's variable modifications, in rows 2, 3, 4.",
        CustomModsEditorDialog.msfraggerSummary(preview.get().plans(), false));
    Assert.assertEquals(false, varMods.getValueAt(1, 0));
    Assert.assertNull(varMods.getValueAt(2, 1));

    PanelTestSupport.settle(() -> d.addToMsfragger(varMods, preview.get().varMods(), preview.get().replace()));
    Assert.assertEquals(true, varMods.getValueAt(1, 0));
    Assert.assertEquals("NST", varMods.getValueAt(2, 1));
    Assert.assertEquals("n^", varMods.getValueAt(3, 1));
    Assert.assertEquals(-3.9949f, (Float) varMods.getValueAt(3, 2), 1e-6f);
    // adding them again changes nothing
    Assert.assertEquals("Changed nothing in the MSFragger tab's variable modifications. 3 were enabled there already.",
        CustomModsEditorDialog.msfraggerSummary(preview.get().plans(), false));
  }
}
