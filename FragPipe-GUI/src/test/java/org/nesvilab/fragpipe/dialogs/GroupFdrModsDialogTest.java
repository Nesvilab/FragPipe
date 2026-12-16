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
import java.awt.GraphicsEnvironment;
import java.awt.Rectangle;
import java.awt.event.InputEvent;
import java.awt.event.MouseEvent;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;
import javax.swing.JButton;
import javax.swing.JComponent;
import javax.swing.JTable;
import javax.swing.SwingUtilities;
import javax.swing.TransferHandler;
import javax.swing.UIManager;
import org.junit.After;
import org.junit.Assert;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.dialogs.GroupFdrModsDialog.SideTable;
import org.nesvilab.fragpipe.tools.fragger.Mod;
import org.nesvilab.fragpipe.tools.modtag.ModTagModel;
import org.nesvilab.fragpipe.tools.modtag.ModTagRow;
import org.nesvilab.fragpipe.tools.modtag.ModTagTool;
import org.nesvilab.fragpipe.tools.ptmprophetrs.PtmModsUtils;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * The dialog that splits MSFragger's variable modifications and mass offsets between Common and Rare for Philosopher's
 * modification group FDR: every row is in one table or the other, rows move both ways, and OK gives the Common list.
 */
public class GroupFdrModsDialogTest {

  /** Oxidation, phospho, protein N-terminal acetylation and GG; and a mass offset of 0.984 on N and Q. */
  private static final List<Mod> VAR_MODS = List.of(new Mod(15.9949f, "M", true, 3),
      new Mod(79.96633f, "STY", true, 3), new Mod(42.0106f, "[^", true, 1), new Mod(114.04293f, "K", true, 2));
  private static final List<Mod> OFFSETS = List.of(new Mod(0.984016f, "NQ", true, 1));

  private GroupFdrModsDialog dialog;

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

  private GroupFdrModsDialog open(String value) throws Exception {
    return open(VAR_MODS, OFFSETS, value);
  }

  private GroupFdrModsDialog open(List<Mod> varMods, List<Mod> offsets, String value) throws Exception {
    final ModTagModel model = ModTagModel.of(ModTagTool.PHILOSOPHER_GROUP_FDR,
        PtmModsUtils.entries(varMods, offsets), Map.of(), List.of(), null);
    dialog = PanelTestSupport.build(() -> new GroupFdrModsDialog(null, model, value));
    return dialog;
  }

  private static List<String> masses(GroupFdrModsDialog.SideTable table) throws Exception {
    final AtomicReference<List<String>> masses = new AtomicReference<>();
    SwingUtilities.invokeAndWait(() -> {
      final List<String> list = new ArrayList<>();
      for (int v = 0; v < table.getRowCount(); v++) {
        list.add(table.rowAtView(v).massText);
      }
      masses.set(list);
    });
    return masses.get();
  }

  private static ModTagRow row(GroupFdrModsDialog d, String massText) {
    return d.getModel().rows().stream().filter(r -> r.massText.equals(massText)).findFirst().orElseThrow();
  }

  private static JButton button(GroupFdrModsDialog d, String text) {
    return (JButton) PanelTestSupport.descendants(d.getContentPane()).stream()
        .filter(c -> c instanceof JButton && text.equals(((JButton) c).getText()))
        .findFirst().orElseThrow();
  }

  /** Each line of {@code table}: the row's mass and the line's sites. */
  private static List<String> lines(SideTable table) throws Exception {
    final AtomicReference<List<String>> lines = new AtomicReference<>();
    SwingUtilities.invokeAndWait(() -> {
      final List<String> list = new ArrayList<>();
      for (int v = 0; v < table.getRowCount(); v++) {
        final GroupFdrModsDialog.Entry e = table.entryAtView(v);
        Assert.assertEquals(e.sites(), table.getValueAt(v, table.convertColumnIndexToView(GroupFdrModsDialog.COL_SITES)));
        list.add(e.row().massText + " " + e.sites());
      }
      lines.set(list);
    });
    return lines.get();
  }

  private static List<String> selected(SideTable table) {
    return table.selectedRows().stream().map(r -> r.massText).toList();
  }

  /** A left-button mouse event on the middle of {@code viewRow}'s second cell, {@code dy} pixels below it. */
  private static void mouse(JTable t, int id, int viewRow, int dy) {
    final Rectangle cell = t.getCellRect(viewRow, 1, true);
    final int x = cell.x + cell.width / 2;
    final int y = cell.y + cell.height / 2 + dy;
    final int modifiers = id == MouseEvent.MOUSE_RELEASED ? 0 : InputEvent.BUTTON1_DOWN_MASK;
    final int button = id == MouseEvent.MOUSE_DRAGGED ? MouseEvent.NOBUTTON : MouseEvent.BUTTON1;
    t.dispatchEvent(new MouseEvent(t, id, System.currentTimeMillis(), modifiers, x, y, 1, false, button));
  }

  /**
   * Counts the drags {@code t} starts, in place of its own handler, which would start a drag and drop of the system:
   * the handler's drop then moves the rows ({@link GroupFdrModsDialog#moveRows}).
   */
  private static AtomicInteger countDrags(JTable t) {
    final AtomicInteger drags = new AtomicInteger();
    final TransferHandler own = t.getTransferHandler();
    t.setTransferHandler(new TransferHandler() {
      @Override
      public int getSourceActions(JComponent c) {
        return own.getSourceActions(c);
      }

      @Override
      public void exportAsDrag(JComponent comp, InputEvent e, int action) {
        drags.incrementAndGet();
      }
    });
    return drags;
  }

  /**
   * A selected row is selected to Swing too, which paints it as selected and starts a drag on it; both tables paint
   * their selection in a focused table's colors, whichever has the focus.
   */
  @Test
  public void theSelectedRowsAreHighlightedInBothTables() throws Exception {
    final GroupFdrModsDialog d = open("M:15.9949,n:42.0106");
    PanelTestSupport.settle(() -> {
      d.commonTable.selectRows(List.of(row(d, "42.0106")));
      d.rareTable.selectRows(List.of(row(d, "114.04293"), row(d, "0.984016")));
    });
    final Color selection = UIManager.getColor("Table.selectionBackground");
    SwingUtilities.invokeAndWait(() -> {
      for (SideTable t : List.of(d.commonTable, d.rareTable)) {
        for (int v = 0; v < t.getRowCount(); v++) {
          final boolean isSelected = t.isRowSelected(v);
          Assert.assertEquals(t.getName() + " row " + v, isSelected, t.isCellSelected(v, 0));
          for (int c = 0; c < t.getColumnCount(); c++) {
            final Component cell = t.prepareRenderer(t.getCellRenderer(v, c), v, c);
            Assert.assertEquals(t.getName() + " row " + v + " column " + c, isSelected,
                selection.equals(cell.getBackground()));
          }
        }
      }
    });
    Assert.assertEquals(List.of("42.0106"), selected(d.commonTable));
    Assert.assertEquals(List.of("114.04293", "0.984016"), selected(d.rareTable));
  }

  /** A drag from an unselected row selects the rows it passes over, and moves nothing. */
  @Test
  public void aDragFromAnUnselectedRowSelectsRows() throws Exception {
    final GroupFdrModsDialog d = open("M:15.9949,n:42.0106");
    final SideTable t = d.rareTable;
    final AtomicInteger drags = countDrags(t);
    PanelTestSupport.settle(() -> {
      mouse(t, MouseEvent.MOUSE_PRESSED, 0, 0);
      mouse(t, MouseEvent.MOUSE_DRAGGED, 1, 0);
      mouse(t, MouseEvent.MOUSE_DRAGGED, 2, 0);
      mouse(t, MouseEvent.MOUSE_RELEASED, 2, 0);
    });
    Assert.assertEquals(List.of("79.96633", "114.04293", "0.984016"), selected(t));
    Assert.assertEquals(0, drags.get());
    Assert.assertEquals("nothing moved", List.of("15.9949", "42.0106"), masses(d.commonTable));
  }

  /** A press on a selected row and a drag starts the drag of the selection, which it leaves as it was. */
  @Test
  public void aDragFromASelectedRowDragsTheSelection() throws Exception {
    final GroupFdrModsDialog d = open("M:15.9949,n:42.0106");
    final SideTable t = d.rareTable;
    PanelTestSupport.settle(() -> t.selectRows(List.of(row(d, "79.96633"), row(d, "0.984016"))));
    final AtomicInteger drags = countDrags(t);
    PanelTestSupport.settle(() -> {
      mouse(t, MouseEvent.MOUSE_PRESSED, 2, 0);
      mouse(t, MouseEvent.MOUSE_DRAGGED, 2, 6);
      mouse(t, MouseEvent.MOUSE_DRAGGED, 2, 30);
      mouse(t, MouseEvent.MOUSE_RELEASED, 2, 30);
    });
    Assert.assertEquals(1, drags.get());
    Assert.assertEquals(List.of("79.96633", "0.984016"), selected(t));
  }

  /** The field's list starts in Common and every other row in Rare, in the order of the MSFragger tab. */
  @Test
  public void theFieldsListIsCommonAndTheRestRare() throws Exception {
    final GroupFdrModsDialog d = open("M:15.9949,n:42.0106");
    Assert.assertEquals(List.of("15.9949", "42.0106"), masses(d.commonTable));
    Assert.assertEquals(List.of("79.96633", "114.04293", "0.984016"), masses(d.rareTable));
    Assert.assertEquals("M:15.9949,n:42.0106", d.getNewText());
    Assert.assertNull("nothing until OK", d.getResult());
  }

  @Test
  public void anEmptyFieldPutsEveryRowInRare() throws Exception {
    final GroupFdrModsDialog d = open("");
    Assert.assertEquals(List.of(), masses(d.commonTable));
    Assert.assertEquals(5, masses(d.rareTable).size());
    Assert.assertEquals("", d.getNewText());
  }

  /** The dialog shows no likely name: Philosopher matches sites and masses only. */
  @Test
  public void theTablesShowMassSitesAndWhereTheRowIsFrom() throws Exception {
    final GroupFdrModsDialog d = open("");
    final List<String> columns = new ArrayList<>();
    for (int c = 0; c < d.rareTable.getColumnCount(); c++) {
      columns.add(d.rareTable.getColumnName(c));
    }
    Assert.assertEquals(List.of("Mass (Da)", "Sites", "MSFragger sites", "From"), columns);
    Assert.assertEquals(ModTagRow.Kind.OFFSET.label, GroupFdrModsDialog.from(row(d, "0.984016")));
  }

  @Test
  public void rowsMoveBothWays() throws Exception {
    final GroupFdrModsDialog d = open("M:15.9949");
    PanelTestSupport.settle(() -> d.moveRows(List.of(row(d, "79.96633"), row(d, "0.984016")), true));
    Assert.assertEquals(List.of("15.9949", "79.96633", "0.984016"), masses(d.commonTable));
    Assert.assertEquals("M:15.9949,S:79.9663,T:79.9663,Y:79.9663,N:0.9840,Q:0.9840", d.getNewText());
    Assert.assertEquals("the moved rows are selected where they went", List.of("79.96633", "0.984016"),
        d.commonTable.selectedRows().stream().map(r -> r.massText).toList());

    PanelTestSupport.settle(() -> d.moveRows(List.of(row(d, "15.9949")), false));
    Assert.assertEquals(List.of("79.96633", "0.984016"), masses(d.commonTable));
    Assert.assertTrue(masses(d.rareTable).contains("15.9949"));
    Assert.assertEquals("S:79.9663,T:79.9663,Y:79.9663,N:0.9840,Q:0.9840", d.getNewText());
  }

  /** Swap selected moves the selected rows of each table to the other at once. */
  @Test
  public void swapSelectedMovesEachSelectedRowToTheOtherTable() throws Exception {
    final GroupFdrModsDialog d = open("M:15.9949,n:42.0106");
    Assert.assertFalse(d.btnSwap.isEnabled());
    PanelTestSupport.settle(() -> {
      d.commonTable.selectRows(List.of(row(d, "42.0106")));
      d.rareTable.selectRows(List.of(row(d, "114.04293")));
    });
    Assert.assertTrue(d.btnSwap.isEnabled());
    Assert.assertTrue(d.btnToRare.isEnabled());
    Assert.assertTrue(d.btnToCommon.isEnabled());
    PanelTestSupport.settle(d::swapSelected);
    Assert.assertEquals(List.of("15.9949", "114.04293"), masses(d.commonTable));
    Assert.assertEquals(List.of("79.96633", "42.0106", "0.984016"), masses(d.rareTable));
    Assert.assertEquals("M:15.9949,K:114.0429", d.getNewText());
  }

  /** Select all, then Swap selected, turns the split around. */
  @Test
  public void selectAllThenSwapTurnsTheSplitAround() throws Exception {
    final GroupFdrModsDialog d = open("M:15.9949,n:42.0106");
    PanelTestSupport.settle(() -> button(d, "Select all").doClick());
    Assert.assertEquals(2, d.commonTable.getSelectedRowCount());
    Assert.assertEquals(3, d.rareTable.getSelectedRowCount());
    PanelTestSupport.settle(() -> button(d, "Swap selected").doClick());
    Assert.assertEquals(List.of("79.96633", "114.04293", "0.984016"), masses(d.commonTable));
    Assert.assertEquals(List.of("15.9949", "42.0106"), masses(d.rareTable));
    PanelTestSupport.settle(() -> button(d, "Select none").doClick());
    Assert.assertEquals(0, d.commonTable.getSelectedRowCount() + d.rareTable.getSelectedRowCount());
    Assert.assertFalse(d.btnSwap.isEnabled());
  }

  /** The find row highlights the rows on the sites typed, and moves them all. */
  @Test
  public void theMatchingRowsMoveTogether() throws Exception {
    final GroupFdrModsDialog d = open("");
    final JButton toCommon = button(d, "Matching to Common");
    Assert.assertFalse(toCommon.isEnabled());
    PanelTestSupport.settle(() -> d.uiFilterSites.setText("NK"));
    Assert.assertTrue(toCommon.isEnabled());
    PanelTestSupport.settle(toCommon::doClick);
    Assert.assertEquals("only the sites typed: N of the offset on N and Q", List.of("114.04293 K", "0.984016 N"),
        lines(d.commonTable));
    Assert.assertTrue(lines(d.rareTable).contains("0.984016 Q"));
    Assert.assertEquals("K:114.0429,N:0.9840", d.getNewText());
    PanelTestSupport.settle(() -> button(d, "Matching to Rare").doClick());
    Assert.assertEquals(List.of(), masses(d.commonTable));
    Assert.assertTrue("its sites together again", lines(d.rareTable).contains("0.984016 NQ"));
  }

  /**
   * Oxidation on M and W: Split sites shows it one line per site, in both lists, so that M moves to Common alone and W
   * stays Rare; Join sites puts its lines in each list together again, where they are.
   */
  @Test
  public void aModificationCanBeCommonOnSomeSitesAndRareOnOthers() throws Exception {
    final GroupFdrModsDialog d = open(List.of(new Mod(15.9949f, "MW", true, 3), new Mod(79.96633f, "STY", true, 3)),
        List.of(), "");
    Assert.assertEquals(List.of("15.9949 MW", "79.96633 STY"), lines(d.rareTable));
    Assert.assertFalse(d.btnSplit.isEnabled());
    PanelTestSupport.settle(() -> d.rareTable.selectRows(List.of(row(d, "15.9949"))));
    Assert.assertTrue(d.btnSplit.isEnabled());
    Assert.assertFalse(d.btnJoin.isEnabled());

    PanelTestSupport.settle(() -> button(d, "Split sites").doClick());
    Assert.assertEquals(List.of("15.9949 M", "15.9949 W", "79.96633 STY"), lines(d.rareTable));
    Assert.assertEquals("its sites stay selected", 2, d.rareTable.getSelectedRowCount());
    Assert.assertFalse("one site each", d.btnSplit.isEnabled());
    Assert.assertTrue(d.btnJoin.isEnabled());

    PanelTestSupport.settle(() -> d.moveEntries(List.of(d.rareTable.entryAtView(0)), true));
    Assert.assertEquals(List.of("15.9949 M"), lines(d.commonTable));
    Assert.assertEquals(List.of("15.9949 W", "79.96633 STY"), lines(d.rareTable));
    Assert.assertEquals("M:15.9949", d.getNewText());

    PanelTestSupport.settle(() -> {
      d.rareTable.selectRows(List.of(row(d, "15.9949")));
      button(d, "Join sites").doClick();
    });
    Assert.assertEquals("one site in each list: nothing to put together", List.of("15.9949 M"),
        lines(d.commonTable));
    Assert.assertFalse(d.btnJoin.isEnabled());
    PanelTestSupport.settle(() -> d.moveRows(List.of(row(d, "15.9949")), true));
    Assert.assertEquals("moved whole, one line", List.of("15.9949 MW"), lines(d.commonTable));
    Assert.assertEquals("M:15.9949,W:15.9949", d.getNewText());
  }

  /** A list that names a modification on some of its sites opens with it Common on them and Rare on the others. */
  @Test
  public void aListOnSomeSitesOpensWithTheModificationInBothLists() throws Exception {
    final GroupFdrModsDialog d = open("S:79.9663,M:15.9949");
    Assert.assertEquals(List.of("15.9949 M", "79.96633 S"), lines(d.commonTable));
    Assert.assertEquals(List.of("79.96633 TY", "42.0106 n", "114.04293 K", "0.984016 NQ"), lines(d.rareTable));
    Assert.assertEquals("M:15.9949,S:79.9663", d.getNewText());
  }

  /** Swap selected moves the sites of each selected line: a modification in both lists changes places in them. */
  @Test
  public void swapSelectedSwapsTheSitesOfAModificationInBothLists() throws Exception {
    final GroupFdrModsDialog d = open("S:79.9663");
    PanelTestSupport.settle(() -> {
      d.commonTable.selectRows(List.of(row(d, "79.96633")));
      d.rareTable.selectRows(List.of(row(d, "79.96633")));
    });
    PanelTestSupport.settle(d::swapSelected);
    Assert.assertEquals(List.of("79.96633 TY"), lines(d.commonTable));
    Assert.assertTrue(lines(d.rareTable).contains("79.96633 S"));
    Assert.assertEquals("T:79.9663,Y:79.9663", d.getNewText());
    Assert.assertEquals(List.of("79.96633"), selected(d.commonTable));
    Assert.assertEquals(List.of("79.96633"), selected(d.rareTable));
  }

  /** The finder moves only the sites typed: S makes phospho Common on S and leaves T and Y Rare. */
  @Test
  public void theFinderMovesOnlyTheSitesTyped() throws Exception {
    final GroupFdrModsDialog d = open("");
    PanelTestSupport.settle(() -> d.uiFilterSites.setText("S"));
    PanelTestSupport.settle(() -> button(d, "Matching to Common").doClick());
    Assert.assertEquals(List.of("79.96633 S"), lines(d.commonTable));
    Assert.assertTrue(lines(d.rareTable).contains("79.96633 TY"));
    Assert.assertEquals("S:79.9663", d.getNewText());
    Assert.assertFalse("nothing in Rare is on S now", button(d, "Matching to Common").isEnabled());
  }

  /** A part of the field's list that matches no row stays Common, from the field, until it is moved to Rare. */
  @Test
  public void aPartNoRowMatchesIsKeptUntilMovedToRare() throws Exception {
    final GroupFdrModsDialog d = open("M:15.9949,W:3.9949");
    Assert.assertEquals(2, d.commonTable.getRowCount());
    Assert.assertEquals("15.9949", d.commonTable.rowAtView(0).massText);
    final ModTagRow field = d.commonTable.rowAtView(1);
    Assert.assertFalse(field.isFromMsfragger());
    Assert.assertEquals("W:3.9949", d.getModel().tagText(field));
    Assert.assertEquals("Not on MSFragger tab", GroupFdrModsDialog.from(field));
    Assert.assertEquals("M:15.9949,W:3.9949", d.getNewText());
    PanelTestSupport.settle(() -> d.moveRows(List.of(field), false));
    Assert.assertEquals("M:15.9949", d.getNewText());
  }

  @Test
  public void okGivesTheCommonList() throws Exception {
    final GroupFdrModsDialog d = open("M:15.9949");
    PanelTestSupport.settle(() -> {
      d.moveRows(List.of(row(d, "42.0106")), true);
      d.onOk();
    });
    Assert.assertEquals("M:15.9949,n:42.0106", d.getResult());
  }
}
