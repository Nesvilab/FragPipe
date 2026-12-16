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

import java.awt.GraphicsEnvironment;
import java.awt.Rectangle;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.TreeMap;
import javax.swing.JFrame;
import javax.swing.JTable;
import javax.swing.JViewport;
import javax.swing.SwingUtilities;
import org.junit.Assert;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.dialogs.MassOffsetsAssignDialog.Operation;
import org.nesvilab.fragpipe.tools.fragger.CommonMassOffsets;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetRow;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetsCheck.Context;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetsFile;
import org.nesvilab.fragpipe.util.MassOffsetUtils;
import org.nesvilab.fragpipe.util.MassOffsetUtils.MassOffset;

/**
 * The mass offset editor: adding rows to large tables (the bundled glyco workflows carry 250-900 offsets, far more
 * than the table shows), pasting masses, setting sites and ions for many rows, and loading files.
 */
public class MassOffsetsEditorDialogTest {

  private static final int MANY_ROWS = 250;

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  private interface DialogCheck {
    void run(MassOffsetsEditorDialog dialog, JTable table) throws Exception;
  }

  private static List<MassOffset> offsets(int n) {
    List<MassOffset> offsets = new ArrayList<>(n);
    offsets.add(new MassOffset(0));
    for (int i = 1; i < n; i++) {
      offsets.add(new MassOffset(i + 1.0, "ST", new double[]{204.08667}, new double[0], new double[0]));
    }
    return offsets;
  }

  /** Builds the dialog on the EDT and lays it out without showing it (it is modal) */
  private static void withDialog(List<MassOffset> offsets, Context ctx, DialogCheck check) throws Exception {
    Throwable[] failure = new Throwable[1];
    SwingUtilities.invokeAndWait(() -> {
      JFrame parent = new JFrame();
      MassOffsetsEditorDialog dialog = new MassOffsetsEditorDialog(parent, offsets, true, ctx);
      try {
        dialog.pack();
        dialog.validate();
        check.run(dialog, dialog.getTable());
      } catch (Throwable t) {
        failure[0] = t;
      } finally {
        dialog.dispose();
        parent.dispose();
      }
    });
    if (failure[0] != null) {
      throw new AssertionError(failure[0]);
    }
  }

  private static Rectangle viewRect(JTable table) {
    JViewport vp = (JViewport) SwingUtilities.getAncestorOfClass(JViewport.class, table);
    Assert.assertNotNull("table is expected to live in a scroll pane", vp);
    return vp.getViewRect();
  }

  @Test
  public void addRowBringsTheNewRowIntoViewOfALargeTable() throws Exception {
    withDialog(offsets(MANY_ROWS), Context.none(), (dialog, table) -> {
      int before = dialog.getModel().getRowCount();
      dialog.addRow();
      if (table.isEditing()) {
        table.getCellEditor().cancelCellEditing();
      }
      Assert.assertEquals(before + 1, dialog.getModel().getRowCount());
      int added = dialog.getModel().getRowCount() - 1;
      Assert.assertEquals(added, table.getSelectedRow());
      Assert.assertTrue("the added row must be scrolled into view", viewRect(table).intersects(table.getCellRect(added, 0, true)));
    });
  }

  @Test
  public void addRowInsertsBelowTheSelectedRow() throws Exception {
    withDialog(offsets(MANY_ROWS), Context.none(), (dialog, table) -> {
      table.setRowSelectionInterval(10, 10);
      dialog.addRow();
      if (table.isEditing()) {
        table.getCellEditor().cancelCellEditing();
      }
      Assert.assertEquals(11, table.getSelectedRow());
      Assert.assertTrue(dialog.getModel().getRow(11).isBlank());
      Assert.assertTrue(viewRect(table).intersects(table.getCellRect(11, 0, true)));
    });
  }

  @Test
  public void commonOffsetsAreAddedAtTheEndForTheAdjustSetting() throws Exception {
    Context ctx = new Context();
    ctx.fixedMods = Collections.singletonMap('C', 57.02146);
    withDialog(offsets(3), ctx, (dialog, table) -> {
      CommonMassOffsets.Entry deamidation = common("Deamidation (NQ) / carboxymethyl (C)");
      int before = dialog.getModel().getRowCount();
      // adjusting for fixed modifications: full modifications, 0.984 on NQ and 58.00546 on unmodified C
      dialog.addCommonOffset(deamidation);
      Assert.assertEquals(before + 2, dialog.getModel().getRowCount());
      Assert.assertEquals("NQ", dialog.getModel().getRow(before).sites);
      Assert.assertEquals("C", dialog.getModel().getRow(before + 1).sites);
      Assert.assertEquals(58.00546, dialog.getModel().getRow(before + 1).mass, 1e-5);
      Assert.assertArrayEquals(new int[]{before, before + 1}, table.getSelectedRows());
      // already there: nothing added
      dialog.addCommonOffset(deamidation);
      Assert.assertEquals(before + 2, dialog.getModel().getRowCount());

      // not adjusting: as the workflow searches it, a shift from carbamidomethyl C
      dialog.getAdjustCheck().setSelected(false);
      dialog.addCommonOffset(common("Oxidation (C)"));
      Assert.assertEquals(before + 3, dialog.getModel().getRowCount());
      Assert.assertEquals(-41.0265, dialog.getModel().getRow(before + 2).mass, 1e-5);
    });
  }

  private static CommonMassOffsets.Entry common(String name) {
    return CommonMassOffsets.ALL.stream().filter(e -> e.name.equals(name)).findFirst().orElseThrow(IllegalArgumentException::new);
  }

  @Test
  public void blankRowsAreNotSaved() throws Exception {
    withDialog(offsets(3), Context.none(), (dialog, table) -> {
      dialog.getModel().insertRow(1, new MassOffsetRow());
      dialog.onSave();
      Assert.assertNotNull(dialog.getResult());
      Assert.assertEquals(3, dialog.getResult().offsets.size());
      Assert.assertTrue(dialog.getResult().adjustForFixedMods);
    });
  }

  @Test
  public void pastedMassesAreAddedWithTheGivenSites() throws Exception {
    withDialog(offsets(2), Context.none(), (dialog, table) -> {
      MassOffsetsAssignDialog paste = MassOffsetsAssignDialog.createPaste(dialog, Collections.singleton("2"), "2\n79.96633, 15.9949\nabc");
      paste.setField(0, Operation.REPLACE, "STY");
      List<MassOffsetRow> rows = paste.getPastedRows();
      Assert.assertEquals("2 is already in the table, abc is not a mass", 2, rows.size());
      Assert.assertEquals("STY", rows.get(0).sites);
      dialog.addPasted(paste);
      paste.dispose();
      Assert.assertEquals(4, dialog.getModel().getRowCount());
      Assert.assertEquals(79.96633, dialog.getModel().getRow(2).mass, 1e-5);
      Assert.assertEquals("15.9949 is selected with the other new row", 2, table.getSelectedRowCount());
    });
  }

  @Test
  public void sitesAndIonsCanBeSetForSelectedRows() throws Exception {
    withDialog(offsets(5), Context.none(), (dialog, table) -> {
      MassOffsetsAssignDialog assign = MassOffsetsAssignDialog.createAssign(dialog, 2, 5);
      assign.setField(0, Operation.REPLACE, "{N[^P][ST]}");
      assign.setField(1, Operation.ADD, "366.13949");
      assign.setField(3, Operation.REPLACE, "203.07937");
      dialog.applyAssign(assign, new int[]{1, 2});
      assign.dispose();
      MassOffsetRow r1 = dialog.getModel().getRow(1);
      Assert.assertEquals("{N[^P][ST]}", r1.sites);
      Assert.assertEquals("204.08667, 366.13949", r1.diagnostic);
      Assert.assertEquals("203.07937", r1.fragment);
      Assert.assertEquals("unselected rows are unchanged", "ST", dialog.getModel().getRow(3).sites);
    });
  }

  @Test
  public void settingAllRowsLeavesTheZeroOffsetAlone() throws Exception {
    withDialog(offsets(4), Context.none(), (dialog, table) -> {
      MassOffsetsAssignDialog assign = MassOffsetsAssignDialog.createAssign(dialog, 0, 4);
      assign.setAllRows(true);
      assign.setField(1, Operation.CLEAR, "");
      dialog.applyAssign(assign, new int[0]);
      assign.dispose();
      Assert.assertTrue(dialog.getModel().getRow(0).isZero());
      Assert.assertEquals("", dialog.getModel().getRow(0).sites);
      for (int i = 1; i < 4; i++) {
        Assert.assertEquals("", dialog.getModel().getRow(i).diagnostic);
      }
    });
  }

  @Test
  public void adjustedOffsetsShowHowTheyAreSearched() throws Exception {
    Context ctx = new Context();
    ctx.fixedMods = new TreeMap<>();
    ctx.fixedMods.put('C', 57.02146);
    withDialog(MassOffsetUtils.parseList("0(aa=);100(aa=AC)"), ctx, (dialog, table) -> {
      int col = dialog.getModel().indexOf("searched");
      Assert.assertEquals("100 on A; 42.97854 on C", dialog.getModel().getValueAt(1, col));
      dialog.getAdjustCheck().doClick();
      Assert.assertEquals("", dialog.getModel().getValueAt(1, col));
    });
  }

  @Test
  public void loadedOffsetsReplaceAnEmptyTable() throws Exception {
    withDialog(offsets(1), Context.none(), (dialog, table) -> {
      MassOffsetsFile.ReadResult r = MassOffsetsFile.parse("79.96633\tSTY\n203.07937\tST\n", false);
      Assert.assertTrue(dialog.loadOffsets(r, "test.tsv"));
      Assert.assertEquals(3, dialog.getModel().getRowCount());
      Assert.assertTrue(dialog.getModel().getRow(0).isZero());
    });
  }

  @Test
  public void sortByMassPutsTheZeroOffsetFirst() throws Exception {
    withDialog(MassOffsetUtils.parseList("203.07937(aa=ST);0(aa=);-18.01(aa=)"), Context.none(), (dialog, table) -> {
      dialog.sortByMass();
      Assert.assertTrue(dialog.getModel().getRow(0).isZero());
      Assert.assertEquals(-18.01, dialog.getModel().getRow(1).mass, 1e-5);
      Assert.assertEquals(203.07937, dialog.getModel().getRow(2).mass, 1e-5);
    });
  }
}
