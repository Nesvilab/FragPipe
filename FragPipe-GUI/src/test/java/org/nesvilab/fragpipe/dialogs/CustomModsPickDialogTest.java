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
import java.awt.event.ActionEvent;
import java.awt.event.KeyEvent;
import java.util.List;
import javax.swing.AbstractButton;
import javax.swing.JComponent;
import javax.swing.JTable;
import javax.swing.KeyStroke;
import javax.swing.SwingUtilities;
import org.junit.After;
import org.junit.Assert;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.Field;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.Row;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * The checklist of a file's custom modifications: all or none included to start with, the ones the editor's rows have
 * said, Add giving the included ones and Replace rows offered only when the editor has rows.
 */
public class CustomModsPickDialogTest {

  /** A, which the editor has as written; B, new; Z, of A's mass under another name. */
  private static final List<Row> MODS = CustomModsModel.rowsOf("A@K,C(1),,12.0;B@S,H(2),,2.01565;Z@T,C(1),,12.0");

  private CustomModsPickDialog dialog;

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

  private CustomModsPickDialog open(String editorValue, boolean includeAll) throws Exception {
    final CustomModsModel editor = new CustomModsModel(Field.LIBRARY_BUILDER);
    editor.read(editorValue);
    dialog = PanelTestSupport.build(() -> new CustomModsPickDialog(null, "Load custom modifications", "mods.txt",
        MODS, editor, includeAll));
    return dialog;
  }

  private static List<String> entries(List<Row> rows) {
    return rows.stream().map(Row::entry).toList();
  }

  /** Whether the window has a button of {@code text}. */
  private static boolean hasButton(CustomModsPickDialog d, String text) {
    return PanelTestSupport.descendants(d.getContentPane()).stream()
        .anyMatch(c -> c instanceof AbstractButton && text.equals(((AbstractButton) c).getText()));
  }

  /** Presses Space in the table, as its key binding does. */
  private static void space(JTable table) {
    final Object key = table.getInputMap(JComponent.WHEN_FOCUSED).get(KeyStroke.getKeyStroke(KeyEvent.VK_SPACE, 0));
    table.getActionMap().get(key).actionPerformed(new ActionEvent(table, ActionEvent.ACTION_PERFORMED, " "));
  }

  /** The colour a cell of the table is drawn in. */
  private static Color foreground(JTable table, int row, int column) {
    final Component c = table.prepareRenderer(table.getCellRenderer(row, column), row, column);
    return c.getForeground();
  }

  /**
   * As Load opens it: every modification included; the one the rows have as written, greyed, and the one of a mass
   * they have said in the Note column and the status line; Replace rows offered; Add gives the included ones,
   * unticked ones left out.
   */
  @Test
  public void fromLoadEveryModificationStartsIncluded() throws Exception {
    final CustomModsPickDialog d = open("A@K,C(1),,12.0", true);
    Assert.assertEquals(List.of(true, true, true), d.included());
    Assert.assertEquals(6, d.getTable().getColumnCount());
    Assert.assertEquals(List.of("row 1 has it", "", "row 1 has its mass"), d.notes());
    Assert.assertTrue(hasButton(d, "Replace rows"));
    Assert.assertTrue(d.isAddEnabled());
    Assert.assertTrue(d.getStatusText(), d.getStatusText().contains("3 of 3 modifications included. 1 of them is in "
        + "the rows already: Add does not add it again. 1 of them has the mass of a row: after Add, two rows have "
        + "that mass."));
    final JTable t = d.getTable();
    Assert.assertNotEquals("the one the rows have is greyed", foreground(t, 1, CustomModsPickDialog.COL_NAME),
        foreground(t, 0, CustomModsPickDialog.COL_NAME));
    Assert.assertEquals("the one of a mass they have is not: Add adds it", foreground(t, 1,
        CustomModsPickDialog.COL_NAME), foreground(t, 2, CustomModsPickDialog.COL_NAME));

    PanelTestSupport.settle(() -> {
      d.getTable().setValueAt(false, 1, CustomModsPickDialog.COL_INCLUDE);
      d.onAdd();
    });
    Assert.assertEquals(List.of(true, false, true), d.included());
    Assert.assertNotNull(d.getChoice());
    Assert.assertFalse(d.getChoice().replace());
    Assert.assertEquals(List.of("A@K,C(1),,12.0", "Z@T,C(1),,12.0"), entries(d.getChoice().rows()));
  }

  /** Replace rows gives the included ones to put in place of the rows, the ones the rows have among them. */
  @Test
  public void replaceRowsGivesTheIncludedOnesToReplaceTheRows() throws Exception {
    final CustomModsPickDialog d = open("A@K,C(1),,12.0", true);
    PanelTestSupport.settle(d::onReplace);
    Assert.assertTrue(d.getChoice().replace());
    Assert.assertEquals(entries(MODS), entries(d.getChoice().rows()));
  }

  /**
   * As Choose several opens it on an editor without rows: nothing included, no Note column, Add disabled and giving
   * nothing, no Replace rows; Include all and Space on the selected rows set the boxes.
   */
  @Test
  public void fromChooseSeveralNothingStartsIncluded() throws Exception {
    final CustomModsPickDialog d = open("", false);
    Assert.assertEquals(List.of(false, false, false), d.included());
    Assert.assertEquals(List.of("", "", ""), d.notes());
    Assert.assertEquals(5, d.getTable().getColumnCount());
    Assert.assertFalse(hasButton(d, "Replace rows"));
    Assert.assertTrue(hasButton(d, "Add"));
    Assert.assertFalse(d.isAddEnabled());
    PanelTestSupport.settle(() -> {
      d.onAdd();
      d.onReplace();
    });
    Assert.assertNull(d.getChoice());

    PanelTestSupport.settle(() -> {
      d.includeAll(true);
      d.getTable().setRowSelectionInterval(0, 1);
      space(d.getTable());
    });
    Assert.assertEquals(List.of(false, false, true), d.included());
    Assert.assertTrue(d.isAddEnabled());
    PanelTestSupport.settle(() -> {
      d.getTable().setRowSelectionInterval(1, 2);
      space(d.getTable());
    });
    Assert.assertEquals("one of the selected rows was left out: Space includes both",
        List.of(false, true, true), d.included());
    PanelTestSupport.settle(d::onAdd);
    Assert.assertFalse(d.getChoice().replace());
    Assert.assertEquals(List.of("B@S,H(2),,2.01565", "Z@T,C(1),,12.0"), entries(d.getChoice().rows()));
  }
}
