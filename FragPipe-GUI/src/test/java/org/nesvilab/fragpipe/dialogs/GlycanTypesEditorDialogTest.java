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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.fragpipe.tools.glyco.GlycanTypesCheck.COL_NAME;
import static org.nesvilab.fragpipe.tools.glyco.GlycanTypesCheck.COL_REQUIREMENTS;
import static org.nesvilab.fragpipe.tools.glyco.GlycanTypesCheck.COL_SITES;

import java.awt.Component;
import java.awt.Container;
import java.awt.Dimension;
import java.awt.GraphicsEnvironment;
import java.awt.Rectangle;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import javax.swing.JButton;
import javax.swing.JTable;
import javax.swing.LookAndFeel;
import javax.swing.SwingUtilities;
import javax.swing.UIManager;
import org.junit.After;
import org.junit.AfterClass;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.GlycanDefinitionsTableModel;
import org.nesvilab.fragpipe.tools.glyco.GlycanTypes;
import org.nesvilab.fragpipe.tools.glyco.GlycanTypes.GlycanType;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.WorkArea;

/**
 * The glycan types editor, under FlatLaf with FragPipe's theme: it fits a 1280x720 screen, its table taking the room
 * the window gains; edits are kept in the canonical form; OK gives the Glyco tab's value (empty for the defaults); and
 * a file it saves loads back. Every window is packed offscreen, never shown.
 */
public class GlycanTypesEditorDialogTest {

  /** A 1280x720 screen less a 48 px taskbar */
  private static final Rectangle SMALL = new Rectangle(0, 0, 1280, 672);
  private static LookAndFeel previous;

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @BeforeClass
  public static void useTheTheme() throws Exception {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
    previous = UIManager.getLookAndFeel();
    SwingUtilities.invokeAndWait(SwingUtils::setLaf);
  }

  @AfterClass
  public static void restoreLookAndFeel() throws Exception {
    if (previous != null) {
      SwingUtilities.invokeAndWait(() -> {
        try {
          UIManager.setLookAndFeel(previous);
        } catch (Exception e) {
          throw new IllegalStateException(e);
        }
      });
    }
  }

  @After
  public void useTheScreensAgain() {
    WorkArea.simulate(null);
  }

  private static GlycanTypesEditorDialog editor(List<GlycanType> types) throws Exception {
    final GlycanTypesEditorDialog[] d = new GlycanTypesEditorDialog[1];
    SwingUtilities.invokeAndWait(() -> d[0] = new GlycanTypesEditorDialog(null, types, null,
        Arrays.asList("HexNAc", "Hex", "Fuc", "NeuAc", "NeuGc"), Arrays.asList("Phospho", "Sulfo")));
    return d[0];
  }

  @Test
  public void theEditorFitsASmallScreenAndCanBeResized() throws Exception {
    WorkArea.simulate(SMALL);
    final GlycanTypesEditorDialog d = editor(GlycanTypes.defaults());
    final Object[] got = new Object[7];
    // the minimum size is set on a later event, once the window is packed
    SwingUtilities.invokeAndWait(() -> {
      try {
        got[0] = d.getSize();
        got[1] = d.isResizable();
        got[2] = d.getMinimumSize();
        got[3] = buttonsInView(d);
        final JTable table = d.getTable();
        got[4] = table.getParent().getHeight() / table.getRowHeight();
        final int before = table.getParent().getHeight();
        final int windowBefore = d.getHeight();
        d.setSize(d.getWidth(), d.getHeight() + 200);
        d.validate();
        got[5] = table.getParent().getHeight() - before;
        got[6] = d.getHeight() - windowBefore;
      } finally {
        d.dispose();
      }
    });
    final Dimension size = (Dimension) got[0];
    assertTrue("fits a 1280x720 screen: " + size, size.width <= SMALL.width - WorkArea.MARGIN
        && size.height <= SMALL.height - WorkArea.MARGIN);
    assertTrue("resizable: the table takes the room", (Boolean) got[1]);
    assertEquals("no smaller than it packs to", got[0], got[2]);
    assertTrue("every button in view", (Boolean) got[3]);
    assertTrue("the table shows every default type: " + got[4], (Integer) got[4] >= GlycanTypes.defaults().size());
    assertEquals("the table takes the height the window gains", got[6], got[5]);
  }

  /** Sites and requirements that can be read are kept in the canonical form; the rest as typed, to be fixed. */
  @Test
  public void editsAreKeptInTheCanonicalForm() throws Exception {
    final GlycanTypesEditorDialog d = editor(new ArrayList<>());
    final Object[] got = new Object[4];
    SwingUtilities.invokeAndWait(() -> {
      try {
        final GlycanDefinitionsTableModel<GlycanType> model = d.getModel();
        model.insertRow(0, new GlycanType());
        model.setValueAt(" Sialylated O-glycan ", 0, model.indexOf(COL_NAME));
        model.setValueAt("s, t", 0, model.indexOf(COL_SITES));
        model.setValueAt("NeuAc + NeuGc(1 +),Fuc(0)", 0, model.indexOf(COL_REQUIREMENTS));
        got[0] = model.getRow(0).toString();
        model.setValueAt("Fuc(1", 0, model.indexOf(COL_REQUIREMENTS));
        got[1] = model.getRow(0).requirements;
        got[2] = d.getCheck().hasErrors();
        model.setValueAt("Fuc(1+)", 0, model.indexOf(COL_REQUIREMENTS));
        got[3] = d.getCheck().hasErrors();
      } finally {
        d.dispose();
      }
    });
    assertEquals("Sialylated O-glycan[ST]NeuAc+NeuGc(1+) Fuc(0)", got[0]);
    assertEquals("Fuc(1", got[1]);
    assertTrue("a requirement that cannot be read is an error", (Boolean) got[2]);
    assertEquals(false, got[3]);
  }

  /** OK with the default types gives an empty value, and with other types their compact form. */
  @Test
  public void okGivesTheValueOfTheGlycoTab() throws Exception {
    final GlycanTypesEditorDialog defaults = editor(GlycanTypes.defaults());
    final GlycanTypesEditorDialog custom = editor(GlycanTypes.defaults());
    final String[] got = new String[3];
    SwingUtilities.invokeAndWait(() -> {
      got[0] = defaults.getResult();
      defaults.onOk();
      got[1] = defaults.getResult();
      final GlycanDefinitionsTableModel<GlycanType> model = custom.getModel();
      custom.clearRows();
      model.insertRow(0, new GlycanType("High mannose", "N", "HexNAc(2) Hex(5+) *(0)"));
      model.insertRow(1, new GlycanType("Everything else", "", ""));
      custom.onOk();
      got[2] = custom.getResult();
    });
    assertNull("nothing before OK", got[0]);
    assertEquals("", got[1]);
    assertEquals("High mannose[N]HexNAc(2)Hex(5+)*(0);Everything else[]", got[2]);
  }

  @Test
  public void restoreDefaultsPutsBackTheBuiltInTypes() throws Exception {
    final GlycanTypesEditorDialog d = editor(GlycanTypes.parse("A[N]"));
    final String[] got = new String[1];
    SwingUtilities.invokeAndWait(() -> {
      d.restoreDefaults();
      d.onOk();
      got[0] = d.getResult();
    });
    assertEquals("", got[0]);
  }

  @Test
  public void aSavedFileLoadsBack() throws Exception {
    final Path file = tmp.getRoot().toPath().resolve("types.txt");
    final List<GlycanType> types = GlycanTypes.parse("Paucimannose[N]HexNAc(2)Hex(1-3)Fuc(0-1)*(0);" + GlycanTypes.DEFAULT);
    GlycanTypesEditorDialog.writeFile(file, types);
    assertEquals(GlycanTypes.format(types), GlycanTypes.format(GlycanTypesEditorDialog.readFile(file)));
  }

  @Test
  public void theHelpListsTheDefaultTypes() {
    final String help = GlycanTypesEditorDialog.helpHtml();
    for (GlycanType t : GlycanTypes.defaults()) {
      assertTrue(t.name, help.contains(t.name));
    }
  }

  /** The components of {@code type} under {@code root}, at any depth. */
  private static <T extends Component> List<T> descendants(Container root, Class<T> type) {
    final List<T> all = new ArrayList<>();
    for (Component c : root.getComponents()) {
      if (type.isInstance(c)) {
        all.add(type.cast(c));
      }
      if (c instanceof Container) {
        all.addAll(descendants((Container) c, type));
      }
    }
    return all;
  }

  /** Whether every visible button with a text lies whole in the window's content. */
  private static boolean buttonsInView(java.awt.Window d) {
    final Container content = ((javax.swing.RootPaneContainer) d).getContentPane();
    for (JButton b : descendants(content, JButton.class)) {
      if (b.getText().isEmpty() || !b.isVisible()) {
        continue;
      }
      final Rectangle at = SwingUtilities.convertRectangle(b.getParent(), b.getBounds(), content);
      if (at.y + at.height > content.getHeight() || at.x + at.width > content.getWidth()) {
        return false;
      }
    }
    return true;
  }
}
