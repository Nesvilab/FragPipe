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
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.GLYCAN_MODS_NAME;
import static org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.GLYCAN_RESIDUES_NAME;
import static org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.OXONIUM_IONS_NAME;

import java.awt.Component;
import java.awt.Container;
import java.awt.Dimension;
import java.awt.GraphicsEnvironment;
import java.awt.Rectangle;
import java.awt.event.WindowEvent;
import java.awt.event.WindowListener;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import javax.swing.JButton;
import javax.swing.JLabel;
import javax.swing.JRadioButton;
import javax.swing.JScrollPane;
import javax.swing.JTabbedPane;
import javax.swing.JTable;
import javax.swing.JTextArea;
import javax.swing.JViewport;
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
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.api.GlycanDefinitionsTableModel;
import org.nesvilab.fragpipe.tabs.TabGlyco;
import org.nesvilab.fragpipe.tools.glyco.GlycanDatabaseFile;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinition;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck;
import org.nesvilab.fragpipe.tools.glyco.OxoniumIonDefinition;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.WorkArea;
import umich.ms.glyco.Glycan;
import umich.ms.glyco.GlycanParser;
import umich.ms.glyco.GlycanResidue;

/**
 * The glycan definitions editor and Save glycan database, under FlatLaf with FragPipe's theme, on a 1280x720 screen:
 * the editor fits it on each of its tabs, its tables taking the room the window gains, and cannot be made smaller than
 * it packs to (its buttons' order on every platform: {@link DialogButtonOrderTest}); Save glycan database fits with
 * room to spare, its options in one label column, and keeps its preview's lines and its buttons in view whatever format
 * is chosen, gives up preview lines on a short screen, and opens with the focus on its help button, as before. Every
 * window is packed offscreen, never shown.
 */
public class GlycanDialogsLayoutTest {

  /** A 1280x720 screen less a 48 px taskbar */
  private static final Rectangle SMALL = new Rectangle(0, 0, 1280, 672);
  /** A short screen, such as 1366x768 at 125% less its taskbar, on which Save glycan database is taller than its room */
  private static final Rectangle SHORT = new Rectangle(0, 0, 1280, 520);
  private static final Path SHIPPED = FragpipeLocations.get().getDirGlycanDatabases().resolve(TabGlyco.backupFilesFolder);
  private static final String GLYCAN_DATABASE = "Human_N-glycans-Reference-144.glyc";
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

  private static void assertFits(String what, Dimension size) {
    assertTrue(what + " fits a 1280x720 screen: " + size, size.width <= SMALL.width - WorkArea.MARGIN
        && size.height <= SMALL.height - WorkArea.MARGIN);
  }

  /** The editor with FragPipe's default definitions, in a folder of its own. */
  private GlycanDefinitionsEditorDialog editor() throws Exception {
    final Path dir = tmp.newFolder().toPath();
    for (String name : Arrays.asList(GLYCAN_RESIDUES_NAME, GLYCAN_MODS_NAME, OXONIUM_IONS_NAME)) {
      Files.copy(SHIPPED.resolve("backup_" + name), dir.resolve(name));
    }
    final List<GlycanDefinition> residues = GlycanDefinition.readResidues(dir.resolve(GLYCAN_RESIDUES_NAME));
    final List<GlycanDefinition> mods = GlycanDefinition.readMods(dir.resolve(GLYCAN_MODS_NAME));
    final List<OxoniumIonDefinition> ions = OxoniumIonDefinition.read(dir.resolve(OXONIUM_IONS_NAME));
    final GlycanDefinitionsEditorDialog[] d = new GlycanDefinitionsEditorDialog[1];
    SwingUtilities.invokeAndWait(() -> d[0] = new GlycanDefinitionsEditorDialog(null, dir, residues, mods, ions));
    return d[0];
  }

  @Test
  public void theEditorFitsASmallScreenOnEachTabAndCanBeResized() throws Exception {
    WorkArea.simulate(SMALL);
    final GlycanDefinitionsEditorDialog d = editor();
    final Object[] got = new Object[9];
    // the minimum size is set on a later event, once the window is packed
    SwingUtilities.invokeAndWait(() -> {
      try {
        got[0] = d.getSize();
        got[1] = d.isResizable();
        got[2] = d.getMinimumSize();
        got[3] = d.getTitle();
        final JTabbedPane tabs = descendants(d.getContentPane(), JTabbedPane.class).get(0);
        final StringBuilder hidden = new StringBuilder();
        int fewestRows = Integer.MAX_VALUE;
        for (int i = 0; i < tabs.getTabCount(); i++) {
          tabs.setSelectedIndex(i);
          d.validate();
          if (!buttonsInView(d)) {
            hidden.append(tabs.getTitleAt(i)).append(' ');
          }
          final JTable table = descendants((Container) tabs.getComponentAt(i), JTable.class).get(0);
          fewestRows = Math.min(fewestRows, ((JViewport) table.getParent()).getHeight() / table.getRowHeight());
        }
        got[4] = hidden.toString();
        got[5] = fewestRows;
        // a taller window: the selected tab's table takes the room. Windows keeps a window no taller than the real
        // screen plus 20 px (788 px on a 1024x768 CI runner), so the window may gain less than asked
        final JTable table = descendants((Container) tabs.getSelectedComponent(), JTable.class).get(0);
        final int before = table.getParent().getHeight();
        final int windowBefore = d.getHeight();
        d.setSize(d.getWidth(), d.getHeight() + 200);
        d.validate();
        got[6] = table.getParent().getHeight() - before;
        got[7] = buttonsInView(d);
        got[8] = d.getHeight() - windowBefore;
      } finally {
        d.dispose();
      }
    });
    assertFits("the editor", (Dimension) got[0]);
    assertTrue("resizable: the tables take the room", (Boolean) got[1]);
    assertEquals("no smaller than it packs to, so that the tables keep their rows", got[0], got[2]);
    assertEquals(GlycanDefinitionsEditorDialog.TITLE, got[3]);
    assertEquals("every button in view on every tab", "", got[4]);
    assertTrue("each table shows several rows: " + got[5], (Integer) got[5] >= 5);
    assertTrue("the window gains height: " + got[8], (Integer) got[8] > 0);
    assertEquals("the table takes the height the window gains", got[8], got[6]);
    assertTrue("and the buttons stay in view", (Boolean) got[7]);
  }

  /** A status line of two lines, after an edit, lays the window out again: the table gives up the room. */
  @Test
  public void theEditorsStatusLineKeepsTheButtonsInView() throws Exception {
    WorkArea.simulate(SMALL);
    final GlycanDefinitionsEditorDialog d = editor();
    final Object[] got = new Object[3];
    SwingUtilities.invokeAndWait(() -> {
      try {
        d.validate();
        final GlycanDefinitionsTableModel<GlycanDefinition> residues = d.getResiduesModel();
        residues.insertRow(residues.getRowCount(), new GlycanDefinition());
        final int row = residues.getRowCount() - 1;
        residues.setValueAt("ResidueWithAVeryLongNameForTheStatusLine", row, residues.indexOf(GlycanDefinitionsCheck.COL_NAME));
        residues.setValueAt("C8H12O7", row, residues.indexOf(GlycanDefinitionsCheck.COL_ELEMENTAL));
        d.validate();
        got[0] = buttonsInView(d);
        got[1] = d.getContentPane().getMinimumSize().height <= d.getContentPane().getHeight();
        got[2] = descendants(d.getContentPane(), JLabel.class).stream()
            .anyMatch(l -> l.getText() != null && l.getText().contains("filled in from its elemental composition"));
      } finally {
        d.dispose();
      }
    });
    assertTrue("the status line shows", (Boolean) got[2]);
    assertTrue("Open folder, Save and Cancel in view", (Boolean) got[0]);
    assertTrue("nothing cut", (Boolean) got[1]);
  }

  private static GlycanDatabaseSaveDialog saveDialog() throws Exception {
    final HashMap<String, GlycanResidue> residues = GlycanParser.parseGlycanResiduesAndMods(
        SHIPPED.resolve("backup_" + GLYCAN_RESIDUES_NAME).toString(), SHIPPED.resolve("backup_" + GLYCAN_MODS_NAME).toString());
    final GlycanDatabaseFile db = GlycanDatabaseFile.read(FragpipeLocations.get().getDirGlycanDatabases()
        .resolve(GLYCAN_DATABASE));
    final List<Glycan> glycans = db.parse(residues);
    final GlycanDatabaseSaveDialog[] d = new GlycanDatabaseSaveDialog[1];
    SwingUtilities.invokeAndWait(() -> d[0] = new GlycanDatabaseSaveDialog(null, glycans, glycans,
        db.getGlyTouCanIds(residues)));
    return d[0];
  }

  @Test
  public void saveGlycanDatabaseFitsASmallScreenAndKeepsItsPreviewWhateverTheFormat() throws Exception {
    WorkArea.simulate(SMALL);
    final GlycanDatabaseSaveDialog d = saveDialog();
    final Object[] got = new Object[8];
    SwingUtilities.invokeAndWait(() -> {
      try {
        got[0] = d.getSize();
        got[1] = d.isResizable();
        got[2] = d.getMinimumSize();
        got[3] = d.getTitle();
        final Container content = d.getContentPane();
        // the option labels in one column at the left, without colons
        final List<Integer> labelsX = new ArrayList<>();
        boolean colon = false;
        for (JLabel l : descendants(content, JLabel.class)) {
          final String text = l.getText();
          if (Arrays.asList("File format", "Columns", "Glycans").contains(text)) {
            labelsX.add(SwingUtilities.convertPoint(l.getParent(), l.getLocation(), content).x);
          }
          colon |= text != null && text.trim().endsWith(":");
        }
        got[4] = labelsX;
        got[5] = colon;
        // every format: the preview keeps its lines, the buttons stay in view
        final JTextArea preview = descendants(content, JTextArea.class).get(0);
        final int lines = preview.getPreferredScrollableViewportSize().height;
        final StringBuilder problems = new StringBuilder();
        for (JRadioButton r : descendants(content, JRadioButton.class)) {
          if (!r.isEnabled()) {
            continue;
          }
          r.doClick();
          d.validate();
          if (preview.getParent().getHeight() < lines) {
            problems.append(r.getText()).append(": the preview is cut; ");
          }
          if (!buttonsInView(d)) {
            problems.append(r.getText()).append(": a button is out of view; ");
          }
        }
        got[6] = problems.toString();
        got[7] = descendants(content, JScrollPane.class).size();
      } finally {
        d.dispose();
      }
    });
    assertFits("Save glycan database", (Dimension) got[0]);
    assertTrue("resizable: the preview takes the room", (Boolean) got[1]);
    assertEquals("no smaller than it packs to", got[0], got[2]);
    assertEquals(GlycanDatabaseSaveDialog.TITLE, got[3]);
    @SuppressWarnings("unchecked") final List<Integer> labelsX = (List<Integer>) got[4];
    assertEquals("the three option labels", 3, labelsX.size());
    assertEquals("in one column: " + labelsX, 1, labelsX.stream().distinct().count());
    assertFalse("no label ends in a colon", (Boolean) got[5]);
    assertEquals("", got[6]);
    assertEquals("only the preview scrolls", 1, got[7]);
  }

  /**
   * On a screen shorter than the window, the preview gives up lines (it is capped to the work area), so that the window
   * fits and Save... and Cancel show. Focus starts on the help button, as when it sat alone in the top row.
   */
  @Test
  public void saveGlycanDatabaseFitsAShortScreenAndOpensWithFocusOnItsHelp() throws Exception {
    WorkArea.simulate(SHORT);
    final GlycanDatabaseSaveDialog d = saveDialog();
    final Object[] got = new Object[4];
    SwingUtilities.invokeAndWait(() -> {
      try {
        got[0] = d.getSize();
        got[1] = buttonsInView(d);
        final JTextArea preview = descendants(d.getContentPane(), JTextArea.class).get(0);
        got[2] = preview.getParent().getHeight() < preview.getPreferredScrollableViewportSize().height;
        // as the window opens (offscreen: its listeners, then the component the window gives focus to first)
        for (WindowListener l : d.getWindowListeners()) {
          l.windowOpened(new WindowEvent(d, WindowEvent.WINDOW_OPENED));
        }
        final Component first = d.getMostRecentFocusOwner();
        got[3] = first instanceof JButton ? ((JButton) first).getToolTipText() : String.valueOf(first);
      } finally {
        d.dispose();
      }
    });
    final Dimension size = (Dimension) got[0];
    assertTrue("fits the short screen: " + size, size.height <= SHORT.height - WorkArea.MARGIN);
    assertTrue("Save... and Cancel in view", (Boolean) got[1]);
    assertTrue("the preview gives up lines", (Boolean) got[2]);
    assertEquals("focus starts on the help button", "About the file formats", got[3]);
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

  /** Whether every shown button with a text lies whole in the window's content. */
  private static boolean buttonsInView(java.awt.Window d) {
    final Container content = ((javax.swing.RootPaneContainer) d).getContentPane();
    for (JButton b : descendants(content, JButton.class)) {
      if (b.getText().isEmpty() || !b.isShowing() && !shownInWindow(b)) {
        continue;
      }
      final Rectangle at = SwingUtilities.convertRectangle(b.getParent(), b.getBounds(), content);
      if (at.y + at.height > content.getHeight() || at.x + at.width > content.getWidth()) {
        return false;
      }
    }
    return true;
  }

  /** Whether {@code c} and every container above it are visible: shown, in a window that is not on screen. */
  private static boolean shownInWindow(Component c) {
    for (Component p = c; p != null; p = p.getParent()) {
      if (!p.isVisible() && !(p instanceof java.awt.Window)) {
        return false;
      }
    }
    return true;
  }
}
