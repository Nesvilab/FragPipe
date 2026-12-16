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
import static org.junit.Assert.assertSame;
import static org.junit.Assert.assertTrue;

import java.awt.Component;
import java.awt.Container;
import java.awt.Dimension;
import java.awt.GraphicsEnvironment;
import java.awt.Rectangle;
import java.awt.Window;
import java.awt.event.ActionEvent;
import java.awt.event.KeyEvent;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.TreeSet;
import java.util.stream.Collectors;
import javax.swing.AbstractButton;
import javax.swing.JButton;
import javax.swing.JCheckBox;
import javax.swing.JComponent;
import javax.swing.JDialog;
import javax.swing.JLabel;
import javax.swing.JOptionPane;
import javax.swing.JScrollPane;
import javax.swing.JTable;
import javax.swing.JViewport;
import javax.swing.KeyStroke;
import javax.swing.LookAndFeel;
import javax.swing.RootPaneContainer;
import javax.swing.SwingUtilities;
import javax.swing.UIManager;
import javax.swing.border.Border;
import javax.swing.border.CompoundBorder;
import javax.swing.border.TitledBorder;
import org.junit.After;
import org.junit.AfterClass;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.PropsFile;
import org.nesvilab.fragpipe.messages.NoteFragpipeCache;
import org.nesvilab.fragpipe.tools.glyco.GlycanDatabaseFile;
import org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Dialogs;
import org.nesvilab.utils.swing.GroupHeader;
import org.nesvilab.utils.swing.WorkArea;

/**
 * The dialogs of loading a glycan database, and the MBG residues, under FlatLaf with FragPipe's theme, on a 1280x720
 * screen: Glycan database options (the option pane after a database is read), Undefined glycan residues, and Choose MBG
 * residues. Each fits the screen with room to spare, is one surface with no box and no scroll pane around its content,
 * keeps its buttons, and lets its table take the room the window gains. Every window is packed offscreen, never shown.
 */
public class GlycanLoaderDialogsLayoutTest {

  /** A 1280x720 screen less a 48 px taskbar */
  private static final Rectangle SMALL = new Rectangle(0, 0, 1280, 672);
  private static final KeyStroke ESCAPE = KeyStroke.getKeyStroke(KeyEvent.VK_ESCAPE, 0);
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

  /**
   * The option pane GlycoMassLoader.loadGlycansHelper shows: its groups, one label column under the table, the check
   * box that titles the group it enables, and the controls it remembers, by their names, all there.
   */
  @Test
  public void glycanDatabaseOptionsFitsASmallScreenInGroupsWithOneLabelColumn() throws Exception {
    WorkArea.simulate(SMALL);
    final NoteFragpipeCache previousCache = Bus.getStickyEvent(NoteFragpipeCache.class);
    // the runtime cache, which the panel reads the options of the last load from: empty, so it shows its defaults
    Bus.postSticky(new NoteFragpipeCache(new PropsFile(tmp.getRoot().toPath().resolve("runtime.cache"), "test"),
        new PropsFile(tmp.getRoot().toPath().resolve("ui.cache"), "test")));
    final Object[] got = new Object[14];
    try {
      final GlycoMassLoader loader = new GlycoMassLoader(false);
      final GlycanLoaderFollowupPanel[] panel = new GlycanLoaderFollowupPanel[1];
      final JDialog[] dialog = new JDialog[1];
      SwingUtilities.invokeAndWait(() -> {
        panel[0] = new GlycanLoaderFollowupPanel(loader);
        dialog[0] = new JOptionPane(Dialogs.asMessage(panel[0], true), JOptionPane.QUESTION_MESSAGE,
            JOptionPane.OK_CANCEL_OPTION).createDialog(null, GlycanLoaderFollowupPanel.TITLE);
      });
      final JDialog d = dialog[0];
      final GlycanLoaderFollowupPanel p = panel[0];
      // the minimum size and the enablement are set on later events
      SwingUtilities.invokeAndWait(() -> { });
      SwingUtilities.invokeAndWait(() -> {
        try {
          got[0] = d.getSize();
          got[1] = d.isResizable();
          got[2] = d.getMinimumSize();
          got[3] = titledBoxes(p);
          got[4] = descendants(p, JScrollPane.class).size();
          got[5] = colonTexts(p);
          // the option labels, and the check box among them, in one column at the left of the groups under the table
          final List<Integer> xs = new ArrayList<>();
          for (Component c : descendants(p, Component.class)) {
            final String text = c instanceof JLabel ? ((JLabel) c).getText()
                : c instanceof JCheckBox ? ((JCheckBox) c).getText() : null;
            if (Arrays.asList("Max combinations of glycans", "Max combinations of glycan mods", "Filter glycans by mass",
                "Allowed sites", "Y ions", "Fragment remainder mass").contains(text)) {
              xs.add(SwingUtilities.convertPoint(c.getParent(), c.getLocation(), p).x);
            }
          }
          got[6] = xs;
          // the check box titles its group, and enables the rows under it, which do not hold it
          final AbstractButton detailed = button(p, "Give each glycan offset its sites and ions");
          final GroupHeader header = (GroupHeader) detailed.getParent();
          got[7] = header.title() == detailed;
          final JCheckBox nGlycan = (JCheckBox) button(p, "N-glycan");
          got[8] = nGlycan.isEnabled();
          detailed.doClick();
        } catch (RuntimeException e) {
          d.dispose();
          throw e;
        }
      });
      SwingUtilities.invokeAndWait(() -> { });
      SwingUtilities.invokeAndWait(() -> {
        try {
          final AbstractButton detailed = button(p, "Give each glycan offset its sites and ions");
          got[9] = button(p, "N-glycan").isEnabled() || button(p, "203.07937").isEnabled();
          got[10] = detailed.isEnabled();
          detailed.doClick();
          // the table takes the height the window gains
          final JTable table = descendants(p, JTable.class).get(0);
          got[11] = ((JViewport) table.getParent()).getHeight() / table.getRowHeight();
          final int before = table.getParent().getHeight();
          d.setSize(d.getWidth(), d.getHeight() + 100);
          d.validate();
          got[12] = table.getParent().getHeight() - before;
          got[13] = new TreeSet<>(descendants(p, Component.class).stream().map(Component::getName)
              .filter(n -> n != null && !n.isEmpty() && !n.contains("Spinner.formattedTextField"))
              .collect(Collectors.toList())).toString();
        } finally {
          d.dispose();
        }
      });
    } finally {
      Bus.removeStickyEvent(NoteFragpipeCache.class);
      if (previousCache != null) {
        Bus.postSticky(previousCache);
      }
    }
    assertFits("Glycan database options", (Dimension) got[0]);
    assertTrue("resizable: the table takes the room", (Boolean) got[1]);
    assertEquals("no smaller than it packs to", got[0], got[2]);
    assertEquals("no titled box", 0, got[3]);
    assertEquals("only the table scrolls", 1, got[4]);
    assertEquals("no text ends in a colon", "[]", got[5].toString());
    @SuppressWarnings("unchecked") final List<Integer> xs = (List<Integer>) got[6];
    assertEquals("the six labels: " + xs, 6, xs.size());
    assertEquals("in one column: " + xs, 1, xs.stream().distinct().count());
    assertTrue("Give each glycan offset its sites and ions titles its group", (Boolean) got[7]);
    assertTrue("its rows enabled while it is checked", (Boolean) got[8]);
    assertFalse("and disabled while it is not", (Boolean) got[9]);
    assertTrue("the check box itself stays enabled", (Boolean) got[10]);
    assertTrue("the table shows several rows: " + got[11], (Integer) got[11] >= 4);
    // the option pane's own layout keeps a pixel of it
    assertTrue("the table takes the height the window gains: " + got[12], (Integer) got[12] >= 98);
    assertEquals("every named control is there, by its name",
        "[Spinner.nextButton, Spinner.previousButton, do-not-cacheAllowed glycan sitesdo-not-cache, "
            + "do-not-cacheMax Combinations of Glycan Modsdo-not-cache, do-not-cacheMax Combinations of Glycansdo-not-cache, "
            + "do-not-cacheMax Massdo-not-cache, do-not-cacheMin Massdo-not-cache, glycan-database.table.glyco-mods]",
        got[13]);
  }

  @Test
  public void undefinedGlycanResiduesFitsASmallScreenAndItsTableTakesTheRoom() throws Exception {
    WorkArea.simulate(SMALL);
    final Path file = tmp.newFile("my-glycans.glyc").toPath();
    Files.write(file, List.of("HexNAc(2)Hex(5)", "HexNAc(2)Man(5)", "HexNAc(4)Hex(5)Fuc(1)", "HexNAc(2)Hex(3)Kdo(1)",
        "HexNAc(1)Foo(1)"), StandardCharsets.UTF_8);
    final GlycoMassLoader loader = new GlycoMassLoader(false);
    final GlycanDatabaseFile.UndefinedElements undefined = GlycanDatabaseFile.read(file)
        .findUndefinedElements(loader.glycanResidues);
    final UndefinedGlycanElementsDialog[] dialog = new UndefinedGlycanElementsDialog[1];
    SwingUtilities.invokeAndWait(() -> dialog[0] = new UndefinedGlycanElementsDialog(null, "my-glycans.glyc",
        undefined, loader.glycanResidues));
    final UndefinedGlycanElementsDialog d = dialog[0];
    final Object[] got = new Object[12];
    SwingUtilities.invokeAndWait(() -> { });
    SwingUtilities.invokeAndWait(() -> {
      try {
        final Container content = d.getContentPane();
        got[0] = d.getSize();
        got[1] = d.isResizable();
        got[2] = d.getMinimumSize();
        got[3] = d.getTitle();
        got[4] = buttonTexts(content);
        got[5] = d.getRootPane().getDefaultButton().getText();
        got[6] = titledBoxes(content);
        got[7] = descendants(content, JScrollPane.class).size();
        final JTable table = descendants(content, JTable.class).get(0);
        got[8] = ((JViewport) table.getParent()).getHeight() / table.getRowHeight();
        final int before = table.getParent().getHeight();
        d.setSize(d.getWidth(), d.getHeight() + 100);
        d.validate();
        got[9] = table.getParent().getHeight() - before;
        got[10] = buttonsInView(d);
        // Escape cancels, as the close box does
        ((JComponent) content).getActionForKeyStroke(ESCAPE).actionPerformed(new ActionEvent(content, 0, "escape"));
        got[11] = d.getResult();
      } finally {
        d.dispose();
      }
    });
    assertFits("Undefined glycan residues", (Dimension) got[0]);
    assertTrue("resizable: the table takes the room", (Boolean) got[1]);
    assertEquals("no smaller than it packs to", got[0], got[2]);
    assertEquals(UndefinedGlycanElementsDialog.TITLE, got[3]);
    assertEquals("the buttons in their order", "[Add and load, Load without them, Cancel]", got[4].toString());
    assertEquals("Add and load", got[5]);
    assertEquals("no titled box", 0, got[6]);
    assertEquals("only the table scrolls", 1, got[7]);
    assertEquals("a row for each of the three names", 3, got[8]);
    assertEquals("the table takes the height the window gains", 100, got[9]);
    assertTrue("and the buttons stay in view", (Boolean) got[10]);
    assertSame(UndefinedGlycanElementsDialog.Result.CANCEL, got[11]);
  }

  @Test
  public void chooseMbgResiduesHasNoScrollPaneAroundItsContentAndNoBox() throws Exception {
    WorkArea.simulate(SMALL);
    final GlycoMassLoader loader = new GlycoMassLoader(false);
    final MBGchooseResiduesDialog[] dialog = new MBGchooseResiduesDialog[1];
    SwingUtilities.invokeAndWait(() -> dialog[0] = new MBGchooseResiduesDialog(null, loader, ""));
    final MBGchooseResiduesDialog d = dialog[0];
    final Object[] got = new Object[13];
    SwingUtilities.invokeAndWait(() -> { });
    SwingUtilities.invokeAndWait(() -> {
      try {
        final Container content = d.getContentPane();
        got[0] = d.getSize();
        got[1] = d.isResizable();
        got[2] = d.getMinimumSize();
        got[3] = d.getTitle();
        got[4] = content instanceof JScrollPane;
        got[5] = descendants(content, JScrollPane.class).size();
        got[6] = titledBoxes(content);
        got[7] = buttonTexts(content);
        got[8] = d.getRootPane().getDefaultButton().getText();
        final JTable table = d.tableGlycoMods;
        got[9] = ((JViewport) table.getParent()).getHeight() / table.getRowHeight() + " of " + table.getRowCount();
        final int before = table.getParent().getHeight();
        d.setSize(d.getWidth(), d.getHeight() + 100);
        d.validate();
        got[10] = table.getParent().getHeight() - before;
        got[11] = table.getName();
        ((JComponent) content).getActionForKeyStroke(ESCAPE).actionPerformed(new ActionEvent(content, 0, "escape"));
        got[12] = d.getDialogResult();
      } finally {
        d.dispose();
      }
    });
    assertFits("Choose MBG residues", (Dimension) got[0]);
    assertTrue("resizable: the table takes the room", (Boolean) got[1]);
    assertEquals("no smaller than it packs to", got[0], got[2]);
    assertEquals(MBGchooseResiduesDialog.TITLE, got[3]);
    assertFalse("no scroll pane around the content", (Boolean) got[4]);
    assertEquals("only the table scrolls", 1, got[5]);
    assertEquals("no titled box", 0, got[6]);
    @SuppressWarnings("unchecked") final List<String> buttons = (List<String>) got[7];
    assertEquals("OK and Cancel, in the platform's order", Arrays.asList(Dialogs.okCancel(new JButton("OK"),
        new JButton("Cancel"))).stream().map(b -> ((JButton) b).getText()).collect(Collectors.toList()), buttons);
    assertEquals("OK", got[8]);
    assertEquals("the residues and mods, " + MBGchooseResiduesDialog.VISIBLE_ROWS + " at the most",
        Math.min(d.tableGlycoMods.getRowCount(), MBGchooseResiduesDialog.VISIBLE_ROWS) + " of "
            + d.tableGlycoMods.getRowCount(), got[9]);
    assertEquals("the table takes the height the window gains", 100, got[10]);
    assertEquals("mbg.table.mbg-residues", got[11]);
    assertEquals("Escape cancels", JOptionPane.CANCEL_OPTION, got[12]);
  }

  /** The button under {@code root} with {@code text}. */
  private static AbstractButton button(Container root, String text) {
    return descendants(root, AbstractButton.class).stream().filter(b -> text.equals(b.getText())).findFirst()
        .orElseThrow(() -> new AssertionError("No button " + text));
  }

  /** The texts of the push buttons under {@code root}, in their order, those without text left out. */
  private static List<String> buttonTexts(Container root) {
    return descendants(root, JButton.class).stream().map(JButton::getText).filter(t -> t != null && !t.isEmpty())
        .collect(Collectors.toList());
  }

  /** The labels, check boxes and radio buttons under {@code root} whose text ends in a colon. */
  private static List<String> colonTexts(Container root) {
    final List<String> texts = new ArrayList<>();
    for (Component c : descendants(root, Component.class)) {
      final String text = c instanceof JLabel ? ((JLabel) c).getText()
          : c instanceof AbstractButton ? ((AbstractButton) c).getText() : null;
      if (text != null && text.trim().endsWith(":")) {
        texts.add(text);
      }
    }
    return texts;
  }

  /** How many components under {@code root} have a titled border. */
  private static int titledBoxes(Container root) {
    int n = 0;
    for (JComponent c : descendants(root, JComponent.class)) {
      if (titled(c.getBorder())) {
        n++;
      }
    }
    return n;
  }

  private static boolean titled(Border b) {
    if (b instanceof TitledBorder) {
      return true;
    }
    return b instanceof CompoundBorder && (titled(((CompoundBorder) b).getOutsideBorder())
        || titled(((CompoundBorder) b).getInsideBorder()));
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

  /** Whether every button with a text lies whole in the window's content. */
  private static boolean buttonsInView(Window d) {
    final Container content = ((RootPaneContainer) d).getContentPane();
    for (JButton b : descendants(content, JButton.class)) {
      if (b.getText().isEmpty()) {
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
