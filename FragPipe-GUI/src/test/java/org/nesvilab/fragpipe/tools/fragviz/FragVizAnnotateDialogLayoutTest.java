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

package org.nesvilab.fragpipe.tools.fragviz;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import java.awt.Component;
import java.awt.Container;
import java.awt.Dimension;
import java.awt.GraphicsEnvironment;
import java.awt.Rectangle;
import java.util.ArrayList;
import java.util.List;
import javax.swing.JComponent;
import javax.swing.LookAndFeel;
import javax.swing.SwingUtilities;
import javax.swing.UIManager;
import javax.swing.border.TitledBorder;
import org.junit.After;
import org.junit.AfterClass;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.GroupHeader;
import org.nesvilab.utils.swing.WorkArea;

/**
 * The annotation settings dialog's window, under FlatLaf with FragPipe's theme: one surface that fits a 1280x720
 * screen and packs, with no blank band, its five sections groups whose titles grey out with their options, and the
 * titles side by side lined up. Packed offscreen, never shown.
 */
public class FragVizAnnotateDialogLayoutTest {

  /** A 1280x720 screen less a 48 px taskbar */
  private static final Rectangle SMALL = new Rectangle(0, 0, 1280, 672);
  private static LookAndFeel previous;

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

  @Test
  public void itIsOneSurfaceThatFitsASmallScreenAndPacks() throws Exception {
    WorkArea.simulate(SMALL);
    final Object[] got = new Object[3];
    SwingUtilities.invokeAndWait(() -> {
      final FragVizAnnotateDialog d = new FragVizAnnotateDialog(null, new FragVizAnnotateParams());
      try {
        got[0] = d.getSize();
        got[1] = d.isResizable();
        got[2] = titledBorders(d.getContentPane());
      } finally {
        d.dispose();
      }
    });
    final Dimension size = (Dimension) got[0];
    assertTrue("fits a 1280x720 screen: " + size, size.width <= SMALL.width - WorkArea.MARGIN
        && size.height <= SMALL.height - WorkArea.MARGIN);
    assertFalse("a small form: not resizable", (Boolean) got[1]);
    assertEquals("no box inside the dialog", 0, (int) (Integer) got[2]);
  }

  /** Each section is enabled as a whole, as its box was, now with its title. */
  @Test
  public void eachSectionsTitleGreysOutWithItsOptions() throws Exception {
    final FragVizAnnotateDialog[] d = new FragVizAnnotateDialog[1];
    final List<String> enabled = new ArrayList<>();
    try {
      SwingUtilities.invokeAndWait(() -> {
        d[0] = new FragVizAnnotateDialog(null, new FragVizAnnotateParams());
        enabled.add(titles(d[0].getContentPane()).toString());
      });
      SwingUtilities.invokeAndWait(() -> {
        final FragVizAnnotatePanel panel = panel(d[0].getContentPane());
        panel.radioOverride.setSelected(true);
        enabled.add(titles(d[0].getContentPane()).toString());
        panel.checkMatchMsfragger.setSelected(true);
        enabled.add(titles(d[0].getContentPane()).toString());
      });
    } finally {
      SwingUtilities.invokeAndWait(() -> d[0].dispose());
    }
    // in the order of the component tree: the first row of two columns, then the second
    final String sections = "Fragment ions, Glycopeptides, Labile modifications, Neutral losses, Paired scans";
    assertEquals("FragViz's defaults", "[" + sections.replace(",", "=false,") + "=false]", enabled.get(0));
    assertEquals("an override", "[" + sections.replace(",", "=true,") + "=true]", enabled.get(1));
    assertEquals("matching MSFragger", "[" + sections.replace(",", "=false,") + "=false]", enabled.get(2));
  }

  /**
   * Neutral losses and Paired scans, side by side, start on one line, and the window, packed again once its note has
   * the form's width, is as tall as its content: no blank band where the note's second line was.
   */
  @Test
  public void theTitlesSideBySideLineUpAndTheWindowHasNoBlankBand() throws Exception {
    final int[] got = new int[4];
    SwingUtilities.invokeAndWait(() -> {
      final FragVizAnnotateDialog d = new FragVizAnnotateDialog(null, new FragVizAnnotateParams());
      try {
        final Container content = d.getContentPane();
        got[0] = headerY(content, "Neutral losses");
        got[1] = headerY(content, "Paired scans");
        got[2] = content.getHeight();
        content.invalidate();
        got[3] = content.getPreferredSize().height;
      } finally {
        d.dispose();
      }
    });
    assertEquals("Neutral losses and Paired scans line up", got[0], got[1]);
    assertEquals("as tall as the content needs", got[3], got[2]);
  }

  /** The y, in {@code content}, of the group header titled {@code title}. */
  private static int headerY(Container content, String title) {
    for (GroupHeader h : headers(content, new ArrayList<>())) {
      if (title.equals(((javax.swing.JLabel) h.title()).getText())) {
        return SwingUtilities.convertPoint(h.getParent(), h.getLocation(), content).y;
      }
    }
    throw new AssertionError("no group " + title);
  }

  private static List<GroupHeader> headers(Container root, List<GroupHeader> found) {
    for (Component c : root.getComponents()) {
      if (c instanceof GroupHeader) {
        found.add((GroupHeader) c);
      } else if (c instanceof Container) {
        headers((Container) c, found);
      }
    }
    return found;
  }

  private static FragVizAnnotatePanel panel(Container root) {
    for (Component c : root.getComponents()) {
      if (c instanceof FragVizAnnotatePanel) {
        return (FragVizAnnotatePanel) c;
      }
      if (c instanceof Container) {
        final FragVizAnnotatePanel p = panel((Container) c);
        if (p != null) {
          return p;
        }
      }
    }
    return null;
  }

  /** The group titles under {@code root}, in order, each with whether it is enabled. */
  private static List<String> titles(Container root) {
    final List<String> out = new ArrayList<>();
    for (Component c : root.getComponents()) {
      if (c instanceof GroupHeader) {
        final GroupHeader h = (GroupHeader) c;
        out.add(((javax.swing.JLabel) h.title()).getText() + "=" + h.title().isEnabled());
      } else if (c instanceof Container) {
        out.addAll(titles((Container) c));
      }
    }
    return out;
  }

  private static int titledBorders(Container root) {
    int n = 0;
    for (Component c : root.getComponents()) {
      if (c instanceof JComponent && ((JComponent) c).getBorder() instanceof TitledBorder) {
        n++;
      }
      if (c instanceof Container) {
        n += titledBorders((Container) c);
      }
    }
    return n;
  }
}
