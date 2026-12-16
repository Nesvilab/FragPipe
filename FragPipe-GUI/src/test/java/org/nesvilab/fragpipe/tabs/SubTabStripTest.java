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

package org.nesvilab.fragpipe.tabs;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNotEquals;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.utils.swing.PanelTestSupport.settle;

import com.formdev.flatlaf.util.UIScale;
import java.awt.Graphics2D;
import java.awt.GraphicsEnvironment;
import java.awt.Rectangle;
import java.awt.image.BufferedImage;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JTabbedPane;
import javax.swing.LookAndFeel;
import javax.swing.UIManager;
import org.junit.AfterClass;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.utils.SwingUtils;

/**
 * Under FlatLaf with FragPipe's theme ({@link SwingUtils#setLaf}), as FragPipe runs, the sub-tabs of the Special
 * Reports and Quant tabs are boxes: left-aligned, each as wide as its title, with a gap between them, and as tall as a
 * two-line title with room around it. The line between
 * the boxes and their page sits a gap below the last row of boxes. The selected box is on the page's background with the
 * accent bar along its top, or on the theme's focus color while the sub-tabs have the keyboard focus; the others are on
 * a darker fill.
 */
public class SubTabStripTest {

  private static final int WIDTH = 1000;
  private static final int HEIGHT = 300;
  private static final String[] TITLES = {"DDA MS1", "DDA Isobaric", "DIA"};

  private static LookAndFeel previous;

  @BeforeClass
  public static void useFlatLaf() throws Exception {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
    previous = UIManager.getLookAndFeel();
    settle(SwingUtils::setLaf);
  }

  @AfterClass
  public static void restoreLookAndFeel() throws Exception {
    if (previous != null) {
      settle(() -> {
        try {
          UIManager.setLookAndFeel(previous);
        } catch (Exception e) {
          throw new IllegalStateException(e);
        }
      });
    }
  }

  @Test
  public void theSubTabsAreLeftAlignedBoxesSizedToTheirTitles() throws Exception {
    final Rectangle[] bounds = new Rectangle[TITLES.length];
    settle(() -> {
      final JTabbedPane tabs = tabs();
      for (int i = 0; i < TITLES.length; i++) {
        bounds[i] = tabs.getBoundsAt(i);
      }
    });
    assertTrue("the first box starts at the left edge, at " + bounds[0].x, bounds[0].x <= UIScale.scale(4));
    for (int i = 1; i < TITLES.length; i++) {
      assertEquals(TITLES[i] + " starts where " + TITLES[i - 1] + " ends", bounds[i - 1].x + bounds[i - 1].width,
          bounds[i].x);
    }
    assertNotEquals("the boxes are as wide as their titles, not equally wide", bounds[0].width, bounds[1].width);
    final Rectangle last = bounds[TITLES.length - 1];
    assertTrue("the boxes leave the rest of the width empty", last.x + last.width < WIDTH / 2);
  }

  @Test
  public void theSelectedBoxHasTheAccentBarAndTheOthersADarkerFill() throws Exception {
    final int[] pixels = new int[4];
    settle(() -> {
      final JTabbedPane tabs = tabs();
      tabs.setSelectedIndex(1);
      final BufferedImage img = new BufferedImage(WIDTH, HEIGHT, BufferedImage.TYPE_INT_RGB);
      final Graphics2D g = img.createGraphics();
      tabs.paint(g);
      g.dispose();
      // Inside a box, in its padding left of the title: half way down, and just under the box's top edge.
      final int dx = UIScale.scale(SubTabStrip.MARGIN_X) + UIScale.scale(SubTabStrip.PADDING_X) / 2;
      final int dy = UIScale.scale(SubTabStrip.MARGIN_Y) + Math.max(1, UIScale.scale(1)) + 1;
      final Rectangle selected = tabs.getBoundsAt(1);
      final Rectangle other = tabs.getBoundsAt(0);
      pixels[0] = img.getRGB(selected.x + dx, selected.y + selected.height / 2);
      pixels[1] = img.getRGB(selected.x + dx, selected.y + dy);
      pixels[2] = img.getRGB(other.x + dx, other.y + other.height / 2);
      pixels[3] = img.getRGB(other.x + dx, other.y + dy);
    });
    assertEquals("the selected box is on the page's background", SubTabStrip.pageBackground().getRGB(), pixels[0]);
    assertEquals("the selected box has the accent bar", SubTabStrip.selectionColor().getRGB(), pixels[1]);
    assertEquals("another box is on the darker fill", SubTabStrip.stripBackground().getRGB(), pixels[2]);
    assertEquals("another box has no accent bar", SubTabStrip.stripBackground().getRGB(), pixels[3]);
  }

  /** A title as both tabs title their sub-tabs: the method, and the tool on a smaller second line. */
  @Test
  public void aTwoLineTitleHasRoomAboveAndBelowItInItsBox() throws Exception {
    final int[] heights = new int[2];
    settle(() -> {
      final String title = SubTabStrip.title(SubTabStrip.createTabs(), "Glyco", "GlycoReporter");
      final JTabbedPane tabs = tabs(title);
      heights[0] = tabs.getBoundsAt(0).height;
      final JLabel label = new JLabel(title);
      label.setFont(tabs.getFont());
      heights[1] = label.getPreferredSize().height;
    });
    final int room = 2 * UIScale.scale(SubTabStrip.MARGIN_Y + SubTabStrip.PADDING_Y);
    assertTrue("the box of a " + heights[1] + " px title is " + heights[0] + " px tall, with room around the title",
        heights[0] >= heights[1] + room);
  }

  @Test
  public void theLineUnderTheBoxesIsAGapBelowThem() throws Exception {
    final int gap = UIScale.scale(SubTabStrip.GAP_BELOW);
    final int background = SubTabStrip.pageBackground().getRGB();
    final int lineColor = UIManager.getColor("TabbedPane.contentAreaColor").getRGB();
    final int[] rows = new int[2];
    final int[][] column = new int[1][];
    settle(() -> {
      final JTabbedPane tabs = tabs();
      final Rectangle box = tabs.getBoundsAt(0);
      rows[0] = box.y + box.height;
      rows[1] = tabs.getComponentAt(0).getY();
      final BufferedImage img = new BufferedImage(WIDTH, HEIGHT, BufferedImage.TYPE_INT_RGB);
      final Graphics2D g = img.createGraphics();
      // the page's background, which shows through where the sub-tabs draw nothing, as in their tab
      g.setColor(SubTabStrip.pageBackground());
      g.fillRect(0, 0, WIDTH, HEIGHT);
      tabs.paint(g);
      g.dispose();
      // In the box's padding left of its title, from the bottom of its row down to the top of the page.
      final int x = box.x + UIScale.scale(SubTabStrip.MARGIN_X) + UIScale.scale(SubTabStrip.PADDING_X) / 2;
      column[0] = new int[rows[1] - rows[0]];
      for (int i = 0; i < column[0].length; i++) {
        column[0][i] = img.getRGB(x, rows[0] + i);
      }
    });
    assertTrue("the page starts " + (rows[1] - rows[0]) + " px below the boxes' row, more than the " + gap
        + " px gap", rows[1] - rows[0] > gap);
    for (int i = 0; i < gap; i++) {
      assertEquals("the gap below the boxes' row is empty, " + i + " px down", background, column[0][i]);
    }
    assertEquals("the line starts right under the gap, " + gap + " px down", lineColor, column[0][gap]);
    // At a UI scale of 1.5 or 1.75 FlatLaf paints the line 1.5 or 1.75 px thick, so its last row can be partly covered.
    for (int i = gap + 1; i < column[0].length; i++) {
      assertNotEquals("the line covers the rows between the gap and the page, " + i + " px down", background,
          column[0][i]);
    }
  }

  @Test
  public void wrappedRowsOfBoxesHaveNoGapBetweenThem() throws Exception {
    final Rectangle[] bounds = new Rectangle[TITLES.length];
    settle(() -> {
      final JTabbedPane tabs = tabs();
      // Narrower than the three boxes side by side, so that they take two rows or more.
      tabs.setSize(tabs.getBoundsAt(1).width + tabs.getBoundsAt(2).width / 2, HEIGHT);
      tabs.doLayout();
      for (int i = 0; i < TITLES.length; i++) {
        bounds[i] = tabs.getBoundsAt(i);
      }
    });
    Rectangle upper = null;
    Rectangle lower = null;
    for (Rectangle a : bounds) {
      for (Rectangle b : bounds) {
        if (a.y < b.y && (upper == null || b.y - a.y < lower.y - upper.y)) {
          upper = a;
          lower = b;
        }
      }
    }
    assertTrue("the boxes wrap onto another row", upper != null);
    assertTrue("a row of boxes starts where the row above it ends, at " + (upper.y + upper.height) + ", not at "
        + lower.y, lower.y <= upper.y + upper.height);
  }

  @Test
  public void theSelectedBoxTakesTheFocusColorWhileTheSubTabsHaveTheFocus() throws Exception {
    final int[] pixel = new int[1];
    settle(() -> {
      final JTabbedPane tabs = tabs();
      tabs.setUI(new SubTabStrip.BoxTabbedPaneUI() {
        @Override
        boolean hasFocus() {
          return true;
        }
      });
      tabs.setSelectedIndex(1);
      tabs.doLayout();
      final BufferedImage img = new BufferedImage(WIDTH, HEIGHT, BufferedImage.TYPE_INT_RGB);
      final Graphics2D g = img.createGraphics();
      tabs.paint(g);
      g.dispose();
      final Rectangle selected = tabs.getBoundsAt(1);
      pixel[0] = img.getRGB(selected.x + UIScale.scale(SubTabStrip.MARGIN_X) + UIScale.scale(SubTabStrip.PADDING_X) / 2,
          selected.y + selected.height / 2);
    });
    assertEquals("the focused selected box is on the focus color", UIManager.getColor("TabbedPane.focusColor").getRGB(),
        pixel[0]);
  }

  /** Sub-tabs with {@link #TITLES}, laid out at {@link #WIDTH} x {@link #HEIGHT}; call on the event thread. */
  private static JTabbedPane tabs() {
    return tabs(TITLES);
  }

  /** Sub-tabs with {@code titles}, laid out at {@link #WIDTH} x {@link #HEIGHT}; call on the event thread. */
  private static JTabbedPane tabs(String... titles) {
    final JTabbedPane tabs = SubTabStrip.createTabs();
    assertTrue("the boxes are drawn by the sub-tabs' own UI", tabs.getUI() instanceof SubTabStrip.BoxTabbedPaneUI);
    for (String title : titles) {
      tabs.addTab(title, new JPanel());
    }
    tabs.setSize(WIDTH, HEIGHT);
    tabs.doLayout();
    return tabs;
  }
}
