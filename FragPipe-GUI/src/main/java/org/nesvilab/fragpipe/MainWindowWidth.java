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

package org.nesvilab.fragpipe;

import com.formdev.flatlaf.util.UIScale;
import java.awt.Component;
import java.awt.Container;
import java.awt.Dimension;
import java.awt.Insets;
import java.awt.Rectangle;
import java.awt.Window;
import java.util.ArrayList;
import java.util.List;
import javax.swing.JScrollBar;
import javax.swing.JScrollPane;
import javax.swing.JTabbedPane;
import javax.swing.JViewport;
import javax.swing.ScrollPaneConstants;
import javax.swing.SwingUtilities;
import javax.swing.UIManager;
import org.nesvilab.utils.ScreenUtils;
import org.nesvilab.utils.swing.WidthTrackingPanel;

/**
 * How narrow the main window can get: as wide as its row of tab headers, so that every tab is in view without
 * scrolling the row, and no narrower than any tab can be laid out without being cut. That is a tab's own minimum
 * width, and, for a page that follows the window's width ({@link WidthTrackingPanel}), the page's minimum width with
 * room for its vertical scroll bar. TabWidthTest checks that the row of tab headers is the widest of these.
 */
final class MainWindowWidth {

  private MainWindowWidth() {
  }

  /**
   * Sets {@code frame}'s minimum size: as wide as {@code tabs} needs ({@link #of}) plus the frame's own edges, but no
   * wider than the screen it is on, where a page too wide for it scrolls sideways; and {@code minHeight} tall. Call
   * once {@code frame} is packed, so that its edges and the layout of {@code tabs} are known. On a frame that does
   * not give Windows its minimum in the screen's pixels, as {@link org.nesvilab.utils.swing.MinimumSizeFrame} does,
   * the minimum does not hold on a scaled screen.
   */
  static void setMinimum(Window frame, JTabbedPane tabs, int minHeight) {
    measure(frame, tabs, minHeight);
    // On another screen, text can be a few units wider or narrower at its scaling, and the screen narrower: once the
    // frame is laid out for that screen, measure again.
    frame.addPropertyChangeListener("graphicsConfiguration", e -> SwingUtilities.invokeLater(() -> {
      for (Component c : descendants(tabs)) {
        c.invalidate(); // each page measures its text again
      }
      tabs.invalidate();
      frame.validate();
      measure(frame, tabs, minHeight);
    }));
  }

  private static void measure(Window frame, JTabbedPane tabs, int minHeight) {
    final int width = around(frame, tabs) + of(tabs);
    final int screen = ScreenUtils.getScreenWorkingArea(frame).width;
    frame.setMinimumSize(new Dimension(Math.min(screen, width), minHeight));
  }

  /**
   * How much wider {@code frame} is than the room its layout gives {@code tabs}: its own edges, and the room the
   * layout leaves around {@code tabs}, which takes its parent's minimum width less its own. Not {@code frame}'s width
   * less that of {@code tabs}: in a frame too narrow for it, {@code tabs} keeps its minimum width and is cut.
   */
  static int around(Window frame, JTabbedPane tabs) {
    final Container parent = tabs.getParent();
    return frame.getWidth() - parent.getWidth() + parent.getMinimumSize().width - tabs.getMinimumSize().width;
  }

  /**
   * The narrowest {@code tabs} can be with every tab header in view and no tab cut. {@code tabs} must be laid out,
   * its pages included; a page not laid out yet is left out.
   */
  static int of(JTabbedPane tabs) {
    int width = Math.max(tabRow(tabs), tabs.getMinimumSize().width);
    for (Component c : descendants(tabs)) {
      if (c instanceof WidthTrackingPanel) {
        width = Math.max(width, forPage(tabs, (WidthTrackingPanel) c));
      }
    }
    return width;
  }

  /** The width {@code tabs} needs to show all its tab headers in one row, with no buttons to scroll it. */
  static int tabRow(JTabbedPane tabs) {
    if (tabs.getTabCount() == 0) {
      return 0;
    }
    final Rectangle row = new Rectangle(tabs.getBoundsAt(0));
    for (int i = 1; i < tabs.getTabCount(); i++) {
      row.add(tabs.getBoundsAt(i));
    }
    final Insets pane = tabs.getInsets();
    final Insets area = tabAreaInsets();
    return pane.left + area.left + row.width + area.right + pane.right;
  }

  /**
   * The width {@code tabs} needs for {@code page} to get at least its minimum width, with room for its vertical
   * scroll bar whether that shows now or not; 0 for a page that is not in a scroll pane or not laid out yet.
   */
  static int forPage(JTabbedPane tabs, WidthTrackingPanel page) {
    if (!(page.getParent() instanceof JViewport) || !(page.getParent().getParent() instanceof JScrollPane)) {
      return 0;
    }
    final JViewport viewport = (JViewport) page.getParent();
    if (viewport.getWidth() <= 0) {
      return 0;
    }
    final JScrollPane scroll = (JScrollPane) viewport.getParent();
    final JScrollBar bar = scroll.getVerticalScrollBar();
    final boolean barMayShow = scroll.getVerticalScrollBarPolicy() != ScrollPaneConstants.VERTICAL_SCROLLBAR_NEVER;
    final int barWidth = barMayShow && !bar.isVisible() ? bar.getPreferredSize().width : 0;
    // The viewport gets wider or narrower by as many pixels as the tabs do, so the room around it stays as it is now.
    final int around = tabs.getWidth() - viewport.getWidth();
    return around + barWidth + page.getMinimumSize().width;
  }

  /** The room FlatLaf leaves left and right of the row of tab headers, scaled for the screen. */
  private static Insets tabAreaInsets() {
    final Insets insets = UIManager.getInsets("TabbedPane.tabAreaInsets");
    return insets == null ? new Insets(0, 0, 0, 0) : UIScale.scale(insets);
  }

  private static List<Component> descendants(Container root) {
    final List<Component> all = new ArrayList<>();
    for (Component c : root.getComponents()) {
      all.add(c);
      if (c instanceof Container) {
        all.addAll(descendants((Container) c));
      }
    }
    return all;
  }
}
