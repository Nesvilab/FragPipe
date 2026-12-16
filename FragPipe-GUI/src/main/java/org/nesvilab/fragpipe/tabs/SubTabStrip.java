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

import com.formdev.flatlaf.FlatClientProperties;
import com.formdev.flatlaf.FlatLaf;
import com.formdev.flatlaf.ui.FlatTabbedPaneUI;
import com.formdev.flatlaf.ui.FlatUIUtils;
import com.formdev.flatlaf.util.ColorFunctions;
import com.formdev.flatlaf.util.UIScale;
import java.awt.Color;
import java.awt.Graphics;
import java.awt.Graphics2D;
import java.awt.RenderingHints;
import java.awt.Shape;
import java.awt.geom.RoundRectangle2D;
import javax.swing.JComponent;
import javax.swing.JPanel;
import javax.swing.JScrollPane;
import javax.swing.JTabbedPane;
import javax.swing.UIManager;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.FormLayouts;

/**
 * The sub-tabs at the top of the Special Reports and Quant tabs, and the look of the Library Builder tab's bar of
 * steps ({@link StepBar}), which is drawn to match them. Each sub-tab is a box sized to its title, left-aligned, with a
 * small gap between boxes, and a gap between the last row of boxes and the line under them. A selected box takes the
 * page's background with the accent bar along its top; the others sit on a slightly darker fill. Both tabs title a
 * sub-tab with its method in bold over the tool that runs it in the usual font ({@link #title}), and give each sub-tab
 * a page that scrolls on its own ({@link #page}). The tabbed pane's own font stays the usual one, not the bold font of
 * the main window's tabs above it.
 */
final class SubTabStrip {

  /**
   * Height of the row a box sits in, margins included, before FlatLaf scales it for the screen: a box of 32 px. A
   * title taller than the box leaves room for makes the row taller, as the two-line titles of the sub-tabs do.
   */
  static final int HEIGHT = 40;
  /** Room above and below a box within its row, before scaling. */
  static final int MARGIN_Y = 4;
  /** Room between a box's top or bottom edge and its title, at the least, before scaling. */
  static final int PADDING_Y = 4;
  /** Room left and right of a box within its row, half the gap between two boxes, before scaling. */
  static final int MARGIN_X = 3;
  /** Room between a box's edge and its title, left and right, before scaling. */
  static final int PADDING_X = 12;
  /** Height of the bar that marks a selected box, before scaling. */
  static final int SELECTION_HEIGHT = 3;
  /** Diameter of a box's rounded corners, before scaling. */
  static final int ARC = 8;
  /**
   * Room between the last row of boxes and the line under them, below the row's own margin, before scaling: with
   * {@link #MARGIN_Y}, 12 px between a box's bottom edge and the line. The page starts right under the line.
   */
  static final int GAP_BELOW = 8;

  private SubTabStrip() {
  }

  /**
   * Sub-tabs drawn as boxes ({@link BoxTabbedPaneUI}), left-aligned and each as wide as its title, wrapping onto
   * another row when they do not fit. The tab area's bottom inset is the gap ({@link #GAP_BELOW}) below the last row,
   * above the line ({@link BoxTabbedPaneUI#paintContentBorder}).
   */
  static JTabbedPane createTabs() {
    final JTabbedPane tabs = new JTabbedPane(JTabbedPane.TOP, JTabbedPane.WRAP_TAB_LAYOUT) {
      @Override
      public void updateUI() {
        // A theme change installs a fresh UI; keep it the box-drawing one, which needs FlatLaf's defaults.
        if (UIManager.getLookAndFeel() instanceof FlatLaf) {
          setUI(new BoxTabbedPaneUI());
        } else {
          super.updateUI();
        }
      }
    };
    tabs.putClientProperty(FlatClientProperties.TABBED_PANE_TAB_HEIGHT, HEIGHT);
    tabs.putClientProperty(FlatClientProperties.STYLE, "tabInsets: " + (MARGIN_Y + PADDING_Y) + ","
        + (MARGIN_X + PADDING_X) + "," + (MARGIN_Y + PADDING_Y) + "," + (MARGIN_X + PADDING_X) + ";"
        + " tabAreaInsets: 0,0," + GAP_BELOW + ",0; tabsOpaque: true; showTabSeparators: false");
    return tabs;
  }

  /**
   * The title of a sub-tab of {@code tabs}: the {@code method} in bold on the first line and the {@code tool} that
   * runs it on a second line a point smaller, not bold, both centered and in the sub-tabs' font.
   */
  static String title(JTabbedPane tabs, String method, String tool) {
    final int toolFontSize = Math.round(tabs.getFont().getSize2D() - 1);
    return "<html><center><b>" + method + "</b><br>"
        + "<span style='font-size: " + toolFontSize + "pt'>" + tool + "</span>"
        + "</center></html>";
  }

  /**
   * A sub-tab's page: {@code rows} stacked from the top, each as wide as the page, 16 px apart, with a main tab's page
   * insets ({@link FormLayouts#page()}), in a scroll pane that follows the page's width. Each page scrolls on its own,
   * so the sub-tabs stay in view however long the page is.
   */
  static JScrollPane page(JComponent... rows) {
    final JPanel page = new JPanel(FormLayouts.page());
    for (JComponent row : rows) {
      page.add(row);
    }
    return SwingUtils.wrapInScrollFollowingWidth(page);
  }

  /** The page's background, which a selected box takes. */
  static Color pageBackground() {
    final Color c = UIManager.getColor("Panel.background");
    return c != null ? c : new Color(0xF2F2F2);
  }

  /** The fill of a box that is not selected. */
  static Color stripBackground() {
    return ColorFunctions.darken(pageBackground(), 0.05f);
  }

  /** The fill of a box that is not selected, under the mouse. */
  static Color hoverBackground() {
    return ColorFunctions.darken(pageBackground(), 0.09f);
  }

  /** The fill of a box: the page's background when selected, darker otherwise, and darker still under the mouse. */
  static Color fill(boolean selected, boolean hover) {
    return selected ? pageBackground() : hover ? hoverBackground() : stripBackground();
  }

  /** The accent color of the bar that marks a selected box. */
  static Color selectionColor() {
    final Color c = UIManager.getColor("TabbedPane.underlineColor");
    return c != null ? c : new Color(0x4083C9);
  }

  /** The color of a box's outline. */
  static Color lineColor() {
    for (String key : new String[] {"TabbedPane.tabSeparatorColor", "TabbedPane.contentAreaColor", "Component.borderColor"}) {
      final Color c = UIManager.getColor(key);
      if (c != null) {
        return c;
      }
    }
    return Color.GRAY;
  }

  /**
   * Draws a box in the row cell at {@code (x, y, w, h)}, inset by the margins: its {@code fill} ({@link #fill}), the
   * accent bar along its top when selected, and its outline.
   */
  static void paintBox(Graphics g, int x, int y, int w, int h, boolean selected, Color fill) {
    final int mx = UIScale.scale(MARGIN_X);
    final int my = UIScale.scale(MARGIN_Y);
    final int bx = x + mx;
    final int by = y + my;
    final int bw = w - 2 * mx;
    final int bh = h - 2 * my;
    if (bw <= 0 || bh <= 0) {
      return;
    }
    final Graphics2D g2 = (Graphics2D) g.create();
    try {
      g2.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON);
      g2.setRenderingHint(RenderingHints.KEY_STROKE_CONTROL, RenderingHints.VALUE_STROKE_PURE);
      final float arc = UIScale.scale((float) ARC);
      final float line = Math.max(1f, UIScale.scale(1f));
      final Shape outer = new RoundRectangle2D.Float(bx, by, bw, bh, arc, arc);
      g2.setColor(fill);
      g2.fill(outer);
      if (selected) {
        final Shape clip = g2.getClip();
        g2.clip(outer);
        g2.setColor(selectionColor());
        g2.fillRect(bx, by, bw, UIScale.scale(SELECTION_HEIGHT));
        g2.setClip(clip);
      }
      g2.setColor(lineColor());
      g2.draw(new RoundRectangle2D.Float(bx + line / 2, by + line / 2, bw - line, bh - line, arc, arc));
    } finally {
      g2.dispose();
    }
  }

  /**
   * FlatLaf's tabbed pane UI, drawing each tab as a box ({@link #paintBox}) in place of FlatLaf's tab background,
   * border and selection underline. FlatLaf still lays the tabs out, draws their titles and tracks the mouse. As in
   * FlatLaf, the selected box takes the theme's focus color while the sub-tabs have the keyboard focus, where the
   * arrow keys change the sub-tab.
   */
  static class BoxTabbedPaneUI extends FlatTabbedPaneUI {

    @Override
    protected void paintTabBackground(Graphics g, int tabPlacement, int tabIndex, int x, int y, int w, int h,
        boolean isSelected) {
      final boolean hover = tabIndex == getRolloverTab() && tabPane.isEnabledAt(tabIndex);
      final boolean focused = isSelected && focusColor != null && hasFocus();
      paintBox(g, x, y, w, h, isSelected, focused ? focusColor : fill(isSelected, hover));
    }

    /** Whether the sub-tabs have the keyboard focus. */
    boolean hasFocus() {
      return FlatUIUtils.isPermanentFocusOwner(tabPane);
    }

    @Override
    protected void paintTabBorder(Graphics g, int tabPlacement, int tabIndex, int x, int y, int w, int h,
        boolean isSelected) {
      // The box's outline is drawn with its fill.
    }

    @Override
    protected void paintTabSelection(Graphics g, int tabPlacement, int tabIndex, int x, int y, int w, int h) {
      // The box's accent bar is drawn with its fill.
    }

    /**
     * FlatLaf draws the line between the tabs and the page right under the last row of tabs, leaving the tab area's
     * bottom inset below the line. This draws it below the inset, where the page starts, so that the inset
     * ({@link #GAP_BELOW}) is the gap between the boxes and the line.
     */
    @Override
    protected void paintContentBorder(Graphics g, int tabPlacement, int selectedIndex) {
      if (tabPlacement != JTabbedPane.TOP) {
        super.paintContentBorder(g, tabPlacement, selectedIndex);
        return;
      }
      final Graphics g2 = g.create();
      try {
        g2.translate(0, getTabAreaInsets(tabPlacement).bottom);
        super.paintContentBorder(g2, tabPlacement, selectedIndex);
      } finally {
        g2.dispose();
      }
    }
  }
}
