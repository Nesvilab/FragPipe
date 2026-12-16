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

import java.awt.Color;
import java.awt.Component;
import java.awt.Container;
import java.awt.Dimension;
import java.awt.Graphics2D;
import java.awt.Rectangle;
import java.awt.image.BufferedImage;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import javax.swing.AbstractButton;
import javax.swing.CellRendererPane;
import javax.swing.JCheckBox;
import javax.swing.JComboBox;
import javax.swing.JComponent;
import javax.swing.JEditorPane;
import javax.swing.JFrame;
import javax.swing.JLabel;
import javax.swing.JLayeredPane;
import javax.swing.JList;
import javax.swing.JRadioButton;
import javax.swing.JRootPane;
import javax.swing.JScrollBar;
import javax.swing.JScrollPane;
import javax.swing.JSpinner;
import javax.swing.JTabbedPane;
import javax.swing.JTable;
import javax.swing.JTextArea;
import javax.swing.JTextField;
import javax.swing.JTree;
import javax.swing.JViewport;
import javax.swing.RepaintManager;
import javax.swing.ScrollPaneConstants;
import javax.swing.SwingUtilities;
import javax.swing.border.Border;
import javax.swing.border.CompoundBorder;
import javax.swing.border.TitledBorder;
import javax.swing.plaf.UIResource;
import org.nesvilab.utils.swing.BoldTitledBorder;
import org.nesvilab.utils.swing.WidthTrackingPanel;

/**
 * Lays out FragPipe's main window off screen at the size it has maximized on a given screen, paints it and the whole
 * page of its selected tab, and measures that page, for {@link Screenshots}. The window stays as it is on this
 * computer's screen: its root pane is laid out at the other size, painted into an image and laid out at its own size
 * again in one pass on the EDT, so nothing on screen sees the other size, and a screen larger than this computer's
 * renders as well.
 */
final class ScreenshotWindow {

  /**
   * The columns of metrics.tsv after the file, tab, sub-tab and variant, in the order {@link Shot#metrics} has them.
   * Sizes are in pixels; several values, separated by ";", are for a tab with several pages that scroll.
   * <ul>
   *   <li>{@code window_WxH}: the window's root pane; {@code tab_area_WxH}: the selected tab's page in the tabs;
   *   {@code viewport_WxH}, {@code page_WxH} and {@code page_pref_WxH}: each page's viewport, laid-out and preferred
   *   size ("-" and the tab itself for a tab that does not scroll).</li>
   *   <li>{@code overflow_V}, {@code overflow_H}: how far the page is larger than its viewport as laid out. Where the
   *   window is narrower than the tabs can be, the tabs keep their minimum width and the window cuts them
   *   ({@code tabs_cut_W} at the right), so the viewport is wider than what shows: compare {@code window_needs_W}
   *   with the window's width instead.</li>
   *   <li>{@code page_min_W}: the page's minimum width; {@code page_needs_W}: the width the tabs need for it
   *   ({@link MainWindowWidth#forPage}); {@code window_needs_W}: the width the window needs for it, which is
   *   {@code page_needs_W} plus the room the window takes around the tabs.</li>
   *   <li>{@code tab_row_W}: the width the tabs need for their row of headers ({@link MainWindowWidth#tabRow});
   *   {@code tabs_min_W}: for that and every page laid out so far ({@link MainWindowWidth#of}); {@code tabs_room_W}:
   *   the width the window gives the tabs; {@code tabs_cut_W}: how much of the tabs is past the window's right
   *   edge.</li>
   *   <li>Counts of the visible controls of the page by kind; {@code cards}, boxes with a bold title, and
   *   {@code inner_boxes}, boxes with a plain one; {@code controls}, all but labels and text areas, and
   *   {@code controls_disabled}.</li>
   * </ul>
   */
  static final List<String> COLUMNS = List.of(
      "window_WxH", "tab_area_WxH", "viewport_WxH", "page_WxH", "page_pref_WxH", "overflow_V", "overflow_H",
      "page_min_W", "page_needs_W", "window_needs_W", "tab_row_W", "tabs_min_W", "tabs_room_W", "tabs_cut_W",
      "checkboxes", "radios", "text_fields", "spinners", "combos", "buttons", "tables", "labels", "text_areas",
      "cards", "inner_boxes", "controls", "controls_disabled");

  /**
   * A picture with fewer colours than this shows nothing: the text of a page alone brings dozens of shades, a page that
   * painted nothing has its background and a few borders.
   */
  private static final int MIN_COLORS = 16;
  /** How many times the window is grown to fit the whole page before giving up on it. */
  private static final int MAX_GROWS = 10;
  /** FlatLaf's title bar, which it draws in the root pane where the window manager does not draw one (Windows). */
  private static final String FLATLAF_TITLE_PANE = "com.formdev.flatlaf.ui.FlatTitlePane";

  /**
   * A screen, {@code width} by {@code height} pixels at 100% scaling, of which the taskbar takes {@code taskbar} pixels
   * at the bottom: the rest is the work area, where a maximized window lies.
   */
  record Screen(int width, int height, int taskbar) {

    /** The name of the screen's folder of pictures: {@code <W>x<H>}. */
    String folder() {
      return width + "x" + height;
    }
  }

  /**
   * The pictures of the selected view on one screen: the window, as large as {@code windowSize}; the whole page of the
   * selected tab; the values of {@link #COLUMNS}; and what is wrong with the pictures, if anything.
   */
  record Shot(Screen screen, Dimension windowSize, BufferedImage window, BufferedImage page, List<String> metrics,
      List<String> problems) {
  }

  private final JFrame frame;
  private final JTabbedPane tabs;

  ScreenshotWindow(JFrame frame, JTabbedPane tabs) {
    this.frame = frame;
    this.tabs = tabs;
  }

  /**
   * The pictures of the selected view on each screen, the window then laid out at its own size again. What sits above
   * the window's content in its layered pane, such as a balloon tip, is hidden while it paints, and described in
   * {@code hidden}. Call on the EDT.
   */
  List<Shot> capture(List<Screen> screens, List<String> hidden) {
    final JRootPane root = frame.getRootPane();
    final Rectangle bounds = root.getBounds();
    final RepaintManager repaintManager = RepaintManager.currentManager(root);
    final boolean doubleBuffered = repaintManager.isDoubleBufferingEnabled();
    final List<Component> popups = hidePopups(hidden);
    repaintManager.setDoubleBufferingEnabled(false); // paint straight into the image
    final List<Shot> shots = new ArrayList<>();
    try {
      for (Screen screen : screens) {
        shots.add(capture(root, screen));
      }
    } finally {
      layOut(root, bounds.width, bounds.height);
      frame.validate();
      root.repaint();
      repaintManager.setDoubleBufferingEnabled(doubleBuffered);
      popups.forEach(c -> c.setVisible(true));
    }
    return shots;
  }

  private Shot capture(JRootPane root, Screen screen) {
    final Dimension size = windowSize(screen);
    layOut(root, size.width, size.height);
    final Component tab = tabs.getSelectedComponent();
    final List<String> problems = new ArrayList<>();
    final BufferedImage window = paint(root, size.width, size.height);
    final Rectangle tabArea = SwingUtilities.convertRectangle(tab.getParent(), tab.getBounds(), root)
        .intersection(new Rectangle(size));
    if (fewColors(window, tabArea)) {
      problems.add("the tab is blank in the window");
    }
    final List<JScrollPane> pages = pageScrolls(tab);
    final List<String> metrics = metrics(size, tab, pages);

    // The whole page: the window grown until the page fits in it, its scroll bar kept where it showed in the window, so
    // that the page keeps the width it had there.
    final Map<JScrollPane, Integer> policies = new LinkedHashMap<>();
    for (JScrollPane scroll : pages) {
      if (scroll.getVerticalScrollBar().isVisible()) {
        policies.put(scroll, scroll.getVerticalScrollBarPolicy());
        scroll.setVerticalScrollBarPolicy(ScrollPaneConstants.VERTICAL_SCROLLBAR_ALWAYS);
      }
    }
    final BufferedImage page;
    try {
      int width = size.width;
      int height = size.height;
      for (int grows = 0; ; grows++) {
        final Dimension over = overflow(tab, pages);
        if (over.width == 0 && over.height == 0) {
          break;
        }
        if (grows == MAX_GROWS) {
          problems.add("the page still overflows by " + over.width + "x" + over.height + " after growing the window "
              + MAX_GROWS + " times");
          break;
        }
        width += over.width;
        height += over.height;
        layOut(root, width, height);
      }
      page = paint(tab, tab.getWidth(), tab.getHeight());
    } finally {
      policies.forEach(JScrollPane::setVerticalScrollBarPolicy);
    }
    if (fewColors(page, new Rectangle(page.getWidth(), page.getHeight()))) {
      problems.add("the whole page is blank");
    }
    return new Shot(screen, size, window, page, metrics, problems);
  }

  /**
   * The size of the root pane of a window maximized on {@code screen}: the work area, less the window manager's title
   * bar where it draws one. On Windows, FlatLaf draws its own title bar in the root pane, and a maximized window's
   * root pane is the whole work area.
   */
  private Dimension windowSize(Screen screen) {
    int height = screen.height() - screen.taskbar();
    if (!hasFlatLafTitleBar(frame.getRootPane())) {
      height -= frame.getInsets().top;
    }
    return new Dimension(screen.width(), height);
  }

  static boolean hasFlatLafTitleBar(Container c) {
    for (Component child : c.getComponents()) {
      if (child.isVisible() && (child.getClass().getName().equals(FLATLAF_TITLE_PANE)
          || child instanceof Container && hasFlatLafTitleBar((Container) child))) {
        return true;
      }
    }
    return false;
  }

  /**
   * Lays out {@code root} at {@code width} by {@code height}, twice: text that wraps to its width (a WrappingLabel, an
   * HTML label) asks for the height it needs at the width the pass before gave it.
   */
  static void layOut(JRootPane root, int width, int height) {
    root.setSize(width, height);
    for (int pass = 0; pass < 2; pass++) {
      invalidateTree(root);
      root.validate();
    }
  }

  private static void invalidateTree(Component c) {
    c.invalidate();
    if (c instanceof Container) {
      for (Component child : ((Container) c).getComponents()) {
        invalidateTree(child);
      }
    }
  }

  static BufferedImage paint(Component c, int width, int height) {
    final BufferedImage image = new BufferedImage(Math.max(1, width), Math.max(1, height), BufferedImage.TYPE_INT_RGB);
    final Graphics2D g = image.createGraphics();
    try {
      g.setColor(c.getBackground() != null ? c.getBackground() : Color.WHITE);
      g.fillRect(0, 0, width, height);
      c.paint(g);
    } finally {
      g.dispose();
    }
    return image;
  }

  /** Whether the part {@code r} of {@code image} has fewer than {@link #MIN_COLORS} colours. */
  static boolean fewColors(BufferedImage image, Rectangle r) {
    final Set<Integer> colors = new HashSet<>();
    for (int y = r.y; y < r.y + r.height; y++) {
      for (int x = r.x; x < r.x + r.width; x++) {
        if (colors.add(image.getRGB(x, y)) && colors.size() >= MIN_COLORS) {
          return false;
        }
      }
    }
    return true;
  }

  /**
   * How much wider and taller the window has to be for the whole page of {@code tab} to show: as much as a page that
   * scrolls is larger than its viewport, or, for a tab that does not scroll, as its minimum size is larger than it.
   */
  private static Dimension overflow(Component tab, List<JScrollPane> pages) {
    if (pages.isEmpty()) {
      final Dimension min = tab.getMinimumSize();
      return new Dimension(Math.max(0, min.width - tab.getWidth()), Math.max(0, min.height - tab.getHeight()));
    }
    int width = 0;
    int height = 0;
    for (JScrollPane scroll : pages) {
      final JViewport viewport = scroll.getViewport();
      final Component view = viewport.getView();
      width = Math.max(width, view.getWidth() - viewport.getWidth());
      height = Math.max(height, view.getHeight() - viewport.getHeight());
    }
    return new Dimension(width, height);
  }

  /** The values of {@link #COLUMNS} for {@code tab} in a window of {@code size}. */
  private List<String> metrics(Dimension size, Component tab, List<JScrollPane> pages) {
    final List<String> viewports = new ArrayList<>();
    final List<String> laidOut = new ArrayList<>();
    final List<String> preferred = new ArrayList<>();
    final Dimension over = overflow(tab, pages);
    int minWidth = 0;
    int needs = 0;
    if (pages.isEmpty()) {
      viewports.add("-");
      laidOut.add(wxh(tab.getSize()));
      preferred.add(wxh(tab.getPreferredSize()));
      minWidth = tab.getMinimumSize().width;
      needs = tabs.getWidth() - tab.getWidth() + minWidth; // as TabWidthTest measures a tab that does not scroll
    }
    for (JScrollPane scroll : pages) {
      final JViewport viewport = scroll.getViewport();
      final WidthTrackingPanel view = (WidthTrackingPanel) viewport.getView();
      viewports.add(wxh(viewport.getSize()));
      laidOut.add(wxh(view.getSize()));
      preferred.add(wxh(view.getPreferredSize()));
      minWidth = Math.max(minWidth, view.getMinimumSize().width);
      needs = Math.max(needs, MainWindowWidth.forPage(tabs, view));
    }
    // The room the window takes around the tabs, as MainWindowWidth.around has it, but for the root pane's width here:
    // the frame keeps its own size while the root pane is laid out at the screen's.
    final Container parent = tabs.getParent();
    final int around = size.width - parent.getWidth() + parent.getMinimumSize().width - tabs.getMinimumSize().width;
    // how much of the tabs the window cuts at the right, where it is narrower than they can be
    final int cut = Math.max(0, tabs.getX() + tabs.getWidth() - parent.getWidth());
    final Counts n = new Counts();
    count(tab, n);
    return List.of(wxh(size), wxh(tab.getSize()), String.join(";", viewports), String.join(";", laidOut),
        String.join(";", preferred), String.valueOf(over.height), String.valueOf(over.width),
        String.valueOf(minWidth), String.valueOf(needs), String.valueOf(needs + around),
        String.valueOf(MainWindowWidth.tabRow(tabs)), String.valueOf(MainWindowWidth.of(tabs)),
        String.valueOf(size.width - around), String.valueOf(cut),
        String.valueOf(n.checkboxes), String.valueOf(n.radios), String.valueOf(n.textFields),
        String.valueOf(n.spinners), String.valueOf(n.combos), String.valueOf(n.buttons), String.valueOf(n.tables),
        String.valueOf(n.labels), String.valueOf(n.textAreas), String.valueOf(n.cards), String.valueOf(n.innerBoxes),
        String.valueOf(n.checkboxes + n.radios + n.textFields + n.spinners + n.combos + n.buttons + n.tables),
        String.valueOf(n.disabled));
  }

  private static String wxh(Dimension d) {
    return d.width + "x" + d.height;
  }

  /** The visible components of a page, by kind. */
  static final class Counts {
    int checkboxes;
    int radios;
    int textFields;
    int spinners;
    int combos;
    int buttons;
    int tables;
    int labels;
    int textAreas;
    /** Boxes with a bold title (BoldTitledBorder), the outermost boxes of a page. */
    int cards;
    /** Boxes with a plain title, inside the cards. */
    int innerBoxes;
    /** Controls (all but labels and text areas) that are disabled. */
    int disabled;
  }

  /** Counts the visible components under {@code c}; of a JTabbedPane, only those on its selected page. */
  static void count(Component c, Counts n) {
    if (!c.isVisible() || c instanceof CellRendererPane || c instanceof JScrollBar) {
      return;
    }
    if (c instanceof JComponent) {
      countBoxes(((JComponent) c).getBorder(), n);
    }
    final boolean control = c instanceof AbstractButton || c instanceof JSpinner || c instanceof JComboBox
        || c instanceof JTable || c instanceof JList || c instanceof JTree || c instanceof JTextField;
    if (control && !c.isEnabled()) {
      n.disabled++;
    }
    if (c instanceof JCheckBox) {
      n.checkboxes++;
    } else if (c instanceof JRadioButton) {
      n.radios++;
    } else if (c instanceof AbstractButton) {
      n.buttons++;
    } else if (c instanceof JSpinner) {
      n.spinners++;
    } else if (c instanceof JComboBox) {
      n.combos++;
    } else if (c instanceof JTable || c instanceof JList || c instanceof JTree) {
      n.tables++;
    } else if (c instanceof JTextField) {
      n.textFields++;
    } else if (c instanceof JTextArea || c instanceof JEditorPane) {
      n.textAreas++;
    } else if (c instanceof JLabel) {
      final JLabel label = (JLabel) c;
      if (label.getIcon() != null || label.getText() != null && !label.getText().isEmpty()) {
        n.labels++;
      }
    } else if (c instanceof JTabbedPane) {
      final Component page = ((JTabbedPane) c).getSelectedComponent();
      if (page != null) {
        count(page, n);
      }
    } else if (c instanceof Container) {
      for (Component child : ((Container) c).getComponents()) {
        count(child, n);
      }
    }
  }

  private static void countBoxes(Border b, Counts n) {
    if (b instanceof CompoundBorder) {
      countBoxes(((CompoundBorder) b).getOutsideBorder(), n);
      countBoxes(((CompoundBorder) b).getInsideBorder(), n);
    } else if (b instanceof BoldTitledBorder) {
      n.cards++;
    } else if (b instanceof TitledBorder && !(b instanceof UIResource)) {
      n.innerBoxes++;
    }
  }

  /**
   * The visible scroll panes of {@code root} whose view follows their width ({@link WidthTrackingPanel}): the pages,
   * the outermost only.
   */
  static List<JScrollPane> pageScrolls(Component root) {
    final List<JScrollPane> found = new ArrayList<>();
    collectPageScrolls(root, found);
    return found;
  }

  private static void collectPageScrolls(Component c, List<JScrollPane> found) {
    if (!c.isVisible()) {
      return;
    }
    if (c instanceof JScrollPane && ((JScrollPane) c).getViewport().getView() instanceof WidthTrackingPanel) {
      found.add((JScrollPane) c);
      return;
    }
    if (c instanceof Container) {
      for (Component child : ((Container) c).getComponents()) {
        collectPageScrolls(child, found);
      }
    }
  }

  /**
   * Hides what sits above the window's content in its layered pane (balloon tips, popups) and describes each in
   * {@code hidden}. FlatLaf's title bar is in the content's layer. Returns what to show again.
   */
  private List<Component> hidePopups(List<String> hidden) {
    final List<Component> popups = new ArrayList<>();
    final JLayeredPane layered = frame.getLayeredPane();
    for (Component c : layered.getComponents()) {
      if (c.isVisible() && layered.getLayer(c) > JLayeredPane.FRAME_CONTENT_LAYER) {
        popups.add(c);
        hidden.add(c.getClass().getName() + ": " + Screenshots.abbreviate(Screenshots.texts(c), 200));
        c.setVisible(false);
      }
    }
    return popups;
  }
}
