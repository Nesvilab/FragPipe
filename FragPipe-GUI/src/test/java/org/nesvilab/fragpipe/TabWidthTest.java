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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertTrue;

import java.awt.Component;
import java.awt.Dimension;
import java.awt.GraphicsEnvironment;
import java.awt.Rectangle;
import java.util.ArrayList;
import java.util.List;
import javax.swing.JButton;
import javax.swing.JCheckBox;
import javax.swing.JComponent;
import javax.swing.JFrame;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JScrollBar;
import javax.swing.JScrollPane;
import javax.swing.JTabbedPane;
import javax.swing.JViewport;
import javax.swing.LookAndFeel;
import javax.swing.ScrollPaneConstants;
import javax.swing.UIManager;
import javax.swing.plaf.basic.BasicHTML;
import net.miginfocom.layout.CC;
import net.miginfocom.layout.LC;
import net.miginfocom.swing.MigLayout;
import org.junit.AfterClass;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.UiTab;
import org.nesvilab.fragpipe.tabs.TabConfig;
import org.nesvilab.fragpipe.tabs.TabDatabase;
import org.nesvilab.fragpipe.tabs.TabDeNovo;
import org.nesvilab.fragpipe.tabs.TabDiaPseudoMs2;
import org.nesvilab.fragpipe.tabs.TabDownstream;
import org.nesvilab.fragpipe.tabs.TabGlyco;
import org.nesvilab.fragpipe.tabs.TabLibraryBuilder;
import org.nesvilab.fragpipe.tabs.TabMsfragger;
import org.nesvilab.fragpipe.tabs.TabQuant;
import org.nesvilab.fragpipe.tabs.TabReports;
import org.nesvilab.fragpipe.tabs.TabRun;
import org.nesvilab.fragpipe.tabs.TabSkyline;
import org.nesvilab.fragpipe.tabs.TabValidation;
import org.nesvilab.utils.ScreenUtils;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.MinimumSizeFrame;
import org.nesvilab.utils.swing.PanelTestSupport;
import org.nesvilab.utils.swing.TextConsole;
import org.nesvilab.utils.swing.WidthTrackingPanel;

/**
 * The main window can get no narrower than its row of tab headers ({@link MainWindowWidth}), and at that width every
 * tab header is in view and no tab is cut: each tab gets at least its minimum width, each page that follows the
 * window's width ({@link WidthTrackingPanel}) gets at least its minimum width with room for its vertical scroll bar,
 * and no HTML label asks for more than the row, as a note written on one line would. The window is built as FragPipe
 * builds it, under FlatLaf with FragPipe's theme ({@link SwingUtils#setLaf}) as FragPipe runs, with every step of the
 * Library Builder tab checked so that all its panels show. The Workflow tab, which needs FragPipe's runtime
 * properties, is an empty panel here.
 */
public class TabWidthTest {

  private static final String ICONS = "/org/nesvilab/fragpipe/icons/";
  /** Height of the window: short enough that most pages show their vertical scroll bar. */
  private static final int HEIGHT = 700;

  private static LookAndFeel previous;
  private static JFrame frame;
  private static JTabbedPane tabs;
  /** The room the window and its layout leave around the tabs, measured in the packed window, if they fit in it. */
  private static int around;
  /** Whether the tabs fit in the packed window, which Windows makes no wider than the desktop. */
  private static boolean fit;

  @BeforeClass
  public static void buildTheWindow() throws Exception {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
    previous = UIManager.getLookAndFeel();
    PanelTestSupport.settle(SwingUtils::setLaf);
    PanelTestSupport.settle(TabWidthTest::build);
  }

  @AfterClass
  public static void cleanUp() throws Exception {
    PanelTestSupport.settle(() -> {
      if (tabs != null) {
        // the tabs too: Run, Downstream and Special Reports are on the bus, and are not in a scroll pane
        final List<Component> all = new ArrayList<>(PanelTestSupport.descendants(tabs));
        for (Component c : all) {
          if (Bus.isRegistered(c)) {
            Bus.unregister(c);
          }
          Bus.removeStickyEvent((Object) c);
        }
      }
      if (frame != null) {
        frame.dispose();
      }
      if (previous != null) {
        try {
          UIManager.setLookAndFeel(previous);
        } catch (Exception e) {
          throw new IllegalStateException(e);
        }
      }
    });
  }

  @Test
  public void theRowOfTabHeadersSetsTheMinimumWidth() throws Exception {
    final int[] widths = new int[2];
    final List<String> wider = new ArrayList<>();
    PanelTestSupport.settle(() -> {
      widths[0] = MainWindowWidth.tabRow(tabs);
      widths[1] = MainWindowWidth.of(tabs);
      for (int i = 0; i < tabs.getTabCount(); i++) {
        final Component tab = tabs.getComponentAt(i);
        final int around = tabs.getWidth() - tab.getWidth();
        if (around + tab.getMinimumSize().width > widths[0]) {
          wider.add(tabs.getTitleAt(i) + ": needs " + (around + tab.getMinimumSize().width));
        }
        for (Component c : PanelTestSupport.descendants((JComponent) tab)) {
          if (c instanceof WidthTrackingPanel && MainWindowWidth.forPage(tabs, (WidthTrackingPanel) c) > widths[0]) {
            wider.add(tabs.getTitleAt(i) + ": a page needs " + MainWindowWidth.forPage(tabs, (WidthTrackingPanel) c));
          }
        }
      }
    });
    assertTrue("the row of tab headers has a width: " + widths[0], widths[0] > 500);
    assertEquals("wider than the " + widths[0] + " px row of tab headers", List.of(), wider);
    assertEquals("the tabs can be as narrow as their row of headers", widths[0], widths[1]);
  }

  @Test
  public void theWindowCanGetNoNarrowerThanItsTabsNeed() throws Exception {
    final int[] widths = new int[5];
    assumeTheScreenIsWideEnough();
    PanelTestSupport.settle(() -> {
      widths[0] = frame.getMinimumSize().width;
      widths[1] = frame.getWidth();
      widths[2] = tabs.getWidth();
      widths[3] = MainWindowWidth.of(tabs);
      frame.setSize(widths[0] - 100, HEIGHT);
      widths[4] = frame.getWidth();
      frame.setSize(widths[0], HEIGHT);
      frame.validate();
    });
    assertEquals("as wide as the row of tab headers and the room around the tabs", around + widths[3], widths[0]);
    assertEquals("laid out at its minimum width", widths[0], widths[1]);
    assertEquals("at its minimum width, the window gives its tabs what they need", widths[3], widths[2]);
    assertEquals("asked to be narrower, the window stays at its minimum width", widths[0], widths[4]);
  }

  @Test
  public void theRoomAroundTheTabsIsMeasuredAlsoInAWindowTooNarrowForThem() throws Exception {
    final int[] widths = new int[3];
    Assume.assumeTrue("the tabs do not fit in the packed window: the screen is too narrow for them", fit);
    PanelTestSupport.settle(() -> {
      final Dimension min = frame.getMinimumSize();
      try {
        widths[0] = MainWindowWidth.around(frame, tabs);
        frame.setMinimumSize(null); // as on a screen narrower than the tabs need
        frame.setSize(800, HEIGHT);
        frame.validate();
        widths[1] = MainWindowWidth.around(frame, tabs);
        widths[2] = frame.getWidth() - tabs.getWidth();
      } finally {
        frame.setMinimumSize(min);
        frame.setSize(min.width, HEIGHT);
        frame.validate();
      }
    });
    assertEquals("in the window at its minimum width", around, widths[0]);
    assertEquals("in a window too narrow for the tabs", around, widths[1]);
    assertTrue("there, the tabs keep their minimum width and are cut: " + widths[2], widths[2] < around);
  }

  @Test
  public void atTheMinimumWidthEveryTabHeaderIsInView() throws Exception {
    final List<String> problems = new ArrayList<>();
    final boolean[] buttonsOneNarrower = new boolean[1];
    assumeTheScreenIsWideEnough();
    PanelTestSupport.settle(() -> {
      if (scrollButtonShows()) {
        problems.add("the row of tab headers shows buttons to scroll it");
      }
      for (int i = 0; i < tabs.getTabCount(); i++) {
        final Rectangle r = tabs.getBoundsAt(i);
        if (r.x < 0 || r.x + r.width > tabs.getWidth()) {
          problems.add(tabs.getTitleAt(i) + " is out of view at " + r);
        }
      }
      // A pixel narrower, the row no longer fits: the test above can fail.
      tabs.setSize(tabs.getWidth() - 1, tabs.getHeight());
      tabs.doLayout();
      buttonsOneNarrower[0] = scrollButtonShows();
      frame.validate();
    });
    assertEquals(List.of(), problems);
    assertTrue("a pixel narrower, the row of tab headers needs its scroll buttons", buttonsOneNarrower[0]);
  }

  @Test
  public void atTheMinimumWidthNoTabIsCut() throws Exception {
    final List<String> cut = new ArrayList<>();
    final int[] pages = new int[1];
    assumeTheScreenIsWideEnough();
    PanelTestSupport.settle(() -> {
      final int selected = tabs.getSelectedIndex();
      for (int i = 0; i < tabs.getTabCount(); i++) {
        // each tab as the user sees it: selected, and laid out
        tabs.setSelectedIndex(i);
        frame.validate();
        final Component tab = tabs.getComponentAt(i);
        if (tab.getWidth() < tab.getMinimumSize().width) {
          cut.add(tabs.getTitleAt(i) + ": " + tab.getWidth() + " wide, under its minimum " + tab.getMinimumSize().width);
        }
        for (Component c : PanelTestSupport.descendants((JComponent) tab)) {
          if (!(c instanceof WidthTrackingPanel)) {
            continue;
          }
          final JViewport viewport = (JViewport) c.getParent();
          final JScrollPane scroll = (JScrollPane) viewport.getParent();
          final JScrollBar bar = scroll.getVerticalScrollBar();
          final boolean barMayShow = scroll.getVerticalScrollBarPolicy() != ScrollPaneConstants.VERTICAL_SCROLLBAR_NEVER;
          final int room = viewport.getWidth() - (barMayShow && !bar.isVisible() ? bar.getPreferredSize().width : 0);
          if (viewport.getWidth() <= 0) {
            cut.add(tabs.getTitleAt(i) + ": a page is not laid out");
          }
          pages[0]++;
          if (room < c.getMinimumSize().width) {
            cut.add(tabs.getTitleAt(i) + ": a page has " + room + " px, under its minimum " + c.getMinimumSize().width);
          }
        }
      }
      tabs.setSelectedIndex(selected);
      frame.validate();
    });
    assertEquals(List.of(), cut);
    assertTrue("the pages that follow the window's width were checked: " + pages[0], pages[0] >= 10);
  }

  @Test
  public void noHtmlLabelIsWiderThanTheRowOfTabHeaders() throws Exception {
    final List<String> wide = new ArrayList<>();
    PanelTestSupport.settle(() -> {
      final int row = MainWindowWidth.tabRow(tabs);
      for (int i = 0; i < tabs.getTabCount(); i++) {
        for (Component c : PanelTestSupport.descendants((JComponent) tabs.getComponentAt(i))) {
          if (c instanceof JLabel && BasicHTML.isHTMLString(((JLabel) c).getText())
              && c.getPreferredSize().width > row) {
            final String text = ((JLabel) c).getText();
            wide.add(tabs.getTitleAt(i) + ": a label " + c.getPreferredSize().width + " wide: "
                + text.substring(0, Math.min(80, text.length())));
          }
        }
      }
    });
    assertEquals(List.of(), wide);
  }

  /**
   * Skips a test of the window at its minimum width when the screen is too narrow for the row of tab headers, and the
   * window's minimum is the screen's width instead.
   */
  private static void assumeTheScreenIsWideEnough() throws Exception {
    final boolean wideEnough = PanelTestSupport.build(
        () -> fit && around + MainWindowWidth.tabRow(tabs) < ScreenUtils.getScreenWorkingArea(frame).width);
    Assume.assumeTrue("the window's minimum width is the screen's: the screen is too narrow for the tabs", wideEnough);
  }

  /** Whether FlatLaf shows a button to scroll the row of tab headers, or to list the tabs out of view. */
  private static boolean scrollButtonShows() {
    for (Component c : tabs.getComponents()) {
      if (c instanceof JButton && c.isVisible() && c.getWidth() > 0) {
        return true;
      }
    }
    return false;
  }

  /**
   * The main window as FragPipe builds it ({@code Fragpipe.initUi}, {@code Fragpipe.createTabs},
   * {@code Fragpipe.displayMainWindow}), at its minimum width and {@link #HEIGHT} tall, packed but not shown.
   */
  private static void build() {
    final TabConfig config = new TabConfig(new TextConsole());
    final TabDiaPseudoMs2 dia = new TabDiaPseudoMs2();
    final TabDatabase db = new TabDatabase();
    final TabMsfragger msfragger = new TabMsfragger();
    final TabValidation validation = new TabValidation();
    final TabGlyco glyco = new TabGlyco();
    final TabLibraryBuilder libraryBuilder = new TabLibraryBuilder();
    for (JCheckBox box : new JCheckBox[] {libraryBuilder.getPanelEmpLib().getCheckRun(),
        libraryBuilder.getPanelTransferLearning().getCheckRun(), libraryBuilder.getPanelPredSpecLib().getCheckRun()}) {
      box.setSelected(true);
    }
    final TabQuant quant = new TabQuant();
    final TabDeNovo deNovo = new TabDeNovo();
    final TabSkyline skyline = new TabSkyline();
    final TabReports reports = new TabReports();
    final TabDownstream downstream = new TabDownstream();
    final TabRun run = new TabRun(new TextConsole(), downstream);

    tabs = Fragpipe.createMainTabs();
    for (UiTab t : List.of(
        new UiTab(TabConfig.TAB_NAME, config, ICONS + "150-cogs.png", null, true),
        new UiTab(Fragpipe.TAB_NAME_LCMS, new JPanel(), ICONS + "icon-workflow-16.png", null, true),
        new UiTab("DIA Pseudo MS2", dia, ICONS + "dia-umpire-16x16.png", null, true),
        new UiTab("Database", db, ICONS + "icon-dna-helix-16.png", null, true),
        new UiTab(Fragpipe.TAB_NAME_MSFRAGGER, msfragger, ICONS + "bolt-outlined-16.png", null, true),
        new UiTab("Validation", validation, ICONS + "icon-filtration-16.png", null, true),
        new UiTab("De Novo", deNovo, ICONS + "bolt-outlined-16.png", null, true),
        new UiTab("Glyco", glyco, ICONS + "glyco-16.png", null, true),
        new UiTab(TabLibraryBuilder.TAB_NAME, libraryBuilder, ICONS + "icon-library-16.png", null, false),
        new UiTab(TabQuant.TAB_NAME, quant, ICONS + "icon-scales-balance-color-2-16.png", null, false),
        new UiTab("Skyline", skyline, ICONS + "icon-skyline-16.png", null, true),
        new UiTab("Special Reports", reports, ICONS + "185-clipboard.png", null, false),
        new UiTab("Run", run, ICONS + "video-play-16.png", null, false),
        new UiTab("Downstream", downstream, ICONS + "icon-saint-20.png", null, false))) {
      Fragpipe.addTab(tabs, t);
    }

    frame = new MinimumSizeFrame();
    frame.setLayout(new MigLayout(new LC().fill()));
    frame.add(tabs, new CC().grow());
    frame.setPreferredSize(new Dimension(1700, HEIGHT));
    frame.pack();
    around = frame.getWidth() - tabs.getWidth();
    fit = tabs.getWidth() > tabs.getMinimumSize().width; // given more than its minimum, so not cut
    MainWindowWidth.setMinimum(frame, tabs, 480);
    frame.setSize(frame.getMinimumSize().width, HEIGHT);
    frame.validate();
  }
}
