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
import static org.junit.Assert.assertTrue;
import static org.nesvilab.utils.swing.PanelTestSupport.build;
import static org.nesvilab.utils.swing.PanelTestSupport.settle;

import java.awt.Component;
import java.awt.GraphicsEnvironment;
import java.io.Reader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Properties;
import javax.swing.AbstractButton;
import javax.swing.JTabbedPane;
import javax.swing.SwingUtilities;
import org.junit.After;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.FragpipeCacheUtils;
import org.nesvilab.fragpipe.messages.MessageUiRevalidate;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * The Special Reports tab holds GlycoReporter, FPOP-Reporter and PTM-Shepherd, one sub-tab each, titled with the
 * method over the tool. Any number of the steps can be checked. After a load, the sub-tab of the first checked step,
 * in the order of the sub-tabs, is shown; with none checked, the shown sub-tab stays. Checking a box by hand never
 * changes the shown sub-tab.
 */
public class TabReportsTest {

  private static final int GLYCO = 0;
  private static final int FPOP = 1;
  private static final int OPEN = 2;
  private static final String[] METHODS = {"Glyco", "FPOP", "Open Search"};
  private static final String[] TOOLS = {"GlycoReporter", "FPOP-Reporter", "PTM-Shepherd"};
  private static final String[] KEYS = {"glycoreporter.run-glycoreporter", "fpopreporter.run-fpopreporter",
      "ptmshepherd.run-shepherd"};

  private JTabbedPane pane;

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  /** The tab and its panels register on the bus and post themselves there; they are taken off again. */
  @After
  public void takeTheTabOffTheBus() throws Exception {
    if (pane == null) {
      return;
    }
    SwingUtilities.invokeAndWait(() -> {
      for (Component c : PanelTestSupport.descendants(pane)) {
        if (Bus.isRegistered(c)) {
          Bus.unregister(c);
        }
        Bus.removeStickyEvent((Object) c);
      }
    });
  }

  /** The sub-tabs name the method over the tool, in the order Glyco, FPOP, Open Search; the boxes keep their keys. */
  @Test
  public void theSubTabsNameTheMethodOverTheTool() throws Exception {
    final TabReports tab = buildTab();
    final JTabbedPane tabs = tab.getSubTabs();
    assertEquals(METHODS.length, tabs.getTabCount());
    for (int step = 0; step < METHODS.length; step++) {
      assertEquals(SubTabStrip.title(tabs, METHODS[step], TOOLS[step]), tabs.getTitleAt(step));
      assertEquals(KEYS[step], tab.runCheckboxes()[step].getName());
    }
  }

  /**
   * The tab is on the bus, where every load ends by posting {@code MessageUiRevalidate}: that is how a load reaches
   * {@link TabReports#on(MessageUiRevalidate)}, which the other tests call directly.
   */
  @Test
  public void theTabListensForTheEndOfEveryLoad() throws Exception {
    final TabReports tab = buildTab();
    assertTrue(Bus.isRegistered(tab));
  }

  /**
   * A load shows the sub-tab of the first step it checks, in the order of the sub-tabs, whichever sub-tab was shown;
   * a load that checks nothing leaves the shown sub-tab.
   */
  @Test
  public void aLoadShowsTheSubTabOfTheFirstCheckedStep() throws Exception {
    final TabReports tab = buildTab();
    final boolean[][] loads = {
        {true, false, false},
        {false, true, false},
        {false, false, true},
        {true, false, true},
        {false, true, true},
        {true, true, true},
    };
    for (boolean[] checked : loads) {
      int first = -1;
      for (int step = METHODS.length - 1; step >= 0; step--) {
        if (checked[step]) {
          first = step;
        }
      }
      for (int before = 0; before < METHODS.length; before++) {
        final int shown = before;
        settle(() -> tab.getSubTabs().setSelectedIndex(shown));
        loadWorkflow(tab, checked);
        assertEquals(describe(checked) + ", " + METHODS[before] + " shown before", first,
            tab.getSubTabs().getSelectedIndex());
      }
    }

    for (int before = 0; before < METHODS.length; before++) {
      final int shown = before;
      settle(() -> tab.getSubTabs().setSelectedIndex(shown));
      loadWorkflow(tab, new boolean[] {false, false, false});
      assertEquals("nothing checked: " + METHODS[before] + " stays shown", before, tab.getSubTabs().getSelectedIndex());
    }
  }

  /** Checking boxes by hand leaves the shown sub-tab, whichever boxes they are. */
  @Test
  public void checkingABoxByHandLeavesTheShownSubTab() throws Exception {
    final TabReports tab = buildTab();
    settle(() -> tab.getSubTabs().setSelectedIndex(FPOP));
    final AbstractButton[] boxes = tab.runCheckboxes();
    for (int step : new int[] {GLYCO, OPEN, FPOP}) {
      settle(() -> boxes[step].setSelected(true));
      assertEquals(FPOP, tab.getSubTabs().getSelectedIndex());
    }
  }

  /**
   * The built-in workflows show their report: glyco workflows that also run PTM-Shepherd show Glyco, FPOP shows FPOP,
   * and the open search shows Open Search.
   */
  @Test
  public void theBuiltInWorkflowsShowTheirReport() throws Exception {
    final Path dir = Paths.get("..", "workflows");
    Assume.assumeTrue("no built-in workflows next to the GUI project", Files.isDirectory(dir));
    final TabReports tab = buildTab();
    final Map<String, Integer> shows = new LinkedHashMap<>();
    shows.put("glyco-N-TMT.workflow", GLYCO);
    shows.put("glyco-O-open-HCD.workflow", GLYCO);
    shows.put("FPOP.workflow", FPOP);
    shows.put("Open.workflow", OPEN);
    for (Map.Entry<String, Integer> e : shows.entrySet()) {
      final Map<String, String> workflow = read(dir.resolve(e.getKey()));
      // start from a sub-tab the workflow does not show
      final int other = (e.getValue() + 1) % METHODS.length;
      settle(() -> tab.getSubTabs().setSelectedIndex(other));
      settle(() -> FragpipeCacheUtils.tabsLoad(workflow, pane));
      settle(() -> tab.on(new MessageUiRevalidate(false, false)));
      assertEquals(e.getKey(), METHODS[e.getValue()], METHODS[tab.getSubTabs().getSelectedIndex()]);
    }
    assertTrue("glyco-N-TMT runs both GlycoReporter and PTM-Shepherd",
        Boolean.parseBoolean(read(dir.resolve("glyco-N-TMT.workflow")).get(KEYS[OPEN]))
            && Boolean.parseBoolean(read(dir.resolve("glyco-N-TMT.workflow")).get(KEYS[GLYCO])));
  }

  private TabReports buildTab() throws Exception {
    pane = build(() -> {
      final JTabbedPane p = new JTabbedPane();
      p.addTab("Special Reports", new TabReports());
      return p;
    });
    return (TabReports) pane.getComponentAt(0);
  }

  /** A whole load of the three run keys: set them, then hand {@code tab} the message every load ends with. */
  private void loadWorkflow(TabReports tab, boolean[] checked) throws Exception {
    final Map<String, String> values = new LinkedHashMap<>();
    for (int step = 0; step < KEYS.length; step++) {
      values.put(KEYS[step], String.valueOf(checked[step]));
    }
    settle(() -> FragpipeCacheUtils.tabsLoad(values, pane));
    settle(() -> tab.on(new MessageUiRevalidate(false, false)));
  }

  private static Map<String, String> read(Path workflow) throws Exception {
    final Properties p = new Properties();
    try (Reader r = Files.newBufferedReader(workflow, StandardCharsets.UTF_8)) {
      p.load(r);
    }
    final Map<String, String> m = new LinkedHashMap<>();
    p.stringPropertyNames().forEach(k -> m.put(k, p.getProperty(k)));
    return m;
  }

  private static String describe(boolean[] checked) {
    final StringBuilder sb = new StringBuilder();
    for (int step = 0; step < checked.length; step++) {
      if (checked[step]) {
        sb.append(sb.length() == 0 ? "" : ", ").append(METHODS[step]);
      }
    }
    return sb.length() == 0 ? "nothing checked" : sb + " checked";
  }
}
