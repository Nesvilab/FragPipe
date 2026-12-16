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

package org.nesvilab.fragpipe.tools.skyline;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.utils.swing.PanelTestSupport.build;
import static org.nesvilab.utils.swing.PanelTestSupport.isEnabled;
import static org.nesvilab.utils.swing.PanelTestSupport.labelFor;
import static org.nesvilab.utils.swing.PanelTestSupport.setSelected;
import static org.nesvilab.utils.swing.PanelTestSupport.settle;

import java.awt.Component;
import java.awt.GraphicsEnvironment;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import javax.swing.JTabbedPane;
import javax.swing.SwingUtilities;
import org.junit.After;
import org.junit.AfterClass;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.FragpipeCacheUtils;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * A load gives the Skyline card the enablement its check boxes give when clicked. A load sets the check boxes on the
 * event dispatch thread, while the Run check box enables the card on a later pass, so "Build library, quantify,
 * extract report" and "Run FragReporter to generate additional reports" are still greyed out when the load checks
 * them. Each must still enable what it titles: Use existing Skyline document and FDR, and Mod tag and Min site
 * probability.
 */
public class SkylinePanelEnablementTest {

  private static final String RUN = "run-skyline";
  private static final String QUANT = "generate-skyline-quant-report";
  private static final String FRAGREPORTER = "run-fragreporter";
  /** The controls whose enablement the three check boxes set, in the card's order. */
  private static final String[] CONTROLS = {QUANT, "use-existing-skyline-document", "fdr", FRAGREPORTER, "mod-tag",
      "min-site-prob"};

  private final List<JTabbedPane> panes = new ArrayList<>();
  private static boolean wasHeadless;

  /**
   * Needs a display. The card looks for the Skyline runners in tools/; with one missing, as with -x fetchTools, it
   * would open the "Missing assets" dialog and hold the test run, so that is only logged.
   */
  @BeforeClass
  public static void requireDisplay() {
    wasHeadless = Fragpipe.headless;
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
    Fragpipe.headless = true;
  }

  @AfterClass
  public static void restoreHeadless() {
    Fragpipe.headless = wasHeadless;
  }

  /** The panels register on the bus and post themselves there; they are taken off again. */
  @After
  public void takeThePanelsOffTheBus() throws Exception {
    SwingUtilities.invokeAndWait(() -> {
      for (JTabbedPane pane : panes) {
        for (Component c : PanelTestSupport.descendants(pane)) {
          if (Bus.isRegistered(c)) {
            Bus.unregister(c);
          }
          Bus.removeStickyEvent((Object) c);
        }
      }
    });
  }

  /**
   * The case found: a load that turns on Skyline and Build library leaves the library's options enabled, so a run
   * from the GUI takes them: it runs FragReporter and uses the existing Skyline document.
   */
  @Test
  public void aLoadThatTurnsOnBuildLibraryEnablesItsOptions() throws Exception {
    final JTabbedPane pane = buildPane();
    final SkylinePanel panel = panel(pane);
    final Map<String, String> settings = Map.of(
        "skyline." + RUN, "true",
        "skyline." + QUANT, "true",
        "skyline." + FRAGREPORTER, "true",
        "skyline.use-existing-skyline-document", "true");
    settle(() -> FragpipeCacheUtils.tabsLoad(settings, pane));

    assertTrue(panel.isRun());
    assertTrue(panel.isRunSkylineQuant());
    // what a run from the GUI reads (FragpipeRun)
    assertEquals("use existing Skyline document, run FragReporter", Arrays.asList(true, true),
        Arrays.asList(panel.isSkipSkylineDocumentGeneration(), panel.isRunFragReporter()));
    assertTrue("Use existing Skyline document", isEnabled(panel, "use-existing-skyline-document"));
    assertTrue("FDR", isEnabled(panel, "fdr"));
    assertTrue("FDR's label", labelFor(panel, "fdr").isEnabled());
  }

  /**
   * Every combination of the three check boxes, loaded over every combination, gives each control the enablement the
   * same check boxes give when clicked on a new card: Build library enabled with Skyline, its options with both, and
   * Mod tag and Min site probability with all three.
   */
  @Test
  public void anyLoadGivesTheEnablementClicksGive() throws Exception {
    final JTabbedPane pane = buildPane();
    final SkylinePanel panel = panel(pane);
    for (int target = 0; target < 8; target++) {
      final boolean run = (target & 1) != 0;
      final boolean quant = (target & 2) != 0;
      final boolean fragReporter = (target & 4) != 0;
      final Map<String, Boolean> clicked = clicked(run, quant, fragReporter);
      assertEquals(describe(run, quant, fragReporter) + ", clicked", expected(run, quant, fragReporter), clicked);
      for (int before = 0; before < 8; before++) {
        load(pane, (before & 1) != 0, (before & 2) != 0, (before & 4) != 0);
        load(pane, run, quant, fragReporter);
        assertEquals(describe(run, quant, fragReporter) + ", loaded over "
                + describe((before & 1) != 0, (before & 2) != 0, (before & 4) != 0),
            clicked, enablement(panel));
      }
    }
  }

  /**
   * The enablement a new card has after clicks: Skyline on first, as the boxes under it are greyed out until it is,
   * then Build library and FragReporter, then Skyline to its state.
   */
  private Map<String, Boolean> clicked(boolean run, boolean quant, boolean fragReporter) throws Exception {
    final SkylinePanel panel = panel(buildPane());
    settle(() -> setSelected(panel, RUN, true));
    settle(() -> setSelected(panel, QUANT, quant));
    settle(() -> setSelected(panel, FRAGREPORTER, fragReporter));
    settle(() -> setSelected(panel, RUN, run));
    return enablement(panel);
  }

  private static Map<String, Boolean> expected(boolean run, boolean quant, boolean fragReporter) {
    final Map<String, Boolean> m = new LinkedHashMap<>();
    m.put(QUANT, run);
    m.put("use-existing-skyline-document", run && quant);
    m.put("fdr", run && quant);
    m.put(FRAGREPORTER, run && quant);
    m.put("mod-tag", run && quant && fragReporter);
    m.put("min-site-prob", run && quant && fragReporter);
    return m;
  }

  private static Map<String, Boolean> enablement(SkylinePanel panel) {
    final Map<String, Boolean> m = new LinkedHashMap<>();
    for (String name : CONTROLS) {
      m.put(name, isEnabled(panel, name));
    }
    return m;
  }

  /** Loads the three check boxes as a workflow does, through the tab pane. */
  private static void load(JTabbedPane pane, boolean run, boolean quant, boolean fragReporter) throws Exception {
    final Map<String, String> settings = Map.of(
        "skyline." + RUN, Boolean.toString(run),
        "skyline." + QUANT, Boolean.toString(quant),
        "skyline." + FRAGREPORTER, Boolean.toString(fragReporter));
    settle(() -> FragpipeCacheUtils.tabsLoad(settings, pane));
  }

  private static String describe(boolean run, boolean quant, boolean fragReporter) {
    return "Skyline " + (run ? "on" : "off") + ", Build library " + (quant ? "on" : "off") + ", FragReporter "
        + (fragReporter ? "on" : "off");
  }

  private JTabbedPane buildPane() throws Exception {
    final JTabbedPane pane = build(() -> {
      final JTabbedPane p = new JTabbedPane();
      p.addTab("Skyline", new SkylinePanel());
      return p;
    });
    panes.add(pane);
    return pane;
  }

  private static SkylinePanel panel(JTabbedPane pane) {
    return (SkylinePanel) pane.getComponentAt(0);
  }
}
