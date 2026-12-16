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

import java.awt.GraphicsEnvironment;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import java.util.concurrent.atomic.AtomicReference;
import javax.swing.AbstractButton;
import javax.swing.JPanel;
import javax.swing.JTabbedPane;
import javax.swing.SwingUtilities;
import org.junit.After;
import org.junit.Assume;
import org.junit.Before;
import org.junit.BeforeClass;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.FragpipeCacheUtils;
import org.nesvilab.fragpipe.api.PropsFile;
import org.nesvilab.fragpipe.messages.NoteConfigIonQuant;
import org.nesvilab.fragpipe.tools.glycoreporter.GlycoReporterPanel;
import org.nesvilab.fragpipe.tools.glycoshepherd.GlycoShepherdPanel;
import org.nesvilab.fragpipe.tools.ionquant.QuantPanelLabelfree;
import org.nesvilab.fragpipe.tools.philosopher.ReportPanel;
import org.nesvilab.utils.PropertiesUtils;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * Loading a workflow through the tabs, as {@code Fragpipe.loadUi} does: an old workflow without GlycoShepherd's,
 * GlycoReporter's and "MBR only within the same Experiment"'s settings turns them off, though the UI cache or the
 * workflow loaded before turned them on. The defaults are the tabs' settings as built ({@link Fragpipe#settingsOf}).
 */
public class WorkflowDefaultsLoadTest {

  private static final String SHEPHERD = "glycoshepherd.run-glycoshepherd";
  private static final String REPORTER = "glycoreporter.run-glycoreporter";
  private static final String WITHIN_GROUP = "ionquant.mbrwithingroup";

  /**
   * What the panels read from the bus, or post there: an IonQuant the Config tab found not valid greys out the IonQuant
   * options, "Run IonQuant" looks the Report panel up, and every panel posts itself. Each is put back
   * after the test.
   */
  private static final List<Class<?>> STICKIES = Arrays.asList(NoteConfigIonQuant.class, ReportPanel.class,
      QuantPanelLabelfree.class, GlycoShepherdPanel.class, GlycoReporterPanel.class);

  private final Map<Class<?>, Object> previous = new HashMap<>();
  private final List<Object> built = new ArrayList<>();

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  @Before
  public void takeOffStickies() throws Exception {
    for (Class<?> c : STICKIES) {
      previous.put(c, Bus.removeStickyEvent(c));
    }
    built.add(PanelTestSupport.build(ReportPanel::new));
  }

  @After
  public void putBackStickies() {
    for (Object panel : built) {
      if (Bus.isRegistered(panel)) {
        Bus.unregister(panel);
      }
    }
    for (Class<?> c : STICKIES) {
      Bus.removeStickyEvent(c);
      if (previous.get(c) != null) {
        Bus.postSticky(previous.get(c));
      }
    }
  }

  @Test
  public void anOldWorkflowTurnsOffWhatTheUiCacheTurnedOn() throws Exception {
    final JTabbedPane tabs = tabs();
    final Map<String, String> defaults = defaults(tabs);
    assertSettings(tabs, "as built", false);

    final Properties cache = new Properties();
    cache.setProperty(SHEPHERD, "true");
    cache.setProperty(REPORTER, "true");
    cache.setProperty(WITHIN_GROUP, "1");
    load(tabs, cache, false, defaults);
    assertSettings(tabs, "the UI cache", true);

    load(tabs, WorkflowDefaultsTest.oldWorkflow(tmp.getRoot().toPath()), true, defaults);
    assertSettings(tabs, "the old workflow", false);
  }

  @Test
  public void anOldWorkflowAfterAGlycoWorkflowTurnsTheGlycoToolsOff() throws Exception {
    final Path glycoWorkflow = Paths.get("..", "workflows", "glyco-N-HCD.workflow");
    Assume.assumeTrue("no built-in workflows next to the GUI project", Files.isRegularFile(glycoWorkflow));
    final PropsFile glyco = new PropsFile(glycoWorkflow, "test");
    glyco.load();
    final JTabbedPane tabs = tabs();
    final Map<String, String> defaults = defaults(tabs);

    load(tabs, glyco, true, defaults);
    assertEquals("true", saved(tabs).get(SHEPHERD));
    assertEquals("true", saved(tabs).get(REPORTER));

    load(tabs, WorkflowDefaultsTest.oldWorkflow(tmp.getRoot().toPath()), true, defaults);
    assertSettings(tabs, "the old workflow", false);
  }

  /** GlycoShepherd and GlycoReporter on the Glyco tab, IonQuant on the Quant tab. */
  private JTabbedPane tabs() throws Exception {
    final GlycoShepherdPanel shepherd = PanelTestSupport.build(GlycoShepherdPanel::new);
    final GlycoReporterPanel reporter = PanelTestSupport.build(GlycoReporterPanel::new);
    final QuantPanelLabelfree ionquant = PanelTestSupport.build(QuantPanelLabelfree::new);
    built.addAll(List.of(shepherd, reporter, ionquant));
    return PanelTestSupport.build(() -> {
      final JPanel glyco = new JPanel();
      glyco.add(shepherd);
      glyco.add(reporter);
      final JTabbedPane tabs = new JTabbedPane();
      tabs.addTab("Glyco", glyco);
      tabs.addTab("Quant", ionquant);
      return tabs;
    });
  }

  private static Map<String, String> defaults(JTabbedPane tabs) throws Exception {
    final AtomicReference<Map<String, String>> defaults = new AtomicReference<>();
    SwingUtilities.invokeAndWait(() -> defaults.set(Fragpipe.settingsOf(tabs)));
    return defaults.get();
  }

  private static void load(JTabbedPane tabs, Properties props, boolean workflow, Map<String, String> defaults) throws Exception {
    PanelTestSupport.settle(() -> FragpipeCacheUtils.tabsLoad(Fragpipe.settingsToLoad(props, workflow, defaults), tabs));
  }

  /** The settings as a workflow or the UI cache saves them. */
  private static Map<String, String> saved(JTabbedPane tabs) throws Exception {
    final AtomicReference<Map<String, String>> saved = new AtomicReference<>();
    SwingUtilities.invokeAndWait(() -> saved.set(PropertiesUtils.toMap(FragpipeCacheUtils.tabsSave(tabs))));
    return saved.get();
  }

  private static void assertSettings(JTabbedPane tabs, String after, boolean on) throws Exception {
    for (String key : List.of(SHEPHERD, REPORTER, WITHIN_GROUP)) {
      assertEquals(key + " after " + after, on, ((AbstractButton) PanelTestSupport.find(tabs, key)).isSelected());
    }
    final Map<String, String> saved = saved(tabs);
    assertEquals(after, Boolean.toString(on), saved.get(SHEPHERD));
    assertEquals(after, Boolean.toString(on), saved.get(REPORTER));
    assertEquals(after, on ? "1" : "0", saved.get(WITHIN_GROUP));
  }
}
