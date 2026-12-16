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
import static org.junit.Assert.assertNotEquals;
import static org.junit.Assert.assertTrue;

import java.awt.Component;
import java.awt.GraphicsEnvironment;
import java.util.HashMap;
import java.util.Map;
import java.util.Properties;
import java.util.concurrent.atomic.AtomicReference;
import javax.swing.JTabbedPane;
import javax.swing.SwingUtilities;
import org.junit.After;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.FragpipeCacheUtils;
import org.nesvilab.fragpipe.tabs.TabMsfragger;
import org.nesvilab.fragpipe.tabs.TabWorkflow;
import org.nesvilab.fragpipe.tools.fragger.LegacyMassOffsets;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * A workflow saved before the mass offsets were detailed offsets with a fixed-mod adjustment check box loads into the
 * MSFragger tab converted ({@link LegacyMassOffsets#migrateWorkflow}), as {@code Fragpipe.loadUi} loads it: the
 * conversion reads the workflow before the defaults fill in the check box's key, whose presence marks a workflow of
 * this version ({@link Fragpipe#settingsToLoad}). The UI cache, which takes no defaults, is converted too.
 */
public class LegacyMassOffsetsLoadTest {

  private static final String DETAILED = "msfragger.mass_offsets_detailed";

  private JTabbedPane tabs;

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  /** The tabs and their panels register on the bus and post themselves there; they are taken off again. */
  @After
  public void takeTheTabsOffTheBus() throws Exception {
    if (tabs == null) {
      return;
    }
    SwingUtilities.invokeAndWait(() -> {
      for (Component c : PanelTestSupport.descendants(tabs)) {
        if (Bus.isRegistered(c)) {
          Bus.unregister(c);
        }
        Bus.removeStickyEvent((Object) c);
      }
    });
  }

  @Test
  public void anOldMassOffsetWorkflowLoadsConverted() throws Exception {
    assertLoadsConverted(true);
  }

  @Test
  public void anOldUiCacheLoadsConverted() throws Exception {
    assertLoadsConverted(false);
  }

  private void assertLoadsConverted(boolean workflow) throws Exception {
    build();
    final Map<String, String> defaults = saved();
    assertTrue(defaults.containsKey(LegacyMassOffsets.WORKFLOW_KEY_ADJUST));
    final Properties old = oldMassOffsetWorkflow();
    final Map<String, String> converted = new HashMap<>();
    old.stringPropertyNames().forEach(k -> converted.put(k, old.getProperty(k)));
    assertTrue(LegacyMassOffsets.migrateWorkflow(converted));
    assertNotEquals("the conversion differs from the defaults", defaults.get(DETAILED), converted.get(DETAILED));

    PanelTestSupport.settle(() -> FragpipeCacheUtils.tabsLoad(Fragpipe.settingsToLoad(old, workflow, defaults), tabs));

    final Map<String, String> loaded = saved();
    assertEquals(converted.get(DETAILED), loaded.get(DETAILED));
    assertEquals(converted.get(LegacyMassOffsets.WORKFLOW_KEY_ADJUST), loaded.get(LegacyMassOffsets.WORKFLOW_KEY_ADJUST));
  }

  /**
   * The offset settings of a phospho mass offset search as a FragPipe before detailed offsets saved them: offsets 0 and
   * 79.96633, restricted to S, T and Y, without the fixed-mod adjustment check box.
   */
  private static Properties oldMassOffsetWorkflow() {
    final Properties p = new Properties();
    p.setProperty("msfragger.mass_offsets", "0/79.96633");
    p.setProperty("msfragger.use_detailed_offsets", "false");
    p.setProperty("msfragger.mass_offsets_detailed", "");
    p.setProperty("msfragger.labile_search_mode", "off");
    p.setProperty("msfragger.restrict_deltamass_to", "STY");
    p.setProperty("msfragger.diagnostic_fragments", "");
    p.setProperty("msfragger.Y_type_masses", "");
    p.setProperty("msfragger.remainder_fragment_masses", "");
    p.setProperty("msfragger.precursor_mass_units", "PPM");
    p.setProperty("msfragger.precursor_mass_lower", "-20");
    p.setProperty("msfragger.precursor_mass_upper", "20");
    return p;
  }

  /** The settings of the tabs as a workflow saves them. */
  private Map<String, String> saved() throws Exception {
    final AtomicReference<Map<String, String>> saved = new AtomicReference<>();
    SwingUtilities.invokeAndWait(() -> saved.set(Fragpipe.settingsOf(tabs)));
    return saved.get();
  }

  /** The MSFragger tab, after the Workflow tab, as {@code TabMsfraggerPrecursorMzRangeTest} builds them. */
  private void build() throws Exception {
    tabs = PanelTestSupport.build(() -> {
      final JTabbedPane tp = new JTabbedPane();
      tp.addTab(Fragpipe.TAB_NAME_LCMS, workflowTab());
      tp.addTab(Fragpipe.TAB_NAME_MSFRAGGER, new TabMsfragger());
      return tp;
    });
  }

  /** The Workflow tab, built as in a headless run, so that no dialog waits for an answer. */
  private static TabWorkflow workflowTab() {
    final boolean wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    try {
      return new TabWorkflow();
    } finally {
      Fragpipe.headless = wasHeadless;
    }
  }
}
