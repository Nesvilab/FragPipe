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

import static org.junit.Assert.assertArrayEquals;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;

import java.awt.Component;
import java.awt.GraphicsEnvironment;
import java.util.Map;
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
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * The two Precursor m/z (Th) spinners of the MSFragger tab are saved under their own keys and are what the tab writes
 * to fragger.params as precursor_mz_range; the Mass (Da) spinners and their keys are gone.
 */
public class TabMsfraggerPrecursorMzRangeTest {

  private static final String LO = "msfragger.misc.fragger.precursor-mz-lo";
  private static final String HI = "msfragger.misc.fragger.precursor-mz-hi";

  private JTabbedPane tabs;
  private TabMsfragger tab;

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  /** The tab and its panels register on the bus and post themselves there; they are taken off again. */
  @After
  public void takeTheTabOffTheBus() throws Exception {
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
  public void theTabSearches300To1800ThByDefaultAndSavesNoMassRange() throws Exception {
    build();
    final AtomicReference<Map<String, String>> saved = new AtomicReference<>();
    final AtomicReference<double[]> written = new AtomicReference<>();
    SwingUtilities.invokeAndWait(() -> {
      saved.set(Fragpipe.settingsOf(tabs));
      written.set(tab.getParams().getPrecursorMzRange());
    });
    assertEquals("300", saved.get().get(LO));
    assertEquals("1800", saved.get().get(HI));
    assertFalse(saved.get().containsKey("msfragger.misc.fragger.digest-mass-lo"));
    assertFalse(saved.get().containsKey("msfragger.misc.fragger.digest-mass-hi"));
    assertArrayEquals(new double[] {300, 1800}, written.get(), 0);
  }

  @Test
  public void aLoadedRangeIsTheOneWrittenToFraggerParams() throws Exception {
    build();
    final AtomicReference<Map<String, String>> saved = new AtomicReference<>();
    final AtomicReference<double[]> written = new AtomicReference<>();
    SwingUtilities.invokeAndWait(() -> {
      FragpipeCacheUtils.tabsLoad(Map.of(LO, "350.5", HI, "1600"), tabs);
      saved.set(Fragpipe.settingsOf(tabs));
      written.set(tab.getParams().getPrecursorMzRange());
    });
    assertEquals("350.5", saved.get().get(LO));
    assertEquals("1600", saved.get().get(HI));
    assertArrayEquals(new double[] {350.5, 1600}, written.get(), 0);
  }

  /** The MSFragger tab, after the Workflow tab, whose thread count it writes to fragger.params with the rest. */
  private void build() throws Exception {
    tabs = PanelTestSupport.build(() -> {
      final JTabbedPane tp = new JTabbedPane();
      tp.addTab(Fragpipe.TAB_NAME_LCMS, workflowTab());
      tab = new TabMsfragger();
      tp.addTab(Fragpipe.TAB_NAME_MSFRAGGER, tab);
      return tp;
    });
  }

  /**
   * The Workflow tab, built as in a headless run. In the GUI it then loads the workflow selected in its list;
   * here no workflow file is found, and the error dialog that says so would wait for an answer.
   */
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
