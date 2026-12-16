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

package org.nesvilab.fragpipe.tools.fragviz;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;

import java.awt.GraphicsEnvironment;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import javax.swing.JPanel;
import javax.swing.JTabbedPane;
import javax.swing.SwingUtilities;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.api.FragpipeCacheUtils;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.PanelTestSupport;
import org.nesvilab.utils.swing.UiCheck;

/**
 * The annotation settings dialog is a window of its own, outside the main window's component tree
 * that workflows and the UI cache are saved from and loaded into ({@link FragpipeCacheUtils}). The
 * Run tab keeps its settings in hidden fields of that tree instead, so they are saved and loaded as
 * the tab's own controls are: these tests go through the same calls.
 */
public class FragVizAnnotateStoreTest {

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  @Test
  public void aNewStoreHoldsFragVizsDefaultsAndShowsNothing() throws Exception {
    final FragVizAnnotateStore store = PanelTestSupport.build(FragVizAnnotateStore::new);
    final List<String> unreadable = new ArrayList<>();
    assertEquals(new FragVizAnnotateParams(), store.get(unreadable));
    assertEquals(List.of(), unreadable);
    assertFalse(store.isVisible());
  }

  /** Where the shipped workflows' values come from: what a fresh panel saves (CLAUDE.md). */
  @Test
  public void aNewStoreSavesTheDefaultsUnderTheWorkflowKeys() throws Exception {
    final FragVizAnnotateStore store = PanelTestSupport.build(FragVizAnnotateStore::new);
    final Map<String, String> saved = new HashMap<>();
    SwingUtilities.invokeAndWait(() -> saved.putAll(SwingUtils.valuesGet(store, null)));
    assertEquals(new FragVizAnnotateParams().toMap(), saved);
  }

  /** Saved as a workflow or the UI cache is, and loaded into a fresh tab, as at the next start. */
  @Test
  public void theSettingsAreSavedAndLoadedWithTheTab() throws Exception {
    final RunTab before = PanelTestSupport.build(RunTab::new);
    final FragVizAnnotateParams custom = FragVizAnnotateParamsTest.custom();
    PanelTestSupport.settle(() -> before.store.set(custom));
    final Map<String, String> workflow = new HashMap<>();
    SwingUtilities.invokeAndWait(() -> workflow.putAll(FragpipeCacheUtils.tabPaneToMap(before.tabs, false)));

    final Map<String, String> expected = new HashMap<>(custom.toMap());
    expected.put(RunTab.OTHER_CONTROL, "true");
    assertEquals(expected, workflow);

    final RunTab after = PanelTestSupport.build(RunTab::new);
    PanelTestSupport.settle(() -> FragpipeCacheUtils.tabsLoad(workflow, after.tabs));
    final List<String> unreadable = new ArrayList<>();
    assertEquals(custom, after.store.get(unreadable));
    assertEquals(List.of(), unreadable);
  }

  /** A workflow saved before the settings existed leaves them as they were. */
  @Test
  public void aWorkflowWithoutTheKeysLeavesTheSettings() throws Exception {
    final RunTab tab = PanelTestSupport.build(RunTab::new);
    final FragVizAnnotateParams custom = FragVizAnnotateParamsTest.custom();
    PanelTestSupport.settle(() -> tab.store.set(custom));
    PanelTestSupport.settle(() -> FragpipeCacheUtils.tabsLoad(Map.of(RunTab.OTHER_CONTROL, "false"), tab.tabs));
    assertEquals(custom, tab.store.get(new ArrayList<>()));
  }

  /** A workflow edited by hand: the setting reads as its default, and the run is told which key. */
  @Test
  public void anUnreadableSavedValueIsReported() throws Exception {
    final RunTab tab = PanelTestSupport.build(RunTab::new);
    PanelTestSupport.settle(() -> FragpipeCacheUtils.tabsLoad(
        Map.of(FragVizAnnotateParams.KEY_OVERRIDE, "true", FragVizAnnotateParams.KEY_TOLERANCE, "twenty"), tab.tabs));
    final List<String> unreadable = new ArrayList<>();
    final FragVizAnnotateParams p = tab.store.get(unreadable);
    assertEquals(List.of("tab-run.annotate.tolerance=twenty (expected a positive number)"), unreadable);
    final FragVizAnnotateParams expected = new FragVizAnnotateParams();
    expected.setOverride(true);
    assertEquals(expected, p);
  }

  /** A Run tab: the store beside a control of the tab's own, in a tabbed pane as the main window has. */
  private static final class RunTab {

    static final String OTHER_CONTROL = "tab-run.export_matched_fragments";
    final JTabbedPane tabs = new JTabbedPane();
    final FragVizAnnotateStore store = new FragVizAnnotateStore();

    RunTab() {
      final JPanel run = new JPanel();
      final UiCheck check = new UiCheck("Export matched fragments", null, true);
      check.setName(OTHER_CONTROL);
      run.add(check);
      run.add(store);
      tabs.addTab("Run", run);
    }
  }
}
