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

package org.nesvilab.fragpipe.tools.fragdia;

import java.awt.GraphicsEnvironment;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicReference;
import javax.swing.ButtonGroup;
import javax.swing.JTabbedPane;
import javax.swing.SwingUtilities;
import org.junit.After;
import org.junit.Assert;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.FragpipeCacheUtils;
import org.nesvilab.fragpipe.cmd.CmdFragDia;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * "Intensity mode" starts at the MS1+MS2 blend, FragDIA's default, and a workflow saves each of its
 * entries as FragDIA's own word for it (ui.translations), which loads back into the combo and
 * reaches the command's settings.
 */
public class FragDiaPanelIntensityModeTest {

  private static final String KEY = "fragdia.intensity-mode";
  /** FragDIA's word for each entry, in the combo's order. */
  private static final Map<String, String> ENTRIES = new LinkedHashMap<>();
  static {
    ENTRIES.put(CmdFragDia.INTENSITY_MODE_BLEND, FragDiaPanel.INTENSITY_MODE_BLEND);
    ENTRIES.put(CmdFragDia.INTENSITY_MODE_MS2, FragDiaPanel.INTENSITY_MODE_MS2);
    ENTRIES.put(CmdFragDia.INTENSITY_MODE_MS1, FragDiaPanel.INTENSITY_MODE_MS1);
  }

  private final List<FragDiaPanel> built = new ArrayList<>();

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  /** The panels register on the bus and post themselves there; they are taken off again. */
  @After
  public void takeThePanelsOffTheBus() throws Exception {
    SwingUtilities.invokeAndWait(() -> {
      for (FragDiaPanel panel : built) {
        if (Bus.isRegistered(panel)) {
          Bus.unregister(panel);
        }
        Bus.removeStickyEvent((Object) panel);
      }
    });
  }

  private FragDiaPanel panel() throws Exception {
    final FragDiaPanel panel = PanelTestSupport.build(() -> new FragDiaPanel(new ButtonGroup()));
    built.add(panel);
    return panel;
  }

  /** What a workflow saves of the panel, translated as a save translates it (ui.translations). */
  private static Map<String, String> saved(FragDiaPanel panel) throws Exception {
    final AtomicReference<Map<String, String>> saved = new AtomicReference<>();
    SwingUtilities.invokeAndWait(() -> {
      final JTabbedPane tabs = new JTabbedPane();
      tabs.addTab("Quant", panel);
      saved.set(FragpipeCacheUtils.translateValuesFromUi(FragpipeCacheUtils.tabPaneToMap(tabs, false)));
    });
    return saved.get();
  }

  /** Loads workflow values the way a workflow load does: translated to the UI's, then set by name. */
  private static void load(FragDiaPanel panel, Map<String, String> workflow) throws Exception {
    PanelTestSupport.settle(() -> SwingUtils.valuesSet(panel,
        FragpipeCacheUtils.translateValuesToUi(new HashMap<>(workflow))));
  }

  @Test
  public void startsAtTheBlendAndIsSavedAsBlend() throws Exception {
    final FragDiaPanel panel = panel();
    Assert.assertEquals(FragDiaPanel.INTENSITY_MODE_BLEND,
        PanelTestSupport.combo(panel, "intensity-mode").getSelectedItem());
    Assert.assertEquals(CmdFragDia.INTENSITY_MODE_BLEND, panel.getSettings().intensityMode());
    Assert.assertEquals(CmdFragDia.INTENSITY_MODE_BLEND, saved(panel).get(KEY));
  }

  @Test
  public void eachWordLoadsItsEntryReachesTheSettingsAndSavesBack() throws Exception {
    final FragDiaPanel panel = panel();
    Assert.assertEquals(List.copyOf(ENTRIES.values()), items(panel));
    for (Map.Entry<String, String> e : ENTRIES.entrySet()) {
      load(panel, Map.of(KEY, e.getKey()));
      Assert.assertEquals(e.getValue(), PanelTestSupport.combo(panel, "intensity-mode").getSelectedItem());
      Assert.assertEquals(e.getKey(), panel.getSettings().intensityMode());
      Assert.assertEquals(e.getKey(), saved(panel).get(KEY));
    }
  }

  private static List<String> items(FragDiaPanel panel) {
    final List<String> items = new ArrayList<>();
    final var combo = PanelTestSupport.combo(panel, "intensity-mode");
    for (int i = 0; i < combo.getItemCount(); i++) {
      items.add(combo.getItemAt(i));
    }
    return items;
  }
}
