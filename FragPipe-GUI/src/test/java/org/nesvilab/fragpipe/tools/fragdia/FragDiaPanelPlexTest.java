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
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicReference;
import javax.swing.ButtonGroup;
import javax.swing.JComboBox;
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
 * The "Multiplexed DIA" group: the settings a workflow saves and loads, the preset that fills the
 * labels and is not saved, what the box's checkbox and "Reuse existing precursor.parquet" grey out,
 * and the old fragment-shift decoys key, which no workflow saves.
 */
public class FragDiaPanelPlexTest {

  private static final String PRESET = "plex-preset.do-not-cache";
  private static final String FRAGMENT_SHIFT_DECOYS = "fragment-shift-decoys";
  private static final String SILAC_2PLEX = "SILAC 2-plex (K8R10)";
  private static final String SILAC_3PLEX = "SILAC 3-plex (K4R6, K8R10)";
  /** The controls that follow the "Multiplexed DIA" checkbox. */
  private static final List<String> DEPENDENTS = List.of(PRESET, "light", "medium", "heavy",
      "channel-normalization", "channel-q");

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

  private static JComboBox<String> preset(FragDiaPanel panel) {
    return PanelTestSupport.combo(panel, PRESET);
  }

  @Test
  public void multiplexedDiaIsSavedOffWithFragDiasDefaults() throws Exception {
    final Map<String, String> saved = saved(panel());
    Assert.assertEquals("false", saved.get("fragdia.run-plex"));
    Assert.assertEquals("", saved.get("fragdia.light"));
    Assert.assertEquals("", saved.get("fragdia.medium"));
    Assert.assertEquals("", saved.get("fragdia.heavy"));
    Assert.assertEquals("channel", saved.get("fragdia.channel-normalization"));
    Assert.assertEquals("0.01", saved.get("fragdia.channel-q"));
    Assert.assertTrue("the preset is not saved: " + saved.keySet(),
        saved.keySet().stream().noneMatch(k -> k.contains("preset")));
  }

  /** A workflow's "Multiplexed DIA" settings load into the panel, reach the command's settings, and save back. */
  @Test
  public void aWorkflowsPlexSettingsLoadAndSaveBack() throws Exception {
    final FragDiaPanel panel = panel();
    final Map<String, String> workflow = Map.of("fragdia.run-plex", "true",
        "fragdia.light", "K0;R0", "fragdia.medium", "", "fragdia.heavy", "K8.014199;R10.008269",
        "fragdia.channel-normalization", "file", "fragdia.channel-q", "0.05");
    load(panel, workflow);

    final CmdFragDia.Settings s = panel.getSettings();
    Assert.assertTrue(s.plex());
    Assert.assertEquals("K0;R0", s.light());
    Assert.assertEquals("", s.medium());
    Assert.assertEquals("K8.014199;R10.008269", s.heavy());
    Assert.assertEquals(CmdFragDia.CHANNEL_NORMALIZATION_FILE, s.channelNormalization());
    Assert.assertEquals(0.05, s.channelQ(), 0);
    Assert.assertEquals("the labels are a preset's", SILAC_2PLEX, preset(panel).getSelectedItem());

    final Map<String, String> saved = saved(panel);
    workflow.forEach((key, value) -> Assert.assertEquals(key, value, saved.get(key)));
  }

  @Test
  public void thePlexControlsFollowTheCheckbox() throws Exception {
    final FragDiaPanel panel = panel();
    Assert.assertTrue(PanelTestSupport.isEnabled(panel, "run-plex"));
    for (String name : DEPENDENTS) {
      Assert.assertFalse(name + " without \"Multiplexed DIA\"", PanelTestSupport.isEnabled(panel, name));
    }

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "run-plex", true));
    for (String name : DEPENDENTS) {
      Assert.assertTrue(name + " with \"Multiplexed DIA\"", PanelTestSupport.isEnabled(panel, name));
    }

    // Channel normalization is not passed with cross-run normalization cleared.
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "normalization", false));
    Assert.assertFalse(PanelTestSupport.isEnabled(panel, "channel-normalization"));
    Assert.assertTrue(PanelTestSupport.isEnabled(panel, "channel-q"));
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "normalization", true));
    Assert.assertTrue(PanelTestSupport.isEnabled(panel, "channel-normalization"));

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "run-plex", false));
    for (String name : DEPENDENTS) {
      Assert.assertFalse(name + " once \"Multiplexed DIA\" clears", PanelTestSupport.isEnabled(panel, name));
    }
  }

  /**
   * report-from-parquet takes no multiplexed DIA flag, so "Reuse existing precursor.parquet" greys out
   * the whole box.
   */
  @Test
  public void skipQuantGreysOutThePlexBox() throws Exception {
    final FragDiaPanel panel = panel();
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "run-plex", true));
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "skip-quant", true));
    Assert.assertFalse(PanelTestSupport.isEnabled(panel, "run-plex"));
    for (String name : DEPENDENTS) {
      Assert.assertFalse(name + " with skip-quant", PanelTestSupport.isEnabled(panel, name));
    }

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "skip-quant", false));
    Assert.assertTrue(PanelTestSupport.isEnabled(panel, "run-plex"));
    for (String name : DEPENDENTS) {
      Assert.assertTrue(name + " once skip-quant clears", PanelTestSupport.isEnabled(panel, name));
    }
  }

  /**
   * FragDIA runs its modification-form check itself, in every search but a multiplexed DIA one, and
   * since 0.13 takes no flag for it, so the panel has no setting for it: a workflow that still has
   * "fragdia.fragment-shift-decoys" loads with its value ignored, and saving writes no such key.
   */
  @Test
  public void anOldFragmentShiftDecoysKeyIsIgnoredAndNotSaved() throws Exception {
    final FragDiaPanel panel = panel();
    Assert.assertTrue("no control for it", PanelTestSupport.descendants(panel).stream()
        .noneMatch(c -> c.getName() != null && c.getName().endsWith(FRAGMENT_SHIFT_DECOYS)));
    Assert.assertFalse(saved(panel).containsKey("fragdia.fragment-shift-decoys"));

    load(panel, Map.of("fragdia.fragment-shift-decoys", "false"));
    Assert.assertFalse(saved(panel).containsKey("fragdia.fragment-shift-decoys"));
    Assert.assertNull("the older key is gone too", saved(panel).get("fragdia.fdr-level"));
  }

  /**
   * Picking a preset fills the three labels; the combo then shows the preset the labels hold,
   * after an edit by hand or a workflow load, and Custom when they hold none.
   */
  @Test
  public void aPresetFillsTheLabelsWhichShowTheirPreset() throws Exception {
    final FragDiaPanel panel = panel();
    final JComboBox<String> preset = preset(panel);
    Assert.assertEquals(FragDiaPanel.PRESET_CUSTOM, preset.getSelectedItem());

    PanelTestSupport.settle(() -> preset.setSelectedItem(SILAC_3PLEX));
    Assert.assertEquals("K0;R0", panel.getLight());
    Assert.assertEquals("K4.025107;R6.020129", panel.getMedium());
    Assert.assertEquals("K8.014199;R10.008269", panel.getHeavy());
    Assert.assertEquals(SILAC_3PLEX, preset.getSelectedItem());

    PanelTestSupport.settle(() -> PanelTestSupport.text(panel, "medium").setText(""));
    Assert.assertEquals("light and heavy alone are the 2-plex", SILAC_2PLEX, preset.getSelectedItem());

    PanelTestSupport.settle(() -> PanelTestSupport.text(panel, "heavy").setText("K8.014199;R10.0083"));
    Assert.assertEquals(FragDiaPanel.PRESET_CUSTOM, preset.getSelectedItem());
    Assert.assertEquals("showing Custom fills nothing", "K8.014199;R10.0083", panel.getHeavy());

    final String mtraq = FragDiaPanel.PLEX_PRESETS.keySet().iterator().next();
    final List<String> labels = FragDiaPanel.PLEX_PRESETS.get(mtraq);
    load(panel, Map.of("fragdia.light", labels.get(0), "fragdia.medium", labels.get(1),
        "fragdia.heavy", labels.get(2)));
    Assert.assertEquals(mtraq, preset.getSelectedItem());

    PanelTestSupport.settle(() -> preset.setSelectedItem(FragDiaPanel.PRESET_CUSTOM));
    Assert.assertEquals("picking Custom leaves the labels", labels.get(0), panel.getLight());
  }

  /** Each preset is told from the others by its labels alone, which is how the combo shows it. */
  @Test
  public void everyPresetIsKnownByItsLabels() {
    FragDiaPanel.PLEX_PRESETS.forEach((name, labels) -> Assert.assertEquals(name,
        FragDiaPanel.presetOf(labels.get(0), labels.get(1), labels.get(2))));
    Assert.assertEquals(FragDiaPanel.PRESET_CUSTOM, FragDiaPanel.presetOf("K0;R0", "", ""));
  }
}
