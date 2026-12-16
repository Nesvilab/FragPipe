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

package org.nesvilab.fragpipe.cmd;

import java.awt.Component;
import java.awt.Container;
import java.awt.GraphicsEnvironment;
import java.util.Arrays;
import java.util.List;
import javax.swing.AbstractButton;
import javax.swing.JCheckBox;
import javax.swing.JComboBox;
import javax.swing.SwingUtilities;
import javax.swing.text.JTextComponent;
import org.junit.Assert;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.tools.msbooster.MSBoosterPanel;
import org.nesvilab.fragpipe.tools.msbooster.MSBoosterSettings;

/**
 * From the MSBooster panel, as a user sets it, to the lines of msbooster_params.txt: with <b>Find best</b> checked,
 * MSBooster is handed only the models ticked below, never the model the greyed-out dropdown above still shows.
 * MSBooster 1.15.0 then tries exactly those ({@code ModelCollectionDecider}), as a run on a CPTAC file showed:
 * with FragCast alone ticked under Prosit 2019 iRT and Prosit 2020 Intensity HCD dropdowns, it searched
 * {@code [FragCast]} for RT and MS2 and never reached a Koina server.
 */
public class MSBoosterFindBestParamsTest {

  private static final String URL = "http://localhost:8500/v2/models/";
  private static final String[] PROPERTIES = {"rt", "spectra", "im"};

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  /** FragCast alone ticked under the dropdowns' Koina models: none of them is written, and no server is needed. */
  @Test
  public void onlyTheTickedFragCastIsTriedUnderKoinaDropdowns() throws Exception {
    final MSBoosterPanel panel = koinaPanel();
    for (String p : PROPERTIES) {
      findBestWithOnly(panel, p, "FragCast");
    }
    Assert.assertEquals("Prosit 2019 iRT", combo(panel, "rt-model").getSelectedItem());
    Assert.assertEquals("Prosit 2020 Intensity HCD", combo(panel, "spectra-model").getSelectedItem());
    Assert.assertEquals("IM2Deep", combo(panel, "im-model").getSelectedItem());

    final MSBoosterSettings s = panel.settings();
    Assert.assertEquals(Arrays.asList(
            "findBestRtModel = true",
            "rtSearchModelsString = FragCast",
            "findBestSpectraModel = true",
            "ms2SearchModelsString = FragCast",
            "findBestImModel = true",
            "imSearchModelsString = FragCast",
            "FragmentationType = auto"),
        CmdMSBooster.predictionParams(s, true));
    Assert.assertNull(CmdMSBooster.settingsProblem(s, true));
    Assert.assertTrue(CmdMSBooster.usesFragCast(s, true));
  }

  /** One Koina model ticked under dropdowns showing FragCast: FragCast is neither written nor started. */
  @Test
  public void onlyTheTickedKoinaModelIsTriedUnderFragCastDropdowns() throws Exception {
    final MSBoosterPanel panel = koinaPanel();
    for (String p : PROPERTIES) {
      settle(() -> combo(panel, p + "-model").setSelectedItem(MSBoosterPanel.MODEL_FRAGCAST));
      Assert.assertEquals(p, MSBoosterPanel.MODEL_FRAGCAST, combo(panel, p + "-model").getSelectedItem());
    }
    findBestWithOnly(panel, "rt", "DeepLC HeLa HF");
    findBestWithOnly(panel, "spectra", "MS2PIP 2021 HCD");
    findBestWithOnly(panel, "im", "AlphaPept CCS Generic");

    final MSBoosterSettings s = panel.settings();
    final List<String> lines = CmdMSBooster.predictionParams(s, true);
    Assert.assertEquals(Arrays.asList(
            "findBestRtModel = true",
            "rtSearchModelsString = Deeplc_hela_hf",
            "findBestSpectraModel = true",
            "ms2SearchModelsString = ms2pip_2021_hcd",
            "findBestImModel = true",
            "imSearchModelsString = AlphaPept_ccs_generic",
            "KoinaURL = " + URL,
            "FragmentationType = auto"),
        lines);
    Assert.assertFalse("the greyed-out FragCast dropdowns start no FragCast", CmdMSBooster.usesFragCast(s, true));
  }

  /** The panel under Koina, MSBooster on, with a Koina server filled in, as a user sets it. */
  private static MSBoosterPanel koinaPanel() throws Exception {
    final MSBoosterPanel[] holder = new MSBoosterPanel[1];
    SwingUtilities.invokeAndWait(() -> holder[0] = new MSBoosterPanel());
    final MSBoosterPanel panel = holder[0];
    settle(() -> ((AbstractButton) find(panel, "run-msbooster")).setSelected(true));
    settle(() -> combo(panel, "model").setSelectedItem(MSBoosterPanel.MODEL_KOINA));
    settle(() -> ((JTextComponent) find(panel, "koina-url")).setText(URL));
    return panel;
  }

  /** Clicks Find best of {@code property}, then clicks the candidates so that only {@code shown} stays ticked. */
  private static void findBestWithOnly(MSBoosterPanel panel, String property, String shown) throws Exception {
    settle(() -> ((AbstractButton) find(panel, "find-best-" + property + "-model")).doClick());
    settle(() -> {
      boolean found = false;
      for (Component c : ((Container) find(panel, property + "-search-models")).getComponents()) {
        final JCheckBox box = (JCheckBox) c;
        found |= box.getText().equals(shown);
        if (box.isSelected() != box.getText().equals(shown)) {
          box.doClick();
        }
      }
      Assert.assertTrue(shown + " is not a " + property + " candidate", found);
    });
  }

  private static JComboBox<?> combo(Container root, String name) {
    return (JComboBox<?>) find(root, name);
  }

  /** Runs the action on the EDT, then drains the passes {@code updateEnabledStatus} defers to. */
  private static void settle(Runnable action) throws Exception {
    SwingUtilities.invokeAndWait(action);
    for (int i = 0; i < 4; i++) {
      SwingUtilities.invokeAndWait(() -> {});
    }
  }

  /** The panel's components carry its {@code msbooster.} prefix, so the search is on the suffix. */
  private static Component find(Container root, String name) {
    final Component hit = findOrNull(root, name);
    if (hit == null) {
      throw new AssertionError("no component named " + name);
    }
    return hit;
  }

  private static Component findOrNull(Container root, String name) {
    for (Component c : root.getComponents()) {
      final String n = c.getName();
      if (n != null && (n.equals(name) || n.endsWith("." + name))) {
        return c;
      }
      if (c instanceof Container) {
        final Component hit = findOrNull((Container) c, name);
        if (hit != null) {
          return hit;
        }
      }
    }
    return null;
  }
}
