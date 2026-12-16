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

package org.nesvilab.fragpipe.tools.msbooster;

import static org.nesvilab.utils.swing.PanelTestSupport.build;
import static org.nesvilab.utils.swing.PanelTestSupport.combo;
import static org.nesvilab.utils.swing.PanelTestSupport.isEnabled;
import static org.nesvilab.utils.swing.PanelTestSupport.setSelected;
import static org.nesvilab.utils.swing.PanelTestSupport.settle;

import java.awt.GraphicsEnvironment;
import java.util.Map;
import javax.swing.JComboBox;
import org.junit.Assert;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.utils.SwingUtils;

/**
 * The DIA-NN model is no longer offered. A workflow or UI cache naming it shows FragCast, the first
 * entry, but the panel keeps the request: the run is handed DIA-NN and refuses it, and saving writes
 * DIA-NN again, so the workflow never quietly predicts with FragCast. Picking any model by hand, the
 * FragCast already shown included, or loading another model drops the request.
 * <p>
 * A load selects through the same {@code setSelectedItem} a pick does, and both fire an action
 * event, so the tests that matter most are the ones where a load's own selection would otherwise
 * look like a pick.
 */
public class MSBoosterPanelRemovedDiannTest {

  private static final String DIANN = MSBoosterPanel.REMOVED_MODEL_DIANN;

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  @Test
  public void aLoadedDiannShowsFragCastButTheRunIsHandedDiann() throws Exception {
    final MSBoosterPanel panel = build(MSBoosterPanel::new);
    load(panel, "DIA-NN");

    Assert.assertEquals(MSBoosterPanel.MODEL_FRAGCAST, combo(panel, "model").getSelectedItem());
    Assert.assertEquals(MSBoosterPanel.MODEL_FRAGCAST, panel.model());
    Assert.assertEquals(DIANN, panel.settings().model());
  }

  @Test
  public void savingKeepsTheRequest() throws Exception {
    final MSBoosterPanel panel = build(MSBoosterPanel::new);
    load(panel, DIANN);
    Assert.assertEquals("a saved UI cache or workflow must ask for DIA-NN again", DIANN, saved(panel));
  }

  @Test
  public void aLoadMovingTheSelectionAwayFromAnotherEntryKeepsTheRequest() throws Exception {
    // the load selects FragCast, which fires an action event like a pick would
    final MSBoosterPanel panel = build(MSBoosterPanel::new);
    settle(() -> combo(panel, "model").setSelectedItem(MSBoosterPanel.MODEL_KOINA));
    load(panel, DIANN);

    Assert.assertEquals(MSBoosterPanel.MODEL_FRAGCAST, panel.model());
    Assert.assertEquals(DIANN, panel.settings().model());
  }

  @Test
  public void loadingDiannAgainKeepsTheRequest() throws Exception {
    final MSBoosterPanel panel = build(MSBoosterPanel::new);
    load(panel, DIANN);
    load(panel, DIANN);
    Assert.assertEquals(DIANN, panel.settings().model());
  }

  @Test
  public void rePickingTheFragCastShownDropsTheRequest() throws Exception {
    // a click in the popup selects by index (BasicComboPopup); the selection does not change, but
    // the pick counts
    final MSBoosterPanel panel = build(MSBoosterPanel::new);
    load(panel, DIANN);
    final JComboBox<String> model = combo(panel, "model");
    settle(() -> model.setSelectedIndex(MSBoosterPanel.MODELS.indexOf(MSBoosterPanel.MODEL_FRAGCAST)));

    Assert.assertEquals(MSBoosterPanel.MODEL_FRAGCAST, panel.settings().model());
    Assert.assertEquals(MSBoosterPanel.MODEL_FRAGCAST, saved(panel));
  }

  @Test
  public void pickingAnyModelByHandDropsTheRequest() throws Exception {
    for (String picked : MSBoosterPanel.MODELS) {
      final MSBoosterPanel panel = build(MSBoosterPanel::new);
      load(panel, DIANN);
      settle(() -> combo(panel, "model").setSelectedItem(picked));
      Assert.assertEquals(picked, picked, panel.settings().model());
      Assert.assertEquals(picked, picked, saved(panel));
    }
  }

  @Test
  public void thePickIsNotUndoneByPickingFragCastAfterwards() throws Exception {
    final MSBoosterPanel panel = build(MSBoosterPanel::new);
    load(panel, DIANN);
    settle(() -> combo(panel, "model").setSelectedItem(MSBoosterPanel.MODEL_KOINA));
    settle(() -> combo(panel, "model").setSelectedItem(MSBoosterPanel.MODEL_FRAGCAST));
    Assert.assertEquals(MSBoosterPanel.MODEL_FRAGCAST, panel.settings().model());
  }

  @Test
  public void loadingAnyOfferedModelDropsTheRequest() throws Exception {
    // msbooster.model is carried by every workflow, so every workflow load sets it
    for (String loaded : MSBoosterPanel.MODELS) {
      final MSBoosterPanel panel = build(MSBoosterPanel::new);
      load(panel, DIANN);
      load(panel, loaded);
      Assert.assertEquals(loaded, loaded, panel.settings().model());
      Assert.assertEquals(loaded, loaded, saved(panel));
    }
  }

  @Test
  public void aFreshPanelHandsTheRunFragCast() throws Exception {
    final MSBoosterPanel panel = build(MSBoosterPanel::new);
    Assert.assertEquals(MSBoosterPanel.MODEL_FRAGCAST, panel.settings().model());
    Assert.assertEquals(MSBoosterPanel.MODEL_FRAGCAST, saved(panel));
  }

  @Test
  public void theRequestGreysOutBothBoxesAsFragCastDoes() throws Exception {
    final MSBoosterPanel panel = build(MSBoosterPanel::new);
    settle(() -> setSelected(panel, "run-msbooster", true));
    settle(() -> combo(panel, "model").setSelectedItem(MSBoosterPanel.MODEL_KOINA));
    load(panel, DIANN);

    Assert.assertFalse(isEnabled(panel, "custom-model-path"));
    Assert.assertFalse(isEnabled(panel, "koina-url"));
    Assert.assertTrue("the model can still be picked by hand", isEnabled(panel, "model"));
    Assert.assertTrue(isEnabled(panel, "fragmentation-type"));
  }

  /** What loading a workflow or the UI cache does to the dropdown. */
  private static void load(MSBoosterPanel panel, String model) throws Exception {
    settle(() -> SwingUtils.valuesSet(panel, Map.of("msbooster.model", model)));
  }

  /** What saving the UI cache or a workflow writes for the dropdown. */
  private static String saved(MSBoosterPanel panel) throws Exception {
    final String[] value = new String[1];
    settle(() -> value[0] = SwingUtils.valuesGet(panel, null).get("msbooster.model"));
    return value[0];
  }
}
