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

package org.nesvilab.fragpipe.tools.transferlearning;

import java.awt.GraphicsEnvironment;
import java.util.Map;
import org.junit.Assert;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * The training options grey out with the panel's run checkbox, and the panel's keys travel under
 * its own prefix.
 */
public class TransferLearningPanelEnablementTest {

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  @Test
  public void trainingOptionsFollowTheRunCheckbox() throws Exception {
    final TransferLearningPanel panel = PanelTestSupport.build(TransferLearningPanel::new);
    Assert.assertFalse(panel.isRun());
    Assert.assertFalse(PanelTestSupport.isEnabled(panel, "spectral-library-path"));

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "run-transfer-learning", true));
    Assert.assertTrue(panel.isRun());
    Assert.assertTrue(PanelTestSupport.isEnabled(panel, "spectral-library-path"));

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "run-transfer-learning", false));
    Assert.assertFalse(PanelTestSupport.isEnabled(panel, "spectral-library-path"));
  }

  /** Its keys carry the panel's own prefix, which is what a workflow file reaches it through. */
  @Test
  public void loadsItsKeysFromAWorkflow() throws Exception {
    final TransferLearningPanel panel = PanelTestSupport.build(TransferLearningPanel::new);
    PanelTestSupport.settle(() -> SwingUtils.valuesSet(panel, Map.of(
        "transfer-learning.run-transfer-learning", "true",
        "transfer-learning.cmd-opts", " --epochs 5 --lr 1e-4 ")));
    Assert.assertTrue(panel.isRun());
    Assert.assertEquals("--epochs 5 --lr 1e-4", panel.getCmdOpts());
  }
}
