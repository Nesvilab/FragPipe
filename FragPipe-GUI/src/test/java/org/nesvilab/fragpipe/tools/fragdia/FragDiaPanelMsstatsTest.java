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
import java.util.Map;
import javax.swing.AbstractButton;
import javax.swing.ButtonGroup;
import org.junit.Assert;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.messages.NoteConfigTransferLearning;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * "Generate MSstats input" starts cleared, follows a workflow file's {@code fragdia.generate-msstats},
 * reaches the command line's settings, and, unlike DIA-NN's box, stays live with a predicted
 * library. "Multiplexed DIA" greys it out, as FragDIA writes no MSstats input for the channels, and
 * leaves its value as it was.
 */
public class FragDiaPanelMsstatsTest {

  private static final String KEY = "fragdia.generate-msstats";

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  private static AbstractButton box(FragDiaPanel panel) {
    return (AbstractButton) PanelTestSupport.find(panel, "generate-msstats");
  }

  @Test
  public void startsClearedAndReachesTheSettings() throws Exception {
    final FragDiaPanel panel = PanelTestSupport.build(() -> new FragDiaPanel(new ButtonGroup()));
    Assert.assertFalse(box(panel).isSelected());
    Assert.assertFalse(panel.getSettings().msstats());
    Assert.assertFalse(panel.getSettings().writesMsstats());
  }

  @Test
  public void aWorkflowValueDecides() throws Exception {
    final FragDiaPanel panel = PanelTestSupport.build(() -> new FragDiaPanel(new ButtonGroup()));
    PanelTestSupport.settle(() -> SwingUtils.valuesSet(panel, Map.of(KEY, "true")));
    Assert.assertTrue(box(panel).isSelected());
    Assert.assertTrue(panel.getSettings().msstats());

    PanelTestSupport.settle(() -> SwingUtils.valuesSet(panel, Map.of(KEY, "false")));
    Assert.assertFalse(box(panel).isSelected());
    Assert.assertFalse(panel.getSettings().msstats());
    Assert.assertFalse(panel.getSettings().writesMsstats());
  }

  /** FragDIA writes the MSstats input from any spectral library, a predicted one included. */
  @Test
  public void aPredictedLibraryLeavesItLive() throws Exception {
    final FragDiaPanel panel = PanelTestSupport.build(() -> new FragDiaPanel(new ButtonGroup()));
    PanelTestSupport.settle(() -> SwingUtils.valuesSet(panel, Map.of(KEY, "true")));
    PanelTestSupport.settle(() -> Bus.post(new NoteConfigTransferLearning(true, 1)));
    Assert.assertTrue(box(panel).isEnabled());
    Assert.assertTrue(box(panel).isSelected());
    Assert.assertTrue(panel.getSettings().msstats());
  }

  /**
   * Checking "Multiplexed DIA" greys the box out and clearing it brings the box back; its value stays
   * as set, though the command asks for no MSstats input under multiplexed DIA. "Reuse existing
   * precursor.parquet", which leaves the box live, does not undo it: "Multiplexed DIA" then says the
   * precursor.parquet is multiplexed.
   */
  @Test
  public void multiplexedDiaGreysItOutAndKeepsItsValue() throws Exception {
    final FragDiaPanel panel = PanelTestSupport.build(() -> new FragDiaPanel(new ButtonGroup()));
    PanelTestSupport.settle(() -> SwingUtils.valuesSet(panel, Map.of(KEY, "true")));
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "run-plex", true));
    Assert.assertFalse(box(panel).isEnabled());
    Assert.assertTrue("its value is kept", box(panel).isSelected());
    Assert.assertTrue(panel.getSettings().msstats());
    Assert.assertFalse(panel.getSettings().writesMsstats());

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "run-plex", false));
    Assert.assertTrue(box(panel).isEnabled());
    Assert.assertTrue(box(panel).isSelected());
    Assert.assertTrue(panel.getSettings().writesMsstats());

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "skip-quant", true));
    Assert.assertTrue("skip-quant alone leaves it live", box(panel).isEnabled());
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "run-plex", true));
    Assert.assertFalse(box(panel).isEnabled());
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "run-plex", false));
    Assert.assertTrue(box(panel).isEnabled());
  }

  /** A workflow with "Multiplexed DIA" checked loads the box greyed out, with the value it saves. */
  @Test
  public void aPlexWorkflowLoadsItGreyedOutWithItsValue() throws Exception {
    final FragDiaPanel panel = PanelTestSupport.build(() -> new FragDiaPanel(new ButtonGroup()));
    PanelTestSupport.settle(() -> SwingUtils.valuesSet(panel,
        Map.of("fragdia.run-plex", "true", KEY, "true")));
    Assert.assertFalse(box(panel).isEnabled());
    Assert.assertTrue(box(panel).isSelected());
    Assert.assertTrue(panel.getSettings().msstats());
    Assert.assertFalse(panel.getSettings().writesMsstats());

    PanelTestSupport.settle(() -> SwingUtils.valuesSet(panel, Map.of(KEY, "false")));
    Assert.assertFalse(box(panel).isEnabled());
    Assert.assertFalse(box(panel).isSelected());
    Assert.assertFalse(panel.getSettings().msstats());
  }
}
