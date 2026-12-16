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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.fragpipe.EditionTextAssert.assertMentionsNoServer;
import static org.nesvilab.utils.swing.PanelTestSupport.build;
import static org.nesvilab.utils.swing.PanelTestSupport.find;
import static org.nesvilab.utils.swing.PanelTestSupport.isEnabled;
import static org.nesvilab.utils.swing.PanelTestSupport.settle;

import java.awt.GraphicsEnvironment;
import java.util.List;
import java.util.Map;
import org.junit.Assume;
import org.junit.Test;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.messages.NoteConfigPredictionBackend;
import org.nesvilab.fragpipe.tools.fragspeclib.TrainingFilter;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.PanelTestSupport;
import org.nesvilab.utils.swing.UiSpinnerDouble;

/**
 * The Transfer Learning panel's "Min site localization probability": saved as
 * {@code transfer-learning.min-site-prob}, 0.9 by default, the one the training filter takes,
 * greyed out with the run checkbox but not for a prediction server, and refused outside 0 to 1, which
 * only a workflow edited by hand sets. Its tooltip mentions a prediction server only in an edition
 * that can use one. The refusal and the tooltips need no display; the panel does.
 */
public class TransferLearningPanelSiteProbTest {

  private static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  @Test
  public void theSiteProbabilityHasItsKeyAndDefault() throws Exception {
    requireDisplay();
    final TransferLearningPanel panel = build(TransferLearningPanel::new);
    assertEquals("transfer-learning.min-site-prob", TransferLearningPanel.KEY_MIN_SITE_PROB);
    assertEquals(TransferLearningPanel.KEY_MIN_SITE_PROB, find(panel, TransferLearningPanel.KEY_MIN_SITE_PROB).getName());
    assertEquals(0.9, panel.getMinSiteProb(), 0);
    assertEquals(TrainingFilter.DEFAULT, panel.getTrainingFilter());
  }

  /** A workflow's value reaches the filter. */
  @Test
  public void theFilterTakesTheWorkflowsValue() throws Exception {
    requireDisplay();
    final TransferLearningPanel panel = build(TransferLearningPanel::new);
    settle(() -> SwingUtils.valuesSet(panel, Map.of(TransferLearningPanel.KEY_MIN_SITE_PROB, "0.5")));
    assertEquals(new TrainingFilter(0.5), panel.getTrainingFilter());
    settle(() -> SwingUtils.valuesSet(panel, Map.of(TransferLearningPanel.KEY_MIN_SITE_PROB, "0")));
    assertEquals(new TrainingFilter(0), panel.getTrainingFilter());
  }

  /**
   * The probability a run uses is the one the workflow saves: a value typed with a third decimal is rounded as the spinner's {@code #.##} format rounds
   * it, half-even on the exact binary value (0.165 is 0.17, 0.155 is 0.15), and so is the
   * 0.09999999999999999 that stepping up from 0.09 leaves (0.1).
   */
  @Test
  public void theSiteProbabilityIsTheOneTheWorkflowSaves() throws Exception {
    requireDisplay();
    final TransferLearningPanel panel = build(TransferLearningPanel::new);
    final UiSpinnerDouble spinner = (UiSpinnerDouble) find(panel, TransferLearningPanel.KEY_MIN_SITE_PROB);
    final java.text.DecimalFormat saved =
        new java.text.DecimalFormat("#.##", java.text.DecimalFormatSymbols.getInstance(java.util.Locale.US));
    final double[] typed = {0.155, 0.165, 0.175, 0.215, 0.225, 0.09999999999999999, 0.5, 0.75, 0.995, 1};
    final double[] expected = {0.15, 0.17, 0.17, 0.21, 0.23, 0.1, 0.5, 0.75, 0.99, 1};
    for (int i = 0; i < typed.length; ++i) {
      final double value = typed[i];
      settle(() -> spinner.setValue(value));
      assertEquals(String.valueOf(value), expected[i], panel.getMinSiteProb(), 0);
      assertEquals(String.valueOf(value), Double.parseDouble(saved.format(value)), panel.getMinSiteProb(), 0);
    }
  }

  /**
   * A workflow edited by hand can load a site probability outside 0 to 1, which the spinner keeps
   * as it is: a run is refused before it starts, with a message naming the setting and the range,
   * and for a headless run the workflow key. 0 and 1 are let through.
   */
  @Test
  public void aSiteProbabilityOutsideZeroToOneIsRefused() throws Exception {
    requireDisplay();
    final TransferLearningPanel panel = build(TransferLearningPanel::new);
    for (String loaded : List.of("75", "-0.5", "1.01", "NaN")) {
      settle(() -> ((UiSpinnerDouble) find(panel, TransferLearningPanel.KEY_MIN_SITE_PROB)).fromString(loaded));
      assertEquals(loaded, Double.parseDouble(loaded), panel.getMinSiteProb(), 0);
      final String refusal = TransferLearningPanel.minSiteProbRefusal(panel.getMinSiteProb(), false);
      assertNotNull(loaded, refusal);
      assertTrue(refusal, refusal.contains("\"Min site localization probability\" in the Transfer Learning panel"
          + " of the Library Builder tab is " + loaded + ", but it has to be from 0 to 1."));
    }
  }

  @Test
  public void theRefusalNamesTheWorkflowKeyInAHeadlessRun() {
    assertEquals("\"Min site localization probability\" in the Transfer Learning panel of the Library Builder tab "
            + "is 75, but it has to be from 0 to 1.\nSet it to a probability from 0 to 1 there.\nIn a headless run, "
            + "set it in the workflow file instead: transfer-learning.min-site-prob, from 0 to 1",
        TransferLearningPanel.minSiteProbRefusal(75, true));
    for (double allowed : new double[] {0, 0.75, 1}) {
      assertNull(String.valueOf(allowed), TransferLearningPanel.minSiteProbRefusal(allowed, true));
    }
  }

  /** Greyed out with the run checkbox, but not for a prediction server, which is given it too. */
  @Test
  public void theSiteProbabilityFollowsTheRunCheckboxWhateverTheBackend() throws Exception {
    requireDisplay();
    final TransferLearningPanel panel = build(TransferLearningPanel::new);
    final String key = TransferLearningPanel.KEY_MIN_SITE_PROB;
    assertFalse(isEnabled(panel, key));
    settle(() -> PanelTestSupport.setSelected(panel, "run-transfer-learning", true));
    assertTrue(isEnabled(panel, key));
    settle(() -> panel.on(new NoteConfigPredictionBackend(false)));
    assertTrue("a prediction server takes it too", isEnabled(panel, key));
    assertFalse("the Cmd line opts are FragCast's alone", isEnabled(panel, "cmd-opts"));
    settle(() -> PanelTestSupport.setSelected(panel, "run-transfer-learning", false));
    assertFalse(isEnabled(panel, key));
  }

  /** It tests only the sites PTMProphet-rs localized, and names a prediction server only where there is one. */
  @Test
  public void theTooltipSaysWhichSitesItTests() {
    for (Edition edition : Edition.values()) {
      final String tooltip = TransferLearningPanel.minSiteProbTooltip(edition);
      assertTrue(tooltip, tooltip.contains("Only the sites PTMProphet-rs localized are tested"));
      assertTrue(tooltip, tooltip.contains("in-source fragments are left out whatever it is"));
    }
    assertMentionsNoServer(TransferLearningPanel.minSiteProbTooltip(Edition.FRAGPIPEPLUS));
    assertTrue(TransferLearningPanel.minSiteProbTooltip(Edition.FRAGPIPE).contains("before a prediction server is given it"));
  }
}
