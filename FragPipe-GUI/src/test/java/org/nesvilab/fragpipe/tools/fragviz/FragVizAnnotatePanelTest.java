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
import static org.junit.Assert.assertTrue;

import java.awt.Component;
import java.awt.GraphicsEnvironment;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicReference;
import javax.swing.SwingUtilities;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * The annotation settings dialog's controls: each one shows, and hands back, the setting it is for,
 * and is enabled exactly while a run would pass it.
 */
public class FragVizAnnotatePanelTest {

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  /** A control wired to the wrong setting would hand back another value than it was given. */
  @Test
  public void theControlsHandBackTheSettingsTheyShow() throws Exception {
    final FragVizAnnotateParams msfragger = FragVizAnnotateParamsTest.custom();
    msfragger.setMatchMsfragger(true);
    for (FragVizAnnotateParams p : List.of(new FragVizAnnotateParams(), FragVizAnnotateParamsTest.custom(), msfragger)) {
      final FragVizAnnotatePanel panel = PanelTestSupport.build(() -> new FragVizAnnotatePanel(p));
      assertEquals(p, params(panel));
    }
  }

  @Test
  public void fragVizsDefaultsEnableNoOption() throws Exception {
    final FragVizAnnotatePanel panel = PanelTestSupport.build(() -> new FragVizAnnotatePanel(new FragVizAnnotateParams()));
    assertTrue(panel.radioDefaults.isEnabled() && panel.radioOverride.isEnabled());
    assertFalse(panel.checkMatchMsfragger.isEnabled());
    for (Component c : options(panel)) {
      assertFalse(c.toString(), c.isEnabled());
    }
  }

  /** The ion series and the tolerance offered here are passed only once the search's are not. */
  @Test
  public void anOverrideEnablesEachOptionItPasses() throws Exception {
    final FragVizAnnotatePanel panel = PanelTestSupport.build(() -> new FragVizAnnotatePanel(new FragVizAnnotateParams()));
    PanelTestSupport.settle(() -> panel.radioOverride.setSelected(true));
    assertTrue(panel.checkMatchMsfragger.isEnabled());
    assertTrue(panel.checkIonsFromSearch.isEnabled() && panel.checkToleranceFromSearch.isEnabled());
    assertTrue(panel.checkModLosses.isEnabled() && panel.checkPairedIons.get("c").isEnabled());
    assertFalse(panel.checkIons.get("b").isEnabled());
    assertFalse(panel.spinnerTolerance.isEnabled() || panel.comboToleranceUnit.isEnabled());

    PanelTestSupport.settle(() -> {
      panel.checkIonsFromSearch.setSelected(false);
      panel.checkToleranceFromSearch.setSelected(false);
    });
    for (Component c : options(panel)) {
      assertTrue(c.toString(), c.isEnabled());
    }
  }

  @Test
  public void matchingMsfraggerDisablesEveryOption() throws Exception {
    final FragVizAnnotatePanel panel = PanelTestSupport.build(() -> new FragVizAnnotatePanel(FragVizAnnotateParamsTest.custom()));
    for (Component c : options(panel)) {
      assertTrue(c.toString(), c.isEnabled());
    }
    PanelTestSupport.settle(() -> panel.checkMatchMsfragger.setSelected(true));
    assertTrue(panel.checkMatchMsfragger.isEnabled());
    for (Component c : options(panel)) {
      assertFalse(c.toString(), c.isEnabled());
    }
    PanelTestSupport.settle(() -> panel.radioDefaults.setSelected(true));
    assertFalse(panel.checkMatchMsfragger.isEnabled());
  }

  /** Overriding and changing nothing annotates as FragViz's defaults do. */
  @Test
  public void anOverrideWithoutChangesPassesFragVizsDefaults() throws Exception {
    final FragVizAnnotatePanel panel = PanelTestSupport.build(() -> new FragVizAnnotatePanel(new FragVizAnnotateParams()));
    PanelTestSupport.settle(() -> panel.radioOverride.setSelected(true));
    assertEquals(FragVizAnnotateParamsTest.FRAGVIZ_DEFAULT_ARGS, params(panel).toCliArgs());
  }

  @Test
  public void resetSetsEveryOptionBackAndKeepsTheChoice() throws Exception {
    final FragVizAnnotateParams p = FragVizAnnotateParamsTest.custom();
    p.setMatchMsfragger(true);
    final FragVizAnnotatePanel panel = PanelTestSupport.build(() -> new FragVizAnnotatePanel(p));
    PanelTestSupport.settle(panel::resetIndividualSettings);
    final FragVizAnnotateParams expected = new FragVizAnnotateParams();
    expected.setOverride(true);
    expected.setMatchMsfragger(true);
    assertEquals(expected, params(panel));
  }

  private static FragVizAnnotateParams params(FragVizAnnotatePanel panel) throws Exception {
    final AtomicReference<FragVizAnnotateParams> p = new AtomicReference<>();
    SwingUtilities.invokeAndWait(() -> p.set(panel.getParams()));
    return p.get();
  }

  /** The control of every option an override that does not match MSFragger passes. */
  private static List<Component> options(FragVizAnnotatePanel panel) {
    final List<Component> all = new ArrayList<>(List.of(panel.checkIonsFromSearch,
        panel.checkToleranceFromSearch, panel.spinnerTolerance, panel.comboToleranceUnit,
        panel.comboMaxCharge, panel.checkSpectrumFilter, panel.checkModLosses, panel.checkOxonium,
        panel.checkYIons, panel.checkLabileDiagnostic, panel.checkLabilePepRemainders,
        panel.checkLabileFragRemainders));
    all.addAll(panel.checkIons.values());
    all.addAll(panel.checkLosses.values());
    all.addAll(panel.checkGlycoBackbones.values());
    all.addAll(panel.checkPairedIons.values());
    return all;
  }
}
