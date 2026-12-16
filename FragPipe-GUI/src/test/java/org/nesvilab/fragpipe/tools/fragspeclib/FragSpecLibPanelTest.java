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

package org.nesvilab.fragpipe.tools.fragspeclib;

import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.utils.swing.PanelTestSupport.build;
import static org.nesvilab.utils.swing.PanelTestSupport.isEnabled;
import static org.nesvilab.utils.swing.PanelTestSupport.settle;

import java.awt.GraphicsEnvironment;
import java.util.List;
import org.junit.After;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * The Empirical Library panel has no setting for in-source fragments, mod tags or a site
 * probability: FragSpecLib keeps every precursor and records every localization, and the Transfer
 * Learning panel decides what training leaves out. Its settings grey out with its run checkbox.
 */
public class FragSpecLibPanelTest {

  private static final List<String> KEYS = List.of("speclibgen.rt-cal", "speclibgen.im-cal",
      "speclibgen.max_delta_ppm");

  private FragSpecLibPanel panel;

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  /** The panel puts itself on the bus; it is taken off again. */
  @After
  public void takeThePanelOffTheBus() {
    if (panel != null) {
      Bus.unregister(panel);
      Bus.removeStickyEvent(panel);
    }
  }

  @Test
  public void thereIsNoInSourceFragmentModTagOrSiteProbabilitySetting() throws Exception {
    panel = build(FragSpecLibPanel::new);
    for (String name : List.of("speclibgen.exclude-isf", "speclibgen.mod-tag", "speclibgen.min-site-prob")) {
      assertTrue(name, PanelTestSupport.descendants(panel).stream().noneMatch(c -> name.equals(c.getName())));
    }
  }

  @Test
  public void theSettingsAreGreyedOutWithTheRunCheckbox() throws Exception {
    panel = build(FragSpecLibPanel::new);
    settle(() -> panel.getCheckRun().setSelected(false));
    for (String key : KEYS) {
      assertFalse(key, isEnabled(panel, key));
    }
    settle(() -> panel.getCheckRun().setSelected(true));
    for (String key : KEYS) {
      assertTrue(key, isEnabled(panel, key));
    }
  }
}
