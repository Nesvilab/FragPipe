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

package org.nesvilab.fragpipe.tabs;

import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.utils.swing.PanelTestSupport.build;
import static org.nesvilab.utils.swing.PanelTestSupport.descendants;
import static org.nesvilab.utils.swing.PanelTestSupport.isEnabled;
import static org.nesvilab.utils.swing.PanelTestSupport.setSelected;
import static org.nesvilab.utils.swing.PanelTestSupport.settle;

import java.awt.Component;
import java.awt.GraphicsEnvironment;
import javax.swing.JPanel;
import javax.swing.SwingUtilities;
import org.junit.After;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.tools.philosopher.ReportPanel;
import org.nesvilab.utils.swing.TextConsole;

/**
 * The Run tab's Probability threshold is used only to write the sub mzML files, so it is greyed out unless Write sub
 * mzML is checked: in a fresh FragPipe too, before anything has changed the box.
 */
public class TabRunSubMzmlThresholdTest {

  private static final String WRITE_SUB_MZML = "write_sub_mzml";
  private static final String THRESHOLD = "sub_mzml_prob_threshold";

  private JPanel tabs;

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  /** The tabs and the Report panel register on the bus and post themselves there; they are taken off again. */
  @After
  public void takeTheTabsOffTheBus() throws Exception {
    if (tabs == null) {
      return;
    }
    SwingUtilities.invokeAndWait(() -> {
      for (Component c : descendants(tabs)) {
        if (Bus.isRegistered(c)) {
          Bus.unregister(c);
        }
        Bus.removeStickyEvent((Object) c);
      }
    });
  }

  @Test
  public void theThresholdIsActiveOnlyWhileWriteSubMzmlIsChecked() throws Exception {
    tabs = build(() -> {
      final JPanel p = new JPanel();
      p.add(new ReportPanel()); // the Run tab looks it up on the bus
      final TabDownstream downstream = new TabDownstream();
      p.add(new TabRun(new TextConsole(), downstream));
      p.add(downstream);
      return p;
    });
    assertFalse("in a fresh FragPipe", isEnabled(tabs, THRESHOLD));

    settle(() -> setSelected(tabs, WRITE_SUB_MZML, true));
    assertTrue("once Write sub mzML is checked", isEnabled(tabs, THRESHOLD));

    settle(() -> setSelected(tabs, WRITE_SUB_MZML, false));
    assertFalse("once it is unchecked again", isEnabled(tabs, THRESHOLD));
  }
}
