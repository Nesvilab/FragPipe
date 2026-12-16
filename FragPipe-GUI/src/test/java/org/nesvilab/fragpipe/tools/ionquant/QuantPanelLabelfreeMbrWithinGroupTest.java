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

package org.nesvilab.fragpipe.tools.ionquant;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import java.awt.GraphicsEnvironment;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import javax.swing.AbstractButton;
import org.junit.After;
import org.junit.Assume;
import org.junit.Before;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.messages.NoteConfigIonQuant;
import org.nesvilab.fragpipe.tools.philosopher.ReportPanel;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * "MBR only within the same Experiment" starts unchecked, is greyed out with the MBR checkbox like the other MBR options,
 * and is saved as 0 or 1, the values CmdIonquant reads.
 */
public class QuantPanelLabelfreeMbrWithinGroupTest {

  private static final String RUN = "quantitation.run-label-free-quant";
  private static final String MBR = "ionquant.mbr";
  private static final String MBR_WITHIN_GROUP = "ionquant.mbrwithingroup";

  /**
   * What the panel reads from the bus, or posts there: an IonQuant the Config tab found not valid greys out the IonQuant
   * options, the "Run IonQuant" box looks the Report panel up, and every panel posts itself. Each is put
   * back after the test.
   */
  private static final List<Class<?>> STICKIES = Arrays.asList(NoteConfigIonQuant.class, ReportPanel.class, QuantPanelLabelfree.class);

  private final Map<Class<?>, Object> previous = new HashMap<>();
  private final List<Object> built = new ArrayList<>();

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  @Before
  public void takeOffStickies() throws Exception {
    for (Class<?> c : STICKIES) {
      previous.put(c, Bus.removeStickyEvent(c));
    }
    built.add(PanelTestSupport.build(ReportPanel::new));
  }

  @After
  public void putBackStickies() {
    for (Object panel : built) {
      if (Bus.isRegistered(panel)) {
        Bus.unregister(panel);
      }
    }
    for (Class<?> c : STICKIES) {
      Bus.removeStickyEvent(c);
      if (previous.get(c) != null) {
        Bus.postSticky(previous.get(c));
      }
    }
  }

  @Test
  public void startsUncheckedAndSavesAsZeroOrOne() throws Exception {
    final QuantPanelLabelfree panel = panel();
    assertFalse(((AbstractButton) PanelTestSupport.find(panel, MBR_WITHIN_GROUP)).isSelected());
    assertEquals("0", panel.toMap().get(MBR_WITHIN_GROUP));

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, MBR_WITHIN_GROUP, true));
    assertEquals("1", panel.toMap().get(MBR_WITHIN_GROUP));
  }

  @Test
  public void isEnabledOnlyWhileMbrIsChecked() throws Exception {
    final QuantPanelLabelfree panel = panel();
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, RUN, true));
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, MBR, true));
    assertTrue(PanelTestSupport.isEnabled(panel, MBR_WITHIN_GROUP));

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, MBR, false));
    assertFalse(PanelTestSupport.isEnabled(panel, MBR_WITHIN_GROUP));

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, MBR, true));
    assertTrue(PanelTestSupport.isEnabled(panel, MBR_WITHIN_GROUP));
  }

  private QuantPanelLabelfree panel() throws Exception {
    final QuantPanelLabelfree panel = PanelTestSupport.build(QuantPanelLabelfree::new);
    built.add(panel);
    return panel;
  }
}
