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

package org.nesvilab.fragpipe.tools.ptmshepherd;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.utils.swing.PanelTestSupport.build;
import static org.nesvilab.utils.swing.PanelTestSupport.find;
import static org.nesvilab.utils.swing.PanelTestSupport.settle;

import java.awt.GraphicsEnvironment;
import java.nio.file.Paths;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;
import java.util.concurrent.atomic.AtomicReference;
import java.util.stream.Collectors;
import javax.swing.AbstractButton;
import javax.swing.SwingUtilities;
import org.junit.After;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.SearchTypeProp;
import org.nesvilab.fragpipe.messages.MessageLoadShepherdDefaults;
import org.nesvilab.utils.SwingUtils;

/**
 * "Prepare PSM tables for IonQuant" on the PTM-Shepherd panel: unchecked by default, saved in the workflow under
 * ptmshepherd.prep_for_ionquant, and written to shepherd.config as PTM-Shepherd's prep_for_ionquant. FragPipe appends
 * the masses PTM-Shepherd then writes to IonQuant's --modlist only while PTM-Shepherd runs with the box checked
 * ({@link PtmshepherdPanel#isPrepForIonquant}).
 */
public class PtmshepherdPanelPrepForIonquantTest {

  private static final String RUN = "ptmshepherd.run-shepherd";
  private static final String KEY = "ptmshepherd." + PtmshepherdPanel.PROP_prep_for_ionquant;

  private PtmshepherdPanel panel;

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  /** The panel registers on the bus and posts itself there; it is taken off again. */
  @After
  public void takeThePanelOffTheBus() throws Exception {
    if (panel == null) {
      return;
    }
    SwingUtilities.invokeAndWait(() -> {
      if (Bus.isRegistered(panel)) {
        Bus.unregister(panel);
      }
      Bus.removeStickyEvent((Object) panel);
    });
  }

  @Test
  public void uncheckedByDefaultAndSavedUnderItsKey() throws Exception {
    panel = build(PtmshepherdPanel::new);
    final AbstractButton box = (AbstractButton) find(panel, KEY);
    assertEquals("Prepare PSM tables for IonQuant", box.getText());
    assertFalse(box.isSelected());
    assertEquals("false", SwingUtils.valuesGet(panel, null).get(KEY));
    assertEquals(List.of("prep_for_ionquant = false"), configLines(panel));
  }

  @Test
  public void checkedItIsWrittenToShepherdConfig() throws Exception {
    panel = build(PtmshepherdPanel::new);
    load(true, true);
    assertTrue(panel.isPrepForIonquant());
    assertEquals(List.of("prep_for_ionquant = true"), configLines(panel));

    load(true, false);
    assertFalse(panel.isPrepForIonquant());
    assertEquals(List.of("prep_for_ionquant = false"), configLines(panel));
  }

  /** PTM-Shepherd does not run, so it writes no masses, and FragPipe appends none to IonQuant's list. */
  @Test
  public void nothingIsPreparedWhilePtmShepherdIsOff() throws Exception {
    panel = build(PtmshepherdPanel::new);
    load(false, true);
    assertFalse(panel.isRun());
    assertFalse(panel.isPrepForIonquant());
  }

  /** The search type defaults (open, offset, glyco) do not set it: the box keeps what the user or the workflow set. */
  @Test
  public void searchTypeDefaultsLeaveTheBoxAsItIs() throws Exception {
    panel = build(PtmshepherdPanel::new);
    load(true, true);
    for (SearchTypeProp type : Arrays.asList(SearchTypeProp.open, SearchTypeProp.offset, SearchTypeProp.glyco)) {
      settle(() -> panel.on(new MessageLoadShepherdDefaults(type)));
      assertTrue(type.name(), panel.isPrepForIonquant());
    }
  }

  private void load(boolean run, boolean prep) throws Exception {
    final Map<String, String> workflow = new TreeMap<>();
    workflow.put(RUN, Boolean.toString(run));
    workflow.put(KEY, Boolean.toString(prep));
    settle(() -> SwingUtils.valuesSet(panel, workflow));
  }

  /** The prep_for_ionquant lines of the shepherd.config FragPipe writes from the panel. */
  private static List<String> configLines(PtmshepherdPanel panel) throws Exception {
    final AtomicReference<Map<String, String>> params = new AtomicReference<>();
    SwingUtilities.invokeAndWait(() -> params.set(panel.toPtmsParamsMap()));
    final String config = new PtmshepherdParams(Paths.get("wd"), Paths.get("db.fasta"), new TreeMap<>(), params.get())
        .createConfig();
    return Arrays.stream(config.split("\n")).filter(l -> l.startsWith("prep_for_ionquant"))
        .collect(Collectors.toList());
  }
}
