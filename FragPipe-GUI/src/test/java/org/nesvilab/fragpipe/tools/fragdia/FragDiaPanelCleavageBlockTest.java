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

import java.awt.Component;
import java.awt.GraphicsEnvironment;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicReference;
import javax.swing.ButtonGroup;
import javax.swing.JComboBox;
import javax.swing.JLabel;
import javax.swing.JList;
import javax.swing.JTabbedPane;
import javax.swing.SwingUtilities;
import org.junit.After;
import org.junit.Assert;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.FragpipeCacheUtils;
import org.nesvilab.fragpipe.tools.ptmprophetrs.PtmProphetRsPanel;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * "Mods affecting cleavage" starts at soft, FragDIA's own default too; a workflow
 * saves each mode as FragDIA's own word for it, which loads back into the combo and reaches the
 * command's settings, and a value that is no mode loads as soft. Each mode shows its label.
 * "Reuse existing precursor.parquet" greys it out, with its label, as {@code report-from-parquet}
 * refuses {@code --cleavage-block}: it sits in the Search group, which that box greys out.
 */
public class FragDiaPanelCleavageBlockTest {

  private static final String KEY = "fragdia.cleavage-block";
  private static final String NAME = "cleavage-block";

  private final List<FragDiaPanel> built = new ArrayList<>();

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  /** The panels register on the bus and post themselves there; they are taken off again. */
  @After
  public void takeThePanelsOffTheBus() throws Exception {
    SwingUtilities.invokeAndWait(() -> {
      for (FragDiaPanel panel : built) {
        if (Bus.isRegistered(panel)) {
          Bus.unregister(panel);
        }
        Bus.removeStickyEvent((Object) panel);
      }
    });
  }

  private FragDiaPanel panel() throws Exception {
    final FragDiaPanel panel = PanelTestSupport.build(() -> new FragDiaPanel(new ButtonGroup()));
    built.add(panel);
    return panel;
  }

  /** What a workflow saves of the panel, translated as a save translates it (ui.translations). */
  private static Map<String, String> saved(FragDiaPanel panel) throws Exception {
    final AtomicReference<Map<String, String>> saved = new AtomicReference<>();
    SwingUtilities.invokeAndWait(() -> {
      final JTabbedPane tabs = new JTabbedPane();
      tabs.addTab("Quant", panel);
      saved.set(FragpipeCacheUtils.translateValuesFromUi(FragpipeCacheUtils.tabPaneToMap(tabs, false)));
    });
    return saved.get();
  }

  /** Loads workflow values the way a workflow load does: translated to the UI's, then set by name. */
  private static void load(FragDiaPanel panel, Map<String, String> workflow) throws Exception {
    PanelTestSupport.settle(() -> SwingUtils.valuesSet(panel,
        FragpipeCacheUtils.translateValuesToUi(new HashMap<>(workflow))));
  }

  @Test
  public void startsAtSoftAndIsSavedAsSoft() throws Exception {
    final FragDiaPanel panel = panel();
    Assert.assertEquals("soft", PanelTestSupport.combo(panel, NAME).getSelectedItem());
    Assert.assertEquals("soft", panel.getSettings().cleavageBlock());
    Assert.assertEquals("soft", saved(panel).get(KEY));
    Assert.assertEquals("Mods affecting cleavage", PanelTestSupport.labelFor(panel, NAME).getText());
  }

  @Test
  public void eachModeShowsItsLabel() throws Exception {
    final JComboBox<String> combo = PanelTestSupport.combo(panel(), NAME);
    final List<String> shown = new ArrayList<>();
    SwingUtilities.invokeAndWait(() -> {
      final JList<String> list = new JList<>();
      for (int i = 0; i < combo.getItemCount(); i++) {
        final Component c = combo.getRenderer().getListCellRendererComponent(list, combo.getItemAt(i), i, false, false);
        shown.add(((JLabel) c).getText());
      }
    });
    Assert.assertEquals(List.of("Block cleavage (hard)", "Block unless confident (soft)", "Allow cleavage (off)"),
        shown);
  }

  /** A hand-edited value that is no mode loads as soft, the default, not as the list's first mode. */
  @Test
  public void aValueThatIsNoModeLoadsAsSoft() throws Exception {
    final FragDiaPanel panel = panel();
    final JComboBox<String> combo = PanelTestSupport.combo(panel, NAME);
    for (String value : List.of("Hard", "strict", "")) {
      load(panel, Map.of(KEY, "off"));
      load(panel, Map.of(KEY, value));
      Assert.assertEquals(value, "soft", combo.getSelectedItem());
      Assert.assertEquals(value, "soft", panel.getSettings().cleavageBlock());
    }
  }

  @Test
  public void eachModeLoadsReachesTheSettingsAndSavesBack() throws Exception {
    final FragDiaPanel panel = panel();
    final JComboBox<String> combo = PanelTestSupport.combo(panel, NAME);
    final List<String> items = new ArrayList<>();
    for (int i = 0; i < combo.getItemCount(); i++) {
      items.add(combo.getItemAt(i));
    }
    Assert.assertEquals(List.of(PtmProphetRsPanel.CLEAVAGE_BLOCK_MODES), items);
    for (String mode : List.of("soft", "off", "hard")) {
      load(panel, Map.of(KEY, mode));
      Assert.assertEquals(mode, combo.getSelectedItem());
      Assert.assertEquals(mode, panel.getSettings().cleavageBlock());
      Assert.assertEquals(mode, saved(panel).get(KEY));
    }
  }

  @Test
  public void skipSearchGreysItOutWithItsLabel() throws Exception {
    final FragDiaPanel panel = panel();
    Assert.assertTrue(PanelTestSupport.isEnabled(panel, NAME));
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "skip-quant", true));
    Assert.assertFalse(PanelTestSupport.isEnabled(panel, NAME));
    Assert.assertFalse(PanelTestSupport.labelFor(panel, NAME).isEnabled());
    Assert.assertTrue("the target modifications stay live", PanelTestSupport.isEnabled(panel, "mod-tag"));
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "skip-quant", false));
    Assert.assertTrue(PanelTestSupport.isEnabled(panel, NAME));
    Assert.assertTrue(PanelTestSupport.labelFor(panel, NAME).isEnabled());
  }
}
