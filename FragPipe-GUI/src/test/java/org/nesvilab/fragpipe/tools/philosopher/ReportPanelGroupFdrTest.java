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

package org.nesvilab.fragpipe.tools.philosopher;

import java.awt.Component;
import java.awt.Container;
import java.awt.GraphicsEnvironment;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicReference;
import javax.swing.AbstractButton;
import javax.swing.JButton;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JTabbedPane;
import javax.swing.SwingUtilities;
import org.junit.After;
import org.junit.Assert;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.FragpipeCacheUtils;
import org.nesvilab.fragpipe.cmd.CmdPhilosopherFilter.Method;
import org.nesvilab.fragpipe.tools.modtag.ModTagButton;
import org.nesvilab.fragpipe.tools.philosopher.GroupFdr.Mode;
import org.nesvilab.fragpipe.tools.philosopher.GroupFdr.Setting;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * The Group FDR row of the FDR filter and report panel: the mode's combo box, Choose mods... and the field of the
 * Common modifications, their keys and defaults, the two greyed out unless the mode is Modifications, the method set
 * to Sequential and greyed out while the mode is not None, and the row between the FDR row and the Filter field.
 */
public class ReportPanelGroupFdrTest {

  private final List<ReportPanel> built = new ArrayList<>();

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  @After
  public void takeThePanelsOffTheBus() throws Exception {
    SwingUtilities.invokeAndWait(() -> {
      for (ReportPanel panel : built) {
        if (Bus.isRegistered(panel)) {
          Bus.unregister(panel);
        }
        Bus.removeStickyEvent((Object) panel);
      }
    });
  }

  /** A report panel in an enabled parent, as on the Validation tab. */
  private JPanel tab() throws Exception {
    final JPanel tab = PanelTestSupport.build(() -> {
      final JPanel parent = new JPanel();
      final ReportPanel panel = new ReportPanel();
      built.add(panel);
      parent.add(panel);
      return parent;
    });
    PanelTestSupport.settle(() -> {});
    return tab;
  }

  private static ReportPanel panel(JPanel tab) {
    return (ReportPanel) tab.getComponent(0);
  }

  private static Map<String, String> saved(JPanel tab) throws Exception {
    final AtomicReference<Map<String, String>> saved = new AtomicReference<>();
    SwingUtilities.invokeAndWait(() -> {
      final JTabbedPane tabs = new JTabbedPane();
      tabs.addTab("Validation", tab);
      saved.set(FragpipeCacheUtils.translateValuesFromUi(FragpipeCacheUtils.tabPaneToMap(tabs, false)));
    });
    return saved.get();
  }

  private static JButton chooseMods(Container root) {
    return (JButton) PanelTestSupport.descendants(root).stream()
        .filter(c -> c instanceof JButton && ModTagButton.TEXT.equals(((JButton) c).getText()))
        .findFirst().orElseThrow();
  }

  @Test
  public void theRowIsSavedUnderItsKeysWithItsDefaults() throws Exception {
    final JPanel tab = tab();
    final Map<String, String> saved = saved(tab);
    Assert.assertEquals("none", saved.get(GroupFdr.KEY));
    Assert.assertEquals("", saved.get(GroupFdr.KEY_COMMON_MODS));
    Assert.assertEquals(Setting.NONE, panel(tab).getGroupFdr());
    Assert.assertNull("Choose mods... saves nothing", chooseMods(tab).getName());
  }

  /** A workflow's row loads into the combo box and the field, reaches the command, and saves back. */
  @Test
  public void aWorkflowsRowLoadsAndSavesBack() throws Exception {
    final JPanel tab = tab();
    final Map<String, String> workflow = Map.of(GroupFdr.KEY, "mods", GroupFdr.KEY_COMMON_MODS,
        "M:15.9949,n:42.0106");
    PanelTestSupport.settle(() -> SwingUtils.valuesSet(tab,
        FragpipeCacheUtils.translateValuesToUi(new HashMap<>(workflow))));
    Assert.assertEquals("Modifications", PanelTestSupport.combo(tab, GroupFdr.NAME).getSelectedItem());
    Assert.assertEquals(new Setting(Mode.MODIFICATIONS, "M:15.9949,n:42.0106"), panel(tab).getGroupFdr());
    final Map<String, String> saved = saved(tab);
    workflow.forEach((key, value) -> Assert.assertEquals(key, value, saved.get(key)));
  }

  /** The Common modifications are set in the dialog, not typed. */
  @Test
  public void theCommonModificationsAreReadOnly() throws Exception {
    Assert.assertFalse(PanelTestSupport.text(tab(), GroupFdr.NAME_COMMON_MODS).isEditable());
  }

  /** Choose mods... and the field show only for Modifications; hidden, they take no room. */
  @Test
  public void chooseModsShowsOnlyForModifications() throws Exception {
    final JPanel tab = tab();
    final JButton button = chooseMods(tab);
    final Component field = PanelTestSupport.find(tab, GroupFdr.NAME_COMMON_MODS);
    Assert.assertFalse(button.isVisible());
    Assert.assertFalse(field.isVisible());
    Assert.assertTrue(PanelTestSupport.find(tab, GroupFdr.NAME).isVisible());

    for (Mode mode : Mode.values()) {
      PanelTestSupport.settle(() -> PanelTestSupport.combo(tab, GroupFdr.NAME).setSelectedItem(mode.label));
      final boolean mods = mode == Mode.MODIFICATIONS;
      Assert.assertEquals(mode.label, mods, button.isVisible());
      Assert.assertEquals(mode.label, mods, field.isVisible());
      Assert.assertTrue(mode.label, button.isEnabled());
      Assert.assertEquals(mode, panel(tab).getGroupFdr().mode());
    }
  }

  /** A hidden field still saves its list, so that a workflow keeps it while another mode is chosen. */
  @Test
  public void theHiddenFieldStillSavesItsList() throws Exception {
    final JPanel tab = tab();
    PanelTestSupport.settle(() -> SwingUtils.valuesSet(tab, FragpipeCacheUtils.translateValuesToUi(
        new HashMap<>(Map.of(GroupFdr.KEY, "pe", GroupFdr.KEY_COMMON_MODS, "M:15.9949")))));
    Assert.assertFalse(chooseMods(tab).isVisible());
    final Map<String, String> saved = saved(tab);
    Assert.assertEquals("pe", saved.get(GroupFdr.KEY));
    Assert.assertEquals("M:15.9949", saved.get(GroupFdr.KEY_COMMON_MODS));
  }

  /** Unchecking FDR filter and report greys out the row; checking it again greys out only what the mode does not use. */
  @Test
  public void theRunCheckBoxGreysOutTheRow() throws Exception {
    final JPanel tab = tab();
    PanelTestSupport.settle(() -> PanelTestSupport.combo(tab, GroupFdr.NAME).setSelectedItem(Mode.MODIFICATIONS.label));
    PanelTestSupport.settle(() -> ((AbstractButton) PanelTestSupport.find(tab, "run-report")).doClick());
    Assert.assertFalse(PanelTestSupport.isEnabled(tab, GroupFdr.NAME));
    Assert.assertFalse(chooseMods(tab).isEnabled());
    PanelTestSupport.settle(() -> ((AbstractButton) PanelTestSupport.find(tab, "run-report")).doClick());
    Assert.assertTrue(PanelTestSupport.isEnabled(tab, GroupFdr.NAME));
    Assert.assertTrue(chooseMods(tab).isEnabled());
  }

  private static final String METHOD = "filter-method";
  private static final String PROT_FDR = "prot-fdr";
  private static final String DONT_USE_PROTXML = "dont-use-prot-proph-file";

  private static void chooseGroupFdr(JPanel tab, Mode mode) throws Exception {
    PanelTestSupport.settle(() -> PanelTestSupport.combo(tab, GroupFdr.NAME).setSelectedItem(mode.label));
  }

  private static void chooseMethod(JPanel tab, Method method) throws Exception {
    PanelTestSupport.settle(() -> PanelTestSupport.combo(tab, METHOD).setSelectedItem(method.label));
  }

  /**
   * The group FDR filters with the Sequential method only: choosing any mode but None sets the method to Sequential and
   * greys it out, with its label; None gives it back, still Sequential. The protein FDR, fixed at 0.01 under 2D, is
   * editable again at 0.01.
   */
  @Test
  public void aGroupFdrSetsTheMethodToSequentialAndGreysItOut() throws Exception {
    for (Mode mode : List.of(Mode.ENZYMATIC_TERMINI, Mode.PROTEIN_EVIDENCE, Mode.MODIFICATIONS)) {
      final JPanel tab = tab();
      final JLabel label = PanelTestSupport.labelFor(tab, METHOD);
      chooseMethod(tab, Method.TWO_D);
      Assert.assertTrue(mode.label, PanelTestSupport.isEnabled(tab, METHOD));

      chooseGroupFdr(tab, mode);
      Assert.assertEquals(mode.label, Method.SEQUENTIAL, panel(tab).getMethod());
      Assert.assertEquals(mode.label, "Sequential", saved(tab).get("phi-report.filter-method"));
      Assert.assertFalse(mode.label, PanelTestSupport.isEnabled(tab, METHOD));
      Assert.assertFalse(mode.label, label.isEnabled());
      Assert.assertTrue(mode.label, PanelTestSupport.isEnabled(tab, "picked-fdr"));
      Assert.assertTrue(mode.label, PanelTestSupport.isEnabled(tab, PROT_FDR));
      Assert.assertEquals(mode.label, "0.01", saved(tab).get("phi-report.prot-fdr"));

      chooseGroupFdr(tab, Mode.NONE);
      Assert.assertEquals(mode.label, Method.SEQUENTIAL, panel(tab).getMethod());
      Assert.assertTrue(mode.label, PanelTestSupport.isEnabled(tab, METHOD));
      Assert.assertTrue(mode.label, label.isEnabled());
      chooseMethod(tab, Method.TWO_D);
      Assert.assertEquals(mode.label, Method.TWO_D, panel(tab).getMethod());
    }
  }

  /** Going from one group FDR to another keeps the method Sequential and grey. */
  @Test
  public void anotherGroupFdrKeepsTheMethodGrey() throws Exception {
    final JPanel tab = tab();
    chooseGroupFdr(tab, Mode.PROTEIN_EVIDENCE);
    chooseGroupFdr(tab, Mode.MODIFICATIONS);
    Assert.assertEquals(Method.SEQUENTIAL, panel(tab).getMethod());
    Assert.assertFalse(PanelTestSupport.isEnabled(tab, METHOD));
  }

  /**
   * A 2D workflow with a group FDR loads as Sequential ({@link PhilosopherFilterSettings#fixGroupFdrMethod}), its own
   * protein FDR kept, and the method grey.
   */
  @Test
  public void aTwoDWorkflowWithAGroupFdrLoadsAsSequential() throws Exception {
    final JPanel tab = tab();
    loadAsFragPipeLoads(tab, Map.of("phi-report.filter-method", "2D", GroupFdr.KEY, "mods",
        "phi-report.prot-fdr", "0.05"));
    Assert.assertEquals(Mode.MODIFICATIONS, panel(tab).getGroupFdr().mode());
    Assert.assertEquals(Method.SEQUENTIAL, panel(tab).getMethod());
    Assert.assertEquals("0.05", saved(tab).get("phi-report.prot-fdr"));
    Assert.assertFalse(PanelTestSupport.isEnabled(tab, METHOD));
  }

  /**
   * A 2D workflow without a group FDR loaded over a panel that has one loads as 2D, the method live, whichever of the two
   * keys the load sets first.
   */
  @Test
  public void aTwoDWorkflowLoadedOverAGroupFdrStaysTwoD() throws Exception {
    for (List<String> order : List.of(List.of(METHOD, GroupFdr.NAME), List.of(GroupFdr.NAME, METHOD))) {
      final JPanel tab = tab();
      chooseGroupFdr(tab, Mode.MODIFICATIONS);
      final Map<String, String> ordered = new LinkedHashMap<>();
      for (String name : order) {
        ordered.put(ReportPanel.PREFIX + name, name.equals(METHOD) ? "2D" : Mode.NONE.label);
      }
      PanelTestSupport.settle(() -> SwingUtils.valuesSet(tab, ordered));
      Assert.assertEquals(order.toString(), Method.TWO_D, panel(tab).getMethod());
      Assert.assertEquals(order.toString(), Mode.NONE, panel(tab).getGroupFdr().mode());
      Assert.assertTrue(order.toString(), PanelTestSupport.isEnabled(tab, METHOD));
    }
  }

  /**
   * The method stays grey while either keeps it so: "Do not use ProteinProphet file" or a group FDR, and through
   * unchecking and checking FDR filter and report.
   */
  @Test
  public void theMethodStaysGreyWhileEitherConditionHolds() throws Exception {
    final JPanel tab = tab();
    chooseGroupFdr(tab, Mode.MODIFICATIONS);
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(tab, DONT_USE_PROTXML, true));
    Assert.assertFalse(PanelTestSupport.isEnabled(tab, METHOD));
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(tab, DONT_USE_PROTXML, false));
    Assert.assertFalse("the group FDR keeps it grey", PanelTestSupport.isEnabled(tab, METHOD));

    PanelTestSupport.settle(() -> ((AbstractButton) PanelTestSupport.find(tab, "run-report")).doClick());
    PanelTestSupport.settle(() -> ((AbstractButton) PanelTestSupport.find(tab, "run-report")).doClick());
    Assert.assertTrue(PanelTestSupport.isEnabled(tab, GroupFdr.NAME));
    Assert.assertFalse("checked again, still grey", PanelTestSupport.isEnabled(tab, METHOD));

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(tab, DONT_USE_PROTXML, true));
    chooseGroupFdr(tab, Mode.NONE);
    Assert.assertFalse("the ProteinProphet file keeps it grey", PanelTestSupport.isEnabled(tab, METHOD));
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(tab, DONT_USE_PROTXML, false));
    Assert.assertTrue(PanelTestSupport.isEnabled(tab, METHOD));
  }

  /** Loads {@code settings} into the Validation tab {@code tab} as FragPipe loads a workflow into its tabs. */
  private static void loadAsFragPipeLoads(JPanel tab, Map<String, String> settings) throws Exception {
    PanelTestSupport.settle(() -> {
      final JTabbedPane tabs = new JTabbedPane();
      tabs.addTab("Validation", tab);
      FragpipeCacheUtils.tabsLoad(settings, tabs);
    });
  }

  /** The row sits between the FDR row and the Filter field: the combo box, then the button, then the field. */
  @Test
  public void theRowSitsBetweenTheFdrRowAndTheFilterField() throws Exception {
    final JPanel tab = tab();
    PanelTestSupport.settle(() -> PanelTestSupport.combo(tab, GroupFdr.NAME).setSelectedItem(Mode.MODIFICATIONS.label));
    SwingUtilities.invokeAndWait(() -> {
      for (int pass = 0; pass < 3; pass++) {
        tab.setSize(1200, tab.getPreferredSize().height);
        layOutTree(tab);
      }
    });
    final Component psm = PanelTestSupport.find(tab, "psm-fdr");
    final Component combo = PanelTestSupport.find(tab, GroupFdr.NAME);
    final Component field = PanelTestSupport.find(tab, GroupFdr.NAME_COMMON_MODS);
    final Component filter = PanelTestSupport.find(tab, "filter");
    final JButton button = chooseMods(tab);
    Assert.assertSame(combo.getParent(), filter.getParent());
    Assert.assertTrue(psm.getY() < combo.getY() && combo.getY() < filter.getY());
    Assert.assertTrue(combo.getX() < button.getX() && button.getX() < field.getX());
    Assert.assertEquals("Group FDR", PanelTestSupport.labelFor(tab, GroupFdr.NAME).getText());
  }

  private static void layOutTree(Container c) {
    c.doLayout();
    for (Component child : c.getComponents()) {
      if (child instanceof Container) {
        layOutTree((Container) child);
      }
    }
  }
}
