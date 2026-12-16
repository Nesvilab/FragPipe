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
import org.nesvilab.fragpipe.cmd.CmdPhilosopherFilter.Thresholds;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.PanelTestSupport;
import org.nesvilab.utils.swing.UiCombo;
import org.nesvilab.utils.swing.UiSpinnerDouble;

/**
 * The Method and FDR rows of the FDR filter and report panel: the method, the picked protein FDR and the PSM, ion,
 * peptide and protein FDR spinners, their keys and defaults, the protein FDR fixed at 0.01 under 2D, and the method,
 * picked protein FDR and protein FDR greying out while "Do not use ProteinProphet file" is checked.
 */
public class ReportPanelFdrTest {

  private static final String DONT_USE_PROTXML = "dont-use-prot-proph-file";
  private static final String METHOD = "filter-method";
  private static final String PICKED = "picked-fdr";
  private static final String PROT_FDR = "prot-fdr";

  private final List<ReportPanel> built = new ArrayList<>();

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  /** The panels register on the bus and post themselves there; they are taken off again. */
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

  /**
   * A report panel in an enabled parent, as on the Validation tab: without one, an enablement sweep greys it out, as it
   * enables nothing whose parent is not enabled.
   */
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

  /** The report panel in {@code tab}. */
  private static ReportPanel panel(JPanel tab) {
    return (ReportPanel) tab.getComponent(0);
  }

  /** What a workflow saves of the panel, translated as a save translates it (ui.translations). */
  private static Map<String, String> saved(JPanel tab) throws Exception {
    final AtomicReference<Map<String, String>> saved = new AtomicReference<>();
    SwingUtilities.invokeAndWait(() -> {
      final JTabbedPane tabs = new JTabbedPane();
      tabs.addTab("Validation", tab);
      saved.set(FragpipeCacheUtils.translateValuesFromUi(FragpipeCacheUtils.tabPaneToMap(tabs, false)));
    });
    return saved.get();
  }

  /**
   * Each threshold starts at 0.01, which a workflow without its key loads; the method at Sequential, and the picked
   * protein FDR unchecked.
   */
  @Test
  public void theMethodPickedAndThresholdsAreSavedUnderTheirKeysWithTheirDefaults() throws Exception {
    final JPanel tab = tab();
    final Map<String, String> saved = saved(tab);
    Assert.assertEquals("0.01", saved.get("phi-report.psm-fdr"));
    Assert.assertEquals("0.01", saved.get("phi-report.ion-fdr"));
    Assert.assertEquals("0.01", saved.get("phi-report.pep-fdr"));
    Assert.assertEquals("0.01", saved.get("phi-report.prot-fdr"));
    Assert.assertEquals("Sequential", saved.get("phi-report.filter-method"));
    Assert.assertEquals("false", saved.get("phi-report.picked-fdr"));
    Assert.assertEquals("", saved.get("phi-report.filter"));
    Assert.assertEquals(Method.SEQUENTIAL, panel(tab).getMethod());
    Assert.assertFalse(panel(tab).isPickedFdr());
    Assert.assertEquals(List.of("Sequential", "2D"), items(tab));
  }

  /** A workflow's picked protein FDR loads into the check box, reaches the command, and saves back. */
  @Test
  public void aWorkflowsPickedProteinFdrLoadsAndSavesBack() throws Exception {
    final JPanel tab = tab();
    PanelTestSupport.settle(() -> SwingUtils.valuesSet(tab,
        FragpipeCacheUtils.translateValuesToUi(new HashMap<>(Map.of("phi-report.picked-fdr", "true")))));
    Assert.assertTrue(panel(tab).isPickedFdr());
    Assert.assertEquals("true", saved(tab).get("phi-report.picked-fdr"));
    Assert.assertEquals("Picked protein FDR",
        ((javax.swing.AbstractButton) PanelTestSupport.find(tab, PICKED)).getText());
  }

  /** The method's items, as the Method row shows them. */
  private static List<String> items(JPanel tab) {
    final UiCombo combo = (UiCombo) PanelTestSupport.find(tab, METHOD);
    final List<String> items = new ArrayList<>();
    for (int i = 0; i < combo.getItemCount(); i++) {
      items.add(combo.getItemAt(i));
    }
    return items;
  }

  /** Picks {@code method} in the Method row, as a user does. */
  private static void choose(JPanel tab, Method method) throws Exception {
    PanelTestSupport.settle(() -> ((UiCombo) PanelTestSupport.find(tab, METHOD)).setSelectedItem(method.label));
  }

  private static void setProtFdr(JPanel tab, double value) throws Exception {
    PanelTestSupport.settle(() -> ((UiSpinnerDouble) PanelTestSupport.find(tab, PROT_FDR)).setValue(value));
  }

  /**
   * Choosing 2D sets the protein FDR to 0.01 and greys it out; going back to Sequential makes it editable again, still
   * at 0.01.
   */
  @Test
  public void twoDFixesTheProteinFdrAt001() throws Exception {
    final JPanel tab = tab();
    final JLabel label = PanelTestSupport.labelFor(tab, PROT_FDR);
    setProtFdr(tab, 0.05);
    Assert.assertEquals("0.05", saved(tab).get("phi-report.prot-fdr"));

    choose(tab, Method.TWO_D);
    Assert.assertEquals(Method.TWO_D, panel(tab).getMethod());
    Assert.assertEquals("2D", saved(tab).get("phi-report.filter-method"));
    Assert.assertEquals("0.01", saved(tab).get("phi-report.prot-fdr"));
    Assert.assertEquals(0.01, panel(tab).getFdrThresholds().prot(), 0);
    Assert.assertFalse(PanelTestSupport.isEnabled(tab, PROT_FDR));
    Assert.assertFalse(label.isEnabled());
    Assert.assertTrue("the method stays live", PanelTestSupport.isEnabled(tab, METHOD));

    choose(tab, Method.SEQUENTIAL);
    Assert.assertTrue(PanelTestSupport.isEnabled(tab, PROT_FDR));
    Assert.assertTrue(label.isEnabled());
    Assert.assertEquals("0.01", saved(tab).get("phi-report.prot-fdr"));
    setProtFdr(tab, 0.05);
    Assert.assertEquals("0.05", saved(tab).get("phi-report.prot-fdr"));
  }

  /**
   * A 2D workflow loads at protein FDR 0.01, as settings whose method is 2D load with it
   * ({@link PhilosopherFilterSettings#fixTwoDProtFdr}), whichever of the two keys the load sets first.
   */
  @Test
  public void aTwoDWorkflowLoadsAtProteinFdr001() throws Exception {
    final JPanel tab = tab();
    setProtFdr(tab, 0.05);
    loadAsFragPipeLoads(tab, Map.of("phi-report.filter-method", "2D", "phi-report.prot-fdr", "0.05"));
    Assert.assertEquals(Method.TWO_D, panel(tab).getMethod());
    Assert.assertEquals("0.01", saved(tab).get("phi-report.prot-fdr"));
    Assert.assertFalse(PanelTestSupport.isEnabled(tab, PROT_FDR));

    for (List<String> order : List.of(List.of(METHOD, PROT_FDR), List.of(PROT_FDR, METHOD))) {
      final JPanel loaded = tab();
      setProtFdr(loaded, 0.05);
      load(loaded, order, Map.of(METHOD, "2D", PROT_FDR, "0.01"));
      Assert.assertEquals(order.toString(), "0.01", saved(loaded).get("phi-report.prot-fdr"));
    }
  }

  /**
   * A Sequential workflow loaded while the panel is in 2D keeps its protein FDR, whichever of the two keys the load sets
   * first: a protein FDR set while the panel still shows 2D is not set to 0.01.
   */
  @Test
  public void aSequentialWorkflowLoadedOverTwoDKeepsItsProteinFdr() throws Exception {
    for (List<String> order : List.of(List.of(METHOD, PROT_FDR), List.of(PROT_FDR, METHOD))) {
      final JPanel tab = tab();
      choose(tab, Method.TWO_D);
      load(tab, order, Map.of(METHOD, "Sequential", PROT_FDR, "1"));
      Assert.assertEquals(order.toString(), Method.SEQUENTIAL, panel(tab).getMethod());
      Assert.assertEquals(order.toString(), "1", saved(tab).get("phi-report.prot-fdr"));
      Assert.assertEquals(order.toString(), 1, panel(tab).getFdrThresholds().prot(), 0);
      Assert.assertTrue(order.toString(), PanelTestSupport.isEnabled(tab, PROT_FDR));
    }
    final JPanel tab = tab();
    choose(tab, Method.TWO_D);
    loadAsFragPipeLoads(tab, Map.of("phi-report.filter-method", "Sequential", "phi-report.prot-fdr", "1"));
    Assert.assertEquals("1", saved(tab).get("phi-report.prot-fdr"));
  }

  /** Loads {@code settings} into the Validation tab {@code tab} as FragPipe loads a workflow into its tabs. */
  private static void loadAsFragPipeLoads(JPanel tab, Map<String, String> settings) throws Exception {
    PanelTestSupport.settle(() -> {
      final JTabbedPane tabs = new JTabbedPane();
      tabs.addTab("Validation", tab);
      FragpipeCacheUtils.tabsLoad(settings, tabs);
    });
  }

  /** Loads {@code values}, keyed by component name without the panel's prefix, in the order of {@code names}. */
  private static void load(JPanel tab, List<String> names, Map<String, String> values) throws Exception {
    final Map<String, String> ordered = new LinkedHashMap<>();
    for (String name : names) {
      ordered.put("phi-report." + name, values.get(name));
    }
    PanelTestSupport.settle(() -> SwingUtils.valuesSet(tab, ordered));
  }

  /** A workflow's thresholds load into the spinners, reach the command, and save back. */
  @Test
  public void aWorkflowsThresholdsLoadAndSaveBack() throws Exception {
    final JPanel tab = tab();
    final Map<String, String> workflow = Map.of("phi-report.psm-fdr", "0.02", "phi-report.ion-fdr", "0.03",
        "phi-report.pep-fdr", "0.04", "phi-report.prot-fdr", "0.05");
    PanelTestSupport.settle(() -> SwingUtils.valuesSet(tab,
        FragpipeCacheUtils.translateValuesToUi(new HashMap<>(workflow))));
    Assert.assertEquals(new Thresholds(0.02, 0.03, 0.04, 0.05), panel(tab).getFdrThresholds());
    final Map<String, String> saved = saved(tab);
    workflow.forEach((key, value) -> Assert.assertEquals(key, value, saved.get(key)));
  }

  /**
   * The command gets each threshold as the panel shows and saves it, 3 decimals: not the floating point noise that
   * stepping leaves in the model, nor the extra decimals of a typed value.
   */
  @Test
  public void theCommandGetsTheThresholdsAsShownAndSaved() throws Exception {
    final JPanel tab = tab();
    final UiSpinnerDouble psm = (UiSpinnerDouble) PanelTestSupport.find(tab, "psm-fdr");
    final UiSpinnerDouble pep = (UiSpinnerDouble) PanelTestSupport.find(tab, "pep-fdr");
    final AtomicReference<Object> stepped = new AtomicReference<>();
    PanelTestSupport.settle(() -> {
      for (int i = 0; i < 5; i++) {
        psm.setValue(psm.getNextValue());
      }
      stepped.set(psm.getValue());
      pep.setValue(0.0016);
    });
    Assert.assertNotEquals("stepping leaves noise in the model", 0.06, (Double) stepped.get(), 0);
    Assert.assertEquals(0.06, panel(tab).getFdrThresholds().psm(), 0);
    Assert.assertEquals(0.002, panel(tab).getFdrThresholds().pep(), 0);
    final Map<String, String> saved = saved(tab);
    Assert.assertEquals("0.06", saved.get("phi-report.psm-fdr"));
    Assert.assertEquals("0.002", saved.get("phi-report.pep-fdr"));
  }

  @Test
  public void eachSpinnerHasItsLabel() throws Exception {
    final JPanel tab = tab();
    final Map<String, String> labels = Map.of(METHOD, "Method", "psm-fdr", "PSM", "ion-fdr", "Ion", "pep-fdr",
        "Peptide", PROT_FDR, "Protein");
    labels.forEach((name, text) -> {
      final JLabel label = PanelTestSupport.labelFor(tab, name);
      Assert.assertEquals(name, text, label.getText());
      Assert.assertTrue(name + " is laid out", label.getParent() != null);
    });
  }

  /** The method sits above the thresholds, and they above the Filter field, in Philosopher's order. */
  @Test
  public void theMethodAndThresholdsSitAboveTheFilterFieldInOrder() throws Exception {
    final JPanel tab = tab();
    SwingUtilities.invokeAndWait(() -> {
      // passes, as a wrapped row can ask for a new height once laid out
      for (int pass = 0; pass < 3; pass++) {
        tab.setSize(1200, tab.getPreferredSize().height);
        layOutTree(tab);
      }
    });
    final Component psm = PanelTestSupport.find(tab, "psm-fdr");
    final Component ion = PanelTestSupport.find(tab, "ion-fdr");
    final Component pep = PanelTestSupport.find(tab, "pep-fdr");
    final Component prot = PanelTestSupport.find(tab, PROT_FDR);
    final Component filter = PanelTestSupport.find(tab, "filter");
    final Component method = PanelTestSupport.find(tab, METHOD);
    final Component picked = PanelTestSupport.find(tab, PICKED);
    Assert.assertSame(psm.getParent(), filter.getParent());
    Assert.assertSame(method.getParent(), filter.getParent());
    Assert.assertSame(picked.getParent(), filter.getParent());
    Assert.assertTrue(method.getY() < psm.getY());
    Assert.assertEquals("the check box sits on the Method row", method.getY(), picked.getY());
    Assert.assertTrue("after the dropdown", method.getX() + method.getWidth() <= picked.getX());
    Assert.assertTrue(psm.getY() < filter.getY());
    Assert.assertTrue(psm.getX() < ion.getX() && ion.getX() < pep.getX() && pep.getX() < prot.getX());
    Assert.assertEquals(psm.getY(), prot.getY());
  }

  private static void layOutTree(Container c) {
    c.doLayout();
    for (Component child : c.getComponents()) {
      if (child instanceof Container) {
        layOutTree((Container) child);
      }
    }
  }

  @Test
  public void theProteinFdrGreysOutWithoutTheProteinProphetFile() throws Exception {
    final JPanel tab = tab();
    final JLabel label = PanelTestSupport.labelFor(tab, PROT_FDR);
    // a value other than the default, so that a reset to the default would show
    PanelTestSupport.settle(() -> SwingUtils.valuesSet(tab, new HashMap<>(Map.of("phi-report.prot-fdr", "0.05"))));
    Assert.assertTrue(PanelTestSupport.isEnabled(tab, PROT_FDR));
    Assert.assertTrue(label.isEnabled());

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(tab, DONT_USE_PROTXML, true));
    Assert.assertFalse(PanelTestSupport.isEnabled(tab, PROT_FDR));
    Assert.assertFalse(label.isEnabled());
    Assert.assertTrue("the other thresholds stay live", PanelTestSupport.isEnabled(tab, "psm-fdr"));
    Assert.assertEquals("it keeps its value", "0.05", saved(tab).get("phi-report.prot-fdr"));

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(tab, DONT_USE_PROTXML, false));
    Assert.assertTrue(PanelTestSupport.isEnabled(tab, PROT_FDR));
    Assert.assertTrue(label.isEnabled());
  }

  /**
   * Without the ProteinProphet file there is no protein list, so the method and the picked protein FDR grey out too,
   * keeping their choice; checked again, the protein FDR stays grey under 2D.
   */
  @Test
  public void theMethodAndPickedGreyOutWithoutTheProteinProphetFile() throws Exception {
    final JPanel tab = tab();
    final JLabel label = PanelTestSupport.labelFor(tab, METHOD);
    choose(tab, Method.TWO_D);
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(tab, PICKED, true));
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(tab, DONT_USE_PROTXML, true));
    Assert.assertFalse(PanelTestSupport.isEnabled(tab, METHOD));
    Assert.assertFalse(label.isEnabled());
    Assert.assertFalse(PanelTestSupport.isEnabled(tab, PICKED));
    Assert.assertEquals("it keeps its choice", "2D", saved(tab).get("phi-report.filter-method"));
    Assert.assertEquals("it keeps its choice", "true", saved(tab).get("phi-report.picked-fdr"));

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(tab, DONT_USE_PROTXML, false));
    Assert.assertTrue(PanelTestSupport.isEnabled(tab, METHOD));
    Assert.assertTrue(label.isEnabled());
    Assert.assertTrue(PanelTestSupport.isEnabled(tab, PICKED));
    Assert.assertFalse(PanelTestSupport.isEnabled(tab, PROT_FDR));
  }

  /**
   * Unchecking FDR filter and report greys out every threshold, the method and the picked protein FDR, and checking it
   * again leaves those of the protein list grey.
   */
  @Test
  public void theRunCheckBoxGreysOutTheThresholds() throws Exception {
    final JPanel tab = tab();
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(tab, DONT_USE_PROTXML, true));
    PanelTestSupport.settle(() -> ((javax.swing.AbstractButton) PanelTestSupport.find(tab, "run-report")).doClick());
    for (String name : List.of(METHOD, PICKED, "psm-fdr", "ion-fdr", "pep-fdr", PROT_FDR)) {
      Assert.assertFalse(name, PanelTestSupport.isEnabled(tab, name));
    }
    PanelTestSupport.settle(() -> ((javax.swing.AbstractButton) PanelTestSupport.find(tab, "run-report")).doClick());
    for (String name : List.of("psm-fdr", "ion-fdr", "pep-fdr")) {
      Assert.assertTrue(name, PanelTestSupport.isEnabled(tab, name));
    }
    Assert.assertFalse(PanelTestSupport.isEnabled(tab, METHOD));
    Assert.assertFalse(PanelTestSupport.isEnabled(tab, PICKED));
    Assert.assertFalse(PanelTestSupport.isEnabled(tab, PROT_FDR));
  }

  /** Under 2D, checking FDR filter and report again leaves the protein FDR grey, and the method and picked live. */
  @Test
  public void theRunCheckBoxLeavesTheProteinFdrGreyUnderTwoD() throws Exception {
    final JPanel tab = tab();
    choose(tab, Method.TWO_D);
    PanelTestSupport.settle(() -> ((javax.swing.AbstractButton) PanelTestSupport.find(tab, "run-report")).doClick());
    Assert.assertFalse(PanelTestSupport.isEnabled(tab, METHOD));
    Assert.assertFalse(PanelTestSupport.isEnabled(tab, PICKED));
    PanelTestSupport.settle(() -> ((javax.swing.AbstractButton) PanelTestSupport.find(tab, "run-report")).doClick());
    Assert.assertTrue(PanelTestSupport.isEnabled(tab, METHOD));
    Assert.assertTrue(PanelTestSupport.isEnabled(tab, PICKED));
    Assert.assertTrue(PanelTestSupport.isEnabled(tab, "psm-fdr"));
    Assert.assertFalse(PanelTestSupport.isEnabled(tab, PROT_FDR));
  }
}
