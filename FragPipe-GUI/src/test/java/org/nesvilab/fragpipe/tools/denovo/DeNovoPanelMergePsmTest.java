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

package org.nesvilab.fragpipe.tools.denovo;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.fragpipe.tools.denovo.DeNovoPanel.KEY_BUILT_IN_MODEL;
import static org.nesvilab.fragpipe.tools.denovo.DeNovoPanel.KEY_FINE_TUNING;
import static org.nesvilab.fragpipe.tools.denovo.DeNovoPanel.KEY_FINE_TUNING_ONLY;
import static org.nesvilab.fragpipe.tools.denovo.DeNovoPanel.KEY_LORA_WEIGHTS;
import static org.nesvilab.fragpipe.tools.denovo.DeNovoPanel.KEY_MERGE_PSM;
import static org.nesvilab.fragpipe.tools.denovo.DeNovoPanel.PREFIX;
import static org.nesvilab.utils.swing.PanelTestSupport.build;
import static org.nesvilab.utils.swing.PanelTestSupport.find;
import static org.nesvilab.utils.swing.PanelTestSupport.isEnabled;
import static org.nesvilab.utils.swing.PanelTestSupport.setSelected;
import static org.nesvilab.utils.swing.PanelTestSupport.settle;

import java.awt.GraphicsEnvironment;
import java.util.LinkedHashMap;
import java.util.Map;
import javax.swing.AbstractButton;
import javax.swing.JPanel;
import org.junit.After;
import org.junit.Assume;
import org.junit.Before;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.cmd.CmdDeNovo.Source;
import org.nesvilab.fragpipe.messages.MessageReportEnablement;
import org.nesvilab.fragpipe.tools.philosopher.ReportPanel;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.JPanelWithEnablement;
import org.nesvilab.utils.swing.UiCheck;

/**
 * "Merge de novo results into psm.tsv" on the FragNovo tab: checked by default, and enabled only
 * while the tab runs, its source predicts, and this run writes psm.tsv. That last one is
 * Philosopher's report on the Validation tab, a control on another tab, which reaches this one on
 * the bus ({@link MessageReportEnablement}) whichever of the two panels is built first.
 */
public class DeNovoPanelMergePsmTest {

  private static final String RUN_REPORT = "run-report";

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  /** No report panel has spoken yet; whatever one built here says is not left for the next test. */
  @Before
  @After
  public void forgetTheReport() {
    Bus.removeStickyEvent(MessageReportEnablement.class);
  }

  @Test
  public void theMergeIsCheckedByDefaultAndSavedUnderItsKey() throws Exception {
    final DeNovoPanel panel = build(DeNovoPanel::new);
    final AbstractButton merge = (AbstractButton) find(panel, KEY_MERGE_PSM);
    assertEquals(PREFIX + KEY_MERGE_PSM, merge.getName());
    assertTrue(merge.isSelected());
    assertEquals("true", SwingUtils.valuesGet(panel, null).get(PREFIX + KEY_MERGE_PSM));
  }

  @Test
  public void everySourceThatPredictsMergesAndFineTuningOnlyDoesNot() throws Exception {
    final DeNovoPanel panel = build(DeNovoPanel::new);
    for (Map.Entry<String, Source> e : sources().entrySet()) {
      settle(() -> SwingUtils.valuesSet(panel, workflow(e.getKey())));
      final boolean predicts = e.getValue() != Source.FINE_TUNE_ONLY;
      assertEquals(e.getKey(), e.getValue(), panel.getSource());
      assertEquals(e.getKey(), predicts, isEnabled(panel, KEY_MERGE_PSM));
      assertEquals(e.getKey(), predicts, panel.isMergePsm());
    }
  }

  @Test
  public void nothingMergesWhileFragNovoIsOffOrTheBoxIsUnchecked() throws Exception {
    final DeNovoPanel panel = build(DeNovoPanel::new);
    final Map<String, String> workflow = workflow(KEY_BUILT_IN_MODEL);
    workflow.put(PREFIX + "run-fragnovo", "false");
    settle(() -> SwingUtils.valuesSet(panel, workflow));
    assertFalse(isEnabled(panel, KEY_MERGE_PSM));
    assertFalse(panel.isMergePsm());

    workflow.put(PREFIX + "run-fragnovo", "true");
    workflow.put(PREFIX + KEY_MERGE_PSM, "false");
    settle(() -> SwingUtils.valuesSet(panel, workflow));
    assertTrue(isEnabled(panel, KEY_MERGE_PSM));
    assertFalse(panel.isMergePsm());
  }

  @Test
  public void theMergeFollowsGenerateReportsBuiltBeforeTheTab() throws Exception {
    final ReportPanel report = build(() -> onValidationTab(new UiCheck("Run validation tools", null, true)));
    settle(() -> setSelected(report, RUN_REPORT, false));
    final DeNovoPanel panel = build(DeNovoPanel::new);
    settle(() -> SwingUtils.valuesSet(panel, workflow(KEY_BUILT_IN_MODEL)));
    assertFalse(isEnabled(panel, KEY_MERGE_PSM));
    assertFalse(panel.isMergePsm());

    settle(() -> setSelected(report, RUN_REPORT, true));
    assertTrue(panel.isMergePsm());
  }

  @Test
  public void theMergeFollowsGenerateReportsBuiltAfterTheTab() throws Exception {
    final DeNovoPanel panel = build(DeNovoPanel::new);
    settle(() -> SwingUtils.valuesSet(panel, workflow(KEY_BUILT_IN_MODEL)));
    assertTrue(panel.isMergePsm());

    final ReportPanel report = build(() -> onValidationTab(new UiCheck("Run validation tools", null, true)));
    assertTrue(panel.isMergePsm());
    settle(() -> setSelected(report, RUN_REPORT, false));
    assertFalse(panel.isMergePsm());
    // and a source that predicts again does not bring it back while the report is off
    settle(() -> SwingUtils.valuesSet(panel, workflow(KEY_FINE_TUNING_ONLY)));
    settle(() -> SwingUtils.valuesSet(panel, workflow(KEY_LORA_WEIGHTS)));
    assertFalse(panel.isMergePsm());
  }

  /**
   * Unchecking "Run validation tools" greys out the report panel without unchecking "Generate
   * reports"; that, too, leaves the run without a psm.tsv.
   */
  @Test
  public void theMergeFollowsTheValidationTab() throws Exception {
    final UiCheck runValidation = new UiCheck("Run validation tools", null, true);
    final ReportPanel report = build(() -> onValidationTab(runValidation));
    final DeNovoPanel panel = build(DeNovoPanel::new);
    settle(() -> SwingUtils.valuesSet(panel, workflow(KEY_BUILT_IN_MODEL)));
    assertTrue(panel.isMergePsm());

    settle(() -> runValidation.setSelected(false));
    assertTrue(((AbstractButton) find(report, RUN_REPORT)).isSelected());
    assertFalse(report.isRun());
    assertFalse(panel.isMergePsm());

    settle(() -> runValidation.setSelected(true));
    assertTrue(report.isRun());
    assertTrue(panel.isMergePsm());
  }

  /**
   * A report panel where FragPipe puts it, wired as TabValidation wires it but without its other
   * panels: {@code runValidation} greys out the panel holding it. Without a parent the report panel
   * would grey itself out, since an enablement sweep enables nothing whose parent is not enabled.
   */
  private static ReportPanel onValidationTab(UiCheck runValidation) {
    final JPanelWithEnablement tab = new JPanelWithEnablement();
    final JPanel content = new JPanel();
    final ReportPanel report = new ReportPanel();
    content.add(report);
    tab.add(runValidation);
    tab.add(content);
    SwingUtils.setEnablementUpdater(tab, content, runValidation);
    return report;
  }

  /** A workflow that runs FragNovo with the source named by its key. */
  private static Map<String, String> workflow(String sourceKey) {
    final Map<String, String> workflow = new LinkedHashMap<>();
    workflow.put(PREFIX + "run-fragnovo", "true");
    workflow.put(PREFIX + sourceKey, "true");
    return workflow;
  }

  private static Map<String, Source> sources() {
    final Map<String, Source> sources = new LinkedHashMap<>();
    sources.put(KEY_BUILT_IN_MODEL, Source.BUILT_IN);
    sources.put(KEY_FINE_TUNING, Source.FINE_TUNE_AND_PREDICT);
    sources.put(KEY_FINE_TUNING_ONLY, Source.FINE_TUNE_ONLY);
    sources.put(KEY_LORA_WEIGHTS, Source.LORA_WEIGHTS);
    return sources;
  }
}
