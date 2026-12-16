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

package org.nesvilab.fragpipe.tools;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.fragpipe.Edition.COMMERCIAL_LICENSE;
import static org.nesvilab.utils.swing.PanelTestSupport.build;
import static org.nesvilab.utils.swing.PanelTestSupport.combo;
import static org.nesvilab.utils.swing.PanelTestSupport.isEnabled;
import static org.nesvilab.utils.swing.PanelTestSupport.labelFor;
import static org.nesvilab.utils.swing.PanelTestSupport.setSelected;
import static org.nesvilab.utils.swing.PanelTestSupport.settle;

import java.awt.Component;
import java.awt.Container;
import java.awt.GraphicsEnvironment;
import javax.swing.AbstractButton;
import javax.swing.ButtonGroup;
import javax.swing.JComboBox;
import javax.swing.JList;
import javax.swing.JPanel;
import javax.swing.JRadioButton;
import javax.swing.JTextField;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Rule;
import org.junit.Test;
import org.nesvilab.fragpipe.messages.NoteConfigFragCast;
import org.nesvilab.fragpipe.messages.NoteConfigFragDia;
import org.nesvilab.fragpipe.messages.NoteConfigPredictionBackend;
import org.nesvilab.fragpipe.messages.NoteConfigStatics;
import org.nesvilab.fragpipe.tools.fragdia.FragDiaPanel;
import org.nesvilab.fragpipe.tools.msbooster.MSBoosterPanel;
import org.nesvilab.fragpipe.tools.transferlearning.PredSpecLibPanel;
import org.nesvilab.fragpipe.tools.transferlearning.TransferLearningPanel;
import org.nesvilab.utils.swing.JPanelWithEnablement;
import org.nesvilab.utils.swing.UiCheck;
import org.nesvilab.utils.swing.UiCombo;

/**
 * The controls of FragDIA and FragCast grey out where the engine cannot be used. The run
 * control of a step stays live while it is on, so that a step a workflow turned on can be turned off
 * (the run is refused while it is on), and greys out once it is off. The notes are handed to each
 * panel directly rather than posted, so no panel another test built is greyed out.
 */
public class EngineGateTest {

  private static final String PATH = "/tools/engine";
  private static final String NA = "N/A";
  private static final String PROBLEM = "The FragCast license is not valid: No license file found.";

  @Rule
  public final NoteConfigStatics statics = new NoteConfigStatics();

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  @Test
  public void aStepThatIsOffGreysOutAndCannotBeTurnedOn() throws Exception {
    final Step step = build(Step::new);
    settle(() -> step.gate.setProblem(PROBLEM));

    assertFalse(step.body.isEnabled());
    assertFalse(step.field.isEnabled());
    assertFalse("an unusable step cannot be turned on", step.run.isEnabled());
    assertEquals("<html>Unavailable: " + PROBLEM, step.run.getToolTipText());
  }

  @Test
  public void aStepThatIsOnStaysLiveToBeTurnedOff() throws Exception {
    final Step step = build(Step::new);
    settle(() -> step.run.setSelected(true));
    settle(() -> step.gate.setProblem(PROBLEM));

    assertFalse(step.field.isEnabled());
    assertTrue("a step that is on can be turned off", step.run.isEnabled());

    settle(() -> step.run.setSelected(false));
    assertFalse("and greys out once it is off", step.run.isEnabled());
  }

  @Test
  public void aUsableEngineGivesTheControlsBack() throws Exception {
    final Step step = build(Step::new);
    settle(() -> step.gate.setProblem(PROBLEM));
    settle(() -> step.gate.setProblem(null));

    assertTrue(step.field.isEnabled());
    assertTrue(step.run.isEnabled());
    assertEquals("Run the step", step.run.getToolTipText());
  }

  @Test
  public void aProblemIsEscapedInTheTooltip() {
    assertEquals("<html>Unavailable: No FragDIA was found at &lt;tools&gt;/a&amp;b.",
        EngineGate.unavailableTooltip("No FragDIA was found at <tools>/a&b."));
  }

  /**
   * FragDIA's settings grey out; its radio stays live while selected, so DIA-NN can be picked instead. "Reuse existing
   * precursor.parquet", beside the radio on the card's title row and so outside the settings the gate greys out, greys
   * out with them, and with the radio cleared.
   */
  @Test
  public void fragDiaGreysOutButForItsRadioWhileSelected() throws Exception {
    final ButtonGroup group = new ButtonGroup();
    final JRadioButton diann = new JRadioButton();
    final FragDiaPanel panel = build(() -> {
      group.add(diann);
      return new FragDiaPanel(group);
    });
    assertTrue(isEnabled(panel, "precursor-tol"));
    assertTrue(isEnabled(panel, "skip-quant"));

    settle(() -> panel.on(new NoteConfigFragDia(PATH, NA, NA, NA, NA, NA, false, null, null)));
    assertFalse(isEnabled(panel, "precursor-tol"));
    assertFalse("the reuse box greys out with the settings", isEnabled(panel, "skip-quant"));
    assertTrue("FragDIA is the selected engine", isEnabled(panel, "run-fragdia"));

    settle(() -> diann.setSelected(true));
    assertFalse("FragDIA cannot be selected again", isEnabled(panel, "run-fragdia"));

    settle(() -> panel.on(new NoteConfigFragDia(PATH, "0.2.0", COMMERCIAL_LICENSE, NA, NA, NA, true, null, null)));
    assertTrue(isEnabled(panel, "run-fragdia"));
    assertFalse("the reuse box follows the radio, cleared", isEnabled(panel, "skip-quant"));

    settle(() -> setSelected(panel, "run-fragdia", true));
    assertTrue("and comes back with it", isEnabled(panel, "skip-quant"));
    assertTrue(isEnabled(panel, "precursor-tol"));
  }

  /** Transfer learning and library prediction grey out only when FragCast would run them. */
  @Test
  public void localTransferLearningAndPredictionGreyOutButNotOnAServer() throws Exception {
    final TransferLearningPanel tl = build(TransferLearningPanel::new);
    final PredSpecLibPanel psl = build(PredSpecLibPanel::new);
    settle(() -> setSelected(tl, "run-transfer-learning", true));
    settle(() -> setSelected(psl, "run-pred-spec-lib", true));
    final NoteConfigFragCast unusable = new NoteConfigFragCast(PATH, NA, NA, NA, NA, NA, false, null, null);

    settle(() -> {
      tl.on(new NoteConfigPredictionBackend(true));
      tl.on(unusable);
      psl.on(new NoteConfigPredictionBackend(true));
      psl.on(unusable);
    });
    assertFalse(isEnabled(tl, "spectral-library-path"));
    assertFalse(isEnabled(psl, "min-charge"));
    assertTrue(isEnabled(tl, "run-transfer-learning"));

    settle(() -> {
      tl.on(new NoteConfigPredictionBackend(false));
      psl.on(new NoteConfigPredictionBackend(false));
    });
    assertTrue("a prediction server runs it instead", isEnabled(tl, "spectral-library-path"));
    assertTrue(isEnabled(psl, "min-charge"));
  }

  /**
   * The Cmd line opts of both panels are handed only to FragCast on this computer, so they grey out,
   * label and all, while a prediction server is selected, which is handed the rest of the panels, and
   * come back for FragCast. Neither the run checkbox's sweep nor the FragCast gate's, which gives
   * the panel back on a server, gives them back while a server is selected.
   */
  @Test
  public void cmdLineOptsGreyOutOnAServerOnly() throws Exception {
    final TransferLearningPanel tl = build(TransferLearningPanel::new);
    final PredSpecLibPanel psl = build(PredSpecLibPanel::new);
    settle(() -> {
      setSelected(tl, "run-transfer-learning", true);
      setSelected(psl, "run-pred-spec-lib", true);
    });
    settle(() -> {
      tl.on(new NoteConfigPredictionBackend(true));
      tl.on(usableFragCast());
      psl.on(new NoteConfigPredictionBackend(true));
      psl.on(usableFragCast());
    });
    assertCmdOptsEnabled(true, tl, psl);

    settle(() -> {
      tl.on(new NoteConfigPredictionBackend(false));
      psl.on(new NoteConfigPredictionBackend(false));
    });
    assertCmdOptsEnabled(false, tl, psl);
    assertTrue("the server is handed the rest", isEnabled(tl, "spectral-library-path"));
    assertTrue(isEnabled(psl, "model-path"));

    settle(() -> {
      setSelected(tl, "run-transfer-learning", false);
      setSelected(psl, "run-pred-spec-lib", false);
    });
    settle(() -> {
      setSelected(tl, "run-transfer-learning", true);
      setSelected(psl, "run-pred-spec-lib", true);
    });
    assertCmdOptsEnabled(false, tl, psl);
    assertTrue(isEnabled(tl, "spectral-library-path"));

    final NoteConfigFragCast unusable = new NoteConfigFragCast(PATH, NA, NA, NA, NA, NA, false, null, null);
    settle(() -> {
      tl.on(unusable);
      psl.on(unusable);
    });
    assertCmdOptsEnabled(false, tl, psl);
    assertTrue("nothing is greyed for FragCast on a server", isEnabled(tl, "spectral-library-path"));
    assertTrue(isEnabled(psl, "model-path"));

    settle(() -> {
      tl.on(usableFragCast());
      tl.on(new NoteConfigPredictionBackend(true));
      psl.on(usableFragCast());
      psl.on(new NoteConfigPredictionBackend(true));
    });
    assertCmdOptsEnabled(true, tl, psl);
  }

  /** A FragCast that can be used: built anew each time, as a note keeps its state in static fields. */
  private static NoteConfigFragCast usableFragCast() {
    return new NoteConfigFragCast(PATH, "0.3.0", COMMERCIAL_LICENSE, NA, NA, NA, true, null, null);
  }

  private static void assertCmdOptsEnabled(boolean enabled, Container... panels) {
    for (Container panel : panels) {
      final String name = panel.getClass().getSimpleName();
      assertEquals(name, enabled, isEnabled(panel, "cmd-opts"));
      assertEquals(name + " label", enabled, labelFor(panel, "cmd-opts").isEnabled());
    }
  }

  /**
   * MSBooster's FragCast and Custom entries grey out and cannot be picked by hand, Koina stays, and a
   * load still selects any entry. The Custom model box greys out with FragCast.
   */
  @Test
  public void msBoosterKeepsOnlyKoinaWhenFragCastCannotBeUsed() throws Exception {
    final MSBoosterPanel panel = build(MSBoosterPanel::new);
    settle(() -> setSelected(panel, "run-msbooster", true));
    final JComboBox<String> model = combo(panel, "model");
    settle(() -> model.setSelectedItem(MSBoosterPanel.MODEL_KOINA));

    settle(() -> panel.on(new NoteConfigFragCast(PATH, NA, NA, NA, NA, NA, false, null, null)));
    settle(() -> model.setSelectedItem(MSBoosterPanel.MODEL_CUSTOM));
    assertEquals("a pick by hand is ignored", MSBoosterPanel.MODEL_KOINA, model.getSelectedItem());
    assertFalse(rendered(model, 0).isEnabled());
    assertFalse(rendered(model, 1).isEnabled());
    assertTrue(rendered(model, 2).isEnabled());
    assertTrue(model.getToolTipText(), model.getToolTipText().startsWith("<html>Unavailable: FragCast and Custom: "));

    settle(() -> ((UiCombo) model).fromString(MSBoosterPanel.MODEL_CUSTOM));
    assertEquals("a load is not", MSBoosterPanel.MODEL_CUSTOM, model.getSelectedItem());
    assertFalse("FragCast runs custom models", isEnabled(panel, "custom-model-path"));

    settle(() -> panel.on(new NoteConfigFragCast(PATH, "0.2.0", COMMERCIAL_LICENSE, NA, NA, NA, true, null, null)));
    assertTrue(isEnabled(panel, "custom-model-path"));
    assertTrue(rendered(model, 0).isEnabled());
    settle(() -> model.setSelectedItem(MSBoosterPanel.MODEL_FRAGCAST));
    assertEquals(MSBoosterPanel.MODEL_FRAGCAST, model.getSelectedItem());
  }

  @SuppressWarnings("unchecked")
  private static Component rendered(JComboBox<String> combo, int index) {
    return combo.getRenderer().getListCellRendererComponent(new JList<>(), combo.getItemAt(index), index, false, false);
  }

  /** A step: its run checkbox, and a body with a text field. */
  private static final class Step {

    final JPanelWithEnablement panel = new JPanelWithEnablement();
    final AbstractButton run = new UiCheck("Run", null, false);
    final JPanel body = new JPanel();
    final JTextField field = new JTextField();
    final EngineGate gate;

    Step() {
      run.setToolTipText("Run the step");
      body.add(field);
      panel.add(run);
      panel.add(body);
      gate = new EngineGate(panel, run, body);
    }
  }
}
