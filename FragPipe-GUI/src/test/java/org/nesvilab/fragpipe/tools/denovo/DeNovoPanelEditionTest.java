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
import static org.junit.Assert.assertThrows;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.fragpipe.EditionTextAssert.assertMentionsNoServer;
import static org.nesvilab.fragpipe.tools.denovo.DeNovoPanel.KEY_BUILT_IN_MODEL;
import static org.nesvilab.fragpipe.tools.denovo.DeNovoPanel.KEY_CREDENTIAL;
import static org.nesvilab.fragpipe.tools.denovo.DeNovoPanel.KEY_EXEC_LOCAL;
import static org.nesvilab.fragpipe.tools.denovo.DeNovoPanel.KEY_EXEC_REMOTE;
import static org.nesvilab.fragpipe.tools.denovo.DeNovoPanel.KEY_FINE_TUNING;
import static org.nesvilab.fragpipe.tools.denovo.DeNovoPanel.KEY_FINE_TUNING_ONLY;
import static org.nesvilab.fragpipe.tools.denovo.DeNovoPanel.KEY_LORA_WEIGHTS;
import static org.nesvilab.fragpipe.tools.denovo.DeNovoPanel.KEY_LORA_WEIGHTS_PATH;
import static org.nesvilab.fragpipe.tools.denovo.DeNovoPanel.KEY_MERGE_PSM;
import static org.nesvilab.fragpipe.tools.denovo.DeNovoPanel.KEY_NEW_TOKENS;
import static org.nesvilab.fragpipe.tools.denovo.DeNovoPanel.KEY_TIMEOUT;
import static org.nesvilab.fragpipe.tools.denovo.DeNovoPanel.PREFIX;
import static org.nesvilab.utils.swing.PanelTestSupport.build;
import static org.nesvilab.utils.swing.PanelTestSupport.descendants;
import static org.nesvilab.utils.swing.PanelTestSupport.find;
import static org.nesvilab.utils.swing.PanelTestSupport.isEnabled;
import static org.nesvilab.utils.swing.PanelTestSupport.setSelected;
import static org.nesvilab.utils.swing.PanelTestSupport.settle;

import java.awt.Component;
import java.awt.Container;
import java.awt.GraphicsEnvironment;
import java.util.Arrays;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;
import javax.swing.AbstractButton;
import javax.swing.JComponent;
import javax.swing.JLabel;
import javax.swing.JSpinner;
import javax.swing.SpinnerNumberModel;
import javax.swing.SwingUtilities;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.cmd.CmdDeNovo.Source;
import org.nesvilab.fragpipe.messages.NoteConfigFragNovo;
import org.nesvilab.utils.SwingUtils;

/**
 * The FragNovo tab as each edition shows it, and what a run reads back from it after a workflow is
 * loaded, checked for both editions whichever one {@link Edition#CURRENT} selects. Every source runs
 * in both execution modes. In an edition without remote services there is no server, so its
 * controls are hidden but stay in the component tree, where workflows still reach them by key, and
 * a credential a workflow loads into them does not reach the run.
 */
public class DeNovoPanelEditionTest {

  /** Controls that matter only with a server, and the execution mode it leaves with one option. */
  private static final List<String> SERVER_ONLY = Arrays.asList(
      KEY_EXEC_REMOTE, KEY_EXEC_LOCAL, KEY_CREDENTIAL, KEY_TIMEOUT);

  private static final List<String> SHOWN_IN_EVERY_EDITION = Arrays.asList(
      "run-fragnovo", "precursor-mass-tol", "isotope-error-min", "isotope-error-max",
      "score-threshold", KEY_MERGE_PSM, "use-rt", "cal-file-path", "model", KEY_NEW_TOKENS,
      KEY_BUILT_IN_MODEL, KEY_FINE_TUNING, KEY_FINE_TUNING_ONLY, KEY_LORA_WEIGHTS, KEY_LORA_WEIGHTS_PATH);

  private static final String NA = Edition.NO_LICENSE;

  private static final Map<String, Source> SOURCES = new LinkedHashMap<>();

  static {
    SOURCES.put(KEY_BUILT_IN_MODEL, Source.BUILT_IN);
    SOURCES.put(KEY_FINE_TUNING, Source.FINE_TUNE_AND_PREDICT);
    SOURCES.put(KEY_FINE_TUNING_ONLY, Source.FINE_TUNE_ONLY);
    SOURCES.put(KEY_LORA_WEIGHTS, Source.LORA_WEIGHTS);
  }

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  @Test
  public void serverControlsAreShownOnlyWhereThereIsAServer() throws Exception {
    for (Edition edition : Edition.values()) {
      final boolean server = edition.allowsRemoteServices();
      final DeNovoPanel panel = build(() -> new DeNovoPanel(edition));
      for (String name : SERVER_ONLY) {
        final Component control = find(panel, name);
        assertEquals(edition + " " + name, server, isShown(panel, control));
        final JLabel label = labelFor(panel, control);
        if (label != null) { // radios carry their own text
          assertEquals(edition + " " + name + " label", server, isShown(panel, label));
        }
      }
      for (String name : SHOWN_IN_EVERY_EDITION) {
        assertTrue(edition + " " + name, isShown(panel, find(panel, name)));
      }
      // credential, RT calibration file and LoRA weights each have one
      assertEquals(edition.toString(), server ? 3 : 2, countShownBrowseButtons(panel));
    }
  }

  @Test
  public void nothingShownMentionsAServerUnlessThereIsOne() throws Exception {
    for (Edition edition : Edition.values()) {
      final String shown = shownText(build(() -> new DeNovoPanel(edition)));
      if (edition.allowsRemoteServices()) {
        assertTrue(shown, shown.contains("Remote server"));
      } else {
        assertMentionsNoServer(shown);
      }
      assertTrue(shown, shown.contains("LoRA"));
    }
  }

  /**
   * Without a server, the run is local whatever the workflow selected, and the credential comes
   * back empty; the source and what it reads reach the run in both editions. The hidden controls
   * still hold what was loaded, so a save carries every key back out.
   */
  @Test
  public void aLoadedWorkflowsServerSettingsReachTheRunOnlyWhereThereIsAServer() throws Exception {
    for (Edition edition : Edition.values()) {
      final boolean server = edition.allowsRemoteServices();
      final DeNovoPanel panel = build(() -> new DeNovoPanel(edition));
      final Map<String, String> workflow = loraWorkflow();
      settle(() -> SwingUtils.valuesSet(panel, workflow));

      assertEquals(edition.toString(), !server, panel.isLocalMode());
      assertEquals(edition.toString(), Source.FINE_TUNE_AND_PREDICT, panel.getSource());
      assertEquals(server ? "fragnovo.key" : "", panel.getCredentialPath());
      assertEquals("lora_weights.tar", panel.getLoraWeightsPath());
      assertEquals("C:103.009185", panel.getNewTokens());
      assertEquals(60, panel.getTimeout());

      final Map<String, String> saved = SwingUtils.valuesGet(panel, null);
      for (Map.Entry<String, String> e : workflow.entrySet()) {
        assertEquals(edition + " " + e.getKey(), e.getValue(), saved.get(e.getKey()));
      }
    }
  }

  /**
   * The same workflow, as the run's first check sees it: the credential is an explicit request for
   * the server, which an edition without one refuses by name before the getter above drops it.
   * "Remote server" is not one, nor is any source.
   */
  @Test
  public void aLoadedWorkflowsCredentialIsRefusedWhereThereIsNoServer() throws Exception {
    for (Edition edition : Edition.values()) {
      final DeNovoPanel panel = build(() -> new DeNovoPanel(edition));
      final Map<String, String> workflow = loraWorkflow();
      settle(() -> SwingUtils.valuesSet(panel, workflow));

      final List<String> requests = panel.remoteRequests();
      if (edition.allowsRemoteServices()) {
        assertEquals(Collections.emptyList(), requests);
      } else {
        assertEquals(requests.toString(), 1, requests.size());
        assertTrue(requests.get(0), requests.get(0).contains(PREFIX + KEY_CREDENTIAL));
      }

      workflow.put(PREFIX + KEY_CREDENTIAL, "");
      settle(() -> SwingUtils.valuesSet(panel, workflow));
      assertEquals(edition.toString(), Collections.emptyList(), panel.remoteRequests());
    }
  }

  /**
   * Every source runs in both execution modes, so the mode a workflow sets after the source keeps
   * it. The model is the base of every source; the extra tokens follow fine-tuning, the weights file
   * follows "Use existing LoRA weights", and the credential and the job timeout follow the server.
   */
  @Test
  public void everySourceRunsInBothExecutionModes() throws Exception {
    for (Edition edition : Edition.values()) {
      final DeNovoPanel panel = build(() -> new DeNovoPanel(edition));
      for (boolean local : new boolean[] {true, false}) {
        for (Map.Entry<String, Source> e : SOURCES.entrySet()) {
          final String at = edition + (local ? " local " : " remote ") + e.getKey();
          final Map<String, String> workflow = new LinkedHashMap<>();
          workflow.put(PREFIX + "run-fragnovo", "true");
          workflow.put(PREFIX + e.getKey(), "true");
          workflow.put(PREFIX + KEY_EXEC_LOCAL, String.valueOf(local));
          workflow.put(PREFIX + KEY_EXEC_REMOTE, String.valueOf(!local));
          settle(() -> SwingUtils.valuesSet(panel, workflow));

          final Source source = e.getValue();
          final boolean remote = !local && edition.allowsRemoteServices();
          assertEquals(at, !remote, panel.isLocalMode());
          assertEquals(at, source, panel.getSource());
          assertTrue(at, isEnabled(panel, e.getKey()));
          assertTrue(at, isEnabled(panel, "model"));
          assertEquals(at, source == Source.FINE_TUNE_AND_PREDICT || source == Source.FINE_TUNE_ONLY,
              isEnabled(panel, KEY_NEW_TOKENS));
          assertEquals(at, source == Source.LORA_WEIGHTS, isEnabled(panel, KEY_LORA_WEIGHTS_PATH));
          assertEquals(at, remote, isEnabled(panel, KEY_CREDENTIAL));
          assertEquals(at, remote, isEnabled(panel, KEY_TIMEOUT));
        }
      }
    }
  }

  /** A minimum de novo score from 0 to 1, at 0.90 unless a workflow says otherwise. */
  @Test
  public void theScoreThresholdIsAScoreFrom0To1() throws Exception {
    final DeNovoPanel panel = build(DeNovoPanel::new);
    final SpinnerNumberModel model = (SpinnerNumberModel) ((JSpinner) find(panel, "score-threshold")).getModel();
    assertEquals(0.90f, panel.getScoreThreshold(), 0);
    assertEquals(0.0, ((Number) model.getMinimum()).doubleValue(), 0);
    assertEquals(1.0, ((Number) model.getMaximum()).doubleValue(), 0);
    assertEquals(0.05, model.getStepSize().doubleValue(), 0);
  }

  /** The arrows step in hundredths, so from the default they reach both ends of the range. */
  @Test
  public void theScoreThresholdArrowsReachBothEnds() throws Exception {
    final DeNovoPanel panel = build(DeNovoPanel::new);
    final JSpinner spinner = (JSpinner) find(panel, "score-threshold");
    settle(() -> {
      for (Object v = spinner.getPreviousValue(); v != null; v = spinner.getPreviousValue()) {
        spinner.setValue(v);
      }
    });
    assertEquals(0.0, (Double) spinner.getValue(), 0);
    settle(() -> {
      for (Object v = spinner.getNextValue(); v != null; v = spinner.getNextValue()) {
        spinner.setValue(v);
      }
    });
    assertEquals(1.0, (Double) spinner.getValue(), 0);
  }

  /**
   * The timeout is prediction's, from a minute to 24 h, at an hour unless a workflow says otherwise.
   * Fine-tuning on the server always gets the 24 h, which the tooltip says.
   */
  @Test
  public void theTimeoutIsPredictionsFromAMinuteTo24Hours() throws Exception {
    final DeNovoPanel panel = build(DeNovoPanel::new);
    final JSpinner spinner = (JSpinner) find(panel, KEY_TIMEOUT);
    final SpinnerNumberModel model = (SpinnerNumberModel) spinner.getModel();
    assertEquals(3600, panel.getTimeout());
    assertEquals(60, ((Number) model.getMinimum()).intValue());
    assertEquals(86400, ((Number) model.getMaximum()).intValue());
    assertEquals(86400, DeNovoPanel.MAX_TIMEOUT_SECONDS);
    assertEquals("Prediction timeout per file (sec)", labelFor(panel, spinner).getText());
    assertTrue(spinner.getToolTipText(), spinner.getToolTipText().contains("Fine-tuning is one job, which runs up to 24 h"));
  }

  /** A tab no workflow has set runs locally, as every built-in workflow does. */
  @Test
  public void aTabNoWorkflowHasSetRunsLocally() throws Exception {
    for (Edition edition : Edition.values()) {
      final DeNovoPanel panel = build(() -> new DeNovoPanel(edition));
      assertTrue(edition.toString(), panel.isLocalMode());
      assertFalse(edition.toString(), isEnabled(panel, KEY_CREDENTIAL));
    }
  }

  /** The model picker shares a row with its label. */
  @Test
  public void theModelPickerSitsNextToItsLabel() throws Exception {
    for (Edition edition : Edition.values()) {
      final DeNovoPanel panel = build(() -> new DeNovoPanel(edition));
      settle(() -> {
        panel.setSize(panel.getPreferredSize());
        layOut(panel);
      });
      final Component combo = find(panel, "model");
      final Component label = labelFor(panel, combo);
      final int labelRight = SwingUtilities.convertPoint(label.getParent(), label.getX() + label.getWidth(), 0, panel).x;
      final int comboLeft = SwingUtilities.convertPoint(combo.getParent(), combo.getX(), 0, panel).x;
      assertEquals(edition.toString(), label.getParent(), combo.getParent());
      assertTrue(edition.toString(), Math.abs(label.getY() - combo.getY()) < combo.getHeight());
      assertTrue(edition + " gap " + (comboLeft - labelRight), comboLeft - labelRight >= 0 && comboLeft - labelRight < 20);
    }
  }

  /** The tab TabDeNovo builds names no edition: it is the one {@link Edition#CURRENT} selects. */
  @Test
  public void theTabFollowsTheCurrentEditionWhenNoneIsNamed() throws Exception {
    final boolean server = Edition.CURRENT.allowsRemoteServices();
    final DeNovoPanel panel = build(DeNovoPanel::new);
    assertEquals(server, isShown(panel, find(panel, KEY_EXEC_REMOTE)));

    settle(() -> SwingUtils.valuesSet(panel, loraWorkflow()));
    assertEquals(server ? "fragnovo.key" : "", panel.getCredentialPath());
    assertEquals(server ? 0 : 1, panel.remoteRequests().size());
  }

  /** Without an edition there is no tab to build: refused by name, not built empty and left off the bus. */
  @Test
  public void aTabForNoEditionIsRefused() {
    final NullPointerException e = assertThrows(NullPointerException.class, () -> new DeNovoPanel(null));
    assertEquals("edition must not be null", e.getMessage());
  }

  /**
   * Run locally, FragNovo greys out the De Novo tab but for where it runs, and the Local radio greys out. The remote
   * server predicts without FragNovo here, so there the tab stays usable; a step that does run FragNovo here is
   * refused when the run starts. An edition without remote services has no server: "Remote server" runs locally
   * too, so the tab stays greyed out.
   */
  @Test
  public void fragNovoGreysOutTheDeNovoTabWhileItRunsLocally() throws Exception {
    for (Edition edition : Edition.values()) {
      final boolean server = edition.allowsRemoteServices();
      final DeNovoPanel panel = build(() -> new DeNovoPanel(edition));
      settle(() -> setSelected(panel, "run-fragnovo", true));
      settle(() -> setSelected(panel, KEY_EXEC_LOCAL, true));
      assertTrue(isEnabled(panel, "precursor-mass-tol"));

      settle(() -> panel.on(new NoteConfigFragNovo("/tools/engine", NA, NA, NA, NA, NA, false, null, null)));
      assertFalse(edition.name(), isEnabled(panel, "precursor-mass-tol"));
      assertFalse(edition.name(), isEnabled(panel, KEY_EXEC_LOCAL));
      assertTrue(edition + ": checked, the box stays live to be unchecked", isEnabled(panel, "run-fragnovo"));
      assertTrue(panel.isRunSelected());

      settle(() -> setSelected(panel, KEY_EXEC_REMOTE, true));
      assertEquals(edition + ": the server predicts without FragNovo here",
          server, isEnabled(panel, "precursor-mass-tol"));
      assertEquals(edition.name(), server, isEnabled(panel, KEY_CREDENTIAL));
      assertFalse(edition + ": but FragNovo cannot run here", isEnabled(panel, KEY_EXEC_LOCAL));
      settle(() -> setSelected(panel, "run-fragnovo", false));
      assertEquals(edition + ": on the server the box can be checked again",
          server, isEnabled(panel, "run-fragnovo"));

      settle(() -> setSelected(panel, KEY_EXEC_LOCAL, true));
      assertFalse(edition + ": run locally, an unchecked box cannot be checked", isEnabled(panel, "run-fragnovo"));
    }
  }

  /**
   * A FragPipe workflow that runs LoRA fine-tuning on the server, with a credential, a weights file,
   * extra tokens and a timeout.
   */
  private static Map<String, String> loraWorkflow() {
    final Map<String, String> workflow = new TreeMap<>();
    workflow.put(PREFIX + "run-fragnovo", "true");
    workflow.put(PREFIX + KEY_EXEC_REMOTE, "true");
    workflow.put(PREFIX + KEY_EXEC_LOCAL, "false");
    workflow.put(PREFIX + KEY_BUILT_IN_MODEL, "false");
    workflow.put(PREFIX + KEY_FINE_TUNING, "true");
    workflow.put(PREFIX + KEY_CREDENTIAL, "fragnovo.key");
    workflow.put(PREFIX + KEY_LORA_WEIGHTS_PATH, "lora_weights.tar");
    workflow.put(PREFIX + KEY_NEW_TOKENS, "C:103.009185");
    workflow.put(PREFIX + KEY_TIMEOUT, "60");
    return workflow;
  }

  /** The label shown beside {@code comp}, or null for a control that carries its own text. */
  private static JLabel labelFor(Container root, Component comp) {
    for (Component c : descendants(root)) {
      if (c instanceof JLabel && ((JLabel) c).getLabelFor() == comp) {
        return (JLabel) c;
      }
    }
    return null;
  }

  /** Visible itself and in every container up to {@code root}: what a user would see on the tab. */
  private static boolean isShown(Container root, Component c) {
    for (Component at = c; at != null && at != root; at = at.getParent()) {
      if (!at.isVisible()) {
        return false;
      }
    }
    return true;
  }

  private static int countShownBrowseButtons(Container root) {
    int n = 0;
    for (Component c : descendants(root)) {
      if (c instanceof AbstractButton && "Browse".equals(((AbstractButton) c).getText()) && isShown(root, c)) {
        n++;
      }
    }
    return n;
  }

  /** The text and tooltips of every label and button the tab shows. */
  private static String shownText(Container root) {
    final StringBuilder sb = new StringBuilder();
    for (Component c : descendants(root)) {
      if (!isShown(root, c) || !(c instanceof JComponent)) {
        continue;
      }
      if (c instanceof JLabel) {
        sb.append(((JLabel) c).getText()).append('\n');
      } else if (c instanceof AbstractButton) {
        sb.append(((AbstractButton) c).getText()).append('\n');
      }
      final String tooltip = ((JComponent) c).getToolTipText();
      if (tooltip != null) {
        sb.append(tooltip).append('\n');
      }
    }
    return sb.toString();
  }

  /** Lays out the whole tree without a window: {@code validate()} does nothing without a peer. */
  private static void layOut(Container c) {
    c.doLayout();
    for (Component child : c.getComponents()) {
      if (child instanceof Container) {
        layOut((Container) child);
      }
    }
  }
}
