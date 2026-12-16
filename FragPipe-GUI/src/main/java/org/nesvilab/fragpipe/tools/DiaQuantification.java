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

import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.ThreadMode;
import org.nesvilab.fragpipe.messages.NoteConfigDiaQuant;
import org.nesvilab.fragpipe.tabs.TabQuant;
import org.nesvilab.fragpipe.tools.diann.DiannPanel;
import org.nesvilab.fragpipe.tools.diann.FragReporterPanel;
import org.nesvilab.fragpipe.tools.fragdia.FragDiaPanel;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.JPanelBase;
import org.nesvilab.utils.swing.UiCheck;
import org.nesvilab.utils.swing.UiRadio;
import java.awt.BorderLayout;
import java.awt.Color;
import java.awt.Component;
import java.awt.Font;
import java.awt.ItemSelectable;
import javax.swing.ButtonGroup;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.UIManager;
import javax.swing.SwingUtilities;

/**
 * DIA quantification panel, the Quant tab's "DIA" page. Holds the run checkbox, "Run DIA
 * Analysis", and two mutually-exclusive engine subpanels selected by a radio group of their
 * own: {@link FragDiaPanel} (FragDIA, the default engine) and {@link DiannPanel}
 * (DIA-NN), one card each, titled by its radio. This mirrors {@link PSMValidation} (PeptideProphet
 * vs Percolator).
 * <p>
 * The Quant tab moves the run checkbox to the top of the page, above this panel; its key is
 * {@code dia.run-dia-quant}. It is what makes the engine choice a real radio group: a
 * {@link ButtonGroup} cannot be cleared once a button is selected, so "run no DIA quantification at
 * all" needs somewhere else to live. The engine radios default to FragDIA: a workflow that names
 * neither radio loads with FragDIA selected ({@link org.nesvilab.fragpipe.WorkflowDefaults}). A
 * workflow saved before FragDIA existed switched DIA-NN on with {@code diann.run-dia-nn}, which
 * nothing reads, so it loads without DIA quantification.
 * <p>
 * The whole panel greys out when the Workflow tab finds no input file with data type DIA or DIA-Quant
 * ({@link NoteConfigDiaQuant}), since neither engine reads any other type, and the run checkbox then
 * follows {@link EngineGate}: it stays live while checked, and cannot be checked otherwise. It is
 * all live at startup, before the Workflow tab has looked at any file. While it is greyed out for
 * that reason, a notice beside the run checkbox says so ({@link #getNoDiaNotice()}), since a greyed-out
 * page alone does not say why.
 */
public class DiaQuantification extends JPanelBase {

  /** The label of the run checkbox, which the Quant tab shows at the top of this step's page. */
  public static final String RUN_LABEL = "Run DIA Analysis";
  /** What the step does, which the Quant tab shows as the tooltip of this step's sub-tab. */
  public static final String DESCRIPTION = "Quantify DIA data with FragDIA or DIA-NN.";
  static final String RUN_TOOLTIP = DESCRIPTION + " " + TabQuant.ONE_STEP_ONLY;
  static final String UNAVAILABLE_WITHOUT_DIA = "Unavailable: no input file has data type DIA or DIA-Quant."
      + " Set one in the Workflow tab.";
  /** The notice beside the run checkbox while no input file has data type DIA or DIA-Quant. */
  public static final String NO_DIA_NOTICE = "No DIA data loaded: set an input file's data type to DIA or"
      + " DIA-Quant in the Workflow tab.";

  private UiCheck checkRun;
  private JLabel noDiaNotice;
  private EngineGate gate;
  private JPanel p2;
  private FragDiaPanel panelFragDia;
  private DiannPanel panelDiann;

  @Override
  protected ItemSelectable getRunCheckbox() {
    return checkRun;
  }

  @Override
  protected Component getEnablementToggleComponent() {
    return p2;
  }

  @Override
  protected String getComponentNamePrefix() {
    return null;
  }

  /** Whether DIA quantification runs: checked, and some input file has data type DIA or DIA-Quant. */
  @Override
  public boolean isRun() {
    return SwingUtils.isEnabledAndChecked(checkRun) && gate.problem() == null;
  }

  /** The run checkbox, which the Quant tab moves to the top of this step's page, above this panel. */
  public UiCheck getCheckRun() {
    return checkRun;
  }

  /**
   * The notice that no input file has data type DIA or DIA-Quant, shown only while that greys this
   * panel out. It sits beside the run checkbox, and the Quant tab moves it out with the checkbox,
   * so that it stays live and readable when the panel greys out.
   */
  public JLabel getNoDiaNotice() {
    return noDiaNotice;
  }

  public FragDiaPanel getPanelFragDia() {
    return panelFragDia;
  }

  public DiannPanel getPanelDiann() {
    return panelDiann;
  }

  /**
   * Greys the panel out when no input file can reach either engine. The rule sits on this panel
   * rather than on the engine panels, so it composes with theirs (the engine radios, DIA-NN's and
   * FragDIA's skip boxes) in {@code JPanelWithEnablement}'s per-component map: none of those can
   * bring an engine back while this panel is greyed out. Whether a usable DIA-NN executable is set
   * greys nothing out; a run that would start DIA-NN without one is refused when it starts.
   */
  @Subscribe(sticky = true, threadMode = ThreadMode.MAIN_ORDERED)
  public void on(NoteConfigDiaQuant m) {
    gate.setProblem(m.isValid() ? null : UNAVAILABLE_WITHOUT_DIA);
    final boolean show = !m.isValid();
    if (SwingUtilities.isEventDispatchThread()) {
      noDiaNotice.setVisible(show);
    } else {
      SwingUtilities.invokeLater(() -> noDiaNotice.setVisible(show));
    }
  }

  @Override
  protected void init() {
    // No title: the Quant tab's sub-tab names the panel.
    this.setLayout(new BorderLayout());

    // On its own at the top until the Quant tab takes it out, which leaves the top empty.
    checkRun = new UiCheck(RUN_LABEL, null, false);
    // Not the key that switched DIA-NN on before FragDIA existed (diann.run-dia-nn), which nothing
    // reads: a workflow that carries only that key loads without DIA quantification.
    checkRun.setName("dia.run-dia-quant");
    checkRun.setToolTipText(RUN_TOOLTIP);

    // Hidden until the Workflow tab finds no DIA input; in the theme's warning color, as the Config
    // tab's statuses are.
    noDiaNotice = new JLabel(NO_DIA_NOTICE);
    noDiaNotice.setName("dia.no-dia-notice");
    final Color warning = UIManager.getColor("FragPipe.status.warning");
    noDiaNotice.setForeground(warning != null ? warning : new Color(0xD97706));
    noDiaNotice.setFont(noDiaNotice.getFont().deriveFont(Font.BOLD));
    noDiaNotice.setVisible(false);

    ButtonGroup radioGroup = new ButtonGroup();
    panelFragDia = new FragDiaPanel(radioGroup);
    panelDiann = new DiannPanel(radioGroup);

    // The two engines' cards, 16 px apart: FragDIA's, then DIA-NN's, each titled by its engine radio.
    p2 = FormLayouts.stack(panelFragDia, panelDiann);

    this.add(FormLayouts.toggleBar(null, checkRun, noDiaNotice), BorderLayout.NORTH);
    this.add(p2, BorderLayout.CENTER);

    gate = new EngineGate(this, checkRun, this, EngineGate::tooltipWithReason);
    linkFragReporterEnablement();
  }

  /**
   * DIA-NN's Reports and Q-value filters groups are live while DIA quantification is checked and
   * DIA-NN is the selected engine: FragReporter reads DIA-NN's
   * {@code dia-quant-output/report.tsv}. Driven from here rather than from the DIA-NN panel
   * because the run checkbox belongs to this panel.
   * <p>
   * The run checkbox and both engine radios are listened to, not just one engine radio: a
   * {@code ButtonGroup} does fire the deselection event, but relying on that ordering to keep the
   * panel in sync is needlessly subtle when each radio can simply report its own state.
   */
  private void linkFragReporterEnablement() {
    final FragReporterPanel panelFragReporter = panelDiann.getPanelFragReporter();
    final UiRadio radioDiann = panelDiann.getCheckRun();
    final UiRadio radioFragDia = panelFragDia.getCheckRun();
    final Runnable sync = () -> panelFragReporter.setWillRun(
        checkRun.isSelected() && radioDiann.isSelected());
    checkRun.addItemListener(e -> sync.run());
    radioDiann.addItemListener(e -> sync.run());
    radioFragDia.addItemListener(e -> sync.run());
    // Settings are loaded after construction, so take the initial state from the event queue.
    SwingUtilities.invokeLater(sync);
  }
}
