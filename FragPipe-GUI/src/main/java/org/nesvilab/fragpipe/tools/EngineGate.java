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

import java.awt.Component;
import java.util.Objects;
import java.util.function.BiFunction;
import javax.swing.AbstractButton;
import javax.swing.SwingUtilities;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.JPanelWithEnablement;

/**
 * Greys out the controls of a step that cannot run here, and says why in the tooltip of the step's
 * run control: a step whose engine, FragDIA, FragNovo or FragCast, cannot be used
 * ({@code NoteConfigFragDia.problem()} and the like), or a quantification step the input files or
 * DIA-Umpire rule out. The run control itself stays live while it is on, so that a step a workflow
 * turned on can be turned off, and greys out once it is off: a step that cannot run cannot be turned
 * on. Nothing relies on the greying: a run with an engine's step on is refused when it starts, in the
 * GUI and headless alike, and a quantification step's {@code isRun()} reads {@link #problem()}.
 *
 * <p>The body is a panel of its own, holding the step's settings, so that the condition does not
 * clash with the others {@link JPanelWithEnablement} keeps on those settings, such as the run
 * control's on the panel it switches.
 */
public final class EngineGate {

  private final JPanelWithEnablement panel;
  private final AbstractButton runControl;
  private final Component body;
  private final String tooltip;
  private final BiFunction<String, String, String> unavailableTooltip;
  private volatile String problem;

  /**
   * @param panel the panel whose enablement rules the controls follow
   * @param runControl the checkbox or radio that turns the step on
   * @param body the step's other controls, in a panel that holds no other condition
   */
  public EngineGate(JPanelWithEnablement panel, AbstractButton runControl, Component body) {
    this(panel, runControl, body, (tooltip, problem) -> unavailableTooltip(problem));
  }

  /**
   * @param unavailableTooltip the run control's tooltip while the step cannot run, from its tooltip
   *     otherwise and why the step cannot run
   */
  public EngineGate(JPanelWithEnablement panel, AbstractButton runControl, Component body,
      BiFunction<String, String, String> unavailableTooltip) {
    this.panel = Objects.requireNonNull(panel);
    this.runControl = Objects.requireNonNull(runControl);
    this.body = Objects.requireNonNull(body);
    this.unavailableTooltip = Objects.requireNonNull(unavailableTooltip);
    this.tooltip = runControl.getToolTipText();
    runControl.addItemListener(e -> {
      if (problem != null) {
        apply();
      }
    });
  }

  /** Why the engine cannot be used, or null when it can, which leaves every control as it was. */
  public void setProblem(String problem) {
    this.problem = problem;
    apply();
  }

  /** Why the engine cannot be used, or null when it can or nothing has said yet. */
  public String problem() {
    return problem;
  }

  private void apply() {
    final String p = problem;
    panel.updateEnabledStatus(body, p == null);
    panel.updateEnabledStatus(runControl, p == null || runControl.isSelected());
    final String tip = p == null ? tooltip : unavailableTooltip.apply(tooltip, p);
    SwingUtilities.invokeLater(() -> runControl.setToolTipText(tip));
  }

  /** The tooltip of the run control of a step whose engine cannot be used. */
  public static String unavailableTooltip(String problem) {
    return SwingUtils.makeHtml("Unavailable: " + escape(problem));
  }

  /** A run control's plain-text {@code tooltip} followed by why the step cannot run, the {@code reason}. */
  public static String tooltipWithReason(String tooltip, String reason) {
    return SwingUtils.makeHtml(escape(tooltip) + "\n" + escape(reason));
  }

  private static String escape(String s) {
    return s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;");
  }
}
