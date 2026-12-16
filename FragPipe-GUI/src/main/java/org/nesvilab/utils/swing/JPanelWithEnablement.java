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

package org.nesvilab.utils.swing;

import java.awt.Component;
import java.awt.Container;
import java.util.ArrayDeque;
import java.util.Collections;
import java.util.Map;
import java.util.WeakHashMap;
import javax.swing.JPanel;
import javax.swing.SwingUtilities;
import org.nesvilab.utils.StringUtils;
import org.nesvilab.utils.SwingUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class JPanelWithEnablement extends JPanel {
  private static final Logger log = LoggerFactory.getLogger(JPanelWithEnablement.class);

  /**
   * Every condition any panel has recorded, keyed by the component it holds down. Shared between
   * panels rather than kept per panel: a sweep started by an enclosing panel walks into components
   * an inner panel greyed out on a condition of its own - MSBooster's model archive, DIA-NN's plex
   * fields, Skyline's custom path - and a per-panel map has never heard of them, so the sweep hands
   * them back enabled and the condition is silently lost. Weak keys so a discarded component is not
   * pinned here; synchronized because notes off the bus reach panels on their own threads.
   */
  protected static final Map<Component, Boolean> enablementMapping =
      Collections.synchronizedMap(new WeakHashMap<>());

  public void updateEnabledStatus(Component top, boolean enabled) {
    if (top == null)
      return;
    log.debug("Enabled={} Update called for {}", enabled, StringUtils.isNullOrWhitespace(top.getName()) ? top : top.getName());

    enablementMapping.put(top, enabled);
    SwingUtilities.invokeLater(() -> {
      ArrayDeque<Component> stack = new ArrayDeque<>();
      stack.push(top);
      while (!stack.isEmpty()) {
        Component c = stack.pop();
        Container parent = c.getParent();
        boolean isParentEnabled = parent != null && parent.isEnabled();
        boolean enabledStatus = enabled && isParentEnabled && enablementMapping.getOrDefault(c, true);
        c.setEnabled(enabledStatus);

        if (c instanceof Container) {
          for (Component child : ((Container) c).getComponents()) {
            stack.push(child);
          }
        }
      }
    });
  }

  public Map<String, String> toMap() {
    return SwingUtils.valuesGet(this, (name) -> !name.contains("Spinner.formattedTextField"));
  }


}
