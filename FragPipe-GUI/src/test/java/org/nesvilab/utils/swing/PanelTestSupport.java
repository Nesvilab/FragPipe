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
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.Supplier;
import javax.swing.AbstractButton;
import javax.swing.JComboBox;
import javax.swing.JLabel;
import javax.swing.SwingUtilities;
import javax.swing.text.JTextComponent;

/** Component building, lookup and event-queue draining shared by the Swing panel tests. */
public final class PanelTestSupport {

  private PanelTestSupport() {
  }

  /** Runs the action on the EDT, then drains the passes {@code updateEnabledStatus} defers to. */
  public static void settle(Runnable action) throws Exception {
    SwingUtilities.invokeAndWait(action);
    for (int i = 0; i < 4; i++) {
      SwingUtilities.invokeAndWait(() -> {});
    }
  }

  /** Builds a panel on the EDT, then lets the passes its constructor deferred run. */
  public static <T> T build(Supplier<T> constructor) throws Exception {
    final AtomicReference<T> built = new AtomicReference<>();
    SwingUtilities.invokeAndWait(() -> built.set(constructor.get()));
    settle(() -> {});
    return built.get();
  }

  public static boolean isEnabled(Container root, String name) {
    return find(root, name).isEnabled();
  }

  public static void setSelected(Container root, String name, boolean selected) {
    ((AbstractButton) find(root, name)).setSelected(selected);
  }

  @SuppressWarnings("unchecked")
  public static JComboBox<String> combo(Container root, String name) {
    return (JComboBox<String>) find(root, name);
  }

  public static JTextComponent text(Container root, String name) {
    return (JTextComponent) find(root, name);
  }

  /** The label of the control named {@code name}: labels carry no name, but say what they label. */
  public static JLabel labelFor(Container root, String name) {
    final Component control = find(root, name);
    return descendants(root).stream()
        .filter(c -> c instanceof JLabel && ((JLabel) c).getLabelFor() == control)
        .map(c -> (JLabel) c)
        .findFirst()
        .orElseThrow(() -> new AssertionError("no label for " + name));
  }

  /**
   * Components are renamed with their panel's prefix at construction, so the search is on the
   * suffix rather than the name the control was built with.
   */
  public static Component find(Container root, String name) {
    final Component hit = findOrNull(root, name);
    if (hit == null) {
      throw new AssertionError("no component named " + name);
    }
    return hit;
  }

  /** Every component under {@code root}, at any depth, parents before their children. */
  public static List<Component> descendants(Container root) {
    final List<Component> all = new ArrayList<>();
    for (Component c : root.getComponents()) {
      all.add(c);
      if (c instanceof Container) {
        all.addAll(descendants((Container) c));
      }
    }
    return all;
  }

  private static Component findOrNull(Container root, String name) {
    for (Component c : root.getComponents()) {
      final String n = c.getName();
      if (n != null && (n.equals(name) || n.endsWith("." + name))) {
        return c;
      }
      if (c instanceof Container) {
        final Component hit = findOrNull((Container) c, name);
        if (hit != null) {
          return hit;
        }
      }
    }
    return null;
  }
}
