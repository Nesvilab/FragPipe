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

package org.nesvilab.fragpipe.theme;

import com.formdev.flatlaf.ui.FlatPanelUI;
import java.awt.Color;
import java.awt.Component;
import java.awt.Container;
import java.awt.Window;
import java.awt.event.HierarchyEvent;
import java.awt.event.HierarchyListener;
import java.beans.PropertyChangeListener;
import javax.swing.JComponent;
import javax.swing.JPanel;
import javax.swing.UIManager;
import javax.swing.plaf.ColorUIResource;
import javax.swing.plaf.ComponentUI;
import javax.swing.plaf.UIResource;
import org.nesvilab.utils.swing.BoldTitledBorder;

/**
 * FlatLaf's panel UI, giving a panel the background of the surface it sits on: the card's white inside a card, the
 * outermost titled box on a page ({@link BoldTitledBorder}), and the page's background elsewhere. The fields and
 * buttons in a panel fill their rounded corners with the panel's background, so it is the panel's background that
 * follows, not only what it paints. A panel whose background was set in code keeps it. A panel follows when it is
 * added somewhere, when its window is made displayable, and when it, or a panel around it, gets or loses a card's
 * border.
 */
public class SurfacePanelUI extends FlatPanelUI {

  private final HierarchyListener hierarchyListener = e -> {
    if ((e.getChangeFlags() & (HierarchyEvent.PARENT_CHANGED | HierarchyEvent.DISPLAYABILITY_CHANGED)) != 0
        && e.getComponent() instanceof JComponent) {
      follow((JComponent) e.getComponent());
    }
  };
  private final PropertyChangeListener borderListener = e -> followAll((Component) e.getSource());

  protected SurfacePanelUI() {
    super(false);
  }

  public static ComponentUI createUI(JComponent c) {
    return new SurfacePanelUI();
  }

  @Override
  public void installUI(JComponent c) {
    super.installUI(c);
    c.addHierarchyListener(hierarchyListener);
    c.addPropertyChangeListener("border", borderListener);
    follow(c);
  }

  @Override
  public void uninstallUI(JComponent c) {
    c.removeHierarchyListener(hierarchyListener);
    c.removePropertyChangeListener("border", borderListener);
    super.uninstallUI(c);
  }

  /** Whether {@code c} is a card or sits in one. */
  public static boolean onCard(Component c) {
    for (Component p = c; p != null && !(p instanceof Window); p = p.getParent()) {
      if (p instanceof JComponent && ((JComponent) p).getBorder() instanceof BoldTitledBorder) {
        return true;
      }
    }
    return false;
  }

  /** Gives {@code c} the background of the surface it sits on, unless its background was set in code. */
  static void follow(JComponent c) {
    final Color background = c.getBackground();
    if (background != null && !(background instanceof UIResource)) {
      return;
    }
    final Color surface = UIManager.getColor(onCard(c) ? FragPipeTheme.KEY_CARD_BACKGROUND : "Panel.background");
    if (surface != null && !surface.equals(background)) {
      c.setBackground(new ColorUIResource(surface));
    }
  }

  /** {@link #follow} for {@code root}, if it is a panel with this UI, and every such panel in it. */
  static void followAll(Component root) {
    if (root instanceof JPanel && ((JPanel) root).getUI() instanceof SurfacePanelUI) {
      follow((JComponent) root);
    }
    if (root instanceof Container) {
      for (Component child : ((Container) root).getComponents()) {
        followAll(child);
      }
    }
  }
}
