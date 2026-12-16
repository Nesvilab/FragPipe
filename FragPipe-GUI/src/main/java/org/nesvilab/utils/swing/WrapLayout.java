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

import com.formdev.flatlaf.util.UIScale;
import java.awt.Component;
import java.awt.Container;
import java.awt.Dimension;
import java.awt.Insets;
import java.awt.LayoutManager;
import java.awt.event.ComponentAdapter;
import java.awt.event.ComponentEvent;
import java.util.ArrayList;
import java.util.List;

/**
 * Lays its components out left to right at their preferred sizes, {@code hgap} apart, and starts a new line, {@code vgap}
 * under the last, where the next component would pass the container's right edge; a component wider than the container
 * has a line of its own. Each component is centered in the height of its line.
 *
 * <p>Its preferred height is that of its lines at the width it has (or, before it is laid out, at its preferred width),
 * as {@link WrappingLabel}'s is. Its preferred width is that of its components on one line, at most
 * {@code maxPreferredWidth}, and its minimum width is 0. Give it a growing cell (MigLayout: {@code growx, wmin 0}), and
 * it takes whatever width its container has and wraps to it; a container that is resized to a width that needs another
 * height has to be laid out again ({@link #revalidateOnResize}).
 */
public final class WrapLayout implements LayoutManager {

  private final int hgap;
  private final int vgap;
  private final int maxPreferredWidth;

  /** Components {@code hgap} apart on a line, lines {@code vgap} apart (pixels before scaling). */
  public WrapLayout(int hgap, int vgap, int maxPreferredWidth) {
    this.hgap = hgap;
    this.vgap = vgap;
    this.maxPreferredWidth = maxPreferredWidth;
  }

  /** Lays {@code c} out again when it is resized to a width at which its lines need another height. */
  public static void revalidateOnResize(Container c) {
    c.addComponentListener(new ComponentAdapter() {
      @Override
      public void componentResized(ComponentEvent e) {
        if (c.getPreferredSize().height != c.getHeight()) {
          c.revalidate();
        }
      }
    });
  }

  @Override
  public void addLayoutComponent(String name, Component comp) {
  }

  @Override
  public void removeLayoutComponent(Component comp) {
  }

  @Override
  public Dimension preferredLayoutSize(Container parent) {
    synchronized (parent.getTreeLock()) {
      final Insets in = parent.getInsets();
      final int width = Math.min(oneLineWidth(parent) + in.left + in.right, maxPreferredWidth);
      final int laidOut = parent.getWidth() > 0 ? parent.getWidth() : width;
      int height = 0;
      for (List<Component> line : lines(parent, laidOut - in.left - in.right)) {
        height += (height > 0 ? UIScale.scale(vgap) : 0) + lineHeight(line);
      }
      return new Dimension(width, height + in.top + in.bottom);
    }
  }

  @Override
  public Dimension minimumLayoutSize(Container parent) {
    return new Dimension(0, preferredLayoutSize(parent).height);
  }

  @Override
  public void layoutContainer(Container parent) {
    synchronized (parent.getTreeLock()) {
      final Insets in = parent.getInsets();
      int y = in.top;
      for (List<Component> line : lines(parent, parent.getWidth() - in.left - in.right)) {
        final int height = lineHeight(line);
        int x = in.left;
        for (Component c : line) {
          final Dimension d = c.getPreferredSize();
          c.setBounds(x, y + (height - d.height) / 2, d.width, d.height);
          x += d.width + UIScale.scale(hgap);
        }
        y += height + UIScale.scale(vgap);
      }
    }
  }

  /** The visible components of {@code parent}, a line each time the next would pass {@code width}. */
  private List<List<Component>> lines(Container parent, int width) {
    final int gap = UIScale.scale(hgap);
    final List<List<Component>> lines = new ArrayList<>();
    List<Component> line = new ArrayList<>();
    int lineWidth = 0;
    for (Component c : parent.getComponents()) {
      if (!c.isVisible()) {
        continue;
      }
      final int w = c.getPreferredSize().width;
      if (!line.isEmpty() && lineWidth + gap + w > width) {
        lines.add(line);
        line = new ArrayList<>();
        lineWidth = 0;
      }
      lineWidth += (line.isEmpty() ? 0 : gap) + w;
      line.add(c);
    }
    if (!line.isEmpty()) {
      lines.add(line);
    }
    return lines;
  }

  /** The width of the visible components of {@code parent} on one line. */
  private int oneLineWidth(Container parent) {
    int width = 0;
    for (Component c : parent.getComponents()) {
      if (c.isVisible()) {
        width += (width > 0 ? UIScale.scale(hgap) : 0) + c.getPreferredSize().width;
      }
    }
    return width;
  }

  private static int lineHeight(List<Component> line) {
    int height = 0;
    for (Component c : line) {
      height = Math.max(height, c.getPreferredSize().height);
    }
    return height;
  }
}
