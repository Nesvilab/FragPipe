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

import java.awt.Dimension;
import java.awt.Insets;
import java.awt.event.ComponentAdapter;
import java.awt.event.ComponentEvent;
import javax.swing.JLabel;
import javax.swing.plaf.basic.BasicHTML;
import javax.swing.text.View;

/**
 * HTML label whose preferred height is that of its text wrapped to its current width (or, before it is laid out, to
 * at most {@code maxPreferredWidth}), so it does not ask for the width of its text on one line. Its preferred width is
 * that of its text on one line, at most {@code maxPreferredWidth}, whatever width it was laid out at. When resized to a
 * width that needs a different height, it asks for a new layout. Give it a growing cell with no minimum width
 * (MigLayout: {@code growx, wmin 0}), and it takes whatever width its container has and wraps to it.
 */
public class WrappingLabel extends JLabel {

  /**
   * The most a note in a tab asks for before it is laid out, in pixels: far less than the row of tabs, so that the
   * note sets nothing about how wide the tab is.
   */
  public static final int NOTE_WIDTH = 800;

  private final int maxPreferredWidth;

  public WrappingLabel(String html, int maxPreferredWidth) {
    super(html);
    this.maxPreferredWidth = maxPreferredWidth;
    addComponentListener(new ComponentAdapter() {
      @Override
      public void componentResized(ComponentEvent e) {
        if (getPreferredSize().height != getHeight()) {
          revalidate();
        }
      }
    });
  }

  @Override
  public Dimension getPreferredSize() {
    Dimension d = super.getPreferredSize();
    View view = (View) getClientProperty(BasicHTML.propertyKey);
    if (view == null || isPreferredSizeSet()) {
      return d;
    }
    Insets insets = getInsets();
    // the text's width on one line, measured as the label measures it before it is wrapped: once wrapped, the label's
    // own preferred width is the width it was last wrapped at, which would keep it narrow after its window was made
    // narrower and then wider again
    int natural = view.getViewCount() > 0
        ? (int) view.getView(0).getPreferredSpan(View.X_AXIS) + insets.left + insets.right
        : d.width;
    int width = Math.min(natural, maxPreferredWidth);
    int laidOut = getWidth() > 0 ? getWidth() : width;
    view.setSize(Math.max(1, laidOut - insets.left - insets.right), 0);
    int height = (int) Math.ceil(view.getPreferredSpan(View.Y_AXIS)) + insets.top + insets.bottom;
    return new Dimension(width, height);
  }

  @Override
  public Dimension getMinimumSize() {
    return new Dimension(0, getPreferredSize().height);
  }
}
