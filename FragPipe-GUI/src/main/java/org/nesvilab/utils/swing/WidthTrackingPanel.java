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

import java.awt.BorderLayout;
import java.awt.Component;
import java.awt.Container;
import java.awt.Dimension;
import java.awt.Rectangle;
import javax.swing.JPanel;
import javax.swing.JViewport;
import javax.swing.Scrollable;
import javax.swing.SwingConstants;

/**
 * The view of a scroll pane whose content follows the viewport's width: laid out exactly as wide as the viewport, so
 * that text wrapping to its width ({@link WrappingLabel}) re-wraps as the window is resized, as long as the viewport
 * is at least the content's minimum width. Narrower than that, the content keeps its preferred width and scrolls
 * sideways. Shorter content than the viewport is stretched to its height, as a plain scroll pane does.
 */
public class WidthTrackingPanel extends JPanel implements Scrollable {

  /** Pixels one click of the scroll bar arrows, or one notch of the mouse wheel, scrolls by. */
  private static final int UNIT_INCREMENT = 16;

  public WidthTrackingPanel(Component content) {
    super(new BorderLayout());
    add(content, BorderLayout.CENTER);
  }

  @Override
  public Dimension getPreferredScrollableViewportSize() {
    return getPreferredSize();
  }

  @Override
  public int getScrollableUnitIncrement(Rectangle visibleRect, int orientation, int direction) {
    return UNIT_INCREMENT;
  }

  @Override
  public int getScrollableBlockIncrement(Rectangle visibleRect, int orientation, int direction) {
    return orientation == SwingConstants.VERTICAL ? visibleRect.height : visibleRect.width;
  }

  @Override
  public boolean getScrollableTracksViewportWidth() {
    final Container parent = getParent();
    return parent instanceof JViewport && parent.getWidth() >= getMinimumSize().width;
  }

  @Override
  public boolean getScrollableTracksViewportHeight() {
    final Container parent = getParent();
    return parent instanceof JViewport && parent.getHeight() > getPreferredSize().height;
  }
}
