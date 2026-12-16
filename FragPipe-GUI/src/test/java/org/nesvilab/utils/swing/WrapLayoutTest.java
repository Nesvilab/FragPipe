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

import static org.junit.Assert.assertEquals;

import com.formdev.flatlaf.util.UIScale;
import java.awt.Component;
import java.awt.Dimension;
import java.awt.Rectangle;
import java.util.Arrays;
import javax.swing.JComponent;
import javax.swing.JPanel;
import org.junit.Test;

/**
 * {@link WrapLayout}: components left to right, a new line where the next would pass the right edge, the preferred
 * height that of the lines at the container's width, and the preferred width that of one line, capped.
 */
public class WrapLayoutTest {

  private static final int HGAP = 8;
  private static final int VGAP = 4;

  @Test
  public void startsANewLineWhereTheNextComponentWouldPassTheRightEdge() {
    final JPanel p = panel(1000, box(100, 20), box(100, 20), box(100, 30), box(100, 20));
    final int h = UIScale.scale(HGAP);
    final int v = UIScale.scale(VGAP);
    // room for two boxes and a gap, not three
    p.setSize(200 + h + 10, 0);
    p.doLayout();
    assertEquals(new Rectangle(0, 0, 100, 20), p.getComponent(0).getBounds());
    assertEquals(new Rectangle(100 + h, 0, 100, 20), p.getComponent(1).getBounds());
    assertEquals(new Rectangle(0, 20 + v, 100, 30), p.getComponent(2).getBounds());
    // centered in the height of its line, the 30 px of the box before it
    assertEquals(new Rectangle(100 + h, 20 + v + 5, 100, 20), p.getComponent(3).getBounds());
    assertEquals(20 + v + 30, p.getPreferredSize().height);
  }

  @Test
  public void asksForTheWidthOfOneLineAtMostTheCapAndForNoMinimumWidth() {
    final int h = UIScale.scale(HGAP);
    assertEquals(new Dimension(300 + 2 * h, 20), panel(1000, box(100, 20), box(100, 20), box(100, 20))
        .getPreferredSize());
    final JPanel capped = panel(150, box(100, 20), box(100, 20), box(100, 20));
    assertEquals(150, capped.getPreferredSize().width);
    // before it is laid out, its height is that of its lines at the capped width: one box a line
    assertEquals(3 * 20 + 2 * UIScale.scale(VGAP), capped.getPreferredSize().height);
    assertEquals(0, capped.getMinimumSize().width);
  }

  @Test
  public void givesAComponentWiderThanTheContainerALineOfItsOwn() {
    final JPanel p = panel(1000, box(50, 20), box(300, 20), box(50, 20));
    p.setSize(200, 0);
    p.doLayout();
    assertEquals(0, p.getComponent(1).getX());
    assertEquals(3, distinctTops(p));
  }

  @Test
  public void leavesOutTheComponentsThatAreHidden() {
    final JComponent hidden = box(100, 50);
    hidden.setVisible(false);
    final JPanel p = panel(1000, box(100, 20), hidden, box(100, 20));
    assertEquals(new Dimension(200 + UIScale.scale(HGAP), 20), p.getPreferredSize());
  }

  private static JPanel panel(int maxPreferredWidth, JComponent... boxes) {
    final JPanel p = new JPanel(new WrapLayout(HGAP, VGAP, maxPreferredWidth));
    for (JComponent b : boxes) {
      p.add(b);
    }
    return p;
  }

  private static JComponent box(int w, int h) {
    final JPanel b = new JPanel();
    b.setPreferredSize(new Dimension(w, h));
    return b;
  }

  private static long distinctTops(JPanel p) {
    return Arrays.stream(p.getComponents()).mapToInt(Component::getY).distinct().count();
  }
}
