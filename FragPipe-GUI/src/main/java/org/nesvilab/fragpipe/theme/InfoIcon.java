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

import com.formdev.flatlaf.FlatLaf;
import com.formdev.flatlaf.util.UIScale;
import java.awt.BasicStroke;
import java.awt.Color;
import java.awt.Component;
import java.awt.Graphics;
import java.awt.Graphics2D;
import java.awt.RenderingHints;
import java.awt.geom.Ellipse2D;
import java.awt.geom.RoundRectangle2D;
import javax.swing.Icon;

/**
 * A circled "i" in the accent color, drawn as shapes so that it is crisp at any scaling: the icon of a note
 * ({@code org.nesvilab.utils.swing.Note}), whose tooltip holds the note's full text. On a disabled component it is
 * drawn in the color of disabled text, also where the look and feel asks for a disabled icon of its own, as a
 * disabled label does.
 */
public final class InfoIcon implements Icon, FlatLaf.DisabledIconProvider {

  /** Width and height, before scaling. */
  public static final int SIZE = 14;
  private static final Color ACCENT = new Color(0x2563EB);
  private static final Color DISABLED = new Color(0x8A94A3);
  private final boolean disabled;

  public InfoIcon() {
    this(false);
  }

  private InfoIcon(boolean disabled) {
    this.disabled = disabled;
  }

  @Override
  public void paintIcon(Component c, Graphics g, int x, int y) {
    final Graphics2D g2 = (Graphics2D) g.create();
    try {
      g2.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON);
      g2.setRenderingHint(RenderingHints.KEY_STROKE_CONTROL, RenderingHints.VALUE_STROKE_PURE);
      final boolean off = disabled || (c != null && !c.isEnabled());
      g2.setColor(off ? FragPipeTheme.disabledForeground(DISABLED) : FragPipeTheme.accentColor(ACCENT));
      g2.translate(x, y);
      final float s = UIScale.getUserScaleFactor();
      g2.scale(s, s);
      // the ring: a 1.2 px line on a 12.8 px circle, inside the 14 px square
      g2.setStroke(new BasicStroke(1.2f));
      g2.draw(new Ellipse2D.Float(0.6f, 0.6f, SIZE - 1.2f, SIZE - 1.2f));
      // the dot and the stem of the "i": 2 px wide on whole pixels, centered on the ring's center
      g2.fill(new Ellipse2D.Float(6f, 3f, 2f, 2f));
      g2.fill(new RoundRectangle2D.Float(6f, 6f, 2f, 5f, 0.5f, 0.5f));
    } finally {
      g2.dispose();
    }
  }

  @Override
  public int getIconWidth() {
    return UIScale.scale(SIZE);
  }

  @Override
  public int getIconHeight() {
    return UIScale.scale(SIZE);
  }

  /** The icon in the color of disabled text, which FlatLaf paints on a disabled label. */
  @Override
  public Icon getDisabledIcon() {
    return new InfoIcon(true);
  }
}
