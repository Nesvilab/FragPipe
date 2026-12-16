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

import com.formdev.flatlaf.ui.FlatUIUtils;
import com.formdev.flatlaf.util.UIScale;
import java.awt.BasicStroke;
import java.awt.Color;
import java.awt.Component;
import java.awt.Font;
import java.awt.FontMetrics;
import java.awt.Graphics;
import java.awt.Graphics2D;
import java.awt.geom.Ellipse2D;
import javax.swing.AbstractButton;
import javax.swing.Icon;
import javax.swing.JComponent;
import javax.swing.JRadioButton;
import javax.swing.UIManager;

/**
 * The icon of a card title's check box that carries a step number, the step's place in the run order
 * ({@code org.nesvilab.utils.swing.Card}): the look and feel's check box (or radio button), then the number in a
 * circle, a filled circle in the accent color while the button is selected and enabled, a grey outline otherwise.
 * Being the button's icon, the number is part of what a click on the button hits, and it repaints with the button.
 * The button stays the one it was, with its name and state: only its icon is this.
 */
public final class StepBadgeIcon implements Icon {

  /** The circle's diameter, before scaling. */
  static final int DIAMETER = 18;
  /** Room between the box and the circle, before scaling: the button's usual room between its box and its text. */
  static final int GAP = 4;
  /** Room after the circle, before scaling, which with the button's own icon-text gap puts the text 6 px after it. */
  static final int TRAIL = 2;
  private static final Color ACCENT = new Color(0x2563EB);
  private static final Color OFF = new Color(0x94A3B8);
  /** In place of the look and feel's box, if it has none. */
  private static final Icon EMPTY = new Icon() {
    @Override
    public void paintIcon(Component c, Graphics g, int x, int y) {
    }

    @Override
    public int getIconWidth() {
      return 0;
    }

    @Override
    public int getIconHeight() {
      return 0;
    }
  };
  private final int step;
  private final String boxKey;

  /** The icon for {@code button}, a check box or radio button, numbered {@code step}. */
  public StepBadgeIcon(AbstractButton button, int step) {
    this.step = step;
    this.boxKey = button instanceof JRadioButton ? "RadioButton.icon" : "CheckBox.icon";
  }

  /** The step number. */
  public int step() {
    return step;
  }

  /** Whether the circle is drawn filled on {@code c}: it is a button that is selected and enabled. */
  public static boolean isOn(Component c) {
    return c instanceof AbstractButton && ((AbstractButton) c).isSelected() && c.isEnabled();
  }

  /** The circle's bounds within the icon at (0, 0): x, y, diameter. */
  int[] badge() {
    final Icon box = box();
    final int d = UIScale.scale(DIAMETER);
    return new int[] {box.getIconWidth() + UIScale.scale(GAP), (getIconHeight() - d) / 2, d};
  }

  @Override
  public void paintIcon(Component c, Graphics g, int x, int y) {
    final Icon box = box();
    box.paintIcon(c, g, x, y + (getIconHeight() - box.getIconHeight()) / 2);
    final int[] b = badge();
    paintBadge(c, g, x + b[0], y + b[1], step, isOn(c));
  }

  /** The circle's diameter, scaled as the UI is. */
  public static int diameter() {
    return UIScale.scale(DIAMETER);
  }

  /**
   * Paints the number {@code step} in a circle of {@link #diameter()} whose top left is at ({@code x}, {@code y}): a
   * filled circle in the accent color if {@code on}, a grey outline otherwise, as on a card's title. The Validation
   * tab's diagram of steps draws its badges with it ({@code org.nesvilab.fragpipe.tabs.StepFlow}).
   */
  public static void paintBadge(Component c, Graphics g, float x, float y, int step, boolean on) {
    final int d = diameter();
    final Graphics2D g2 = (Graphics2D) g.create();
    try {
      FlatUIUtils.setRenderingHints(g2);
      if (on) {
        g2.setColor(onColor());
        g2.fill(new Ellipse2D.Float(x, y, d, d));
        g2.setColor(Color.WHITE);
      } else {
        final float line = UIScale.scale(1.2f);
        g2.setColor(offColor());
        g2.setStroke(new BasicStroke(line));
        g2.draw(new Ellipse2D.Float(x + line / 2, y + line / 2, d - line, d - line));
      }
      final Font base = c != null ? c.getFont() : UIManager.getFont("defaultFont");
      g2.setFont(base.deriveFont(Font.BOLD, UIScale.scale(11f)));
      final FontMetrics fm = g2.getFontMetrics();
      final String s = String.valueOf(step);
      final int tx = Math.round(x + (d - fm.stringWidth(s)) / 2f);
      final int ty = Math.round(y + (d - fm.getHeight()) / 2f) + fm.getAscent();
      if (c instanceof JComponent) {
        FlatUIUtils.drawString((JComponent) c, g2, s, tx, ty);
      } else {
        g2.drawString(s, tx, ty);
      }
    } finally {
      g2.dispose();
    }
  }

  /** The grey of an off badge's circle and number, which the diagram of steps also draws its off outlines in. */
  public static Color offColor() {
    return FragPipeTheme.stepBadgeOffColor(OFF);
  }

  /** The fill of an on badge, which the diagram of steps also draws its on outlines in. */
  public static Color onColor() {
    return FragPipeTheme.accentColor(ACCENT);
  }

  @Override
  public int getIconWidth() {
    return box().getIconWidth() + UIScale.scale(GAP + DIAMETER + TRAIL);
  }

  @Override
  public int getIconHeight() {
    return Math.max(box().getIconHeight(), UIScale.scale(DIAMETER));
  }

  /** The look and feel's check box or radio button icon, as it is now. */
  private Icon box() {
    final Icon icon = UIManager.getIcon(boxKey);
    return icon != null ? icon : EMPTY;
  }
}
