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

package org.nesvilab.fragpipe.tabs;

import com.formdev.flatlaf.ui.FlatUIUtils;
import com.formdev.flatlaf.util.UIScale;
import java.awt.BasicStroke;
import java.awt.Color;
import java.awt.Component;
import java.awt.Graphics;
import java.awt.Graphics2D;
import java.awt.geom.Ellipse2D;
import java.awt.geom.Path2D;
import javax.swing.Icon;
import javax.swing.UIManager;
import org.nesvilab.fragpipe.tabs.EngineState.Kind;

/**
 * The icon before an engine's name on the Config tab: a filled circle in the color of how the engine stands, with a
 * white mark in it. A check for {@link Kind#OK}, a cross for {@link Kind#ERROR}, an exclamation mark for
 * {@link Kind#REFUSED}, a dash for {@link Kind#UNSUPPORTED} and for {@link Kind#CHECKING}. The colors are the theme's
 * ({@code FragPipe.status.*}), looked up each time it paints.
 */
final class StatusIcon implements Icon {

  /** The diameter, before scaling. */
  static final int SIZE = 18;

  private final Kind kind;

  StatusIcon(Kind kind) {
    this.kind = kind;
  }

  Kind kind() {
    return kind;
  }

  /** The color of {@code kind}, for its icon and for the status beside the engine's name. */
  static Color color(Kind kind) {
    switch (kind) {
      case OK:
        return themed("FragPipe.status.ok", new Color(0x16A34A));
      case ERROR:
        return themed("FragPipe.status.error", new Color(0xDC2626));
      case REFUSED:
        return themed("FragPipe.status.warning", new Color(0xD97706));
      default:
        return themed("FragPipe.status.neutral", new Color(0x94A3B8));
    }
  }

  private static Color themed(String key, Color fallback) {
    final Color c = UIManager.getColor(key);
    return c != null ? c : fallback;
  }

  @Override
  public int getIconWidth() {
    return UIScale.scale(SIZE);
  }

  @Override
  public int getIconHeight() {
    return UIScale.scale(SIZE);
  }

  @Override
  public void paintIcon(Component c, Graphics g, int x, int y) {
    final Graphics2D g2 = (Graphics2D) g.create();
    try {
      FlatUIUtils.setRenderingHints(g2);
      g2.translate(x, y);
      final float s = UIScale.scale((float) SIZE);
      g2.setColor(color(kind));
      g2.fill(new Ellipse2D.Float(0, 0, s, s));

      g2.setColor(Color.WHITE);
      g2.setStroke(new BasicStroke(s * 0.12f, BasicStroke.CAP_ROUND, BasicStroke.JOIN_ROUND));
      final Path2D mark = new Path2D.Float();
      switch (kind) {
        case OK:
          mark.moveTo(s * 0.28f, s * 0.52f);
          mark.lineTo(s * 0.44f, s * 0.68f);
          mark.lineTo(s * 0.73f, s * 0.36f);
          break;
        case ERROR:
          mark.moveTo(s * 0.33f, s * 0.33f);
          mark.lineTo(s * 0.67f, s * 0.67f);
          mark.moveTo(s * 0.67f, s * 0.33f);
          mark.lineTo(s * 0.33f, s * 0.67f);
          break;
        case REFUSED:
          mark.moveTo(s * 0.5f, s * 0.25f);
          mark.lineTo(s * 0.5f, s * 0.56f);
          mark.moveTo(s * 0.5f, s * 0.75f);
          mark.lineTo(s * 0.5f, s * 0.75f);
          break;
        default:
          mark.moveTo(s * 0.3f, s * 0.5f);
          mark.lineTo(s * 0.7f, s * 0.5f);
          break;
      }
      g2.draw(mark);
    } finally {
      g2.dispose();
    }
  }
}
