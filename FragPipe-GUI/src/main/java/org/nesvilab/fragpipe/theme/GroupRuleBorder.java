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

import com.formdev.flatlaf.ui.FlatLineBorder;
import com.formdev.flatlaf.util.UIScale;
import java.awt.Color;
import java.awt.Component;
import java.awt.Graphics;
import java.awt.Insets;
import javax.swing.UIManager;
import javax.swing.border.AbstractBorder;
import javax.swing.plaf.UIResource;

/**
 * The line of a titled box ({@code TitledBorder.border} in the theme). Inside a card it is a thin rule along the top
 * and no box around the content: a {@link javax.swing.border.TitledBorder} draws its title over the rule's middle, so
 * the group reads as its title followed by a line. The rule starts a few pixels in, under the title, so that no stub
 * of it shows before the title. Anywhere else, as around a dialog's details or a whole page, it is FlatLaf's own line
 * all around the box ({@code 1,1,1,1,$Separator.foreground}).
 */
public class GroupRuleBorder extends AbstractBorder implements UIResource {

  /** Room before the rule's start, under the title, which TitledBorder puts 5 px in from the edge of its border. */
  private static final int LEAD = 4;

  @Override
  public void paintBorder(Component c, Graphics g, int x, int y, int width, int height) {
    if (!SurfacePanelUI.onCard(c)) {
      box().paintBorder(c, g, x, y, width, height);
      return;
    }
    final int lead = Math.min(width, UIScale.scale(LEAD));
    g.setColor(FragPipeTheme.borderColor(Color.LIGHT_GRAY));
    g.fillRect(x + lead, y, width - lead, line());
  }

  @Override
  public Insets getBorderInsets(Component c, Insets insets) {
    if (!SurfacePanelUI.onCard(c)) {
      final Insets box = box().getBorderInsets(c);
      insets.set(box.top, box.left, box.bottom, box.right);
      return insets;
    }
    insets.set(line(), 0, 0, 0);
    return insets;
  }

  /** The box FlatLaf draws around a titled box, in the separator color as it is now. */
  private static FlatLineBorder box() {
    final Color color = UIManager.getColor("Separator.foreground");
    return new FlatLineBorder(new Insets(1, 1, 1, 1), color != null ? color : FragPipeTheme.borderColor(Color.LIGHT_GRAY),
        1f, 0);
  }

  private static int line() {
    return Math.max(1, UIScale.scale(1));
  }
}
