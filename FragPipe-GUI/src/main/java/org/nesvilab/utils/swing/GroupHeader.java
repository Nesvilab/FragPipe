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
import java.awt.Color;
import java.awt.Component;
import java.awt.Dimension;
import java.awt.Font;
import java.awt.Graphics;
import java.awt.Insets;
import javax.swing.AbstractButton;
import javax.swing.JComponent;
import javax.swing.JLabel;
import javax.swing.UIManager;
import org.nesvilab.fragpipe.theme.FragPipeTheme;

/**
 * The title row of a group in a card ({@link FormGroup}): the title, then a 1 px rule through its middle to the right
 * edge. It looks as a titled box inside a card does ({@code GroupRuleBorder}), but for its bold title: the title in
 * the titled border's font made bold ({@link #titleFont()}) and in its color, the rule in the theme's line color 2 px
 * after it. Unlike that box it has the title at its left edge, so a group's title, its rows and the card's title share
 * one left edge, and it boxes in nothing. The title may be a label, or a check box or radio button that turns the
 * group on, which keeps its name, state, listeners and color: the header sets its font to the bold title font, and its
 * margin above and below to 0, so that it is no taller than a label.
 */
public class GroupHeader extends JComponent {

  /** Room between the title and the rule, before scaling: a titled border's. */
  static final int TEXT_SPACING = 2;
  /** The shortest rule the header asks room for, before scaling. */
  static final int MIN_RULE = 24;
  private final JComponent title;

  /** A header titled {@code text}. */
  public GroupHeader(String text) {
    this(titleLabel(text));
  }

  /** A header whose title is {@code title}: a label, or a check box or radio button. */
  public GroupHeader(JComponent title) {
    this.title = title;
    if (title instanceof AbstractButton) {
      final AbstractButton b = (AbstractButton) title;
      final Insets m = b.getMargin();
      b.setMargin(new Insets(0, m != null ? m.left : 2, 0, m != null ? m.right : 2));
      final Font font = titleFont();
      if (font != null) {
        b.setFont(font);
      }
    }
    setOpaque(false);
    setLayout(null);
    add(title);
  }

  /**
   * The font of a group's title: the titled border's title font, bold. A font of its own, not the look and feel's, so
   * that a change of look and feel keeps it, as a card's title button does; null without a titled border font.
   */
  public static Font titleFont() {
    final Font f = UIManager.getFont("TitledBorder.font");
    // deriveFont makes a plain Font, never a FontUIResource that a change of look and feel would replace
    return f == null ? null : f.deriveFont(Font.BOLD);
  }

  /**
   * A label in a group title's font ({@link #titleFont()}) and in the color of a titled border's title: a group's
   * title. Also for a title that has no rule of its own ({@code GlycanEditorUi.heading}).
   */
  public static JLabel titleLabel(String text) {
    final JLabel l = new JLabel(text);
    final Font font = titleFont();
    if (font != null) {
      l.setFont(font);
    }
    final Color color = UIManager.getColor("TitledBorder.titleColor");
    if (color != null) {
      l.setForeground(color);
    }
    return l;
  }

  /** The title: a label, or the check box or radio button given. */
  public JComponent title() {
    return title;
  }

  @Override
  public void doLayout() {
    final Dimension p = title.getPreferredSize();
    title.setBounds(0, 0, Math.min(p.width, getWidth()), getHeight());
  }

  @Override
  public Dimension getPreferredSize() {
    if (isPreferredSizeSet()) {
      return super.getPreferredSize();
    }
    final Dimension p = title.getPreferredSize();
    return new Dimension(p.width + UIScale.scale(TEXT_SPACING + MIN_RULE), p.height);
  }

  @Override
  public Dimension getMinimumSize() {
    return isMinimumSizeSet() ? super.getMinimumSize() : getPreferredSize();
  }

  @Override
  public int getBaseline(int width, int height) {
    return title.getBaseline(title.getPreferredSize().width, height);
  }

  @Override
  public Component.BaselineResizeBehavior getBaselineResizeBehavior() {
    return Component.BaselineResizeBehavior.CONSTANT_ASCENT;
  }

  @Override
  protected void paintComponent(Graphics g) {
    final Insets in = title instanceof AbstractButton ? title.getInsets() : new Insets(0, 0, 0, 0);
    final int x = title.getPreferredSize().width - in.right + UIScale.scale(TEXT_SPACING);
    if (x < getWidth()) {
      g.setColor(FragPipeTheme.borderColor(Color.LIGHT_GRAY));
      g.fillRect(x, getHeight() / 2, getWidth() - x, Math.max(1, UIScale.scale(1)));
    }
  }
}
