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

import com.formdev.flatlaf.ui.FlatUIUtils;
import com.formdev.flatlaf.util.UIScale;
import java.awt.BasicStroke;
import java.awt.Color;
import java.awt.Component;
import java.awt.Container;
import java.awt.Font;
import java.awt.FontMetrics;
import java.awt.Graphics;
import java.awt.Graphics2D;
import java.awt.Insets;
import java.awt.Rectangle;
import java.awt.geom.Area;
import java.awt.geom.RoundRectangle2D;
import javax.swing.AbstractButton;
import javax.swing.JComponent;
import javax.swing.UIManager;
import javax.swing.border.TitledBorder;
import org.nesvilab.fragpipe.theme.FragPipeTheme;

/**
 * The border of the outermost titled box on each tab page, and on each sub-tab page; a box inside another titled
 * box has a plain {@link TitledBorder}. A box whose title is empty does not count as the box around the ones inside
 * it. {@link MigUtils#newBoldPanel} and {@link MigUtils#boldBorder} make such a box.
 *
 * <p>With FragPipe's theme ({@link FragPipeTheme}) the box is a card: a white rounded box with a thin outline, a
 * little apart from what is around it, with its title inside at the top left in the theme's title font. Without the
 * theme it is a titled border whose title is bold, at the size the look and feel gives titles. Either way the line,
 * font and colors are looked up each time it paints, so it follows a change of theme.
 *
 * <p>A card made with {@code new BoldTitledBorder(title)} leaves part of the room around and inside it to the
 * layouts: {@value #MARGIN} px outside its outline, which with the gap of the layout around it keeps cards apart, and
 * {@value #PADDING} px inside, which MigLayout's insets in its content make 12. A {@link #padded} card holds all its
 * room itself, for a layout with insets 0 ({@link Card}): its outline is its edge, so the gap of the layout around it
 * is the gap between cards, and its content sits {@value #PADDED_PADDING} px inside the outline. A padded card's title
 * may be a check box or radio button ({@link #padded(AbstractButton)}), which the card puts where the title would be
 * drawn: the border then keeps the title's room and draws no title, and its title is the button's text. A
 * {@link #compact} padded card has less room above and below its content: {@value #COMPACT_TITLE_GAP} px under its
 * title and {@value #COMPACT_PADDING_Y} px above its outline, at the top too without a title.
 */
public final class BoldTitledBorder extends TitledBorder {

  /** Room around a card, outside its outline: half the extra room between two cards, before scaling. */
  static final int MARGIN = 4;
  /**
   * Room between a card's outline and its content, left, right and below, before scaling. The content's layout adds
   * its own insets, 7 px with MigLayout's, for 12 px in all.
   */
  static final int PADDING = 5;
  /** Room between a card's outline and the top of its title, before scaling. */
  static final int TITLE_TOP = 9;
  /** Room between a card's title and its content, before scaling, which the content's layout adds its insets to. */
  static final int TITLE_GAP = 2;
  /** Room left of a card's title, from the outside of its outline, before scaling: in line with its content. */
  static final int TITLE_LEFT = 13;
  /** Diameter of a card's rounded corners, before scaling. */
  static final int ARC = 10;
  /** A {@link #padded} card's room between its outline and its content, left, right and below, before scaling. */
  public static final int PADDED_PADDING = 12;
  /** A {@link #padded} card's room between its title and its content, before scaling. */
  public static final int PADDED_TITLE_GAP = 9;
  /**
   * A {@link #compact} card's room between its content and its outline below it, and above it without a title, before
   * scaling.
   */
  public static final int COMPACT_PADDING_Y = 8;
  /** A {@link #compact} card's room between its title and its content, before scaling. */
  public static final int COMPACT_TITLE_GAP = 6;

  /** Room outside the outline, inside it at the sides, above and below, and under the title, before scaling. */
  private final int margin;
  private final int padding;
  private final int paddingY;
  private final int titleGap;
  /** The button standing in for the title, or null for a title the border draws. */
  private final AbstractButton titleButton;

  public BoldTitledBorder(String title) {
    this(title, null, MARGIN, PADDING, PADDING, TITLE_GAP);
  }

  private BoldTitledBorder(String title, AbstractButton titleButton, int margin, int padding, int paddingY,
      int titleGap) {
    super(title);
    this.titleButton = titleButton;
    this.margin = margin;
    this.padding = padding;
    this.paddingY = paddingY;
    this.titleGap = titleGap;
  }

  /** A card that holds all its room itself, for content laid out with insets 0: see the class comment. */
  public static BoldTitledBorder padded(String title) {
    return new BoldTitledBorder(title, null, 0, PADDED_PADDING, PADDED_PADDING, PADDED_TITLE_GAP);
  }

  /**
   * A {@link #padded(String)} card whose title is {@code titleButton}, which the component with this border puts
   * where the title would be ({@link Card}). The border keeps the title's room, draws no title, and gives the button's
   * text as its title.
   */
  public static BoldTitledBorder padded(AbstractButton titleButton) {
    return new BoldTitledBorder(titleButton.getText(), titleButton, 0, PADDED_PADDING, PADDED_PADDING,
        PADDED_TITLE_GAP);
  }

  /**
   * This {@link #padded} card, compact ({@link Card#compact}): its content {@value #COMPACT_TITLE_GAP} px under its
   * title and {@value #COMPACT_PADDING_Y} px above its outline below, in place of 9 and 12, and as far below its
   * outline above without a title. The room at its sides stays. A new border, with this one's title or title button.
   */
  public BoldTitledBorder compact() {
    if (margin != 0) {
      throw new IllegalStateException("Only a padded card is made compact");
    }
    return new BoldTitledBorder(super.getTitle(), titleButton, margin, padding, COMPACT_PADDING_Y, COMPACT_TITLE_GAP);
  }

  /** The room between the title and the content, before scaling. */
  int titleGap() {
    return titleGap;
  }

  /** The title: the text of the button standing in for it, if there is one. */
  @Override
  public String getTitle() {
    return titleButton != null ? titleButton.getText() : super.getTitle();
  }

  /** Whether the box is drawn as a card: FragPipe's theme is in use. */
  public static boolean isCard() {
    return FragPipeTheme.isActive();
  }

  @Override
  protected Font getFont(Component c) {
    if (isCard()) {
      final Font f = UIManager.getFont(FragPipeTheme.KEY_CARD_TITLE_FONT);
      if (f != null) {
        return heavierThanText(f) ? f : f.deriveFont(Font.BOLD);
      }
    }
    return super.getFont(c).deriveFont(Font.BOLD);
  }

  /**
   * Whether {@code f} stands out from body text: it is bold, or it is a face of its own, as FlatLaf's semibold font is
   * where the platform has one. Where it has none, as on a Linux desktop without Lato, Ubuntu or Montserrat, FlatLaf
   * gives the default font in its plain style.
   */
  private static boolean heavierThanText(Font f) {
    if (f.isBold()) {
      return true;
    }
    final Font text = UIManager.getFont("defaultFont");
    return text == null || !f.getFamily().equals(text.getFamily());
  }

  /** The font the title is drawn in on {@code c}. */
  public Font titleFont(Component c) {
    return getFont(c);
  }

  @Override
  public Insets getBorderInsets(Component c, Insets insets) {
    if (!isCard()) {
      super.getBorderInsets(c, insets);
      if (padding != PADDING || paddingY != PADDING) {
        // a padded card's content has no layout insets around it: the room they would add
        final int more = UIScale.scale(padding - PADDING);
        final int moreY = UIScale.scale(paddingY - PADDING);
        insets.set(insets.top + moreY, insets.left + more, insets.bottom + moreY, insets.right + more);
      }
      return insets;
    }
    final int edge = UIScale.scale(margin) + line();
    final int room = UIScale.scale(padding);
    final int roomY = UIScale.scale(paddingY);
    insets.left = edge + room;
    insets.right = edge + room;
    insets.bottom = edge + roomY;
    insets.top = hasTitle()
        ? edge + UIScale.scale(TITLE_TOP) + c.getFontMetrics(getFont(c)).getHeight() + UIScale.scale(titleGap)
        : edge + roomY;
    return insets;
  }

  @Override
  public int getBaseline(Component c, int width, int height) {
    if (!isCard()) {
      return super.getBaseline(c, width, height);
    }
    if (!hasTitle()) {
      return -1;
    }
    return UIScale.scale(margin) + line() + UIScale.scale(TITLE_TOP) + c.getFontMetrics(getFont(c)).getAscent();
  }

  @Override
  public Component.BaselineResizeBehavior getBaselineResizeBehavior(Component c) {
    return isCard() ? Component.BaselineResizeBehavior.CONSTANT_ASCENT : super.getBaselineResizeBehavior(c);
  }

  @Override
  public void paintBorder(Component c, Graphics g, int x, int y, int width, int height) {
    if (!isCard()) {
      if (titleButton == null) {
        super.paintBorder(c, g, x, y, width, height);
        return;
      }
      // the line, with the gap for the title, and no title: the button stands there
      final Color color = getTitleColor();
      setTitleColor(new Color(0, 0, 0, 0));
      try {
        super.paintBorder(c, g, x, y, width, height);
      } finally {
        setTitleColor(color);
      }
      return;
    }
    final int margin = UIScale.scale(this.margin);
    final int line = line();
    final float arc = UIScale.scale((float) ARC);
    final Graphics2D g2 = (Graphics2D) g.create();
    try {
      FlatUIUtils.setRenderingHints(g2);
      final RoundRectangle2D card = new RoundRectangle2D.Float(x + margin, y + margin, width - 2 * margin,
          height - 2 * margin, arc, arc);

      // around the card: the surface it sits on
      final Area around = new Area(new Rectangle(x, y, width, height));
      around.subtract(new Area(card));
      g2.setColor(surfaceBehind(c));
      g2.fill(around);

      // the card between its outline and its content, which paints its own background
      final Insets in = getBorderInsets(c, new Insets(0, 0, 0, 0));
      final Area ring = new Area(card);
      ring.subtract(new Area(new Rectangle(x + in.left, y + in.top, width - in.left - in.right,
          height - in.top - in.bottom)));
      final Color fill = UIManager.getColor(FragPipeTheme.KEY_CARD_BACKGROUND);
      g2.setColor(fill != null ? fill : Color.WHITE);
      g2.fill(ring);

      g2.setColor(FragPipeTheme.borderColor(Color.LIGHT_GRAY));
      g2.setStroke(new BasicStroke(line));
      g2.draw(new RoundRectangle2D.Float(x + margin + line / 2f, y + margin + line / 2f, width - 2 * margin - line,
          height - 2 * margin - line, arc, arc));

      if (hasTitle() && titleButton == null) {
        final Font font = getFont(c);
        final FontMetrics fm = c.getFontMetrics(font);
        g2.setFont(font);
        g2.setColor(titleColor(c));
        g2.clip(card);
        final int tx = x + margin + UIScale.scale(TITLE_LEFT);
        final int ty = y + margin + line + UIScale.scale(TITLE_TOP) + fm.getAscent();
        if (c instanceof JComponent) {
          FlatUIUtils.drawString((JComponent) c, g2, getTitle(), tx, ty);
        } else {
          g2.drawString(getTitle(), tx, ty);
        }
      }
    } finally {
      g2.dispose();
    }
  }

  private boolean hasTitle() {
    return getTitle() != null && !getTitle().isEmpty();
  }

  /** The title's color: grayed out, as a plain titled border's, when the box is disabled. */
  private Color titleColor(Component c) {
    if (!c.isEnabled()) {
      final Color disabled = UIManager.getColor("Label.disabledForeground");
      if (disabled != null) {
        return disabled;
      }
    }
    Color color = getTitleColor();
    if (color == null) {
      color = UIManager.getColor("TitledBorder.titleColor");
    }
    return color != null ? color : c.getForeground();
  }

  /** The background of what a card sits on: the first opaque container around it. */
  private static Color surfaceBehind(Component c) {
    for (Container p = c.getParent(); p != null; p = p.getParent()) {
      if (!(p instanceof JComponent) || ((JComponent) p).isOpaque()) {
        return p.getBackground();
      }
    }
    final Color page = UIManager.getColor("Panel.background");
    return page != null ? page : c.getBackground();
  }

  private static int line() {
    return Math.max(1, UIScale.scale(1));
  }
}
