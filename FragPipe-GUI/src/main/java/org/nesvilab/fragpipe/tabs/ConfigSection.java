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
import java.awt.Container;
import java.awt.Font;
import java.awt.Graphics;
import java.awt.Graphics2D;
import java.awt.Rectangle;
import java.awt.geom.Area;
import java.awt.geom.RoundRectangle2D;
import javax.swing.JComponent;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.UIManager;
import net.miginfocom.layout.AC;
import net.miginfocom.layout.CC;
import net.miginfocom.layout.LC;
import net.miginfocom.swing.MigLayout;
import org.nesvilab.fragpipe.theme.FragPipeTheme;

/**
 * A section of the Config tab: a white box with a thin rounded outline, its title in a shaded band across its top, and
 * its content under the band ({@link #body}). The band can hold something at its right edge too ({@link #setAside}),
 * such as the Engines section's count. The content always shows: no section folds.
 *
 * <p>The section paints its own surface, white, and the page around its rounded corners, so it is opaque: a field in
 * it fills its rounded corners with the section's white. What is added to the body is best see-through
 * ({@code setOpaque(false)}): a plain panel takes the page's background ({@code SurfacePanelUI}), not the section's.
 * It is not a titled border, so the rule that the outermost titled box on a page has a bold title does not reach it;
 * its title is bold all the same, in the cards' title font.
 */
final class ConfigSection extends JPanel {

  /** Diameter of the rounded corners, before scaling: those of the cards on the other tabs. */
  private static final int ARC = 10;

  private final JPanel band;
  private final JLabel title;
  private final JPanel body;

  /** A section titled {@code titleText}, its content padded {@code bodyInsets} (MigLayout insets, before scaling). */
  ConfigSection(String titleText, String bodyInsets) {
    super(new MigLayout(new LC().insets("1").fillX().hideMode(3).wrapAfter(1).gridGap("0", "0"),
        new AC().grow().fill()));
    setOpaque(true);
    // set in code, so that SurfacePanelUI leaves it: the fields in the section fill their corners with it
    setBackground(new Color(cardBackground().getRGB()));

    title = new JLabel(titleText);
    title.setFont(titleFont(title.getFont()));
    band = new JPanel(new MigLayout(new LC().insets("8 14 8 14").fillX().gridGap("rel", "0"), new AC(),
        new AC().align("center")));
    band.setOpaque(false);
    band.add(title);

    body = new JPanel(new MigLayout(new LC().insets(bodyInsets).fillX().hideMode(3).wrapAfter(1).gridGapY("para"),
        new AC().grow().fill()));
    body.setOpaque(false);

    add(band);
    add(body);
  }

  /** The panel the section's content goes in: one block under the other, each as wide as the section, 16 px apart. */
  JPanel body() {
    return body;
  }

  /** The band across the top, which holds the title and what is at its right edge. */
  JPanel band() {
    return band;
  }

  /** The section's title, in the band. */
  JLabel title() {
    return title;
  }

  /** Puts {@code aside} at the right edge of the band, on the title's line. */
  void setAside(Component aside) {
    band.add(aside, new CC().pushX().alignX("right"));
  }

  @Override
  protected void paintComponent(Graphics g) {
    final Graphics2D g2 = (Graphics2D) g.create();
    try {
      FlatUIUtils.setRenderingHints(g2);
      final int w = getWidth();
      final int h = getHeight();
      final float line = Math.max(1, UIScale.scale(1));
      final float arc = UIScale.scale((float) ARC);
      final RoundRectangle2D box = new RoundRectangle2D.Float(0, 0, w, h, arc, arc);

      // the page around the rounded corners
      final Area around = new Area(new Rectangle(0, 0, w, h));
      around.subtract(new Area(box));
      g2.setColor(surfaceBehind());
      g2.fill(around);

      g2.setColor(cardBackground());
      g2.fill(box);

      // the band, across the top inside the outline, and the line under it
      final int bandBottom = band.getY() + band.getHeight();
      final Area bandArea = new Area(box);
      bandArea.intersect(new Area(new Rectangle(0, 0, w, bandBottom)));
      g2.setColor(bandBackground());
      g2.fill(bandArea);
      g2.setColor(FragPipeTheme.borderColor(Color.LIGHT_GRAY));
      g2.fill(new Rectangle(0, bandBottom - (int) line, w, (int) line));

      g2.setStroke(new BasicStroke(line));
      g2.draw(new RoundRectangle2D.Float(line / 2, line / 2, w - line, h - line, arc, arc));
    } finally {
      g2.dispose();
    }
  }

  /** The white of a card. */
  static Color cardBackground() {
    final Color c = UIManager.getColor(FragPipeTheme.KEY_CARD_BACKGROUND);
    return c != null ? c : Color.WHITE;
  }

  /** The shade of the band across a section's top. */
  static Color bandBackground() {
    final Color c = UIManager.getColor("FragPipe.section.bandBackground");
    return c != null ? c : new Color(0xF3F5F8);
  }

  /** The font of a section's title: the cards' title font, bold where the theme's is not heavier than text. */
  static Font titleFont(Font fallback) {
    final Font f = UIManager.getFont(FragPipeTheme.KEY_CARD_TITLE_FONT);
    return f != null ? f : fallback.deriveFont(Font.BOLD, fallback.getSize2D() + 2);
  }

  /** The background of what the section sits on: the first opaque container around it. */
  private Color surfaceBehind() {
    for (Container p = getParent(); p != null; p = p.getParent()) {
      if (!(p instanceof JComponent) || ((JComponent) p).isOpaque()) {
        return p.getBackground();
      }
    }
    final Color page = UIManager.getColor("Panel.background");
    return page != null ? page : getBackground();
  }
}
