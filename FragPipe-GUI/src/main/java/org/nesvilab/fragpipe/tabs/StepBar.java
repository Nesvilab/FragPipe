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

import com.formdev.flatlaf.util.UIScale;
import java.awt.Component;
import java.awt.Dimension;
import java.awt.Font;
import java.awt.Graphics;
import java.awt.GridBagLayout;
import java.awt.Insets;
import java.awt.event.MouseAdapter;
import java.awt.event.MouseEvent;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import javax.swing.AbstractButton;
import javax.swing.JPanel;
import javax.swing.SwingUtilities;
import javax.swing.border.Border;
import net.miginfocom.swing.MigLayout;

/**
 * A bar of checkboxes drawn like the sub-tabs of the Special Reports and Quant tabs ({@link SubTabStrip}): a row of
 * left-aligned boxes, each as wide as its checkbox, with labels in bold, as the sub-tabs' methods are. Each cell keeps
 * its checkbox, since any number of them can be checked, and a checked cell is drawn like a selected sub-tab: on the
 * page's background with the accent bar along its top. Clicking anywhere in a cell clicks its checkbox, and the cell
 * shows the checkbox's tooltip.
 */
class StepBar extends JPanel {

  private final List<Cell> cells = new ArrayList<>();

  StepBar(AbstractButton... checkboxes) {
    // The cells at their own widths from the left; whatever width is left over stays empty.
    super(new MigLayout("insets 0, gap 0 0", String.join("", Collections.nCopies(checkboxes.length, "[]")) + "[grow]",
        "[fill]"));
    setOpaque(false);
    setBorder(new LineBelow());
    for (AbstractButton checkbox : checkboxes) {
      final Cell cell = new Cell(checkbox);
      cells.add(cell);
      add(cell);
    }
  }

  /** The cells, in order. */
  List<JPanel> cells() {
    return Collections.unmodifiableList(cells);
  }

  /**
   * The gap under the cells ({@link SubTabStrip#GAP_BELOW}) and the line under the gap, as the sub-tabs have between
   * them and their page: the page starts right under the line. Both are scaled as the UI scale is when laid out.
   */
  private static final class LineBelow implements Border {

    private static int lineHeight() {
      return Math.max(1, UIScale.scale(1));
    }

    @Override
    public Insets getBorderInsets(Component c) {
      return new Insets(0, 0, UIScale.scale(SubTabStrip.GAP_BELOW) + lineHeight(), 0);
    }

    @Override
    public boolean isBorderOpaque() {
      return false;
    }

    @Override
    public void paintBorder(Component c, Graphics g, int x, int y, int width, int height) {
      final int line = lineHeight();
      g.setColor(SubTabStrip.lineColor());
      g.fillRect(x, y + height - line, width, line);
    }
  }

  /** One checkbox, centered in a cell that is drawn like a sub-tab. */
  private static final class Cell extends JPanel {
    private final AbstractButton checkbox;
    private boolean hover;

    Cell(AbstractButton checkbox) {
      super(new GridBagLayout());
      this.checkbox = checkbox;
      setOpaque(false);
      checkbox.setOpaque(false);
      // a font of its own, not the look and feel's, so that a change of look and feel keeps it bold
      final Font font = checkbox.getFont();
      if (font != null) {
        checkbox.setFont(font.deriveFont(Font.BOLD));
      }
      add(checkbox);
      setToolTipText(checkbox.getToolTipText());

      checkbox.addItemListener(e -> repaint());
      checkbox.addPropertyChangeListener("enabled", e -> {
        updateHover();
        repaint();
      });
      checkbox.addPropertyChangeListener(TOOL_TIP_TEXT_KEY, e -> setToolTipText(checkbox.getToolTipText()));

      final MouseAdapter mouse = new MouseAdapter() {
        @Override
        public void mouseClicked(MouseEvent e) {
          // Like the checkbox itself, the cell toggles on the left button only.
          if (e.getSource() == Cell.this && SwingUtilities.isLeftMouseButton(e) && checkbox.isEnabled()) {
            checkbox.doClick(0);
          }
        }

        @Override
        public void mouseEntered(MouseEvent e) {
          updateHover();
        }

        @Override
        public void mouseExited(MouseEvent e) {
          updateHover();
        }
      };
      addMouseListener(mouse);
      checkbox.addMouseListener(mouse);
    }

    /** As wide as the checkbox with a sub-tab's padding and margins, and as tall as a row of sub-tabs. */
    @Override
    public Dimension getPreferredSize() {
      final Dimension d = checkbox.getPreferredSize();
      final int sides = 2 * UIScale.scale(SubTabStrip.MARGIN_X + SubTabStrip.PADDING_X);
      final int ends = 2 * UIScale.scale(SubTabStrip.MARGIN_Y);
      return new Dimension(d.width + sides, Math.max(d.height + ends, UIScale.scale(SubTabStrip.HEIGHT)));
    }

    @Override
    public Dimension getMinimumSize() {
      return getPreferredSize();
    }

    private void updateHover() {
      final boolean now = checkbox.isEnabled() && getMousePosition(true) != null;
      if (now != hover) {
        hover = now;
        repaint();
      }
    }

    @Override
    protected void paintComponent(Graphics g) {
      SubTabStrip.paintBox(g, 0, 0, getWidth(), getHeight(), checkbox.isSelected(),
          SubTabStrip.fill(checkbox.isSelected(), hover));
    }
  }
}
