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

import java.awt.Component;
import java.awt.Container;
import javax.swing.JPanel;
import net.miginfocom.layout.AC;
import net.miginfocom.layout.CC;
import net.miginfocom.layout.LC;
import net.miginfocom.swing.MigLayout;
import org.nesvilab.fragpipe.theme.Spacing;

/**
 * The layouts around the cards and groups of a tab built to FragPipe's spacing scale ({@link Spacing}): the page,
 * the slim bar of its master toggle, two columns, a stack. The panels made here are see-through and unnamed, and
 * take the components given as they are. Nothing reflows: two columns stay two columns at any width. A block shown or
 * hidden after the panel is built goes through {@link #setShown}, and a shown label whose new text changes its height
 * through {@link #relayout}.
 *
 * <pre>
 *   setLayout(FormLayouts.page());                      // on the tab's own panel
 *   add(FormLayouts.toggleBar(logo, checkRun, checkDigestOnly));
 *   add(cardCommon);                                    // a Card
 *   add(FormLayouts.columns(FormLayouts.stack(cardA, cardB), FormLayouts.stack(cardC)));
 * </pre>
 */
public final class FormLayouts {

  private FormLayouts() {
  }

  /**
   * The layout of a tab's page: its insets ({@link Spacing#PAGE_INSETS}), and what is added stacked one under the
   * other, each as wide as the page, 16 px apart: the toggle bar, cards, columns of cards.
   */
  public static MigLayout page() {
    return new MigLayout(new LC().insets(Spacing.PAGE_INSETS).fillX().hideMode(3).wrapAfter(1).gridGapY("para"),
        new AC().grow().fill());
  }

  /**
   * Two blocks side by side in two columns of equal width, 16 px apart, both at the top: groups in a card, or stacks
   * of cards on a page. A wider page widens both columns evenly.
   */
  public static JPanel columns(Component left, Component right) {
    return columns(left, right, false);
  }

  /** As {@link #columns(Component, Component)}; {@code sameHeight} stretches both blocks to the taller one's height. */
  public static JPanel columns(Component left, Component right, boolean sameHeight) {
    return columns(left, right, sameHeight, "para");
  }

  /**
   * As {@link #columns(Component, Component)}, with {@code gap} between the columns, a MigLayout gap such as
   * {@code "32"} (logical pixels), in place of 16 px.
   */
  public static JPanel columns(Component left, Component right, String gap) {
    return columns(left, right, false, gap);
  }

  /**
   * As {@link #columns(Component, Component, boolean)}, with {@code gap} between the columns, a MigLayout gap such as
   * {@code "32"} (logical pixels), in place of 16 px.
   */
  public static JPanel columns(Component left, Component right, boolean sameHeight, String gap) {
    final JPanel p = new JPanel(new MigLayout(new LC().insets("0").fill().hideMode(3).gridGapX(gap),
        new AC().grow().fill().sizeGroup("column").gap(gap).grow().fill().sizeGroup("column"),
        new AC().align(sameHeight ? "fill" : "top")));
    p.setOpaque(false);
    p.add(left, sameHeight ? new CC().grow() : new CC().growX());
    p.add(right, sameHeight ? new CC().grow() : new CC().growX());
    return p;
  }

  /** Blocks one under the other, each as wide as the stack and at its own height, 16 px apart: a column of cards. */
  public static JPanel stack(Component... blocks) {
    return stack("para", blocks);
  }

  /**
   * As {@link #stack(Component...)}, with {@code gap} between the blocks, a MigLayout gap such as {@code "24"}
   * (logical pixels), in place of 16 px.
   */
  public static JPanel stack(String gap, Component... blocks) {
    final JPanel p = new JPanel(new MigLayout(new LC().insets("0").fillX().hideMode(3).wrapAfter(1)
        .gridGapY(gap), new AC().grow().fill()));
    p.setOpaque(false);
    for (Component c : blocks) {
      p.add(c);
    }
    return p;
  }

  /**
   * As {@link #stack(Component...)}, with the last block at the bottom of the stack: when the stack is stretched taller
   * than it asks to be, as beside a taller column ({@link #columns(Component, Component, boolean)}), the height left
   * goes above the last block, on top of the 16 px. The last block then ends level with the column beside it.
   */
  public static JPanel stackToBottom(Component... blocks) {
    final JPanel p = stack(blocks);
    if (blocks.length > 1) {
      // The last row takes the height left, and its block sits at the row's bottom at its own height.
      final MigLayout mig = (MigLayout) p.getLayout();
      mig.setLayoutConstraints(((LC) mig.getLayoutConstraints()).fill());
      mig.setRowConstraints(new AC().index(blocks.length - 1).grow());
      mig.setComponentConstraints(blocks[blocks.length - 1], new CC().alignY("bottom"));
    }
    return p;
  }

  /**
   * Lays out {@code panel} around {@code blocks}, one under the other, each as wide as the panel, 6 px apart, with no
   * insets: a tool's own panel around its card, or a section of a card around its header and rows. The blocks go in
   * the panel rather than in its place, so each control stays under the panel that owns it, for its name and for what
   * the panel looks up in itself.
   */
  public static void fill(JPanel panel, Component... blocks) {
    panel.setLayout(new MigLayout(new LC().insets("0").fillX().wrapAfter(1).gridGapY("rel"), new AC().grow().fill()));
    for (Component c : blocks) {
      panel.add(c);
    }
  }

  /**
   * A tab's master toggles as a slim bar: {@code toggles}, such as "Run MSFragger", 16 px apart, and {@code trailing}
   * at the right edge (null for none), such as the tool's logo. A view that goes with the toggles, such as the
   * Validation tab's diagram of steps after "Run validation tools", is passed among them.
   */
  public static JPanel toggleBar(Component trailing, Component... toggles) {
    final JPanel p = new JPanel(new MigLayout(new LC().insets("0").fillX().hideMode(3).gridGapX("para"),
        new AC(), new AC().align("center")));
    p.setOpaque(false);
    for (Component c : toggles) {
      p.add(c);
    }
    if (trailing != null) {
      p.add(trailing, new CC().pushX().alignX("right"));
    }
    return p;
  }

  /**
   * Components, such as check boxes, in a grid of {@code columns} columns, filled row by row: columns 16 px apart, rows
   * 6 px apart, each column as wide as its widest component.
   */
  public static JPanel grid(int columns, Component... components) {
    final JPanel p = new JPanel(new MigLayout(new LC().insets("0").hideMode(3).wrapAfter(columns)
        .gridGap("para", "rel")));
    p.setOpaque(false);
    for (Component c : components) {
      p.add(c);
    }
    return p;
  }

  /**
   * Shows or hides {@code c}, as {@code c.setVisible(shown)} does, then lays the page out again ({@link #relayout}),
   * so that the page makes room for {@code c} or closes the gap it leaves. Does nothing when {@code c} is already
   * shown or hidden as asked. Use it for every show or hide after the panel is built.
   * <p>
   * {@code setVisible} alone can clip a card or leave a blank band. It marks {@code c}'s parent for a new layout, but
   * the containers above only up to the first one already marked. A text edit marks every container above the field
   * and lays out only the field, its own validate root. A MigLayout asked for its size while its container is marked
   * keeps what it measured until the container is marked again ({@code invalidateLayout}). So after a text edit and a
   * size query, the MigLayouts of the containers the text edit had already marked lay {@code c}'s block out at its old
   * height: MSBooster's Custom model box on the Validation tab was clipped.
   */
  public static void setShown(Component c, boolean shown) {
    if (c.isVisible() == shown) {
      return;
    }
    c.setVisible(shown);
    relayout(c);
  }

  /**
   * Marks every container above {@code c}, up to and including its validate root (the page's scroll pane), for a new
   * layout, and lays them out again, so that each one measures {@code c} anew. Call it after a change to a shown
   * component that can make it taller or shorter, such as a {@code setText} that changes a label's number of lines:
   * the label's own {@code revalidate} meets the same trap as {@code setVisible} ({@link #setShown}).
   */
  public static void relayout(Component c) {
    for (Container p = c.getParent(); p != null; p = p.getParent()) {
      p.invalidate(); // marks p's layout too, whether or not p was marked already
      if (p.isValidateRoot()) {
        break;
      }
    }
    final Container parent = c.getParent();
    if (parent != null) {
      // already scheduled by a Swing component's setVisible or setText; kept for a component that schedules nothing
      parent.revalidate();
    }
  }
}
