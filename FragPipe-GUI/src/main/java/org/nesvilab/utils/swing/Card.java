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
import java.awt.Component;
import java.awt.Container;
import java.awt.Dimension;
import java.awt.Font;
import java.awt.Insets;
import java.awt.LayoutManager2;
import java.util.ArrayList;
import java.util.List;
import javax.swing.AbstractButton;
import javax.swing.JPanel;
import javax.swing.SwingUtilities;
import net.miginfocom.layout.AC;
import net.miginfocom.layout.LC;
import net.miginfocom.swing.MigLayout;
import org.nesvilab.fragpipe.theme.Spacing;
import org.nesvilab.fragpipe.theme.StepBadgeIcon;

/**
 * A card for one tool: a {@link BoldTitledBorder#padded padded} {@link BoldTitledBorder}, so the outermost titled box
 * on its page, with what is added to it stacked one under the other, each as wide as the card, 16 px apart
 * ({@code para}): groups ({@link FormGroup}), two columns of them ({@link FormLayouts#columns}), notes ({@link Note}).
 * Its layout has no insets: the border holds the room around the content, 12 px from the outline, and the layout
 * around the card puts the gap between cards. A hidden block takes no room, and a card with no block shown is only its
 * title row, without the 9 px under the title. A {@link #compact} card, for a tool with many settings, has its content
 * 6 px under the title and 8 px above the outline below it, and its blocks 10 px apart.
 *
 * <p>The title may be the tool's own check box (or radio button), such as its Run check box: the card puts the button
 * where its title would be drawn, with its text in the title's font on the title's baseline and its box at the left
 * edge of the content, and keeps the title's room for it, so the button adds no row and no height. The button stays
 * the same component, with its name, value, listeners and tooltip; the card sets only its font, and with a step number
 * its icon ({@link StepBadgeIcon}). The card has no say over what is enabled: the button's own panel enables the card's
 * content as before, and the button is enabled or not as any other component in the card.
 *
 * <p>So the button that turns the tool on must not be inside what it enables. A panel that wires the button to a
 * container ({@code SwingUtils.setEnablementUpdater}, {@code JPanelWithEnablement.updateEnabledStatus}) gives it a
 * block added to the card, never the card itself or another container that holds the button: unchecked, the button
 * would disable itself, and could not be checked again. A toggle outside the card, such as the tab's master toggle,
 * may disable the whole card, button included.
 *
 * <p>Beside the title button the title row may hold one more control ({@link #titleTrailing}), such as a mode that
 * greys out most of the card's settings, on the title's baseline in its own font. It adds no row and no height either.
 *
 * <p>What is added to the card goes into its body, a see-through panel that fills the room inside the border; the
 * title button, and the control beside it, are the card's other children. So the layout of the content never counts
 * the button, which MigLayout does for an external component in its own container: it adds the component's extent,
 * measured from the container's top, to the content's height, and a card with a single row of content came out 8 px
 * taller than with a drawn title.
 *
 * <pre>
 *   Card card = new Card(checkRun, 2);   // the Run check box as the title, with step number 2
 *   JPanel content = FormLayouts.stack(group, FormLayouts.columns(left, right));
 *   card.add(content);
 *   SwingUtils.setEnablementUpdater(this, content, checkRun);  // the content follows the check box, not the card
 * </pre>
 */
public class Card extends JPanel {

  private BoldTitledBorder titled;
  private final AbstractButton titleButton;
  /** What is added to the card, one block under the other; see the class comment. */
  private final JPanel body;
  /** The control on the title row after the title button, or null: see {@link #titleTrailing}. */
  private Component trailing;
  /** The component of the content whose left edge {@link #trailing} starts at, or null. */
  private Component trailingAlign;
  /** Where {@link #trailing} started at the last layout, from the content's left edge: the card's width counts it. */
  private int trailingOffset;

  /** A card titled {@code title}. */
  public Card(String title) {
    this(BoldTitledBorder.padded(title), null);
  }

  /**
   * A card with no title: the outline, with what is added to it 12 px inside on every side, the top too. For a tool
   * whose Run check box sits outside the card and names the tool, as TMT-Integrator's on Quant › DDA Isobaric does.
   */
  public Card() {
    this((String) null);
  }

  /** A card whose title is {@code titleButton}, a check box or radio button: see the class comment. */
  public Card(AbstractButton titleButton) {
    this(titleButton, 0);
  }

  /**
   * A card whose title is {@code titleButton}, with {@code step}, the step's place in the run order, in a circle
   * between its box and its text ({@link StepBadgeIcon}); {@code step} 0 for none.
   */
  public Card(AbstractButton titleButton, int step) {
    this(BoldTitledBorder.padded(titleButton), titleButton);
    if (step > 0) {
      titleButton.setIcon(new StepBadgeIcon(titleButton, step));
    }
  }

  private Card(BoldTitledBorder titled, AbstractButton titleButton) {
    super(null);
    this.titled = titled;
    this.titleButton = titleButton;
    body = new JPanel(new MigLayout(bodyLayout("para"), new AC().grow().fill()));
    body.setOpaque(false); // the card paints its own surface
    setLayout(new TitleLayout());
    setBorder(titled);
    super.addImpl(body, null, -1);
    if (titleButton != null) {
      // a font of its own, not the look and feel's, so that a change of look and feel keeps it
      final Font font = titled.titleFont(this);
      titleButton.setFont(font.deriveFont(font.getStyle(), font.getSize2D()));
      super.addImpl(titleButton, null, -1); // in the room the border keeps for the title
    }
  }

  /** The body's layout: the blocks one under the other, {@code gapY} apart. */
  private static LC bodyLayout(String gapY) {
    return new LC().insets("0").fillX().hideMode(3).wrapAfter(1).gridGapY(gapY);
  }

  /**
   * Makes the card compact, for a tool with many settings, as IonQuant's on Quant › DDA MS1: its content 6 px under
   * the title and 8 px above the outline below it ({@link BoldTitledBorder#compact}), in place of 9 and 12, and its
   * blocks 10 px apart ({@link Spacing#COMPACT_PARA}) in place of 16. The room at its sides stays. The groups in it are
   * made compact on their own ({@link FormGroup#compact}).
   */
  public Card compact() {
    titled = titled.compact();
    setBorder(titled);
    ((MigLayout) body.getLayout()).setLayoutConstraints(bodyLayout(String.valueOf(Spacing.COMPACT_PARA)));
    revalidate();
    return this;
  }

  /**
   * Puts {@code c} on the title row, after the title button, on the title's baseline, in place of what was there: a
   * control that belongs with the title, such as a mode that greys out most of the card's settings. It starts where
   * {@code alignWith}, a component of the card's content, starts, such as the first field of a group, so that it stands
   * in the content's control column, as a field stands after its label; but never closer to the button than 16 px
   * ({@code para}), where it stands too while {@code alignWith} is null or hidden. Like the button, it is the card's
   * own child, adds no row and no height, and keeps its font. It is enabled as any other component in the card: what
   * enables the content does not reach it, so its panel wires it on its own. In the look without FragPipe's theme,
   * the outline's top line runs behind it. {@code c} null takes the control away.
   *
   * @throws IllegalStateException if the card's title is not a button
   */
  public Card titleTrailing(Component c, Component alignWith) {
    if (titleButton == null) {
      throw new IllegalStateException("Only a card titled by a button has a title row to share");
    }
    if (trailing != null) {
      super.remove(trailing);
    }
    trailing = c;
    trailingAlign = alignWith;
    trailingOffset = 0;
    if (c != null) {
      super.addImpl(c, null, -1);
    }
    revalidate();
    repaint();
    return this;
  }

  /** The control on the title row after the title button, or null: see {@link #titleTrailing}. */
  public Component titleTrailing() {
    return trailing;
  }

  /** Adds {@code comp} to the card's body, under what is there: see the class comment. */
  @Override
  protected void addImpl(Component comp, Object constraints, int index) {
    body.add(comp, constraints, index);
  }

  /** Removes {@code comp} from the card's body, or the card's own child {@code comp}. */
  @Override
  public void remove(Component comp) {
    if (comp != null && comp.getParent() == body) {
      body.remove(comp);
    } else {
      if (comp != null && comp == trailing) {
        trailing = null;
        trailingAlign = null;
      }
      super.remove(comp);
    }
  }

  /**
   * Removes what was added to the card, so that the card can be filled again; the body, the title button and the
   * control beside it stay. An index, as for {@code remove(int)} and {@code getComponent(int)}, counts the card's own
   * children, the body, the button and the control beside it.
   */
  @Override
  public void removeAll() {
    body.removeAll();
  }

  /** The button standing in for the title, or null for a title the border draws or for no title. */
  public AbstractButton titleButton() {
    return titleButton;
  }

  /** The card's border. */
  public BoldTitledBorder titled() {
    return titled;
  }

  /**
   * The card's own layout: the body fills the room inside the border, and the title button sits on the title's
   * baseline, its box at the content's left edge, with the control beside it, if any, on the same baseline
   * ({@link #titleTrailing}). The card is the body's size plus the border, and at least as wide as the title row needs;
   * as with the MigLayout it had before, it has no maximum and aligns to the left.
   */
  private final class TitleLayout implements LayoutManager2 {

    @Override
    public void layoutContainer(Container parent) {
      final Insets in = getInsets();
      body.setBounds(in.left, in.top, Math.max(0, getWidth() - in.left - in.right),
          Math.max(0, getHeight() - in.top - in.bottom));
      if (titleButton != null) {
        final Dimension pref = titleButton.getPreferredSize();
        final int baseline = titled.getBaseline(Card.this, getWidth(), getHeight());
        final int own = titleButton.getBaseline(pref.width, pref.height);
        final int y = baseline >= 0 && own >= 0 ? baseline - own : in.top - pref.height;
        titleButton.setBounds(in.left, y, Math.max(0, Math.min(pref.width, getWidth() - in.left - in.right)),
            pref.height);
        if (trailing != null && trailing.isVisible()) {
          final Dimension tp = trailing.getPreferredSize();
          int x = titleButton.isVisible() ? in.left + pref.width + UIScale.scale(Spacing.PARA) : in.left;
          x = Math.max(x, contentX(trailingAlign));
          if (x - in.left != trailingOffset) {
            // the card's width counts where the control starts, known only now: worked out again once this is done
            trailingOffset = x - in.left;
            SwingUtilities.invokeLater(Card.this::revalidate);
          }
          final int tb = trailing.getBaseline(tp.width, tp.height);
          final int ty = baseline >= 0 && tb >= 0 ? baseline - tb : y + (pref.height - tp.height) / 2;
          trailing.setBounds(x, ty, Math.max(0, Math.min(tp.width, getWidth() - in.right - x)), tp.height);
        }
      }
    }

    /**
     * Where {@code c}, a component of the body, starts, in the card's coordinates, or -1 when {@code c} is null, hidden
     * or not in the body. The containers from the body down to {@code c} are laid out first, top down, as the card's
     * own layout has just sized the body and theirs comes only after it: they are laid out again, at the same sizes,
     * as the card is validated.
     */
    private int contentX(Component c) {
      if (c == null || !c.isVisible()) {
        return -1;
      }
      final List<Container> path = new ArrayList<>();
      for (Container p = c.getParent(); p != null && p != Card.this; p = p.getParent()) {
        if (!p.isVisible()) {
          return -1;
        }
        path.add(p);
      }
      if (path.isEmpty() || path.get(path.size() - 1) != body) {
        return -1;
      }
      for (int i = path.size() - 1; i >= 0; i--) {
        path.get(i).doLayout();
      }
      return SwingUtilities.convertPoint(c.getParent(), c.getX(), 0, Card.this).x;
    }

    @Override
    public Dimension preferredLayoutSize(Container parent) {
      return withBorder(body.getPreferredSize());
    }

    @Override
    public Dimension minimumLayoutSize(Container parent) {
      return withBorder(body.getMinimumSize());
    }

    @Override
    public Dimension maximumLayoutSize(Container target) {
      return new Dimension(Integer.MAX_VALUE, Integer.MAX_VALUE);
    }

    /**
     * {@code content} with the border around it, at least as wide as the title row needs: the title button, and the
     * control beside it 16 px after it, or further on where the last layout put it, in line with its field. With
     * nothing shown under the title, such as a tool's settings hidden while another tool is picked, the card is its
     * title row: the gap that sets the content off from the title goes, so that no blank band is left under the title.
     */
    private Dimension withBorder(Dimension content) {
      final Insets in = getInsets();
      int w = content.width;
      if (titleButton != null) {
        int title = titleButton.isVisible() ? titleButton.getPreferredSize().width : 0;
        if (trailing != null && trailing.isVisible()) {
          title = Math.max(title > 0 ? title + UIScale.scale(Spacing.PARA) : 0, trailingOffset)
              + trailing.getPreferredSize().width;
        }
        w = Math.max(w, title);
      }
      int h = in.top + content.height + in.bottom;
      final String title = titled.getTitle();
      if (content.height == 0 && BoldTitledBorder.isCard() && title != null && !title.isEmpty()) {
        h -= UIScale.scale(titled.titleGap());
      }
      return new Dimension(in.left + w + in.right, h);
    }

    @Override
    public float getLayoutAlignmentX(Container target) {
      return 0;
    }

    @Override
    public float getLayoutAlignmentY(Container target) {
      return 0;
    }

    @Override
    public void addLayoutComponent(Component comp, Object constraints) {
    }

    @Override
    public void addLayoutComponent(String name, Component comp) {
    }

    @Override
    public void removeLayoutComponent(Component comp) {
    }

    @Override
    public void invalidateLayout(Container target) {
    }
  }

  /** Whether {@code c} is the button standing in for a card's title. */
  public static boolean isTitleButton(Component c) {
    return c instanceof AbstractButton && c.getParent() instanceof Card
        && ((Card) c.getParent()).titleButton == c;
  }
}
