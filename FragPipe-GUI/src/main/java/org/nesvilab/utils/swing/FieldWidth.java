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
import java.awt.FontMetrics;
import javax.swing.JComponent;
import javax.swing.JFormattedTextField;
import javax.swing.JSpinner;
import javax.swing.JTextField;
import net.miginfocom.layout.CC;

/**
 * How wide a field is in a form ({@link FormGroup}, {@link HeaderGrid}), by what it holds rather than by its value:
 * a number is {@value #NUMBER_DIGITS} digits wide, a short text {@value #SHORT_CHARS}, and only a path, a command line
 * or a free-text list fills the width it is given. A spinner or formatted field is a {@link #NUMBER} and a text field
 * {@link #SHORT} unless {@link #set} says otherwise; anything else keeps its own width ({@link #NATURAL}). A field
 * whose values are known to be shorter, such as the residues an enzyme cuts, may be given a width in digits of its own
 * ({@link #setChars}), and a field that lines up with other components, such as a short text in a column of number
 * spinners, the width measured from them ({@link #setPx}). A field that fills may be given the digits it needs at the
 * least, such as a list whose usual values do not fit a short text ({@link #setChars} on a {@link #FILL} field), and the
 * digits it stops growing at, such as a short list with a button after it that would otherwise stretch across a wide
 * window ({@link #setMaxChars}). The width is a layout constraint ({@link #apply}): the field itself, its value and its
 * columns are left as they are.
 */
public enum FieldWidth {

  /** A number: {@value #NUMBER_DIGITS} digits, with a spinner's buttons. */
  NUMBER(7),
  /** A short text: {@value #SHORT_CHARS} digits wide. */
  SHORT(18),
  /** A path, a command line or a free-text list: at least as wide as a short text, and as wide as its cell. */
  FILL(18),
  /** The component's own width: combo boxes, check boxes, buttons. */
  NATURAL(0);

  /** Digits of a {@link #NUMBER}. */
  public static final int NUMBER_DIGITS = 7;
  /** Characters of a {@link #SHORT} text, as digits. */
  public static final int SHORT_CHARS = 18;
  private static final String KEY = FieldWidth.class.getName();
  private static final String KEY_CHARS = KEY + ".chars";
  private static final String KEY_PX = KEY + ".px";
  private static final String KEY_MAX_CHARS = KEY + ".maxChars";
  /** Columns between the two widths {@link #px(Component, int)} measures a column's width from. */
  private static final int COLUMN_PROBE = 100;
  private final int chars;

  FieldWidth(int chars) {
    this.chars = chars;
  }

  /** Gives {@code c} the width {@code width} wherever a form lays it out, and returns {@code c}. */
  public static <T extends JComponent> T set(T c, FieldWidth width) {
    c.putClientProperty(KEY, width);
    return c;
  }

  /**
   * Gives {@code c}, a text field or spinner, a fixed width of {@code chars} digits wherever a form lays it out, in
   * place of the width for its kind, and returns {@code c}. A field {@link #set} to {@link #FILL} still fills: it is
   * at least {@code chars} digits wide, in place of the {@value #SHORT_CHARS} of its kind.
   */
  public static <T extends JComponent> T setChars(T c, int chars) {
    c.putClientProperty(KEY_CHARS, chars);
    return c;
  }

  /**
   * Caps {@code c}, a text field {@link #set} to {@link #FILL}, at {@code chars} digits wherever a form lays it out, and
   * returns {@code c}: it fills its cell up to that width, and what follows it in its cell stays right after it. Its
   * least width is unchanged, so the cap never widens a form. No effect on a field that does not fill.
   */
  public static <T extends JComponent> T setMaxChars(T c, int chars) {
    c.putClientProperty(KEY_MAX_CHARS, chars);
    return c;
  }

  /**
   * Gives {@code c} a fixed width of {@code px} pixels at the current scale wherever a form lays it out, in place of
   * the width for its kind, and returns {@code c}: a width measured from other components, such as a text field as
   * wide as the number spinners in its column ({@link #px(Component, int)}).
   */
  public static <T extends JComponent> T setPx(T c, int px) {
    c.putClientProperty(KEY_PX, px);
    return c;
  }

  /** The width a form gives {@code c}: the one {@link #set} gave it, else the one for its kind. */
  public static FieldWidth of(Component c) {
    if (c instanceof JComponent && ((JComponent) c).getClientProperty(KEY) instanceof FieldWidth) {
      return (FieldWidth) ((JComponent) c).getClientProperty(KEY);
    }
    if (c instanceof JSpinner || c instanceof JFormattedTextField) {
      return NUMBER;
    }
    if (c instanceof JTextField) {
      return SHORT;
    }
    return NATURAL;
  }

  /**
   * The width, in pixels, {@code c} takes at this width: its text field's room for {@link #chars} digits, its
   * padding and border, and a spinner's buttons. 0 for {@link #NATURAL}, and for a component with no text field.
   */
  public int px(Component c) {
    return px(c, chars);
  }

  /**
   * The width, in pixels, of {@code c} with room for {@code chars} digits: see {@link #px(Component)}. 0 for no
   * digits, and for a component with no text field.
   */
  public static int px(Component c, int chars) {
    final JTextField tf = textField(c);
    if (chars <= 0 || tf == null) {
      return 0;
    }
    final int columns = tf.getColumns();
    final FontMetrics fm = tf.getFontMetrics(tf.getFont());
    try {
      // A column is an 'm' wide: the difference to a digit comes off again. The column width is the one
      // the preferred size uses, measured from it at widths no minimum width reaches: a text field keeps
      // the 'm' it first measured, while the font metrics change once it is on a scaled screen (an 'm' of
      // Dialog 12 is 11 px off screen and 9 px at 175 %), so the 'm' of the metrics would not match it.
      tf.setColumns(chars + 2 * COLUMN_PROBE);
      final int wide = c.getPreferredSize().width;
      tf.setColumns(chars + COLUMN_PROBE);
      final int column = (wide - c.getPreferredSize().width) / COLUMN_PROBE;
      tf.setColumns(chars);
      return c.getPreferredSize().width - chars * (column - fm.charWidth('0'));
    } finally {
      tf.setColumns(columns);
    }
  }

  /**
   * Puts the width of {@code c} on {@code cc}, its constraint in a MigLayout, and returns {@code cc}: the pixels
   * {@link #setPx} gave it, else the digits {@link #setChars} gave it (at the least, for a field that fills), else the
   * width {@link #of} it. A field that fills stops at the digits {@link #setMaxChars} gave it.
   */
  public static CC apply(CC cc, Component c) {
    final Object ownPx = c instanceof JComponent ? ((JComponent) c).getClientProperty(KEY_PX) : null;
    if (ownPx instanceof Integer && (Integer) ownPx > 0) {
      return cc.width(ownPx + "px!");
    }
    final Object own = c instanceof JComponent ? ((JComponent) c).getClientProperty(KEY_CHARS) : null;
    final FieldWidth width = of(c);
    if (own instanceof Integer && px(c, (Integer) own) > 0) {
      final int px = px(c, (Integer) own);
      return width == FILL ? fill(cc, c, px) : cc.width(px + "px!");
    }
    final int px = width.px(c);
    if (px <= 0) {
      return cc;
    }
    if (width == FILL) {
      return fill(cc, c, px);
    }
    return cc.width(px + "px!");
  }

  /**
   * {@code cc} at least {@code px} wide, and as wide as its cell, up to the digits {@link #setMaxChars} gave {@code c}
   * when they are wider than {@code px}.
   */
  private static CC fill(CC cc, Component c, int px) {
    final Object max = c instanceof JComponent ? ((JComponent) c).getClientProperty(KEY_MAX_CHARS) : null;
    final int maxPx = max instanceof Integer ? px(c, (Integer) max) : 0;
    return cc.width(px + "px:" + px + "px" + (maxPx > px ? ":" + maxPx + "px" : "")).growX().pushX();
  }

  private static JTextField textField(Component c) {
    if (c instanceof JSpinner) {
      final JComponent editor = ((JSpinner) c).getEditor();
      return editor instanceof JSpinner.DefaultEditor ? ((JSpinner.DefaultEditor) editor).getTextField() : null;
    }
    return c instanceof JTextField ? (JTextField) c : null;
  }
}
