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
import java.awt.Dialog;
import java.awt.Dialog.ModalityType;
import java.awt.Dimension;
import java.awt.Insets;
import java.awt.Window;
import java.awt.event.HierarchyEvent;
import java.util.Locale;
import javax.swing.JComponent;
import javax.swing.JEditorPane;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JScrollPane;
import javax.swing.JTable;
import javax.swing.SwingUtilities;
import javax.swing.table.TableCellRenderer;
import javax.swing.table.TableColumn;
import net.miginfocom.layout.AC;
import net.miginfocom.layout.CC;
import net.miginfocom.layout.LC;
import net.miginfocom.layout.PlatformDefaults;
import net.miginfocom.swing.MigLayout;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.theme.Spacing;

/**
 * The parts of a dialog built to FragPipe's spacing scale ({@link Spacing}): the content of a {@code JDialog} with its
 * page insets and its button row, a message wrapped at a fixed width, HTML text and tables sized by characters and
 * rows, and the message of a {@code JOptionPane} as FragPipe shows one. A dialog is one surface: its sections are
 * groups ({@link FormGroup}, {@link GroupHeader}), never cards or titled boxes. Long content that could make a dialog
 * too tall scrolls in its own scroll pane, capped to the screen's work area ({@link WorkArea#capScroll}). The panels
 * made here are unnamed, and take the components given as they are.
 *
 * <pre>
 *   // a JDialog: the form, then its buttons at the right, in their order
 *   setContentPane(Dialogs.content(form, buttonOk, buttonCancel));
 *
 *   // a JOptionPane: its message, with no border or insets of its own, resizable for its list of files
 *   final FormGroup g = new FormGroup(1);
 *   g.span(Dialogs.message("Some loaded files don't exist. Will be skipped."), false);
 *   g.unrel().spanToBottom(WorkArea.capScroll(new JScrollPane(Dialogs.visibleRows(table, 10))));
 *   JOptionPane.showMessageDialog(parent, Dialogs.asMessage(g, true), "Files not found",
 *       JOptionPane.INFORMATION_MESSAGE);
 * </pre>
 */
public final class Dialogs {

  /**
   * The width a message wraps at, in digits: about 70 characters of text (384 px at 100%), so that no single line
   * makes a dialog wide.
   */
  public static final int MESSAGE_CHARS = 64;

  private Dialogs() {
  }

  /** The width of a character, a digit, in {@code c}'s font: what {@link #MESSAGE_CHARS} and the like count. */
  public static int charWidth(Component c) {
    return c.getFontMetrics(c.getFont()).charWidth('0');
  }

  /** The width, in pixels, of {@code chars} characters ({@link #charWidth}) in {@code c}'s font. */
  public static int width(Component c, int chars) {
    return chars * charWidth(c);
  }

  /**
   * A dialog's message: {@code html} (HTML without its {@code <html>} tag; a line break is {@code <br>}) wrapped at
   * the width of {@link #MESSAGE_CHARS} characters, or at its own width where it is narrower, and as tall as it needs
   * at that width. Lay it out at its own width (in a {@link FormGroup}: {@code span(message, false)}), so that it keeps
   * that width in a wider window.
   */
  public static JLabel message(String html) {
    return new WrappingLabel("<html>" + html, width(new JLabel(), MESSAGE_CHARS));
  }

  /**
   * {@code ep}'s HTML text as a message: wrapped at the width of {@link #MESSAGE_CHARS} characters and as tall as it
   * needs, unless it needs more than {@code maxLines} lines; then in a scroll pane {@code maxLines} lines tall
   * ({@link #scrollText}). Its links stay clickable and its text can be selected. Outside a scroll pane it has no
   * margin, so that its text lines up with the rows under it.
   */
  public static JComponent htmlMessage(JEditorPane ep, int maxLines) {
    final Insets margin = ep.getMargin();
    ep.setMargin(new Insets(0, 0, 0, 0));
    final int width = width(ep, MESSAGE_CHARS);
    final int height = textHeight(ep, width);
    if (maxLines > 0 && height > linesHeight(ep, maxLines)) {
      ep.setMargin(margin);
      return scrollText(ep, MESSAGE_CHARS, maxLines);
    }
    ep.setPreferredSize(new Dimension(width, height));
    return ep;
  }

  /**
   * {@code ep}'s HTML text in a scroll pane whose view is {@code chars} characters wide ({@link #charWidth}) and as
   * tall as the text at that width, or {@code maxLines} lines where it needs more (0: as tall as the text). A text
   * that could make its dialog too tall, such as help text, is capped too ({@link WorkArea#capScroll}). It opens at
   * the top of the text: its caret is put at the start.
   */
  public static JScrollPane scrollText(JEditorPane ep, int chars, int maxLines) {
    final int width = width(ep, chars);
    int height = textHeight(ep, width);
    if (maxLines > 0) {
      height = Math.min(height, linesHeight(ep, maxLines));
    }
    ep.setCaretPosition(0); // a scroll pane scrolls to the caret, which setText leaves at the end
    final JScrollPane scroll = new JScrollPane(ep);
    scroll.getViewport().setPreferredSize(new Dimension(width, height));
    return scroll;
  }

  /**
   * {@code ep}, a text to type in, in a scroll pane whose view is {@code chars} characters wide ({@link #charWidth})
   * and {@code rows} lines tall whatever its text: room to type, and a longer text scrolls. Cap it where its window
   * could be too tall ({@link WorkArea#capScroll}). It opens at the top of the text: its caret is put at the start.
   */
  public static JScrollPane scrollEditor(JEditorPane ep, int chars, int rows) {
    ep.setCaretPosition(0); // a scroll pane scrolls to the caret, which setText leaves at the end
    final JScrollPane scroll = new JScrollPane(ep);
    scroll.getViewport().setPreferredSize(new Dimension(width(ep, chars), linesHeight(ep, Math.max(1, rows))));
    return scroll;
  }

  /**
   * {@code ok} and {@code cancel} in the order the platform's dialogs put them, as MigLayout orders buttons tagged
   * "ok" and "cancel" in one cell ({@link PlatformDefaults#getButtonOrder}): OK first on Windows, Cancel first on
   * macOS and Linux. For the buttons of {@link #content} where the old layout tagged them.
   */
  public static Component[] okCancel(Component ok, Component cancel) {
    final String order = PlatformDefaults.getButtonOrder().toLowerCase(Locale.ROOT);
    return order.indexOf('o') <= order.indexOf('c') ? new Component[] {ok, cancel} : new Component[] {cancel, ok};
  }

  /**
   * Sizes {@code table}'s viewport to show {@code rows} rows (at least one), and each column at the width of its widest
   * cell, its header included; returns {@code table}. Its model, renderers and editors are left as they are. Put it in
   * a scroll pane, capped where the rows could make the dialog too tall ({@link WorkArea#capScroll}).
   */
  public static <T extends JTable> T visibleRows(T table, int rows) {
    final Insets none = new Insets(0, 0, 0, 0);
    int width = 0;
    for (int col = 0; col < table.getColumnCount(); col++) {
      final TableColumn column = table.getColumnModel().getColumn(col);
      TableCellRenderer header = column.getHeaderRenderer();
      if (header == null && table.getTableHeader() != null) {
        header = table.getTableHeader().getDefaultRenderer();
      }
      int w = header == null ? 0 : header.getTableCellRendererComponent(table, column.getHeaderValue(), false, false,
          -1, col).getPreferredSize().width;
      for (int row = 0; row < table.getRowCount(); row++) {
        final Component cell = table.prepareRenderer(table.getCellRenderer(row, col), row, col);
        w = Math.max(w, cell.getPreferredSize().width + table.getIntercellSpacing().width);
      }
      column.setPreferredWidth(w);
      width += w;
    }
    table.setPreferredScrollableViewportSize(new Dimension(width, Math.max(1, rows) * table.getRowHeight()));
    return table;
  }

  /**
   * The content of a {@code JDialog}: {@code body}, which takes the room the window has, inside the page insets
   * ({@link Spacing#PAGE_INSETS}), and under it, 16 px below, the button row ({@link #buttonRow}) at the right. With
   * no buttons, only {@code body} inside the insets. Set it as the dialog's content pane.
   */
  public static JPanel content(Component body, Component... buttons) {
    // the gap after the body's row only where a row follows it: MigLayout adds a row's gap after the last row too
    final AC rows = buttons.length > 0 ? new AC().grow().fill().gap("para") : new AC().grow().fill();
    final JPanel p = new JPanel(new MigLayout(new LC().insets(Spacing.PAGE_INSETS).fill().wrapAfter(1).hideMode(3),
        new AC().grow().fill(), rows));
    p.add(body, new CC().grow().push());
    if (buttons.length > 0) {
      p.add(buttonRow(buttons), new CC().alignX("right").growX(0).growY(0));
    }
    return p;
  }

  /** {@code buttons} in a row, in their order, 6 px apart: a dialog's buttons ({@link #content}). */
  public static JPanel buttonRow(Component... buttons) {
    final JPanel p = new JPanel(new MigLayout(new LC().insets("0").hideMode(3).gridGapX("rel")));
    p.setOpaque(false);
    for (Component b : buttons) {
      p.add(b);
    }
    return p;
  }

  /**
   * Prepares {@code c} as the message of a {@code JOptionPane} dialog as FragPipe shows one, and returns it, unwrapped:
   * the option pane places it, with no border or insets of its own. When {@code c} joins its window, the window gets
   * FragPipe's icons, stays on top and is application-modal; {@code resizable}, it can also be resized, as
   * {@link #resizable} says, and a message that is a panel takes the room the window gains (give the panel's long
   * content the height left, as {@link FormGroup#spanToBottom} does). A small message is not resizable: the dialog
   * just packs.
   */
  public static <T extends Component> T asMessage(T c, boolean resizable) {
    c.addHierarchyListener(e -> {
      final Window window = SwingUtilities.getWindowAncestor(c);
      if (window == null) {
        return;
      }
      Fragpipe.decorateFrame(window);
      window.setAlwaysOnTop(true);
      if (window instanceof Dialog) {
        final Dialog dialog = (Dialog) window;
        if (!dialog.isModal()) {
          dialog.setModal(true);
          dialog.setModalityType(ModalityType.APPLICATION_MODAL);
        }
      }
    });
    return resizable ? resizable(c) : c;
  }

  /**
   * Makes the dialog {@code c} joins resizable, and, once it is packed, no smaller than its packed size: the window can
   * grow, and its long content takes the room, but it cannot shrink so far as to cut its content or hide its buttons.
   * A scroll pane in it could give up its rows down to none, so the layout's minimum size would not do. Returns
   * {@code c}. For the content pane of a {@code JDialog}, and for a message shown with the option pane's own window
   * handling (no FragPipe icons, not on top); {@link #asMessage} calls it too.
   */
  public static <T extends Component> T resizable(T c) {
    c.addHierarchyListener(e -> {
      final Window window = SwingUtilities.getWindowAncestor(c);
      if (!(window instanceof Dialog)) {
        return;
      }
      final Dialog dialog = (Dialog) window;
      if (!dialog.isResizable()) {
        dialog.setResizable(true); // a JOptionPane sets its dialog not resizable before it packs it
      }
      if ((e.getChangeFlags() & HierarchyEvent.DISPLAYABILITY_CHANGED) != 0 && dialog.isDisplayable()) {
        // packed by then, the option pane shows its dialog with this pending
        SwingUtilities.invokeLater(() -> keepMinimumSize(dialog));
      }
    });
    return c;
  }

  /**
   * Sets {@code d}'s minimum size, the size it cannot be made smaller than, to its size, which is its packed size: the
   * pending event that calls this runs before the user can resize it.
   */
  private static void keepMinimumSize(Dialog d) {
    if (d.isDisplayable() && d.isResizable() && !d.isMinimumSizeSet()) {
      d.setMinimumSize(d.getSize());
    }
  }

  /** The height of {@code ep}'s text wrapped at {@code width}. */
  private static int textHeight(JEditorPane ep, int width) {
    ep.setSize(width, Short.MAX_VALUE);
    return ep.getPreferredSize().height;
  }

  /** The height of {@code lines} lines of {@code ep}'s font, with its insets. */
  private static int linesHeight(JEditorPane ep, int lines) {
    final Insets in = ep.getInsets();
    return lines * ep.getFontMetrics(ep.getFont()).getHeight() + in.top + in.bottom;
  }
}
