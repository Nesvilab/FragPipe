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
import java.awt.Cursor;
import java.awt.Dimension;
import java.awt.Font;
import java.awt.Insets;
import java.awt.Point;
import java.awt.Rectangle;
import java.awt.Shape;
import java.awt.event.MouseAdapter;
import java.awt.event.MouseEvent;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.function.Consumer;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.SwingConstants;
import javax.swing.SwingUtilities;
import javax.swing.plaf.basic.BasicHTML;
import javax.swing.text.AttributeSet;
import javax.swing.text.BadLocationException;
import javax.swing.text.Position;
import javax.swing.text.StyledDocument;
import javax.swing.text.View;
import javax.swing.text.html.HTML;
import net.miginfocom.layout.AC;
import net.miginfocom.layout.CC;
import net.miginfocom.layout.LC;
import net.miginfocom.swing.MigLayout;
import org.nesvilab.fragpipe.theme.FragPipeTheme;
import org.nesvilab.fragpipe.theme.InfoIcon;
import org.nesvilab.utils.SwingUtils;

/**
 * A note in a form: at most {@value #MAX_LINES} lines of text in the secondary text color, wrapping at the width it is
 * given, after an ⓘ icon ({@link InfoIcon}) whose tooltip holds the note's full text. The text may be HTML without its
 * {@code <html>} tag, such as {@code <b>}. Text that needs more lines at its width shows the words that fit in them
 * and an ellipsis after them, so a note is written short and the full wording goes in its tooltip. A note filling its
 * cell asks for the width of its text on one line, at most {@value #ASK} px, and takes the width its cell has, down to
 * none, with the height of its text at that width; one given a width of its own wraps at that width. Links in the text
 * are shown as links, and followed on a click only after {@link #followLinks()}.
 */
public class Note extends JPanel {

  /** The most lines a note shows. */
  public static final int MAX_LINES = 2;
  /** The most width, before scaling, a note that fills its cell asks for, before it is laid out. */
  static final int ASK = 240;
  private final JLabel icon;
  private final Text text;
  private final String fullText;

  /** A note of {@code html}, whose icon's tooltip is the same text. */
  public Note(String html) {
    this(html, null, 0);
  }

  /** A note of {@code html}, shortened from {@code fullText}, which its icon's tooltip holds (null: {@code html}). */
  public Note(String html, String fullText) {
    this(html, fullText, 0);
  }

  /** A note as {@link #Note(String, String)} that wraps at {@code width} px before scaling, instead of filling. */
  public Note(String html, String fullText, int width) {
    // a note of a width of its own sits at the left of a wider cell, its text right after the icon
    super(new MigLayout(width > 0 ? new LC().insets("0").gridGap("rel", "0")
            : new LC().insets("0").fillX().gridGap("rel", "0"),
        width > 0 ? new AC() : new AC().gap().grow().fill(), new AC().align("top")));
    setOpaque(false);
    this.fullText = fullText != null ? fullText : html.replaceAll("<[^>]*>", "");
    text = new Text(html, width > 0 ? UIScale.scale(width) : 0);
    icon = new JLabel(new InfoIcon());
    icon.setToolTipText(SwingUtils.makeHtml(this.fullText));
    final int lineHeight = text.getFontMetrics(text.getFont()).getHeight();
    add(icon, new CC().alignY("top").gapTop(Math.max(0, (lineHeight - icon.getPreferredSize().height) / 2) + "px"));
    add(text, width > 0 ? new CC() : new CC().growX().width("0:pref:"));
  }

  /** The note's full text: what the icon's tooltip holds. */
  public String fullText() {
    return fullText;
  }

  /** The ⓘ icon, which holds the full text as its tooltip. */
  public JLabel icon() {
    return icon;
  }

  /** The text beside the icon: what of the note fits in {@link #MAX_LINES} lines, once it is laid out. */
  public JLabel text() {
    return text;
  }

  /**
   * Makes the links of the note's text ({@code <a href="...">}) work as in the clickable HTML pane a note replaces,
   * which a label does not do by itself: over a link the pointer is a hand, and a left click on the link opens its
   * address in the browser. Elsewhere on the text the pointer stays an arrow and a click does nothing, and while the
   * text is disabled no link is followed, as in a disabled pane. Returns this note.
   */
  public Note followLinks() {
    return followLinks(SwingUtils::openBrowserOrThrow);
  }

  /** As {@link #followLinks()}, with each address clicked given to {@code open} instead of the browser. */
  Note followLinks(Consumer<String> open) {
    Objects.requireNonNull(open, "open");
    final MouseAdapter links = new MouseAdapter() {
      @Override
      public void mouseMoved(MouseEvent e) {
        final boolean overLink = text.isEnabled() && text.linkAt(e.getPoint()) != null;
        text.setCursor(overLink ? Cursor.getPredefinedCursor(Cursor.HAND_CURSOR) : null);
      }

      @Override
      public void mouseExited(MouseEvent e) {
        text.setCursor(null);
      }

      @Override
      public void mouseClicked(MouseEvent e) {
        if (text.isEnabled() && SwingUtilities.isLeftMouseButton(e)) {
          final String href = text.linkAt(e.getPoint());
          if (href != null) {
            open.accept(href);
          }
        }
      }
    };
    text.addMouseListener(links);
    text.addMouseMotionListener(links);
    return this;
  }

  /** Lines the full text needs at its width as laid out, before the cut to {@link #MAX_LINES}. */
  public int neededLines() {
    return text.lines(text.width());
  }

  /**
   * The text: HTML that wraps at its width, at most {@link #MAX_LINES} lines tall. Text that needs more lines shows as
   * many of its words as fit in them, then an ellipsis; its size is always that of the full text, cut to
   * {@link #MAX_LINES} lines, so the cut never changes the layout.
   */
  private static final class Text extends JLabel {

    /** The ellipsis, U+2026, after the words of a text that is cut. */
    private static final String ELLIPSIS = String.valueOf((char) 0x2026);
    /** The full text, HTML without its {@code <html>} tag. */
    private final String html;
    private final int fixedWidth;
    /** The full text's view, which sizes the label, the font it was made in, and its width on one line. */
    private View fullView;
    private Font fullViewFont;
    private float fullViewWidth;
    /** The width and font the shown text was fitted to. */
    private int fitWidth = -1;
    private Font fitFont;
    /** The width the text was last laid out at, 0 before it is. */
    private int laidOutWidth;

    Text(String html, int fixedWidth) {
      super("<html>" + html + "</html>");
      this.html = html;
      this.fixedWidth = fixedWidth;
      setForeground(FragPipeTheme.secondaryForeground(getForeground()));
      setVerticalAlignment(SwingConstants.TOP);
    }

    private int lineHeight() {
      return getFontMetrics(getFont()).getHeight();
    }

    /** The full text's view, made again when the font changes. */
    private View fullView() {
      if (fullView == null || !getFont().equals(fullViewFont)) {
        fullView = BasicHTML.createHTMLView(this, "<html>" + html + "</html>");
        fullViewFont = getFont();
        // the width on one line, read now: once the view is given a width, it gives that as its preferred width
        fullViewWidth = fullView.getPreferredSpan(View.X_AXIS);
      }
      return fullView;
    }

    /** Lines the full text takes at {@code width}. */
    int lines(int width) {
      return lines(fullView(), width);
    }

    /** Lines {@code view} takes at {@code width}. */
    private int lines(View view, int width) {
      final Insets in = getInsets();
      view.setSize(Math.max(1, width - in.left - in.right), 0);
      return Math.max(1, Math.round(view.getPreferredSpan(View.Y_AXIS) / lineHeight()));
    }

    /** The width the full text needs on one line. */
    private int naturalWidth() {
      fullView();
      final Insets in = getInsets();
      return (int) Math.ceil(fullViewWidth) + in.left + in.right;
    }

    /**
     * Shows the full text if it fits in {@link #MAX_LINES} lines at {@code width}, else the most words of it that fit
     * there with an ellipsis after them.
     */
    private void fit(int width) {
      fitWidth = width;
      fitFont = getFont();
      String shown = "<html>" + html + "</html>";
      if (lines(width) > MAX_LINES) {
        final String plain = plain(html);
        final List<Integer> ends = new ArrayList<>(); // where each word ends, in characters of the plain text
        for (int i = 1; i < plain.length(); i++) {
          if (!Character.isWhitespace(plain.charAt(i - 1)) && Character.isWhitespace(plain.charAt(i))) {
            ends.add(i);
          }
        }
        int best = ends.isEmpty() ? plain.length() : ends.get(0); // the first word, if no words fit
        for (int lo = 0, hi = ends.size() - 1; lo <= hi; ) {
          final int mid = (lo + hi) >>> 1;
          final String s = "<html>" + prefix(html, plain, ends.get(mid)) + ELLIPSIS + "</html>";
          if (lines(BasicHTML.createHTMLView(this, s), width) <= MAX_LINES) {
            best = ends.get(mid);
            lo = mid + 1;
          } else {
            hi = mid - 1;
          }
        }
        shown = "<html>" + prefix(html, plain, best) + ELLIPSIS + "</html>";
      }
      if (!shown.equals(getText())) {
        setText(shown);
      }
    }

    /** {@code html}'s text, a tag dropped (a line break taken as a space), an entity as one character. */
    static String plain(String html) {
      final StringBuilder sb = new StringBuilder();
      for (int i = 0; i < html.length(); ) {
        final int end = tokenEnd(html, i);
        final char c = html.charAt(i);
        if (c == '<') {
          if (isLineBreak(html, i)) {
            sb.append(' ');
          }
        } else {
          sb.append(c == '&' ? 'x' : c);
        }
        i = end;
      }
      return sb.toString();
    }

    /**
     * {@code html} up to the end of its first {@code chars} characters of text ({@link #plain}), less a comma, colon,
     * semicolon or period they end with, and with the closing tags that follow them.
     */
    static String prefix(String html, String plain, int chars) {
      int n = chars;
      while (n > 0 && ",;:.".indexOf(plain.charAt(n - 1)) >= 0) {
        n--;
      }
      final StringBuilder sb = new StringBuilder();
      int count = 0;
      int i = 0;
      while (i < html.length() && count < n) {
        final int end = tokenEnd(html, i);
        if (html.charAt(i) != '<' || isLineBreak(html, i)) {
          count++;
        }
        sb.append(html, i, end);
        i = end;
      }
      while (i < html.length() && html.startsWith("</", i)) {
        final int end = tokenEnd(html, i);
        sb.append(html, i, end);
        i = end;
      }
      return sb.toString();
    }

    /** Where the token at {@code i} ends: a tag, an entity, or one character. */
    private static int tokenEnd(String html, int i) {
      final char c = html.charAt(i);
      if (c == '<' || c == '&') {
        final int close = html.indexOf(c == '<' ? '>' : ';', i);
        if (close > 0 && (c == '<' || close - i <= 10)) {
          return close + 1;
        }
      }
      return i + 1;
    }

    private static boolean isLineBreak(String html, int i) {
      return html.regionMatches(true, i, "<br", 0, 3);
    }

    /**
     * The address of the link under {@code p}, a point in this label, or null where there is none: off the text, beside
     * its end, or on text that is not a link. The text is found where the label paints it.
     */
    String linkAt(Point p) {
      final Object v = getClientProperty(BasicHTML.propertyKey);
      if (!(v instanceof View) || !(((View) v).getDocument() instanceof StyledDocument)) {
        return null;
      }
      final View view = (View) v;
      final Insets in = getInsets();
      final Rectangle viewR = new Rectangle(in.left, in.top, getWidth() - in.left - in.right,
          getHeight() - in.top - in.bottom);
      final Rectangle iconR = new Rectangle();
      final Rectangle textR = new Rectangle();
      SwingUtilities.layoutCompoundLabel(this, getFontMetrics(getFont()), getText(), null, getVerticalAlignment(),
          getHorizontalAlignment(), getVerticalTextPosition(), getHorizontalTextPosition(), viewR, iconR, textR, 0);
      if (textR.width <= 0 || textR.height <= 0) {
        return null;
      }
      // as the label paints it
      view.setSize(textR.width, textR.height);
      final Position.Bias[] bias = new Position.Bias[1];
      int pos = view.viewToModel(p.x, p.y, textR, bias);
      if (bias[0] == Position.Bias.Backward && pos > 0) {
        pos--; // the right half of the character before
      }
      final StyledDocument doc = (StyledDocument) view.getDocument();
      if (pos < 0 || pos >= doc.getLength()) {
        return null;
      }
      try {
        // the nearest character, which holds the point only on the text
        final Shape box = view.modelToView(pos, Position.Bias.Forward, pos + 1, Position.Bias.Backward, textR);
        if (box == null || !box.getBounds().contains(p)) {
          return null;
        }
      } catch (BadLocationException | IllegalArgumentException e) {
        return null;
      }
      final Object a = doc.getCharacterElement(pos).getAttributes().getAttribute(HTML.Tag.A);
      return a instanceof AttributeSet ? (String) ((AttributeSet) a).getAttribute(HTML.Attribute.HREF) : null;
    }

    /** The width the text asks for before it is laid out. */
    int askWidth() {
      return Math.min(fixedWidth > 0 ? fixedWidth : UIScale.scale(ASK), naturalWidth());
    }

    /** The height of the text at {@code width}, cut to {@link #MAX_LINES} lines. */
    private int heightAt(int width) {
      final Insets in = getInsets();
      return Math.min(MAX_LINES, lines(width)) * lineHeight() + in.top + in.bottom;
    }

    /** The width the text is laid out at, or the width it asks for before it is. */
    int width() {
      return laidOutWidth > 0 ? laidOutWidth : askWidth();
    }

    @Override
    public Dimension getPreferredSize() {
      if (isPreferredSizeSet()) {
        return super.getPreferredSize();
      }
      final int ask = askWidth();
      return new Dimension(ask, heightAt(fixedWidth > 0 ? ask : width()));
    }

    @Override
    public Dimension getMinimumSize() {
      if (isMinimumSizeSet()) {
        return super.getMinimumSize();
      }
      final Dimension pref = getPreferredSize();
      return new Dimension(fixedWidth > 0 ? pref.width : 0, pref.height);
    }

    /**
     * A new width may need another number of lines: the text shown is fitted to it, and the layout is done again for
     * the height at that width. Bounds 1 px wide or tall are MigLayout asking a component not laid out yet for its
     * preferred width or height, not a width to lay the text out at, and change nothing.
     */
    @Override
    @SuppressWarnings("deprecation")
    public void reshape(int x, int y, int w, int h) {
      super.reshape(x, y, w, h);
      if (w <= 1 || h <= 1) {
        return;
      }
      final int before = laidOutWidth;
      laidOutWidth = w;
      if (w != fitWidth || !getFont().equals(fitFont)) {
        fit(w);
      }
      if (fixedWidth <= 0 && w != before && heightAt(w) != h) {
        // after the layout this is part of: until it is done, the containers around are invalid already, and a
        // revalidate now would not reach them
        SwingUtilities.invokeLater(() -> {
          if (laidOutWidth > 0 && heightAt(laidOutWidth) != getHeight()) {
            revalidate();
          }
        });
      }
    }
  }
}
