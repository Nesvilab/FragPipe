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

import org.nesvilab.utils.StringUtils;
import org.nesvilab.utils.SwingUtils;
import java.awt.Color;
import java.net.URI;
import java.net.URISyntaxException;
import javax.swing.JEditorPane;
import javax.swing.JLabel;
import javax.swing.event.HyperlinkEvent;
import javax.swing.plaf.UIResource;
import javax.swing.text.AttributeSet;
import javax.swing.text.Document;
import javax.swing.text.Element;
import javax.swing.text.View;
import javax.swing.text.ViewFactory;
import javax.swing.text.html.BlockView;
import javax.swing.text.html.CSS;
import javax.swing.text.html.HTML;
import javax.swing.text.html.HTMLDocument;
import javax.swing.text.html.HTMLEditorKit;
import javax.swing.text.html.ListView;
import javax.swing.text.html.StyleSheet;
import org.jsoup.Jsoup;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class HtmlStyledJEditorPane extends JEditorPane {
  private static final Logger log = LoggerFactory.getLogger(HtmlStyledJEditorPane.class);
  private final Object lock = new Object();

  public HtmlStyledJEditorPane() {
    this(true, "");
  }

  public HtmlStyledJEditorPane(boolean handleHyperlinks) {
    this(handleHyperlinks, null);
  }

  public HtmlStyledJEditorPane(String text) {
    this(true, text);
  }

  public HtmlStyledJEditorPane(boolean handleHyperlinks, String text) {
    super();
    init();

    if (handleHyperlinks) {
      this.addHyperlinkListener(e -> {
        if (e.getEventType().equals(HyperlinkEvent.EventType.ACTIVATED)) {
          if (e.getURL() == null) {
            // not a whole URL, such as "www.example.org" or "#part": Swing makes none of it, as the text has no base
            log.warn("Cannot open the link {}: not a whole URL", e.getDescription());
            return;
          }
          final URI uri;
          try {
            uri = e.getURL().toURI();
          } catch (URISyntaxException ex) {
            // such as a space in it, which a description written by hand can have
            log.warn("Cannot open the link {}: {}", e.getDescription(), ex.getMessage());
            return;
          }
          SwingUtils.openBrowserOrThrow(uri);
        }
      });
    }

    if (StringUtils.isNotBlank(text)) {
      this.setText(text);
    }
  }

  /**
   * Text on the background of what it sits on, as a label's: a card's white or the page's background. It shows
   * that background through rather than painting a label's, so that it fits on either. A color set in code
   * ({@link #setBackground}) is painted.
   */
  private void init() {
    setContentTextHtml();
    setBackground(new JLabel().getBackground());
    setOpaque(false);
  }

  /** Paints {@code bg} behind the text when it was set in code; a look and feel's color is shown through instead. */
  @Override
  public void setBackground(Color bg) {
    super.setBackground(bg);
    if (bg != null && !(bg instanceof UIResource)) {
      setOpaque(true);
    }
  }

  /**
   * Gives this pane the CSS {@code rules}, such as {@code p { margin-top: 6 }}, over Swing's defaults. They are its
   * own: Swing's default style sheet, which every HTML pane shares, stays as it is, and {@link #getText()} does not
   * write them out, so a text read back and saved does not carry them. Call it before {@link #setText}: it starts a
   * new, empty document.
   *
   * <p>Write a length in pixels as a bare number, as Swing's default.css does: Swing takes {@code px} as 1.3 pixels
   * unless the pane has W3C length units. These rules win over every rule of default.css, whatever its specificity:
   * Swing takes the first style sheet that has a rule for an element, and puts these ahead of default.css. So a rule
   * for {@code p} also beats default.css's {@code li p}, {@code td p}, {@code dd p} and {@code pre p}; restate those
   * that should stay.
   */
  public void setStyleRules(String rules) {
    setStyleRules(rules, false);
  }

  /**
   * As {@link #setStyleRules(String)}; with {@code flushEnds}, the first block of the text (a paragraph, a list, a
   * division), and the first block inside it, has no room above it, and the last block, and the last inside it, none
   * below it: the body's margins are then all the room above and below the text, whatever block it starts or ends
   * with. Swing does not collapse margins, so a paragraph's would add to the body's. A block with a background or a
   * border of its own keeps its room, which Swing paints that box inside. The text itself is not changed.
   */
  public void setStyleRules(String rules, boolean flushEnds) {
    final StyleSheet own = new StyleSheet();
    own.addRule(rules);
    setEditorKit(new OwnRulesKit(own, flushEnds));
  }

  /** HTML whose documents take {@code own}'s rules over the defaults, and whose outer blocks lose their outer margins. */
  private static final class OwnRulesKit extends HTMLEditorKit {
    private final StyleSheet own;
    private final boolean flushEnds;

    OwnRulesKit(StyleSheet own, boolean flushEnds) {
      this.own = own;
      this.flushEnds = flushEnds;
    }

    @Override
    public Document createDefaultDocument() {
      final HTMLDocument doc = (HTMLDocument) super.createDefaultDocument();
      // linked, not added to the document's own sheet, which HTMLWriter writes out. addStyleSheet puts it ahead of
      // default.css, which super linked already, so its rules win.
      doc.getStyleSheet().addStyleSheet(own);
      return doc;
    }

    @Override
    public ViewFactory getViewFactory() {
      return flushEnds ? FLUSH_ENDS : super.getViewFactory();
    }
  }

  /**
   * Swing's views of HTML, except that a paragraph, division or list at an end of the body ({@link #atEnd}) has no
   * room on the side of that end, unless it paints a box ({@link #paintsBox}). Other blocks, such as tables, keep
   * theirs. Whether a block is at an end is asked each time its insets are, not once when its view is made: Swing
   * reads a long text in parts ({@code HTMLDocument.setTokenThreshold}), so the last block of a part may have blocks
   * after it once the next part is read, and its view is kept.
   */
  private static final ViewFactory FLUSH_ENDS = new HTMLEditorKit.HTMLFactory() {
    @Override
    public View create(Element e) {
      final View v = super.create(e);
      if (v.getClass() == javax.swing.text.html.ParagraphView.class) {
        return new FlushParagraphView(e);
      }
      if (v.getClass() == BlockView.class) {
        return new FlushBlockView(e, ((BlockView) v).getAxis());
      }
      if (v.getClass() == ListView.class) {
        return new FlushListView(e);
      }
      return v;
    }
  };

  /**
   * Whether Swing paints a box for {@code v}: a background or a border. Its painter places that box inside the
   * block's margins and the text inside its border and padding, so without that room the box would cut through the
   * text. Padding alone paints nothing. Swing's own style sheet gives no paragraph, division or list a box.
   */
  private static boolean paintsBox(View v) {
    final AttributeSet a = v.getAttributes();
    return a.getAttribute(CSS.Attribute.BACKGROUND_COLOR) != null
        || a.getAttribute(CSS.Attribute.BACKGROUND_IMAGE) != null
        || a.getAttribute(CSS.Attribute.BORDER_TOP_STYLE) != null
        || a.getAttribute(CSS.Attribute.BORDER_RIGHT_STYLE) != null
        || a.getAttribute(CSS.Attribute.BORDER_BOTTOM_STYLE) != null
        || a.getAttribute(CSS.Attribute.BORDER_LEFT_STYLE) != null;
  }

  /** Whether {@code e} is the first ({@code first}) or last element of the body, or of an element that is. */
  private static boolean atEnd(Element e, boolean first) {
    for (Element c = e, p = e.getParentElement(); p != null; c = p, p = p.getParentElement()) {
      if (p.getElement(first ? 0 : p.getElementCount() - 1) != c) {
        return false;
      }
      if (HTML.Tag.BODY.toString().equals(p.getName())) {
        return true;
      }
    }
    return false;
  }

  private static final class FlushParagraphView extends javax.swing.text.html.ParagraphView {
    FlushParagraphView(Element e) {
      super(e);
    }

    @Override
    protected short getTopInset() {
      return atEnd(getElement(), true) && !paintsBox(this) ? 0 : super.getTopInset();
    }

    @Override
    protected short getBottomInset() {
      return atEnd(getElement(), false) && !paintsBox(this) ? 0 : super.getBottomInset();
    }
  }

  private static final class FlushBlockView extends BlockView {
    FlushBlockView(Element e, int axis) {
      super(e, axis);
    }

    @Override
    protected short getTopInset() {
      return atEnd(getElement(), true) && !paintsBox(this) ? 0 : super.getTopInset();
    }

    @Override
    protected short getBottomInset() {
      return atEnd(getElement(), false) && !paintsBox(this) ? 0 : super.getBottomInset();
    }
  }

  private static final class FlushListView extends ListView {
    FlushListView(Element e) {
      super(e);
    }

    @Override
    protected short getTopInset() {
      return atEnd(getElement(), true) && !paintsBox(this) ? 0 : super.getTopInset();
    }

    @Override
    protected short getBottomInset() {
      return atEnd(getElement(), false) && !paintsBox(this) ? 0 : super.getBottomInset();
    }
  }

  private void setContentTextHtml() {
    if (!"text/html".equalsIgnoreCase(getContentType())) {
      setContentType("text/html");
    }
  }

  @Override
  public void setText(String t) {
  /* Do not use SwingUtilities.invokeLater here, may cause deadlock.
    #javax.swing.JEditorPane.setText calls #javax.swing.text.html.HTMLDocument.HTMLReader#adjustEndElement
    which obtains a write lock to an instance of #javax.swing.text.html.HTMLDocument
    followed by a lock on a static java.awt.Component$AWTTreeLock object

    java.awt.Container.getPreferredSize locks on a static java.awt.Component$AWTTreeLock object
    followed by a read lock to an instance of #javax.swing.text.html.HTMLDocument
   */
    if (t == null) {
      log.error("Called setText with null");
      super.setText(null);
      return;
    }
    String body = SwingUtils.tryExtractHtmlBody(t);
    if (body == null) {
      log.error("Body was computed to null");
    }

    String wrap = SwingUtils.wrapInStyledHtml(body);
    if (wrap == null) {
      log.error("Wrapped text evaluated to null");
    }

    try {
      super.setText(null);
      setContentTextHtml();
      super.setText(wrap);
    } catch (NullPointerException e) {
      log.error("NPE happened when setting wrapped text");
    } catch (RuntimeException re) {
      if (re.getMessage().contains("insert new content into body")) {
        log.error("{}\n{}", re.getMessage(), wrap);
        log.error("Trying to use the 'body': {}", body);
        super.setText(body);
      } else {
        throw re;
      }
    }
  }

  /** Text less main HTML (html, head, body) but with inner HTML tags like div or p. */
  @Override
  public String getText() {
    return super.getText();
  }

  /** Text less all HTML tags (html, head, body, div, p, etc). */
  public String getTextLessHtml() {
    return Jsoup.parse(getTextFull()).text();
  }

  /** Includes all HTML formatting stuff. */
  public String getTextFull() {
    return super.getText();
  }
}
