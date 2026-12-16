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

import java.awt.Color;
import java.awt.Cursor;
import java.awt.event.ActionEvent;
import java.awt.event.FocusAdapter;
import java.awt.event.FocusEvent;
import java.awt.event.KeyEvent;
import java.awt.event.MouseAdapter;
import java.awt.event.MouseEvent;
import java.util.Objects;
import javax.swing.AbstractAction;
import javax.swing.JComponent;
import javax.swing.JLabel;
import javax.swing.KeyStroke;
import javax.swing.SwingUtilities;
import javax.swing.UIManager;
import org.nesvilab.fragpipe.theme.FragPipeTheme;
import org.nesvilab.utils.SwingUtils;

/**
 * A link on the Config tab: its text underlined in the link color, a hand over it, and on a left click, or Enter or
 * Space while it has the focus, its action: open {@link #url} in the browser, or what the caller gave. Its tooltip is
 * the address it opens. A quiet link ({@link #quiet}) looks like the text around it until the mouse is over it or it has
 * the focus.
 */
final class LinkLabel extends JLabel {

  private final String text;
  /** The address the link opens, or null for a link that does something else. */
  final String url;
  private final Runnable action;
  /** Whether the link is underlined in the link color only while the mouse is over it or it has the focus. */
  final boolean quiet;
  private boolean hover;
  private boolean focused;

  /** A link to {@code url}, opened in the browser. */
  LinkLabel(String text, String url) {
    this(text, Objects.requireNonNull(url, "url"), url, () -> SwingUtils.openBrowserOrThrow(url), false);
  }

  /** A link that does {@code action}, with {@code tooltip} (null: none). */
  LinkLabel(String text, String tooltip, Runnable action) {
    this(text, null, tooltip, action, false);
  }

  /**
   * A link to {@code url}, opened in the browser, in the color of a label and not underlined until the mouse is over it
   * or it has the focus: an engine's name on its tile.
   */
  static LinkLabel quiet(String text, String url) {
    return new LinkLabel(text, Objects.requireNonNull(url, "url"), url, () -> SwingUtils.openBrowserOrThrow(url), true);
  }

  private LinkLabel(String text, String url, String tooltip, Runnable action, boolean quiet) {
    this.text = Objects.requireNonNull(text, "text");
    this.url = url;
    this.action = Objects.requireNonNull(action, "action");
    this.quiet = quiet;
    showLook();
    setToolTipText(tooltip);
    setCursor(Cursor.getPredefinedCursor(Cursor.HAND_CURSOR));
    setFocusable(true);
    addMouseListener(new MouseAdapter() {
      @Override
      public void mouseClicked(MouseEvent e) {
        if (SwingUtilities.isLeftMouseButton(e) && isEnabled()) {
          LinkLabel.this.action.run();
        }
      }

      @Override
      public void mouseEntered(MouseEvent e) {
        hover = true;
        showLook();
      }

      @Override
      public void mouseExited(MouseEvent e) {
        hover = false;
        showLook();
      }
    });
    addFocusListener(new FocusAdapter() {
      @Override
      public void focusGained(FocusEvent e) {
        focused = true;
        showLook();
      }

      @Override
      public void focusLost(FocusEvent e) {
        focused = false;
        showLook();
      }
    });
    final String open = "open-link";
    getInputMap(JComponent.WHEN_FOCUSED).put(KeyStroke.getKeyStroke(KeyEvent.VK_ENTER, 0), open);
    getInputMap(JComponent.WHEN_FOCUSED).put(KeyStroke.getKeyStroke(KeyEvent.VK_SPACE, 0), open);
    getActionMap().put(open, new AbstractAction() {
      @Override
      public void actionPerformed(ActionEvent e) {
        if (isEnabled()) {
          LinkLabel.this.action.run();
        }
      }
    });
  }

  /** The link's text, as given, without the markup that underlines it. */
  String linkText() {
    return text;
  }

  /** Does what a click on the link does. */
  void activate() {
    action.run();
  }

  /** Whether the link shows as one, underlined in the link color: always, or for a quiet link under the mouse or focused. */
  boolean lit() {
    return !quiet || hover || focused;
  }

  /** The text, underlined in the link color while the link is {@link #lit}, else plain in the color of a label. */
  private void showLook() {
    final boolean lit = lit();
    // markup either way, so that the text has the same size lit and not
    final String html = "<html>" + (lit ? "<u>" + escape(text) + "</u>" : escape(text)) + "</html>";
    if (!html.equals(getText())) {
      setText(html);
    }
    setForeground(lit ? linkColor() : UIManager.getColor("Label.foreground"));
  }

  @Override
  public void updateUI() {
    super.updateUI();
    if (text != null) {
      showLook();
    }
  }

  private static Color linkColor() {
    final Color c = UIManager.getColor("Component.linkColor");
    return c != null ? c : FragPipeTheme.accentColor(new Color(0x2563EB));
  }

  private static String escape(String s) {
    return s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;");
  }
}
