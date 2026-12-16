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

package org.nesvilab.fragpipe.dialogs;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertSame;
import static org.junit.Assert.assertTrue;

import com.formdev.flatlaf.util.UIScale;
import java.awt.Color;
import java.awt.Component;
import java.awt.Container;
import java.awt.Dialog.ModalityType;
import java.awt.Dimension;
import java.awt.GraphicsEnvironment;
import java.awt.Rectangle;
import java.awt.event.KeyEvent;
import java.util.ArrayList;
import java.util.List;
import javax.swing.JButton;
import javax.swing.JComponent;
import javax.swing.JDialog;
import javax.swing.JEditorPane;
import javax.swing.JLabel;
import javax.swing.JScrollPane;
import javax.swing.KeyStroke;
import javax.swing.LookAndFeel;
import javax.swing.SwingUtilities;
import javax.swing.UIManager;
import org.junit.After;
import org.junit.AfterClass;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.theme.FragPipeTheme;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Dialogs;
import org.nesvilab.utils.swing.GroupHeader;
import org.nesvilab.utils.swing.WorkArea;

/**
 * The pieces the mass offset and glycan dialogs share ({@link GlycanEditorUi}), under FlatLaf with FragPipe's theme:
 * a heading in a group title's font, secondary text wrapped at its width, and the help window, its text on white in a
 * scroll pane the work area caps, its Close button at the right, and no smaller than it packs to. Every window is
 * packed offscreen, never shown.
 */
public class GlycanEditorUiTest {

  private static final String LONG = "Each row is a precursor mass shift MSFragger searches for besides unmodified "
      + "peptides (the zero offset): a modification too large, varied, or labile for a variable modification.";
  private static LookAndFeel previous;

  @BeforeClass
  public static void useTheTheme() throws Exception {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
    previous = UIManager.getLookAndFeel();
    SwingUtilities.invokeAndWait(SwingUtils::setLaf);
  }

  @AfterClass
  public static void restoreLookAndFeel() throws Exception {
    if (previous != null) {
      SwingUtilities.invokeAndWait(() -> {
        try {
          UIManager.setLookAndFeel(previous);
        } catch (Exception e) {
          throw new IllegalStateException(e);
        }
      });
    }
  }

  @After
  public void useTheScreensAgain() {
    WorkArea.simulate(null);
  }

  @Test
  public void aHeadingIsInTheFontAndColorOfAGroupTitle() throws Exception {
    final Object[] got = new Object[2];
    SwingUtilities.invokeAndWait(() -> {
      final JLabel l = GlycanEditorUi.heading("Glycan database");
      got[0] = l.getFont();
      got[1] = l.getForeground();
    });
    assertEquals(GroupHeader.titleFont(), got[0]);
    assertEquals(UIManager.getColor("TitledBorder.titleColor"), got[1]);
  }

  /**
   * A hint, on the MSFragger tab, asks for 640 px at the most before it is laid out, as before; a dialog's status text
   * for a message's width. Both are secondary text at the size of the text around them.
   */
  @Test
  public void aHintAndAStatusAreSecondaryTextWrappedAtTheirWidths() throws Exception {
    final Object[] got = new Object[9];
    SwingUtilities.invokeAndWait(() -> {
      final JLabel text = new JLabel();
      final JLabel longHint = GlycanEditorUi.hint(LONG + " " + LONG);
      final JLabel longStatus = GlycanEditorUi.status(LONG);
      final JLabel shortStatus = GlycanEditorUi.status("No problems found.");
      got[0] = longHint.getPreferredSize();
      got[1] = longStatus.getPreferredSize();
      got[2] = Dialogs.width(text, Dialogs.MESSAGE_CHARS);
      got[3] = shortStatus.getPreferredSize();
      got[4] = longHint.getForeground();
      got[5] = longStatus.getForeground();
      got[6] = longHint.getFont();
      got[7] = longStatus.getFont();
      got[8] = text.getFont();
    });
    final Dimension hint = (Dimension) got[0];
    assertTrue("a hint wraps at 640 px, as before: " + hint.width, hint.width <= 640 && hint.width > 640 * 3 / 4);
    final Dimension status = (Dimension) got[1];
    final int width = (Integer) got[2];
    assertTrue("a status wraps at the width of a message: " + status.width + " of " + width,
        status.width <= width && status.width > width * 3 / 4);
    assertTrue("on more than one line", status.height > ((Dimension) got[3]).height);
    assertTrue("a short one keeps its own width", ((Dimension) got[3]).width < width / 2);
    final Color secondary = FragPipeTheme.secondaryForeground(GlycanEditorUi.HINT_COLOR);
    assertEquals("the theme's secondary text color", secondary, got[4]);
    assertEquals(secondary, got[5]);
    assertEquals("the size of the text around it", got[8], got[6]);
    assertEquals(got[8], got[7]);
  }

  @Test
  public void theHelpHasItsTextInACappedScrollPaneAndCloseAtTheRight() throws Exception {
    // a 1280x720 screen less a 48 px taskbar
    WorkArea.simulate(new Rectangle(0, 0, 1280, 672));
    final Object[] got = new Object[13];
    final JDialog[] help = new JDialog[1];
    SwingUtilities.invokeAndWait(() -> help[0] = GlycanEditorUi.createHelp(null, MassOffsetsEditorDialog.HELP_TITLE,
        MassOffsetsEditorDialog.HELP));
    // the minimum size is set on a later event, once the window is packed
    SwingUtilities.invokeAndWait(() -> {
      final JDialog d = help[0];
      try {
        d.validate();
        final Container content = d.getContentPane();
        final JScrollPane scroll = (JScrollPane) content.getComponent(0);
        final JButton close = buttons(content).get(0);
        final Rectangle at = SwingUtilities.convertRectangle(close.getParent(), close.getBounds(), content);
        got[0] = d.getSize();
        got[1] = scroll.getViewport().getExtentSize().height < scroll.getViewport().getViewSize().height;
        got[2] = close.getText();
        got[3] = d.getRootPane().getDefaultButton() == close;
        got[4] = content.getWidth() - (at.x + at.width);
        got[5] = scroll.getX();
        got[6] = scroll.getY();
        got[7] = d.isResizable();
        got[8] = d.getModalityType();
        got[9] = d.getRootPane().getInputMap(JComponent.WHEN_IN_FOCUSED_WINDOW)
            .get(KeyStroke.getKeyStroke(KeyEvent.VK_ESCAPE, 0));
        got[10] = buttons(content).size();
        got[11] = d.getMinimumSize();
        final JEditorPane text = (JEditorPane) scroll.getViewport().getView();
        got[12] = text.isOpaque() && Color.WHITE.equals(text.getBackground());
      } finally {
        d.dispose();
      }
    });
    final Dimension size = (Dimension) got[0];
    assertTrue("fits the work area: " + size, size.width <= 1280 - WorkArea.MARGIN && size.height <= 672 - WorkArea.MARGIN);
    assertTrue("the text scrolls", (Boolean) got[1]);
    assertEquals("Close", got[2]);
    assertTrue("Close is the default button", (Boolean) got[3]);
    assertEquals("Close at the right, in the page insets", UIScale.scale(16), got[4]);
    assertEquals("page inset left", UIScale.scale(16), got[5]);
    assertEquals("page inset top", UIScale.scale(12), got[6]);
    assertTrue("resizable", (Boolean) got[7]);
    assertSame("not modal, as before", ModalityType.MODELESS, got[8]);
    assertNotNull("Escape closes it", got[9]);
    assertEquals("one button", 1, got[10]);
    assertEquals("no smaller than it packs to", size, got[11]);
    assertTrue("the text on the theme's editor background, white, as before", (Boolean) got[12]);
  }

  /** The buttons with a text under {@code root}, at any depth. */
  private static List<JButton> buttons(Container root) {
    final List<JButton> all = new ArrayList<>();
    for (Component c : root.getComponents()) {
      if (c instanceof JButton && !((JButton) c).getText().isEmpty()) { // not a scroll bar's arrow
        all.add((JButton) c);
      } else if (c instanceof Container) {
        all.addAll(buttons((Container) c));
      }
    }
    return all;
  }
}
