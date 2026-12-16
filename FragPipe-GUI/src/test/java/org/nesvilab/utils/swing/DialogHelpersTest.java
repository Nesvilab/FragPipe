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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertSame;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.utils.swing.PanelTestSupport.descendants;
import static org.nesvilab.utils.swing.PanelTestSupport.settle;

import com.formdev.flatlaf.util.UIScale;
import java.awt.BorderLayout;
import java.awt.Component;
import java.awt.Dialog.ModalityType;
import java.awt.Dimension;
import java.awt.GraphicsConfiguration;
import java.awt.GraphicsEnvironment;
import java.awt.Insets;
import java.awt.Rectangle;
import java.awt.Toolkit;
import java.util.ArrayList;
import java.util.List;
import javax.swing.Box;
import javax.swing.JButton;
import javax.swing.JComponent;
import javax.swing.JDialog;
import javax.swing.JEditorPane;
import javax.swing.JLabel;
import javax.swing.JOptionPane;
import javax.swing.JPanel;
import javax.swing.JScrollPane;
import javax.swing.JTable;
import javax.swing.JTextArea;
import javax.swing.LookAndFeel;
import javax.swing.SwingUtilities;
import javax.swing.UIManager;
import javax.swing.table.DefaultTableModel;
import net.miginfocom.layout.CC;
import net.miginfocom.swing.MigLayout;
import org.junit.After;
import org.junit.AfterClass;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.utils.OsUtils;
import org.nesvilab.utils.SwingUtils;

/**
 * The helpers a dialog is built with ({@link Dialogs}, {@link WorkArea}), under FlatLaf with FragPipe's theme, as
 * FragPipe runs: the content of a {@code JDialog} with its page insets and button row, a message wrapped at a fixed
 * width, text and tables sized by lines and rows, the message of a {@code JOptionPane}, and the caps that keep a
 * dialog in the work area of its screen. Every window here is built and packed offscreen, never shown, then disposed.
 */
public class DialogHelpersTest {

  private static final String LONG_TEXT = "FragPipe found old pep.xml files in the output folder, from an earlier run of "
      + "PeptideProphet, which would be read with the new ones and change the results of this run.";
  private static LookAndFeel previous;

  @BeforeClass
  public static void useTheTheme() throws Exception {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
    previous = UIManager.getLookAndFeel();
    settle(SwingUtils::setLaf);
  }

  @AfterClass
  public static void restoreLookAndFeel() throws Exception {
    if (previous != null) {
      settle(() -> {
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

  // ---------------------------------------------------------------- content and buttons

  @Test
  public void theContentHasPageInsetsAndItsButtonsAtTheRight16PxBelow() throws Exception {
    final int[] got = new int[8];
    settle(() -> {
      final JPanel body = new JPanel();
      body.setPreferredSize(new Dimension(300, 100));
      final JButton ok = new JButton("OK");
      final JButton cancel = new JButton("Cancel");
      final JPanel content = Dialogs.content(body, ok, cancel);
      final Dimension size = content.getPreferredSize();
      layOut(content, size.width, size.height);
      final Rectangle okAt = SwingUtilities.convertRectangle(ok.getParent(), ok.getBounds(), content);
      final Rectangle cancelAt = SwingUtilities.convertRectangle(cancel.getParent(), cancel.getBounds(), content);
      got[0] = body.getX();
      got[1] = body.getY();
      got[2] = size.width - body.getX() - body.getWidth();
      got[3] = okAt.y - (body.getY() + body.getHeight());
      got[4] = cancelAt.x - (okAt.x + okAt.width);
      got[5] = size.width - (cancelAt.x + cancelAt.width);
      got[6] = size.height - (okAt.y + okAt.height);
      got[7] = okAt.x > cancelAt.x ? 1 : 0;
    });
    assertEquals("page inset left", UIScale.scale(16), got[0]);
    assertEquals("page inset top", UIScale.scale(12), got[1]);
    assertEquals("page inset right", UIScale.scale(16), got[2]);
    assertEquals("the buttons 16 px below the body", UIScale.scale(16), got[3]);
    assertEquals("the buttons 6 px apart", UIScale.scale(6), got[4]);
    assertEquals("the buttons at the right, in the page insets", UIScale.scale(16), got[5]);
    assertEquals("page inset bottom", UIScale.scale(16), got[6]);
    assertEquals("the buttons in their order", 0, got[7]);
  }

  @Test
  public void theBodyTakesTheRoomTheWindowGains() throws Exception {
    final int[] got = new int[4];
    settle(() -> {
      final JPanel body = new JPanel();
      body.setPreferredSize(new Dimension(300, 100));
      final JButton ok = new JButton("OK");
      final JPanel content = Dialogs.content(body, ok);
      final Dimension size = content.getPreferredSize();
      layOut(content, size.width + 200, size.height + 100);
      final Rectangle okAt = SwingUtilities.convertRectangle(ok.getParent(), ok.getBounds(), content);
      got[0] = body.getWidth();
      got[1] = body.getHeight();
      got[2] = size.width + 200 - (okAt.x + okAt.width);
      got[3] = size.height + 100 - (okAt.y + okAt.height);
    });
    assertEquals("wider", 500, got[0]);
    assertEquals("taller", 200, got[1]);
    assertEquals("the button stays at the right", UIScale.scale(16), got[2]);
    assertEquals("the button stays at the bottom", UIScale.scale(16), got[3]);
  }

  @Test
  public void withoutButtonsTheContentIsTheBodyInItsInsets() throws Exception {
    final int[] got = new int[2];
    settle(() -> {
      final JPanel body = new JPanel();
      body.setPreferredSize(new Dimension(300, 100));
      final JPanel content = Dialogs.content(body);
      got[0] = content.getComponentCount();
      got[1] = content.getPreferredSize().height;
    });
    assertEquals(1, got[0]);
    assertEquals(100 + UIScale.scale(12) + UIScale.scale(16), got[1]);
  }

  // ---------------------------------------------------------------- messages, text and tables

  @Test
  public void aMessageWrapsAtItsWidthAndAShortOneKeepsItsOwn() throws Exception {
    final int[] got = new int[5];
    settle(() -> {
      final JLabel measure = new JLabel();
      final JLabel longOne = Dialogs.message(LONG_TEXT + "<br>" + LONG_TEXT);
      final JLabel shortOne = Dialogs.message("Delete the following files?");
      got[0] = longOne.getPreferredSize().width;
      got[1] = Dialogs.width(measure, Dialogs.MESSAGE_CHARS);
      got[2] = longOne.getPreferredSize().height;
      got[3] = measure.getFontMetrics(measure.getFont()).getHeight();
      got[4] = shortOne.getPreferredSize().width;
    });
    assertEquals("a long message wraps at the message width", got[1], got[0]);
    assertTrue("over several lines: " + got[2], got[2] >= 4 * got[3]);
    assertTrue("a short message is narrower: " + got[4], got[4] < got[1]);
    assertEquals("64 digits", 64 * Dialogs.charWidth(new JLabel()), got[1]);
  }

  @Test
  public void aMessageAsksForItsWidthAgainAfterItWasLaidOutNarrower() throws Exception {
    final int[] got = new int[3];
    settle(() -> {
      final JLabel message = Dialogs.message(LONG_TEXT);
      got[0] = message.getPreferredSize().width;
      message.setSize(got[0] / 2, 200); // as in a window made narrower
      message.getPreferredSize();
      got[1] = message.getPreferredSize().width;
      message.setSize(got[0] * 2, 200); // and wider again
      message.getPreferredSize();
      got[2] = message.getPreferredSize().width;
    });
    assertEquals("its width, laid out narrower", got[0], got[1]);
    assertEquals("its width, laid out wider", got[0], got[2]);
  }

  @Test
  public void aScrolledTextAndAnEditorOpenAtTheTopOfTheirText() throws Exception {
    WorkArea.simulate(new Rectangle(0, 0, 800, 400));
    final int[] got = new int[4];
    final JEditorPane[] panes = new JEditorPane[2];
    final JScrollPane[] scrolls = new JScrollPane[2];
    final JDialog[] dialog = new JDialog[1];
    settle(() -> {
      final StringBuilder lines = new StringBuilder();
      for (int i = 0; i < 60; i++) {
        lines.append("Line ").append(i).append("<br>");
      }
      panes[0] = SwingUtils.createClickableHtml(true, lines.toString());
      panes[1] = new JEditorPane("text/html", lines.toString());
      for (JEditorPane ep : panes) {
        ep.setCaretPosition(ep.getDocument().getLength()); // where a setText can leave it
      }
      scrolls[0] = WorkArea.capScroll(Dialogs.scrollText(panes[0], 40, 0));
      scrolls[1] = WorkArea.capScroll(Dialogs.scrollEditor(panes[1], 40, 30));
      final FormGroup g = new FormGroup(1);
      g.span(scrolls[0]);
      g.spanToBottom(scrolls[1]);
      dialog[0] = new JOptionPane(Dialogs.asMessage(g, true)).createDialog(null, "Text");
    });
    // a pane scrolls to its caret on a later event, once laid out: settle has run those
    settle(() -> {
      try {
        got[0] = scrolls[0].getViewport().getViewPosition().y;
        got[1] = scrolls[1].getViewport().getViewPosition().y;
        got[2] = scrolls[0].getViewport().getExtentSize().height < panes[0].getHeight() ? 1 : 0;
        got[3] = scrolls[1].getViewport().getExtentSize().height < panes[1].getHeight() ? 1 : 0;
      } finally {
        dialog[0].dispose();
      }
    });
    assertEquals("the text scrolls", 1, got[2]);
    assertEquals("the editor scrolls", 1, got[3]);
    assertEquals("the text at its first line", 0, got[0]);
    assertEquals("the editor at its first line", 0, got[1]);
  }

  @Test
  public void anHtmlMessageScrollsOnlyPastItsLines() throws Exception {
    final Object[] got = new Object[5];
    settle(() -> {
      final JEditorPane shortText = SwingUtils.createClickableHtml(true, "One line.");
      final JComponent shortOne = Dialogs.htmlMessage(shortText, 6);
      final StringBuilder lines = new StringBuilder();
      for (int i = 0; i < 20; i++) {
        lines.append("Line ").append(i).append("<br>");
      }
      final JEditorPane longText = SwingUtils.createClickableHtml(true, lines.toString());
      final JComponent longOne = Dialogs.htmlMessage(longText, 6);
      got[0] = shortOne;
      got[1] = shortText;
      got[2] = longOne;
      got[3] = longOne instanceof JScrollPane ? ((JScrollPane) longOne).getViewport().getPreferredSize() : null;
      final Insets in = longText.getInsets();
      got[4] = 6 * longText.getFontMetrics(longText.getFont()).getHeight() + in.top + in.bottom;
    });
    assertSame("a short text is the editor pane itself, with no scroll pane", got[1], got[0]);
    assertTrue("a long text scrolls", got[2] instanceof JScrollPane);
    assertEquals("6 lines tall", got[4], ((Dimension) got[3]).height);
  }

  @Test
  public void aScrolledTextIsItsCharactersWideAndAsTallAsItsText() throws Exception {
    final int[] got = new int[3];
    settle(() -> {
      final JEditorPane ep = SwingUtils.createClickableHtml(true, LONG_TEXT);
      final JScrollPane scroll = Dialogs.scrollText(ep, 40, 0);
      final Dimension view = scroll.getViewport().getPreferredSize();
      got[0] = view.width;
      got[1] = Dialogs.width(ep, 40);
      got[2] = view.height;
    });
    assertEquals("40 digits wide", got[1], got[0]);
    assertTrue("more than one line at 40 digits: " + got[2], got[2] > 2 * UIScale.scale(16));
  }

  @Test
  public void aTableShowsItsRowsAndItsWidestCells() throws Exception {
    final int[] got = new int[4];
    settle(() -> {
      final DefaultTableModel model = new DefaultTableModel(new Object[] {"Path"}, 0);
      final String widest = "C:\\data\\a very long folder name\\interact-sample-01.pep.xml";
      for (int i = 0; i < 30; i++) {
        model.addRow(new Object[] {i == 17 ? widest : "file-" + i + ".pep.xml"});
      }
      final JTable table = new JTable(model);
      assertSame(table, Dialogs.visibleRows(table, 10));
      final Dimension view = table.getPreferredScrollableViewportSize();
      got[0] = view.height;
      got[1] = 10 * table.getRowHeight();
      got[2] = view.width;
      got[3] = table.getFontMetrics(table.getFont()).stringWidth(widest);
    });
    assertEquals("10 rows", got[1], got[0]);
    assertTrue("as wide as the widest cell: " + got[2] + " < " + got[3], got[2] >= got[3]);
  }

  @Test
  public void anEditorIsItsCharactersWideAndItsRowsTallWhateverItsText() throws Exception {
    final int[] got = new int[5];
    settle(() -> {
      final JEditorPane empty = new JEditorPane("text/html", "");
      final JEditorPane full = new JEditorPane("text/html", LONG_TEXT + " " + LONG_TEXT + " " + LONG_TEXT);
      final Dimension a = Dialogs.scrollEditor(empty, 40, 8).getViewport().getPreferredSize();
      final Dimension b = Dialogs.scrollEditor(full, 40, 8).getViewport().getPreferredSize();
      final Insets in = empty.getInsets();
      got[0] = a.width;
      got[1] = Dialogs.width(empty, 40);
      got[2] = a.height;
      got[3] = b.height;
      got[4] = 8 * empty.getFontMetrics(empty.getFont()).getHeight() + in.top + in.bottom;
    });
    assertEquals("40 digits wide", got[1], got[0]);
    assertEquals("8 lines tall, empty", got[4], got[2]);
    assertEquals("as tall with a text longer than 8 lines, which scrolls", got[2], got[3]);
  }

  @Test
  public void okAndCancelComeInTheOrderMigLayoutGivesButtonsTaggedSo() throws Exception {
    final boolean[] got = new boolean[2];
    settle(() -> {
      final JButton ok = new JButton("Save");
      final JButton cancel = new JButton("Cancel");
      final JPanel tagged = new JPanel(new MigLayout());
      tagged.add(ok, new CC().tag("ok").split());
      tagged.add(cancel, new CC().tag("cancel"));
      final Dimension size = tagged.getPreferredSize();
      layOut(tagged, size.width, size.height);
      got[0] = ok.getX() < cancel.getX();
      final Component[] order = Dialogs.okCancel(ok, cancel);
      assertEquals(2, order.length);
      got[1] = order[0] == ok && order[1] == cancel;
      if (!got[1]) {
        assertTrue("both buttons, each once", order[0] == cancel && order[1] == ok);
      }
    });
    assertEquals("OK first exactly where MigLayout puts the button tagged ok first", got[0], got[1]);
    if (OsUtils.isWindows()) {
      assertTrue("OK first on Windows", got[1]);
    }
  }

  // ---------------------------------------------------------------- option pane messages

  @Test
  public void aMessageMakesItsDialogModalAndOnTopAndResizableOnlyWhenAsked() throws Exception {
    final boolean[] got = new boolean[6];
    final Object[] modality = new Object[1];
    settle(() -> {
      final JDialog small = new JOptionPane(Dialogs.asMessage(new JLabel("Small"), false)).createDialog(null, "S");
      final JDialog large = new JOptionPane(Dialogs.asMessage(new JLabel("Large"), true)).createDialog(null, "L");
      try {
        got[0] = small.isModal();
        got[1] = small.isAlwaysOnTop();
        got[2] = small.isResizable();
        got[3] = large.isModal();
        got[4] = large.isAlwaysOnTop();
        got[5] = large.isResizable();
        modality[0] = large.getModalityType();
      } finally {
        small.dispose();
        large.dispose();
      }
    });
    assertTrue("modal", got[0]);
    assertTrue("on top", got[1]);
    assertFalse("a small message packs: not resizable", got[2]);
    assertTrue(got[3]);
    assertTrue(got[4]);
    assertTrue("resizable when asked", got[5]);
    assertEquals(ModalityType.APPLICATION_MODAL, modality[0]);
  }

  @Test
  public void aResizableDialogCannotBeMadeSmallerThanItPacksTo() throws Exception {
    final JDialog[] d = new JDialog[3];
    final Object[] got = new Object[9];
    settle(() -> {
      d[0] = new JOptionPane(Dialogs.resizable(new JLabel("Plain"))).createDialog(null, "P");
      d[1] = new JOptionPane(Dialogs.asMessage(new JLabel("Large"), true)).createDialog(null, "L");
      d[2] = new JOptionPane(Dialogs.asMessage(new JLabel("Small"), false)).createDialog(null, "S");
    });
    // the minimum is set on a later event, once the dialog is packed: settle has run it
    settle(() -> {
      try {
        got[0] = d[0].isResizable();
        got[1] = d[0].isMinimumSizeSet();
        got[2] = d[0].getMinimumSize().equals(d[0].getSize());
        got[3] = d[0].isAlwaysOnTop();
        got[4] = d[1].isResizable();
        got[5] = d[1].isMinimumSizeSet();
        got[6] = d[1].getMinimumSize().equals(d[1].getSize());
        got[7] = d[2].isResizable();
        got[8] = d[2].isMinimumSizeSet();
      } finally {
        for (JDialog dialog : d) {
          dialog.dispose();
        }
      }
    });
    assertEquals("resizable", true, got[0]);
    assertEquals("with a minimum size", true, got[1]);
    assertEquals("its packed size, which a JOptionPane's layout gives as its minimum", true, got[2]);
    assertEquals("not on top: the option pane's own window handling", false, got[3]);
    assertEquals("resizable when asked", true, got[4]);
    assertEquals(true, got[5]);
    assertEquals(true, got[6]);
    assertEquals("a small message packs", false, got[7]);
    assertEquals("no minimum of its own", false, got[8]);
  }

  /** A scroll pane could give up all its rows, so the layout's minimum is less than the packed size: the size wins. */
  @Test
  public void aResizableJDialogWithAScrollPaneCannotBeMadeSmallerThanItPacksTo() throws Exception {
    final JDialog[] d = new JDialog[1];
    final Object[] got = new Object[4];
    settle(() -> {
      d[0] = new JDialog((java.awt.Frame) null, "D");
      final JScrollPane scroll = new JScrollPane(new JTextArea(12, 40));
      d[0].setContentPane(Dialogs.resizable(Dialogs.content(scroll, new JButton("Close"))));
      d[0].pack();
    });
    settle(() -> {
      try {
        got[0] = d[0].isResizable();
        got[1] = d[0].getSize();
        got[2] = d[0].getMinimumSize();
        got[3] = d[0].getContentPane().getLayout().minimumLayoutSize(d[0].getContentPane()).height
            < d[0].getContentPane().getHeight();
      } finally {
        d[0].dispose();
      }
    });
    assertEquals("resizable", true, got[0]);
    assertTrue("its layout could shrink", (Boolean) got[3]);
    assertEquals("the window cannot: its minimum is its packed size", got[1], got[2]);
  }

  // ---------------------------------------------------------------- work area

  @Test
  public void aCappedScrollPaneKeepsItsDialogInASmallWorkArea() throws Exception {
    WorkArea.simulate(new Rectangle(0, 0, 800, 400));
    final Object[] got = new Object[5];
    settle(() -> {
      final JScrollPane scroll = WorkArea.capScroll(new JScrollPane(new JTextArea(100, 40)));
      final FormGroup g = new FormGroup(1);
      g.span(Dialogs.message("Details of the error"), false);
      g.unrel().spanToBottom(scroll);
      final JOptionPane pane = new JOptionPane(Dialogs.asMessage(g, true));
      final JDialog d = pane.createDialog(null, "Error");
      try {
        got[0] = d.getSize();
        got[1] = WorkArea.isCapped(scroll);
        final JButton ok = descendants(d.getContentPane()).stream().filter(c -> c instanceof JButton)
            .map(c -> (JButton) c).findFirst().orElseThrow();
        got[2] = SwingUtilities.convertRectangle(ok.getParent(), ok.getBounds(), d);
        got[3] = scroll.getViewport().getExtentSize().height;
        got[4] = scroll.getViewport().getViewSize().height;
      } finally {
        d.dispose();
      }
    });
    final Dimension size = (Dimension) got[0];
    assertTrue("capped", (Boolean) got[1]);
    assertTrue("no taller than the room: " + size, size.height <= 400 - WorkArea.MARGIN);
    assertTrue("no wider than the room: " + size, size.width <= 800 - WorkArea.MARGIN);
    final Rectangle ok = (Rectangle) got[2];
    assertTrue("the button shows whole: " + ok + " in " + size, ok.y + ok.height <= size.height);
    assertTrue("the text scrolls", (Integer) got[3] < (Integer) got[4]);
  }

  @Test
  public void aCappedScrollPaneMakesRoomForTheTitleBarTheLookAndFeelGivesItsWindow() throws Exception {
    // FlatLaf puts its own title bar in the root pane in place of the system's in the root pane's "ancestor" event,
    // after the scroll pane became displayable. The stand-in here makes the window taller by more than a pixel, so that
    // a cap made before it fails at every display scale, not only at those where the two title bars differ.
    final int titleBar = 60;
    WorkArea.simulate(new Rectangle(0, 0, 800, 400));
    final Object[] got = new Object[3];
    settle(() -> {
      final JScrollPane scroll = WorkArea.capScroll(new JScrollPane(new JTextArea(100, 40)));
      final JDialog d = new JDialog();
      final JPanel content = new JPanel(new BorderLayout());
      content.add(Dialogs.content(scroll, new JButton("Close")), BorderLayout.CENTER);
      d.setContentPane(content);
      d.getRootPane().addPropertyChangeListener("ancestor", e -> {
        if (e.getNewValue() == d) {
          content.add(Box.createVerticalStrut(titleBar), BorderLayout.NORTH);
        }
      });
      d.pack();
      try {
        got[0] = d.getSize();
        got[1] = WorkArea.isCapped(scroll);
        got[2] = content.getComponentCount();
      } finally {
        d.dispose();
      }
    });
    final Dimension size = (Dimension) got[0];
    assertEquals("the title bar went in", 2, got[2]);
    assertTrue("capped", (Boolean) got[1]);
    assertTrue("no taller than the room with the title bar: " + size, size.height <= 400 - WorkArea.MARGIN);
  }

  @Test
  public void aCappedScrollPaneMakesRoomForTheTitleBarInADialogPackedOffTheEdt() throws Exception {
    // as a run thread opens the "Delete the files?" dialog. The listener that caps again then waits for the root pane's
    // "ancestor" event itself, not for the EDT: on Windows the EDT waits for the tree lock while the window is made
    // displayable, but another toolkit's EDT could be idle
    final int titleBar = 60;
    WorkArea.simulate(new Rectangle(0, 0, 800, 400));
    final JScrollPane scroll = WorkArea.capScroll(new JScrollPane(new JTextArea(100, 40)));
    final JDialog d = new JDialog();
    final JPanel content = new JPanel(new BorderLayout());
    content.add(Dialogs.content(scroll, new JButton("Close")), BorderLayout.CENTER);
    d.setContentPane(content);
    final int listeners = d.getRootPane().getPropertyChangeListeners("ancestor").length;
    d.getRootPane().addPropertyChangeListener("ancestor", e -> {
      if (e.getNewValue() == d) {
        content.add(Box.createVerticalStrut(titleBar), BorderLayout.NORTH);
      }
    });
    try {
      d.pack();
      settle(() -> {});
      assertTrue("no taller than the room with the title bar: " + d.getSize(), d.getHeight() <= 400 - WorkArea.MARGIN);
      assertEquals("no listener of the cap left on the root pane", listeners + 1,
          d.getRootPane().getPropertyChangeListeners("ancestor").length);
    } finally {
      settle(d::dispose);
    }
  }

  @Test
  public void aScrollPaneAddedToAWindowAlreadyDisplayableLeavesNoListenerOnItsRootPane() throws Exception {
    // its root pane fires no "ancestor" event then: the listener that waits for one goes once the event queue is idle
    WorkArea.simulate(new Rectangle(0, 0, 800, 400));
    final int[] got = new int[2];
    final JDialog[] d = new JDialog[1];
    settle(() -> {
      d[0] = new JDialog();
      d[0].setContentPane(new JPanel(new BorderLayout()));
      d[0].pack();
      got[0] = d[0].getRootPane().getPropertyChangeListeners("ancestor").length;
      d[0].getContentPane().add(WorkArea.capScroll(new JScrollPane(new JTextArea(100, 40))), BorderLayout.CENTER);
    });
    settle(() -> {
      try {
        got[1] = d[0].getRootPane().getPropertyChangeListeners("ancestor").length;
      } finally {
        d[0].dispose();
      }
    });
    assertEquals("no listener left on the root pane", got[0], got[1]);
  }

  @Test
  public void aScrollPaneIsNotCappedInALargeWorkArea() throws Exception {
    WorkArea.simulate(new Rectangle(0, 0, 3840, 2112));
    final Object[] got = new Object[2];
    settle(() -> {
      final JTextArea text = new JTextArea(10, 40);
      final JScrollPane scroll = WorkArea.capScroll(new JScrollPane(text));
      final JDialog d = new JDialog();
      d.setContentPane(Dialogs.content(scroll, new JButton("OK")));
      d.pack();
      try {
        got[0] = WorkArea.isCapped(scroll);
        got[1] = scroll.getViewport().getExtentSize().height >= text.getPreferredSize().height;
      } finally {
        d.dispose();
      }
    });
    assertFalse("left at its own size", (Boolean) got[0]);
    assertTrue("the text shows whole", (Boolean) got[1]);
  }

  @Test
  public void aCappedTableShowsAllItsRowsAndItsHeaderWhereItFits() throws Exception {
    WorkArea.simulate(new Rectangle(0, 0, 1280, 672));
    final int[] got = new int[4];
    settle(() -> {
      final DefaultTableModel model = new DefaultTableModel(new Object[] {"To be deleted"}, 0);
      for (int i = 0; i < 4; i++) {
        model.addRow(new Object[] {"C:\\results\\interact-" + i + ".pep.xml"});
      }
      final JTable table = new JTable(model);
      final JScrollPane scroll = WorkArea.capScroll(new JScrollPane(Dialogs.visibleRows(table, 4)));
      final FormGroup g = new FormGroup(1);
      g.span(Dialogs.message(LONG_TEXT), false);
      g.unrel().spanToBottom(scroll);
      final JDialog d = new JOptionPane(Dialogs.asMessage(g, true)).createDialog(null, "Delete the files?");
      try {
        got[0] = scroll.getViewport().getExtentSize().height;
        got[1] = 4 * table.getRowHeight();
        got[2] = scroll.getColumnHeader() == null ? 0 : scroll.getColumnHeader().getHeight();
        got[3] = WorkArea.isCapped(scroll) ? 1 : 0;
      } finally {
        d.dispose();
      }
    });
    assertEquals("every row shows", got[1], got[0]);
    assertTrue("the header shows", got[2] > 0);
    assertEquals("not capped", 0, got[3]);
  }

  @Test
  public void fitShrinksAWindowToItsRoomAndLeavesOneThatFits() throws Exception {
    WorkArea.simulate(new Rectangle(0, 0, 1280, 672));
    final Dimension[] got = new Dimension[2];
    settle(() -> {
      final JDialog big = new JDialog();
      big.setSize(2000, 2000);
      final JDialog small = new JDialog();
      small.setSize(300, 200);
      got[0] = WorkArea.fit(big).getSize();
      got[1] = WorkArea.fit(small).getSize();
      big.dispose();
      small.dispose();
    });
    assertEquals("1280x720 less a 48 px taskbar, less 40 px each way", new Dimension(1240, 632), got[0]);
    assertEquals(new Dimension(300, 200), got[1]);
  }

  @Test
  public void theWorkAreaIsTheScreensLessItsTaskbar() throws Exception {
    final Rectangle[] got = new Rectangle[2];
    final Dimension[] room = new Dimension[1];
    settle(() -> {
      final GraphicsConfiguration gc = GraphicsEnvironment.getLocalGraphicsEnvironment().getDefaultScreenDevice()
          .getDefaultConfiguration();
      final Rectangle b = gc.getBounds();
      final Insets in = Toolkit.getDefaultToolkit().getScreenInsets(gc);
      got[0] = new Rectangle(b.x + in.left, b.y + in.top, b.width - in.left - in.right, b.height - in.top - in.bottom);
      got[1] = WorkArea.of(new JLabel());
      room[0] = WorkArea.room(new JLabel());
    });
    assertEquals("the default screen's, for a component in no window", got[0], got[1]);
    assertEquals(new Dimension(got[0].width - WorkArea.MARGIN, got[0].height - WorkArea.MARGIN), room[0]);
  }

  // ---------------------------------------------------------------- names

  @Test
  public void theHelpersNameNoComponent() throws Exception {
    final List<String> names = new ArrayList<>();
    settle(() -> {
      final JButton ok = new JButton("OK");
      ok.setName("dialog.ok");
      final JPanel content = Dialogs.content(Dialogs.message(LONG_TEXT), ok);
      final JComponent message = Dialogs.asMessage(Dialogs.message(LONG_TEXT), true);
      assertSame(message, Dialogs.resizable(message));
      final JScrollPane text = WorkArea.capScroll(Dialogs.scrollText(new JEditorPane("text/html", LONG_TEXT), 40, 6));
      final JScrollPane editor = Dialogs.scrollEditor(new JEditorPane("text/html", LONG_TEXT), 40, 6);
      final JPanel buttons = Dialogs.content(new JPanel(), Dialogs.okCancel(new JButton("Save"), new JButton("Cancel")));
      final List<Component> all = new ArrayList<>(List.of(content, message, text, editor, buttons));
      all.addAll(descendants(content));
      all.addAll(descendants(text));
      all.addAll(descendants(editor));
      all.addAll(descendants(buttons));
      for (Component c : all) {
        if (c.getName() != null) {
          names.add(c.getName());
        }
      }
    });
    assertEquals("only the button's own name", List.of("dialog.ok"), names);
  }

  @Test
  public void aSimulatedWorkAreaHoldsUntilCleared() {
    WorkArea.simulate(new Rectangle(0, 0, 100, 100));
    assertEquals(new Rectangle(0, 0, 100, 100), WorkArea.of(null));
    assertEquals(new Dimension(60, 60), WorkArea.room(null));
    WorkArea.simulate(null);
    assertFalse("back to the screens", new Rectangle(0, 0, 100, 100).equals(WorkArea.of(null)));
  }

  /** Lays {@code root} out at {@code width} x {@code height}, the panels inside it too. */
  private static void layOut(java.awt.Container root, int width, int height) {
    for (int pass = 0; pass < 3; pass++) {
      root.setSize(width, height);
      layOutTree(root);
    }
  }

  private static void layOutTree(java.awt.Container c) {
    c.doLayout();
    for (Component child : c.getComponents()) {
      if (child instanceof java.awt.Container) {
        layOutTree((java.awt.Container) child);
      }
    }
  }
}
