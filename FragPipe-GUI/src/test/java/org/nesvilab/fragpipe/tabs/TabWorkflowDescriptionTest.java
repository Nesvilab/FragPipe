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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import com.formdev.flatlaf.util.UIScale;
import java.awt.Color;
import java.awt.Component;
import java.awt.Container;
import java.awt.Graphics2D;
import java.awt.GraphicsEnvironment;
import java.awt.geom.Rectangle2D;
import java.awt.image.BufferedImage;
import java.io.Reader;
import java.net.MalformedURLException;
import java.net.URL;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import java.util.concurrent.atomic.AtomicReference;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import javax.swing.JEditorPane;
import javax.swing.JFrame;
import javax.swing.LookAndFeel;
import javax.swing.SwingUtilities;
import javax.swing.UIManager;
import javax.swing.event.HyperlinkEvent;
import javax.swing.text.BadLocationException;
import javax.swing.text.Document;
import javax.swing.text.Element;
import org.junit.AfterClass;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.theme.FragPipeTheme;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.HtmlStyledJEditorPane;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * The workflow's description on the Workflow tab, under FlatLaf with FragPipe's theme: read-only, a link it cannot
 * open ignored, {@code unrel} under the workflow row, on the theme's tint with rounded corners and no outline, its text
 * {@value TabWorkflow#DESCRIPTION_PAD_Y} px from the tint above and below whatever block it starts and ends with, also
 * when Swing reads it in parts, and {@value TabWorkflow#DESCRIPTION_PAD_X} px left and right, a first or last block
 * with a background or border of its own painted around its text, its paragraphs {@value
 * TabWorkflow#DESCRIPTION_PARAGRAPH_GAP} px apart, in every built-in workflow too, the tint as tall as the text after
 * the window is resized; its text, which the save dialog gets and a copy carries, without added markup; the editor of
 * "Assign workflow description" with its paragraphs as far apart; and other HTML panes keeping Swing's 15 px. The tab
 * is laid out in a frame that is packed, never shown. Without a display the tests are skipped.
 */
public class TabWorkflowDescriptionTest {

  /** Two paragraphs, as the built-in workflows write their descriptions. */
  private static final String TWO = "<p dir=\"ltr\">First paragraph.</p>\n<p dir=\"ltr\">Second paragraph.</p>";
  /** The room Swing's default style sheet puts above a paragraph. */
  private static final int SWING_PARAGRAPH_GAP = 15;

  private static LookAndFeel previous;
  private static TabWorkflow tab;
  private static JFrame frame;

  @BeforeClass
  public static void buildTheTabUnderTheTheme() throws Exception {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
    previous = UIManager.getLookAndFeel();
    SwingUtilities.invokeAndWait(SwingUtils::setLaf);
    tab = PanelTestSupport.build(() -> {
      final boolean wasHeadless = Fragpipe.headless;
      Fragpipe.headless = true; // as a headless run builds it, which loads no workflow
      try {
        return new TabWorkflow();
      } finally {
        Fragpipe.headless = wasHeadless;
      }
    });
    PanelTestSupport.settle(() -> {
      frame = new JFrame();
      frame.add(tab);
      frame.pack(); // gives the frame a peer, so that it lays out, without showing it
      frame.setSize(1280, 1000);
      frame.validate();
    });
  }

  /**
   * The tab and its panels register on the bus and post themselves there; they are taken off again. The look and feel
   * is put back whatever the setup got to.
   */
  @AfterClass
  public static void cleanUp() throws Exception {
    PanelTestSupport.settle(() -> {
      try {
        if (tab != null) {
          final List<Component> all = new ArrayList<>();
          all.add(tab);
          all.addAll(PanelTestSupport.descendants(tab));
          for (Component c : all) {
            if (Bus.isRegistered(c)) {
              Bus.unregister(c);
            }
            Bus.removeStickyEvent((Object) c);
          }
        }
        if (frame != null) {
          frame.dispose();
        }
      } finally {
        if (previous != null) {
          try {
            UIManager.setLookAndFeel(previous);
          } catch (Exception e) {
            throw new IllegalStateException(e);
          }
        }
      }
    });
  }

  @Test
  public void theDescriptionIsReadOnlyAndShownOnlyWhileItSaysSomething() throws Exception {
    final HtmlStyledJEditorPane pane = tab.workflowDescriptionPane();
    showDescription("");
    assertFalse("no description, no pane", pane.isVisible());
    showDescription(TWO);
    assertTrue("a description shows", pane.isVisible());
    assertFalse("read-only", pane.isEditable());
  }

  @Test
  public void aLinkThatCannotBeOpenedIsIgnored() throws Exception {
    // read-only, the pane follows its links; one a description written by hand can have must not raise an error
    SwingUtilities.invokeAndWait(() -> {
      final HtmlStyledJEditorPane pane = tab.workflowDescriptionPane();
      // relative: Swing makes no URL of it, as the text has no base
      pane.fireHyperlinkUpdate(new HyperlinkEvent(pane, HyperlinkEvent.EventType.ACTIVATED, null, "www.example.org"));
      try {
        final String spaced = "http://example.org/a b";
        pane.fireHyperlinkUpdate(new HyperlinkEvent(pane, HyperlinkEvent.EventType.ACTIVATED, new URL(spaced), spaced));
      } catch (MalformedURLException e) {
        throw new IllegalStateException(e);
      }
    });
  }

  @Test
  public void theTintStartsUnrelUnderTheWorkflowRowAtTheLabelColumnAndFillsTheCard() throws Exception {
    showDescription(TWO);
    final int[] got = new int[4];
    SwingUtilities.invokeAndWait(() -> {
      final HtmlStyledJEditorPane pane = tab.workflowDescriptionPane();
      final Container group = pane.getParent();
      int above = 0;
      int left = Integer.MAX_VALUE;
      for (Component c : group.getComponents()) {
        if (c != pane && c.isVisible() && c.getY() + c.getHeight() <= pane.getY()) {
          above = Math.max(above, c.getY() + c.getHeight());
          left = Math.min(left, c.getX());
        }
      }
      got[0] = pane.getY() - above;
      got[1] = pane.getX();
      got[2] = left;
      got[3] = group.getWidth() - pane.getWidth();
    });
    assertEquals("12 px (unrel) from the bottom of the workflow row to the tint", UIScale.scale(12), got[0]);
    assertEquals("the tint starts at the label column, where the rows above start", got[2], got[1]);
    assertEquals("the tint is as wide as the card's content", 0, got[3]);
  }

  @Test
  public void theTintIsTheThemesWithRoundedCornersAndNoOutline() throws Exception {
    showDescription(TWO);
    final AtomicReference<BufferedImage> img = new AtomicReference<>();
    SwingUtilities.invokeAndWait(() -> {
      final HtmlStyledJEditorPane pane = tab.workflowDescriptionPane();
      final BufferedImage b = new BufferedImage(pane.getWidth(), pane.getHeight(), BufferedImage.TYPE_INT_ARGB);
      final Graphics2D g = b.createGraphics();
      try {
        pane.paint(g);
      } finally {
        g.dispose();
      }
      img.set(b);
    });
    final BufferedImage b = img.get();
    final int tint = new Color(0xEFF6FF).getRGB();
    assertEquals("the theme's note background", new Color(0xEFF6FF), FragPipeTheme.noteBackground(null));
    final int w = b.getWidth();
    final int h = b.getHeight();
    assertEquals("tint above the text", tint, b.getRGB(w / 2, 1));
    assertEquals("tint left of the text", tint, b.getRGB(2, h / 2));
    assertEquals("tint right of the text", tint, b.getRGB(w - 3, h / 2));
    assertEquals("no outline at the top edge", tint, b.getRGB(w / 2, 0));
    assertEquals("no outline at the bottom edge", tint, b.getRGB(w / 2, h - 1));
    assertEquals("no outline at the left edge", tint, b.getRGB(0, h / 2));
    assertEquals("no outline at the right edge", tint, b.getRGB(w - 1, h / 2));
    assertTrue("rounded top left corner", (b.getRGB(0, 0) >>> 24) < 128);
    assertTrue("rounded bottom right corner", (b.getRGB(w - 1, h - 1) >>> 24) < 128);
  }

  @Test
  public void theTextIsPaddedEvenlyInsideTheTintAndItsParagraphsAreSixPxApart() throws Exception {
    showDescription(TWO);
    final double[] got = new double[5];
    SwingUtilities.invokeAndWait(() -> {
      final HtmlStyledJEditorPane pane = tab.workflowDescriptionPane();
      final Rectangle2D first = lineOf(pane, "First");
      final Rectangle2D second = lineOf(pane, "Second");
      got[0] = first.getY();
      got[1] = pane.getHeight() - second.getMaxY();
      got[2] = first.getX();
      got[3] = second.getY() - first.getMaxY();
      got[4] = pane.getPreferredSize().height - pane.getHeight();
    });
    assertEquals("room above the text", UIScale.scale(TabWorkflow.DESCRIPTION_PAD_Y), got[0], 0);
    assertEquals("room below the text, as much as above", UIScale.scale(TabWorkflow.DESCRIPTION_PAD_Y), got[1], 0);
    assertEquals("room left of the text", UIScale.scale(TabWorkflow.DESCRIPTION_PAD_X), got[2], 0);
    assertEquals("room between the paragraphs", UIScale.scale(TabWorkflow.DESCRIPTION_PARAGRAPH_GAP), got[3], 0);
    assertEquals("the pane is as tall as its text", 0, got[4], 0);
  }

  @Test
  public void everyBuiltInDescriptionHasItsParagraphsSixPxApart() throws Exception {
    // the pane's rule alone spaces them: an empty paragraph shows a blank line, a paragraph's own margin-top of 0 and
    // text outside a paragraph none, which a rule cannot change
    final Path dir = Paths.get("..", "workflows");
    Assume.assumeTrue("no built-in workflows next to the GUI project", Files.isDirectory(dir));
    final List<Path> workflows;
    try (Stream<Path> s = Files.list(dir)) {
      workflows = s.filter(p -> p.toString().endsWith(".workflow")).sorted().collect(Collectors.toList());
    }
    assertFalse(workflows.isEmpty());
    final int gap = UIScale.scale(TabWorkflow.DESCRIPTION_PARAGRAPH_GAP);
    final List<String> wrong = new ArrayList<>();
    for (Path w : workflows) {
      final Properties props = new Properties();
      try (Reader r = Files.newBufferedReader(w, StandardCharsets.UTF_8)) {
        props.load(r);
      }
      final String description = props.getProperty("workflow.description", "");
      if (description.isBlank()) {
        continue;
      }
      showDescription(description);
      SwingUtilities.invokeAndWait(() -> {
        final JEditorPane pane = tab.workflowDescriptionPane();
        final Document doc = pane.getDocument();
        Element body = null;
        for (int i = 0; i < doc.getDefaultRootElement().getElementCount(); i++) {
          if ("body".equals(doc.getDefaultRootElement().getElement(i).getName())) {
            body = doc.getDefaultRootElement().getElement(i);
          }
        }
        assertTrue(w + " has a body", body != null);
        try {
          Element above = null;
          for (int i = 0; i < body.getElementCount(); i++) {
            final Element block = body.getElement(i);
            final String text = doc.getText(block.getStartOffset(), block.getEndOffset() - block.getStartOffset());
            if (text.isBlank()) {
              continue;
            }
            if (above != null) {
              final double room = pane.modelToView2D(block.getStartOffset()).getY()
                  - pane.modelToView2D(above.getEndOffset() - 1).getMaxY();
              if (room != gap) {
                wrong.add(w.getFileName() + ": " + room + " px above \"" + text.trim().substring(0,
                    Math.min(40, text.trim().length())) + "\"");
              }
            }
            above = block;
          }
        } catch (BadLocationException e) {
          throw new IllegalStateException(e);
        }
      });
    }
    assertTrue(gap + " px between paragraphs, but\n" + String.join("\n", wrong), wrong.isEmpty());
  }

  @Test
  public void theRoomAboveAndBelowIsTheSameWhateverBlockTheTextStartsAndEndsWith() throws Exception {
    final Map<String, String> samples = new LinkedHashMap<>();
    samples.put("text without paragraphs", "Description not present");
    samples.put("paragraphs with their own margin, as older descriptions have", "<p style=\"margin-top: 0\">First.</p><p style=\"margin-top: 0\">Last.</p>");
    samples.put("paragraphs in a division", "<div><p>First.</p><p>Last.</p></div>");
    samples.put("a list", "<ul><li>First.</li><li>Last.</li></ul>");
    samples.put("a heading and a paragraph", "<h3>First.</h3><p>Last.</p>");
    final int pad = UIScale.scale(TabWorkflow.DESCRIPTION_PAD_Y);
    for (Map.Entry<String, String> s : samples.entrySet()) {
      showDescription(s.getValue());
      final double[] got = new double[2];
      final String first = s.getKey().startsWith("text") ? "Description" : "First.";
      final String last = s.getKey().startsWith("text") ? "present" : "Last.";
      SwingUtilities.invokeAndWait(() -> {
        final HtmlStyledJEditorPane pane = tab.workflowDescriptionPane();
        got[0] = lineOf(pane, first).getY();
        got[1] = pane.getHeight() - lineOf(pane, last).getMaxY();
      });
      assertEquals("room above " + s.getKey(), pad, got[0], 0);
      assertEquals("room below " + s.getKey(), pad, got[1], 0);
    }
  }

  /**
   * Swing reads a long text in parts (100 tokens, then 500, ...): a block that is last in one part is not last once the
   * next is read, and keeps the room below it.
   */
  @Test
  public void onlyTheLastBlockOfALongTextLosesTheRoomBelowIt() throws Exception {
    // Swing reads a text this long in parts; whichever block is open when a part ends must keep the room below it.
    // Every block here has some (a heading's and a list's 10), so wherever the parts split, a lost room shows.
    final StringBuilder sb = new StringBuilder();
    final int sections = 40;
    for (int i = 0; i < sections; i++) {
      sb.append("<h3>Head").append(i).append("x with <i>italic</i> and <b>bold</b></h3>")
          .append("<ul><li>Item").append(i).append("x with <i>italic</i> and <b>bold</b>.</li></ul>");
    }
    showDescription(sb.toString());
    final double[] underHead = new double[sections];
    final double[] underList = new double[sections - 1];
    final double[] ends = new double[2];
    SwingUtilities.invokeAndWait(() -> {
      final HtmlStyledJEditorPane pane = tab.workflowDescriptionPane();
      ends[0] = lineOf(pane, "Head0x").getY();
      ends[1] = pane.getHeight() - lineOf(pane, "Item" + (sections - 1) + "x").getMaxY();
      for (int i = 0; i < sections; i++) {
        underHead[i] = lineOf(pane, "Item" + i + "x").getY() - lineOf(pane, "Head" + i + "x").getMaxY();
        if (i + 1 < sections) {
          underList[i] = lineOf(pane, "Head" + (i + 1) + "x").getY() - lineOf(pane, "Item" + i + "x").getMaxY();
        }
      }
    });
    for (int i = 1; i < sections; i++) {
      assertEquals("room under heading " + i + ", as under the first", underHead[0], underHead[i], 0);
    }
    for (int i = 1; i < sections - 1; i++) {
      assertEquals("room under list " + i + ", as under the first", underList[0], underList[i], 0);
    }
    final int pad = UIScale.scale(TabWorkflow.DESCRIPTION_PAD_Y);
    assertEquals("room above the first block", pad, ends[0], 0);
    assertEquals("room below the last block, which alone loses its own", pad, ends[1], 0);
  }

  @Test
  public void aFirstOrLastBlockWithABackgroundOrBorderIsPaintedAroundItsText() throws Exception {
    // Swing paints such a box inside the block's margins, and the text inside its border and padding, so that block
    // keeps its room: without it, the box would cut through the text
    final Color yellow = new Color(0xFFFF00);
    final Color red = new Color(0xFF0000);
    final Map<String, String> samples = new LinkedHashMap<>();
    samples.put("a first paragraph with a background",
        "<p style=\"background-color: #ffff00\">Boxed first.</p><p>Plain.</p>");
    samples.put("a last paragraph with a background and room below it",
        "<p>Plain.</p><p style=\"background-color: #ffff00; margin-bottom: 10\">Boxed last.</p>");
    samples.put("a division with a border and padding",
        "<div style=\"border: 2px solid #ff0000; padding: 8\">Boxed only.</div>");
    final List<String> wrong = new ArrayList<>();
    for (Map.Entry<String, String> s : samples.entrySet()) {
      showDescription(s.getValue());
      final AtomicReference<BufferedImage> img = new AtomicReference<>();
      final Rectangle2D[] line = new Rectangle2D[1];
      SwingUtilities.invokeAndWait(() -> {
        final HtmlStyledJEditorPane pane = tab.workflowDescriptionPane();
        line[0] = lineOf(pane, "Boxed");
        final BufferedImage b = new BufferedImage(pane.getWidth(), pane.getHeight(), BufferedImage.TYPE_INT_ARGB);
        final Graphics2D g = b.createGraphics();
        try {
          pane.paint(g);
        } finally {
          g.dispose();
        }
        img.set(b);
      });
      // a column right of the short text, which only the box's fill and the border's top and bottom cross
      final BufferedImage b = img.get();
      final int x = b.getWidth() / 2;
      final int top = (int) Math.floor(line[0].getY());
      final int bottom = (int) Math.ceil(line[0].getMaxY());
      final Color box = s.getKey().contains("border") ? red : yellow;
      int first = -1;
      int last = -1;
      for (int y = 0; y < b.getHeight(); y++) {
        if (b.getRGB(x, y) == box.getRGB()) {
          if (first < 0) {
            first = y;
          }
          last = y;
          if (box == red && y >= top && y < bottom) {
            wrong.add(s.getKey() + ": a border across the text at row " + y);
          }
        }
      }
      if (first < 0 || first > top) {
        wrong.add(s.getKey() + ": the box starts at row " + first + ", below the text's top at " + top);
      }
      if (last < bottom - 1) {
        wrong.add(s.getKey() + ": the box ends at row " + last + ", above the text's bottom at " + bottom);
      }
    }
    assertTrue(String.join("\n", wrong), wrong.isEmpty());
  }

  @Test
  public void aLongDescriptionWrapsInsideTheRoomOnTheRight() throws Exception {
    final String sentence = "Builds an empirical spectral library from peptides identified in the DIA runs themselves. ";
    showDescription("<p>" + sentence.repeat(8) + "</p>");
    final double[] got = new double[2];
    SwingUtilities.invokeAndWait(() -> {
      final HtmlStyledJEditorPane pane = tab.workflowDescriptionPane();
      final Document doc = pane.getDocument();
      double right = 0;
      try {
        for (int i = 0; i + 1 < doc.getLength(); i++) {
          // a character's right edge: where the next one starts, which on a wrapped line is the space after it
          final Rectangle2D at = pane.modelToView2D(i);
          final Rectangle2D next = pane.modelToView2D(i + 1);
          if (!Character.isWhitespace(doc.getText(i, 1).charAt(0)) && next.getY() == at.getY()) {
            right = Math.max(right, next.getX());
          }
        }
      } catch (BadLocationException e) {
        throw new IllegalStateException(e);
      }
      got[0] = right;
      got[1] = pane.getWidth();
    });
    assertTrue("wrapped to more than one line", got[0] > 0);
    assertTrue("no text in the " + UIScale.scale(TabWorkflow.DESCRIPTION_PAD_X) + " px on the right: text to "
        + got[0] + " of " + got[1], got[0] <= got[1] - UIScale.scale(TabWorkflow.DESCRIPTION_PAD_X));
  }

  @Test
  public void theTintStaysAsTallAsTheTextWhenTheWindowIsMadeWiderOrNarrower() throws Exception {
    final String sentence = "Builds an empirical spectral library from peptides identified in the DIA runs themselves. ";
    final String long3 = "<p>" + sentence.repeat(6) + "</p>\n<p>" + sentence.repeat(3) + "</p>\n<p>"
        + sentence.repeat(4) + "Last.</p>";
    try {
      showDescription(long3);
      for (int width : new int[] {1700, 900, 1400}) {
        PanelTestSupport.settle(() -> {
          frame.setSize(width, 1000);
          frame.validate();
        });
        PanelTestSupport.settle(() -> frame.validate()); // the layout the resize asks for, as the window has it
        final double[] got = new double[3];
        SwingUtilities.invokeAndWait(() -> {
          final HtmlStyledJEditorPane pane = tab.workflowDescriptionPane();
          got[0] = pane.getHeight() - lineOf(pane, "Last.").getMaxY();
          got[1] = pane.getPreferredSize().height - pane.getHeight();
          got[2] = pane.getWidth();
        });
        assertEquals("room below the last line in a window " + width + " px wide (pane " + got[2] + " px)",
            UIScale.scale(TabWorkflow.DESCRIPTION_PAD_Y), got[0], 0);
        assertEquals("as tall as its text at its width, in a window " + width + " px wide", 0, got[1], 0);
      }
    } finally {
      PanelTestSupport.settle(() -> {
        frame.setSize(1280, 1000);
        frame.validate();
      });
      PanelTestSupport.settle(() -> frame.validate());
    }
  }

  @Test
  public void paragraphsInAListItemKeepNoRoomBetweenThem() throws Exception {
    showDescription("<p>Intro.</p><ul><li><p>First.</p><p>Second.</p></li></ul><p>End.</p>");
    final double[] gap = new double[1];
    SwingUtilities.invokeAndWait(() -> {
      final HtmlStyledJEditorPane pane = tab.workflowDescriptionPane();
      gap[0] = lineOf(pane, "Second").getY() - lineOf(pane, "First").getMaxY();
    });
    assertEquals("default.css's li p, which the description's own p rule would beat", 0, gap[0], 0);
  }

  @Test
  public void theSaveDialogAndACopyGetTheTextWithoutAddedMarkup() throws Exception {
    showDescription(TWO);
    final String[] got = new String[2];
    final double[] gap = new double[1];
    SwingUtilities.invokeAndWait(() -> {
      // what actionSaveWorkflow gives the save dialog, and what a copy of the text writes (the kit's HTMLWriter)
      got[0] = SwingUtils.tryExtractHtmlBody(tab.workflowDescriptionPane().getText());
      final HtmlStyledJEditorPane ep = TabWorkflow.createSaveWorkflowForm("Name",
          tab.workflowDescriptionPane().getText(), true).description();
      layOut(ep, 400);
      gap[0] = lineOf(ep, "Second").getY() - lineOf(ep, "First").getMaxY();
      got[1] = SwingUtils.tryExtractHtmlBody(ep.getText()); // what actionSaveWorkflow saves
    });
    for (String text : got) {
      assertFalse("no margin added: " + text, text.contains("margin"));
      assertFalse("no style added: " + text, text.contains("style"));
      assertTrue(text, text.contains("First paragraph.") && text.contains("Second paragraph."));
    }
    assertEquals("the editor's paragraphs are as far apart as the tab's",
        UIScale.scale(TabWorkflow.DESCRIPTION_PARAGRAPH_GAP), gap[0], 0);
  }

  @Test
  public void otherHtmlPanesKeepSwingsParagraphGap() throws Exception {
    final double[] gap = new double[1];
    SwingUtilities.invokeAndWait(() -> {
      final HtmlStyledJEditorPane ep = new HtmlStyledJEditorPane(TWO);
      layOut(ep, 400);
      gap[0] = lineOf(ep, "Second").getY() - lineOf(ep, "First").getMaxY();
    });
    assertEquals("Swing's default style sheet, which every HTML pane shares, is left as it was",
        SWING_PARAGRAPH_GAP, gap[0], 0);
  }

  /** Shows {@code description} on the tab and lays the frame out again, as the page is when it changes. */
  private static void showDescription(String description) throws Exception {
    PanelTestSupport.settle(() -> tab.setWorkflowDescription(description));
    PanelTestSupport.settle(() -> frame.validate());
  }

  /** Makes {@code ep} {@code width} px wide and as tall as its text at that width. */
  private static void layOut(JEditorPane ep, int width) {
    ep.setSize(width, 1);
    ep.setSize(width, ep.getPreferredSize().height);
  }

  /** The box of the start of {@code word} in {@code ep}: the line it starts, as tall as its text. */
  private static Rectangle2D lineOf(JEditorPane ep, String word) {
    try {
      final Document doc = ep.getDocument();
      final int at = doc.getText(0, doc.getLength()).indexOf(word);
      assertTrue(word + " in " + doc.getText(0, doc.getLength()), at >= 0);
      return ep.modelToView2D(at);
    } catch (BadLocationException e) {
      throw new IllegalStateException(e);
    }
  }
}
