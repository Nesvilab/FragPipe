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
import static org.junit.Assert.assertNotEquals;
import static org.junit.Assert.assertSame;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.utils.swing.PanelTestSupport.settle;

import com.formdev.flatlaf.util.UIScale;
import java.awt.Color;
import java.awt.Component;
import java.awt.Container;
import java.awt.Graphics2D;
import java.awt.GraphicsEnvironment;
import java.awt.Insets;
import java.awt.Rectangle;
import java.awt.image.BufferedImage;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import javax.swing.JButton;
import javax.swing.JCheckBox;
import javax.swing.JComboBox;
import javax.swing.JComponent;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JRadioButton;
import javax.swing.LookAndFeel;
import javax.swing.SwingUtilities;
import javax.swing.UIManager;
import org.junit.AfterClass;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.theme.FragPipeTheme;
import org.nesvilab.fragpipe.theme.StepBadgeIcon;
import org.nesvilab.utils.SwingUtils;

/**
 * The layout helpers a tab is built with to FragPipe's spacing scale, under FlatLaf with FragPipe's theme
 * ({@link SwingUtils#setLaf}), as FragPipe runs: the cards, with a check box for a title or a step number; the groups,
 * their label columns, field widths, rows and gaps; the notes; the grids; the page, columns, stacks, toggle bar and
 * check box grid; a block shown or hidden, and a label that changes height. None of them names a component, so none
 * adds a key to a saved workflow.
 */
public class FormHelpersTest {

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

  // ---------------------------------------------------------------- cards

  @Test
  public void aPaddedCardHoldsItsRoomAndALegacyCardKeepsItsOwn() throws Exception {
    final Insets[] insets = new Insets[2];
    final int[] font = new int[1];
    settle(() -> {
      final JPanel padded = new JPanel();
      padded.setBorder(BoldTitledBorder.padded("Title"));
      final JPanel legacy = new JPanel();
      legacy.setBorder(new BoldTitledBorder("Title"));
      insets[0] = padded.getInsets();
      insets[1] = legacy.getInsets();
      font[0] = padded.getFontMetrics(((BoldTitledBorder) padded.getBorder()).titleFont(padded)).getHeight();
    });
    final int line = Math.max(1, UIScale.scale(1));
    assertEquals("content 12 px inside the outline, the outline at the edge", line + UIScale.scale(12), insets[0].left);
    assertEquals(insets[0].left, insets[0].right);
    assertEquals(insets[0].left, insets[0].bottom);
    assertEquals("9 px above the title, 9 px below it", line + UIScale.scale(9) + font[0] + UIScale.scale(9),
        insets[0].top);
    assertEquals("a legacy card: 4 px outside, 5 px inside, for a layout with insets",
        UIScale.scale(4) + line + UIScale.scale(5), insets[1].left);
  }

  @Test
  public void cardsOnAPageAre16PxApartAndThePageHasItsInsets() throws Exception {
    final int[] got = new int[5];
    settle(() -> {
      final Card a = new Card("A");
      a.add(new JLabel("a"));
      final Card b = new Card("B");
      b.add(new JLabel("b"));
      final Card c = new Card("C");
      c.add(new JLabel("c"));
      final JPanel page = new JPanel(FormLayouts.page());
      page.add(a);
      page.add(FormLayouts.columns(b, c));
      layOut(page, 600);
      final Container columns = b.getParent();
      got[0] = a.getX();
      got[1] = a.getY();
      got[2] = columns.getY() - (a.getY() + a.getHeight());
      got[3] = c.getX() - (b.getX() + b.getWidth());
      got[4] = b.getWidth() - c.getWidth();
    });
    assertEquals("page inset left", UIScale.scale(16), got[0]);
    assertEquals("page inset top", UIScale.scale(12), got[1]);
    assertEquals("cards one under the other", UIScale.scale(16), got[2]);
    assertEquals("cards side by side", UIScale.scale(16), got[3]);
    assertTrue("two columns of one width: " + got[4], Math.abs(got[4]) <= 1);
  }

  @Test
  public void aCheckBoxTitleSitsWhereTheTitleWouldBeAndAddsNoRow() throws Exception {
    final JCheckBox check = new JCheckBox("Run PSM validation", true);
    check.setName("peptide-prophet.run-psm-validation");
    final Object[] got = new Object[12];
    settle(() -> {
      final Card plain = new Card("Run PSM validation");
      final JLabel plainBlock = new JLabel("content");
      plain.add(plainBlock);
      final Card titled = new Card(check);
      final JLabel titledBlock = new JLabel("content");
      titled.add(titledBlock);
      layOut(plain, 400);
      layOut(titled, 400);
      final BoldTitledBorder plainBorder = plain.titled();
      got[0] = plainBorder.getBaseline(plain, plain.getWidth(), plain.getHeight());
      got[1] = check.getY() + check.getBaseline(check.getWidth(), check.getHeight());
      got[2] = check.getX();
      got[3] = titled.getInsets().left;
      got[4] = plainBlock.getY();
      got[5] = titledBlock.getY();
      got[6] = check.getFont().equals(plainBorder.titleFont(plain));
      got[7] = check.getParent();
      got[8] = titled.titled().getTitle();
      got[9] = titled;
      got[10] = titled.titleButton();
      got[11] = plain.titleButton();
    });
    assertEquals("the check box's text on the title's baseline", got[0], got[1]);
    assertEquals("the check box at the content's left edge", got[3], got[2]);
    assertEquals("the content where it is under a drawn title: no row for the check box", got[4], got[5]);
    assertEquals("in the title's font", true, got[6]);
    assertSame("the same check box, in the card", got[9], got[7]);
    assertEquals("its name kept", "peptide-prophet.run-psm-validation", check.getName());
    assertEquals("the card's title is the check box's text, so it counts as a card", "Run PSM validation", got[8]);
    assertTrue(Card.isTitleButton(check));
    assertSame("the card gives its title button", check, got[10]);
    assertEquals("a drawn title has no button", null, got[11]);
  }

  /**
   * A card of one 24 px row is as tall with a check box for its title as with a drawn title, also once the check box
   * has been placed: the layout of what is added to the card never counts the check box.
   */
  @Test
  public void aCheckBoxTitleAddsNoHeightToACardOfOneRow() throws Exception {
    final JCheckBox check = new JCheckBox("Protein inference (ProteinProphet)", true);
    final int[] got = new int[5];
    final Object[] where = new Object[3];
    settle(() -> {
      final UiText a = new UiText("a");
      final Card plain = new Card("Protein inference (ProteinProphet)");
      plain.add(a);
      final UiText b = new UiText("b");
      final Card titled = new Card(check, 4);
      titled.add(b);
      layOut(plain, 400);
      layOut(titled, 400);
      // a change in the card, as a row shown or hidden: worked out again, now with the check box where it was put
      titled.invalidate();
      layOut(titled, 400);
      got[0] = plain.getHeight();
      got[1] = titled.getHeight();
      got[2] = titled.getInsets().top + b.getPreferredSize().height + titled.getInsets().bottom;
      got[3] = titled.getPreferredSize().height;
      got[4] = titled.getMinimumSize().height;
      where[0] = SwingUtilities.isDescendingFrom(b, titled);
      where[1] = check.getParent();
      titled.remove(b);
      where[2] = b.getParent();
      where[1] = where[1] == titled;
    });
    assertEquals("as tall as under a drawn title", got[0], got[1]);
    assertEquals("the border and the row: nothing for the check box", got[2], got[1]);
    assertEquals("its preferred height", got[1], got[3]);
    assertEquals("its least height", got[1], got[4]);
    assertEquals("what is added is in the card", true, where[0]);
    assertEquals("the check box is the card's own child", true, where[1]);
    assertEquals("and can be taken out of it", null, where[2]);
  }

  /** Emptying a card takes out what was added and keeps the title check box, so the card can be filled again. */
  @Test
  public void anEmptiedCardKeepsItsTitleAndTakesNewContent() throws Exception {
    final JCheckBox check = new JCheckBox("Protein inference (ProteinProphet)", true);
    final Object[] got = new Object[4];
    settle(() -> {
      final Card card = new Card(check, 4);
      final UiText a = new UiText("a");
      card.add(a);
      card.removeAll();
      got[0] = a.getParent();
      got[1] = check.getParent() == card;
      final UiText b = new UiText("b");
      card.add(b);
      layOut(card, 400);
      got[2] = SwingUtilities.isDescendingFrom(b, card);
      got[3] = b.getHeight() > 0;
    });
    assertEquals("what was added is out", null, got[0]);
    assertEquals("the check box stays the card's title", true, got[1]);
    assertEquals("what is added next is in the card", true, got[2]);
    assertEquals("and laid out", true, got[3]);
  }

  /**
   * A control beside the title button, as FragDIA's "Reuse existing precursor.parquet", sits on the title's baseline,
   * where the field it lines up with starts, and adds no height; with nothing to line up with, 16 px after the button.
   * It is the card's own child, which emptying the card keeps.
   */
  @Test
  public void aControlBesideTheTitleSitsOnItsBaselineInLineWithAField() throws Exception {
    final JRadioButton radio = new JRadioButton("FragDIA", true);
    final JCheckBox reuse = new JCheckBox("Reuse existing precursor.parquet (skip search and quantification)");
    final int[] got = new int[8];
    settle(() -> {
      final UiText field = new UiText("library");
      final FormGroup g = new FormGroup("Search");
      g.row("Spectral library (optional)", field);
      final Card card = new Card(radio);
      card.add(g);
      layOut(card, 700);
      final int before = card.getHeight();
      card.titleTrailing(reuse, field);
      layOut(card, 700);
      got[0] = radio.getY() + radio.getBaseline(radio.getWidth(), radio.getHeight());
      got[1] = reuse.getY() + reuse.getBaseline(reuse.getWidth(), reuse.getHeight());
      got[2] = reuse.getX();
      got[3] = xIn(field, card);
      got[4] = card.getHeight() - before;
      got[5] = card.titleTrailing() == reuse && reuse.getParent() == card ? 1 : 0;
      card.titleTrailing(reuse, null);
      layOut(card, 700);
      got[6] = reuse.getX() - (radio.getX() + radio.getWidth());
      card.removeAll();
      got[7] = reuse.getParent() == card ? 1 : 0;
    });
    assertEquals("on the title's baseline", got[0], got[1]);
    assertEquals("where the field starts", got[3], got[2]);
    assertEquals("no height for it", 0, got[4]);
    assertEquals("the card's own child", 1, got[5]);
    assertEquals("16 px after the button, with nothing to line up with", UIScale.scale(16), got[6]);
    assertEquals("emptying the card keeps it", 1, got[7]);
  }

  /**
   * A card is at least as wide as its title row: the button and the control beside it 16 px apart, or the control
   * where it lines up with a field further right, which it is then not cut at.
   */
  @Test
  public void aCardIsAsWideAsItsTitleRow() throws Exception {
    final JRadioButton radio = new JRadioButton("FragDIA", true);
    final JCheckBox reuse = new JCheckBox("Reuse existing precursor.parquet (skip search and quantification)");
    final JRadioButton radio2 = new JRadioButton("FragDIA", true);
    final JCheckBox reuse2 = new JCheckBox("Reuse existing precursor.parquet (skip search and quantification)");
    final int[] got = new int[6];
    final boolean[] refused = new boolean[1];
    settle(() -> {
      final Card card = new Card(radio);
      card.add(new JLabel("x"));
      card.titleTrailing(reuse, null);
      final Insets in = card.getInsets();
      got[0] = card.getPreferredSize().width;
      got[1] = in.left + radio.getPreferredSize().width + UIScale.scale(16) + reuse.getPreferredSize().width
          + in.right;

      // a narrow field after a long label: the control starts well past the button
      final UiText field = new UiText("x");
      field.setColumns(2);
      final FormGroup g = new FormGroup("Search");
      g.row("A label much wider than the title button is", field);
      final Card aligned = new Card(radio2);
      aligned.add(g);
      aligned.titleTrailing(reuse2, field);
      for (int pass = 0; pass < 3; pass++) {
        aligned.setSize(aligned.getPreferredSize());
        layOutTree(aligned);
      }
      got[2] = reuse2.getX();
      got[3] = xIn(field, aligned);
      got[4] = reuse2.getWidth();
      got[5] = reuse2.getPreferredSize().width;
      try {
        new Card("Search").titleTrailing(new JCheckBox("x"), null);
      } catch (IllegalStateException e) {
        refused[0] = true;
      }
    });
    assertEquals(got[1], got[0]);
    assertEquals("lined up with the field", got[3], got[2]);
    assertEquals("at its preferred width, the control is whole", got[5], got[4]);
    assertTrue("a card with a drawn title has no title row to share", refused[0]);
  }

  /**
   * A card whose only block is hidden, as the DIA-NN card's settings while FragDIA is picked, is its title row: the
   * outline, the title and the padding under it, without the gap that sets content off from the title. Shown again,
   * the block takes its room and the gap is back.
   */
  @Test
  public void aCardWithNothingShownIsItsTitleRow() throws Exception {
    final JRadioButton radio = new JRadioButton("DIA-NN");
    final int[] got = new int[6];
    settle(() -> {
      final Card card = new Card(radio);
      final UiText block = new UiText("a");
      card.add(block);
      layOut(card, 400);
      got[0] = card.getHeight();
      block.setVisible(false);
      layOut(card, 400);
      got[1] = card.getHeight();
      got[2] = card.getInsets().top + card.getInsets().bottom - UIScale.scale(BoldTitledBorder.PADDED_TITLE_GAP);
      got[3] = radio.getY() >= 0 && radio.getY() + radio.getHeight() <= card.getHeight() ? 1 : 0;
      got[4] = card.getMinimumSize().height;
      block.setVisible(true);
      layOut(card, 400);
      got[5] = card.getHeight();
    });
    assertEquals("the outline, the title and the padding, without the title gap", got[2], got[1]);
    assertEquals("the radio inside the card", 1, got[3]);
    assertEquals("its least height too", got[1], got[4]);
    assertEquals("shown again, as tall as at first", got[0], got[5]);
  }

  /**
   * A card with no title, as TMT-Integrator's under its Run check box, holds its content 12 px inside the outline on
   * every side, the top too, and is shorter than a titled card by the title and the gap under it.
   */
  @Test
  public void aCardWithNoTitleHoldsItsContent12PxInsideOnEverySide() throws Exception {
    final int[] got = new int[8];
    settle(() -> {
      final UiText a = new UiText("a");
      final Card card = new Card();
      card.add(a);
      final UiText b = new UiText("b");
      final Card titled = new Card("TMT-Integrator");
      titled.add(b);
      layOut(card, 400);
      layOut(titled, 400);
      final Insets in = card.getInsets();
      got[0] = in.top;
      got[1] = in.left;
      got[2] = in.right;
      got[3] = in.bottom;
      got[4] = card.getHeight();
      got[5] = in.top + a.getPreferredSize().height + in.bottom;
      got[6] = titled.getHeight() - card.getHeight();
      got[7] = titled.getFontMetrics(titled.titled().titleFont(titled)).getHeight();
    });
    final int room = Math.max(1, UIScale.scale(1)) + UIScale.scale(12);
    assertEquals("12 px from the outline to the content at the top", room, got[0]);
    assertEquals("at the left", room, got[1]);
    assertEquals("at the right", room, got[2]);
    assertEquals("at the bottom", room, got[3]);
    assertEquals("the border and the row", got[5], got[4]);
    assertEquals("a titled card is taller by its title, 9 px above it and 9 px under it, less the 12 px it replaces",
        UIScale.scale(9) + got[7] + UIScale.scale(9) - UIScale.scale(12), got[6]);
  }

  /**
   * A compact card, as IonQuant's on Quant › DDA MS1, has its content 6 px under the title and 8 px above the outline
   * below, and its blocks 10 px apart, but 12 px at its sides as any card. With nothing shown it is its title row, and
   * without a title its content is 8 px below the outline above. Only a padded card is made compact.
   */
  @Test
  public void aCompactCardHasLessRoomAboveAndBelowItsContentOnly() throws Exception {
    final int[] got = new int[10];
    settle(() -> {
      final JLabel a = new JLabel("a");
      final JLabel b = new JLabel("b");
      final Card card = new Card("IonQuant").compact();
      card.add(a);
      card.add(b);
      final Card plain = new Card("IonQuant");
      plain.add(new JLabel("a"));
      layOut(card, 400);
      layOut(plain, 400);
      final Insets in = card.getInsets();
      got[0] = in.left;
      got[1] = in.right;
      got[2] = in.bottom;
      got[3] = plain.getInsets().top - in.top;
      got[4] = b.getY() - (a.getY() + a.getHeight());
      a.setVisible(false);
      b.setVisible(false);
      layOut(card, 400);
      got[5] = card.getHeight();
      got[6] = in.top + in.bottom - UIScale.scale(6);
      final Card untitled = new Card().compact();
      untitled.add(new JLabel("c"));
      layOut(untitled, 400);
      got[7] = untitled.getInsets().top;
      got[8] = untitled.getInsets().left;
      try {
        new BoldTitledBorder("Legacy").compact();
      } catch (IllegalStateException e) {
        got[9] = 1;
      }
    });
    final int line = Math.max(1, UIScale.scale(1));
    assertEquals("12 px at the left, as any card", line + UIScale.scale(12), got[0]);
    assertEquals("and at the right", got[0], got[1]);
    assertEquals("8 px above the outline below", line + UIScale.scale(8), got[2]);
    assertEquals("6 px under the title, 3 less than 9", UIScale.scale(9) - UIScale.scale(6), got[3]);
    assertEquals("blocks 10 px apart", UIScale.scale(10), got[4]);
    assertEquals("with nothing shown, the title row without the 6 px under the title", got[6], got[5]);
    assertEquals("without a title, 8 px at the top", line + UIScale.scale(8), got[7]);
    assertEquals("and 12 at the sides", line + UIScale.scale(12), got[8]);
    assertEquals("a legacy card is not made compact", 1, got[9]);
  }

  @Test
  public void theCardLeavesWhatIsEnabledToTheCheckBoxsPanel() throws Exception {
    final JPanelWithEnablement panel = new JPanelWithEnablement();
    final JCheckBox check = new JCheckBox("Run", false);
    final JPanel content = new JPanel();
    final UiText field = new UiText("x");
    final Card[] card = new Card[1];
    final boolean[] got = new boolean[7];
    settle(() -> {
      content.add(field);
      card[0] = new Card(check, 1);
      card[0].add(content);
      panel.add(card[0]);
      // the card itself enables nothing: toggling its title changes nothing until the panel says so
      check.setSelected(true);
      check.setSelected(false);
      got[0] = field.isEnabled();
      got[1] = check.isEnabled();
      // the panel's updater, as the tools' panels have it: the content follows the check box
      SwingUtils.setEnablementUpdater(panel, content, check);
    });
    settle(() -> {
      got[2] = field.isEnabled();
      got[3] = check.isEnabled();
      check.setSelected(true);
    });
    settle(() -> {
      got[4] = field.isEnabled();
      panel.updateEnabledStatus(card[0], false); // an outer toggle, such as the tab's, turns the card off
    });
    settle(() -> {
      got[5] = check.isEnabled();
      got[6] = field.isEnabled();
    });
    assertTrue("toggling the title alone leaves the content enabled", got[0]);
    assertTrue(got[1]);
    assertFalse("off: the content is disabled by the panel's updater", got[2]);
    assertTrue("the title check box stays enabled", got[3]);
    assertTrue("on: the content is enabled", got[4]);
    assertFalse("a card turned off from outside: its title is disabled as any component in it", got[5]);
    assertFalse(got[6]);
  }

  @Test
  public void theStepNumberIsFilledWhileTheStepIsOnAndOutlinedOtherwise() throws Exception {
    final JCheckBox check = new JCheckBox("Rescoring", true);
    check.setName("msbooster.run-msbooster");
    final int[][] px = new int[4][];
    final Object[] got = new Object[3];
    settle(() -> {
      final Card card = new Card(check, 3);
      layOut(card, 400);
      final StepBadgeIcon icon = (StepBadgeIcon) check.getIcon();
      got[0] = icon.step();
      got[1] = check.getName();
      got[2] = FragPipeTheme.accentColor(Color.BLUE);
      px[0] = badgePixels(check, icon); // selected, enabled
      check.setSelected(false);
      px[1] = badgePixels(check, icon);
      check.setSelected(true);
      check.setEnabled(false);
      px[2] = badgePixels(check, icon);
      check.setEnabled(true);
      final JRadioButton radio = new JRadioButton("Run Percolator", true);
      new Card(radio, 4);
      px[3] = badgePixels(radio, (StepBadgeIcon) radio.getIcon());
    });
    final int accent = ((Color) got[2]).getRGB();
    assertEquals(3, got[0]);
    assertEquals("the same check box, its name kept", "msbooster.run-msbooster", got[1]);
    assertEquals("on: filled with the accent color", accent, px[0][0]);
    assertNotEquals("off: not filled", accent, px[1][0]);
    assertEquals("off: white inside the outline", Color.WHITE.getRGB(), px[1][0]);
    assertNotEquals("off: an outline", Color.WHITE.getRGB(), px[1][1]);
    assertNotEquals("selected but disabled: not filled", accent, px[2][0]);
    assertEquals("a radio button title gets the badge too", accent, px[3][0]);
  }

  // ---------------------------------------------------------------- groups

  @Test
  public void theLabelsOfAGroupMakeOneColumnAndAlignedGroupsShareIt() throws Exception {
    final int[] got = new int[8];
    settle(() -> {
      final UiText a = new UiText("a");
      final UiText b = new UiText("b");
      final UiSpinnerInt c = new UiSpinnerInt(1, 0, 10, 1);
      final JLabel longLabel = new JLabel("A much longer label");
      final FormGroup g1 = new FormGroup("Group 1");
      g1.row("Short", a);
      g1.row(FormGroup.label(longLabel), b);
      final FormGroup g2 = new FormGroup("Group 2");
      g2.row("Mid label", c);
      final JPanel stack = FormLayouts.stack(g1, g2);
      layOut(stack, 500);
      got[0] = a.getX();
      got[1] = b.getX();
      got[2] = c.getX();
      got[3] = longLabel.getPreferredSize().width + UIScale.scale(6);
      FormGroup.alignLabels(g1, g2);
      layOut(stack, 500);
      got[4] = a.getX();
      got[5] = c.getX();
      got[6] = longLabel.getX();
      got[7] = g1.header().getX();
    });
    assertEquals("one label column in a group", got[0], got[1]);
    assertEquals("controls 6 px after the widest label", got[3], got[0]);
    assertTrue("a group alone has its own label column", got[2] < got[0]);
    assertEquals("aligned groups share the label column", got[4], got[5]);
    assertEquals("labels at the left edge", 0, got[6]);
    assertEquals("the title at the left edge", 0, got[7]);
  }

  @Test
  public void fieldsTakeTheWidthOfTheirKind() throws Exception {
    final int[] got = new int[11];
    settle(() -> {
      final UiSpinnerInt narrow = new UiSpinnerInt(1, 0, 10, 1, 3);
      final UiSpinnerInt wide = new UiSpinnerInt(1, 0, 10, 1, 12);
      final UiText shortText = new UiText("a value much longer than eighteen characters, as a path can be");
      final UiText path = FieldWidth.set(new UiText("C:\\data"), FieldWidth.FILL);
      final JComboBox<String> combo = new JComboBox<>(new String[] {"PPM", "Da"});
      final UiText cuts = FieldWidth.setChars(new UiText("KR"), 8);
      final FormGroup g = new FormGroup("Fields", 2);
      g.row("Narrow", narrow);
      g.row("Wide", wide);
      g.row("Short", shortText);
      g.row("Path", path);
      g.row("Units", combo, "Cuts", cuts);
      layOut(g, 700);
      got[9] = cuts.getWidth();
      got[10] = FieldWidth.px(cuts, 8);
      got[0] = narrow.getWidth();
      got[1] = wide.getWidth();
      got[2] = FieldWidth.NUMBER.px(narrow);
      got[3] = shortText.getWidth();
      got[4] = FieldWidth.SHORT.px(shortText);
      got[5] = path.getX() + path.getWidth();
      got[6] = g.getWidth();
      got[7] = combo.getWidth();
      got[8] = combo.getPreferredSize().width;
      final int digit = narrow.getFontMetrics(narrow.getFont()).charWidth('0');
      assertTrue("a number has room for 7 digits: " + got[2], got[2] > 7 * digit);
      assertTrue("a short text has room for 18 digits: " + got[4], got[4] > 18 * digit);
      assertEquals("the spinner's own columns are kept", 3,
          ((javax.swing.JSpinner.DefaultEditor) narrow.getEditor()).getTextField().getColumns());
    });
    assertEquals("spinners of other columns are one width", got[0], got[1]);
    assertEquals("a number's width", got[2], got[0]);
    assertEquals("a short text's width, whatever its text", got[4], got[3]);
    assertEquals("a path fills to the group's right edge", got[6], got[5]);
    assertEquals("a combo box keeps its own width", got[8], got[7]);
    assertEquals("a field given its own digits", got[10], got[9]);
    assertTrue("8 digits are narrower than a short text", got[9] < got[4]);
  }

  @Test
  public void aFillingFieldGivenDigitsIsAtLeastThatWideAndFills() throws Exception {
    final int[] got = new int[6];
    settle(() -> {
      final UiText list = FieldWidth.setChars(FieldWidth.set(new UiText("204.08667"), FieldWidth.FILL), 28);
      final UiText path = FieldWidth.set(new UiText("C:\\data"), FieldWidth.FILL);
      final FormGroup g = new FormGroup("Fields");
      g.row("List", list);
      g.row("Path", path);
      layOut(g, 700);
      got[0] = list.getX() + list.getWidth();
      got[1] = g.getWidth();
      got[2] = FieldWidth.px(list, 28);
      got[3] = g.getMinimumSize().width - list.getX();
      got[4] = g.getPreferredSize().width - list.getX();
      got[5] = FieldWidth.FILL.px(path);
    });
    assertEquals("it fills to the group's right edge", got[1], got[0]);
    assertEquals("at least its 28 digits wide", got[2], got[3]);
    assertEquals("it asks for its 28 digits", got[2], got[4]);
    assertTrue("28 digits are wider than a filling field's 18", got[2] > got[5]);
  }

  @Test
  public void aFillingFieldGivenMaxDigitsStopsThereWithItsButtonRightAfterIt() throws Exception {
    final int[] got = new int[9];
    settle(() -> {
      final UiText list = FieldWidth.setMaxChars(FieldWidth.set(new UiText("STY:79.96633"), FieldWidth.FILL), 30);
      final JButton edit = new JButton("Edit...");
      final UiText path = FieldWidth.set(new UiText("C:\\data"), FieldWidth.FILL);
      final FormGroup g = new FormGroup("Fields");
      g.row("List", list, edit);
      g.row("Path", path);
      layOut(g, 1200);
      got[0] = list.getWidth();
      got[1] = FieldWidth.px(list, 30);
      got[2] = edit.getX() - (list.getX() + list.getWidth());
      got[3] = path.getX() + path.getWidth();
      got[4] = g.getWidth();
      final FormGroup narrow = new FormGroup("Fields");
      final UiText capped = FieldWidth.setMaxChars(FieldWidth.set(new UiText(""), FieldWidth.FILL), 30);
      final UiText plain = FieldWidth.set(new UiText(""), FieldWidth.FILL);
      narrow.row("List", capped);
      final FormGroup plainGroup = new FormGroup("Fields");
      plainGroup.row("List", plain);
      got[5] = narrow.getMinimumSize().width;
      got[6] = plainGroup.getMinimumSize().width;
      // a group just wider than its least width: the field is under its cap there
      got[8] = got[5] + 10;
      layOut(narrow, got[8]);
      got[7] = capped.getX() + capped.getWidth();
    });
    assertEquals("a wide group leaves it at its 30 digits", got[1], got[0]);
    assertEquals("its button is 6 px after it, not at the group's right edge", 6, got[2]);
    assertEquals("a field without a cap still fills to the right edge", got[4], got[3]);
    assertEquals("the cap leaves the least width as it was", got[6], got[5]);
    assertEquals("under its cap, it still fills to the group's right edge", got[8], got[7]);
  }

  @Test
  public void aFieldGivenPixelsTakesThemOverItsDigitsAndKind() throws Exception {
    final int[] got = new int[4];
    settle(() -> {
      final UiSpinnerInt number = FieldWidth.setChars(new UiSpinnerInt(1, 0, 10, 1, 3), 6);
      final int px = FieldWidth.px(number, 6);
      final UiText likeNumber = FieldWidth.setPx(new UiText("0/1/2/3"), px);
      final UiText both = FieldWidth.setChars(FieldWidth.setPx(new UiText("KR"), px + 10), 3);
      final FormGroup g = new FormGroup("Fields");
      g.row("Number", number);
      g.row("Like a number", likeNumber);
      g.row("Both", both);
      layOut(g, 500);
      got[0] = number.getWidth();
      got[1] = likeNumber.getWidth();
      got[2] = both.getWidth();
      got[3] = px;
    });
    assertEquals("a spinner of 6 digits", got[3], got[0]);
    assertEquals("a text field as wide as the spinner", got[0], got[1]);
    assertEquals("pixels over digits", got[3] + 10, got[2]);
  }

  @Test
  public void aGapBeforeAControlReplacesTheGapInItsCell() throws Exception {
    final int[] got = new int[4];
    settle(() -> {
      final JComboBox<String> combo = new JComboBox<>(new String[] {"ENZYMATIC"});
      final JCheckBox clip = new JCheckBox("Clip N-term M");
      final JComboBox<String> combo2 = new JComboBox<>(new String[] {"ENZYMATIC"});
      final JCheckBox other = new JCheckBox("Other");
      final FormGroup g = new FormGroup("Group");
      g.row("Cleavage", combo, clip);
      g.row("Other", combo2, other);
      assertSame(g, g.gapBefore(clip, "para"));
      layOut(g, 600);
      got[0] = clip.getX() - (combo.getX() + combo.getWidth());
      got[1] = other.getX() - (combo2.getX() + combo2.getWidth());
      boolean thrown = false;
      try {
        g.gapBefore(new JCheckBox("not in it"), "para");
      } catch (IllegalArgumentException e) {
        thrown = true;
      }
      got[2] = thrown ? 1 : 0;
    });
    assertEquals("16 px before the control given a para gap", UIScale.scale(16), got[0]);
    assertEquals("6 px between the controls of a pair", UIScale.scale(6), got[1]);
    assertEquals("a control not in the group is refused", 1, got[2]);
  }

  @Test
  public void aRuleBeforeAPairRunsDownTheMiddleOfTheGapOverItsRowsOnly() throws Exception {
    final int[] got = new int[13];
    settle(() -> {
      final JRadioButton lfq = new JRadioButton("LFQ");
      final JRadioButton labeling = new JRadioButton("Labeling");
      final JCheckBox maxLfq = new JCheckBox("Add MaxLFQ");
      final UiText heavy = new UiText("");
      final JCheckBox mbr = new JCheckBox("Match between runs");
      final UiText ionFdr = new UiText("");
      final FormGroup g = new FormGroup("Basic options", 2);
      g.row(lfq, FormGroup.label(labeling), new JCheckBox("Re-quantify"));
      g.row(maxLfq, "Heavy", heavy);
      g.row(mbr, "MBR ion FDR", ionFdr);
      assertSame(g, g.ruleBefore(1, labeling, heavy));
      layOut(g, 600);
      final Rectangle r = g.ruleBounds(0);
      got[0] = labeling.getX() - r.x;
      got[1] = r.x - (maxLfq.getX() + maxLfq.getWidth());
      got[2] = r.width;
      got[3] = r.y - Math.min(lfq.getY(), labeling.getY());
      got[4] = r.y + r.height - (heavy.getY() + heavy.getHeight());
      got[5] = mbr.getY() - (r.y + r.height);
      final BufferedImage img = new BufferedImage(g.getWidth(), g.getHeight(), BufferedImage.TYPE_INT_RGB);
      final Graphics2D gr = img.createGraphics();
      gr.setColor(Color.WHITE);
      gr.fillRect(0, 0, img.getWidth(), img.getHeight());
      g.paint(gr);
      gr.dispose();
      got[6] = img.getRGB(r.x, r.y + r.height / 2);
      got[7] = img.getRGB(r.x, mbr.getY() + mbr.getHeight() / 2);
      got[8] = img.getRGB(r.x - 1, r.y + r.height / 2);
      got[9] = FragPipeTheme.borderColor(Color.LIGHT_GRAY).getRGB();
      got[10] = refused(() -> g.ruleBefore(0, labeling, heavy));
      got[11] = refused(() -> g.ruleBefore(2, labeling, heavy));
      got[12] = refused(() -> g.ruleBefore(1, new JLabel("not in it"), heavy));
    });
    final int line = Math.max(1, UIScale.scale(1));
    assertEquals("in the middle of the 16 px gap before the pair", (UIScale.scale(16) + line) / 2, got[0]);
    assertTrue("right of the pair before: " + got[1], got[1] > 0);
    assertEquals("1 px wide", line, got[2]);
    assertEquals("from the top of the first row", 0, got[3]);
    assertTrue("to the bottom of the last row: " + got[4], got[4] >= 0);
    assertTrue("above the row after its rows: " + got[5], got[5] > 0);
    assertEquals("in the theme's line color", got[9], got[6]);
    assertEquals("not beside the row after its rows", Color.WHITE.getRGB(), got[7]);
    assertEquals("1 px wide on screen", Color.WHITE.getRGB(), got[8]);
    assertEquals("no gap before the first pair", 1, got[10]);
    assertEquals("no pair after the last", 1, got[11]);
    assertEquals("a component not in the group is refused", 1, got[12]);
  }

  @Test
  public void pairWidthsSplitTheGroupsWidthInTheirProportionsAndNeverSqueezeAPair() throws Exception {
    // at 900 and 1200, then at the minimum width: the width, where the second pair starts, the right edge of its field,
    // the right edge of the check box across the first pair's two columns, and the group's minimum width
    final int[][] got = new int[3][5];
    final int[] refused = new int[3];
    settle(() -> {
      final JCheckBox spanning = new JCheckBox("Normalize intensity across runs");
      final JLabel longLabel = new JLabel("Peptide-protein uniqueness");
      final UiText wide = FieldWidth.set(new UiText(""), FieldWidth.FILL);
      final FormGroup g = new FormGroup("Basic options", 2);
      assertSame(g, g.pairWidths(3, 7));
      g.row(spanning, FormGroup.label(longLabel), wide);
      g.row("Min ions", new UiSpinnerInt(1, 0, 10, 1), "Light", new UiText(""));
      final int[] widths = {900, 1200, 0};
      for (int i = 0; i < widths.length; i++) {
        final int width = widths[i] > 0 ? widths[i] : g.getMinimumSize().width;
        layOut(g, width);
        got[i][0] = width;
        got[i][1] = longLabel.getX();
        got[i][2] = wide.getX() + wide.getWidth();
        got[i][3] = spanning.getX() + spanning.getWidth();
        got[i][4] = g.getMinimumSize().width;
      }
      refused[0] = refused(() -> g.pairWidths(1));
      refused[1] = refused(() -> g.pairWidths(1, 2, 3));
      refused[2] = refused(() -> g.pairWidths(0, 1));
    });
    final int gap = UIScale.scale(16);
    for (int i = 0; i < 2; i++) {
      final int width = got[i][0];
      assertTrue("the second pair starts 30% in, after the gap, at " + width + ": " + got[i][1],
          Math.abs(got[i][1] - ((width - gap) * 3 / 10 + gap)) <= 1);
    }
    for (int[] at : got) {
      assertEquals("the last pair's field reaches the right edge, at " + at[0], at[0], at[2]);
      assertTrue("the check box ends before the gap to the second pair, at " + at[0] + ": " + at[3] + ", " + at[1],
          at[3] + gap <= at[1]);
      assertEquals("one minimum width at any width, at " + at[0], got[0][4], at[4]);
    }
    assertTrue("the minimum is less than 30% of the width would need: " + got[2][0], got[2][0] < 600);
    assertEquals("one weight for each pair", 1, refused[0]);
    assertEquals("no more weights than pairs", 1, refused[1]);
    assertEquals("a weight is positive", 1, refused[2]);
  }

  /** 1 if {@code r} throws {@link IllegalArgumentException}, else 0. */
  private static int refused(Runnable r) {
    try {
      r.run();
      return 0;
    } catch (IllegalArgumentException e) {
      return 1;
    }
  }

  @Test
  public void aRowSpannedToTheBottomEndsLevelWithTheTallerColumn() throws Exception {
    final int[] got = new int[4];
    settle(() -> {
      final FormGroup tall = new FormGroup("Tall");
      for (int i = 0; i < 6; i++) {
        tall.row("Row " + i, new UiText("x"));
      }
      final JPanel last = new JPanel();
      last.setPreferredSize(new java.awt.Dimension(50, 20));
      final FormGroup shortGroup = new FormGroup("Short");
      final UiText above = new UiText("x");
      shortGroup.row("Row", above);
      assertSame(shortGroup, shortGroup.spanToBottom(last));
      final JPanel columns = FormLayouts.columns(tall, shortGroup, true);
      layOut(columns, 600);
      got[0] = tall.getY() + tall.getHeight();
      got[1] = SwingUtilities.convertPoint(shortGroup, 0, last.getY() + last.getHeight(), columns).y;
      got[2] = last.getY() - (above.getY() + above.getHeight());
      got[3] = last.getHeight();
    });
    assertEquals("the spanned row ends at the bottom of the taller column", got[0], got[1]);
    assertEquals("6 px below the row above it", UIScale.scale(6), got[2]);
    assertTrue("taller than it asks to be: " + got[3], got[3] > 20);
  }

  @Test
  public void aStacksLastBlockEndsLevelWithTheTallerColumn() throws Exception {
    final int[] got = new int[4];
    settle(() -> {
      final FormGroup tall = new FormGroup("Tall");
      for (int i = 0; i < 8; i++) {
        tall.row("Row " + i, new UiText("x"));
      }
      final FormGroup top = new FormGroup("Top");
      top.row("Row", new UiText("x"));
      final FormGroup last = new FormGroup("Last");
      last.row("Row", new UiText("x"));
      final JPanel columns = FormLayouts.columns(FormLayouts.stackToBottom(top, last), tall, true, "32");
      layOut(columns, 600);
      got[0] = SwingUtilities.convertPoint(tall, 0, tall.getHeight(), columns).y;
      got[1] = SwingUtilities.convertPoint(last, 0, last.getHeight(), columns).y;
      got[2] = last.getY() - (top.getY() + top.getHeight());
      // Not stretched: the stack alone, at the height it asks for, keeps 16 px between its blocks.
      final JPanel alone = FormLayouts.stackToBottom(new JLabel("a"), new JLabel("b"));
      layOut(alone, 600);
      got[3] = alone.getComponent(1).getY() - (alone.getComponent(0).getY() + alone.getComponent(0).getHeight());
    });
    assertEquals("the last block ends at the bottom of the taller column", got[0], got[1]);
    assertTrue("the room left goes above it: " + got[2], got[2] > UIScale.scale(16));
    assertEquals("16 px between the blocks at the stack's own height", UIScale.scale(16), got[3]);
  }

  @Test
  public void noRowCanFollowARowSpannedToTheBottom() throws Exception {
    final int[] got = new int[2];
    settle(() -> {
      final FormGroup g = new FormGroup("Group");
      g.row("Row", new UiText("x"));
      g.spanToBottom(new JPanel());
      try {
        g.row("After", new UiText("y"));
      } catch (IllegalStateException e) {
        got[0] = 1;
      }
      try {
        g.span(new JPanel());
      } catch (IllegalStateException e) {
        got[1] = 1;
      }
    });
    assertEquals("a row after it is refused", 1, got[0]);
    assertEquals("a spanned row after it is refused", 1, got[1]);
  }

  @Test
  public void rowsAre6PxApartAndAHiddenRowTakesNoRoom() throws Exception {
    final int[] got = new int[7];
    settle(() -> {
      final UiText a = new UiText("a");
      final JLabel bLabel = new JLabel("B");
      final UiText b = new UiText("b");
      final JCheckBox c = new JCheckBox("Dependent");
      final UiText d = new UiText("d");
      final FormGroup g = new FormGroup("Group");
      g.row("A", a);
      g.row(FormGroup.label(bLabel), b);
      g.indent(c);
      g.unrel().row("D", d);
      layOut(g, 400);
      got[0] = a.getY() - (g.header().getY() + g.header().getHeight());
      got[1] = b.getY() - (a.getY() + a.getHeight());
      got[2] = d.getY() - (c.getY() + c.getHeight());
      got[3] = c.getX(); // the labels start at 0
      got[4] = g.getPreferredSize().height;
      got[6] = b.getHeight() + UIScale.scale(6);
      bLabel.setVisible(false);
      b.setVisible(false);
      got[5] = g.getPreferredSize().height;
    });
    assertEquals("6 px from the title to the first row", UIScale.scale(6), got[0]);
    assertEquals("6 px between rows", UIScale.scale(6), got[1]);
    assertEquals("12 px above an unrelated row", UIScale.scale(12), got[2]);
    assertEquals("a dependent row 21 px in", UIScale.scale(21), got[3]);
    assertEquals("a hidden row takes no room, its gap included", got[4] - got[6], got[5]);
  }

  /**
   * A compact group, as IonQuant's two: its rows 4 px apart and 4 px under the title, 8 px above an unrelated row and
   * 10 px above a new section. A gap given to a row stays, and so does everything across a row: the controls of a
   * compact group sit where they do in a group that is not.
   */
  @Test
  public void aCompactGroupsRowsAre4PxApartAndItsSections10() throws Exception {
    final int[][] got = new int[2][9];
    for (int compact = 0; compact < 2; compact++) {
      final int[] mine = got[compact];
      final boolean isCompact = compact == 1;
      settle(() -> {
        final UiText a = new UiText("a");
        final JLabel fLabel = new JLabel("F");
        final UiText f = new UiText("f");
        final UiText b = new UiText("b");
        final UiText c = new UiText("c");
        final UiText d = new UiText("d");
        final UiText e = new UiText("e");
        final FormGroup g = new FormGroup("Group", 2);
        if (isCompact) {
          assertSame(g, g.compact());
        }
        g.row("A", a, FormGroup.label(fLabel), f);
        g.row("B", b);
        g.unrel().row("C", c);
        g.para().row("D", d);
        g.gap("24").row("E", e);
        layOut(g, 600);
        mine[0] = a.getY() - (g.header().getY() + g.header().getHeight());
        mine[1] = b.getY() - (a.getY() + a.getHeight());
        mine[2] = c.getY() - (b.getY() + b.getHeight());
        mine[3] = d.getY() - (c.getY() + c.getHeight());
        mine[4] = e.getY() - (d.getY() + d.getHeight());
        mine[5] = a.getX();
        mine[6] = fLabel.getX();
        mine[7] = f.getX();
        mine[8] = f.getX() + f.getWidth();
      });
    }
    final int[] compact = got[1];
    assertEquals("4 px from the title to the first row", UIScale.scale(4), compact[0]);
    assertEquals("4 px between rows", UIScale.scale(4), compact[1]);
    assertEquals("8 px above an unrelated row", UIScale.scale(8), compact[2]);
    assertEquals("10 px above a new section", UIScale.scale(10), compact[3]);
    assertEquals("a gap given to a row stays", UIScale.scale(24), compact[4]);
    assertEquals("the not compact group: 6, 6, 12, 16, then 24",
        List.of(UIScale.scale(6), UIScale.scale(6), UIScale.scale(12), UIScale.scale(16), UIScale.scale(24)),
        List.of(got[0][0], got[0][1], got[0][2], got[0][3], got[0][4]));
    for (int i = 5; i < 9; i++) {
      assertEquals("across a row as in a group that is not compact (" + i + ")", got[0][i], compact[i]);
    }
  }

  /** A group is made compact before its rows: its title row aside, the gaps of the rows added are already set. */
  @Test
  public void aGroupIsMadeCompactBeforeItsRows() throws Exception {
    final int[] got = new int[3];
    settle(() -> {
      new FormGroup("Titled").compact();
      new FormGroup(2).compact();
      got[0] = 1; // a titled group and one without a title, before any row
      final FormGroup titled = new FormGroup("Titled");
      titled.row("A", new UiText("a"));
      try {
        titled.compact();
      } catch (IllegalStateException e) {
        got[1] = 1;
      }
      final FormGroup untitled = new FormGroup(1);
      untitled.row("A", new UiText("a"));
      try {
        untitled.compact();
      } catch (IllegalStateException e) {
        got[2] = 1;
      }
    });
    assertEquals("before any row, it is made compact", 1, got[0]);
    assertEquals("after a row, a titled group is not", 1, got[1]);
    assertEquals("nor one without a title", 1, got[2]);
  }

  /** A section that stands further apart: a row, a stack's blocks and two columns given a gap of their own. */
  @Test
  public void aGapGivenToARowAStackOrColumnsReplacesTheirOwn() throws Exception {
    final int[] got = new int[3];
    settle(() -> {
      final UiText a = new UiText("a");
      final UiText b = new UiText("b");
      final FormGroup g = new FormGroup("Group");
      g.row("A", a);
      g.gap("24").row("B", b);
      final JLabel top = new JLabel("top");
      final JLabel bottom = new JLabel("bottom");
      final JLabel right = new JLabel("right");
      final JPanel stack = FormLayouts.stack("24", top, bottom);
      final JPanel columns = FormLayouts.columns(stack, right, "32");
      layOut(FormLayouts.stack(g, columns), 600);
      got[0] = b.getY() - (a.getY() + a.getHeight());
      got[1] = bottom.getY() - (top.getY() + top.getHeight());
      got[2] = right.getX() - (stack.getX() + stack.getWidth());
    });
    assertEquals("24 px above the row", UIScale.scale(24), got[0]);
    assertEquals("24 px between the blocks", UIScale.scale(24), got[1]);
    assertEquals("32 px between the columns", UIScale.scale(32), got[2]);
  }

  /**
   * A group's title is bold, in the titled border's font made bold, whether a label or a check box or radio button,
   * and stays bold through a change of look and feel.
   */
  @Test
  public void aGroupsTitleIsBold() throws Exception {
    final Object[] got = new Object[5];
    settle(() -> {
      final FormGroup labelled = new FormGroup("Group");
      final JCheckBox check = new JCheckBox("Check");
      new FormGroup(check, 1);
      final JRadioButton radio = new JRadioButton("Radio");
      new GroupHeader(radio);
      got[0] = labelled.header().title().getFont();
      got[1] = check.getFont();
      got[2] = radio.getFont();
      check.updateUI();
      got[3] = check.getFont();
      got[4] = UIManager.getFont("TitledBorder.font").deriveFont(java.awt.Font.BOLD);
    });
    assertEquals("a label title", got[4], got[0]);
    assertEquals("a check box title", got[4], got[1]);
    assertEquals("a radio button title", got[4], got[2]);
    assertEquals("still bold after a change of look and feel", got[4], got[3]);
  }

  @Test
  public void aGroupTakesFormEntriesWithTheirNamesTooltipsAndLabels() throws Exception {
    final Object[] got = new Object[7];
    settle(() -> {
      final FormEntry fe = new FormEntry("percolator.min-prob", "Min probability:", new UiSpinnerDouble(0.5, 0, 1,
          0.1, new java.text.DecimalFormat("0.##")), "Minimum probability threshold");
      final FormEntry cmd = new FormEntry("percolator.cmd-opts", "Command line options", new UiText("--only-psms"),
          "Passed on to Percolator");
      final FormEntry bare = new FormEntry("percolator.bare", new UiText("x"));
      final FormGroup g = new FormGroup("Percolator");
      g.row(fe);
      g.row(FormGroup.label(cmd, "Cmd line opts"), cmd.comp);
      g.row(FormGroup.label(bare, "Bare"), bare.comp);
      layOut(g, 400);
      final JLabel l1 = PanelTestSupport.labelFor(g, "percolator.min-prob");
      final JLabel l2 = PanelTestSupport.labelFor(g, "percolator.cmd-opts");
      final JLabel l3 = PanelTestSupport.labelFor(g, "percolator.bare");
      got[0] = l1.getText();
      got[1] = fe.comp.getName();
      got[2] = fe.comp.getToolTipText();
      got[3] = l2.getText();
      got[4] = l2.getToolTipText();
      got[5] = l3.getText();
      got[6] = l3.getToolTipText();
    });
    assertEquals("no colon", "Min probability", got[0]);
    assertEquals("percolator.min-prob", got[1]);
    assertTrue(String.valueOf(got[2]).contains("Minimum probability threshold"));
    assertEquals("Cmd line opts", got[3]);
    assertTrue("the full label in the shortened label's tooltip: " + got[4],
        String.valueOf(got[4]).contains("Command line options") && String.valueOf(got[4]).contains("Percolator"));
    assertEquals("Bare", got[5]);
    assertEquals("no label and no tooltip to give: no empty tooltip", null, got[6]);
  }

  @Test
  public void nextMovesToTheNextPairAlsoAsTheFirstItem() throws Exception {
    final int[] got = new int[6];
    settle(() -> {
      final JLabel first = new JLabel("First");
      final JLabel second = new JLabel("A longer second label");
      final UiText a = new UiText("a");
      final UiText b = new UiText("b");
      final UiText c = new UiText("c");
      final UiText d = new UiText("d");
      final UiText e = new UiText("e");
      final FormGroup g = new FormGroup("Pairs", 2);
      g.row(FormGroup.label(first), a, FormGroup.label(second), b);
      g.row(FormGroup.NEXT, c);
      g.row(d, FormGroup.NEXT, e);
      layOut(g, 800);
      got[0] = first.getX();
      got[1] = second.getX();
      got[2] = c.getX();
      got[3] = d.getX();
      got[4] = e.getX();
      got[5] = a.getX();
    });
    assertTrue("the second pair is right of the first: " + got[1], got[1] > got[5]);
    assertEquals("NEXT first: the first pair is left empty, c under the second pair's label", got[1], got[2]);
    assertEquals("a control without a label starts at the label column", got[0], got[3]);
    assertEquals("NEXT after a control: e under the second pair's label", got[1], got[4]);
  }

  @Test
  public void sameLabelWidthLinesUpTheControlsOfEveryPair() throws Exception {
    final int[] got = new int[4];
    settle(() -> {
      final JLabel shortLabel = new JLabel("Short");
      final JLabel longLabel = new JLabel("A much longer label");
      final UiText a = new UiText("a");
      final UiText b = new UiText("b");
      final FormGroup g = new FormGroup("Same", 2).sameLabelWidth();
      g.row(FormGroup.label(shortLabel), a, FormGroup.label(longLabel), b);
      layOut(g, 800);
      got[0] = a.getX() - shortLabel.getX();
      got[1] = b.getX() - longLabel.getX();
      got[2] = longLabel.getPreferredSize().width + UIScale.scale(6);
      got[3] = longLabel.getX() - (a.getX() + a.getWidth());
    });
    assertEquals("the first pair's label column as wide as the widest label", got[2], got[0]);
    assertEquals("the second pair's controls as far from its labels", got[0], got[1]);
    assertEquals("pairs 16 px apart", UIScale.scale(16), got[3]);
  }

  /** A row hidden after the first layout, as when a choice hides it, frees its label's width in every aligned group. */
  @Test
  public void aHiddenLabelWidensNoAlignedGroup() throws Exception {
    final int[] got = new int[8];
    settle(() -> {
      final JLabel wide = new JLabel("A much longer label");
      final JLabel labelA = new JLabel("A");
      final JLabel labelB = new JLabel("Label B");
      final UiText a1 = new UiText("a1");
      final UiText a2 = new UiText("a2");
      final UiText b = new UiText("b");
      final FormGroup g1 = new FormGroup("Group 1");
      g1.row(FormGroup.label(wide), a1);
      g1.row(FormGroup.label(labelA), a2);
      final FormGroup g2 = new FormGroup("Group 2");
      g2.row(FormGroup.label(labelB), b);
      FormGroup.alignLabels(g1, g2);
      final JPanel root = FormLayouts.stack(g1, g2);
      root.addNotify(); // so that validate() lays out what is invalid, and only that, as a window does
      try {
        root.setSize(500, root.getPreferredSize().height);
        root.validate();
        got[0] = b.getX();
        got[1] = wide.getPreferredSize().width + UIScale.scale(6);
        wide.setVisible(false);
        a1.setVisible(false);
        root.validate();
        got[2] = b.getX();
        got[3] = a2.getX();
        got[4] = Math.max(labelA.getPreferredSize().width, labelB.getPreferredSize().width) + UIScale.scale(6);
        wide.setVisible(true);
        a1.setVisible(true);
        root.validate();
        got[5] = b.getX();
        g1.setVisible(false);
        root.validate();
        got[6] = b.getX();
        got[7] = labelB.getPreferredSize().width + UIScale.scale(6);
      } finally {
        root.removeNotify();
      }
    });
    assertEquals("the wide label sets both groups' label column", got[1], got[0]);
    assertEquals("hidden, it widens neither: the other group is laid out again", got[4], got[2]);
    assertEquals(got[4], got[3]);
    assertEquals("shown again, it widens both again", got[1], got[5]);
    assertEquals("a hidden group widens no other group", got[7], got[6]);
  }

  /**
   * Two groups of two pairs, stacked, as PeptideProphet's and Percolator's sections: aligned columns put the second
   * pair's control of each in line, 16 px after the wider of the first pairs' cells, as well as the labels.
   */
  @Test
  public void alignedColumnsPutTheSecondPairInLineAcrossGroups() throws Exception {
    final int[] got = new int[8];
    settle(() -> {
      final JComboBox<String> defaults = new JComboBox<>(new String[] {"a much longer item than a number"});
      final JCheckBox combine = new JCheckBox("Combined");
      final UiSpinnerDouble minProb = new UiSpinnerDouble(0.5, 0, 1, 0.01, new java.text.DecimalFormat("0.##"));
      final JCheckBox keep = new JCheckBox("Keep intermediate files");
      final FormGroup g1 = new FormGroup(2);
      g1.indent("Defaults for", defaults, FormGroup.NEXT, combine);
      g1.indent("Cmd line opts", FieldWidth.set(new UiText("x"), FieldWidth.FILL));
      final FormGroup g2 = new FormGroup(2);
      g2.indent("Min probability", minProb, FormGroup.NEXT, keep);
      g2.indent("Cmd line opts", FieldWidth.set(new UiText("y"), FieldWidth.FILL));
      final JPanel stack = FormLayouts.stack(g1, g2);
      layOut(stack, 800);
      got[0] = xIn(combine, stack);
      got[1] = xIn(keep, stack);
      FormGroup.alignColumns(g1, g2);
      layOut(stack, 800);
      got[2] = xIn(combine, stack);
      got[3] = xIn(keep, stack);
      got[4] = xIn(defaults, stack);
      got[5] = xIn(minProb, stack);
      got[6] = xIn(defaults, stack) + defaults.getWidth();
      got[7] = defaults.getPreferredSize().width;
      assertEquals("the combo box keeps its own width", got[7], defaults.getWidth());
    });
    assertNotEquals("alone, each check box follows its own group's first control", got[0], got[1]);
    assertEquals("aligned, the check boxes line up", got[2], got[3]);
    assertEquals("and so do the controls of the first pairs", got[4], got[5]);
    assertEquals("16 px after the wider first cell", UIScale.scale(16), got[2] - got[6]);
  }

  /**
   * Aligned columns take a field's width from its constraint, so working them out measures no field again: the size
   * of one group leaves the other valid. Measuring a spinner sets its columns for a moment, which would invalidate it
   * and every container around it, and leave them so, with nothing to lay them out again.
   */
  @Test
  public void alignedColumnsTakeAFieldsWidthWithoutInvalidatingIt() throws Exception {
    final int[] got = new int[3];
    final boolean[] valid = new boolean[2];
    settle(() -> {
      final JComboBox<String> defaults = new JComboBox<>(new String[] {"Closed"});
      final JCheckBox combine = new JCheckBox("Combined");
      final UiSpinnerDouble minProb = FieldWidth.setChars(
          new UiSpinnerDouble(0.5, 0, 1, 0.01, new java.text.DecimalFormat("0.##")), 30);
      final JCheckBox keep = new JCheckBox("Keep intermediate files");
      final FormGroup g1 = new FormGroup(2);
      g1.indent("Defaults for", defaults, FormGroup.NEXT, combine);
      final FormGroup g2 = new FormGroup(2);
      g2.indent("Min probability", minProb, FormGroup.NEXT, keep);
      FormGroup.alignColumns(g1, g2);
      final JPanel root = FormLayouts.stack(g1, g2);
      root.addNotify(); // so that validate() lays out what is invalid, as a window does
      try {
        root.setSize(900, root.getPreferredSize().height);
        root.validate();
        got[0] = xIn(combine, root);
        got[1] = xIn(minProb, root) + minProb.getWidth();
        got[2] = xIn(keep, root);
        g1.invalidate(); // its next size works the columns out again, from both groups
        g1.getPreferredSize();
        valid[0] = g2.isValid();
        valid[1] = minProb.isValid();
      } finally {
        root.removeNotify();
      }
    });
    assertEquals("the check boxes in line", got[0], got[2]);
    assertEquals("16 px after the wider first cell, a spinner of 30 digits", UIScale.scale(16), got[2] - got[1]);
    assertTrue("the other group left valid", valid[0]);
    assertTrue("and its spinner", valid[1]);
  }

  @Test
  public void aGridsRowLabelsTakeTheGroupsLabelColumn() throws Exception {
    final int[] got = new int[4];
    settle(() -> {
      final UiText cleavage = new UiText("ENZYMATIC");
      final UiText name1 = new UiText("stricttrypsin");
      final UiText name2 = new UiText("null");
      final FormGroup g = new FormGroup("Protein digestion");
      g.row("Cleavage", cleavage);
      final HeaderGrid grid = new HeaderGrid(new String[] {"", "Name", "Cuts"},
          new Object[] {"Enzyme 1", name1, new UiText("KR")},
          new Object[] {"An enzyme with a long row label", name2, new UiText("")});
      g.span(grid, false);
      layOut(g, 700);
      got[0] = cleavage.getX();
      got[1] = SwingUtilities.convertPoint(name1.getParent(), name1.getLocation(), g).x;
      got[2] = SwingUtilities.convertPoint(name2.getParent(), name2.getLocation(), g).x;
      got[3] = grid.getComponentCount() - grid.rowLabels().size() - 2 - 4; // 2 headers, 4 fields
    });
    assertEquals("the grid's fields start where the group's controls do", got[0], got[1]);
    assertEquals(got[1], got[2]);
    assertEquals("one header row, two row labels, four fields", 0, got[3]);
  }

  @Test
  public void aGridGivesItsHeadersForTheirTooltips() throws Exception {
    final Object[] got = new Object[4];
    settle(() -> {
      final HeaderGrid grid = new HeaderGrid(new String[] {"", "Name", "Missed"},
          new Object[] {"Enzyme 1", new UiText("trypsin"), new UiSpinnerInt(2, 0, 10, 1, 2)});
      got[0] = grid.header(0);
      got[1] = grid.header(1).getText();
      got[2] = grid.header(2).getParent() == grid;
      got[3] = grid.header(3);
    });
    assertEquals("no header over the row labels", null, got[0]);
    assertEquals("Name", got[1]);
    assertEquals("the header in the grid", true, got[2]);
    assertEquals("no header past the last column", null, got[3]);
  }

  /**
   * A header over a first column of labels names the rows' labels as a whole, as FragDIA's "Q-value thresholds": the
   * labels still take the group's label column, the header sits over them, and the column is as wide as the header
   * when that is wider than the group's labels. Over a first column of fields, a header is an ordinary one.
   */
  @Test
  public void aHeaderOverTheRowLabelsKeepsThemInTheLabelColumn() throws Exception {
    final int[] got = new int[6];
    final Object[] obj = new Object[2];
    settle(() -> {
      final UiText mode = new UiText("blend");
      final UiText run = new UiText("0.01");
      final FormGroup g = new FormGroup("FDR filters");
      g.row("Mode", mode);
      final HeaderGrid grid = new HeaderGrid(new String[] {"Q-value thresholds", "Precursor", "Peptide"},
          new Object[] {"Run-specific", run, new UiText("0.01")},
          new Object[] {"Global", new UiText("0.01"), new UiText("0.01")});
      g.span(grid, false);
      layOut(g, 700);
      JLabel modeLabel = null;
      for (Component c : g.getComponents()) {
        if (c instanceof JLabel && "Mode".equals(((JLabel) c).getText())) {
          modeLabel = (JLabel) c;
        }
      }
      got[0] = mode.getX();
      got[1] = xIn(run, g);
      got[2] = xIn(grid.header(0), g);
      got[3] = xIn(grid.rowLabels().get(0), g);
      got[4] = xIn(modeLabel, g);
      got[5] = mode.getX() - modeLabel.getX() - grid.header(0).getPreferredSize().width;
      obj[0] = grid.rowLabels().size();
      obj[1] = new HeaderGrid(new String[] {"Name", "Cuts"}, new Object[] {new UiText("a"), new UiText("b")})
          .rowLabels().size();
    });
    assertEquals("both rows have their labels", 2, obj[0]);
    assertEquals("the grid's fields start where the group's controls do", got[0], got[1]);
    assertEquals("the header over the row labels, in the label column", got[4], got[2]);
    assertEquals("the row labels in the label column", got[4], got[3]);
    assertTrue("the label column holds the header, wider than the group's labels", got[5] >= 0);
    assertEquals("over fields, a header leaves the grid without row labels", 0, obj[1]);
  }

  // ---------------------------------------------------------------- notes

  @Test
  public void aNoteShowsAtMostTwoLinesAndItsIconHoldsTheFullText() throws Exception {
    final String text = "Mass shifts searched besides unmodified peptides: glycans, modifications too large or labile "
        + "for variable modifications. Each offset can be limited to sites, residues, termini or sequons such as "
        + "N[^P][ST], and labile modifications can be given their diagnostic and remainder ions.";
    final int[] got = new int[10];
    final String[] shown = new String[4];
    settle(() -> {
      final Note longNote = new Note(text);
      final Note shortNote = new Note("Not for open searches.");
      final FormGroup g = new FormGroup("Notes");
      g.span(longNote);
      g.span(shortNote);
      layOut(g, 300);
      final JLabel t = longNote.text();
      final int line = t.getFontMetrics(t.getFont()).getHeight();
      got[0] = t.getHeight();
      got[1] = 2 * line;
      got[2] = longNote.neededLines();
      got[3] = shortNote.text().getHeight();
      got[9] = shortNote.getHeight();
      got[4] = line;
      got[5] = longNote.getWidth();
      shown[0] = longNote.icon().getToolTipText();
      shown[1] = t.getText();
      shown[2] = shortNote.text().getText();
      // what is shown fits in the two lines: its own view, at the text's width
      final javax.swing.text.View view = (javax.swing.text.View) t.getClientProperty(
          javax.swing.plaf.basic.BasicHTML.propertyKey);
      view.setSize(t.getWidth() - t.getInsets().left - t.getInsets().right, 0);
      got[6] = Math.round(view.getPreferredSpan(javax.swing.text.View.Y_AXIS) / line);
      // wide enough for all of it: the full text, no ellipsis
      layOut(g, 3000);
      shown[3] = t.getText();
      got[7] = t.getHeight();
      got[8] = longNote.neededLines();
    });
    assertEquals("two lines of a long note", got[1], got[0]);
    assertTrue("it needs more lines than it shows: " + got[2], got[2] > 2);
    assertEquals("one line of a short note", got[4], got[3]);
    assertEquals("a short note is a line tall", got[4], got[9]);
    assertEquals("the note fills the group's width", 300, got[5]);
    assertTrue("the icon's tooltip holds the full text", shown[0].contains("diagnostic and remainder ions"));
    final String end = (char) 0x2026 + "</html>"; // an ellipsis
    assertTrue("a cut note ends in an ellipsis: " + shown[1], shown[1].endsWith(end));
    final String words = shown[1].substring("<html>".length(), shown[1].length() - end.length());
    assertTrue("after whole words of the text, less a comma or period: " + words, text.startsWith(words)
        && " ,;:.".indexOf(text.charAt(words.length())) >= 0 && words.length() > 20);
    assertEquals("what is shown takes the two lines", 2, got[6]);
    assertEquals("a short note shows all of its text", "<html>Not for open searches.</html>", shown[2]);
    assertEquals("all of it on a wide note", "<html>" + text + "</html>", shown[3]);
    assertEquals(1, got[8]);
    assertEquals(got[4], got[7]);
  }

  /**
   * A note asks for the height of its text at the width it asks for, as nothing is laid out yet; laid out wider, it
   * is laid out again at the height for that width, as a window does once the first layout is done.
   */
  @Test
  public void aNoteTakesTheHeightOfTheWidthItIsLaidOutAt() throws Exception {
    final Object[] keep = new Object[2];
    final int[] got = new int[2];
    settle(() -> {
      final Note note = new Note("Rescoring needs Run Percolator below, and it is not for open searches with large "
          + "mass offsets.");
      final FormGroup g = new FormGroup("Notes");
      g.span(note);
      final JPanel root = FormLayouts.stack(g);
      root.addNotify(); // so that validate() lays out what is invalid, as a window does
      root.setSize(600, root.getPreferredSize().height);
      root.validate();
      keep[0] = note;
      keep[1] = root;
    });
    settle(() -> { // after what the first layout left for later
      final Note note = (Note) keep[0];
      final JPanel root = (JPanel) keep[1];
      try {
        root.setSize(600, root.getPreferredSize().height);
        root.validate();
        got[0] = note.getHeight();
        got[1] = note.text().getFontMetrics(note.text().getFont()).getHeight();
      } finally {
        root.removeNotify();
      }
    });
    assertEquals("one line at the width it is laid out at", got[1], got[0]);
  }

  @Test
  public void aNoteGivenAWidthWrapsAtIt() throws Exception {
    final int[] got = new int[6];
    settle(() -> {
      final Note note = new Note("Mass shifts searched besides unmodified peptides: glycans, and modifications too "
          + "large or labile for variable modifications.", null, 200);
      final FormGroup g = new FormGroup("Notes");
      g.span(note);
      layOut(g, 600);
      final JLabel t = note.text();
      got[0] = t.getWidth();
      got[1] = t.getHeight();
      got[2] = t.getFontMetrics(t.getFont()).getHeight();
      got[3] = note.getWidth();
      got[4] = t.getX();
      got[5] = note.icon().getX() + note.icon().getWidth() + UIScale.scale(6);
    });
    assertEquals("the text as wide as the note was given", UIScale.scale(200), got[0]);
    assertEquals("two lines at that width", 2 * got[2], got[1]);
    assertEquals("the note's row still spans the group", 600, got[3]);
    assertEquals("the text 6 px after the icon, not further in the wider row", got[5], got[4]);
  }

  /**
   * A note follows the link under the pointer as the clickable pane it replaces did: a hand over the link and a left
   * click on it opens its address; elsewhere on the text, beside its end, with another button, or while the text is
   * disabled, the pointer stays an arrow and nothing opens.
   */
  @Test
  public void aNoteFollowsTheLinkUnderThePointerWhileEnabled() throws Exception {
    final List<String> opened = new ArrayList<>();
    final int[] cursor = new int[4];
    final int[] count = new int[5];
    settle(() -> {
      final Note note = new Note("Please read the <a href=\"https://example.org/docs\">documentation</a> first.")
          .followLinks(opened::add);
      final FormGroup g = new FormGroup("Notes");
      g.span(note);
      layOut(g, 600);
      final JLabel t = note.text();
      final java.awt.FontMetrics fm = t.getFontMetrics(t.getFont());
      final int y = t.getInsets().top + fm.getHeight() / 2;
      final int left = t.getInsets().left;
      final int onLink = left + fm.stringWidth("Please read the docu");
      final int offLink = left + fm.stringWidth("Ple");
      final int beside = left + fm.stringWidth("Please read the documentation first.") + 40;
      move(t, onLink, y);
      cursor[0] = t.getCursor().getType();
      move(t, offLink, y);
      cursor[1] = t.getCursor().getType();
      move(t, beside, y);
      cursor[2] = t.getCursor().getType();
      click(t, java.awt.event.MouseEvent.BUTTON1, onLink, y);
      count[0] = opened.size();
      click(t, java.awt.event.MouseEvent.BUTTON1, offLink, y);
      count[1] = opened.size();
      click(t, java.awt.event.MouseEvent.BUTTON1, beside, y);
      count[2] = opened.size();
      click(t, java.awt.event.MouseEvent.BUTTON3, onLink, y);
      count[3] = opened.size();
      t.setEnabled(false);
      move(t, onLink, y);
      cursor[3] = t.getCursor().getType();
      click(t, java.awt.event.MouseEvent.BUTTON1, onLink, y);
      count[4] = opened.size();
    });
    assertEquals("a hand over the link", java.awt.Cursor.HAND_CURSOR, cursor[0]);
    assertNotEquals("an arrow over the rest of the text", java.awt.Cursor.HAND_CURSOR, cursor[1]);
    assertNotEquals("and beside its end", java.awt.Cursor.HAND_CURSOR, cursor[2]);
    assertNotEquals("and over the disabled link", java.awt.Cursor.HAND_CURSOR, cursor[3]);
    assertEquals("a left click on the link opens its address", 1, count[0]);
    assertEquals("https://example.org/docs", opened.get(0));
    assertEquals("a click on the rest of the text opens nothing", 1, count[1]);
    assertEquals("nor does one beside its end", 1, count[2]);
    assertEquals("nor another button", 1, count[3]);
    assertEquals("nor a click on the disabled text", 1, count[4]);
  }

  /** Sends {@code c} the pointer moved to {@code x}, {@code y}. */
  private static void move(Component c, int x, int y) {
    c.dispatchEvent(new java.awt.event.MouseEvent(c, java.awt.event.MouseEvent.MOUSE_MOVED, System.currentTimeMillis(),
        0, x, y, 0, false));
  }

  /** Sends {@code c} a press, a release and a click of {@code button} at {@code x}, {@code y}, as a click does. */
  private static void click(Component c, int button, int x, int y) {
    final long now = System.currentTimeMillis();
    final int mask = button == java.awt.event.MouseEvent.BUTTON1 ? java.awt.event.InputEvent.BUTTON1_DOWN_MASK
        : java.awt.event.InputEvent.BUTTON3_DOWN_MASK;
    for (int id : new int[] {java.awt.event.MouseEvent.MOUSE_PRESSED, java.awt.event.MouseEvent.MOUSE_RELEASED,
        java.awt.event.MouseEvent.MOUSE_CLICKED}) {
      c.dispatchEvent(new java.awt.event.MouseEvent(c, id, now, id == java.awt.event.MouseEvent.MOUSE_PRESSED ? mask : 0,
          x, y, 1, false, button));
    }
  }

  // ---------------------------------------------------------------- page parts

  @Test
  public void theToggleBarIsOneSlimRowWithItsTrailingComponentAtTheRight() throws Exception {
    final int[] got = new int[8];
    settle(() -> {
      final JCheckBox run = new JCheckBox("Run MSFragger");
      final JCheckBox digest = new JCheckBox("Digest only");
      final JLabel logo = new JLabel("A logo, taller than a check box");
      logo.setPreferredSize(new java.awt.Dimension(120, UIScale.scale(40)));
      final JPanel bar = FormLayouts.toggleBar(logo, run, digest);
      layOut(bar, 600);
      got[0] = run.getX();
      got[1] = digest.getX() - (run.getX() + run.getWidth());
      got[2] = logo.getX() + logo.getWidth();
      got[3] = bar.getHeight();
      got[4] = logo.getHeight();
      got[5] = run.getY() + run.getHeight() / 2;
      got[6] = logo.getY() + logo.getHeight() / 2;
      got[7] = digest.getY();
    });
    assertEquals("the toggles from the left edge", 0, got[0]);
    assertEquals("toggles 16 px apart", UIScale.scale(16), got[1]);
    assertEquals("the trailing component at the right edge", 600, got[2]);
    assertEquals("slim: no taller than its tallest component", got[4], got[3]);
    assertTrue("the toggles centered on the row: " + got[5] + " against " + got[6], Math.abs(got[5] - got[6]) <= 1);
  }

  @Test
  public void aGridFillsRowByRowWithColumns16PxAndRows6PxApart() throws Exception {
    final int[] got = new int[7];
    settle(() -> {
      final JCheckBox[] boxes = {new JCheckBox("Short"), new JCheckBox("Second"),
          new JCheckBox("A much longer check box"), new JCheckBox("Fourth"), new JCheckBox("Fifth")};
      final JPanel grid = FormLayouts.grid(2, boxes);
      layOut(grid, 600);
      got[0] = boxes[0].getX();
      got[1] = boxes[2].getX();
      got[2] = boxes[1].getX();
      got[3] = boxes[3].getX();
      got[4] = boxes[2].getPreferredSize().width + UIScale.scale(16);
      got[5] = boxes[2].getY() - (boxes[0].getY() + boxes[0].getHeight());
      got[6] = boxes[4].getY() - (boxes[2].getY() + boxes[2].getHeight());
    });
    assertEquals(0, got[0]);
    assertEquals("the third in the first column", 0, got[1]);
    assertEquals("the second column 16 px after the first column's widest", got[4], got[2]);
    assertEquals(got[2], got[3]);
    assertEquals("rows 6 px apart", UIScale.scale(6), got[5]);
    assertEquals(UIScale.scale(6), got[6]);
  }

  // ---------------------------------------------------------------- show, hide and lay out again

  /**
   * A box shown after a text edit and a size query, as MSBooster's Custom model box on the Validation tab: the stack
   * around the box's stack grows by the box and its gap. With {@code setVisible} alone it kept its height, and the
   * box was clipped.
   */
  @Test
  public void aBlockShownAfterATextEditMakesEveryStackAboveItTaller() throws Exception {
    final int[] got = showOrHideAfterATextEdit(false);
    assertEquals("the outer stack grows by the box and its 16 px gap", got[0] + got[2], got[1]);
    assertEquals("the inner stack laid out at its preferred height: the box is not clipped", got[4], got[3]);
  }

  /** The same block hidden again, as when the model goes back to FragCast: no blank band where it was. */
  @Test
  public void aBlockHiddenAfterATextEditLeavesNoBlankBand() throws Exception {
    final int[] got = showOrHideAfterATextEdit(true);
    assertEquals("the outer stack shrinks by the box and its 16 px gap", got[0] - got[2], got[1]);
    assertEquals("the inner stack laid out at its preferred height: no blank band", got[4], got[3]);
  }

  /** Asked for the state a component already has, setShown marks no container for a new layout. */
  @Test
  public void setShownWithTheCurrentStateChangesNothing() throws Exception {
    final boolean[] got = new boolean[5];
    settle(() -> {
      final JLabel shown = new JLabel("Model");
      final FormGroup hidden = new FormGroup("Custom model");
      hidden.row("Model file", new UiText("model.pt"));
      hidden.setVisible(false);
      final JPanel inner = FormLayouts.stack(shown, hidden);
      final JPanel outer = FormLayouts.stack(inner, new JLabel("PSM validation"));
      outer.addNotify(); // so that validate() lays out what is invalid, as a window does
      try {
        outer.setSize(500, outer.getPreferredSize().height);
        outer.validate();
        outer.validate(); // after what the first layout marked again, such as a group's label column
        got[0] = outer.isValid();
        FormLayouts.setShown(shown, true);
        FormLayouts.setShown(hidden, false);
        got[1] = outer.isValid();
        got[2] = inner.isValid();
        got[3] = shown.isVisible();
        got[4] = hidden.isVisible();
      } finally {
        outer.removeNotify();
      }
    });
    assertTrue("laid out before", got[0]);
    assertTrue("the outer stack still laid out", got[1]);
    assertTrue("the inner stack still laid out", got[2]);
    assertTrue("still shown", got[3]);
    assertFalse("still hidden", got[4]);
  }

  /**
   * A shown label that goes from one line to two after a text edit and a size query, as the MSFragger tab's mass
   * offsets summary, laid out again with {@link FormLayouts#relayout}: the stack around the label's stack grows by
   * one line. With the label's own {@code revalidate} alone it kept its height, and the second line was clipped.
   */
  @Test
  public void aLabelThatGainsALineAfterATextEditMakesEveryStackAboveItTaller() throws Exception {
    final int[] got = new int[5];
    settle(() -> {
      final JLabel summary = new JLabel("<html><b>No mass offsets</b></html>");
      final UiText cmd = FieldWidth.set(new UiText("--only-psms"), FieldWidth.FILL);
      final FormGroup psm = new FormGroup("PSM validation");
      psm.row("Cmd line opts", cmd);
      final JPanel inner = FormLayouts.stack(new JLabel("Mass offsets"), summary);
      final JPanel outer = FormLayouts.stack(inner, psm);
      outer.addNotify(); // so that validate() lays out what is invalid, as a window does
      try {
        outer.setSize(500, outer.getPreferredSize().height);
        outer.validate();
        got[0] = outer.getPreferredSize().height;
        final int oneLine = summary.getPreferredSize().height;
        cmd.setText("--only-psms --post-processing-tdc");
        outer.getPreferredSize(); // measured while marked: its MigLayout keeps what it measures
        summary.setText("<html><b>1 mass offset</b> on any site<br/>79.96633</html>");
        FormLayouts.relayout(summary);
        got[1] = outer.getPreferredSize().height;
        got[2] = summary.getPreferredSize().height - oneLine;
        outer.setSize(500, got[1]);
        outer.validate();
        got[3] = inner.getHeight();
        got[4] = inner.getPreferredSize().height;
      } finally {
        outer.removeNotify();
      }
    });
    assertTrue("the label gains a line", got[2] > 0);
    assertEquals("the outer stack grows by the label's new line", got[0] + got[2], got[1]);
    assertEquals("the inner stack laid out at its preferred height: the second line is not clipped", got[4], got[3]);
  }

  /**
   * A box in a stack, under a label, and that stack in an outer one above a group with a text field, as MSBooster's
   * Custom model box in its card above the PSM validation card. Laid out as a window does; then the field's text is
   * edited, which marks every container above the field for a new layout and lays out only the field; then the outer
   * stack is asked for its preferred size, and the box is shown or hidden with {@link FormLayouts#setShown}. Gives the
   * outer stack's preferred height before and after, the box's height plus its 16 px gap, and the inner stack's height
   * and preferred height once laid out again.
   */
  private static int[] showOrHideAfterATextEdit(boolean shownAtFirst) throws Exception {
    final int[] got = new int[5];
    settle(() -> {
      final FormGroup box = new FormGroup("Custom model");
      box.row("Model file", FieldWidth.set(new UiText("model.pt"), FieldWidth.FILL));
      box.setVisible(shownAtFirst);
      final UiText cmd = FieldWidth.set(new UiText("--only-psms"), FieldWidth.FILL);
      final FormGroup psm = new FormGroup("PSM validation");
      psm.row("Cmd line opts", cmd);
      final JPanel inner = FormLayouts.stack(new JLabel("Model"), box);
      final JPanel outer = FormLayouts.stack(inner, psm);
      outer.addNotify(); // so that validate() lays out what is invalid, as a window does
      try {
        outer.setSize(500, outer.getPreferredSize().height);
        outer.validate();
        got[0] = outer.getPreferredSize().height;
        cmd.setText("--only-psms --post-processing-tdc");
        outer.getPreferredSize(); // measured while marked: its MigLayout keeps what it measures
        FormLayouts.setShown(box, !shownAtFirst);
        got[1] = outer.getPreferredSize().height;
        got[2] = box.getPreferredSize().height + UIScale.scale(16);
        outer.setSize(500, got[1]);
        outer.validate();
        got[3] = inner.getHeight();
        got[4] = inner.getPreferredSize().height;
      } finally {
        outer.removeNotify();
      }
    });
    return got;
  }

  // ---------------------------------------------------------------- names

  /**
   * Every name under a page built with the helpers is the name of a control given to them, or of a part of one, as
   * often as the controls have it: a helper that named a panel or label of its own, or gave one a control's name,
   * would add a name; one that renamed a control would change one.
   */
  @Test
  public void theHelpersNameNoComponent() throws Exception {
    final List<String> ownBefore = new ArrayList<>();
    final List<String> ownAfter = new ArrayList<>();
    final List<String> underGiven = new ArrayList<>();
    final List<String> underPage = new ArrayList<>();
    settle(() -> {
      final JCheckBox run = named(new JCheckBox("Run"), "tool.run");
      final JCheckBox toggle = named(new JCheckBox("Run tools"), "tool.run-all");
      final FormEntry a = new FormEntry("tool.a", "A:", new UiSpinnerInt(1, 0, 9, 1));
      final FormEntry b = new FormEntry("tool.b", "B", new UiText("b"), "tip");
      final JComboBox<String> c = named(new JComboBox<>(new String[] {"x", "y"}), "tool.c");
      final JRadioButton r = named(new JRadioButton("Engine"), "tool.engine");
      final UiText g1 = named(new UiText("g1"), "tool.grid-1");
      final JButton button = new JButton("Load");
      final List<Component> given = List.of(run, toggle, a.comp, b.comp, c, r, g1, button);
      for (Component comp : given) {
        ownBefore.add(String.valueOf(comp.getName()));
      }
      final Card card = new Card(run, 2);
      final FormGroup g = new FormGroup(r, 2);
      g.row(a, "C", c);
      g.indent(b);
      g.span(new HeaderGrid(new String[] {"", "Value"}, new Object[] {"Row", g1}));
      g.span(new Note("A note"));
      card.add(FormLayouts.columns(g, FormLayouts.grid(2, button)));
      final JPanel page = new JPanel(FormLayouts.page());
      page.add(FormLayouts.toggleBar(new JLabel("logo"), toggle));
      page.add(FormLayouts.stack(card));
      layOut(page, 800);
      for (Component comp : given) {
        ownAfter.add(String.valueOf(comp.getName()));
        underGiven.addAll(namesUnder(comp));
      }
      underPage.addAll(namesUnder(page));
      Collections.sort(underGiven);
    });
    assertEquals("the controls keep their names", ownBefore, ownAfter);
    assertEquals("the names under the page are the controls' own, each as often", underGiven, underPage);
  }

  // ---------------------------------------------------------------- support

  /** Sizes {@code root} to {@code width} and its preferred height and lays it all out, twice for notes. */
  private static void layOut(Container root, int width) {
    for (int pass = 0; pass < 3; pass++) {
      root.setSize(width, root.getPreferredSize().height);
      layOutTree(root);
    }
  }

  /** The x of {@code c} in {@code root}. */
  private static int xIn(Component c, Container root) {
    return SwingUtilities.convertPoint(c.getParent(), c.getLocation(), root).x;
  }

  private static void layOutTree(Container c) {
    c.doLayout();
    for (Component child : c.getComponents()) {
      if (child instanceof Container) {
        layOutTree((Container) child);
      }
    }
  }

  /** The colors of the badge's inside, left of its number, and of its outline, painted on white. */
  private static int[] badgePixels(JComponent button, StepBadgeIcon icon) {
    final BufferedImage img = new BufferedImage(icon.getIconWidth(), icon.getIconHeight(),
        BufferedImage.TYPE_INT_RGB);
    final Graphics2D g = img.createGraphics();
    g.setColor(Color.WHITE);
    g.fillRect(0, 0, img.getWidth(), img.getHeight());
    icon.paintIcon(button, g, 0, 0);
    g.dispose();
    final int box = UIManager.getIcon(button instanceof JRadioButton ? "RadioButton.icon" : "CheckBox.icon")
        .getIconWidth();
    final int d = UIScale.scale(18);
    final int x = box + UIScale.scale(4);
    final int y = (icon.getIconHeight() - d) / 2;
    return new int[] {img.getRGB(x + d / 5, y + d / 2), img.getRGB(x, y + d / 2)};
  }

  private static <T extends Component> T named(T c, String name) {
    c.setName(name);
    return c;
  }

  /** The names of {@code root} and of every component under it, sorted, a name as often as it is found. */
  private static List<String> namesUnder(Component root) {
    final List<String> names = new ArrayList<>();
    if (root.getName() != null) {
      names.add(root.getName());
    }
    if (root instanceof Container) {
      for (Component c : PanelTestSupport.descendants((Container) root)) {
        if (c.getName() != null) {
          names.add(c.getName());
        }
      }
    }
    Collections.sort(names);
    return names;
  }
}
