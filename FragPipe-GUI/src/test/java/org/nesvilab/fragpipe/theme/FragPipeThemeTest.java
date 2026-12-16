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

package org.nesvilab.fragpipe.theme;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNotEquals;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.utils.swing.PanelTestSupport.settle;

import com.formdev.flatlaf.util.UIScale;
import java.awt.Font;
import java.awt.Graphics2D;
import java.awt.GraphicsEnvironment;
import java.awt.Insets;
import java.awt.image.BufferedImage;
import java.util.Arrays;
import javax.swing.JButton;
import javax.swing.JComboBox;
import javax.swing.JFormattedTextField;
import javax.swing.JPanel;
import javax.swing.JPasswordField;
import javax.swing.JSpinner;
import javax.swing.JTextField;
import javax.swing.LookAndFeel;
import javax.swing.UIManager;
import javax.swing.border.Border;
import javax.swing.border.TitledBorder;
import javax.swing.plaf.FontUIResource;
import net.miginfocom.layout.PlatformDefaults;
import org.junit.AfterClass;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.BoldTitledBorder;

/**
 * Under FlatLaf with FragPipe's theme ({@link SwingUtils#setLaf}), as FragPipe runs: a titled box inside a card is its
 * title and a rule along its top, while a titled box anywhere else keeps a line all around it; the title of a card
 * stands out from the text, also where the platform has no semibold face; fields, lists and buttons are one height;
 * and MigLayout gives FragPipe's spacing scale.
 */
public class FragPipeThemeTest {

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

  @Test
  public void aTitledBoxInsideACardIsARuleAlongItsTop() throws Exception {
    final Insets[] insets = new Insets[1];
    settle(() -> {
      final JPanel card = new JPanel();
      card.setBorder(new BoldTitledBorder("Card"));
      final JPanel group = new JPanel();
      group.setBorder(new TitledBorder("Group"));
      card.add(group);
      insets[0] = line(group).getBorderInsets(group);
    });
    assertTrue("a rule along the top, " + insets[0], insets[0].top >= 1);
    assertEquals("nothing on the left", 0, insets[0].left);
    assertEquals("nothing on the right", 0, insets[0].right);
    assertEquals("nothing below", 0, insets[0].bottom);
  }

  /** As a box off a card, such as the untitled box around the whole Validation page. */
  @Test
  public void aTitledBoxOffACardHasALineAllAroundIt() throws Exception {
    final Insets[] insets = new Insets[1];
    final int[] pixels = new int[4];
    settle(() -> {
      final JPanel page = new JPanel(null);
      final JPanel box = new JPanel();
      box.setBorder(new TitledBorder("Options"));
      page.add(box);
      box.setBounds(0, 0, 300, 200);
      insets[0] = line(box).getBorderInsets(box);
      final BufferedImage img = new BufferedImage(300, 200, BufferedImage.TYPE_INT_RGB);
      final Graphics2D g = img.createGraphics();
      box.paint(g);
      g.dispose();
      // TitledBorder puts its line 2 px in from each edge: half way down the sides, and half way along the bottom
      pixels[0] = img.getRGB(2, 100);
      pixels[1] = img.getRGB(297, 100);
      pixels[2] = img.getRGB(150, 197);
      pixels[3] = box.getBackground().getRGB();
    });
    assertTrue("a line on every side, " + insets[0],
        insets[0].top >= 1 && insets[0].left >= 1 && insets[0].bottom >= 1 && insets[0].right >= 1);
    assertNotEquals("a line on the left", pixels[3], pixels[0]);
    assertNotEquals("a line on the right", pixels[3], pixels[1]);
    assertNotEquals("a line below", pixels[3], pixels[2]);
  }

  @Test
  public void aCardTitleStandsOutFromTheText() throws Exception {
    final Font[] fonts = new Font[2];
    settle(() -> {
      final JPanel card = new JPanel();
      final BoldTitledBorder border = new BoldTitledBorder("Card");
      card.setBorder(border);
      fonts[0] = border.titleFont(card);
      fonts[1] = UIManager.getFont("defaultFont");
    });
    assertTrue("the title, " + fonts[0] + ", is bold or a heavier face than the text, " + fonts[1],
        fonts[0].isBold() || !fonts[0].getFamily().equals(fonts[1].getFamily()));
  }

  /** As on a Linux desktop without Lato, Ubuntu or Montserrat, where FlatLaf's semibold font is the plain default. */
  @Test
  public void withoutASemiboldFaceACardTitleIsBold() throws Exception {
    final Font[] font = new Font[1];
    settle(() -> {
      final Font text = UIManager.getFont("defaultFont");
      UIManager.put(FragPipeTheme.KEY_CARD_TITLE_FONT, new FontUIResource(text.deriveFont(text.getSize2D() + 2f)));
      try {
        final JPanel card = new JPanel();
        final BoldTitledBorder border = new BoldTitledBorder("Card");
        card.setBorder(border);
        font[0] = border.titleFont(card);
      } finally {
        UIManager.put(FragPipeTheme.KEY_CARD_TITLE_FONT, null);
      }
    });
    assertTrue("the title is bold: " + font[0], font[0].isBold());
  }

  /**
   * Text fields, combo boxes, spinners and buttons are one height: the text's line, 3 px above and below it, and
   * the outline, at any font and scaling.
   */
  @Test
  public void fieldsListsAndButtonsAreOneHeight() throws Exception {
    final int[] heights = controlHeights();
    final int expected = heights[6] + 2 * UIScale.scale(3) + 2 * Math.max(1, UIScale.scale(1));
    for (int i = 0; i < 6; i++) {
      assertEquals("control " + i + " of " + Arrays.toString(heights), expected, heights[i]);
    }
  }

  /** With Windows' 12 px Segoe UI at 100%, the font FragPipe is designed at, the controls are 24 px tall. */
  @Test
  public void withSegoeUi12PxAt100PercentControlsAre24Px() throws Exception {
    final Font[] font = new Font[1];
    settle(() -> font[0] = UIManager.getFont("defaultFont"));
    Assume.assumeTrue("not Segoe UI 12 at 100%: " + font[0] + ", " + UIScale.getUserScaleFactor(),
        font[0] != null && "Segoe UI".equals(font[0].getFamily()) && font[0].getSize() == 12
            && UIScale.getUserScaleFactor() == 1f);
    final int[] heights = controlHeights();
    for (int i = 0; i < 6; i++) {
      assertEquals("control " + i + " of " + Arrays.toString(heights), 24, heights[i]);
    }
  }

  /**
   * The preferred heights of a text field, formatted field, password field, combo box, spinner and button, then the
   * height of a line of the text field's font.
   */
  private static int[] controlHeights() throws Exception {
    final int[] heights = new int[7];
    settle(() -> {
      final JTextField field = new JTextField("x");
      heights[0] = field.getPreferredSize().height;
      heights[1] = new JFormattedTextField("x").getPreferredSize().height;
      heights[2] = new JPasswordField("x").getPreferredSize().height;
      heights[3] = new JComboBox<>(new String[] {"x"}).getPreferredSize().height;
      heights[4] = new JSpinner().getPreferredSize().height;
      heights[5] = new JButton("x").getPreferredSize().height;
      heights[6] = field.getFontMetrics(field.getFont()).getHeight();
    });
    return heights;
  }

  /**
   * MigLayout's keywords give FragPipe's spacing scale ({@link Spacing}), except two of its defaults that the panels
   * laid out before the scale rely on: horizontal "unrel" and the panel insets.
   */
  @Test
  public void migLayoutGivesTheSpacingScale() {
    assertEquals(Spacing.REL, PlatformDefaults.getUnitValueX("rel").getValue(), 0f);
    assertEquals(Spacing.REL, PlatformDefaults.getUnitValueY("rel").getValue(), 0f);
    assertEquals(Spacing.REL, PlatformDefaults.getGridGapX().getPreferred().getValue(), 0f);
    assertEquals(Spacing.REL, PlatformDefaults.getGridGapY().getPreferred().getValue(), 0f);
    assertEquals(Spacing.UNREL, PlatformDefaults.getUnitValueY("unrel").getValue(), 0f);
    assertEquals(Spacing.PARA, PlatformDefaults.getUnitValueX("para").getValue(), 0f);
    assertEquals(Spacing.PARA, PlatformDefaults.getUnitValueY("para").getValue(), 0f);
    assertEquals(Spacing.INDENT, PlatformDefaults.getUnitValueX("ind").getValue(), 0f);
    final int platform = PlatformDefaults.getPlatform();
    assertEquals("horizontal unrel: MigLayout's", platform == PlatformDefaults.GNOME ? 12 : 11,
        PlatformDefaults.getUnitValueX("unrel").getValue(), 0f);
    assertEquals("panel insets: MigLayout's",
        platform == PlatformDefaults.GNOME ? 6 : platform == PlatformDefaults.MAC_OSX ? 16 : 7,
        PlatformDefaults.getPanelInsets(0).getValue(), 0f);
  }

  /** The line a titled box draws around its content: the theme's, as the box has no line of its own. */
  private static Border line(JPanel box) {
    final Border line = ((TitledBorder) box.getBorder()).getBorder();
    assertTrue("the theme draws the line: " + line, line instanceof GroupRuleBorder);
    return line;
  }
}
