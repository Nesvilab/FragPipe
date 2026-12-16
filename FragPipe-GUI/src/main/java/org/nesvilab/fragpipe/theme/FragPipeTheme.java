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

import com.formdev.flatlaf.FlatClientProperties;
import com.formdev.flatlaf.FlatLaf;
import java.awt.Color;
import java.awt.Font;
import javax.swing.AbstractButton;
import javax.swing.UIManager;

/**
 * FragPipe's look: FlatLaf's light theme with FragPipe's colors, fonts and sizes, which the FlatLightLaf.properties
 * beside this class sets. {@link #install} adds that file to FlatLaf's defaults before the look and feel is set
 * ({@code SwingUtils.setLaf}), and gives MigLayout FragPipe's spacing scale ({@link Spacing}); a headless run sets no
 * look and feel, and so has none of it. The values that code needs are read here, each falling back to what the GUI
 * had before the theme when the theme is not installed.
 */
public final class FragPipeTheme {

  /** True while the theme is installed: see {@link #isActive}. */
  public static final String KEY_THEME = "FragPipe.theme";
  /** Help text, and other text that says less than the text around it. */
  public static final String KEY_SECONDARY_FOREGROUND = "FragPipe.secondaryForeground";
  /** Lines that divide or outline: cards, the rule of a group inside a card, light outlines. */
  public static final String KEY_BORDER_COLOR = "FragPipe.borderColor";
  /** The fill of a card, the outermost titled box on a page ({@code BoldTitledBorder}). */
  public static final String KEY_CARD_BACKGROUND = "FragPipe.card.background";
  /** The font of a card's title. */
  public static final String KEY_CARD_TITLE_FONT = "FragPipe.cardTitle.font";
  /** The tint behind the workflow's description on the Workflow tab ({@link #noteBackground}). */
  public static final String KEY_NOTE_BACKGROUND = "FragPipe.note.background";
  /** The outline of a note box. Not used: the workflow's description has a tint and no outline. */
  public static final String KEY_NOTE_BORDER_COLOR = "FragPipe.note.borderColor";
  /** The font family of the Run tab's console. */
  public static final String KEY_CONSOLE_FONT = "FragPipe.console.font";
  /** The outline of a card's step number while the step is off ({@link StepBadgeIcon}). */
  public static final String KEY_STEP_BADGE_OFF_COLOR = "FragPipe.stepBadge.offColor";
  /** The FlatLaf style class of a tab's key action: see {@link #markPrimary}. */
  public static final String STYLE_CLASS_PRIMARY = "primary";

  private static final String PACKAGE = "org.nesvilab.fragpipe.theme";
  private static boolean installed;

  private FragPipeTheme() {
  }

  /**
   * Adds the theme to FlatLaf's defaults, for the look and feel set next, and gives MigLayout the spacing scale
   * ({@link Spacing}), for the panels built next. Adding it again does nothing.
   */
  public static synchronized void install() {
    if (!installed) {
      FlatLaf.registerCustomDefaultsSource(PACKAGE, FragPipeTheme.class.getClassLoader());
      Spacing.install();
      installed = true;
    }
  }

  /** Whether the look and feel in use has the theme: FlatLaf, set after {@link #install}. */
  public static boolean isActive() {
    return UIManager.getBoolean(KEY_THEME);
  }

  /** The color of lines that divide or outline, or {@code fallback} without the theme. */
  public static Color borderColor(Color fallback) {
    return color(KEY_BORDER_COLOR, fallback);
  }

  /** The color of the outline of a field or button, or {@code fallback} without the theme. */
  public static Color inputBorderColor(Color fallback) {
    return isActive() ? color("Component.borderColor", fallback) : fallback;
  }

  /** The tint behind the workflow's description on the Workflow tab, or {@code fallback} without the theme. */
  public static Color noteBackground(Color fallback) {
    return color(KEY_NOTE_BACKGROUND, fallback);
  }

  /** The color of help text, or {@code fallback} without the theme. */
  public static Color secondaryForeground(Color fallback) {
    return color(KEY_SECONDARY_FOREGROUND, fallback);
  }

  /** The accent color (checked boxes, the active tab's underline), or {@code fallback} without FlatLaf. */
  public static Color accentColor(Color fallback) {
    return color("Component.accentColor", fallback);
  }

  /** The color of disabled text, or {@code fallback} if the look and feel has none. */
  public static Color disabledForeground(Color fallback) {
    return color("Label.disabledForeground", fallback);
  }

  /** The outline of a card's step number while the step is off, or {@code fallback} without the theme. */
  public static Color stepBadgeOffColor(Color fallback) {
    return color(KEY_STEP_BADGE_OFF_COLOR, fallback);
  }

  /** {@code c} as a CSS color, {@code #rrggbb}, for HTML text. */
  public static String css(Color c) {
    return String.format("#%02X%02X%02X", c.getRed(), c.getGreen(), c.getBlue());
  }

  /**
   * The Run tab console's font, in the style and size of {@code current}: Consolas where it is installed, else
   * the logical monospaced font, which is what the console had before the theme.
   */
  public static Font consoleFont(Font current) {
    final Font f = UIManager.getFont(KEY_CONSOLE_FONT);
    if (f == null) {
      return new Font(Font.MONOSPACED, current.getStyle(), current.getSize());
    }
    return f.deriveFont(current.getStyle(), current.getSize2D());
  }

  /**
   * Draws {@code button} as its tab's key action, a filled accent button ({@code [style]Button.primary} in the
   * theme's properties). It changes only how the button looks: it does not make it the window's default button.
   */
  public static void markPrimary(AbstractButton button) {
    button.putClientProperty(FlatClientProperties.STYLE_CLASS, STYLE_CLASS_PRIMARY);
  }

  private static Color color(String key, Color fallback) {
    final Color c = UIManager.getColor(key);
    return c != null ? c : fallback;
  }
}
