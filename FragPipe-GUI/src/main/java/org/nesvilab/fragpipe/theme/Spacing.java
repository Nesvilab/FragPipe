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

import net.miginfocom.layout.PlatformDefaults;
import net.miginfocom.layout.UnitValue;

/**
 * FragPipe's spacing scale, in pixels at 100% scaling. {@link FragPipeTheme#install} gives it to MigLayout
 * ({@link PlatformDefaults}) once, before any panel is built, so that a layout takes it from MigLayout's keywords:
 * <ul>
 *   <li>{@code rel} and the default gap between cells, {@value #REL}: a label to its control, the rows of a group,
 *   the cells of a grid, and from a group's title to its first row;</li>
 *   <li>vertical {@code unrel}, {@value #UNREL}: above a row that starts something new in a group;</li>
 *   <li>{@code para}, {@value #PARA}, either way: between groups, cards and columns, and between label/control pairs
 *   side by side;</li>
 *   <li>{@code ind}, {@value #INDENT}: a row that depends on the check box above it, in line with the box's text.</li>
 * </ul>
 * Two of MigLayout's defaults stay as they are, for the panels laid out before this scale. Horizontal {@code unrel}
 * (11 px on Windows) is what those panels put between label/control pairs in one row, and at 16 px it widens the pages
 * that use it most, such as the Quant tab's DIA page. The panel insets (7 px on Windows) are taken by every MigLayout
 * panel that sets none, nested panels too, so the page insets would pad every box inside a page. A page built to the
 * scale therefore takes {@link #PAGE_INSETS} ({@code FormLayouts.page}) and puts {@code para}, never horizontal
 * {@code unrel}, between columns. A card's room inside its outline is its border's ({@code BoldTitledBorder.padded}).
 *
 * <p>A compact card ({@code Card.compact}) and its compact groups ({@code FormGroup.compact}), for a tool with many
 * settings, put less room between their rows: {@value #COMPACT_REL}, {@value #COMPACT_UNREL} and
 * {@value #COMPACT_PARA} in place of {@code rel}, {@code unrel} and {@code para}. Only the vertical gaps change; the
 * gaps across a row stay as above.
 */
public final class Spacing {

  /** A label to its control, the rows of a group, the cells of a grid: MigLayout's {@code rel} and cell gap. */
  public static final int REL = 6;
  /** Above a row that starts something new in a group: MigLayout's vertical {@code unrel}. */
  public static final int UNREL = 12;
  /** Between groups, cards, columns and label/control pairs side by side: MigLayout's {@code para}. */
  public static final int PARA = 16;
  /** A row that depends on the check box above it, in line with the box's text: MigLayout's {@code ind}. */
  public static final int INDENT = 21;
  /** Room above the content of a tab's page. */
  public static final int PAGE_TOP = 12;
  /** Room left, right and below the content of a tab's page. */
  public static final int PAGE_SIDE = 16;
  /** A tab page's insets as MigLayout's layout constraint takes them: top, left, bottom, right. */
  public static final String PAGE_INSETS = PAGE_TOP + " " + PAGE_SIDE + " " + PAGE_SIDE + " " + PAGE_SIDE;
  /** In a compact group: between its rows, and from its title to its first row, in place of {@link #REL}. */
  public static final int COMPACT_REL = 4;
  /** In a compact group: above a row that starts something new, in place of {@link #UNREL}. */
  public static final int COMPACT_UNREL = 8;
  /** In a compact card: between its sections and between its groups, in place of {@link #PARA}. */
  public static final int COMPACT_PARA = 10;

  private Spacing() {
  }

  /** Gives MigLayout the scale: see the class comment. {@link FragPipeTheme#install} calls it once. */
  static void install() {
    PlatformDefaults.setRelatedGap(lpx(REL), lpy(REL));
    // the horizontal value stays MigLayout's: setUnrelatedGap takes both, and a null would break "unrel"
    PlatformDefaults.setUnrelatedGap(PlatformDefaults.getUnitValueX("unrel"), lpy(UNREL));
    PlatformDefaults.setParagraphGap(lpx(PARA), lpy(PARA));
    PlatformDefaults.setIndentGap(lpx(INDENT), lpy(INDENT));
    PlatformDefaults.setGridCellGap(lpx(REL), lpy(REL));
  }

  /** Horizontal logical pixels, which MigLayout scales as FlatLaf scales the components. */
  private static UnitValue lpx(int value) {
    return new UnitValue(value, UnitValue.LPX, null);
  }

  private static UnitValue lpy(int value) {
    return new UnitValue(value, UnitValue.LPY, null);
  }
}
