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

import org.junit.Assert;
import org.junit.Test;

/**
 * Verifies {@link TextConsole#wrapLongLines(String, int)}: only lines longer than the limit are
 * broken, everything else is returned untouched, and the wrap is linear (not O(len^2)) so it cannot
 * itself become the bottleneck it exists to avoid.
 */
public class TextConsoleTest {

  // The carriage-return progress marker, built via a numeric char cast (no unicode escape) so the
  // test source stays free of invisible characters.
  private static final char ZW = (char) 0x200B;

  private static String repeat(char c, int n) {
    StringBuilder sb = new StringBuilder(n);
    for (int i = 0; i < n; i++) {
      sb.append(c);
    }
    return sb.toString();
  }

  private static void assertNoLineLongerThan(String s, int maxLen) {
    for (String line : s.split("\n", -1)) {
      Assert.assertTrue("line of length " + line.length() + " exceeds maxLen " + maxLen,
          line.length() <= maxLen);
    }
  }

  @Test
  public void nullReturnsNull() {
    Assert.assertNull(TextConsole.wrapLongLines(null, 10));
  }

  @Test
  public void shortChunkReturnedUnchangedWithoutCopy() {
    String s = "line1\nline2\n";
    Assert.assertSame(s, TextConsole.wrapLongLines(s, 10));   // whole chunk within the budget
  }

  @Test
  public void largeChunkOfShortLinesReturnedUnchangedWithoutCopy() {
    StringBuilder sb = new StringBuilder();
    for (int i = 0; i < 1000; i++) {
      sb.append("a short console line ").append(i).append('\n');
    }
    String s = sb.toString();
    // Total length far exceeds maxLen, but no single line does, so it must pass through untouched.
    Assert.assertTrue(s.length() > 100);
    Assert.assertSame(s, TextConsole.wrapLongLines(s, 100));
  }

  @Test
  public void lineOfExactlyMaxLenIsNotWrapped() {
    String s = repeat('a', 10);
    Assert.assertEquals(s, TextConsole.wrapLongLines(s, 10));
    Assert.assertEquals(s + "\n", TextConsole.wrapLongLines(s + "\n", 10));   // trailing newline too
  }

  @Test
  public void lineOneOverMaxLenIsWrappedOnce() {
    String out = TextConsole.wrapLongLines(repeat('a', 11), 10);
    Assert.assertEquals(repeat('a', 10) + "\n" + "a", out);
  }

  @Test
  public void hugeSingleLineIsSplitIntoMaxLenPieces() {
    int maxLen = 1000;
    String s = repeat('x', 250_000);
    String out = TextConsole.wrapLongLines(s, maxLen);
    assertNoLineLongerThan(out, maxLen);
    Assert.assertEquals(s, out.replace("\n", ""));         // only newlines were inserted
    Assert.assertEquals(250, out.split("\n", -1).length);  // 250000 / 1000 pieces, no remainder
  }

  @Test
  public void onlyTheOverLongLineIsWrapped_shortLinesAndMarkerPreserved() {
    // Filler is 'x' (absent from the surrounding "10%"/"tail" lines) so the content-loss check is exact.
    String s = "10%" + ZW + "\n" + repeat('x', 25) + "\ntail\n";   // short progress line + long line + short line
    String out = TextConsole.wrapLongLines(s, 10);
    assertNoLineLongerThan(out, 10);
    Assert.assertTrue("progress line preserved verbatim", out.startsWith("10%" + ZW + "\n"));
    Assert.assertTrue("trailing short line preserved verbatim", out.endsWith("\ntail\n"));
    Assert.assertEquals("no content lost", 25, out.chars().filter(c -> c == 'x').count());
  }

  @Test
  public void markerInsideAnOverLongLineIsPreserved() {
    String s = repeat('a', 12) + ZW + repeat('b', 12);   // 25 chars, one line
    String out = TextConsole.wrapLongLines(s, 10);
    assertNoLineLongerThan(out, 10);
    Assert.assertEquals(1, out.chars().filter(c -> c == ZW).count());
    Assert.assertEquals(s, out.replace("\n", ""));       // only newlines inserted
  }

  /** Must be linear, not O(len^2), on a ~800 KB single line like a large glycan DB parameter dump. */
  @Test
  public void isLinearOnHugeLine() {
    String s = repeat('z', 800_000);
    long t0 = System.nanoTime();
    String out = TextConsole.wrapLongLines(s, TextConsole.MAX_LINE_LENGTH);
    long ms = (System.nanoTime() - t0) / 1_000_000;
    assertNoLineLongerThan(out, TextConsole.MAX_LINE_LENGTH);
    Assert.assertEquals(s, out.replace("\n", ""));
    Assert.assertTrue("wrapLongLines took " + ms + " ms on an 800 KB line", ms < 2_000);
  }
}
