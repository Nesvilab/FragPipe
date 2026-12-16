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

package org.nesvilab.fragpipe.tools.fragspeclib;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertThrows;
import static org.junit.Assert.assertTrue;

import java.util.Arrays;
import java.util.List;
import org.junit.Test;

/**
 * Which Localization cells of library.parquet leave a precursor out of transfer learning, as the
 * Javadoc of {@link TrainingFilter#skipsUnlocalized} says, which ProteinId cells make it a decoy,
 * and which IsInSourceFragment values an in-source fragment, which transfer learning leaves out too,
 * all as FragCast decides it.
 */
public class TrainingFilterTest {

  private static final TrainingFilter AT_DEFAULT = TrainingFilter.DEFAULT;

  /** The Transfer Learning panel's default filter tests the sites at 0.9. */
  @Test
  public void theDefaultIsAt09() {
    assertEquals(0.9, TrainingFilter.DEFAULT.minSiteProb(), 0);
    assertEquals(List.of("--min-site-prob", "0.9"), TrainingFilter.DEFAULT.args());
    assertEquals("at 0 it is not passed", List.of(), new TrainingFilter(0).args());
  }

  /** A precursor flagged 1 is an in-source fragment, whatever the site probability; 0 is none. */
  @Test
  public void everyInSourceFragmentIsLeftOut() {
    assertTrue(TrainingFilter.skipsInSourceFragment(1));
    assertFalse(TrainingFilter.skipsInSourceFragment(0));
  }

  /** A probability outside 0 to 1 is no filter. */
  @Test
  public void aSiteProbabilityOutsideZeroToOneIsRefused() {
    for (double p : new double[] {-0.01, 1.01, Double.NaN}) {
      assertThrows(String.valueOf(p), IllegalArgumentException.class, () -> new TrainingFilter(p));
    }
  }

  /** A cell with nothing to localize passes; an entry with no string fails, as probability 0. */
  @Test
  public void aCellWithNoLocalizedSitePassesAndAnEntryWithNoStringFails() {
    for (String cell : Arrays.asList(null, "", " ; ")) {
      assertFalse("\"" + cell + "\"", AT_DEFAULT.skipsUnlocalized(cell));
    }
    for (String cell : Arrays.asList("STY:79.9663=", "STY:79.9663", "STY:79.9663=S(0.9000)PEPK;K:114.0429=")) {
      assertTrue(cell, AT_DEFAULT.skipsUnlocalized(cell));
    }
  }

  /** Each of the k heaviest positions has to reach the threshold, a site at exactly it counting as localized. */
  @Test
  public void everyOneOfTheHeaviestPositionsHasToReachTheThreshold() {
    assertFalse(AT_DEFAULT.skipsUnlocalized("STY:79.9663=S(0.9000)PEPK"));
    assertFalse(AT_DEFAULT.skipsUnlocalized(" ; STY:79.9663=S(0.9000)PEPK"));
    assertTrue(AT_DEFAULT.skipsUnlocalized("STY:79.9663=S(0.8900)PEPT(0.1100)K"));
    assertTrue(AT_DEFAULT.skipsUnlocalized("STY:79.9663=S(0.9000)PEPK;K:114.0429=AK(0.6000)LLK(0.4000)R"));
  }

  /**
   * A string with no probability in it, or whose probabilities sum to less than one half, has no
   * position to test, k being 0, and passes, as in FragCast; only a string LocalizedPeptide cannot
   * read fails.
   */
  @Test
  public void onlyAStringThatCannotBeReadFailsForWhatItIs() {
    assertFalse(AT_DEFAULT.skipsUnlocalized("STY:79.9663=SPEPK"));
    assertFalse(AT_DEFAULT.skipsUnlocalized("STY:79.9663=S(0.2000)PEPT(0.2000)K"));
    assertTrue(AT_DEFAULT.skipsUnlocalized("STY:79.9663=S(1.2.3)PEPK"));
  }

  /**
   * A decoy is a precursor every protein of which carries the decoy tag, each trimmed: one shared
   * with a target is a target, a cell with no protein is no decoy, and an empty tag makes none, as
   * FragCast decides it (data.rs, DecoyFilter::is_decoy, and its test).
   */
  @Test
  public void aDecoyIsAPrecursorEveryProteinOfWhichCarriesTheTag() {
    for (String decoy : Arrays.asList("rev_sp|P1|A_HUMAN", "rev_sp|P1|A_HUMAN;rev_sp|P2|B_HUMAN", "rev_P12345",
        " rev_P1 ; rev_P2 ;", ";rev_P1")) {
      assertTrue(decoy, TrainingFilter.isDecoy(decoy, "rev_"));
    }
    for (String target : Arrays.asList("sp|P1|A_HUMAN", "rev_sp|P1|A_HUMAN;sp|P2|B_HUMAN", "", ";", " ; ",
        "REV_P1", "xrev_P1")) {
      assertFalse("\"" + target + "\"", TrainingFilter.isDecoy(target, "rev_"));
    }
    assertFalse(TrainingFilter.isDecoy(null, "rev_"));
    assertFalse(TrainingFilter.isDecoy("rev_sp|P1|A_HUMAN", ""));
    assertTrue(TrainingFilter.isDecoy("DECOY_P1;DECOY_P2", "DECOY_"));
    // trimmed of what Rust's str::trim takes off, Unicode White_Space, and nothing else
    assertTrue(TrainingFilter.isDecoy(" rev_P1　;\u0085rev_P2\t", "rev_"));
    assertFalse(TrainingFilter.isDecoy("\u0001rev_P1", "rev_"));
    assertFalse(TrainingFilter.isDecoy("rev_P1;\u001F", "rev_"));
  }

  /** At 0 nothing is left out as unlocalized. */
  @Test
  public void atZeroNothingFails() {
    final TrainingFilter none = new TrainingFilter(0);
    for (String cell : Arrays.asList("STY:79.9663=", "STY:79.9663=S(0.1000)PEPT(0.9000)K", "STY:79.9663=S(1.2.3)PEPK")) {
      assertFalse(cell, none.skipsUnlocalized(cell));
    }
  }
}
