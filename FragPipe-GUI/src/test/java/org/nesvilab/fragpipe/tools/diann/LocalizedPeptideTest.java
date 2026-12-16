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

package org.nesvilab.fragpipe.tools.diann;

import static org.junit.Assert.assertArrayEquals;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import org.junit.Test;

/**
 * A site is localized at or above the threshold: DIA propagation counts the sites of a PTMProphet
 * string at 0.75 ({@link Propagation}), and a site at exactly 0.75 is one of them. The k heaviest
 * positions are the ones counted, k the rounded sum of the probabilities, the later one first
 * between equal probabilities, with the terminal markers as positions.
 */
public class LocalizedPeptideTest {

  @Test
  public void aSiteAtExactlyTheThresholdIsLocalized() {
    final LocalizedPeptide atThreshold = new LocalizedPeptide("ALRAS(0.2500)ES(0.7500)GI", "scan", 0.75f);
    assertEquals(1, atThreshold.localizedSites);
    assertEquals(0.75f, atThreshold.getBestLocalization(), 0f);

    final LocalizedPeptide below = new LocalizedPeptide("ALRAS(0.2501)ES(0.7499)GI", "scan", 0.75f);
    assertEquals(0, below.localizedSites);

    assertTrue(LocalizedPeptide.allSitesLocalized("ALRAS(0.2500)ES(0.7500)GI", 0.75f));
    assertFalse(LocalizedPeptide.allSitesLocalized("ALRAS(0.2501)ES(0.7499)GI", 0.75f));
    assertFalse(LocalizedPeptide.allSitesLocalized("ALRAS(0.2500)ES(0.7500)GI", 0.76f));
  }

  /** At or above wins over above: of two strings, the one with its site at 0.75 ranks higher. */
  @Test
  public void theStringWithItsSiteAtTheThresholdRanksAboveOneBelowIt() {
    final LocalizedPeptide at = new LocalizedPeptide("AS(0.7500)T(0.2500)K", "a", 0.75f);
    final LocalizedPeptide below = new LocalizedPeptide("AS(0.7400)T(0.2600)K", "b", 0.75f);
    assertTrue(at.compareTo(below) > 0);
  }

  /** Two modifications: the two heaviest positions are counted, and both must be localized. */
  @Test
  public void theKHeaviestPositionsAreCounted() {
    final LocalizedPeptide two = new LocalizedPeptide("AS(0.9000)T(0.7500)Y(0.3500)K", "scan", 0.75f);
    assertEquals(2, two.bestSites.length);
    assertEquals(2, two.localizedSites);
    assertArrayEquals(new int[] {1, 2}, two.bestSites);
    assertFalse(LocalizedPeptide.allSitesLocalized("AS(0.9000)T(0.7000)Y(0.4000)K", 0.75f));
    // the probabilities sum to 0.4, so no site is counted and none fails
    assertTrue(LocalizedPeptide.allSitesLocalized("AS(0.4000)K", 0.75f));
  }

  /** Between equal probabilities the later position is taken; a terminal marker is a position. */
  @Test
  public void theLaterOfEqualPositionsIsTakenAndTerminiArePositions() {
    final LocalizedPeptide tie = new LocalizedPeptide("AS(0.5000)T(0.5000)K", "scan", 0.75f);
    assertArrayEquals(new int[] {2}, tie.bestSites);
    assertTrue(LocalizedPeptide.allSitesLocalized("n(1.0000)AADISK", 0.75f));
    assertFalse(LocalizedPeptide.allSitesLocalized("n(0.6000)AS(0.4000)K", 0.75f));
  }
}
