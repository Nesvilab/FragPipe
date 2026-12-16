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

package org.nesvilab.fragpipe;

import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import org.junit.Test;

/**
 * Skyline builds its document from psm.tsv alone, which only Philosopher's report writes, so a run that builds a
 * document with the report off and no psm.tsv in the output folder is refused before it starts
 * ({@link FragpipeRun#skylineNoSearchResultsRefusal}). Otherwise psm.ssl holds only its header and BlibBuild stops with
 * "No spectra were found for the new library", as it did after a FragDIA-only run on a library from an earlier run.
 */
public class FragpipeRunSkylineNoSearchResultsTest {

  @Test
  public void refusedWithTheReportOffAndNoPsmTsv() {
    final String message = FragpipeRun.skylineNoSearchResultsRefusal(true, false, false, false, false);
    assertNotNull(message);
    assertTrue(message, message.contains("psm.tsv") && message.contains("\"FDR filter and report\" in the Validation tab is off")
        && message.contains("uncheck Skyline in the Skyline tab"));
    assertFalse(message, message.contains("FragDIA"));
  }

  @Test
  public void namesFragDiaAndDiannWhenOneRuns() {
    final String message = FragpipeRun.skylineNoSearchResultsRefusal(true, false, false, false, true);
    assertNotNull(message);
    assertTrue(message, message.contains("Skyline does not read FragDIA's or DIA-NN's results"));
  }

  @Test
  public void saysWhyWhenTheReportIsCheckedButHasNothingToReport() {
    final String message = FragpipeRun.skylineNoSearchResultsRefusal(true, true, false, false, false);
    assertNotNull(message);
    assertTrue(message, message.contains("is checked, but no input file is searched"));
    assertFalse(message, message.contains("is off"));
  }

  @Test
  public void runsWhenTheReportRuns() {
    assertNull(FragpipeRun.skylineNoSearchResultsRefusal(true, true, true, false, true));
  }

  @Test
  public void runsOnThePsmTsvAnEarlierRunLeft() {
    assertNull(FragpipeRun.skylineNoSearchResultsRefusal(true, false, false, true, true));
  }

  @Test
  public void runsWithAnExistingSkylineDocument() {
    // "Use existing Skyline document": no document is built, so no psm.tsv is read
    assertNull(FragpipeRun.skylineNoSearchResultsRefusal(false, false, false, false, true));
  }
}
