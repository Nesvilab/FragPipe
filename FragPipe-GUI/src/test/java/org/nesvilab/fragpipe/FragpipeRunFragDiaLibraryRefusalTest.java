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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import java.util.List;
import org.junit.Test;
import org.nesvilab.fragpipe.FragpipeRun.StepOn;

/**
 * FragDIA searches a spectral library named in its "Spectral library (optional)" box as it is, so a
 * run that names one is refused while a step whose output FragDIA does not use is on
 * ({@link FragpipeRun#fragDiaLibraryRefusal}): the Library Builder steps always, and the search and
 * validation steps unless a step that reads the search results is on.
 */
public class FragpipeRunFragDiaLibraryRefusalTest {

  private static final String LIBRARY = "C:\\libs\\lib.parquet";
  private static final List<StepOn> BUILDERS = List.of(
      new StepOn("Library Builder", "Empirical Library"),
      new StepOn("Library Builder", "Predicted Library"));
  private static final List<StepOn> SEARCH = List.of(
      new StepOn("MSFragger", "Run MSFragger"),
      new StepOn("Validation", "PSM validation"),
      new StepOn("Validation", "FDR filter and report"),
      new StepOn("Run", "Export matched fragments"));

  /**
   * The message names the library and each step that is on, grouped by its tab in the order the
   * steps come, and says how to go on.
   */
  @Test
  public void namesTheLibraryAndEveryStepByItsTab() {
    final String message = FragpipeRun.fragDiaLibraryRefusal(true, " " + LIBRARY + " ", BUILDERS, true,
        SEARCH, false);
    assertEquals("FragDIA is set to search the spectral library in its \"Spectral library (optional)\" "
        + "box (Quant tab):\n"
        + LIBRARY + "\n\n"
        + "FragDIA does not use what these steps produce:\n"
        + "- Library Builder tab: \"Empirical Library\", \"Predicted Library\"\n"
        + "- MSFragger tab: \"Run MSFragger\"\n"
        + "- Validation tab: \"PSM validation\", \"FDR filter and report\"\n"
        + "- Run tab: \"Export matched fragments\"\n"
        + "\nUncheck them, or clear the box to search the library this run builds. No other step that "
        + "is on reads the search results; to keep them, run the search as a separate job.", message);
  }

  /**
   * When Skyline, PTM-Shepherd, O-Pair, GlycoShepherd, MBG or FragNovo reads the search results, the
   * search steps are left out, but the Library Builder steps are still refused.
   */
  @Test
  public void aStepReadingTheSearchKeepsOnlyTheSearch() {
    final String message = FragpipeRun.fragDiaLibraryRefusal(true, LIBRARY, BUILDERS, true, SEARCH, true);
    assertTrue(message, message.contains("- Library Builder tab: \"Empirical Library\", \"Predicted Library\"\n"));
    assertFalse(message, message.contains("MSFragger") || message.contains("Validation")
        || message.contains("Run tab") || message.contains("separate job"));
    assertNull(FragpipeRun.fragDiaLibraryRefusal(true, LIBRARY, List.of(), false, SEARCH, true));
  }

  /**
   * The search steps alone are refused too, with the advice about the search results. No step builds
   * a library then, so clearing the box is not offered: FragDIA would have no library to search.
   */
  @Test
  public void theSearchAloneIsRefused() {
    final String message = FragpipeRun.fragDiaLibraryRefusal(true, LIBRARY, List.of(), false, SEARCH,
        false);
    assertFalse(message, message.contains("Library Builder"));
    assertTrue(message, message.contains("- MSFragger tab: \"Run MSFragger\"\n"));
    assertFalse(message, message.contains("clear the box"));
    assertTrue(message, message.endsWith("\n\nUncheck them. No other step that is on reads the search "
        + "results; to keep them, run the search as a separate job."));
  }

  /** Only Library Builder steps: no word about the search results. */
  @Test
  public void theLibraryBuilderAloneSaysNothingAboutTheSearch() {
    final String message = FragpipeRun.fragDiaLibraryRefusal(true, LIBRARY, BUILDERS, true, List.of(),
        false);
    assertTrue(message, message.endsWith("\n\nUncheck them, or clear the box to search the library this "
        + "run builds."));
  }

  /** Transfer Learning builds no library FragDIA searches, so alone it is refused without the offer. */
  @Test
  public void transferLearningAloneDoesNotOfferClearingTheBox() {
    final String message = FragpipeRun.fragDiaLibraryRefusal(true, LIBRARY,
        List.of(new StepOn("Library Builder", "Transfer Learning")), false, List.of(), false);
    assertTrue(message, message.contains("- Library Builder tab: \"Transfer Learning\"\n"));
    assertTrue(message, message.endsWith("\n\nUncheck them."));
  }

  /** Nothing is refused without FragDIA running, without a library named, or with no step on. */
  @Test
  public void silentOtherwise() {
    assertNull(FragpipeRun.fragDiaLibraryRefusal(false, LIBRARY, BUILDERS, true, SEARCH, false));
    assertNull(FragpipeRun.fragDiaLibraryRefusal(true, "", BUILDERS, true, SEARCH, false));
    assertNull(FragpipeRun.fragDiaLibraryRefusal(true, "  ", BUILDERS, true, SEARCH, false));
    assertNull(FragpipeRun.fragDiaLibraryRefusal(true, null, BUILDERS, true, SEARCH, false));
    assertNull(FragpipeRun.fragDiaLibraryRefusal(true, LIBRARY, List.of(), false, List.of(), false));
  }
}
