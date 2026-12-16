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
import static org.junit.Assert.assertTrue;

import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import org.junit.Test;
import org.nesvilab.fragpipe.process.RunProgress;

/** A resumed run says on its console which steps it skips, and where it starts. */
public class FragpipeRunResumeNoteTest {

  private static final List<String> STEPS = Arrays.asList("MSFragger", "Percolator", "IonQuant");

  private static List<RunProgress.Step> finished(boolean... finished) {
    final RunProgress.Step[] steps = new RunProgress.Step[finished.length];
    for (int i = 0; i < finished.length; i++) {
      steps[i] = new RunProgress.Step(STEPS.get(i), finished[i]);
    }
    return Arrays.asList(steps);
  }

  @Test
  public void itNamesTheSkippedStepsAndTheStepItStartsFrom() {
    assertEquals("Resuming: skipping the 2 steps the earlier run in this folder finished (MSFragger, Percolator); running from step 3 of 3, IonQuant.",
        FragpipeRun.resumeNote(finished(true, true, false), STEPS, 2));
    assertEquals("Resuming: skipping the step the earlier run in this folder finished (MSFragger); running from step 2 of 3, Percolator.",
        FragpipeRun.resumeNote(finished(true, false, false), STEPS, 1));
  }

  @Test
  public void withNothingToSkipItSaysTheRunStartsFromTheBeginning() {
    assertTrue(FragpipeRun.resumeNote(Collections.emptyList(), STEPS, 0).contains(RunProgress.FILE_NAME));
    assertTrue(FragpipeRun.resumeNote(Collections.emptyList(), STEPS, 0).endsWith("starts from the beginning."));
    assertTrue(FragpipeRun.resumeNote(finished(false, false, false), STEPS, 0).endsWith("starts from the beginning."));
  }

  @Test
  public void withEveryStepFinishedOnlyTheEndOfTheRunIsDoneAgain() {
    assertEquals("Resuming: the earlier run in this folder finished all 3 steps (MSFragger, Percolator, IonQuant); only the end of the run is done again.",
        FragpipeRun.resumeNote(finished(true, true, true), STEPS, 3));
  }
}
