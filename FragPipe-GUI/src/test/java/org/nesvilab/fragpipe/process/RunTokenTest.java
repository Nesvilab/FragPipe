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

package org.nesvilab.fragpipe.process;

import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import org.junit.Test;

/**
 * Stop and the end of a run agree on how the run ended: whichever comes first decides whether the run
 * had written all its results, and so which of them saves the log.
 */
public class RunTokenTest {

  @Test
  public void aStopAfterTheResultsAreWrittenKeepsThem() {
    final RunToken run = new RunToken();

    assertTrue(run.markResultsWritten());

    assertTrue(run.resultsWritten());
    assertTrue("the run ran to the end: Stop stops only its summary report", run.stopKeepsResults());
    assertTrue(run.stopKeepsResults());
  }

  @Test
  public void aStopBeforeTheResultsAreWrittenMeansTheyNeverAre() {
    final RunToken run = new RunToken();

    assertFalse(run.stopKeepsResults());

    assertFalse("Stop saves the log: the run writes no summary report", run.markResultsWritten());
    assertFalse(run.resultsWritten());
    assertFalse(run.stopKeepsResults());
  }

  /** Stop, or the run that ended just as Stop came, saves the stopped run's log: one of them, once. */
  @Test
  public void theLogOfAStoppedRunIsSavedOnce() {
    final RunToken run = new RunToken();
    run.stopKeepsResults();
    run.markResultsWritten();

    assertTrue(run.claimStoppedLog());
    assertFalse(run.claimStoppedLog());
  }
}
