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
 * GlycoReporter's DIA mode reads FragDIA's own precursor table, but not in multiplexed DIA, whose
 * channels become runs of their own ({@link FragpipeRun#glycoReporterPlexRefusal}).
 */
public class FragpipeRunDiaReporterRefusalTest {

  @Test
  public void refusesGlycoReportersDiaModeOnFragDiaMultiplexedDia() {
    final String message = FragpipeRun.glycoReporterPlexRefusal(true, true, true, false);
    assertNotNull(message);
    assertTrue(message, message.contains("GlycoReporter") && message.contains("multiplexed DIA"));
    assertTrue(message, message.contains("Please uncheck \"Multiplexed DIA\""));
  }

  /**
   * "Reuse existing precursor.parquet" re-reports an earlier multiplexed DIA search, so it is refused
   * too; but it greys "Multiplexed DIA" out, so the message does not just ask to uncheck it.
   */
  @Test
  public void refusesItUnderSkipQuantWithoutAskingToUncheckAGreyedOutBox() {
    final String message = FragpipeRun.glycoReporterPlexRefusal(true, true, true, true);
    assertNotNull(message);
    assertTrue(message, message.contains("Please turn GlycoReporter off"));
    assertFalse(message, message.contains("Please uncheck \"Multiplexed DIA\""));
    assertTrue(message, message.contains("clear \"Reuse existing precursor.parquet\""));
  }

  /** With "Multiplexed DIA" unchecked, on DIA-NN output, or in another mode, GlycoReporter goes ahead. */
  @Test
  public void allowsGlycoReporterOtherwise() {
    for (boolean skipQuant : new boolean[] {false, true}) {
      assertNull(FragpipeRun.glycoReporterPlexRefusal(true, true, false, skipQuant));
      assertNull(FragpipeRun.glycoReporterPlexRefusal(true, false, true, skipQuant));
      assertNull(FragpipeRun.glycoReporterPlexRefusal(false, true, true, skipQuant));
    }
  }
}
