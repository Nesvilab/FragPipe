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

import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import java.util.Arrays;
import java.util.Collections;
import org.junit.Test;

/**
 * Skyline adds decoys and an mProphet model only for DIA data, so its quant report of DDA data has no Detection Z
 * Score or Q Value and FragReporter, which filters on them, keeps no precursor and fails. FragReporter then runs on
 * Skyline's report only when an input file's data type has DIA in it, the rule Skyline itself uses, and the run says
 * why it skips it ({@link FragpipeRun#skylineFragReporterDdaWarning}).
 */
public class FragpipeRunSkylineFragReporterTest {

  @Test
  public void skippedWithOnlyDdaFiles() {
    final String message = FragpipeRun.skylineFragReporterDdaWarning(true, Arrays.asList("DDA", "DDA+"));
    assertNotNull(message);
    assertTrue(message, message.contains("FragReporter") && message.contains("DDA") && message.contains("Skyline"));
  }

  @Test
  public void runsWithAnyDiaTypedFile() {
    for (String diaType : Arrays.asList("DIA", "GPF-DIA", "DIA-Lib", "DIA-Quant")) {
      assertNull(diaType, FragpipeRun.skylineFragReporterDdaWarning(true, Arrays.asList("DDA", diaType)));
    }
  }

  @Test
  public void silentWhenItIsNotSetToRun() {
    assertNull(FragpipeRun.skylineFragReporterDdaWarning(false, Collections.singletonList("DDA")));
  }

  @Test
  public void silentWithoutInputFiles() {
    assertNull(FragpipeRun.skylineFragReporterDdaWarning(true, Collections.emptyList()));
  }
}
