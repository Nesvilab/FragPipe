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

import org.junit.Test;

/**
 * GlycoReporter 0.1.10 treats FragDIA's precursor table as normalized whatever
 * {@code --normalize} says, so with FragDIA's "Cross-run normalization" cleared its DIA reports are
 * named {@code _Norm} over raw intensities. The run warns about it and goes ahead
 * ({@link FragpipeRun#glycoReporterRawFragDiaWarning}).
 */
public class FragpipeRunGlycoReporterRawFragDiaTest {

  @Test
  public void warnsInDiaModeOverRawFragDiaQuantities() {
    final String message = FragpipeRun.glycoReporterRawFragDiaWarning(true, true, false);
    assertNotNull(message);
    assertTrue(message, message.contains("_Norm") && message.contains("raw"));
  }

  @Test
  public void staysQuietOverNormalizedFragDiaQuantities() {
    assertNull(FragpipeRun.glycoReporterRawFragDiaWarning(true, true, true));
  }

  /** Over DIA-NN's report.tsv, FragDIA's box plays no part. */
  @Test
  public void staysQuietOverDiannOutput() {
    assertNull(FragpipeRun.glycoReporterRawFragDiaWarning(true, false, false));
  }

  /** The other modes read psm.tsv or IonQuant's tables, which FragDIA's normalization does not touch. */
  @Test
  public void staysQuietInTheOtherModes() {
    assertNull(FragpipeRun.glycoReporterRawFragDiaWarning(false, true, false));
  }
}
