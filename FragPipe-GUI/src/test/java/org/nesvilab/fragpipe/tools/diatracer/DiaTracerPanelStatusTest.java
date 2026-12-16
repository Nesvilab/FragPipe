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

package org.nesvilab.fragpipe.tools.diatracer;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import org.junit.Test;

/**
 * The diaTracer panel has no checkbox: the input files decide whether diaTracer runs, and the panel
 * says what they decided and why, and lets the parameters be edited only when they apply.
 */
public class DiaTracerPanelStatusTest {

  @Test
  public void withoutADotDForDiaTracerItDoesNotRun() {
    assertEquals("diaTracer does not run: no .d file is typed DIA, GPF-DIA or DIA-Lib.",
        DiaTracerPanel.statusText(0, 0, true, false));
    assertEquals("diaTracer does not run: no .d file is typed DIA, GPF-DIA or DIA-Lib.",
        DiaTracerPanel.statusText(0, 0, false, true));
  }

  /**
   * Only MSFragger, MSBooster and the Empirical Library read diaTracer's output, so it runs only when
   * one of them is on, which the panel says.
   */
  @Test
  public void withADotDForDiaTracerItRunsWhenAvailable() {
    assertEquals("diaTracer runs on 1 .d file typed DIA, GPF-DIA or DIA-Lib if MSFragger, MSBooster or "
            + "Empirical Library is on.",
        DiaTracerPanel.statusText(1, 0, true, false));
    assertEquals("diaTracer runs on 3 .d files typed DIA, GPF-DIA or DIA-Lib if MSFragger, MSBooster or "
            + "Empirical Library is on.",
        DiaTracerPanel.statusText(3, 1, true, false));
  }

  @Test
  public void whenUnavailableItSaysWhy() {
    assertEquals("diaTracer is needed for 2 .d files if MSFragger, MSBooster or Empirical Library is on, "
            + "but it is available for Windows and Linux only.",
        DiaTracerPanel.statusText(2, 1, false, true));
    assertEquals("diaTracer is needed for 1 .d file if MSFragger, MSBooster or Empirical Library is on, "
            + "but it is not valid. Fix it in the Config tab.",
        DiaTracerPanel.statusText(1, 0, false, false));
  }

  @Test
  public void whenUnavailableButEveryDotDHasOutputItIsReused() {
    assertEquals("diaTracer output from an earlier run is reused for 2 .d files.",
        DiaTracerPanel.statusText(2, 2, false, true));
  }

  @Test
  public void parametersApplyOnlyWhenDiaTracerIsAvailableAndHasADotD() {
    assertTrue(DiaTracerPanel.parametersApply(1, true));
    assertFalse(DiaTracerPanel.parametersApply(0, true));
    assertFalse(DiaTracerPanel.parametersApply(1, false));
  }
}
