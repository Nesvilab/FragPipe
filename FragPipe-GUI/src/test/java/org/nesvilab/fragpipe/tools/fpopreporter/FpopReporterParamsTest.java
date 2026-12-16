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

package org.nesvilab.fragpipe.tools.fpopreporter;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import org.junit.Test;
import org.nesvilab.fragpipe.tools.fpopreporter.FpopReporterParams.Mode;

/**
 * The panel's dropdown labels have to become the exact strings FPOP-Reporter's option parser accepts:
 * it rejects anything else outright, and a run only fails once it has already started.
 */
public class FpopReporterParamsTest {

  @Test
  public void defaultsMatchFpopReporterDefaults() {
    FpopReporterParams p = new FpopReporterParams();
    assertEquals(Mode.AUTO, p.getMode());
    assertEquals("hydroxyl-radical", p.fpopModsArg());
    assertEquals("sum", p.chargeStatesArg());
    assertEquals("eom", p.reportMetricArg());
    assertEquals(0, p.getTopN());
    assertFalse(p.isSiteLocalizationFiltering());
    assertFalse(p.hasBackgroundSubtraction());
    assertFalse(p.hasPartialBackgroundSubtraction());
  }

  @Test
  public void modsPresetsBecomeBundledChemistryNames() {
    FpopReporterParams p = new FpopReporterParams();
    p.setModsPreset(FpopReporterParams.MODS_TFM);
    assertEquals("trifluoromethyl", p.fpopModsArg());
    p.setModsPreset(FpopReporterParams.MODS_HYDROXYL_AND_TFM);
    assertEquals("hydroxyl-radical;trifluoromethyl", p.fpopModsArg());
  }

  /** Custom hands the typed specification over verbatim; an empty box has nothing to report on. */
  @Test
  public void customModsAreUsedVerbatimAndRequireAValue() {
    FpopReporterParams p = new FpopReporterParams();
    p.setModsPreset(FpopReporterParams.MODS_CUSTOM);
    assertNull(p.fpopModsArg());
    p.setCustomMods("  15.9949@MWYF,-30.0106@DE  ");
    assertEquals("15.9949@MWYF,-30.0106@DE", p.fpopModsArg());
  }

  @Test
  public void chargeStatesAndReportMetricMapToCliValues() {
    FpopReporterParams p = new FpopReporterParams();
    p.setChargeStates(FpopReporterParams.CHARGE_TOP);
    assertEquals("top", p.chargeStatesArg());
    p.setReportMetric(FpopReporterParams.METRIC_UNMODIFIED);
    assertEquals("unmodified", p.reportMetricArg());
  }

  @Test
  public void siteProbRunsMapsToCliValues() {
    FpopReporterParams p = new FpopReporterParams();
    assertEquals("any", p.siteProbRunsArg());
    p.setSiteProbRuns(FpopReporterParams.RUNS_ALL);
    assertEquals("all", p.siteProbRunsArg());
    p.setSiteProbRuns(FpopReporterParams.RUNS_PER_RUN);
    assertEquals("per-run", p.siteProbRunsArg());
    p.setSiteProbRuns(FpopReporterParams.RUNS_FRACTION);
    p.setSiteProbRunsFraction(0.5);
    assertEquals("0.5", p.siteProbRunsArg());
  }

  @Test
  public void unlocalizedModsMapsToCliValues() {
    FpopReporterParams p = new FpopReporterParams();
    assertEquals("include", p.unlocalizedModsArg());
    p.setUnlocalizedMods(FpopReporterParams.UNLOCALIZED_EXCLUDE);
    assertEquals("exclude", p.unlocalizedModsArg());
  }

  /** A subtracted EOM needs a sample side and a background side, so one label alone is an error. */
  @Test
  public void backgroundSubtractionNeedsBothLabels() {
    FpopReporterParams p = new FpopReporterParams();
    p.setSampleLabel("FPOP");
    assertFalse(p.hasBackgroundSubtraction());
    assertTrue(p.hasPartialBackgroundSubtraction());
    p.setBackgroundLabel("control");
    assertTrue(p.hasBackgroundSubtraction());
    assertFalse(p.hasPartialBackgroundSubtraction());
    // Whitespace is not a label.
    p.setSampleLabel("   ");
    assertFalse(p.hasBackgroundSubtraction());
    assertTrue(p.hasPartialBackgroundSubtraction());
  }

  @Test
  public void autoModePrefersTmtThenDiaThenLfq() {
    assertEquals(Mode.TMT, FpopReporterParams.resolveAutoMode(Mode.AUTO, true, true, true));
    assertEquals(Mode.DIA, FpopReporterParams.resolveAutoMode(Mode.AUTO, true, false, true));
    assertEquals(Mode.LFQ, FpopReporterParams.resolveAutoMode(Mode.AUTO, true, false, false));
    // No quant tool enabled at all still resolves, so the command builder can warn about it.
    assertEquals(Mode.LFQ, FpopReporterParams.resolveAutoMode(Mode.AUTO, false, false, false));
    // An explicit choice is never overridden by what happens to be enabled.
    assertEquals(Mode.DIA, FpopReporterParams.resolveAutoMode(Mode.DIA, true, true, false));
  }

  @Test
  public void modeCliValuesMatchFpopReporterModes() {
    assertEquals("lfq", Mode.LFQ.cliValue());
    assertEquals("tmt", Mode.TMT.cliValue());
    assertEquals("dia", Mode.DIA.cliValue());
  }
}
