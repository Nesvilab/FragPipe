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

package org.nesvilab.fragpipe.tabs;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertSame;
import static org.junit.Assert.assertTrue;

import org.junit.Test;
import org.nesvilab.fragpipe.cmd.CmdPhilosopherFilter.Method;
import org.nesvilab.fragpipe.cmd.CmdPhilosopherFilter.Thresholds;
import org.nesvilab.fragpipe.tabs.ValidationPreset.Settings;

/**
 * The Validation tab's presets: each sets the FDR row, "Do not use ProteinProphet file" and the minimum probabilities,
 * and nothing else of the command lines; No filtering turns every filter off, the method to Sequential among them, the
 * others set back only a minimum probability of 0; and the settings are a preset exactly when applying it changes
 * nothing.
 */
public class ValidationPresetTest {

  private static final String PEP_PROPH = "--decoyprobs --ppm --accmass --nonparam --expectscore";
  private static final String PROT_PROPH = "--maxppmdiff 2000000";
  /** The settings of the LFQ-MBR workflow. */
  private static final Settings LFQ = new Settings(new Thresholds(0.01, 0.01, 0.01, 0.01), Method.SEQUENTIAL, false,
      PEP_PROPH, 0.5, PROT_PROPH);
  /** The settings of a DIA library workflow, which filters in 2D. */
  private static final Settings DIA = new Settings(new Thresholds(0.01, 0.01, 0.01, 0.01), Method.TWO_D, false,
      PEP_PROPH, 0.7, PROT_PROPH);

  @Test
  public void noFilteringTurnsEveryFilterOff() {
    final Settings s = ValidationPreset.NO_FILTERING.applyTo(LFQ);
    assertEquals(new Thresholds(1, 1, 1, 1), s.fdr());
    assertEquals(Method.SEQUENTIAL, s.method());
    assertEquals(false, s.noProtXml());
    assertEquals(PEP_PROPH + " --minprob 0", s.pepProphOpts());
    assertEquals(0, s.percolatorMinProb(), 0);
    assertEquals(PROT_PROPH + " --minprob 0", s.protProphOpts());
  }

  @Test
  public void purifiedProteinDropsTheProteinListAndItsFdrOnly() {
    final Settings s = ValidationPreset.PURIFIED_PROTEIN.applyTo(LFQ);
    assertEquals(new Thresholds(0.01, 0.01, 0.01, 1), s.fdr());
    assertEquals(true, s.noProtXml());
    assertEquals(PEP_PROPH, s.pepProphOpts());
    assertEquals(0.5, s.percolatorMinProb(), 0);
    assertEquals(PROT_PROPH, s.protProphOpts());
  }

  /**
   * 2D filters at protein FDR 0.01 whatever the FDR row says, so No filtering sets the method to Sequential; Default and
   * Purified protein leave it as it is, and No filtering in 2D is no preset.
   */
  @Test
  public void noFilteringSetsSequentialAndTheOthersKeepTheMethod() {
    final Settings off = ValidationPreset.NO_FILTERING.applyTo(DIA);
    assertEquals(Method.SEQUENTIAL, off.method());
    assertEquals(new Thresholds(1, 1, 1, 1), off.fdr());
    assertEquals(Method.TWO_D, ValidationPreset.DEFAULT.applyTo(DIA).method());
    assertEquals(Method.TWO_D, ValidationPreset.PURIFIED_PROTEIN.applyTo(DIA).method());
    assertSame(ValidationPreset.DEFAULT, ValidationPreset.matching(DIA));
    assertNull(ValidationPreset.matching(new Settings(off.fdr(), Method.TWO_D, off.noProtXml(), off.pepProphOpts(),
        off.percolatorMinProb(), off.protProphOpts())));
  }

  /** Default after No filtering is where it started: the minimum probabilities of 0 are set back to the defaults. */
  @Test
  public void defaultUndoesNoFiltering() {
    final Settings off = ValidationPreset.NO_FILTERING.applyTo(LFQ);
    assertEquals(LFQ, ValidationPreset.DEFAULT.applyTo(off));
    assertEquals(ValidationPreset.PURIFIED_PROTEIN.applyTo(LFQ), ValidationPreset.PURIFIED_PROTEIN.applyTo(off));
  }

  /**
   * A minimum probability other than 0 is the workflow's own, as ProteinProphet's 0.5 of the TMT workflows and
   * Percolator's 0.7 of the DIA library workflows: Default and Purified protein keep it, No filtering replaces it.
   */
  @Test
  public void aMinimumProbabilityOtherThanZeroIsKeptButByNoFiltering() {
    final Settings tmt = new Settings(new Thresholds(0.01, 0.01, 0.01, 1), Method.SEQUENTIAL, false,
        "--minprob 0.2 " + PEP_PROPH, 0.7, "--maxppmdiff 2000000 --minprob 0.5");
    final Settings def = ValidationPreset.DEFAULT.applyTo(tmt);
    assertEquals(new Thresholds(0.01, 0.01, 0.01, 0.01), def.fdr());
    assertEquals(tmt.pepProphOpts(), def.pepProphOpts());
    assertEquals(0.7, def.percolatorMinProb(), 0);
    assertEquals(tmt.protProphOpts(), def.protProphOpts());

    final Settings off = ValidationPreset.NO_FILTERING.applyTo(tmt);
    assertEquals(PEP_PROPH + " --minprob 0", off.pepProphOpts());
    assertEquals("--maxppmdiff 2000000 --minprob 0", off.protProphOpts());
  }

  @Test
  public void theSettingsAreAPresetExactlyWhenApplyingItChangesNothing() {
    assertSame(ValidationPreset.DEFAULT, ValidationPreset.matching(LFQ));
    for (ValidationPreset p : ValidationPreset.values()) {
      assertSame(p, ValidationPreset.matching(p.applyTo(LFQ)));
    }
    // the protein FDR off with the prot.xml used, as the nonspecific HLA workflows have it
    assertNull(ValidationPreset.matching(new Settings(new Thresholds(0.01, 0.01, 0.01, 1), Method.SEQUENTIAL, false,
        PEP_PROPH, 0.5, PROT_PROPH)));
    // No filtering but for one minimum probability
    final Settings off = ValidationPreset.NO_FILTERING.applyTo(LFQ);
    assertNull(ValidationPreset.matching(new Settings(off.fdr(), off.method(), false, off.pepProphOpts(), 0.5,
        off.protProphOpts())));
    // a minimum probability of 0 is not Default
    assertNull(ValidationPreset.matching(new Settings(LFQ.fdr(), LFQ.method(), false, LFQ.pepProphOpts(), 0,
        LFQ.protProphOpts())));
  }

  /** {@code --minprob} is found and replaced in any of its forms, and the other options stay as they are written. */
  @Test
  public void minprobIsReadAndReplacedInTheOptionsText() {
    assertNull(ValidationPreset.minProb(PEP_PROPH));
    assertEquals(0.5, ValidationPreset.minProb("--minprob 0.5 --ppm"), 0);
    assertEquals(0.2, ValidationPreset.minProb("--ppm --minprob=0.2"), 0);
    // the last one is the one Philosopher takes
    assertEquals(0, ValidationPreset.minProb("--minprob 0.5 --ppm --minprob 0"), 0);
    assertTrue(Double.isNaN(ValidationPreset.minProb("--minprob x")));
    // a flag after it is not its value
    assertNull(ValidationPreset.minProb("--minprob --ppm"));

    assertEquals("--ppm --accmass --minprob 0", ValidationPreset.withMinProb("--ppm  --minprob 0.5 --accmass", 0.0));
    assertEquals("--ppm --accmass", ValidationPreset.withMinProb("--minprob=0.5 --ppm --accmass --minprob 0.2", null));
    assertEquals("--minprob 0", ValidationPreset.withMinProb("", 0.0));
    // already at the value: as it is written
    assertEquals("--minprob 0.0 --ppm", ValidationPreset.withMinProb("--minprob 0.0 --ppm", 0.0));
    // not a flag of its own
    assertEquals("--minprobability 3 --minprob 0", ValidationPreset.withMinProb("--minprobability 3", 0.0));
  }

  /**
   * ProteinProphet's {@code --accuracy} is a minimum probability of 0: No filtering leaves it, Default and Purified
   * protein take it out as they take out {@code --minprob 0}, and with it the settings are not Default.
   */
  @Test
  public void accuracyIsAMinimumProbabilityOfZero() {
    assertEquals(0, ValidationPreset.minProb("--maxppmdiff 2000000 --accuracy"), 0);
    assertEquals(0.5, ValidationPreset.minProb("--accuracy --minprob 0.5"), 0);
    assertNull(ValidationPreset.minProb("--accuracyx"));

    final Settings accuracy = new Settings(LFQ.fdr(), LFQ.method(), false, PEP_PROPH, 0.5,
        PROT_PROPH + " --accuracy");
    assertNull(ValidationPreset.matching(accuracy));
    assertEquals(LFQ, ValidationPreset.DEFAULT.applyTo(accuracy));
    assertEquals(PROT_PROPH + " --accuracy", ValidationPreset.NO_FILTERING.applyTo(accuracy).protProphOpts());
    assertEquals(PROT_PROPH, ValidationPreset.PURIFIED_PROTEIN.applyTo(accuracy).protProphOpts());
    assertEquals(PROT_PROPH + " --minprob 0.5", ValidationPreset.withMinProb(PROT_PROPH + " --accuracy", 0.5));
  }
}
