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

package org.nesvilab.fragpipe.cmd;

import static org.junit.Assert.assertEquals;

import java.util.List;
import org.junit.Test;

/**
 * The sites that can carry a label, which PTM-Shepherd writes no mass shift on when it prepares psm.tsv for IonQuant
 * ({@link CmdPtmshepherd#ionquantPrepLabelSites}): the N-terminus and K of TMT and iTRAQ while TMT-Integrator runs, and
 * the sites IonQuant's MS1 labels name.
 */
public class CmdPtmshepherdTest {

  @Test
  public void noLabelsNoSites() {
    assertEquals("", CmdPtmshepherd.ionquantPrepLabelSites(false, List.of()));
  }

  @Test
  public void tmtAndItraqLabelTheNTerminusAndK() {
    assertEquals("nK", CmdPtmshepherd.ionquantPrepLabelSites(true, List.of()));
  }

  /** Every site a label names counts, the light label of 0 too, in PTM-Shepherd's order: n, residues, c. */
  @Test
  public void ms1LabelsGiveTheirSites() {
    assertEquals("KR", CmdPtmshepherd.ionquantPrepLabelSites(false,
        List.of("K0;R0", "K4.025107;R6.020129", "K8.014199;R10.008269")));
    assertEquals("nK", CmdPtmshepherd.ionquantPrepLabelSites(false, List.of("Kn28.0313", "Kn36.075670")));
    assertEquals("nKRc", CmdPtmshepherd.ionquantPrepLabelSites(true, List.of("c4.0085", "R10.008269")));
  }

  /** {@code *} is every residue and both termini, as IonQuant reads it: no site is left for a shift. */
  @Test
  public void anyResidueLabelsEverySite() {
    assertEquals("nABCDEFGHIJKLMNOPQRSTUVWXYZc", CmdPtmshepherd.ionquantPrepLabelSites(true, List.of("*436.2256")));
  }
}
