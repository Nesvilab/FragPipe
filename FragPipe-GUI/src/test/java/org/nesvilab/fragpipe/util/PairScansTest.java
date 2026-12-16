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

package org.nesvilab.fragpipe.util;

import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import java.nio.file.Files;
import java.nio.file.Paths;
import org.junit.Assume;
import org.junit.Test;
import org.nesvilab.fragpipe.tools.enums.ActivationTypes;

public class PairScansTest {

    @Test
    public void testPairScans() {
        String s = "E:\\_Software_Tests\\DIA\\glycoDIA_HCD-ETD\\181217_Fusion_(LC2)_NewObj_Serum_deSA_Jacalin_HRM_4h_ETD_HCD_DDA_mz(400_1200).mzML";
        Assume.assumeTrue(Files.exists(Paths.get(s)));
        String[] args = new String[] {
                s,
                "11",
                "HCD",
                "ETD",
                "false"};
        PairScans.main(args);
    }

    /**
     * Bruker .d pairing, on a timsOmni "guided" acquisition producing paired CID/ECciD spectra. The
     * native Bruker libraries are needed to read the .d, so run this with
     * -Dbruker.lib.path=&lt;MSFragger&gt;/ext/bruker.
     */
    @Test
    public void testPairScansBruker() throws Exception {
        String s = "Z:\\dpolasky\\projects\\Glyco\\Bruker_timsOmni\\raw\\N-glyco_EPO_triggered\\80ng_N5M3C_a2p6_G_ECciD_ce4_Slot1-22_1_423.d";
        Assume.assumeTrue(Files.exists(Paths.get(s)));
        Assume.assumeTrue(System.getProperty("bruker.lib.path") != null || System.getProperty("libs.bruker.dir") != null);
        new PairScans().findScanPairs(s, 11, "CID", "ECD", false);
    }

    @Test
    public void testScanOrderCollisionalFirst() {
        // triggered HCD -> ETD: an MS1 cycle of HCD scans, with ETD scans following some of them
        PairScans.ScanOrderDetector detector = new PairScans.ScanOrderDetector();
        detector.newCycle();
        detector.add(500, true);
        detector.add(600, true);
        detector.add(700, true);
        detector.add(500, false);
        detector.add(700, false);
        assertFalse(detector.isReversed(ActivationTypes.HCD, ActivationTypes.ETD));
    }

    @Test
    public void testScanOrderElectronFirst() {
        // ETD -> HCD for every precursor
        PairScans.ScanOrderDetector detector = new PairScans.ScanOrderDetector();
        detector.newCycle();
        detector.add(500, false);
        detector.add(500, true);
        detector.add(600, false);
        detector.add(600, true);
        assertTrue(detector.isReversed(ActivationTypes.HCD, ActivationTypes.ETD));
    }

    @Test
    public void testScanOrderPairsStayWithinCycle() {
        // an ETD scan left over from the previous cycle must not pair with this cycle's HCD scan of the same m/z
        PairScans.ScanOrderDetector detector = new PairScans.ScanOrderDetector();
        detector.newCycle();
        detector.add(500, false);
        detector.newCycle();
        detector.add(500, true);
        detector.add(500, false);
        assertFalse(detector.isReversed(ActivationTypes.HCD, ActivationTypes.ETD));
    }

    @Test
    public void testScanOrderMajority() {
        PairScans.ScanOrderDetector detector = new PairScans.ScanOrderDetector();
        detector.add(1, false);
        detector.add(1, true);
        detector.add(2, false);
        detector.add(2, true);
        detector.add(3, true);
        detector.add(3, false);
        assertTrue(detector.isReversed(ActivationTypes.HCD, ActivationTypes.ETD));
    }

    @Test
    public void testScanOrderNoPairsKeepsGivenOrder() {
        PairScans.ScanOrderDetector detector = new PairScans.ScanOrderDetector();
        detector.add(500, false);
        detector.add(600, false);
        assertFalse(detector.isReversed(ActivationTypes.HCD, ActivationTypes.ETD));
    }

}
