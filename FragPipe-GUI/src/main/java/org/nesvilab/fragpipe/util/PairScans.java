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

import java.util.Locale;
import org.nesvilab.fragpipe.tools.enums.ActivationTypes;
import org.nesvilab.utils.StringUtils;
import java.io.PrintWriter;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;
import umich.ms.datatypes.LCMSDataSubset;
import umich.ms.datatypes.scan.IScan;
import umich.ms.datatypes.scan.StorageStrategy;
import umich.ms.datatypes.scan.props.PrecursorInfo;
import umich.ms.datatypes.scancollection.impl.ScanCollectionDefault;
import umich.ms.fileio.filetypes.AbstractLCMSDataSource;
import umich.ms.fileio.filetypes.bruker.BrukerTdfFileBase;
import umich.ms.fileio.filetypes.bruker.BrukerTdfFileBase.MS2_REPORTING;
import umich.ms.fileio.filetypes.bruker.FrameInfo;
import umich.ms.fileio.filetypes.mzml.MZMLFile;
import umich.ms.fileio.filetypes.mzxml.MZXMLFile;
import umich.ms.fileio.filetypes.thermo.ThermoRawFile;


public class PairScans {

    private final List<String> pairedScans;
    private final Map<Integer, Integer> unpairedPrecursorMap;
    private final Map<Integer, Integer> multipairedPrecursorMap;
    private static final double MZ_TOLERANCE_FACTOR = 1000.0;    // multiply then round to int for matching
    private static final int BRUKER_MSMSTYPE_PASEF = 8;          // a ddaPASEF fragment frame
    private static final int BRUKER_MSMSTYPE_MSN = 3;            // "MSn fragment frame": the non-CID half of a TDF v5 pair
    private static final int ORDER_DETECTION_PAIRS = 20;         // scan pairs checked to detect which activation type is acquired first

    public PairScans() {
        pairedScans = new ArrayList<>();
        unpairedPrecursorMap = new HashMap<>();
        multipairedPrecursorMap = new HashMap<>();
    }

    public static void main(String[] args) {
        Locale.setDefault(Locale.US);
        long time = System.nanoTime();
        PairScans pairer = new PairScans();
        try {
            /* Args:
             * - spectrum file path (string)
             * - num threads (int)
             * - first activation type (string)
             * - second activation type (string)
             * - single scan type (boolean)
             */
            pairer.findScanPairs(args[0].trim(), Integer.parseInt(args[1]), args[2].trim(), args[3].trim(), Boolean.parseBoolean(args[4].trim()));
        } catch (Exception e) {
            e.printStackTrace();
            System.exit(1);
        }

        System.out.printf("Done in %.1f s.%n", (System.nanoTime() - time) * 1e-9f);
    }

    /**
     * @param firstActivationStr activation type of the parent scan of a pair, written in the first column
     * @param secondActivationStr activation type of the child scan of a pair, written in the second column.
     *                            Which of the two is acquired first is detected from each file.
     */
    void findScanPairs(String spectralPath, int nThreads, String firstActivationStr, String secondActivationStr, boolean singleScanType) throws Exception {
        String ext = StringUtils.afterLastDot(spectralPath);
        String outputPath = StringUtils.upToLastDot(spectralPath) + ".pairs";

        if (!ext.equalsIgnoreCase("mzml") && !ext.equalsIgnoreCase("raw") && !ext.equalsIgnoreCase("mzxml") && !ext.equalsIgnoreCase("d")) {
            System.err.println(spectralPath + " not supported. Scan pairing is only supported for mzML, mzXML, raw, and Bruker .d formats. Scans not paired.\n");
            return;
        }

        ActivationTypes firstActivation = parseActivationFilter(firstActivationStr);
        ActivationTypes secondActivation = parseActivationFilter(secondActivationStr);
        if (firstActivation == null || secondActivation == null) {
            return;
        }

        if (ext.equalsIgnoreCase("d")) {
            if (!findScanPairsBruker(spectralPath, nThreads, firstActivation, secondActivation, singleScanType)) {
                return;
            }
        } else {
            findScanPairsFromFilterStrings(spectralPath, ext, nThreads, firstActivation, secondActivation, singleScanType);
        }

        // write scan pairs to file
        PrintWriter out = new PrintWriter(outputPath);
        for (final String pairStr : pairedScans) {
            out.write(pairStr);
        }
        out.flush();
        out.close();
    }

    /**
     * Pair scans in the formats that report the activation in the scan filter string (mzML, mzXML,
     * and Thermo .raw), where the paired scan has to be found by matching precursor m/z within the
     * current MS1 cycle.
     */
    private void findScanPairsFromFilterStrings(String spectralPath, String ext, int nThreads, ActivationTypes firstActivation, ActivationTypes secondActivation, boolean singleScanType) throws Exception {
        ScanCollectionDefault scans = new ScanCollectionDefault();
        scans.setDefaultStorageStrategy(StorageStrategy.STRONG);
        scans.isAutoloadSpectra(true);
        AbstractLCMSDataSource<?> source;

        switch (ext.toLowerCase()) {
            case "mzml":
                source = new MZMLFile(spectralPath);
                break;
            case "mzxml":
                source = new MZXMLFile(spectralPath);
                break;
            case "raw":
                source = new ThermoRawFile(spectralPath);
                break;
            default:
                throw new RuntimeException("Unrecognized file extension: " + ext);
        }

        source.setExcludeEmptyScans(true);
        source.setNumThreadsForParsing(nThreads > 0 ? nThreads : Runtime.getRuntime().availableProcessors());
        scans.setDataSource(source);
        scans.loadData(LCMSDataSubset.STRUCTURE_ONLY);

        TreeMap<Integer, IScan> num2scan = scans.getMapNum2scan();
        final boolean reverseOrder = !singleScanType && detectFilterStringScanOrder(num2scan, firstActivation, secondActivation);
        final String actualFirstActivation = reverseOrder ? secondActivation.getText() : firstActivation.getText();
        final String actualSecondActivation = reverseOrder ? firstActivation.getText() : secondActivation.getText();

        for (final Map.Entry<Integer, IScan> scanNum_iscan : num2scan.entrySet()) {
            final IScan scan = scanNum_iscan.getValue();
            final int scanNum = scanNum_iscan.getKey();

            if (scan.getMsLevel() == 1) {
                // reset the unpaired precursor list for next set of MS2 scans
                unpairedPrecursorMap.clear();
                multipairedPrecursorMap.clear();
            } else if (scan.getMsLevel() == 2) {
                if (singleScanType) {
                    // no pairing needed, just set this scan as its own "pair"
                    pairedScans.add(String.format("%d\t%d\n", scanNum, scanNum));
                    continue;
                }

                // find scan pairs given activation types of interest
                String activationStr = getFilterStringActivation(scan);
                if (activationStr != null) {
                    int roundedPrecMz = getRoundedPrecursorMz(scan);

                    if (activationStr.equalsIgnoreCase(actualFirstActivation)) {
                        // first activation - record precursor to look for follow-up scans
                        unpairedPrecursorMap.put(roundedPrecMz, scanNum);
                        multipairedPrecursorMap.put(roundedPrecMz, scanNum);
                    } else if (activationStr.equalsIgnoreCase(actualSecondActivation)) {
                        // second activation - find paired precursor and record the pairing, remove precursor from unpaired
                        if (!tryPairScan(scanNum, roundedPrecMz, reverseOrder)) {
                            // unexpected second activation without first
                            System.out.printf("Unpaired precursor %.4f in scan %d\n", roundedPrecMz / MZ_TOLERANCE_FACTOR, scanNum);
                        }
                    } else {
                        // unexpected activation - ignore
                        System.out.printf("Unspecified activation %s in scan %d\n", activationStr, scanNum);
                    }
                }
            }
        }
        scans.reset();
        source.close();
    }

    /**
     * Detect which activation type a filter string based file acquires first. The two halves of a
     * pair are found the same way as when pairing: same precursor m/z within one MS1 cycle.
     *
     * @return true if the second activation type comes first
     */
    private static boolean detectFilterStringScanOrder(TreeMap<Integer, IScan> num2scan, ActivationTypes firstActivation, ActivationTypes secondActivation) {
        ScanOrderDetector detector = new ScanOrderDetector();
        for (final IScan scan : num2scan.values()) {
            if (detector.isDone()) {
                break;
            }
            if (scan.getMsLevel() == 1) {
                detector.newCycle();
            } else if (scan.getMsLevel() == 2) {
                String activationStr = getFilterStringActivation(scan);
                if (activationStr == null) {
                    continue;
                }
                if (activationStr.equalsIgnoreCase(firstActivation.getText())) {
                    detector.add(getRoundedPrecursorMz(scan), true);
                } else if (activationStr.equalsIgnoreCase(secondActivation.getText())) {
                    detector.add(getRoundedPrecursorMz(scan), false);
                }
            }
        }
        return detector.isReversed(firstActivation, secondActivation);
    }

    /**
     * The primary (first) activation type of a scan from its filter string, e.g. "hcd" for
     * "... @hcd30.00 ...", or null if the filter string has none. Any additional (supplemental)
     * activation is ignored.
     */
    private static String getFilterStringActivation(IScan scan) {
        String filterString = scan.getFilterString();
        if (filterString == null || !filterString.contains("@")) {
            return null;
        }
        return filterString.split("@")[1].substring(0, 3);
    }

    private static int getRoundedPrecursorMz(IScan scan) {
        return (int) Math.round(scan.getPrecursor().getMzTarget() * MZ_TOLERANCE_FACTOR);
    }

    /**
     * Pair scans in a Bruker .d (TDF) file. These record the pairing directly: all MS2 scans
     * acquired from the same precursor with different fragmentation methods share a "precursor
     * group", so the paired scan is looked up by group instead of being searched for by precursor
     * m/z. A group also spans MS1 cycles - the two halves of a pair are fragments of different MS1
     * frames - so, unlike the filter string path, nothing is reset between cycles.
     * <p>
     * The scan numbers written out are ddaPASEF precursor IDs, which is how MSFragger numbers
     * spectra read from a .d file.
     * <p>
     * Only ddaPASEF (MsMsType 8) and MSn (MsMsType 3) frames are paired. Their scans are read in one
     * pass over the TDF metadata tables, without decoding any spectra.
     *
     * @return false if pairing could not be done, in which case no .pairs file should be written
     */
    private boolean findScanPairsBruker(String spectralPath, int nThreads, ActivationTypes firstActivation, ActivationTypes secondActivation, boolean singleScanType) throws Exception {
        try (BrukerTdfFileBase bruker = new BrukerTdfFileBase(spectralPath, MS2_REPORTING.EACH_PASEF_WINDOW_AS_SEPARATE_SCAN, nThreads > 0 ? nThreads : Runtime.getRuntime().availableProcessors())) {
            if (!singleScanType && !bruker.supportsScanPairing()) {
                System.err.printf("%s does not contain paired scan information, which requires TDF schema version 5.1 or newer. Scans not paired.%n", spectralPath);
                return false;
            }

            // the bulk read below silently leaves out other MS2 frames (e.g. diaPASEF), so name the first one here
            FrameInfo firstUnsupportedFrame = null;
            for (final FrameInfo frame : bruker.readFrameInfos()) {
                if (frame.getMsLevel() == 2 && frame.getMsMsType() != BRUKER_MSMSTYPE_PASEF && frame.getMsMsType() != BRUKER_MSMSTYPE_MSN
                    && (firstUnsupportedFrame == null || frame.getFrameId() < firstUnsupportedFrame.getFrameId())) {
                    firstUnsupportedFrame = frame;
                }
            }
            if (firstUnsupportedFrame != null) {
                System.out.printf("Scan pairing only supports ddaPASEF frames. Frames like %d (MsMsType %d) were ignored\n", firstUnsupportedFrame.getFrameId(), firstUnsupportedFrame.getMsMsType());
            }

            // the MS2 scans of every ddaPASEF/MSn frame, frames in ascending id order
            final List<IScan> ms2Scans = bruker.readAllPasefMs2ScansWithoutSpectra();
            final boolean reverseOrder = !singleScanType && detectBrukerScanOrder(ms2Scans, firstActivation, secondActivation);
            final ActivationTypes actualFirstActivation = reverseOrder ? secondActivation : firstActivation;
            final ActivationTypes actualSecondActivation = reverseOrder ? firstActivation : secondActivation;

            for (final IScan scan : ms2Scans) {
                final PrecursorInfo precursor = scan.getPrecursor();
                if (precursor == null || precursor.getPrecursorId() == null) {
                    continue;
                }
                final int scanNum = precursor.getPrecursorId();

                if (singleScanType) {
                    // no pairing needed, just set this scan as its own "pair"
                    pairedScans.add(String.format("%d\t%d\n", scanNum, scanNum));
                    continue;
                }

                final Integer precursorGroup = precursor.getPrecursorGroup();
                if (precursorGroup == null) {
                    // this precursor was not acquired as part of a pair
                    continue;
                }

                if (matchesBrukerActivation(actualFirstActivation, precursor)) {
                    // first activation - record the group to look for follow-up scans
                    unpairedPrecursorMap.put(precursorGroup, scanNum);
                    multipairedPrecursorMap.put(precursorGroup, scanNum);
                } else if (matchesBrukerActivation(actualSecondActivation, precursor)) {
                    // second activation - the group points straight at the first activation scan
                    if (!tryPairScan(scanNum, precursorGroup, reverseOrder)) {
                        // unexpected second activation without first
                        System.out.printf("Unpaired precursor group %d in scan %d\n", precursorGroup, scanNum);
                    }
                } else {
                    // unexpected activation - ignore
                    System.out.printf("Unspecified activation %s in scan %d\n", brukerActivationName(precursor), scanNum);
                }
            }
        }
        return true;
    }

    /**
     * Detect which activation type a Bruker .d file acquires first. The two halves of a pair share a
     * precursor group, which spans MS1 cycles, so there is no per-cycle reset here.
     *
     * @param ms2Scans the MS2 scans in acquisition order
     * @return true if the second activation type comes first
     */
    private static boolean detectBrukerScanOrder(List<IScan> ms2Scans, ActivationTypes firstActivation, ActivationTypes secondActivation) {
        ScanOrderDetector detector = new ScanOrderDetector();
        for (final IScan scan : ms2Scans) {
            if (detector.isDone()) {
                break;
            }
            final PrecursorInfo precursor = scan.getPrecursor();
            if (precursor == null || precursor.getPrecursorId() == null || precursor.getPrecursorGroup() == null) {
                continue;
            }
            if (matchesBrukerActivation(firstActivation, precursor)) {
                detector.add(precursor.getPrecursorGroup(), true);
            } else if (matchesBrukerActivation(secondActivation, precursor)) {
                detector.add(precursor.getPrecursorGroup(), false);
            }
        }
        return detector.isReversed(firstActivation, secondActivation);
    }

    /**
     * Works out which of the two activation types is acquired first in a scan pair. Usually the
     * collisional scan (HCD/CID) comes first and the electron-based one (ETD/ECD) follows, but not
     * always, and the order can differ between the files of one analysis. Fed the scans in
     * acquisition order, each pair found counts for the activation type of its earlier scan.
     */
    static class ScanOrderDetector {
        // pairing key -> whether the earliest scan with that key so far is of the first activation type
        private final Map<Integer, Boolean> earliestIsFirstActivation = new HashMap<>();
        private int firstActivationEarlier = 0;
        private int secondActivationEarlier = 0;

        /**
         * Start a new MS1 cycle, for formats whose pairing key (precursor m/z) is only unique within one.
         */
        void newCycle() {
            earliestIsFirstActivation.clear();
        }

        void add(int pairingKey, boolean isFirstActivation) {
            Boolean earlier = earliestIsFirstActivation.get(pairingKey);
            if (earlier == null) {
                earliestIsFirstActivation.put(pairingKey, isFirstActivation);
            } else if (earlier != isFirstActivation) {
                // the other half of a pair
                earliestIsFirstActivation.remove(pairingKey);
                if (earlier) {
                    firstActivationEarlier++;
                } else {
                    secondActivationEarlier++;
                }
            }
        }

        boolean isDone() {
            return firstActivationEarlier + secondActivationEarlier >= ORDER_DETECTION_PAIRS;
        }

        /**
         * Report the detected order.
         * @return true if the second activation type came first in most pairs
         */
        boolean isReversed(ActivationTypes firstActivation, ActivationTypes secondActivation) {
            final int checked = firstActivationEarlier + secondActivationEarlier;
            if (checked == 0) {
                System.out.printf("Could not detect paired scan order: no %s and %s scans of the same precursor found. Assuming %s scans come first.%n",
                    firstActivation.getText(), secondActivation.getText(), firstActivation.getText());
                return false;
            }
            final boolean reversed = secondActivationEarlier > firstActivationEarlier;
            System.out.printf("Detected paired scan order: %s before %s (in %d of %d pairs checked)%n",
                (reversed ? secondActivation : firstActivation).getText(),
                (reversed ? firstActivation : secondActivation).getText(),
                Math.max(firstActivationEarlier, secondActivationEarlier), checked);
            return reversed;
        }
    }

    /**
     * Save the scan pair information. Should be called once we expect the paired scan to be present in
     * unpairedPrecursorMap.
     * @param scanNum scan number of the 2nd scan (to be paired)
     * @param pairingKey key the 1st scan of this pair was recorded under - rounded precursor m/z for
     *                   the filter string based formats, Bruker precursor group for .d
     * @param reverseOrder reverse the order when recording because the "child" scan actually comes 1st (e.g., ETD-HCD data)
     * @return false if no 1st scan was found for this key
     */
    private boolean tryPairScan(int scanNum, int pairingKey, boolean reverseOrder) {
        Integer firstScanNum = unpairedPrecursorMap.remove(pairingKey);
        if (firstScanNum == null) {
            // check for multi-paired scans
            firstScanNum = multipairedPrecursorMap.get(pairingKey);
        }
        if (firstScanNum == null) {
            return false;
        }
        // pair found, record first activation scan #, second activation scan #
        if (reverseOrder) {
            pairedScans.add(String.format("%d\t%d\n", scanNum, firstScanNum));
        } else {
            pairedScans.add(String.format("%d\t%d\n", firstScanNum, scanNum));
        }
        return true;
    }

    /**
     * Whether a Bruker scan was acquired with the activation type the user asked for. batmass-io
     * reports the PSI-MS name of the distinguishing fragmentation step, so supplemental collisional
     * activation does not hide the method that makes a pair a pair - an ECciD scan reads as electron
     * capture dissociation rather than as CID.
     * <p>
     * Bruker's collisional CID covers both collisional choices in the GUI, and its whole ExD family
     * (electron capture and electron activated, with or without supplemental CID) maps onto ECD, the
     * only electron-based option other than ETD.
     */
    private static boolean matchesBrukerActivation(ActivationTypes requested, PrecursorInfo precursor) {
        if (precursor.getActivationInfo() == null || precursor.getActivationInfo().getActivationMethod() == null) {
            return false;
        }
        String psiMsName = precursor.getActivationInfo().getActivationMethod().name;
        if (psiMsName == null) {
            return false;
        }
        switch (psiMsName) {
            case "collision-induced dissociation":
            case "in-source collision-induced dissociation":
                return requested == ActivationTypes.HCD || requested == ActivationTypes.CID;
            case "electron transfer dissociation":
                return requested == ActivationTypes.ETD;
            case "electron capture dissociation":
            case "electron activated dissociation":
                return requested == ActivationTypes.ECD;
            default:
                return false;
        }
    }

    /**
     * Short name of a Bruker scan's fragmentation method (e.g. "ECciD"), for reporting only.
     */
    private static String brukerActivationName(PrecursorInfo precursor) {
        if (precursor.getActivationInfo() == null || precursor.getActivationInfo().getActivationMethod() == null) {
            return "unknown";
        }
        return precursor.getActivationInfo().getActivationMethod().getShortName();
    }

    private static ActivationTypes parseActivationFilter(String input) {
        for (ActivationTypes activation : ActivationTypes.values()) {
            if (activation.getText().equalsIgnoreCase(input)) {
                return activation;
            }
        }
        System.err.printf("Activation filter string %s not recognized, pairing will not be performed\n", input);
        return null;
    }


}
