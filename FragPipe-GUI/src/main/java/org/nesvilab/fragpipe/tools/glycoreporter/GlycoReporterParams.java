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

package org.nesvilab.fragpipe.tools.glycoreporter;

import java.util.Arrays;
import java.util.List;

/**
 * Parameters for GlycoReporter, the post-quant glyco report generator. Holds the user-facing options
 * exposed on the Glyco tab's GlycoReporter panel: the analysis mode (which upstream quant tool's
 * settings to mirror), the three glyco-specific filtering controls, and a free-form advanced CLI
 * options string. The mode-specific quant parameters themselves are sourced from the corresponding
 * upstream tool (IonQuant / TMT-Integrator / FragReporter) by {@code CmdGlycoReporter}.
 */
public class GlycoReporterParams {

    /** Analysis mode; selects which upstream tool produced the quant being rolled up. */
    public enum Mode {
        /** Detect the concrete mode from whichever quant tool is enabled; resolved before the command is built. */
        AUTO("auto"),
        LFQ("lfq"),
        TMT("tmt"),
        DIA("dia");

        private final String cliValue;

        Mode(String cliValue) {
            this.cliValue = cliValue;
        }

        /** The string GlycoReporter expects for {@code --mode} (AUTO must be resolved to a concrete mode first). */
        public String cliValue() {
            return cliValue;
        }
    }

    /**
     * Resolve {@link Mode#AUTO} to a concrete mode from the enabled quant tools (TMT &gt; DIA &gt; LFQ).
     * A non-AUTO mode is returned unchanged. Falls back to LFQ when no source tool is enabled (the
     * command builder then warns that the matching tool must have been run).
     */
    public static Mode resolveAutoMode(Mode mode, boolean lfqRunning, boolean tmtRunning, boolean diaRunning) {
        if (mode != Mode.AUTO) {
            return mode;
        }
        if (tmtRunning) {
            return Mode.TMT;
        }
        if (diaRunning) {
            return Mode.DIA;
        }
        return Mode.LFQ;
    }

    /**
     * DIA-only: which DIA quantity GlycoReporter rolls up. Over DIA-NN output, crossed with the
     * FragReporter panel's cross-run-normalization setting, this picks one of DIA-NN's four quantity
     * columns ({@code Precursor.Normalised}/{@code Precursor.Quantity} for MS2, {@code Ms1.Normalised}/
     * {@code Ms1.Area} for MS1). Not passed over FragDIA output: GlycoReporter reads FragDIA's
     * {@code combined_precursor.tsv}, whatever FragDIA's intensity mode. Ignored outside DIA mode.
     */
    public enum DiaQuantChannel {
        MS2("ms2"),
        MS1("ms1");

        private final String cliValue;

        DiaQuantChannel(String cliValue) {
            this.cliValue = cliValue;
        }

        /** The string GlycoReporter expects for {@code --quant}. */
        public String cliValue() {
            return cliValue;
        }
    }

    // Localization confidence filter (--filter) dropdown options. The integer is the value passed to
    // GlycoReporter's `--filter confidence=<N>`; NONE means no --filter is emitted. O-Pair reports
    // Level 1 / 1b / 2 / 3 as increasingly less confident, so they map to distinct increasing levels.
    public static final String CONF_NONE = "None";
    public static final String CONF_LEVEL_1 = "Level 1";
    public static final String CONF_LEVEL_1B = "Level 1b";
    public static final String CONF_LEVEL_2 = "Level 2";
    public static final String CONF_LEVEL_3 = "Level 3";
    public static final List<String> CONFIDENCE_OPTIONS = Arrays.asList(
            CONF_NONE, CONF_LEVEL_1, CONF_LEVEL_1B, CONF_LEVEL_2, CONF_LEVEL_3);

    // MBG confidence filter (--mbg-filter) dropdown options. MBG reports Level 1 / 2 / 3; "Exclude All"
    // drops every MBG-inferred glycoform. NONE means no --mbg-filter is emitted.
    public static final String MBG_NONE = "None";
    public static final String MBG_LEVEL_1 = "Level 1";
    public static final String MBG_LEVEL_2 = "Level 2";
    public static final String MBG_LEVEL_3 = "Level 3";
    public static final String MBG_EXCLUDE_ALL = "Exclude All";
    public static final List<String> MBG_OPTIONS = Arrays.asList(
            MBG_NONE, MBG_LEVEL_1, MBG_LEVEL_2, MBG_LEVEL_3, MBG_EXCLUDE_ALL);

    private Mode mode = Mode.AUTO;
    private DiaQuantChannel diaQuantChannel = DiaQuantChannel.MS2;
    private double additionalGlycanQval = 0.01;
    private String confidenceFilter = CONF_NONE;
    private String mbgFilter = MBG_NONE;
    // O-glyco filters (LFQ and TMT only). Negative max138144 means disabled (option not passed).
    private double max138144 = -1.0;
    private boolean noNglycSequon = false;
    private double minLocDelta = 0.0;
    private double minCompDelta = 0.0;
    private String advancedOptions = "";

    public GlycoReporterParams() {
    }

    public Mode getMode() {
        return mode;
    }

    public void setMode(Mode mode) {
        this.mode = mode;
    }

    public DiaQuantChannel getDiaQuantChannel() {
        return diaQuantChannel;
    }

    public void setDiaQuantChannel(DiaQuantChannel diaQuantChannel) {
        this.diaQuantChannel = diaQuantChannel;
    }

    public double getAdditionalGlycanQval() {
        return additionalGlycanQval;
    }

    public void setAdditionalGlycanQval(double additionalGlycanQval) {
        this.additionalGlycanQval = additionalGlycanQval;
    }

    public String getConfidenceFilter() {
        return confidenceFilter;
    }

    public void setConfidenceFilter(String confidenceFilter) {
        this.confidenceFilter = confidenceFilter;
    }

    public String getMbgFilter() {
        return mbgFilter;
    }

    public void setMbgFilter(String mbgFilter) {
        this.mbgFilter = mbgFilter;
    }

    public double getMax138144() {
        return max138144;
    }

    public void setMax138144(double max138144) {
        this.max138144 = max138144;
    }

    public boolean isNoNglycSequon() {
        return noNglycSequon;
    }

    public void setNoNglycSequon(boolean noNglycSequon) {
        this.noNglycSequon = noNglycSequon;
    }

    public double getMinLocDelta() {
        return minLocDelta;
    }

    public void setMinLocDelta(double minLocDelta) {
        this.minLocDelta = minLocDelta;
    }

    public double getMinCompDelta() {
        return minCompDelta;
    }

    public void setMinCompDelta(double minCompDelta) {
        this.minCompDelta = minCompDelta;
    }

    public String getAdvancedOptions() {
        return advancedOptions;
    }

    public void setAdvancedOptions(String advancedOptions) {
        this.advancedOptions = advancedOptions;
    }

    /**
     * The argument for GlycoReporter's {@code --filter} option, or {@code null} when no localization
     * confidence filtering is requested (so the flag is omitted). Returns e.g. {@code "confidence=2"}.
     */
    public String confidenceFilterArg() {
        switch (confidenceFilter == null ? CONF_NONE : confidenceFilter) {
            case CONF_LEVEL_1:
                return "confidence=1";
            case CONF_LEVEL_1B:
                return "confidence=2";
            case CONF_LEVEL_2:
                return "confidence=3";
            case CONF_LEVEL_3:
                return "confidence=4";
            case CONF_NONE:
            default:
                return null;
        }
    }

    /**
     * The argument for GlycoReporter's {@code --mbg-filter} option, or {@code null} when no MBG
     * filtering is requested. Returns e.g. {@code "confidence=2"} or {@code "exclude"}.
     */
    public String mbgFilterArg() {
        switch (mbgFilter == null ? MBG_NONE : mbgFilter) {
            case MBG_LEVEL_1:
                return "confidence=1";
            case MBG_LEVEL_2:
                return "confidence=2";
            case MBG_LEVEL_3:
                return "confidence=3";
            case MBG_EXCLUDE_ALL:
                return "exclude";
            case MBG_NONE:
            default:
                return null;
        }
    }
}
