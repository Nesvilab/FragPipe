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

import java.util.Arrays;
import java.util.List;

/**
 * Parameters for FPOP-Reporter, the post-quant extent-of-modification (EOM) report generator. Holds
 * the user-facing options exposed on the Special Reports tab's FPOP-Reporter panel, and maps the dropdown
 * labels to the strings the tool's command line expects. The paths FPOP-Reporter also needs (result
 * folder, FragDIA precursor table, FASTA, output directory) are not user options — {@code CmdFpopReporter} derives
 * them from the run.
 */
public class FpopReporterParams {

  /** Analysis mode; selects which upstream quant tool produced the data being rolled up. */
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

    /** The string FPOP-Reporter expects for {@code --mode} (AUTO must be resolved to a concrete mode first). */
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

  // --fpop-mods presets. FPOP-Reporter bundles the two labelling chemistries and takes them by name,
  // so the common cases need no mass list at all; CUSTOM hands over whatever the user typed instead.
  public static final String MODS_HYDROXYL = "Hydroxyl radical (OH)";
  public static final String MODS_TFM = "Trifluoromethyl (TFM)";
  public static final String MODS_HYDROXYL_AND_TFM = "Hydroxyl radical + TFM";
  public static final String MODS_CUSTOM = "Custom";
  public static final List<String> MODS_OPTIONS = Arrays.asList(
      MODS_HYDROXYL, MODS_TFM, MODS_HYDROXYL_AND_TFM, MODS_CUSTOM);

  // --charge-states dropdown options.
  public static final String CHARGE_SUM = "Sum all charge states";
  public static final String CHARGE_TOP = "Most intense charge state only";
  public static final List<String> CHARGE_OPTIONS = Arrays.asList(CHARGE_SUM, CHARGE_TOP);

  // --report-metric dropdown options.
  public static final String METRIC_EOM = "Extent of modification (EOM)";
  public static final String METRIC_UNMODIFIED = "Proportion unmodified (1 - EOM)";
  public static final List<String> METRIC_OPTIONS = Arrays.asList(METRIC_EOM, METRIC_UNMODIFIED);

  // --site-prob-runs dropdown options. FRACTION defers to the accompanying fraction spinner.
  public static final String RUNS_ANY = "Any run (best)";
  public static final String RUNS_ALL = "All runs";
  public static final String RUNS_PER_RUN = "Per-run";
  public static final String RUNS_FRACTION = "Fraction of runs";
  public static final List<String> RUNS_OPTIONS = Arrays.asList(
      RUNS_ANY, RUNS_ALL, RUNS_PER_RUN, RUNS_FRACTION);

  // --unlocalized-mods dropdown options.
  public static final String UNLOCALIZED_INCLUDE = "Include";
  public static final String UNLOCALIZED_EXCLUDE = "Exclude";
  public static final List<String> UNLOCALIZED_OPTIONS = Arrays.asList(
      UNLOCALIZED_INCLUDE, UNLOCALIZED_EXCLUDE);

  private Mode mode = Mode.AUTO;

  // Which modifications count as FPOP labels.
  private String modsPreset = MODS_HYDROXYL;
  private String customMods = "";

  // Options shared by every mode.
  private int topN = 0;
  private String chargeStates = CHARGE_SUM;
  private String reportMetric = METRIC_EOM;

  // TMT only.
  private double minProbability = 0;
  private double minPurity = 0;
  private double minChannelIntensity = 0;

  // Site localization filtering (all modes). minSiteProb <= 0 turns the whole filter off.
  private double minSiteProb = 0;
  private String siteProbRuns = RUNS_ANY;
  private double siteProbRunsFraction = 0.5;
  private String unlocalizedMods = UNLOCALIZED_INCLUDE;

  // Background subtraction (all modes).
  private String sampleLabel = "";
  private String backgroundLabel = "";
  private String backgroundMods = "";

  private String advancedOptions = "";

  public FpopReporterParams() {
  }

  public Mode getMode() {
    return mode;
  }

  public void setMode(Mode mode) {
    this.mode = mode;
  }

  public String getModsPreset() {
    return modsPreset;
  }

  public void setModsPreset(String modsPreset) {
    this.modsPreset = modsPreset;
  }

  public String getCustomMods() {
    return customMods;
  }

  public void setCustomMods(String customMods) {
    this.customMods = customMods;
  }

  public int getTopN() {
    return topN;
  }

  public void setTopN(int topN) {
    this.topN = topN;
  }

  public String getChargeStates() {
    return chargeStates;
  }

  public void setChargeStates(String chargeStates) {
    this.chargeStates = chargeStates;
  }

  public String getReportMetric() {
    return reportMetric;
  }

  public void setReportMetric(String reportMetric) {
    this.reportMetric = reportMetric;
  }

  public double getMinProbability() {
    return minProbability;
  }

  public void setMinProbability(double minProbability) {
    this.minProbability = minProbability;
  }

  public double getMinPurity() {
    return minPurity;
  }

  public void setMinPurity(double minPurity) {
    this.minPurity = minPurity;
  }

  public double getMinChannelIntensity() {
    return minChannelIntensity;
  }

  public void setMinChannelIntensity(double minChannelIntensity) {
    this.minChannelIntensity = minChannelIntensity;
  }

  public double getMinSiteProb() {
    return minSiteProb;
  }

  public void setMinSiteProb(double minSiteProb) {
    this.minSiteProb = minSiteProb;
  }

  public String getSiteProbRuns() {
    return siteProbRuns;
  }

  public void setSiteProbRuns(String siteProbRuns) {
    this.siteProbRuns = siteProbRuns;
  }

  public double getSiteProbRunsFraction() {
    return siteProbRunsFraction;
  }

  public void setSiteProbRunsFraction(double siteProbRunsFraction) {
    this.siteProbRunsFraction = siteProbRunsFraction;
  }

  public String getUnlocalizedMods() {
    return unlocalizedMods;
  }

  public void setUnlocalizedMods(String unlocalizedMods) {
    this.unlocalizedMods = unlocalizedMods;
  }

  public String getSampleLabel() {
    return sampleLabel;
  }

  public void setSampleLabel(String sampleLabel) {
    this.sampleLabel = sampleLabel;
  }

  public String getBackgroundLabel() {
    return backgroundLabel;
  }

  public void setBackgroundLabel(String backgroundLabel) {
    this.backgroundLabel = backgroundLabel;
  }

  public String getBackgroundMods() {
    return backgroundMods;
  }

  public void setBackgroundMods(String backgroundMods) {
    this.backgroundMods = backgroundMods;
  }

  public String getAdvancedOptions() {
    return advancedOptions;
  }

  public void setAdvancedOptions(String advancedOptions) {
    this.advancedOptions = advancedOptions;
  }

  /**
   * The argument for {@code --fpop-mods}: a bundled chemistry name for the presets, or the custom
   * string verbatim. Several chemistries are separated by {@code ;} and each gets its own block of
   * report columns. Returns null when Custom is selected but nothing was typed, which is an error the
   * command builder reports rather than letting FPOP-Reporter fail on a missing required option.
   */
  public String fpopModsArg() {
    switch (modsPreset == null ? MODS_HYDROXYL : modsPreset) {
      case MODS_TFM:
        return "trifluoromethyl";
      case MODS_HYDROXYL_AND_TFM:
        return "hydroxyl-radical;trifluoromethyl";
      case MODS_CUSTOM:
        return customMods == null || customMods.trim().isEmpty() ? null : customMods.trim();
      case MODS_HYDROXYL:
      default:
        return "hydroxyl-radical";
    }
  }

  /** The argument for {@code --charge-states}: {@code sum} or {@code top}. */
  public String chargeStatesArg() {
    return CHARGE_TOP.equals(chargeStates) ? "top" : "sum";
  }

  /** The argument for {@code --report-metric}: {@code eom} or {@code unmodified}. */
  public String reportMetricArg() {
    return METRIC_UNMODIFIED.equals(reportMetric) ? "unmodified" : "eom";
  }

  /**
   * The argument for {@code --site-prob-runs}: {@code any}, {@code all}, {@code per-run}, or the
   * fraction spinner's value. Only meaningful alongside a positive {@code --min-site-prob};
   * FPOP-Reporter rejects it otherwise, so the command builder omits it when the filter is off.
   */
  public String siteProbRunsArg() {
    switch (siteProbRuns == null ? RUNS_ANY : siteProbRuns) {
      case RUNS_ALL:
        return "all";
      case RUNS_PER_RUN:
        return "per-run";
      case RUNS_FRACTION:
        return String.valueOf(siteProbRunsFraction);
      case RUNS_ANY:
      default:
        return "any";
    }
  }

  /** The argument for {@code --unlocalized-mods}: {@code include} or {@code exclude}. */
  public String unlocalizedModsArg() {
    return UNLOCALIZED_EXCLUDE.equals(unlocalizedMods) ? "exclude" : "include";
  }

  /** True when a positive site-localization threshold was set, so the site table is filtered. */
  public boolean isSiteLocalizationFiltering() {
    return minSiteProb > 0;
  }

  /**
   * True when both background labels were given, so pooled Sample / Background / Subtracted columns
   * are added. FPOP-Reporter requires both or neither, so one alone is an error the command builder
   * reports.
   */
  public boolean hasBackgroundSubtraction() {
    return isNotBlank(sampleLabel) && isNotBlank(backgroundLabel);
  }

  /** True when exactly one of the two background labels was given — the case FPOP-Reporter rejects. */
  public boolean hasPartialBackgroundSubtraction() {
    return isNotBlank(sampleLabel) != isNotBlank(backgroundLabel);
  }

  private static boolean isNotBlank(String s) {
    return s != null && !s.trim().isEmpty();
  }
}
