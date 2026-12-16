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

import java.math.BigDecimal;
import java.util.Arrays;
import java.util.List;
import java.util.Objects;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import org.nesvilab.fragpipe.cmd.CmdPhilosopherFilter;
import org.nesvilab.fragpipe.cmd.CmdPhilosopherFilter.Method;
import org.nesvilab.fragpipe.cmd.CmdPhilosopherFilter.Thresholds;
import org.nesvilab.fragpipe.tools.percolator.PercolatorPanel;

/**
 * The presets of the Validation tab's Preset row: how much the validation tools filter, for a kind of analysis. A
 * preset sets only the settings that decide that ({@link Settings}): the four FDR thresholds of FDR filter and report
 * and its "Do not use ProteinProphet file", and the minimum probabilities of PeptideProphet ({@code --minprob} in its
 * command line options), Percolator (Min probability) and ProteinProphet ({@code --minprob} in its command line
 * options). No filtering also sets the method of FDR filter and report to Sequential: 2D filters at protein FDR
 * {@link CmdPhilosopherFilter#TWO_D_PROT_FDR} whatever the FDR row says, so it could not turn the protein FDR off. The
 * other presets leave the method as it is. The rest stays as the user has it: the validator picked, the other options,
 * the Run check boxes.
 *
 * <p>No filtering sets each minimum probability to 0, so that the validators drop no PSM and ProteinProphet no peptide.
 * The other presets set back to its default only a minimum probability that is 0: PeptideProphet's and
 * ProteinProphet's {@code --minprob} is taken out, for Philosopher's 0.05, and Percolator's goes to
 * {@link PercolatorPanel#DEFAULT_MIN_PROB}. Any other value stays, as the ProteinProphet {@code --minprob 0.5} of the
 * TMT workflows and the Percolator 0.7 of the DIA library workflows do. ProteinProphet's {@code --accuracy} counts as
 * {@code --minprob 0}.
 *
 * <p>{@code --pepProb} and {@code --protProb} of philosopher filter are left as they are: they filter nothing in the
 * filter FragPipe runs. Philosopher 5.2 passes the peptide FDR where {@code --pepProb} belongs, and uses both only
 * without {@code --razor}, which FragPipe always passes with the prot.xml (and without it there is no protein list).
 */
enum ValidationPreset {

  DEFAULT("Default (whole proteome)", new Thresholds(0.01, 0.01, 0.01, 0.01), null, false, false,
      "1% FDR at the PSM, ion, peptide and protein level, with ProteinProphet's protein inference."),
  NO_FILTERING("No filtering", new Thresholds(1, 1, 1, 1), Method.SEQUENTIAL, false, true,
      "Every PSM reported: the FDR filters off (1), the method Sequential, as 2D filters proteins at 1% FDR whatever "
          + "the protein FDR, and the minimum probabilities of PeptideProphet, Percolator and ProteinProphet at 0."),
  PURIFIED_PROTEIN("Purified protein", new Thresholds(0.01, 0.01, 0.01, 1), null, true, false,
      "1% FDR at the PSM, ion and peptide level, but no protein FDR and no ProteinProphet protein list "
          + "('Do not use ProteinProphet file' checked).");

  /**
   * The settings a preset sets: the four FDR thresholds of FDR filter and report, its method, its "Do not use
   * ProteinProphet file" ({@code noProtXml}), PeptideProphet's command line options ({@code pepProphOpts}),
   * Percolator's Min probability and ProteinProphet's command line options ({@code protProphOpts}).
   */
  record Settings(Thresholds fdr, Method method, boolean noProtXml, String pepProphOpts, double percolatorMinProb,
                  String protProphOpts) {
  }

  /** {@code --minprob} and its value in PeptideProphet's or ProteinProphet's command line options: a value, not a flag. */
  private static final Pattern MIN_PROB = Pattern.compile("(?:^|\\s+)--minprob(?:=|\\s+)(?!--)(\\S+)");
  /** ProteinProphet's {@code --accuracy}, which Philosopher calls "equivalent to --minprob 0". */
  private static final Pattern ACCURACY = Pattern.compile("(?:^|\\s+)--accuracy(?=\\s|$)");

  /** The name in the Preset combo box. */
  final String label;
  final Thresholds fdr;
  /** The method of FDR filter and report this preset sets; null to leave it as it is. */
  final Method method;
  final boolean noProtXml;
  /** Whether the minimum probabilities are 0, rather than back to the default where they are 0. */
  final boolean noMinProb;
  /** What the preset sets, for the combo box's tooltip. */
  final String description;

  ValidationPreset(String label, Thresholds fdr, Method method, boolean noProtXml, boolean noMinProb,
      String description) {
    this.label = label;
    this.fdr = fdr;
    this.method = method;
    this.noProtXml = noProtXml;
    this.noMinProb = noMinProb;
    this.description = description;
  }

  /** The names of the presets, in the order the combo box lists them. */
  static List<String> labels() {
    return Arrays.stream(values()).map(p -> p.label).collect(Collectors.toList());
  }

  /** The preset named {@code label}, or null for none. */
  static ValidationPreset ofLabel(String label) {
    return Arrays.stream(values()).filter(p -> p.label.equals(label)).findFirst().orElse(null);
  }

  /** The first preset that {@code s} is, the one whose {@link #applyTo} leaves {@code s} as it is; null for none. */
  static ValidationPreset matching(Settings s) {
    return Arrays.stream(values()).filter(p -> p.applyTo(s).equals(s)).findFirst().orElse(null);
  }

  /** {@code s} with this preset's settings. */
  Settings applyTo(Settings s) {
    final Method m = method == null ? s.method() : method;
    if (noMinProb) {
      return new Settings(fdr, m, noProtXml, withMinProb(s.pepProphOpts(), 0.0), 0,
          withMinProb(s.protProphOpts(), 0.0));
    }
    return new Settings(fdr, m, noProtXml, withoutZeroMinProb(s.pepProphOpts()),
        s.percolatorMinProb() == 0 ? PercolatorPanel.DEFAULT_MIN_PROB : s.percolatorMinProb(),
        withoutZeroMinProb(s.protProphOpts()));
  }

  /**
   * The value of the last {@code --minprob} in the command line options {@code opts}, the one Philosopher takes; 0 for
   * {@code --accuracy} without a {@code --minprob}; null when they have neither, and NaN for a value that is not a
   * number.
   */
  static Double minProb(String opts) {
    final Matcher m = MIN_PROB.matcher(opts);
    Double value = null;
    while (m.find()) {
      try {
        value = Double.parseDouble(m.group(1));
      } catch (NumberFormatException e) {
        value = Double.NaN;
      }
    }
    if (value == null && ACCURACY.matcher(opts).find()) {
      return 0.0;
    }
    return value;
  }

  /**
   * The command line options {@code opts} with {@code --minprob} at {@code value}, or without it for null: as they are
   * when it is already there, else every {@code --minprob} and {@code --accuracy} taken out and, for a value,
   * {@code --minprob <value>} put at the end. The other options stay as they are written.
   */
  static String withMinProb(String opts, Double value) {
    if (Objects.equals(minProb(opts), value)) {
      return opts;
    }
    final String rest = ACCURACY.matcher(MIN_PROB.matcher(opts).replaceAll("")).replaceAll("").trim();
    if (value == null) {
      return rest;
    }
    // 0 as "0", 0.5 as "0.5", in any locale
    return (rest.isEmpty() ? "" : rest + " ") + "--minprob "
        + BigDecimal.valueOf(value).stripTrailingZeros().toPlainString();
  }

  /** The command line options {@code opts} without {@code --minprob} if it is 0, else as they are. */
  private static String withoutZeroMinProb(String opts) {
    final Double minProb = minProb(opts);
    return minProb != null && minProb == 0 ? withMinProb(opts, null) : opts;
  }
}
