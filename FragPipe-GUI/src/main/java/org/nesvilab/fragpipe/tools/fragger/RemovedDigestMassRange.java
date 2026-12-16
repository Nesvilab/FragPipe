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

package org.nesvilab.fragpipe.tools.fragger;

import java.text.DecimalFormat;
import java.util.Collections;
import java.util.List;
import java.util.Map;

/**
 * The peptide mass range of the MSFragger tab ({@code digest_mass_range}), which MSFragger no longer has: its peptide
 * index is limited by peptide length only, and the precursor m/z range ({@code precursor_mz_range}) limits what it
 * searches. Its keys ({@link #KEYS}) are dropped from the UI cache when it loads, and a workflow that sets a range other
 * than {@link #LO}-{@link #HI} Da, which most workflows had, is warned of ({@link #workflowNotes}).
 */
public final class RemovedDigestMassRange {

  /** The workflow keys of the low and high end of the range. */
  public static final List<String> KEYS = List.of("msfragger.misc.fragger.digest-mass-lo",
      "msfragger.misc.fragger.digest-mass-hi");
  /** The range most workflows had, and the MSFragger tab's templates: no warning for it. */
  static final double LO = 500;
  static final double HI = 5000;

  private RemovedDigestMassRange() {
  }

  /**
   * The warning for a workflow whose peptide mass range is other than {@link #LO}-{@link #HI} Da; an end the workflow
   * leaves out counts as that end. Empty for a workflow without the keys, or with that range.
   */
  public static List<String> workflowNotes(Map<?, ?> workflow) {
    final Object lo = workflow.get(KEYS.get(0));
    final Object hi = workflow.get(KEYS.get(1));
    if (lo == null && hi == null || is(lo, LO) && is(hi, HI)) {
      return Collections.emptyList();
    }
    final DecimalFormat df = new DecimalFormat("0.###");
    final String range = (lo == null ? df.format(LO) : lo.toString().trim()) + "-"
        + (hi == null ? df.format(HI) : hi.toString().trim());
    return Collections.singletonList("WARNING: MSFragger no longer limits peptides by mass. This workflow's peptide mass "
        + "range, " + range + " Da (" + String.join(", ", KEYS) + "), is ignored: peptides are limited by length only, "
        + "and the precursor m/z range on the MSFragger tab limits the precursors searched.");
  }

  /** Whether {@code value} is missing, which counts as {@code expected}, or is that number. */
  private static boolean is(Object value, double expected) {
    if (value == null) {
      return true;
    }
    try {
      return Double.parseDouble(value.toString().trim()) == expected;
    } catch (NumberFormatException e) {
      return false;
    }
  }
}
