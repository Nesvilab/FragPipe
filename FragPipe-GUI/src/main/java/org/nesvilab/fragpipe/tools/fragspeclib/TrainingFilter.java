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

package org.nesvilab.fragpipe.tools.fragspeclib;

import java.util.List;
import org.nesvilab.fragpipe.tools.diann.LocalizedPeptide;

/**
 * The precursors of FragSpecLib's {@code library.parquet} that transfer learning leaves out when it
 * fine-tunes on a library: the in-source fragments, flagged in {@value #IS_IN_SOURCE_FRAGMENT},
 * always, and the precursors whose sites, in {@value #LOCALIZATION}, are not all localized at or
 * above the Transfer Learning panel's "Min site localization probability". FragCast applies the rule
 * itself to any library it fine-tunes on, on this computer, leaving the in-source fragments out
 * without being told and told the site probability through MSBooster ({@code --min-site-prob}), once
 * FragPipe has counted with it what is left of this run's empirical spectral library to train on;
 * for a prediction server, FragPipe applies it to the library it uploads from this run's
 * ({@link LibraryToTsv}). At 0 only the in-source fragments are left out.
 *
 * <p>A {@value #LOCALIZATION} cell is empty when the precursor carries no modification PTMProphet-rs
 * localized, and otherwise holds one {@code <column>=<string>} entry per localization column of
 * psm.tsv whose modification it carries, joined by {@code ;}: the best PTMProphet-rs localization
 * string of its PSMs, or nothing after the {@code =} when none of them has one, which counts as
 * probability 0. An entry passes when every one of its k heaviest positions is at or above the
 * threshold ({@link LocalizedPeptide#allSitesLocalized}).
 *
 * <p>Transfer learning leaves out the decoys as well: the precursors every protein of which starts
 * with FragPipe's decoy tag ({@link #isDecoy}). FragCast leaves them out of whatever library it
 * fine-tunes on ({@code --decoy-prefix}, told through MSBooster), and FragPipe out of the library it
 * uploads to a prediction server from this run's.
 *
 * @param minSiteProb the site probability every localized site has to reach, in [0, 1]
 */
public record TrainingFilter(double minSiteProb) {

  /** The column of {@code library.parquet} that is 1 for a precursor built from in-source fragments. */
  public static final String IS_IN_SOURCE_FRAGMENT = "IsInSourceFragment";
  /**
   * The column of {@code library.parquet} with the best localization of each PTMProphet-rs
   * localization column whose modification a precursor carries.
   */
  public static final String LOCALIZATION = "Localization";
  /** {@link LibraryToTsv}'s option, and FragCast's, for {@link #minSiteProb}. */
  public static final String OPTION_MIN_SITE_PROB = "--min-site-prob";
  /** {@link LibraryToTsv}'s option, and FragCast's, for the decoy tag {@link #isDecoy} reads. */
  public static final String OPTION_DECOY_PREFIX = "--decoy-prefix";

  /** The Transfer Learning panel's "Min site localization probability" by default. */
  public static final double DEFAULT_MIN_SITE_PROB = 0.9;
  /** The filter with {@link #DEFAULT_MIN_SITE_PROB}. */
  public static final TrainingFilter DEFAULT = new TrainingFilter(DEFAULT_MIN_SITE_PROB);

  public TrainingFilter {
    if (!(minSiteProb >= 0 && minSiteProb <= 1)) {
      throw new IllegalArgumentException("the minimum site probability has to be within [0, 1], not " + minSiteProb);
    }
  }

  /**
   * Whether a precursor with this {@value #IS_IN_SOURCE_FRAGMENT} value is left out as an in-source
   * fragment, as every one is.
   */
  public static boolean skipsInSourceFragment(int isInSourceFragment) {
    return isInSourceFragment == 1;
  }

  /**
   * Whether a precursor with this {@code ProteinId} cell is a decoy, which transfer learning leaves
   * out: every one of its {@code ;}-separated proteins, each trimmed of
   * whitespace ({@link #trimWhiteSpace}), starts with {@code decoyTag}, so a peptide shared with a
   * target protein is a target. A cell with no protein is not a decoy, and an empty tag makes none.
   * FragCast's rule, which it applies with {@code --decoy-prefix}.
   */
  public static boolean isDecoy(String proteinId, String decoyTag) {
    if (proteinId == null || decoyTag == null || decoyTag.isEmpty()) {
      return false;
    }
    boolean any = false;
    for (String protein : proteinId.split(";")) {
      final String p = trimWhiteSpace(protein);
      if (p.isEmpty()) {
        continue;
      }
      any = true;
      if (!p.startsWith(decoyTag)) {
        return false;
      }
    }
    return any;
  }

  /**
   * {@code s} without its leading and trailing Unicode White_Space, which is what FragCast's Rust
   * {@code str::trim} removes: the space separators, the line and paragraph separators, tab to
   * carriage return, and next line (U+0085). {@link String#trim} would remove the other control
   * characters too, and no space but U+0020.
   */
  static String trimWhiteSpace(String s) {
    int begin = 0;
    int end = s.length();
    while (begin < end && isWhiteSpace(s.charAt(begin))) {
      ++begin;
    }
    while (end > begin && isWhiteSpace(s.charAt(end - 1))) {
      --end;
    }
    return s.substring(begin, end);
  }

  private static boolean isWhiteSpace(char c) {
    return Character.isSpaceChar(c) || (c >= '\t' && c <= '\r') || c == '\u0085';
  }

  /**
   * Whether a precursor with this {@value #LOCALIZATION} cell is left out as unlocalized: one of its
   * entries fails {@link #minSiteProb}. An empty cell has nothing to localize, an empty entry is
   * passed over, and an entry without {@code =} has no string, which fails as an empty string does.
   * A string with no probability in it, or whose probabilities sum to less than one half, has no
   * position to test (k is 0) and passes, here as in FragCast; only a string that makes
   * {@link LocalizedPeptide} throw, as one with a probability that is not a number, fails. At 0
   * nothing fails.
   */
  public boolean skipsUnlocalized(String localization) {
    if (minSiteProb <= 0 || localization == null) {
      return false;
    }
    for (String entry : localization.split(";")) {
      final String e = entry.trim();
      if (e.isEmpty()) {
        continue;
      }
      final int eq = e.indexOf('=');
      final String string = eq < 0 ? "" : e.substring(eq + 1).trim();
      if (string.isEmpty()) {
        return true;
      }
      try {
        if (!LocalizedPeptide.allSitesLocalized(string, (float) minSiteProb)) {
          return true;
        }
      } catch (RuntimeException ex) {
        return true;
      }
    }
    return false;
  }

  /**
   * {@link LibraryToTsv}'s arguments for this filter: the site probability, none at 0. The in-source
   * fragments it leaves out without being told.
   */
  public List<String> args() {
    return minSiteProb > 0 ? List.of(OPTION_MIN_SITE_PROB, String.valueOf(minSiteProb)) : List.of();
  }
}
