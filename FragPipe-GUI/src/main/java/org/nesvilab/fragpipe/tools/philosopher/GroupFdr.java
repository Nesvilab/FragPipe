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

package org.nesvilab.fragpipe.tools.philosopher;

import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import org.nesvilab.utils.StringUtils;

/**
 * The group FDR of philosopher filter, the Group FDR row of the FDR filter and report panel (Validation tab): none, or
 * the FDR estimated separately for each group of PSMs, grouped by their number of enzymatic termini, by the protein
 * evidence (PE) of their proteins in the FASTA file, or by their modifications: unmodified, with Common modifications
 * only, and with any other (Rare) modification. Philosopher finds the groups itself ({@code --group ntt}, {@code pe} or
 * {@code mods}). MSFragger used to put the first two in the pepXML ({@code group_variable} on the MSFragger tab, read
 * by the Filter field's boolean {@code --group}); workflows and UI caches that grouped so, or by the Filter field's
 * {@code --mods}, load with this row set to match ({@link #migrateWorkflow}). The group FDR filters with the
 * Sequential method only, so any mode but {@link Mode#NONE} sets the panel's method to Sequential
 * ({@link PhilosopherFilterSettings#fixGroupFdrMethod}).
 */
public final class GroupFdr {

  /** The choices of the Group FDR combo box: its item texts, and the values workflows save (ui.translations). */
  public enum Mode {
    NONE("None", "none"),
    ENZYMATIC_TERMINI("Number of enzymatic termini", "ntt"),
    PROTEIN_EVIDENCE("Protein evidence from FASTA file", "pe"),
    MODIFICATIONS("Modifications", "mods");

    /** The combo box's item text. */
    public final String label;
    /**
     * The value workflows and the UI cache save, which is also the variable {@code philosopher filter --group} takes
     * (none for {@link #NONE}).
     */
    public final String value;

    Mode(String label, String value) {
      this.label = label;
      this.value = value;
    }

    /** The mode of a combo box item text; {@link #NONE} for any other text. */
    public static Mode ofLabel(String label) {
      for (Mode m : values()) {
        if (m.label.equals(label)) {
          return m;
        }
      }
      return NONE;
    }

    /**
     * The mode a workflow or the UI cache saves as {@code saved}, read as loading reads it (ui.translations): its
     * value in any case, or its label; {@link #NONE} for any other text, and for null.
     */
    public static Mode ofSaved(String saved) {
      for (Mode m : values()) {
        if (m.label.equals(saved) || m.value.equalsIgnoreCase(saved)) {
          return m;
        }
      }
      return NONE;
    }

    /** The combo box's item texts, in order. */
    public static List<String> labels() {
      final List<String> labels = new ArrayList<>();
      for (Mode m : values()) {
        labels.add(m.label);
      }
      return labels;
    }
  }

  /** The combo box's name, under {@link ReportPanel#PREFIX}. */
  public static final String NAME = "group-fdr";
  /** The name of the field that holds the Common modifications, under {@link ReportPanel#PREFIX}. */
  public static final String NAME_COMMON_MODS = "group-fdr-common-mods";
  /** The workflow key of the combo box. */
  public static final String KEY = ReportPanel.PREFIX + NAME;
  /** The workflow key of the Common modifications, as Philosopher reads them ({@code S:79.9663,n:42.0106}). */
  public static final String KEY_COMMON_MODS = ReportPanel.PREFIX + NAME_COMMON_MODS;
  /** The workflow key of the Filter field, whose {@code --group} and {@code --mods} the row replaces. */
  static final String KEY_FILTER = ReportPanel.PREFIX + "filter";
  /**
   * The workflow key of the MSFragger tab's Group variable, which is gone: 0 none, 1 the number of enzymatic termini,
   * 2 the protein evidence. Dropped when a workflow or the UI cache loads, after {@link #migrateWorkflow}.
   */
  public static final String OLD_MSFRAGGER_KEY = "msfragger.group_variable";

  /** philosopher filter's flag of the group FDR, followed by what it groups the PSMs by: ntt, pe or mods. */
  public static final String FLAG_GROUP = "--group";
  /** philosopher filter's flag of the Common modifications {@code --group mods} counts, followed by them. */
  public static final String FLAG_MODS = "--mods";
  /** The flags of the Filter field the row sets, which a Filter field's copy gives way to while the row is not None. */
  public static final List<String> FLAGS = List.of(FLAG_GROUP, FLAG_MODS);
  /**
   * philosopher filter's flag of the group FDR by delta mass, which Philosopher 5.2 dropped along with the boolean
   * {@code --group}: it now stops at it. Taken out of the Filter field when settings load ({@link #migrateWorkflow}).
   */
  public static final String FLAG_DELTA = "--delta";

  /** The Group FDR row: the mode and the Common modifications, which only {@link Mode#MODIFICATIONS} uses. */
  public record Setting(Mode mode, String commonMods) {

    public Setting {
      mode = mode == null ? Mode.NONE : mode;
      commonMods = commonMods == null ? "" : commonMods.trim();
    }

    /** No group FDR. */
    public static final Setting NONE = new Setting(Mode.NONE, "");
  }

  private GroupFdr() {
  }

  /**
   * The flags philosopher filter gets for {@code setting}: none for {@link Mode#NONE}; else {@code --group} with the
   * variable Philosopher groups the PSMs by ({@link Mode#value}), and for {@link Mode#MODIFICATIONS} the Common
   * modifications after {@code --mods}, unless there are none (every modified PSM is then Rare).
   */
  public static List<String> filterArgs(Setting setting) {
    if (setting.mode() == Mode.NONE) {
      return List.of();
    }
    final List<String> args = new ArrayList<>(List.of(FLAG_GROUP, setting.mode().value));
    if (setting.mode() == Mode.MODIFICATIONS && !setting.commonMods().isEmpty()) {
      args.add(FLAG_MODS);
      args.add(setting.commonMods());
    }
    return Collections.unmodifiableList(args);
  }

  /**
   * The console warning when {@code setting} groups by the protein evidence while MSFragger runs without reporting
   * alternative proteins: Philosopher takes the lowest PE= of a peptide's protein and the alternative proteins the
   * pepXML lists, so each PSM is then grouped by the PE of one protein. MSFragger used to report them whenever it
   * grouped by protein evidence. Null when there is nothing to warn of, or MSFragger does not run (the pepXML files
   * are then from an earlier run).
   */
  public static String alternativeProteinsWarning(Setting setting, boolean msfraggerRuns,
      boolean reportsAlternativeProteins) {
    if (setting.mode() != Mode.PROTEIN_EVIDENCE || !msfraggerRuns || reportsAlternativeProteins) {
      return null;
    }
    return "WARNING: Group FDR is 'Protein evidence from FASTA file' (Validation tab), but Report alternative proteins "
        + "is unchecked on the MSFragger tab: each PSM is grouped by the protein evidence of one of its peptide's "
        + "proteins, not the lowest of them all.";
  }

  /**
   * Gives settings saved before the Group FDR row the row they ran with, and drops the MSFragger tab's Group variable
   * ({@link #OLD_MSFRAGGER_KEY}). Settings with the row's key are left as they are. Without it, the Filter field's
   * {@code --group} with Group variable 1 or 2 becomes {@link Mode#ENZYMATIC_TERMINI} or
   * {@link Mode#PROTEIN_EVIDENCE}; else its {@code --mods} becomes {@link Mode#MODIFICATIONS} with those Common
   * modifications. Either flag goes from the Filter field. A {@code --group} with Group variable 0 grouped nothing, as
   * MSFragger gave every PSM one group, and goes too. Settings with neither flag nor the Group variable say nothing
   * about the row, and leave it as it is. With the row's key or without, {@link #FLAG_DELTA} goes from the Filter
   * field.
   *
   * @return whether the row's keys or the Filter field changed
   */
  public static boolean migrateWorkflow(Map<String, String> settings) {
    final String groupVariable = settings.remove(OLD_MSFRAGGER_KEY);
    final boolean dropped = dropDelta(settings);
    if (settings.containsKey(KEY)) {
      return dropped;
    }
    final String filter = settings.get(KEY_FILTER);
    final List<String> tokens = StringUtils.isNullOrWhitespace(filter)
        ? new ArrayList<>() : new ArrayList<>(StringUtils.splitCommandLine(filter));
    final boolean group = tokens.contains(FLAG_GROUP);
    final String mods = valueOf(tokens, FLAG_MODS);
    final String gv = groupVariable == null ? "" : groupVariable.trim();
    Mode mode = Mode.NONE;
    String commonMods = "";
    if (group && (gv.equals("1") || gv.equals("2"))) {
      mode = gv.equals("1") ? Mode.ENZYMATIC_TERMINI : Mode.PROTEIN_EVIDENCE;
      tokens.remove(FLAG_GROUP);
    } else if (mods != null && !mods.isEmpty()) {
      mode = Mode.MODIFICATIONS;
      commonMods = mods;
      removeFlag(tokens, FLAG_MODS);
      tokens.remove(FLAG_GROUP);
    } else if (group) {
      tokens.remove(FLAG_GROUP);
    } else if (groupVariable == null) {
      return dropped;
    }
    settings.put(KEY, mode.value);
    settings.put(KEY_COMMON_MODS, commonMods);
    if (filter != null) {
      settings.put(KEY_FILTER, String.join(" ", tokens));
    }
    return true;
  }

  /** Takes {@link #FLAG_DELTA} out of the Filter field of {@code settings}; whether it was there. */
  private static boolean dropDelta(Map<String, String> settings) {
    final String filter = settings.get(KEY_FILTER);
    if (StringUtils.isNullOrWhitespace(filter)) {
      return false;
    }
    final List<String> tokens = new ArrayList<>(StringUtils.splitCommandLine(filter));
    if (!tokens.removeIf(FLAG_DELTA::equals)) {
      return false;
    }
    settings.put(KEY_FILTER, String.join(" ", tokens));
    return true;
  }

  /**
   * {@link #migrateWorkflow} for the UI cache, which keeps a key until it is removed: the Group variable goes from it
   * too.
   */
  public static void migrateCache(Properties cache) {
    final Map<String, String> settings = new HashMap<>();
    cache.forEach((k, v) -> settings.put(k.toString(), v.toString()));
    if (migrateWorkflow(settings)) {
      for (String key : List.of(KEY, KEY_COMMON_MODS, KEY_FILTER)) {
        if (settings.containsKey(key)) {
          cache.setProperty(key, settings.get(key));
        }
      }
    }
    cache.remove(OLD_MSFRAGGER_KEY);
  }

  /**
   * The value of {@code flag} in {@code tokens}: the token after it, unless that is another flag, or the text after
   * {@code flag=}; empty for the flag without a value, null for no flag.
   */
  static String valueOf(List<String> tokens, String flag) {
    for (int i = 0; i < tokens.size(); i++) {
      final String t = tokens.get(i);
      if (t.equals(flag)) {
        return i + 1 < tokens.size() && !tokens.get(i + 1).startsWith("--") ? tokens.get(i + 1) : "";
      }
      if (t.startsWith(flag + "=")) {
        return t.substring(flag.length() + 1);
      }
    }
    return null;
  }

  /** Removes {@code flag} and its value from {@code tokens}, as {@link #valueOf} reads them. */
  static void removeFlag(List<String> tokens, String flag) {
    for (int i = 0; i < tokens.size(); i++) {
      final String t = tokens.get(i);
      if (t.equals(flag)) {
        tokens.remove(i);
        if (i < tokens.size() && !tokens.get(i).startsWith("--")) {
          tokens.remove(i);
        }
        return;
      }
      if (t.startsWith(flag + "=")) {
        tokens.remove(i);
        return;
      }
    }
  }
}
