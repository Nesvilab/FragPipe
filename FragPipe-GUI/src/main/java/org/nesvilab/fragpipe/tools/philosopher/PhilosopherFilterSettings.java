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

import java.math.BigDecimal;
import java.util.Collections;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import org.nesvilab.fragpipe.cmd.CmdPhilosopherFilter;
import org.nesvilab.fragpipe.cmd.CmdPhilosopherFilter.Method;

/**
 * The settings of the FDR filter and report panel ({@link ReportPanel}) as a workflow or the UI cache holds them.
 * Settings saved before the panel had its Method and FDR rows set Philosopher's method, picked protein FDR and
 * thresholds in the Filter field's text, which the run now ignores; they load with those flags moved to the rows
 * ({@link #migrateWorkflow}). A workflow whose method is 2D loads as Sequential when its Group FDR is not None, as the
 * group FDR filters with the Sequential method only ({@link #fixGroupFdrMethod}); else at protein FDR
 * {@link CmdPhilosopherFilter#TWO_D_PROT_FDR} ({@link #fixTwoDProtFdr}). Either change is noted
 * ({@link #workflowNotes}).
 */
public final class PhilosopherFilterSettings {

  public static final String KEY_FILTER = ReportPanel.PREFIX + "filter";
  public static final String KEY_METHOD = ReportPanel.PREFIX + "filter-method";
  public static final String KEY_PICKED = ReportPanel.PREFIX + "picked-fdr";
  public static final String KEY_PROT_FDR = ReportPanel.PREFIX + "prot-fdr";
  public static final String KEY_DONT_USE_PROTXML = ReportPanel.PREFIX + "dont-use-prot-proph-file";

  /** The key of each threshold flag's value ({@link CmdPhilosopherFilter#THRESHOLD_FLAGS}), in their order. */
  static final Map<String, String> THRESHOLD_KEYS;

  static {
    final Map<String, String> keys = new LinkedHashMap<>();
    keys.put("--psm", ReportPanel.PREFIX + "psm-fdr");
    keys.put("--ion", ReportPanel.PREFIX + "ion-fdr");
    keys.put("--pep", ReportPanel.PREFIX + "pep-fdr");
    keys.put("--prot", KEY_PROT_FDR);
    THRESHOLD_KEYS = Collections.unmodifiableMap(keys);
  }

  private PhilosopherFilterSettings() {
  }

  /**
   * Moves to their own keys the method, picked protein FDR and thresholds that settings saved before the Method and FDR
   * rows set in the Filter field's text ({@link #KEY_FILTER}). Each threshold key the settings lack takes the value of
   * its flag in the text, the last if the flag is there more than once, and the flag leaves the text; a threshold the
   * text does not set stays missing, to load at its default. Settings without the method's key get one from the text:
   * Sequential with {@code --sequential}, and 2D otherwise, as Philosopher filters in 2D given a prot.xml and neither
   * flag; both flags leave the text. Settings without the picked protein FDR's key get one from the text: true with
   * {@code --picked}, which leaves the text, and false otherwise. A key the settings have keeps its value, and the text
   * keeps the flag, which the run ignores with a warning. A method in another case, such as {@code 2d} in a workflow
   * written by hand, takes the case the Method row shows. Settings without the Filter field's text are left as they
   * are.
   */
  public static void migrateWorkflow(Map<String, String> settings) {
    final Method named = Method.ofLabel(settings.get(KEY_METHOD));
    if (named != null) {
      settings.put(KEY_METHOD, named.label);
    }
    final String filter = settings.get(KEY_FILTER);
    if (filter == null) {
      return;
    }
    String text = filter;
    for (Map.Entry<String, String> e : THRESHOLD_KEYS.entrySet()) {
      if (settings.containsKey(e.getValue())) {
        continue;
      }
      final Matcher m = valuedFlag(e.getKey()).matcher(text);
      String value = null;
      while (m.find()) {
        final String v = m.group(1) != null ? m.group(1) : m.group(2);
        if (isNumber(v)) {
          value = v;
        }
      }
      if (value != null) {
        settings.put(e.getValue(), value);
      }
      text = m.replaceAll("");
    }
    if (!settings.containsKey(KEY_METHOD)) {
      final boolean sequential = isOn(text, Method.SEQUENTIAL.flag);
      settings.put(KEY_METHOD, (sequential ? Method.SEQUENTIAL : Method.TWO_D).label);
      for (Method method : Method.values()) {
        text = boolFlag(method.flag).matcher(text).replaceAll("");
      }
    }
    if (!settings.containsKey(KEY_PICKED)) {
      settings.put(KEY_PICKED, Boolean.toString(isOn(text, CmdPhilosopherFilter.PICKED_FLAG)));
      text = boolFlag(CmdPhilosopherFilter.PICKED_FLAG).matcher(text).replaceAll("");
    }
    if (!text.equals(filter)) {
      settings.put(KEY_FILTER, text.trim().replaceAll("\\s+", " "));
    }
  }

  /**
   * Sets the method of settings whose method is 2D and whose Group FDR ({@link GroupFdr#KEY}) is not None to
   * Sequential: the group FDR filters with the Sequential method only, as the panel sets it when a group FDR is chosen
   * ({@link ReportPanel}). Settings load with it ({@link org.nesvilab.fragpipe.api.FragpipeCacheUtils#migrateSettings}),
   * after {@link GroupFdr#migrateWorkflow} and {@link #migrateWorkflow}, which give settings saved before the Group FDR
   * and Method rows theirs, and before {@link #fixTwoDProtFdr}, so that they keep their protein FDR. Other settings are
   * left as they are.
   *
   * @return whether the method changed
   */
  public static boolean fixGroupFdrMethod(Map<String, String> settings) {
    if (Method.ofLabel(settings.get(KEY_METHOD)) != Method.TWO_D
        || GroupFdr.Mode.ofSaved(settings.get(GroupFdr.KEY)) == GroupFdr.Mode.NONE) {
      return false;
    }
    settings.put(KEY_METHOD, Method.SEQUENTIAL.label);
    return true;
  }

  /**
   * Sets the protein FDR of settings whose method is 2D to {@link CmdPhilosopherFilter#TWO_D_PROT_FDR}, at which the 2D
   * method filters; settings with another method, or none, are left as they are. Settings load with it, after
   * {@link #migrateWorkflow} ({@link org.nesvilab.fragpipe.api.FragpipeCacheUtils#migrateSettings}): loading sets the
   * method and the protein FDR in no set order, so the panel cannot fix the protein FDR as each is set without
   * changing that of a Sequential workflow loaded while it shows 2D. {@link #workflowNotes} reads the workflow as it is.
   */
  public static void fixTwoDProtFdr(Map<String, String> settings) {
    if (Method.ofLabel(settings.get(KEY_METHOD)) == Method.TWO_D) {
      settings.put(KEY_PROT_FDR, BigDecimal.valueOf(CmdPhilosopherFilter.TWO_D_PROT_FDR).toPlainString());
    }
  }

  /**
   * The note for a workflow, as it loads ({@link GroupFdr#migrateWorkflow}, {@link #migrateWorkflow}), whose method is
   * 2D: with a Group FDR other than None, it loads as Sequential ({@link #fixGroupFdrMethod}); else, with a protein FDR
   * other than {@link CmdPhilosopherFilter#TWO_D_PROT_FDR}, it loads and runs at that FDR instead. Empty for any other
   * workflow, and for a 2D one without a Group FDR that has "Do not use ProteinProphet file" checked, which passes no
   * protein FDR.
   */
  public static List<String> workflowNotes(Map<?, ?> workflow) {
    final Map<String, String> settings = new HashMap<>();
    workflow.forEach((k, v) -> settings.put(String.valueOf(k), v == null ? null : String.valueOf(v)));
    GroupFdr.migrateWorkflow(settings);
    migrateWorkflow(settings);
    if (fixGroupFdrMethod(settings)) {
      return Collections.singletonList("WARNING: The group FDR of 'FDR filter and report' (Validation tab) filters "
          + "with the Sequential method only. This workflow's Group FDR is '"
          + GroupFdr.Mode.ofSaved(settings.get(GroupFdr.KEY)).label + "', so its method, " + Method.TWO_D.label
          + ", loads as " + Method.SEQUENTIAL.label + ".");
    }
    final String prot = settings.get(KEY_PROT_FDR);
    if (Method.ofLabel(settings.get(KEY_METHOD)) != Method.TWO_D || prot == null || !isNumber(prot.trim())
        || Boolean.parseBoolean(settings.get(KEY_DONT_USE_PROTXML))
        || new BigDecimal(prot.trim()).compareTo(BigDecimal.valueOf(CmdPhilosopherFilter.TWO_D_PROT_FDR)) == 0) {
      return Collections.emptyList();
    }
    return Collections.singletonList("WARNING: The 2D method of 'FDR filter and report' (Validation tab) filters at "
        + "protein FDR " + CmdPhilosopherFilter.TWO_D_PROT_FDR + ". This workflow's protein FDR, " + prot.trim()
        + ", is not used.");
  }

  /**
   * {@code flag} with its value, the next word ({@code group(2)}) unless that is another flag, or after {@code =}
   * ({@code group(1)}); or alone.
   */
  private static Pattern valuedFlag(String flag) {
    return Pattern.compile("(?<!\\S)" + Pattern.quote(flag) + "(?:=(\\S*)|\\s+(?!--)(\\S+))?(?!\\S)");
  }

  /** {@code flag} alone, or with a value after {@code =} ({@code group(1)}). */
  private static Pattern boolFlag(String flag) {
    return Pattern.compile("(?<!\\S)" + Pattern.quote(flag) + "(?:=(\\S*))?(?!\\S)");
  }

  /** Whether the text has {@code flag} on: alone, or with a value Philosopher reads as true. */
  private static boolean isOn(String text, String flag) {
    final Matcher m = boolFlag(flag).matcher(text);
    boolean on = false;
    while (m.find()) {
      final String v = m.group(1);
      on = v == null || !List.of("false", "f", "0").contains(v.toLowerCase());
    }
    return on;
  }

  private static boolean isNumber(String s) {
    if (s == null || s.isEmpty()) {
      return false;
    }
    try {
      new BigDecimal(s);
      return true;
    } catch (NumberFormatException e) {
      return false;
    }
  }
}
