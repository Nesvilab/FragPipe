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

package org.nesvilab.fragpipe.tools.fragviz;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;

/**
 * How FragViz annotates each PSM's matched fragments for the Run tab's "Export matched fragments"
 * step ({@code fragviz --annotate}, run by {@link org.nesvilab.fragpipe.cmd.CmdExportMatchedFragments}):
 * the settings the annotation settings dialog edits, the workflow keys they are saved under, and
 * the FragViz options they become. This is the one place that maps them to FragViz's command line.
 *
 * <ul>
 *   <li>Not overridden (the default): no options. FragViz applies its own spectrum annotation
 *   settings to the search's ion series and fragment tolerance.</li>
 *   <li>Match MSFragger: {@code --settings msfragger}, what MSFragger itself matched (its tolerance
 *   and fragment charge rule, its spectrum filters, no neutral losses). The other settings are not
 *   passed.</li>
 *   <li>Custom: every option, so that a run applies exactly what the dialog shows. The ion series
 *   and the fragment tolerance may each stay the search's, which leaves that option out. The
 *   settings start at FragViz's own defaults, so overriding without changing anything annotates as
 *   FragViz's defaults do.</li>
 * </ul>
 */
public class FragVizAnnotateParams {

  /** The standard ion series, in the order they are offered and passed. */
  public static final List<String> ION_SERIES = List.of("a", "b", "c", "x", "y", "z");
  /** The global neutral losses, as FragViz's {@code --losses} names them (it is case-sensitive). */
  public static final List<String> LOSSES = List.of("H2O", "NH3", "H3PO4", "CO");
  /**
   * The glycopeptide backbone fragments that span the glycan, as FragViz's
   * {@code --glyco-backbone} names them: with none of the glycan left, with its core HexNAc, with
   * all of it.
   */
  public static final List<String> GLYCO_BACKBONES = List.of("bare", "hexnac", "intact");
  public static final List<String> TOLERANCE_UNITS = List.of("ppm", "Da");
  /** The fragment charge limits offered: {@code auto} (up to the precursor's charge), then fixed ones. */
  public static final List<String> MAX_CHARGES = List.of("auto", "1", "2", "3", "4", "5", "6");

  /** {@code --losses} and {@code --glyco-backbone} take these words for an empty list. */
  private static final String NO_LOSSES = "none";
  private static final String NO_GLYCO_BACKBONE = "off";

  /** The workflow keys: the Run tab saves each setting under a key of its own, as it does a control. */
  public static final String KEY_PREFIX = "tab-run.annotate.";
  public static final String KEY_OVERRIDE = KEY_PREFIX + "override";
  public static final String KEY_MATCH_MSFRAGGER = KEY_PREFIX + "match_msfragger";
  public static final String KEY_IONS_FROM_SEARCH = KEY_PREFIX + "ions_from_search";
  public static final String KEY_IONS = KEY_PREFIX + "ions";
  public static final String KEY_TOLERANCE_FROM_SEARCH = KEY_PREFIX + "tolerance_from_search";
  public static final String KEY_TOLERANCE = KEY_PREFIX + "tolerance";
  public static final String KEY_TOLERANCE_UNIT = KEY_PREFIX + "tolerance_unit";
  public static final String KEY_MAX_CHARGE = KEY_PREFIX + "max_charge";
  public static final String KEY_LOSSES = KEY_PREFIX + "losses";
  public static final String KEY_MOD_LOSSES = KEY_PREFIX + "mod_losses";
  public static final String KEY_OXONIUM = KEY_PREFIX + "oxonium";
  public static final String KEY_Y_IONS = KEY_PREFIX + "y_ions";
  public static final String KEY_GLYCO_BACKBONE = KEY_PREFIX + "glyco_backbone";
  public static final String KEY_LABILE_DIAGNOSTIC = KEY_PREFIX + "labile_diagnostic";
  public static final String KEY_LABILE_PEP_REMAINDERS = KEY_PREFIX + "labile_pep_remainders";
  public static final String KEY_LABILE_FRAG_REMAINDERS = KEY_PREFIX + "labile_frag_remainders";
  public static final String KEY_PAIRED_IONS = KEY_PREFIX + "paired_ions";
  public static final String KEY_SPECTRUM_FILTER = KEY_PREFIX + "spectrum_filter";
  /** Every key, in the order {@link #toMap()} lists them. */
  public static final List<String> KEYS = List.of(KEY_OVERRIDE, KEY_MATCH_MSFRAGGER,
      KEY_IONS_FROM_SEARCH, KEY_IONS, KEY_TOLERANCE_FROM_SEARCH, KEY_TOLERANCE, KEY_TOLERANCE_UNIT,
      KEY_MAX_CHARGE, KEY_LOSSES, KEY_MOD_LOSSES, KEY_OXONIUM, KEY_Y_IONS, KEY_GLYCO_BACKBONE,
      KEY_LABILE_DIAGNOSTIC, KEY_LABILE_PEP_REMAINDERS, KEY_LABILE_FRAG_REMAINDERS, KEY_PAIRED_IONS,
      KEY_SPECTRUM_FILTER);

  // The defaults are FragViz's own, except the ion series and the tolerance offered for when the
  // search's are not used: FragViz's default there is the search's.
  private boolean override = false;
  private boolean matchMsfragger = false;
  private boolean ionsFromSearch = true;
  private List<String> ions = List.of("b", "y");
  private boolean toleranceFromSearch = true;
  private double tolerance = 20;
  private String toleranceUnit = "ppm";
  private String maxCharge = "auto";
  private List<String> losses = List.of();
  private boolean modLosses = true;
  private boolean oxonium = true;
  private boolean yIons = true;
  private List<String> glycoBackbone = List.of("bare");
  private boolean labileDiagnostic = true;
  private boolean labilePepRemainders = true;
  private boolean labileFragRemainders = true;
  private List<String> pairedIons = List.of("c", "z");
  private boolean spectrumFilter = false;

  /** Whether the individual settings are passed: overridden, and not matching MSFragger. */
  public boolean isCustom() {
    return override && !matchMsfragger;
  }

  /**
   * FragViz's {@code --annotate} options for these settings: none for FragViz's defaults,
   * {@code --settings msfragger} to match MSFragger, else every option the settings set.
   */
  public List<String> toCliArgs() {
    final List<String> args = new ArrayList<>();
    if (!override) {
      return args;
    }
    if (matchMsfragger) {
      add(args, "--settings", "msfragger");
      return args;
    }
    if (!ionsFromSearch) {
      add(args, "--ions", String.join(",", ions));
    }
    if (!toleranceFromSearch) {
      add(args, "--tolerance", number(tolerance));
      add(args, "--tolerance-unit", toleranceUnit);
    }
    add(args, "--max-charge", maxCharge);
    add(args, "--losses", losses.isEmpty() ? NO_LOSSES : String.join(",", losses));
    add(args, "--mod-losses", onOff(modLosses));
    add(args, "--glyco-backbone", glycoBackbone.isEmpty() ? NO_GLYCO_BACKBONE : String.join(",", glycoBackbone));
    add(args, "--oxonium", onOff(oxonium));
    add(args, "--y-ions", onOff(yIons));
    add(args, "--labile-diagnostic", onOff(labileDiagnostic));
    add(args, "--labile-pep-remainders", onOff(labilePepRemainders));
    add(args, "--labile-frag-remainders", onOff(labileFragRemainders));
    add(args, "--paired-ions", String.join(",", pairedIons));
    add(args, "--spectrum-filter", spectrumFilter ? "msfragger" : "off");
    return args;
  }

  /**
   * What FragViz would refuse in the settings a run passes, one line each; empty when it would
   * refuse nothing. An empty list that is not passed is no problem.
   */
  public List<String> check() {
    final List<String> problems = new ArrayList<>();
    if (!isCustom()) {
      return problems;
    }
    if (!ionsFromSearch && ions.isEmpty()) {
      problems.add("No ion series is selected: select at least one, or use the search's.");
    }
    if (pairedIons.isEmpty()) {
      problems.add("No ion series is selected for paired scans: select at least one.");
    }
    return problems;
  }

  /** What a run annotates with: a line, and for custom settings FragViz's options, three to a line. */
  public String describe() {
    if (!override) {
      return "FragViz's default annotation settings";
    }
    if (matchMsfragger) {
      return "Match MSFragger's annotations (--settings msfragger)";
    }
    final List<String> args = toCliArgs();
    final StringBuilder sb = new StringBuilder("Custom annotation settings:");
    for (int i = 0; i < args.size(); i += 2) {
      sb.append(i % 6 == 0 ? "\n" : " ").append(args.get(i)).append(' ').append(args.get(i + 1));
    }
    return sb.toString();
  }

  /** The settings as the workflow keys hold them, in the order of {@link #KEYS}. */
  public Map<String, String> toMap() {
    final Map<String, String> m = new LinkedHashMap<>();
    m.put(KEY_OVERRIDE, Boolean.toString(override));
    m.put(KEY_MATCH_MSFRAGGER, Boolean.toString(matchMsfragger));
    m.put(KEY_IONS_FROM_SEARCH, Boolean.toString(ionsFromSearch));
    m.put(KEY_IONS, String.join(",", ions));
    m.put(KEY_TOLERANCE_FROM_SEARCH, Boolean.toString(toleranceFromSearch));
    m.put(KEY_TOLERANCE, number(tolerance));
    m.put(KEY_TOLERANCE_UNIT, toleranceUnit);
    m.put(KEY_MAX_CHARGE, maxCharge);
    m.put(KEY_LOSSES, losses.isEmpty() ? NO_LOSSES : String.join(",", losses));
    m.put(KEY_MOD_LOSSES, Boolean.toString(modLosses));
    m.put(KEY_OXONIUM, Boolean.toString(oxonium));
    m.put(KEY_Y_IONS, Boolean.toString(yIons));
    m.put(KEY_GLYCO_BACKBONE, glycoBackbone.isEmpty() ? NO_GLYCO_BACKBONE : String.join(",", glycoBackbone));
    m.put(KEY_LABILE_DIAGNOSTIC, Boolean.toString(labileDiagnostic));
    m.put(KEY_LABILE_PEP_REMAINDERS, Boolean.toString(labilePepRemainders));
    m.put(KEY_LABILE_FRAG_REMAINDERS, Boolean.toString(labileFragRemainders));
    m.put(KEY_PAIRED_IONS, String.join(",", pairedIons));
    m.put(KEY_SPECTRUM_FILTER, Boolean.toString(spectrumFilter));
    return m;
  }

  /**
   * The settings {@code values} holds under {@link #KEYS}. A key it lacks keeps its default, as a
   * workflow saved before the key existed loads. So does a value that cannot be read (a workflow
   * edited by hand), and {@code unreadable} gets a line naming it.
   */
  public static FragVizAnnotateParams fromMap(Map<String, String> values, List<String> unreadable) {
    final FragVizAnnotateParams p = new FragVizAnnotateParams();
    final ValueReader r = new ValueReader(values, unreadable);
    p.override = r.bool(KEY_OVERRIDE, p.override);
    p.matchMsfragger = r.bool(KEY_MATCH_MSFRAGGER, p.matchMsfragger);
    p.ionsFromSearch = r.bool(KEY_IONS_FROM_SEARCH, p.ionsFromSearch);
    p.ions = r.list(KEY_IONS, ION_SERIES, null, p.ions);
    p.toleranceFromSearch = r.bool(KEY_TOLERANCE_FROM_SEARCH, p.toleranceFromSearch);
    p.tolerance = r.positive(KEY_TOLERANCE, p.tolerance);
    p.toleranceUnit = r.choice(KEY_TOLERANCE_UNIT, TOLERANCE_UNITS, p.toleranceUnit);
    p.maxCharge = r.choice(KEY_MAX_CHARGE, MAX_CHARGES, p.maxCharge);
    p.losses = r.list(KEY_LOSSES, LOSSES, NO_LOSSES, p.losses);
    p.modLosses = r.bool(KEY_MOD_LOSSES, p.modLosses);
    p.oxonium = r.bool(KEY_OXONIUM, p.oxonium);
    p.yIons = r.bool(KEY_Y_IONS, p.yIons);
    p.glycoBackbone = r.list(KEY_GLYCO_BACKBONE, GLYCO_BACKBONES, NO_GLYCO_BACKBONE, p.glycoBackbone);
    p.labileDiagnostic = r.bool(KEY_LABILE_DIAGNOSTIC, p.labileDiagnostic);
    p.labilePepRemainders = r.bool(KEY_LABILE_PEP_REMAINDERS, p.labilePepRemainders);
    p.labileFragRemainders = r.bool(KEY_LABILE_FRAG_REMAINDERS, p.labileFragRemainders);
    p.pairedIons = r.list(KEY_PAIRED_IONS, ION_SERIES, null, p.pairedIons);
    p.spectrumFilter = r.bool(KEY_SPECTRUM_FILTER, p.spectrumFilter);
    return p;
  }

  /** Reads the saved values: case does not matter, and a list may come in any order. */
  private static final class ValueReader {

    private final Map<String, String> values;
    private final List<String> unreadable;

    ValueReader(Map<String, String> values, List<String> unreadable) {
      this.values = values;
      this.unreadable = unreadable;
    }

    boolean bool(String key, boolean dflt) {
      final String v = value(key);
      if (v == null) {
        return dflt;
      }
      if ("true".equalsIgnoreCase(v) || "false".equalsIgnoreCase(v)) {
        return Boolean.parseBoolean(v);
      }
      return unreadable(key, v, "true or false", dflt);
    }

    double positive(String key, double dflt) {
      final String v = value(key);
      if (v == null) {
        return dflt;
      }
      try {
        final double d = Double.parseDouble(v);
        if (Double.isFinite(d) && d > 0) {
          return d;
        }
      } catch (NumberFormatException ignored) {
        // reported below
      }
      return unreadable(key, v, "a positive number", dflt);
    }

    String choice(String key, List<String> choices, String dflt) {
      final String v = value(key);
      if (v == null) {
        return dflt;
      }
      final String c = canonical(v, choices);
      return c != null ? c : unreadable(key, v, "one of " + String.join(", ", choices), dflt);
    }

    /** Any of {@code choices}; {@code none} (where the list has a word for nothing) is the empty list. */
    List<String> list(String key, List<String> choices, String none, List<String> dflt) {
      final String v = value(key);
      if (v == null) {
        return dflt;
      }
      if (none != null && none.equalsIgnoreCase(v)) {
        return List.of();
      }
      final List<String> picked = new ArrayList<>();
      for (String token : v.split("[,;/\\s]+")) {
        if (token.isEmpty()) {
          continue;
        }
        final String c = canonical(token, choices);
        if (c == null) {
          return unreadable(key, v, (none == null ? "" : none + " or ") + "any of " + String.join(", ", choices), dflt);
        }
        picked.add(c);
      }
      return inOrder(picked, choices);
    }

    private String value(String key) {
      final String v = values.get(key);
      return v == null ? null : v.trim();
    }

    private <T> T unreadable(String key, String v, String expected, T dflt) {
      unreadable.add(String.format(Locale.ROOT, "%s=%s (expected %s)", key, v, expected));
      return dflt;
    }
  }

  private static String canonical(String name, List<String> choices) {
    for (String c : choices) {
      if (c.equalsIgnoreCase(name)) {
        return c;
      }
    }
    return null;
  }

  /** The {@code choices} that {@code picked} names, in their order, each once. */
  private static List<String> inOrder(Collection<String> picked, List<String> choices) {
    final List<String> ordered = new ArrayList<>();
    for (String c : choices) {
      if (picked.contains(c)) {
        ordered.add(c);
      }
    }
    return Collections.unmodifiableList(ordered);
  }

  /** {@code names} as a list of {@code choices}; throws on a name that is none of them. */
  private static List<String> checkedList(Collection<String> names, List<String> choices, String what) {
    for (String n : names) {
      if (!choices.contains(n)) {
        throw new IllegalArgumentException(String.format(Locale.ROOT, "Not %s: %s (expected any of %s)",
            what, n, String.join(", ", choices)));
      }
    }
    return inOrder(names, choices);
  }

  private static String checkedChoice(String name, List<String> choices, String what) {
    if (!choices.contains(name)) {
      throw new IllegalArgumentException(String.format(Locale.ROOT, "Not %s: %s (expected one of %s)",
          what, name, String.join(", ", choices)));
    }
    return name;
  }

  /** A number as FragViz and a workflow file read it: no exponent, no trailing zeros, no locale. */
  static String number(double d) {
    return BigDecimal.valueOf(d).stripTrailingZeros().toPlainString();
  }

  private static String onOff(boolean on) {
    return on ? "on" : "off";
  }

  private static void add(List<String> args, String flag, String value) {
    args.add(flag);
    args.add(value);
  }

  public boolean isOverride() {
    return override;
  }

  public void setOverride(boolean override) {
    this.override = override;
  }

  public boolean isMatchMsfragger() {
    return matchMsfragger;
  }

  public void setMatchMsfragger(boolean matchMsfragger) {
    this.matchMsfragger = matchMsfragger;
  }

  public boolean isIonsFromSearch() {
    return ionsFromSearch;
  }

  public void setIonsFromSearch(boolean ionsFromSearch) {
    this.ionsFromSearch = ionsFromSearch;
  }

  /** The ion series passed when the search's are not used, in {@link #ION_SERIES} order. */
  public List<String> getIons() {
    return ions;
  }

  public void setIons(Collection<String> ions) {
    this.ions = checkedList(ions, ION_SERIES, "an ion series");
  }

  public boolean isToleranceFromSearch() {
    return toleranceFromSearch;
  }

  public void setToleranceFromSearch(boolean toleranceFromSearch) {
    this.toleranceFromSearch = toleranceFromSearch;
  }

  public double getTolerance() {
    return tolerance;
  }

  public void setTolerance(double tolerance) {
    if (!Double.isFinite(tolerance) || tolerance <= 0) {
      throw new IllegalArgumentException("The fragment tolerance must be a positive number: " + tolerance);
    }
    this.tolerance = tolerance;
  }

  /** {@code ppm} or {@code Da}. */
  public String getToleranceUnit() {
    return toleranceUnit;
  }

  public void setToleranceUnit(String toleranceUnit) {
    this.toleranceUnit = checkedChoice(toleranceUnit, TOLERANCE_UNITS, "a tolerance unit");
  }

  /** One of {@link #MAX_CHARGES}. */
  public String getMaxCharge() {
    return maxCharge;
  }

  public void setMaxCharge(String maxCharge) {
    this.maxCharge = checkedChoice(maxCharge, MAX_CHARGES, "a fragment charge limit");
  }

  /** The global neutral losses, in {@link #LOSSES} order; empty for none. */
  public List<String> getLosses() {
    return losses;
  }

  public void setLosses(Collection<String> losses) {
    this.losses = checkedList(losses, LOSSES, "a neutral loss");
  }

  public boolean isModLosses() {
    return modLosses;
  }

  public void setModLosses(boolean modLosses) {
    this.modLosses = modLosses;
  }

  public boolean isOxonium() {
    return oxonium;
  }

  public void setOxonium(boolean oxonium) {
    this.oxonium = oxonium;
  }

  public boolean isYIons() {
    return yIons;
  }

  public void setYIons(boolean yIons) {
    this.yIons = yIons;
  }

  /** In {@link #GLYCO_BACKBONES} order; empty for none. */
  public List<String> getGlycoBackbone() {
    return glycoBackbone;
  }

  public void setGlycoBackbone(Collection<String> glycoBackbone) {
    this.glycoBackbone = checkedList(glycoBackbone, GLYCO_BACKBONES, "a glycopeptide backbone fragment");
  }

  public boolean isLabileDiagnostic() {
    return labileDiagnostic;
  }

  public void setLabileDiagnostic(boolean labileDiagnostic) {
    this.labileDiagnostic = labileDiagnostic;
  }

  public boolean isLabilePepRemainders() {
    return labilePepRemainders;
  }

  public void setLabilePepRemainders(boolean labilePepRemainders) {
    this.labilePepRemainders = labilePepRemainders;
  }

  public boolean isLabileFragRemainders() {
    return labileFragRemainders;
  }

  public void setLabileFragRemainders(boolean labileFragRemainders) {
    this.labileFragRemainders = labileFragRemainders;
  }

  /** The ion series annotated in a PSM's paired scan, in {@link #ION_SERIES} order. */
  public List<String> getPairedIons() {
    return pairedIons;
  }

  public void setPairedIons(Collection<String> pairedIons) {
    this.pairedIons = checkedList(pairedIons, ION_SERIES, "an ion series");
  }

  /** Whether MSFragger's spectrum filters apply to DDA spectra. */
  public boolean isSpectrumFilter() {
    return spectrumFilter;
  }

  public void setSpectrumFilter(boolean spectrumFilter) {
    this.spectrumFilter = spectrumFilter;
  }

  /** Equal when every setting is: when they save the same values. */
  @Override
  public boolean equals(Object o) {
    return o instanceof FragVizAnnotateParams && toMap().equals(((FragVizAnnotateParams) o).toMap());
  }

  @Override
  public int hashCode() {
    return toMap().hashCode();
  }

  @Override
  public String toString() {
    return toMap().toString();
  }
}
