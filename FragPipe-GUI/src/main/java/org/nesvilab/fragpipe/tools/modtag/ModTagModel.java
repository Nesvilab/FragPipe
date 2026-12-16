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

package org.nesvilab.fragpipe.tools.modtag;

import java.util.ArrayList;
import java.util.Collections;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.function.Function;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import org.nesvilab.fragpipe.tools.fragger.Mod;
import org.nesvilab.fragpipe.tools.modtag.ModTagRow.Kind;
import org.nesvilab.fragpipe.tools.modtag.ModTagTool.Syntax;
import org.nesvilab.fragpipe.tools.ptmprophetrs.PtmModsUtils;

/**
 * The rows of the mod tag editor and the tag they make, in the syntax of one tool ({@link ModTagTool}).
 * <p>The rows are the modifications PTMProphet-rs is given by default ({@link PtmModsUtils#entries}): the MSFragger
 * tab's enabled variable modifications and mass offsets, a mass offset merged into a variable modification of its
 * mass. {@link #read} ticks the rows a tag already names, and keeps each part of the tag that names none of them as a
 * row of its own, written back as it was; {@link #value} writes the ticked rows in the tool's syntax:
 * <ul>
 *   <li>PTMProphet-rs: {@code STY:79.96633,n:42.0106}, the mass as MSFragger's table holds it;</li>
 *   <li>FragDIA: {@code STY:79.96633}, residues only;</li>
 *   <li>FragReporter: the name of the PTMProphet-rs localization column of the modification's mass, as FragReporter
 *   finds a tag's column in psm.tsv by its residues and mass;</li>
 *   <li>TMT-Integrator: {@code S(79.9663),T(79.9663)}, one per residue, with the mass of a fixed modification on the
 *   residue added, as psm.tsv reports it; {@code none} for an empty tag.</li>
 *   <li>Philosopher's Common modifications of the modification group FDR: {@code S:79.9663,T:79.9663,n:42.0106}, one
 *   per site, termini included, the mass with 4 decimals. A modification can be in it on some of its sites only, the
 *   others Rare ({@link #setIncludedSites}).</li>
 * </ul>
 */
public final class ModTagModel {

  /** How far a tag's mass may be from a modification's to name it, in Da: FragDIA's and TMT-Integrator's tolerance. */
  public static final double TOLERANCE = 0.01;
  /** Every residue, as PTMProphet-rs is given an offset allowed anywhere. */
  static final String ALL_RESIDUES = "ACDEFGHIKLMNPQRSTVWY";
  /** One {@code <sites>:<mass>} entry. */
  private static final Pattern ITEM = Pattern.compile(
      "([A-Za-z]+)\\s*:\\s*([+-]?(?:\\d+(?:\\.\\d*)?|\\.\\d+)(?:[eE][+-]?\\d+)?)");
  /** One TMT-Integrator entry, {@code <residue>(<mass>)}. */
  private static final Pattern TMT_ITEM = Pattern.compile("([A-Za-z])\\s*\\(\\s*([+-]?\\d+(?:\\.\\d*)?)\\s*\\)");

  private final ModTagTool tool;
  private final List<ModTagRow> rows = new ArrayList<>();
  private final Map<Character, Double> fixedMasses;

  private ModTagModel(ModTagTool tool, Map<Character, Double> fixedMasses) {
    this.tool = tool;
    this.fixedMasses = fixedMasses == null ? Collections.emptyMap() : new LinkedHashMap<>(fixedMasses);
  }

  /**
   * The rows for these modifications, none of them in the tag yet.
   *
   * @param entries the modifications as PTMProphet-rs is given them by default ({@link PtmModsUtils#entries})
   * @param fixedMasses the mass of the fixed modification on each residue that has one, which TMT-Integrator's tags
   *     add ({@link #fixedMassesByResidue}); may be empty
   * @param ptmColumns the localization columns PTMProphet-rs writes, which FragReporter's tags name
   *     ({@code CmdPtmProphetRs.localizationColumns}); may be empty, for the columns of the default command line
   * @param names a modification's likely name, or null or empty for none; null for no names
   */
  public static ModTagModel of(ModTagTool tool, List<PtmModsUtils.Entry> entries, Map<Character, Double> fixedMasses,
      List<String> ptmColumns, Function<PtmModsUtils.Entry, String> names) {
    final ModTagModel m = new ModTagModel(tool, fixedMasses);
    for (PtmModsUtils.Entry e : entries) {
      final Kind kind = e.variableSites() != null
          ? (e.offsetSites() != null ? Kind.VARIABLE_AND_OFFSET : Kind.VARIABLE) : Kind.OFFSET;
      final String fixedTag = tool.syntax == Syntax.FRAGREPORTER ? columnTag(e, entries, ptmColumns) : null;
      final String defaultSites;
      switch (tool.syntax) {
        case PTMPROPHET:
        case PHILOSOPHER:
          defaultSites = e.sites();
          break;
        case FRAGREPORTER:
          defaultSites = fixedTag.substring(0, fixedTag.indexOf(':'));
          break;
        default:
          defaultSites = upperLetters(e.sites());
      }
      final String name = names == null ? null : names.apply(e);
      m.rows.add(new ModTagRow(kind, (double) e.mass(), String.valueOf(e.mass()), msfraggerSites(e), e.sites(), name,
          defaultSites, fixedTag, null));
    }
    return m;
  }

  /**
   * The mass of the fixed modification on each residue that has one, from the MSFragger tab's fixed modifications
   * (sites such as {@code C (cysteine)}; the terminal ones are left out).
   */
  public static Map<Character, Double> fixedMassesByResidue(List<Mod> fixedMods) {
    final Map<Character, Double> fixed = new LinkedHashMap<>();
    for (Mod m : fixedMods) {
      final String s = m.sites == null ? "" : m.sites.trim();
      if (m.isEnabled && m.massDelta != 0 && !s.isEmpty() && s.charAt(0) >= 'A' && s.charAt(0) <= 'Z'
          && (s.length() == 1 || Character.isWhitespace(s.charAt(1)))) {
        fixed.merge(s.charAt(0), (double) m.massDelta, Double::sum);
      }
    }
    return fixed;
  }

  public ModTagTool tool() {
    return tool;
  }

  public List<ModTagRow> rows() {
    return Collections.unmodifiableList(rows);
  }

  /** The mass of the fixed modification on a residue, 0 if none. */
  public double fixedMass(char residue) {
    return fixedMasses.getOrDefault(residue, 0.0);
  }

  /** The residues that have a fixed modification, with its mass. */
  public Map<Character, Double> fixedMasses() {
    return Collections.unmodifiableMap(fixedMasses);
  }

  /**
   * Whether a row can be in this tool's tag: it has a site the syntax allows (a residue, or for PTMProphet-rs a
   * terminus). A row from the field always can.
   */
  public boolean isUsable(ModTagRow row) {
    if (!row.isFromMsfragger()) {
      return true;
    }
    switch (tool.syntax) {
      case PTMPROPHET:
      case PHILOSOPHER:
        return !row.sites.isEmpty();
      case FRAGREPORTER:
        return hasResidue(row.defaultSites);
      default:
        return hasResidue(row.sites);
    }
  }

  /** Why a row cannot be in the tag, or null if it can. */
  public String whyNotUsable(ModTagRow row) {
    if (isUsable(row)) {
      return null;
    }
    if (tool.syntax == Syntax.PTMPROPHET) {
      return "It has no sites: type the sites in Tag sites.";
    }
    if (tool.syntax == Syntax.PHILOSOPHER) {
      return "It has no residue or peptide terminus for Philosopher to match.";
    }
    if (!row.sitesChanged() && hasTerminus(row.ptmSites)) {
      return tool.toolName + "'s mod tags name residues, never a terminus, and this modification is on a terminus "
          + "only.";
    }
    return tool.sitesEditable() ? "It has no residues: type them in Tag sites." : "It has no residues.";
  }

  /** Put a row in the tag or take it out; a row that cannot be in the tag stays out. */
  public void setIncluded(ModTagRow row, boolean included) {
    row.included = included && isUsable(row);
  }

  /**
   * Set the sites a row puts in the tag, as typed: the characters this syntax does not take are dropped and returned.
   * A row left with no site it can be in the tag on is taken out of the tag.
   *
   * @return the characters dropped, empty if none
   */
  public String setSites(ModTagRow row, String typed) {
    if (!row.isFromMsfragger() || !tool.sitesEditable()) {
      return "";
    }
    final Sites s = normalizeSites(typed, tool.allowsTermini());
    row.sites = s.sites;
    if (!isUsable(row)) {
      row.included = false;
    }
    return s.dropped;
  }

  /** Put back the sites a row starts with. */
  public void resetSites(ModTagRow row) {
    row.sites = row.defaultSites;
  }

  /**
   * The sites a row is in the tag on: its sites while it is in, none while it is out. Philosopher's list
   * ({@link Syntax#PHILOSOPHER}) can name a modification on some of its sites, which are Common, and leave out the
   * others, which are Rare ({@link #excludedSites}).
   */
  public String includedSites(ModTagRow row) {
    return row.included ? row.sites : "";
  }

  /** The sites a row starts with that it is not in the tag on, in their order. */
  public String excludedSites(ModTagRow row) {
    return minusSites(row.defaultSites, includedSites(row));
  }

  /**
   * Put a row in the tag on {@code sites} only: those of the sites it starts with, in their order. With none of them,
   * the row goes out of the tag, its sites back to the ones it starts with. A row from the field goes in or out whole,
   * with any site or none, and a row that cannot be in the tag stays out. The mod tag editor's Tag sites can add a
   * site; this cannot.
   */
  public void setIncludedSites(ModTagRow row, String sites) {
    final String s = sites == null ? "" : sites;
    if (!row.isFromMsfragger()) {
      row.included = !s.isEmpty();
      return;
    }
    final StringBuilder in = new StringBuilder();
    for (char c : row.defaultSites.toCharArray()) {
      if (s.indexOf(c) >= 0) {
        in.append(c);
      }
    }
    if (in.length() == 0) {
      row.included = false;
      row.sites = row.defaultSites;
      return;
    }
    row.sites = in.toString();
    row.included = isUsable(row);
    if (!row.included) {
      row.sites = row.defaultSites;
    }
  }

  /** The sites of {@code sites} that are not in {@code minus}, in their order. */
  public static String minusSites(String sites, String minus) {
    final StringBuilder sb = new StringBuilder();
    for (char c : sites.toCharArray()) {
      if (minus.indexOf(c) < 0) {
        sb.append(c);
      }
    }
    return sb.toString();
  }

  /** The tags a row adds, empty if it cannot be in the tag. */
  public List<String> tags(ModTagRow row) {
    if (!row.isFromMsfragger()) {
      return List.of(row.text);
    }
    if (!isUsable(row)) {
      return List.of();
    }
    switch (tool.syntax) {
      case FRAGREPORTER:
        return List.of(row.fixedTag);
      case TMT:
        final List<String> tags = new ArrayList<>();
        for (char c : row.sites.toCharArray()) {
          tags.add(c + "(" + String.format(Locale.ROOT, "%.4f", row.mass + fixedMass(c)) + ")");
        }
        return tags;
      case PHILOSOPHER:
        final List<String> sites = new ArrayList<>();
        for (char c : row.sites.toCharArray()) {
          sites.add(c + ":" + philosopherMass(row.mass));
        }
        return sites;
      default:
        return List.of(row.sites + ":" + row.massText);
    }
  }

  /** What a row adds to the tag, as the tag writes it. */
  public String tagText(ModTagRow row) {
    return String.join(",", tags(row));
  }

  /** The tag of the rows that are in it, each part once, in the rows' order; {@code none} or empty for none. */
  public String value() {
    final Set<String> tags = new LinkedHashSet<>();
    for (ModTagRow row : rows) {
      if (row.included) {
        tags.addAll(tags(row));
      }
    }
    return tags.isEmpty() ? tool.emptyValue() : String.join(",", tags);
  }

  /** How many rows are in the tag. */
  public int includedCount() {
    return (int) rows.stream().filter(r -> r.included).count();
  }

  /**
   * Tick the rows a tag names and keep the rest of it: every row goes out of the tag with its default sites, then each
   * part of the tag is matched to the closest row of the MSFragger tab within {@link #TOLERANCE} that is on one of its
   * sites, which goes into the tag with the part's sites (for TMT-Integrator, the row's mass plus the fixed mass on the
   * part's residue; for FragReporter, every row of the column goes in). A part no row matches is kept as a row of its
   * own ({@link Kind#FIELD}), in the tag, written back as it was.
   */
  public void read(String value) {
    rows.removeIf(r -> !r.isFromMsfragger());
    for (ModTagRow r : rows) {
      r.included = false;
      r.sites = r.defaultSites;
    }
    final String v = value == null ? "" : value.trim();
    if (v.isEmpty() || v.equalsIgnoreCase("none")) {
      return;
    }
    final Set<ModTagRow> matched = new HashSet<>();
    final Map<ModTagRow, LinkedHashSet<Character>> tmtResidues = new LinkedHashMap<>();
    final Map<ModTagRow, StringBuilder> philosopherSites = new LinkedHashMap<>();
    final Set<String> fieldTags = new LinkedHashSet<>();
    for (String part : v.split(",")) {
      final String item = part.trim();
      if (item.isEmpty() || item.equalsIgnoreCase("none")) {
        continue;
      }
      final boolean read = tool.syntax == Syntax.TMT
          ? readTmt(item, tmtResidues)
          : tool.syntax == Syntax.PHILOSOPHER ? readPhilosopher(item, philosopherSites) : readItem(item, matched);
      if (!read && fieldTags.add(item)) {
        rows.add(fieldRow(item));
      }
    }
    philosopherSites.forEach((row, sites) -> setIncludedSites(row, sites.toString()));
    tmtResidues.forEach((row, residues) -> {
      final StringBuilder sb = new StringBuilder();
      for (char c : row.defaultSites.toCharArray()) {
        if (residues.contains(c)) {
          sb.append(c);
        }
      }
      residues.stream().filter(c -> row.defaultSites.indexOf(c) < 0).forEach(sb::append);
      row.sites = sb.toString();
      row.included = true;
    });
  }

  /** Read a {@code <sites>:<mass>} part into the row it names, if any. */
  private boolean readItem(String item, Set<ModTagRow> matched) {
    final Matcher m = ITEM.matcher(item);
    if (!m.matches()) {
      return false;
    }
    final String residues = m.group(1);
    final double mass;
    try {
      mass = Double.parseDouble(m.group(2));
    } catch (NumberFormatException e) {
      return false;
    }
    // FragReporter's tag is a column's, which several rows can share, and which a part can name twice
    final ModTagRow row = closest(mass, residues, r -> 0.0,
        tool.syntax == Syntax.FRAGREPORTER ? Collections.emptySet() : matched);
    if (row == null) {
      return false;
    }
    if (tool.syntax == Syntax.FRAGREPORTER) {
      // every row with this column is in the tag: the tag is the column's
      for (ModTagRow r : rows) {
        if (r.isFromMsfragger() && r.fixedTag.equals(row.fixedTag) && isUsable(r)) {
          r.included = true;
          matched.add(r);
        }
      }
      return row.included;
    }
    final Sites s = normalizeSites(residues, tool.allowsTermini());
    final String before = row.sites;
    row.sites = s.sites;
    if (!isUsable(row)) {
      row.sites = before;
      return false;
    }
    row.included = true;
    matched.add(row);
    return true;
  }

  /** Read a TMT-Integrator part, {@code <residue>(<mass>)}, into the row it names, if any. */
  private boolean readTmt(String item, Map<ModTagRow, LinkedHashSet<Character>> tmtResidues) {
    final Matcher m = TMT_ITEM.matcher(item);
    if (!m.matches()) {
      return false;
    }
    final char residue = Character.toUpperCase(m.group(1).charAt(0));
    final double mass;
    try {
      mass = Double.parseDouble(m.group(2));
    } catch (NumberFormatException e) {
      return false;
    }
    final ModTagRow row = closest(mass, String.valueOf(residue), r -> fixedMass(residue), Collections.emptySet());
    if (row == null) {
      return false;
    }
    tmtResidues.computeIfAbsent(row, k -> new LinkedHashSet<>()).add(residue);
    return true;
  }

  /**
   * Read a Philosopher part, {@code <site>:<mass>} (or several sites before one mass), into the rows it names: each
   * site goes to the closest row on it within {@link #TOLERANCE}, which goes into the list on the sites the list names
   * it on ({@code sites}, set once every part is read), and leaves the others Rare. A part with a site no row matches
   * names none.
   */
  private boolean readPhilosopher(String item, Map<ModTagRow, StringBuilder> sites) {
    final Matcher m = ITEM.matcher(item);
    if (!m.matches()) {
      return false;
    }
    final double mass;
    try {
      mass = Double.parseDouble(m.group(2));
    } catch (NumberFormatException e) {
      return false;
    }
    final String itemSites = normalizeSites(m.group(1), true).sites();
    final Map<ModTagRow, StringBuilder> named = new LinkedHashMap<>();
    for (char site : itemSites.toCharArray()) {
      // the site exactly: n is the N-terminus, never asparagine
      ModTagRow best = null;
      double bestDelta = Double.MAX_VALUE;
      for (ModTagRow r : rows) {
        if (!r.isFromMsfragger() || r.mass == null || r.sites.indexOf(site) < 0) {
          continue;
        }
        final double delta = Math.abs(r.mass - mass);
        if (delta <= TOLERANCE + 1e-9 && delta < bestDelta) {
          best = r;
          bestDelta = delta;
        }
      }
      if (best == null) {
        return false;
      }
      named.computeIfAbsent(best, k -> new StringBuilder()).append(site);
    }
    named.forEach((r, s) -> sites.computeIfAbsent(r, k -> new StringBuilder()).append(s));
    return !named.isEmpty();
  }

  /** A mass as Philosopher's list writes it: 4 decimals, as philosopher filter writes a modification's mass. */
  public static String philosopherMass(double mass) {
    return String.format(Locale.ROOT, "%.4f", mass);
  }

  /**
   * The row of the MSFragger tab whose mass, plus {@code addedMass}, is within {@link #TOLERANCE} of {@code mass},
   * and whose sites share a site with {@code residues}: the closest; null if none. A tag on residues the modification
   * is not on names another modification, which the MSFragger tab does not have.
   */
  private ModTagRow closest(double mass, String residues, Function<ModTagRow, Double> addedMass,
      Set<ModTagRow> taken) {
    ModTagRow best = null;
    double bestDelta = Double.MAX_VALUE;
    for (ModTagRow r : rows) {
      if (!r.isFromMsfragger() || taken.contains(r) || !sharesSite(r.ptmSites, residues)) {
        continue;
      }
      final double delta = Math.abs(r.mass + addedMass.apply(r) - mass);
      if (delta <= TOLERANCE + 1e-9 && delta < bestDelta) {
        best = r;
        bestDelta = delta;
      }
    }
    return best;
  }

  /** A row for a part of the field's tag that names no row: in the tag, written back as it was. */
  private ModTagRow fieldRow(String item) {
    Double mass = null;
    String massText = "";
    String residues = "";
    final Matcher m = (tool.syntax == Syntax.TMT ? TMT_ITEM : ITEM).matcher(item);
    if (m.matches()) {
      try {
        mass = Double.parseDouble(m.group(2));
        massText = m.group(2);
        residues = m.group(1);
      } catch (NumberFormatException ignored) {
        // kept as written, without a mass
      }
    }
    final ModTagRow row = new ModTagRow(Kind.FIELD, mass, massText, residues, residues, "", residues, null, item);
    row.included = true;
    return row;
  }

  /**
   * Whether a row is one the filter finds: on any of the filter's sites, and within the mass range. Sites are
   * residues in upper case, {@code n} and {@code c} the termini; a null bound is no bound. With no sites and no bound,
   * no row is found.
   *
   * @param sites the sites to look for, as {@link #normalizeSites(String, boolean)} gives them with termini
   */
  public static boolean matches(ModTagRow row, String sites, Double min, Double max) {
    final boolean bySites = sites != null && !sites.isEmpty();
    if (!bySites && min == null && max == null) {
      return false;
    }
    if (bySites) {
      final String rowSites = row.sites.isEmpty() ? row.ptmSites : row.sites;
      if (sites.chars().noneMatch(c -> rowSites.indexOf(c) >= 0)) {
        return false;
      }
    }
    if (min != null || max != null) {
      if (row.mass == null) {
        return false;
      }
      if (min != null && row.mass < min - 1e-9) {
        return false;
      }
      if (max != null && row.mass > max + 1e-9) {
        return false;
      }
    }
    return true;
  }

  /** Sites as a syntax takes them, and the characters it dropped. */
  public record Sites(String sites, String dropped) {
  }

  /**
   * Sites as typed, as a tag takes them: residues in upper case (a lower-case letter is made upper case), each once,
   * in the order typed; {@code n} and {@code c} are the peptide termini, kept only where {@code termini} allows them.
   * Spaces and commas are ignored; anything else is dropped and returned.
   */
  public static Sites normalizeSites(String typed, boolean termini) {
    final StringBuilder out = new StringBuilder();
    final StringBuilder dropped = new StringBuilder();
    final Set<Character> seen = new HashSet<>();
    if (typed != null) {
      for (char ch : typed.toCharArray()) {
        if (Character.isWhitespace(ch) || ch == ',') {
          continue;
        }
        final char s;
        if (ch >= 'A' && ch <= 'Z') {
          s = ch;
        } else if (ch == 'n' || ch == 'c') {
          if (!termini) {
            dropped.append(ch);
            continue;
          }
          s = ch;
        } else if (ch >= 'a' && ch <= 'z') {
          s = Character.toUpperCase(ch);
        } else {
          dropped.append(ch);
          continue;
        }
        if (seen.add(s)) {
          out.append(s);
        }
      }
    }
    return new Sites(out.toString(), dropped.toString());
  }

  /** The value of {@code --mods} in a PTMProphet-rs command line, empty if it has none. */
  public static String modsOf(String cmdline) {
    final String[] tokens = cmdline == null ? new String[0] : cmdline.trim().split("\\s+");
    for (int i = 0; i < tokens.length; i++) {
      if (tokens[i].equals("--mods")) {
        return i + 1 < tokens.length && !tokens[i + 1].startsWith("--") ? tokens[i + 1] : "";
      }
      if (tokens[i].startsWith("--mods=")) {
        return tokens[i].substring("--mods=".length());
      }
    }
    return "";
  }

  /**
   * A PTMProphet-rs command line with {@code mods} as its {@code --mods} value: in place of the value it had, or
   * added at the end if it had no {@code --mods}. The other options keep their order, one space apart.
   */
  public static String withMods(String cmdline, String mods) {
    final List<String> tokens = new ArrayList<>();
    for (String t : (cmdline == null ? "" : cmdline.trim()).split("\\s+")) {
      if (!t.isEmpty()) {
        tokens.add(t);
      }
    }
    for (int i = 0; i < tokens.size(); i++) {
      if (tokens.get(i).equals("--mods")) {
        if (i + 1 < tokens.size() && !tokens.get(i + 1).startsWith("--")) {
          tokens.set(i + 1, mods);
        } else {
          tokens.add(i + 1, mods);
        }
        return String.join(" ", tokens);
      }
      if (tokens.get(i).startsWith("--mods=")) {
        tokens.set(i, "--mods=" + mods);
        return String.join(" ", tokens);
      }
    }
    tokens.add("--mods");
    tokens.add(mods);
    return String.join(" ", tokens);
  }

  /**
   * The tag FragReporter is given for this modification: the PTMProphet-rs localization column within
   * {@link #TOLERANCE} of its mass (the one with its residues, else the closest), or, with none, the column the
   * default command line gives it: its sites joined with those of the other modifications of its mass as written, as
   * PTMProphet-rs names its columns ({@code CmdPtmProphetRs.localizationColumns}).
   */
  static String columnTag(PtmModsUtils.Entry entry, List<PtmModsUtils.Entry> entries, List<String> ptmColumns) {
    String best = null;
    boolean bestSame = false;
    double bestDelta = Double.MAX_VALUE;
    for (String column : ptmColumns == null ? List.<String>of() : ptmColumns) {
      final Matcher m = ITEM.matcher(column.trim());
      if (!m.matches()) {
        continue;
      }
      final double delta;
      try {
        delta = Math.abs(Double.parseDouble(m.group(2)) - entry.mass());
      } catch (NumberFormatException e) {
        continue;
      }
      if (delta > TOLERANCE + 1e-9) {
        continue;
      }
      final boolean same = sortedLetters(m.group(1)).equals(sortedLetters(entry.sites()));
      if (best == null || (same && !bestSame) || (same == bestSame && delta < bestDelta)) {
        best = column.trim();
        bestSame = same;
        bestDelta = delta;
      }
    }
    if (best != null) {
      return best;
    }
    final String massText = String.valueOf(entry.mass());
    String residues = "";
    for (PtmModsUtils.Entry e : entries) {
      if (String.valueOf(e.mass()).equals(massText)) {
        residues = e.sites() + residues;
      }
    }
    return residues + ":" + massText;
  }

  /** The MSFragger tab's sites of a modification, as the table shows them. */
  private static String msfraggerSites(PtmModsUtils.Entry e) {
    if (e.offsetSites() == null) {
      return e.variableSites();
    }
    // the residues of each offset merged in, an offset allowed anywhere as "any residue"
    final String offsets = Pattern.compile(",").splitAsStream(e.offsetSites())
        .map(s -> s.isEmpty() || s.equals(ALL_RESIDUES) ? "any residue" : s)
        .distinct().collect(Collectors.joining(", "));
    return e.variableSites() == null ? offsets : e.variableSites() + "; offset " + offsets;
  }

  private static boolean hasResidue(String sites) {
    return sites.chars().anyMatch(c -> c >= 'A' && c <= 'Z');
  }

  private static boolean hasTerminus(String sites) {
    return sites.indexOf('n') >= 0 || sites.indexOf('c') >= 0;
  }

  /** Whether a row's sites share a site with a tag's residues, case aside except for the termini. */
  private static boolean sharesSite(String rowSites, String residues) {
    for (char c : residues.toCharArray()) {
      if (rowSites.indexOf(c) >= 0 || rowSites.indexOf(Character.toUpperCase(c)) >= 0) {
        return true;
      }
    }
    return false;
  }

  private static String upperLetters(String sites) {
    final StringBuilder sb = new StringBuilder();
    for (char c : sites.toCharArray()) {
      if (c >= 'A' && c <= 'Z' && sb.indexOf(String.valueOf(c)) < 0) {
        sb.append(c);
      }
    }
    return sb.toString();
  }

  private static String sortedLetters(String residues) {
    return residues.chars().sorted().distinct()
        .collect(StringBuilder::new, StringBuilder::appendCodePoint, StringBuilder::append).toString();
  }
}
