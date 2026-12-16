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

package org.nesvilab.fragpipe.tools.transferlearning;

import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.Severity;

/**
 * The rows of the custom modifications editor: one per entry of a custom modifications field, its name, sites,
 * composition, loss composition and mass each a cell of its own, read from the field's text and written back in the
 * custom modification syntax ({@link CustomModSyntax}). Each cell is checked as FragCast would read it, the
 * compositions too, which {@link CustomModSyntax} leaves to the tools: an error is a field FragCast refuses, a warning
 * one it takes but likely not as meant. A mass is computed from its composition while the row has none of its own.
 * A row is active or not: an inactive one stays among the rows, but writes nothing into the field and is not checked.
 * The rows, inactive ones included, are written as a table of their own ({@link #table}), which the editor keeps
 * between openings, and read back beside the field ({@link #read(String, String)}).
 */
public final class CustomModsModel {

  public static final int COL_NAME = 0;
  public static final int COL_SITES = 1;
  public static final int COL_COMPOSITION = 2;
  public static final int COL_LOSS = 3;
  public static final int COL_MASS = 4;
  /** FragCast's tolerance: a mass shift within it of a custom modification's mass is that modification. */
  public static final double CUSTOM_TOL = 0.01;
  /** FragCast's tolerance for a mass shift to be a UniMod modification, whose composition it then knows. */
  public static final double UNIMOD_TOL = 0.003;
  /** The elements FragCast's models see; any other counts toward the mass alone. */
  static final Set<String> CHNOSP = Set.of("C", "H", "N", "O", "S", "P");

  /**
   * The custom modifications field: the Library Builder tab's, which the Transfer Learning and Predicted Library
   * panels share. MSBooster's panel on the Validation tab had one of its own, which rescoring no longer takes: a model
   * FragCast fine-tuned carries the modifications it was trained with.
   */
  public enum Field {
    LIBRARY_BUILDER("Transfer Learning and Predicted Library", "transfer learning hands them to FragCast or the "
        + "prediction server, and library prediction to the prediction server");

    /** Where the field is, for the window's title. */
    public final String place;
    /** What reads the field, as the window's explanation says it. */
    public final String usedBy;

    Field(String place, String usedBy) {
      this.place = place;
      this.usedBy = usedBy;
    }
  }

  /** One entry: its texts as written, trimmed, and whether it is active. */
  public static final class Row {

    private String name = "";
    private String sites = "";
    private String composition = "";
    private String loss = "";
    private String mass = "";
    /** Whether the mass was computed from the composition, and follows it while the composition changes. */
    private boolean massFromComposition;
    /** Whether the field gets the entry: an inactive row writes nothing, and is not checked. */
    private boolean active = true;

    public Row() {
    }

    public Row(String name, String sites, String composition, String loss, String mass) {
      this.name = name;
      this.sites = sites;
      this.composition = composition;
      this.loss = loss;
      this.mass = mass;
    }

    public Row copy() {
      final Row r = new Row(name, sites, composition, loss, mass);
      r.massFromComposition = massFromComposition;
      r.active = active;
      return r;
    }

    public String get(int column) {
      switch (column) {
        case COL_NAME:
          return name;
        case COL_SITES:
          return sites;
        case COL_COMPOSITION:
          return composition;
        case COL_LOSS:
          return loss;
        case COL_MASS:
          return mass;
        default:
          throw new IllegalArgumentException("No column " + column);
      }
    }

    public String name() {
      return name;
    }

    public String sites() {
      return sites;
    }

    public String composition() {
      return composition;
    }

    public String loss() {
      return loss;
    }

    public String mass() {
      return mass;
    }

    public boolean isMassFromComposition() {
      return massFromComposition;
    }

    /** Whether the field gets the entry. */
    public boolean isActive() {
      return active;
    }

    public void setActive(boolean active) {
      this.active = active;
    }

    /** Whether every cell is empty: such a row writes nothing. */
    public boolean isBlank() {
      return name.isEmpty() && sites.isEmpty() && composition.isEmpty() && loss.isEmpty() && mass.isEmpty();
    }

    /** The entry as the field holds it, {@code name@sites,composition,loss,mass}. */
    public String entry() {
      return name + "@" + sites + "," + composition + "," + loss + "," + mass;
    }

    /** The mass, null when it is not one every reader takes. */
    public Double massValue() {
      return CustomModSyntax.isMass(mass) ? Double.parseDouble(mass) : null;
    }
  }

  /** What is wrong with a cell, or with its row when {@code column} is -1. */
  public record Problem(int row, int column, Severity severity, String message) {
  }

  /**
   * A modification of the MSFragger tab, as the editor offers to add it.
   *
   * @param massText the mass as written in the field, e.g. {@code 436.22565}
   * @param mass the mass
   * @param sites the sites, in the syntax ({@link #sitesFromPtm})
   * @param unimodName the UniMod modification FragCast resolves the mass to, within {@link #UNIMOD_TOL}; null when
   *     it resolves to none, and needs a custom modification for its composition
   */
  public record Suggestion(String massText, double mass, String sites, String unimodName) {

    public boolean inUnimod() {
      return unimodName != null;
    }
  }

  /** A composition read as FragCast reads it. */
  public static final class Composition {

    /** The count of each element, isotopes as their element and D as H, in the order written. */
    public final Map<String, Long> counts;
    /** The symbols outside CHNOSP, which FragCast's models cannot see, in the order written. */
    public final List<String> other;
    /** The symbols that are no element, which FragCast takes all the same, as a count of an element it ignores. */
    public final List<String> unknown;
    /** The monoisotopic mass, isotopes counted at their own; null when a symbol or isotope has no known mass. */
    public final Double mass;

    Composition(Map<String, Long> counts, List<String> other, List<String> unknown, Double mass) {
      this.counts = Collections.unmodifiableMap(counts);
      this.other = Collections.unmodifiableList(other);
      this.unknown = Collections.unmodifiableList(unknown);
      this.mass = mass;
    }
  }

  /**
   * The chemical element symbols FragCast reads without a count, D included: FragCast's {@code is_element}, so that
   * a multi-letter glycan unit such as {@code HexNAc} is refused rather than read as elements.
   */
  private static final Set<String> ELEMENTS = Set.of(("H He Li Be B C N O F Ne Na Mg Al Si P S Cl Ar K Ca Sc Ti V "
      + "Cr Mn Fe Co Ni Cu Zn Ga Ge As Se Br Kr Rb Sr Y Zr Nb Mo Tc Ru Rh Pd Ag Cd In Sn Sb Te I Xe Cs Ba La Ce Pr Nd "
      + "Pm Sm Eu Gd Tb Dy Ho Er Tm Yb Lu Hf Ta W Re Os Ir Pt Au Hg Tl Pb Bi Po At Rn Fr Ra Ac Th Pa U Np Pu Am Cm Bk "
      + "Cf Es Fm Md No Lr Rf Db Sg Bh Hs Mt Ds Rg Cn Nh Fl Mc Lv Ts Og D").split(" "));

  /** The masses of the heavy isotopes labels are made of; an isotope of an element's own mass number is the element. */
  private static final Map<String, Double> ISOTOPES = Map.of(
      "2H", 2.01410177812, "3H", 3.0160492779, "13C", 13.00335483507, "15N", 15.00010889888,
      "17O", 16.99913175650, "18O", 17.99915961286, "33S", 32.9714589098, "34S", 33.967867004);

  private final Field field;
  private final List<Row> rows = new ArrayList<>();

  public CustomModsModel(Field field) {
    this.field = field;
  }

  public Field field() {
    return field;
  }

  public List<Row> rows() {
    return rows;
  }

  /**
   * Replaces the rows with the entries of {@code value}, one row each, as written: a field the syntax refuses is read
   * as far as it goes, and its rows show what is wrong. An entry without an {@code @} is all name; fields after the
   * fourth with something in them join the mass, which then is no mass.
   */
  public void read(String value) {
    rows.clear();
    rows.addAll(rowsOf(value));
  }

  /** New rows of the entries of {@code value}, one each, in its order, as {@link #read} reads them. */
  public static List<Row> rowsOf(String value) {
    final List<Row> out = new ArrayList<>();
    if (value == null) {
      return out;
    }
    for (String raw : value.split(";", -1)) {
      final String entry = raw.strip();
      if (!entry.isEmpty()) {
        out.add(parseEntry(entry));
      }
    }
    return out;
  }

  /** The row of one entry, as {@link #read} reads it. */
  static Row parseEntry(String entry) {
    final String[] f = entry.split(",", -1);
    final String label = f[0].strip();
    final int at = label.lastIndexOf('@');
    final Row r = new Row();
    r.name = at < 0 ? label : label.substring(0, at).strip();
    r.sites = at < 0 ? "" : label.substring(at + 1).strip();
    r.composition = f.length > 1 ? f[1].strip() : "";
    r.loss = f.length > 2 ? f[2].strip() : "";
    if (f.length > 3) {
      int last = f.length - 1;
      while (last > 3 && f[last].strip().isEmpty()) {
        last--;
      }
      final List<String> mass = new ArrayList<>();
      for (int i = 3; i <= last; i++) {
        mass.add(f[i].strip());
      }
      r.mass = String.join(",", mass);
    }
    return r;
  }

  /**
   * The rows as {@link #read(String, String)} takes them back, inactive ones and their order included: a line each, 1
   * or 0 for active or not, then its five cells, separated by tabs, which no cell holds ({@link #clean}); the blank
   * rows left out.
   */
  public String table() {
    final List<String> lines = new ArrayList<>();
    for (Row r : rows) {
      if (!r.isBlank()) {
        lines.add((r.active ? "1" : "0") + "\t" + String.join("\t", r.name, r.sites, r.composition, r.loss, r.mass));
      }
    }
    return String.join("\n", lines);
  }

  /** New rows of the text {@link #table} wrote, in its order; a line of another shape, or a blank row, is left out. */
  public static List<Row> tableRows(String table) {
    final List<Row> out = new ArrayList<>();
    if (table == null) {
      return out;
    }
    for (String line : table.split("\\r?\\n")) {
      final String[] f = line.split("\t", -1);
      if (f.length != 6 || !(f[0].equals("1") || f[0].equals("0"))) {
        continue;
      }
      final Row r = new Row(clean(f[1]), clean(f[2]), clean(f[3]), clean(f[4]), clean(f[5]));
      r.active = f[0].equals("1");
      if (!r.isBlank()) {
        out.add(r);
      }
    }
    return out;
  }

  /**
   * Replaces the rows with the entries of {@code value}, active, and the inactive rows of {@code remembered}, text
   * {@link #table} wrote, that the field does not have. When the field holds what {@code remembered}'s active rows
   * write, the rows are {@code remembered}'s, in its order; else, the field having changed since, the field's entries
   * come first, in its order, then those inactive rows.
   *
   * @return how many inactive rows {@code remembered} gave
   */
  public int read(String value, String remembered) {
    read(value);
    final List<Row> kept = tableRows(remembered);
    if (kept.stream().allMatch(r -> r.active)) {
      return 0;
    }
    final CustomModsModel was = new CustomModsModel(field);
    was.rows.addAll(kept);
    if (was.value().equals(value())) {
      rows.clear();
      rows.addAll(kept);
    } else {
      final Set<String> entries = new HashSet<>();
      for (Row r : rows) {
        entries.add(r.entry());
      }
      for (Row r : kept) {
        if (!r.active && !entries.contains(r.entry())) {
          rows.add(r);
        }
      }
    }
    return (int) rows.stream().filter(r -> !r.active).count();
  }

  /**
   * The field's text the rows make: the entries of the active rows, separated by semicolons, the blank rows left out.
   */
  public String value() {
    final List<String> entries = new ArrayList<>();
    for (Row r : rows) {
      if (r.active && !r.isBlank()) {
        entries.add(r.entry());
      }
    }
    return String.join(";", entries);
  }

  /**
   * Sets a cell to {@code text}, trimmed, line breaks and tabs made spaces; sites are made upper case but for
   * {@code n} and {@code c}, and lose spaces and commas. A row whose mass follows its composition (or has none) gets
   * the mass of a new composition; a mass cleared is computed again from the composition.
   *
   * @return what was done besides, for the status line; null for nothing
   */
  public String set(Row r, int column, String text) {
    final String t = clean(text);
    switch (column) {
      case COL_NAME:
        r.name = t;
        return null;
      case COL_SITES:
        r.sites = normalizeSites(t);
        return null;
      case COL_COMPOSITION:
        r.composition = t;
        if (r.mass.isEmpty() || r.massFromComposition) {
          return massFromComposition(r) ? "The mass follows the composition: " + r.mass + " Da." : null;
        }
        return null;
      case COL_LOSS:
        r.loss = t;
        return null;
      case COL_MASS:
        r.mass = t;
        r.massFromComposition = false;
        if (t.isEmpty() && massFromComposition(r)) {
          return "Computed the mass from the composition: " + r.mass + " Da.";
        }
        return null;
      default:
        throw new IllegalArgumentException("No column " + column);
    }
  }

  /** Sets the mass of {@code r} to its composition's; false, leaving it, when the composition has no mass. */
  public boolean massFromComposition(Row r) {
    final Double m = compositionMass(r.composition);
    if (m == null) {
      return false;
    }
    r.mass = formatMass(m);
    r.massFromComposition = true;
    return true;
  }

  /** A row for {@code s}, its name the UniMod one or made of the mass, without composition. */
  public static Row row(Suggestion s) {
    final String name = s.unimodName() != null ? clean(s.unimodName()).replaceAll("[,;@#\\s]+", "_")
        : "Mod_" + String.format(Locale.ROOT, "%.2f", s.mass());
    return new Row(name, s.sites(), "", "", s.massText());
  }

  /** The row whose mass is within {@link #CUSTOM_TOL} of {@code mass}, the closest; null for none. */
  public Row rowOfMass(double mass) {
    Row best = null;
    double bestDiff = CUSTOM_TOL;
    for (Row r : rows) {
      final Double m = r.massValue();
      if (m != null && Math.abs(m - mass) < bestDiff) {
        best = r;
        bestDiff = Math.abs(m - mass);
      }
    }
    return best;
  }

  /** Every problem of the active rows, by row, then by column: an inactive row is not checked, nor checked against. */
  public List<Problem> problems() {
    final List<Problem> out = new ArrayList<>();
    for (int i = 0; i < rows.size(); i++) {
      check(i, out);
    }
    checkRedefinitions(out);
    checkMasses(out);
    out.sort((a, b) -> a.row() != b.row() ? Integer.compare(a.row(), b.row()) : Integer.compare(a.column(),
        b.column()));
    return out;
  }

  private void check(int i, List<Problem> out) {
    final Row r = rows.get(i);
    if (r.isBlank() || !r.active) {
      return;
    }
    for (int col = COL_NAME; col <= COL_MASS; col++) {
      final String t = r.get(col);
      if (t.indexOf(',') >= 0 || t.indexOf(';') >= 0) {
        out.add(new Problem(i, col, Severity.ERROR, "A comma or semicolon cannot be in a cell: in the field they "
            + "separate a modification's parts and the modifications."));
      }
    }
    if (r.name.isEmpty()) {
      out.add(new Problem(i, COL_NAME, Severity.ERROR, "No name: every modification needs one, e.g. Glycan or "
          + "MyLabel. FragCast names the modification by it in its messages."));
    }
    if (r.sites.isEmpty()) {
      out.add(new Problem(i, COL_SITES, Severity.ERROR, "No sites: give the residues it is on, e.g. STY, n or c for "
          + "a peptide terminus, or * for all 20 residues."));
    } else if (CustomModSyntax.sites(r.sites) == null) {
      final Set<Character> bad = new LinkedHashSet<>();
      for (char c : r.sites.toCharArray()) {
        if (CustomModSyntax.sites(String.valueOf(c)) == null) {
          bad.add(c);
        }
      }
      final StringBuilder chars = new StringBuilder();
      bad.forEach(chars::append);
      out.add(new Problem(i, COL_SITES, Severity.ERROR, "'" + chars + "' " + (bad.size() == 1 ? "is not a site" :
          "are not sites") + ": the sites are the upper-case residue letters " + CustomModSyntax.WILDCARD_SITES
          + ", n for the peptide N-terminus, c for the C-terminus and * for all 20 residues."));
    }
    Composition composition = null;
    if (r.composition.isEmpty()) {
      out.add(new Problem(i, COL_COMPOSITION, Severity.WARNING, "No composition: FragCast's models then see the "
          + "modification as no atoms at all. Give its elemental composition, e.g. C(2)H(2)O(1)."));
    } else {
      try {
        composition = parseComposition(r.composition);
        checkElements(i, COL_COMPOSITION, composition, out);
      } catch (IllegalArgumentException e) {
        out.add(new Problem(i, COL_COMPOSITION, Severity.ERROR, "FragCast cannot read the composition: "
            + e.getMessage() + "."));
      }
    }
    if (!r.loss.isEmpty()) {
      try {
        checkElements(i, COL_LOSS, parseComposition(r.loss), out);
      } catch (IllegalArgumentException e) {
        out.add(new Problem(i, COL_LOSS, Severity.ERROR, "FragCast cannot read the loss composition: "
            + e.getMessage() + "."));
      }
    }
    final Double mass = r.massValue();
    if (r.mass.isEmpty()) {
      out.add(new Problem(i, COL_MASS, Severity.ERROR, "No mass: type the monoisotopic mass shift, or a composition "
          + "to compute it from."));
    } else if (mass == null) {
      out.add(new Problem(i, COL_MASS, Severity.ERROR, "'" + r.mass + "' is not a mass: write a decimal number, "
          + "e.g. 1216.42286 or -3.9949."));
    } else if (composition != null && composition.mass != null
        && Math.abs(composition.mass - mass) >= CUSTOM_TOL) {
      out.add(new Problem(i, COL_MASS, Severity.WARNING, "The composition weighs " + formatMass(composition.mass)
          + " Da, not " + r.mass + ": FragCast takes the mass for m/z and the composition for its models, so one of "
          + "them is likely wrong. Right-click › Mass from composition to take the composition's."));
    }
  }

  /** Notes the symbols of a composition that FragCast takes but its models cannot see. */
  private static void checkElements(int i, int column, Composition c, List<Problem> out) {
    if (!c.unknown.isEmpty()) {
      out.add(new Problem(i, column, Severity.WARNING, String.join(", ", c.unknown) + (c.unknown.size() == 1
          ? " is no element" : " are no elements") + ": FragCast takes the composition, but neither its models "
          + "nor the mass computed here can count " + (c.unknown.size() == 1 ? "it." : "them.")));
    } else if (!c.other.isEmpty()) {
      out.add(new Problem(i, column, Severity.WARNING, "FragCast's models see C, H, N, O, S and P only: "
          + String.join(", ", c.other) + " count" + (c.other.size() == 1 ? "s" : "") + " toward the mass alone."));
    }
  }

  /** A name defined twice on one site with other values, which FragCast refuses, marked on both rows. */
  private void checkRedefinitions(List<Problem> out) {
    final Map<String, Integer> defined = new HashMap<>();
    for (int i = 0; i < rows.size(); i++) {
      final Row r = rows.get(i);
      final String sites = CustomModSyntax.sites(r.sites);
      if (r.isBlank() || !r.active || r.name.isEmpty() || sites == null) {
        continue;
      }
      final Set<Integer> clashes = new LinkedHashSet<>();
      final Set<Character> clashSites = new LinkedHashSet<>();
      for (char s : sites.toCharArray()) {
        final String key = r.name + "@" + s;
        final Integer before = defined.putIfAbsent(key, i);
        if (before != null && !sameValues(rows.get(before), r)) {
          clashes.add(before);
          clashSites.add(s);
        }
      }
      for (int j : clashes) {
        final StringBuilder siteText = new StringBuilder();
        clashSites.forEach(siteText::append);
        final String why = " with other values on " + siteText + ": FragCast refuses a name defined twice "
            + "differently on a site. Give one of them another name, or the same composition, loss and mass.";
        out.add(new Problem(i, COL_NAME, Severity.ERROR, r.name + " is defined in row " + (j + 1) + why));
        out.add(new Problem(j, COL_NAME, Severity.ERROR, r.name + " is defined again in row " + (i + 1) + why));
      }
    }
  }

  private static boolean sameValues(Row a, Row b) {
    return a.composition.equals(b.composition) && a.loss.equals(b.loss) && a.mass.equals(b.mass);
  }

  /**
   * Masses within {@link #CUSTOM_TOL} of each other on rows of other compositions: FragCast finds a modification by
   * its mass alone, so a mass shift goes to the closer, and the other's composition is never used.
   */
  private void checkMasses(List<Problem> out) {
    for (int i = 0; i < rows.size(); i++) {
      final Row r = rows.get(i);
      final Double m = r.isBlank() || !r.active ? null : r.massValue();
      if (m == null) {
        continue;
      }
      for (int j = 0; j < rows.size(); j++) {
        final Row o = rows.get(j);
        final Double mo = j == i || o.isBlank() || !o.active ? null : o.massValue();
        if (mo != null && Math.abs(m - mo) < CUSTOM_TOL && !r.composition.equals(o.composition)) {
          out.add(new Problem(i, COL_MASS, Severity.WARNING, "Row " + (j + 1) + "'s mass is within " + CUSTOM_TOL
              + " Da of this one, with another composition: FragCast finds a modification by its mass alone, so a "
              + "mass shift takes the composition of the closer one, whatever its site."));
          break;
        }
      }
    }
  }

  /** The problems of row {@code row}, of all its cells. */
  public static List<Problem> ofRow(List<Problem> problems, int row) {
    final List<Problem> out = new ArrayList<>();
    for (Problem p : problems) {
      if (p.row() == row) {
        out.add(p);
      }
    }
    return out;
  }

  /** The worst severity of a cell's problems, null for none. */
  public static Severity worst(List<Problem> problems, int row, int column) {
    Severity worst = null;
    for (Problem p : problems) {
      if (p.row() == row && p.column() == column && (worst == null || p.severity().ordinal() < worst.ordinal())) {
        worst = p.severity();
      }
    }
    return worst;
  }

  /**
   * Reads a composition as FragCast's {@code parse_element_composition} does, word for word in its errors: element
   * symbols, each with a {@code (count)}, which may be negative, or with none for 1 if the symbol is an element and
   * ends the text or is followed by a space or the next symbol; an isotope's mass number before its symbol
   * ({@code 13C(6)}), and {@code D}, count as their element; terms may be separated by spaces.
   *
   * @throws IllegalArgumentException with FragCast's reason when it would refuse the text
   */
  public static Composition parseComposition(String s) {
    final Map<String, Long> counts = new LinkedHashMap<>();
    final List<String> other = new ArrayList<>();
    final List<String> unknown = new ArrayList<>();
    double mass = 0;
    boolean massKnown = true;
    final int n = s.length();
    int i = 0;
    while (i < n) {
      if (isAsciiWhitespace(s.charAt(i))) {
        i++;
        continue;
      }
      final int start = i;
      while (i < n && isAsciiDigit(s.charAt(i))) {
        i++;
      }
      if (i >= n || !isAsciiUpper(s.charAt(i))) {
        throw new IllegalArgumentException(i > start
            ? "mass number '" + s.substring(start, i) + "' at '" + s.substring(start) + "' is not followed by an "
            + "element symbol"
            : "expected an element symbol at '" + s.substring(start) + "'");
      }
      final int symStart = i;
      i++;
      while (i < n && isAsciiLower(s.charAt(i))) {
        i++;
      }
      final String elem = s.substring(symStart, i);
      final String term = s.substring(start, i);
      final long count;
      if (i < n && s.charAt(i) == '(') {
        final int close = s.indexOf(')', i);
        if (close < 0) {
          throw new IllegalArgumentException("unterminated '(' after element '" + term + "'");
        }
        try {
          count = Long.parseLong(s.substring(i + 1, close).strip());
        } catch (NumberFormatException e) {
          throw new IllegalArgumentException("bad count '" + s.substring(i + 1, close) + "' for element '" + term
              + "'");
        }
        i = close + 1;
      } else if (i < n && !isAsciiWhitespace(s.charAt(i)) && !isAsciiUpper(s.charAt(i))) {
        throw new IllegalArgumentException("element '" + term + "' is followed by '" + s.substring(i)
            + "' where a (count), a space or the next element belongs");
      } else if (ELEMENTS.contains(elem)) {
        count = 1;
      } else {
        throw new IllegalArgumentException("'" + term + "' is not followed by a (count) and is not an element "
            + "symbol");
      }
      final String base = elem.equals("D") ? "H" : elem;
      counts.merge(base, count, Long::sum);
      if (!ELEMENTS.contains(elem)) {
        if (!unknown.contains(elem)) {
          unknown.add(elem);
        }
      } else if (!CHNOSP.contains(base)) {
        if (!other.contains(base)) {
          other.add(base);
        }
      }
      final Double atom = atomMass(s.substring(start, symStart), elem);
      if (atom == null) {
        massKnown = false;
      } else {
        mass += atom * count;
      }
    }
    return new Composition(counts, other, unknown, massKnown ? mass : null);
  }

  /** The mass of an atom of {@code elem}, of isotope {@code massNumber} if not empty; null when not known. */
  private static Double atomMass(String massNumber, String elem) {
    if (elem.equals("D")) {
      return massNumber.isEmpty() || massNumber.equals("2") ? ISOTOPES.get("2H") : null;
    }
    if (!ELEMENTS.contains(elem)) {
      return null;
    }
    final Double element = GlycanDefinitionsCheck.elementMass(elem);
    if (massNumber.isEmpty()) {
      return element;
    }
    final Double isotope = ISOTOPES.get(massNumber + elem);
    if (isotope != null) {
      return isotope;
    }
    // an isotope of the element's own mass number is the element, e.g. 12C or 14N
    return element != null && String.valueOf(Math.round(element)).equals(massNumber.replaceFirst("^0+(?=.)", ""))
        ? element : null;
  }

  /** The monoisotopic mass of a composition; null when it is blank, unreadable, or has a symbol of no known mass. */
  public static Double compositionMass(String composition) {
    if (composition == null || composition.isBlank()) {
      return null;
    }
    try {
      return parseComposition(composition).mass;
    } catch (IllegalArgumentException e) {
      return null;
    }
  }

  /** A mass as the editor writes it: 5 decimals, as the chemoproteomics probes FragPipe ships are written. */
  public static String formatMass(double mass) {
    return String.format(Locale.ROOT, "%.5f", Math.abs(mass) < 5e-6 ? 0.0 : mass);
  }

  /**
   * Sites as typed made sites: spaces, commas and semicolons dropped, letters upper case but for {@code n} and
   * {@code c}, the peptide termini.
   */
  public static String normalizeSites(String sites) {
    final StringBuilder sb = new StringBuilder();
    for (char c : sites.toCharArray()) {
      if (Character.isWhitespace(c) || c == ',' || c == ';') {
        continue;
      }
      sb.append(c == 'n' || c == 'c' ? c : Character.toUpperCase(c));
    }
    return sb.toString();
  }

  /**
   * The sites of a modification as PTMProphet-rs is given them (residues, {@code n} and {@code c}), in the syntax:
   * all 20 residues as {@code *}, the termini after them, anything else dropped.
   */
  public static String sitesFromPtm(String sites) {
    final StringBuilder residues = new StringBuilder();
    final StringBuilder termini = new StringBuilder();
    for (char c : sites.toCharArray()) {
      if (CustomModSyntax.WILDCARD_SITES.indexOf(c) >= 0) {
        if (residues.indexOf(String.valueOf(c)) < 0) {
          residues.append(c);
        }
      } else if ((c == 'n' || c == 'c') && termini.indexOf(String.valueOf(c)) < 0) {
        termini.append(c);
      }
    }
    final String r = residues.length() == CustomModSyntax.WILDCARD_SITES.length() ? "*" : residues.toString();
    return r + termini;
  }

  /**
   * The sites of a modification as MSFragger's variable modifications table takes them: the residues, {@code *} for
   * all 20, then {@code n^} and {@code c^} for the peptide termini; null when the syntax refuses them or there are
   * none.
   */
  public static String sitesForMsfragger(String sites) {
    final String expanded = CustomModSyntax.sites(sites);
    return expanded == null || expanded.isEmpty() ? null : msfraggerSites(expanded);
  }

  /** {@code sites}, each character a site of the syntax ({@link CustomModSyntax#sites}), as MSFragger writes them. */
  private static String msfraggerSites(String sites) {
    final StringBuilder residues = new StringBuilder();
    for (char c : sites.toCharArray()) {
      if (c != 'n' && c != 'c' && residues.indexOf(String.valueOf(c)) < 0) {
        residues.append(c);
      }
    }
    final String r = residues.length() == CustomModSyntax.WILDCARD_SITES.length() ? "*" : residues.toString();
    return r + (sites.indexOf('n') >= 0 ? "n^" : "") + (sites.indexOf('c') >= 0 ? "c^" : "");
  }

  /**
   * A variable modification for MSFragger's table, made of one or more rows of one mass.
   *
   * @param name the rows' names, each once, joined by a slash
   * @param mass the first row's mass
   * @param sites the sites of all the rows, as the table takes them ({@link #sitesForMsfragger})
   * @param rows the indexes of the rows
   */
  public record MsfraggerMod(String name, double mass, String sites, List<Integer> rows) {
  }

  /**
   * The variable modifications of MSFragger's table that the rows {@code indexes} make: one per mass, a row of a mass
   * within {@code tolerance} of an earlier one's joining it with its sites, as MSFragger takes a mass once. A blank
   * row is left out, and so, with the reason added to {@code skipped}, is a row without a name, a mass or sites the
   * syntax takes.
   */
  public List<MsfraggerMod> msfraggerMods(List<Integer> indexes, double tolerance, List<String> skipped) {
    final List<Set<String>> names = new ArrayList<>();
    final List<Double> masses = new ArrayList<>();
    final List<StringBuilder> sites = new ArrayList<>();
    final List<List<Integer>> rowsOf = new ArrayList<>();
    for (int i : indexes) {
      final Row r = rows.get(i);
      if (r.isBlank()) {
        continue;
      }
      final Double mass = r.massValue();
      final String expanded = CustomModSyntax.sites(r.sites);
      if (r.name.isEmpty() || mass == null || expanded == null || expanded.isEmpty()) {
        skipped.add("Row " + (i + 1) + (r.name.isEmpty() ? "" : " (" + r.name + ")") + ": "
            + (r.name.isEmpty() ? "no name" : mass == null ? "no mass" : "no sites MSFragger can take") + ".");
        continue;
      }
      int k = 0;
      while (k < masses.size() && Math.abs(masses.get(k) - mass) > tolerance) {
        k++;
      }
      if (k == masses.size()) {
        names.add(new LinkedHashSet<>());
        masses.add(mass);
        sites.add(new StringBuilder());
        rowsOf.add(new ArrayList<>());
      }
      names.get(k).add(r.name);
      sites.get(k).append(expanded);
      rowsOf.get(k).add(i);
    }
    final List<MsfraggerMod> out = new ArrayList<>();
    for (int k = 0; k < masses.size(); k++) {
      out.add(new MsfraggerMod(String.join("/", names.get(k)), masses.get(k), msfraggerSites(sites.get(k).toString()),
          rowsOf.get(k)));
    }
    return out;
  }

  /** {@code text} trimmed, its line breaks and tabs made spaces; empty for null. */
  public static String clean(String text) {
    return text == null ? "" : text.replaceAll("[\\t\\r\\n]+", " ").strip();
  }

  private static boolean isAsciiWhitespace(char c) {
    return c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\f';
  }

  private static boolean isAsciiDigit(char c) {
    return c >= '0' && c <= '9';
  }

  private static boolean isAsciiUpper(char c) {
    return c >= 'A' && c <= 'Z';
  }

  private static boolean isAsciiLower(char c) {
    return c >= 'a' && c <= 'z';
  }
}
