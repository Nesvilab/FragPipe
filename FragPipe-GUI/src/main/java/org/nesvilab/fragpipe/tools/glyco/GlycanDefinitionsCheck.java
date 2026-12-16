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

package org.nesvilab.fragpipe.tools.glyco;

import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import umich.ms.util.ElementalComposition;

/**
 * Checks the glycan residue, modification, and oxonium ion definition tables against each other the way the glyco
 * tools read them, and pairs each oxonium ion with the residue or mod it belongs to. Names are matched like
 * {@code GlycanParser.findResidueName}: ignoring case, a name before any alternate name.
 * <ul>
 *   <li>{@link Severity#ERROR}: the tables cannot be saved like this (missing or invalid values, duplicate names).</li>
 *   <li>{@link Severity#WARNING}: saved, but the tools will ignore or misread something (e.g. an oxonium ion not
 *   paired with any residue or mod, or a mass that disagrees with the elemental composition).</li>
 *   <li>{@link Severity#INFO}: worth knowing (e.g. a residue without oxonium ions).</li>
 * </ul>
 * Blank rows are ignored: they are not saved.
 */
public final class GlycanDefinitionsCheck {

    public enum Severity {ERROR, WARNING, INFO}

    public enum Table {
        RESIDUES("Residues", "residue"), MODS("Modifications", "modification"), OXONIUM("Oxonium ions", "oxonium ion");

        public final String title;
        public final String noun;

        Table(String title, String noun) {
            this.title = title;
            this.noun = noun;
        }
    }

    /** A problem or note about one cell (or a whole row, if {@link #column} is null) of a table */
    public static final class Issue {
        public final Table table;
        public final int row;
        public final String column;
        public final Severity severity;
        public final String message;

        Issue(Table table, int row, String column, Severity severity, String message) {
            this.table = table;
            this.row = row;
            this.column = column;
            this.severity = severity;
            this.message = message;
        }

        @Override
        public String toString() {
            return String.format("%s %s row %d %s: %s", severity, table, row + 1, column, message);
        }
    }

    // column keys, shared with the editor's table models
    public static final String COL_NAME = "name";
    public static final String COL_MASS = "mass";
    public static final String COL_LABILE = "labile";
    public static final String COL_ALTERNATE_NAMES = "alternateNames";
    public static final String COL_ELEMENTAL = "elementalComposition";
    public static final String COL_REQUIRED_RESIDUES = "requiredResidues";
    public static final String COL_INTRINSIC_CHARGE = "intrinsicCharge";
    public static final String COL_OXONIUM_IONS = "oxoniumIons";
    public static final String COL_REQUIREMENT = "requirement";
    public static final String COL_COMPOSITION = "composition";
    public static final String COL_MASS_ADJUSTMENT = "massAdjustment";
    public static final String COL_COMMENT = "comment";
    public static final String COL_DIAGNOSTIC = "diagnostic";
    public static final String COL_MZ = "mz";

    /** What a residue or mod name can contain to be usable in a glycan composition: the library's {@code Name(count)} token is {@code (\w+)\(} */
    public static final Pattern VALID_NAME = Pattern.compile("\\w+");
    /** One {@code Name(count)} token of a composition, after splitting on ")" like {@code GlycanParser.parseGlycanString} */
    private static final Pattern COMPOSITION_TOKEN = Pattern.compile("\\s*(\\w+)\\(\\s*(-?\\d+)\\s*");
    private static final Pattern ELEMENT_TOKEN = Pattern.compile("([A-Z][a-z]?)(\\d*)");
    private static final Pattern ELEMENTAL_FORMULA = Pattern.compile("(?:[A-Z][a-z]?\\d*)+");
    private static final double HYDROGEN_MASS = 1.00782503223;
    /** Larger differences between a mass and its elemental composition's mass are reported */
    static final double MASS_TOLERANCE = 0.005;

    private final List<GlycanDefinition> residues;
    private final List<GlycanDefinition> mods;
    private final List<OxoniumIonDefinition> oxoniumIons;
    private final List<Issue> issues = new ArrayList<>();
    /** Named residues then named mods: what compositions and oxonium ion requirements resolve against */
    private final List<Entry> entries = new ArrayList<>();
    private final Map<Table, Map<Integer, List<Integer>>> oxoniumRowsByEntry = new HashMap<>();
    private final Entry[] oxoniumPairs;
    private final Double[] oxoniumMz;

    private static final class Entry {
        final Table table;
        final int row;
        final GlycanDefinition def;

        Entry(Table table, int row, GlycanDefinition def) {
            this.table = table;
            this.row = row;
            this.def = def;
        }

        String describe() {
            return String.format("%s %s (row %d)", table.noun, def.name.trim(), row + 1);
        }
    }

    private GlycanDefinitionsCheck(List<GlycanDefinition> residues, List<GlycanDefinition> mods, List<OxoniumIonDefinition> oxoniumIons) {
        this.residues = residues;
        this.mods = mods;
        this.oxoniumIons = oxoniumIons;
        this.oxoniumPairs = new Entry[oxoniumIons.size()];
        this.oxoniumMz = new Double[oxoniumIons.size()];
        oxoniumRowsByEntry.put(Table.RESIDUES, new HashMap<>());
        oxoniumRowsByEntry.put(Table.MODS, new HashMap<>());
    }

    public static GlycanDefinitionsCheck run(List<GlycanDefinition> residues, List<GlycanDefinition> mods, List<OxoniumIonDefinition> oxoniumIons) {
        GlycanDefinitionsCheck check = new GlycanDefinitionsCheck(residues, mods, oxoniumIons);
        check.collectEntries();
        check.checkDefinitions(Table.RESIDUES, residues);
        check.checkDefinitions(Table.MODS, mods);
        check.checkNames();
        check.checkOxoniumIons();
        check.checkMissingOxoniumIons(Table.RESIDUES, residues);
        check.checkMissingOxoniumIons(Table.MODS, mods);
        // most severe first within each table, so errors that block saving are listed before warnings and notes
        check.issues.sort((a, b) -> a.table != b.table ? a.table.compareTo(b.table)
                : a.severity != b.severity ? a.severity.compareTo(b.severity) : Integer.compare(a.row, b.row));
        return check;
    }

    public List<Issue> getIssues() {
        return Collections.unmodifiableList(issues);
    }

    public List<Issue> getIssues(Table table) {
        return issues.stream().filter(i -> i.table == table).collect(Collectors.toList());
    }

    public List<Issue> getIssues(Table table, int row) {
        return issues.stream().filter(i -> i.table == table && i.row == row).collect(Collectors.toList());
    }

    public long count(Severity severity) {
        return issues.stream().filter(i -> i.severity == severity).count();
    }

    public long count(Table table, Severity severity) {
        return issues.stream().filter(i -> i.table == table && i.severity == severity).count();
    }

    public boolean hasErrors() {
        return count(Severity.ERROR) > 0;
    }

    /** Rows of the oxonium ion table paired with this residue or mod row */
    public List<Integer> getOxoniumRows(Table table, int row) {
        return oxoniumRowsByEntry.getOrDefault(table, Collections.emptyMap()).getOrDefault(row, Collections.emptyList());
    }

    /** Name of the residue or mod this oxonium ion row is paired with, or null if it is not paired */
    public String getPairedName(int oxoniumRow) {
        Entry e = oxoniumRow < oxoniumPairs.length ? oxoniumPairs[oxoniumRow] : null;
        return e == null ? null : e.def.name.trim();
    }

    /** Singly-protonated m/z of this oxonium ion row, or null if its composition or mass adjustment is not valid */
    public Double getOxoniumMz(int oxoniumRow) {
        return oxoniumRow < oxoniumMz.length ? oxoniumMz[oxoniumRow] : null;
    }

    private void add(Table table, int row, String column, Severity severity, String message) {
        issues.add(new Issue(table, row, column, severity, message));
    }

    private void collectEntries() {
        for (int i = 0; i < residues.size(); i++) {
            if (!residues.get(i).name.trim().isEmpty()) {
                entries.add(new Entry(Table.RESIDUES, i, residues.get(i)));
            }
        }
        for (int i = 0; i < mods.size(); i++) {
            if (!mods.get(i).name.trim().isEmpty()) {
                entries.add(new Entry(Table.MODS, i, mods.get(i)));
            }
        }
    }

    /** The residue or mod a name refers to, like {@code GlycanParser.findResidueName}: a name match before an alternate name match */
    private Entry resolve(String name, boolean residuesOnly) {
        String n = name.trim();
        if (n.isEmpty()) {
            return null;
        }
        for (Entry e : entries) {
            if ((!residuesOnly || e.table == Table.RESIDUES) && e.def.name.trim().equalsIgnoreCase(n)) {
                return e;
            }
        }
        for (Entry e : entries) {
            if (!residuesOnly || e.table == Table.RESIDUES) {
                for (String alt : e.def.alternateNameList()) {
                    if (alt.equalsIgnoreCase(n)) {
                        return e;
                    }
                }
            }
        }
        return null;
    }

    private void checkDefinitions(Table table, List<GlycanDefinition> defs) {
        boolean isMod = table == Table.MODS;
        for (int row = 0; row < defs.size(); row++) {
            GlycanDefinition d = defs.get(row);
            if (d.isBlank()) {
                continue;
            }
            String name = d.name.trim();
            if (name.isEmpty()) {
                add(table, row, COL_NAME, Severity.ERROR, "Name is required (or remove this row).");
            } else if (!VALID_NAME.matcher(name).matches()) {
                add(table, row, COL_NAME, Severity.ERROR, String.format("Name \"%s\" can only contain letters, digits, and underscores, "
                        + "otherwise compositions like %s(1) cannot refer to it. Put other spellings in Alternate names.", name, name));
            }

            if (d.mass == null) {
                add(table, row, COL_MASS, Severity.ERROR, "Mass is required: the monoisotopic mass in Da"
                        + (isMod ? " added by the modification." : " of the residue as part of a glycan (the monosaccharide minus H2O)."));
            } else if (!isMod && d.mass <= 0) {
                add(table, row, COL_MASS, Severity.ERROR, "Residue mass must be greater than 0.");
            }

            int charge = d.intrinsicCharge == null ? 0 : d.intrinsicCharge;
            if (isMod && charge < 0) {
                add(table, row, COL_INTRINSIC_CHARGE, Severity.ERROR, "Intrinsic charge must be 0 (none) or positive.");
                charge = 0;
            }

            String formula = d.elementalComposition.trim();
            if (formula.isEmpty()) {
                add(table, row, COL_ELEMENTAL, Severity.WARNING, "No elemental composition: chemical formulas of glycans "
                        + "containing " + (name.isEmpty() ? "it" : name) + " (e.g. for Skyline export) will be incomplete.");
            } else {
                String error = elementalCompositionError(formula);
                if (error != null) {
                    add(table, row, COL_ELEMENTAL, Severity.ERROR, error);
                } else if (d.mass != null) {
                    double expected = elementalMass(formula, charge);
                    if (Math.abs(expected - d.mass) > MASS_TOLERANCE) {
                        add(table, row, COL_MASS, Severity.WARNING, String.format(Locale.ROOT,
                                "Mass %s does not match the elemental composition %s (%.5f%s). Check both.",
                                OxoniumIonDefinition.formatNumber(d.mass), formula, expected,
                                charge > 0 ? String.format(" after removing %d H for the +%d intrinsic charge", charge, charge) : ""));
                    }
                }
            }

            if (isMod) {
                for (String required : d.requiredResidueList()) {
                    Entry e = resolve(required, true);
                    if (e == null) {
                        Entry mod = resolve(required, false);
                        add(table, row, COL_REQUIRED_RESIDUES, Severity.ERROR, mod != null
                                ? String.format("\"%s\" is a modification: modifications can only require residues.", required)
                                : String.format("Required residue \"%s\" is not a defined residue.", required));
                    }
                }
            }
        }
    }

    /** Duplicate names, and alternate names that are ambiguous or shadowed by a name */
    private void checkNames() {
        for (int i = 0; i < entries.size(); i++) {
            Entry a = entries.get(i);
            for (int j = 0; j < entries.size(); j++) {
                Entry b = entries.get(j);
                if (i == j) {
                    continue;
                }
                if (a.def.name.trim().equalsIgnoreCase(b.def.name.trim())) {
                    add(a.table, a.row, COL_NAME, Severity.ERROR, String.format("Name \"%s\" is also used by %s. Names must be unique (ignoring case).",
                            a.def.name.trim(), b.describe()));
                }
                for (String alt : a.def.alternateNameList()) {
                    if (alt.equalsIgnoreCase(b.def.name.trim())) {
                        add(a.table, a.row, COL_ALTERNATE_NAMES, Severity.WARNING, String.format(
                                "Alternate name \"%s\" is the name of %s, so it will always refer to %s.", alt, b.describe(), b.def.name.trim()));
                    } else if (b.def.alternateNameList().stream().anyMatch(alt::equalsIgnoreCase)
                            && !alt.equalsIgnoreCase(a.def.name.trim())) {
                        add(a.table, a.row, COL_ALTERNATE_NAMES, Severity.WARNING, String.format(
                                "Alternate name \"%s\" is also an alternate name of %s, so it is ambiguous.", alt, b.describe()));
                    }
                }
            }
        }
    }

    private void checkOxoniumIons() {
        Map<String, Integer> firstRowByKey = new HashMap<>();
        for (int row = 0; row < oxoniumIons.size(); row++) {
            OxoniumIonDefinition ion = oxoniumIons.get(row);
            if (ion.isBlank()) {
                continue;
            }
            Entry requirement = null;
            if (ion.requirement.trim().isEmpty()) {
                add(Table.OXONIUM, row, COL_REQUIREMENT, Severity.ERROR, "Choose the residue or modification this ion belongs to.");
            } else {
                requirement = resolve(ion.requirement, false);
                if (requirement == null) {
                    add(Table.OXONIUM, row, COL_REQUIREMENT, Severity.WARNING, String.format("\"%s\" is not a defined residue or modification, "
                            + "so this ion is not paired with anything and all tools will ignore it.", ion.requirement.trim()));
                } else {
                    oxoniumPairs[row] = requirement;
                    oxoniumRowsByEntry.get(requirement.table).computeIfAbsent(requirement.row, k -> new ArrayList<>()).add(row);
                }
            }

            if (ion.massAdjustment == null) {
                add(Table.OXONIUM, row, COL_MASS_ADJUSTMENT, Severity.ERROR, "Mass adjustment must be a number (0 for none).");
            }

            TreeMap<String, Integer> composition = null;
            if (ion.composition.trim().isEmpty()) {
                add(Table.OXONIUM, row, COL_COMPOSITION, Severity.ERROR, "Ion composition is required, e.g. HexNAc(1)Hex(1).");
            } else {
                Map<String, Integer> tokens = parseComposition(ion.composition);
                if (tokens == null) {
                    add(Table.OXONIUM, row, COL_COMPOSITION, Severity.ERROR, String.format("\"%s\" is not a valid composition: "
                            + "write each residue as Name(count) with a count of at least 1, e.g. HexNAc(1)Hex(1).", ion.composition.trim()));
                } else {
                    composition = new TreeMap<>();
                    List<String> unknown = new ArrayList<>();
                    double mass = 0;
                    Set<Entry> used = new HashSet<>();
                    for (Map.Entry<String, Integer> t : tokens.entrySet()) {
                        Entry e = resolve(t.getKey(), false);
                        if (e == null) {
                            unknown.add(t.getKey());
                        } else {
                            used.add(e);
                            composition.merge(e.def.name.trim(), t.getValue(), Integer::sum);
                            mass += (e.def.mass == null ? Double.NaN : e.def.mass) * t.getValue();
                        }
                    }
                    if (!unknown.isEmpty()) {
                        composition = null;
                        add(Table.OXONIUM, row, COL_COMPOSITION, Severity.WARNING, String.format("%s %s not defined, so all tools will ignore this ion.",
                                String.join(", ", unknown), unknown.size() == 1 ? "is" : "are"));
                    } else {
                        if (requirement != null && !used.contains(requirement)) {
                            add(Table.OXONIUM, row, COL_COMPOSITION, Severity.WARNING, String.format("The composition does not contain %s, "
                                    + "the %s this ion belongs to.", requirement.def.name.trim(), requirement.table.noun));
                        }
                        if (ion.massAdjustment != null && !Double.isNaN(mass)) {
                            oxoniumMz[row] = mass + ion.massAdjustment + GlycoMassLoader.PROTON_MASS;
                        }
                    }
                }
            }

            if (requirement != null && composition != null && ion.massAdjustment != null) {
                String key = requirement.def.name.trim() + "\t" + composition + "\t" + Math.round(ion.massAdjustment * 10000);
                Integer first = firstRowByKey.putIfAbsent(key, row);
                if (first != null) {
                    add(Table.OXONIUM, row, null, Severity.WARNING, String.format("Duplicate of row %d.", first + 1));
                }
            }
        }
    }

    private void checkMissingOxoniumIons(Table table, List<GlycanDefinition> defs) {
        for (int row = 0; row < defs.size(); row++) {
            String name = defs.get(row).name.trim();
            if (!name.isEmpty() && getOxoniumRows(table, row).isEmpty()) {
                add(table, row, COL_OXONIUM_IONS, Severity.INFO, String.format("No oxonium ions are defined for %s, so glycans with it get no "
                        + "%s-specific diagnostic ions. Use \"Add oxonium ion\" to define one if it produces any.", name, name));
            }
        }
    }

    /**
     * Residue names and counts of a {@code Name(count)} composition, in order, or null if it is not a valid composition
     * (including counts below 1). A {@code % mass} suffix is ignored, as the library does.
     */
    public static Map<String, Integer> parseComposition(String composition) {
        String s = composition.contains("%") ? composition.substring(0, composition.indexOf('%')) : composition;
        s = s.trim();
        if (s.isEmpty() || !s.endsWith(")")) {
            return null;
        }
        Map<String, Integer> tokens = new LinkedHashMap<>();
        for (String split : s.split("\\)")) {
            if (split.trim().isEmpty()) {
                return null;
            }
            Matcher m = COMPOSITION_TOKEN.matcher(split);
            if (!m.matches()) {
                return null;
            }
            int count;
            try {
                count = Integer.parseInt(m.group(2));
            } catch (NumberFormatException ex) {
                return null;
            }
            if (count < 1) {
                return null;
            }
            tokens.merge(m.group(1), count, Integer::sum);
        }
        return tokens;
    }

    /** Why this elemental composition cannot be used, or null if it is valid */
    public static String elementalCompositionError(String formula) {
        String f = formula.trim();
        if (!ELEMENTAL_FORMULA.matcher(f).matches()) {
            return String.format("\"%s\" is not a valid elemental composition: write each element symbol followed by its count, e.g. C6H10O5.", f);
        }
        Set<String> seen = new HashSet<>();
        Matcher m = ELEMENT_TOKEN.matcher(f);
        while (m.find()) {
            String element = m.group(1);
            if (!ElementalComposition.atomicMasses.containsKey(element)) {
                return String.format("\"%s\" in %s is not an element symbol.", element, f);
            }
            if (!seen.add(element)) {
                return String.format("%s appears more than once in %s: give each element once, with its total count.", element, f);
            }
            if (m.group(2).equals("0")) {
                return String.format("Element counts must be at least 1 (%s0 in %s).", element, f);
            }
        }
        return null;
    }

    /**
     * Monoisotopic mass of a valid elemental composition, minus one hydrogen per unit of intrinsic charge: a charged mod
     * (e.g. a sodium adduct) replaces protons, so its mass is the adduct minus the hydrogens it replaces.
     */
    public static double elementalMass(String formula, int intrinsicCharge) {
        double mass = 0;
        for (Map.Entry<String, Integer> e : new ElementalComposition(formula.trim()).getCompositionMap().entrySet()) {
            mass += MOST_ABUNDANT_ISOTOPE_MASSES.getOrDefault(e.getKey(), ElementalComposition.atomicMasses.getOrDefault(e.getKey(), 0.0)) * e.getValue();
        }
        return mass - intrinsicCharge * HYDROGEN_MASS;
    }

    /**
     * The monoisotopic mass of an element, its most abundant isotope's, as {@link #elementalMass} counts it; null for a
     * symbol that is not an element.
     */
    public static Double elementMass(String symbol) {
        final Double mass = MOST_ABUNDANT_ISOTOPE_MASSES.get(symbol);
        return mass != null ? mass : ElementalComposition.atomicMasses.get(symbol);
    }

    /**
     * Masses of the most abundant isotope of elements for which {@link ElementalComposition#atomicMasses} lists the
     * lightest one instead (e.g. 54Fe): monoisotopic masses, like the masses in the definition tables, use the most
     * abundant isotope.
     */
    private static final Map<String, Double> MOST_ABUNDANT_ISOTOPE_MASSES = new HashMap<>();

    static {
        MOST_ABUNDANT_ISOTOPE_MASSES.put("Li", 7.016003437);
        MOST_ABUNDANT_ISOTOPE_MASSES.put("Ti", 47.94794198);
        MOST_ABUNDANT_ISOTOPE_MASSES.put("Cr", 51.94050623);
        MOST_ABUNDANT_ISOTOPE_MASSES.put("Fe", 55.93493633);
        MOST_ABUNDANT_ISOTOPE_MASSES.put("Se", 79.9165218);
        MOST_ABUNDANT_ISOTOPE_MASSES.put("Mo", 97.90540482);
        MOST_ABUNDANT_ISOTOPE_MASSES.put("Hg", 201.9706434);
    }
}
