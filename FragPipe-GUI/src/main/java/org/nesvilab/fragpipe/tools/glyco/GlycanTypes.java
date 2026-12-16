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
import java.util.List;
import java.util.Locale;
import java.util.Objects;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.Severity;

/**
 * Glycan types: the categories GlycoReporter sorts glycans into, and FragViz shows. A type is defined by the amino
 * acids its glycans can be attached to and by ranges of counts of glycan residues and modifications. They are set on
 * the Glyco tab ({@code glyco.glycan_types} in workflows) and given to GlycoReporter and FragViz as
 * {@code --glycan-types <value>} when they differ from the defaults ({@link #DEFAULT}).
 *
 * <h2>Compact form</h2>
 * <pre>
 * types       = type *( ";" type )
 * type        = name "[" sites "]" *requirement
 * name        = the type's name in reports: any text without ; [ ] " or line breaks, not Unknown or Unmodified
 * sites       = amino acid letters, e.g. N, or ST for S and T; empty for any residue
 * requirement = residues "(" range ")"
 * residues    = "*" | residue-name *( "+" residue-name )
 * range       = n | n "-" m | n "+"          (exactly n, n to m, n or more)
 * </pre>
 * The defaults: {@value #DEFAULT}. Whitespace and commas between requirements, and around names and numbers inside
 * them, are ignored; the canonical form ({@link #format(List)}) has none.
 *
 * <h2>Matching</h2>
 * <ul>
 *   <li>The types are tried in order and a glycan takes the first type it matches. A glycan that matches none is
 *   reported as {@value #UNKNOWN}; {@value #UNMODIFIED} is the category of peptides without a glycan. Both names are
 *   reserved.</li>
 *   <li>A glycan matches a type when it is attached to one of the type's sites (any residue if it has none; a glycan
 *   whose residue is not known is matched on its composition alone) and its composition meets every requirement.</li>
 *   <li>A requirement counts the residues and modifications it names, together: {@code NeuAc+NeuGc(1+)} is "NeuAc plus
 *   NeuGc is at least 1". Names are those of the glycan definitions (residues and modifications), or their
 *   alternate names, matched ignoring case. A name that is not defined counts 0.</li>
 *   <li>{@code *} counts every residue and modification that no other requirement of the type names:
 *   {@code HexNAc(0-2)Hex(0-3)*(0)} is "at most 2 HexNAc, at most 3 Hex, and nothing else".</li>
 *   <li>A type without requirements matches every glycan on its sites.</li>
 * </ul>
 * The defaults reproduce GlycoReporter's built-in classification, with one difference: a glycan on an amino acid
 * other than N, S or T matches no type, where GlycoReporter's built-in rules treat it as an N-glycan.
 */
public final class GlycanTypes {

    /** The built-in glycan types, in their canonical compact form. */
    public static final String DEFAULT = "Sialofucosylated[N]NeuAc+NeuGc(1+)Fuc(1+);Sialylated[N]NeuAc+NeuGc(1+);"
            + "Fucosylated[N]Fuc(1+);Phosphomannose[N]Phospho(1+);Truncated[N]HexNAc(0-2)Hex(0-3)*(0);"
            + "Oligomannose[N]HexNAc(0-2)Hex(4+);Complex/Hybrid[N];O-glycan[ST]";
    /** The category of a glycan that matches no type. */
    public static final String UNKNOWN = "Unknown";
    /** The category of a peptide without a glycan. */
    public static final String UNMODIFIED = "Unmodified";
    /** Stands for every residue and modification no other requirement of a type names. */
    public static final String OTHER = "*";
    /** Separates the types of the compact form. */
    public static final char TYPE_SEPARATOR = ';';
    /** Characters a type's name cannot contain: they delimit the compact form, or break a command line. */
    static final String NAME_FORBIDDEN = ";[]\"";
    /** The 20 standard amino acids: a site letter outside them gets a warning. */
    static final String AMINO_ACIDS = "ACDEFGHIKLMNPQRSTVWY";

    private static final Pattern RESIDUE_NAME = Pattern.compile("\\w+");
    private static final Pattern RANGE = Pattern.compile("(\\d{1,6})(?:\\s*(-)\\s*(\\d{1,6})|\\s*(\\+))?");

    private GlycanTypes() {
    }

    /** One glycan type as entered: its name, sites, and requirements, as text (possibly not valid). */
    public static final class GlycanType {
        public String name = "";
        public String sites = "";
        public String requirements = "";

        public GlycanType() {
        }

        public GlycanType(String name, String sites, String requirements) {
            this.name = name == null ? "" : name;
            this.sites = sites == null ? "" : sites;
            this.requirements = requirements == null ? "" : requirements;
        }

        public GlycanType copy() {
            return new GlycanType(name, sites, requirements);
        }

        /** Nothing entered: blank rows are not saved. */
        public boolean isBlank() {
            return name.trim().isEmpty() && sites.trim().isEmpty() && requirements.trim().isEmpty();
        }

        @Override
        public boolean equals(Object o) {
            if (!(o instanceof GlycanType)) {
                return false;
            }
            GlycanType t = (GlycanType) o;
            return name.equals(t.name) && sites.equals(t.sites) && requirements.equals(t.requirements);
        }

        @Override
        public int hashCode() {
            return Objects.hash(name, sites, requirements);
        }

        @Override
        public String toString() {
            return name + "[" + sites + "]" + requirements;
        }
    }

    /** One requirement: the count of the residues it names (none for {@link #OTHER}), from {@code min} to {@code max}. */
    public static final class Requirement {
        /** The names counted together; empty for {@link #OTHER}. */
        public final List<String> residues;
        public final int min;
        /** null: no upper limit */
        public final Integer max;

        Requirement(List<String> residues, int min, Integer max) {
            this.residues = Collections.unmodifiableList(residues);
            this.min = min;
            this.max = max;
        }

        public boolean isOther() {
            return residues.isEmpty();
        }

        /** Canonical form, e.g. {@code NeuAc+NeuGc(1+)} */
        public String format() {
            String range = max == null ? min + "+" : max == min ? String.valueOf(min) : min + "-" + max;
            return (isOther() ? OTHER : String.join("+", residues)) + "(" + range + ")";
        }

        /** In words, e.g. "NeuAc + NeuGc ≥ 1", "no other residues or modifications" */
        public String describe() {
            if (isOther()) {
                String what = "other residues or modifications";
                if (max != null && max == 0) {
                    return "no " + what;
                }
                return describeRange(what + " (in all)");
            }
            String what = String.join(" + ", residues);
            if (max != null && max == 0) {
                return "no " + what;
            }
            return describeRange(what);
        }

        private String describeRange(String what) {
            if (max == null) {
                return min == 0 ? what + ": any number" : what + " ≥ " + min;
            }
            if (max == min) {
                return what + " = " + min;
            }
            if (min == 0) {
                return what + " ≤ " + max;
            }
            return what + " " + min + " to " + max;
        }
    }

    /** The built-in glycan types, in order. */
    public static List<GlycanType> defaults() {
        return parse(DEFAULT);
    }

    /**
     * The types of a compact value, as entered: split at {@code ;} and line breaks, blank parts skipped. Only the
     * {@code [sites]} of each type is required here; {@link GlycanTypesCheck} checks the rest.
     *
     * @throws IllegalArgumentException a type without its {@code [sites]}
     */
    public static List<GlycanType> parse(String value) {
        List<GlycanType> types = new ArrayList<>();
        if (value == null) {
            return types;
        }
        for (String part : value.split("[;\\r\\n]+")) {
            if (!part.trim().isEmpty()) {
                types.add(parseType(part));
            }
        }
        return types;
    }

    /** One type of the compact form, {@code name[sites]requirements}, with the requirements as written. */
    static GlycanType parseType(String part) {
        final int open = part.indexOf('[');
        final int close = open < 0 ? -1 : part.indexOf(']', open + 1);
        if (open < 0 || close < 0) {
            throw new IllegalArgumentException("\"" + part.trim() + "\" has no [sites] after its name: write [N], [ST], "
                    + "or [] for any residue, e.g. Fucosylated[N]Fuc(1+)");
        }
        return new GlycanType(part.substring(0, open).trim(), part.substring(open + 1, close).trim(),
                part.substring(close + 1).trim());
    }

    /**
     * The sites as uppercase letters, each once, in the order given: {@code "s, t"} is {@code ST}. Empty for any residue.
     *
     * @throws IllegalArgumentException a character that is not a letter (other than spaces and commas)
     */
    public static String parseSites(String text) {
        StringBuilder sb = new StringBuilder();
        for (char c : (text == null ? "" : text).toCharArray()) {
            if (Character.isWhitespace(c) || c == ',') {
                continue;
            }
            char upper = Character.toUpperCase(c);
            if (upper < 'A' || upper > 'Z') {
                throw new IllegalArgumentException("\"" + c + "\" is not an amino acid letter. Write the letters of the "
                        + "residues the glycans are attached to, e.g. N, or ST for S and T.");
            }
            if (sb.indexOf(String.valueOf(upper)) < 0) {
                sb.append(upper);
            }
        }
        return sb.toString();
    }

    /**
     * The requirements of a type, e.g. {@code NeuAc+NeuGc(1+) Fuc(1+)}. Whitespace and commas between them are ignored.
     *
     * @throws IllegalArgumentException the first requirement that is not valid, said in words
     */
    public static List<Requirement> parseRequirements(String text) {
        final String s = text == null ? "" : text;
        List<Requirement> list = new ArrayList<>();
        int i = 0;
        while (true) {
            while (i < s.length() && (Character.isWhitespace(s.charAt(i)) || s.charAt(i) == ',')) {
                i++;
            }
            if (i >= s.length()) {
                return list;
            }
            final int open = s.indexOf('(', i);
            if (open < 0) {
                throw new IllegalArgumentException("\"" + s.substring(i).trim() + "\" has no count after it: write the "
                        + "count range in brackets, e.g. Fuc(1+) for 1 or more Fuc.");
            }
            final int close = s.indexOf(')', open + 1);
            if (close < 0) {
                throw new IllegalArgumentException("\"" + s.substring(i).trim() + "\" has no closing bracket.");
            }
            list.add(requirement(s.substring(i, open), s.substring(open + 1, close)));
            i = close + 1;
        }
    }

    private static Requirement requirement(String namesText, String rangeText) {
        final String names = namesText.trim();
        if (names.isEmpty()) {
            throw new IllegalArgumentException("(" + rangeText.trim() + ") has no residue name before it, e.g. Fuc("
                    + rangeText.trim() + ").");
        }
        List<String> residues = new ArrayList<>();
        if (!names.equals(OTHER)) {
            for (String name : names.split("\\+", -1)) {
                final String n = name.trim();
                if (n.equals(OTHER)) {
                    throw new IllegalArgumentException("* counts every residue the other requirements do not name, so it "
                            + "stands alone: write *(" + rangeText.trim() + ").");
                }
                if (!RESIDUE_NAME.matcher(n).matches()) {
                    throw new IllegalArgumentException(n.isEmpty()
                            ? "\"" + names + "\" has a + with no name beside it."
                            : "\"" + n + "\" is not a residue or modification name: names have letters, digits, and "
                            + "underscores only. Join names counted together with +, e.g. NeuAc+NeuGc(1+).");
                }
                residues.add(n);
            }
        }
        final Matcher m = RANGE.matcher(rangeText.trim());
        if (!m.matches()) {
            throw new IllegalArgumentException("(" + rangeText.trim() + ") is not a count range: write (2) for exactly 2, "
                    + "(1-3) for 1 to 3, or (1+) for 1 or more.");
        }
        final int min = Integer.parseInt(m.group(1));
        final Integer max = m.group(4) != null ? null : m.group(2) != null ? Integer.valueOf(m.group(3)) : Integer.valueOf(min);
        if (max != null && max < min) {
            throw new IllegalArgumentException("(" + rangeText.trim() + ") goes from " + min + " down to " + max
                    + ": write the smaller count first.");
        }
        return new Requirement(residues, min, max);
    }

    /** The requirements as the editor shows them: each in its canonical form, a space apart. */
    public static String requirementsText(List<Requirement> requirements) {
        return requirements.stream().map(Requirement::format).collect(Collectors.joining(" "));
    }

    /**
     * The canonical compact form of a valid type: the name trimmed, the sites as {@link #parseSites} gives them, and the
     * requirements as {@link Requirement#format} gives them.
     *
     * @throws IllegalArgumentException the type is not valid
     */
    public static String format(GlycanType type) {
        final String name = type.name.trim();
        final String nameError = nameError(name);
        if (nameError != null) {
            throw new IllegalArgumentException(nameError);
        }
        return name + "[" + parseSites(type.sites) + "]"
                + parseRequirements(type.requirements).stream().map(Requirement::format).collect(Collectors.joining());
    }

    /**
     * The canonical compact form of the types, blank ones skipped.
     *
     * @throws IllegalArgumentException a type that is not valid
     */
    public static String format(List<GlycanType> types) {
        return types.stream().filter(t -> !t.isBlank()).map(GlycanTypes::format)
                .collect(Collectors.joining(String.valueOf(TYPE_SEPARATOR)));
    }

    /** What is wrong with a type's name, or null if nothing is. */
    public static String nameError(String name) {
        final String n = name == null ? "" : name.trim();
        if (n.isEmpty()) {
            return "Required: the name of the glycan type, as reports will show it.";
        }
        for (char c : n.toCharArray()) {
            if (NAME_FORBIDDEN.indexOf(c) >= 0 || c == '\t' || c == '\r' || c == '\n') {
                return "A name cannot contain ; [ ] or \" (they separate the parts of the glycan types parameter).";
            }
        }
        if (n.equalsIgnoreCase(UNKNOWN) || n.equalsIgnoreCase(UNMODIFIED)) {
            return "\"" + UNKNOWN + "\" is used for glycans that match no type, and \"" + UNMODIFIED + "\" for peptides "
                    + "without a glycan: choose another name.";
        }
        return null;
    }

    /** The sites in words: "N", "S or T", "any residue". */
    public static String describeSites(String sites) {
        final String s;
        try {
            s = parseSites(sites);
        } catch (IllegalArgumentException ex) {
            return sites;
        }
        if (s.isEmpty()) {
            return "any residue";
        }
        List<String> letters = s.chars().mapToObj(c -> String.valueOf((char) c)).collect(Collectors.toList());
        if (letters.size() == 1) {
            return letters.get(0);
        }
        return String.join(", ", letters.subList(0, letters.size() - 1)) + " or " + letters.get(letters.size() - 1);
    }

    /**
     * The type in words, e.g. "On N, with NeuAc + NeuGc ≥ 1 and Fuc ≥ 1", or null if its sites or requirements are not
     * valid.
     */
    public static String describe(GlycanType type) {
        final List<Requirement> requirements;
        try {
            parseSites(type.sites);
            requirements = parseRequirements(type.requirements);
        } catch (IllegalArgumentException ex) {
            return null;
        }
        final String on = "On " + describeSites(type.sites);
        if (requirements.isEmpty()) {
            return on + ", any composition";
        }
        List<String> parts = requirements.stream().map(Requirement::describe).collect(Collectors.toList());
        final String joined = parts.size() == 1 ? parts.get(0)
                : String.join(", ", parts.subList(0, parts.size() - 1)) + " and " + parts.get(parts.size() - 1);
        return on + ", with " + joined;
    }

    /** Whether a {@code glyco.glycan_types} value means the built-in types: empty, or the defaults as written. */
    public static boolean isDefault(String value) {
        if (value == null || value.trim().isEmpty()) {
            return true;
        }
        try {
            return DEFAULT.equals(format(parse(value)));
        } catch (IllegalArgumentException ex) {
            return false;
        }
    }

    /**
     * What GlycoReporter and FragViz are given as {@code --glycan-types}: null for the built-in types (the value is
     * empty or the defaults), else the canonical compact form.
     *
     * @throws IllegalArgumentException the value has errors, or no types: the message names the first error
     */
    public static String toArgument(String value) {
        if (isDefault(value)) {
            return null;
        }
        final List<GlycanType> types = parse(value);
        final GlycanTypesCheck check = GlycanTypesCheck.run(types, null);
        if (check.hasErrors()) {
            GlycanTypesCheck.Issue first = check.getIssues().stream().filter(i -> i.severity == Severity.ERROR)
                    .findFirst().orElseThrow(IllegalStateException::new);
            throw new IllegalArgumentException(String.format(Locale.ROOT, "Glycan type %d%s: %s", first.row + 1,
                    types.get(first.row).name.trim().isEmpty() ? "" : " (" + types.get(first.row).name.trim() + ")",
                    first.message));
        }
        if (types.stream().allMatch(GlycanType::isBlank)) {
            throw new IllegalArgumentException("No glycan types are defined.");
        }
        return format(types);
    }
}
