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

import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Set;
import java.util.TreeSet;
import java.util.regex.Pattern;
import java.util.regex.PatternSyntaxException;
import java.util.stream.Collectors;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.Severity;

/**
 * The sites of an MSFragger mass offset (the {@code aa=} field of a detailed mass offset), read and checked the way
 * MSFragger reads them ({@code SearchParameters.parseModSites}, {@code getModSites} and
 * {@code SequonUtils.compileSequon}), so that problems are reported while editing instead of stopping the search.
 * <p>A site specification is a run of:
 * <ul>
 *   <li>residues {@code A-Z}, and {@code *} for any residue;</li>
 *   <li>terminal sites: {@code n} (peptide N-terminus), {@code c} (peptide C-terminus), {@code [} (protein
 *   N-terminus) or {@code ]} (protein C-terminus) followed by a residue, or by {@code ^} for any residue;</li>
 *   <li>{@code {regex}} sequons: the offset is placed on the residue matched by the regex's first capture group, or
 *   on the first residue of the match if there is none;</li>
 *   <li>{@code (name)} extended (non-canonical) amino acids;</li>
 *   <li>{@code -}: also allow matches with the offset not localized to any of the sites.</li>
 * </ul>
 * An empty specification allows the offset anywhere, localized or not.
 */
public final class OffsetSites {

    /** MSFragger's {@code SequonUtils.MAX_SEQUON_REGEX_LEN} */
    public static final int MAX_SEQUON_LENGTH = 64;
    public static final String ALL_RESIDUES = "ACDEFGHIKLMNPQRSTVWY";

    public enum TokenType {
        /** A residue A-Z, e.g. {@code S} */
        RESIDUE,
        /** {@code *}: any residue */
        ANY_RESIDUE,
        /** A terminal qualifier and its residue or {@code ^}, e.g. {@code nK} or {@code [^} */
        TERMINAL,
        /** A {@code {regex}} sequon */
        SEQUON,
        /** An extended amino acid, e.g. {@code (t1)} */
        EXTENDED_AA,
        /** {@code -}: also allow unlocalized matches */
        UNLOCALIZED,
        /** Anything MSFragger cannot read */
        INVALID
    }

    public static final class Token {
        public final TokenType type;
        /** The token as written, e.g. {@code K}, {@code nK}, {@code {N[^P][ST]}}, {@code (t1)} */
        public final String text;

        Token(TokenType type, String text) {
            this.type = type;
            this.text = text;
        }

        /** The residue of a {@link TokenType#RESIDUE} or {@link TokenType#TERMINAL} token ({@code ^} for any residue) */
        public char residue() {
            return type == TokenType.TERMINAL ? text.charAt(text.length() - 1) : text.charAt(0);
        }

        /** The qualifier of a {@link TokenType#TERMINAL} token: one of {@code n c [ ]} */
        public char terminal() {
            return text.charAt(0);
        }

        /** The regex of a {@link TokenType#SEQUON} token, without its braces */
        public String regex() {
            return text.substring(1, text.length() - 1);
        }

        @Override
        public String toString() {
            return type + ":" + text;
        }
    }

    /** A problem with a site specification */
    public static final class Problem {
        public final Severity severity;
        public final String message;

        Problem(Severity severity, String message) {
            this.severity = severity;
            this.message = message;
        }

        @Override
        public String toString() {
            return severity + ": " + message;
        }
    }

    private OffsetSites() {
    }

    /** Whitespace never means anything in a site specification (and MSFragger would read it as a residue) */
    public static String clean(String spec) {
        return spec == null ? "" : spec.replaceAll("\\s+", "");
    }

    /** Split a site specification into its parts. Never fails: what cannot be read becomes an {@link TokenType#INVALID} token. */
    public static List<Token> tokenize(String spec) {
        spec = clean(spec);
        List<Token> tokens = new ArrayList<>();
        int i = 0;
        while (i < spec.length()) {
            char c = spec.charAt(i);
            if (c == '{') {
                int end = matchingBrace(spec, i);
                if (end < 0) {
                    tokens.add(new Token(TokenType.INVALID, spec.substring(i)));
                    break;
                }
                tokens.add(new Token(TokenType.SEQUON, spec.substring(i, end + 1)));
                i = end + 1;
            } else if (c == '(') {
                int end = spec.indexOf(')', i);
                if (end < 0) {
                    tokens.add(new Token(TokenType.INVALID, spec.substring(i)));
                    break;
                }
                String name = spec.substring(i + 1, end);
                tokens.add(new Token(name.matches("\\w+") ? TokenType.EXTENDED_AA : TokenType.INVALID, spec.substring(i, end + 1)));
                i = end + 1;
            } else if (c == 'n' || c == 'c' || c == '[' || c == ']') {
                if (i + 1 < spec.length() && isTerminalTarget(spec.charAt(i + 1))) {
                    tokens.add(new Token(TokenType.TERMINAL, spec.substring(i, i + 2)));
                    i += 2;
                } else {
                    tokens.add(new Token(TokenType.INVALID, String.valueOf(c)));
                    i++;
                }
            } else if (c >= 'A' && c <= 'Z') {
                tokens.add(new Token(TokenType.RESIDUE, String.valueOf(c)));
                i++;
            } else if (c == '*') {
                tokens.add(new Token(TokenType.ANY_RESIDUE, "*"));
                i++;
            } else if (c == '-') {
                tokens.add(new Token(TokenType.UNLOCALIZED, "-"));
                i++;
            } else {
                tokens.add(new Token(TokenType.INVALID, String.valueOf(c)));
                i++;
            }
        }
        return tokens;
    }

    private static boolean isTerminalTarget(char c) {
        return (c >= 'A' && c <= 'Z') || c == '^' || c == '*';
    }

    /** Index of the '}' closing the '{' at {@code open}, counting nested braces (regex quantifiers like {2}), or -1 */
    private static int matchingBrace(String s, int open) {
        int depth = 0;
        for (int j = open; j < s.length(); j++) {
            char c = s.charAt(j);
            if (c == '{') {
                depth++;
            } else if (c == '}' && --depth == 0) {
                return j;
            }
        }
        return -1;
    }

    /**
     * Check a site specification as MSFragger will read it.
     * @param extendedAas names of the defined extended amino acids (for {@code (name)} sites), or null to not check them
     */
    public static List<Problem> check(String spec, Set<String> extendedAas) {
        List<Problem> problems = new ArrayList<>();
        String raw = spec == null ? "" : spec;
        if (raw.contains(";")) {
            problems.add(new Problem(Severity.ERROR, "';' cannot be used in sites: it separates mass offsets."));
        }
        for (Token t : tokenize(raw)) {
            switch (t.type) {
                case INVALID:
                    problems.add(new Problem(Severity.ERROR, invalidTokenMessage(t.text)));
                    break;
                case SEQUON:
                    problems.addAll(checkSequon(t.regex()));
                    break;
                case EXTENDED_AA:
                    String name = t.text.substring(1, t.text.length() - 1);
                    if (extendedAas != null && !extendedAas.contains(name)) {
                        problems.add(new Problem(Severity.ERROR, "Extended amino acid '" + name + "' is not defined in "
                                + "'Non-natural Amino Acids' (Advanced options): MSFragger stops at unknown amino acids."));
                    }
                    break;
                default:
                    break;
            }
        }
        return problems;
    }

    private static String invalidTokenMessage(String text) {
        switch (text) {
            case "n":
            case "c":
            case "[":
            case "]":
                return "'" + text + "' must be followed by the residue at that terminus, or ^ for any residue, e.g. " + text + "K or " + text + "^.";
            case "^":
                return "'^' (any residue at a terminus) must follow a terminus: n^, c^, [^ or ]^. Use * for any residue.";
            case "_":
            case ")":
                return "'" + text + "' cannot be used outside a {regex} sequon: it ends the sites field of the offset.";
            case "}":
                return "'}' without a matching '{'.";
            default:
                if (text.startsWith("{")) {
                    return "Unbalanced braces: '{' without a matching '}'.";
                }
                if (text.startsWith("(")) {
                    return text.endsWith(")") ? "'" + text + "' is not an extended amino acid name (letters, digits and _ only)."
                            : "'(' without a matching ')'.";
                }
                char c = text.charAt(0);
                if (c >= 'a' && c <= 'z') {
                    return "'" + text + "': residues must be uppercase. Lowercase is only allowed for n (peptide N-terminus) and c (peptide C-terminus).";
                }
                return "'" + text + "' is not a residue, terminus, or sequon. Put regular expressions in braces, e.g. {N[^P][ST]}.";
        }
    }

    /** Problems with one sequon regex (the text between the braces), as MSFragger's {@code SequonUtils.compileSequon} sees them */
    public static List<Problem> checkSequon(String regex) {
        List<Problem> problems = new ArrayList<>();
        if (regex.isEmpty()) {
            problems.add(new Problem(Severity.ERROR, "Empty sequon {}: put a regular expression between the braces, e.g. {N[^P][ST]}."));
            return problems;
        }
        if (regex.length() > MAX_SEQUON_LENGTH) {
            problems.add(new Problem(Severity.ERROR, "Sequon is too long: at most " + MAX_SEQUON_LENGTH + " characters."));
        }
        if (containsAnchor(regex)) {
            problems.add(new Problem(Severity.ERROR, "Sequon {" + regex + "} contains a ^ or $ anchor: sequons are matched inside the "
                    + "protein sequence and cannot be anchored. Use n, c, [ or ] sites for termini ([^P] is fine: ^ negates a class)."));
        }
        try {
            Pattern.compile(regex);
        } catch (PatternSyntaxException e) {
            problems.add(new Problem(Severity.ERROR, "Sequon {" + regex + "} is not a valid regular expression: " + e.getDescription()
                    + (e.getIndex() >= 0 ? " (at position " + (e.getIndex() + 1) + ")" : "") + "."));
        }
        if (regex.contains("(?<=") || regex.contains("(?<!")) {
            problems.add(new Problem(Severity.WARNING, "Sequon {" + regex + "} uses a look-behind, which cannot see residues before the match "
                    + "and will likely never match. Mark a later residue with a capture group instead, e.g. {[ST].(N)}."));
        }
        return problems;
    }

    /** True if the regex has a '^' or '$' anchor outside a character class (MSFragger's {@code sequonContainsAnchor}) */
    static boolean containsAnchor(String regex) {
        int classDepth = 0;
        for (int i = 0; i < regex.length(); i++) {
            char c = regex.charAt(i);
            if (c == '\\') {
                i++;
                continue;
            }
            if (c == '[') {
                classDepth++;
            } else if (c == ']' && classDepth > 0) {
                classDepth--;
            } else if (classDepth == 0 && (c == '^' || c == '$')) {
                return true;
            }
        }
        return false;
    }

    /** True if the specification has no errors */
    public static boolean isValid(String spec) {
        return check(spec, null).stream().noneMatch(p -> p.severity == Severity.ERROR);
    }

    public static boolean hasSequon(String spec) {
        return tokenize(spec).stream().anyMatch(t -> t.type == TokenType.SEQUON);
    }

    /** True if the specification includes '-' (outside a sequon): the offset may also be matched unlocalized */
    public static boolean allowsUnlocalized(String spec) {
        return tokenize(spec).stream().anyMatch(t -> t.type == TokenType.UNLOCALIZED);
    }

    /**
     * The residues a sequon can place the offset on: those its first capture group can start with, or, without a
     * capture group, those the regex can start with. A best guess from the regex text: empty when it cannot tell.
     */
    public static Set<Character> sequonMarkedResidues(String regex) {
        int start = 0;
        int groupStart = firstCaptureGroup(regex);
        if (groupStart >= 0) {
            start = groupStart;
        }
        Set<Character> residues = new TreeSet<>();
        firstAtoms(regex, start, residues);
        return residues;
    }

    /** Index just inside the first capturing '(' of the regex, or -1 */
    private static int firstCaptureGroup(String regex) {
        for (int i = 0; i < regex.length(); i++) {
            char c = regex.charAt(i);
            if (c == '\\') {
                i++;
            } else if (c == '[') {
                i = classEnd(regex, i);
            } else if (c == '(' && (i + 1 >= regex.length() || regex.charAt(i + 1) != '?')) {
                return i + 1;
            }
        }
        return -1;
    }

    /** Index of the ']' closing the class opened at {@code open} */
    private static int classEnd(String regex, int open) {
        int i = open + 1;
        if (i < regex.length() && regex.charAt(i) == '^') {
            i++;
        }
        if (i < regex.length() && regex.charAt(i) == ']') {
            i++;
        }
        int depth = 1;
        for (; i < regex.length(); i++) {
            char c = regex.charAt(i);
            if (c == '\\') {
                i++;
            } else if (c == '[') {
                depth++;
            } else if (c == ']' && --depth == 0) {
                return i;
            }
        }
        return regex.length() - 1;
    }

    /** Add the residues the regex can match first from {@code pos} (each alternative of a group), up to the group's end */
    private static void firstAtoms(String regex, int pos, Set<Character> out) {
        while (pos < regex.length()) {
            int next = firstAtom(regex, pos, out);
            // look for an alternative ('|') at the same depth before the group closes
            int depth = 0;
            int i = next;
            boolean alternative = false;
            for (; i < regex.length(); i++) {
                char c = regex.charAt(i);
                if (c == '\\') {
                    i++;
                } else if (c == '[') {
                    i = classEnd(regex, i);
                } else if (c == '(') {
                    depth++;
                } else if (c == ')') {
                    if (depth == 0) {
                        return;
                    }
                    depth--;
                } else if (c == '|' && depth == 0) {
                    alternative = true;
                    break;
                }
            }
            if (!alternative) {
                return;
            }
            pos = i + 1;
        }
    }

    /** Add the residues of the atom at {@code pos}; returns the index after it */
    private static int firstAtom(String regex, int pos, Set<Character> out) {
        if (pos >= regex.length()) {
            return pos;
        }
        char c = regex.charAt(pos);
        if (Character.isLetter(c)) {
            char u = Character.toUpperCase(c);
            if (u >= 'A' && u <= 'Z') {
                out.add(u);
            }
            return pos + 1;
        }
        if (c == '[') {
            int end = classEnd(regex, pos);
            out.addAll(classResidues(regex.substring(pos + 1, end)));
            return end + 1;
        }
        if (c == '(') {
            int inner = pos + 1;
            if (regex.startsWith("?:", inner)) {
                inner += 2;
            } else if (regex.startsWith("?", inner)) {
                // look-around or flags: cannot tell
                addAll(out);
                return pos + 1;
            }
            firstAtoms(regex, inner, out);
            return pos + 1;
        }
        // '.', escapes such as \w, or anything else: any residue
        addAll(out);
        return pos + 1;
    }

    private static void addAll(Set<Character> out) {
        for (char r : ALL_RESIDUES.toCharArray()) {
            out.add(r);
        }
    }

    /** Residues matched by the contents of a character class, e.g. "ST", "^P", "A-Z" */
    private static Set<Character> classResidues(String content) {
        boolean negated = content.startsWith("^");
        if (negated) {
            content = content.substring(1);
        }
        Set<Character> listed = new TreeSet<>();
        for (int i = 0; i < content.length(); i++) {
            char c = Character.toUpperCase(content.charAt(i));
            if (c == '\\' || c == '[') {
                // escapes and nested classes: cannot tell
                Set<Character> all = new TreeSet<>();
                addAll(all);
                return all;
            }
            if (i + 2 < content.length() && content.charAt(i + 1) == '-') {
                char to = Character.toUpperCase(content.charAt(i + 2));
                for (char r = c; r <= to; r++) {
                    listed.add(r);
                }
                i += 2;
            } else {
                listed.add(c);
            }
        }
        Set<Character> result = new TreeSet<>();
        for (char r : ALL_RESIDUES.toCharArray()) {
            if (listed.contains(r) != negated) {
                result.add(r);
            }
        }
        return result;
    }

    /**
     * The residues and termini the offset can be placed on, for tools that do not read sequons (PTMProphet, Skyline,
     * SDRF): residues as listed, terminal sites as written (e.g. n^, nK), and for each sequon the residues it can mark.
     * Empty or {@code *}: any residue.
     */
    public static String residuesAndTermini(String spec) {
        StringBuilder sb = new StringBuilder();
        boolean any = false;
        boolean sitesGiven = false;
        for (Token t : tokenize(spec)) {
            switch (t.type) {
                case RESIDUE:
                case TERMINAL:
                    sb.append(t.text);
                    sitesGiven = true;
                    break;
                case ANY_RESIDUE:
                    any = true;
                    sitesGiven = true;
                    break;
                case SEQUON:
                    Set<Character> marked = sequonMarkedResidues(t.regex());
                    if (marked.isEmpty() || marked.size() >= ALL_RESIDUES.length()) {
                        any = true;
                    } else {
                        marked.forEach(sb::append);
                    }
                    sitesGiven = true;
                    break;
                default:
                    break;
            }
        }
        if (!sitesGiven || any) {
            return "*";
        }
        // drop repeated residues, keep order
        Set<String> unique = new LinkedHashSet<>();
        for (Token t : tokenize(sb.toString())) {
            unique.add(t.text);
        }
        return String.join("", unique);
    }

    /** The residues the offset can be placed on, as single letters (no termini): every residue for {@code *} or no sites */
    public static String residues(String spec) {
        String r = residuesAndTermini(spec);
        if (r.equals("*")) {
            return ALL_RESIDUES;
        }
        Set<Character> set = new LinkedHashSet<>();
        for (Token t : tokenize(r)) {
            char res = t.residue();
            if (t.type == TokenType.TERMINAL && res == '^') {
                continue;
            }
            if (res >= 'A' && res <= 'Z') {
                set.add(res);
            }
        }
        return set.stream().map(String::valueOf).collect(Collectors.joining());
    }

    /** The regexes of the sequons, in order */
    public static List<String> sequons(String spec) {
        List<String> out = new ArrayList<>();
        for (Token t : tokenize(spec)) {
            if (t.type == TokenType.SEQUON) {
                out.add(t.regex());
            }
        }
        return out.isEmpty() ? Collections.emptyList() : out;
    }

    /** A plain-language description, e.g. "S, T; also unlocalized" or "N in sequon N[^P][ST]" */
    public static String describe(String spec) {
        List<Token> tokens = tokenize(spec);
        if (tokens.isEmpty()) {
            return "anywhere (any residue, or not localized)";
        }
        List<String> parts = new ArrayList<>();
        List<String> residues = new ArrayList<>();
        boolean unlocalized = false;
        for (Token t : tokens) {
            switch (t.type) {
                case RESIDUE:
                    residues.add(t.text);
                    break;
                case ANY_RESIDUE:
                    parts.add("any residue");
                    break;
                case TERMINAL:
                    parts.add(describeTerminal(t));
                    break;
                case SEQUON:
                    Set<Character> marked = sequonMarkedResidues(t.regex());
                    String on = marked.isEmpty() || marked.size() >= ALL_RESIDUES.length() ? "the matched residue"
                            : marked.stream().map(String::valueOf).collect(Collectors.joining("/"));
                    parts.add(on + " in sequon " + t.regex());
                    break;
                case EXTENDED_AA:
                    parts.add("extended residue " + t.text.substring(1, t.text.length() - 1));
                    break;
                case UNLOCALIZED:
                    unlocalized = true;
                    break;
                default:
                    parts.add("'" + t.text + "' (invalid)");
            }
        }
        if (!residues.isEmpty()) {
            parts.add(0, String.join(", ", residues));
        }
        String s = String.join("; ", parts);
        if (unlocalized) {
            s = s.isEmpty() ? "anywhere, not localized" : s + "; also unlocalized";
        }
        return s;
    }

    private static String describeTerminal(Token t) {
        String where;
        switch (t.terminal()) {
            case 'n':
                where = "peptide N-terminus";
                break;
            case 'c':
                where = "peptide C-terminus";
                break;
            case '[':
                where = "protein N-terminus";
                break;
            default:
                where = "protein C-terminus";
        }
        char r = t.residue();
        return r == '^' || r == '*' ? "any " + where : r + " at a " + where;
    }
}
