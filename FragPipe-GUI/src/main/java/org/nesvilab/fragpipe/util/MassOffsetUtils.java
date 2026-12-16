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

package org.nesvilab.fragpipe.util;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Locale;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * MSFragger detailed mass offsets and their text form, {@code mass(aa=sites_d=diagnostic_p=peptide_f=fragment)},
 * entries separated by {@link #DELIMITER}. Parsed the way MSFragger parses them ({@code MassOffset(String)}): the
 * sites are found brace-aware, so a {@code {regex}} sequon may contain '_', '(' or ')', and the ion lists are read
 * from the text with the sequons removed.
 */
public class MassOffsetUtils {

    private static final Logger log = LoggerFactory.getLogger(MassOffsetUtils.class);
    private static final Pattern massPattern = Pattern.compile("^\\s*([-+]?(?:\\d+\\.?\\d*|\\.\\d+)(?:[eE][-+]?\\d+)?)");
    private static final Pattern diagPattern = Pattern.compile("(?:^|[_(])d=([^_)]*)");
    private static final Pattern fragRemPattern = Pattern.compile("(?:^|[_(])f=([^_)]*)");
    private static final Pattern pepRemPattern = Pattern.compile("(?:^|[_(])p=([^_)]*)");
    private static final Pattern LIST_SEPARATOR = Pattern.compile("[,;/\\s]+");
    public static final String DELIMITER = ";";

    /** The detailed mass offsets in {@code text} (entries separated by ';'), skipping blank entries */
    public static List<MassOffset> parseList(String text) {
        List<MassOffset> offsets = new ArrayList<>();
        if (text == null) {
            return offsets;
        }
        for (String entry : text.split(DELIMITER)) {
            if (!entry.trim().isEmpty()) {
                offsets.add(new MassOffset(entry.trim()));
            }
        }
        return offsets;
    }

    /** The text form of the offsets, as MSFragger's {@code mass_offsets_detailed} takes it */
    public static String toListString(List<MassOffset> offsets) {
        return offsets.stream().map(MassOffset::toString).collect(Collectors.joining(DELIMITER));
    }

    /** Numbers separated by commas, semicolons, slashes, or whitespace; null if any is not a number */
    public static double[] parseNumberList(String text) {
        if (text == null || text.trim().isEmpty()) {
            return new double[0];
        }
        String[] parts = LIST_SEPARATOR.split(text.replace("\"", "").trim());
        List<Double> values = new ArrayList<>();
        for (String part : parts) {
            if (part.isEmpty()) {
                continue;
            }
            try {
                values.add(Double.parseDouble(part));
            } catch (NumberFormatException ex) {
                return null;
            }
        }
        double[] out = new double[values.size()];
        for (int i = 0; i < out.length; i++) {
            out[i] = values.get(i);
        }
        return out;
    }

    /** The parts of a number list that are not numbers, for error messages */
    public static List<String> invalidNumbers(String text) {
        List<String> bad = new ArrayList<>();
        if (text == null) {
            return bad;
        }
        for (String part : LIST_SEPARATOR.split(text.replace("\"", "").trim())) {
            if (part.isEmpty()) {
                continue;
            }
            try {
                Double.parseDouble(part);
            } catch (NumberFormatException ex) {
                bad.add(part);
            }
        }
        return bad;
    }

    /** Numbers as MSFragger's detailed offset lists take them: 5 decimals, '.' as the decimal separator, ',' between */
    public static String floatArrToString(double[] input) {
        String[] strs = new String[input.length];
        for (int i = 0; i < input.length; i++) {
            strs[i] = String.format(Locale.ROOT, "%.5f", input[i]);
        }
        return String.join(",", strs);
    }

    /** A mass for display and files: at most 5 decimals, no trailing zeros, e.g. 203.07937, 0, -18.01056 */
    public static String formatMass(double mass) {
        String s = new BigDecimal(String.format(Locale.ROOT, "%.5f", mass)).stripTrailingZeros().toPlainString();
        return s.equals("-0") ? "0" : s;
    }

    /** Numbers for display, separated by ", " */
    public static String formatList(double[] values) {
        StringBuilder sb = new StringBuilder();
        for (double v : values) {
            if (sb.length() > 0) {
                sb.append(", ");
            }
            sb.append(formatMass(v));
        }
        return sb.toString();
    }

    /**
     * Index of the end of the {@code aa=} payload that starts at {@code start}: the first '_' or ')' outside any
     * {regex} and outside any nested '(...)' (such as an extended amino acid "(t1)"). MSFragger's
     * {@code SequonUtils.extractAaSites}.
     */
    private static int sitesEnd(String s, int start) {
        int braceDepth = 0;
        int parenDepth = 0;
        int j = start;
        for (; j < s.length(); j++) {
            char c = s.charAt(j);
            if (c == '{') {
                braceDepth++;
            } else if (c == '}' && braceDepth > 0) {
                braceDepth--;
            } else if (braceDepth == 0) {
                if (c == '(') {
                    parenDepth++;
                } else if (c == ')') {
                    if (parenDepth == 0) {
                        break;
                    }
                    parenDepth--;
                } else if (c == '_' && parenDepth == 0) {
                    break;
                }
            }
        }
        return j;
    }

    /** The text without its {regex} segments, so that a regex cannot be read as a field such as "d=" */
    static String stripSequons(String s) {
        if (s.indexOf('{') < 0) {
            return s;
        }
        StringBuilder sb = new StringBuilder(s.length());
        int depth = 0;
        for (int i = 0; i < s.length(); i++) {
            char c = s.charAt(i);
            if (c == '{') {
                depth++;
            } else if (c == '}' && depth > 0) {
                depth--;
            } else if (depth == 0) {
                sb.append(c);
            }
        }
        return sb.toString();
    }

    public static class MassOffset {

        public double[] diagnosticIons;
        public double[] peptideRemainderIons;
        public double[] fragmentRemainderIons;
        public double mass;
        /** The sites, in MSFragger's syntax (see {@link org.nesvilab.fragpipe.tools.fragger.OffsetSites}); empty for anywhere */
        public String allowedResidues;

        /**
         * A site list is a set of residues, termini, and sequons, so whitespace in one is always an artifact of how
         * the user's offsets file was written (or of a hand-edited table cell), never meaningful. Strip it at
         * construction so it can neither break parsing on the way back in nor reach MSFragger on the way out.
         */
        private static String stripWhitespace(String allowedResidues) {
            return allowedResidues == null ? "" : allowedResidues.replaceAll("\\s+", "");
        }

        public MassOffset(double mass, String allowedResidues, double[] diagnosticIons, double[] peptideRemainderIons, double[] fragmentRemainderIons) {
            this.mass = mass;
            this.diagnosticIons = diagnosticIons == null ? new double[0] : diagnosticIons;
            this.peptideRemainderIons = peptideRemainderIons == null ? new double[0] : peptideRemainderIons;
            this.fragmentRemainderIons = fragmentRemainderIons == null ? new double[0] : fragmentRemainderIons;
            this.allowedResidues = stripWhitespace(allowedResidues);
        }

        /** An offset with no site restriction or ions */
        public MassOffset(double mass) {
            this(mass, "", new double[0], new double[0], new double[0]);
        }

        /** Parse one entry of a detailed mass offset list */
        public MassOffset(String offsetString) {
            String s = offsetString.trim();
            String deBraced = stripSequons(s);
            Matcher massMatch = massPattern.matcher(deBraced);
            if (massMatch.find()) {
                this.mass = Double.parseDouble(massMatch.group(1));
            } else {
                log.warn("Could not read the mass of detailed mass offset '{}'", offsetString);
            }

            int aa = s.indexOf("(aa=");
            if (aa >= 0) {
                int start = aa + 4;
                this.allowedResidues = stripWhitespace(s.substring(start, sitesEnd(s, start)));
            } else {
                this.allowedResidues = "";
            }

            this.diagnosticIons = parseField(diagPattern, deBraced, offsetString);
            this.fragmentRemainderIons = parseField(fragRemPattern, deBraced, offsetString);
            this.peptideRemainderIons = parseField(pepRemPattern, deBraced, offsetString);
        }

        private static double[] parseField(Pattern p, String deBraced, String original) {
            Matcher m = p.matcher(deBraced);
            if (!m.find()) {
                return new double[0];
            }
            double[] values = parseNumberList(m.group(1));
            if (values == null) {
                log.warn("Skipping values that are not numbers in detailed mass offset '{}': {}", original, invalidNumbers(m.group(1)));
                List<Double> ok = new ArrayList<>();
                for (String part : LIST_SEPARATOR.split(m.group(1).trim())) {
                    try {
                        ok.add(Double.parseDouble(part));
                    } catch (NumberFormatException ignored) {
                        // skipped
                    }
                }
                values = new double[ok.size()];
                for (int i = 0; i < values.length; i++) {
                    values[i] = ok.get(i);
                }
            }
            return values;
        }

        public MassOffset copy() {
            return new MassOffset(mass, allowedResidues, diagnosticIons.clone(), peptideRemainderIons.clone(), fragmentRemainderIons.clone());
        }

        /** True for the zero offset (unmodified peptides) */
        public boolean isZero() {
            return Math.abs(mass) < 0.00001;
        }

        /** True if the offset has diagnostic, peptide remainder, or fragment remainder ions: MSFragger treats it as labile */
        public boolean hasLabileIons() {
            return diagnosticIons.length > 0 || peptideRemainderIons.length > 0 || fragmentRemainderIons.length > 0;
        }

        /** True if a fragment remainder other than 0 is listed: only these are searched as remainder ion types */
        public boolean hasSearchedFragmentRemainders() {
            for (double f : fragmentRemainderIons) {
                if (f != 0) {
                    return true;
                }
            }
            return false;
        }

        @Override
        public String toString() {
            String diagnostic = diagnosticIons.length > 0 ? "_d=" + floatArrToString(diagnosticIons) : "";
            String peprem = peptideRemainderIons.length > 0 ? "_p=" + floatArrToString(peptideRemainderIons) : "";
            String fragrem = fragmentRemainderIons.length > 0 ? "_f=" + floatArrToString(fragmentRemainderIons) : "";
            return String.format(Locale.ROOT, "%.5f(aa=%s%s%s%s)", mass, allowedResidues, diagnostic, peprem, fragrem);
        }

        @Override
        public boolean equals(Object o) {
            if (this == o) {
                return true;
            }
            if (!(o instanceof MassOffset)) {
                return false;
            }
            MassOffset other = (MassOffset) o;
            return Double.compare(mass, other.mass) == 0 && allowedResidues.equals(other.allowedResidues)
                    && Arrays.equals(diagnosticIons, other.diagnosticIons) && Arrays.equals(peptideRemainderIons, other.peptideRemainderIons)
                    && Arrays.equals(fragmentRemainderIons, other.fragmentRemainderIons);
        }

        @Override
        public int hashCode() {
            int h = Double.hashCode(mass);
            h = 31 * h + allowedResidues.hashCode();
            h = 31 * h + Arrays.hashCode(diagnosticIons);
            h = 31 * h + Arrays.hashCode(peptideRemainderIons);
            return 31 * h + Arrays.hashCode(fragmentRemainderIons);
        }
    }
}
