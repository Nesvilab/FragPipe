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

import static org.nesvilab.fragpipe.util.MassOffsetUtils.formatList;
import static org.nesvilab.fragpipe.util.MassOffsetUtils.formatMass;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Locale;
import org.nesvilab.fragpipe.util.MassOffsetUtils;
import org.nesvilab.fragpipe.util.MassOffsetUtils.MassOffset;

/**
 * Mass offset tables in files, and pasted text.
 * <p>Read: tab- or comma-separated tables with the columns mass, sites, diagnostic ions, peptide remainders, and
 * fragment remainders, in that order or named in a header row (in any order; other columns are ignored). Lines
 * starting with '#' are comments. Several values in one cell are separated by commas, spaces, or slashes. Also read:
 * plain lists of masses separated by spaces, commas, semicolons, slashes, or line breaks. Quotes (from spreadsheets)
 * are removed.
 * <p>Written: tab-separated (or comma-separated for .csv files) with a header row that starts with '#', so that
 * earlier FragPipe versions, which read the columns in order and skip comment lines, can read the file too.
 */
public final class MassOffsetsFile {

    public enum Column {
        MASS("Mass (Da)"), SITES("Sites"), DIAGNOSTIC("Diagnostic ions (m/z)"), PEPTIDE("Peptide remainders (Da)"), FRAGMENT("Fragment remainders (Da)");

        public final String header;

        Column(String header) {
            this.header = header;
        }
    }

    /** What was read, and the problems (each with its line number), if any */
    public static final class ReadResult {
        public final List<MassOffset> offsets = new ArrayList<>();
        public final List<String> problems = new ArrayList<>();
        /** True if the text was a plain list of masses */
        public boolean massList;
    }

    private MassOffsetsFile() {
    }

    public static ReadResult read(Path path) throws IOException {
        byte[] bytes = Files.readAllBytes(path);
        String text = new String(bytes, StandardCharsets.UTF_8);
        return parse(text, path.getFileName().toString().toLowerCase(Locale.ROOT).endsWith(".csv"));
    }

    /**
     * @param csv read lines without tabs as comma-separated columns (for .csv files); otherwise text without tabs is
     *            read as a list of masses
     */
    public static ReadResult parse(String text, boolean csv) {
        ReadResult r = new ReadResult();
        if (text.startsWith("﻿")) {
            text = text.substring(1);
        }
        String[] lines = text.split("\r\n|\r|\n", -1);
        boolean hasTabs = false;
        for (String line : lines) {
            if (!line.trim().startsWith("#") && line.indexOf('\t') >= 0) {
                hasTabs = true;
                break;
            }
        }
        if (!hasTabs && !csv) {
            parseMassList(lines, r);
            if (r.problems.isEmpty() || !r.offsets.isEmpty()) {
                return r;
            }
            // not a list of masses: maybe a comma-separated table
            ReadResult table = new ReadResult();
            parseTable(lines, ',', table);
            return table.offsets.isEmpty() ? r : table;
        }
        parseTable(lines, hasTabs ? '\t' : ',', r);
        return r;
    }

    private static void parseMassList(String[] lines, ReadResult r) {
        r.massList = true;
        for (int i = 0; i < lines.length; i++) {
            String line = lines[i].replace("\"", "").trim();
            if (line.isEmpty() || line.startsWith("#")) {
                continue;
            }
            for (String part : line.split("[,;/\\s]+")) {
                if (part.isEmpty()) {
                    continue;
                }
                try {
                    r.offsets.add(new MassOffset(Double.parseDouble(part)));
                } catch (NumberFormatException e) {
                    r.problems.add(String.format("Line %d: '%s' is not a mass.", i + 1, part));
                }
            }
        }
    }

    private static int leadingEmptyCells(List<String> cells) {
        int n = 0;
        while (n < cells.size() && cells.get(n).replace("\"", "").trim().isEmpty()) {
            n++;
        }
        return n;
    }

    private static void parseTable(String[] lines, char delimiter, ReadResult r) {
        int[] columns = null; // index of each Column in the row, -1 if absent
        int headerLead = -1; // empty leading cells of the header row, -1 without a header
        for (int i = 0; i < lines.length; i++) {
            String line = lines[i];
            if (line.trim().isEmpty()) {
                continue;
            }
            if (line.trim().startsWith("#")) {
                continue;
            }
            List<String> cells = splitRow(line, delimiter);
            // spreadsheets sometimes write empty leading cells
            if (columns == null) {
                int lead = leadingEmptyCells(cells);
                int[] header = headerColumns(cells.subList(lead, cells.size()));
                if (header != null) {
                    columns = header;
                    headerLead = lead;
                    continue;
                }
                columns = new int[]{0, 1, 2, 3, 4};
            }
            // with a header, every row has its empty leading cells; without one, the mass is the first value
            int drop = headerLead >= 0 ? Math.min(headerLead, cells.size()) : Math.min(leadingEmptyCells(cells), cells.size() - 1);
            cells = new ArrayList<>(cells.subList(drop, cells.size()));
            String massText = cell(cells, columns[Column.MASS.ordinal()]);
            if (massText.isEmpty()) {
                r.problems.add(String.format("Line %d: no mass.", i + 1));
                continue;
            }
            double mass;
            try {
                mass = Double.parseDouble(massText);
            } catch (NumberFormatException e) {
                r.problems.add(String.format("Line %d: '%s' is not a mass.", i + 1, massText));
                continue;
            }
            double[] d = numbers(cells, columns[Column.DIAGNOSTIC.ordinal()], i, Column.DIAGNOSTIC, r);
            double[] p = numbers(cells, columns[Column.PEPTIDE.ordinal()], i, Column.PEPTIDE, r);
            double[] f = numbers(cells, columns[Column.FRAGMENT.ordinal()], i, Column.FRAGMENT, r);
            r.offsets.add(new MassOffset(mass, OffsetSites.clean(cell(cells, columns[Column.SITES.ordinal()])), d, p, f));
        }
    }

    private static double[] numbers(List<String> cells, int index, int line, Column column, ReadResult r) {
        String text = cell(cells, index);
        double[] values = MassOffsetUtils.parseNumberList(text);
        if (values == null) {
            r.problems.add(String.format("Line %d: %s: %s not a number (skipped).", line + 1, column.header,
                    String.join(", ", MassOffsetUtils.invalidNumbers(text)) + (MassOffsetUtils.invalidNumbers(text).size() == 1 ? " is" : " are")));
            List<Double> ok = new ArrayList<>();
            for (String part : text.split("[,;/\\s]+")) {
                try {
                    ok.add(Double.parseDouble(part));
                } catch (NumberFormatException ignored) {
                    // reported
                }
            }
            values = new double[ok.size()];
            for (int k = 0; k < values.length; k++) {
                values[k] = ok.get(k);
            }
        }
        return values;
    }

    private static String cell(List<String> cells, int index) {
        return index >= 0 && index < cells.size() ? cells.get(index).replace("\"", "").trim() : "";
    }

    /** Column positions from a header row, or null if the row is not a header (its first cell is a number) */
    static int[] headerColumns(List<String> cells) {
        if (cells.isEmpty()) {
            return null;
        }
        String first = cells.get(0).replace("\"", "").trim();
        try {
            Double.parseDouble(first);
            return null;
        } catch (NumberFormatException e) {
            // a header
        }
        int[] columns = new int[Column.values().length];
        Arrays.fill(columns, -1);
        for (int i = 0; i < cells.size(); i++) {
            String h = cells.get(i).replace("\"", "").trim().toLowerCase(Locale.ROOT);
            Column c = null;
            if (h.contains("diag") || h.contains("oxonium")) {
                c = Column.DIAGNOSTIC;
            } else if (h.contains("pep") || h.startsWith("y")) {
                c = Column.PEPTIDE;
            } else if (h.contains("frag") || h.contains("remainder")) {
                c = Column.FRAGMENT;
            } else if (h.contains("site") || h.equals("aa") || h.contains("residue")) {
                c = Column.SITES;
            } else if (h.contains("mass") || h.contains("offset")) {
                c = Column.MASS;
            }
            if (c != null && columns[c.ordinal()] < 0) {
                columns[c.ordinal()] = i;
            }
        }
        if (columns[Column.MASS.ordinal()] < 0) {
            // unknown header: assume the usual column order
            return new int[]{0, 1, 2, 3, 4};
        }
        return columns;
    }

    /** Split a row on the delimiter; cells in double quotes may contain it */
    static List<String> splitRow(String line, char delimiter) {
        List<String> cells = new ArrayList<>();
        StringBuilder sb = new StringBuilder();
        boolean quoted = false;
        for (int i = 0; i < line.length(); i++) {
            char c = line.charAt(i);
            if (c == '"') {
                if (quoted && i + 1 < line.length() && line.charAt(i + 1) == '"') {
                    sb.append('"');
                    i++;
                } else {
                    quoted = !quoted;
                }
            } else if (c == delimiter && !quoted) {
                cells.add(sb.toString());
                sb.setLength(0);
            } else {
                sb.append(c);
            }
        }
        cells.add(sb.toString());
        return cells;
    }

    public static void write(Path path, List<MassOffset> offsets) throws IOException {
        boolean csv = path.getFileName().toString().toLowerCase(Locale.ROOT).endsWith(".csv");
        Files.write(path, toText(offsets, csv ? ',' : '\t').getBytes(StandardCharsets.UTF_8));
    }

    /** The table as text, one offset per line, with a '#' header line */
    public static String toText(List<MassOffset> offsets, char delimiter) {
        StringBuilder sb = new StringBuilder("#");
        for (Column c : Column.values()) {
            if (c != Column.MASS) {
                sb.append(delimiter);
            }
            sb.append(c.header);
        }
        sb.append('\n');
        for (MassOffset o : offsets) {
            String[] cells = {formatMass(o.mass), o.allowedResidues, formatList(o.diagnosticIons),
                    formatList(o.peptideRemainderIons), formatList(o.fragmentRemainderIons)};
            for (int i = 0; i < cells.length; i++) {
                if (i > 0) {
                    sb.append(delimiter);
                }
                sb.append(quote(cells[i], delimiter));
            }
            sb.append('\n');
        }
        return sb.toString();
    }

    private static String quote(String cell, char delimiter) {
        if (cell.indexOf(delimiter) >= 0 || cell.indexOf('"') >= 0) {
            return '"' + cell.replace("\"", "\"\"") + '"';
        }
        return cell;
    }
}
