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

import java.io.IOException;
import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Objects;
import org.nesvilab.fragpipe.tabs.TabGlyco;

/**
 * One row of the oxonium ion definitions table ({@code oxonium_ion_list.txt}) as the definitions editor holds it.
 * Columns: residue requirement (the residue or mod the ion belongs to: it is only considered for glycans containing
 * it), ion composition, mass adjustment (added to the composition's mass, e.g. -18.0106 for a water loss), comment,
 * and whether the ion is diagnostic for its residue.
 */
public final class OxoniumIonDefinition {

    public String requirement = "";
    public String composition = "";
    /** Null if not a number */
    public Double massAdjustment = 0.0;
    public String comment = "";
    public boolean diagnostic;

    public OxoniumIonDefinition() {
    }

    public OxoniumIonDefinition(String requirement, String composition, Double massAdjustment, String comment, boolean diagnostic) {
        this.requirement = requirement;
        this.composition = composition;
        this.massAdjustment = massAdjustment;
        this.comment = comment;
        this.diagnostic = diagnostic;
    }

    public OxoniumIonDefinition copy() {
        return new OxoniumIonDefinition(requirement, composition, massAdjustment, comment, diagnostic);
    }

    /** True for an empty table row, which is not saved */
    public boolean isBlank() {
        return requirement.trim().isEmpty() && composition.trim().isEmpty() && comment.trim().isEmpty() && !diagnostic
                && (massAdjustment == null || massAdjustment == 0);
    }

    /**
     * The table line for this ion. Numbers are written without trailing zeros and the diagnostic flag in upper case, as
     * the shipped table writes them, so an unchanged table is rewritten unchanged.
     */
    public String toLine() {
        return String.join("\t", requirement.trim(), composition.trim(), formatNumber(massAdjustment == null ? 0 : massAdjustment),
                comment.trim(), diagnostic ? "TRUE" : "FALSE");
    }

    public static String formatNumber(double d) {
        return BigDecimal.valueOf(d).stripTrailingZeros().toPlainString();
    }

    @Override
    public boolean equals(Object o) {
        if (!(o instanceof OxoniumIonDefinition)) {
            return false;
        }
        OxoniumIonDefinition d = (OxoniumIonDefinition) o;
        return diagnostic == d.diagnostic && requirement.equals(d.requirement) && composition.equals(d.composition)
                && Objects.equals(massAdjustment, d.massAdjustment) && comment.equals(d.comment);
    }

    @Override
    public int hashCode() {
        return Objects.hash(requirement, composition, massAdjustment);
    }

    /**
     * Rows of an oxonium ion definitions file, including ones the parser would skip (so they can be fixed). Files in
     * an older format, with probability or intensity columns after the comment, are read as the parser reads them.
     */
    public static List<OxoniumIonDefinition> read(Path file) throws IOException {
        List<OxoniumIonDefinition> rows = new ArrayList<>();
        int numLegacyColumns = 0;
        for (String line : Files.readAllLines(file, StandardCharsets.UTF_8)) {
            if (line.startsWith("#")) {
                numLegacyColumns = Math.max(numLegacyColumns, countLegacyColumns(line));
                continue;
            }
            if (line.trim().isEmpty()) {
                continue;
            }
            List<String> splits = new ArrayList<>(Arrays.asList(line.split("\t", -1)));
            if (numLegacyColumns > 0 && splits.size() > 4) {
                splits.subList(4, Math.min(splits.size(), 4 + numLegacyColumns)).clear();
            }
            OxoniumIonDefinition d = new OxoniumIonDefinition();
            d.requirement = splits.get(0).trim();
            d.composition = splits.size() > 1 ? splits.get(1).trim() : "";
            d.massAdjustment = splits.size() > 2 ? GlycanDefinition.parseDouble(splits.get(2)) : 0.0;
            d.comment = splits.size() > 3 ? splits.get(3).trim() : "";
            d.diagnostic = splits.size() > 4 && Boolean.parseBoolean(splits.get(4).trim());
            rows.add(d);
        }
        return rows;
    }

    /** Write the table with its header, skipping blank rows. */
    public static void write(Path file, List<OxoniumIonDefinition> ions) throws IOException {
        List<String> lines = new ArrayList<>();
        lines.add(TabGlyco.OXONIUM_ION_HEADER);
        for (OxoniumIonDefinition ion : ions) {
            if (!ion.isBlank()) {
                lines.add(ion.toLine());
            }
        }
        Files.write(file, lines, StandardCharsets.UTF_8);
    }

    /** Same detection as the library's oxonium parser: columns after the comment that older formats had */
    private static int countLegacyColumns(String headerLine) {
        if (headerLine.contains("Hit Prob")) {
            return 3;
        } else if (headerLine.contains("Expected Rel Intensity")) {
            return 1;
        }
        return 0;
    }
}
