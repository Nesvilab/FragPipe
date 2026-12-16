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
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Objects;
import java.util.stream.Collectors;
import org.nesvilab.fragpipe.tabs.TabGlyco;
import umich.ms.glyco.GlycanMod;
import umich.ms.glyco.GlycanResidue;

/**
 * One row of the glycan residue or glycan modification definitions table ({@code glycan_residues.txt},
 * {@code glycan_mods.txt}) as the definitions editor holds it. Unlike {@link GlycanResidue} and {@link GlycanMod},
 * every field keeps what was entered, valid or not, so problems can be shown and explained rather than silently
 * dropped by the parser. The mod-only fields are unused for residues.
 */
public final class GlycanDefinition {

    public String name = "";
    /** Monoisotopic mass (Da), or null if not given or not a number */
    public Double mass;
    public boolean labile;
    /** Comma-separated */
    public String alternateNames = "";
    public String elementalComposition = "";
    /** Mods only: names of the residues the mod can be attached to (comma-separated), empty for any residue */
    public String requiredResidues = "";
    /** Mods only: charge the mod carries in place of protons (e.g. 1 for a sodium adduct), null for none */
    public Integer intrinsicCharge;

    public GlycanDefinition() {
    }

    public GlycanDefinition(String name, Double mass, boolean labile, String alternateNames, String elementalComposition) {
        this.name = name;
        this.mass = mass;
        this.labile = labile;
        this.alternateNames = alternateNames;
        this.elementalComposition = elementalComposition;
    }

    public GlycanDefinition copy() {
        GlycanDefinition c = new GlycanDefinition(name, mass, labile, alternateNames, elementalComposition);
        c.requiredResidues = requiredResidues;
        c.intrinsicCharge = intrinsicCharge;
        return c;
    }

    /** True for an empty table row, which is not saved */
    public boolean isBlank() {
        return name.trim().isEmpty() && mass == null && !labile && alternateNames.trim().isEmpty()
                && elementalComposition.trim().isEmpty() && requiredResidues.trim().isEmpty() && intrinsicCharge == null;
    }

    public List<String> alternateNameList() {
        return splitAlternateNames(alternateNames);
    }

    public List<String> requiredResidueList() {
        return splitRequiredResidues(requiredResidues);
    }

    /** Alternate names are separated by commas only: they may contain spaces (e.g. "N-acetylneuraminic acid") */
    public static List<String> splitAlternateNames(String s) {
        return Arrays.stream(s.split(",")).map(String::trim).filter(n -> !n.isEmpty()).collect(Collectors.toList());
    }

    /** Required residues are separated by commas or whitespace, as {@link GlycanMod#parseRequiredRes} reads them */
    public static List<String> splitRequiredResidues(String s) {
        return Arrays.stream(s.trim().split("[,\\s]+")).filter(n -> !n.isEmpty()).collect(Collectors.toList());
    }

    @Override
    public boolean equals(Object o) {
        if (!(o instanceof GlycanDefinition)) {
            return false;
        }
        GlycanDefinition d = (GlycanDefinition) o;
        return labile == d.labile && name.equals(d.name) && Objects.equals(mass, d.mass) && alternateNames.equals(d.alternateNames)
                && elementalComposition.equals(d.elementalComposition) && requiredResidues.equals(d.requiredResidues)
                && Objects.equals(intrinsicCharge, d.intrinsicCharge);
    }

    @Override
    public int hashCode() {
        return Objects.hash(name, mass);
    }

    @Override
    public String toString() {
        return name;
    }

    /** Rows of a glycan residue definitions file. Reads the same columns as {@link GlycanResidue#GlycanResidue(String, int)}. */
    public static List<GlycanDefinition> readResidues(Path file) throws IOException {
        return read(file, false);
    }

    /** Rows of a glycan mod definitions file. Reads the same columns as {@link GlycanMod#GlycanMod(String, int, HashMap)}. */
    public static List<GlycanDefinition> readMods(Path file) throws IOException {
        return read(file, true);
    }

    private static List<GlycanDefinition> read(Path file, boolean isMod) throws IOException {
        List<GlycanDefinition> rows = new ArrayList<>();
        boolean isLegacy = false;
        for (String line : Files.readAllLines(file, StandardCharsets.UTF_8)) {
            if (line.startsWith("#")) {
                isLegacy |= GlycanResidue.isLegacyHeader(line);
                continue;
            }
            if (line.trim().isEmpty()) {
                continue;
            }
            if (isLegacy) {
                line = GlycanResidue.convertLegacyLine(line);
            }
            String[] splits = line.replace("\"", "").split("\t", -1);
            GlycanDefinition d = new GlycanDefinition();
            d.name = splits[0].trim();
            d.mass = splits.length > 1 ? parseDouble(splits[1]) : null;
            d.labile = splits.length > 2 && splits[2].trim().equalsIgnoreCase("true");
            d.alternateNames = splits.length > 3 ? String.join(",", splitAlternateNames(splits[3])) : "";
            d.elementalComposition = splits.length > 4 ? splits[4].trim() : "";
            if (isMod) {
                d.requiredResidues = splits.length > 5 ? String.join(",", splitRequiredResidues(splits[5])) : "";
                d.intrinsicCharge = splits.length > 6 && !splits[6].trim().isEmpty() ? parseInteger(splits[6]) : null;
            }
            rows.add(d);
        }
        return rows;
    }

    /**
     * Residue table lines (without header), in the columns of {@link GlycanResidue#printToDatabaseFile()} but with the
     * elemental composition as entered (the library would rewrite e.g. NH4 as H4N1). Blank rows are skipped. The rows
     * must be valid (see {@link GlycanDefinitionsCheck}).
     */
    public static List<String> residueLines(List<GlycanDefinition> residues) {
        List<String> lines = new ArrayList<>();
        for (GlycanDefinition d : residues) {
            if (!d.isBlank()) {
                lines.add(d.baseColumns());
            }
        }
        return lines;
    }

    /**
     * Mod table lines (without header), in the columns of {@link GlycanMod#printToDatabase()}. Required residues are
     * resolved against {@code residues} like the library resolves them, so they are written by their names.
     */
    public static List<String> modLines(List<GlycanDefinition> residues, List<GlycanDefinition> mods) {
        HashMap<String, GlycanResidue> residueMap = toResidues(residues);
        List<String> lines = new ArrayList<>();
        for (GlycanDefinition d : mods) {
            if (!d.isBlank()) {
                String required = GlycanMod.parseRequiredRes(String.join(",", d.requiredResidueList()), residueMap).stream()
                        .map(r -> r.name).collect(Collectors.joining(","));
                int charge = d.intrinsicCharge == null ? 0 : d.intrinsicCharge;
                lines.add(d.baseColumns() + "\t" + required + "\t" + (charge > 0 ? String.valueOf(charge) : ""));
            }
        }
        return lines;
    }

    /** Name, mass, labile, alternate names, elemental composition, as the library writes the first columns */
    private String baseColumns() {
        return String.join("\t", name.trim(), String.valueOf(mass == null ? 0 : mass), String.valueOf(labile),
                String.join(",", alternateNameList()), elementalComposition.trim());
    }

    /** Write both definition tables, each with its header. */
    public static void writeTables(Path residuesFile, Path modsFile, List<GlycanDefinition> residues, List<GlycanDefinition> mods) throws IOException {
        writeTable(residuesFile, TabGlyco.GLYCAN_RESIDUE_HEADER, residueLines(residues));
        writeTable(modsFile, TabGlyco.GLYCAN_MOD_HEADER, modLines(residues, mods));
    }

    private static void writeTable(Path file, String header, List<String> lines) throws IOException {
        List<String> output = new ArrayList<>();
        output.add(header);
        output.addAll(lines);
        Files.write(file, output, StandardCharsets.UTF_8);
    }

    /** Residue objects by name, in table order (print index), for resolving mods' required residues */
    private static HashMap<String, GlycanResidue> toResidues(List<GlycanDefinition> residues) {
        HashMap<String, GlycanResidue> map = new LinkedHashMap<>();
        int printIndex = 0;
        for (GlycanDefinition d : residues) {
            if (!d.isBlank()) {
                GlycanResidue r = d.toResidue(printIndex++);
                map.put(r.name, r);
            }
        }
        return map;
    }

    private GlycanResidue toResidue(int printIndex) {
        return new GlycanResidue(name.trim(), mass == null ? 0 : mass, alternateNameList().toArray(new String[0]), labile,
                elementalComposition.trim(), printIndex);
    }

    static Double parseDouble(String s) {
        try {
            return Double.parseDouble(s.trim());
        } catch (NumberFormatException ex) {
            return null;
        }
    }

    private static Integer parseInteger(String s) {
        try {
            return Integer.parseInt(s.trim());
        } catch (NumberFormatException ex) {
            return null;
        }
    }
}
