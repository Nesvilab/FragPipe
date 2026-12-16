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
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import umich.ms.glyco.DatabaseType;
import umich.ms.glyco.Glycan;
import umich.ms.glyco.GlycanParser;
import umich.ms.glyco.GlycanResidue;

/**
 * A glycan database file to load. Two layouts are read:
 * <ul>
 *   <li>A table with a header row naming a composition column (e.g. {@code Composition}, tab- or comma-separated), such
 *   as FragPipe writes when saving a glycan database. Compositions are {@code Name(count)} strings; a GlyTouCan ID
 *   column (any header containing "glytoucan") is kept so the IDs can be saved again.</li>
 *   <li>Anything else, parsed by {@link GlycanParser} in the format it detects (Byonic-style compositions, pGlyco,
 *   MetaMorpheus, or old PTM-Shepherd).</li>
 * </ul>
 * Before loading, {@link #findUndefinedElements} lists the residue names the database uses that the definitions
 * lack: the parser skips every glycan containing one.
 */
public final class GlycanDatabaseFile {

    private static final Set<String> COMPOSITION_HEADERS = new HashSet<>(Arrays.asList(
            "composition", "compositions", "glycan", "glycan composition", "glycan_composition", "glycancomposition"));
    /** A composition token, as {@code GlycanParser} matches it */
    private static final Pattern BYONIC_TOKEN = Pattern.compile("(\\w+)\\(([-\\d]+)");
    /** A token of the old PTM-Shepherd format, e.g. HexNAc-2_Hex-5 */
    private static final Pattern OLD_PTMS_TOKEN = Pattern.compile("(\\w+)-(\\d+)");

    private final Path path;
    private final DatabaseType type;
    /** Table layout only (null otherwise): compositions and GlyTouCan IDs ("" if none) of the data rows, in order */
    private final List<String> compositions;
    private final List<String> glyTouCanIds;

    /** A residue name the database uses that is not defined */
    public static final class UndefinedElement {
        public final String name;
        /** Glycans in the database containing it */
        public int numGlycans;
        public final String exampleGlycan;

        UndefinedElement(String name, String exampleGlycan) {
            this.name = name;
            this.exampleGlycan = exampleGlycan;
        }
    }

    private GlycanDatabaseFile(Path path, DatabaseType type, List<String> compositions, List<String> glyTouCanIds) {
        this.path = path;
        this.type = type;
        this.compositions = compositions;
        this.glyTouCanIds = glyTouCanIds;
    }

    public static GlycanDatabaseFile read(Path path) throws IOException {
        List<String> lines = Arrays.asList(new String(Files.readAllBytes(path), StandardCharsets.UTF_8).split("\\r?\\n"));
        int headerIndex = 0;
        while (headerIndex < lines.size() && lines.get(headerIndex).trim().isEmpty()) {
            headerIndex++;
        }
        if (headerIndex < lines.size()) {
            String header = lines.get(headerIndex).replace(String.valueOf((char) 0xFEFF), "").replaceFirst("^[#\\s]+", "");
            String delimiter = header.contains("\t") ? "\t" : header.contains(",") ? "," : null;
            String[] columns = splitRow(header, delimiter);
            int compositionColumn = -1;
            int idColumn = -1;
            for (int i = 0; i < columns.length; i++) {
                String c = columns[i].toLowerCase(Locale.ROOT);
                if (compositionColumn < 0 && COMPOSITION_HEADERS.contains(c)) {
                    compositionColumn = i;
                } else if (idColumn < 0 && c.contains("glytoucan")) {
                    idColumn = i;
                }
            }
            if (compositionColumn >= 0) {
                List<String> compositions = new ArrayList<>();
                List<String> ids = new ArrayList<>();
                for (String line : lines.subList(headerIndex + 1, lines.size())) {
                    if (line.trim().isEmpty() || line.startsWith("#")) {
                        continue;
                    }
                    String[] fields = splitRow(line, delimiter);
                    if (compositionColumn < fields.length && !fields[compositionColumn].isEmpty()) {
                        compositions.add(fields[compositionColumn]);
                        ids.add(idColumn >= 0 && idColumn < fields.length ? fields[idColumn] : "");
                    }
                }
                return new GlycanDatabaseFile(path, DatabaseType.byonic, compositions, ids);
            }
        }
        return new GlycanDatabaseFile(path, GlycanParser.detectDBtype(path.toString()), null, null);
    }

    private static String[] splitRow(String line, String delimiter) {
        String[] fields = delimiter == null ? new String[]{line} : line.split(Pattern.quote(delimiter), -1);
        for (int i = 0; i < fields.length; i++) {
            fields[i] = fields[i].trim().replaceAll("^\"|\"$", "").trim();
        }
        return fields;
    }

    public Path getPath() {
        return path;
    }

    public DatabaseType getType() {
        return type;
    }

    /** True if the file is a table with a composition column */
    public boolean isTable() {
        return compositions != null;
    }

    /**
     * The glycans in the file that can be built from the given residues and mods, without duplicates and in file order,
     * as {@link GlycanParser#loadGlycansFromText} returns them.
     */
    public List<Glycan> parse(HashMap<String, GlycanResidue> glycanResidues) {
        if (!isTable()) {
            return GlycanParser.loadGlycansFromText(path.toString(), type, glycanResidues);
        }
        List<Glycan> glycans = new ArrayList<>();
        Set<String> seen = new HashSet<>();
        for (String composition : compositions) {
            Glycan glycan = GlycanParser.parseGlycanString(composition, glycanResidues);
            if (glycan != null && glycan.mass > 0 && seen.add(glycan.name)) {
                glycans.add(glycan);
            }
        }
        return glycans;
    }

    /**
     * GlyTouCan IDs from the file's GlyTouCan column, by glycan name (the composition as {@link Glycan#toString()} writes
     * it). A composition listed with several IDs gets them all, separated by ";". Empty if the file has no such column.
     */
    public Map<String, String> getGlyTouCanIds(HashMap<String, GlycanResidue> glycanResidues) {
        Map<String, Set<String>> idSets = new LinkedHashMap<>();
        if (isTable()) {
            for (int i = 0; i < compositions.size(); i++) {
                if (!glyTouCanIds.get(i).isEmpty()) {
                    Glycan glycan = GlycanParser.parseGlycanString(compositions.get(i), glycanResidues);
                    if (glycan != null) {
                        idSets.computeIfAbsent(glycan.name, k -> new LinkedHashSet<>()).add(glyTouCanIds.get(i));
                    }
                }
            }
        }
        Map<String, String> ids = new HashMap<>();
        idSets.forEach((name, set) -> ids.put(name, String.join(";", set)));
        return ids;
    }

    /** What {@link #findUndefinedElements} found */
    public static final class UndefinedElements {
        /** Undefined names by lower-case name, in order of first use */
        public final Map<String, UndefinedElement> elements = new LinkedHashMap<>();
        /** Glycans (compositions) in the database */
        public int numGlycans;
        /** Glycans containing at least one undefined name, which the parser skips */
        public int numAffectedGlycans;

        public boolean isEmpty() {
            return elements.isEmpty();
        }
    }

    /**
     * Residue names used by the database's glycans that match no residue or mod name or alternate name (ignoring case).
     * Only formats that name residues freely are checked (compositions and old PTM-Shepherd): pGlyco and MetaMorpheus
     * use fixed one-letter codes for standard residues.
     */
    public UndefinedElements findUndefinedElements(HashMap<String, GlycanResidue> glycanResidues) throws IOException {
        UndefinedElements undefined = new UndefinedElements();
        if (isTable()) {
            for (String composition : compositions) {
                addUndefined(undefined, composition, compositionNames(composition), glycanResidues);
            }
        } else if (type == DatabaseType.byonic || type == DatabaseType.oldPTMShepherd) {
            for (String glycan : glycanStrings()) {
                List<String> names = type == DatabaseType.byonic ? compositionNames(glycan) : oldPtmsNames(glycan);
                addUndefined(undefined, glycan, names, glycanResidues);
            }
        }
        return undefined;
    }

    private static void addUndefined(UndefinedElements undefined, String glycan, List<String> names,
                                     HashMap<String, GlycanResidue> glycanResidues) {
        if (names.isEmpty()) {
            return;
        }
        undefined.numGlycans++;
        Set<String> counted = new HashSet<>();
        for (String name : names) {
            if (GlycanParser.findResidueName(name, glycanResidues) == null) {
                String key = name.toLowerCase(Locale.ROOT);
                UndefinedElement e = undefined.elements.computeIfAbsent(key, k -> new UndefinedElement(name, glycan.trim()));
                if (counted.add(key)) {
                    e.numGlycans++;
                }
            }
        }
        if (!counted.isEmpty()) {
            undefined.numAffectedGlycans++;
        }
    }

    /**
     * The glycan strings of a non-table file, with the same lines skipped as {@code GlycanParser} skips (comments and
     * headers, which contain "#", "\\", or "," or start with "%"), and tab-separated fields read separately.
     */
    private List<String> glycanStrings() throws IOException {
        List<String> glycans = new ArrayList<>();
        for (String line : new String(Files.readAllBytes(path), StandardCharsets.UTF_8).split("\\r?\\n")) {
            line = line.trim();
            if (line.isEmpty() || line.contains("#") || line.contains("\\\\") || line.contains(",") || line.startsWith("%")) {
                continue;
            }
            glycans.addAll(Arrays.asList(line.split("\t")));
        }
        return glycans;
    }

    /**
     * Residue names in a {@code Name(count)} composition, or none if it is not one (e.g. a mass in another column):
     * every ")"-separated part must be a token, as {@link GlycanParser#parseGlycanString} requires.
     */
    static List<String> compositionNames(String composition) {
        String s = composition.contains("%") ? composition.substring(0, composition.indexOf('%')) : composition;
        List<String> names = new ArrayList<>();
        for (String split : s.trim().split("\\)")) {
            Matcher m = BYONIC_TOKEN.matcher(split);
            if (!m.find()) {
                return new ArrayList<>();
            }
            names.add(m.group(1));
        }
        return names;
    }

    private static List<String> oldPtmsNames(String glycan) {
        List<String> names = new ArrayList<>();
        for (String split : glycan.split("_")) {
            Matcher m = OLD_PTMS_TOKEN.matcher(split);
            if (!m.find()) {
                return new ArrayList<>();
            }
            names.add(m.group(1));
        }
        return names;
    }
}
