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
import java.util.List;
import java.util.Locale;
import java.util.Map;
import umich.ms.glyco.Glycan;
import umich.ms.glyco.GlycanResidue;

/**
 * Writes a loaded glycan database to a file, in one of the {@link Format}s. Tables can be loaded back into FragPipe,
 * GlyTouCan IDs included (see {@link GlycanDatabaseFile}).
 */
public final class GlycanDatabaseWriter {

    public enum Format {
        TSV("Table, tab-separated (.tsv)", "tsv", "One glycan per row with a header row and the selected columns. "
                + "Opens in spreadsheet programs and can be loaded back into FragPipe."),
        CSV("Table, comma-separated (.csv)", "csv", "Same as the tab-separated table, separated by commas instead."),
        COMPOSITIONS("Composition list (.glyc)", "glyc", "Compositions only, one per line, like the built-in glycan databases."),
        BYONIC("Byonic (.txt)", "txt", "Composition followed by \" % \" and its monoisotopic mass on each line, "
                + "the glycan database format Byonic reads.");

        public final String label;
        public final String extension;
        public final String description;

        Format(String label, String extension, String description) {
            this.label = label;
            this.extension = extension;
            this.description = description;
        }

        /** True if the format has optional columns ({@link Options#mass} etc.) */
        public boolean isTable() {
            return this == TSV || this == CSV;
        }

        @Override
        public String toString() {
            return label;
        }
    }

    public static final class Options {
        public Format format = Format.TSV;
        public boolean mass = true;
        public boolean elementalComposition = false;
        public boolean glyTouCanId = true;
    }

    public static final String HEADER_COMPOSITION = "Composition";
    public static final String HEADER_MASS = "Monoisotopic mass";
    public static final String HEADER_ELEMENTAL = "Elemental composition";
    public static final String HEADER_GLYTOUCAN = "GlyTouCan ID";

    private GlycanDatabaseWriter() {
    }

    /**
     * The lines to write.
     * @param glyTouCanIds IDs by glycan name ({@link Glycan#name}); glycans without one get an empty ID
     */
    public static List<String> lines(List<Glycan> glycans, Map<String, String> glyTouCanIds, Options options) {
        List<String> lines = new ArrayList<>();
        if (options.format.isTable()) {
            String delimiter = options.format == Format.TSV ? "\t" : ",";
            List<String> header = new ArrayList<>();
            header.add(HEADER_COMPOSITION);
            if (options.mass) {
                header.add(HEADER_MASS);
            }
            if (options.elementalComposition) {
                header.add(HEADER_ELEMENTAL);
            }
            if (options.glyTouCanId) {
                header.add(HEADER_GLYTOUCAN);
            }
            lines.add(String.join(delimiter, header));
            for (Glycan glycan : glycans) {
                List<String> fields = new ArrayList<>();
                fields.add(glycan.name);
                if (options.mass) {
                    fields.add(formatMass(glycan.mass));
                }
                if (options.elementalComposition) {
                    fields.add(elementalComposition(glycan));
                }
                if (options.glyTouCanId) {
                    fields.add(glyTouCanIds.getOrDefault(glycan.name, ""));
                }
                lines.add(String.join(delimiter, fields));
            }
        } else {
            for (Glycan glycan : glycans) {
                lines.add(options.format == Format.BYONIC ? glycan.name + " % " + formatMass(glycan.mass) : glycan.name);
            }
        }
        return lines;
    }

    public static void write(Path file, List<Glycan> glycans, Map<String, String> glyTouCanIds, Options options) throws IOException {
        Files.write(file, lines(glycans, glyTouCanIds, options), StandardCharsets.UTF_8);
    }

    static String formatMass(double mass) {
        return String.format(Locale.ROOT, "%.4f", mass);
    }

    /** The glycan's elemental composition, or empty if any of its residues or mods has none defined (it would be incomplete) */
    static String elementalComposition(Glycan glycan) {
        for (GlycanResidue residue : glycan.composition.keySet()) {
            if (residue.elementalComp == null || residue.elementalComp.composition.isEmpty()) {
                return "";
            }
        }
        return glycan.getElementalCompositionStr();
    }
}
