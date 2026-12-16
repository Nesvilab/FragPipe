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

import static org.nesvilab.fragpipe.util.MassOffsetUtils.formatMass;

import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.stream.Collectors;
import org.nesvilab.fragpipe.exceptions.ValidationException;
import org.nesvilab.fragpipe.tools.fragger.OffsetSites.Token;
import org.nesvilab.fragpipe.tools.fragger.OffsetSites.TokenType;
import org.nesvilab.fragpipe.util.MassOffsetUtils;
import org.nesvilab.fragpipe.util.MassOffsetUtils.MassOffset;

/**
 * The mass offsets MSFragger searches for the offsets entered on the MSFragger tab, and the MSFragger parameters
 * that describe them.
 * <p><b>Fixed modifications.</b> MSFragger computes peptide and fragment masses with the fixed modifications, so a
 * mass offset on a residue with a fixed modification is a shift from the modified residue. When adjusting for fixed
 * modifications (the default), the masses entered are the full modification of the unmodified residue instead: an
 * offset of +100 on A and C, with a fixed +57.02146 on C, is searched as +100 on A and +42.97854 on C. Its peptide and
 * fragment remainders are residue masses too and shift the same way; diagnostic ions are m/z values and do not. Only
 * plain residue sites are adjusted: terminal sites, sequons, and offsets allowed anywhere are searched as entered, and
 * so is the zero offset.
 * <p><b>The zero offset</b> carries the observed delta mass only in an open search, where its sites and ions are the
 * open search's rules. Elsewhere MSFragger searches it without them, so they count only in open searches.
 * <p><b>Labile search mode</b> follows from the ions of the offsets that carry a delta mass: off if none has
 * diagnostic or remainder ions, labile if every non-zero offset has them, and partial labile, where each offset is
 * labile or not by its own ions, when only some do. MSFragger derives it by the same rule.
 * <p><b>Y ions</b> (intact peptide plus a peptide remainder) are searched for the offsets with peptide remainders.
 * <p><b>Parameters.</b> The offsets are written as {@code mass_offsets_detailed} alone, as MSFragger 4.5-rc22 and later
 * (the oldest FragPipe supports) take them; MSFragger derives the labile search mode and the Y ions from them.
 */
public final class MassOffsetSearch {

    public enum LabileMode {
        OFF("off", "off"),
        LABILE("labile", "labile"),
        PARTIAL_LABILE("partial_labile", "partial labile");

        /** Value of MSFragger's {@code labile_search_mode} */
        public final String paramValue;
        public final String label;

        LabileMode(String paramValue, String label) {
            this.paramValue = paramValue;
            this.label = label;
        }
    }

    /** One entered offset and the offsets searched for it */
    public static final class Row {
        public final MassOffset entered;
        public final List<MassOffset> searched;
        /** How fixed modifications changed (or did not change) the offset, for display */
        public final List<String> notes;

        Row(MassOffset entered, List<MassOffset> searched, List<String> notes) {
            this.entered = entered;
            this.searched = searched;
            this.notes = notes;
        }

        /** True if the offset is searched other than as entered */
        public boolean isAdjusted() {
            return searched.size() != 1 || !searched.get(0).equals(entered);
        }

        /** E.g. "100 on A; 42.97854 on C" */
        public String describeSearched() {
            return searched.stream().map(o -> formatMass(o.mass) + (o.allowedResidues.isEmpty() ? "" : " on " + o.allowedResidues))
                    .collect(Collectors.joining("; "));
        }
    }

    private final List<Row> rows;
    private final List<MassOffset> searched;
    private final boolean openSearch;
    private final LabileMode labileMode;

    private MassOffsetSearch(List<Row> rows, List<MassOffset> searched, boolean openSearch) {
        this.rows = rows;
        this.searched = searched;
        this.openSearch = openSearch;
        this.labileMode = labileMode(withDeltaMass(searched, openSearch));
    }

    /**
     * @param entered the offsets as entered (the zero offset is added if missing)
     * @param adjustForFixedMods whether the entered masses are full modifications of unmodified residues
     * @param fixedMods fixed modification mass by residue, see {@link #residueFixedMods(List)}
     * @param openSearch whether the precursor window is an open search ({@link LegacyMassOffsets#isOpenSearch}), where
     * the zero offset's sites and ions apply to the observed delta mass
     */
    public static MassOffsetSearch of(List<MassOffset> entered, boolean adjustForFixedMods, Map<Character, Double> fixedMods, boolean openSearch) {
        List<Row> rows = new ArrayList<>();
        List<MassOffset> searched = new ArrayList<>();
        boolean hasZero = entered.stream().anyMatch(MassOffset::isZero);
        if (!hasZero) {
            searched.add(new MassOffset(0));
        }
        for (MassOffset o : entered) {
            List<String> notes = new ArrayList<>();
            List<MassOffset> s = adjustForFixedMods ? adjust(o, fixedMods, notes) : Collections.singletonList(o.copy());
            rows.add(new Row(o, s, notes));
            searched.addAll(s);
        }
        return new MassOffsetSearch(rows, searched, openSearch);
    }

    /**
     * Fixed modification masses by residue, from the fixed modification table (sites such as "C (cysteine)"). Terminal
     * fixed modifications are not included.
     */
    public static Map<Character, Double> residueFixedMods(List<Mod> fixedMods) {
        Map<Character, Double> map = new TreeMap<>();
        if (fixedMods == null) {
            return map;
        }
        for (Mod m : fixedMods) {
            if (m == null || !m.isEnabled || m.sites == null || m.sites.isEmpty() || Math.abs(m.massDelta) < 0.00001) {
                continue;
            }
            char r = m.sites.charAt(0);
            if (r >= 'A' && r <= 'Z' && (m.sites.length() == 1 || m.sites.charAt(1) == ' ')) {
                map.put(r, Double.parseDouble(Float.toString(m.massDelta)));
            }
        }
        return map;
    }

    /** Fixed modification masses by residue from a fixed mods table as saved in a workflow ({@code msfragger.table.fix-mods}) */
    public static Map<Character, Double> residueFixedMods(String fixModsTable) {
        List<Mod> mods = new ArrayList<>();
        if (fixModsTable != null) {
            for (String chunk : fixModsTable.split(";")) {
                if (chunk.trim().isEmpty()) {
                    continue;
                }
                try {
                    mods.add(Mod.fromString(chunk.trim()));
                } catch (ValidationException | NumberFormatException ignored) {
                    // not a mod
                }
            }
        }
        return residueFixedMods(mods);
    }

    /**
     * The offsets to search for one entered offset when its mass is the full modification of the unmodified residue:
     * the residues with a fixed modification get an offset of their own, shifted by the fixed modification. See the
     * class description.
     */
    public static List<MassOffset> adjust(MassOffset o, Map<Character, Double> fixedMods, List<String> notes) {
        if (o.isZero() || o.allowedResidues.isEmpty() || fixedMods.isEmpty()) {
            return Collections.singletonList(o.copy());
        }
        List<Token> tokens = OffsetSites.tokenize(o.allowedResidues);
        StringBuilder base = new StringBuilder();
        boolean baseHasSite = false;
        boolean unlocalized = false;
        // shifted residues, grouped by fixed modification mass (1e-5 Da)
        Map<Long, StringBuilder> shiftedSites = new LinkedHashMap<>();
        Map<Long, Double> shiftedMass = new LinkedHashMap<>();
        Set<Character> notAdjusted = new TreeSet<>();
        for (Token t : tokens) {
            if (t.type == TokenType.UNLOCALIZED) {
                unlocalized = true;
                continue;
            }
            if (t.type == TokenType.RESIDUE && fixedMods.containsKey(t.residue())) {
                double fixed = fixedMods.get(t.residue());
                long key = Math.round(fixed * 1e5);
                shiftedSites.computeIfAbsent(key, k -> new StringBuilder()).append(t.text);
                shiftedMass.put(key, fixed);
                continue;
            }
            if (t.type == TokenType.TERMINAL && fixedMods.containsKey(t.residue())) {
                notAdjusted.add(t.residue());
            } else if (t.type == TokenType.SEQUON) {
                for (char r : OffsetSites.sequonMarkedResidues(t.regex())) {
                    if (fixedMods.containsKey(r)) {
                        notAdjusted.add(r);
                    }
                }
            }
            base.append(t.text);
            baseHasSite = true;
        }
        if (!notAdjusted.isEmpty()) {
            notes.add(notAdjusted.stream().map(String::valueOf).collect(Collectors.joining(", "))
                    + (notAdjusted.size() == 1 ? " has a fixed modification" : " have fixed modifications")
                    + ", but terminal and sequon sites are searched as entered (not adjusted).");
        }
        if (shiftedSites.isEmpty()) {
            return Collections.singletonList(o.copy());
        }
        String marker = unlocalized ? "-" : "";
        List<MassOffset> out = new ArrayList<>();
        if (baseHasSite) {
            out.add(new MassOffset(o.mass, base + marker, o.diagnosticIons.clone(), o.peptideRemainderIons.clone(), o.fragmentRemainderIons.clone()));
        }
        for (Map.Entry<Long, StringBuilder> e : shiftedSites.entrySet()) {
            double fixed = shiftedMass.get(e.getKey());
            MassOffset shifted = new MassOffset(o.mass - fixed, e.getValue() + marker, o.diagnosticIons.clone(),
                    shift(o.peptideRemainderIons, -fixed), shift(o.fragmentRemainderIons, -fixed));
            out.add(shifted);
            notes.add(String.format("%s %s a fixed modification of %s Da: searched as %s Da on %s%s.", e.getValue(),
                    e.getValue().length() == 1 ? "has" : "have", formatMass(fixed), formatMass(shifted.mass), e.getValue(),
                    o.peptideRemainderIons.length + o.fragmentRemainderIons.length > 0 ? ", with its remainders shifted by " + formatMass(-fixed) : ""));
        }
        return out;
    }

    private static double[] shift(double[] values, double by) {
        double[] out = new double[values.length];
        for (int i = 0; i < values.length; i++) {
            out[i] = values[i] + by;
        }
        return out;
    }

    /** True if adjusting for fixed modifications would change any of the offsets */
    public static boolean anyAdjusted(List<MassOffset> offsets, Map<Character, Double> fixedMods) {
        for (MassOffset o : offsets) {
            List<MassOffset> a = adjust(o, fixedMods, new ArrayList<>());
            if (a.size() != 1 || !a.get(0).equals(o)) {
                return true;
            }
        }
        return false;
    }

    /**
     * The labile search mode of these offsets (MSFragger's rule): off if none has ions, labile if every non-zero offset
     * has them, partial labile otherwise. Give it the offsets that carry a delta mass ({@link #withDeltaMass}).
     */
    static LabileMode labileMode(List<MassOffset> offsets) {
        boolean anyIons = offsets.stream().anyMatch(MassOffset::hasLabileIons);
        if (!anyIons) {
            return LabileMode.OFF;
        }
        List<MassOffset> nonZero = offsets.stream().filter(o -> !o.isZero()).collect(Collectors.toList());
        if (nonZero.stream().allMatch(MassOffset::hasLabileIons)) {
            return LabileMode.LABILE;
        }
        return LabileMode.PARTIAL_LABILE;
    }

    /** The offsets that carry the observed delta mass: the non-zero ones, and the zero offset in an open search */
    static List<MassOffset> withDeltaMass(List<MassOffset> offsets, boolean openSearch) {
        return openSearch ? offsets : offsets.stream().filter(o -> !o.isZero()).collect(Collectors.toList());
    }

    public List<Row> getRows() {
        return rows;
    }

    /** The offsets MSFragger searches, the zero offset first if it was not entered */
    public List<MassOffset> getSearched() {
        return searched;
    }

    /**
     * The searched offsets that carry the observed delta mass: the non-zero ones, and in an open search the zero offset,
     * whose sites and ions are the open search's rules
     */
    public List<MassOffset> getSearchedWithDeltaMass() {
        return withDeltaMass(searched, openSearch);
    }

    /** True if the precursor window is an open search */
    public boolean isOpenSearch() {
        return openSearch;
    }

    /** The labile search mode MSFragger searches these offsets with (see the class description) */
    public LabileMode getLabileMode() {
        return labileMode;
    }

    /**
     * True if the zero offset has sites or ions that are not used because this is not an open search: MSFragger
     * searches it without them.
     */
    public boolean hasUnusedZeroOffsetRules() {
        return !openSearch && searched.stream().anyMatch(o -> o.isZero() && (o.hasLabileIons() || !o.allowedResidues.isEmpty()));
    }

    /** True if there is any offset other than zero */
    public boolean isMassOffsetSearch() {
        return searched.stream().anyMatch(o -> !o.isZero());
    }

    /** The masses of the searched non-zero offsets */
    public Set<Float> nonZeroMasses() {
        Set<Float> out = new TreeSet<>();
        for (MassOffset o : searched) {
            if (Math.abs(o.mass) > 0.01) {
                out.add((float) o.mass);
            }
        }
        return out;
    }

    /** The searched masses (including 0, without repeats) separated by '/', as for PTM-Shepherd's {@code mass_offsets} */
    public String massOffsetsList() {
        Set<String> masses = new java.util.LinkedHashSet<>();
        for (MassOffset o : searched) {
            masses.add(formatMass(o.mass));
        }
        return String.join("/", masses);
    }

    public long countLabile() {
        return searched.stream().filter(o -> !o.isZero() && o.hasLabileIons()).count();
    }

    /** True if an offset that carries a delta mass has peptide remainders: MSFragger searches Y ions for them */
    public boolean hasPeptideRemainders() {
        return withDeltaMass(searched, openSearch).stream().anyMatch(o -> o.peptideRemainderIons.length > 0);
    }

    /** True if an offset that carries a delta mass has fragment remainders other than 0 (which need localize_delta_mass) */
    public boolean hasSearchedFragmentRemainders() {
        return withDeltaMass(searched, openSearch).stream().anyMatch(MassOffset::hasSearchedFragmentRemainders);
    }

    public boolean hasDiagnosticIons() {
        return withDeltaMass(searched, openSearch).stream().anyMatch(o -> o.diagnosticIons.length > 0);
    }

    public long countAdjusted() {
        return rows.stream().filter(Row::isAdjusted).count();
    }

    /** MSFragger parameter values (as in a params file) for these offsets: the detailed offset list alone */
    public Map<String, String> paramValues() {
        Map<String, String> m = new LinkedHashMap<>();
        m.put(MsfraggerParams.PROP_mass_offsets_detailed, MassOffsetUtils.toListString(searched));
        return m;
    }

    /** Set the offset parameters of {@code p}, removing the offset parameters MSFragger no longer takes */
    public void applyTo(MsfraggerParams p) {
        for (String k : LegacyMassOffsets.LEGACY_PROPS) {
            p.getProps().removeProp(k);
        }
        paramValues().forEach((k, v) -> p.getProps().setProp(k, v));
    }

    /**
     * The search described by a saved workflow or a result's fragpipe.workflow ({@code msfragger.}-prefixed keys):
     * its offsets, fixed-mod adjustment, fixed modifications, and precursor window. Workflows from earlier FragPipe
     * versions are read with {@link LegacyMassOffsets}.
     */
    public static MassOffsetSearch fromWorkflow(Map<String, String> props) {
        Map<String, String> m = new java.util.HashMap<>(props);
        LegacyMassOffsets.migrateWorkflow(m);
        List<MassOffset> offsets = MassOffsetUtils.parseList(m.get("msfragger." + MsfraggerParams.PROP_mass_offsets_detailed));
        boolean adjust = Boolean.parseBoolean(m.getOrDefault(LegacyMassOffsets.WORKFLOW_KEY_ADJUST, "true"));
        boolean open = LegacyMassOffsets.isOpenSearch(m.get("msfragger." + MsfraggerParams.PROP_precursor_mass_units),
                m.get("msfragger." + MsfraggerParams.PROP_precursor_mass_lower), m.get("msfragger." + MsfraggerParams.PROP_precursor_mass_upper));
        return of(offsets, adjust, residueFixedMods(m.get("msfragger.table.fix-mods")), open);
    }

    /** A one-line description of how the labile mode was chosen */
    public String describeLabileMode() {
        switch (labileMode) {
            case LABILE:
                return "labile: every offset has diagnostic or remainder ions";
            case PARTIAL_LABILE:
                return "partial labile: offsets with diagnostic or remainder ions are labile, the others are not";
            default:
                return "off: no offset has diagnostic or remainder ions";
        }
    }
}
