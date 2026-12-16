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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertThrows;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.fragpipe.tools.glyco.GlycanTypesCheck.COL_NAME;
import static org.nesvilab.fragpipe.tools.glyco.GlycanTypesCheck.COL_REQUIREMENTS;
import static org.nesvilab.fragpipe.tools.glyco.GlycanTypesCheck.COL_SITES;

import java.util.Arrays;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.stream.Collectors;
import org.junit.Test;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.Severity;
import org.nesvilab.fragpipe.tools.glyco.GlycanTypes.Requirement;
import org.nesvilab.fragpipe.tools.glyco.GlycanTypes.GlycanType;
import org.nesvilab.fragpipe.tools.glyco.GlycanTypesCheck.Issue;

/**
 * The glycan types' compact form ({@link GlycanTypes}): reading, writing, the defaults, and the checks of the editor
 * ({@link GlycanTypesCheck}). {@link #theDefaultsReproduceGlycoReportersBuiltInRules} is the matching the format means,
 * run against GlycoReporter's built-in classifier.
 */
public class GlycanTypesTest {

    @Test
    public void theDefaultsAreInTheirCanonicalForm() {
        assertEquals(GlycanTypes.DEFAULT, GlycanTypes.format(GlycanTypes.defaults()));
        assertEquals(Arrays.asList("Sialofucosylated", "Sialylated", "Fucosylated", "Phosphomannose", "Truncated",
                "Oligomannose", "Complex/Hybrid", "O-glycan"),
                GlycanTypes.defaults().stream().map(t -> t.name).collect(Collectors.toList()));
        assertFalse(GlycanTypesCheck.run(GlycanTypes.defaults(), null).hasErrors());
        assertTrue(GlycanTypesCheck.run(GlycanTypes.defaults(), null).getIssues().isEmpty());
    }

    @Test
    public void rangesAreExactAtLeastOrBetween() {
        List<Requirement> r = GlycanTypes.parseRequirements("Fuc(1+) Hex(0-3) HexNAc(2) NeuAc + NeuGc ( 1 + ), *(0)");
        assertEquals(5, r.size());
        assertRequirement(r.get(0), List.of("Fuc"), 1, null);
        assertRequirement(r.get(1), List.of("Hex"), 0, 3);
        assertRequirement(r.get(2), List.of("HexNAc"), 2, 2);
        assertRequirement(r.get(3), List.of("NeuAc", "NeuGc"), 1, null);
        assertTrue(r.get(4).isOther());
        assertEquals(0, r.get(4).min);
        assertEquals(Integer.valueOf(0), r.get(4).max);
        assertEquals("Fuc(1+) Hex(0-3) HexNAc(2) NeuAc+NeuGc(1+) *(0)", GlycanTypes.requirementsText(r));
        assertTrue(GlycanTypes.parseRequirements("  ").isEmpty());
    }

    @Test
    public void requirementsThatCannotBeReadSayWhy() {
        for (String bad : new String[]{"Fuc", "Fuc(1", "(1+)", "Fuc(3-1)", "Fuc(a)", "Fuc(-1)", "*+Hex(0)",
                "Neu-Ac(1)", "NeuAc+(1)", "Fuc(1+)[S]"}) {
            IllegalArgumentException ex = assertThrows(bad, IllegalArgumentException.class,
                    () -> GlycanTypes.parseRequirements(bad));
            assertFalse(bad, ex.getMessage().isEmpty());
        }
    }

    @Test
    public void sitesAreUppercaseLettersEachOnce() {
        assertEquals("ST", GlycanTypes.parseSites("s, t"));
        assertEquals("NST", GlycanTypes.parseSites("N S T s"));
        assertEquals("", GlycanTypes.parseSites(""));
        assertThrows(IllegalArgumentException.class, () -> GlycanTypes.parseSites("N1"));
        assertEquals("S or T", GlycanTypes.describeSites("ST"));
        assertEquals("N, S or T", GlycanTypes.describeSites("NST"));
        assertEquals("any residue", GlycanTypes.describeSites(""));
    }

    @Test
    public void aTypeWithoutSitesCannotBeRead() {
        assertThrows(IllegalArgumentException.class, () -> GlycanTypes.parse("Sialylated NeuAc(1+)"));
        assertEquals(new GlycanType("Any", "", ""), GlycanTypes.parse("Any[]").get(0));
    }

    @Test
    public void typesAreSplitAtSemicolonsAndLineBreaks() {
        List<GlycanType> types = GlycanTypes.parse(" High mannose [N] HexNAc(2) Hex(5+) *(0) ;\nO-glycan[ST]\r\n;;");
        assertEquals(Arrays.asList(new GlycanType("High mannose", "N", "HexNAc(2) Hex(5+) *(0)"), new GlycanType("O-glycan", "ST", "")),
                types);
        assertEquals("High mannose[N]HexNAc(2)Hex(5+)*(0);O-glycan[ST]", GlycanTypes.format(types));
    }

    @Test
    public void theDefaultsWrittenAnotherWayAreStillTheDefaults() {
        assertTrue(GlycanTypes.isDefault(null));
        assertTrue(GlycanTypes.isDefault(" "));
        assertTrue(GlycanTypes.isDefault(GlycanTypes.DEFAULT));
        final String spaced = GlycanTypes.defaults().stream()
                .map(t -> t.name + " [" + t.sites.toLowerCase(Locale.ROOT) + "] " + t.requirements.replace(")", ") "))
                .collect(Collectors.joining(";\n"));
        assertTrue(spaced, GlycanTypes.isDefault(spaced));
        assertNull(GlycanTypes.toArgument(spaced));
        assertFalse(GlycanTypes.isDefault(GlycanTypes.DEFAULT.replace("Fuc(1+);Phospho", "Fuc(2+);Phospho")));
        // the order is part of the types
        assertFalse(GlycanTypes.isDefault("O-glycan[ST];" + GlycanTypes.DEFAULT.replace(";O-glycan[ST]", "")));
    }

    @Test
    public void customTypesAreGivenInTheirCanonicalForm() {
        assertEquals("Paucimannose[N]HexNAc(2)Hex(1-3)Fuc(0-1)*(0);O-glycan[ST]",
                GlycanTypes.toArgument("Paucimannose[n]HexNAc(2) Hex(1-3) Fuc(0-1) *(0);O-glycan[S,T]"));
    }

    @Test
    public void typesWithErrorsAreNotGiven() {
        IllegalArgumentException ex = assertThrows(IllegalArgumentException.class,
                () -> GlycanTypes.toArgument("Sialylated[N]NeuAc(1+);Unknown[N]"));
        assertTrue(ex.getMessage(), ex.getMessage().startsWith("Glycan type 2 (Unknown):"));
        assertThrows(IllegalArgumentException.class, () -> GlycanTypes.toArgument("A[N]Fuc(2-1)"));
        assertThrows(IllegalArgumentException.class, () -> GlycanTypes.toArgument("A[N1]"));
        assertThrows(IllegalArgumentException.class, () -> GlycanTypes.toArgument("A[N];a[ST]"));
    }

    @Test
    public void eachTypeIsSaidInWords() {
        final Map<String, String> meaning = new LinkedHashMap<>();
        GlycanTypes.defaults().forEach(t -> meaning.put(t.name, GlycanTypes.describe(t)));
        assertEquals("On N, with NeuAc + NeuGc ≥ 1 and Fuc ≥ 1", meaning.get("Sialofucosylated"));
        assertEquals("On N, with HexNAc ≤ 2, Hex ≤ 3 and no other residues or modifications", meaning.get("Truncated"));
        assertEquals("On N, with HexNAc ≤ 2 and Hex ≥ 4", meaning.get("Oligomannose"));
        assertEquals("On N, any composition", meaning.get("Complex/Hybrid"));
        assertEquals("On S or T, any composition", meaning.get("O-glycan"));
        assertEquals("On any residue, with HexNAc = 2, Hex 5 to 9 and no NeuAc",
                GlycanTypes.describe(new GlycanType("X", "", "HexNAc(2) Hex(5-9) NeuAc(0)")));
        assertNull(GlycanTypes.describe(new GlycanType("X", "N", "Hex(")));
    }

    @Test
    public void theCheckFlagsEachCell() {
        final List<GlycanType> types = Arrays.asList(
                new GlycanType("Sialylated", "N", "NeuAc+NeuGc(1+)"),
                new GlycanType("", "", ""),                              // blank: ignored
                new GlycanType("sialylated", "N", "Fuc(1+)"),            // the same name, ignoring case
                new GlycanType("Weird", "N1", "Fucose(1+) Hex(1+) Hex(0-3)"),
                new GlycanType("", "N", "Hex(1)"),                       // no name
                new GlycanType("Rest", "N", ""),
                new GlycanType("Below rest", "N", "Fuc(1+)"),            // never reached: Rest takes every glycan on N
                new GlycanType("Anywhere", "", "Fuc(1+)"),               // reached: Rest only covers N
                new GlycanType("Odd site", "X", ""));
        final Set<String> defined = new HashSet<>(Arrays.asList("hexnac", "hex", "fuc", "neuac", "neugc"));
        final GlycanTypesCheck check = GlycanTypesCheck.run(types, name -> defined.contains(name.toLowerCase(Locale.ROOT)));
        assertTrue(check.getIssues(1).isEmpty());
        assertIssue(check, 2, COL_NAME, Severity.ERROR);
        assertIssue(check, 3, COL_SITES, Severity.ERROR);
        assertIssue(check, 4, COL_NAME, Severity.ERROR);
        assertIssue(check, 6, null, Severity.WARNING);
        assertTrue(check.getIssues(7).isEmpty());
        assertIssue(check, 8, COL_SITES, Severity.WARNING);
        // Fucose is not defined, and Hex is in two requirements
        assertEquals(2, check.getIssues(3).stream().filter(i -> COL_REQUIREMENTS.equals(i.column)
                && i.severity == Severity.WARNING).count());
        // errors first
        assertEquals(Severity.ERROR, check.getIssues().get(0).severity);
    }

    private static void assertIssue(GlycanTypesCheck check, int row, String column, Severity severity) {
        List<Issue> issues = check.getIssues(row);
        assertTrue("row " + row + ": " + issues, issues.stream()
                .anyMatch(i -> (column == null ? i.column == null : column.equals(i.column)) && i.severity == severity));
    }

    private static void assertRequirement(Requirement r, List<String> residues, int min, Integer max) {
        assertEquals(residues, r.residues);
        assertEquals(min, r.min);
        assertEquals(max, r.max);
    }

    /**
     * The defaults, matched as {@link GlycanTypes} says, give every glycan on N, S or T, or on a residue that is not
     * known, the type GlycoReporter's built-in rules give it ({@code GlycanTypeClassifier} in GlycoReporter 0.2.2).
     */
    @Test
    public void theDefaultsReproduceGlycoReportersBuiltInRules() {
        final List<GlycanType> types = GlycanTypes.defaults();
        int compared = 0;
        for (char site : new char[]{'N', 'S', 'T', 0}) {
            for (int hexNAc = 0; hexNAc <= 5; hexNAc++) {
                for (int hex = 0; hex <= 10; hex++) {
                    for (int fuc = 0; fuc <= 2; fuc++) {
                        for (int neuAc = 0; neuAc <= 2; neuAc++) {
                            for (int neuGc = 0; neuGc <= 1; neuGc++) {
                                for (int phospho = 0; phospho <= 1; phospho++) {
                                    for (int sulfo = 0; sulfo <= 1; sulfo++) {
                                        Map<String, Integer> glycan = new LinkedHashMap<>();
                                        glycan.put("HexNAc", hexNAc);
                                        glycan.put("Hex", hex);
                                        glycan.put("Fuc", fuc);
                                        glycan.put("NeuAc", neuAc);
                                        glycan.put("NeuGc", neuGc);
                                        glycan.put("Phospho", phospho);
                                        glycan.put("Sulfo", sulfo);
                                        if (glycan.values().stream().allMatch(c -> c == 0)) {
                                            continue;
                                        }
                                        assertEquals(glycan + " on " + site, builtIn(glycan, site == 'S' || site == 'T'),
                                                match(types, glycan, site));
                                        compared++;
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }
        assertTrue(compared > 10000);
    }

    /** A glycan on any other amino acid matches none of the defaults. */
    @Test
    public void aGlycanOnAnotherResidueIsUnknown() {
        assertEquals(GlycanTypes.UNKNOWN, match(GlycanTypes.defaults(), Map.of("Hex", 1), 'W'));
    }

    /** GlycoReporter 0.2.2's {@code GlycanTypeClassifier.classify}. */
    private static String builtIn(Map<String, Integer> glycan, boolean oLinked) {
        if (oLinked) {
            return "O-glycan";
        }
        final int hexNAc = glycan.get("HexNAc");
        final int hex = glycan.get("Hex");
        final boolean sialic = glycan.get("NeuAc") > 0 || glycan.get("NeuGc") > 0;
        final boolean fucose = glycan.get("Fuc") > 0;
        if (sialic && fucose) {
            return "Sialofucosylated";
        }
        if (sialic) {
            return "Sialylated";
        }
        if (fucose) {
            return "Fucosylated";
        }
        if (glycan.get("Phospho") > 0) {
            return "Phosphomannose";
        }
        final boolean withinCore = hexNAc <= 2 && hex <= 3 && glycan.entrySet().stream()
                .allMatch(e -> e.getValue() == 0 || e.getKey().equals("HexNAc") || e.getKey().equals("Hex"));
        if (withinCore) {
            return "Truncated";
        }
        if (hexNAc < 3 && hex > 3) {
            return "Oligomannose";
        }
        return "Complex/Hybrid";
    }

    /**
     * The matching {@link GlycanTypes} describes: the first type whose sites hold {@code site} (0: not known, which any
     * type's sites hold) and whose every requirement the glycan meets, or {@value GlycanTypes#UNKNOWN}.
     */
    private static String match(List<GlycanType> types, Map<String, Integer> glycan, char site) {
        for (GlycanType type : types) {
            final String sites = GlycanTypes.parseSites(type.sites);
            if (site != 0 && !sites.isEmpty() && sites.indexOf(site) < 0) {
                continue;
            }
            final List<Requirement> requirements = GlycanTypes.parseRequirements(type.requirements);
            final Set<String> named = requirements.stream().flatMap(r -> r.residues.stream())
                    .map(n -> n.toLowerCase(Locale.ROOT)).collect(Collectors.toSet());
            boolean all = true;
            for (Requirement r : requirements) {
                int count = 0;
                for (Map.Entry<String, Integer> e : glycan.entrySet()) {
                    final String name = e.getKey().toLowerCase(Locale.ROOT);
                    final boolean counted = r.isOther() ? !named.contains(name)
                            : r.residues.stream().anyMatch(n -> n.equalsIgnoreCase(name));
                    if (counted) {
                        count += e.getValue();
                    }
                }
                if (count < r.min || (r.max != null && count > r.max)) {
                    all = false;
                    break;
                }
            }
            if (all) {
                return type.name;
            }
        }
        return GlycanTypes.UNKNOWN;
    }
}
