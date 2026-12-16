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

import static org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.COMMON_Y_IONS_NGLYCAN;
import static org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.COMMON_Y_IONS_OGLYCAN;
import static org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.DEFAULT_NUM_COMMON_Y_IONS_NGLYCAN;
import static org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.DEFAULT_NUM_COMMON_Y_IONS_OGLYCAN;
import static org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.GLYCAN_MODS_NAME;
import static org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.GLYCAN_RESIDUES_NAME;
import static org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.MAX_DIAGNOSTIC_IONS;
import static org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.OXONIUM_IONS_NAME;

import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.TreeSet;
import java.util.stream.Collectors;
import org.junit.Assert;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.OxoniumTable;
import umich.ms.glyco.Glycan;
import umich.ms.glyco.GlycanParser;
import umich.ms.glyco.GlycanResidue;

/**
 * Diagnostic and Y ions written into detailed glycan offsets, using the residue, mod, and oxonium tables FragPipe ships.
 */
public class GlycoMassLoaderTest {

  private static final Path TABLES = FragpipeLocations.get().getDirGlycanDatabases();
  private static final double TOL = 0.0001;

  private static HashMap<String, GlycanResidue> residues;
  private static OxoniumTable oxoniumTable;
  private static List<String> defaultOxoniums;

  @BeforeClass
  public static void loadShippedTables() {
    residues = GlycanParser.parseGlycoResiduesDB(TABLES.resolve(GLYCAN_RESIDUES_NAME).toString());
    residues.putAll(GlycanParser.parseGlycoModsDB(TABLES.resolve(GLYCAN_MODS_NAME).toString(), residues.size(), residues));
    oxoniumTable = OxoniumTable.load(TABLES.resolve(OXONIUM_IONS_NAME), residues);
    defaultOxoniums = GlycoMassLoader.getDefaultOxoniumIons(oxoniumTable);
  }

  private static Glycan glycan(String composition) {
    Glycan glycan = GlycanParser.parseGlycanString(composition, residues);
    Assert.assertNotNull("could not parse " + composition, glycan);
    return glycan;
  }

  private static List<Double> commonYs(String composition, boolean nGlycan, int numCommonYs) {
    return GlycoMassLoader.getCommonYIonMasses(glycan(composition), residues, nGlycan,
        GlycoMassLoader.getCommonYIonHashes(nGlycan, numCommonYs, residues));
  }

  private static void assertMasses(List<Double> expected, List<Double> actual) {
    Assert.assertEquals("masses " + actual, expected.size(), actual.size());
    for (int i = 0; i < expected.size(); i++) {
      Assert.assertEquals("mass " + i + " of " + actual, expected.get(i), actual.get(i), TOL);
    }
  }

  private static TreeSet<Long> roundedMasses(List<String> masses) {
    return masses.stream().map(m -> Math.round(Double.parseDouble(m) * 1000)).collect(Collectors.toCollection(TreeSet::new));
  }

  /** The generic list is the first non-diagnostic ions in the oxonium table, in table order. */
  /** A new loader starts from the residue and modification definitions in resources/glycan-databases. */
  @Test
  public void newLoaderStartsFromTheShippedDefinitions() {
    GlycoMassLoader loader = new GlycoMassLoader(false);

    Assert.assertEquals(203.07937, loader.glycanResidues.get("HexNAc").mass, TOL);
    Assert.assertEquals(79.95681763, loader.glycanMods.get("Sulfo").mass, TOL);
  }

  @Test
  public void genericOxoniumListIsTheFirstNonDiagnosticIonsInTheTable() {
    Assert.assertEquals(10, MAX_DIAGNOSTIC_IONS);
    Assert.assertEquals(Arrays.asList("186.07609", "168.06553", "144.06560", "138.05500", "126.05500", "163.06010", "204.08665",
        "366.13947", "407.16602", "528.19229"), defaultOxoniums);
  }

  /** Fucose oxonium ions are rarely seen for core fucose, so fucosylated glycans must not be limited to them. */
  @Test
  public void fucosylatedGlycansGetTheGenericOxoniumList() {
    for (String composition : Arrays.asList("HexNAc(4)Hex(5)Fuc(1)", "HexNAc(2)Hex(3)Fuc(1)", "HexNAc(5)Hex(4)Fuc(3)", "HexNAc(2)Hex(5)")) {
      Assert.assertEquals(composition, defaultOxoniums, GlycoMassLoader.getDiagnosticIons(glycan(composition), oxoniumTable, defaultOxoniums));
    }
  }

  /** A fucosylated glycan with a residue that has diagnostic ions gets only that residue's ions, and no fucose ions. */
  @Test
  public void sialylatedFucosylatedGlycanGetsOnlySialicAcidIons() {
    List<String> diagnostic = GlycoMassLoader.getDiagnosticIons(glycan("HexNAc(4)Hex(5)Fuc(1)NeuAc(1)"), oxoniumTable, defaultOxoniums);
    Assert.assertEquals(new TreeSet<>(Arrays.asList(274092L, 292103L, 657235L)), roundedMasses(diagnostic));
  }

  /** NeuAc (3 ions), Acetyl (6) and Na (3) have 12 diagnostic ions: the first 10 in the table are kept. */
  @Test
  public void diagnosticIonsAreCappedInTableOrder() {
    List<String> diagnostic = GlycoMassLoader.getDiagnosticIons(glycan("HexNAc(4)Hex(5)NeuAc(2)Acetyl(1)Na(1)"), oxoniumTable, defaultOxoniums);
    Assert.assertEquals(diagnostic.toString(), MAX_DIAGNOSTIC_IONS, diagnostic.size());
    TreeSet<Long> masses = roundedMasses(diagnostic);
    Assert.assertTrue("NeuAc ions " + diagnostic, masses.containsAll(Arrays.asList(274092L, 292103L, 657235L)));
    Assert.assertTrue("first Na ion (HexNAc(1)Na(1)) " + diagnostic, masses.contains(226069L));
    Assert.assertFalse("later Na ion (Hex(1)Na(1)) " + diagnostic, masses.contains(185042L));
  }

  @Test
  public void commonYIonsAreInRankedOrder() {
    Assert.assertEquals(10, COMMON_Y_IONS_NGLYCAN.size());
    assertMasses(Arrays.asList(203.07937, 406.15874, 568.21156, 730.26438, 892.3172, 609.23811, 771.29093, 812.31748, 349.13728, 552.21665),
        commonYs("HexNAc(4)Hex(5)Fuc(1)NeuAc(2)", true, COMMON_Y_IONS_NGLYCAN.size()));
    Assert.assertEquals(11, COMMON_Y_IONS_OGLYCAN.size());
    assertMasses(Arrays.asList(203.07937, 365.13219, 406.15874, 568.21156, 730.26438, 892.3172, 609.23811, 771.29093, 812.31748, 349.13728, 552.21665),
        commonYs("HexNAc(4)Hex(5)Fuc(1)NeuAc(2)", false, COMMON_Y_IONS_OGLYCAN.size()));
  }

  @Test
  public void nGlycanDefaultIsTheFiveMostCommonYIons() {
    Assert.assertEquals(5, DEFAULT_NUM_COMMON_Y_IONS_NGLYCAN);
    assertMasses(Arrays.asList(203.07937, 406.15874, 568.21156, 730.26438, 892.3172), commonYs("HexNAc(2)Hex(5)", true, DEFAULT_NUM_COMMON_Y_IONS_NGLYCAN));
    assertMasses(Arrays.asList(203.07937, 406.15874, 568.21156, 730.26438, 892.3172), commonYs("HexNAc(4)Hex(5)Fuc(1)NeuAc(2)", true, DEFAULT_NUM_COMMON_Y_IONS_NGLYCAN));
  }

  @Test
  public void oGlycanDefaultIsTheThreeMostCommonYIons() {
    Assert.assertEquals(3, DEFAULT_NUM_COMMON_Y_IONS_OGLYCAN);
    assertMasses(Arrays.asList(203.07937, 365.13219, 406.15874), commonYs("HexNAc(2)Hex(2)", false, DEFAULT_NUM_COMMON_Y_IONS_OGLYCAN));
    assertMasses(Arrays.asList(203.07937, 365.13219), commonYs("HexNAc(1)Hex(1)NeuAc(1)", false, DEFAULT_NUM_COMMON_Y_IONS_OGLYCAN));
    assertMasses(Arrays.asList(203.07937), commonYs("HexNAc(1)NeuAc(1)", false, DEFAULT_NUM_COMMON_Y_IONS_OGLYCAN));
  }

  /** Common Y ions a glycan cannot produce are dropped rather than replaced by the next most common. */
  @Test
  public void commonYIonsTheGlycanCannotMakeAreDropped() {
    assertMasses(Arrays.asList(203.07937, 406.15874, 568.21156, 730.26438), commonYs("HexNAc(2)Hex(2)", true, DEFAULT_NUM_COMMON_Y_IONS_NGLYCAN));
    assertMasses(Arrays.asList(203.07937, 406.15874, 568.21156, 730.26438), commonYs("HexNAc(2)Hex(2)", true, COMMON_Y_IONS_NGLYCAN.size()));
    assertMasses(Arrays.asList(203.07937, 406.15874, 568.21156, 730.26438, 892.3172, 349.13728, 552.21665),
        commonYs("HexNAc(2)Hex(3)Fuc(1)", true, COMMON_Y_IONS_NGLYCAN.size()));
    assertMasses(Arrays.asList(203.07937), commonYs("HexNAc(1)", true, DEFAULT_NUM_COMMON_Y_IONS_NGLYCAN));
  }

  @Test
  public void numberOfCommonYIonsIsClampedToTheList() {
    assertMasses(new ArrayList<>(), commonYs("HexNAc(4)Hex(5)Fuc(1)", true, 0));
    Assert.assertEquals(COMMON_Y_IONS_NGLYCAN.size(), GlycoMassLoader.getCommonYIonHashes(true, COMMON_Y_IONS_NGLYCAN.size() + 5, residues).size());
  }

  @Test
  public void maxMassModeKeepsAllYIonsBelowTheMass() {
    List<Double> masses = GlycoMassLoader.getYIonMassesBelow(glycan("HexNAc(2)Hex(3)"), residues, true, 600);
    masses.sort(Double::compare);
    assertMasses(Arrays.asList(203.07937, 406.15874, 568.21156), masses);
  }

  /** One offset per unique mass, with Y0 always included in common Y-ion mode. */
  @Test
  public void detailedOffsetsString() {
    List<Glycan> glycans = Arrays.asList(glycan("HexNAc(2)Hex(3)Fuc(1)"), glycan("HexNAc(1)NeuAc(1)"), glycan("HexNAc(2)Hex(3)Fuc(1)"));
    String offsets = GlycoMassLoader.getGlycanDetailedOffsets(glycans, residues, oxoniumTable, "{N[^P][ST]}", true, true,
        GlycoMassLoader.getCommonYIonHashes(true, DEFAULT_NUM_COMMON_Y_IONS_NGLYCAN, residues), 900, "203.07937");
    Assert.assertEquals("0.0000(aa=);"
        + "1038.37511(aa={N[^P][ST]}_d=" + String.join(",", defaultOxoniums) + "_p=0.0,203.07937,406.15874,568.21156,730.26438,892.3172_f=203.07937);"
        + "494.17479(aa={N[^P][ST]}_d=274.09209647,292.10269647,657.23488647_p=0.0,203.07937_f=203.07937)", offsets);
  }

  /** Without Y ions the offsets get no peptide remainders (MSFragger searches Y ions for any), but keep their other ions. */
  @Test
  public void detailedOffsetsWithoutYIons() {
    List<Glycan> glycans = Arrays.asList(glycan("HexNAc(1)NeuAc(1)"));
    String expected = "0.0000(aa=);494.17479(aa=ST_d=274.09209647,292.10269647,657.23488647_f=0)";
    Assert.assertEquals(expected, GlycoMassLoader.getGlycanDetailedOffsets(glycans, residues, oxoniumTable, "ST", false, false,
        GlycoMassLoader.getCommonYIonHashes(false, DEFAULT_NUM_COMMON_Y_IONS_OGLYCAN, residues), 900, "0"));
    Assert.assertEquals(expected, GlycoMassLoader.getGlycanDetailedOffsets(glycans, residues, oxoniumTable, "ST", false, false, null, 900, "0"));
  }
}
