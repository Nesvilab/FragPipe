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

package org.nesvilab.fragpipe.tools.transferlearning;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;
import static org.junit.Assert.fail;
import static org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.COL_COMPOSITION;
import static org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.COL_LOSS;
import static org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.COL_MASS;
import static org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.COL_NAME;
import static org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.COL_SITES;

import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.util.List;
import java.util.stream.Collectors;
import org.junit.Test;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.Severity;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.Field;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.Problem;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.Row;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.Suggestion;

/**
 * The custom modifications editor's rows: read from a field's text and written back, the mass computed from a
 * composition, and the cells FragCast would refuse, or likely not take as meant, found.
 */
public class CustomModsModelTest {

  private static CustomModsModel read(String value) {
    final CustomModsModel m = new CustomModsModel(Field.LIBRARY_BUILDER);
    m.read(value);
    return m;
  }

  private static boolean hasError(List<Problem> problems) {
    return problems.stream().anyMatch(p -> p.severity() == Severity.ERROR);
  }

  private static Severity worst(CustomModsModel m, int row, int column) {
    return CustomModsModel.worst(m.problems(), row, column);
  }

  private static String conformance() throws IOException {
    try (InputStream in = CustomModsModelTest.class.getResourceAsStream("/custom_mods_conformance.tsv")) {
      assertNotNull("custom_mods_conformance.tsv is missing from the test resources", in);
      return new String(in.readAllBytes(), StandardCharsets.UTF_8).replace("\r\n", "\n");
    }
  }

  /** Each entry is a row, its parts as written; the rows write the entries back, in their order. */
  @Test
  public void eachEntryIsARowAndTheRowsWriteItBack() {
    final String value = "Man5@N,C(46)H(76)N(2)O(35),,1216.42286;D_to_pyrogluE@n,C(1)O(-1),,-3.9949;"
        + "MyPTM@A,H(2)O(2)S(2),H(1)O(1),97.94962";
    final CustomModsModel m = read(value);
    assertEquals(3, m.rows().size());
    final Row r = m.rows().get(2);
    assertEquals("MyPTM", r.name());
    assertEquals("A", r.sites());
    assertEquals("H(2)O(2)S(2)", r.composition());
    assertEquals("H(1)O(1)", r.loss());
    assertEquals("97.94962", r.mass());
    assertEquals(value, m.value());
  }

  /** Spaces around the parts and the separators, empty entries and a trailing comma are left out. */
  /**
   * An inactive row writes nothing and is not checked, nor checked against: here a row of the same name and site
   * with another mass, which FragCast would refuse beside the active one.
   */
  @Test
  public void anInactiveRowWritesNothingAndIsNotChecked() {
    final CustomModsModel m = read("X@K,C(1),,12.0;X@K,,,13.0;Y@,C(1),,12.0");
    assertTrue(m.rows().stream().allMatch(Row::isActive));
    assertFalse(m.problems().isEmpty());
    m.rows().get(1).setActive(false);
    m.rows().get(2).setActive(false);
    assertEquals("X@K,C(1),,12.0", m.value());
    assertTrue(m.problems().toString(), m.problems().isEmpty());
    assertFalse("a copy keeps it", m.rows().get(1).copy().isActive());
  }

  /**
   * The table keeps the inactive rows and their places: read back beside the field as the rows left it, it gives the
   * rows as they were; beside a field changed since, the field's entries, then the inactive rows the field does not
   * have.
   */
  @Test
  public void theTableKeepsTheInactiveRowsAndTheirPlaces() {
    final CustomModsModel m = read("A@K,C(1),,12.0;B@S,H(2),,2.01565;C@n,C(1)O(-1),,-3.9949");
    m.rows().get(1).setActive(false);
    final String table = m.table();
    assertEquals("1\tA\tK\tC(1)\t\t12.0\n0\tB\tS\tH(2)\t\t2.01565\n1\tC\tn\tC(1)O(-1)\t\t-3.9949", table);

    CustomModsModel back = new CustomModsModel(Field.LIBRARY_BUILDER);
    assertEquals(1, back.read(m.value(), table));
    assertEquals(table, back.table());

    back = new CustomModsModel(Field.LIBRARY_BUILDER);
    assertEquals(1, back.read("D@K,C(2),,24.0", table));
    assertEquals("1\tD\tK\tC(2)\t\t24.0\n0\tB\tS\tH(2)\t\t2.01565", back.table());

    back = new CustomModsModel(Field.LIBRARY_BUILDER);
    assertEquals("an inactive row the field has is not doubled", 0, back.read("B@S,H(2),,2.01565", table));
    assertEquals(1, back.rows().size());

    back = new CustomModsModel(Field.LIBRARY_BUILDER);
    assertEquals(0, back.read("A@K,C(1),,12.0", null));
    assertEquals(0, back.read("A@K,C(1),,12.0", "junk\nA@K,C(1),,12.0"));
    assertEquals(1, back.rows().size());
  }

  /** A cell holding a comma or semicolon, which the field cannot carry, comes back from the table as it was. */
  @Test
  public void theTableKeepsCellsTheFieldCannot() {
    final CustomModsModel m = new CustomModsModel(Field.LIBRARY_BUILDER);
    m.rows().add(new Row("a,b;c", "K", "C(1)", "", "12.0"));
    m.rows().get(0).setActive(false);
    final List<Row> back = CustomModsModel.tableRows(m.table());
    assertEquals(1, back.size());
    assertEquals("a,b;c", back.get(0).name());
    assertFalse(back.get(0).isActive());
  }

  @Test
  public void spacesEmptyEntriesAndATrailingCommaAreLeftOut() {
    assertEquals("X@STY,C(1),,12.0", read("  X @ STY , C(1) , , 12.0 , ;; ").value());
    assertEquals("", read(";; ;").value());
    assertTrue(read("").rows().isEmpty());
    assertTrue(read(null).rows().isEmpty());
  }

  /** Text the syntax refuses is read as far as it goes, and its rows show what is wrong. */
  @Test
  public void textTheSyntaxRefusesIsReadAsFarAsItGoes() {
    CustomModsModel m = read("X@K,C(1),,12.0,extra");
    assertEquals("12.0,extra", m.rows().get(0).mass());
    assertEquals(Severity.ERROR, worst(m, 0, COL_MASS));

    m = read("XK,C(1),,12.0");
    assertEquals("XK", m.rows().get(0).name());
    assertEquals("", m.rows().get(0).sites());
    assertEquals(Severity.ERROR, worst(m, 0, COL_SITES));

    m = read("X@K,C(1)");
    assertEquals("", m.rows().get(0).mass());
    assertEquals(Severity.ERROR, worst(m, 0, COL_MASS));

    m = read("A@B@K,H(2),,2.0");
    assertEquals("A@B", m.rows().get(0).name());
    assertEquals("K", m.rows().get(0).sites());
    assertFalse(hasError(m.problems()));
  }

  /**
   * The rows find an error in every text of the conformance table every reader refuses, compositions included, and
   * none in the texts they take; what they write back stands for what the text does.
   */
  @Test
  public void theRowsAgreeWithTheConformanceTable() throws IOException {
    int rows = 0;
    boolean header = true;
    for (String line : conformance().split("\n")) {
      if (line.startsWith("#")) {
        continue;
      }
      if (header) {
        header = false;
        continue;
      }
      final String[] f = line.split("\t", -1);
      final CustomModsModel m = read(f[1]);
      final boolean refused = f[2].startsWith("error: ");
      assertEquals("input: " + f[1] + " " + m.problems(), refused, hasError(m.problems()));
      if (!refused) {
        final String expanded = CustomModSyntax.expand(m.value()).stream().map(CustomModSyntax.Entry::toString)
            .collect(Collectors.joining(";"));
        assertEquals("input: " + f[1], f[2], expanded);
      }
      rows++;
    }
    assertTrue("only " + rows + " rows read", rows >= 50);
  }

  /** A composition FragCast refuses is refused with FragCast's reason, word for word. */
  @Test
  public void compositionsAreRefusedWithFragCastsReason() throws IOException {
    int rows = 0;
    for (String line : conformance().split("\n")) {
      final String[] f = line.split("\t", -1);
      if (f.length != 3 || !f[0].equals("composition") || !f[2].startsWith("error: ")) {
        continue;
      }
      final String reason = f[2].replaceFirst("^error: custom mod '[^']*': ", "");
      final boolean loss = reason.startsWith("loss composition: ");
      final String expected = reason.substring(reason.indexOf(": ") + 2);
      final String entry = f[1].substring(f[1].lastIndexOf(';') + 1);
      final String composition = entry.split(",", -1)[loss ? 2 : 1];
      try {
        CustomModsModel.parseComposition(composition);
        fail("FragCast refuses " + composition);
      } catch (IllegalArgumentException e) {
        assertEquals(expected, e.getMessage());
      }
      rows++;
    }
    assertTrue("only " + rows + " rows read", rows >= 7);
  }

  /** A composition weighs its elements' monoisotopic masses, each isotope at its own. */
  @Test
  public void aCompositionWeighsItsAtomsIsotopesAtTheirOwnMass() {
    assertEquals(42.010565, CustomModsModel.compositionMass("C(2)H(2)O(1)"), 1e-5);
    assertEquals(42.010565, CustomModsModel.compositionMass("C(2)H(2)O"), 1e-5);
    assertEquals(1216.42286, CustomModsModel.compositionMass("C(46)H(76)N(2)O(35)"), 1e-5);
    assertEquals(-3.99491, CustomModsModel.compositionMass("C(1)O(-1)"), 1e-5);
    // Label:13C(6), TMT6plex and Dimethyl:2H(4) as UniMod writes them
    assertEquals(6.020129, CustomModsModel.compositionMass("C(-6) 13C(6)"), 1e-5);
    assertEquals(229.162932, CustomModsModel.compositionMass("H(20) C(8) 13C(4) N 15N O(2)"), 1e-5);
    assertEquals(32.056407, CustomModsModel.compositionMass("2H(4) C(2)"), 1e-5);
    assertEquals(32.056407, CustomModsModel.compositionMass("D(4) C(2)"), 1e-5);
    assertEquals(12.0, CustomModsModel.compositionMass("12C"), 1e-9);
    // iron and sodium at their most abundant isotope
    assertEquals(55.934936, CustomModsModel.compositionMass("Fe"), 1e-5);
    assertEquals(21.981943, CustomModsModel.compositionMass("Na H(-1)"), 1e-5);
    assertNull("an isotope of no known mass", CustomModsModel.compositionMass("99C(1)"));
    assertNull("no element", CustomModsModel.compositionMass("Xx(2)"));
    assertNull(CustomModsModel.compositionMass("HexNAc(1)"));
    assertNull(CustomModsModel.compositionMass(""));
  }

  /** FragCast takes elements outside CHNOSP, and symbols that are no element, but its models cannot see them. */
  @Test
  public void elementsOutsideChnospAreWarnedAbout() {
    final CustomModsModel.Composition c = CustomModsModel.parseComposition("C(2) 13C(1) Fe Na(2) D");
    assertEquals(List.of("Fe", "Na"), c.other);
    assertEquals(Long.valueOf(3), c.counts.get("C"));
    assertEquals(Long.valueOf(1), c.counts.get("H"));
    CustomModsModel m = read("Heme@C,C(34)H(30)Fe N(4)O(4),,614.16");
    assertEquals(Severity.WARNING, worst(m, 0, COL_COMPOSITION));
    m = read("X@K,Xx(2),,1.0");
    assertEquals(Severity.WARNING, worst(m, 0, COL_COMPOSITION));
    assertFalse(hasError(m.problems()));
  }

  /** A composition typed fills in the mass, which follows it until a mass of one's own is typed. */
  @Test
  public void theMassFollowsTheCompositionUntilOneIsTyped() {
    final CustomModsModel m = read("");
    final Row r = new Row();
    m.rows().add(r);
    m.set(r, COL_NAME, "Acetyl2");
    m.set(r, COL_SITES, "k");
    assertNotNull(m.set(r, COL_COMPOSITION, "C(2)H(2)O(1)"));
    assertEquals("42.01056", r.mass());
    assertTrue(r.isMassFromComposition());
    m.set(r, COL_COMPOSITION, "C(4)H(4)O(2)");
    assertEquals("84.02113", r.mass());

    m.set(r, COL_MASS, "84.0");
    assertFalse(r.isMassFromComposition());
    m.set(r, COL_COMPOSITION, "C(2)H(2)O(1)");
    assertEquals("a typed mass stays", "84.0", r.mass());
    assertEquals("and differs from the composition's", Severity.WARNING, worst(m, 0, COL_MASS));

    assertNotNull(m.set(r, COL_MASS, ""));
    assertEquals("a mass cleared is the composition's again", "42.01056", r.mass());
    assertTrue(r.isMassFromComposition());
    assertEquals("Acetyl2@K,C(2)H(2)O(1),,42.01056", m.value());
    assertTrue(m.problems().isEmpty());
  }

  /** A mass read from the field is the field's: a composition typed then leaves it as it is. */
  @Test
  public void aMassReadFromTheFieldStays() {
    final CustomModsModel m = read("X@K,C(1),,12.5");
    final Row r = m.rows().get(0);
    assertFalse(r.isMassFromComposition());
    m.set(r, COL_COMPOSITION, "C(2)");
    assertEquals("12.5", r.mass());
    assertTrue(m.massFromComposition(r));
    assertEquals("24.00000", r.mass());
    assertFalse("no mass from an unreadable composition", m.massFromComposition(new Row("X", "K", "C1", "", "1")));
  }

  /** Sites lose spaces and commas, and are made upper case but for the termini. */
  @Test
  public void sitesAreNormalized() {
    assertEquals("STY", CustomModsModel.normalizeSites("s, t y"));
    assertEquals("nK", CustomModsModel.normalizeSites("nk"));
    assertEquals("c*", CustomModsModel.normalizeSites("c*"));
    assertEquals("*nc", CustomModsModel.sitesFromPtm("ACDEFGHIKLMNPQRSTVWYnc"));
    assertEquals("STYn", CustomModsModel.sitesFromPtm("nSTY"));
    assertEquals("K", CustomModsModel.sitesFromPtm("K[^"));
  }

  /** A name defined again on a site with other values is an error on both rows; the same values are not. */
  @Test
  public void aNameDefinedTwiceDifferentlyIsAnErrorOnBothRows() {
    CustomModsModel m = read("X@ST,C(1),,12.0;X@S,C(2),,24.0");
    assertEquals(Severity.ERROR, worst(m, 0, COL_NAME));
    assertEquals(Severity.ERROR, worst(m, 1, COL_NAME));
    m = read("X@ST,C(1),,12.0;X@S,C(1),,12.0;X@K,C(2),,24.0");
    assertNull(worst(m, 0, COL_NAME));
    assertNull(worst(m, 1, COL_NAME));
    assertNull("another site: no clash", worst(m, 2, COL_NAME));
  }

  /** Masses within 0.01 Da with other compositions are warned about: FragCast finds a modification by mass alone. */
  @Test
  public void closeMassesOfOtherCompositionsAreWarnedAbout() {
    CustomModsModel m = read("A@K,C(1),,12.0;B@S,H(12),,12.005");
    assertEquals(Severity.WARNING, worst(m, 0, COL_MASS));
    assertEquals(Severity.WARNING, worst(m, 1, COL_MASS));
    m = read("A@K,C(1),,12.0;B@S,C(1),,12.0");
    assertNull(worst(m, 0, COL_MASS));
  }

  /**
   * Commas and semicolons cannot be in a cell; a # can, as the field reaches FragCast and the prediction server on
   * their command lines, which keep it.
   */
  @Test
  public void separatorsAreRefusedAndAHashIsNot() {
    final CustomModsModel m = read("");
    final Row r = new Row("My;Mod", "K", "C(1)", "", "12.0");
    m.rows().add(r);
    assertEquals(Severity.ERROR, worst(m, 0, COL_NAME));
    m.set(r, COL_NAME, "My#Mod");
    assertFalse(hasError(m.problems()));
  }

  /** A loss composition FragCast refuses is an error; a blank one is none. */
  @Test
  public void aLossCompositionIsChecked() {
    assertEquals(Severity.ERROR, worst(read("X@K,C(1),H2O,12.0"), 0, COL_LOSS));
    assertNull(worst(read("X@K,C(1),,12.0"), 0, COL_LOSS));
    assertNull(worst(read("X@K,C(1),H(2)O(1),12.0"), 0, COL_LOSS));
  }

  /** A blank row writes nothing and has no problem; a missing composition is a warning, as FragCast takes it. */
  @Test
  public void blankRowsWriteNothingAndAMissingCompositionIsAWarning() {
    final CustomModsModel m = read("X@K,,,0.5");
    m.rows().add(new Row());
    assertEquals("X@K,,,0.5", m.value());
    assertEquals(Severity.WARNING, worst(m, 0, COL_COMPOSITION));
    assertTrue(CustomModsModel.ofRow(m.problems(), 1).isEmpty());
  }

  /** A modification of the MSFragger tab makes a row of its sites and mass, named after UniMod or its mass. */
  @Test
  public void aSuggestionMakesARowOfItsSitesAndMass() {
    Row r = CustomModsModel.row(new Suggestion("436.22565", 436.22565, "STY", null));
    assertEquals("Mod_436.23@STY,,,436.22565", r.entry());
    r = CustomModsModel.row(new Suggestion("79.96633", 79.96633, "STY", "Phospho"));
    assertEquals("Phospho", r.name());
    final CustomModsModel m = read("Mod_436.23@STY,C(20)H(32)N(6)O(3)S(1),,436.22565");
    assertNotNull(m.rowOfMass(436.229));
    assertNull(m.rowOfMass(436.24));
  }

  /** MSFragger takes the termini as n^ and c^ after the residues, and all 20 residues as *. */
  @Test
  public void sitesForMsfraggerWritesTheTerminiAndTheWildcard() {
    assertEquals("STY", CustomModsModel.sitesForMsfragger("STY"));
    assertEquals("Kn^", CustomModsModel.sitesForMsfragger("nK"));
    assertEquals("n^c^", CustomModsModel.sitesForMsfragger("cn"));
    assertEquals("*", CustomModsModel.sitesForMsfragger("*"));
    assertEquals("*c^", CustomModsModel.sitesForMsfragger("c*K"));
    assertNull(CustomModsModel.sitesForMsfragger(""));
    assertNull(CustomModsModel.sitesForMsfragger("[K"));
    // the round trip through the MSFragger tab gives the sites back
    assertEquals("Kn", CustomModsModel.sitesFromPtm(CustomModsModel.sitesForMsfragger("nK").replace("^", "")));
  }

  /**
   * One variable modification per mass, a row of the same mass adding its sites; rows without a name, a mass or sites
   * are left out with the reason, and blank rows without one.
   */
  @Test
  public void msfraggerModsAreOnePerMass() {
    final CustomModsModel m = read("Glycan@N,C(1),,1216.42286;Label@K,C(1),,436.22565;Glycan2@ST,C(1),,1216.4229;"
        + "NoMass@K,C(1),,;@K,C(1),,5.0;BadSites@[,C(1),,7.0");
    m.rows().add(1, new Row());
    final List<String> skipped = new java.util.ArrayList<>();
    final List<CustomModsModel.MsfraggerMod> mods = m.msfraggerMods(
        java.util.stream.IntStream.range(0, m.rows().size()).boxed().toList(), 0.001, skipped);
    assertEquals(2, mods.size());
    assertEquals("Glycan/Glycan2", mods.get(0).name());
    assertEquals("NST", mods.get(0).sites());
    assertEquals(1216.42286, mods.get(0).mass(), 1e-9);
    assertEquals(List.of(0, 3), mods.get(0).rows());
    assertEquals("Label", mods.get(1).name());
    assertEquals("K", mods.get(1).sites());
    assertEquals(List.of("Row 5 (NoMass): no mass.", "Row 6: no name.",
        "Row 7 (BadSites): no sites MSFragger can take."), skipped);
  }
}
