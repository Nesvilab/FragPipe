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

import static org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.COL_ALTERNATE_NAMES;
import static org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.COL_COMPOSITION;
import static org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.COL_ELEMENTAL;
import static org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.COL_MASS;
import static org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.COL_MASS_ADJUSTMENT;
import static org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.COL_NAME;
import static org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.COL_OXONIUM_IONS;
import static org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.COL_REQUIRED_RESIDUES;
import static org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.COL_REQUIREMENT;

import java.io.IOException;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import org.junit.Assert;
import org.junit.Before;
import org.junit.Test;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.tabs.TabGlyco;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.Issue;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.Severity;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.Table;

/**
 * The definitions editor's checks, run against the tables FragPipe ships and small variations of them.
 */
public class GlycanDefinitionsCheckTest {

  private static final Path SHIPPED = FragpipeLocations.get().getDirGlycanDatabases().resolve(TabGlyco.backupFilesFolder);

  private List<GlycanDefinition> residues;
  private List<GlycanDefinition> mods;
  private List<OxoniumIonDefinition> ions;

  @Before
  public void readShippedTables() throws IOException {
    residues = GlycanDefinition.readResidues(SHIPPED.resolve("backup_" + GlycoMassLoader.GLYCAN_RESIDUES_NAME));
    mods = GlycanDefinition.readMods(SHIPPED.resolve("backup_" + GlycoMassLoader.GLYCAN_MODS_NAME));
    ions = OxoniumIonDefinition.read(SHIPPED.resolve("backup_" + GlycoMassLoader.OXONIUM_IONS_NAME));
  }

  private GlycanDefinitionsCheck check() {
    return GlycanDefinitionsCheck.run(residues, mods, ions);
  }

  private static List<Issue> issues(GlycanDefinitionsCheck check, Table table, int row, String column) {
    return check.getIssues(table, row).stream().filter(i -> column.equals(i.column)).collect(Collectors.toList());
  }

  private static Severity worst(GlycanDefinitionsCheck check, Table table, int row, String column) {
    return issues(check, table, row, column).stream().map(i -> i.severity).min(Enum::compareTo).orElse(null);
  }

  private int residueRow(String name) {
    for (int i = 0; i < residues.size(); i++) {
      if (residues.get(i).name.equals(name)) {
        return i;
      }
    }
    throw new AssertionError("no residue " + name);
  }

  private int modRow(String name) {
    for (int i = 0; i < mods.size(); i++) {
      if (mods.get(i).name.equals(name)) {
        return i;
      }
    }
    throw new AssertionError("no mod " + name);
  }

  @Test
  public void shippedTablesCanBeSaved() {
    GlycanDefinitionsCheck check = check();
    Assert.assertEquals(check.getIssues().toString(), 0, check.count(Severity.ERROR));
  }

  /**
   * Every shipped mass matches its elemental composition (minus the H replaced per intrinsic charge, e.g. for the K and Fe
   * adducts), no alternate name is ambiguous, and every oxonium ion is paired: the editor opens on the defaults without warnings.
   */
  @Test
  public void shippedTablesHaveNoWarnings() {
    GlycanDefinitionsCheck check = check();
    Assert.assertEquals(check.getIssues().toString(), 0, check.count(Severity.WARNING));
  }

  @Test
  public void everyShippedOxoniumIonIsPaired() {
    GlycanDefinitionsCheck check = check();
    for (int row = 0; row < ions.size(); row++) {
      Assert.assertNotNull("ion in row " + (row + 1) + " " + ions.get(row).toLine(), check.getPairedName(row));
      Assert.assertNotNull("m/z of row " + (row + 1), check.getOxoniumMz(row));
    }
    Assert.assertTrue(check.getIssues(Table.OXONIUM).toString(), check.getIssues(Table.OXONIUM).isEmpty());
  }

  /** dHex is an alternate name of Fuc, so dHex ions belong to Fuc. */
  @Test
  public void oxoniumIonsArePairedThroughAlternateNames() {
    GlycanDefinitionsCheck check = check();
    int dHexIon = -1;
    for (int row = 0; row < ions.size(); row++) {
      if (ions.get(row).requirement.equals("dHex")) {
        dHexIon = row;
        break;
      }
    }
    Assert.assertEquals("Fuc", check.getPairedName(dHexIon));
    Assert.assertTrue(check.getOxoniumRows(Table.RESIDUES, residueRow("Fuc")).contains(dHexIon));
  }

  @Test
  public void oxoniumIonMzIsTheCompositionPlusAdjustmentPlusAProton() {
    ions = new ArrayList<>(Arrays.asList(new OxoniumIonDefinition("HexNAc", "HexNAc(1)", 0.0, "", false),
        new OxoniumIonDefinition("NeuAc", "NeuAc(1)", -18.0106, "-H2O", true)));
    GlycanDefinitionsCheck check = check();
    Assert.assertEquals(204.08665, check.getOxoniumMz(0), 0.0001);
    Assert.assertEquals(274.09210, check.getOxoniumMz(1), 0.0001);
  }

  @Test
  public void residuesAndModsWithoutOxoniumIonsGetANote() {
    GlycanDefinitionsCheck check = check();
    for (String name : Arrays.asList("Pent", "KDN", "HexA", "pseudaminic")) {
      Assert.assertEquals(name, Severity.INFO, worst(check, Table.RESIDUES, residueRow(name), COL_OXONIUM_IONS));
    }
    Assert.assertTrue(issues(check, Table.RESIDUES, residueRow("HexNAc"), COL_OXONIUM_IONS).isEmpty());
    Assert.assertEquals(Severity.INFO, worst(check, Table.MODS, modRow("Formyl"), COL_OXONIUM_IONS));
    Assert.assertTrue(issues(check, Table.MODS, modRow("Phospho"), COL_OXONIUM_IONS).isEmpty());
  }

  @Test
  public void oxoniumIonOfAnUndefinedResidueIsUnpaired() {
    ions.add(new OxoniumIonDefinition("Kdo", "Kdo(1)", 0.0, "", true));
    GlycanDefinitionsCheck check = check();
    int row = ions.size() - 1;
    Assert.assertNull(check.getPairedName(row));
    Assert.assertNull(check.getOxoniumMz(row));
    Assert.assertEquals(Severity.WARNING, worst(check, Table.OXONIUM, row, COL_REQUIREMENT));
    Assert.assertEquals(Severity.WARNING, worst(check, Table.OXONIUM, row, COL_COMPOSITION));
    Assert.assertFalse("unpaired ions are saved", check.hasErrors());
  }

  @Test
  public void definingTheResiduePairsTheIon() {
    ions.add(new OxoniumIonDefinition("kdo", "Kdo(1)", 0.0, "", true));
    residues.add(new GlycanDefinition("Kdo", 220.0583, false, "", "C8H12O7"));
    GlycanDefinitionsCheck check = check();
    Assert.assertEquals("Kdo", check.getPairedName(ions.size() - 1));
    Assert.assertEquals(Collections.singletonList(ions.size() - 1), check.getOxoniumRows(Table.RESIDUES, residues.size() - 1));
    Assert.assertTrue(check.getIssues(Table.RESIDUES, residues.size() - 1).toString(), check.getIssues(Table.RESIDUES, residues.size() - 1).isEmpty());
  }

  @Test
  public void incompleteOxoniumIonsAreErrors() {
    ions.add(new OxoniumIonDefinition("", "Hex(1)", 0.0, "", false));
    ions.add(new OxoniumIonDefinition("Hex", "", 0.0, "", false));
    ions.add(new OxoniumIonDefinition("Hex", "Hex(1)", null, "", false));
    ions.add(new OxoniumIonDefinition("Hex", "Hex1", 0.0, "", false));
    GlycanDefinitionsCheck check = check();
    int n = ions.size();
    Assert.assertEquals(Severity.ERROR, worst(check, Table.OXONIUM, n - 4, COL_REQUIREMENT));
    Assert.assertEquals(Severity.ERROR, worst(check, Table.OXONIUM, n - 3, COL_COMPOSITION));
    Assert.assertEquals(Severity.ERROR, worst(check, Table.OXONIUM, n - 2, COL_MASS_ADJUSTMENT));
    Assert.assertEquals(Severity.ERROR, worst(check, Table.OXONIUM, n - 1, COL_COMPOSITION));
  }

  @Test
  public void duplicateOxoniumIonIsAWarning() {
    ions.add(ions.get(0).copy());
    GlycanDefinitionsCheck check = check();
    Issue issue = check.getIssues(Table.OXONIUM, ions.size() - 1).get(0);
    Assert.assertEquals(Severity.WARNING, issue.severity);
    Assert.assertEquals("Duplicate of row 1.", issue.message);
  }

  @Test
  public void namesMustBeUniqueIgnoringCaseAcrossResiduesAndMods() {
    mods.add(new GlycanDefinition("hex", 1.0, false, "", ""));
    GlycanDefinitionsCheck check = check();
    Assert.assertEquals(Severity.ERROR, worst(check, Table.MODS, mods.size() - 1, COL_NAME));
    Assert.assertEquals(Severity.ERROR, worst(check, Table.RESIDUES, residueRow("Hex"), COL_NAME));
  }

  @Test
  public void namesUsableInCompositionsOnly() {
    residues.add(new GlycanDefinition("Hex-NAc", 203.07937, false, "", "C8H13N1O5"));
    Assert.assertEquals(Severity.ERROR, worst(check(), Table.RESIDUES, residues.size() - 1, COL_NAME));
  }

  @Test
  public void massIsRequiredAndResidueMassesArePositive() {
    residues.add(new GlycanDefinition("NoMass", null, false, "", ""));
    residues.add(new GlycanDefinition("Negative", -5.0, false, "", ""));
    mods.add(new GlycanDefinition("Loss", -18.0106, false, "", ""));
    GlycanDefinitionsCheck check = check();
    Assert.assertEquals(Severity.ERROR, worst(check, Table.RESIDUES, residues.size() - 2, COL_MASS));
    Assert.assertEquals(Severity.ERROR, worst(check, Table.RESIDUES, residues.size() - 1, COL_MASS));
    Assert.assertNotEquals("negative mod masses are allowed", Severity.ERROR, worst(check, Table.MODS, mods.size() - 1, COL_MASS));
  }

  @Test
  public void requiredResiduesMustBeDefinedResidues() {
    GlycanDefinition mod = new GlycanDefinition("Methyl", 14.01565, false, "", "C1H2");
    mod.requiredResidues = "Kdo";
    mods.add(mod);
    GlycanDefinition onMod = new GlycanDefinition("OnMod", 14.01565, false, "", "C1H2");
    onMod.requiredResidues = "Phospho";
    mods.add(onMod);
    GlycanDefinition viaAlternateName = new GlycanDefinition("OnHexNAc", 14.01565, false, "", "C1H2");
    viaAlternateName.requiredResidues = "GlcNAc";
    mods.add(viaAlternateName);
    GlycanDefinitionsCheck check = check();
    Assert.assertEquals(Severity.ERROR, worst(check, Table.MODS, mods.size() - 3, COL_REQUIRED_RESIDUES));
    Assert.assertTrue(issues(check, Table.MODS, mods.size() - 2, COL_REQUIRED_RESIDUES).get(0).message.contains("is a modification"));
    Assert.assertTrue(issues(check, Table.MODS, mods.size() - 1, COL_REQUIRED_RESIDUES).isEmpty());
  }

  /** Charged mods replace protons: Na with charge 1 weighs Na - H, as the shipped table has it. */
  @Test
  public void massIsCheckedAgainstTheElementalCompositionAndCharge() {
    GlycanDefinitionsCheck check = check();
    Assert.assertNull(worst(check, Table.MODS, modRow("Na"), COL_MASS));
    Assert.assertNull(worst(check, Table.MODS, modRow("NH4"), COL_MASS));
    Assert.assertNull(worst(check, Table.RESIDUES, residueRow("HexNAc"), COL_MASS));
    residues.get(residueRow("Hex")).mass = 163.05282;
    Assert.assertEquals(Severity.WARNING, worst(check(), Table.RESIDUES, residueRow("Hex"), COL_MASS));
  }

  @Test
  public void elementalCompositionsMustBeFormulas() {
    Assert.assertNull(GlycanDefinitionsCheck.elementalCompositionError("C6H10O5"));
    Assert.assertNull(GlycanDefinitionsCheck.elementalCompositionError("Na"));
    Assert.assertNotNull(GlycanDefinitionsCheck.elementalCompositionError("c6h10o5"));
    Assert.assertNotNull(GlycanDefinitionsCheck.elementalCompositionError("C6H10Xx5"));
    Assert.assertNotNull(GlycanDefinitionsCheck.elementalCompositionError("C6H10O5C1"));
    Assert.assertNotNull(GlycanDefinitionsCheck.elementalCompositionError("C0H2"));
    residues.add(new GlycanDefinition("Bad", 100.0, false, "", "C6-H10"));
    residues.add(new GlycanDefinition("NoFormula", 100.0, false, "", ""));
    GlycanDefinitionsCheck check = check();
    Assert.assertEquals(Severity.ERROR, worst(check, Table.RESIDUES, residues.size() - 2, COL_ELEMENTAL));
    Assert.assertEquals(Severity.WARNING, worst(check, Table.RESIDUES, residues.size() - 1, COL_ELEMENTAL));
  }

  @Test
  public void ambiguousAndShadowedAlternateNamesAreWarnings() {
    residues.get(residueRow("Pent")).alternateNames += ",Fuc";
    residues.get(residueRow("KDN")).alternateNames = "xyl";
    GlycanDefinitionsCheck check = check();
    Assert.assertTrue(issues(check, Table.RESIDUES, residueRow("Pent"), COL_ALTERNATE_NAMES).stream()
        .anyMatch(i -> i.message.contains("is the name of residue Fuc")));
    Assert.assertTrue(issues(check, Table.RESIDUES, residueRow("KDN"), COL_ALTERNATE_NAMES).stream()
        .anyMatch(i -> i.message.contains("also an alternate name of residue Pent")));
  }

  @Test
  public void blankRowsAreIgnored() {
    residues.add(new GlycanDefinition());
    mods.add(new GlycanDefinition());
    ions.add(new OxoniumIonDefinition());
    GlycanDefinitionsCheck check = check();
    Assert.assertTrue(check.getIssues(Table.RESIDUES, residues.size() - 1).isEmpty());
    Assert.assertTrue(check.getIssues(Table.MODS, mods.size() - 1).isEmpty());
    Assert.assertTrue(check.getIssues(Table.OXONIUM, ions.size() - 1).isEmpty());
  }

  @Test
  public void compositions() {
    Map<String, Integer> c = GlycanDefinitionsCheck.parseComposition("HexNAc(2)Hex(5) % 1216.42");
    Assert.assertEquals(Arrays.asList("HexNAc", "Hex"), new ArrayList<>(c.keySet()));
    Assert.assertEquals(Integer.valueOf(5), c.get("Hex"));
    Assert.assertNull(GlycanDefinitionsCheck.parseComposition("HexNAc(0)"));
    Assert.assertNull(GlycanDefinitionsCheck.parseComposition("HexNAc(1)Hex"));
    Assert.assertNull(GlycanDefinitionsCheck.parseComposition("HexNAc"));
    Assert.assertNull(GlycanDefinitionsCheck.parseComposition(""));
  }
}
