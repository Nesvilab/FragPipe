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

import static org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.GLYCAN_MODS_NAME;
import static org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.GLYCAN_RESIDUES_NAME;
import static org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.OXONIUM_IONS_NAME;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Random;
import org.junit.Assert;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.tabs.TabGlyco;
import umich.ms.glyco.GlycanFragment;
import umich.ms.glyco.GlycanMod;
import umich.ms.glyco.GlycanParser;
import umich.ms.glyco.GlycanResidue;

/**
 * The definitions editor reads and writes the definition tables: saving them unchanged must leave them as the glyco
 * tools read them (and as {@link AddedGlycanDefinitions} compares them), and definitions added for a glycan database
 * must be read back by the library.
 */
public class GlycanDefinitionFilesTest {

  private static final Path SHIPPED = FragpipeLocations.get().getDirGlycanDatabases().resolve(TabGlyco.backupFilesFolder);

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  /** A folder laid out like resources/glycan-databases, with every table equal to its shipped default. */
  private Path defaultTables() throws IOException {
    Path dir = tmp.newFolder().toPath();
    Path backups = Files.createDirectories(dir.resolve(TabGlyco.backupFilesFolder));
    for (String name : Arrays.asList(GLYCAN_RESIDUES_NAME, GLYCAN_MODS_NAME, OXONIUM_IONS_NAME)) {
      Files.copy(SHIPPED.resolve("backup_" + name), backups.resolve("backup_" + name));
      Files.copy(SHIPPED.resolve("backup_" + name), dir.resolve(name));
    }
    return dir;
  }

  @Test
  public void shippedOxoniumTableIsRewrittenUnchanged() throws IOException {
    Path dir = defaultTables();
    Path file = dir.resolve(OXONIUM_IONS_NAME);
    List<String> before = Files.readAllLines(file);

    OxoniumIonDefinition.write(file, OxoniumIonDefinition.read(file));

    Assert.assertEquals(before, Files.readAllLines(file));
  }

  @Test
  public void shippedResidueAndModTablesAreRewrittenUnchanged() throws IOException {
    Path dir = defaultTables();
    List<String> residuesBefore = Files.readAllLines(dir.resolve(GLYCAN_RESIDUES_NAME));
    List<String> modsBefore = Files.readAllLines(dir.resolve(GLYCAN_MODS_NAME));

    GlycanDefinition.writeTables(dir.resolve(GLYCAN_RESIDUES_NAME), dir.resolve(GLYCAN_MODS_NAME),
        GlycanDefinition.readResidues(dir.resolve(GLYCAN_RESIDUES_NAME)), GlycanDefinition.readMods(dir.resolve(GLYCAN_MODS_NAME)));

    Assert.assertEquals(residuesBefore, Files.readAllLines(dir.resolve(GLYCAN_RESIDUES_NAME)));
    Assert.assertEquals(modsBefore, Files.readAllLines(dir.resolve(GLYCAN_MODS_NAME)));
  }

  @Test
  public void tablesSavedByTheEditorAddNothingToWorkflows() throws IOException {
    Path dir = defaultTables();
    List<GlycanDefinition> residues = GlycanDefinition.readResidues(dir.resolve(GLYCAN_RESIDUES_NAME));
    List<GlycanDefinition> mods = GlycanDefinition.readMods(dir.resolve(GLYCAN_MODS_NAME));
    GlycanDefinition.writeTables(dir.resolve(GLYCAN_RESIDUES_NAME), dir.resolve(GLYCAN_MODS_NAME), residues, mods);
    OxoniumIonDefinition.write(dir.resolve(OXONIUM_IONS_NAME), OxoniumIonDefinition.read(dir.resolve(OXONIUM_IONS_NAME)));

    Assert.assertEquals(Collections.emptyMap(), AddedGlycanDefinitions.find(dir));
  }

  /** Numbers and true/false written differently by hand are the same oxonium ion. */
  @Test
  public void oxoniumIonsCompareByValue() {
    Assert.assertEquals(AddedGlycanDefinitions.normalizeOxoniumLine("Hex\tHex(1)\t0\t\tFALSE"),
        AddedGlycanDefinitions.normalizeOxoniumLine("Hex\tHex(1)\t0.000\t\tfalse"));
    Assert.assertEquals("NeuAc\tNeuAc(1)\t-18.0106\t-H2O\tTRUE", AddedGlycanDefinitions.normalizeOxoniumLine("NeuAc\tNeuAc(1)\t-18.01060\t-H2O\ttrue"));
  }

  @Test
  public void savedTablesParseLikeTheOriginals() throws IOException {
    Path dir = defaultTables();
    HashMap<String, GlycanResidue> before = GlycanParser.parseGlycanResiduesAndMods(dir.resolve(GLYCAN_RESIDUES_NAME).toString(),
        dir.resolve(GLYCAN_MODS_NAME).toString());
    GlycanDefinition.writeTables(dir.resolve(GLYCAN_RESIDUES_NAME), dir.resolve(GLYCAN_MODS_NAME),
        GlycanDefinition.readResidues(dir.resolve(GLYCAN_RESIDUES_NAME)), GlycanDefinition.readMods(dir.resolve(GLYCAN_MODS_NAME)));
    HashMap<String, GlycanResidue> after = GlycanParser.parseGlycanResiduesAndMods(dir.resolve(GLYCAN_RESIDUES_NAME).toString(),
        dir.resolve(GLYCAN_MODS_NAME).toString());

    Assert.assertEquals(before.keySet(), after.keySet());
    for (String name : before.keySet()) {
      GlycanResidue b = before.get(name);
      GlycanResidue a = after.get(name);
      Assert.assertEquals(name, b.mass, a.mass, 0);
      Assert.assertEquals(name, b.printIndex, a.printIndex);
      Assert.assertEquals(name, b.isLabile, a.isLabile);
      Assert.assertEquals(name, b.getAlternateNames(), a.getAlternateNames());
      Assert.assertEquals(name, b.intrinsicCharge, a.intrinsicCharge);
      if (b instanceof GlycanMod) {
        Assert.assertEquals(name, ((GlycanMod) b).getRequiredResStr(), ((GlycanMod) a).getRequiredResStr());
      }
    }
  }

  /** Rows the library would drop, such as a mod requiring an undefined residue, are kept so the editor can show them. */
  @Test
  public void invalidRowsAreReadAsWritten() throws IOException {
    Path file = tmp.newFile().toPath();
    Files.write(file, Arrays.asList(TabGlyco.GLYCAN_MOD_HEADER, "Methyl\tnot a number\tfalse\tMe\tC1H2\tKdo\t", "Na\t21.98194\tfalse\t\tNa\t\t1"));

    List<GlycanDefinition> mods = GlycanDefinition.readMods(file);

    Assert.assertEquals(2, mods.size());
    Assert.assertNull(mods.get(0).mass);
    Assert.assertEquals("Kdo", mods.get(0).requiredResidues);
    Assert.assertEquals("Me", mods.get(0).alternateNames);
    Assert.assertEquals(Integer.valueOf(1), mods.get(1).intrinsicCharge);
  }

  /** Files written before the probability and intensity columns were removed are read like the library reads them. */
  @Test
  public void legacyOxoniumTableIsRead() throws IOException {
    Path file = tmp.newFile().toPath();
    Files.write(file, Arrays.asList("# Residue requirement\tIon Composition\tMass adjustment\tComment\tHit Prob Ratio\tMiss Prob Ratio\tExpected Rel Intensity\tDiagnostic?",
        "NeuAc\tNeuAc(1)\t-18.0106\t-H2O\t2\t0.05\t0.2\tTRUE"));

    List<OxoniumIonDefinition> ions = OxoniumIonDefinition.read(file);

    Assert.assertEquals("NeuAc\tNeuAc(1)\t-18.0106\t-H2O\tTRUE", ions.get(0).toLine());
  }

  @Test
  public void addedDefinitionsAreReadByTheLibrary() throws IOException {
    Path dir = defaultTables();
    GlycanDefinition kdo = new GlycanDefinition("Kdo", 220.0583, false, "", "C8H12O7");
    GlycanDefinition methyl = new GlycanDefinition("Methyl", 14.01565, false, "", "C1H2");
    GlycoMassLoader.addGlycanDefinitions(dir, Collections.singletonList(kdo), Collections.singletonList(methyl),
        Collections.singletonMap("Hex", Collections.singletonList("Man")),
        Collections.singletonList(new OxoniumIonDefinition("Kdo", "Kdo(1)", 0.0, "", true)));

    HashMap<String, GlycanResidue> residues = GlycanParser.parseGlycanResiduesAndMods(dir.resolve(GLYCAN_RESIDUES_NAME).toString(),
        dir.resolve(GLYCAN_MODS_NAME).toString());
    Assert.assertEquals(220.0583, residues.get("Kdo").mass, 0);
    Assert.assertTrue(residues.get("Methyl") instanceof GlycanMod);
    Assert.assertEquals("Hex", GlycanParser.findResidueName("man", residues).name);
    Assert.assertEquals("HexNAc(2)Hex(5)Kdo(1)Methyl(1)", GlycanParser.parseGlycanString("HexNAc(2)Man(5)Kdo(1)Methyl(1)", residues).name);
    HashMap<GlycanResidue, List<GlycanFragment>> oxonium = new HashMap<>(GlycanParser.parseOxoDB(dir.resolve(OXONIUM_IONS_NAME).toString(), residues, new Random()));
    Assert.assertEquals(1, oxonium.get(residues.get("Kdo")).size());
    Assert.assertTrue(oxonium.get(residues.get("Kdo")).get(0).isDiagnostic);
  }
}
