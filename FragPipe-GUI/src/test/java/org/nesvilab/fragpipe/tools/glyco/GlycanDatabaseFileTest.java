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

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import org.junit.Assert;
import org.junit.BeforeClass;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.tabs.TabGlyco;
import org.nesvilab.fragpipe.tools.glyco.GlycanDatabaseFile.UndefinedElement;
import org.nesvilab.fragpipe.tools.glyco.GlycanDatabaseFile.UndefinedElements;
import org.nesvilab.fragpipe.tools.glyco.GlycanDatabaseWriter.Format;
import org.nesvilab.fragpipe.tools.glyco.GlycanDatabaseWriter.Options;
import umich.ms.glyco.DatabaseType;
import umich.ms.glyco.Glycan;
import umich.ms.glyco.GlycanParser;
import umich.ms.glyco.GlycanResidue;

/**
 * Reading glycan database files (including tables with GlyTouCan IDs), finding the residue names they use that are
 * not defined, and saving a database in each format so that it loads back the same.
 */
public class GlycanDatabaseFileTest {

  private static final Path DATABASES = FragpipeLocations.get().getDirGlycanDatabases();
  private static HashMap<String, GlycanResidue> residues;

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @BeforeClass
  public static void loadShippedDefinitions() {
    Path shipped = DATABASES.resolve(TabGlyco.backupFilesFolder);
    residues = GlycanParser.parseGlycanResiduesAndMods(shipped.resolve("backup_" + GLYCAN_RESIDUES_NAME).toString(),
        shipped.resolve("backup_" + GLYCAN_MODS_NAME).toString());
  }

  private Path file(String... lines) throws IOException {
    Path f = tmp.newFile().toPath();
    Files.write(f, Arrays.asList(lines), StandardCharsets.UTF_8);
    return f;
  }

  private static List<String> names(List<Glycan> glycans) {
    return glycans.stream().map(g -> g.name).collect(Collectors.toList());
  }

  @Test
  public void builtInDatabasesLoadAsBefore() throws IOException {
    for (String name : Arrays.asList("Human_N-glycans-Reference-144.glyc", "Human_O-glycans-12.glyc", "Mouse_N-glycans-1670-pGlyco.glyc")) {
      Path path = DATABASES.resolve(name);
      GlycanDatabaseFile db = GlycanDatabaseFile.read(path);
      Assert.assertFalse(name, db.isTable());
      Assert.assertEquals(name, names(GlycanParser.loadGlycansFromText(path.toString(), GlycanParser.detectDBtype(path.toString()), residues)),
          names(db.parse(residues)));
      Assert.assertTrue(name, db.findUndefinedElements(residues).isEmpty());
    }
  }

  @Test
  public void tableWithGlyTouCanIds() throws IOException {
    Path f = file("composition\tglytoucan_id\ttier", "HexNAc(2)Hex(3)\tG14669DU\tcore", "HexNAc(2)Hex(3)dHex(1)\tG74724QE\tcore",
        "HexNAc(3)Hex(3)\t\tcore", "", "# a comment");

    GlycanDatabaseFile db = GlycanDatabaseFile.read(f);

    Assert.assertTrue(db.isTable());
    Assert.assertEquals(DatabaseType.byonic, db.getType());
    Assert.assertEquals(Arrays.asList("HexNAc(2)Hex(3)", "HexNAc(2)Hex(3)Fuc(1)", "HexNAc(3)Hex(3)"), names(db.parse(residues)));
    Map<String, String> ids = db.getGlyTouCanIds(residues);
    Assert.assertEquals(2, ids.size());
    Assert.assertEquals("G74724QE", ids.get("HexNAc(2)Hex(3)Fuc(1)"));
  }

  @Test
  public void commaSeparatedTableWithBomAndQuotes() throws IOException {
    Path f = tmp.newFile().toPath();
    Files.write(f, (((char) 0xFEFF) + "\"Composition\",\"GlyTouCan ID\"\r\n\"Hex(10)HexNAc(2)\",\"G40066BA\"\r\n").getBytes(StandardCharsets.UTF_8));

    GlycanDatabaseFile db = GlycanDatabaseFile.read(f);

    Assert.assertTrue(db.isTable());
    Assert.assertEquals(Collections.singletonMap("HexNAc(2)Hex(10)", "G40066BA"), db.getGlyTouCanIds(residues));
  }

  /** The format FragPipe used to save databases in: a commented header, then composition and mass */
  @Test
  public void previouslySavedDatabasesAreTables() throws IOException {
    GlycanDatabaseFile db = GlycanDatabaseFile.read(file("# Composition\tMass", "HexNAc(1)\t203.0794", "HexNAc(1)Hex(1)\t365.1322"));
    Assert.assertTrue(db.isTable());
    Assert.assertEquals(Arrays.asList("HexNAc(1)", "HexNAc(1)Hex(1)"), names(db.parse(residues)));
  }

  @Test
  public void undefinedResidueNamesAreFound() throws IOException {
    GlycanDatabaseFile db = GlycanDatabaseFile.read(file("HexNAc(2)Man(5)", "HexNAc(2)Man(3)Kdo(1)", "HexNAc(1)kdo(2)", "HexNAc(2)Hex(5)"));

    UndefinedElements undefined = db.findUndefinedElements(residues);

    Assert.assertEquals(Arrays.asList("man", "kdo"), new ArrayList<>(undefined.elements.keySet()));
    UndefinedElement kdo = undefined.elements.get("kdo");
    Assert.assertEquals("Kdo", kdo.name);
    Assert.assertEquals(2, kdo.numGlycans);
    Assert.assertEquals("HexNAc(2)Man(3)Kdo(1)", kdo.exampleGlycan);
    Assert.assertEquals(4, undefined.numGlycans);
    Assert.assertEquals(3, undefined.numAffectedGlycans);
    Assert.assertEquals("the parser skips glycans with undefined names", Collections.singletonList("HexNAc(2)Hex(5)"), names(db.parse(residues)));
  }

  @Test
  public void undefinedNamesInTablesAndOldPtmShepherdFormat() throws IOException {
    UndefinedElements table = GlycanDatabaseFile.read(file("Composition\tMass", "HexNAc(1)Kdo(1)\t423.1")).findUndefinedElements(residues);
    Assert.assertEquals(Collections.singletonList("kdo"), new ArrayList<>(table.elements.keySet()));
    UndefinedElements oldPtms = GlycanDatabaseFile.read(file("HexNAc-2_Hex-5", "HexNAc-2_Kdo-1")).findUndefinedElements(residues);
    Assert.assertEquals(Collections.singletonList("kdo"), new ArrayList<>(oldPtms.elements.keySet()));
  }

  /** Other columns (e.g. a mass) are not glycans, so they hold no undefined names */
  @Test
  public void otherColumnsAreNotNames() throws IOException {
    Assert.assertTrue(GlycanDatabaseFile.read(file("HexNAc(1)\t203.0794\tG1234AB")).findUndefinedElements(residues).isEmpty());
  }

  private List<Glycan> glycans(String... compositions) {
    return Arrays.stream(compositions).map(c -> GlycanParser.parseGlycanString(c, residues)).collect(Collectors.toList());
  }

  @Test
  public void savedTablesLoadBackWithTheirIds() throws IOException {
    List<Glycan> glycans = glycans("HexNAc(2)Hex(5)", "HexNAc(4)Hex(5)Fuc(1)NeuAc(2)", "HexNAc(1)Hex(1)Phospho(1)");
    Map<String, String> ids = Collections.singletonMap("HexNAc(2)Hex(5)", "G80920RR");
    for (Format format : Arrays.asList(Format.TSV, Format.CSV)) {
      Options options = new Options();
      options.format = format;
      options.elementalComposition = true;
      Path f = tmp.newFile().toPath();
      GlycanDatabaseWriter.write(f, glycans, ids, options);

      GlycanDatabaseFile db = GlycanDatabaseFile.read(f);
      Assert.assertTrue(format.name(), db.isTable());
      Assert.assertEquals(format.name(), names(glycans), names(db.parse(residues)));
      Assert.assertEquals(format.name(), ids, db.getGlyTouCanIds(residues));
    }
  }

  @Test
  public void tableColumns() {
    Options options = new Options();
    options.elementalComposition = true;
    List<String> lines = GlycanDatabaseWriter.lines(glycans("HexNAc(2)Hex(5)", "HexNAc(1)Hex(1)"),
        Collections.singletonMap("HexNAc(2)Hex(5)", "G80920RR"), options);
    Assert.assertEquals(Arrays.asList(
        "Composition\tMonoisotopic mass\tElemental composition\tGlyTouCan ID",
        "HexNAc(2)Hex(5)\t1216.4228\tC46H76N2O35\tG80920RR",
        "HexNAc(1)Hex(1)\t365.1322\tC14H23N1O10\t"), lines);
    options.mass = false;
    options.elementalComposition = false;
    options.glyTouCanId = false;
    Assert.assertEquals(Arrays.asList("Composition", "HexNAc(2)Hex(5)"), GlycanDatabaseWriter.lines(glycans("HexNAc(2)Hex(5)"), Collections.emptyMap(), options));
  }

  @Test
  public void compositionListAndByonicFormatsLoadBack() throws IOException {
    List<Glycan> glycans = glycans("HexNAc(2)Hex(5)", "HexNAc(4)Hex(5)Fuc(1)NeuAc(2)");
    Options options = new Options();
    options.format = Format.BYONIC;
    Assert.assertEquals("HexNAc(2)Hex(5) % 1216.4228", GlycanDatabaseWriter.lines(glycans, Collections.emptyMap(), options).get(0));
    for (Format format : Arrays.asList(Format.COMPOSITIONS, Format.BYONIC)) {
      options.format = format;
      Path f = tmp.newFile().toPath();
      GlycanDatabaseWriter.write(f, glycans, Collections.emptyMap(), options);
      GlycanDatabaseFile db = GlycanDatabaseFile.read(f);
      Assert.assertFalse(format.name(), db.isTable());
      Assert.assertEquals(format.name(), names(glycans), names(db.parse(residues)));
    }
  }
}
