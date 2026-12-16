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

import static org.nesvilab.fragpipe.tools.glyco.AddedGlycanDefinitions.PROP_ADDED_MODS;
import static org.nesvilab.fragpipe.tools.glyco.AddedGlycanDefinitions.PROP_ADDED_OXONIUM_IONS;
import static org.nesvilab.fragpipe.tools.glyco.AddedGlycanDefinitions.PROP_ADDED_RESIDUES;
import static org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.GLYCAN_MODS_NAME;
import static org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.GLYCAN_RESIDUES_NAME;
import static org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.OXONIUM_IONS_NAME;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import org.junit.Assert;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.tabs.TabGlyco;
import org.nesvilab.utils.PropertiesUtils;
import umich.ms.glyco.GlycanParser;
import umich.ms.glyco.GlycanResidue;

/**
 * Glycan definitions added beyond the built-in defaults must survive the trip through a workflow file:
 * found in one set of tables, written as {@code glyco.added_*} properties, and merged back into another
 * set of tables on load. Runs against copies of the tables FragPipe actually ships.
 */
public class AddedGlycanDefinitionsTest {

  private static final Path SHIPPED = FragpipeLocations.get().getDirGlycanDatabases().resolve(TabGlyco.backupFilesFolder);
  private static final String CUSTOM_RESIDUE = "Kdo\t220.05830\tfalse\t3-deoxy-D-manno-oct-2-ulosonic acid\tC8H12O7";
  private static final String CUSTOM_MOD = "Methyl\t14.01565\tfalse\tmethylation,Me\tC1H2\tKdo";
  private static final String CUSTOM_OXONIUM = "Kdo\tKdo(1)\t0\t\t0.2\tTRUE";

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void defaultTablesAddNothing() throws IOException {
    Assert.assertEquals(Collections.emptyMap(), AddedGlycanDefinitions.find(defaultTables()));
  }

  /** The editor dialogs rewrite every line of a table in their own format, which must not read as a change. */
  @Test
  public void tablesResavedByTheEditorAddNothing() throws IOException {
    Path dir = defaultTables();
    Path residuesFile = dir.resolve(GLYCAN_RESIDUES_NAME);
    List<GlycanResidue> residues = new ArrayList<>(GlycanParser.parseGlycoResiduesDB(residuesFile.toString()).values());
    Collections.sort(residues);
    List<String> lines = new ArrayList<>();
    lines.add(TabGlyco.GLYCAN_RESIDUE_HEADER);
    residues.forEach(r -> lines.add(r.printToDatabaseFile()));
    Files.write(residuesFile, lines);
    // hand-edited oxonium list with stray whitespace around a field and a trailing tab
    List<String> oxonium = Files.readAllLines(dir.resolve(OXONIUM_IONS_NAME));
    oxonium.set(1, oxonium.get(1).replaceFirst("\t", " \t") + "\t");
    Files.write(dir.resolve(OXONIUM_IONS_NAME), oxonium);

    Assert.assertEquals(Collections.emptyMap(), AddedGlycanDefinitions.find(dir));
  }

  @Test
  public void findsOnlyTheEntriesNotInTheDefaults() throws IOException {
    Path dir = customTables();

    Map<String, String> props = AddedGlycanDefinitions.find(dir);

    Assert.assertEquals(CUSTOM_RESIDUE.replace("220.05830", "220.0583"), props.get(PROP_ADDED_RESIDUES));
    Assert.assertEquals(CUSTOM_MOD, props.get(PROP_ADDED_MODS));
    // a changed default is a non-default entry too
    Assert.assertEquals(Arrays.asList("NeuAc\tNeuAc(1)\t0\t\t0.3\tTRUE", CUSTOM_OXONIUM),
        AddedGlycanDefinitions.splitEntries(props.get(PROP_ADDED_OXONIUM_IONS)));
  }

  @Test
  public void importedEntriesRecreateTheSameDefinitions() throws IOException {
    Map<String, String> props = AddedGlycanDefinitions.find(customTables());
    Path dir = defaultTables();

    List<String> changes = AddedGlycanDefinitions.importInto(props, dir);

    Assert.assertEquals(Arrays.asList(
        "Added glycan residue Kdo",
        "Added glycan modification Methyl",
        "Replaced oxonium ion NeuAc(1) for NeuAc (mass adjustment 0)",
        "Added oxonium ion Kdo(1) for Kdo (mass adjustment 0)"), changes);
    Assert.assertEquals(props, AddedGlycanDefinitions.find(dir));
    // the mod's required residue resolves against the imported residue
    HashMap<String, GlycanResidue> residues = GlycanParser.parseGlycoResiduesDB(dir.resolve(GLYCAN_RESIDUES_NAME).toString());
    Assert.assertEquals("Kdo", GlycanParser.parseGlycoModsDB(dir.resolve(GLYCAN_MODS_NAME).toString(), residues.size(), residues)
        .get("Methyl").getRequiredResStr());
    // the replaced oxonium ion stays where it was rather than being appended as a duplicate
    List<String> oxonium = Files.readAllLines(dir.resolve(OXONIUM_IONS_NAME));
    Assert.assertEquals("NeuAc\tNeuAc(1)\t0\t\t0.3\tTRUE", oxonium.get(2));
    Assert.assertEquals(Files.readAllLines(SHIPPED.resolve("backup_" + OXONIUM_IONS_NAME)).size() + 1, oxonium.size());

    Assert.assertEquals("loading the same workflow again changes nothing",
        Collections.emptyList(), AddedGlycanDefinitions.importInto(props, dir));
  }

  @Test
  public void importReplacesADefinitionOfTheSameNameInPlace() throws IOException {
    Path dir = defaultTables();
    Map<String, String> props = Collections.singletonMap(PROP_ADDED_RESIDUES, "Hex\t162.1\tfalse\tH\tC6H10O5");

    Assert.assertEquals(Collections.singletonList("Replaced glycan residue Hex"), AddedGlycanDefinitions.importInto(props, dir));

    List<String> residues = Files.readAllLines(dir.resolve(GLYCAN_RESIDUES_NAME));
    Assert.assertEquals(TabGlyco.GLYCAN_RESIDUE_HEADER, residues.get(0));
    Assert.assertTrue(residues.get(1).startsWith("HexNAc\t"));
    Assert.assertEquals("Hex\t162.1\tfalse\tH\tC6H10O5", residues.get(2));
    Assert.assertEquals(Files.readAllLines(SHIPPED.resolve("backup_" + GLYCAN_RESIDUES_NAME)).size(), residues.size());
  }

  @Test
  public void workflowWithoutGlycanDefinitionsChangesNothing() throws IOException {
    Path dir = defaultTables();
    byte[] before = Files.readAllBytes(dir.resolve(GLYCAN_RESIDUES_NAME));

    Assert.assertEquals(Collections.emptyList(), AddedGlycanDefinitions.importInto(Collections.singletonMap("msfragger.num_threads", "4"), dir));
    Assert.assertArrayEquals(before, Files.readAllBytes(dir.resolve(GLYCAN_RESIDUES_NAME)));
  }

  /** The entries' tabs are escaped in the workflow file and come back intact when it is read. */
  @Test
  public void survivesAWorkflowFile() throws IOException {
    Map<String, String> props = AddedGlycanDefinitions.find(customTables());
    Properties workflow = new Properties();
    workflow.putAll(props);

    ByteArrayOutputStream out = new ByteArrayOutputStream();
    PropertiesUtils.storeSorted(workflow, out, null, true);
    String text = new String(out.toByteArray(), StandardCharsets.UTF_8);
    Assert.assertTrue(text, text.contains(PROP_ADDED_MODS + "=Methyl\\t14.01565\\tfalse\\t"));

    Properties loaded = new Properties();
    loaded.load(new ByteArrayInputStream(out.toByteArray()));
    Assert.assertEquals(workflow, loaded);
  }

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

  /** Default tables plus a new residue, a mod requiring it, a new oxonium ion, and one changed default oxonium ion. */
  private Path customTables() throws IOException {
    Path dir = defaultTables();
    append(dir.resolve(GLYCAN_RESIDUES_NAME), CUSTOM_RESIDUE);
    append(dir.resolve(GLYCAN_MODS_NAME), CUSTOM_MOD);
    List<String> oxonium = Files.readAllLines(dir.resolve(OXONIUM_IONS_NAME));
    oxonium.set(2, "NeuAc\tNeuAc(1)\t0\t\t0.3\tTRUE");
    oxonium.add(CUSTOM_OXONIUM);
    Files.write(dir.resolve(OXONIUM_IONS_NAME), oxonium);
    return dir;
  }

  private static void append(Path file, String line) throws IOException {
    Files.write(file, Collections.singletonList(line), StandardOpenOption.APPEND);
  }
}
