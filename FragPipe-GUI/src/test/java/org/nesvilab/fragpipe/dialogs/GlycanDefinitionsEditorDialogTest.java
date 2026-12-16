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

package org.nesvilab.fragpipe.dialogs;

import static org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.GLYCAN_MODS_NAME;
import static org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.GLYCAN_RESIDUES_NAME;
import static org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.OXONIUM_IONS_NAME;

import java.awt.GraphicsEnvironment;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import javax.swing.SwingUtilities;
import org.junit.Assert;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.api.GlycanDefinitionsTableModel;
import org.nesvilab.fragpipe.tabs.TabGlyco;
import org.nesvilab.fragpipe.tools.glyco.GlycanDatabaseFile;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinition;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck;
import org.nesvilab.fragpipe.tools.glyco.OxoniumIonDefinition;
import umich.ms.glyco.GlycanParser;
import umich.ms.glyco.GlycanResidue;

/**
 * The glycan definitions editor keeps its three tables in step, and saves only what changed. The undefined residue
 * dialog pre-fills what it knows about common names.
 */
public class GlycanDefinitionsEditorDialogTest {

  private static final Path SHIPPED = FragpipeLocations.get().getDirGlycanDatabases().resolve(TabGlyco.backupFilesFolder);

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  private Path defaultTables() throws IOException {
    Path dir = tmp.newFolder().toPath();
    for (String name : Arrays.asList(GLYCAN_RESIDUES_NAME, GLYCAN_MODS_NAME, OXONIUM_IONS_NAME)) {
      Files.copy(SHIPPED.resolve("backup_" + name), dir.resolve(name));
    }
    return dir;
  }

  private interface DialogTest {
    void run(GlycanDefinitionsEditorDialog dialog) throws Exception;
  }

  private void withDialog(Path dir, DialogTest test) throws Exception {
    Exception[] failure = new Exception[1];
    AssertionError[] assertion = new AssertionError[1];
    SwingUtilities.invokeAndWait(() -> {
      GlycanDefinitionsEditorDialog dialog = null;
      try {
        dialog = new GlycanDefinitionsEditorDialog(null, dir, GlycanDefinition.readResidues(dir.resolve(GLYCAN_RESIDUES_NAME)),
            GlycanDefinition.readMods(dir.resolve(GLYCAN_MODS_NAME)), OxoniumIonDefinition.read(dir.resolve(OXONIUM_IONS_NAME)));
        test.run(dialog);
      } catch (AssertionError e) {
        assertion[0] = e;
      } catch (Exception e) {
        failure[0] = e;
      } finally {
        if (dialog != null) {
          dialog.dispose();
        }
      }
    });
    if (assertion[0] != null) {
      throw assertion[0];
    }
    if (failure[0] != null) {
      throw failure[0];
    }
  }

  private static <T> int column(GlycanDefinitionsTableModel<T> model, String key) {
    return model.indexOf(key);
  }

  private static int row(GlycanDefinitionsTableModel<GlycanDefinition> model, String name) {
    for (int i = 0; i < model.getRowCount(); i++) {
      if (model.getRow(i).name.equals(name)) {
        return i;
      }
    }
    throw new AssertionError("no row " + name);
  }

  @Test
  public void renamingAResidueRenamesItsReferences() throws Exception {
    withDialog(defaultTables(), dialog -> {
      GlycanDefinitionsTableModel<GlycanDefinition> residues = dialog.getResiduesModel();
      long hexIons = dialog.getOxoniumModel().getRows().stream().filter(i -> i.requirement.equals("Hex")).count();

      residues.setValueAt("Hexose", row(residues, "Hex"), column(residues, GlycanDefinitionsCheck.COL_NAME));

      GlycanDefinition phospho = dialog.getModsModel().getRow(row(dialog.getModsModel(), "Phospho"));
      Assert.assertEquals("Hexose", phospho.requiredResidues);
      List<OxoniumIonDefinition> ions = dialog.getOxoniumModel().getRows();
      Assert.assertEquals(hexIons, ions.stream().filter(i -> i.requirement.equals("Hexose")).count());
      Assert.assertTrue(ions.stream().anyMatch(i -> i.composition.equals("HexNAc(1)Hexose(1)")));
      Assert.assertTrue(ions.stream().noneMatch(i -> GlycanDefinitionsCheck.parseComposition(i.composition).containsKey("Hex")));
      Assert.assertFalse(dialog.getCheck().getIssues().toString(), dialog.getCheck().hasErrors());
    });
  }

  @Test
  public void elementalCompositionFillsInAMissingMass() throws Exception {
    withDialog(defaultTables(), dialog -> {
      GlycanDefinitionsTableModel<GlycanDefinition> residues = dialog.getResiduesModel();
      residues.insertRow(residues.getRowCount(), new GlycanDefinition());
      int row = residues.getRowCount() - 1;
      residues.setValueAt("Kdo", row, column(residues, GlycanDefinitionsCheck.COL_NAME));
      residues.setValueAt("C8H12O7", row, column(residues, GlycanDefinitionsCheck.COL_ELEMENTAL));

      Assert.assertEquals(220.05830, residues.getRow(row).mass, 0.00001);
    });
  }

  @Test
  public void savingWritesOnlyTheChangedTables() throws Exception {
    Path dir = defaultTables();
    byte[] residuesBefore = Files.readAllBytes(dir.resolve(GLYCAN_RESIDUES_NAME));
    withDialog(dir, dialog -> {
      dialog.getOxoniumModel().insertRow(dialog.getOxoniumModel().getRowCount(), new OxoniumIonDefinition("KDN", "KDN(1)", 0.0, "", true));
      dialog.onSave();
      Assert.assertTrue(dialog.isSaved());
    });

    Assert.assertArrayEquals(residuesBefore, Files.readAllBytes(dir.resolve(GLYCAN_RESIDUES_NAME)));
    List<String> ions = Files.readAllLines(dir.resolve(OXONIUM_IONS_NAME));
    Assert.assertEquals("KDN\tKDN(1)\t0\t\tTRUE", ions.get(ions.size() - 1));
  }

  @Test
  public void undefinedResidueSuggestions() throws Exception {
    Path db = tmp.newFile().toPath();
    Files.write(db, Arrays.asList("HexNAc(2)Man(5)", "HexNAc(2)Hex(3)Kdo(1)", "HexNAc(1)Foo(1)"), StandardCharsets.UTF_8);
    HashMap<String, GlycanResidue> residues = GlycanParser.parseGlycanResiduesAndMods(SHIPPED.resolve("backup_" + GLYCAN_RESIDUES_NAME).toString(),
        SHIPPED.resolve("backup_" + GLYCAN_MODS_NAME).toString());
    GlycanDatabaseFile.UndefinedElements undefined = GlycanDatabaseFile.read(db).findUndefinedElements(residues);
    Exception[] failure = new Exception[1];
    AssertionError[] assertion = new AssertionError[1];
    SwingUtilities.invokeAndWait(() -> {
      UndefinedGlycanElementsDialog dialog = new UndefinedGlycanElementsDialog(null, "test.glyc", undefined, residues);
      try {
        Map<String, List<String>> alternateNames = dialog.getNewAlternateNames();
        Assert.assertEquals(Arrays.asList("Man"), alternateNames.get("Hex"));
        List<GlycanDefinition> newResidues = dialog.getNewResidues();
        Assert.assertEquals(Arrays.asList("Kdo", "Foo"), newResidues.stream().map(d -> d.name).collect(Collectors.toList()));
        Assert.assertEquals(220.0583, newResidues.get(0).mass, 0.0001);
        Assert.assertEquals("C8H12O7", newResidues.get(0).elementalComposition);
        Assert.assertNull("unknown names are left for the user to fill in", newResidues.get(1).mass);
        Assert.assertEquals(Arrays.asList("Kdo(1)", "Foo(1)"), dialog.getNewOxoniumIons().stream().map(i -> i.composition).collect(Collectors.toList()));
      } catch (AssertionError e) {
        assertion[0] = e;
      } catch (Exception e) {
        failure[0] = e;
      } finally {
        dialog.dispose();
      }
    });
    if (assertion[0] != null) {
      throw assertion[0];
    }
    if (failure[0] != null) {
      throw failure[0];
    }
  }
}
