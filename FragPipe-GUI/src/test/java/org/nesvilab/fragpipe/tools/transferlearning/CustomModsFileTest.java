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

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.Field;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.Row;

/**
 * A custom modifications file: one modification per line, comments, and the field's text read back; and the
 * chemoproteomics probes FragPipe ships.
 */
public class CustomModsFileTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  /** What Save writes, Load reads back as the field's text, the blank rows left out. */
  @Test
  public void aSavedFileReadsBackAsTheFieldsText() throws Exception {
    final CustomModsModel m = new CustomModsModel(Field.LIBRARY_BUILDER);
    m.read("Man5@N,C(46)H(76)N(2)O(35),,1216.42286;MyPTM@A,H(2)O(2)S(2),H(1)O(1),97.94962");
    m.rows().add(1, new Row());
    final Path path = tmp.getRoot().toPath().resolve("mods.txt");
    CustomModsFile.write(path, m.rows());
    final List<String> lines = Files.readAllLines(path, StandardCharsets.UTF_8);
    assertEquals(4, lines.size());
    assertTrue(lines.get(0).startsWith("#"));
    assertTrue(lines.get(1).startsWith("#"));
    assertEquals("Man5@N,C(46)H(76)N(2)O(35),,1216.42286", lines.get(2));
    assertEquals(m.value(), CustomModsFile.read(path));
  }

  /**
   * Comments, blank lines and a byte order mark are left out; a semicolon separates modifications as a line break
   * does, so a field's text saved as a file reads too.
   */
  @Test
  public void commentsAndSemicolonsAreRead() {
    assertEquals("A@K,C(1),,12.0;B@S,H(2),,2.01565;C@n,C(1)O(-1),,-3.9949", CustomModsFile.value(List.of(
        "﻿# comment", "", "  A@K,C(1),,12.0 ", "   # indented comment", "B@S,H(2),,2.01565; C@n,C(1)O(-1),,-3.9949;",
        "  ")));
    assertEquals("", CustomModsFile.value(List.of("# nothing", "")));
  }

  /** A name starting with # would be read as a comment line. */
  @Test
  public void aNameStartingWithAHashReadsAsAComment() {
    assertTrue(CustomModsFile.readsAsComment(new Row("#Mod", "K", "C(1)", "", "12.0")));
    assertFalse(CustomModsFile.readsAsComment(new Row("Mod#1", "K", "C(1)", "", "12.0")));
    assertFalse(CustomModsFile.readsAsComment(new Row()));
  }

  /** The rows of a file are its entries, in its order, comments left out. */
  @Test
  public void readRowsGivesTheEntries() throws Exception {
    final Path path = tmp.getRoot().toPath().resolve("mods.txt");
    Files.write(path, List.of("# probes", "A@K,C(1),,12.0", "B@S,H(2),,2.01565;C@n,C(1)O(-1),,-3.9949"),
        StandardCharsets.UTF_8);
    assertEquals(List.of("A@K,C(1),,12.0", "B@S,H(2),,2.01565", "C@n,C(1)O(-1),,-3.9949"),
        CustomModsFile.readRows(path).stream().map(Row::entry).collect(Collectors.toList()));
  }

  /** An element symbol without a count of its own, such as the S of O(5)S. */
  private static final Pattern BARE_ELEMENT = Pattern.compile("[A-Z][a-z]?(?![a-z(])");

  /**
   * The chemoproteomics probes FragPipe ships, in resources/custom-mods: each line not a comment is a probe as Save
   * would write it, an entry FragCast takes without a warning in every field, all of them at once too, its
   * composition written with every count and weighing the mass, its name its own; a heavy probe keeps its isotopes.
   */
  @Test
  public void theChemoproteomicsProbesAreEntriesFragCastTakes() throws Exception {
    final Path path = CustomModsFile.chemoproteomics();
    assertEquals(FragpipeLocations.get().getDirResources().resolve("custom-mods/chemoproteomics_mods.txt"), path);
    assertTrue(path + " is missing", Files.isRegularFile(path));
    final List<Row> rows = CustomModsFile.readRows(path);
    assertFalse(rows.isEmpty());
    final List<String> lines = Files.readAllLines(path, StandardCharsets.UTF_8).stream()
        .filter(l -> !l.isBlank() && !l.startsWith(CustomModsFile.COMMENT)).collect(Collectors.toList());
    assertEquals(lines, rows.stream().map(Row::entry).collect(Collectors.toList()));

    final Set<String> names = new HashSet<>();
    for (Row r : rows) {
      assertTrue("two probes named " + r.name(), names.add(r.name()));
      assertFalse(r.entry(), BARE_ELEMENT.matcher(r.composition()).find());
      final Double mass = CustomModsModel.compositionMass(r.composition());
      assertNotNull(r.entry(), mass);
      assertEquals(r.entry(), mass, r.massValue(), 1e-4);
      for (Field field : Field.values()) {
        final CustomModsModel m = new CustomModsModel(field);
        m.read(r.entry());
        assertEquals(r.entry(), m.value());
        assertEquals(field + " " + r.entry(), List.of(), m.problems());
      }
    }
    final String value = CustomModsFile.read(path);
    for (Field field : Field.values()) {
      final CustomModsModel m = new CustomModsModel(field);
      m.read(value);
      assertEquals(field.toString(), List.of(), m.problems());
    }
    assertNull(CustomModSyntax.problem(value, CustomModSyntax.FIELD_LIBRARY_BUILDER));

    final Row heavy = rows.stream().filter(r -> r.name().equals("IA-alkyne-isoDTB-H")).findFirst().orElseThrow();
    assertEquals("IA-alkyne-isoDTB-H@C,C(24)13C(4)H(46)N(8)15N(2)O(6),,624.36767", heavy.entry());
  }
}
