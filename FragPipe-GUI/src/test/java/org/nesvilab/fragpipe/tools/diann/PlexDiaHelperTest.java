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

package org.nesvilab.fragpipe.tools.diann;

import static org.nesvilab.fragpipe.tools.diann.PlexDiaHelper.tabPattern;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;
import static org.junit.Assert.assertThrows;

import java.io.BufferedReader;
import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.TreeMap;
import java.util.concurrent.Callable;
import java.util.stream.Collectors;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;

public class PlexDiaHelperTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void testPreparePlexLibrary1() throws Exception {
    Path libraryPath = Paths.get(Objects.requireNonNull(PlexDiaHelperTest.class.getResource("/library_1.tsv")).toURI()).toAbsolutePath();
    Path generatedLibraryPath = libraryPath.getParent().resolve("library_1_plex.tsv");

    TreeMap<Character, Float> lightLabels = new TreeMap<>();
    TreeMap<Character, Float> mediumLabels = new TreeMap<>();
    TreeMap<Character, Float> heavyLabels = new TreeMap<>();

    lightLabels.put('K', 0f);
    lightLabels.put('R', 0f);
    mediumLabels.put('K', 4.025107f);
    mediumLabels.put('R', 6.020129f);
    heavyLabels.put('K', 8.014199f);
    heavyLabels.put('R', 10.008269f);

    PlexDiaHelper plexDiaHelper = new PlexDiaHelper(11, lightLabels, mediumLabels, heavyLabels);
    plexDiaHelper.generateNewLibrary(libraryPath, generatedLibraryPath, false, false, 1);

    Path expectedLibraryPath = Paths.get(Objects.requireNonNull(PlexDiaHelperTest.class.getResource("/library_1_expected_plex.tsv")).toURI());

    // load expected library
    BufferedReader reader = Files.newBufferedReader(expectedLibraryPath);
    List<String[]> expectedLibrary = reader.lines()
        .parallel()
        .filter(l -> !l.isEmpty())
        .map(l -> tabPattern.split(l, -1)) // -1 to keep trailing empty strings
        .collect(Collectors.toList());
    reader.close();

    // load generated library
    BufferedReader reader2 = Files.newBufferedReader(generatedLibraryPath);
    List<String[]> generatedLibrary = reader2.lines()
        .parallel()
        .filter(l -> !l.isEmpty())
        .map(l -> tabPattern.split(l, -1)) // -1 to keep trailing empty strings
        .collect(Collectors.toList());
    reader.close();

    // compare results
    assertEquals(expectedLibrary.size(), generatedLibrary.size());
    for (int i = 0; i < expectedLibrary.size(); ++i) {
      String[] expected = expectedLibrary.get(i);
      String[] generated = generatedLibrary.get(i);
      assertEquals(expected.length, generated.length);
      for (int j = 0; j < expected.length; ++j) {
        if (i > 0 && (j == 0 || j == 1 || j == 8 || j == 9 || j == 15)) {
          assertEquals(Float.parseFloat(expected[j]), Float.parseFloat(generated[j]), 0.001);
        } else {
          assertEquals(expected[j], generated[j]);
        }
      }
    }
  }

  @Test
  public void testPreparePlexLibrary2() throws Exception {
    Path libraryPath = Paths.get(Objects.requireNonNull(PlexDiaHelperTest.class.getResource("/library_2.tsv")).toURI()).toAbsolutePath();
    Path generatedLibraryPath = libraryPath.getParent().resolve("library_2_plex.tsv");

    TreeMap<Character, Float> lightLabels = new TreeMap<>();
    TreeMap<Character, Float> mediumLabels = null;
    TreeMap<Character, Float> heavyLabels = new TreeMap<>();

    lightLabels.put('C', 618.36036f);
    heavyLabels.put('C', 624.36722f);

    PlexDiaHelper plexDiaHelper = new PlexDiaHelper(11, lightLabels, mediumLabels, heavyLabels);
    plexDiaHelper.generateNewLibrary(libraryPath, generatedLibraryPath, false, false, 1);

    Path expectedLibraryPath = Paths.get(Objects.requireNonNull(PlexDiaHelperTest.class.getResource("/library_2_expected_plex.tsv")).toURI());

    // load expected library
    BufferedReader reader = Files.newBufferedReader(expectedLibraryPath);
    List<String[]> expectedLibrary = reader.lines()
        .parallel()
        .filter(l -> !l.isEmpty())
        .map(l -> tabPattern.split(l, -1)) // -1 to keep trailing empty strings
        .collect(Collectors.toList());
    reader.close();

    // load generated library
    BufferedReader reader2 = Files.newBufferedReader(generatedLibraryPath);
    List<String[]> generatedLibrary = reader2.lines()
        .parallel()
        .filter(l -> !l.isEmpty())
        .map(l -> tabPattern.split(l, -1)) // -1 to keep trailing empty strings
        .collect(Collectors.toList());
    reader.close();

    // compare results
    assertEquals(expectedLibrary.size(), generatedLibrary.size());
    for (int i = 0; i < expectedLibrary.size(); ++i) {
      String[] expected = expectedLibrary.get(i);
      String[] generated = generatedLibrary.get(i);
      assertEquals(expected.length, generated.length);
      for (int j = 0; j < expected.length; ++j) {
        if (i > 0 && (j == 0 || j == 1 || j == 8 || j == 9 || j == 15)) {
          assertEquals(Float.parseFloat(expected[j]), Float.parseFloat(generated[j]), 0.001);
        } else {
          assertEquals(expected[j], generated[j]);
        }
      }
    }
  }

  @Test
  public void testPreparePlexLibrary3() throws Exception {
    Path libraryPath = Paths.get(Objects.requireNonNull(PlexDiaHelperTest.class.getResource("/library_1.tsv")).toURI()).toAbsolutePath();
    Path generatedLibraryPath = libraryPath.getParent().resolve("library_1_light_only.tsv");

    TreeMap<Character, Float> lightLabels = new TreeMap<>();
    TreeMap<Character, Float> mediumLabels = new TreeMap<>();
    TreeMap<Character, Float> heavyLabels = new TreeMap<>();

    lightLabels.put('K', 0f);
    lightLabels.put('R', 0f);
    mediumLabels.put('K', 4.025107f);
    mediumLabels.put('R', 6.020129f);
    heavyLabels.put('K', 8.014199f);
    heavyLabels.put('R', 10.008269f);

    PlexDiaHelper plexDiaHelper = new PlexDiaHelper(11, lightLabels, mediumLabels, heavyLabels);
    plexDiaHelper.generateNewLibrary(libraryPath, generatedLibraryPath, false, false, 2);

    Path expectedLibraryPath = Paths.get(Objects.requireNonNull(PlexDiaHelperTest.class.getResource("/library_1_expected_light_only.tsv")).toURI());

    // load expected library
    BufferedReader reader = Files.newBufferedReader(expectedLibraryPath);
    List<String[]> expectedLibrary = reader.lines()
        .parallel()
        .filter(l -> !l.isEmpty())
        .map(l -> tabPattern.split(l, -1)) // -1 to keep trailing empty strings
        .collect(Collectors.toList());
    reader.close();

    // load generated library
    BufferedReader reader2 = Files.newBufferedReader(generatedLibraryPath);
    List<String[]> generatedLibrary = reader2.lines()
        .parallel()
        .filter(l -> !l.isEmpty())
        .map(l -> tabPattern.split(l, -1)) // -1 to keep trailing empty strings
        .collect(Collectors.toList());
    reader.close();

    // compare results
    assertEquals(expectedLibrary.size(), generatedLibrary.size());
    for (int i = 0; i < expectedLibrary.size(); ++i) {
      String[] expected = expectedLibrary.get(i);
      String[] generated = generatedLibrary.get(i);
      assertEquals(expected.length, generated.length);
      for (int j = 0; j < expected.length; ++j) {
        if (i > 0 && (j == 0 || j == 1 || j == 8 || j == 9 || j == 15)) {
          assertEquals(Float.parseFloat(expected[j]), Float.parseFloat(generated[j]), 0.001);
        } else {
          assertEquals(expected[j], generated[j]);
        }
      }
    }
  }

  @Test
  public void testPreparePlexLibrary4() throws Exception {
    Path libraryPath = Paths.get(Objects.requireNonNull(PlexDiaHelperTest.class.getResource("/library_2.tsv")).toURI()).toAbsolutePath();
    Path generatedLibraryPath = libraryPath.getParent().resolve("library_2_light_only.tsv");

    TreeMap<Character, Float> lightLabels = new TreeMap<>();
    TreeMap<Character, Float> mediumLabels = null;
    TreeMap<Character, Float> heavyLabels = new TreeMap<>();

    lightLabels.put('C', 618.36036f);
    heavyLabels.put('C', 624.36722f);

    PlexDiaHelper plexDiaHelper = new PlexDiaHelper(11, lightLabels, mediumLabels, heavyLabels);
    plexDiaHelper.generateNewLibrary(libraryPath, generatedLibraryPath, false, false, 2);

    Path expectedLibraryPath = Paths.get(Objects.requireNonNull(PlexDiaHelperTest.class.getResource("/library_2_expected_light_only.tsv")).toURI());

    // load expected library
    BufferedReader reader = Files.newBufferedReader(expectedLibraryPath);
    List<String[]> expectedLibrary = reader.lines()
        .parallel()
        .filter(l -> !l.isEmpty())
        .map(l -> tabPattern.split(l, -1)) // -1 to keep trailing empty strings
        .collect(Collectors.toList());
    reader.close();

    // load generated library
    BufferedReader reader2 = Files.newBufferedReader(generatedLibraryPath);
    List<String[]> generatedLibrary = reader2.lines()
        .parallel()
        .filter(l -> !l.isEmpty())
        .map(l -> tabPattern.split(l, -1)) // -1 to keep trailing empty strings
        .collect(Collectors.toList());
    reader.close();

    // compare results
    assertEquals(expectedLibrary.size(), generatedLibrary.size());
    for (int i = 0; i < expectedLibrary.size(); ++i) {
      String[] expected = expectedLibrary.get(i);
      String[] generated = generatedLibrary.get(i);
      assertEquals(expected.length, generated.length);
      for (int j = 0; j < expected.length; ++j) {
        if (i > 0 && (j == 0 || j == 1 || j == 8 || j == 9 || j == 15)) {
          assertEquals(Float.parseFloat(expected[j]), Float.parseFloat(generated[j]), 0.001);
        } else {
          assertEquals(expected[j], generated[j]);
        }
      }
    }
  }

  @Test
  public void testPreparePlexLibrary5() throws Exception {
    Path libraryPath = Paths.get(Objects.requireNonNull(PlexDiaHelperTest.class.getResource("/library_1.tsv")).toURI()).toAbsolutePath();
    Path generatedLibraryPath = libraryPath.getParent().resolve("library_1_light_only.tsv");

    TreeMap<Character, Float> lightLabels = new TreeMap<>();
    TreeMap<Character, Float> mediumLabels = new TreeMap<>();
    TreeMap<Character, Float> heavyLabels = new TreeMap<>();

    lightLabels.put('K', 0f);
    lightLabels.put('R', 0f);
    mediumLabels.put('K', 4.025107f);
    mediumLabels.put('R', 6.020129f);
    heavyLabels.put('K', 8.014199f);
    heavyLabels.put('R', 10.008269f);

    PlexDiaHelper plexDiaHelper = new PlexDiaHelper(11, lightLabels, mediumLabels, heavyLabels);
    plexDiaHelper.generateNewLibrary(libraryPath, generatedLibraryPath, true, false, 2);

    Path expectedLibraryPath = Paths.get(Objects.requireNonNull(PlexDiaHelperTest.class.getResource("/library_1_expected_light_only_2.tsv")).toURI());

    // load expected library
    BufferedReader reader = Files.newBufferedReader(expectedLibraryPath);
    List<String[]> expectedLibrary = reader.lines()
        .parallel()
        .filter(l -> !l.isEmpty())
        .map(l -> tabPattern.split(l, -1)) // -1 to keep trailing empty strings
        .collect(Collectors.toList());
    reader.close();

    // load generated library
    BufferedReader reader2 = Files.newBufferedReader(generatedLibraryPath);
    List<String[]> generatedLibrary = reader2.lines()
        .parallel()
        .filter(l -> !l.isEmpty())
        .map(l -> tabPattern.split(l, -1)) // -1 to keep trailing empty strings
        .collect(Collectors.toList());
    reader.close();

    // compare results
    assertEquals(expectedLibrary.size(), generatedLibrary.size());
    for (int i = 0; i < expectedLibrary.size(); ++i) {
      String[] expected = expectedLibrary.get(i);
      String[] generated = generatedLibrary.get(i);
      assertEquals(expected.length, generated.length);
      for (int j = 0; j < expected.length; ++j) {
        if (i > 0 && (j == 0 || j == 1 || j == 8 || j == 9 || j == 15)) {
          assertEquals(Float.parseFloat(expected[j]), Float.parseFloat(generated[j]), 0.001);
        } else {
          assertEquals(expected[j], generated[j]);
        }
      }
    }
  }

  @Test
  public void testPreparePlexLibrary6() throws Exception {
    Path libraryPath = Paths.get(Objects.requireNonNull(PlexDiaHelperTest.class.getResource("/library_2.tsv")).toURI()).toAbsolutePath();
    Path generatedLibraryPath = libraryPath.getParent().resolve("library_2_light_only_2.tsv");

    TreeMap<Character, Float> lightLabels = new TreeMap<>();
    TreeMap<Character, Float> mediumLabels = null;
    TreeMap<Character, Float> heavyLabels = new TreeMap<>();

    lightLabels.put('C', 618.36036f);
    heavyLabels.put('C', 624.36722f);

    PlexDiaHelper plexDiaHelper = new PlexDiaHelper(11, lightLabels, mediumLabels, heavyLabels);
    plexDiaHelper.generateNewLibrary(libraryPath, generatedLibraryPath, true, false, 2);

    Path expectedLibraryPath = Paths.get(Objects.requireNonNull(PlexDiaHelperTest.class.getResource("/library_2_expected_light_only_2.tsv")).toURI());

    // load expected library
    BufferedReader reader = Files.newBufferedReader(expectedLibraryPath);
    List<String[]> expectedLibrary = reader.lines()
        .parallel()
        .filter(l -> !l.isEmpty())
        .map(l -> tabPattern.split(l, -1)) // -1 to keep trailing empty strings
        .collect(Collectors.toList());
    reader.close();

    // load generated library
    BufferedReader reader2 = Files.newBufferedReader(generatedLibraryPath);
    List<String[]> generatedLibrary = reader2.lines()
        .parallel()
        .filter(l -> !l.isEmpty())
        .map(l -> tabPattern.split(l, -1)) // -1 to keep trailing empty strings
        .collect(Collectors.toList());
    reader.close();

    // compare results
    assertEquals(expectedLibrary.size(), generatedLibrary.size());
    for (int i = 0; i < expectedLibrary.size(); ++i) {
      String[] expected = expectedLibrary.get(i);
      String[] generated = generatedLibrary.get(i);
      assertEquals(expected.length, generated.length);
      for (int j = 0; j < expected.length; ++j) {
        if (i > 0 && (j == 0 || j == 1 || j == 8 || j == 9 || j == 15)) {
          assertEquals(Float.parseFloat(expected[j]), Float.parseFloat(generated[j]), 0.001);
        } else {
          assertEquals(expected[j], generated[j]);
        }
      }
    }
  }

  @Test
  public void testPreparePlexLibrary7() throws Exception {
    Path libraryPath = Paths.get(Objects.requireNonNull(PlexDiaHelperTest.class.getResource("/library_3.tsv")).toURI()).toAbsolutePath();
    Path generatedLibraryPath = libraryPath.getParent().resolve("library_3_light_only.tsv");

    TreeMap<Character, Float> lightLabels = new TreeMap<>();
    TreeMap<Character, Float> mediumLabels = new TreeMap<>();
    TreeMap<Character, Float> heavyLabels = new TreeMap<>();

    lightLabels.put('K', 0f);
    lightLabels.put('R', 0f);
    mediumLabels.put('K', 4.025107f);
    mediumLabels.put('R', 6.020129f);
    heavyLabels.put('K', 8.014199f);
    heavyLabels.put('R', 10.008269f);

    PlexDiaHelper plexDiaHelper = new PlexDiaHelper(11, lightLabels, mediumLabels, heavyLabels);
    plexDiaHelper.generateNewLibrary(libraryPath, generatedLibraryPath, true, false, 2);

    Path expectedLibraryPath = Paths.get(Objects.requireNonNull(PlexDiaHelperTest.class.getResource("/library_3_expected_light_only_2.tsv")).toURI());

    // load expected library
    BufferedReader reader = Files.newBufferedReader(expectedLibraryPath);
    List<String[]> expectedLibrary = reader.lines()
        .parallel()
        .filter(l -> !l.isEmpty())
        .map(l -> tabPattern.split(l, -1)) // -1 to keep trailing empty strings
        .collect(Collectors.toList());
    reader.close();

    // load generated library
    BufferedReader reader2 = Files.newBufferedReader(generatedLibraryPath);
    List<String[]> generatedLibrary = reader2.lines()
        .parallel()
        .filter(l -> !l.isEmpty())
        .map(l -> tabPattern.split(l, -1)) // -1 to keep trailing empty strings
        .collect(Collectors.toList());
    reader.close();

    // compare results
    assertEquals(expectedLibrary.size(), generatedLibrary.size());
    for (int i = 0; i < expectedLibrary.size(); ++i) {
      String[] expected = expectedLibrary.get(i);
      String[] generated = generatedLibrary.get(i);
      assertEquals(expected.length, generated.length);
      for (int j = 0; j < expected.length; ++j) {
        if (i > 0 && (j == 0 || j == 1 || j == 8 || j == 9 || j == 15)) {
          assertEquals(Float.parseFloat(expected[j]), Float.parseFloat(generated[j]), 0.001);
        } else {
          assertEquals(expected[j], generated[j]);
        }
      }
    }
  }

  /**
   * With the settings the plexDIA step runs with, the light-only library prints what became of the precursors:
   * library_3 has two light ones, a medium and a heavy one to convert, and two mixing labels. The library DIA-NN is
   * given, with its [label] tokens, is the one written before the counts were added.
   */
  @Test
  public void theLightOnlyLibraryPrintsItsPrecursorCounts() throws Exception {
    Path libraryPath = Paths.get(Objects.requireNonNull(PlexDiaHelperTest.class.getResource("/library_3.tsv")).toURI()).toAbsolutePath();
    Path generatedLibraryPath = tmp.getRoot().toPath().resolve("library_2.tsv");

    TreeMap<Character, Float> lightLabels = new TreeMap<>();
    TreeMap<Character, Float> mediumLabels = new TreeMap<>();
    TreeMap<Character, Float> heavyLabels = new TreeMap<>();

    lightLabels.put('K', 0f);
    lightLabels.put('R', 0f);
    mediumLabels.put('K', 4.025107f);
    mediumLabels.put('R', 6.020129f);
    heavyLabels.put('K', 8.014199f);
    heavyLabels.put('R', 10.008269f);

    PlexDiaHelper plexDiaHelper = new PlexDiaHelper(11, lightLabels, mediumLabels, heavyLabels);
    ByteArrayOutputStream stdout = new ByteArrayOutputStream();
    PrintStream original = System.out;
    PlexDiaHelper.PrecursorCounts counts;
    try {
      System.setOut(new PrintStream(stdout, true, StandardCharsets.UTF_8.name()));
      counts = plexDiaHelper.generateNewLibrary(libraryPath, generatedLibraryPath, true, true, 2);
    } finally {
      System.setOut(original);
    }

    assertEquals(Arrays.asList(
        "Precursors read: 6",
        "Light precursors kept: 2",
        "Medium/heavy precursors converted to light: 2",
        "Medium/heavy precursors dropped, their light form already in the library: 0",
        "Unlabelled precursors dropped: 0",
        "Mixed-label precursors dropped: 2",
        "Precursors written: 4"), Arrays.asList(stdout.toString(StandardCharsets.UTF_8.name()).split("\\R")));
    assertEquals(4, counts.written);
    Path expectedLibraryPath = Paths.get(Objects.requireNonNull(PlexDiaHelperTest.class.getResource("/library_3_expected_light_only_2_label.tsv")).toURI());
    List<String[]> expectedLibrary = Files.readAllLines(expectedLibraryPath).stream()
        .filter(l -> !l.isEmpty())
        .map(l -> tabPattern.split(l, -1))
        .collect(Collectors.toList());
    List<String[]> generatedLibrary = Files.readAllLines(generatedLibraryPath).stream()
        .filter(l -> !l.isEmpty())
        .map(l -> tabPattern.split(l, -1))
        .collect(Collectors.toList());
    assertEquals(expectedLibrary.size(), generatedLibrary.size());
    for (int i = 0; i < expectedLibrary.size(); ++i) {
      String[] expected = expectedLibrary.get(i);
      String[] generated = generatedLibrary.get(i);
      assertEquals(expected.length, generated.length);
      for (int j = 0; j < expected.length; ++j) {
        if (i > 0 && (j == 0 || j == 1 || j == 8 || j == 9 || j == 15)) {
          assertEquals(Float.parseFloat(expected[j]), Float.parseFloat(generated[j]), 0.001);
        } else {
          assertEquals(expected[j], generated[j]);
        }
      }
    }
  }

  /** library_2: an unlabelled precursor dropped, and a heavy one whose light precursor is in the library. */
  @Test
  public void theCountsTellUnlabelledPrecursorsAndHeavyOnesWithALightOne() throws Exception {
    Path libraryPath = Paths.get(Objects.requireNonNull(PlexDiaHelperTest.class.getResource("/library_2.tsv")).toURI()).toAbsolutePath();

    TreeMap<Character, Float> lightLabels = new TreeMap<>();
    TreeMap<Character, Float> heavyLabels = new TreeMap<>();
    lightLabels.put('C', 618.36036f);
    heavyLabels.put('C', 624.36722f);

    PlexDiaHelper plexDiaHelper = new PlexDiaHelper(11, lightLabels, null, heavyLabels);
    PlexDiaHelper.PrecursorCounts counts = plexDiaHelper.generateNewLibrary(libraryPath, tmp.getRoot().toPath().resolve("library_2.tsv"), true, true, 2);

    assertEquals(4, counts.read);
    assertEquals(2, counts.light);
    assertEquals(0, counts.converted);
    assertEquals(1, counts.lightExists);
    assertEquals(1, counts.unlabelled);
    assertEquals(0, counts.mixed);
    assertEquals(2, counts.written);
  }

  /** A library with no precursor to write fails rather than giving DIA-NN an empty library. */
  @Test
  public void aLibraryLeftEmptyFails() throws Exception {
    Path library2 = Paths.get(Objects.requireNonNull(PlexDiaHelperTest.class.getResource("/library_2.tsv")).toURI());
    List<String> unlabelledOnly = Files.readAllLines(library2).stream()
        .filter(l -> l.startsWith("PrecursorMz") || l.contains("\tTYLPDFR\t"))
        .collect(Collectors.toList());
    Path libraryPath = tmp.getRoot().toPath().resolve("unlabelled.tsv");
    Files.write(libraryPath, unlabelledOnly);

    TreeMap<Character, Float> lightLabels = new TreeMap<>();
    TreeMap<Character, Float> heavyLabels = new TreeMap<>();
    lightLabels.put('C', 618.36036f);
    heavyLabels.put('C', 624.36722f);

    PlexDiaHelper plexDiaHelper = new PlexDiaHelper(11, lightLabels, null, heavyLabels);
    Path generatedLibraryPath = tmp.getRoot().toPath().resolve("library_2.tsv");
    assertThrows(IllegalStateException.class, () -> plexDiaHelper.generateNewLibrary(libraryPath, generatedLibraryPath, true, true, 2));
    assertFalse(Files.exists(generatedLibraryPath));
  }

  /**
   * A TSV library marks a terminal modification as FragSpecLib and FragCast write it, with 'n' before an N-terminal
   * modification and 'c' before a C-terminal one, one after a modification on the last residue too, or as an older
   * library marks it, with '_' or '.' at either terminus, or at the N terminus with no marker, as FragCast 0.6.0 and
   * older wrote it. The C-terminal modification is part of the precursor: the heavy PEPTIDEK with c(UniMod:2) has its
   * light form in the library, the one without it has not and is converted. The library DIA-NN is given writes the
   * C-terminal modification after the last residue, without a marker, and no capital of its UniMod among the
   * residues.
   */
  @Test
  public void theLightOnlyLibraryReadsEveryTerminalNotation() throws Exception {
    Map<String, Float> library = new LinkedHashMap<>();
    library.put("n(UniMod:888)PEPTIDEK(UniMod:888)c(UniMod:2)", 700.1f);
    library.put("n(UniMod:1302)PEPTIDEK(UniMod:1302)c(UniMod:2)", 708.1f);
    library.put("n(UniMod:1302)PEPTIDEK(UniMod:1302)", 708.6f);
    library.put("n(UniMod:1302)TESTM(UniMod:35)c(UniMod:2)", 500.1f);
    library.put("_(UniMod:1302)LEGACYK(UniMod:1302)_(UniMod:2)", 720.1f);
    library.put(".(UniMod:1302)SAMPLEK(UniMod:1302).(UniMod:2)", 650.1f);
    library.put("(UniMod:1302)TESTK(UniMod:1302)", 450.1f);
    Path libraryPath = tsvLibrary(library);
    Path generatedLibraryPath = tmp.getRoot().toPath().resolve("library_2.tsv");

    PlexDiaHelper.PrecursorCounts counts = mTraqHelper().generateNewLibrary(libraryPath, generatedLibraryPath, true, true, 2);

    assertEquals(7, counts.read);
    assertEquals(1, counts.light);
    assertEquals(5, counts.converted);
    assertEquals(1, counts.lightExists);
    assertEquals(0, counts.unlabelled);
    assertEquals(0, counts.mixed);
    assertEquals(6, counts.written);
    assertEquals(Arrays.asList(
        "LEGACYK\t[label]LEGACYK[label](UniMod:2)",
        "PEPTIDEK\t[label]PEPTIDEK[label]",
        "PEPTIDEK\t[label]PEPTIDEK[label](UniMod:2)",
        "SAMPLEK\t[label]SAMPLEK[label](UniMod:2)",
        "TESTK\t[label]TESTK[label]",
        "TESTM\t[label]TESTM(UniMod:35)(UniMod:2)"), writtenSequences(generatedLibraryPath));
  }

  /** In mode 1 a precursor's complement keeps its C-terminal modification, written as DIA-NN reads it, without a marker. */
  @Test
  public void theComplementKeepsTheCTerminalModification() throws Exception {
    Map<String, Float> library = new LinkedHashMap<>();
    library.put("n(UniMod:888)PEPTIDEK(UniMod:888)c(UniMod:2)", 700.1f);
    Path libraryPath = tsvLibrary(library);
    Path generatedLibraryPath = tmp.getRoot().toPath().resolve("library_plex.tsv");

    mTraqHelper().generateNewLibrary(libraryPath, generatedLibraryPath, false, true, 1);

    assertEquals(Arrays.asList(
        "PEPTIDEK\t[label]PEPTIDEK[label](UniMod:2)",
        "PEPTIDEK\t[label_H]PEPTIDEK[label_H](UniMod:2)"), writtenSequences(generatedLibraryPath));
  }

  /**
   * The library DIA-NN is given writes a mass that no UniMod id names at its site signed with 4 decimals, as the
   * library writes it now, whatever digits the library gives it: DIA-NN takes the token's text for the modification's
   * name. The heavy PEPTIDEMK as FragSpecLib 0.6.0 wrote it, with '_' and the unsigned [12.34567] and _[-12.34], is
   * the light one with [+12.3457] and c[-12.3400], whose light form is in the library; the heavy TESTMK is converted.
   */
  @Test
  public void theLibraryDiannIsGivenSignsEveryMassWithFourDecimals() throws Exception {
    Map<String, Float> library = new LinkedHashMap<>();
    library.put("n(UniMod:888)PEPTIDEM[+12.3457]K(UniMod:888)c[-12.3400]", 700.1f);
    library.put("_(UniMod:1302)PEPTIDEM[12.34567]K(UniMod:1302)_[-12.34]", 708.1f);
    library.put("_(UniMod:1302)TESTM[12.3457]K(UniMod:1302)", 450.1f);
    Path libraryPath = tsvLibrary(library);
    Path generatedLibraryPath = tmp.getRoot().toPath().resolve("library_2.tsv");

    PlexDiaHelper.PrecursorCounts counts = mTraqHelper().generateNewLibrary(libraryPath, generatedLibraryPath, true, true, 2);

    assertEquals(3, counts.read);
    assertEquals(1, counts.light);
    assertEquals(1, counts.converted);
    assertEquals(1, counts.lightExists);
    assertEquals(2, counts.written);
    assertEquals(Arrays.asList(
        "PEPTIDEMK\t[label]PEPTIDEM[+12.3457]K[label][-12.3400]",
        "TESTMK\t[label]TESTM[+12.3457]K[label]"), writtenSequences(generatedLibraryPath));
  }

  /**
   * A mass above 1024 Da is written as the library's token writes it, though a float there is too coarse for 4
   * decimals: C[+1234.5678], not the float's [+1234.5677], and C[+1503.7215], not [+1503.7216], on a residue as at
   * the C terminus, so that the name DIA-NN is told matches both. The heavy SAMCPLEK is converted.
   */
  @Test
  public void aMassAbove1024DaIsWrittenAsTheLibraryWritesIt() throws Exception {
    Map<String, Float> library = new LinkedHashMap<>();
    library.put("n(UniMod:888)PEPC[+1234.5678]TIDEK(UniMod:888)", 700.1f);
    library.put("n(UniMod:1302)SAMC[+1503.7215]PLEK(UniMod:1302)c[+1234.5678]", 708.1f);
    Path libraryPath = tsvLibrary(library);
    Path generatedLibraryPath = tmp.getRoot().toPath().resolve("library_2.tsv");

    PlexDiaHelper.PrecursorCounts counts = mTraqHelper().generateNewLibrary(libraryPath, generatedLibraryPath, true, true, 2);

    assertEquals(1, counts.converted);
    assertEquals(Arrays.asList(
        "PEPCTIDEK\t[label]PEPC[+1234.5678]TIDEK[label]",
        "SAMCPLEK\t[label]SAMC[+1503.7215]PLEK[label][+1234.5678]"), writtenSequences(generatedLibraryPath));
  }

  /** Without the labels replaced, a label of no UniMod id is written as its mass, signed with 4 decimals. */
  @Test
  public void aLabelOfNoUniModIdIsWrittenAsItsSignedMass() throws Exception {
    Path libraryPath = Paths.get(Objects.requireNonNull(PlexDiaHelperTest.class.getResource("/library_2.tsv")).toURI()).toAbsolutePath();
    Path generatedLibraryPath = tmp.getRoot().toPath().resolve("library_2_plex.tsv");
    TreeMap<Character, Float> lightLabels = new TreeMap<>();
    TreeMap<Character, Float> heavyLabels = new TreeMap<>();
    lightLabels.put('C', 618.36036f);
    heavyLabels.put('C', 624.36722f);

    new PlexDiaHelper(11, lightLabels, null, heavyLabels).generateNewLibrary(libraryPath, generatedLibraryPath, false, false, 1);

    List<String> sequences = writtenSequences(generatedLibraryPath);
    assertTrue(sequences.toString(), sequences.contains("KVCASGK\tKVC[+618.3604]ASGK"));
    assertTrue(sequences.toString(), sequences.contains("KVCASGK\tKVC[+624.3673]ASGK"));
    assertTrue(sequences.toString(), sequences.stream().noneMatch(s -> s.matches(".*\\[[0-9].*")));
  }

  /**
   * A precursor whose modified sequence has two modifications on one site is left out, with one warning for the
   * library, rather than failing the run: FragSpecLib's mass offset on a fixed modification, C[-43.0058](UniMod:4),
   * and FragCast 0.6.0's C-terminal modification after one on the last residue, with no marker, K(UniMod:121)(UniMod:2).
   * The other precursors are converted as in a library without them, and the library DIA-NN is given is the same.
   */
  @Test
  public void aSequenceWithTwoModificationsOnOneSiteIsLeftOutWithAWarning() throws Exception {
    String fixedAndOffset = "n(UniMod:1302)DDDIAALVVDNGSGM(UniMod:35)C[-43.0058](UniMod:4)K(UniMod:1302)";
    String cTermAfterResidue = "(UniMod:1302)LASTMDEK(UniMod:121)(UniMod:2)";
    Map<String, Float> library = new LinkedHashMap<>();
    library.put("n(UniMod:888)PEPTIDEK(UniMod:888)c(UniMod:2)", 700.1f);
    library.put(fixedAndOffset, 900.4f);
    library.put("n(UniMod:1302)PEPTIDEK(UniMod:1302)c(UniMod:2)", 708.1f);
    library.put("_(UniMod:1302)PEPTIDEK(UniMod:1302)", 708.6f);
    library.put(cTermAfterResidue, 600.3f);
    library.put(".(UniMod:1302)SAMPLEK(UniMod:1302).(UniMod:2)", 650.1f);
    library.put("(UniMod:1302)TESTK(UniMod:1302)", 450.1f);
    Map<String, Float> withoutThem = new LinkedHashMap<>(library);
    withoutThem.remove(fixedAndOffset);
    withoutThem.remove(cTermAfterResidue);

    Path expectedLibraryPath = tmp.getRoot().toPath().resolve("expected_library_2.tsv");
    PlexDiaHelper.PrecursorCounts expected = mTraqHelper().generateNewLibrary(tsvLibrary(withoutThem), expectedLibraryPath, true, true, 2);
    Path libraryPath = tsvLibrary(library);
    Path generatedLibraryPath = tmp.getRoot().toPath().resolve("library_2.tsv");
    List<String> stdout = new ArrayList<>();
    PlexDiaHelper.PrecursorCounts counts = withStdout(() -> mTraqHelper().generateNewLibrary(libraryPath, generatedLibraryPath, true, true, 2), stdout);

    assertEquals(Arrays.asList(
        "Warning: left out 2 modified sequences of " + libraryPath + " with two modifications on one site, which the plexDIA library "
            + "conversion cannot write, such as " + fixedAndOffset + ".",
        "Precursors read: 7",
        "Light precursors kept: 1",
        "Medium/heavy precursors converted to light: 3",
        "Medium/heavy precursors dropped, their light form already in the library: 1",
        "Unlabelled precursors dropped: 0",
        "Mixed-label precursors dropped: 0",
        "Precursors left out, with two modifications on one site: 2",
        "Precursors written: 4"), stdout);
    assertEquals(2, counts.leftOut);
    assertEquals(expected.read + 2, counts.read);
    assertEquals(expected.light, counts.light);
    assertEquals(expected.converted, counts.converted);
    assertEquals(expected.lightExists, counts.lightExists);
    assertEquals(expected.written, counts.written);
    assertEquals(Files.readAllLines(expectedLibraryPath), Files.readAllLines(generatedLibraryPath));
  }

  /** A library whose every precursor is left out fails, saying why. */
  @Test
  public void aLibraryOfLeftOutSequencesOnlyFails() throws Exception {
    Map<String, Float> library = new LinkedHashMap<>();
    library.put("n(UniMod:888)PEPC(UniMod:4)[+123.4567]TIDEK(UniMod:888)", 700.1f);
    Path libraryPath = tsvLibrary(library);
    Path generatedLibraryPath = tmp.getRoot().toPath().resolve("library_2.tsv");
    List<String> stdout = new ArrayList<>();

    IllegalStateException ex = assertThrows(IllegalStateException.class,
        () -> withStdout(() -> mTraqHelper().generateNewLibrary(libraryPath, generatedLibraryPath, true, true, 2), stdout));
    assertEquals("No precursors are left for the plexDIA library: each of the 1 precursors in " + libraryPath
        + " has two modifications on one site, which the plexDIA library conversion cannot write.", ex.getMessage());
    assertEquals("Warning: left out 1 modified sequence of " + libraryPath + " with two modifications on one site, which the plexDIA "
        + "library conversion cannot write: n(UniMod:888)PEPC(UniMod:4)[+123.4567]TIDEK(UniMod:888).", stdout.get(0));
    assertFalse(Files.exists(generatedLibraryPath));
  }

  /**
   * Two tokens in a row are two modifications on one site, whichever comes first and at any site; tokens split by a
   * residue or by the 'c', '_' or '.' before a C-terminal modification are not.
   */
  @Test
  public void twoTokensInARowAreTwoModificationsOnOneSite() {
    assertTrue(PlexDiaHelper.hasTwoModificationsOnOneSite("DDDIAALVVDNGSGM(UniMod:35)C[-43.0058](UniMod:4)K"));
    assertTrue(PlexDiaHelper.hasTwoModificationsOnOneSite("PEPC(UniMod:4)[+123.4567]TIDEK"));
    assertTrue(PlexDiaHelper.hasTwoModificationsOnOneSite("GMC[-43.0058](UniMod:4)[+200.0000]K"));
    assertTrue(PlexDiaHelper.hasTwoModificationsOnOneSite("LASTMDEK(UniMod:121)(UniMod:2)"));
    assertTrue(PlexDiaHelper.hasTwoModificationsOnOneSite("n(UniMod:1)[+123.4567]PEPTIDEK"));
    assertTrue(PlexDiaHelper.hasTwoModificationsOnOneSite("PEPTIDEKc(UniMod:2)[-12.3456]"));
    assertFalse(PlexDiaHelper.hasTwoModificationsOnOneSite("PEPTIDEK(UniMod:121)c(UniMod:2)"));
    assertFalse(PlexDiaHelper.hasTwoModificationsOnOneSite("n(UniMod:1)M(UniMod:35)PEPTIDEKc(UniMod:2)"));
    assertFalse(PlexDiaHelper.hasTwoModificationsOnOneSite("n[+123.4567]ANA[+200.0000]LYTEP[-23.4567]EPRc[-12.3456]"));
    assertFalse(PlexDiaHelper.hasTwoModificationsOnOneSite("PEPTIDEK(UniMod:121)_(UniMod:2)"));
    assertFalse(PlexDiaHelper.hasTwoModificationsOnOneSite("(UniMod:1)PEPTIDEK(UniMod:121)"));
    assertFalse(PlexDiaHelper.hasTwoModificationsOnOneSite(".(UniMod:1)PEPTIDEK.(UniMod:2)"));
    assertFalse(PlexDiaHelper.hasTwoModificationsOnOneSite("PEPTIDEK"));
  }

  /** A mass as a mass token writes it: signed with 4 decimals, and +0.0000 for one that rounds to zero, never -0.0000. */
  @Test
  public void aMassIsSignedWithFourDecimals() {
    assertEquals("+42.0106", PlexDiaHelper.signedMass(42.0106));
    assertEquals("+42.0106", PlexDiaHelper.signedMass(42.010565f));
    assertEquals("-0.9840", PlexDiaHelper.signedMass(-0.984));
    assertEquals("+114.0429", PlexDiaHelper.signedMass(114.042927));
    assertEquals("+16.0000", PlexDiaHelper.signedMass(16));
    assertEquals("+0.0000", PlexDiaHelper.signedMass(0));
    assertEquals("+0.0000", PlexDiaHelper.signedMass(-0.0));
    assertEquals("+0.0000", PlexDiaHelper.signedMass(-0.00004));
  }

  /** Runs {@code call}, adding what it prints to stdout to {@code lines}, line by line. */
  private static <T> T withStdout(Callable<T> call, List<String> lines) throws Exception {
    ByteArrayOutputStream stdout = new ByteArrayOutputStream();
    PrintStream original = System.out;
    try {
      System.setOut(new PrintStream(stdout, true, StandardCharsets.UTF_8.name()));
      return call.call();
    } finally {
      System.setOut(original);
      String text = stdout.toString(StandardCharsets.UTF_8.name());
      if (!text.isEmpty()) {
        lines.addAll(Arrays.asList(text.split("\\R")));
      }
    }
  }

  /** mTRAQ on the N terminus and K: light UniMod:888, heavy UniMod:1302. */
  private static PlexDiaHelper mTraqHelper() throws Exception {
    TreeMap<Character, Float> lightLabels = new TreeMap<>();
    TreeMap<Character, Float> heavyLabels = new TreeMap<>();
    lightLabels.put('n', 140.094963f);
    lightLabels.put('K', 140.094963f);
    heavyLabels.put('n', 148.109162f);
    heavyLabels.put('K', 148.109162f);
    return new PlexDiaHelper(11, lightLabels, null, heavyLabels);
  }

  /** A TSV library with two fragments of charge 2 precursors, their modified sequences and precursor m/z as given. */
  private Path tsvLibrary(Map<String, Float> precursors) throws Exception {
    List<String> lines = new ArrayList<>();
    lines.add("PrecursorMz\tProductMz\tAnnotation\tProteinId\tGeneName\tPeptideSequence\tModifiedPeptideSequence\tPrecursorCharge\t"
        + "LibraryIntensity\tNormalizedRetentionTime\tPrecursorIonMobility\tFragmentType\tFragmentCharge\tFragmentSeriesNumber\t"
        + "FragmentLossType\tAverageExperimentalRetentionTime");
    for (Map.Entry<String, Float> e : precursors.entrySet()) {
      String bare = e.getKey().replaceAll("\\([^)]*\\)|\\[[^]]*]|[._nc]", "");
      lines.add(e.getValue() + "\t288.2\ty1^1\tP1\tG1\t" + bare + "\t" + e.getKey() + "\t2\t10000\t20.5\t\ty\t1\t1\t\t1200");
      lines.add(e.getValue() + "\t400.2\tb2^1\tP1\tG1\t" + bare + "\t" + e.getKey() + "\t2\t5000\t20.5\t\tb\t1\t2\t\t1200");
    }
    Path libraryPath = tmp.getRoot().toPath().resolve("library.tsv");
    Files.write(libraryPath, lines);
    return libraryPath;
  }

  /** The distinct PeptideSequence and ModifiedPeptideSequence of a written library, sorted. */
  private static List<String> writtenSequences(Path library) throws Exception {
    List<String> lines = Files.readAllLines(library);
    assertTrue(lines.size() > 1);
    return lines.stream().skip(1)
        .filter(l -> !l.isEmpty())
        .map(l -> tabPattern.split(l, -1))
        .map(ss -> ss[5] + "\t" + ss[6])
        .distinct()
        .sorted()
        .collect(Collectors.toList());
  }
}