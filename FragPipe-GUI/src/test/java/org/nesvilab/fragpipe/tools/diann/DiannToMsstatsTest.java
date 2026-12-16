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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import java.io.BufferedReader;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.stream.Collectors;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;

public class DiannToMsstatsTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void test() throws Exception {
    Path diannPath = Paths.get(Objects.requireNonNull(PlexDiaHelperTest.class.getResource("/report.tsv")).toURI()).toAbsolutePath();
    if (!Files.exists(diannPath) || !Files.isRegularFile(diannPath) || !Files.isReadable(diannPath)) {
      throw new IllegalStateException("Test DIA-NN file not found: " + diannPath);
    }

    Map<String, String[]> t = new HashMap<>();
    t.put("run1", new String[]{"a", "1"});
    t.put("run2", new String[]{"b", "2"});

    new DiannToMsstats(diannPath.toAbsolutePath().normalize().toString(), diannPath.getParent().toString(), diannPath.getParent().resolve("psm.tsv").toString(), 0.01f, 0.01f, 0.01f, 0.01f, t);

    BufferedReader brExpected = new BufferedReader(Files.newBufferedReader(diannPath.getParent().resolve("msstats_expected.csv")));
    BufferedReader brActual = new BufferedReader(Files.newBufferedReader(diannPath.getParent().resolve("msstats.csv")));
    String lineExpected;
    String lineActual;
    while ((lineExpected = brExpected.readLine()) != null && (lineActual = brActual.readLine()) != null) {
      String[] a = lineExpected.split(",");
      String[] b = lineActual.split(",");
      assertEquals(a.length, b.length);

      for (int i = 0; i < a.length; ++i) {
        if (i == 11 && !a[i].equalsIgnoreCase("intensity") && !b[i].equalsIgnoreCase("intensity")) {
          assertEquals(Float.parseFloat(a[i]), Float.parseFloat(b[i]), 0.1f);
        } else {
          assertEquals(a[i], b[i]);
        }
      }
    }

    assertNull(brExpected.readLine());
    assertNull(brActual.readLine());

    brActual.close();
    brExpected.close();
  }

  /**
   * A precursor that passes the filters but whose peptide psm.tsv does not have is left out, and
   * the report is read on: the precursors after it are still written, to both files.
   */
  @Test
  public void aPeptideMissingFromThePsmTsvIsSkippedAndTheRestWritten() throws Exception {
    final Path resources = Paths.get(Objects.requireNonNull(
        DiannToMsstatsTest.class.getResource("/report.tsv")).toURI()).getParent();
    final Path dir = tmp.newFolder("dia-quant-output").toPath();
    // AAAAAAALQAK, run2's precursor and the second of the three that pass, between run1's two
    final List<String> psm = Files.readAllLines(resources.resolve("psm.tsv")).stream()
        .filter(l -> !l.contains("\tAAAAAAALQAK\t")).collect(Collectors.toList());
    assertEquals(5, psm.size());
    Files.write(dir.resolve("psm.tsv"), psm);

    final Map<String, String[]> runs = new HashMap<>();
    runs.put("run1", new String[]{"a", "1"});
    runs.put("run2", new String[]{"b", "2"});
    new DiannToMsstats(resources.resolve("report.tsv").toString(), dir.toString(),
        dir.resolve("psm.tsv").toString(), 0.01f, 0.01f, 0.01f, 0.01f, runs);

    final List<String> expected = Files.readAllLines(resources.resolve("msstats_expected.csv"))
        .stream().filter(l -> !l.startsWith("P36578,")).collect(Collectors.toList());
    assertEquals(21, expected.size());
    assertTrue("run1's precursor after the one left out", expected.get(20).startsWith("O15042,"));
    for (String name : new String[]{"msstats.csv", "msstats_ptm.csv"}) {
      final List<String> actual = Files.readAllLines(dir.resolve(name));
      assertEquals(name, expected.size(), actual.size());
      for (int i = 0; i < expected.size(); ++i) {
        final String[] a = expected.get(i).split(",");
        final String[] b = actual.get(i).split(",");
        assertEquals(name + " line " + i, a.length, b.length);
        for (int j = 0; j < a.length; ++j) {
          if (i > 0 && j == 11) {
            assertEquals(Float.parseFloat(a[j]), Float.parseFloat(b[j]), 0.1f);
          } else {
            assertEquals(name + " line " + i, a[j], b[j]);
          }
        }
      }
    }
  }
}
