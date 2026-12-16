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

package org.nesvilab.fragpipe.cmd;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNull;

import java.io.IOException;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.List;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.InputLcmsFile;

/**
 * The pseudo-MS/MS files DIA-Umpire writes in place of a DIA input keep the input's Experiment and
 * Bioreplicate, so they stay in the input's group ("A_1", not "A_1_1") and are searched as DDA.
 */
public class CmdUmpireSeOutputsTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private Path wd;

  @Before
  public void makeWorkDir() throws IOException {
    wd = tmp.newFolder("wd").toPath();
  }

  @Test
  public void anExperimentWithABioreplicateStaysInItsGroup() {
    final InputLcmsFile input = input("run1.mzML", "A", 1);

    final List<InputLcmsFile> out = new CmdUmpireSe(true, wd).outputs(Arrays.asList(input), true, true, true);

    assertEquals(3, out.size());
    for (InputLcmsFile f : out) {
      assertEquals("A", f.getExperiment());
      assertEquals(Integer.valueOf(1), f.getReplicate());
      assertEquals("A_1", f.getGroup2());
    }
    assertReplaces(input, "run1", out);
  }

  @Test
  public void aBlankExperimentWithABioreplicateStaysInItsGroup() {
    final InputLcmsFile input = input("run2.mzML", "", 2);

    final List<InputLcmsFile> out = new CmdUmpireSe(true, wd).outputs(Arrays.asList(input), true, true, true);

    assertEquals(3, out.size());
    for (InputLcmsFile f : out) {
      assertEquals("", f.getExperiment());
      assertEquals(Integer.valueOf(2), f.getReplicate());
      assertEquals("exp_2", f.getGroup2());
    }
    assertReplaces(input, "run2", out);
  }

  @Test
  public void anExperimentWithoutABioreplicateStaysInItsGroup() {
    final InputLcmsFile input = input("run3.mzML", "A", null);

    final List<InputLcmsFile> out = new CmdUmpireSe(true, wd).outputs(Arrays.asList(input), true, true, true);

    assertEquals(3, out.size());
    for (InputLcmsFile f : out) {
      assertEquals("A", f.getExperiment());
      assertNull(f.getReplicate());
      assertEquals("A", f.getGroup2());
    }
    assertReplaces(input, "run3", out);
  }

  @Test
  public void eachInputIsReplacedInTurnWhenTheyAreConvertedTogether() {
    final InputLcmsFile a1 = input("run1.mzML", "A", 1);
    final InputLcmsFile blank2 = input("run2.mzML", "", 2);
    final InputLcmsFile a = input("run3.mzML", "A", null);

    final List<InputLcmsFile> out = new CmdUmpireSe(true, wd).outputs(Arrays.asList(a1, blank2, a), true, true, true);

    assertEquals(9, out.size());
    assertReplaces(a1, "run1", out.subList(0, 3));
    assertReplaces(blank2, "run2", out.subList(3, 6));
    assertReplaces(a, "run3", out.subList(6, 9));
  }

  /** Each replacement is the input's Q1, Q2 or Q3 file in the input's output folder, typed DDA, in the input's group. */
  private void assertReplaces(InputLcmsFile input, String baseName, List<InputLcmsFile> replacements) {
    final List<String> suffixes = Arrays.asList("_Q1.mzML", "_Q2.mzML", "_Q3.mzML");
    assertEquals(suffixes.size(), replacements.size());
    for (int i = 0; i < suffixes.size(); ++i) {
      final InputLcmsFile f = replacements.get(i);
      assertEquals(wd.resolve(input.getGroup2()).resolve(baseName + suffixes.get(i)), f.getPath());
      assertEquals("DDA", f.getDataType());
      assertEquals(input.getExperiment(), f.getExperiment());
      assertEquals(input.getReplicate(), f.getReplicate());
      assertEquals(input.getGroup2(), f.getGroup2());
    }
  }

  /**
   * A DIA input whose output folder is named after its group as it is with DIA-NN, FragSpecLib and
   * FragDIA off. The group otherwise depends on their panels, which this test does not create.
   */
  private InputLcmsFile input(String name, String experiment, Integer replicate) {
    return new InputLcmsFile(tmp.getRoot().toPath().resolve(name), experiment, replicate, "DIA") {
      @Override
      public String getGroup() {
        return getGroup2();
      }
    };
  }
}
