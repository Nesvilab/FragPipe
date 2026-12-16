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
import static org.junit.Assert.assertSame;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.List;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.InputLcmsFile;

/**
 * The _diatracer.mzML that takes the place of a .d, new or from an earlier run, keeps the input's
 * Experiment and Bioreplicate, so it stays in the input's group ("A_1", not "A_1_1") and is searched
 * as DDA. Building it does not ask for the input's group, so no DIA tool's panel is needed, and an
 * input that gives its group, as it does in a run, still has its replacement in that group.
 */
public class CmdDiaTracerOutputsTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private Path wd;
  private InputLcmsFile a1;
  private InputLcmsFile blank2;
  private InputLcmsFile a;
  private InputLcmsFile dda;
  private List<InputLcmsFile> inputs;

  @Before
  public void makeInputs() throws IOException {
    wd = tmp.newFolder("wd").toPath();
    a1 = new InputLcmsFile(tmp.newFolder("run1.d").toPath(), "A", 1, "DIA");
    blank2 = new InputLcmsFile(tmp.newFolder("run2.d").toPath(), "", 2, "DIA");
    a = new InputLcmsFile(tmp.newFolder("run3.d").toPath(), "A", null, "DIA");
    dda = new InputLcmsFile(tmp.newFile("dda.mzML").toPath(), "A", 1, "DDA");
    inputs = Arrays.asList(a1, blank2, a, dda);
  }

  @Test
  public void whenDiaTracerRunsEachReplacementStaysInItsInputsGroup() {
    final CmdDiaTracer cmd = new CmdDiaTracer(true, wd);
    cmd.reuseExistingOutput(inputs);

    assertReplacements(inputs, cmd.outputs(inputs));
  }

  @Test
  public void whenEarlierOutputIsReusedEachReplacementStaysInItsInputsGroup() throws IOException {
    for (String name : Arrays.asList("run1", "run2", "run3")) {
      Files.write(output(name), "<mzML/>".getBytes(StandardCharsets.UTF_8));
    }
    final CmdDiaTracer cmd = new CmdDiaTracer(false, wd);
    cmd.reuseExistingOutput(inputs);

    assertReplacements(inputs, cmd.outputs(inputs));
  }

  /**
   * In a run, an input's group is its folder name, "A_1" or "exp_2", when DIA-NN, FragSpecLib and
   * FragDIA are off. A replacement built from that name instead of the input's Experiment would be put
   * in "A_1_1" and "exp_2_2".
   */
  @Test
  public void aReplacementIsNotBuiltFromTheGroupItsInputGives() {
    final List<InputLcmsFile> grouped = Arrays.asList(givingItsGroup(a1), givingItsGroup(blank2), givingItsGroup(a), dda);
    final CmdDiaTracer cmd = new CmdDiaTracer(true, wd);
    cmd.reuseExistingOutput(grouped);

    assertReplacements(grouped, cmd.outputs(grouped));
  }

  /** {@code in} is the inputs a1, blank2, a and dda, in that order, or inputs like them. */
  private void assertReplacements(List<InputLcmsFile> in, List<InputLcmsFile> out) {
    assertEquals(4, out.size());

    assertReplaces(in.get(0), "run1", out.get(0));
    assertEquals("A", out.get(0).getExperiment());
    assertEquals(Integer.valueOf(1), out.get(0).getReplicate());
    assertEquals("A_1", out.get(0).getGroup2());

    assertReplaces(in.get(1), "run2", out.get(1));
    assertEquals("", out.get(1).getExperiment());
    assertEquals(Integer.valueOf(2), out.get(1).getReplicate());
    assertEquals("exp_2", out.get(1).getGroup2());

    assertReplaces(in.get(2), "run3", out.get(2));
    assertEquals("A", out.get(2).getExperiment());
    assertNull(out.get(2).getReplicate());
    assertEquals("A", out.get(2).getGroup2());

    assertSame(in.get(3), out.get(3));
  }

  /** The replacement is the input's _diatracer.mzML next to the .d, typed DDA, in the input's group. */
  private void assertReplaces(InputLcmsFile input, String baseName, InputLcmsFile replacement) {
    assertEquals(output(baseName), replacement.getPath());
    assertEquals("DDA", replacement.getDataType());
    assertEquals(input.getExperiment(), replacement.getExperiment());
    assertEquals(input.getReplicate(), replacement.getReplicate());
    assertEquals(input.getGroup2(), replacement.getGroup2());
  }

  /**
   * The input, giving as its group its folder name, as it does in a run with DIA-NN, FragSpecLib and
   * FragDIA off. Its group otherwise depends on their panels, which this test does not create.
   */
  private static InputLcmsFile givingItsGroup(InputLcmsFile input) {
    return new InputLcmsFile(input.getPath(), input.getExperiment(), input.getReplicate(), input.getDataType()) {
      @Override
      public String getGroup() {
        return getGroup2();
      }
    };
  }

  private Path output(String name) {
    return tmp.getRoot().toPath().toAbsolutePath().normalize().resolve(name + "_diatracer.mzML");
  }
}
