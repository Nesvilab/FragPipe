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

import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.util.Arrays;
import java.util.List;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.InputLcmsFile;

/**
 * The input files decide whether diaTracer runs: it converts every .d typed DIA, GPF-DIA or DIA-Lib
 * that has no output from an earlier run next to it. The run stops on inputs that cannot be searched
 * with diaTracer output, and when diaTracer is needed but not available.
 */
public class CmdDiaTracerInputsTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void aDotDTypedDiaIsConvertedWhateverTheCommandWasCreatedWith() throws IOException {
    final InputLcmsFile dotD = input(tmp.newFolder("run1.d").getName(), "DIA");
    final CmdDiaTracer cmd = checked(false, dotD, input("dda.mzML", "DDA"));

    assertTrue(cmd.isRun());
    assertNull(cmd.inputProblem(Arrays.asList(dotD, input("dda.mzML", "DDA"))));
  }

  @Test
  public void diaInputNotInDotDFormatCannotBeSearchedWithDiaTracerOutput() throws IOException {
    final List<InputLcmsFile> inputs = Arrays.asList(input(tmp.newFolder("run1.d").getName(), "DIA"), input("run2.mzML", "GPF-DIA"));
    final CmdDiaTracer cmd = checked(true, inputs.toArray(new InputLcmsFile[0]));

    final String problem = cmd.inputProblem(inputs);
    assertNotNull(problem);
    assertTrue(problem, problem.contains("run2.mzML"));
  }

  @Test
  public void reusedOutputAlsoCannotBeSearchedWithDiaInputNotInDotDFormat() throws IOException {
    tmp.newFolder("run1.d");
    Files.write(tmp.getRoot().toPath().resolve("run1_diatracer.mzML"), "<mzML/>".getBytes(StandardCharsets.UTF_8));
    final List<InputLcmsFile> inputs = Arrays.asList(input("run1.d", "DIA"), input("run2.mzML", "DIA"));
    final CmdDiaTracer cmd = checked(true, inputs.toArray(new InputLcmsFile[0]));

    assertFalse(cmd.isRun());
    assertNotNull(cmd.inputProblem(inputs));
  }

  @Test
  public void diaInputWithoutADotDIsLeftToMsfraggerDia() {
    final List<InputLcmsFile> inputs = Arrays.asList(input("run1.mzML", "DIA"), input("run2.mzML", "DIA-Lib"));
    final CmdDiaTracer cmd = checked(true, inputs.toArray(new InputLcmsFile[0]));

    assertFalse(cmd.isRun());
    assertNull(cmd.inputProblem(inputs));
  }

  @Test
  public void anUpperCaseDotDTypedDiaStopsTheRunWithAdviceToRenameIt() throws IOException {
    final List<InputLcmsFile> inputs = Arrays.asList(input(tmp.newFolder("run1.D").getName(), "DIA"));
    final CmdDiaTracer cmd = checked(true, inputs.toArray(new InputLcmsFile[0]));

    final String problem = cmd.inputProblem(inputs);
    assertNotNull(problem);
    assertTrue(problem, problem.contains("run1.D") && problem.contains("lower-case .d"));
  }

  @Test
  public void anUpperCaseDotDTypedDdaIsLeftAlone() throws IOException {
    final List<InputLcmsFile> inputs = Arrays.asList(input(tmp.newFolder("run1.D").getName(), "DDA"));
    final CmdDiaTracer cmd = checked(true, inputs.toArray(new InputLcmsFile[0]));

    assertFalse(cmd.isRun());
    assertNull(cmd.inputProblem(inputs));
  }

  @Test
  public void theUnavailableMessageSaysWhyAndHowToGoOn() {
    final String unsupported = CmdDiaTracer.unavailableMessage(true);
    assertTrue(unsupported, unsupported.contains("Windows and Linux only") && unsupported.contains("Change their data type or remove them"));
    final String invalid = CmdDiaTracer.unavailableMessage(false);
    assertTrue(invalid, invalid.contains("Config") && invalid.contains("change their data type or remove them"));
  }

  // what FragpipeRun does before checking the inputs
  private CmdDiaTracer checked(boolean isRun, InputLcmsFile... inputs) {
    final CmdDiaTracer cmd = new CmdDiaTracer(isRun, tmp.getRoot().toPath());
    cmd.setRun(!cmd.reuseExistingOutput(Arrays.asList(inputs)).isEmpty());
    return cmd;
  }

  private InputLcmsFile input(String name, String dataType) {
    return new InputLcmsFile(tmp.getRoot().toPath().resolve(name), "exp", null, dataType);
  }
}
