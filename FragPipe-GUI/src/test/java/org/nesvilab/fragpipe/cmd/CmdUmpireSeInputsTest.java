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
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.InputLcmsFile;

/**
 * DIA-Umpire converts the files typed DIA, GPF-DIA or DIA-Lib that are not timsTOF .d, and leaves
 * the .d to diaTracer, so a workflow with DIA-Umpire on takes diaPASEF data too.
 */
public class CmdUmpireSeInputsTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void rawAndMzmlTypedDiaGpfDiaOrDiaLibAreConverted() {
    for (String dataType : Arrays.asList("DIA", "GPF-DIA", "DIA-Lib")) {
      assertTrue(dataType, CmdUmpireSe.isConverted(input("run1.raw", dataType)));
      assertTrue(dataType, CmdUmpireSe.isConverted(input("run1.mzML", dataType)));
    }
  }

  @Test
  public void aDotDIsLeftToDiaTracer() {
    for (String dataType : Arrays.asList("DIA", "GPF-DIA", "DIA-Lib")) {
      assertFalse(dataType, CmdUmpireSe.isConverted(input("run1.d", dataType)));
      assertFalse(dataType, CmdUmpireSe.isConverted(input("run1.D", dataType)));
    }
  }

  @Test
  public void ddaDdaPlusAndDiaQuantAreNotConverted() {
    for (String dataType : Arrays.asList("DDA", "DDA+", "DIA-Quant")) {
      assertFalse(dataType, CmdUmpireSe.isConverted(input("run1.raw", dataType)));
    }
  }

  @Test
  public void nothingToConvertWhenEveryDiaFileIsADotD() {
    final List<InputLcmsFile> inputs = Arrays.asList(input("run1.d", "DIA"), input("run2.d", "DIA-Lib"), input("dda.raw", "DDA"));
    assertTrue(CmdUmpireSe.converted(inputs).isEmpty());
  }

  @Test
  public void onlyTheFilesOtherThanADotDAreConvertedInAMixedRun() {
    final InputLcmsFile raw = input("run1.raw", "DIA");
    final List<InputLcmsFile> inputs = Arrays.asList(raw, input("run2.d", "DIA"), input("dda.mzML", "DDA"));
    assertEquals(Collections.singletonList(raw), CmdUmpireSe.converted(inputs));
  }

  private InputLcmsFile input(String name, String dataType) {
    return new InputLcmsFile(tmp.getRoot().toPath().resolve(name), "exp", null, dataType);
  }
}
