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

package org.nesvilab.fragpipe;

import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import java.nio.file.Paths;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import org.junit.Test;
import org.nesvilab.fragpipe.api.InputLcmsFile;

/**
 * MSFragger removes open search artifacts with the Crystal-C algorithm in an open search that is not a
 * mass-offset search, on DDA data, and the run cites Crystal-C then
 * ({@link FragpipeRun#removesOpenSearchArtifacts}).
 */
public class FragpipeRunCrystalcCitationTest {

  private static List<InputLcmsFile> files(String name, String dataType) {
    return Collections.singletonList(new InputLcmsFile(Paths.get(name), "exp", null, dataType));
  }

  @Test
  public void openSearchOnDda() {
    assertTrue(FragpipeRun.removesOpenSearchArtifacts(true, false, files("a.mzML", "DDA"), false));
    assertTrue(FragpipeRun.removesOpenSearchArtifacts(true, false, files("a.d", "DDA"), false));
  }

  @Test
  public void notInAClosedOrMassOffsetSearch() {
    assertFalse(FragpipeRun.removesOpenSearchArtifacts(false, false, files("a.mzML", "DDA"), false));
    assertFalse(FragpipeRun.removesOpenSearchArtifacts(true, true, files("a.mzML", "DDA"), false));
    assertFalse(FragpipeRun.removesOpenSearchArtifacts(false, true, files("a.mzML", "DDA"), false));
  }

  @Test
  public void notOnDiaOrDdaPlusData() {
    for (String dataType : Arrays.asList("DIA", "GPF-DIA", "DIA-Lib", "DIA-Quant", "DDA+")) {
      assertFalse(dataType, FragpipeRun.removesOpenSearchArtifacts(true, false, files("a.mzML", dataType), false));
    }
  }

  /** DIA-Umpire turns a DIA file into DDA data for MSFragger, but only when it runs. */
  @Test
  public void onDiaUmpireOutput() {
    assertTrue(FragpipeRun.removesOpenSearchArtifacts(true, false, files("a.mzML", "DIA"), true));
    assertFalse(FragpipeRun.removesOpenSearchArtifacts(true, false, files("a.mzML", "DDA+"), true));
  }

  /** diaTracer turns every .d typed DIA, GPF-DIA or DIA-Lib into DDA data for MSFragger. */
  @Test
  public void onDiaTracerOutput() {
    assertTrue(FragpipeRun.removesOpenSearchArtifacts(true, false, files("a.d", "DIA"), false));
    assertFalse(FragpipeRun.removesOpenSearchArtifacts(true, false, files("a.d", "DIA-Quant"), false));
  }

  @Test
  public void oneDdaFileAmongOthersIsEnough() {
    List<InputLcmsFile> mixed = Arrays.asList(new InputLcmsFile(Paths.get("a.mzML"), "exp", null, "DIA-Quant"),
        new InputLcmsFile(Paths.get("b.mzML"), "exp", null, "DDA"));
    assertTrue(FragpipeRun.removesOpenSearchArtifacts(true, false, mixed, false));
  }

  @Test
  public void notWithoutInputFiles() {
    assertFalse(FragpipeRun.removesOpenSearchArtifacts(true, false, Collections.emptyList(), false));
  }
}
