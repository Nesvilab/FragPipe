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

package org.nesvilab.fragpipe.tools.diatracer;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.Arrays;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.InputLcmsFile;

/**
 * Where diaTracer output sits, which inputs diaTracer converts, and when output from an earlier run
 * is there to be reused.
 */
public class DiaTracerOutputTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void theOutputSitsNextToTheDotDAndIsNamedAfterIt() {
    assertEquals(Paths.get("data", "run1_diatracer.mzML"), DiaTracerOutput.of(Paths.get("data", "run1.d")));
  }

  @Test
  public void aDotInAFolderNameIsLeftAlone() {
    assertEquals(Paths.get("my.data", "run1_diatracer.mzML"), DiaTracerOutput.of(Paths.get("my.data", "run1.d")));
  }

  @Test(expected = IllegalArgumentException.class)
  public void onlyADotDHasOutput() {
    DiaTracerOutput.of(Paths.get("data", "run1.mzML"));
  }

  @Test
  public void diaTracerOutputIsToldByItsName() {
    assertTrue(DiaTracerOutput.isOutput(Paths.get("data", "run1_diatracer.mzML")));
    assertTrue(DiaTracerOutput.isOutput(Paths.get("data", "run1_DiaTracer.MZML")));
    assertFalse(DiaTracerOutput.isOutput(Paths.get("data", "run1.mzML")));
    assertFalse(DiaTracerOutput.isOutput(Paths.get("data", "run1_diatracer.mgf")));
    assertFalse(DiaTracerOutput.isOutput(Paths.get("data", "run1_uncalibrated.mzML")));
  }

  @Test
  public void diaTracerConvertsDiaDotDOfTheTypesItHandles() {
    assertTrue(DiaTracerOutput.isConverted(file("run1.d", "DIA")));
    assertTrue(DiaTracerOutput.isConverted(file("run1.d", "GPF-DIA")));
    assertTrue(DiaTracerOutput.isConverted(file("run1.d", "DIA-Lib")));
  }

  @Test
  public void diaTracerLeavesOtherInputsAlone() {
    assertFalse(DiaTracerOutput.isConverted(file("run1.d", "DDA")));
    assertFalse(DiaTracerOutput.isConverted(file("run1.d", "DDA+")));
    assertFalse(DiaTracerOutput.isConverted(file("run1.d", "DIA-Quant")));
    assertFalse(DiaTracerOutput.isConverted(file("run1.mzML", "DIA")));
  }

  // diaTracer names its output by replacing ".d" in the path, so it cannot convert a .D folder.
  @Test
  public void anUpperCaseDotDIsNotConvertedButToldApart() {
    assertFalse(DiaTracerOutput.isConverted(file("run1.D", "DIA")));
    assertTrue(DiaTracerOutput.isUpperCaseDotD(file("run1.D", "DIA")));
    assertTrue(DiaTracerOutput.isUpperCaseDotD(file("run1.D", "GPF-DIA")));
    assertTrue(DiaTracerOutput.isUpperCaseDotD(file("run1.D", "DIA-Lib")));
  }

  @Test
  public void onlyAnUpperCaseDotDTypedForDiaTracerIsToldApart() {
    assertFalse(DiaTracerOutput.isUpperCaseDotD(file("run1.d", "DIA")));
    assertFalse(DiaTracerOutput.isUpperCaseDotD(file("run1.D", "DDA")));
    assertFalse(DiaTracerOutput.isUpperCaseDotD(file("run1.D", "DIA-Quant")));
    assertFalse(DiaTracerOutput.isUpperCaseDotD(file("run1.mzML", "DIA")));
  }

  @Test
  public void convertedKeepsTheInputsDiaTracerConvertsInTheirOrder() {
    final InputLcmsFile first = file("run1.d", "GPF-DIA");
    final InputLcmsFile second = file("run2.d", "DIA");

    assertEquals(Arrays.asList(first, second), DiaTracerOutput.converted(Arrays.asList(
        first, file("run3.mzML", "DIA"), file("run4.d", "DDA"), second, file("run5.D", "DIA"))));
  }

  @Test
  public void aMissingDataTypeIsNotConverted() {
    assertFalse(DiaTracerOutput.isConvertedDataType(null));
  }

  @Test
  public void nonEmptyOutputNextToTheDotDExists() throws IOException {
    final Path dotD = tmp.newFolder("run1.d").toPath();
    Files.write(dotD.resolveSibling("run1_diatracer.mzML"), "<mzML/>".getBytes(StandardCharsets.UTF_8));

    assertTrue(DiaTracerOutput.exists(new InputLcmsFile(dotD, "exp", null, "DIA")));
  }

  @Test
  public void emptyOutputDoesNotExist() throws IOException {
    final Path dotD = tmp.newFolder("run1.d").toPath();
    Files.createFile(dotD.resolveSibling("run1_diatracer.mzML"));

    assertFalse(DiaTracerOutput.exists(new InputLcmsFile(dotD, "exp", null, "DIA")));
  }

  @Test
  public void missingOutputDoesNotExist() throws IOException {
    final Path dotD = tmp.newFolder("run1.d").toPath();

    assertFalse(DiaTracerOutput.exists(new InputLcmsFile(dotD, "exp", null, "DIA")));
  }

  @Test
  public void aFolderNamedLikeTheOutputIsNotOutput() throws IOException {
    final Path dotD = tmp.newFolder("run1.d").toPath();
    tmp.newFolder("run1_diatracer.mzML");

    assertFalse(DiaTracerOutput.exists(new InputLcmsFile(dotD, "exp", null, "DIA")));
  }

  @Test
  public void anInputDiaTracerDoesNotConvertHasNoOutput() throws IOException {
    final Path dotD = tmp.newFolder("run1.d").toPath();
    Files.write(dotD.resolveSibling("run1_diatracer.mzML"), "<mzML/>".getBytes(StandardCharsets.UTF_8));

    assertFalse(DiaTracerOutput.exists(new InputLcmsFile(dotD, "exp", null, "DDA")));
  }

  private static InputLcmsFile file(String name, String dataType) {
    return new InputLcmsFile(Paths.get("data", name), "exp", null, dataType);
  }
}
