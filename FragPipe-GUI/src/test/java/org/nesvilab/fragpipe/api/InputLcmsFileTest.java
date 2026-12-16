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

package org.nesvilab.fragpipe.api;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import java.nio.file.FileSystems;
import java.nio.file.Path;
import org.junit.Test;

/**
 * The data type a loaded file gets when none is given: a timsTOF .d is DIA, and other files are
 * DDA, unless the path says otherwise. A type FragPipe chose says how, and a given one does not.
 */
public class InputLcmsFileTest {

  // an absolute path, so the guess sees no folder outside the test's own names
  private static Path path(String... names) {
    Path p = FileSystems.getDefault().getRootDirectories().iterator().next();
    for (String name : names) {
      p = p.resolve(name);
    }
    return p;
  }

  private static String guessed(String... names) {
    return new InputLcmsFile(path(names), null, null, null).getDataType();
  }

  @Test
  public void aDotDIsDia() {
    assertEquals("DIA", guessed("data", "run1.d"));
  }

  @Test
  public void aDotDNamedDdaIsDda() {
    assertEquals("DDA", guessed("data", "run1_DDA.d"));
    assertEquals("DDA", guessed("data", "ddaPASEF_run1.d"));
  }

  @Test
  public void aDotDInAFolderNamedDdaIsDda() {
    assertEquals("DDA", guessed("ddaPASEF", "run1.d"));
  }

  @Test
  public void aDotDNamedWwaIsDdaPlus() {
    assertEquals("DDA+", guessed("data", "run1_WWA.d"));
  }

  @Test
  public void otherFilesAreDda() {
    assertEquals("DDA", guessed("data", "run1.mzML"));
    assertEquals("DDA", guessed("data", "run1.raw"));
  }

  @Test
  public void otherFilesNamedDiaAreDia() {
    assertEquals("DIA", guessed("data", "run1_DIA.mzML"));
  }

  @Test
  public void aGivenDataTypeIsKept() {
    assertEquals("DDA", new InputLcmsFile(path("data", "run1.d"), null, null, "DDA").getDataType());
    assertEquals("GPF-DIA", new InputLcmsFile(path("data", "run1.d"), null, null, "GPF-DIA").getDataType());
  }

  @Test
  public void aGuessedDataTypeSaysItCameFromTheFileName() {
    InputLcmsFile f = new InputLcmsFile(path("data", "run1.d"), null, null, null);
    assertEquals(InputLcmsFile.FROM_FILE_NAME, f.getDataTypeSource());
    assertTrue(f.isDataTypeChosen());
  }

  @Test
  public void aGivenDataTypeHasNoSource() {
    InputLcmsFile f = new InputLcmsFile(path("data", "run1.d"), null, null, "DDA");
    assertNull(f.getDataTypeSource());
    assertFalse(f.isDataTypeChosen());
  }

  @Test
  public void aDetectedDataTypeOverridesTheFileNameAndSaysWhy() {
    InputLcmsFile f = new InputLcmsFile(path("data", "run1_DDA.d"), "exp", 2, null)
        .withDetected(new DataTypeDetector.Result("DIA", "diaPASEF frames (MsMsType 9)"));
    assertEquals("DIA", f.getDataType());
    assertEquals("Detected: diaPASEF frames (MsMsType 9)", f.getDataTypeSource());
    assertEquals("exp", f.getExperiment());
    assertEquals(Integer.valueOf(2), f.getReplicate());
  }

  @Test
  public void undecidedContentsLeaveTheFileNameRule() {
    InputLcmsFile f = new InputLcmsFile(path("data", "run1_DDA.d"), null, null, null)
        .withDetected(new DataTypeDetector.Result(null, DataTypeDetector.STOPPED));
    assertEquals("DDA", f.getDataType());
    assertEquals("From file name: detection stopped", f.getDataTypeSource());
  }

  @Test
  public void anotherGroupKeepsTheDataTypeAndItsSource() {
    InputLcmsFile f = new InputLcmsFile(path("data", "run1.mzML"), "exp", null, null)
        .withDetected(new DataTypeDetector.Result("DDA+", "wide windows"));
    InputLcmsFile moved = f.withGroup("other", 3);
    assertEquals("other", moved.getExperiment());
    assertEquals(Integer.valueOf(3), moved.getReplicate());
    assertEquals("DDA+", moved.getDataType());
    assertEquals(f.getDataTypeSource(), moved.getDataTypeSource());
    assertEquals(f.getDataTypeSource(), new InputLcmsFile(f).getDataTypeSource());
  }

  @Test
  public void theSourceIsNotPartOfEquality() {
    InputLcmsFile guessed = new InputLcmsFile(path("data", "run1.d"), "exp", null, null);
    InputLcmsFile given = new InputLcmsFile(path("data", "run1.d"), "exp", null, "DIA");
    assertEquals(guessed, given);
    assertEquals(guessed.hashCode(), given.hashCode());
  }
}
