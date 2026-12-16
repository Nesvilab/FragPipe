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

package org.nesvilab.fragpipe.tabs;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertSame;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.List;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.DataTypeDetector;
import org.nesvilab.fragpipe.api.DataTypeDetector.Result;
import org.nesvilab.fragpipe.api.InputLcmsFile;

/**
 * Files added in the GUI get the data type their contents decide, unless one was given; with the Detect data types box
 * unchecked, and in a headless run, the file-name rule.
 */
public class TabWorkflowDataTypeTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void aChosenDataTypeComesFromTheContentsAndAGivenOneIsKept() throws IOException {
    final Path namedDia = tmp.newFile("DIA_run.mgf").toPath(); // its name says DIA; an MGF file holds DDA spectra
    final Path given = tmp.newFile("run2.mgf").toPath();
    final TabWorkflow.AddedFiles added = TabWorkflow.detectDataTypes(Arrays.asList(
        new InputLcmsFile(namedDia, "", null, null), new InputLcmsFile(given, "", null, "DIA-Quant")), true, 4, null);
    final List<InputLcmsFile> out = added.files;
    assertEquals("DDA", out.get(0).getDataType());
    assertTrue(out.get(0).getDataTypeSource(), out.get(0).getDataTypeSource().startsWith("Detected: "));
    assertEquals("DIA-Quant", out.get(1).getDataType());
    assertNull(out.get(1).getDataTypeSource());
    assertEquals("only the file whose type FragPipe chose is counted", "Data type of the file last added: 1 from contents (1 DDA)."
        + " Point at a Data type cell to see how it was chosen.", added.summary);
  }

  @Test
  public void noSummaryWhenEveryTypeIsGiven() throws IOException {
    final List<InputLcmsFile> files = Arrays.asList(new InputLcmsFile(tmp.newFile("run.mgf").toPath(), "", null, "DDA"));
    final TabWorkflow.AddedFiles added = TabWorkflow.detectDataTypes(files, true, 4, null);
    assertSame(files, added.files);
    assertNull(added.summary);
  }

  @Test
  public void uncheckedKeepsTheFileNameRuleAndShowsNoSummary() throws IOException {
    final List<InputLcmsFile> files = Arrays.asList(new InputLcmsFile(tmp.newFile("DIA_run.mgf").toPath(), "", null, null));
    final TabWorkflow.AddedFiles added = TabWorkflow.detectDataTypes(files, false, 4, null);
    assertSame(files, added.files);
    assertNull(added.summary);
    assertEquals("DIA", files.get(0).getDataType());
    assertEquals(InputLcmsFile.FROM_FILE_NAME, files.get(0).getDataTypeSource());
  }

  @Test
  public void headlessKeepsTheFileNameRule() throws IOException {
    final List<InputLcmsFile> files = Arrays.asList(new InputLcmsFile(tmp.newFile("DIA_run.mgf").toPath(), "", null, null));
    final boolean headless = Fragpipe.headless;
    Fragpipe.headless = true;
    try {
      final TabWorkflow.AddedFiles added = TabWorkflow.detectDataTypes(files, true, 4, null);
      assertSame(files, added.files);
      assertNull("a headless run shows no summary", added.summary);
    } finally {
      Fragpipe.headless = headless;
    }
    assertEquals("DIA", files.get(0).getDataType());
  }

  @Test
  public void theSummaryCountsHowEachTypeWasChosen() {
    assertEquals("Data type of the 4 files last added: 3 from contents (1 DDA, 2 DIA), 1 from file names (1 stopped)."
            + " Point at a Data type cell to see how it was chosen.",
        TabWorkflow.dataTypeSummary(Arrays.asList(new Result("DIA", "a"), new Result("DDA", "b"), new Result("DIA", "c"),
            new Result(null, DataTypeDetector.STOPPED))));
    assertEquals("Data type of the file last added: 0 from contents, 1 from file names."
            + " Point at a Data type cell to see how it was chosen.",
        TabWorkflow.dataTypeSummary(Arrays.asList(new Result(null, "no MS2 spectra in the part read"))));
  }
}
