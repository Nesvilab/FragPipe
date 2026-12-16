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

import java.nio.file.Path;
import java.util.List;
import java.util.stream.Collectors;
import org.junit.Test;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.LcmsFileGroup;

/**
 * The files DIA-NN reads after MSFragger searched them in this run
 * ({@link CmdMsfragger#readFromUncalibratedMzml}).
 */
public class CmdMsfraggerUncalibratedMzmlTest {

  /**
   * A Thermo .raw, of any case, is read from the _uncalibrated.mzML MSFragger wrote beside it, unless
   * it is DIA-Quant, which MSFragger never searches. Other files are read as they are, a file in a
   * folder whose name ends in .raw included. The groups, experiments, replicates and data types are
   * kept.
   */
  @Test
  public void aRawMsfraggerSearchedIsReadFromItsUncalibratedMzml() {
    final List<LcmsFileGroup> resolved = CmdMsfragger.readFromUncalibratedMzml(List.of(
        new LcmsFileGroup("g1", List.of(
            new InputLcmsFile(Path.of("x", "a.raw"), "e1", 1, "DIA"),
            new InputLcmsFile(Path.of("x", "b.RAW"), "e1", 2, "DIA-Lib"),
            new InputLcmsFile(Path.of("x", "c.raw"), "e1", 3, "DIA-Quant"))),
        new LcmsFileGroup("g2", List.of(
            new InputLcmsFile(Path.of("x", "d.mzML"), "e2", null, "DIA"),
            new InputLcmsFile(Path.of("x", "e.d"), "e2", null, "DIA"),
            new InputLcmsFile(Path.of("y.raw", "f.mzML"), "e2", null, "DIA")))));

    assertEquals(List.of("g1", "g2"),
        resolved.stream().map(g -> g.name).collect(Collectors.toList()));
    assertEquals(List.of(Path.of("x", "a_uncalibrated.mzML"), Path.of("x", "b_uncalibrated.mzML"),
            Path.of("x", "c.raw")),
        resolved.get(0).lcmsFiles.stream().map(InputLcmsFile::getPath).collect(Collectors.toList()));
    assertEquals(List.of(Path.of("x", "d.mzML"), Path.of("x", "e.d"), Path.of("y.raw", "f.mzML")),
        resolved.get(1).lcmsFiles.stream().map(InputLcmsFile::getPath).collect(Collectors.toList()));

    final InputLcmsFile b = resolved.get(0).lcmsFiles.get(1);
    assertEquals("e1", b.getExperiment());
    assertEquals(Integer.valueOf(2), b.getReplicate());
    assertEquals("DIA-Lib", b.getDataType());
  }
}
