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
import java.nio.file.Paths;
import java.util.Arrays;
import org.junit.Test;

/**
 * The command line FragViz packs the project with after the other tools:
 * {@code --pack <dir> --out <file> --raw link|embed --overwrite}.
 */
public class CmdFragVizTest {

  private static final Path WD = Paths.get("results", "my_experiment").toAbsolutePath().normalize();

  @Test
  public void theProjectIsNamedAfterTheOutputDirAndWrittenInsideIt() {
    assertEquals(WD.resolve("my_experiment.fragviz"), CmdFragViz.projectPath(WD));
  }

  /** A relative or unnormalized output dir names the same file as its absolute form. */
  @Test
  public void theProjectPathIsAbsolute() {
    assertEquals(WD.resolve("my_experiment.fragviz"),
        CmdFragViz.projectPath(Paths.get("results", "other", "..", "my_experiment")));
  }

  /** A drive or file-system root has no folder name to borrow. */
  @Test
  public void aRootOutputDirStillNamesAProject() {
    final Path root = WD.getRoot();
    assertEquals(root.resolve("fragpipe.fragviz"), CmdFragViz.projectPath(root));
  }

  @Test
  public void withoutRawDataTheProjectLinksTheRawFiles() {
    assertEquals(Arrays.asList("--pack", WD.toString(), "--out", WD.resolve("my_experiment.fragviz").toString(),
            "--raw", "link", "--overwrite"),
        CmdFragViz.packArgs(WD, false, null));
  }

  @Test
  public void withRawDataTheProjectEmbedsThem() {
    assertEquals(Arrays.asList("--pack", WD.toString(), "--out", WD.resolve("my_experiment.fragviz").toString(),
            "--raw", "embed", "--overwrite"),
        CmdFragViz.packArgs(WD, true, null));
  }

  /** Custom glycan types go to FragViz as one argument; the default ones (null) are FragViz's own. */
  @Test
  public void customGlycanTypesAreGivenAsOneArgument() {
    final String types = "High mannose[N]HexNAc(2)Hex(5+)*(0);O-glycan[ST]";
    assertEquals(Arrays.asList("--pack", WD.toString(), "--out", WD.resolve("my_experiment.fragviz").toString(),
            "--raw", "link", "--glycan-types", types, "--overwrite"),
        CmdFragViz.packArgs(WD, false, types));
  }
}
