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

package org.nesvilab.fragpipe.process;

import static org.junit.Assert.assertTrue;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.concurrent.TimeUnit;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.cmd.PbiBuilder;
import org.nesvilab.fragpipe.cmd.ProcessBuilderInfo;

/** The capture file a tool's output is copied to, in the tool's work dir. */
public class ProcessResultTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void aCaptureFileInADirThatDoesNotExistYetIsCreatedThere() throws Exception {
    final Path workDir = tmp.getRoot().toPath();
    final ProcessBuilderInfo pbi = new PbiBuilder().setPb(new ProcessBuilder(SleeperTree.shell("exit 0")).directory(workDir.toFile()))
        .setName("Tool").setFnStdOut("logs/tool.log").create();
    final ProcessResult pr = new ProcessResult(pbi);

    pr.start().waitFor(20, TimeUnit.SECONDS);
    pr.close();

    final Path capture = workDir.resolve("logs/tool.log");
    assertTrue("the capture file is not a file: " + capture, Files.isRegularFile(capture));
  }
}
