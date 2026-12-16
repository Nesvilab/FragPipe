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
import java.util.List;
import org.junit.Test;
import org.nesvilab.fragpipe.api.DotnetInfo;

/**
 * O-Pair is a .NET program, started through the dotnet CLI on Linux and as its own executable on
 * Windows. Either way the process gets the dotnet telemetry opt-out, in every edition, so the run
 * never reports to Microsoft or waits on a first-run banner.
 */
public class CmdOPairTest {

  @Test
  public void theRunOptsOutOfDotnetTelemetry() {
    final List<String> cmd = Arrays.asList("dotnet", "opair/CMD.dll", "-t 4");
    final Path wd = Paths.get("build", "opair-test").toAbsolutePath();

    final ProcessBuilder pb = CmdOPair.opairProcess(cmd, wd);

    assertEquals(cmd, pb.command());
    assertEquals(wd.toFile(), pb.directory());
    DotnetInfo.TELEMETRY_OPT_OUT.forEach((name, value) ->
        assertEquals(name, value, pb.environment().get(name)));
  }
}
