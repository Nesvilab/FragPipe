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

import java.util.Arrays;
import java.util.Map;
import org.junit.Test;

/**
 * The .NET CLI reports telemetry to Microsoft and prints a first-run banner unless its
 * environment says otherwise. Every dotnet process FragPipe starts, in every edition, carries the
 * opt-out; the version probe is the one started most often, at startup and again before an O-Pair
 * run until a version is found.
 */
public class DotnetInfoTest {

  private static void assertOptedOut(Map<String, String> env) {
    DotnetInfo.TELEMETRY_OPT_OUT.forEach((name, value) ->
        assertEquals(name, value, env.get(name)));
  }

  @Test
  public void theOptOutIsExactlyTheThreeVariables() {
    assertEquals(Map.of(
            "DOTNET_CLI_TELEMETRY_OPTOUT", "1",
            "DOTNET_NOLOGO", "1",
            "DOTNET_SKIP_FIRST_TIME_EXPERIENCE", "1"),
        DotnetInfo.TELEMETRY_OPT_OUT);
  }

  @Test
  public void theVersionProbeOptsOutOfTelemetry() {
    final ProcessBuilder pb = DotnetInfo.versionCommand("dotnet");
    assertEquals(Arrays.asList("dotnet", "--info"), pb.command());
    assertOptedOut(pb.environment());
  }

  @Test
  public void theOptOutLeavesTheRestOfTheEnvironmentAlone() {
    final ProcessBuilder pb = new ProcessBuilder("dotnet", "opair/CMD.dll");
    pb.environment().put("FRAGPIPE_TEST_MARKER", "kept");

    DotnetInfo.addTelemetryOptOut(pb);

    assertOptedOut(pb.environment());
    assertEquals("kept", pb.environment().get("FRAGPIPE_TEST_MARKER"));
    assertEquals(Arrays.asList("dotnet", "opair/CMD.dll"), pb.command());
  }
}
