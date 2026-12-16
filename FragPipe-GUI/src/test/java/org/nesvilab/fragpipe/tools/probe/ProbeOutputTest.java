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

package org.nesvilab.fragpipe.tools.probe;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.concurrent.TimeUnit;
import org.junit.Test;

/**
 * How FragPipe runs a tool to learn its version or license: it reads the output while the tool runs,
 * so a tool printing more than the pipe holds is not stalled until the timeout, and it kills a tool
 * still running at the timeout. The tools here are small Java programs.
 */
public class ProbeOutputTest {

  /** Far more than a pipe holds on any platform. */
  private static final int MANY_LINES = 50_000;

  /** Read only once the tool had exited, the output filled the pipe, and the tool never exited. */
  @Test
  public void aLongOutputIsReadWhileTheToolRuns() throws Exception {
    final ProbeOutput out = ProbeOutput.run(command(Talker.class), Collections.emptyMap(), 60);

    assertTrue("the tool was stalled on a full pipe", out.exited);
    assertEquals(0, out.exitCode);
    assertEquals(MANY_LINES, out.lines.size());
    assertEquals(Talker.line(MANY_LINES - 1), out.lines.get(MANY_LINES - 1));
  }

  @Test
  public void stderrAndTheGivenEnvironmentReachTheOutput() throws Exception {
    final ProbeOutput out = ProbeOutput.run(command(Echo.class), Map.of("RUST_LOG", "info"));

    assertTrue(out.exited);
    assertEquals(3, out.exitCode);
    assertEquals(List.of("out", "err RUST_LOG=info"), out.lines);
    assertEquals(" (exit code 3). It printed: out | err RUST_LOG=info", out.describe());
  }

  @Test
  public void aToolStillRunningAtTheTimeoutIsKilled() throws Exception {
    final ProbeOutput out = ProbeOutput.run(command(Sleeper.class), Collections.emptyMap(), 2);

    assertFalse(out.exited);
    assertEquals(-1, out.exitCode);
    assertEquals(1, out.lines.size());
    final long pid = Long.parseLong(out.lines.get(0));
    final Optional<ProcessHandle> left = ProcessHandle.of(pid);
    assertFalse("the tool is still running", left.isPresent() && left.get().isAlive());
    assertEquals(" (timed out after 2 seconds). It printed: " + pid, out.describe());
  }

  @Test
  public void aToolPrintingNothingIsDescribedSo() throws Exception {
    final ProbeOutput out = ProbeOutput.run(command(Silent.class), Collections.emptyMap());
    assertEquals(Collections.emptyList(), out.lines);
    assertEquals(" (exit code 0). It did not print anything.", out.describe());
  }

  /** {@code java -cp <these test classes>}, to which a main class is added. */
  static List<String> java() throws Exception {
    final List<String> cmd = new ArrayList<>();
    cmd.add(Paths.get(System.getProperty("java.home"), "bin", "java").toString());
    cmd.add("-cp");
    cmd.add(Paths.get(ProbeOutputTest.class.getProtectionDomain().getCodeSource().getLocation().toURI()).toString());
    return cmd;
  }

  private static List<String> command(Class<?> main) throws Exception {
    final List<String> cmd = java();
    cmd.add(main.getName());
    return cmd;
  }

  /** Prints {@link #MANY_LINES} lines, then exits. */
  public static final class Talker {

    static String line(int i) {
      return "line " + i + " of the help text, long enough to fill a pipe buffer in a few hundred lines";
    }

    public static void main(String[] args) {
      for (int i = 0; i < MANY_LINES; i++) {
        System.out.println(line(i));
      }
    }
  }

  /** Prints a line on each stream, the second naming RUST_LOG, and exits with 3. */
  public static final class Echo {

    public static void main(String[] args) {
      System.out.println("out");
      System.out.flush();
      System.err.println("err RUST_LOG=" + System.getenv("RUST_LOG"));
      System.exit(3);
    }
  }

  /** Prints its process id, then sleeps far longer than any test waits. */
  public static final class Sleeper {

    public static void main(String[] args) throws InterruptedException {
      System.out.println(ProcessHandle.current().pid());
      System.out.flush();
      Thread.sleep(TimeUnit.MINUTES.toMillis(10));
    }
  }

  /** Exits at once without printing. */
  public static final class Silent {

    public static void main(String[] args) {
    }
  }
}
