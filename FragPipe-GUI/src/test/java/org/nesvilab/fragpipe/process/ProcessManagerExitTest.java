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

import static java.nio.charset.StandardCharsets.UTF_8;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertTrue;

import com.google.common.util.concurrent.Uninterruptibles;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.time.Duration;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.TimeUnit;
import java.util.function.BiConsumer;
import org.apache.commons.io.FileUtils;
import org.greenrobot.eventbus.Subscribe;
import org.junit.After;
import org.junit.Before;
import org.junit.Test;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.cmd.PbiBuilder;
import org.nesvilab.fragpipe.cmd.ProcessBuilderInfo;
import org.nesvilab.fragpipe.messages.MessageKillAll;
import org.nesvilab.fragpipe.messages.MessageStartProcesses;
import org.nesvilab.utils.swing.TextConsole;

/**
 * How FragPipe's JVM exits while tools run, in a JVM of its own: closing the window, or terminating
 * a headless run, must kill the tools (the shutdown hook), and a headless run must exit with the
 * code of the tool that failed.
 */
public class ProcessManagerExitTest {

  private static final Duration TOOL_START_TIMEOUT = Duration.ofSeconds(20);
  private static final Duration CHILD_EXIT_TIMEOUT = Duration.ofSeconds(60);
  private static final Duration DEATH_TIMEOUT = Duration.ofSeconds(5);
  private static final int FAILURE_EXIT_CODE = 3;

  private Path markerDir;
  private Path output;
  private Process child;

  @Before
  public void setUp() throws IOException {
    markerDir = Files.createTempDirectory("fragpipe-exit-test");
    output = Files.createTempFile("fragpipe-exit-test", ".log");
  }

  @After
  public void tearDown() throws Exception {
    if (child != null) {
      child.destroyForcibly();
    }
    SleeperTree.killAll(markerDir);
    SleeperTree.aliveAfter(SleeperTree.pids(markerDir), DEATH_TIMEOUT);
    FileUtils.deleteQuietly(markerDir.toFile());
    FileUtils.deleteQuietly(output.toFile());
  }

  /** Runs {@code main} in a JVM of its own, with the tests' classpath, and returns its exit code. */
  private int runChild(Class<?> main) throws Exception {
    // The classpath goes in an argument file, as it can be longer than a Windows command line. Forward
    // slashes: in an argument file a backslash within quotes is an escape character.
    final Path argFile = Files.write(markerDir.resolve("java.args"),
        Arrays.asList("-cp", "\"" + System.getProperty("java.class.path").replace('\\', '/') + "\""), UTF_8);
    child = new ProcessBuilder(SleeperTree.java(), "-Xmx256m", "-Djava.awt.headless=true", "@" + argFile,
        main.getName(), markerDir.toString()).redirectErrorStream(true).redirectOutput(output.toFile()).start();
    assertTrue("the child JVM did not exit; it printed:\n" + childOutput(),
        child.waitFor(CHILD_EXIT_TIMEOUT.toMillis(), TimeUnit.MILLISECONDS));
    return child.exitValue();
  }

  private String childOutput() throws IOException {
    return new String(Files.readAllBytes(output), UTF_8);
  }

  /** A task of {@code run} that runs {@code cmd} in {@code dir}, in a parallel group. */
  private static RunnableDescription task(RunToken run, Path dir, List<String> cmd, BiConsumer<ProcessBuilderInfo, TextConsole> printer) {
    final ProcessBuilderInfo pbi = new PbiBuilder().setPb(new ProcessBuilder(cmd).directory(dir.toFile()))
        .setName(cmd.get(0)).setParallelGroup("ExitTestParallel").create();
    return new RunnableDescription(new ProcessDescription.Builder().setName(pbi.name).create(),
        ProcessBuilderInfo.toRunnable(pbi, dir, printer, null, false, run), pbi.parallelGroup, pbi);
  }

  @Test
  public void exitingTheJvmKillsTheToolsOfARun() throws Exception {
    final int exitCode = runChild(ExitWhileAToolRuns.class);

    assertEquals("the child JVM did not start its tools; it printed:\n" + childOutput(), 0, exitCode);
    assertEquals("tools alive after the JVM that started them exited",
        Collections.emptyList(), SleeperTree.aliveAfter(SleeperTree.pids(markerDir), DEATH_TIMEOUT));
  }

  @Test
  public void aHeadlessRunExitsWithTheCodeOfItsFailedToolThoughAToolBesideItWasStopped() throws Exception {
    final int exitCode = runChild(FailInAHeadlessParallelGroup.class);

    assertEquals("exit code of a headless run whose tool failed; it printed:\n" + childOutput(),
        FAILURE_EXIT_CODE, exitCode);
    assertEquals("tools alive after the headless run exited",
        Collections.emptyList(), SleeperTree.aliveAfter(SleeperTree.pids(markerDir), DEATH_TIMEOUT));
  }

  /** A run starts a tool that starts a tool of its own, and the JVM exits while both run, as when the window is closed. */
  public static final class ExitWhileAToolRuns {
    public static void main(String[] args) throws Exception {
      final Path markerDir = Paths.get(args[0]);
      final RunToken run = ProcessManager.get().tryBeginRun(null);
      Bus.post(new MessageStartProcesses(run, Collections.singletonList(task(run, markerDir, SleeperTree.command(markerDir, 1), null))));
      System.exit(SleeperTree.awaitPids(markerDir, 2, TOOL_START_TIMEOUT).size() == 2 ? 0 : 2);
    }
  }

  /**
   * A headless run whose parallel group has two tools, one of which fails while the other runs. The
   * failure stops the run, which interrupts the other tool's task.
   */
  public static final class FailInAHeadlessParallelGroup {

    /** Delays the thread that stops the run, after ProcessManager has stopped it (a lower priority runs later). */
    public static final class SlowToStop {
      @Subscribe(priority = -1)
      public void on(MessageKillAll m) {
        Uninterruptibles.sleepUninterruptibly(2, TimeUnit.SECONDS); // as when temp files are still locked
      }
    }

    public static void main(String[] args) throws Exception {
      final Path markerDir = Paths.get(args[0]);
      Fragpipe.headless = true;
      Bus.register(new SlowToStop());
      final ProcessManager pm = ProcessManager.get();
      pm.setThreads(2);
      final RunToken run = pm.tryBeginRun(null);
      // the tool that fails starts once the other one runs, so that its failure interrupts that one
      final BiConsumer<ProcessBuilderInfo, TextConsole> afterTheOtherToolStarted = (pbi, console) -> {
        try {
          SleeperTree.awaitPids(markerDir, 1, TOOL_START_TIMEOUT);
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
        }
      };
      Bus.post(new MessageStartProcesses(run, Arrays.asList(
          task(run, markerDir, SleeperTree.command(markerDir, 0), null),
          task(run, markerDir, SleeperTree.shell("exit " + FAILURE_EXIT_CODE), afterTheOtherToolStarted))));
      Thread.sleep(CHILD_EXIT_TIMEOUT.toMillis());
      System.exit(4); // the JVM did not exit
    }
  }
}
