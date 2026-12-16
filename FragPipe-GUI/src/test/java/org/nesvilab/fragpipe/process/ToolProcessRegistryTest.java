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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import com.google.common.util.concurrent.Uninterruptibles;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import org.apache.commons.io.FileUtils;
import org.junit.After;
import org.junit.Before;
import org.junit.Test;

/** Starting the tools of runs, and killing them, as Stop and the JVM's exit do. */
public class ToolProcessRegistryTest {

  private static final Duration TIMEOUT = Duration.ofSeconds(20);
  /** How long something that must not happen is waited for. */
  private static final Duration SHORT = Duration.ofSeconds(1);

  private final ToolProcessRegistry registry = new ToolProcessRegistry();
  private final List<Process> started = Collections.synchronizedList(new ArrayList<>());
  private Path markerDir;

  @Before
  public void setUp() throws IOException {
    markerDir = Files.createTempDirectory("fragpipe-registry-test");
  }

  @After
  public void tearDown() throws Exception {
    new ArrayList<>(started).forEach(ToolProcessRegistry::killTree);
    SleeperTree.killAll(markerDir);
    SleeperTree.aliveAfter(SleeperTree.pids(markerDir), TIMEOUT);
    FileUtils.deleteQuietly(markerDir.toFile());
  }

  private Process startSleeper(int depth) throws IOException {
    final Process p = new ProcessBuilder(SleeperTree.command(markerDir, depth))
        .redirectOutput(ProcessBuilder.Redirect.DISCARD)
        .redirectError(ProcessBuilder.Redirect.DISCARD)
        .start();
    started.add(p);
    return p;
  }

  @Test
  public void killAllLeavesAloneWhatAToolThatHasExitedLeftBehind() throws Exception {
    // A failed tool is still tracked when its task posts the kill-all. On Windows, the process it
    // left behind still names the tool's PID as its parent, and so may an unrelated process whose
    // long-dead parent had that PID. Once the tool is gone, the two cannot be told apart.
    final Process tool = registry.start(new RunToken(), () -> startSleeper(1));
    final List<Long> pids = SleeperTree.awaitPids(markerDir, 2, TIMEOUT);
    assertEquals("the tool and the tool it started are running (PIDs: " + pids + ")", 2, pids.size());
    tool.destroyForcibly(); // the tool alone exits
    assertTrue("the tool did not exit", tool.waitFor(TIMEOUT.toMillis(), TimeUnit.MILLISECONDS));
    final List<Long> leftBehind = new ArrayList<>(pids);
    leftBehind.remove(tool.pid());

    registry.killAll();

    assertEquals("a process naming the exited tool as its parent was killed",
        leftBehind, SleeperTree.aliveAfter(leftBehind, SHORT));
  }

  @Test
  public void aStoppedRunStartsNoTool() throws Exception {
    final RunToken run = new RunToken();
    run.cancel();

    assertNull("a tool of a stopped run was started", registry.start(run, () -> startSleeper(0)));
    assertEquals("processes started", Collections.emptyList(), started);
  }

  @Test
  public void aToolWhoseRunIsStoppedAsItStartsDiesAsItRegistersAndTheExitWaitsForIt() throws Exception {
    final RunToken run = new RunToken();
    final CountDownLatch starting = new CountDownLatch(1);
    final CountDownLatch release = new CountDownLatch(1);
    final Thread task = new Thread(() -> {
      try {
        registry.start(run, () -> {
          starting.countDown();
          Uninterruptibles.awaitUninterruptibly(release);
          return startSleeper(0);
        });
      } catch (IOException e) {
        throw new UncheckedIOException(e);
      }
    }, "StartingTool");
    task.setDaemon(true);
    task.start();
    assertTrue("the start did not begin", starting.await(TIMEOUT.toMillis(), TimeUnit.MILLISECONDS));

    run.cancel(); // Stop, or the JVM's exit, after the start's check
    assertFalse("the exit's wait ended while a tool was being started", registry.awaitStarts(SHORT));
    release.countDown();

    assertTrue("the exit's wait did not end once the tool had started", registry.awaitStarts(TIMEOUT));
    task.join(TIMEOUT.toMillis());
    assertEquals("tools started", 1, started.size());
    assertTrue("the tool of the stopped run is still alive", started.get(0).waitFor(TIMEOUT.toMillis(), TimeUnit.MILLISECONDS));
  }
}
