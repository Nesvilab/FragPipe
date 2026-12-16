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
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertSame;
import static org.junit.Assert.assertTrue;

import com.google.common.util.concurrent.Uninterruptibles;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import org.apache.commons.io.FileUtils;
import org.greenrobot.eventbus.Subscribe;
import org.junit.After;
import org.junit.AfterClass;
import org.junit.Before;
import org.junit.Test;
import org.nesvilab.fragpipe.api.BackgroundQueue;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.cmd.CmdTransferLearning;
import org.nesvilab.fragpipe.cmd.PbiBuilder;
import org.nesvilab.fragpipe.cmd.ProcessBuilderInfo;
import org.nesvilab.fragpipe.messages.MessageKillAll;
import org.nesvilab.fragpipe.messages.MessageKillAll.REASON;
import org.nesvilab.fragpipe.messages.MessagePrintToConsole;
import org.nesvilab.fragpipe.messages.MessageRunFailed;
import org.nesvilab.fragpipe.messages.MessageSaveLog;
import org.nesvilab.fragpipe.messages.MessageStartProcesses;
import org.nesvilab.fragpipe.tools.transferlearning.PredictionServerPanel;
import org.nesvilab.utils.swing.TextConsole;

/**
 * Stop, replayed on the bus in the order the GUI sends its messages. A run enables Stop as soon as it
 * begins, but is configured for seconds to minutes before it hands its processes to
 * {@link ProcessManager}; a Stop in between must still stop it. Stop must not wait for anything.
 */
public class ProcessManagerStopTest {

  /** How long something that must not happen is waited for; also the most a Stop may take. */
  private static final Duration SHORT = Duration.ofSeconds(2);
  /** Less than the 20 s develop's Stop waited for its executors. */
  private static final Duration TIMEOUT = Duration.ofSeconds(10);
  /** A sleeper is a JVM, which can be slow to start. */
  private static final Duration TOOL_START_TIMEOUT = Duration.ofSeconds(20);

  private final ProcessManager pm = ProcessManager.get();
  private final List<REASON> killAllReasons = Collections.synchronizedList(new ArrayList<>());
  private final List<MessagePrintToConsole> prints = Collections.synchronizedList(new ArrayList<>());
  private final List<Path> logsSaved = Collections.synchronizedList(new ArrayList<>());
  private final List<RunToken> failed = Collections.synchronizedList(new ArrayList<>());
  private final CountDownLatch runFailed = new CountDownLatch(1);
  private final CountDownLatch release = new CountDownLatch(1); // of the stubborn tasks
  private Path markerDir;

  @Subscribe
  public void on(MessageKillAll m) {
    killAllReasons.add(m.reason);
  }

  @Subscribe
  public void on(MessagePrintToConsole m) {
    prints.add(m);
  }

  @Subscribe
  public void on(MessageSaveLog m) {
    logsSaved.add(m.workDir);
  }

  @Subscribe
  public void on(MessageRunFailed m) {
    failed.add(m.run);
    runFailed.countDown();
  }

  @Before
  public void setUp() throws Exception {
    markerDir = Files.createTempDirectory("fragpipe-stop-test");
    if (!Bus.isRegistered(pm)) {
      Bus.register(pm);
    }
    stop(); // no run left live by another test
    Bus.register(this);
  }

  @After
  public void tearDown() throws Exception {
    Bus.unregister(this);
    stop();
    release.countDown();
    SleeperTree.killAll(markerDir);
    SleeperTree.aliveAfter(SleeperTree.pids(markerDir), TIMEOUT);
    FileUtils.deleteQuietly(markerDir.toFile());
  }

  /** Same clean-up as {@link ProcessManagerCancelTest}: a later test's kill-all must not reach it. */
  @AfterClass
  public static void unregisterProcessManager() {
    Bus.unregister(ProcessManager.get());
    Bus.removeStickyEvent(ProcessManager.class);
  }

  private static boolean await(CountDownLatch latch, Duration timeout) throws InterruptedException {
    return latch.await(timeout.toMillis(), TimeUnit.MILLISECONDS);
  }

  /** Presses Stop; returns how long it took. */
  private static long stop() {
    final long start = System.nanoTime();
    Bus.post(new MessageKillAll(REASON.USER_ACTION, null));
    return TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - start);
  }

  private boolean printed(TextConsole console, String text) {
    return prints.stream().anyMatch(p -> p.console == console && p.text.contains(text));
  }

  private boolean logSavedIn(Path dir) {
    return logsSaved.stream().anyMatch(p -> p.getParent().equals(dir));
  }

  /** The run was stopped once, at once, for {@code reason}, said {@code why}, saved its log in its dir and told the run queue which run failed. */
  private void assertRunFailed(RunToken run, REASON reason, String why) throws InterruptedException {
    assertTrue("the run queue was not told the run failed", await(runFailed, TIMEOUT));
    assertEquals("the run queue must be told which run failed", Collections.singletonList(run), failed);
    assertEquals("the run must be stopped once", Collections.singletonList(reason), killAllReasons);
    assertTrue("the run can still start tools", run.isCancelled());
    assertTrue("the console must say what failed: " + why, printed(null, why));
    assertTrue("the log was not saved in the run's dir: " + logsSaved, logSavedIn(markerDir));
  }

  private ProcessBuilderInfo tool(String name, List<String> cmd) {
    return new PbiBuilder().setPb(new ProcessBuilder(cmd).directory(markerDir.toFile())).setName(name).create();
  }

  /** A task of {@code run} that runs {@code pbi}, and then {@code after}. */
  private RunnableDescription toolTask(RunToken run, ProcessBuilderInfo pbi, Runnable after) {
    final Runnable tool = ProcessBuilderInfo.toRunnable(pbi, markerDir, null, null, false, run);
    return new RunnableDescription(new ProcessDescription.Builder().setName(pbi.name).create(), () -> {
      try {
        tool.run();
      } finally {
        after.run();
      }
    }, pbi.parallelGroup, pbi);
  }

  private static RunnableDescription inJvmTask(String name, Runnable action) {
    return new RunnableDescription(new ProcessDescription.Builder().setName(name).create(), action);
  }

  /** An in-JVM task (like a finalizer) that ignores interrupts until the test ends. */
  private RunnableDescription stubbornTask(CountDownLatch started) {
    return inJvmTask("Stubborn", () -> {
      started.countDown();
      Uninterruptibles.awaitUninterruptibly(release);
    });
  }

  @Test
  public void handOffArrivingAfterStopStartsNothing() throws Exception {
    // FragpipeRun.run(): the run begins and enables Stop, then spends a while configuring.
    final TextConsole console = new TextConsole(false);
    final RunToken run = pm.tryBeginRun(console);
    // The user presses Stop while the run is still being configured.
    stop();
    // The configuration finishes and hands its processes over.
    final CountDownLatch started = new CountDownLatch(1);
    Bus.post(new MessageStartProcesses(run, Collections.singletonList(inJvmTask("Task", started::countDown))));
    assertTrue("the bus's background queue did not drain", BackgroundQueue.awaitQueued());

    assertFalse("a task of the stopped run started", await(started, SHORT));
    assertTrue("the run's console must say the run never started", printed(console, ProcessManager.RUN_STOPPED_BEFORE_TOOLS));
  }

  @Test
  public void stopKillsTheToolAndTheToolItStartedAtOnce() throws Exception {
    final CountDownLatch ended = new CountDownLatch(1);
    final RunToken run = pm.tryBeginRun(null);
    Bus.post(new MessageStartProcesses(run, Collections.singletonList(
        toolTask(run, tool("SleeperTree", SleeperTree.command(markerDir, 1)), ended::countDown))));
    final List<Long> pids = SleeperTree.awaitPids(markerDir, 2, TOOL_START_TIMEOUT);
    assertEquals("the tool and the tool it started are running (PIDs: " + pids + ")", 2, pids.size());

    final long stopMs = stop();

    assertTrue("Stop took " + stopMs + " ms; it must not wait for the tools to exit", stopMs < SHORT.toMillis());
    assertEquals("processes alive after Stop", Collections.emptyList(), SleeperTree.aliveAfter(pids, TIMEOUT));
    assertTrue("the task did not end after Stop", await(ended, TIMEOUT));
    assertEquals("a tool killed by Stop must not be reported as failed",
        Collections.singletonList(REASON.USER_ACTION), killAllReasons);
  }

  @Test
  public void stopDoesNotWaitForATaskThatIgnoresInterrupts() throws Exception {
    final CountDownLatch started = new CountDownLatch(1);
    final RunToken run = pm.tryBeginRun(null);
    Bus.post(new MessageStartProcesses(run, Collections.singletonList(stubbornTask(started))));
    assertTrue("the task did not start", await(started, TIMEOUT));

    final long stopMs = stop();

    assertTrue("Stop took " + stopMs + " ms waiting for a task to end", stopMs < SHORT.toMillis());
  }

  @Test
  public void lateHandOffOfAStoppedRunNeitherStartsNorDisturbsTheNextRun() throws Exception {
    final RunToken stopped = pm.tryBeginRun(null);
    stop();
    // Run is pressed again, and the new run hands its task over.
    final RunToken next = pm.tryBeginRun(null);
    final CountDownLatch nextStarted = new CountDownLatch(1);
    Bus.post(new MessageStartProcesses(next, Collections.singletonList(stubbornTask(nextStarted))));
    assertTrue("the new run did not start", await(nextStarted, TIMEOUT));
    prints.clear();

    // Only now does the stopped run finish configuring and hand its processes over.
    final CountDownLatch staleStarted = new CountDownLatch(1);
    Bus.post(new MessageStartProcesses(stopped, Collections.singletonList(inJvmTask("Stale", staleStarted::countDown))));
    assertTrue("the bus's background queue did not drain", BackgroundQueue.awaitQueued());

    assertFalse("a task of the stopped run started", await(staleStarted, SHORT));
    assertFalse("the stopped run's hand-off ended the new run", next.isCancelled());
    assertFalse("the stopped run wrote into the new run's console", printed(null, ProcessManager.RUN_STOPPED_BEFORE_TOOLS));
  }

  /** A run that hands nothing over (a dry run, or a configuration that failed) ends, and then re-enables Run. */
  @Test
  public void aRunThatEndsWithoutItsToolsReEnablesRunUnlessAStopHas() {
    assertTrue("Run was not re-enabled", pm.endRun(pm.tryBeginRun(null)));
    final RunToken next = pm.tryBeginRun(null);
    assertNotNull("Run pressed as soon as it was re-enabled began no run", next);

    stop(); // re-enables Run

    assertFalse("Run was re-enabled again: by then, a run begun since could be live", pm.endRun(next));
  }

  @Test
  public void aRunRunsItsTasksInOrderUpToATrailingParallelGroupAndThenEnds() throws Exception {
    final List<String> ran = Collections.synchronizedList(new ArrayList<>());
    final RunToken run = pm.tryBeginRun(null);
    final List<RunnableDescription> tasks = new ArrayList<>(Arrays.asList(inJvmTask("A", () -> ran.add("A")),
        toolTask(run, tool("Tool", SleeperTree.shell("exit 0")), () -> ran.add("Tool"))));
    for (String name : Arrays.asList("P0", "P1")) {
      tasks.add(new RunnableDescription(new ProcessDescription.Builder().setName(name).create(), () -> ran.add(name), "StopTestParallel", null));
    }
    Bus.post(new MessageStartProcesses(run, tasks));

    assertTrue("the run did not end after its last task", SleeperTree.eventually(run::isCancelled, TIMEOUT));
    assertEquals("tasks run: " + ran, 4, ran.size());
    assertEquals("tasks run first, in order", Arrays.asList("A", "Tool"), ran.subList(0, 2));
    assertEquals("a run that succeeds must not stop anything", Collections.emptyList(), killAllReasons);
  }

  @Test
  public void aTaskThatThrowsStopsItsRunAndSavesItsLog() throws Exception {
    final CountDownLatch afterStarted = new CountDownLatch(1);
    final RunToken run = pm.tryBeginRun(null);
    run.setWorkDir(markerDir);
    Bus.post(new MessageStartProcesses(run, Arrays.asList(
        inJvmTask("Throwing", () -> {
          throw new IllegalStateException("thrown by the test");
        }),
        inJvmTask("After", afterStarted::countDown))));

    assertRunFailed(run, REASON.NO_REASON, "Task 'Throwing' failed");
    assertFalse("a task after the one that threw ran", await(afterStarted, SHORT));
  }

  /**
   * Run on the Downstream tab while a run of the Run tab's queue is being configured or executes: its
   * hand-off would end that run, killing its tools, so it must not begin.
   */
  @Test
  public void aRunDoesNotBeginWhileAnotherIsLive() {
    final TextConsole runConsole = new TextConsole(false);
    final TextConsole downstreamConsole = new TextConsole(false);
    final RunToken run = pm.tryBeginRun(runConsole);

    assertNull("a run began while another was live", pm.tryBeginRun(downstreamConsole));
    assertTrue("the console of the run that did not begin must say why", printed(downstreamConsole, ProcessManager.ANOTHER_RUN_LIVE));
    // what Stop on the Run tab acts on: nothing for a run of another tab
    assertSame(run, pm.liveRun(runConsole));
    assertNull(pm.liveRun(downstreamConsole));
    pm.endRun(run);
    assertNotNull("no run could begin once the live run had ended", pm.tryBeginRun(downstreamConsole));
  }

  /** A run's finalizer re-enables Run as the run's last task: Run pressed then must begin a run. */
  @Test
  public void aRunBeginsWhileTheExecutingRunRunsItsLastTask() throws Exception {
    final CountDownLatch lastStarted = new CountDownLatch(1);
    final RunToken run = pm.tryBeginRun(null);
    Bus.post(new MessageStartProcesses(run, Collections.singletonList(stubbornTask(lastStarted))));
    assertTrue("the last task did not start", await(lastStarted, TIMEOUT));

    assertNotNull("Run pressed as the run ran its last task did nothing", pm.tryBeginRun(null));
  }

  @Test
  public void aToolThatCannotStartSaysWhyAndStopsItsRun() throws Exception {
    final RunToken run = pm.tryBeginRun(null);
    final ProcessBuilder pb = new ProcessBuilder(markerDir.resolve("no-such-tool").toString()).directory(markerDir.toFile());

    ProcessBuilderInfo.toRunnable(new PbiBuilder().setPb(pb).setName("NoSuchTool").setFnStdOut("capture.log").create(),
        markerDir, null, null, false, run).run();

    assertRunFailed(run, REASON.CANT_START_PROCESS, "Could not start process 'NoSuchTool'");
    Files.delete(markerDir.resolve("capture.log")); // fails on Windows while the file is still open
  }

  /**
   * A prediction tool prints the ID of its server job, which FragPipe records for Stop to cancel; with
   * no server configured, recording it throws. That must stop the run, not end the tool's task with
   * an exception that leaves the next tools to run on its missing outputs.
   */
  @Test
  public void aToolWhoseOutputCannotBeHandledStopsItsRun() throws Exception {
    final String predictionTool = CmdTransferLearning.STEP_PREDICTION; // prints the ID of its server job
    final PredictionServerPanel panel = Bus.removeStickyEvent(PredictionServerPanel.class);
    try {
      final RunToken run = pm.tryBeginRun(null);

      ProcessBuilderInfo.toRunnable(tool(predictionTool, SleeperTree.shell("echo Job ID: 0123abcd")), markerDir, null, null, false, run).run();

      assertRunFailed(run, REASON.NO_REASON, "Error while reading the output of process '" + predictionTool + "'");
    } finally {
      if (panel != null) {
        Bus.postSticky(panel);
      }
    }
  }
}
