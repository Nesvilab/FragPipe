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

package org.nesvilab.fragpipe.runqueue;

import static org.nesvilab.fragpipe.messages.MessagePrintToConsole.toConsole;

import java.awt.Component;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.Collections;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Set;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.IntSupplier;
import java.util.stream.Stream;
import javax.swing.SwingUtilities;
import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.ThreadMode;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeRun;
import org.nesvilab.fragpipe.api.BackgroundQueue;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.cmd.CmdBatch;
import org.nesvilab.fragpipe.cmd.PbiBuilder;
import org.nesvilab.fragpipe.cmd.ProcessBuilderInfo;
import org.nesvilab.fragpipe.cmd.ProcessBuildersDescriptor;
import org.nesvilab.fragpipe.messages.MessageClearConsole;
import org.nesvilab.fragpipe.messages.MessageKillAll;
import org.nesvilab.fragpipe.messages.MessageKillAll.REASON;
import org.nesvilab.fragpipe.messages.MessageRunButtonEnabled;
import org.nesvilab.fragpipe.messages.MessageRunFailed;
import org.nesvilab.fragpipe.messages.MessageRunSucceeded;
import org.nesvilab.fragpipe.messages.MessageSaveLog;
import org.nesvilab.fragpipe.messages.MessageStartProcesses;
import org.nesvilab.fragpipe.process.ProcessDescription;
import org.nesvilab.fragpipe.process.ProcessManager;
import org.nesvilab.fragpipe.process.RunProgress;
import org.nesvilab.fragpipe.process.RunToken;
import org.nesvilab.fragpipe.process.RunnableDescription;
import org.nesvilab.fragpipe.util.BatchRun;
import org.nesvilab.fragpipe.util.JobFiles;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.TextConsole;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * Starts the runs of the Run tab's queue, which print on the Run tab's console, one at a time. A run
 * in this window is a run of {@link FragpipeRun}, as Run started it before the queue: it can ask its
 * questions, and it saves its log in its output folder. A headless run is a headless FragPipe
 * ({@link CmdBatch}), whose output the console shows; it writes its own log, so the console is saved
 * in its output folder only if the run failed or was stopped before writing one. Each run clears the
 * console as it starts, so the console shows the run that is running, or ran last.
 */
public final class QueueLauncher implements RunQueue.Launcher {

  private static final Logger log = LoggerFactory.getLogger(QueueLauncher.class);
  /** How long a run that has reported its end is waited for to end in {@link ProcessManager}. */
  private static final Duration END_WAIT = Duration.ofSeconds(30);
  /** How many ended runs are remembered, so that a run that fails in several tasks at once is reported once. */
  private static final int REMEMBERED_RUNS = 64;

  private final TextConsole console;
  private final Component parent;
  private final IntSupplier runInWindow;
  /** Starts the runs, one at a time: a run in this window asks its questions on it, and a headless run checks its files. */
  private final ExecutorService starter = Executors.newSingleThreadExecutor(r -> {
    final Thread t = new Thread(r, "FragPipe-RunQueue");
    t.setDaemon(true);
    return t;
  });
  /** The run being started or running, until its end is reported or it is stopped. */
  private final AtomicReference<Launch> active = new AtomicReference<>();
  /** Runs whose end has been reported, the last {@link #REMEMBERED_RUNS} of them. */
  private final Set<RunToken> reported = new LinkedHashSet<>();
  /** The run started last: the next run starts once it has ended. */
  private volatile RunToken last;

  /** One run of the queue, as it is started and runs. */
  private static final class Launch {
    final QueueEntry entry;
    final RunQueue queue;
    /** When it was launched, in ms since the epoch: a log written since is the run's. */
    final long launchedMillis = System.currentTimeMillis();
    volatile RunToken run;
    /** Whether {@link FragpipeRun#run} has been called, which begins the run in this window. */
    volatile boolean began;
    volatile boolean stopped;

    Launch(QueueEntry entry, RunQueue queue) {
      this.entry = entry;
      this.queue = queue;
    }
  }

  /**
   * @param console the Run tab's console
   * @param parent for the dialogs
   * @param runInWindow runs {@link FragpipeRun#run} as Run does, and returns what it returns: 0 once the
   *     run's tools are handed to {@link ProcessManager}
   */
  public QueueLauncher(TextConsole console, Component parent, IntSupplier runInWindow) {
    this.console = console;
    this.parent = parent;
    this.runInWindow = runInWindow;
  }

  @Override
  public void launch(QueueEntry entry, RunQueue queue) {
    final Launch launch = new Launch(entry, queue);
    active.set(launch);
    starter.execute(() -> {
      try {
        awaitEnd(last);
        if (launch.stopped) {
          return;
        }
        if (entry.runsInWindow()) {
          startInWindow(launch);
        } else {
          startHeadless(launch);
        }
      } catch (RuntimeException | Error e) {
        log.error("Could not start the run of {}", entry, e);
        toConsole(Fragpipe.COLOR_RED, "Could not start the run: " + e, true, console);
        if (active.compareAndSet(launch, null)) {
          queue.failed(entry, "Could not start: " + e);
        }
      }
    });
  }

  /** A run in this window says so itself; a headless run, in another process, by the steps it recorded. */
  @Override
  public boolean resultsWritten(QueueEntry entry) {
    final Launch launch = launchOf(entry);
    if (launch == null) {
      return false;
    }
    if (!entry.runsInWindow()) {
      return headlessResultsWritten(entry.outputDir(), launch.launchedMillis);
    }
    return launch.run != null && launch.run.resultsWritten();
  }

  /** A headless run writes its own log, which Stop leaves as it is: the steps it recorded say how it ended. */
  @Override
  public boolean stopKeepsResults(QueueEntry entry) {
    final Launch launch = launchOf(entry);
    if (launch == null) {
      return false;
    }
    if (!entry.runsInWindow()) {
      return headlessResultsWritten(entry.outputDir(), launch.launchedMillis);
    }
    return launch.run != null && launch.run.stopKeepsResults();
  }

  /** The launch of {@code entry}, while it is being started or runs; null otherwise. */
  private Launch launchOf(QueueEntry entry) {
    final Launch launch = active.get();
    return launch != null && launch.entry == entry ? launch : null;
  }

  /**
   * Whether the headless run in the output folder {@code dir}, launched at {@code sinceMillis}, has written
   * all its results, and only its log and summary report are left: every step it recorded
   * ({@link RunProgress}) has finished. The run records its steps when it starts, so a file older than its
   * launch is an earlier run's.
   */
  static boolean headlessResultsWritten(Path dir, long sinceMillis) {
    try {
      if (Files.getLastModifiedTime(RunProgress.file(dir)).toMillis() < sinceMillis) {
        return false;
      }
      final List<RunProgress.Step> steps = RunProgress.read(dir);
      return !steps.isEmpty() && RunProgress.firstUnfinished(steps) == steps.size();
    } catch (IOException | RuntimeException e) { // none yet, or unreadable
      return false;
    }
  }

  @Override
  public void stop(QueueEntry entry) {
    final Launch launch = active.get();
    if (launch != null && launch.entry == entry) {
      launch.stopped = true;
      active.compareAndSet(launch, null);
      remember(launch.run); // the queue has ended it: what it reports after, as its finalizer does, is not the next run's
    }
    if (entry == null || !entry.runsInWindow()) {
      Bus.post(new MessageKillAll(REASON.USER_ACTION, console));
      if (entry != null) {
        // once the console has printed the stop
        BackgroundQueue.runAfterQueued(() -> saveLogUnlessWritten(entry.outputDir(), launch == null ? 0 : launch.launchedMillis));
      }
      return;
    }
    // as Stop did before the queue: the log, and the settings if the run saved none, go into the output folder. A run
    // whose results are written saves its one log itself, the summary report's lines with it, and saved its settings.
    final RunToken own = launch != null && launch.began ? ProcessManager.get().liveRun(console) : null; // before the stop ends it
    final Path wd = own == null || own.stopKeepsResults() || !own.claimStoppedLog() ? null : own.getWorkDir();
    Bus.post(new MessageKillAll(REASON.USER_ACTION, console));
    if (wd != null && Files.isDirectory(wd)) {
      Bus.post(MessageSaveLog.saveInDir(wd, console));
      if (!Files.exists(FragpipeRun.runtimeWorkflowPath(wd))) {
        FragpipeRun.saveRuntimeConfig(wd);
      }
    }
  }

  // ---- runs in this window ----

  private void startInWindow(Launch launch) {
    final int returned;
    try {
      launch.began = true;
      returned = runInWindow.getAsInt(); // asks its questions, and configures the run
    } catch (RuntimeException | Error e) { // said on the console
      log.error("The run in this window failed to start", e);
      if (active.compareAndSet(launch, null)) {
        launch.queue.failed(launch.entry, "Could not start: " + e);
      }
      return;
    }
    if (returned != 0) { // a check failed, or a question was answered no: it says why
      if (active.compareAndSet(launch, null)) {
        launch.queue.notStarted(launch.entry);
      }
      return;
    }
    final RunToken run = ProcessManager.get().liveRun(console);
    if (run != null) {
      launch.run = run;
      last = run;
      if (launch.stopped) {
        Bus.post(new MessageKillAll(REASON.USER_ACTION, console)); // Stop pressed as the run began
      }
    }
  }

  @Subscribe(threadMode = ThreadMode.BACKGROUND)
  public void on(MessageRunSucceeded m) {
    if (m.console != console) {
      return;
    }
    final Launch launch = active.get();
    if (launch == null || !launch.entry.runsInWindow() || (launch.run != null && launch.run != m.run) || !remember(m.run)) {
      return; // another run's, or this run's again
    }
    last = m.run;
    if (active.compareAndSet(launch, null)) {
      launch.queue.succeeded(launch.entry);
    }
  }

  /** On the bus's background thread: the console has printed all the run printed before it failed. */
  @Subscribe(threadMode = ThreadMode.BACKGROUND)
  public void on(MessageRunFailed m) {
    if (m.console != console) {
      return;
    }
    final Launch launch = active.get();
    if (launch == null || (!launch.entry.runsInWindow() && launch.run != m.run) || !remember(m.run)) {
      return; // another run's, or this run's again
    }
    if (!active.compareAndSet(launch, null)) {
      return;
    }
    if (!launch.entry.runsInWindow()) {
      saveLogUnlessWritten(launch.entry.outputDir(), launch.launchedMillis);
    }
    launch.queue.failed(launch.entry, null);
  }

  // ---- headless runs ----

  private void startHeadless(Launch launch) {
    final BatchRun job = launch.entry.job();
    final RunToken run = ProcessManager.get().tryBeginRun(console); // says on the console why not, if not
    if (run == null) {
      if (active.compareAndSet(launch, null)) {
        launch.queue.blocked(launch.entry);
        SwingUtilities.invokeLater(() -> SwingUtils.showWarningDialog(parent,
            "The queue was stopped: another run is in progress, such as a run of the Downstream tab.\n"
                + "Press Start queue once it has ended.", "Queue stopped"));
      }
      return;
    }
    launch.run = run;
    last = run;
    boolean handedOff = false;
    try {
      if (launch.stopped) {
        return;
      }
      Bus.post(new MessageClearConsole());
      Bus.post(new MessageRunButtonEnabled(false));
      JobFiles.ignoredToolsFolderNotes(job).forEach(note -> toConsole(note, console));
      // The job is a headless FragPipe that reads the UI cache from disk for what its workflow leaves
      // out, such as the DIA-NN executable: save the cache as the GUI has it now.
      Fragpipe.saveCacheNow();

      final CmdBatch cmd = new CmdBatch(true, job.outputPath);
      if (!cmd.configure(parent, job, launch.entry.resumes())) { // a dialog said why
        toConsole(Fragpipe.COLOR_RED, "The run of " + job.outputPath + " could not be started: its files could not be checked.", true, console);
        if (active.compareAndSet(launch, null)) { // the next run starts once this task has ended the run
          launch.queue.failed(launch.entry, "Could not start: its workflow, manifest, FASTA or tools folder could not be found or checked");
        }
        return;
      }
      if (run.isCancelled()) {
        return; // stopped while its files were checked
      }

      final ProcessBuildersDescriptor descriptor = cmd.getBuilderDescriptor();
      final ProcessBuilderInfo pbi = PbiBuilder.withDescriptorDefaults(descriptor.pbis.get(0), descriptor);
      // no log copy: the job writes its own log, and a failure saves the console only if it did not
      final Runnable headless = ProcessBuilderInfo.toRunnable(pbi, null, null, console, false, run);
      final Runnable task = () -> {
        headless.run();
        if (!run.isCancelled() && active.compareAndSet(launch, null) && remember(run)) {
          Bus.post(new MessageRunButtonEnabled(true));
          launch.queue.succeeded(launch.entry);
        }
      };
      final ProcessDescription description = new ProcessDescription.Builder().setName(pbi.name)
          .setWorkDir(pbi.pb.directory().toString()).setCommand(String.join(" ", pbi.pb.command())).create();
      Bus.post(new MessageStartProcesses(run, Collections.singletonList(new RunnableDescription(description, task, pbi.parallelGroup, pbi))));
      handedOff = true;
    } finally {
      if (!handedOff && ProcessManager.get().endRun(run)) {
        Bus.post(new MessageRunButtonEnabled(true));
      }
    }
  }

  /**
   * Saves the console in {@code dir}, unless the headless run there wrote its log since
   * {@code sinceMillis}: a run that failed or was stopped as it started has none, and the console says why.
   * On the bus's background thread, once the console has printed everything.
   */
  private void saveLogUnlessWritten(Path dir, long sinceMillis) {
    if (!Files.isDirectory(dir)) {
      return;
    }
    try (Stream<Path> files = Files.list(dir)) {
      final boolean written = files.anyMatch(p -> {
        final String name = p.getFileName().toString();
        try {
          return name.startsWith("log_") && name.endsWith(".txt") && Files.getLastModifiedTime(p).toMillis() >= sinceMillis - 2000;
        } catch (IOException e) {
          return false;
        }
      });
      if (!written) {
        Bus.post(MessageSaveLog.saveInDir(dir, console));
      }
    } catch (IOException | RuntimeException e) {
      log.warn("Could not save the console's log in {}", dir, e);
    }
  }

  // ---- inside ----

  /** Remembers that {@code run} has reported its end; false if it had already. */
  private boolean remember(RunToken run) {
    if (run == null) {
      return true;
    }
    synchronized (reported) {
      if (!reported.add(run)) {
        return false;
      }
      if (reported.size() > REMEMBERED_RUNS) {
        reported.remove(reported.iterator().next());
      }
      return true;
    }
  }

  /** Waits until {@code run} has ended in {@link ProcessManager}: a run's last task reports its end before it returns. */
  private static void awaitEnd(RunToken run) {
    if (run == null) {
      return;
    }
    final long deadline = System.nanoTime() + END_WAIT.toNanos();
    while (!run.isCancelled() && System.nanoTime() < deadline) {
      try {
        Thread.sleep(50);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        return;
      }
    }
    if (!run.isCancelled()) {
      log.warn("{} had not ended {} s after its last task; starting the next run anyway", run, END_WAIT.getSeconds());
    }
  }
}
