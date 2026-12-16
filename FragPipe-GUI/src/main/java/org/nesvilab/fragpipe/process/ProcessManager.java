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

import com.google.common.util.concurrent.Uninterruptibles;
import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.ThreadMode;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.Network;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.cmd.ProcessBuilderInfo;
import org.nesvilab.fragpipe.messages.*;
import org.nesvilab.fragpipe.messages.MessageTransferLearningJobInfo.JobType;
import org.nesvilab.utils.FileDelete;
import org.nesvilab.utils.OsUtils;
import org.nesvilab.utils.swing.TextConsole;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.IOException;
import java.nio.file.FileSystemException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.*;
import java.util.concurrent.*;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.BooleanSupplier;
import java.util.stream.Collectors;

import static org.apache.commons.text.StringEscapeUtils.escapeJava;
import static org.nesvilab.fragpipe.messages.MessagePrintToConsole.toConsole;
import static org.nesvilab.fragpipe.tabs.TabWorkflow.maxProcessors;

public class ProcessManager {
  private static final Logger log = LoggerFactory.getLogger(ProcessManager.class);

  private static final ProcessManager instance = new ProcessManager();
  private static final int CANCEL_JOB_TIMEOUT_MS = 5000;
  static final String RUN_STOPPED_BEFORE_TOOLS = "Run stopped before tools started";
  static final String ANOTHER_RUN_LIVE = "Another run is in progress: stop it, or wait for it to end, before starting a new one.";
  private int nThreads = Math.max(1, Math.min(OsUtils.logicalProcessors() - 1, maxProcessors));
  private final Object lock = new Object();
  private final ConcurrentLinkedQueue<List<RunnableDescription>> taskGroups = new ConcurrentLinkedQueue<>();
  private final ConcurrentLinkedQueue<CompletableFuture<?>> started = new ConcurrentLinkedQueue<>();
  private final ToolProcessRegistry tools = ToolProcessRegistry.get();
  private final Set<RunToken> liveRuns = ConcurrentHashMap.newKeySet(); // begun, and neither stopped nor ended
  private RunToken executing = null; // the run whose task groups are queued; guarded by lock

  private volatile CompletableFuture<Void> cf = CompletableFuture.completedFuture(null);
  private ExecutorService execSingle;
  private ExecutorService execMulti;

  private ProcessManager() {
    log.debug("Process manager private constructor called");
    init0();
    Runtime.getRuntime().addShutdownHook(new Thread(this::stopAllOnExit, "FragPipe-KillTools-ShutdownHook"));
    Bus.register(this);
    Bus.postSticky(this);
  }

  public static ProcessManager get() {
    return instance;
  }

  public void setThreads(int nThreads) {
    synchronized (lock) {
      if (nThreads != this.nThreads) {
        this.nThreads = nThreads;
        execMulti.shutdown(); // not shutdownNow(): tasks still on the old pool must not be dropped or interrupted
        execMulti = newMultiExecutor();
      }
    }
  }

  private ExecutorService newSingleExecutor() {
    return Executors.newFixedThreadPool(1);
  }

  private ExecutorService newMultiExecutor() {
    return Executors.newFixedThreadPool(nThreads);
  }

  /** Begins a run that prints on {@code console}, unless another run is live: then says so and returns null. */
  public RunToken tryBeginRun(TextConsole console) {
    final Optional<RunToken> other;
    synchronized (lock) {
      // a run executing its last task (its finalizer) has re-enabled Run: the new run's hand-off ends it
      other = liveRuns.stream().filter(run -> !run.isCancelled() && !(run == executing && taskGroups.isEmpty())).findAny();
      if (!other.isPresent()) {
        final RunToken run = new RunToken(console);
        liveRuns.add(run);
        return run;
      }
    }
    log.info("Not beginning a run: {} is in progress", other.get());
    toConsole(Fragpipe.COLOR_RED, ANOTHER_RUN_LIVE, true, console);
    return null;
  }

  /** Ends the run, before Run is re-enabled; returns false if a stop has ended it (and re-enabled Run) already. */
  public boolean endRun(RunToken run) {
    final boolean ended = run.cancel();
    liveRuns.remove(run);
    return ended;
  }

  /** The live run begun last on {@code console}, or null. */
  public RunToken liveRun(TextConsole console) {
    return liveRuns.stream().filter(run -> run.console == console && !run.isCancelled())
        .max(Comparator.comparingLong(run -> run.id)).orElse(null);
  }

  // the caller holds the lock
  private boolean isExecuting(RunToken run) {
    return run != null && run == executing && !run.isCancelled();
  }

  private void init0() {
    synchronized (lock) {
      taskGroups.clear();
      started.forEach(cf -> cf.cancel(true));
      started.clear();
      cf.cancel(true);
      cf = CompletableFuture.completedFuture(null);

      if (execSingle != null) {
        execSingle.shutdownNow();
      }
      execSingle = newSingleExecutor();

      if (execMulti != null) {
        execMulti.shutdownNow();
      }
      execMulti = newMultiExecutor();

    }
  }

  private void deleteTempFiles() {
    final List<Path> paths;
    synchronized (ProcessManager.class) { // taken at once: paths a run adds meanwhile are kept
      MessageDeletePaths m = Bus.getStickyEvent(MessageDeletePaths.class);
      if (m == null || m.toDelete.isEmpty()) {
        return;
      }
      paths = new ArrayList<>(m.toDelete);
      Bus.postSticky(new MessageDeletePaths(Collections.emptySet()));
    }
    // not on the UI thread: the files of a tool just killed can stay locked for a while
    final Thread t = new Thread(() -> deleteTempFiles(paths, liveRuns::isEmpty), "FragPipe-TempFileCleanup");
    t.setDaemon(true);
    t.start();
    if (Fragpipe.headless) {
      Uninterruptibles.joinUninterruptibly(t); // the JVM exits next; the stop may have interrupted this thread
    }
  }

  // Once a run is live, the paths left are kept for the next stop: the run may be creating them again
  // (e.g. PeptideProphet's temp dirs, whose names are fixed).
  static void deleteTempFiles(List<Path> paths, BooleanSupplier noRunLive) {
    int i = 0;
    for (; i < paths.size() && noRunLive.getAsBoolean(); i++) {
      final Path path = paths.get(i);
      try {
        if (Files.exists(path)) {
          log.debug("Deleting temp file/dir: {}", path);

          // try deleting every file a few times (up to 5 seconds)
          AtomicInteger retries = new AtomicInteger(0);
          AtomicBoolean isDeleted = new AtomicBoolean(false);
          while (!isDeleted.get() && retries.get() < 10 && noRunLive.getAsBoolean()) {
            retries.getAndIncrement();
            try {
              FileDelete.deleteFileOrFolder(path);
              isDeleted.set(true);
            } catch (FileSystemException e) {
              if (e.getMessage() != null && e.getMessage().toLowerCase()
                  .contains("being used by another process")) {
                log.warn("Attempt #{} to delete file we need to delete is being used by another process: {}", retries.get(), path);
                Thread.sleep(1000);
              }
            }
          }
          if (!isDeleted.get()) {
            if (!noRunLive.getAsBoolean()) {
              break;
            }
            log.warn("Could not delete temp file/dir: {}", path);
          }
        }
      } catch (IOException | InterruptedException e) {
        log.warn("Error while deleting temporary files", e); // log, but otherwise ignore
      }
    }
    if (i < paths.size()) {
      addFilesToDelete(paths.subList(i, paths.size()));
    }
  }

  private void stop() {
    synchronized (lock) {
      if (executing != null) {
        endRun(executing);
        executing = null;
      }
      try {
        for (Future<?> proc : started) {
          proc.cancel(true);
        }
      } finally {
        // whatever happens, kill the old executor service, start a new one, clear queues
        init0();
      }
    }
    tools.killAll();
  }

  // Stop, or a failed tool: no run may start a tool any more (a stop cancels before it kills)
  private void stopAll() {
    synchronized (lock) {
      for (RunToken run : liveRuns) {
        if (endRun(run) && run != executing) {
          toConsole(Fragpipe.COLOR_RED_DARKEST, RUN_STOPPED_BEFORE_TOOLS, true, run.console);
        }
      }
      stop();
    }
  }

  // The JVM exits (the window is closed, a headless run is terminated); no lock, which could hang the exit.
  private void stopAllOnExit() {
    liveRuns.forEach(this::endRun);
    tools.killAll();
    try {
      // a tool being started dies as it registers, as its run is cancelled: the JVM must not halt before
      if (!tools.awaitStarts(Duration.ofSeconds(3))) {
        log.warn("A tool was still being started as FragPipe exited; it may outlive FragPipe");
      }
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
  }

  @Subscribe(threadMode = ThreadMode.BACKGROUND)
  public void on(MessageStartProcesses m) {
    synchronized (lock) {
      if (!liveRuns.contains(m.runToken) || m.runToken.isCancelled()) {
        // stopped while being configured or while this waited on the bus: Stop has re-enabled Run
        log.info("Dropping the {} processes of {}: it was stopped", m.runDescs.size(), m.runToken);
        return;
      }
      if (m.runDescs.isEmpty()) {
        endRun(m.runToken);
        return;
      }
      stop();
      executing = m.runToken;

      taskGroups.addAll(buildGroups(m.runDescs));

      if (taskGroups.isEmpty()) {
        log.error("No runnable groups found");
        return;
      }
      submit(m.runToken);
      if (Fragpipe.printCommandsInDetail)
        printCommands(taskGroups);

    } // END: sync

  }

  /**
   * this is for output of detailed information on commands
   * @param taskGroups
   */
  private void printCommands(final ConcurrentLinkedQueue<List<RunnableDescription>> taskGroups) {
    @SuppressWarnings("unchecked") final List<RunnableDescription>[] tg = taskGroups.toArray(new List[0]);
    final java.io.PrintStream out = System.out;
    for (List<RunnableDescription> a : tg) {
      final String pg = a.get(0).parallelGroup;
      if (pg != null && !pg.equals(ProcessBuilderInfo.GROUP_SEQUENTIAL))
        out.println("----------parallel group start:\t" + pg);
      for (RunnableDescription ee : a) {
        final ProcessBuilderInfo pbi = ee.pbi;
        if (pbi != null) {
          out.println("name\t" + pbi.name);
          out.println("parallelGroup\t" + pbi.parallelGroup);
          final Map<String,String> penv = new HashMap<>(pbi.pb.environment());
          penv.entrySet().removeAll(System.getenv().entrySet());
          out.println("env\t" + penv);
          out.println("working dir\t" + pbi.pb.directory());
          out.println("command\t[" + ProcessBuilderInfo.getMaskedCommand(pbi.pb.command()).stream().map(e -> "\"" + escapeJava(e) + "\"").collect(Collectors.joining(", ")) + "]");
          out.println("fnStdout\t" + pbi.fnStdout);
          out.println("fnStderr\t" + pbi.fnStderr);
          out.println();
        }
      }
      if (pg != null && !pg.equals(ProcessBuilderInfo.GROUP_SEQUENTIAL))
        out.println("----------parallel group end:\t" + pg);
    }
    final RunnableDescription finalizer_task = tg[tg.length - 1].get(0);
    if (!finalizer_task.description.name.contentEquals("Finalizer Task"))
      throw new IllegalStateException();
    finalizer_task.runnable.run();
    stop();
  }

//  private CompletableFuture<Void> submit() {
  private void submit(RunToken run) {
    synchronized (lock) {
      if (!isExecuting(run)) {
        // the chain of a run stopped or superseded: it must neither take nor end another run's groups
        log.debug("{} is no longer executing, submitting none of its tasks", run);
        return;
      }
      List<RunnableDescription> rds = taskGroups.poll();
      if (rds == null) {
        log.debug("No more groups to process, stopping");
        if (Fragpipe.headless) {
          // The finalizer task already ran (it is the last task in the queue) and saved the log, so
          // the run is truly complete. Release the latch before the executor teardown in stop().
          Fragpipe.runDone.countDown();
        }
        stop();
        return;
      }

      if (rds.size() == 1) {
        RunnableDescription rd = rds.get(0);
        log.debug("Submitting for serial execution: [{}] {}", rd.description.name,
            rd.description.command);
        cf = CompletableFuture.runAsync(unlessStopped(run, rd), execSingle)
            .thenRunAsync(() -> submit(run), execSingle);

      } else {
        String groupName = rds.stream().map(rd -> rd.parallelGroup).distinct()
            .collect(Collectors.joining(", "));
        String cmds = rds.stream().map(rd -> rd.description.command)
            .collect(Collectors.joining("\n\t"));
        log.debug("Submitting for parallel execution: [{}] {} commands:\n\t{}", groupName,
            rds.size(), cmds);
        List<CompletableFuture<Void>> cfs = new ArrayList<>();
        for (RunnableDescription rd : rds) {
          CompletableFuture<Void> f = CompletableFuture.runAsync(unlessStopped(run, rd), execMulti);
          cfs.add(f);
        }
        final CompletableFuture<Void> f = CompletableFuture
            .allOf(cfs.toArray(new CompletableFuture[0]));
        cf = f.thenRunAsync(() -> submit(run), execSingle);
      }
    }
  }

  // A task that throws stops its run: else the chain of submit() would end, and leave Run disabled.
  private Runnable unlessStopped(RunToken run, RunnableDescription rd) {
    return () -> {
      if (run.isCancelled()) {
        log.debug("Skipping [{}]: {} was stopped", rd.description.name, run);
        return;
      }
      try {
        rd.runnable.run();
      } catch (Throwable t) {
        if (run.isCancelled()) {
          log.debug("[{}] threw after {} was stopped", rd.description.name, run, t);
          return;
        }
        log.error("Task [{}] of {} failed, stopping", rd.description.name, run, t);
        toConsole(Fragpipe.COLOR_RED, "Task '" + rd.description.name + "' failed: " + t + "\nStopping", true, run.console);
        ProcessBuilderInfo.stopRun(MessageKillAll.REASON.NO_REASON, run.getWorkDir(), run.console, run);
        if (Fragpipe.headless) {
          System.exit(1);
        }
      }
    };
  }

  /**
   * Partition a flat list of runnables into execution groups. Consecutive runnables sharing the
   * same (non-null, non-sequential) parallel group are bundled to run in parallel; everything else
   * becomes its own single-element serial group. The resulting ordering is what {@link #submit(RunToken)}
   * expects when it polls the queue front-to-back.
   */
  private List<List<RunnableDescription>> buildGroups(List<RunnableDescription> runDescs) {
    final List<List<RunnableDescription>> groups = new ArrayList<>();
    final List<RunnableDescription> group = new ArrayList<>();
    for (RunnableDescription next : runDescs) {
      // are we continuing or closing the current group?
      if (!group.isEmpty()) {
        RunnableDescription last = group.get(group.size() - 1);
        if (last.parallelGroup.equals(next.parallelGroup)) {
          group.add(next);
          continue;
        } else {
          addGroup(groups, group);
        }
      }
      // next is either a null/sequential group element or a new group element
      group.add(next);
      if (next.parallelGroup == null || next.parallelGroup.equals(ProcessBuilderInfo.GROUP_SEQUENTIAL)) {
        addGroup(groups, group);
      }
    }
    if (!group.isEmpty()) {
      addGroup(groups, group); // a parallel group at the end of the list
    }
    return groups;
  }

  private void addGroup(List<List<RunnableDescription>> groups, List<RunnableDescription> group) {
    final List<RunnableDescription> copy = new ArrayList<>(group);
    if (group.size() == 1) {
      RunnableDescription rd = copy.get(0);
      log.debug("Scheduling for serial execution: [{}] {}", rd.description.name, rd.description.command);
    } else {
      // group of several processes to be run in parallel
      String groupName = group.stream().map(rd -> rd.parallelGroup).distinct()
          .collect(Collectors.joining(", "));
      String cmds = group.stream().map(rd -> rd.description.command)
          .collect(Collectors.joining("\n\t"));
      log.debug("Scheduling for parallel execution: [{}] {} commands:\n\t{}", groupName,
          group.size(), cmds);
    }

    groups.add(copy);
    group.clear();
  }

  private void cancelJob(String url, String jobId, String jobType, String urlPath, String apiKey, TextConsole console, Runnable clearStickyEvent) {
    Thread cancelThread = new Thread(() -> {
      try {
        String cancelUrlPath = url + urlPath + jobId;
        toConsole(Fragpipe.COLOR_BLACK, "Cancelling " + jobType + " job: " + cancelUrlPath, true, console);

        Map<String, String> headers = (apiKey != null && !apiKey.isEmpty())
            ? Collections.singletonMap("X-API-Key", apiKey) : Collections.emptyMap();
        printCancelReply(jobType, Network.get(cancelUrlPath, headers, CANCEL_JOB_TIMEOUT_MS), console);
      } catch (Exception e) {
        toConsole(Fragpipe.COLOR_RED, "Error cancelling " + jobType + " job: " + e.getMessage(), true, console);
      } finally {
        // Clear the sticky event after cancellation attempt
        clearStickyEvent.run();
      }
    });
    cancelThread.setName(jobType + "Cancellation");
    cancelThread.start();
  }

  /**
   * Prints how a cancel request went: the reply's status and each line of its body, or, when
   * {@link Network} sent nothing, that the request was not sent and why.
   */
  static void printCancelReply(String jobType, Optional<Network.Reply> maybeReply, TextConsole console) throws IOException {
    if (!maybeReply.isPresent()) {
      toConsole(Fragpipe.COLOR_RED, jobType + " job cancellation not sent: " + Edition.CURRENT.programTitle() + " runs without remote services.", true, console);
      return;
    }
    try (Network.Reply reply = maybeReply.get()) {
      int responseCode = reply.code();
      if (reply.isSuccessful()) {
        toConsole(Fragpipe.COLOR_BLACK, jobType + " job cancelled successfully (response code: " + responseCode + ")", true, console);
      } else {
        toConsole(Fragpipe.COLOR_RED, jobType + " job cancellation returned code: " + responseCode, true, console);
      }

      reply.bodyText().lines().forEach(line ->
          toConsole(Fragpipe.COLOR_BLACK, "  " + jobType + " cancel response: " + line, true, console));
    }
  }

  private void cancelPredictionJob(TextConsole console) {
    MessageTransferLearningJobInfo jobInfo = Bus.getStickyEvent(MessageTransferLearningJobInfo.class);
    
    if (jobInfo == null || jobInfo.jobType != JobType.PREDICTION || 
        !jobInfo.isRunning || jobInfo.url == null || jobInfo.jobId == null || 
        jobInfo.url.trim().isEmpty() || jobInfo.jobId.trim().isEmpty()) {
      return;
    }

    cancelJob(jobInfo.url, jobInfo.jobId, "Prediction", "/predict/cancel/", null, console,
        () -> Bus.postSticky(new MessageTransferLearningJobInfo(JobType.PREDICTION, null, null, false)));
  }

  private void cancelTrainingJob(TextConsole console) {
    MessageTransferLearningJobInfo jobInfo = Bus.getStickyEvent(MessageTransferLearningJobInfo.class);

    if (jobInfo == null || jobInfo.jobType != JobType.TRAINING ||
        !jobInfo.isRunning || jobInfo.url == null || jobInfo.jobId == null ||
        jobInfo.url.trim().isEmpty() || jobInfo.jobId.trim().isEmpty()) {
      return;
    }

    cancelJob(jobInfo.url, jobInfo.jobId, "Training", "/train/cancel/", null, console,
        () -> Bus.postSticky(new MessageTransferLearningJobInfo(JobType.TRAINING, null, null, false)));
  }

  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageKillAll m) {
    long notStarted = taskGroups.stream().mapToInt(List::size).sum();
    String msg = String.format("\n~~~~~~~~~~~~~~~~~~~~\nCancelling %d remaining tasks", notStarted);
    toConsole(Fragpipe.COLOR_RED_DARKEST, msg, true, m.console);

    try {
      cancelPredictionJob(m.console);
      cancelTrainingJob(m.console);
      stopAll();
      deleteTempFiles(); // try deleting old temp files
    } finally {
      // after attempting to stop all previous tasks, re-enable run button
      Bus.post(new MessageRunButtonEnabled(true));
    }
  }

  @Subscribe(threadMode = ThreadMode.BACKGROUND)
  public void on(MessageDeletePaths m) {
    log.debug("Delete Paths Message updated: {}", m.toDelete.isEmpty() ? "empty set" : m.toDelete);
  }

  public static synchronized void addFilesToDelete(Collection<Path> toDelete) {
    if (toDelete == null || toDelete.isEmpty()) {
      return;
    }
    MessageDeletePaths m = Bus.getStickyEvent(MessageDeletePaths.class);
    HashSet<Path> s = m != null ? new HashSet<>(m.toDelete) : new HashSet<>();
    s.addAll(toDelete);
    Bus.postSticky(new MessageDeletePaths(s));
  }
}
