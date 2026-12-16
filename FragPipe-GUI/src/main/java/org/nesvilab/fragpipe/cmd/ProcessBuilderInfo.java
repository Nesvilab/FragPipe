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

import static org.nesvilab.fragpipe.messages.MessagePrintToConsole.toConsole;

import java.awt.Color;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.function.BiConsumer;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.BackgroundQueue;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.messages.MessageRunFailed;
import org.nesvilab.fragpipe.messages.MessageKillAll;
import org.nesvilab.fragpipe.messages.MessageKillAll.REASON;
import org.nesvilab.fragpipe.messages.MessageSaveLog;
import org.nesvilab.fragpipe.messages.MessageTransferLearningJobInfo;
import org.nesvilab.fragpipe.messages.MessageTransferLearningJobInfo.JobType;
import org.nesvilab.fragpipe.process.ProcessResult;
import org.nesvilab.fragpipe.process.RunToken;
import org.nesvilab.fragpipe.process.ToolProcessRegistry;
import org.nesvilab.fragpipe.tools.transferlearning.PredictionServerPanel;
import org.nesvilab.utils.swing.TextConsole;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

public class ProcessBuilderInfo {

  private static final Logger log = LoggerFactory.getLogger(ProcessBuilderInfo.class);
  private static final Pattern JOB_ID_PATTERN = Pattern.compile("(?i)Job ID:\\s*([a-f0-9-]+)");
  
  public final ProcessBuilder pb;
  public final String name;
  public final String fnStdout;
  public final String fnStderr;
  public final String parallelGroup;
  public final boolean ignoreNonZeroExit;
  public static final String GROUP_SEQUENTIAL = "SEQUENTIAL EXECUTION";

  public ProcessBuilderInfo(ProcessBuilder pb, String name, String fnStdout,
      String fnStderr, String parallelGroup) {
    this(pb, name, fnStdout, fnStderr, parallelGroup, false);
  }

  public ProcessBuilderInfo(ProcessBuilder pb, String name, String fnStdout,
      String fnStderr, String parallelGroup, boolean ignoreNonZeroExit) {
    this.pb = pb;
    this.name = name;
    this.fnStdout = fnStdout;
    this.fnStderr = fnStderr;
    this.parallelGroup = parallelGroup;
    this.ignoreNonZeroExit = ignoreNonZeroExit;
  }

  public static List<String> getMaskedCommand(List<String> command) {
    List<String> cmdList = new ArrayList<>(command);
    for (int i = 0; i < cmdList.size() - 1; i++) {
      if (cmdList.get(i).equals("--api-key")) {
        cmdList.set(i + 1, "********");
      }
    }
    return cmdList;
  }

  /**
   * The prediction server job a step prints the ID of, for Stop to cancel; null for any other step.
   * Matched on the exact step name, so another tool's prediction step (e.g. FragNovo's) is not taken
   * for one.
   */
  private static JobType serverJobType(String stepName) {
    if (CmdTransferLearning.STEP_PREDICTION.equals(stepName)) {
      return JobType.PREDICTION;
    }
    if (CmdTransferLearning.STEP_TRAINING.equals(stepName)) {
      return JobType.TRAINING;
    }
    return null;
  }

  private static void parseAndStoreJobId(String output, JobType jobType) {
    if (output == null || output.isEmpty()) {
      return;
    }
    
    Matcher matcher = JOB_ID_PATTERN.matcher(output);
    if (matcher.find()) {
      String jobId = matcher.group(1);
      
      String url = null;
      try {
        PredictionServerPanel panel = Bus.getStickyEvent(PredictionServerPanel.class);
        if (panel != null) {
          String credentialPath = panel.getCredentialPath();
          if (credentialPath != null && !credentialPath.isEmpty()) {
            try {
              CmdTransferLearning.Credential credential = CmdTransferLearning.parseCredential(credentialPath);
              url = credential.url;
            } catch (Exception e) {
              log.warn("Failed to read the credential file to get URL for job tracking: " + e.getMessage());
            }
          }
        }
      } catch (Exception e) {
        throw new RuntimeException("Could not retrieve URL from PredictionServerPanel: " + e.getMessage());
      }
      
      if (jobId != null && url != null && !url.trim().isEmpty()) {
        Bus.postSticky(new MessageTransferLearningJobInfo(jobType, url, jobId, true));
      } else {
        throw new RuntimeException("Found job ID " + jobId + " but URL is not available or empty");
      }
    }
  }

  private static void markJobAsNotRunning(JobType jobType) {
    MessageTransferLearningJobInfo jobInfo = Bus.getStickyEvent(MessageTransferLearningJobInfo.class);
    if (jobInfo != null && jobInfo.jobType == jobType && jobInfo.url != null && jobInfo.jobId != null && jobInfo.isRunning) {
      Bus.postSticky(new MessageTransferLearningJobInfo(jobType, jobInfo.url, jobInfo.jobId, false));
    }
  }

  /** A tool or task of {@code run} failed: stops every run, saves the log (a headless run closes it) and tells the Run tab's queue. */
  public static void stopRun(REASON reason, Path logDir, TextConsole console, RunToken run) {
    Bus.post(new MessageKillAll(reason, console));
    if (Fragpipe.headless) {
      // The log has been written incrementally to disk during the run; just flush+close it, once the
      // console has printed what came before.
      BackgroundQueue.awaitQueued();
      if (Fragpipe.streamingLog != null) {
        Fragpipe.streamingLog.finish();
      }
      Fragpipe.headlessLogSaved = true;
    } else if (logDir != null && Files.isDirectory(logDir)) {
      Bus.post(MessageSaveLog.saveInDir(logDir, console));
    }
    Bus.post(new MessageRunFailed(console, run));  // to notify the Run tab's queue, if applicable
  }

  public static Runnable toRunnable(final ProcessBuilderInfo pbi, final Path wdPath, BiConsumer<ProcessBuilderInfo, TextConsole> pbiPrinter, TextConsole console, boolean isDownstream, final RunToken run) {
    return toRunnable(pbi, wdPath, pbiPrinter, console, isDownstream, run, null);
  }

  /**
   * As {@link #toRunnable(ProcessBuilderInfo, Path, BiConsumer, TextConsole, boolean, RunToken)}, and
   * runs {@code onSuccess}, if not null, once the tool has ended without stopping the run: with exit
   * code 0, or a non-fatal tool ({@link #ignoreNonZeroExit}) whatever its end. The run's stop, which a
   * failed tool starts, is not done when the task returns: {@code onSuccess} is how to know it succeeded.
   */
  public static Runnable toRunnable(final ProcessBuilderInfo pbi, final Path wdPath, BiConsumer<ProcessBuilderInfo, TextConsole> pbiPrinter, TextConsole console, boolean isDownstream, final RunToken run, Runnable onSuccess) {
    return () -> {
      if (runTool(pbi, wdPath, pbiPrinter, console, run) && onSuccess != null) {
        onSuccess.run();
      }
    };
  }

  /** Runs the tool of {@code pbi} for {@code run}; returns whether it ended without stopping the run. */
  private static boolean runTool(final ProcessBuilderInfo pbi, final Path wdPath, BiConsumer<ProcessBuilderInfo, TextConsole> pbiPrinter, TextConsole console, final RunToken run) {
    final ProcessResult pr = new ProcessResult(pbi);
    Process started = null;
    boolean stopped = false;
    boolean succeeded = false;
    try {
      log.debug("Starting: {}", pbi.name);
      if (pbiPrinter != null) {
        pbiPrinter.accept(pbi, console);
      }
      // checks the run again, and kills the tool at once if the run was stopped as it started
      started = ToolProcessRegistry.get().start(run, pr::start);
      if (started == null) {
        return false; // the run was stopped
      }
      log.debug("Started: {}", pbi.name);
    } catch (IOException e) {
      try {
        pr.close();
      } catch (Exception ex) {
        log.error("Error closing redirected std/err streams from external process", ex);
      }
      if (run.isCancelled()) {
        return false; // e.g. a stop deleted the tool's dir: not a failure
      }
      if (pbi.ignoreNonZeroExit) {
        // Steps flagged non-fatal (e.g. the cosmetic DIA-NN plotting step, whose helper
        // executable is not shipped with every DIA-NN release) must not stop the whole run when
        // they cannot even be launched - just skip them.
        log.warn("Could not start non-fatal process: " + pbi.name + ", skipping it", e);
        toConsole(Fragpipe.COLOR_RED, "WARNING: Could not start process '" + pbi.name + "' (" + e.getMessage() + "), but it is non-fatal. Continuing.", true, console);
        return true;
      }
      log.error("Error while starting process: " + pbi.name + ", stopping", e);
      toConsole(Fragpipe.COLOR_RED, "Could not start process '" + pbi.name + "': " + e.getMessage() + "\nStopping", true, console);
      stopRun(REASON.CANT_START_PROCESS, wdPath, console, run);

      if (Fragpipe.headless) {
        System.exit(1);
      }
      return false;
    }

    // main loop reading process' output
    try {
      if (pbi.name.equalsIgnoreCase("peptideprophet") || pbi.name.equalsIgnoreCase("writesubmzml")) {
        toConsole(Fragpipe.COLOR_BLACK, "Please wait. " + pbi.name + " is running. It can take a long time.", true, console);
      }

      StringBuilder sbBuffer = new StringBuilder();
      // sleepTime difference is a kludge to avoid queued runs (i.e., headless but run via GUI) from exiting during param printing (without doing the actual run) when the param printing takes a long time (e.g., with a very large glycan database)
      long sleepTime = pbi.name.equalsIgnoreCase(CmdBatch.NAME) ? 40L : 200L;
      while (true) {
        Thread.sleep(sleepTime);
        // read before the polls, so they read the last of a tool that has exited
        final boolean alive = started.isAlive();
        final byte[] pollErr = pr.pollStdErr();
        if (pollErr != null && pollErr.length > 0) {
          if (pbi.name.equalsIgnoreCase("peptideprophet")) {
            String errStr = (new String(pollErr, StandardCharsets.UTF_8)).replaceAll("WARNING: CANNOT correct data file[^\r\n]+[\r\n]+", "").replaceAll("WARNING: cannot open data file[^\r\n]+[\r\n]+", "");
            sbBuffer.append(errStr);
          } else if (pbi.name.equalsIgnoreCase("writesubmzml")) {
            sbBuffer.append(new String(pollErr, StandardCharsets.UTF_8));
          } else {
            String errStr = pr.appendErr(pollErr);
            toConsole(null, errStr, false, console);
          }
        }

        final byte[] pollOut = pr.pollStdOut();
        if (pollOut != null && pollOut.length > 0) {
          if (pbi.name.equalsIgnoreCase("peptideprophet") || pbi.name.equalsIgnoreCase("writesubmzml")) {
            sbBuffer.append(new String(pollOut, StandardCharsets.UTF_8));
          } else {
            String outStr = pr.appendOut(pollOut);
            toConsole(null, outStr, false, console);
            
            final JobType serverJob = serverJobType(pbi.name);
            if (serverJob != null) {
              parseAndStoreJobId(outStr, serverJob);
            }
          }
        }

        if (alive) {
          continue;
        }

        if (run.isCancelled()) {
          stopped = true; // killed by a stop, not failed
          break;
        }

        if (pbi.name.equalsIgnoreCase("peptideprophet") || pbi.name.equalsIgnoreCase("writesubmzml")) {
          pr.appendOut(sbBuffer.toString().getBytes(StandardCharsets.UTF_8));
          toConsole(null, sbBuffer.toString(), false, console);
        }

        // On Windows, isAlive() and exitValue() report the exit as soon as the exit code is set, but the
        // process's memory is released later, when its handle is signaled; for a tool with a large heap this
        // can take tens of seconds. Starting the next memory-hungry tool before then can exceed the commit
        // limit (e.g., IonQuant crashing with "The paging file is too small" when started right after GlycoShepherd).
        // The untimed waitFor() waits on the handle. waitFor(timeout) returns once the exit code is set, so it
        // would not help here.
        final long waitStart = System.nanoTime();
        started.waitFor();
        final long waitedMs = (System.nanoTime() - waitStart) / 1_000_000;
        if (waitedMs >= 2000) {
          toConsole(Fragpipe.COLOR_BLACK, String.format(Locale.ROOT, "Waited %.1f s for the operating system to release the memory used by '%s'.", waitedMs / 1000.0, pbi.name), true, console);
        }

        try {
          log.debug("Checking exit value: {}", pbi.name);
          final int exitValue = started.exitValue();
          log.debug("Exit value '{}': {}", exitValue, pbi.name);
          Color c = exitValue == 0 ? Fragpipe.COLOR_GREEN_DARKER : Fragpipe.COLOR_RED;
          String msg = String.format(Locale.ROOT, "Process '%s' finished, exit code: %d\n", pbi.name, exitValue);
          toConsole(c, msg, false, console);
          if (exitValue != 0) {
            if (pbi.ignoreNonZeroExit) {
              toConsole(Fragpipe.COLOR_RED, "WARNING: Process '" + pbi.name + "' returned non-zero exit code (" + exitValue + "), but is non-fatal. Continuing.", true, console);
              succeeded = true;
              break;
            }
            log.debug("Exit value not zero, killing all processes");
            toConsole(Fragpipe.COLOR_RED, "Process returned non-zero exit code, stopping", true, console);
            stopRun(REASON.NON_ZERO_RETURN_FROM_PROCESS, wdPath, console, run);
            break;
          }
          succeeded = true;
        } catch (IllegalThreadStateException ex) {
          log.warn("Checking for exit value when subprocess was not alive threw exception.");
        }
        break;
      }
    } catch (IOException | RuntimeException e) {
      stopped = run.isCancelled(); // e.g. the pipe of a tool killed by a stop
      if (!stopped && pbi.ignoreNonZeroExit) { // a non-fatal step, as when it cannot be started
        log.warn("Error while reading the output of non-fatal process " + pbi.name + ", skipping it", e);
        toConsole(Fragpipe.COLOR_RED, "WARNING: Error while reading the output of process '" + pbi.name + "' (" + e + "), but it is non-fatal. Continuing.", true, console);
        succeeded = true;
      } else if (!stopped) {
        log.error("Error while reading the output of process " + pbi.name + ", stopping", e);
        toConsole(Fragpipe.COLOR_RED, "Error while reading the output of process '" + pbi.name + "': " + e + "\nStopping", true, console);
        stopRun(REASON.NO_REASON, wdPath, console, run);
        if (Fragpipe.headless) {
          System.exit(1);
        }
      }
    } catch (InterruptedException e) {
      // graceful stop request
      stopped = true;
      String msg = "Processing interrupted, stopping " + pbi.name;
      log.debug(msg, e);
      toConsole(Fragpipe.COLOR_RED_DARKEST, msg, true, console);
      // all the cleanup is done in the final block
    } finally {
      final JobType serverJob = serverJobType(pbi.name);
      if (serverJob != null) {
        markJobAsNotRunning(serverJob);
      }
      
      // grab the exit code of the process to use for System.exit() if operating in headless mode
      int overallExitCode = 0;
      try {
        // Steps flagged ignoreNonZeroExit (e.g. the cosmetic dia-nn-plotter.exe PDF step, which can
        // fail to load one of its bundled runtime DLLs) are non-fatal: the main loop above already
        // logged a warning and continued, so a non-zero exit here must NOT trigger the headless
        // System.exit.
        if (started != null && !started.isAlive() && started.exitValue() != 0 && !pbi.ignoreNonZeroExit) {
          overallExitCode = started.exitValue();
        }
      } catch (Exception ex) {
        log.debug("Could not get the exit code: {}", ex.getMessage());
      }
      // in the end whatever happens always try to kill the process
      if (started != null && started.isAlive()) {
        log.debug("Killing underlying external process (and any descendants)");
        // Capture descendants before destroying the parent (destroying it can reparent/detach
        // them), so processes a tool spawns - e.g. the TPP programs Philosopher runs - are not
        // left orphaned on a stop/kill.
        ToolProcessRegistry.killTree(started);
        if (!pbi.ignoreNonZeroExit) {
          overallExitCode = 1;
        }
      }
      if (started != null) {
        ToolProcessRegistry.get().unregister(started);
      }
      try {
        pr.close();
      } catch (Exception e) {
        log.error("Error closing redirected std/err streams from external process", e);
      }
      // a stopped task leaves the exit to the failed task or the JVM exit under way
      if (Fragpipe.headless && overallExitCode != 0 && !stopped) {
        System.exit(overallExitCode);
      }
    }
    return succeeded && !run.isCancelled();
  }
}
