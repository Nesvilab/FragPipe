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

import java.nio.file.Path;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;
import org.nesvilab.utils.swing.TextConsole;

/** One run, from the start of its configuration until it is stopped or ends; then it starts no more tools. */
public final class RunToken {

  private static final AtomicLong nextId = new AtomicLong(1);

  final long id;
  final TextConsole console;
  private volatile Path workDir; // where the log is saved on a failure or a Stop
  private final AtomicBoolean cancelled = new AtomicBoolean(false);
  private static final int RUNNING = 0;
  private static final int RESULTS_WRITTEN = 1; // every step has ended: only the log and the summary report are left
  private static final int STOPPED_FIRST = 2; // Stop came before the results were written
  private final AtomicInteger stage = new AtomicInteger(RUNNING);
  private final AtomicBoolean stoppedLogClaimed = new AtomicBoolean(false);

  public RunToken() {
    this(null);
  }

  RunToken(TextConsole console) {
    this.id = nextId.getAndIncrement();
    this.console = console;
  }

  public boolean isCancelled() {
    return cancelled.get();
  }

  /** Returns whether this call cancelled the run, rather than an earlier one. */
  boolean cancel() {
    return cancelled.compareAndSet(false, true);
  }

  public Path getWorkDir() {
    return workDir;
  }

  public void setWorkDir(Path workDir) {
    this.workDir = workDir;
  }

  /**
   * Whether every step has ended, so that only the run's log and its summary report are left: a Stop
   * then stops the report, the run ran to the end, and the finalizer writes its one log.
   */
  public boolean resultsWritten() {
    return stage.get() == RESULTS_WRITTEN;
  }

  /**
   * Every step has ended: returns true, unless a Stop came first ({@link #stopKeepsResults}), which then
   * saves the log, and the run writes no summary report.
   */
  public boolean markResultsWritten() {
    return stage.compareAndSet(RUNNING, RESULTS_WRITTEN);
  }

  /**
   * For Stop, before it stops the run: whether the run had written all its results ({@link #resultsWritten}).
   * If it had not, it never says so after this, so that Stop and the run agree on which of them saves the log.
   */
  public boolean stopKeepsResults() {
    stage.compareAndSet(RUNNING, STOPPED_FIRST);
    return resultsWritten();
  }

  /**
   * Whether this call is the one to save the log of a run that Stop stopped before it had written its
   * results: Stop, or the run itself, when it ended just as Stop came and Stop no longer finds it running.
   */
  public boolean claimStoppedLog() {
    return stoppedLogClaimed.compareAndSet(false, true);
  }

  @Override
  public String toString() {
    return "run " + id + (isCancelled() ? " (ended)" : "");
  }
}
