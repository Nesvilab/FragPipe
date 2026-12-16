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

import java.nio.file.Path;
import java.util.Objects;
import org.nesvilab.fragpipe.util.BatchRun;

/**
 * One run in the Run tab's queue, shown by its output folder. A run either runs in this window, from
 * the settings the GUI had when Run was pressed with nothing else to run, or as a headless FragPipe
 * that runs a {@link BatchRun job}: a snapshot of the settings saved when Run was pressed during
 * another run, or a job loaded from a job file. Its status and times change only on the queue's
 * thread (the Swing event thread in the GUI).
 */
public final class QueueEntry {

  public enum Status {
    QUEUED("Queued"), RUNNING("Running"), DONE("Done"), FAILED("Failed"), STOPPED("Stopped");

    public final String label;

    Status(String label) {
      this.label = label;
    }

    /** Whether the run has ended: it ran to the end, failed or was stopped. */
    public boolean isFinished() {
      return this == DONE || this == FAILED || this == STOPPED;
    }
  }

  private final Path outputDir;
  private final BatchRun job;
  private final boolean resumes;
  private Status status = Status.QUEUED;
  private long startedMillis;
  private long endedMillis;
  private String note;

  private QueueEntry(Path outputDir, BatchRun job, boolean resumes) {
    this.outputDir = Objects.requireNonNull(outputDir).toAbsolutePath().normalize();
    this.job = job;
    this.resumes = resumes;
  }

  /** A run in this window, of the GUI's settings, writing into {@code outputDir}. */
  public static QueueEntry inWindow(Path outputDir) {
    return new QueueEntry(outputDir, null, false);
  }

  /** A headless run of {@code job}. */
  public static QueueEntry headless(BatchRun job) {
    return new QueueEntry(job.outputPath, job, false);
  }

  /**
   * A headless run of {@code job} that resumes the run before it in its output folder: it skips the
   * steps that run finished ({@link org.nesvilab.fragpipe.process.RunProgress}).
   */
  public static QueueEntry resuming(BatchRun job) {
    return new QueueEntry(job.outputPath, job, true);
  }

  /** A headless run of {@code job}, waiting again since FragPipe started; {@code note} says how it got here. */
  public static QueueEntry restored(BatchRun job, String note) {
    return restored(job, note, false);
  }

  /** As {@link #restored(BatchRun, String)}; with {@code resumes}, a run that {@link #resuming resumes}. */
  public static QueueEntry restored(BatchRun job, String note, boolean resumes) {
    final QueueEntry e = new QueueEntry(job.outputPath, job, resumes);
    e.note = note;
    return e;
  }

  public Path outputDir() {
    return outputDir;
  }

  /** The job a headless run runs; null for a run in this window, whose job is the {@code fragpipe.job} it saves in its output folder. */
  public BatchRun job() {
    return job;
  }

  public boolean runsInWindow() {
    return job == null;
  }

  /** Whether the run resumes the run before it in its output folder, skipping the steps that run finished. */
  public boolean resumes() {
    return resumes;
  }

  public Status status() {
    return status;
  }

  /** When the run started, in ms since the epoch; 0 if it has not. */
  public long startedMillis() {
    return startedMillis;
  }

  /** When the run ended, in ms since the epoch; 0 if it has not. */
  public long endedMillis() {
    return endedMillis;
  }

  /** What the queue knows about the run: why it failed or did not start, or how a waiting run got back in the queue; else null. */
  public String note() {
    return note;
  }

  void started(long nowMillis) {
    status = Status.RUNNING;
    startedMillis = nowMillis;
    endedMillis = 0;
    note = null;
  }

  void ended(Status status, long nowMillis, String note) {
    if (!status.isFinished()) {
      throw new IllegalArgumentException("Not a status a run ends with: " + status);
    }
    this.status = status;
    this.endedMillis = nowMillis;
    this.note = note;
  }

  /** Back to waiting, for a run that could not start yet. */
  void requeued() {
    status = Status.QUEUED;
    startedMillis = 0;
    endedMillis = 0;
  }

  /** How long the run ran, or has run so far; 0 before it starts. */
  public long elapsedMillis(long nowMillis) {
    if (startedMillis == 0) {
      return 0;
    }
    return Math.max(0, (endedMillis == 0 ? nowMillis : endedMillis) - startedMillis);
  }

  @Override
  public String toString() {
    return status.label + " " + outputDir + (runsInWindow() ? " (in window)" : "") + (resumes ? " (resumes)" : "");
  }
}
