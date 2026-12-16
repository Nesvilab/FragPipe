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

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.Executor;
import java.util.function.LongSupplier;
import java.util.stream.Collectors;
import org.nesvilab.fragpipe.runqueue.QueueEntry.Status;

/**
 * Runs the runs of a {@link RunQueueModel} one at a time, in order. Run adds a run and starts the
 * queue, and so does Queue again; a run that ends, whether it ran to the end or failed, starts the next waiting run, until
 * none waits or Stop stops the running run, which also stops the queue: the waiting runs then wait
 * for Run or {@link #start() Start}. Runs added otherwise (loaded from a job file, or put back by an
 * undo) wait until the queue runs.
 * <p>
 * How a run is started, stopped and followed is the {@link Launcher}'s; it reports how each run went.
 * Everything else happens on the queue's thread (the Swing event thread in the GUI): the public
 * methods are called on it, and the launcher's reports are passed to it.
 */
public final class RunQueue {

  /** Starts and stops the runs of the queue. */
  public interface Launcher {

    /**
     * Starts the run of {@code entry}, without waiting for it: what it does takes a while, and a
     * run in this window can ask questions first. Reports how the run went, once, to
     * {@link RunQueue#succeeded}, {@link RunQueue#failed}, {@link RunQueue#notStarted} or
     * {@link RunQueue#blocked}, from any thread; reports nothing for a run that {@link #stop} stopped.
     */
    void launch(QueueEntry entry, RunQueue queue);

    /** Stops the run of {@code entry} (null when no run of the queue is running: stops any run). */
    void stop(QueueEntry entry);

    /**
     * Whether the run of {@code entry} has written all its results, and only its log and summary
     * report are left: closing FragPipe then leaves no part of it to run again.
     */
    default boolean resultsWritten(QueueEntry entry) {
      return false;
    }

    /**
     * Called by Stop before it {@link #stop stops} the running run of {@code entry}: whether the run has
     * written all its results ({@link #resultsWritten}), which then ends as done. If it has not, it does
     * not after this either, so that Stop and the run agree on how it ended.
     */
    default boolean stopKeepsResults(QueueEntry entry) {
      return false;
    }
  }

  private final RunQueueModel model;
  private final Launcher launcher;
  private final Executor queueThread;
  private final LongSupplier clock;
  private final List<Runnable> listeners = new ArrayList<>();
  private QueueEntry current;
  private boolean stopped;

  /**
   * @param queueThread runs the launcher's reports on the queue's thread
   * @param clock the time now, in ms since the epoch
   */
  public RunQueue(RunQueueModel model, Launcher launcher, Executor queueThread, LongSupplier clock) {
    this.model = model;
    this.launcher = launcher;
    this.queueThread = queueThread;
    this.clock = clock;
  }

  public RunQueueModel model() {
    return model;
  }

  /** Called whenever a run starts or ends, or the queue stops or starts. */
  public void addListener(Runnable listener) {
    listeners.add(listener);
  }

  /** The run of the queue that is running, or being started; null if none is. */
  public QueueEntry current() {
    return current;
  }

  public boolean isBusy() {
    return current != null;
  }

  /**
   * The runs that closing FragPipe now would leave unfinished, in order: the waiting runs, and the running run,
   * unless it has written all its results and only writes its summary report.
   */
  public List<QueueEntry> unfinished() {
    return model.entries().stream()
        .filter(e -> !e.status().isFinished() && !(e == current && launcher.resultsWritten(e)))
        .collect(Collectors.toList());
  }

  /** Whether the running run has written all its results, and only writes its summary report. */
  public boolean writesOnlyItsReport() {
    return current != null && launcher.resultsWritten(current);
  }

  /** Whether Stop stopped the queue, and no Run or Start has started it since. */
  public boolean isStopped() {
    return stopped;
  }

  /** Whether Run would start a run in this window: no run of the queue runs, and none waits. */
  public boolean wouldRunInWindow() {
    return current == null && !model.hasQueued();
  }

  /** Run with nothing to run ({@link #wouldRunInWindow()}): adds the run in this window {@code entry} and starts it. */
  public void runInWindow(QueueEntry entry) {
    if (!entry.runsInWindow()) {
      throw new IllegalArgumentException("Not a run in this window: " + entry);
    }
    if (!wouldRunInWindow()) {
      throw new IllegalStateException("A run of the queue runs or waits: add the run instead");
    }
    stopped = false;
    model.add(entry);
    start(entry);
  }

  /** Run during another run, or with runs waiting: adds {@code entry} last, and starts the queue. */
  public void addAndRun(QueueEntry entry) {
    model.add(entry);
    start();
  }

  /**
   * Queue again: adds {@code entries} last, and starts the queue, as Run does, so that they run once the runs before
   * them have run, and at once on a queue that runs nothing.
   */
  public void addAndRun(List<QueueEntry> entries) {
    model.addAll(entries);
    start();
  }

  /** Adds {@code entries} last; they run once the queue runs. */
  public void add(List<QueueEntry> entries) {
    model.addAll(entries);
    changed();
  }

  /**
   * Resume and Restart: {@code again} run the runs {@code runs} again, in their place, before the runs
   * that wait, and the queue starts. A run of {@code runs} that is running is stopped first; the others
   * have ended. {@code again} are waiting runs, one for each of {@code runs}.
   */
  public void runAgain(List<QueueEntry> runs, List<QueueEntry> again) {
    if (runs.size() != again.size()) {
      throw new IllegalArgumentException(runs.size() + " runs, but " + again.size() + " to run them again");
    }
    if (current != null && runs.contains(current)) {
      stop(); // it ends as stopped; the queue starts again below
    }
    model.replaceToRunNext(runs, again);
    start();
  }

  /** Starts the next waiting run, unless a run of the queue is running. */
  public void start() {
    stopped = false;
    advance();
  }

  /**
   * Stop: stops the running run of the queue and the queue, which starts no more runs until Run or
   * Start. Without a run of the queue, stops whatever run is running, such as a Downstream run.
   */
  public void stop() {
    final QueueEntry stopping = current;
    stopped = true;
    if (stopping != null) {
      // a run stopped as it writes its summary report has all its results: it ran to the end
      end(stopping, launcher.stopKeepsResults(stopping) ? Status.DONE : Status.STOPPED, null);
    } else {
      changed();
    }
    launcher.stop(stopping);
  }

  // ---- the launcher's reports, from any thread ----

  /** The run of {@code entry} ran to the end. */
  public void succeeded(QueueEntry entry) {
    queueThread.execute(() -> ended(entry, Status.DONE, null));
  }

  /** The run of {@code entry} failed; {@code note} says why, if not the run's log. */
  public void failed(QueueEntry entry, String note) {
    queueThread.execute(() -> ended(entry, Status.FAILED, note));
  }

  /**
   * The run in this window of {@code entry} was not started after all: its settings were not
   * accepted, or a question about them was answered no. It leaves the queue, which goes on.
   */
  public void notStarted(QueueEntry entry) {
    queueThread.execute(() -> {
      if (entry != current) {
        return; // stopped meanwhile: it stays, as stopped
      }
      current = null;
      model.discard(entry);
      changed();
      if (!stopped) {
        advance();
      }
    });
  }

  /**
   * The run of {@code entry} could not start, as another run that is not the queue's is running (a
   * Downstream run): it waits again, and the queue stops.
   */
  public void blocked(QueueEntry entry) {
    queueThread.execute(() -> {
      if (entry != current) {
        return;
      }
      current = null;
      stopped = true;
      entry.requeued();
      model.changed(entry);
      changed();
    });
  }

  // ---- inside ----

  private void ended(QueueEntry entry, Status status, String note) {
    if (entry != current) {
      return; // stopped already, or reported twice
    }
    end(entry, status, note);
    if (!stopped) {
      advance();
    }
  }

  private void end(QueueEntry entry, Status status, String note) {
    entry.ended(status, clock.getAsLong(), note);
    current = null;
    model.changed(entry);
    changed();
  }

  private void advance() {
    if (current != null) {
      return;
    }
    final QueueEntry next = model.firstQueued();
    if (next == null) {
      changed();
      return;
    }
    start(next);
  }

  private void start(QueueEntry entry) {
    current = entry;
    entry.started(clock.getAsLong());
    model.changed(entry);
    changed();
    launcher.launch(entry, this);
  }

  private void changed() {
    for (Runnable listener : listeners) {
      listener.run();
    }
  }
}
