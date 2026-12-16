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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertSame;
import static org.junit.Assert.assertTrue;

import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.atomic.AtomicLong;
import org.junit.Test;
import org.nesvilab.fragpipe.runqueue.QueueEntry.Status;
import org.nesvilab.fragpipe.util.BatchRun;

/**
 * The queue runs its runs one at a time, in order: the next starts when a run ends, whether it ran
 * to the end or failed, and Stop stops the running run and the queue. Replayed with a launcher that
 * only records what it is asked, and reports what the test says.
 */
public class RunQueueTest {

  private final AtomicLong now = new AtomicLong(1_000);
  private final RunQueueModel model = new RunQueueModel(now::get);
  private final FakeLauncher launcher = new FakeLauncher();
  private final RunQueue queue = new RunQueue(model, launcher, Runnable::run, now::get);

  private static final class FakeLauncher implements RunQueue.Launcher {
    final List<QueueEntry> launched = new ArrayList<>();
    final List<QueueEntry> stopped = new ArrayList<>();
    /** The runs that have written their results, and only write their summary report. */
    final List<QueueEntry> resultsWritten = new ArrayList<>();

    @Override
    public void launch(QueueEntry entry, RunQueue queue) {
      launched.add(entry);
    }

    @Override
    public void stop(QueueEntry entry) {
      stopped.add(entry);
    }

    @Override
    public boolean resultsWritten(QueueEntry entry) {
      return resultsWritten.contains(entry);
    }

    @Override
    public boolean stopKeepsResults(QueueEntry entry) {
      return resultsWritten.contains(entry);
    }
  }

  private static QueueEntry inWindow(String name) {
    return QueueEntry.inWindow(Paths.get("out", name));
  }

  private static QueueEntry headless(String name) {
    return QueueEntry.headless(new BatchRun(name, "w.workflow", "m.fp-manifest", Paths.get("out", name).toString(), "", "", 0, 0));
  }

  @Test
  public void runWithNothingToRunStartsTheRunInThisWindowAtOnce() {
    assertTrue(queue.wouldRunInWindow());
    final QueueEntry a = inWindow("a");

    queue.runInWindow(a);

    assertEquals(Collections.singletonList(a), launcher.launched);
    assertSame(a, queue.current());
    assertEquals(Status.RUNNING, a.status());
    assertEquals(1_000, a.startedMillis());
    assertFalse("a run of the queue runs: Run adds the next run", queue.wouldRunInWindow());
  }

  @Test
  public void runsAddedDuringARunStartInOrderAsEachEndsEvenIfOneFails() {
    final QueueEntry a = inWindow("a");
    final QueueEntry b = headless("b");
    final QueueEntry c = headless("c");
    queue.runInWindow(a);
    queue.addAndRun(b);
    queue.addAndRun(c);
    assertEquals("one run at a time", Collections.singletonList(a), launcher.launched);
    assertEquals(Status.QUEUED, b.status());

    now.set(5_000);
    queue.succeeded(a);
    assertEquals(Status.DONE, a.status());
    assertEquals(4_000, a.elapsedMillis(now.get()));
    assertEquals(Arrays.asList(a, b), launcher.launched);

    queue.failed(b, "why");
    assertEquals(Status.FAILED, b.status());
    assertEquals("why", b.note());
    assertEquals("a failed run does not stop the queue", Arrays.asList(a, b, c), launcher.launched);

    queue.succeeded(c);
    assertNull(queue.current());
    assertFalse(queue.isBusy());
    assertTrue("nothing waits any more: the next Run runs in this window", queue.wouldRunInWindow());
  }

  @Test
  public void stopStopsTheRunningRunAndTheQueueUntilStart() {
    final QueueEntry a = inWindow("a");
    final QueueEntry b = headless("b");
    queue.runInWindow(a);
    queue.addAndRun(b);

    queue.stop();

    assertEquals(Status.STOPPED, a.status());
    assertEquals(Collections.singletonList(a), launcher.stopped);
    assertEquals(Status.QUEUED, b.status());
    assertEquals("the waiting run waits", Collections.singletonList(a), launcher.launched);
    assertTrue(queue.isStopped());

    queue.succeeded(a); // the stopped run's late report
    assertEquals(Status.STOPPED, a.status());
    assertEquals(Collections.singletonList(a), launcher.launched);

    queue.start();
    assertEquals(Arrays.asList(a, b), launcher.launched);
    assertFalse(queue.isStopped());
  }

  /** Stop as a run writes its summary report stops the report and the queue; the run has all its results. */
  @Test
  public void aRunStoppedAsItWritesItsSummaryReportEndsAsDone() {
    final QueueEntry a = inWindow("a");
    final QueueEntry b = headless("b");
    queue.runInWindow(a);
    queue.addAndRun(b);
    launcher.resultsWritten.add(a);

    queue.stop();

    assertEquals(Status.DONE, a.status());
    assertEquals(Collections.singletonList(a), launcher.stopped);
    assertEquals("the queue stops all the same", Status.QUEUED, b.status());
    assertTrue(queue.isStopped());
    assertEquals(Collections.singletonList(a), launcher.launched);
  }

  /** Closing FragPipe as a run writes its summary report leaves only the waiting runs to run again. */
  @Test
  public void aRunThatWritesItsSummaryReportIsNotLeftUnfinished() {
    final QueueEntry a = inWindow("a");
    final QueueEntry b = headless("b");
    queue.runInWindow(a);
    queue.addAndRun(b);
    assertEquals(Arrays.asList(a, b), queue.unfinished());
    assertFalse(queue.writesOnlyItsReport());

    launcher.resultsWritten.add(a);

    assertEquals(Collections.singletonList(b), queue.unfinished());
    assertTrue(queue.writesOnlyItsReport());
  }

  @Test
  public void runWithRunsWaitingAddsTheRunLastAndStartsTheWaitingRunsFirst() {
    final QueueEntry a = inWindow("a");
    final QueueEntry b = headless("b");
    queue.runInWindow(a);
    queue.addAndRun(b);
    queue.stop();
    assertFalse("a run waits: Run adds the run behind it", queue.wouldRunInWindow());

    final QueueEntry c = headless("c");
    queue.addAndRun(c);

    assertEquals(Arrays.asList(a, b), launcher.launched);
    assertEquals(Status.QUEUED, c.status());
    assertEquals(Arrays.asList(a, b, c), model.entries());
  }

  @Test
  public void aRunInThisWindowThatDoesNotStartLeavesTheQueueWhichGoesOn() {
    final QueueEntry a = inWindow("a");
    final QueueEntry b = headless("b");
    queue.runInWindow(a);
    queue.addAndRun(b);

    queue.notStarted(a);

    assertEquals("it never ran", Collections.singletonList(b), model.entries());
    assertFalse("nor can it be put back", model.canUndoRemove());
    assertEquals(Arrays.asList(a, b), launcher.launched);
  }

  @Test
  public void aRunStoppedWhileItStartsStaysStopped() {
    final QueueEntry a = inWindow("a");
    queue.runInWindow(a);
    queue.stop();

    queue.notStarted(a);

    assertEquals(Collections.singletonList(a), model.entries());
    assertEquals(Status.STOPPED, a.status());
  }

  @Test
  public void aRunThatCannotStartForAnotherRunWaitsAndTheQueueStops() {
    final QueueEntry h = headless("h");
    queue.addAndRun(h);
    assertSame(h, queue.current());

    queue.blocked(h);

    assertEquals(Status.QUEUED, h.status());
    assertEquals(0, h.startedMillis());
    assertNull(queue.current());
    assertTrue(queue.isStopped());
    queue.start();
    assertEquals(Arrays.asList(h, h), launcher.launched);
  }

  @Test
  public void loadedRunsWaitUntilTheQueueRuns() {
    final QueueEntry x = headless("x");
    final QueueEntry y = headless("y");

    queue.add(Arrays.asList(x, y));

    assertTrue(launcher.launched.isEmpty());
    assertFalse(queue.wouldRunInWindow());
    queue.start();
    assertEquals(Collections.singletonList(x), launcher.launched);
  }

  /** Queue this run again on a queue that ran its last run added the run, which then waited for Start queue. */
  @Test
  public void aRunQueuedAgainStartsAQueueThatRunsNothing() {
    final QueueEntry a = headless("a");
    queue.addAndRun(a);
    queue.succeeded(a);

    final QueueEntry again = QueueEntry.headless(a.job());
    queue.addAndRun(Collections.singletonList(again));

    assertSame(again, queue.current());
    assertEquals(Arrays.asList(a, again), launcher.launched);
  }

  @Test
  public void aRunQueuedAgainDuringARunRunsAfterTheRunsBeforeIt() {
    final QueueEntry a = headless("a");
    final QueueEntry b = headless("b");
    queue.addAndRun(a);
    queue.add(Collections.singletonList(b));

    final QueueEntry again = QueueEntry.headless(a.job());
    queue.addAndRun(Collections.singletonList(again));

    assertSame("a runs on", a, queue.current());
    queue.succeeded(a);
    queue.succeeded(b);
    assertEquals(Arrays.asList(a, b, again), launcher.launched);
  }

  @Test
  public void runsLoadedDuringARunRunAfterIt() {
    final QueueEntry a = inWindow("a");
    final QueueEntry x = headless("x");
    queue.runInWindow(a);

    queue.add(Collections.singletonList(x));
    queue.succeeded(a);

    assertEquals(Arrays.asList(a, x), launcher.launched);
  }

  @Test
  public void stopWithoutARunOfTheQueueStopsWhateverRuns() {
    queue.stop(); // a Downstream run

    assertEquals(Collections.singletonList(null), launcher.stopped);
  }

  @Test
  public void aRunReportedTwiceEndsOnce() {
    final QueueEntry a = inWindow("a");
    final QueueEntry b = headless("b");
    queue.runInWindow(a);
    queue.addAndRun(b);

    queue.failed(a, null);
    queue.failed(a, null); // a second task of the same run failed

    assertEquals(Status.FAILED, a.status());
    assertEquals(Status.RUNNING, b.status());
    assertEquals(Arrays.asList(a, b), launcher.launched);
  }

  @Test
  public void listenersHearRunsStartAndEnd() {
    final List<QueueEntry> heard = new ArrayList<>();
    queue.addListener(() -> heard.add(queue.current()));
    final QueueEntry a = inWindow("a");

    queue.runInWindow(a);
    queue.succeeded(a);

    assertTrue("the start", heard.contains(a));
    assertNull("the end", heard.get(heard.size() - 1));
  }

  @Test
  public void aRunThatFailedRunsAgainOnceTheRunningRunEnds() {
    final QueueEntry a = headless("a");
    final QueueEntry b = headless("b");
    queue.addAndRun(a);
    queue.add(Collections.singletonList(b));
    queue.failed(a, null); // b starts

    final QueueEntry again = QueueEntry.resuming(a.job());
    queue.runAgain(Collections.singletonList(a), Collections.singletonList(again));

    assertSame("b runs on", b, queue.current());
    assertEquals(Arrays.asList(b, again), model.entries());
    queue.succeeded(b);
    assertSame(again, queue.current());
    assertEquals(Arrays.asList(a, b, again), launcher.launched);
    assertTrue(again.resumes());
  }

  @Test
  public void theRunningRunIsStoppedToRunAgainAtOnce() {
    final QueueEntry a = headless("a");
    final QueueEntry b = headless("b");
    queue.addAndRun(a);
    queue.add(Collections.singletonList(b));

    final QueueEntry again = QueueEntry.headless(a.job());
    queue.runAgain(Collections.singletonList(a), Collections.singletonList(again));

    assertEquals(Collections.singletonList(a), launcher.stopped);
    assertEquals(Status.STOPPED, a.status());
    assertSame("it runs before the run that waited", again, queue.current());
    assertEquals(Arrays.asList(again, b), model.entries());
    assertFalse(queue.isStopped());
  }

  @Test
  public void aRunThatEndedWhenTheQueueWasStoppedStartsTheQueue() {
    final QueueEntry a = headless("a");
    final QueueEntry b = headless("b");
    queue.addAndRun(a);
    queue.add(Collections.singletonList(b));
    queue.stop(); // a is stopped, b waits

    final QueueEntry again = QueueEntry.resuming(a.job());
    queue.runAgain(Collections.singletonList(a), Collections.singletonList(again));

    assertSame(again, queue.current());
    assertEquals(Status.QUEUED, b.status());
  }
}
