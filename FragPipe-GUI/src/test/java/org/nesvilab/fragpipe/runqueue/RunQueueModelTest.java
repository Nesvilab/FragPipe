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

import static org.junit.Assert.assertArrayEquals;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertSame;
import static org.junit.Assert.assertTrue;

import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.stream.Collectors;
import org.junit.Test;
import org.nesvilab.fragpipe.runqueue.QueueEntry.Status;
import org.nesvilab.fragpipe.runqueue.RunQueueModel.Move;
import org.nesvilab.fragpipe.util.BatchRun;

/** The queue's rows: waiting runs move only among waiting runs, and removed runs come back where they were. */
public class RunQueueModelTest {

  private final RunQueueModel model = new RunQueueModel(() -> 0L);

  /** A run writing into a folder named {@code name}, with {@code status}. */
  private static QueueEntry run(String name, Status status) {
    final QueueEntry e = QueueEntry.headless(new BatchRun(name, "w.workflow", "m.fp-manifest", Paths.get("out", name).toString(), "", "", 0, 0));
    if (status != Status.QUEUED) {
      e.started(1000);
      if (status.isFinished()) {
        e.ended(status, 2000, null);
      }
    }
    return e;
  }

  private List<String> names() {
    return model.entries().stream().map(e -> e.outputDir().getFileName().toString()).collect(Collectors.toList());
  }

  private void fill(QueueEntry... entries) {
    model.addAll(Arrays.asList(entries));
  }

  @Test
  public void waitingRunsMoveOnlyAmongWaitingRuns() {
    fill(run("done", Status.DONE), run("running", Status.RUNNING), run("c", Status.QUEUED), run("d", Status.QUEUED), run("e", Status.QUEUED));

    assertArrayEquals(new int[]{3}, model.move(new int[]{4}, Move.UP));
    assertEquals(Arrays.asList("done", "running", "c", "e", "d"), names());
    assertArrayEquals("a waiting run cannot move above the running run", new int[]{2}, model.move(new int[]{3}, Move.TOP));
    assertEquals(Arrays.asList("done", "running", "e", "c", "d"), names());
    assertArrayEquals(new int[]{4}, model.move(new int[]{2}, Move.BOTTOM));
    assertEquals(Arrays.asList("done", "running", "c", "d", "e"), names());

    assertArrayEquals("runs that ran, or run, stay where they are", new int[0], model.move(new int[]{0, 1}, Move.DOWN));
    assertEquals(Arrays.asList("done", "running", "c", "d", "e"), names());
  }

  @Test
  public void selectedRunsMoveTogetherAndKeepTheirOrder() {
    fill(run("a", Status.QUEUED), run("b", Status.QUEUED), run("c", Status.QUEUED), run("d", Status.QUEUED));

    assertArrayEquals(new int[]{1, 2}, model.move(new int[]{2, 3}, Move.UP));
    assertEquals(Arrays.asList("a", "c", "d", "b"), names());
    assertArrayEquals(new int[]{0, 1}, model.move(new int[]{1, 2}, Move.UP));
    assertArrayEquals("the first runs cannot move up further", new int[]{0, 1}, model.move(new int[]{0, 1}, Move.UP));
    assertEquals(Arrays.asList("c", "d", "a", "b"), names());
    assertArrayEquals(new int[]{2, 3}, model.move(new int[]{0, 2}, Move.BOTTOM));
    assertEquals(Arrays.asList("d", "b", "c", "a"), names());
  }

  @Test
  public void draggedRunsGoBeforeTheRowTheyAreDroppedOn() {
    fill(run("done", Status.DONE), run("b", Status.QUEUED), run("c", Status.QUEUED), run("d", Status.QUEUED));

    assertArrayEquals(new int[]{1}, model.moveTo(new int[]{3}, 1));
    assertEquals(Arrays.asList("done", "d", "b", "c"), names());
    assertArrayEquals("dropped past the last row, they go last", new int[]{3}, model.moveTo(new int[]{1}, 4));
    assertEquals(Arrays.asList("done", "b", "c", "d"), names());
    assertArrayEquals("dropped above a run that ran, they go first among the waiting runs", new int[]{1, 2}, model.moveTo(new int[]{2, 3}, 0));
    assertEquals(Arrays.asList("done", "c", "d", "b"), names());
  }

  @Test
  public void removedRunsComeBackWhereTheyWereTheLastRemovalFirst() {
    final QueueEntry running = run("running", Status.RUNNING);
    fill(run("a", Status.DONE), running, run("c", Status.QUEUED), run("d", Status.QUEUED), run("e", Status.QUEUED));

    assertEquals("the running run is not removed", 2, model.remove(new int[]{1, 2, 4}));
    assertEquals(Arrays.asList("a", "running", "d"), names());
    assertEquals(1, model.remove(new int[]{0}));
    assertEquals(Arrays.asList("running", "d"), names());
    assertEquals(1, model.undoRemoveSize());

    assertArrayEquals(new int[]{0}, model.undoRemove());
    assertEquals(Arrays.asList("a", "running", "d"), names());
    assertEquals(2, model.undoRemoveSize());
    assertArrayEquals(new int[]{2, 4}, model.undoRemove());
    assertEquals(Arrays.asList("a", "running", "c", "d", "e"), names());
    assertFalse(model.canUndoRemove());
    assertSame(running, model.get(1));
  }

  @Test
  public void clearingFinishedRunsCanBeUndone() {
    fill(run("a", Status.DONE), run("b", Status.FAILED), run("c", Status.STOPPED), run("d", Status.RUNNING), run("e", Status.QUEUED));

    assertEquals(3, model.removeFinished());
    assertEquals(Arrays.asList("d", "e"), names());
    model.undoRemove();
    assertEquals(Arrays.asList("a", "b", "c", "d", "e"), names());
  }

  @Test
  public void onlyTheLastRemovalsCanBeUndone() {
    for (int i = 0; i < RunQueueModel.UNDO_LIMIT + 5; i++) {
      model.add(run("r" + i, Status.QUEUED));
      model.remove(new int[]{0});
    }
    int undone = 0;
    while (model.canUndoRemove()) {
      model.undoRemove();
      undone++;
    }
    assertEquals(RunQueueModel.UNDO_LIMIT, undone);
  }

  @Test
  public void theNextRunIsTheFirstWaitingOne() {
    fill(run("a", Status.FAILED), run("b", Status.QUEUED), run("c", Status.QUEUED));
    assertEquals("b", model.firstQueued().outputDir().getFileName().toString());
    model.move(new int[]{2}, Move.TOP);
    assertEquals("c", model.firstQueued().outputDir().getFileName().toString());
    assertTrue(model.hasQueued());
    assertEquals(1, model.count(Status.FAILED));
  }

  @Test
  public void aRunsTimeIsShownOnceItStarts() {
    assertEquals("0:00:05", RunQueueModel.formatElapsed(5_999));
    assertEquals("1:02:03", RunQueueModel.formatElapsed((3600 + 120 + 3) * 1000L));
    fill(run("waiting", Status.QUEUED), run("ran", Status.DONE));
    assertEquals("", model.getValueAt(0, RunQueueModel.COL_TIME));
    assertEquals("0:00:01", model.getValueAt(1, RunQueueModel.COL_TIME));
    assertEquals(Paths.get("out", "ran").toAbsolutePath().normalize().toString(), model.getValueAt(1, RunQueueModel.COL_OUTPUT));
  }

  @Test
  public void theResultsOfARunCanBeViewedOnceItHasEnded() {
    fill(run("done", Status.DONE), run("failed", Status.FAILED), run("stopped", Status.STOPPED), run("running", Status.RUNNING), run("waiting", Status.QUEUED));
    final List<Object> viewable = new ArrayList<>();
    for (int row = 0; row < model.getRowCount(); row++) {
      viewable.add(model.getValueAt(row, RunQueueModel.COL_VIEW));
    }
    assertEquals(Arrays.asList(true, true, true, false, false), viewable);
    assertEquals(Boolean.class, model.getColumnClass(RunQueueModel.COL_VIEW));
  }

  @Test
  public void runsRunAgainTakeThePlaceOfTheRunsThatEndedBeforeTheRunsThatWaited() {
    final QueueEntry failed = run("failed", Status.FAILED);
    final QueueEntry stopped = run("stopped", Status.STOPPED);
    fill(run("done", Status.DONE), failed, stopped, run("running", Status.RUNNING), run("c", Status.QUEUED));

    final int[] rows = model.replaceToRunNext(Arrays.asList(failed, stopped), Arrays.asList(run("failed-again", Status.QUEUED), run("stopped-again", Status.QUEUED)));

    assertEquals(Arrays.asList("done", "running", "failed-again", "stopped-again", "c"), names());
    assertArrayEquals(new int[]{2, 3}, rows);
    assertEquals("failed-again", model.firstQueued().outputDir().getFileName().toString());
    assertFalse("it is no removal to undo", model.canUndoRemove());
  }

  @Test
  public void withNoRunWaitingRunsRunAgainGoLast() {
    final QueueEntry failed = run("failed", Status.FAILED);
    fill(failed, run("done", Status.DONE));

    model.replaceToRunNext(Collections.singletonList(failed), Collections.singletonList(run("again", Status.QUEUED)));

    assertEquals(Arrays.asList("done", "again"), names());
  }

  @Test(expected = IllegalArgumentException.class)
  public void onlyARunThatEndedIsRunAgain() {
    final QueueEntry waiting = run("waiting", Status.QUEUED);
    fill(waiting);
    model.replaceToRunNext(Collections.singletonList(waiting), Collections.singletonList(run("again", Status.QUEUED)));
  }
}
