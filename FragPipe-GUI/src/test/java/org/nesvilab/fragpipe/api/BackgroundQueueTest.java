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

package org.nesvilab.fragpipe.api;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import com.google.common.util.concurrent.Uninterruptibles;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicBoolean;
import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.ThreadMode;
import org.junit.After;
import org.junit.Before;
import org.junit.Test;

/** A log is closed only once the console, on the bus's background queue, has printed its last lines. */
public class BackgroundQueueTest {

  private static final int PRINTS = 5;
  private static final long PRINT_MS = 50;

  private final List<Integer> printed = Collections.synchronizedList(new ArrayList<>());

  /** A slow print, as a console's on the background queue. */
  public static final class Print {
    final int n;

    Print(int n) {
      this.n = n;
    }
  }

  @Subscribe(threadMode = ThreadMode.BACKGROUND)
  public void on(Print m) throws InterruptedException {
    Thread.sleep(PRINT_MS);
    printed.add(m.n);
  }

  @Before
  public void setUp() {
    Bus.register(this);
  }

  @After
  public void tearDown() {
    Bus.unregister(this);
  }

  @Test
  public void anInterruptedThreadWaitsAllTheSameAndStaysInterrupted() {
    for (int i = 0; i < PRINTS; i++) {
      Bus.post(new Print(i));
    }
    Thread.currentThread().interrupt(); // as a stop interrupts the task that stopped the run
    try {
      assertTrue("the queue did not drain", BackgroundQueue.awaitQueued());
      assertEquals("prints delivered", PRINTS, printed.size());
      assertTrue("the interrupt was lost", Thread.currentThread().isInterrupted());
    } finally {
      Thread.interrupted();
    }
  }

  /** The end of a run saves its log on the queue: after the lines printed before, and with no line printed meanwhile. */
  @Test
  public void anActionRunsOnceThePrintsBeforeItAreDeliveredEvenIfTheCallerIsInterrupted() {
    for (int i = 0; i < PRINTS; i++) {
      Bus.post(new Print(i));
    }
    Thread.currentThread().interrupt(); // as a stop interrupts the task that writes the summary report
    try {
      final int seen = BackgroundQueue.callAfterQueued(printed::size, 10, () -> -1);
      assertEquals("prints delivered before it", PRINTS, seen);
      assertTrue("the interrupt was lost", Thread.currentThread().isInterrupted());
    } finally {
      Thread.interrupted();
    }
  }

  @Test
  public void anActionTheQueueDoesNotComeToInTimeRunsLateOnTheCallerAndNeverOnTheQueue() {
    final CountDownLatch release = new CountDownLatch(1);
    BackgroundQueue.runAfterQueued(() -> Uninterruptibles.awaitUninterruptibly(release)); // the queue is stuck
    final AtomicBoolean ranOnQueue = new AtomicBoolean();
    final String got;
    try {
      got = BackgroundQueue.callAfterQueued(() -> {
        ranOnQueue.set(true);
        return "queue";
      }, 1, () -> "late");
    } finally {
      release.countDown();
    }
    assertEquals("late", got);
    assertTrue(BackgroundQueue.awaitQueued());
    assertFalse("it also ran on the queue", ranOnQueue.get());
  }
}
