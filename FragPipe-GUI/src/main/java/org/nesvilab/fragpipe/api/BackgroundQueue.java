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

import com.google.common.base.Throwables;
import com.google.common.util.concurrent.Uninterruptibles;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.TimeoutException;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.function.Supplier;
import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.ThreadMode;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/** The bus's single BACKGROUND delivery thread, on which the consoles print: a log is complete only once it has printed. */
public final class BackgroundQueue {

  private static final Logger log = LoggerFactory.getLogger(BackgroundQueue.class);
  private static final BackgroundQueue instance = new BackgroundQueue();

  static {
    Bus.register(instance);
  }

  private BackgroundQueue() {
  }

  public static final class Task {
    final Runnable action;

    Task(Runnable action) {
      this.action = action;
    }
  }

  @Subscribe(threadMode = ThreadMode.BACKGROUND)
  public void on(Task m) {
    m.action.run();
  }

  /** Runs {@code action} on the queue once it has delivered every message posted so far. */
  public static void runAfterQueued(Runnable action) {
    Bus.post(new Task(action));
  }

  /**
   * Runs {@code action} on the queue once it has delivered every message posted so far, and returns what it returned:
   * no message is delivered while it runs. The wait goes on if this thread is interrupted (keeping the interrupt), and
   * the action, on the queue's thread, is not interrupted. If the queue has not come to it in {@code timeoutSeconds},
   * it is not run, and {@code late} is run on this thread instead.
   */
  public static <T> T callAfterQueued(Supplier<T> action, long timeoutSeconds, Supplier<T> late) {
    final AtomicBoolean taken = new AtomicBoolean();
    final CompletableFuture<T> result = new CompletableFuture<>();
    runAfterQueued(() -> {
      if (taken.compareAndSet(false, true)) {
        try {
          result.complete(action.get());
        } catch (Throwable t) {
          result.completeExceptionally(t);
        }
      }
    });
    try {
      try {
        return Uninterruptibles.getUninterruptibly(result, timeoutSeconds, TimeUnit.SECONDS);
      } catch (TimeoutException e) {
        if (taken.compareAndSet(false, true)) {
          log.warn("The bus's background queue did not drain in {} s", timeoutSeconds);
          return late.get();
        }
        return Uninterruptibles.getUninterruptibly(result); // it has begun
      }
    } catch (ExecutionException e) {
      Throwables.throwIfUnchecked(e.getCause());
      throw new IllegalStateException(e.getCause());
    }
  }

  /** Waits up to 5 s, also if interrupted (keeping the interrupt), until the queue has delivered every message posted so far. */
  public static boolean awaitQueued() {
    final CountDownLatch delivered = new CountDownLatch(1);
    runAfterQueued(delivered::countDown);
    final boolean inTime = Uninterruptibles.awaitUninterruptibly(delivered, 5, TimeUnit.SECONDS);
    if (!inTime) {
      log.warn("The bus's background queue did not drain in 5 s; the console's last lines may be missing from its log");
    }
    return inTime;
  }
}
