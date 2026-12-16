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

package org.nesvilab.fragpipe;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertTrue;

import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.TimeUnit;
import javax.swing.SwingUtilities;
import org.greenrobot.eventbus.EventBus;
import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.ThreadMode;
import org.junit.Test;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.messages.MessageClearCache;

/**
 * Which thread "Clear cache and close" asks its question on. The Config tab's button posts {@link MessageClearCache}
 * from its action listener, on the event dispatch thread, and {@code Fragpipe.on(MessageClearCache)} makes and shows
 * the question (a JOptionPane), so it must run there, on the thread that posts the message.
 * <p>
 * The test does not run that handler. Its first statement, {@code FragpipeLocations.getCachePaths()}, creates the
 * version folder of the developer's real {@code %TEMP%\fragpipe} when it is missing (the test task does not redirect
 * java.io.tmpdir), before any question could be stopped, and after the question the handler deletes the cache files
 * and exits. Instead the test reads the handler's thread mode and posts the same message on the event dispatch thread
 * to a stand-in subscriber with that mode, on a private EventBus built as {@link Bus} builds its own: the stand-in runs
 * on the thread the handler would run on. Nothing here touches FragPipe's files, settings or the global Bus.
 */
public class ClearCacheThreadTest {

  @Test
  public void clearCacheAsksOnTheEventDispatchThread() throws Exception {
    final Subscribe handler = Fragpipe.class.getMethod("on", MessageClearCache.class).getAnnotation(Subscribe.class);
    assertNotNull("Fragpipe.on(MessageClearCache) is not a bus subscriber", handler);
    final ThreadMode mode = handler.threadMode();
    final StandIn standIn = standInFor(mode);
    assertEquals("the stand-in's thread mode", mode,
        standIn.getClass().getMethod("on", MessageClearCache.class).getAnnotation(Subscribe.class).threadMode());

    // as Bus builds its own: a cached pool of daemon threads for ASYNC and BACKGROUND, and no main thread support
    final ExecutorService pool = Executors.newCachedThreadPool(r -> {
      final Thread t = Executors.defaultThreadFactory().newThread(r);
      t.setDaemon(true);
      return t;
    });
    final EventBus bus = EventBus.builder().executorService(pool).logNoSubscriberMessages(false).build();
    try {
      bus.register(standIn);
      SwingUtilities.invokeAndWait(() -> bus.post(new MessageClearCache(true))); // as the Config tab's button posts it
      assertTrue("the stand-in of Fragpipe.on(MessageClearCache) was not called",
          standIn.called.await(10, TimeUnit.SECONDS));
      assertTrue("Fragpipe.on(MessageClearCache) has threadMode " + mode + ": posted on the event dispatch thread, as"
              + " the Config tab's button posts it, it makes its question on " + standIn.thread
              + ", not on the event dispatch thread", standIn.onEdt);
    } finally {
      bus.unregister(standIn);
      pool.shutdownNow();
    }
  }

  private static StandIn standInFor(ThreadMode mode) {
    switch (mode) {
      case POSTING:
        return new Posting();
      case MAIN:
        return new Main();
      case MAIN_ORDERED:
        return new MainOrdered();
      case BACKGROUND:
        return new Background();
      case ASYNC:
        return new Async();
      default:
        throw new AssertionError("no stand-in for thread mode " + mode);
    }
  }

  /**
   * Notes the thread it is called on. One subclass per thread mode, since EventBus reads the mode from the method's
   * annotation; they are public, as EventBus calls them by reflection.
   */
  public abstract static class StandIn {

    final CountDownLatch called = new CountDownLatch(1);
    volatile String thread;
    volatile boolean onEdt;

    void note() {
      thread = Thread.currentThread().getName();
      onEdt = SwingUtilities.isEventDispatchThread();
      called.countDown();
    }
  }

  public static class Posting extends StandIn {

    @Subscribe(threadMode = ThreadMode.POSTING)
    public void on(MessageClearCache m) {
      note();
    }
  }

  public static class Main extends StandIn {

    @Subscribe(threadMode = ThreadMode.MAIN)
    public void on(MessageClearCache m) {
      note();
    }
  }

  public static class MainOrdered extends StandIn {

    @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
    public void on(MessageClearCache m) {
      note();
    }
  }

  public static class Background extends StandIn {

    @Subscribe(threadMode = ThreadMode.BACKGROUND)
    public void on(MessageClearCache m) {
      note();
    }
  }

  public static class Async extends StandIn {

    @Subscribe(threadMode = ThreadMode.ASYNC)
    public void on(MessageClearCache m) {
      note();
    }
  }
}
