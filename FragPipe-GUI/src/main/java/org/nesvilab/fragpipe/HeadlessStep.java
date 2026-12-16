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

import java.awt.Component;
import java.io.IOException;
import java.util.concurrent.CountDownLatch;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.utils.SwingUtils;

/**
 * A step that a headless run waits for before it goes on: loading its workflow or its manifest. The
 * step runs in a bus subscriber, and the bus only logs what a subscriber throws, so a run waiting on a
 * plain latch would wait forever once the step throws. {@link #run} always releases the run, and
 * {@link #await} returns what the step threw, so that the run can stop with an error instead.
 *
 * <p>The subscriber's own posts are delivered only after it returns, when the step is already done, and
 * they set up part of what the step loads. So the run posts the step's message with {@link #postAndAwait},
 * which also counts what any subscriber throws during that post ({@link #subscriberThrew}).
 */
public final class HeadlessStep {

  /** The work of a step. It may throw anything that a malformed input makes it throw. */
  @FunctionalInterface
  public interface Body {
    void run() throws IOException;
  }

  /**
   * An input the step cannot use, such as a manifest line that cannot be read. Its message says what is
   * wrong, so it is shown without a stack trace, and a headless run reports it only once, when it stops.
   */
  public static class BadInputException extends IOException {
    public BadInputException(String message) {
      super(message);
    }

    public BadInputException(String message, Throwable cause) {
      super(message, cause);
    }
  }

  private final String what;
  private final CountDownLatch done = new CountDownLatch(1);
  private volatile Throwable failure = null;
  /** The thread posting the step's message in {@link #postAndAwait}, null otherwise. */
  private volatile Thread posting = null;
  /** The first thing a subscriber threw during that post. */
  private volatile Throwable subscriberFailure = null;

  /** @param what what the step loads, such as "workflow" */
  public HeadlessStep(String what) {
    this.what = what;
  }

  /** What the step loads, such as "workflow". */
  public String what() {
    return what;
  }

  /**
   * Runs {@code body}, shows what it throws (a headless run logs it), keeps that for {@link #await} and
   * always releases {@link #await}, also when showing the error throws. An Error is kept and rethrown.
   *
   * @param parent the parent of the error dialog, may be null
   * @return what {@code body} threw, null if it ran
   */
  public Throwable run(Body body, Component parent) {
    Throwable thrown = null;
    try {
      body.run();
    } catch (IOException | RuntimeException e) {
      thrown = e;
      if (!(e instanceof BadInputException)) {
        SwingUtils.showErrorDialogWithStacktrace(e, parent);
      } else if (!Fragpipe.headless) { // a headless run says what is wrong when it stops
        SwingUtils.showErrorDialog(parent, "Could not load the " + what + ": " + e.getMessage(), "Cannot load the " + what);
      }
    } catch (Error e) {
      thrown = e;
      throw e;
    } finally {
      failure = thrown;
      done.countDown();
    }
    return thrown;
  }

  /**
   * Waits until the step has run once.
   *
   * @return what the last run threw, null if it ran
   */
  public Throwable await() throws InterruptedException {
    done.await();
    return failure;
  }

  /**
   * Posts {@code message}, whose subscriber runs the step, and waits for the step.
   *
   * @return what the step threw, else the first thing any subscriber threw during the post, null if neither threw
   */
  public Throwable postAndAwait(Object message) throws InterruptedException {
    subscriberFailure = null;
    posting = Thread.currentThread();
    try {
      Bus.post(message);
    } finally {
      posting = null;
    }
    final Throwable thrown = await();
    return thrown != null ? thrown : subscriberFailure;
  }

  /**
   * Counts {@code thrown} against the step if a subscriber threw it on the thread posting the step's
   * message ({@link #postAndAwait}). The bus reports what subscribers throw with a SubscriberExceptionEvent.
   */
  public void subscriberThrew(Throwable thrown) {
    if (posting == Thread.currentThread() && subscriberFailure == null) {
      subscriberFailure = thrown;
    }
  }

  /** Whether the step has run at least once. */
  public boolean isDone() {
    return done.getCount() == 0;
  }

  /** What went wrong, in one line for a bad input or else the exception itself. */
  public static String describe(Throwable failure) {
    return failure instanceof BadInputException ? failure.getMessage() : failure.toString();
  }
}
