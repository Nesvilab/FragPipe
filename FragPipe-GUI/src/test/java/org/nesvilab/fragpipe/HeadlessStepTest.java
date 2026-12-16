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
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertSame;
import static org.junit.Assert.assertTrue;
import static org.junit.Assert.fail;

import java.io.IOException;
import java.nio.charset.MalformedInputException;
import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.SubscriberExceptionEvent;
import org.junit.After;
import org.junit.Before;
import org.junit.Test;
import org.nesvilab.fragpipe.HeadlessStep.BadInputException;
import org.nesvilab.fragpipe.api.Bus;

/**
 * A headless run waits for its workflow and its manifest to load, and the bus only logs what the
 * loading subscriber throws. Whatever a load throws, the run must be released and get what was thrown,
 * so that it stops with an error instead of waiting forever or going on without its input.
 */
public class HeadlessStepTest {

  private boolean wasHeadless;

  @Before
  public void setUp() {
    wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true; // errors are logged, not shown in a dialog
  }

  @After
  public void tearDown() {
    Fragpipe.headless = wasHeadless;
  }

  @Test
  public void aStepThatThrowsARuntimeExceptionReleasesTheRunWithIt() throws InterruptedException {
    final HeadlessStep step = new HeadlessStep("manifest");
    final NullPointerException thrown = new NullPointerException("getParent() is null");

    final Throwable failure = step.run(() -> {
      throw thrown;
    }, null);

    assertSame(thrown, failure);
    assertTrue(step.isDone());
    assertSame(thrown, step.await());
  }

  @Test
  public void aStepThatThrowsAnIOExceptionReleasesTheRunWithIt() throws InterruptedException {
    final HeadlessStep step = new HeadlessStep("manifest");
    final IOException thrown = new MalformedInputException(1);

    step.run(() -> {
      throw thrown;
    }, null);

    assertSame(thrown, step.await());
  }

  @Test
  public void aStepThatThrowsAnErrorReleasesTheRunWithItAndRethrowsIt() throws InterruptedException {
    final HeadlessStep step = new HeadlessStep("manifest");
    final Error thrown = new StackOverflowError();

    try {
      step.run(() -> {
        throw thrown;
      }, null);
      fail("the error must not be swallowed");
    } catch (StackOverflowError e) {
      assertSame(thrown, e);
    }

    assertSame(thrown, step.await());
  }

  @Test
  public void aStepThatRunsReleasesTheRunWithoutAFailureAndClearsAnEarlierOne() throws InterruptedException {
    final HeadlessStep step = new HeadlessStep("manifest");
    step.run(() -> {
      throw new IOException("an earlier load");
    }, null);

    final Throwable failure = step.run(() -> { }, null);

    assertNull(failure);
    assertNull(step.await());
  }

  @Test
  public void aStepThatHasNotRunDoesNotReleaseTheRun() {
    assertFalse(new HeadlessStep("manifest").isDone());
  }

  /** A step's message, and a message its subscriber posts in turn, delivered only after it returns. */
  public static class LoadMessage {}
  public static class NestedMessage {
    final RuntimeException toThrow;
    NestedMessage(RuntimeException toThrow) {
      this.toThrow = toThrow;
    }
  }

  /** Runs the step on a LoadMessage, posting a NestedMessage, and reports what subscribers throw as Fragpipe does. */
  public static class Loader {
    final HeadlessStep step;
    final RuntimeException nestedThrows;

    Loader(HeadlessStep step, RuntimeException nestedThrows) {
      this.step = step;
      this.nestedThrows = nestedThrows;
    }

    @Subscribe
    public void on(LoadMessage m) {
      step.run(() -> Bus.post(new NestedMessage(nestedThrows)), null);
    }

    @Subscribe
    public void on(NestedMessage m) {
      if (m.toThrow != null) {
        throw m.toThrow;
      }
    }

    @Subscribe
    public void on(SubscriberExceptionEvent m) {
      step.subscriberThrew(m.throwable);
    }
  }

  private Throwable postAndAwait(HeadlessStep step, RuntimeException nestedThrows) throws InterruptedException {
    final Loader loader = new Loader(step, nestedThrows);
    Bus.register(loader);
    try {
      return step.postAndAwait(new LoadMessage());
    } finally {
      Bus.unregister(loader);
    }
  }

  @Test
  public void whatASubscriberThrowsAfterTheStepRanFailsTheStep() throws InterruptedException {
    final HeadlessStep step = new HeadlessStep("workflow");
    final IllegalStateException thrown = new IllegalStateException("Illegal char <|> in the DIA-NN path");

    assertSame(thrown, postAndAwait(step, thrown));
    assertNull("the step itself ran", step.await());
  }

  @Test
  public void aPostWhereNothingThrowsDoesNotFailTheStep() throws InterruptedException {
    assertNull(postAndAwait(new HeadlessStep("workflow"), null));
  }

  @Test
  public void whatIsThrownOutsideThePostIsNotCounted() throws InterruptedException {
    final HeadlessStep step = new HeadlessStep("workflow");
    step.subscriberThrew(new IllegalStateException("thrown before the step's message was posted"));

    assertNull(postAndAwait(step, null));
  }

  @Test
  public void aBadInputIsDescribedByItsMessageAndAnythingElseByTheException() {
    assertEquals("2 lines could not be read", HeadlessStep.describe(new BadInputException("2 lines could not be read")));
    assertEquals("java.lang.IllegalArgumentException: String [abc] does not represent an integer",
        HeadlessStep.describe(new IllegalArgumentException("String [abc] does not represent an integer")));
  }
}
