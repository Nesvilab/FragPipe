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

package org.nesvilab.fragpipe.util;

import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.LoggerContext;
import ch.qos.logback.classic.PatternLayout;
import ch.qos.logback.classic.encoder.PatternLayoutEncoder;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.Appender;
import ch.qos.logback.core.AppenderBase;
import ch.qos.logback.core.OutputStreamAppender;
import java.awt.Color;
import java.util.ArrayDeque;
import java.util.Deque;
import java.util.Iterator;
import java.util.function.Consumer;
import org.nesvilab.fragpipe.api.BackgroundQueue;
import org.nesvilab.utils.swing.TextConsole;
import org.slf4j.LoggerFactory;

/**
 * Puts what a headless FragPipe logs into the run's log file, as logback prints it to stdout. A headless run
 * reports a check that stops it with {@code log.error}, which logback prints to stdout only, while the run's
 * log is what its console printed: without this, a run that stops at a check leaves a log that does not say why.
 * <p>
 * It is added to the root logger as the run starts ({@link #install()}), and gets what passes the root
 * logger's level, as the stdout appender does. Until the log opens, it holds the events, the last
 * {@link #MAX_HELD} of them; once the log is open ({@link #openLog}), it writes those and then each event,
 * through the console's queue ({@link #consoleSink}), so that each lands among the console's lines in the
 * order they were printed, and none after the log is closed.
 */
public final class HeadlessLogAppender extends AppenderBase<ILoggingEvent> {

  /** The pattern of FragPipe's stdout appender (logback.xml), used if that appender cannot be found. */
  static final String DEFAULT_PATTERN = "%d{ISO8601} %-5level - %msg%n";
  /** How many events logged before the log opens are held for it. */
  static final int MAX_HELD = 200;

  private static HeadlessLogAppender installed = null;

  private final PatternLayout layout = new PatternLayout();
  private final int maxHeld;
  /** The events logged before the log opened, the last {@link #maxHeld} of them; null once it has opened. */
  private Deque<String> held = new ArrayDeque<>();
  /** How many events logged before the log opened were not held. */
  private int notHeld = 0;
  private Consumer<String> sink = null;

  /**
   * @param context the logger context of the loggers it is added to
   * @param pattern how each event is laid out, as for a {@link PatternLayout}
   */
  HeadlessLogAppender(LoggerContext context, String pattern, int maxHeld) {
    this.maxHeld = maxHeld;
    setContext(context);
    setName("HEADLESS_LOG");
    layout.setContext(context);
    layout.setPattern(pattern);
  }

  /**
   * Adds the appender to the root logger, laying events out as its stdout appender does, and returns it. Once
   * only: a second call returns the first one's. Null if logback is not what slf4j logs with.
   */
  public static synchronized HeadlessLogAppender install() {
    if (installed != null) {
      return installed;
    }
    if (!(LoggerFactory.getILoggerFactory() instanceof LoggerContext)) {
      return null;
    }
    final LoggerContext context = (LoggerContext) LoggerFactory.getILoggerFactory();
    final Logger root = context.getLogger(org.slf4j.Logger.ROOT_LOGGER_NAME);
    final HeadlessLogAppender appender = new HeadlessLogAppender(context, stdoutPattern(root), MAX_HELD);
    appender.start();
    root.addAppender(appender);
    installed = appender;
    return appender;
  }

  /**
   * The pattern of the first appender of {@code root} that writes to a stream with a pattern, such as the stdout
   * appender of logback.xml; {@link #DEFAULT_PATTERN} if there is none.
   */
  static String stdoutPattern(Logger root) {
    for (Iterator<Appender<ILoggingEvent>> it = root.iteratorForAppenders(); it.hasNext(); ) {
      final Appender<ILoggingEvent> appender = it.next();
      if (appender instanceof OutputStreamAppender
          && ((OutputStreamAppender<ILoggingEvent>) appender).getEncoder() instanceof PatternLayoutEncoder) {
        final String pattern = ((PatternLayoutEncoder) ((OutputStreamAppender<ILoggingEvent>) appender).getEncoder()).getPattern();
        if (pattern != null && !pattern.isEmpty()) {
          return pattern;
        }
      }
    }
    return DEFAULT_PATTERN;
  }

  /**
   * The log of the headless run has opened: the {@link #install() installed} appender gives {@code sink} what it
   * held, and from now on each event. Does nothing if none is installed.
   */
  public static void openLog(Consumer<String> sink) {
    final HeadlessLogAppender appender;
    synchronized (HeadlessLogAppender.class) {
      appender = installed;
    }
    if (appender != null) {
      appender.open(sink);
    }
  }

  /**
   * What prints an event's lines on {@code console} in {@code color}, on the bus's queue, after what the console
   * was given to print before: the console's tap writes them into the run's log, and stdout does not get them twice.
   */
  public static Consumer<String> consoleSink(TextConsole console, Color color) {
    return text -> BackgroundQueue.runAfterQueued(() -> console.append(color, text));
  }

  @Override
  public void start() {
    layout.start();
    super.start();
  }

  @Override
  public void stop() {
    super.stop();
    layout.stop();
  }

  /** Gives {@code sink} the events held, in the order they were logged, and from now on each event. */
  synchronized void open(Consumer<String> sink) {
    if (this.sink != null) {
      return;
    }
    this.sink = sink;
    final Deque<String> before = held;
    held = null;
    if (notHeld > 0) {
      sink.accept("Left out " + notHeld + " earlier messages logged before the log opened: stdout has them.\n");
    }
    before.forEach(sink);
  }

  /** On logback's thread, with this appender's lock held, as {@link AppenderBase#doAppend} calls it. */
  @Override
  protected void append(ILoggingEvent event) {
    // the log's lines end in '\n', as the console's do; a lone '\r' would make the console overwrite the line
    final String text = layout.doLayout(event).replace("\r\n", "\n").replace('\r', '\n');
    if (sink != null) {
      sink.accept(text);
      return;
    }
    if (held.size() == maxHeld) {
      held.removeFirst();
      notHeld++;
    }
    held.addLast(text);
  }
}
