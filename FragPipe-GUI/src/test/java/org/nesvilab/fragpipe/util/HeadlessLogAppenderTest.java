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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import ch.qos.logback.classic.Level;
import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.LoggerContext;
import ch.qos.logback.classic.encoder.PatternLayoutEncoder;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.ConsoleAppender;
import java.awt.Color;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.UUID;
import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.ThreadMode;
import org.junit.After;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.BackgroundQueue;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.utils.swing.TextConsole;
import org.slf4j.LoggerFactory;

/** What a headless run logs goes into its log as stdout gets it, held until the log opens, and in order. */
public class HeadlessLogAppenderTest {

  /** The level and message, without the time, so that the lines can be compared. */
  private static final String PATTERN = "%-5level - %msg%n";

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private final LoggerContext context = (LoggerContext) LoggerFactory.getILoggerFactory();
  /** A logger of its own, at ERROR as FragPipe's root logger is, that prints nothing to the tests' stdout. */
  private final Logger logger = context.getLogger("headless-log-test." + UUID.randomUUID());

  @After
  public void tearDown() {
    logger.detachAndStopAllAppenders();
  }

  private HeadlessLogAppender attach(String pattern, int maxHeld) {
    logger.setAdditive(false);
    logger.setLevel(Level.ERROR);
    final HeadlessLogAppender appender = new HeadlessLogAppender(context, pattern, maxHeld);
    appender.start();
    logger.addAppender(appender);
    return appender;
  }

  @Test
  public void eachEventIsLaidOutAsStdoutLaysItOut() {
    final HeadlessLogAppender appender = attach(HeadlessLogAppender.DEFAULT_PATTERN, 10);
    final List<String> written = new ArrayList<>();
    appender.open(written::add);

    logger.error("The output directory could not be created.");

    assertEquals(1, written.size());
    assertTrue(written.get(0), written.get(0).matches(
        "\\d{4}-\\d\\d-\\d\\d \\d\\d:\\d\\d:\\d\\d,\\d{3} ERROR - The output directory could not be created\\.\n"));
  }

  @Test
  public void theStackTraceFollowsTheMessageWithTheLogsLineEnds() {
    final HeadlessLogAppender appender = attach(PATTERN, 10);
    final List<String> written = new ArrayList<>();
    appender.open(written::add);

    logger.error("The run failed", new IllegalStateException("no FASTA"));

    assertEquals(1, written.size());
    final String text = written.get(0);
    assertTrue(text, text.startsWith("ERROR - The run failed\njava.lang.IllegalStateException: no FASTA\n\tat "));
    assertFalse("no '\\r', which the console takes as a line to overwrite", text.contains("\r"));
  }

  @Test
  public void whatIsLoggedBeforeTheLogOpensComesFirstInOrder() {
    final HeadlessLogAppender appender = attach(PATTERN, 10);
    logger.error("first");
    logger.error("second");
    final List<String> written = new ArrayList<>();

    appender.open(written::add);
    logger.error("third");

    assertEquals(Arrays.asList("ERROR - first\n", "ERROR - second\n", "ERROR - third\n"), written);
  }

  @Test
  public void onlyTheLastMessagesBeforeTheLogOpensAreHeldAndTheLogSaysHowManyAreLeftOut() {
    final HeadlessLogAppender appender = attach(PATTERN, 2);
    logger.error("first");
    logger.error("second");
    logger.error("third");
    final List<String> written = new ArrayList<>();

    appender.open(written::add);

    assertEquals(Arrays.asList("Left out 1 earlier messages logged before the log opened: stdout has them.\n",
        "ERROR - second\n", "ERROR - third\n"), written);
  }

  @Test
  public void whatTheLevelLeavesOffStdoutIsLeftOutOfTheLogToo() {
    final HeadlessLogAppender appender = attach(PATTERN, 10);
    final List<String> written = new ArrayList<>();
    appender.open(written::add);

    logger.warn("The output directory is not empty.");

    assertEquals(new ArrayList<String>(), written);
  }

  @Test
  public void thePatternIsTheStdoutAppenders() {
    final LoggerContext own = new LoggerContext();
    final Logger root = own.getLogger(org.slf4j.Logger.ROOT_LOGGER_NAME);
    assertEquals("none to take it from", HeadlessLogAppender.DEFAULT_PATTERN, HeadlessLogAppender.stdoutPattern(root));

    final PatternLayoutEncoder encoder = new PatternLayoutEncoder();
    encoder.setContext(own);
    encoder.setPattern("%d{HH:mm} %level %msg%n");
    final ConsoleAppender<ILoggingEvent> stdout = new ConsoleAppender<>();
    stdout.setContext(own);
    stdout.setEncoder(encoder);
    root.addAppender(stdout);

    assertEquals("%d{HH:mm} %level %msg%n", HeadlessLogAppender.stdoutPattern(root));
  }

  /** A line of the console, printed on the bus's queue as the Run tab prints. */
  public static final class Line {
    final TextConsole console;
    final String text;

    Line(TextConsole console, String text) {
      this.console = console;
      this.text = text;
    }
  }

  @Subscribe(threadMode = ThreadMode.BACKGROUND)
  public void on(Line m) {
    m.console.append(Color.BLACK, m.text + "\n");
  }

  @Test
  public void theLogHasWhatWasLoggedAmongTheConsolesLinesInOrderAndNothingOnceClosed() throws Exception {
    final HeadlessLogAppender appender = attach(PATTERN, 10);
    final TextConsole console = new TextConsole(false);
    final Path log = tmp.getRoot().toPath().resolve("log_test.txt");
    final StreamingLogWriter writer = new StreamingLogWriter(log);
    console.setTap(writer::accept);
    Bus.register(this);
    try {
      logger.error("before the log opened");
      Bus.post(new Line(console, "Headless log is being written live to: " + log));
      appender.open(HeadlessLogAppender.consoleSink(console, Color.RED));
      Bus.post(new Line(console, "LCMS files:"));
      logger.error("Some input LCMS files have the same name");
      Bus.post(new Line(console, "the line after"));
      assertTrue(BackgroundQueue.awaitQueued());
      writer.finish();

      logger.error("after the log closed");
      assertTrue(BackgroundQueue.awaitQueued());
    } finally {
      Bus.unregister(this);
    }

    assertEquals(Arrays.asList(
        "Headless log is being written live to: " + log,
        "ERROR - before the log opened",
        "LCMS files:",
        "ERROR - Some input LCMS files have the same name",
        "the line after"), Files.readAllLines(log, StandardCharsets.UTF_8));
  }
}
