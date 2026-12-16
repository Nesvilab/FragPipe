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

import java.awt.Color;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.ThreadMode;
import org.junit.After;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.tools.fragviz.FragVizSummary;
import org.nesvilab.fragpipe.util.StreamingLogWriter;
import org.nesvilab.utils.swing.TextConsole;

/**
 * The end of a run writes one log: what the run printed, which the summary report reads, and then what
 * the report printed, added to the end of the same file once the report has ended.
 */
public class FragpipeRunReportLogTest {

  private static final String DONE = "=====ALL JOBS DONE IN 1.0 MINUTES=====";
  private static final String REPORT = "Writing the summary report";
  private static final String FINISHED = "Process 'FragViz summary report' finished, exit code: 0";

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private final boolean wasHeadless = Fragpipe.headless;
  private final StreamingLogWriter wasStreamingLog = Fragpipe.streamingLog;
  private final boolean wasHeadlessLogSaved = Fragpipe.headlessLogSaved;
  private final TextConsole console = new TextConsole(false);

  @After
  public void tearDown() {
    Thread.interrupted();
    Fragpipe.headless = wasHeadless;
    Fragpipe.streamingLog = wasStreamingLog;
    Fragpipe.headlessLogSaved = wasHeadlessLogSaved;
  }

  /** As the console prints a line of the run. */
  private void print(String line) {
    console.append(Color.BLACK, line + "\n");
  }

  private static List<Path> logs(Path dir) throws IOException {
    try (Stream<Path> files = Files.list(dir)) {
      return files.filter(f -> f.getFileName().toString().startsWith("log_")).collect(Collectors.toList());
    }
  }

  private static Path onlyLog(Path dir) throws IOException {
    final List<Path> logs = logs(dir);
    assertEquals("one log: " + logs, 1, logs.size());
    return logs.get(0);
  }

  private static List<String> lines(Path log) throws IOException {
    return Files.readAllLines(log, StandardCharsets.UTF_8);
  }

  @Test
  public void theGuiSavesTheLogTheReportReadsAndAddsTheReportsLinesToItsEnd() throws IOException {
    Fragpipe.headless = false;
    final Path wd = tmp.newFolder("out").toPath();
    print("Task Runtimes:");
    console.append(Color.BLACK, "progress 50%\r"); // overwritten on the console: no line of the log
    print(DONE);

    final StreamingLogWriter held = FragpipeRun.holdRunLog(wd, console);

    final Path log = onlyLog(wd);
    final List<String> run = Arrays.asList("Task Runtimes:", DONE);
    assertEquals(run, lines(log));
    print(REPORT);
    print(FINISHED);
    assertEquals("the report reads the log as the run left it", run, lines(log));

    FragpipeRun.releaseRunLog(held, console);

    final List<String> all = Arrays.asList("Task Runtimes:", DONE, REPORT, FINISHED);
    assertEquals(all, lines(log));
    assertEquals("one log", log, onlyLog(wd));
    assertFalse("its lines end as the lines added to it do", new String(Files.readAllBytes(log), StandardCharsets.UTF_8).contains("\r"));
    print("the next run");
    assertEquals("the console writes to the log no more", all, lines(log));
  }

  /** A line of the console, printed on the bus's background queue as the Run tab prints. */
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

  /** Lines printed as the log is saved are in it, or added to it after, once each and in order. */
  @Test
  public void noLinePrintedAsTheLogIsSavedIsLostOrWrittenTwice() throws Exception {
    Fragpipe.headless = false;
    final Path wd = tmp.newFolder("out").toPath();
    final int n = 2000;
    final List<String> printed = new ArrayList<>();
    for (int i = 0; i < n; i++) {
      printed.add("line " + i);
    }
    Bus.register(this);
    try {
      final CountDownLatch halfway = new CountDownLatch(1);
      final Thread printer = new Thread(() -> {
        for (int i = 0; i < n; i++) {
          Bus.post(new Line(console, printed.get(i)));
          if (i == n / 2) {
            halfway.countDown();
          }
        }
      });
      printer.start();
      halfway.await();
      final StreamingLogWriter held = FragpipeRun.holdRunLog(wd, console);
      printer.join();
      FragpipeRun.releaseRunLog(held, console);
    } finally {
      Bus.unregister(this);
    }

    assertEquals(printed, lines(onlyLog(wd)));
  }

  /** Stop interrupts the run's thread as the report is written: the log is written all the same, the note with it. */
  @Test
  public void aStopLosesNoLineOfTheLog() throws IOException {
    Fragpipe.headless = false;
    final Path wd = tmp.newFolder("out").toPath();
    print(DONE);

    // Only the calls of the run's thread are interrupted: the console prints on the bus's queue, which a Stop does
    // not interrupt (and a JTextPane written on an interrupted thread may throw).
    Thread.currentThread().interrupt();
    final StreamingLogWriter held = FragpipeRun.holdRunLog(wd, console);
    assertTrue("the interrupt was lost", Thread.interrupted());
    print(REPORT);
    print(FragVizSummary.STOPPED_NOTE);
    Thread.currentThread().interrupt();
    FragpipeRun.releaseRunLog(held, console);
    assertTrue("the interrupt was lost", Thread.interrupted());

    assertEquals(Arrays.asList(DONE, REPORT, FragVizSummary.STOPPED_NOTE), lines(onlyLog(wd)));
  }

  @Test
  public void aHeadlessRunHoldsItsLiveLogAndAddsTheReportsLinesOnRelease() throws IOException {
    Fragpipe.headless = true;
    final Path wd = tmp.newFolder("out").toPath();
    final Path log = wd.resolve("log_live.txt");
    final StreamingLogWriter live = new StreamingLogWriter(log);
    console.setTap(live::accept);
    Fragpipe.streamingLog = live;
    Fragpipe.headlessLogSaved = false;
    print(DONE);

    final StreamingLogWriter held = FragpipeRun.holdRunLog(wd, console);

    assertSame(live, held);
    print(REPORT);
    assertEquals("the report reads the log as the run left it", Collections.singletonList(DONE), lines(log));
    FragpipeRun.releaseRunLog(held, console);
    assertEquals(Arrays.asList(DONE, REPORT), lines(log));
    assertEquals("no other log", Collections.singletonList(log), logs(wd));
    assertTrue("the shutdown hook has nothing left to write", Fragpipe.headlessLogSaved);
  }

  @Test
  public void noLogIsHeldWhenTheOutputFolderIsGone() {
    Fragpipe.headless = false;
    print(DONE);

    final StreamingLogWriter held = FragpipeRun.holdRunLog(tmp.getRoot().toPath().resolve("gone"), console);

    assertNull(held);
    FragpipeRun.releaseRunLog(held, console);
  }
}
