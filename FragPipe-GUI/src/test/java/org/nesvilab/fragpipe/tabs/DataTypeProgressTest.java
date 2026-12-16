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

package org.nesvilab.fragpipe.tabs;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import java.awt.Component;
import java.awt.Container;
import java.awt.GraphicsEnvironment;
import java.awt.Window;
import java.awt.event.WindowEvent;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicReference;
import javax.swing.AbstractButton;
import javax.swing.JDialog;
import javax.swing.JProgressBar;
import javax.swing.SwingUtilities;
import org.junit.Assume;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.DataTypeDetector;
import org.nesvilab.fragpipe.api.DataTypeDetector.Batch;
import org.nesvilab.fragpipe.api.DataTypeDetector.Result;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * Reading the data types of added files has no time limit: a read that takes long shows a window with a bar of the
 * files read and a Stop button, which closes itself when every file is read. Stop gives the files not read yet the
 * file-name rule.
 */
public class DataTypeProgressTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  /** Reads that run only when the test says ({@link #runAll}). */
  private final List<Runnable> queued = Collections.synchronizedList(new ArrayList<>());

  @Test
  public void theBarCountsTheFilesRead() {
    assertEquals("12 of 40 files read", DataTypeProgress.progressText(12, 40));
    assertEquals("0 of 1 file read", DataTypeProgress.progressText(0, 1));
  }

  @Test
  public void aQuickReadReturnsTheDataTypes() throws IOException {
    final Path mgf = write("DIA_run.mgf");
    final Map<Path, Result> r = DataTypeProgress.read(null, Collections.singletonList(mgf), 4);
    assertEquals("DDA", r.get(mgf).dataType);
  }

  @Test
  public void theWindowShowsTheFilesReadAndStopStopsTheReading() throws Exception {
    requireDisplay();
    final Batch batch = DataTypeDetector.start(Arrays.asList(write("a.mgf"), write("b.mgf")), queued::add);
    final AtomicReference<JDialog> dialog = new AtomicReference<>();
    PanelTestSupport.settle(() -> dialog.set(DataTypeProgress.create(null, batch)));
    final JDialog dlg = dialog.get();
    try {
      assertEquals(DataTypeProgress.TITLE, dlg.getTitle());
      assertTrue(dlg.isModal());
      assertEquals("0 of 2 files read", bar(dlg).getString());
      PanelTestSupport.settle(() -> stopButton(dlg).doClick());
      assertFalse("the window is closed", dlg.isDisplayable());
      assertEquals(DataTypeDetector.STOPPED, batch.results().values().iterator().next().evidence);
    } finally {
      PanelTestSupport.settle(dlg::dispose);
      runAll();
    }
  }

  @Test
  public void theWindowClosesItselfOnceEveryFileIsRead() throws Exception {
    requireDisplay();
    final Path a = write("a.mgf");
    final Batch batch = DataTypeDetector.start(Arrays.asList(a, write("b.wiff")), queued::add);
    final Map<Path, Result> r = awaitOnTheEventThread(batch, () -> {
      final JDialog dlg = showingWindow();
      assertNotNull("the window shows after " + DataTypeProgress.QUIET_MS + " ms", dlg);
      runAll();
    });
    assertEquals("DDA", r.get(a).dataType);
    assertNull(showingWindow());
  }

  @Test
  public void closingTheWindowStopsTheReadingAndAddsEveryFile() throws Exception {
    requireDisplay();
    final Path a = write("a.mgf"), b = write("b.mgf");
    final Batch batch = DataTypeDetector.start(Arrays.asList(a, b), queued::add);
    final Map<Path, Result> r = awaitOnTheEventThread(batch, () -> {
      queued.get(0).run(); // a is read, b is not
      final JDialog dlg = showingWindow();
      assertNotNull(dlg);
      SwingUtilities.invokeLater(() -> dlg.dispatchEvent(new WindowEvent(dlg, WindowEvent.WINDOW_CLOSING)));
    });
    try {
      assertEquals(Arrays.asList(a, b), new ArrayList<>(r.keySet()));
      assertEquals("DDA", r.get(a).dataType);
      assertNull(r.get(b).dataType);
      assertEquals(DataTypeDetector.STOPPED, r.get(b).evidence);
      assertNull(showingWindow());
    } finally {
      runAll();
    }
  }

  /**
   * Waits for {@code batch} on the event thread, as adding files does, while {@code meanwhile} runs on this thread once
   * the window has had time to show.
   */
  private static Map<Path, Result> awaitOnTheEventThread(Batch batch, ThrowingRunnable meanwhile) throws Exception {
    final AtomicReference<Map<Path, Result>> out = new AtomicReference<>();
    SwingUtilities.invokeLater(() -> out.set(DataTypeProgress.await(null, batch)));
    final long until = System.currentTimeMillis() + 10_000;
    while (showingWindow() == null && System.currentTimeMillis() < until) {
      Thread.sleep(20);
    }
    meanwhile.run();
    while (out.get() == null && System.currentTimeMillis() < until) {
      Thread.sleep(20);
    }
    assertNotNull("the adding went on", out.get());
    return out.get();
  }

  private interface ThrowingRunnable {

    void run() throws Exception;
  }

  private void runAll() {
    final List<Runnable> tasks;
    synchronized (queued) {
      tasks = new ArrayList<>(queued);
      queued.clear();
    }
    tasks.forEach(Runnable::run);
  }

  /** The window that shows the reading, if one shows. */
  private static JDialog showingWindow() {
    for (Window w : Window.getWindows()) {
      if (w instanceof JDialog && w.isShowing() && DataTypeProgress.TITLE.equals(((JDialog) w).getTitle())) {
        return (JDialog) w;
      }
    }
    return null;
  }

  private static JProgressBar bar(Container root) {
    return (JProgressBar) PanelTestSupport.descendants(root).stream().filter(c -> c instanceof JProgressBar)
        .findFirst().orElseThrow(AssertionError::new);
  }

  private static AbstractButton stopButton(Container root) {
    for (Component c : PanelTestSupport.descendants(root)) {
      if (c instanceof AbstractButton && "Stop".equals(((AbstractButton) c).getText())) {
        return (AbstractButton) c;
      }
    }
    throw new AssertionError("no Stop button");
  }

  private static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  private Path write(String name) throws IOException {
    final Path p = tmp.getRoot().toPath().resolve(name);
    Files.write(p, "BEGIN IONS\nEND IONS\n".getBytes(StandardCharsets.ISO_8859_1));
    return p;
  }
}
