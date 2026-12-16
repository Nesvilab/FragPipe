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

package org.nesvilab.fragpipe.tools;

import static org.junit.Assert.assertArrayEquals;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;
import static org.junit.Assert.fail;

import java.io.IOException;
import java.io.InterruptedIOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Random;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.function.Supplier;
import javax.swing.SwingUtilities;
import okio.Buffer;
import okio.Okio;
import okio.Source;
import okio.Timeout;
import org.greenrobot.eventbus.Subscribe;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.Bus;

/**
 * The copy every download shares: it writes to disk as the bytes arrive, reports progress, deletes
 * what it wrote when cancelled or failed, and never leaves its window open or on the bus. The window
 * is a stand-in, so the lifecycle is checked without drawing anything.
 */
public class FileDownloadTest {

  /** What the copy asks for per read, so each read below hands out exactly one chunk. */
  private static final int CHUNK = (int) FileDownload.CHUNK_BYTES;

  @Rule
  public final TemporaryFolder tmp = new TemporaryFolder();

  /** Stands in for a progress window: records that it was closed, and cancels when told to. */
  public static class FakeWindow implements FileDownload.Window {

    volatile boolean cancel;
    volatile boolean closed;

    @Override
    public boolean isCancel() {
      return cancel;
    }

    @Override
    public void close() {
      closed = true;
    }

    /** Bus.registerQuietly registers only an object with a @Subscribe method. */
    @Subscribe
    public void on(Ping ignored) {
    }
  }

  public static class Ping {
  }

  /** A body handed out at most {@link #CHUNK} bytes per read, with a hook before each read. */
  private static class Body implements Source {

    private final byte[] data;
    private int pos;
    private int reads;

    Body(byte[] data) {
      this.data = data;
    }

    /** Called before each read with its number, counting from 1. */
    void beforeRead(int read) throws IOException {
    }

    @Override
    public long read(Buffer sink, long byteCount) throws IOException {
      beforeRead(++reads);
      if (pos == data.length) {
        return -1;
      }
      final int n = (int) Math.min(Math.min(byteCount, CHUNK), data.length - pos);
      sink.write(data, pos, n);
      pos += n;
      return n;
    }

    @Override
    public Timeout timeout() {
      return Timeout.NONE;
    }

    @Override
    public void close() {
    }
  }

  @Test
  public void writesTheWholeBodyToDiskAsItArrivesAndReportsProgress() throws IOException {
    final byte[] data = bytes(10 * CHUNK + 100);
    final Path target = tmp.getRoot().toPath().resolve("MSFragger-4.1.zip");
    final List<Long> progress = new CopyOnWriteArrayList<>();
    final long[] onDiskAfterEightReads = {-1};
    final Body body = new Body(data) {
      @Override
      void beforeRead(int read) throws IOException {
        if (read == 9) {
          // Read back through a fresh stream: a directory's size can lag for an open file on NTFS.
          onDiskAfterEightReads[0] = Files.readAllBytes(target).length;
        }
      }
    };

    assertTrue(FileDownload.save(body, Okio.sink(target), target, FakeWindow::new, progress::add));

    assertArrayEquals(data, Files.readAllBytes(target));
    assertTrue("only " + onDiskAfterEightReads[0] + " bytes on disk after eight reads of " + CHUNK,
        onDiskAfterEightReads[0] >= 7L * CHUNK);
    assertEquals(11, progress.size());
    for (int i = 1; i < progress.size(); i++) {
      assertTrue(progress.toString(), progress.get(i) > progress.get(i - 1));
    }
    assertEquals(Long.valueOf(data.length), progress.get(progress.size() - 1));
  }

  @Test(timeout = 20_000)
  public void cancelDeletesThePartialFileAndClosesTheWindow() throws Exception {
    final Path target = tmp.getRoot().toPath().resolve("IonQuant-1.11.jar");
    final CountDownLatch shown = new CountDownLatch(1);
    final FakeWindow window = new FakeWindow();
    window.cancel = true; // as if the user closed it as soon as it appeared
    final Supplier<FakeWindow> openWindow = () -> {
      shown.countDown();
      return window;
    };

    // One chunk, then a byte per read until the copy notices the cancel.
    final Source endless = new Body(new byte[0]) {
      private boolean first = true;

      @Override
      public long read(Buffer sink, long byteCount) throws IOException {
        if (first) {
          first = false;
          sink.write(new byte[CHUNK]);
          return CHUNK;
        }
        await(shown);
        sink.writeByte(0);
        return 1;
      }
    };

    assertFalse(FileDownload.save(endless, Okio.sink(target), target, openWindow, p -> {}));

    assertFalse("a cancelled download must not leave its file behind", Files.exists(target));
    assertTrue(window.closed);
    assertFalse(Bus.isRegistered(window));
  }

  @Test
  public void failureDeletesThePartialFileAndClosesAnyWindow() throws Exception {
    final Path target = tmp.getRoot().toPath().resolve("diaTracer-1.2.exe");
    final List<FakeWindow> opened = new CopyOnWriteArrayList<>();
    final Body body = new Body(bytes(10 * CHUNK)) {
      @Override
      void beforeRead(int read) throws IOException {
        if (read == 4) {
          throw new IOException("connection reset");
        }
      }
    };

    try {
      FileDownload.save(body, Okio.sink(target), target, () -> opened(opened), p -> {});
      fail("expected the body's IOException");
    } catch (IOException expected) {
      assertEquals("connection reset", expected.getMessage());
    }

    assertFalse("a failed download must not leave its file behind", Files.exists(target));
    SwingUtilities.invokeAndWait(() -> {});
    assertNoneLeftOpen(opened);
  }

  /** A download that ends before the EDT gets to its window never shows one. */
  @Test
  public void windowIsNotOpenedOnceTheDownloadHasEnded() throws Exception {
    final Path target = tmp.getRoot().toPath().resolve("small.bin");
    final List<FakeWindow> opened = new CopyOnWriteArrayList<>();
    final CountDownLatch release = new CountDownLatch(1);
    SwingUtilities.invokeLater(() -> awaitUninterruptibly(release));
    try {
      assertTrue(FileDownload.save(new Body(bytes(CHUNK)), Okio.sink(target), target,
          () -> opened(opened), p -> {}));
    } finally {
      release.countDown();
    }
    SwingUtilities.invokeAndWait(() -> {});

    assertTrue("a window opened after the download had ended: " + opened, opened.isEmpty());
    assertEquals(CHUNK, Files.size(target));
  }

  @Test(timeout = 20_000)
  public void windowOpenedDuringTheDownloadIsClosedAndLeavesTheBus() throws Exception {
    final Path target = tmp.getRoot().toPath().resolve("tool.jar");
    final CountDownLatch shown = new CountDownLatch(1);
    final FakeWindow window = new FakeWindow();
    final Body body = new Body(bytes(3 * CHUNK)) {
      @Override
      void beforeRead(int read) throws IOException {
        if (read == 2) {
          await(shown);
        }
      }
    };

    assertTrue(FileDownload.save(body, Okio.sink(target), target, () -> {
      shown.countDown();
      return window;
    }, p -> {}));

    assertTrue(window.closed);
    assertFalse(Bus.isRegistered(window));
  }

  private static FakeWindow opened(List<FakeWindow> opened) {
    final FakeWindow window = new FakeWindow();
    opened.add(window);
    return window;
  }

  private static void assertNoneLeftOpen(List<FakeWindow> opened) {
    for (FakeWindow window : opened) {
      assertTrue(window.closed);
      assertFalse(Bus.isRegistered(window));
    }
  }

  private static byte[] bytes(int n) {
    final byte[] data = new byte[n];
    new Random(42).nextBytes(data);
    return data;
  }

  private static void await(CountDownLatch latch) throws IOException {
    try {
      if (!latch.await(10, TimeUnit.SECONDS)) {
        throw new IOException("the progress window was never opened");
      }
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw new InterruptedIOException();
    }
  }

  private static void awaitUninterruptibly(CountDownLatch latch) {
    try {
      latch.await(10, TimeUnit.SECONDS);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
  }
}
