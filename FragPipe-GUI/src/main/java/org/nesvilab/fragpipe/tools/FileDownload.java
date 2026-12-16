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

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.BooleanSupplier;
import java.util.function.LongConsumer;
import java.util.function.Supplier;
import javax.swing.SwingUtilities;
import okio.BufferedSink;
import okio.Okio;
import okio.Sink;
import okio.Source;
import org.nesvilab.fragpipe.api.Bus;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * Saves a download to its file while a progress window shows how far it got. FragPipe's own update
 * packages use it, each with its own window.
 */
public final class FileDownload {

  private static final Logger log = LoggerFactory.getLogger(FileDownload.class);
  /** The most the copy asks the body for in one read. */
  static final long CHUNK_BYTES = 8192;

  /** A download's progress window. Closing it is how the user cancels the download. */
  public interface Window {

    boolean isCancel();

    void close();
  }

  private FileDownload() {
  }

  /**
   * Writes {@code body} to {@code file}, a sink just opened on {@code target}, as the bytes arrive,
   * and passes the running total to {@code onProgress} after each read. The window from
   * {@code openWindow} is created on the EDT unless the download has ended by then, and is closed and
   * taken off the bus when the download ends, however it ends.
   *
   * @return true when the whole body was written; false when the user closed the window to cancel.
   * A cancelled or failed download deletes {@code target}. A target that could not be opened never
   * gets here, so whatever was there stays.
   */
  public static boolean save(Source body, Sink file, Path target, Supplier<? extends Window> openWindow,
      LongConsumer onProgress) throws IOException {
    final AtomicBoolean ended = new AtomicBoolean(false);
    final AtomicReference<Window> window = new AtomicReference<>();
    SwingUtilities.invokeLater(() -> {
      // Under the lock, so the download cannot end between the check and the window appearing.
      synchronized (ended) {
        if (!ended.get()) {
          final Window w = openWindow.get();
          Bus.registerQuietly(w);
          window.set(w);
        }
      }
    });

    try {
      return write(body, file, target, onProgress, () -> {
        final Window w = window.get();
        return w != null && w.isCancel();
      });
    } finally {
      final Window w;
      synchronized (ended) {
        ended.set(true);
        w = window.get();
      }
      // Outside the lock: disposing a window off the EDT waits for the EDT.
      if (w != null) {
        Bus.unregister(w);
        w.close();
      }
    }
  }

  private static boolean write(Source body, Sink file, Path target, LongConsumer onProgress,
      BooleanSupplier isCancelled) throws IOException {
    boolean complete = false;
    try {
      try (BufferedSink sink = Okio.buffer(file)) {
        long total = 0;
        long read;
        while ((read = body.read(sink.getBuffer(), CHUNK_BYTES)) != -1) {
          // Hands the full segments to the file, so the download never piles up in memory.
          sink.emitCompleteSegments();
          total += read;
          onProgress.accept(total);
          if (isCancelled.getAsBoolean()) {
            return false;
          }
        }
      }
      complete = true;
      return true;
    } finally {
      if (!complete) {
        deletePartial(target);
      }
    }
  }

  private static void deletePartial(Path target) {
    try {
      Files.deleteIfExists(target);
    } catch (IOException e) {
      log.warn("Could not delete the incomplete download {}", target, e);
    }
  }
}
