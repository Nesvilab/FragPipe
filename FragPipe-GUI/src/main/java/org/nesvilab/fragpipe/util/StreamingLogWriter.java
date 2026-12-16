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

import java.io.BufferedWriter;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * Writes a FragPipe console log to disk incrementally as text is produced, instead of
 * reconstructing it from a Swing document at the end of a run.
 *
 * <p>Fed via {@link org.nesvilab.utils.swing.TextConsole}'s "tap" with the exact strings that get
 * inserted into the console document (already ANSI-resolved and with '\r' rewritten to the
 * zero-width-space + newline marker), so the file content matches what {@code console.getText()}
 * would have produced.
 *
 * <p>Progress-line collapse mirrors the old end-of-run regex that removed every
 * {@code [^\n]+\u200B\n} run: any line whose last character before the newline is the
 * zero-width-space marker is an overwritten carriage-return progress line and is dropped; every
 * other line is kept. Output always uses '\n' line endings.
 *
 * <p>Durability: {@link #accept(String)} flushes after every chunk, so the on-disk log is always
 * current and survives a SIGKILL / crash / power loss - except while it is {@link #hold() held}.
 *
 * <p>Thread-safety: all mutating methods synchronize on this instance. That monitor is deliberately
 * distinct from the {@code TextConsole} monitor, so {@link #finish()} (called from shutdown/finalizer
 * paths) never contends on the console document lock.
 */
public final class StreamingLogWriter {
  private static final Logger log = LoggerFactory.getLogger(StreamingLogWriter.class);
  private static final char CR_MARKER = '\u200B';

  public final Path path;
  private final BufferedWriter w;
  private final StringBuilder line = new StringBuilder();
  private boolean closed = false;
  private StringBuilder held = null; // while held: the chunks accept() took, which finish() writes

  public StreamingLogWriter(Path path) throws IOException {
    this(path, StandardOpenOption.TRUNCATE_EXISTING);
  }

  private StreamingLogWriter(Path path, StandardOpenOption mode) throws IOException {
    this.path = path;
    if (path.getParent() != null) {
      Files.createDirectories(path.getParent());
    }
    this.w = Files.newBufferedWriter(path, StandardOpenOption.CREATE, StandardOpenOption.WRITE, mode);
  }

  /** A writer that adds to the end of the log {@code path}, such as the one the GUI saved from its console. */
  public static StreamingLogWriter appendingTo(Path path) throws IOException {
    return new StreamingLogWriter(path, StandardOpenOption.APPEND);
  }

  /**
   * Holds what {@link #accept(String)} takes from now on in memory, and {@link #finish()} writes it: until then the
   * file ends where the log was when this was called. The summary report reads the run's log while what it prints
   * itself is held, and that goes to the end of the log once it has ended.
   */
  public synchronized void hold() {
    if (!closed && held == null) {
      held = new StringBuilder();
    }
  }

  /** Feed one chunk of already-transformed console text (exactly as inserted into the document). */
  public synchronized void accept(String s) {
    if (closed || s == null) {
      return;
    }
    if (held != null) {
      held.append(s);
      return;
    }
    try {
      write(s);
      w.flush();
    } catch (IOException e) {
      // Best effort: never let logging break the run.
      log.debug("StreamingLogWriter.accept failed", e);
    }
  }

  private void write(String s) throws IOException {
    for (int i = 0; i < s.length(); i++) {
      char c = s.charAt(i);
      if (c == '\n') {
        flushLine();
      } else {
        line.append(c);
      }
    }
  }

  private void flushLine() throws IOException {
    int len = line.length();
    if (len == 0 || line.charAt(len - 1) != CR_MARKER) {   // keep non-progress lines
      String out = line.toString();
      if (out.indexOf(CR_MARKER) >= 0) {                   // defensive; should not occur in kept line
        out = out.replace("\u200B", "");
      }
      w.write(out);
      w.write('\n');
    }
    line.setLength(0);
  }

  /**
   * Collapse overwritten carriage-return progress lines out of a full console-document string,
   * applying the same rule the incremental writer uses per chunk: split on '\n', drop any line
   * whose last character is the {@link #CR_MARKER} (an overwritten progress line, dropped together
   * with its newline), keep every other line (stripping any stray marker defensively), and a
   * trailing line with no newline is kept iff it is not itself a progress line.
   *
   * <p>This is the O(n) replacement for the old end-of-run collapse
   * {@code getText().replaceAll("[^\n]+​\n", "")}: that regex backtracks catastrophically
   * (O(len^2)) on the very long single lines produced by large parameter values - e.g. a big
   * glycan database yields a ~680 KB {@code mass_offsets_detailed} line - and could take hours to
   * "clean" a log for a glyco run. Producing the same bytes {@code console.getText()} + that regex
   * did (modulo the documented trailing-marker edge case, which matches {@link #finish()}), it also
   * fixes a latent platform bug: the old code used {@code System.lineSeparator()}, so on Windows
   * the marker + "\r\n" never matched the document's marker + "\n" and progress lines were never
   * collapsed at all.
   */
  public static String collapseProgressLines(String text) {
    if (text == null || text.isEmpty()) {
      return text;
    }
    int n = text.length();
    StringBuilder out = new StringBuilder(n);
    int start = 0;
    for (int i = 0; i < n; i++) {
      if (text.charAt(i) == '\n') {
        appendKeptLine(out, text, start, i, true);
        start = i + 1;
      }
    }
    if (start < n) {   // trailing line with no newline
      appendKeptLine(out, text, start, n, false);
    }
    return out.toString();
  }

  /** Append text[from, to) (a single line, 'to' exclusive) unless it is an overwritten progress line. */
  private static void appendKeptLine(StringBuilder out, String text, int from, int to, boolean withNewline) {
    if (to > from && text.charAt(to - 1) == CR_MARKER) {
      return;   // overwritten carriage-return progress line: drop it (and its newline)
    }
    for (int i = from; i < to; i++) {
      char c = text.charAt(i);
      if (c != CR_MARKER) {   // defensive: strip stray markers, mirroring flushLine()
        out.append(c);
      }
    }
    if (withNewline) {
      out.append('\n');
    }
  }

  /** Write what is {@link #hold() held}, flush any trailing partial line and close. Idempotent; safe from a shutdown hook. */
  public synchronized void finish() {
    if (closed) {
      return;
    }
    closed = true;
    try {
      if (held != null) {
        final String s = held.toString();
        held = null;
        write(s);
      }
      int len = line.length();
      if (len > 0 && line.charAt(len - 1) != CR_MARKER) {
        w.write(line.toString().replace("\u200B", ""));
      }
      line.setLength(0);
      w.flush();
      w.close();
    } catch (IOException e) {
      log.debug("StreamingLogWriter.finish failed", e);
    }
  }
}
