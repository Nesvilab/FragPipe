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

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.regex.Pattern;
import org.junit.Assert;
import org.junit.Test;

/**
 * Verifies that {@link StreamingLogWriter}'s incremental progress-line collapse produces the same
 * bytes the old end-of-run approach did: {@code console.getText()} followed by removing every
 * {@code [^\n]+<marker>\n} run, where {@code <marker>} is the zero-width space that
 * {@code TextConsole.append} substitutes for a bare carriage return.
 */
public class StreamingLogWriterTest {

  // The carriage-return progress marker, built via a numeric char cast (no unicode escape) so the
  // test source stays free of invisible characters.
  private static final char ZW = (char) 0x200B;
  private static final String M = String.valueOf(ZW);

  // Reference implementation of the OLD end-of-run collapse, operating on '\n'-separated text (which
  // is what the JTextPane document holds - only '\n' is a newline there).
  private static final Pattern OLD_PROGRESS = Pattern.compile("[^\n]+" + M + "\n");

  private static String oldCollapse(String documentText) {
    return OLD_PROGRESS.matcher(documentText).replaceAll("");
  }

  /** Feed the whole transformed text as one chunk, then finish; return the file's contents. */
  private static String stream(String transformed) throws IOException {
    return streamChunks(new String[]{transformed});
  }

  /** Feed the transformed text in the given chunks (to exercise partial lines split across accepts). */
  private static String streamChunks(String[] chunks) throws IOException {
    Path tmp = Files.createTempFile("streaming-log-test", ".txt");
    try {
      StreamingLogWriter w = new StreamingLogWriter(tmp);
      for (String c : chunks) {
        w.accept(c);
      }
      w.finish();
      return new String(Files.readAllBytes(tmp), StandardCharsets.UTF_8);
    } finally {
      Files.deleteIfExists(tmp);
    }
  }

  @Test
  public void plainLinesArePreserved() throws IOException {
    Assert.assertEquals("line1\nline2\n", stream("line1\nline2\n"));
  }

  @Test
  public void overwrittenProgressLineIsDropped() throws IOException {
    // "abc\rdef\n" -> TextConsole -> "abc<M>\ndef\n" -> keep only "def"
    String transformed = "abc" + M + "\ndef\n";
    Assert.assertEquals("def\n", stream(transformed));
  }

  @Test
  public void multipleProgressRewritesCollapseToFinalLine() throws IOException {
    String transformed = "10%" + M + "\n50%" + M + "\n100%\n";
    Assert.assertEquals("100%\n", stream(transformed));
  }

  @Test
  public void partialLineSplitAcrossAcceptsIsReassembled() throws IOException {
    // A progress line and the following kept line arrive split across accept() calls.
    String[] chunks = {"ab", "c" + M + "\nde", "f\n"};
    Assert.assertEquals("def\n", streamChunks(chunks));
  }

  @Test
  public void trailingPartialLineWithoutNewlineIsFlushedOnFinish() throws IOException {
    Assert.assertEquals("partial", stream("partial"));
  }

  @Test
  public void trailingProgressLineWithoutNewlineIsDroppedOnFinish() throws IOException {
    Assert.assertEquals("", stream("progress" + M));
  }

  @Test
  public void acceptAfterFinishIsNoOp() throws IOException {
    Path tmp = Files.createTempFile("streaming-log-test", ".txt");
    try {
      StreamingLogWriter w = new StreamingLogWriter(tmp);
      w.accept("kept\n");
      w.finish();
      w.accept("ignored\n");   // must be a no-op after finish()
      w.finish();              // idempotent
      Assert.assertEquals("kept\n", new String(Files.readAllBytes(tmp), StandardCharsets.UTF_8));
    } finally {
      Files.deleteIfExists(tmp);
    }
  }

  /** The summary report reads the log while its own lines are held: they reach the file at finish(). */
  @Test
  public void heldTextReachesTheFileOnlyOnFinish() throws IOException {
    Path tmp = Files.createTempFile("streaming-log-test", ".txt");
    try {
      StreamingLogWriter w = new StreamingLogWriter(tmp);
      w.accept("ALL JOBS DONE\n");
      w.hold();
      w.accept("Writing the summary report\n50%" + M + "\n100%\n");
      Assert.assertEquals("ALL JOBS DONE\n", new String(Files.readAllBytes(tmp), StandardCharsets.UTF_8));
      w.finish();
      Assert.assertEquals("ALL JOBS DONE\nWriting the summary report\n100%\n", new String(Files.readAllBytes(tmp), StandardCharsets.UTF_8));
    } finally {
      Files.deleteIfExists(tmp);
    }
  }

  /** The GUI's log, saved from the console, gets what is printed after it at its end. */
  @Test
  public void appendingToKeepsWhatTheFileHas() throws IOException {
    Path tmp = Files.createTempFile("streaming-log-test", ".txt");
    try {
      Files.write(tmp, "saved\n".getBytes(StandardCharsets.UTF_8));
      StreamingLogWriter w = StreamingLogWriter.appendingTo(tmp);
      w.hold();
      w.accept("report\n");
      Assert.assertEquals("saved\n", new String(Files.readAllBytes(tmp), StandardCharsets.UTF_8));
      w.finish();
      Assert.assertEquals("saved\nreport\n", new String(Files.readAllBytes(tmp), StandardCharsets.UTF_8));
    } finally {
      Files.deleteIfExists(tmp);
    }
  }

  @Test
  public void matchesOldRegexForRepresentativeDocuments() throws IOException {
    String[] docs = {
        "",
        "just one line\n",
        "no trailing newline",
        "a\nb\nc\n",
        "download 0%" + M + "\ndownload 100%\nnext step\n",
        "keep1\n" + "overwrite" + M + "\n" + "keep2\n",
        // interleaved progress bars from two phases
        "phaseA 1" + M + "\nphaseA 2" + M + "\nphaseA done\nphaseB 1" + M + "\nphaseB done\n",
    };
    for (String doc : docs) {
      // The streaming writer only differs from the old regex on a trailing line that has no '\n'.
      // The old regex keeps such a line iff it does not end with the marker; StreamingLogWriter does
      // the same in finish(), so the two agree on every case here (all docs end in '\n' or in a
      // plain partial line).
      Assert.assertEquals("mismatch for: " + doc.replace(M, "<M>"), oldCollapse(doc), stream(doc));
    }
  }

  /**
   * The in-memory {@link StreamingLogWriter#collapseProgressLines} (used by the GUI log save and the
   * sub-mzml second-pass path, replacing the O(len^2) whole-document regex) must produce exactly the
   * same bytes as feeding the same text incrementally through accept()+finish().
   */
  @Test
  public void collapseProgressLinesMatchesStreaming() throws IOException {
    String[] docs = {
        "",
        "just one line\n",
        "no trailing newline",
        "a\nb\nc\n",
        "download 0%" + M + "\ndownload 100%\nnext step\n",
        "keep1\n" + "overwrite" + M + "\n" + "keep2\n",
        "phaseA 1" + M + "\nphaseA 2" + M + "\nphaseA done\nphaseB 1" + M + "\nphaseB done\n",
        "trailing progress no newline" + M,
    };
    for (String doc : docs) {
      Assert.assertEquals("mismatch for: " + doc.replace(M, "<M>"),
          stream(doc), StreamingLogWriter.collapseProgressLines(doc));
    }
  }

  /** collapseProgressLines must be linear, not O(len^2), on a huge single non-matching line. */
  @Test
  public void collapseProgressLinesIsLinearOnHugeLine() {
    StringBuilder sb = new StringBuilder();
    for (int i = 0; i < 40_000; i++) {
      sb.append("203.07937,495.18207;");   // ~800 KB, no CR marker -> nothing to collapse
    }
    String huge = sb.toString();
    long t0 = System.nanoTime();
    String out = StreamingLogWriter.collapseProgressLines(huge + "\n");
    long ms = (System.nanoTime() - t0) / 1_000_000;
    Assert.assertEquals(huge + "\n", out);            // kept verbatim
    Assert.assertTrue("collapseProgressLines took " + ms + " ms on an 800 KB line", ms < 2_000);
  }
}
