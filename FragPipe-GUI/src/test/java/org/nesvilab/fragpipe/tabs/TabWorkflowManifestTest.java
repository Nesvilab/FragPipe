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
import static org.junit.Assert.assertTrue;
import static org.junit.Assert.fail;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.stream.Collectors;
import java.util.stream.IntStream;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.HeadlessStep.BadInputException;
import org.nesvilab.fragpipe.api.InputLcmsFile;

/**
 * Reading a manifest: a byte order mark must not cost the first file, and a line that cannot be read,
 * such as a root path, must be reported instead of throwing or being dropped without a word.
 */
public class TabWorkflowManifestTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private static final String LINE_1 = "a.mzML\tA\t1\tDDA";
  private static final String LINE_2 = "b.mzML\tB\t2\tDIA";

  private Path write(byte[] bom, byte[] text) throws IOException {
    final Path p = tmp.newFile().toPath();
    final byte[] bytes = new byte[bom.length + text.length];
    System.arraycopy(bom, 0, bytes, 0, bom.length);
    System.arraycopy(text, 0, bytes, bom.length, text.length);
    Files.write(p, bytes);
    return p;
  }

  private static byte[] bytes(int... values) {
    final byte[] b = new byte[values.length];
    for (int i = 0; i < values.length; i++) {
      b[i] = (byte) values[i];
    }
    return b;
  }

  @Test
  public void aUtf8ManifestIsReadLineByLine() throws IOException {
    final Path p = write(new byte[0], (LINE_1 + "\r\n" + LINE_2 + "\n").getBytes(StandardCharsets.UTF_8));
    assertEquals(Arrays.asList(LINE_1, LINE_2), TabWorkflow.readManifestLines(p));
  }

  @Test
  public void theUtf8ByteOrderMarkIsNotPartOfTheFirstLine() throws IOException {
    final Path p = write(bytes(0xEF, 0xBB, 0xBF), (LINE_1 + "\n" + LINE_2).getBytes(StandardCharsets.UTF_8));
    assertEquals(Arrays.asList(LINE_1, LINE_2), TabWorkflow.readManifestLines(p));
  }

  @Test
  public void aManifestWithAUtf16ByteOrderMarkIsReadAsUtf16() throws IOException {
    final String text = LINE_1 + "\r\n" + LINE_2 + "\r\n";
    final Path le = write(bytes(0xFF, 0xFE), text.getBytes(StandardCharsets.UTF_16LE));
    final Path be = write(bytes(0xFE, 0xFF), text.getBytes(StandardCharsets.UTF_16BE));
    assertEquals(Arrays.asList(LINE_1, LINE_2), TabWorkflow.readManifestLines(le));
    assertEquals(Arrays.asList(LINE_1, LINE_2), TabWorkflow.readManifestLines(be));
  }

  @Test
  public void aManifestThatIsNotUtf8IsABadInput() throws IOException {
    final Path p = write(new byte[0], bytes('a', '.', 'm', 'z', 'M', 'L', 0xC3, 0x28, 0xFF));
    try {
      TabWorkflow.readManifestLines(p);
      fail("a manifest that is not UTF-8 must not load");
    } catch (BadInputException e) {
      assertTrue(e.getMessage(), e.getMessage().contains("not UTF-8") && e.getMessage().contains("save it as UTF-8"));
    }
  }

  @Test
  public void anEmptyManifestHasNoLines() throws IOException {
    assertEquals(Collections.emptyList(), TabWorkflow.readManifestLines(write(new byte[0], new byte[0])));
  }

  @Test
  public void blankLinesAndCommentsAreSkippedAndGoodLinesParsed() {
    final List<String> bad = new ArrayList<>();
    final List<InputLcmsFile> files = TabWorkflow.parseManifestLines(
        Arrays.asList("# comment", "", "  ", "// comment", LINE_1, LINE_2), bad);

    assertEquals(Collections.emptyList(), bad);
    assertEquals(2, files.size());
    assertEquals(Paths.get("a.mzML"), files.get(0).getPath());
    assertEquals("A", files.get(0).getExperiment());
    assertEquals(Integer.valueOf(1), files.get(0).getReplicate());
    assertEquals("DDA", files.get(0).getDataType());
    assertEquals("DIA", files.get(1).getDataType());
  }

  @Test
  public void aRootPathIsABadLineAndDoesNotThrow() {
    final String root = Paths.get("").toAbsolutePath().getRoot().toString(); // C:\ or /
    final List<String> bad = new ArrayList<>();
    final String rootLine = root + "\tA\t1\tDDA";

    final List<InputLcmsFile> files = TabWorkflow.parseManifestLines(Arrays.asList(rootLine, LINE_1), bad);

    assertEquals(Collections.singletonList(rootLine), bad);
    assertEquals(1, files.size());
  }

  @Test
  public void aReplicateThatIsNotANumberIsABadLine() {
    final List<String> bad = new ArrayList<>();
    final String line = "a.mzML\tA\tabc\tDDA";

    final List<InputLcmsFile> files = TabWorkflow.parseManifestLines(Collections.singletonList(line), bad);

    assertEquals(Collections.singletonList(line), bad);
    assertTrue(files.isEmpty());
  }

  @Test
  public void aReplicateWithSpacesAroundItIsANumber() {
    final List<String> bad = new ArrayList<>();

    final List<InputLcmsFile> files = TabWorkflow.parseManifestLines(Arrays.asList("a.mzML\tA\t 1\tDDA", "b.mzML\tB\t2 \tDDA"), bad);

    assertEquals(Collections.emptyList(), bad);
    assertEquals(Integer.valueOf(1), files.get(0).getReplicate());
    assertEquals(Integer.valueOf(2), files.get(1).getReplicate());
  }

  @Test
  public void aLineOfControlCharactersIsBlank() {
    final List<String> bad = new ArrayList<>();

    // the Ctrl-Z that `copy a+b c` appends, and a NUL
    final List<InputLcmsFile> files = TabWorkflow.parseManifestLines(Arrays.asList(LINE_1, "\u001A", "\u0000"), bad);

    assertEquals(Collections.emptyList(), bad);
    assertEquals(1, files.size());
  }

  @Test
  public void aLineCommentedOutStaysACommentEvenIfItsFileExists() throws IOException {
    final String existing = tmp.newFile("x.mzML").toPath().toAbsolutePath() + "\tA\t1\tDDA";
    final List<String> bad = new ArrayList<>();

    final List<InputLcmsFile> files = TabWorkflow.parseManifestLines(
        Arrays.asList("//" + existing, "#" + existing, "// TODO/check the replicates", LINE_1), bad);

    assertEquals(Collections.emptyList(), bad);
    assertEquals(1, files.size());
    assertEquals(Paths.get("a.mzML"), files.get(0).getPath());
  }

  @Test
  public void badLinesAreCountedAndListedUpToTen() {
    assertEquals("1 line could not be read (the path must name a file, the replicate must be a whole number): 'x'",
        TabWorkflow.badManifestLines(Collections.singletonList("x")).getMessage());

    final List<String> twelve = IntStream.rangeClosed(1, 12).mapToObj(i -> "line" + i).collect(Collectors.toList());
    final String message = TabWorkflow.badManifestLines(twelve).getMessage();
    assertTrue(message, message.startsWith("12 lines could not be read"));
    assertTrue(message, message.contains("'line10'") && !message.contains("'line11'"));
    assertTrue(message, message.endsWith(" and 2 more"));
  }
}
