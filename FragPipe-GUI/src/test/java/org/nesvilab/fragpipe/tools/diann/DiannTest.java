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

package org.nesvilab.fragpipe.tools.diann;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;
import static org.junit.Assume.assumeTrue;

import java.io.File;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.Arrays;
import java.util.List;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.exceptions.ValidationException;
import org.nesvilab.fragpipe.messages.NoteConfigDiann;
import org.nesvilab.utils.OsUtils;

/**
 * FragPipe does not include DIA-NN: the Quant tab checks the executable the user sets ({@link Diann#configNote})
 * and posts what it found. A blank path is DIA-NN not set; a path that cannot be used gives the reason, and is never
 * thrown; a DIA-NN that prints its version gives that version.
 */
public class DiannTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void notSetIsNotValid() {
    final NoteConfigDiann note = new NoteConfigDiann();
    assertNull(note.path);
    assertEquals("N/A", note.version);
    assertNull(note.ex);
    assertFalse(note.isValid());
  }

  /** Blank, or only quotes around nothing: DIA-NN not set, with no reason to show. */
  @Test
  public void aBlankPathIsNotSet() {
    for (String path : Arrays.asList(null, "", "  ", "\"\"", " \" \" ")) {
      final NoteConfigDiann note = Diann.configNote(path);
      assertFalse(String.valueOf(path), note.isValid());
      assertNull(String.valueOf(path), note.ex);
      assertNull(String.valueOf(path), note.path);
      assertEquals(String.valueOf(path), "N/A", note.version);
    }
  }

  /** A placeholder left in a workflow file, or a path with a character no file name can hold. */
  @Test
  public void aPathThatIsNotAPathIsReportedNotThrown() {
    for (String path : Arrays.asList("<path to DiaNN.exe>", "C:\\bad|name\\DiaNN.exe")) {
      final NoteConfigDiann note = Diann.configNote(path);
      assertNotUsable(path, note);
      assertEquals(path, note.path);
    }
  }

  @Test
  public void aMissingFileOrAFolderCannotBeUsed() throws IOException {
    final String folder = tmp.newFolder("DIA-NN").getAbsolutePath();
    final String missing = new File(folder, "DiaNN.exe").getAbsolutePath();
    for (String path : Arrays.asList(folder, missing)) {
      final NoteConfigDiann note = Diann.configNote(path);
      assertNotUsable(path, note);
      assertTrue(note.ex.getMessage(), note.ex.getMessage().contains(path));
    }
  }

  /** DIA-NN.exe opens DIA-NN's window, so it is refused before it is run, and DiaNN.exe is named instead. */
  @Test
  public void diannsGraphicalInterfaceIsNotRun() throws IOException {
    final String gui = tmp.newFile("DIA-NN.exe").getAbsolutePath();
    final NoteConfigDiann note = Diann.configNote(gui);
    assertNotUsable(gui, note);
    assertTrue(note.ex.getMessage(), note.ex.getMessage().contains("DiaNN.exe"));
  }

  /** Windows' "Copy as path" puts quotes around the path; DIA-NN's process is given it without them. */
  @Test
  public void quotesAroundThePathAreTakenOff() {
    assertEquals("C:\\Program Files\\DIA-NN\\2.2.0\\DiaNN.exe",
        Diann.unquote("\"C:\\Program Files\\DIA-NN\\2.2.0\\DiaNN.exe\""));
    assertEquals("/opt/diann/diann-linux", Diann.unquote("  /opt/diann/diann-linux "));
    assertEquals("\"", Diann.unquote("\""));
    assertEquals("", Diann.unquote(null));

    final String missing = new File(tmp.getRoot(), "DiaNN.exe").getAbsolutePath();
    assertEquals(missing, Diann.configNote("\"" + missing + "\"").path);
  }

  @Test
  public void aDiannThatPrintsItsVersionIsValid() throws IOException {
    assumeTrue("runs a shell script", OsUtils.isUnix());
    final Path bin = script("diann-linux", "echo 'DIA-NN 1.9.2 (Data-Independent Acquisition by Neural Networks)'");

    final NoteConfigDiann note = Diann.configNote("\"" + bin + "\"");

    assertTrue(note.toString(), note.isValid());
    assertNull(note.ex);
    assertEquals(bin.toString(), note.path);
    assertEquals("1.9.2", note.version);
    assertTrue(note.compareVersion("1.9") >= 0);
    assertTrue(note.compareVersion("2.0") < 0);
  }

  @Test
  public void aProgramThatPrintsNoDiannVersionCannotBeUsed() throws IOException {
    assumeTrue("runs a shell script", OsUtils.isUnix());
    final Path bin = script("not-diann", "echo 'usage: not-diann [options]'");

    assertNotUsable(bin.toString(), Diann.configNote(bin.toString()));
  }

  /**
   * A relative path is checked against FragPipe's working folder and kept absolute: DIA-NN's run starts in the output
   * folder, where the relative path would name another file. The file here is empty, so nothing is run on any OS.
   */
  @Test
  public void aRelativePathIsMadeAbsoluteOnceItNamesAFile() throws IOException {
    final Path workingFolder = Paths.get("").toAbsolutePath();
    final TemporaryFolder inWorkingFolder = new TemporaryFolder(workingFolder.toFile());
    inWorkingFolder.create();
    try {
      final Path file = inWorkingFolder.newFile("diann-linux").toPath();
      final String folder = workingFolder.relativize(inWorkingFolder.getRoot().toPath()).toString();
      final String relative = Paths.get(folder, "..", folder, "diann-linux").toString();
      final String absolute = file.toAbsolutePath().normalize().toString();

      final NoteConfigDiann note = Diann.configNote(relative);

      assertNotUsable(relative, note);
      assertEquals(absolute, note.path);
      assertTrue("checked as the absolute path: " + note.ex.getMessage(), note.ex.getMessage().contains(absolute));
    } finally {
      inWorkingFolder.delete();
    }
  }

  /**
   * On Windows, a program that runs but does not print DIA-NN's version cannot be used. Windows' hostname.exe, copied
   * as DiaNN.exe, prints no version and exits at once; the timeout keeps a program that does not from holding the
   * build.
   */
  @Test(timeout = 60_000)
  public void onWindowsAProgramThatPrintsNoDiannVersionCannotBeUsed() throws IOException {
    final Path bin = tmp.getRoot().toPath().resolve("DiaNN.exe");
    Files.copy(windowsHostname(), bin);

    final NoteConfigDiann note = Diann.configNote(bin.toString());

    assertNotUsable(bin.toString(), note);
    assertEquals(bin.toString(), note.path);
    assertTrue(note.ex.getMessage(), note.ex.getMessage().contains("Version string not found"));
  }

  /**
   * On Windows, a file that is not an .exe is not DIA-NN for Windows, such as DIA-NN's Linux binary. The file here is
   * a program Windows can start, hostname.exe without its extension, so that the check gets as far as the extension.
   */
  @Test(timeout = 60_000)
  public void onWindowsAFileThatIsNotAnExeIsNotAWindowsVersion() throws IOException {
    final Path bin = tmp.getRoot().toPath().resolve("diann-linux");
    Files.copy(windowsHostname(), bin);

    final NoteConfigDiann note = Diann.configNote(bin.toString());

    assertNotUsable(bin.toString(), note);
    assertTrue(note.ex.getMessage(), note.ex.getMessage().contains("not a windows version"));
  }

  /** The reason a DIA-NN executable cannot be used is shown in its balloon as text, not read as HTML. */
  @Test
  public void theBalloonShowsTheReasonAsText() {
    assertEquals("\"&lt;path to DiaNN.exe&gt;\" &amp;lt; is not a path",
        DiannPanel.escapeHtml("\"<path to DiaNN.exe>\" &lt; is not a path"));
  }

  @Test
  public void diann182Beta8OrdersBefore19() {
    assertTrue("1.8.2 beta 8 orders before 1.9, as the DIA-NN panel needs",
        new NoteConfigDiann("DiaNN.exe", "1.8.2 beta 8", null, true).compareVersion("1.9") < 0);
  }

  private static void assertNotUsable(String path, NoteConfigDiann note) {
    assertFalse(path, note.isValid());
    assertTrue(path + ": " + note.ex, note.ex instanceof ValidationException);
    assertEquals(path, "N/A", note.version);
  }

  /** Windows' hostname.exe; the test is skipped on another OS, or without it. */
  private static Path windowsHostname() {
    assumeTrue("runs a Windows program", OsUtils.isWindows());
    final String systemRoot = System.getenv("SystemRoot");
    assumeTrue("SystemRoot is not set", systemRoot != null);
    final Path hostname = Paths.get(systemRoot, "System32", "hostname.exe");
    assumeTrue("no " + hostname, Files.isRegularFile(hostname));
    return hostname;
  }

  /** An executable shell script named {@code name} that runs {@code line}. */
  private Path script(String name, String line) throws IOException {
    final Path bin = tmp.getRoot().toPath().resolve(name);
    Files.write(bin, List.of("#!/bin/sh", line), StandardCharsets.UTF_8);
    assertTrue(bin.toFile().setExecutable(true));
    return bin;
  }
}
