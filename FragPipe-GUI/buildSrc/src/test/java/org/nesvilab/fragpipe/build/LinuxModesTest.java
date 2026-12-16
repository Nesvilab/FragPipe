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

package org.nesvilab.fragpipe.build;

import static org.junit.Assert.assertEquals;

import java.io.ByteArrayInputStream;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.FileSystem;
import java.nio.file.FileSystems;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFilePermission;
import java.util.EnumSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;

/**
 * A Windows build keeps no execute bits, so the Linux zip sets every entry's mode: 755 for folders and for the
 * files Linux runs or loads as code (ELF programs and shared libraries, #! scripts), 644 for every other file.
 */
public class LinuxModesTest {

  private static final byte[] ELF = {0x7F, 'E', 'L', 'F', 2, 1, 1, 0};
  private static final String LFS_POINTER = "version https://git-lfs.github.com/spec/v1\n"
      + "oid sha256:58415972a7000000000000000000000000000000000000000000000000000000\nsize 31457280\n";

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private static final LinuxExecPaths EXEC = LinuxExecPaths.of(Components.parse(
      "{\"schema\": 1, \"store\": \"https://github.com/Nesvilab/FragPipe-tools\", \"components\": [{\"name\": \"fragdia\","
          + " \"category\": \"engines\", \"version\": \"0.1.5\", \"assets\": {\"linux\": {\"name\": \"fragdia-0.1.5-linux.zip\"}},"
          + " \"exec\": [\"linux/fragdia\"]}]}"), Edition.ACADEMIC, List.of());

  private static int fileMode(String path, byte[] content) throws IOException {
    return LinuxModes.fileMode(EXEC, path, new ByteArrayInputStream(content));
  }

  private static byte[] text(String s) {
    return s.getBytes(StandardCharsets.UTF_8);
  }

  @Test
  public void elfFilesAndScriptsAre755() throws IOException {
    assertEquals(0755, fileMode("tools/third-party/percolator/linux/percolator", ELF));
    assertEquals(0755, fileMode("tools/third-party/sometool/linux/libsometool.so", ELF));
    assertEquals(0755, fileMode("bin/fragpipe", text("#!/bin/sh\nexec java -jar lib/fragpipe.jar\n")));
  }

  @Test
  public void everyOtherFileIs644() throws IOException {
    assertEquals(0644, fileMode("lib/fragpipe-25.0.jar", new byte[] {'P', 'K', 3, 4, 20, 0}));
    assertEquals(0644, fileMode("tools/third-party/skyline/SkylineRunner.exe", new byte[] {'M', 'Z', (byte) 0x90, 0}));
    assertEquals(0644, fileMode("workflows/LFQ-MBR.workflow", text("#workflow.input.data-type.im-ms=false\n")));
    assertEquals(0644, fileMode("tools/supporting/fragpipe-r/fragpipe.R", text("# not run\n")));
    assertEquals(0644, fileMode("COPYING", text("GNU GENERAL PUBLIC LICENSE\n")));
    assertEquals(0644, fileMode("lib/licenses/gson/LICENSE", text("Apache License\n")));
    assertEquals(0644, fileMode("resources/empty.txt", new byte[0]));
    assertEquals(0644, fileMode("resources/one-byte.txt", text("#")));
  }

  /**
   * An exec path is 755 whatever it holds: a Git LFS pointer in its place gets the bit too, and the check of the
   * built zip then refuses the package (see {@link #lfsPointerAt755IsReportedAsAPointer}).
   */
  @Test
  public void execPathIs755WhateverItHolds() throws IOException {
    assertEquals(0755, fileMode("tools/engines/fragdia/linux/fragdia", text(LFS_POINTER)));
  }

  /** Writes a zip with these entries: path (a folder when it ends in '/'), mode, content. */
  private Path zip(Object... entries) throws IOException {
    Path zip = tmp.newFolder().toPath().resolve("FragPipe-25.0-linux.zip");
    try (FileSystem fs = FileSystems.newFileSystem(zip, Map.of("create", "true", "enablePosixFileAttributes", "true"))) {
      for (int i = 0; i < entries.length; i += 3) {
        String name = (String) entries[i];
        Path path = fs.getPath(name);
        if (name.endsWith("/")) {
          Files.createDirectory(path);
        } else {
          Files.write(path, (byte[]) entries[i + 2]);
        }
        Files.setPosixFilePermissions(path, permissions((Integer) entries[i + 1]));
      }
    }
    return zip;
  }

  private static Set<PosixFilePermission> permissions(int mode) {
    Set<PosixFilePermission> set = EnumSet.noneOf(PosixFilePermission.class);
    PosixFilePermission[] bits = PosixFilePermission.values(); // OWNER_READ .. OTHERS_EXECUTE, highest bit first
    for (int i = 0; i < bits.length; i++) {
      if ((mode & (1 << (bits.length - 1 - i))) != 0) {
        set.add(bits[i]);
      }
    }
    return set;
  }

  @Test
  public void zipWithEveryElfFileAndScriptAt755AndNothingElseIsRight() throws IOException {
    Path zip = zip("fragpipe/", 0755, null,
        "fragpipe/bin/", 0755, null,
        "fragpipe/bin/fragpipe", 0755, text("#!/bin/sh\n"),
        "fragpipe/lib/", 0755, null,
        "fragpipe/lib/fragpipe-25.0.jar", 0644, new byte[] {'P', 'K', 3, 4},
        "fragpipe/tools/", 0755, null,
        "fragpipe/tools/third-party/", 0755, null,
        "fragpipe/tools/third-party/sometool/", 0755, null,
        "fragpipe/tools/third-party/sometool/libsometool.so", 0755, ELF,
        "fragpipe/tools/third-party/sometool/LICENSE", 0644, text("Apache License\n"));

    assertEquals(List.of(), LinuxModes.wrongModes(zip));
  }

  @Test
  public void elfFileOrScriptBelow755IsWrong() throws IOException {
    Path zip = zip("fragpipe/", 0755, null,
        "fragpipe/percolator", 0644, ELF,
        "fragpipe/run.sh", 0744, text("#!/bin/bash\n"));

    assertEquals(List.of("fragpipe/percolator: mode 644, expected 755 (an ELF file or #! script)",
        "fragpipe/run.sh: mode 744, expected 755 (an ELF file or #! script)"), LinuxModes.wrongModes(zip));
  }

  @Test
  public void otherFileAt755IsWrong() throws IOException {
    Path zip = zip("fragpipe/", 0755, null,
        "fragpipe/README.md", 0755, text("# FragPipe\n"));

    assertEquals(List.of("fragpipe/README.md: mode 755, expected 644 (no ELF file or #! script)"),
        LinuxModes.wrongModes(zip));
  }

  /** A clone without git lfs pull holds pointer files in place of FragDIA's and FragNovo's programs. */
  @Test
  public void lfsPointerAt755IsReportedAsAPointer() throws IOException {
    Path zip = zip("fragpipe/", 0755, null,
        "fragpipe/fragdia", 0755, text(LFS_POINTER));

    assertEquals(List.of("fragpipe/fragdia: mode 755, expected 644 (a Git LFS pointer, not the file: run git lfs pull)"),
        LinuxModes.wrongModes(zip));
  }

  @Test
  public void folderNot755IsWrong() throws IOException {
    Path zip = zip("fragpipe/", 0755, null,
        "fragpipe/tools/", 0700, null);

    assertEquals(List.of("fragpipe/tools/: mode 700, expected 755 (a folder)"), LinuxModes.wrongModes(zip));
  }
}
