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

import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.FileSystem;
import java.nio.file.FileSystems;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFileAttributes;
import java.nio.file.attribute.PosixFilePermission;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.stream.Stream;

/**
 * The modes of the Linux package's entries. A Windows build keeps no execute bits, so the zip sets them: 755 on
 * every folder, on every file Linux runs or loads as code (an ELF program or shared library, a #! script) and on
 * every exec path ({@link LinuxExecPaths}); 644 on every other file.
 */
public final class LinuxModes {

  public static final int FOLDER = 0755;
  public static final int PROGRAM = 0755;
  public static final int FILE = 0644;

  private static final byte[] ELF = {0x7F, 'E', 'L', 'F'};
  private static final byte[] LFS_POINTER = "version https://git-lfs.github.com/spec/".getBytes(StandardCharsets.US_ASCII);

  private LinuxModes() {
  }

  /**
   * The mode of the file at {@code installPath} (relative to the installation, '/'-separated) whose content is
   * {@code content}, which is read from its start and not closed.
   */
  public static int fileMode(LinuxExecPaths exec, String installPath, InputStream content) throws IOException {
    return exec.matches(installPath) || isElfOrScript(content.readNBytes(ELF.length)) ? PROGRAM : FILE;
  }

  /** Whether a file that starts with {@code head} is an ELF file or a #! script. */
  static boolean isElfOrScript(byte[] head) {
    return startsWith(head, ELF) || (head.length >= 2 && head[0] == '#' && head[1] == '!');
  }

  /** Whether a file that starts with {@code head} is a Git LFS pointer, which a clone holds without git lfs pull. */
  static boolean isLfsPointer(byte[] head) {
    return startsWith(head, LFS_POINTER);
  }

  private static boolean startsWith(byte[] head, byte[] prefix) {
    return head.length >= prefix.length && Arrays.equals(head, 0, prefix.length, prefix, 0, prefix.length);
  }

  /**
   * The entries of the zip whose mode is not what their content asks for: 755 for a folder, an ELF file or a #!
   * script, 644 for any other file. Each is named with its mode, the expected one and why, in path order.
   */
  public static List<String> wrongModes(Path zip) throws IOException {
    List<String> wrong = new ArrayList<>();
    try (FileSystem fs = FileSystems.newFileSystem(zip, Map.of("enablePosixFileAttributes", "true"));
        Stream<Path> paths = Files.walk(fs.getPath("/"))) {
      for (Path path : paths.sorted().toList()) {
        if (path.getNameCount() == 0) {
          continue; // the zip's root
        }
        PosixFileAttributes attributes = Files.readAttributes(path, PosixFileAttributes.class);
        String name = path.toString().substring(1) + (attributes.isDirectory() ? "/" : "");
        int mode = mode(attributes);
        if (attributes.isDirectory()) {
          if (mode != FOLDER) {
            wrong.add(String.format("%s: mode %o, expected %o (a folder)", name, mode, FOLDER));
          }
          continue;
        }
        byte[] head;
        try (InputStream in = Files.newInputStream(path)) {
          head = in.readNBytes(LFS_POINTER.length);
        }
        int expected = isElfOrScript(head) ? PROGRAM : FILE;
        if (mode != expected) {
          String what = expected == PROGRAM ? "an ELF file or #! script"
              : isLfsPointer(head) ? "a Git LFS pointer, not the file: run git lfs pull"
              : "no ELF file or #! script";
          wrong.add(String.format("%s: mode %o, expected %o (%s)", name, mode, expected, what));
        }
      }
    }
    return wrong;
  }

  /** The permission bits, such as 0755. */
  private static int mode(PosixFileAttributes attributes) {
    PosixFilePermission[] bits = PosixFilePermission.values(); // OWNER_READ .. OTHERS_EXECUTE, highest bit first
    int mode = 0;
    for (int i = 0; i < bits.length; i++) {
      if (attributes.permissions().contains(bits[i])) {
        mode |= 1 << (bits.length - 1 - i);
      }
    }
    return mode;
  }
}
