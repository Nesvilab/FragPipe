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
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Comparator;
import java.util.stream.Stream;

/** Folder and zip helpers that fetchTools and the licenses/ writer share. */
final class FileTrees {

  private FileTrees() {
  }

  /** Deletes {@code dir} with everything in it; a missing folder is left as it is. */
  static void deleteRecursively(Path dir) throws IOException {
    if (!Files.exists(dir)) {
      return;
    }
    try (Stream<Path> paths = Files.walk(dir)) {
      for (Path p : paths.sorted(Comparator.reverseOrder()).toList()) {
        Files.delete(p);
      }
    }
  }

  /**
   * Where the zip entry {@code name} lands when its zip is unpacked into {@code dest}, or null when the
   * name leads out of {@code dest}, such as {@code ../../evil.txt} (a "zip slip").
   */
  static Path entryTarget(Path dest, String name) {
    Path folder = dest.normalize();
    Path target = folder.resolve(name).normalize();
    return target.startsWith(folder) ? target : null;
  }
}
