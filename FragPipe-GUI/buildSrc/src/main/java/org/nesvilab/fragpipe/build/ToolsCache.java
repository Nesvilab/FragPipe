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
import java.util.ArrayList;
import java.util.List;
import java.util.Set;
import java.util.stream.Stream;

/** .tools-cache: the downloaded assets of fetchTools, each named by its sha256. */
public final class ToolsCache {

  private ToolsCache() {
  }

  /**
   * Deletes every file in {@code cacheDir} that is not the asset of a sha256 in {@code components}.
   *
   * @return the names of the deleted files, sorted
   */
  public static List<String> prune(Path cacheDir, Components components) throws IOException {
    Set<String> keep = components.sha256s();
    List<String> deleted = new ArrayList<>();
    if (!Files.isDirectory(cacheDir)) {
      return deleted;
    }
    try (Stream<Path> files = Files.list(cacheDir)) {
      for (Path p : files.sorted().toList()) {
        String name = p.getFileName().toString();
        if (!keep.contains(name)) {
          Files.delete(p);
          deleted.add(name);
        }
      }
    }
    return deleted;
  }
}
