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
import java.util.List;
import org.gradle.api.DefaultTask;
import org.gradle.api.file.DirectoryProperty;
import org.gradle.api.file.RegularFileProperty;
import org.gradle.api.tasks.InputFile;
import org.gradle.api.tasks.Internal;
import org.gradle.api.tasks.TaskAction;
import org.gradle.api.tasks.UntrackedTask;

/**
 * Deletes the files in .tools-cache that components.json no longer names, for any platform or edition
 * (see {@link ToolsCache#prune}). CI runs it before saving the cache, so the cache does not grow with
 * every tool bump.
 */
@UntrackedTask(because = "it deletes files that other tasks downloaded")
public abstract class PruneToolsCacheTask extends DefaultTask {

  @InputFile
  public abstract RegularFileProperty getManifest();

  /** .tools-cache: downloaded assets, named by sha256. */
  @Internal
  public abstract DirectoryProperty getCacheDir();

  @TaskAction
  public void prune() throws IOException {
    Components components = Components.parse(Files.readString(getManifest().get().getAsFile().toPath()));
    List<String> deleted = ToolsCache.prune(getCacheDir().get().getAsFile().toPath(), components);
    getLogger().lifecycle(".tools-cache: {}", deleted.isEmpty() ? "nothing to delete"
        : "deleted " + deleted.size() + " file(s) that components.json does not name: " + String.join(", ", deleted));
  }
}
