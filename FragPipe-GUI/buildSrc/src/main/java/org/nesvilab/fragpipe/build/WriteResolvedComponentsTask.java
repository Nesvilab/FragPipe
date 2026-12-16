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
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import org.gradle.api.file.RegularFileProperty;
import org.gradle.api.tasks.OutputFile;
import org.gradle.api.tasks.TaskAction;

/** Writes the components.json a package carries: one platform, one edition, only what it ships. */
public abstract class WriteResolvedComponentsTask extends ComponentsTask {

  @OutputFile
  public abstract RegularFileProperty getOutput();

  @TaskAction
  public void write() throws IOException {
    String json = resolved().toJson();
    Path output = getOutput().get().getAsFile().toPath();
    Files.createDirectories(output.getParent());
    Files.writeString(output, json, StandardCharsets.UTF_8);
  }
}
