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
import org.gradle.api.DefaultTask;
import org.gradle.api.file.RegularFileProperty;
import org.gradle.api.provider.Property;
import org.gradle.api.tasks.Input;
import org.gradle.api.tasks.InputFile;
import org.gradle.api.tasks.PathSensitive;
import org.gradle.api.tasks.PathSensitivity;

/** A task on the components of one package: components.json, resolved for a platform and an edition. */
public abstract class ComponentsTask extends DefaultTask {

  @InputFile
  @PathSensitive(PathSensitivity.NONE)
  public abstract RegularFileProperty getManifest();

  /** windows or linux. */
  @Input
  public abstract Property<String> getPlatform();

  /** academic or commercial. */
  @Input
  public abstract Property<String> getEdition();

  /** components.json, for every platform and edition. */
  protected Components components() throws IOException {
    return Components.parse(Files.readString(getManifest().get().getAsFile().toPath()));
  }

  /** components.json, resolved for the platform and the edition. */
  protected Components.Resolved resolved() throws IOException {
    return components().resolve(Platform.of(getPlatform().get()), Edition.of(getEdition().get()));
  }
}
