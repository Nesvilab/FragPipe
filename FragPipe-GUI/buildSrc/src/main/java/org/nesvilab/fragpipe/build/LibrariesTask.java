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

import java.io.File;
import java.io.IOException;
import java.nio.charset.MalformedInputException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import org.gradle.api.artifacts.Configuration;
import org.gradle.api.artifacts.ConfigurationContainer;
import org.gradle.api.artifacts.component.ModuleComponentIdentifier;
import org.gradle.api.artifacts.dsl.DependencyHandler;
import org.gradle.api.artifacts.result.ResolvedArtifactResult;
import org.gradle.api.provider.SetProperty;
import org.gradle.api.tasks.Internal;

/** A task on the components of one package and the Java libraries of its lib/, whose licenses come from their POMs. */
public abstract class LibrariesTask extends ComponentsTask {

  private final ConfigurationContainer configurations = getProject().getConfigurations();
  private final DependencyHandler dependencies = getProject().getDependencies();

  /** The jars of lib/: the runtime classpath's artifacts. */
  @Internal
  public abstract SetProperty<ResolvedArtifactResult> getLibraries();

  /**
   * A jar of lib/ and its library: {@code module} is its Maven module, group:artifact, or null for a jar that is
   * none; {@code pomRead} whether the POMs that declare its license, its own and its parents', could be read.
   */
  protected record LibraryArtifact(ResolvedArtifactResult artifact, String module, MasterLicense.Library library,
      boolean pomRead) {
  }

  /**
   * Each jar of lib/ with its library: a Maven module as its POM declares it (see {@link MavenPom}), any other
   * jar by its file name, with nothing known of its license.
   */
  protected List<LibraryArtifact> libraries() {
    Map<String, String> poms = new HashMap<>();
    List<LibraryArtifact> libraries = new ArrayList<>();
    for (ResolvedArtifactResult artifact : getLibraries().get()) {
      if (artifact.getId().getComponentIdentifier() instanceof ModuleComponentIdentifier id) {
        boolean[] unread = {false};
        MasterLicense.Library library = MavenPom.library(id.getGroup(), id.getModule(), id.getVersion(), gav -> {
          String pom = poms.computeIfAbsent(gav, this::pom);
          unread[0] |= pom == null;
          return pom;
        });
        libraries.add(new LibraryArtifact(artifact, id.getGroup() + ":" + id.getModule(), library, !unread[0]));
      } else {
        libraries.add(new LibraryArtifact(artifact, null, MasterLicense.Library.ofJar(artifact.getFile().getName()),
            false));
      }
    }
    return libraries;
  }

  /** The POM of group:artifact:version from the build's repositories, or null when it cannot be had. */
  private String pom(String gav) {
    Configuration detached = configurations.detachedConfiguration(dependencies.create(gav + "@pom"));
    detached.setTransitive(false);
    Set<File> files = detached.getIncoming().artifactView(view -> view.setLenient(true)).getFiles().getFiles();
    if (files.isEmpty()) {
      return null;
    }
    Path file = files.iterator().next().toPath();
    try {
      return Files.readString(file);
    } catch (MalformedInputException e) {
      try {
        return Files.readString(file, StandardCharsets.ISO_8859_1); // older POMs declare ISO-8859-1
      } catch (IOException e2) {
        return null;
      }
    } catch (IOException e) {
      return null;
    }
  }
}
