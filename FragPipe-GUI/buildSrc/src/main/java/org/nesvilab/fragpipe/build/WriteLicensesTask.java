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
import java.util.Collection;
import java.util.Comparator;
import java.util.List;
import org.gradle.api.file.DirectoryProperty;
import org.gradle.api.file.RegularFileProperty;
import org.gradle.api.provider.SetProperty;
import org.gradle.api.tasks.Internal;
import org.gradle.api.tasks.OutputDirectory;
import org.gradle.api.tasks.OutputFile;
import org.gradle.api.tasks.TaskAction;
import org.gradle.api.tasks.UntrackedTask;

/**
 * Writes a package's license files, LICENSE, COPYING, lib/THIRD-PARTY-LICENSES.txt, the texts it adds in its tools'
 * folders and the licenses/ folders of the items of bundled.json, and fails, naming them, in the cases that
 * {@link Licenses} lists, such as a list of the libraries made for other jars than lib/ holds, or a component that would
 * come without a license text.
 */
@UntrackedTask(because = "reads license files from the fetched zips and the repository, and the jars of the runtime"
    + " libraries; cheap to redo")
public abstract class WriteLicensesTask extends LibrariesTask {

  /**
   * The repository root: LICENSE, COPYING, lib/THIRD-PARTY-LICENSES.txt, lib/licenses/, FragPipe-GUI/licenses/ and
   * bin/licenses/.
   */
  @Internal
  public abstract DirectoryProperty getRoot();

  /** bundled.json, whose items may have their texts in a licenses/ folder beside them, as bin/licenses/launch4j/. */
  @Internal
  public abstract RegularFileProperty getBundled();

  /** .tools-cache, which holds the fetched zips. */
  @Internal
  public abstract DirectoryProperty getCacheDir();

  /** The components that come with no license text (see {@link Licenses#checkComponentTexts}). */
  @Internal
  public abstract SetProperty<String> getWithoutLicenseText();

  /** The package's license files, at their paths in the package; it is replaced. */
  @OutputDirectory
  public abstract DirectoryProperty getOutput();

  /**
   * The ids of the standard texts that the license files leave out, one per line (see {@link Licenses#write}), which
   * writeMasterLicense puts in the package's license-texts/; not part of the package.
   */
  @OutputFile
  public abstract RegularFileProperty getLeftOutTexts();

  /**
   * The paths in the package of the files of the tools' zips that the package leaves out, one per line (see {@link
   * Licenses#write}), which the package tasks exclude; not part of the package.
   */
  @OutputFile
  public abstract RegularFileProperty getLeftOutFiles();

  @TaskAction
  public void write() throws IOException {
    List<Licenses.LibraryJar> libraries = libraries().stream()
        .map(l -> new Licenses.LibraryJar(Licenses.libraryFolder(l.library()), l.module(),
            l.artifact().getFile().toPath(), l.library().licenses(), l.pomRead()))
        .sorted(Comparator.comparing(Licenses.LibraryJar::name)
            .thenComparing(library -> library.jar().getFileName().toString()))
        .toList();
    Path root = getRoot().get().getAsFile().toPath();
    Path cacheDir = getCacheDir().get().getAsFile().toPath();
    Components.Resolved resolved = resolved();
    List<Bundled.Item> bundled = Bundled.parse(Files.readString(getBundled().get().getAsFile().toPath()));
    Components components = components();
    Licenses.checkRepositoryFolders(root, libraries.stream().map(Licenses.LibraryJar::name).toList(), components,
        bundled);
    Licenses.checkComponentTexts(resolved, cacheDir, root, getWithoutLicenseText().get(), components.names());
    Path output = getOutput().get().getAsFile().toPath();
    Licenses.Written written = Licenses.write(output, resolved, cacheDir, root, libraries, bundled);
    writeLines(getLeftOutTexts().get().getAsFile().toPath(), written.texts());
    writeLines(getLeftOutFiles().get().getAsFile().toPath(), written.leftOutFiles());
  }

  /** Writes {@code lines} into {@code file}, each ended by a line feed. */
  private static void writeLines(Path file, Collection<String> lines) throws IOException {
    Files.createDirectories(file.getParent());
    Files.writeString(file, lines.isEmpty() ? "" : String.join("\n", lines) + "\n", StandardCharsets.UTF_8);
  }
}
