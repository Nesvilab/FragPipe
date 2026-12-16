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
import java.time.LocalDate;
import java.util.List;
import java.util.Map;
import java.util.stream.Stream;
import org.gradle.api.file.DirectoryProperty;
import org.gradle.api.file.RegularFileProperty;
import org.gradle.api.provider.MapProperty;
import org.gradle.api.provider.Property;
import org.gradle.api.tasks.Input;
import org.gradle.api.tasks.Internal;
import org.gradle.api.tasks.OutputDirectory;
import org.gradle.api.tasks.OutputFile;
import org.gradle.api.tasks.TaskAction;
import org.gradle.api.tasks.UntrackedTask;

/**
 * Writes the two license lists at the top of a package, FRAGPIPE-COMPONENTS-AND-LICENSES.md and
 * FRAGPIPE-GUI-THIRD-PARTY.md, and its license-texts/ folder, the text of each license they name (see
 * {@link MasterLicense}). Their Release lines name the day the task runs. The Windows package's files have a UTF-8 byte order mark and CRLF line ends, which Notepad reads them with; the Linux
 * package's have LF line ends and no mark.
 */
@UntrackedTask(because = "reads the POMs of the runtime libraries and the repository's license texts; cheap to redo")
public abstract class WriteMasterLicenseTask extends LibrariesTask {

  @Input
  public abstract Property<String> getProgramName();

  @Input
  public abstract Property<String> getProgramVersion();

  @Input
  public abstract Property<String> getProgramUrl();

  /** The works of others that FragPipe-GUI holds, each with its license, in the order they are listed. */
  @Input
  public abstract MapProperty<String, String> getFragpipeParts();

  /** The repository root: license-texts/, and the lists and notices it keeps for the components. */
  @Internal
  public abstract DirectoryProperty getRoot();

  /** bundled.json. */
  @Internal
  public abstract RegularFileProperty getBundled();

  /**
   * The ids of the standard texts that writeLicenses left out of the license files (see {@link Licenses#write}), one
   * per line; license-texts/ holds them too.
   */
  @Internal
  public abstract RegularFileProperty getLeftOutTexts();

  /** FRAGPIPE-COMPONENTS-AND-LICENSES.md. */
  @OutputFile
  public abstract RegularFileProperty getOutput();

  /** FRAGPIPE-GUI-THIRD-PARTY.md. */
  @OutputFile
  public abstract RegularFileProperty getGuiLibraries();

  /** The package's license-texts/: {@code <id>.txt} for each license the three files name. */
  @OutputDirectory
  public abstract DirectoryProperty getTexts();

  @TaskAction
  public void write() throws IOException {
    Components.Resolved resolved = resolved();
    Path root = getRoot().get().getAsFile().toPath();
    List<MasterLicense.Library> libraries = libraries().stream().map(LibraryArtifact::library).toList();
    List<Bundled.Item> bundled = Bundled.on(Bundled.parse(Files.readString(getBundled().get().getAsFile().toPath())),
        resolved.platform());
    MasterLicense.Input in = new MasterLicense.Input(new MasterLicense.Application(getProgramName().get(),
        getProgramVersion().get(), getProgramUrl().get()), LocalDate.now(), resolved, libraries, bundled,
        getFragpipeParts().get(), LibraryLicenses.repository(), Licenses.standardTexts(root, resolved),
        Files.readAllLines(getLeftOutTexts().get().getAsFile().toPath()).stream().filter(l -> !l.isBlank()).toList());
    MasterLicense.Result result = MasterLicense.write(in, new LicenseTexts(root.resolve(LicenseTexts.FOLDER)));
    write(getOutput(), result.components(), resolved.platform());
    write(getGuiLibraries(), result.guiLibraries(), resolved.platform());
    Path texts = getTexts().get().getAsFile().toPath();
    Files.createDirectories(texts);
    try (Stream<Path> old = Files.list(texts)) { // the texts of licenses an earlier run named
      for (Path file : old.toList()) {
        Files.delete(file);
      }
    }
    for (Map.Entry<String, String> e : result.texts().entrySet()) {
      write(texts.resolve(e.getKey() + ".txt"), e.getValue(), resolved.platform());
    }
  }

  private static void write(RegularFileProperty property, String text, Platform platform) throws IOException {
    Path output = property.get().getAsFile().toPath();
    Files.createDirectories(output.getParent());
    write(output, text, platform);
  }

  /**
   * Writes {@code text}, which has LF line ends, as the files of {@code platform}'s package are: with CRLF in the
   * Windows package, and a byte order mark there too but for Markdown, which some readers would not take as a heading
   * after one.
   */
  private static void write(Path file, String text, Platform platform) throws IOException {
    boolean bom = platform == Platform.WINDOWS && !file.getFileName().toString().endsWith(".md");
    Files.writeString(file, platform == Platform.WINDOWS ? (bom ? "\uFEFF" : "") + text.replace("\n", "\r\n") : text,
        StandardCharsets.UTF_8);
  }
}
