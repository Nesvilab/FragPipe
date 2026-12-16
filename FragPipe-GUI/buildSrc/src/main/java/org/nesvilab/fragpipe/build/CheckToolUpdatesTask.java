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
import java.net.URI;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import org.gradle.api.DefaultTask;
import org.gradle.api.file.RegularFileProperty;
import org.gradle.api.provider.Property;
import org.gradle.api.tasks.Input;
import org.gradle.api.tasks.InputFile;
import org.gradle.api.tasks.OutputFile;
import org.gradle.api.tasks.PathSensitive;
import org.gradle.api.tasks.PathSensitivity;
import org.gradle.api.tasks.TaskAction;
import org.gradle.api.tasks.UntrackedTask;

/**
 * Lists the tools in components.json that have a newer release in FragPipe-tools than the version they pin,
 * prereleases included (see {@link ToolUpdates}). It changes nothing, and newer releases do not fail it; only a
 * failure to read the releases does. The list also goes to {@link #getReport()} as Markdown, and the newest release
 * of each tool to {@link #getUpdates()} as JSON.
 */
@UntrackedTask(because = "the releases in FragPipe-tools change without any file here changing")
public abstract class CheckToolUpdatesTask extends DefaultTask {

  @InputFile
  @PathSensitive(PathSensitivity.NONE)
  public abstract RegularFileProperty getManifest();

  /** The GitHub REST API. */
  @Input
  public abstract Property<String> getApiUrl();

  /** The list as a Markdown section, which the release workflow adds to its run's summary. */
  @OutputFile
  public abstract RegularFileProperty getReport();

  /** The newest release of each tool with one, as JSON (see {@link ToolUpdates#json}), for tool-updates.yml. */
  @OutputFile
  public abstract RegularFileProperty getUpdates();

  public CheckToolUpdatesTask() {
    getApiUrl().convention("https://api.github.com");
  }

  @TaskAction
  public void check() throws IOException {
    Components components = Components.parse(Files.readString(getManifest().get().getAsFile().toPath()));
    String repo = URI.create(components.store()).getPath().replaceAll("^/+|/+$", "");
    List<GitHubReleases.Release> releases = new GitHubReleases(URI.create(getApiUrl().get()), GitHubToken.fromEnvironment())
        .releases(repo);
    Map<String, String> pinned = components.versions();
    List<ToolUpdates.Update> updates = ToolUpdates.find(pinned, releases);
    Path report = getReport().get().getAsFile().toPath();
    Files.createDirectories(report.getParent());
    Files.writeString(report, ToolUpdates.markdown(updates, pinned.size(), components.store().replaceAll("/+$", ""), repo));
    Path json = getUpdates().get().getAsFile().toPath();
    Files.createDirectories(json.getParent());
    Files.writeString(json, ToolUpdates.json(updates));
    getLogger().lifecycle(ToolUpdates.text(updates, pinned.size(), repo));
  }
}
