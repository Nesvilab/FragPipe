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
import java.util.List;
import org.gradle.api.DefaultTask;
import org.gradle.api.GradleException;
import org.gradle.api.file.RegularFileProperty;
import org.gradle.api.provider.Property;
import org.gradle.api.tasks.Input;
import org.gradle.api.tasks.InputFile;
import org.gradle.api.tasks.PathSensitive;
import org.gradle.api.tasks.PathSensitivity;
import org.gradle.api.tasks.TaskAction;
import org.gradle.api.tasks.UntrackedTask;

/**
 * Prints the commits each tool's repository has after the commit components.json pins (see {@link ToolCommits}). It
 * changes and writes nothing. New commits and pins off their branch do not fail it; only a tool it cannot check does,
 * after it has printed the others.
 */
@UntrackedTask(because = "the tools' repositories change without any file here changing")
public abstract class CheckToolCommitsTask extends DefaultTask {

  /** How many tools are checked at a time. */
  private static final int THREADS = 8;

  @InputFile
  @PathSensitive(PathSensitivity.NONE)
  public abstract RegularFileProperty getManifest();

  /** The GitHub REST API. */
  @Input
  public abstract Property<String> getApiUrl();

  public CheckToolCommitsTask() {
    getApiUrl().convention("https://api.github.com");
  }

  @TaskAction
  public void check() throws IOException {
    Components components = Components.parse(Files.readString(getManifest().get().getAsFile().toPath()));
    // Looked up once here: without a token every tool's check would fail on its own, each with the same error.
    String token;
    try {
      token = GitHubToken.fromEnvironment().get();
    } catch (ToolFetchException e) {
      throw new GradleException("No GitHub token to read the tools' repositories: set GITHUB_TOKEN, or log in with"
          + " 'gh auth login'");
    }
    GitHubReleases github = new GitHubReleases(URI.create(getApiUrl().get()), () -> token);
    ToolCommits.Report report = ToolCommits.check(components.sources(), components.versions(), github::getJson, THREADS);
    // The report is the task's whole output, so -q, which leaves out Gradle's own lines, keeps it.
    getLogger().quiet(ToolCommits.text(report));
    List<ToolCommits.Result> failed = report.failed();
    if (!failed.isEmpty()) {
      throw new GradleException("Could not check " + failed.size() + (failed.size() == 1 ? " tool: " : " tools: ")
          + String.join(", ", failed.stream().map(ToolCommits.Result::name).toList()) + "; the table says why.");
    }
  }
}
