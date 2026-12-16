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
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import org.gradle.api.DefaultTask;
import org.gradle.api.GradleException;
import org.gradle.api.file.DirectoryProperty;
import org.gradle.api.file.RegularFileProperty;
import org.gradle.api.provider.Property;
import org.gradle.api.tasks.Input;
import org.gradle.api.tasks.InputFile;
import org.gradle.api.tasks.Internal;
import org.gradle.api.tasks.Optional;
import org.gradle.api.tasks.OutputFile;
import org.gradle.api.tasks.PathSensitive;
import org.gradle.api.tasks.PathSensitivity;
import org.gradle.api.tasks.TaskAction;
import org.gradle.api.tasks.UntrackedTask;

/**
 * Sets release {@link #getTag()} of FragPipe-tools in {@link #getTarget()}, a components.json, and writes the pull
 * request's description (see {@link ToolBump}). Nothing changes when the target does not list the tool, or pins this
 * version or a newer one. Nor does it when the release's Linux zips lack a program the tool's exec paths name, which
 * fails the task instead of the Linux package later ({@link ExecCheck}). {@link #getResult()} gets {@code key=value}
 * lines for $GITHUB_OUTPUT: tool, version, release-url, changed=true|false and, when the target lists the tool,
 * stale-lists: the tool's lists of what it bundles in {@link #getLists()} (paths from there, separated by spaces;
 * empty for none) whose first line names another version than the target pins, and stale-notices: the NOTICE kept
 * for the tool there (its path from there; empty for none) whose first line names another version than the target
 * pins as the one it was checked against (see {@link Licenses#noticeVersion}).
 */
@UntrackedTask(because = "it changes a components.json in place")
public abstract class UpdateToolTask extends DefaultTask {

  /** develop's components.json: the store, and the version the description starts from. */
  @InputFile
  @PathSensitive(PathSensitivity.NONE)
  public abstract RegularFileProperty getManifest();

  /** The components.json to change: develop's, or an open pull request's. */
  @Internal
  public abstract RegularFileProperty getTarget();

  /**
   * The checkout whose license lists and NOTICEs go with the target (FragPipe-GUI/licenses/, lib/licenses/): the pull
   * request's branch, or by default develop's, the manifest's folder.
   */
  @Internal
  public abstract DirectoryProperty getLists();

  /** The release's tag, {@code <tool>-<version>}. */
  @Input
  public abstract Property<String> getTag();

  /** The GitHub REST API. */
  @Input
  public abstract Property<String> getApiUrl();

  /** The workflow run, which the description links. */
  @Input
  @Optional
  public abstract Property<String> getRunUrl();

  /** Verify components' runs on the pull request's branch, which the description links. */
  @Input
  @Optional
  public abstract Property<String> getVerifyUrl();

  @OutputFile
  public abstract RegularFileProperty getBody();

  @OutputFile
  public abstract RegularFileProperty getResult();

  /** What to log: a message, and the description's notes as warnings. */
  record Report(String message, List<String> warnings) {
  }

  public UpdateToolTask() {
    getApiUrl().convention("https://api.github.com");
  }

  @TaskAction
  public void update() throws IOException {
    GitHubReleases github = new GitHubReleases(URI.create(getApiUrl().get()), GitHubToken.fromEnvironment());
    Report report;
    try {
      Path lists = getLists().isPresent() ? getLists().get().getAsFile().toPath() : null;
      report = update(github, path(getManifest()), path(getTarget()), lists, getTag().get(), getRunUrl().getOrNull(),
          getVerifyUrl().getOrNull(), path(getBody()), path(getResult()), getTemporaryDir().toPath());
    } catch (ToolBump.BumpException e) {
      throw new GradleException(e.getMessage(), e);
    }
    getLogger().lifecycle(report.message());
    for (String warning : report.warnings()) {
      getLogger().warn(warning);
    }
  }

  /** {@code lists}: see {@link #getLists()}; null for the manifest's folder. */
  static Report update(GitHubReleases github, Path manifest, Path target, Path lists, String tag, String runUrl,
      String verifyUrl, Path body, Path result, Path temp) throws IOException {
    Components develop = Components.parse(Files.readString(manifest, StandardCharsets.UTF_8));
    String store = develop.store().replaceAll("/+$", "");
    String repo = URI.create(store).getPath().replaceAll("^/+|/+$", "");
    Path info = temp.resolve("build-info.json");
    Path sums = temp.resolve("SHA256SUMS");
    github.download(repo, tag, "build-info.json", info);
    github.download(repo, tag, "SHA256SUMS", sums);
    ToolBump.BuildInfo release = ToolBump.BuildInfo.parse(Files.readString(info, StandardCharsets.UTF_8));
    if (!tag.equals(release.tool() + "-" + release.version())) {
      throw new ToolBump.BumpException("Release " + tag + "'s build-info.json is for " + release.tool() + " "
          + release.version());
    }
    String releaseUrl = store + "/releases/tag/" + tag;

    // Read and written as is, so the line endings stay.
    String text = new String(Files.readAllBytes(target), StandardCharsets.UTF_8);
    ToolBump.Result bumped = ToolBump.bump(text, release, ToolBump.sums(Files.readString(sums, StandardCharsets.UTF_8)));
    if (bumped.changed()) {
      List<String> problems = ExecCheck.problems(github, repo, tag, release.tool(), Components.parse(bumped.text()),
          temp.resolve("exec-check"));
      if (!problems.isEmpty()) {
        throw new ToolBump.BumpException("Release " + tag + " does not hold the programs components.json lists under "
            + "exec for " + release.tool() + ", which the Linux package needs, so " + target + " stays as it is:\n  "
            + String.join("\n  ", problems) + "\nFix the release in FragPipe-tools. If " + release.tool()
            + " renamed or dropped a program on purpose, change its exec in components.json to the release's file "
            + "names and run 'gradlew updateTool -Ptag=" + tag + "', which sets the rest and checks again; then commit "
            + "the result to develop, or push it to bump/" + release.tool() + " with a pull request.");
      }
    }
    Map<String, String> outputs = new LinkedHashMap<>();
    outputs.put("tool", release.tool());
    outputs.put("version", release.version());
    outputs.put("release-url", releaseUrl);
    outputs.put("changed", String.valueOf(bumped.changed()));
    // The tool's folder of kept texts (FragPipe-GUI/licenses/, or lib/licenses/ for a library): its lists of what it
    // bundles name in their first line the version they were made for, and the NOTICE at its top may name there the
    // version it was checked against (Licenses.staleHeaders); for a library, lib/THIRD-PARTY-LICENSES.txt names the
    // jars it was made for. The package build fails while one names another than the pinned one. Also when nothing
    // changes, so that Tool updates makes again the lists, and checks again the NOTICE, that an earlier run could not.
    List<String> stalePaths = new ArrayList<>();
    String staleNotice = "";
    String noticeVersion = null;
    if (bumped.listed()) {
      Path root = lists != null ? lists : manifest.toAbsolutePath().getParent();
      String pinned = bumped.changed() ? release.version() : bumped.pinned();
      boolean library = develop.libraryNames().contains(release.tool());
      for (Path listFile : Licenses.keptLists(root, release.tool(), library)) {
        if (!Licenses.firstLine(listFile).equals(Licenses.thirdPartyListHeader(release.tool(), pinned))) {
          stalePaths.add(root.relativize(listFile).toString().replace('\\', '/'));
        }
      }
      // a library's jar is in lib/, whose one list names the jars it was made for
      if (library && Licenses.libraryListStale(root, release.tool(), pinned)) {
        stalePaths.add(Licenses.LIBRARY_LIST);
      }
      outputs.put("stale-lists", String.join(" ", stalePaths));
      String notice = Licenses.keptNotice(release.tool(), library);
      if (Files.isRegularFile(root.resolve(notice))) {
        noticeVersion = Licenses.noticeVersion(root.resolve(notice));
        if (noticeVersion != null && !noticeVersion.equals(pinned)) {
          staleNotice = notice;
        }
      }
      outputs.put("stale-notices", staleNotice);
    }
    Files.deleteIfExists(body);
    Report report;
    if (!bumped.listed()) {
      report = new Report(target + " does not list " + release.tool() + ", so nothing changes for " + tag + ".", List.of());
    } else if (!bumped.changed()) {
      List<String> staleFiles = new ArrayList<>(stalePaths);
      if (!staleNotice.isEmpty()) {
        staleFiles.add(staleNotice);
      }
      report = new Report(target + " pins " + release.tool() + " " + bumped.pinned() + ", so nothing changes for " + tag
          + "." + (staleFiles.isEmpty() ? "" : " " + String.join(", ", staleFiles) + " name"
          + (staleFiles.size() == 1 ? "s" : "") + " another version."), List.of());
    } else {
      String from = develop.versions().getOrDefault(release.tool(), bumped.pinned());
      List<String> notes = new ArrayList<>(bumped.notes());
      List<String> stale = stalePaths.stream().map(p -> "`" + p + "`").toList();
      if (!stale.isEmpty()) {
        // tool-updates.yml finds this note by "third-party-licenses.py <tool>`" and rewrites it with what became of
        // the lists.
        boolean one = stale.size() == 1;
        notes.add(String.join(", ", stale) + (one ? " must list" : " must list, each for its package,") + " what "
            + release.tool() + " " + release.version() + " bundles, or the package build fails. Make "
            + (one ? "it" : "them") + " again with `python " + Licenses.THIRD_PARTY_SCRIPT + " " + release.tool()
            + "` and commit " + (one ? "it" : "them") + " to this branch.");
      }
      if (!staleNotice.isEmpty()) {
        // tool-updates.yml finds this note by "notice-version.py <tool>`" and rewrites it with what became of the
        // NOTICE.
        notes.add("`" + staleNotice + "` names " + noticeVersion + " in its first line, the version of "
            + release.tool() + " it was checked against: it must be checked against " + release.tool() + " "
            + release.version() + " and its first line changed to that version, or the package build fails. `python "
            + Licenses.NOTICE_SCRIPT + " " + release.tool() + "` does both when the release changes nothing the NOTICE"
            + " covers; commit the result to this branch.");
      }
      Files.write(target, bumped.text().getBytes(StandardCharsets.UTF_8));
      Files.createDirectories(body.toAbsolutePath().getParent());
      Files.writeString(body, ToolBump.body(release, from, releaseUrl, runUrl, verifyUrl, notes),
          StandardCharsets.UTF_8);
      report = new Report("Set " + release.tool() + " from " + bumped.pinned() + " to " + release.version() + " in "
          + target + ".", notes);
    }
    Files.createDirectories(result.toAbsolutePath().getParent());
    Files.writeString(result, outputs.entrySet().stream().map(e -> e.getKey() + "=" + e.getValue() + "\n")
        .collect(Collectors.joining()), StandardCharsets.UTF_8);
    return report;
  }

  private static Path path(RegularFileProperty file) {
    return file.get().getAsFile().toPath();
  }
}
