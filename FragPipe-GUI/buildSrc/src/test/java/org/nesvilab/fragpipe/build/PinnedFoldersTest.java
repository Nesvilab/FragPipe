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

import static org.junit.Assert.assertEquals;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import org.junit.Test;

/**
 * tools/ is fetched, not committed: fetchTools fills each pinned tool's folder in it with the release of one platform,
 * and gradlew test runs fetchTools. Were any of it in git, every test run would leave the checkout with modified,
 * deleted and new files, which a pull or a branch switch then trips over and git commit -a commits. So git tracks no
 * file in tools/ and ignores it, and with it every pinned tool's folder, as it ignores the download cache. Checked in a
 * git checkout only.
 */
public class PinnedFoldersTest {

  private static List<String> pinnedFolders(Path repo) throws IOException {
    return Components.parse(Files.readString(repo.resolve("components.json"))).toolFolders();
  }

  /** Nothing in tools/ is in git, so nothing fetchTools writes there shows in git status. */
  @Test
  public void gitTracksNoFileInTools() throws IOException, InterruptedException {
    Path repo = GitWorkTree.checkout();

    String out = git(repo, List.of("ls-files", "-z", "--", "tools"));

    assertEquals(List.of(), Arrays.stream(out.split("\0")).filter(s -> !s.isEmpty()).toList());
  }

  /** ... and .gitignore lists tools/ and the download cache, .tools-cache/, where fetchTools keeps the zips. */
  @Test
  public void gitIgnoresToolsAndTheDownloadCache() throws IOException, InterruptedException {
    Path repo = GitWorkTree.checkout();

    assertEquals(List.of(), notIgnored(repo, List.of("tools", "tools/engines/new-engine", "tools/third-party/new-tool",
        ".tools-cache")));
  }

  /**
   * The tools built by others (Percolator, SAINTexpress, Skyline) come from FragPipe-tools releases into
   * tools/third-party, as the other tools come into tools/: the repository holds no third-party/ of its own.
   */
  @Test
  public void gitTracksNoThirdPartyFolderAtTheRoot() throws IOException, InterruptedException {
    Path repo = GitWorkTree.checkout();

    String out = git(repo, List.of("ls-files", "-z", "--", "third-party"));

    assertEquals(List.of(), Arrays.stream(out.split("\0")).filter(s -> !s.isEmpty()).toList());
  }

  /**
   * Each license text is kept beside what it covers: FragPipe's are LICENSE and COPYING at the root, the list of the
   * GUI's libraries is lib/THIRD-PARTY-LICENSES.txt (made from the jars and the texts kept in lib/licenses/) and
   * launch4j's texts are in bin/licenses/launch4j/, at their paths in the package, and a tool's come in its release
   * zips, with the texts kept for it in FragPipe-GUI/licenses/. The
   * repository holds no licenses/ at its root, which no build reads; a text put there would come to no package.
   */
  @Test
  public void gitTracksNoLicensesFolderAtTheRoot() throws IOException, InterruptedException {
    Path repo = GitWorkTree.checkout();

    String out = git(repo, List.of("ls-files", "-z", "--", "licenses"));

    assertEquals(List.of(), Arrays.stream(out.split("\0")).filter(s -> !s.isEmpty()).toList());
  }

  /** Every third-party tool's folder is its own in tools/third-party, which git ignores with the rest of tools/. */
  @Test
  public void thirdPartyToolsArePinnedInToolsThirdParty() throws IOException {
    Path repo = GitWorkTree.repository();

    assertEquals(List.of("tools/third-party/percolator", "tools/third-party/skyline", "tools/third-party/saintexpress"),
        pinnedFolders(repo).stream().filter(folder -> folder.startsWith("tools/third-party/")).toList());
  }

  /** A tool pinned in components.json has its folder in tools/, so git tracks no file in it ... */
  @Test
  public void gitTracksNoFileInAPinnedToolsFolder() throws IOException, InterruptedException {
    Path repo = GitWorkTree.checkout();
    List<String> command = new ArrayList<>(List.of("ls-files", "-z", "--"));
    command.addAll(pinnedFolders(repo));

    String out = git(repo, command);

    assertEquals(List.of(), Arrays.stream(out.split("\0")).filter(s -> !s.isEmpty()).toList());
  }

  /** ... and ignores it, so what fetchTools puts there never shows in git status. */
  @Test
  public void gitIgnoresEveryPinnedToolsFolder() throws IOException, InterruptedException {
    Path repo = GitWorkTree.checkout();

    assertEquals(List.of(), notIgnored(repo, pinnedFolders(repo)));
  }

  /** The folders, of {@code folders}, that git does not ignore. */
  private static List<String> notIgnored(Path repo, List<String> folders) throws IOException, InterruptedException {
    List<String> notIgnored = new ArrayList<>();
    for (String folder : folders) {
      // a file in the folder, which git ignores when it ignores the folder, whether the folder is there or not
      Process git = new ProcessBuilder("git", "-C", repo.toString(), "check-ignore", "-q", "--no-index", folder + "/x")
          .redirectError(ProcessBuilder.Redirect.INHERIT).start();
      int exit = git.waitFor();
      if (exit == 1) {
        notIgnored.add(folder);
      } else if (exit != 0) {
        throw new AssertionError("git check-ignore " + folder + "/x in " + repo + " exited with " + exit);
      }
    }
    return notIgnored;
  }

  private static String git(Path repo, List<String> args) throws IOException, InterruptedException {
    List<String> command = new ArrayList<>(List.of("git", "-C", repo.toString()));
    command.addAll(args);
    Process git = new ProcessBuilder(command).redirectError(ProcessBuilder.Redirect.INHERIT).start();
    String out = new String(git.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
    int exit = git.waitFor();
    if (exit != 0) {
      throw new AssertionError(String.join(" ", command) + " exited with " + exit);
    }
    return out;
  }
}
