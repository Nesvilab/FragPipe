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

import static org.junit.Assume.assumeTrue;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

/**
 * The repository the tests run in, and whether a folder is a git checkout that git can read, for the tests that list
 * the files git tracks.
 */
final class GitWorkTree {

  private GitWorkTree() {
  }

  /** The repository root: the first folder up from here that holds components.json and FragPipe-GUI/. */
  static Path repository() {
    for (Path dir = Path.of("").toAbsolutePath(); dir != null; dir = dir.getParent()) {
      if (Files.isRegularFile(dir.resolve("components.json")) && Files.isDirectory(dir.resolve("FragPipe-GUI"))) {
        return dir;
      }
    }
    throw new AssertionError("No repository root above " + Path.of("").toAbsolutePath());
  }

  /**
   * The {@link #repository}, for the tests of the files git tracks; they are skipped when it is no git checkout
   * or git does not run. A source tree exported with git archive or unpacked from a source tarball has no .git,
   * and its build must not stop here.
   */
  static Path checkout() throws IOException, InterruptedException {
    Path repo = repository();
    assumeTrue(repo + " is not a git checkout, or git is not on PATH: the files git tracks are unknown", isRoot(repo));
    return repo;
  }

  /**
   * Whether {@code folder} is the top folder of a git work tree and git runs. A source tree exported with
   * git archive or unpacked from a source tarball is not, also when it lies inside another checkout.
   */
  static boolean isRoot(Path folder) throws IOException, InterruptedException {
    return isRoot(folder, "git");
  }

  /** {@link #isRoot(Path)} with {@code gitProgram} as git. */
  static boolean isRoot(Path folder, String gitProgram) throws IOException, InterruptedException {
    Process git;
    try {
      // prints "true" and then the folder's path below the top of the work tree, which is empty at the top
      git = new ProcessBuilder(gitProgram, "-C", folder.toString(), "rev-parse", "--is-inside-work-tree", "--show-prefix")
          .redirectError(ProcessBuilder.Redirect.DISCARD).start();
    } catch (IOException e) {
      return false; // git is not on PATH
    }
    String out = new String(git.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
    return git.waitFor() == 0 && out.strip().equals("true");
  }
}
