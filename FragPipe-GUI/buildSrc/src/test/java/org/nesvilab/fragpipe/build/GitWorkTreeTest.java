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
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;
import static org.junit.Assume.assumeTrue;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;

/**
 * The checks of the files git tracks run only in a git checkout: a source tree exported with git archive, or
 * unpacked from a source tarball, has no .git and must still build.
 */
public class GitWorkTreeTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void folderWithoutGitIsNoWorkTree() throws IOException, InterruptedException {
    assertFalse(GitWorkTree.isRoot(tmp.newFolder("export").toPath()));
  }

  @Test
  public void folderAfterGitInitIsAWorkTree() throws IOException, InterruptedException {
    Path checkout = gitInit(tmp.newFolder("checkout").toPath());

    assertTrue(GitWorkTree.isRoot(checkout));
  }

  /** An export unpacked inside another checkout (in its ignored build/, say) has no .git of its own. */
  @Test
  public void folderInsideAWorkTreeIsNoWorkTreeOfItsOwn() throws IOException, InterruptedException {
    Path checkout = gitInit(tmp.newFolder("checkout").toPath());
    Path export = Files.createDirectories(checkout.resolve("build").resolve("export"));

    assertFalse(GitWorkTree.isRoot(export));
  }

  /** Without git on PATH (a source tarball on a build machine without git) the files git tracks are unknown. */
  @Test
  public void withoutGitNoFolderIsAWorkTree() throws IOException, InterruptedException {
    Path checkout = gitInit(tmp.newFolder("checkout").toPath());

    assertFalse(GitWorkTree.isRoot(checkout, "fragpipe-no-such-git"));
  }

  /** A clone or a worktree of this repository holds .git (a folder or a file); an export does not. */
  @Test
  public void repositoryIsAWorkTreeWhenItHoldsGitAndGitRuns() throws IOException, InterruptedException {
    Path repo = GitWorkTree.repository();

    assertEquals(Files.exists(repo.resolve(".git")) && gitRuns(), GitWorkTree.isRoot(repo));
  }

  /** {@code git init} in {@code folder}; the test is skipped when git does not run here. */
  private static Path gitInit(Path folder) throws IOException, InterruptedException {
    assumeTrue("git is not available", gitRuns());
    Process git = new ProcessBuilder("git", "init", "-q", folder.toString()).inheritIO().start();
    if (git.waitFor() != 0) {
      throw new AssertionError("git init " + folder + " exited with " + git.exitValue());
    }
    return folder;
  }

  private static boolean gitRuns() throws InterruptedException {
    try {
      return new ProcessBuilder("git", "--version").redirectOutput(ProcessBuilder.Redirect.DISCARD)
          .redirectError(ProcessBuilder.Redirect.DISCARD).start().waitFor() == 0;
    } catch (IOException e) {
      return false;
    }
  }
}
