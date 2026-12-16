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
import static org.junit.Assert.assertThrows;

import java.util.Map;
import org.junit.Test;

/**
 * CI passes the packager App's token in GITHUB_TOKEN; a developer is usually logged in with the GitHub
 * CLI instead. {@code gh auth token} is given as the output of that command, or null when it fails.
 */
public class GitHubTokenTest {

  @Test
  public void githubTokenVariableComesFirst() {
    String token = GitHubToken.resolve(Map.of("GITHUB_TOKEN", "ghs_from-ci"), () -> {
      throw new AssertionError("ran gh");
    });

    assertEquals("ghs_from-ci", token);
  }

  @Test
  public void withoutTheVariableTheGitHubCliLoginIsUsed() {
    assertEquals("gho_from-cli", GitHubToken.resolve(Map.of("GITHUB_TOKEN", " "), () -> "gho_from-cli\n"));
  }

  @Test
  public void withNeitherTheFetchFailsSayingHowToGetOne() {
    ToolFetchException e = assertThrows(ToolFetchException.class, () -> GitHubToken.resolve(Map.of(), () -> null));

    assertEquals("No GitHub token to download from FragPipe-tools: set GITHUB_TOKEN, or log in with 'gh auth login'",
        e.getMessage());
  }
}
