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
import static org.junit.Assert.assertTrue;

import java.net.URI;
import java.util.ArrayList;
import java.util.List;
import org.junit.Test;
import org.nesvilab.fragpipe.build.GitHubReleases.Release;

public class GitHubReleasesTest {

  private static final String TOKEN = "test-token";

  @Test
  public void releasesListsEveryPageWithoutDrafts() throws Exception {
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      List<Release> expected = new ArrayList<>();
      for (int i = 0; i < 2 * GitHubReleases.PAGE_SIZE + 5; i++) {
        github.listRelease("tool-1.0." + i, i % 7 == 0, false);
        expected.add(0, new Release("tool-1.0." + i, i % 7 == 0));
      }
      github.listRelease("upload-tool-1.1.0", false, true);

      List<Release> releases = new GitHubReleases(github.apiUrl(), () -> TOKEN).releases(FakeGitHub.REPO);

      assertEquals(expected, releases);
      assertEquals(List.of("null", "cursor:100", "cursor:200"), github.cursors());
    }
  }

  /** GitHub's default order left msbooster-1.13.1 out for minutes after it was published; CREATED_AT did not. */
  @Test
  public void aReleaseTheDefaultOrderLeavesOutIsListed() throws Exception {
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      github.listRelease("msbooster-1.13.0", false, false);
      github.listRelease("msbooster-1.13.1", false, false);
      github.leaveOutOfDefaultOrder("msbooster-1.13.1");

      assertEquals(List.of(new Release("msbooster-1.13.1", false), new Release("msbooster-1.13.0", false)),
          new GitHubReleases(github.apiUrl(), () -> TOKEN).releases(FakeGitHub.REPO));
    }
  }

  /** A page that holds fewer releases than asked for is not the last one while GitHub says more come. */
  @Test
  public void shortPagesAreFollowedToTheLastOne() throws Exception {
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      for (int i = 0; i < 150; i++) {
        github.listRelease("tool-3.0." + i, false, false);
      }
      github.shortPages(98);

      assertEquals(150, new GitHubReleases(github.apiUrl(), () -> TOKEN).releases(FakeGitHub.REPO).size());
      assertEquals(List.of("null", "cursor:98"), github.cursors());
    }
  }

  /** A full page that GitHub says is the last ends the list, with no request for an empty one. */
  @Test
  public void aFullLastPageEndsTheList() throws Exception {
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      for (int i = 0; i < GitHubReleases.PAGE_SIZE; i++) {
        github.listRelease("tool-2.0." + i, false, false);
      }

      assertEquals(GitHubReleases.PAGE_SIZE, new GitHubReleases(github.apiUrl(), () -> TOKEN).releases(FakeGitHub.REPO).size());
      assertEquals(List.of("null"), github.cursors());
    }
  }

  /** GitHub Enterprise Server serves REST at /api/v3 and GraphQL at /api/graphql. */
  @Test
  public void anEnterpriseServerIsAskedAtApiGraphql() throws Exception {
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      github.listRelease("tool-1.0.0", false, false);

      assertEquals(List.of(new Release("tool-1.0.0", false)),
          new GitHubReleases(URI.create(github.apiUrl() + "/api/v3"), () -> TOKEN).releases(FakeGitHub.REPO));
      assertEquals(List.of("/api/graphql"), github.graphqlPaths());
    }
  }

  @Test
  public void aGraphqlServerErrorFailsWithItsStatusAndMessage() throws Exception {
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      github.answerGraphql(502, "{\"data\": null, \"errors\": [{\"message\": \"We couldn't respond to your request in time."
          + " Sorry about that. Please try resubmitting your request and contact us if the problem persists.\"}]}");

      ToolFetchException e = assertThrows(ToolFetchException.class,
          () -> new GitHubReleases(github.apiUrl(), () -> TOKEN).releases(FakeGitHub.REPO));
      assertTrue(e.getMessage(), e.getMessage().startsWith("POST " + github.apiUrl() + "/graphql returned HTTP 502: "));
      assertTrue(e.getMessage(), e.getMessage().contains("We couldn't respond to your request in time."));
      assertEquals(List.of("/graphql"), github.graphqlPaths());
    }
  }

  /** GitHub can answer a field it denies with an error beside the repository, such as an App without access. */
  @Test
  public void anErrorBesideTheRepositoryFailsWithGitHubsMessage() throws Exception {
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      github.answerGraphql(200, "{\"data\": {\"repository\": {\"releases\": null}}, \"errors\": [{\"type\": \"FORBIDDEN\","
          + " \"path\": [\"repository\", \"releases\"], \"message\": \"Resource not accessible by integration\"}]}");

      ToolFetchException e = assertThrows(ToolFetchException.class,
          () -> new GitHubReleases(github.apiUrl(), () -> TOKEN).releases(FakeGitHub.REPO));
      assertEquals("Cannot list the releases of " + FakeGitHub.REPO + ": Resource not accessible by integration"
          + " (it does not exist, or the token cannot read it)", e.getMessage());
    }
  }

  /** GitHub answers a spent rate limit with HTTP 200 too; the message does not blame the repository or the token. */
  @Test
  public void aRateLimitIsNotTakenForAMissingRepository() throws Exception {
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      github.answerGraphql(200, "{\"data\": null, \"errors\": [{\"type\": \"RATE_LIMITED\","
          + " \"message\": \"API rate limit already exceeded for installation ID 123.\"}]}");

      ToolFetchException e = assertThrows(ToolFetchException.class,
          () -> new GitHubReleases(github.apiUrl(), () -> TOKEN).releases(FakeGitHub.REPO));
      assertEquals("Cannot list the releases of " + FakeGitHub.REPO
          + ": API rate limit already exceeded for installation ID 123.", e.getMessage());
    }
  }

  @Test
  public void getJsonGivesTheJsonOrFailsWithGitHubsMessage() throws Exception {
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      github.listRelease("tool-1.0.0", false, false);
      GitHubReleases api = new GitHubReleases(github.apiUrl(), () -> TOKEN);

      assertEquals("tool-1.0.0", api.getJson("/repos/" + FakeGitHub.REPO + "/releases?per_page=100&page=1").getAsJsonArray()
          .get(0).getAsJsonObject().get("tag_name").getAsString());
      ToolFetchException e = assertThrows(ToolFetchException.class,
          () -> api.getJson("/repos/" + FakeGitHub.REPO + "/compare/abc...HEAD?per_page=100&page=1"));
      assertEquals("GET /repos/" + FakeGitHub.REPO + "/compare/abc...HEAD returned HTTP 404: Not Found"
          + " (it does not exist, or the token cannot read it)", e.getMessage());
    }
  }

  /** GitHub's GraphQL cannot resolve a private repository the token cannot read. */
  @Test
  public void aRepositoryTheTokenCannotReadFailsWithItsName() throws Exception {
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      ToolFetchException e = assertThrows(ToolFetchException.class,
          () -> new GitHubReleases(github.apiUrl(), () -> "other-token").releases(FakeGitHub.REPO));
      assertEquals("Cannot list the releases of " + FakeGitHub.REPO + ": Could not resolve to a Repository with the name '"
          + FakeGitHub.REPO + "'. (it does not exist, or the token cannot read it)", e.getMessage());
    }
  }
}
