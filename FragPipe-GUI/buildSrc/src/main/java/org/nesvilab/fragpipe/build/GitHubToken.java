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
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.util.Map;
import java.util.function.Supplier;

/** The bearer token for FragPipe-tools releases: GITHUB_TOKEN, else the GitHub CLI's login. */
public final class GitHubToken {

  private GitHubToken() {
  }

  /**
   * @param env the environment variables
   * @param ghAuthToken the output of {@code gh auth token}, or null when it fails
   */
  public static String resolve(Map<String, String> env, Supplier<String> ghAuthToken) {
    String token = env.get("GITHUB_TOKEN");
    if (token == null || token.isBlank()) {
      token = ghAuthToken.get();
    }
    if (token == null || token.isBlank()) {
      throw new ToolFetchException("No GitHub token to download from FragPipe-tools: set GITHUB_TOKEN, or log in with 'gh auth login'");
    }
    return token.trim();
  }

  /** The token from this process's environment, looked up once and only when first asked for. */
  public static Supplier<String> fromEnvironment() {
    return new Supplier<>() {
      private String token;

      @Override
      public synchronized String get() {
        if (token == null) {
          token = resolve(System.getenv(), GitHubToken::ghAuthToken);
        }
        return token;
      }
    };
  }

  /** The output of {@code gh auth token}, or null when gh is missing, logged out or fails. */
  private static String ghAuthToken() {
    try {
      Process gh = new ProcessBuilder("gh", "auth", "token").redirectError(ProcessBuilder.Redirect.DISCARD).start();
      String out;
      try (InputStream in = gh.getInputStream()) {
        out = new String(in.readAllBytes(), StandardCharsets.UTF_8);
      }
      return gh.waitFor() == 0 ? out : null;
    } catch (IOException e) {
      return null;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      return null;
    }
  }
}
