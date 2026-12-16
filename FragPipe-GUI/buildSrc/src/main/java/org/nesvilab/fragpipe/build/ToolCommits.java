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

import com.google.gson.JsonArray;
import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import java.io.IOException;
import java.net.URLEncoder;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.regex.Pattern;
import org.nesvilab.fragpipe.build.Components.Source;

/**
 * The commits after the one components.json pins for each tool (source.commit), on the branch its releases come from
 * (source.branch, else the repository's default branch), as GitHub's compare API gives them. A tool with source.paths
 * counts only the commits, merges left out, that touch one of them. A pin with commits that the branch lacks (the
 * branch is behind it, or the two diverged) was not built from that branch, so source.branch is missing or wrong.
 */
final class ToolCommits {

  /** The most commits GitHub's compare API gives in one page. */
  static final int PAGE_SIZE = 100;

  /** The most commits the report lists for one tool, newest first; it counts the rest. */
  static final int LISTED = 250;

  /** The most pages of one commit's changed files GitHub gives (100 files a page, 3000 in all). */
  private static final int MAX_FILE_PAGES = 30;

  private static final String GITHUB = "https://github.com/";

  /** GitHub's REST API: the JSON at a path under it, as {@link GitHubReleases#getJson} reads it. */
  interface Api {

    JsonElement get(String path) throws IOException;
  }

  /** A commit: its full SHA, its committer date (yyyy-mm-dd) and the first line of its message. */
  record Commit(String sha, String date, String subject) {
  }

  /**
   * One tool checked. {@code count} is how many commits on the branch after the pin count: all of them, or those that
   * touch source.paths. {@code commits} are those commits, newest first. {@code inRepository} is how many commits the
   * branch has after the pin in all, and {@code behind} how many the pin has that the branch lacks. {@code error} is
   * null unless the check failed, and then the counts are 0.
   */
  record Result(String name, String version, Source source, int count, List<Commit> commits, int inRepository,
      int behind, String error) {

    boolean failed() {
      return error != null;
    }

    /** The branch does not hold the pin: it is behind the pin, or the two diverged. */
    boolean offBranch() {
      return !failed() && behind > 0;
    }

    boolean upToDate() {
      return !failed() && behind == 0 && count == 0;
    }

    /** The branch as the report names it. */
    String branch() {
      return source.branch() == null ? "default" : source.branch();
    }
  }

  /** Every tool with a source commit, checked, in manifest order, and the names of the tools without one. */
  record Report(List<Result> results, List<String> untracked) {

    List<Result> failed() {
      return results.stream().filter(Result::failed).toList();
    }
  }

  private ToolCommits() {
  }

  /**
   * Checks each tool of {@code sources} that has a source commit, {@code threads} at a time. A tool whose check fails
   * gets a result with its error; the others are still checked.
   */
  static Report check(Map<String, Source> sources, Map<String, String> versions, Api api, int threads)
      throws IOException {
    ExecutorService tools = Executors.newFixedThreadPool(threads);
    // The commits of a tool with source.paths are read on their own threads: a tool's check waits for them, so on the
    // tools' threads they could wait for one another for good.
    ExecutorService details = Executors.newFixedThreadPool(threads);
    try {
      List<String> untracked = new ArrayList<>();
      List<Future<Result>> checks = new ArrayList<>();
      for (Map.Entry<String, Source> e : sources.entrySet()) {
        String name = e.getKey();
        Source source = e.getValue();
        if (source.commit() == null) {
          untracked.add(name);
        } else {
          checks.add(tools.submit(() -> check(name, versions.get(name), source, api, details)));
        }
      }
      List<Result> results = new ArrayList<>();
      for (Future<Result> c : checks) {
        results.add(await(c));
      }
      return new Report(List.copyOf(results), List.copyOf(untracked));
    } finally {
      tools.shutdownNow();
      details.shutdownNow();
    }
  }

  private static Result check(String name, String version, Source source, Api api, ExecutorService details) {
    try {
      String repo = repository(source.url());
      String head = source.branch() == null ? "HEAD" : encode(source.branch());
      String compare = "/repos/" + repo + "/compare/" + source.commit() + "..." + head + "?per_page=" + PAGE_SIZE + "&page=";
      JsonObject first = api.get(compare + 1).getAsJsonObject();
      int ahead = first.get("ahead_by").getAsInt();
      int behind = first.get("behind_by").getAsInt();
      // Oldest first, page by page; GitHub gives the changed files on the first page only.
      List<JsonObject> commits = new ArrayList<>(objects(first.getAsJsonArray("commits")));
      int pages = (ahead + PAGE_SIZE - 1) / PAGE_SIZE;
      for (int page = 2; page <= pages && commits.size() < ahead; page++) {
        JsonArray more = api.get(compare + page).getAsJsonObject().getAsJsonArray("commits");
        if (more.isEmpty()) {
          break;
        }
        commits.addAll(objects(more));
      }
      Collections.reverse(commits);
      if (source.paths().isEmpty()) {
        return new Result(name, version, source, ahead, commits.stream().map(ToolCommits::commit).toList(), ahead, behind,
            null);
      }
      // A merge is left out: GitHub gives its changes against its first parent only, which holds none of the merged
      // branch, so a merge would count changes already in the pin. A merged commit that changed one of the paths is in
      // the range itself, and counts.
      List<Pattern> globs = source.paths().stream().map(ToolCommits::glob).toList();
      List<Future<Boolean>> touches = new ArrayList<>();
      for (JsonObject c : commits) {
        String sha = c.get("sha").getAsString();
        boolean merge = c.has("parents") && c.getAsJsonArray("parents").size() > 1;
        touches.add(merge ? CompletableFuture.completedFuture(false) : details.submit(() -> touches(api, repo, sha, globs)));
      }
      List<Commit> counted = new ArrayList<>();
      for (int i = 0; i < commits.size(); i++) {
        if (await(touches.get(i))) {
          counted.add(commit(commits.get(i)));
        }
      }
      return new Result(name, version, source, counted.size(), List.copyOf(counted), ahead, behind, null);
    } catch (Exception e) {
      return new Result(name, version, source, 0, List.of(), 0, 0, message(e));
    }
  }

  /** Whether commit {@code sha} of {@code repo} changes a file that one of {@code globs} matches, renamed or not. */
  private static boolean touches(Api api, String repo, String sha, List<Pattern> globs) throws IOException {
    for (int page = 1; page <= MAX_FILE_PAGES; page++) {
      JsonArray files = api.get("/repos/" + repo + "/commits/" + sha + "?per_page=" + PAGE_SIZE + "&page=" + page)
          .getAsJsonObject().getAsJsonArray("files");
      for (JsonElement f : files) {
        JsonObject file = f.getAsJsonObject();
        for (String field : List.of("filename", "previous_filename")) {
          if (file.has(field) && matches(globs, file.get(field).getAsString())) {
            return true;
          }
        }
      }
      if (files.size() < PAGE_SIZE) {
        return false;
      }
    }
    return false;
  }

  private static boolean matches(List<Pattern> globs, String path) {
    return globs.stream().anyMatch(g -> g.matcher(path).matches());
  }

  /**
   * A glob relative to the repository as a pattern: {@code *} and {@code ?} stay within one folder, {@code **} crosses
   * folders, and {@code **}{@code /} also matches no folder at all, as in git.
   */
  static Pattern glob(String glob) {
    StringBuilder re = new StringBuilder();
    for (int i = 0; i < glob.length(); i++) {
      char c = glob.charAt(i);
      if (c == '*' && glob.startsWith("**/", i)) {
        re.append("(?:.*/)?");
        i += 2;
      } else if (c == '*' && glob.startsWith("**", i)) {
        re.append(".*");
        i++;
      } else if (c == '*') {
        re.append("[^/]*");
      } else if (c == '?') {
        re.append("[^/]");
      } else {
        re.append(Pattern.quote(String.valueOf(c)));
      }
    }
    return Pattern.compile(re.toString());
  }

  /** owner/name of a https://github.com/owner/name URL. */
  static String repository(String url) {
    String repo = url == null || !url.startsWith(GITHUB) ? null
        : url.substring(GITHUB.length()).replaceAll("/+$", "").replaceAll("\\.git$", "");
    if (repo == null || !repo.matches("[^/]+/[^/]+")) {
      throw new ToolFetchException("source.url " + url + " is not a GitHub repository, https://github.com/owner/name");
    }
    return repo;
  }

  /** A branch name for a URL path: each character escaped but "/", which GitHub reads as part of the name. */
  private static String encode(String branch) {
    return URLEncoder.encode(branch, StandardCharsets.UTF_8).replace("%2F", "/").replace("+", "%20");
  }

  private static List<JsonObject> objects(JsonArray array) {
    List<JsonObject> objects = new ArrayList<>();
    for (JsonElement e : array) {
      objects.add(e.getAsJsonObject());
    }
    return objects;
  }

  private static Commit commit(JsonObject c) {
    JsonObject commit = c.getAsJsonObject("commit");
    String message = commit.get("message").getAsString();
    int newline = message.indexOf('\n');
    JsonObject committer = commit.has("committer") && commit.get("committer").isJsonObject()
        ? commit.getAsJsonObject("committer") : commit.getAsJsonObject("author");
    String date = committer.get("date").getAsString();
    return new Commit(c.get("sha").getAsString(), date.substring(0, Math.min(10, date.length())),
        (newline < 0 ? message : message.substring(0, newline)).trim());
  }

  private static <T> T await(Future<T> future) throws IOException {
    try {
      return future.get();
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw new IOException("Interrupted while reading commits from GitHub", e);
    } catch (ExecutionException e) {
      Throwable cause = e.getCause();
      if (cause instanceof IOException io) {
        throw io;
      }
      if (cause instanceof RuntimeException re) {
        throw re;
      }
      throw new IllegalStateException(cause);
    }
  }

  private static String message(Throwable e) {
    return e.getMessage() == null || e.getMessage().isBlank() ? e.getClass().getSimpleName() : e.getMessage();
  }

  /**
   * The console report: a table of the tools with commits after their pin, a pin off its branch, or a failed check;
   * the commits of each, newest first, at most {@link #LISTED}; then the tools that are up to date, and those with no
   * source commit.
   */
  static String text(Report report) {
    List<Result> results = report.results();
    List<Result> shown = results.stream().filter(r -> !r.upToDate()).toList();
    long withCommits = results.stream().filter(r -> r.count() > 0).count();
    long offBranch = results.stream().filter(Result::offBranch).count();
    long failed = results.stream().filter(Result::failed).count();
    StringBuilder sb = new StringBuilder();
    sb.append(withCommits).append(" of ").append(results.size())
        .append(" tools have commits after the one components.json pins");
    if (offBranch > 0) {
      sb.append("; ").append(offBranch).append(offBranch == 1 ? " pin is" : " pins are").append(" not on its branch");
    }
    if (failed > 0) {
      sb.append("; ").append(failed).append(" could not be checked");
    }
    sb.append(".");
    if (!shown.isEmpty()) {
      List<String[]> rows = new ArrayList<>();
      rows.add(new String[] {"Tool", "Version", "Pin", "Branch", "New", "Note"});
      for (Result r : shown) {
        rows.add(new String[] {r.name(), r.version() == null ? "" : r.version(), shortSha(r.source().commit()), r.branch(),
            r.failed() ? "-" : Integer.toString(r.count()), note(r)});
      }
      int[] widths = new int[5];
      for (String[] row : rows) {
        for (int i = 0; i < widths.length; i++) {
          widths[i] = Math.max(widths[i], row[i].length());
        }
      }
      sb.append("\n");
      for (String[] row : rows) {
        sb.append("\n  ");
        for (int i = 0; i < widths.length; i++) {
          // New is a number: right-aligned.
          sb.append(String.format("%" + (i == 4 ? "" : "-") + widths[i] + "s", row[i])).append("  ");
        }
        sb.append(row[5]);
        trimEnd(sb);
      }
      for (Result r : shown) {
        if (r.count() == 0) {
          continue;
        }
        sb.append("\n\n").append(r.name()).append(": ").append(r.count()).append(" new on ")
            .append(r.source().branch() == null ? "the default branch" : r.source().branch()).append(" since ")
            .append(shortSha(r.source().commit()));
        if (!r.source().paths().isEmpty()) {
          sb.append(", touching ").append(String.join(", ", r.source().paths()));
        }
        List<Commit> listed = r.commits().subList(0, Math.min(LISTED, r.commits().size()));
        for (Commit c : listed) {
          sb.append("\n  ").append(shortSha(c.sha())).append(" ").append(c.date()).append(" ").append(c.subject());
        }
        if (r.count() > listed.size()) {
          sb.append("\n  ... and ").append(r.count() - listed.size()).append(" more");
        }
      }
    }
    List<String> upToDate = results.stream().filter(Result::upToDate).map(Result::name).toList();
    if (!upToDate.isEmpty() || !report.untracked().isEmpty()) {
      sb.append("\n");
    }
    if (!upToDate.isEmpty()) {
      sb.append("\nUp to date (").append(upToDate.size()).append("): ").append(String.join(", ", upToDate));
    }
    if (!report.untracked().isEmpty()) {
      sb.append("\nNot tracked, no source.commit (").append(report.untracked().size()).append("): ")
          .append(String.join(", ", report.untracked()));
    }
    return sb.toString();
  }

  private static String note(Result r) {
    if (r.failed()) {
      return "error: " + r.error();
    }
    List<String> notes = new ArrayList<>();
    if (!r.source().paths().isEmpty()) {
      notes.add("counts commits touching " + String.join(", ", r.source().paths()) + " (" + r.inRepository()
          + " in the repository)");
    }
    if (r.offBranch()) {
      String branch = r.source().branch() == null ? "the default branch" : r.source().branch();
      notes.add((r.inRepository() > 0 ? "diverged" : "behind") + ": the pin has " + r.behind()
          + (r.behind() == 1 ? " commit" : " commits") + " not on " + branch
          + "; source.branch is probably missing or wrong");
    }
    return String.join("; ", notes);
  }

  private static String shortSha(String sha) {
    return sha.substring(0, Math.min(7, sha.length()));
  }

  private static void trimEnd(StringBuilder sb) {
    while (sb.length() > 0 && sb.charAt(sb.length() - 1) == ' ') {
      sb.setLength(sb.length() - 1);
    }
  }
}
