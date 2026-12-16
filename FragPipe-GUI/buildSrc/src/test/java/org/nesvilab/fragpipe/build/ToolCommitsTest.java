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
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import com.google.gson.JsonArray;
import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;
import java.util.regex.Pattern;
import org.junit.Test;
import org.nesvilab.fragpipe.build.Components.Source;
import org.nesvilab.fragpipe.build.ToolCommits.Commit;
import org.nesvilab.fragpipe.build.ToolCommits.Report;
import org.nesvilab.fragpipe.build.ToolCommits.Result;

public class ToolCommitsTest {

  private static final String PIN = "1111111aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa";

  /** GitHub's API as a map of paths to answers; a path it does not hold is "Not Found". */
  private static final class FakeApi implements ToolCommits.Api {

    final Map<String, JsonElement> answers = new ConcurrentHashMap<>();
    final List<String> asked = Collections.synchronizedList(new ArrayList<>());

    @Override
    public JsonElement get(String path) {
      asked.add(path);
      JsonElement answer = answers.get(path);
      if (answer == null) {
        throw new ToolFetchException("GET " + path.replaceAll("\\?.*", "") + " returned HTTP 404: Not Found");
      }
      return answer;
    }

    /** Answers the compare of {@code repo} from PIN to {@code head}: one page per 100 of {@code commits}, oldest first. */
    void compare(String repo, String head, int behind, List<JsonObject> commits) {
      int pages = Math.max(1, (commits.size() + 99) / 100);
      for (int page = 1; page <= pages; page++) {
        JsonObject o = new JsonObject();
        o.addProperty("ahead_by", commits.size());
        o.addProperty("behind_by", behind);
        JsonArray array = new JsonArray();
        commits.subList((page - 1) * 100, Math.min(page * 100, commits.size())).forEach(array::add);
        o.add("commits", array);
        answers.put(comparePath(repo, head, page), o);
      }
    }

    /** Answers the changed files of commit {@code sha} of {@code repo}: each a filename, or "old->new" for a rename. */
    void files(String repo, String sha, String... files) {
      JsonArray array = new JsonArray();
      for (String f : files) {
        JsonObject file = new JsonObject();
        String[] rename = f.split("->");
        file.addProperty("filename", rename[rename.length - 1]);
        if (rename.length == 2) {
          file.addProperty("previous_filename", rename[0]);
        }
        array.add(file);
      }
      JsonObject o = new JsonObject();
      o.add("files", array);
      answers.put("/repos/" + repo + "/commits/" + sha + "?per_page=100&page=1", o);
    }
  }

  private static String comparePath(String repo, String head, int page) {
    return "/repos/" + repo + "/compare/" + PIN + "..." + head + "?per_page=100&page=" + page;
  }

  private static JsonObject commit(String sha, String date, String message) {
    JsonObject committer = new JsonObject();
    committer.addProperty("date", date + "T12:00:00Z");
    JsonObject commit = new JsonObject();
    commit.addProperty("message", message);
    commit.add("committer", committer);
    JsonObject c = new JsonObject();
    c.addProperty("sha", sha);
    c.add("commit", commit);
    return c;
  }

  /** {@code n} commits, oldest first, whose SHAs and subjects count from 0. */
  private static List<JsonObject> commits(int n) {
    List<JsonObject> commits = new ArrayList<>();
    for (int i = 0; i < n; i++) {
      commits.add(commit(String.format("%07d", i) + "f".repeat(33), "2026-11-01", "Commit " + i));
    }
    return commits;
  }

  private static Source source(String repo) {
    return new Source("https://github.com/" + repo, PIN, null, List.of());
  }

  private static Report check(FakeApi api, Map<String, Source> sources) throws Exception {
    Map<String, String> versions = new LinkedHashMap<>();
    sources.keySet().forEach(name -> versions.put(name, "1.0"));
    return ToolCommits.check(sources, versions, api, 4);
  }

  @Test
  public void aToolWithoutASourceCommitIsNotTracked() throws Exception {
    FakeApi api = new FakeApi();
    api.compare("o/same", "HEAD", 0, List.of());
    Map<String, Source> sources = new LinkedHashMap<>();
    sources.put("same", source("o/same"));
    sources.put("percolator", new Source("https://github.com/percolator/percolator", null, null, List.of()));
    sources.put("saintexpress", new Source(null, null, null, List.of()));

    Report report = check(api, sources);

    assertEquals(List.of("percolator", "saintexpress"), report.untracked());
    assertEquals(1, report.results().size());
    assertTrue(report.results().get(0).upToDate());
    assertEquals(List.of(comparePath("o/same", "HEAD", 1)), api.asked);
  }

  @Test
  public void theNewCommitsComeNewestFirstFromEveryPage() throws Exception {
    FakeApi api = new FakeApi();
    api.compare("o/tool", "HEAD", 0, commits(150));

    Result r = check(api, Map.of("tool", source("o/tool"))).results().get(0);

    assertEquals(150, r.count());
    assertEquals(150, r.commits().size());
    assertEquals("Commit 149", r.commits().get(0).subject());
    assertEquals("Commit 0", r.commits().get(149).subject());
    assertEquals(List.of(comparePath("o/tool", "HEAD", 1), comparePath("o/tool", "HEAD", 2)), api.asked);
  }

  @Test
  public void aCommitGivesItsDateAndTheFirstLineOfItsMessage() throws Exception {
    FakeApi api = new FakeApi();
    api.compare("o/tool", "HEAD", 0, List.of(commit("abcdef0123", "2026-11-12", "Fix calibration\n\nThe long story.")));

    Result r = check(api, Map.of("tool", source("o/tool"))).results().get(0);

    assertEquals(List.of(new Commit("abcdef0123", "2026-11-12", "Fix calibration")), r.commits());
  }

  @Test
  public void sourceBranchIsComparedInsteadOfTheDefaultBranch() throws Exception {
    FakeApi api = new FakeApi();
    api.compare("Nesvilab/FragDIA", "KaiDev", 0, commits(2));

    Result r = check(api, Map.of("fragdia", new Source("https://github.com/Nesvilab/FragDIA", PIN, "KaiDev", List.of())))
        .results().get(0);

    assertNull(r.error());
    assertEquals(2, r.count());
    assertEquals(List.of(comparePath("Nesvilab/FragDIA", "KaiDev", 1)), api.asked);
  }

  @Test
  public void aBranchWithASlashKeepsItInThePath() throws Exception {
    FakeApi api = new FakeApi();
    api.compare("o/tool", "codex/fix%20it", 0, List.of());

    Result r = check(api, Map.of("tool", new Source("https://github.com/o/tool/", PIN, "codex/fix it", List.of())))
        .results().get(0);

    assertNull(r.error());
  }

  /** fragnovo-models is data/{model}/... of FragNovo_Rust, without data/README.md. */
  @Test
  public void sourcePathsCountOnlyTheCommitsThatTouchThem() throws Exception {
    FakeApi api = new FakeApi();
    String repo = "Nesvilab/FragNovo_Rust";
    api.compare(repo, "HEAD", 0, List.of(commit("m1", "2026-11-01", "New weights"),
        commit("m2", "2026-11-02", "Explain the models"), commit("m3", "2026-11-03", "Engine fix"),
        commit("m4", "2026-11-04", "Rename a model")));
    api.files(repo, "m1", "src/main.rs", "data/diaPASEF/theta.bin");
    api.files(repo, "m2", "data/README.md");
    api.files(repo, "m3", "src/main.rs");
    api.files(repo, "m4", "data/old/theta.bin->models/new/theta.bin");

    Result r = check(api, Map.of("fragnovo-models",
        new Source("https://github.com/" + repo, PIN, null, List.of("data/*/**")))).results().get(0);

    assertNull(r.error());
    assertEquals(2, r.count());
    assertEquals(List.of("Rename a model", "New weights"), r.commits().stream().map(Commit::subject).toList());
    assertEquals(4, r.inRepository());
    assertTrue(ToolCommits.text(new Report(List.of(r), List.of()))
        .contains("counts commits touching data/*/** (4 in the repository)"));
  }

  /**
   * A pin on a side branch, merged later: GitHub gives the merge's changes against its first parent, which include the
   * pin's own model files, so a merge must not count.
   */
  @Test
  public void aMergeDoesNotCountForSourcePaths() throws Exception {
    FakeApi api = new FakeApi();
    String repo = "o/tool";
    JsonObject merge = commit("merge", "2026-11-02", "Merge branch 'models'");
    JsonArray parents = new JsonArray();
    for (String p : List.of("main1", PIN)) {
      JsonObject parent = new JsonObject();
      parent.addProperty("sha", p);
      parents.add(parent);
    }
    merge.add("parents", parents);
    api.compare(repo, "HEAD", 0, List.of(merge));
    api.files(repo, "merge", "data/m/theta.bin");

    Result r = check(api, Map.of("tool", new Source("https://github.com/" + repo, PIN, null, List.of("data/*/**"))))
        .results().get(0);

    assertNull(r.error());
    assertEquals(0, r.count());
    assertEquals(1, r.inRepository());
    assertTrue(r.upToDate());
    assertFalse(api.asked.stream().anyMatch(p -> p.contains("/commits/merge")));
  }

  @Test
  public void aCommitWithAFullPageOfFilesIsReadOnTheNextPage() throws Exception {
    FakeApi api = new FakeApi();
    String repo = "o/tool";
    api.compare(repo, "HEAD", 0, List.of(commit("big", "2026-11-01", "Big change")));
    String[] full = new String[ToolCommits.PAGE_SIZE];
    for (int i = 0; i < full.length; i++) {
      full[i] = "src/file" + i + ".rs";
    }
    api.files(repo, "big", full);
    JsonObject page2 = new JsonObject();
    JsonArray files = new JsonArray();
    JsonObject model = new JsonObject();
    model.addProperty("filename", "data/m/theta.bin");
    files.add(model);
    page2.add("files", files);
    api.answers.put("/repos/" + repo + "/commits/big?per_page=100&page=2", page2);

    Result r = check(api, Map.of("tool", new Source("https://github.com/" + repo, PIN, null, List.of("data/*/**"))))
        .results().get(0);

    assertEquals(1, r.count());
  }

  @Test
  public void aPinTheBranchIsBehindIsOffItsBranch() throws Exception {
    FakeApi api = new FakeApi();
    api.compare("Nesvilab/PTM-Shepherd", "HEAD", 164, List.of());

    Result r = check(api, Map.of("ptm-shepherd", source("Nesvilab/PTM-Shepherd"))).results().get(0);

    assertTrue(r.offBranch());
    assertFalse(r.upToDate());
    String text = ToolCommits.text(new Report(List.of(r), List.of()));
    assertTrue(text, text.contains("behind: the pin has 164 commits not on the default branch;"
        + " source.branch is probably missing or wrong"));
    assertTrue(text, text.startsWith("0 of 1 tools have commits after the one components.json pins; 1 pin is not on its branch."));
  }

  @Test
  public void aPinThatDivergedFromItsBranchIsOffItsBranchAndListsTheBranchCommits() throws Exception {
    FakeApi api = new FakeApi();
    api.compare("Nesvilab/FragDIA", "HEAD", 441, commits(1));

    Result r = check(api, Map.of("fragdia", source("Nesvilab/FragDIA"))).results().get(0);

    assertTrue(r.offBranch());
    assertEquals(1, r.count());
    String text = ToolCommits.text(new Report(List.of(r), List.of()));
    assertTrue(text, text.contains("diverged: the pin has 441 commits not on the default branch;"
        + " source.branch is probably missing or wrong"));
    assertTrue(text, text.contains("\n  0000000 2026-11-01 Commit 0"));
  }

  @Test
  public void aToolThatCannotBeCheckedFailsAloneWithItsReason() throws Exception {
    FakeApi api = new FakeApi();
    api.compare("o/fine", "HEAD", 0, commits(1));
    Map<String, Source> sources = new LinkedHashMap<>();
    sources.put("gone", source("o/gone"));
    sources.put("fine", source("o/fine"));
    sources.put("ftp", new Source("https://ftp.example.org/tool", PIN, null, List.of()));

    Report report = check(api, sources);

    assertEquals(List.of("gone", "ftp"), report.failed().stream().map(Result::name).toList());
    assertEquals(1, report.results().get(1).count());
    String text = ToolCommits.text(report);
    assertTrue(text, text.contains("error: GET /repos/o/gone/compare/" + PIN + "...HEAD returned HTTP 404: Not Found"));
    assertTrue(text, text.contains("error: source.url https://ftp.example.org/tool is not a GitHub repository"));
    assertTrue(text, text.startsWith("1 of 3 tools have commits after the one components.json pins; 2 could not be checked."));
  }

  @Test
  public void theReportIsATableThenEachToolsCommitsThenTheRest() {
    Source fragdia = new Source("https://github.com/Nesvilab/FragDIA", PIN, "KaiDev", List.of());
    Report report = new Report(List.of(
        new Result("fragdia", "0.3.0", fragdia, 2, List.of(new Commit("b".repeat(40), "2026-11-17", "Second"),
            new Commit("a".repeat(40), "2026-11-16", "First")), 2, 0, null),
        new Result("msfragger", "4.5-rc22", source("Nesvilab/MSFragger-source"), 0, List.of(), 0, 0, null),
        new Result("tmt-integrator", "6.2.3", source("Nesvilab/TMT-Integrator"), 1,
            List.of(new Commit("c".repeat(40), "2026-11-10", "Only")), 1, 0, null)),
        List.of("percolator", "skyline"));

    assertEquals(String.join("\n",
        "2 of 3 tools have commits after the one components.json pins.",
        "",
        "  Tool            Version  Pin      Branch   New  Note",
        "  fragdia         0.3.0    1111111  KaiDev     2",
        "  tmt-integrator  6.2.3    1111111  default    1",
        "",
        "fragdia: 2 new on KaiDev since 1111111",
        "  bbbbbbb 2026-11-17 Second",
        "  aaaaaaa 2026-11-16 First",
        "",
        "tmt-integrator: 1 new on the default branch since 1111111",
        "  ccccccc 2026-11-10 Only",
        "",
        "Up to date (1): msfragger",
        "Not tracked, no source.commit (2): percolator, skyline"), ToolCommits.text(report));
  }

  @Test
  public void theReportListsAtMost250CommitsOfAToolAndCountsTheRest() {
    List<Commit> commits = new ArrayList<>();
    for (int i = 0; i < 300; i++) {
      commits.add(new Commit(String.format("%040d", i), "2026-11-01", "Commit " + i));
    }
    String text = ToolCommits.text(new Report(List.of(new Result("tool", "1.0", source("o/tool"), 300, commits, 300, 0,
        null)), List.of()));

    assertEquals(ToolCommits.LISTED, text.split("2026-11-01 Commit ", -1).length - 1);
    assertTrue(text, text.endsWith("\n  ... and 50 more"));
  }

  @Test
  public void everyToolUpToDate() {
    String text = ToolCommits.text(new Report(List.of(new Result("tool", "1.0", source("o/tool"), 0, List.of(), 0, 0,
        null)), List.of()));

    assertEquals("0 of 1 tools have commits after the one components.json pins.\n\nUp to date (1): tool", text);
  }

  @Test
  public void globsStayInAFolderUnlessDoubled() {
    Pattern models = ToolCommits.glob("data/*/**");
    assertTrue(models.matcher("data/diaPASEF/theta.bin").matches());
    assertTrue(models.matcher("data/diaPASEF/irt_branch/lora_weights.bin").matches());
    assertFalse(models.matcher("data/README.md").matches());
    assertFalse(models.matcher("src/data/x/y").matches());
    Pattern anywhere = ToolCommits.glob("**/build.rs");
    assertTrue(anywhere.matcher("build.rs").matches());
    assertTrue(anywhere.matcher("crates/a/build.rs").matches());
    assertFalse(anywhere.matcher("crates/a/build.rs.bak").matches());
    assertTrue(ToolCommits.glob("src/?.rs").matcher("src/a.rs").matches());
    assertFalse(ToolCommits.glob("src/?.rs").matcher("src/ab.rs").matches());
    assertFalse(ToolCommits.glob("a.b").matcher("axb").matches());
  }

  @Test
  public void repositoryIsOwnerAndNameOfAGitHubUrl() {
    assertEquals("Nesvilab/FragDIA", ToolCommits.repository("https://github.com/Nesvilab/FragDIA"));
    assertEquals("Nesvilab/FragDIA", ToolCommits.repository("https://github.com/Nesvilab/FragDIA.git/"));
  }
}
