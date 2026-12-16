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
import static org.junit.Assert.assertThrows;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.stream.Stream;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;

public class UpdateToolTaskTest {

  private static final String TOKEN = "test-token";
  private static final String RELEASES = "https://github.com/Nesvilab/FragPipe-tools/releases/tag/";

  /** The start of a Linux program, and of a script. */
  static final String ELF = "\u007fELF\u0002\u0001";
  static final String SCRIPT = "#!/bin/sh\necho hi\n";

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private Path develop;
  private Path body;
  private Path result;
  private Path temp;

  /** Publishes build-info.json and a SHA256SUMS with {@code namesAndShas}, without the assets themselves. */
  private void publish(FakeGitHub github, String tag, String buildInfo, String... namesAndShas) {
    github.release(tag, "build-info.json", buildInfo.getBytes(StandardCharsets.UTF_8));
    StringBuilder sums = new StringBuilder();
    for (int i = 0; i < namesAndShas.length; i += 2) {
      sums.append(namesAndShas[i + 1]).append("  ").append(namesAndShas[i]).append("\n");
    }
    github.release(tag, "SHA256SUMS", sums.toString().getBytes(StandardCharsets.UTF_8));
  }

  /** Publishes build-info.json, each asset of {@code namesAndZips} and a SHA256SUMS of them. */
  private void publishZips(FakeGitHub github, String tag, String buildInfo, Object... namesAndZips) {
    String[] namesAndShas = new String[namesAndZips.length];
    for (int i = 0; i < namesAndZips.length; i += 2) {
      namesAndShas[i] = (String) namesAndZips[i];
      namesAndShas[i + 1] = github.release(tag, (String) namesAndZips[i], (byte[]) namesAndZips[i + 1]);
    }
    publish(github, tag, buildInfo, namesAndShas);
  }

  private static String buildInfo(String tool, String version) {
    return "{\"tool\": \"" + tool + "\", \"version\": \"" + version + "\", \"source_repository\": "
        + "\"https://github.com/Nesvilab/PTMProphet-rs\", \"commit\": \"" + ToolBumpTest.COMMIT + "\", \"ref\": \"main\"}";
  }

  private UpdateToolTask.Report update(FakeGitHub github, Path target, String tag) throws IOException {
    return update(github, target, null, tag);
  }

  private UpdateToolTask.Report update(FakeGitHub github, Path target, Path lists, String tag) throws IOException {
    return UpdateToolTask.update(new GitHubReleases(github.apiUrl(), () -> TOKEN), develop, target, lists, tag,
        "https://run", "https://verify", body, result, temp);
  }

  private Path components(String name, String text) throws IOException {
    Path file = tmp.getRoot().toPath().resolve(name);
    Files.writeString(file, text, StandardCharsets.UTF_8);
    return file;
  }

  private void setUp() throws IOException {
    develop = components("develop.json", ToolBumpTest.COMPONENTS);
    body = tmp.getRoot().toPath().resolve("out/body.md");
    result = tmp.getRoot().toPath().resolve("out/result.txt");
    temp = tmp.newFolder("temp").toPath();
  }

  /** ptmprophet-rs's release {@code version}, whose Linux zip holds {@code linuxZip}. */
  private void publishPtmProphetRs(FakeGitHub github, String version, String... linuxZip) {
    publishZips(github, "ptmprophet-rs-" + version, buildInfo("ptmprophet-rs", version),
        "ptmprophet-rs-" + version + "-windows.zip", FakeGitHub.zip("windows/ptmprophet-rs.exe", "MZ"),
        "ptmprophet-rs-" + version + "-linux.zip", FakeGitHub.zip(linuxZip));
  }

  /** Runs the update, which must fail; checks that it changed nothing and returns its message. */
  private String updateFails(FakeGitHub github, String tag) throws IOException {
    ToolBump.BumpException e = assertThrows(ToolBump.BumpException.class, () -> update(github, develop, tag));
    assertEquals(ToolBumpTest.COMPONENTS, Files.readString(develop));
    assertFalse(Files.exists(body));
    assertFalse(Files.exists(result));
    return e.getMessage();
  }

  /** The files the update left in its temporary folder. */
  private List<Path> leftInTemp() throws IOException {
    try (Stream<Path> files = Files.walk(temp)) {
      return files.filter(Files::isRegularFile).filter(p -> !p.getFileName().toString().equals("build-info.json")
          && !p.getFileName().toString().equals("SHA256SUMS")).toList();
    }
  }

  @Test
  public void aNewerReleaseIsSetAndDescribed() throws Exception {
    setUp();
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      publishPtmProphetRs(github, "0.2.0", "linux/ptmprophet-rs", ELF);

      UpdateToolTask.Report report = update(github, develop, "ptmprophet-rs-0.2.0");

      assertEquals("0.2.0", ToolBumpTest.entry(Files.readString(develop), "ptmprophet-rs").get("version").getAsString());
      assertEquals("tool=ptmprophet-rs\nversion=0.2.0\nrelease-url=" + RELEASES + "ptmprophet-rs-0.2.0\nchanged=true\n"
          + "stale-lists=\nstale-notices=\n", Files.readString(result));
      assertTrue(Files.readString(body).startsWith("Sets ptmprophet-rs from 0.1.0 to 0.2.0 in `components.json`, as published in "
          + "[ptmprophet-rs-0.2.0](" + RELEASES + "ptmprophet-rs-0.2.0)."));
      assertTrue(report.message(), report.message().startsWith("Set ptmprophet-rs from 0.1.0 to 0.2.0 in "));
      // Only the Linux zip is looked into, and it is not kept.
      assertEquals(List.of("build-info.json", "SHA256SUMS", "ptmprophet-rs-0.2.0-linux.zip"), github.downloads());
      assertEquals(List.of(), leftInTemp());
    }
  }

  /** An open pull request's branch pins 0.2.0 and develop 0.1.0: the description names develop's version. */
  @Test
  public void anOpenPullRequestsDescriptionStartsFromDevelopsVersion() throws Exception {
    setUp();
    Path branch = components("branch.json", ToolBump.bump(ToolBumpTest.COMPONENTS, ToolBumpTest.built("ptmprophet-rs", "0.2.0"),
        ToolBumpTest.sums("ptmprophet-rs-0.2.0-windows.zip", ToolBumpTest.sha(1), "ptmprophet-rs-0.2.0-linux.zip",
            ToolBumpTest.sha(2))).text());
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      publishPtmProphetRs(github, "0.3.0", "linux/ptmprophet-rs", ELF);

      update(github, branch, "ptmprophet-rs-0.3.0");

      assertTrue(Files.readString(body).startsWith("Sets ptmprophet-rs from 0.1.0 to 0.3.0"));
      assertEquals(ToolBumpTest.COMPONENTS, Files.readString(develop));
      assertEquals("0.3.0", ToolBumpTest.entry(Files.readString(branch), "ptmprophet-rs").get("version").getAsString());
    }
  }

  /**
   * A tool whose list of what it bundles, in FragPipe-GUI/licenses/, names another version: the description says to
   * make it again. When the list names the new version already, or the tool has none, it does not.
   */
  @Test
  public void aToolsListOfWhatItBundlesIsNotedToBeMadeAgain() throws Exception {
    setUp();
    Path list = tmp.getRoot().toPath().resolve(Licenses.TOOL_LICENSES + "/ptmprophet-rs/" + Licenses.THIRD_PARTY_LIST);
    Files.createDirectories(list.getParent());
    String note = "`FragPipe-GUI/licenses/ptmprophet-rs/THIRD-PARTY-LICENSES.txt` must list what ptmprophet-rs 0.2.0"
        + " bundles, or the package build fails. Make it again with `python FragPipe-GUI/scripts/third-party-licenses.py"
        + " ptmprophet-rs` and commit it to this branch.";

    Files.writeString(list, Licenses.thirdPartyListHeader("ptmprophet-rs", "0.1.0") + "\n\nthe packages\n",
        StandardCharsets.UTF_8);
    UpdateToolTask.Report report = updatePtmProphetRsTo020();
    assertTrue(report.warnings().toString(), report.warnings().contains(note));
    assertTrue(Files.readString(body), Files.readString(body).contains(note));
    assertTrue(Files.readString(result), Files.readString(result).endsWith(
        "\nstale-lists=FragPipe-GUI/licenses/ptmprophet-rs/THIRD-PARTY-LICENSES.txt\nstale-notices=\n"));

    Path windows = list.resolveSibling("windows/" + Licenses.THIRD_PARTY_LIST);
    Files.createDirectories(windows.getParent());
    Files.writeString(windows, Licenses.thirdPartyListHeader("ptmprophet-rs", "0.1.0") + "\n", StandardCharsets.UTF_8);
    updatePtmProphetRsTo020();
    assertTrue(Files.readString(result), Files.readString(result).endsWith("\nstale-lists="
        + "FragPipe-GUI/licenses/ptmprophet-rs/THIRD-PARTY-LICENSES.txt"
        + " FragPipe-GUI/licenses/ptmprophet-rs/windows/THIRD-PARTY-LICENSES.txt\nstale-notices=\n"));
    Files.delete(windows);

    Files.writeString(list, Licenses.thirdPartyListHeader("ptmprophet-rs", "0.2.0") + "\r\n", StandardCharsets.UTF_8);
    report = updatePtmProphetRsTo020();
    assertFalse(Files.readString(body), Files.readString(body).contains(Licenses.THIRD_PARTY_LIST));
    assertFalse(report.warnings().toString(), report.warnings().contains(note));
    assertTrue(Files.readString(result), Files.readString(result).endsWith("\nstale-lists=\nstale-notices=\n"));

    Files.delete(list);
    report = updatePtmProphetRsTo020();
    assertFalse(Files.readString(body), Files.readString(body).contains(Licenses.THIRD_PARTY_LIST));
    assertFalse(report.warnings().toString(), report.warnings().contains(note));
  }

  /** Sets ptmprophet-rs from develop's 0.1.0 to a release 0.2.0, in a fresh develop.json. */
  private UpdateToolTask.Report updatePtmProphetRsTo020() throws IOException {
    develop = components("develop.json", ToolBumpTest.COMPONENTS);
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      publishPtmProphetRs(github, "0.2.0", "linux/ptmprophet-rs", ELF);
      return update(github, develop, "ptmprophet-rs-0.2.0");
    }
  }

  /** develop's components.json with batmass-io 1.38.2, a Java library, in the form of FragPipe's. */
  private static final String WITH_A_LIBRARY = String.join("\n",
      "{",
      "  \"schema\": 1,",
      "  \"store\": \"https://github.com/Nesvilab/FragPipe-tools\",",
      "  \"components\": [",
      "    {",
      "      \"name\": \"batmass-io\",",
      "      \"category\": \"library\",",
      "      \"dest\": \"lib\",",
      "      \"version\": \"1.38.2\",",
      "      \"license\": \"LicenseRef-Batmass-IO\",",
      "      \"assets\": {",
      "        \"any\": { \"name\": \"batmass-io-1.38.2.zip\", \"sha256\": \"" + ToolBumpTest.sha(1) + "\" }",
      "      }",
      "    }",
      "  ]",
      "}",
      "");

  /** Sets batmass-io from develop's 1.38.2 to a release 1.38.3, a payload, in a fresh develop.json. */
  private UpdateToolTask.Report updateBatmassIoTo1383() throws IOException {
    develop = components("develop.json", WITH_A_LIBRARY);
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      publish(github, "batmass-io-1.38.3", "{\"tool\": \"batmass-io\", \"version\": \"1.38.3\"}",
          "batmass-io-1.38.3.zip", ToolBumpTest.sha(2));
      return update(github, develop, "batmass-io-1.38.3");
    }
  }

  /**
   * A Java library's jar is in lib/, whose list, lib/THIRD-PARTY-LICENSES.txt, names the jars it was made for: a list
   * made for the jar of another version is noted to be made again; one made for the release's jar is not.
   */
  @Test
  public void theLibrariesListOfAnotherJarIsNotedToBeMadeAgain() throws Exception {
    setUp();
    Path root = tmp.getRoot().toPath();
    Files.createDirectories(root.resolve("lib"));
    Files.writeString(root.resolve(Licenses.LIBRARY_LIST), "Third-party licenses of the libraries in lib/\n",
        StandardCharsets.UTF_8);
    Path jars = root.resolve(Licenses.LIBRARY_JARS);
    Files.writeString(jars, "# the jars\nbatmass-io-1.38.3.jar\ngson-2.13.1.jar\n", StandardCharsets.UTF_8);

    UpdateToolTask.Report report = updateBatmassIoTo1383();
    assertEquals(List.of(), report.warnings());
    assertTrue(Files.readString(result), Files.readString(result).endsWith("\nstale-lists=\nstale-notices=\n"));

    Files.writeString(jars, "# the jars\nbatmass-io-1.38.2.jar\ngson-2.13.1.jar\n", StandardCharsets.UTF_8);
    report = updateBatmassIoTo1383();
    String note = "`lib/THIRD-PARTY-LICENSES.txt` must list what batmass-io 1.38.3 bundles, or the package build fails."
        + " Make it again with `python FragPipe-GUI/scripts/third-party-licenses.py batmass-io` and commit it to this"
        + " branch.";

    assertEquals(List.of(note), report.warnings());
    assertTrue(Files.readString(body), Files.readString(body).contains(note));
    assertTrue(Files.readString(result), Files.readString(result).endsWith(
        "\nstale-lists=lib/THIRD-PARTY-LICENSES.txt\nstale-notices=\n"));
  }

  /**
   * A Java library of components.json may have a list of what it bundles in lib/licenses/, among the texts the list of
   * the libraries is made from: a list there that names another version is noted to be made again, named with that
   * path. A list in its folder of FragPipe-GUI/licenses/, which holds the tools' lists, is none of the library's and is
   * not noted.
   */
  @Test
  public void aLibrarysListOfWhatItBundlesInLibLicensesIsNotedToBeMadeAgain() throws Exception {
    setUp();
    Path root = tmp.getRoot().toPath();
    String stale = Licenses.thirdPartyListHeader("batmass-io", "1.38.2") + "\n";
    Path toolsList = root.resolve(Licenses.TOOL_LICENSES + "/batmass-io/" + Licenses.THIRD_PARTY_LIST);
    Files.createDirectories(toolsList.getParent());
    Files.writeString(toolsList, stale, StandardCharsets.UTF_8);

    UpdateToolTask.Report report = updateBatmassIoTo1383();
    assertEquals(List.of(), report.warnings());
    assertTrue(Files.readString(result), Files.readString(result).endsWith("\nstale-lists=\nstale-notices=\n"));

    Path list = root.resolve(Licenses.LIBRARY_LICENSES + "/batmass-io/" + Licenses.THIRD_PARTY_LIST);
    Files.createDirectories(list.getParent());
    Files.writeString(list, stale, StandardCharsets.UTF_8);
    report = updateBatmassIoTo1383();
    String note = "`lib/licenses/batmass-io/THIRD-PARTY-LICENSES.txt` must list what batmass-io 1.38.3 bundles, or the"
        + " package build fails. Make it again with `python FragPipe-GUI/scripts/third-party-licenses.py batmass-io`"
        + " and commit it to this branch.";

    assertEquals(List.of(note), report.warnings());
    assertTrue(Files.readString(body), Files.readString(body).contains(note));
    assertTrue(Files.readString(result), Files.readString(result).endsWith(
        "\nstale-lists=lib/licenses/batmass-io/THIRD-PARTY-LICENSES.txt\nstale-notices=\n"));
  }

  /**
   * A run after one that could not make the lists: the pull request's branch pins the release already, so nothing
   * changes, but its lists, in its own checkout, are named while they name another version than the branch pins.
   */
  @Test
  public void aBranchThatPinsTheReleaseHasItsStaleListsNamed() throws Exception {
    setUp();
    Path branch = components("branch.json", ToolBump.bump(ToolBumpTest.COMPONENTS, ToolBumpTest.built("ptmprophet-rs", "0.2.0"),
        ToolBumpTest.sums("ptmprophet-rs-0.2.0-windows.zip", ToolBumpTest.sha(1), "ptmprophet-rs-0.2.0-linux.zip",
            ToolBumpTest.sha(2))).text());
    Path tree = tmp.newFolder("branch").toPath();
    Path list = tree.resolve(Licenses.TOOL_LICENSES + "/ptmprophet-rs/linux/" + Licenses.THIRD_PARTY_LIST);
    Files.createDirectories(list.getParent());
    // develop's list names the release, and is not the one checked
    Path developsList = tmp.getRoot().toPath().resolve(Licenses.TOOL_LICENSES + "/ptmprophet-rs/" + Licenses.THIRD_PARTY_LIST);
    Files.createDirectories(developsList.getParent());
    Files.writeString(developsList, Licenses.thirdPartyListHeader("ptmprophet-rs", "0.2.0") + "\n", StandardCharsets.UTF_8);
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      publishPtmProphetRs(github, "0.2.0", "linux/ptmprophet-rs", ELF);

      Files.writeString(list, Licenses.thirdPartyListHeader("ptmprophet-rs", "0.1.0") + "\n", StandardCharsets.UTF_8);
      UpdateToolTask.Report report = update(github, branch, tree, "ptmprophet-rs-0.2.0");
      assertTrue(Files.readString(result), Files.readString(result).endsWith(
          "\nchanged=false\nstale-lists=FragPipe-GUI/licenses/ptmprophet-rs/linux/THIRD-PARTY-LICENSES.txt\n"
          + "stale-notices=\n"));
      assertTrue(report.message(), report.message().endsWith(
          " FragPipe-GUI/licenses/ptmprophet-rs/linux/THIRD-PARTY-LICENSES.txt names another version."));
      assertFalse(Files.exists(body));

      Files.writeString(list, Licenses.thirdPartyListHeader("ptmprophet-rs", "0.2.0") + "\n", StandardCharsets.UTF_8);
      update(github, branch, tree, "ptmprophet-rs-0.2.0");
      assertTrue(Files.readString(result), Files.readString(result).endsWith(
          "\nchanged=false\nstale-lists=\nstale-notices=\n"));
    }
  }

  /** The note on {@code notice}, which names {@code from}, to be checked against {@code tool} {@code to}. */
  private static String noticeNote(String notice, String tool, String from, String to) {
    return "`" + notice + "` names " + from + " in its first line, the version of " + tool + " it was checked against:"
        + " it must be checked against " + tool + " " + to + " and its first line changed to that version, or the"
        + " package build fails. `python FragPipe-GUI/scripts/notice-version.py " + tool + "` does both when the"
        + " release changes nothing the NOTICE covers; commit the result to this branch.";
  }

  /**
   * A tool's NOTICE, in FragPipe-GUI/licenses/, whose first line names the version it was checked against: when that is
   * another than the release, it is output as stale-notices and the description says to check it, naming the script
   * that does, after the note on the lists. When it names the release already, or no version, or the tool has none, it
   * is not output or noted.
   */
  @Test
  public void aToolsStaleNoticeIsOutputAndNoted() throws Exception {
    setUp();
    Path root = tmp.getRoot().toPath();
    Path notice = root.resolve(Licenses.TOOL_LICENSES + "/ptmprophet-rs/NOTICE");
    Files.createDirectories(notice.getParent());
    String note = noticeNote("FragPipe-GUI/licenses/ptmprophet-rs/NOTICE", "ptmprophet-rs", "0.1.0", "0.2.0");

    Files.writeString(notice, "PTMProphet-rs 0.1.0: third-party code in its program, ptmprophet-rs-0.1.0\n\nThe code\n",
        StandardCharsets.UTF_8);
    UpdateToolTask.Report report = updatePtmProphetRsTo020();
    assertTrue(report.warnings().toString(), report.warnings().contains(note));
    assertTrue(Files.readString(body), Files.readString(body).contains("\n- " + note + "\n"));
    assertTrue(Files.readString(body),
        Files.readString(body).contains("`python FragPipe-GUI/scripts/notice-version.py ptmprophet-rs`"));
    assertTrue(Files.readString(result), Files.readString(result).endsWith(
        "\nchanged=true\nstale-lists=\nstale-notices=FragPipe-GUI/licenses/ptmprophet-rs/NOTICE\n"));

    // with a stale list too: the note on the lists comes first
    Path list = notice.resolveSibling(Licenses.THIRD_PARTY_LIST);
    Files.writeString(list, Licenses.thirdPartyListHeader("ptmprophet-rs", "0.1.0") + "\n", StandardCharsets.UTF_8);
    report = updatePtmProphetRsTo020();
    List<String> warnings = report.warnings();
    assertTrue(warnings.toString(), warnings.indexOf(note) > 0
        && warnings.get(warnings.indexOf(note) - 1).contains("third-party-licenses.py ptmprophet-rs`"));
    assertTrue(Files.readString(result), Files.readString(result).endsWith(
        "\nstale-lists=FragPipe-GUI/licenses/ptmprophet-rs/THIRD-PARTY-LICENSES.txt"
        + "\nstale-notices=FragPipe-GUI/licenses/ptmprophet-rs/NOTICE\n"));
    Files.delete(list);

    Files.writeString(notice, "PTMProphet-rs 0.2.0: third-party code in its program\r\n", StandardCharsets.UTF_8);
    report = updatePtmProphetRsTo020();
    assertFalse(Files.readString(body), Files.readString(body).contains("notice-version.py"));
    assertFalse(report.warnings().toString(), report.warnings().toString().contains("NOTICE"));
    assertTrue(Files.readString(result), Files.readString(result).endsWith("\nstale-lists=\nstale-notices=\n"));

    // a first line that names no version is not checked
    Files.writeString(notice, "PTMProphet-rs: third-party code in its program 0.1.0\n", StandardCharsets.UTF_8);
    report = updatePtmProphetRsTo020();
    assertFalse(Files.readString(body), Files.readString(body).contains("notice-version.py"));
    assertTrue(Files.readString(result), Files.readString(result).endsWith("\nstale-lists=\nstale-notices=\n"));

    Files.delete(notice);
    report = updatePtmProphetRsTo020();
    assertFalse(Files.readString(body), Files.readString(body).contains("notice-version.py"));
    assertTrue(Files.readString(result), Files.readString(result).endsWith("\nstale-lists=\nstale-notices=\n"));
  }

  /**
   * A Java library of components.json has its NOTICE in lib/licenses/, as batmass-io has: a NOTICE there that names
   * another version is output and noted, named with that path. One in its folder of FragPipe-GUI/licenses/ is none of
   * the library's and is not.
   */
  @Test
  public void aLibrarysStaleNoticeInLibLicensesIsOutputAndNoted() throws Exception {
    setUp();
    Path root = tmp.getRoot().toPath();
    String stale = "batmass-io 1.38.2: code under the Apache License 2.0 in its jar, batmass-io-1.38.2.jar\n";
    Path toolsNotice = root.resolve(Licenses.TOOL_LICENSES + "/batmass-io/NOTICE");
    Files.createDirectories(toolsNotice.getParent());
    Files.writeString(toolsNotice, stale, StandardCharsets.UTF_8);

    UpdateToolTask.Report report = updateBatmassIoTo1383();
    assertEquals(List.of(), report.warnings());
    assertTrue(Files.readString(result), Files.readString(result).endsWith("\nstale-lists=\nstale-notices=\n"));

    Path notice = root.resolve(Licenses.LIBRARY_LICENSES + "/batmass-io/NOTICE");
    Files.createDirectories(notice.getParent());
    Files.writeString(notice, stale, StandardCharsets.UTF_8);
    report = updateBatmassIoTo1383();
    String note = noticeNote("lib/licenses/batmass-io/NOTICE", "batmass-io", "1.38.2", "1.38.3");

    assertEquals(List.of(note), report.warnings());
    assertTrue(Files.readString(body), Files.readString(body).contains(note));
    assertTrue(Files.readString(result), Files.readString(result).endsWith(
        "\nstale-lists=\nstale-notices=lib/licenses/batmass-io/NOTICE\n"));
  }

  /**
   * A run after one that could not check the NOTICE: the pull request's branch pins the release already, so nothing
   * changes, but its NOTICE, in its own checkout, is output and named while it names another version than the branch
   * pins.
   */
  @Test
  public void aBranchThatPinsTheReleaseHasItsStaleNoticeNamed() throws Exception {
    setUp();
    Path branch = components("branch.json", ToolBump.bump(ToolBumpTest.COMPONENTS, ToolBumpTest.built("ptmprophet-rs", "0.2.0"),
        ToolBumpTest.sums("ptmprophet-rs-0.2.0-windows.zip", ToolBumpTest.sha(1), "ptmprophet-rs-0.2.0-linux.zip",
            ToolBumpTest.sha(2))).text());
    Path tree = tmp.newFolder("branch").toPath();
    Path notice = tree.resolve(Licenses.TOOL_LICENSES + "/ptmprophet-rs/NOTICE");
    Files.createDirectories(notice.getParent());
    // develop's NOTICE names the release, and is not the one checked
    Path developsNotice = tmp.getRoot().toPath().resolve(Licenses.TOOL_LICENSES + "/ptmprophet-rs/NOTICE");
    Files.createDirectories(developsNotice.getParent());
    Files.writeString(developsNotice, "PTMProphet-rs 0.2.0: third-party code\n", StandardCharsets.UTF_8);
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      publishPtmProphetRs(github, "0.2.0", "linux/ptmprophet-rs", ELF);

      Files.writeString(notice, "PTMProphet-rs 0.1.0: third-party code\n", StandardCharsets.UTF_8);
      UpdateToolTask.Report report = update(github, branch, tree, "ptmprophet-rs-0.2.0");
      assertTrue(Files.readString(result), Files.readString(result).endsWith(
          "\nchanged=false\nstale-lists=\nstale-notices=FragPipe-GUI/licenses/ptmprophet-rs/NOTICE\n"));
      assertTrue(report.message(), report.message().endsWith(
          ", so nothing changes for ptmprophet-rs-0.2.0. FragPipe-GUI/licenses/ptmprophet-rs/NOTICE names another"
          + " version."));
      assertFalse(Files.exists(body));

      Path list = notice.resolveSibling(Licenses.THIRD_PARTY_LIST);
      Files.writeString(list, Licenses.thirdPartyListHeader("ptmprophet-rs", "0.1.0") + "\n", StandardCharsets.UTF_8);
      report = update(github, branch, tree, "ptmprophet-rs-0.2.0");
      assertTrue(report.message(), report.message().endsWith(" FragPipe-GUI/licenses/ptmprophet-rs/THIRD-PARTY-LICENSES.txt,"
          + " FragPipe-GUI/licenses/ptmprophet-rs/NOTICE name another version."));
      Files.delete(list);

      Files.writeString(notice, "PTMProphet-rs 0.2.0: third-party code\n", StandardCharsets.UTF_8);
      report = update(github, branch, tree, "ptmprophet-rs-0.2.0");
      assertTrue(Files.readString(result), Files.readString(result).endsWith(
          "\nchanged=false\nstale-lists=\nstale-notices=\n"));
      assertTrue(report.message(), report.message().endsWith(", so nothing changes for ptmprophet-rs-0.2.0."));
    }
  }

  /** A components.json that does not list the tool outputs neither stale-lists nor stale-notices. */
  @Test
  public void aToolNotListedOutputsNoStaleFiles() throws Exception {
    setUp();
    Path notice = tmp.getRoot().toPath().resolve(Licenses.TOOL_LICENSES + "/glyco-reporter/NOTICE");
    Files.createDirectories(notice.getParent());
    Files.writeString(notice, "GlycoReporter 0.2.2: third-party data in its jar\n", StandardCharsets.UTF_8);
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      publish(github, "glyco-reporter-0.2.3", buildInfo("glyco-reporter", "0.2.3"),
          "glyco-reporter-0.2.3.zip", ToolBumpTest.sha(1));

      UpdateToolTask.Report report = update(github, develop, "glyco-reporter-0.2.3");

      assertTrue(report.message(), report.message().endsWith(" does not list glyco-reporter, so nothing changes for"
          + " glyco-reporter-0.2.3."));
      assertEquals("tool=glyco-reporter\nversion=0.2.3\nrelease-url=" + RELEASES + "glyco-reporter-0.2.3\nchanged=false\n",
          Files.readString(result));
    }
  }

  @Test
  public void thePinnedVersionChangesNothingAndLeavesNoDescription() throws Exception {
    setUp();
    Files.createDirectories(body.getParent());
    Files.writeString(body, "an older run's description", StandardCharsets.UTF_8);
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      publish(github, "ptmprophet-rs-0.1.0", buildInfo("ptmprophet-rs", "0.1.0"),
          "ptmprophet-rs-0.1.0-windows.zip", ToolBumpTest.sha(1), "ptmprophet-rs-0.1.0-linux.zip", ToolBumpTest.sha(2));

      update(github, develop, "ptmprophet-rs-0.1.0");

      assertEquals(ToolBumpTest.COMPONENTS, Files.readString(develop));
      assertTrue(Files.readString(result).endsWith("changed=false\nstale-lists=\nstale-notices=\n"));
      assertFalse(Files.exists(body));
      assertEquals(List.of("build-info.json", "SHA256SUMS"), github.downloads());
    }
  }

  @Test
  public void aTagOtherThanItsBuildInfoFails() throws Exception {
    setUp();
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      publish(github, "ptmprophet-rs-0.2.0", buildInfo("ptmprophet-rs", "0.2.1"));

      ToolBump.BumpException e = assertThrows(ToolBump.BumpException.class, () -> update(github, develop, "ptmprophet-rs-0.2.0"));

      assertEquals("Release ptmprophet-rs-0.2.0's build-info.json is for ptmprophet-rs 0.2.1", e.getMessage());
      assertEquals(ToolBumpTest.COMPONENTS, Files.readString(develop));
    }
  }

  /** FragViz 0.4.5 dropped one of its two Linux programs, which only the Linux package then found. */
  @Test
  public void aReleaseWithoutAnExecPathsFileFailsAndChangesNothing() throws Exception {
    setUp();
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      publishPtmProphetRs(github, "0.2.0", "linux/ptmprophet-rs-cli", ELF);

      String message = updateFails(github, "ptmprophet-rs-0.2.0");

      assertEquals("Release ptmprophet-rs-0.2.0 does not hold the programs components.json lists under exec for ptmprophet-rs, "
          + "which the Linux package needs, so " + develop + " stays as it is:\n"
          + "  linux/ptmprophet-rs: no file in ptmprophet-rs-0.2.0-linux.zip\n"
          + "Fix the release in FragPipe-tools. If ptmprophet-rs renamed or dropped a program on purpose, change its exec in "
          + "components.json to the release's file names and run 'gradlew updateTool -Ptag=ptmprophet-rs-0.2.0', which sets "
          + "the rest and checks again; then commit the result to develop, or push it to bump/ptmprophet-rs with a pull "
          + "request.", message);
      assertEquals(List.of(), leftInTemp());
    }
  }

  @Test
  public void anExecPathThatIsNoProgramFails() throws Exception {
    setUp();
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      publishPtmProphetRs(github, "0.2.0", "linux/ptmprophet-rs", "version https://git-lfs.github.com/spec/v1\n");

      String message = updateFails(github, "ptmprophet-rs-0.2.0");

      assertTrue(message, message.contains(
          "\n  linux/ptmprophet-rs: neither an ELF file nor a #! script in ptmprophet-rs-0.2.0-linux.zip\n"));
    }
  }

  @Test
  public void anExecPathThatIsAFolderFails() throws Exception {
    setUp();
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      publishPtmProphetRs(github, "0.2.0", "linux/ptmprophet-rs/", "", "linux/ptmprophet-rs/run", ELF);

      String message = updateFails(github, "ptmprophet-rs-0.2.0");

      assertTrue(message, message.contains("\n  linux/ptmprophet-rs: no file in ptmprophet-rs-0.2.0-linux.zip\n"));
    }
  }

  @Test
  public void aScriptIsAProgramAndAnExecPathMatchesItsNormalizedEntry() throws Exception {
    setUp();
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      publishPtmProphetRs(github, "0.2.0", "./linux/../linux/ptmprophet-rs", SCRIPT);

      update(github, develop, "ptmprophet-rs-0.2.0");

      assertEquals("0.2.0", ToolBumpTest.entry(Files.readString(develop), "ptmprophet-rs").get("version").getAsString());
    }
  }

  /** philosopher-v5.1.3-RC16 becomes philosopher-v5.1.3-RC17, and the release must hold the new name. */
  @Test
  public void anExecPathThatCarriesTheVersionIsCheckedUnderItsNewName() throws Exception {
    setUp();
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      publishZips(github, "philosopher-5.1.3-RC17", buildInfo("philosopher", "5.1.3-RC17"),
          "philosopher-5.1.3-RC17-windows.zip", FakeGitHub.zip("philosopher-v5.1.3-RC17.exe", "MZ"),
          "philosopher-5.1.3-RC17-linux.zip", FakeGitHub.zip("philosopher-v5.1.3-RC16", ELF));
      publishZips(github, "philosopher-5.1.3-RC18", buildInfo("philosopher", "5.1.3-RC18"),
          "philosopher-5.1.3-RC18-windows.zip", FakeGitHub.zip("philosopher-v5.1.3-RC18.exe", "MZ"),
          "philosopher-5.1.3-RC18-linux.zip", FakeGitHub.zip("philosopher-v5.1.3-RC18", ELF));

      String message = updateFails(github, "philosopher-5.1.3-RC17");
      assertTrue(message, message.contains(
          "\n  philosopher-v5.1.3-RC17: no file in philosopher-5.1.3-RC17-linux.zip\n"));

      update(github, develop, "philosopher-5.1.3-RC18");
      assertEquals("[\"philosopher-v5.1.3-RC18\"]",
          ToolBumpTest.entry(Files.readString(develop), "philosopher").get("exec").toString());
    }
  }

  /** Each edition unpacks its own Linux zip, so each must hold the exec paths. */
  @Test
  public void eachEditionsLinuxZipIsChecked() throws Exception {
    setUp();
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      publishZips(github, "msfragger-4.5-rc20", buildInfo("msfragger", "4.5-rc20"),
          "msfragger-4.5-rc20-windows.zip", FakeGitHub.zip("MSFragger.jar", "PK"),
          "msfragger-4.5-rc20-linux.zip", FakeGitHub.zip("ext/thermo/BatmassIoThermoServer", ELF),
          "msfragger-commercial-4.5-rc20-windows.zip", FakeGitHub.zip("MSFragger.jar", "PK"),
          "msfragger-commercial-4.5-rc20-linux.zip", FakeGitHub.zip("ext/thermo/BatmassIoThermoServer.exe", "MZ"));

      String message = updateFails(github, "msfragger-4.5-rc20");

      assertTrue(message, message.contains(":\n"
          + "  ext/thermo/BatmassIoThermoServer: no file in msfragger-commercial-4.5-rc20-linux.zip\n"
          + "Fix the release in FragPipe-tools."));
      assertEquals(List.of("build-info.json", "SHA256SUMS", "msfragger-4.5-rc20-linux.zip",
          "msfragger-commercial-4.5-rc20-linux.zip"), github.downloads());
    }
  }

  /**
   * DIA-NN names its program after its own version, which ToolBump cannot follow: the failure's advice is to change
   * exec to the release's name and update again, which then sets the release.
   */
  @Test
  public void aRenamedProgramIsSetOnceExecNamesIt() throws Exception {
    setUp();
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      publishZips(github, "diann-2.0", "{\"tool\": \"diann\", \"version\": \"2.0\"}",
          "diann-2.0-windows.zip", FakeGitHub.zip("windows/DiaNN.exe", "MZ"),
          "diann-2.0-linux.zip", FakeGitHub.zip("linux/diann-2.0", ELF));

      String message = updateFails(github, "diann-2.0");
      assertTrue(message, message.contains("\n  linux/diann-1.8.1.8: no file in diann-2.0-linux.zip\n"));

      Files.writeString(develop, ToolBumpTest.COMPONENTS.replace("linux/diann-1.8.1.8", "linux/diann-2.0"),
          StandardCharsets.UTF_8);
      update(github, develop, "diann-2.0");

      assertEquals("2.0", ToolBumpTest.entry(Files.readString(develop), "diann").get("version").getAsString());
      assertEquals("[\"linux/diann-2.0\"]",
          ToolBumpTest.entry(Files.readString(develop), "diann").get("exec").toString());
    }
  }

  @Test
  public void aToolWithoutExecPathsDownloadsNoZip() throws Exception {
    setUp();
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      publishZips(github, "ionquant-1.12.7", buildInfo("ionquant", "1.12.7"),
          "ionquant-1.12.7.zip", FakeGitHub.zip("IonQuant.jar", "PK"),
          "ionquant-commercial-1.12.7.zip", FakeGitHub.zip("IonQuant.jar", "PK"));

      update(github, develop, "ionquant-1.12.7");

      assertEquals("1.12.7", ToolBumpTest.entry(Files.readString(develop), "ionquant").get("version").getAsString());
      assertEquals(List.of("build-info.json", "SHA256SUMS"), github.downloads());
    }
  }

  /**
   * A release with the academic zips only, of a tool whose commercial edition FragPipe-tools does not build yet: it is
   * set, the commercial assets keep the placeholder under the new names (ToolBump), and only the academic Linux zips,
   * the ones released, are checked for the exec paths.
   */
  @Test
  public void anEditionNotReleasedYetIsSetAsItIsAndNotChecked() throws Exception {
    setUp();
    develop = components("develop.json", ToolBumpTest.FRAGCAST);
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      publishZips(github, "fragcast-0.2.1", buildInfo("fragcast", "0.2.1"),
          "fragcast-0.2.1.zip", FakeGitHub.zip("pretrained_models/rt.safetensors", "weights"),
          "fragcast-0.2.1-windows.zip", FakeGitHub.zip("windows/fragcast.exe", "MZ"),
          "fragcast-0.2.1-linux.zip", FakeGitHub.zip("linux/fragcast", ELF));

      UpdateToolTask.Report report = update(github, develop, "fragcast-0.2.1");

      String text = Files.readString(develop);
      assertEquals("0.2.1", ToolBumpTest.entry(text, "fragcast").get("version").getAsString());
      assertTrue(text, text.contains("\"name\": \"fragcast-commercial-0.2.1-linux.zip\", \"sha256\": \"<sha256>\""));
      assertTrue(report.warnings().toString(), report.warnings().stream()
          .anyMatch(w -> w.startsWith("The release has no `fragcast-commercial-0.2.1.zip`")));
      assertEquals(List.of("build-info.json", "SHA256SUMS", "fragcast-0.2.1.zip", "fragcast-0.2.1-linux.zip"),
          github.downloads());
    }
  }

  @Test
  public void aZipOtherThanItsSha256SumsFails() throws Exception {
    setUp();
    try (FakeGitHub github = new FakeGitHub(TOKEN)) {
      String sha = github.release("ptmprophet-rs-0.2.0", "ptmprophet-rs-0.2.0-linux.zip", FakeGitHub.zip("linux/ptmprophet-rs", ELF));
      publish(github, "ptmprophet-rs-0.2.0", buildInfo("ptmprophet-rs", "0.2.0"),
          "ptmprophet-rs-0.2.0-windows.zip", ToolBumpTest.sha(1), "ptmprophet-rs-0.2.0-linux.zip", ToolBumpTest.sha(2));

      String message = updateFails(github, "ptmprophet-rs-0.2.0");

      assertEquals("Release ptmprophet-rs-0.2.0's ptmprophet-rs-0.2.0-linux.zip has sha256 " + sha + ", but its SHA256SUMS says "
          + ToolBumpTest.sha(2), message);
      assertEquals(List.of(), leftInTemp());
    }
  }
}
