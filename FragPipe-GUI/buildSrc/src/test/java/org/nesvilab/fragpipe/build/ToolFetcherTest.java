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
import static org.junit.Assume.assumeTrue;
import static org.nesvilab.fragpipe.build.FakeGitHub.zip;

import java.io.IOException;
import java.io.RandomAccessFile;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.FileTime;
import java.nio.file.attribute.PosixFilePermission;
import java.nio.file.attribute.PosixFilePermissions;
import java.util.List;
import java.util.Set;
import org.junit.After;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;

/**
 * fetchTools downloads each pinned asset from its FragPipe-tools release, checks its sha256, keeps it
 * in .tools-cache/, and unpacks it into the component's folder. The store is a fake GitHub API on
 * localhost that follows GitHub's rules for private release assets.
 */
public class ToolFetcherTest {

  private static final String TOKEN = "ghs_fake-packager-token";

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private FakeGitHub github;
  private Path repo;
  private Path cache;

  @Before
  public void setUp() throws IOException {
    github = new FakeGitHub(TOKEN);
    repo = tmp.newFolder("repo").toPath();
    cache = repo.resolve(".tools-cache");
  }

  @After
  public void tearDown() {
    github.close();
  }

  private ToolFetcher fetcher() {
    return new ToolFetcher(github.apiUrl(), () -> TOKEN, cache);
  }

  private static String manifest(String... components) {
    return "{\"schema\": 1, \"store\": \"https://github.com/" + FakeGitHub.REPO + "\", \"components\": ["
        + String.join(",", components) + "]}";
  }

  /** An entry with one "any" asset named like FragPipe-tools releases name them. */
  private static String anyEntry(String name, String category, String version, String sha256) {
    return "{\"name\": \"" + name + "\", \"category\": \"" + category + "\", \"version\": \"" + version + "\","
        + " \"license\": \"Apache-2.0\", \"assets\": {\"any\": {\"name\": \"" + name + "-" + version + ".zip\","
        + " \"sha256\": \"" + sha256 + "\"}}}";
  }

  private static Components.Resolved windows(String manifest) {
    return Components.parse(manifest).resolve(Platform.WINDOWS, Edition.ACADEMIC);
  }

  @Test
  public void toolIsDownloadedFromItsReleaseAndUnpackedIntoItsFolder() throws IOException {
    String sha256 = github.release("msbooster-1.7.1", "msbooster-1.7.1.zip", zip("MSBooster-1.7.1.jar", "msbooster jar"));

    fetcher().fetch(windows(manifest(anyEntry("msbooster", "supporting", "1.7.1", sha256))), repo);

    assertEquals("msbooster jar", Files.readString(repo.resolve("tools/supporting/msbooster/MSBooster-1.7.1.jar")));
  }

  /**
   * Bumping a tool means pasting the new sha256 into components.json, so the error prints the value of
   * every asset that is wrong or has none, and nothing is unpacked from a set that failed.
   */
  @Test
  public void wrongOrMissingSha256FailsWithTheActualValues() {
    String msbooster = github.release("msbooster-1.7.1", "msbooster-1.7.1.zip", zip("MSBooster-1.7.1.jar", "msbooster jar"));
    String crystalc = github.release("crystal-c-1.5.11", "crystal-c-1.5.11.zip", zip("original-crystalc-1.5.11.jar", "jar"));
    String wrong = "0".repeat(64);
    String noSha256 = "{\"name\": \"crystal-c\", \"category\": \"supporting\", \"version\": \"1.5.11\","
        + " \"license\": \"Apache-2.0\", \"assets\": {\"any\": {\"name\": \"crystal-c-1.5.11.zip\"}}}";
    Components.Resolved resolved = windows(manifest(anyEntry("msbooster", "supporting", "1.7.1", wrong), noSha256));

    ToolFetchException e = assertThrows(ToolFetchException.class, () -> fetcher().fetch(resolved, repo));

    assertEquals("components.json does not match the downloaded assets:\n"
        + "  msbooster-1.7.1.zip (msbooster 1.7.1): sha256 is " + msbooster + ", components.json has " + wrong + "\n"
        + "  crystal-c-1.5.11.zip (crystal-c 1.5.11): sha256 is " + crystalc + ", components.json has none", e.getMessage());
    assertFalse(Files.exists(repo.resolve("tools")));
  }

  /** A new entry copied from the spec carries the placeholder; it is a wrong value like any other. */
  @Test
  public void placeholderSha256FailsWithTheActualValue() {
    String sha256 = github.release("msbooster-1.7.1", "msbooster-1.7.1.zip", zip("MSBooster-1.7.1.jar", "msbooster jar"));

    ToolFetchException e = assertThrows(ToolFetchException.class,
        () -> fetcher().fetch(windows(manifest(anyEntry("msbooster", "supporting", "1.7.1", "<sha256>"))), repo));

    assertEquals("components.json does not match the downloaded assets:\n"
        + "  msbooster-1.7.1.zip (msbooster 1.7.1): sha256 is " + sha256 + ", components.json has <sha256>", e.getMessage());
  }

  /** PowerShell's Get-FileHash prints upper case; the same pin must work on Windows and on Linux. */
  @Test
  public void sha256PastedInUpperCaseMatches() throws IOException {
    String sha256 = github.release("msbooster-1.7.1", "msbooster-1.7.1.zip", zip("MSBooster-1.7.1.jar", "msbooster jar"));
    Components.Resolved resolved = windows(manifest(anyEntry("msbooster", "supporting", "1.7.1", sha256.toUpperCase())));

    fetcher().fetch(resolved, repo);
    fetcher().fetch(resolved, repo);

    assertEquals(List.of("msbooster-1.7.1.zip"), github.downloads());
    assertTrue(Files.isRegularFile(repo.resolve("tools/supporting/msbooster/MSBooster-1.7.1.jar")));
  }

  /** A package built offline, or in CI from a restored cache, needs neither GitHub nor a token. */
  @Test
  public void cachedAssetIsNotDownloadedAgainAndNeedsNoToken() throws IOException {
    String sha256 = github.release("msbooster-1.7.1", "msbooster-1.7.1.zip", zip("MSBooster-1.7.1.jar", "msbooster jar"));
    Components.Resolved resolved = windows(manifest(anyEntry("msbooster", "supporting", "1.7.1", sha256)));
    fetcher().fetch(resolved, repo);
    Files.delete(repo.resolve("tools/supporting/msbooster/MSBooster-1.7.1.jar"));

    new ToolFetcher(github.apiUrl(), () -> {
      throw new AssertionError("asked for a token");
    }, cache).fetch(resolved, repo);

    assertEquals(List.of("msbooster-1.7.1.zip"), github.downloads());
    assertTrue(Files.isRegularFile(cache.resolve(sha256)));
    assertEquals("msbooster jar", Files.readString(repo.resolve("tools/supporting/msbooster/MSBooster-1.7.1.jar")));
  }

  /** A private repository answers "Not Found" also to a token that cannot read it. */
  @Test
  public void releaseNotInTheStoreFailsNamingTagAndRepository() {
    Components.Resolved resolved = windows(manifest(anyEntry("msbooster", "supporting", "1.7.2", "0".repeat(64))));

    ToolFetchException e = assertThrows(ToolFetchException.class, () -> fetcher().fetch(resolved, repo));

    assertEquals("Release msbooster-1.7.2 is not in " + FakeGitHub.REPO + ", or the token cannot read it (HTTP 404)",
        e.getMessage());
  }

  @Test
  public void assetNotInTheReleaseFailsListingWhatTheReleaseHas() {
    github.release("ptmprophet-rs-0.1.0", "ptmprophet-rs-0.1.0-linux.zip", zip("linux/ptmprophet-rs", "elf"));
    String windowsOnly = "{\"name\": \"ptmprophet-rs\", \"category\": \"supporting\", \"version\": \"0.1.0\", \"license\": \"MIT\","
        + " \"assets\": {\"windows\": {\"name\": \"ptmprophet-rs-0.1.0-windows.zip\", \"sha256\": \"" + "0".repeat(64) + "\"}}}";

    ToolFetchException e = assertThrows(ToolFetchException.class, () -> fetcher().fetch(windows(manifest(windowsOnly)), repo));

    assertEquals("Release ptmprophet-rs-0.1.0 in " + FakeGitHub.REPO + " has no asset ptmprophet-rs-0.1.0-windows.zip;"
        + " it has ptmprophet-rs-0.1.0-linux.zip", e.getMessage());
  }

  /** FragDIA with a pinned academic Windows zip, and a commercial one whose sha256 is {@code commercialSha256}. */
  private static String fragdia(String academicSha256, String commercialSha256) {
    return "{\"name\": \"fragdia\", \"category\": \"engines\", \"version\": \"0.2.0\","
        + " \"license\": \"LicenseRef-FragDIA-Academic\", \"editions\": {"
        + " \"academic\": {\"assets\": {\"windows\": {\"name\": \"fragdia-0.2.0-windows.zip\", \"sha256\": \""
        + academicSha256 + "\"}}},"
        + " \"commercial\": {\"license\": \"LicenseRef-FragDIA-Commercial\", \"assets\": {\"windows\": {\"name\":"
        + " \"fragdia-commercial-0.2.0-windows.zip\", \"sha256\": \"" + commercialSha256 + "\"}}}}}";
  }

  private ToolFetcher skippingUnreleased() {
    return new ToolFetcher(github.apiUrl(), () -> TOKEN, cache, true);
  }

  /**
   * An edition FragPipe-tools does not build yet, such as a new commercial build, is listed with the placeholder
   * sha256 and is in no release. A fetch fails on it, as a package would lack the tool, unless it skips assets not
   * released yet, as Verify components does: it then fetches the rest and names what it skipped.
   */
  @Test
  public void anAssetNotReleasedYetIsSkippedOnlyWhenAskedTo() throws IOException {
    String academic = github.release("fragdia-0.2.0", "fragdia-0.2.0-windows.zip", zip("windows/fragdia.exe", "MZ"));
    String msbooster = github.release("msbooster-1.7.1", "msbooster-1.7.1.zip", zip("MSBooster-1.7.1.jar", "msbooster jar"));
    Components.Resolved commercial = Components.parse(manifest(fragdia(academic, "<sha256>"),
        anyEntry("msbooster", "supporting", "1.7.1", msbooster))).resolve(Platform.WINDOWS, Edition.COMMERCIAL);

    ToolFetchException e = assertThrows(ToolFetchException.class, () -> fetcher().fetch(commercial, repo));
    assertEquals("Release fragdia-0.2.0 in " + FakeGitHub.REPO + " has no asset fragdia-commercial-0.2.0-windows.zip;"
        + " it has fragdia-0.2.0-windows.zip", e.getMessage());

    ToolFetcher fetcher = skippingUnreleased();
    fetcher.fetch(commercial, repo);
    assertEquals(List.of("fragdia-commercial-0.2.0-windows.zip (fragdia 0.2.0)"), fetcher.unreleased());
    assertEquals("msbooster jar", Files.readString(repo.resolve("tools/supporting/msbooster/MSBooster-1.7.1.jar")));
    assertFalse(Files.exists(repo.resolve("tools/engines/fragdia")));
  }

  /** Only an asset with no sha256 pinned can be not released yet: a pinned one missing from its release fails. */
  @Test
  public void aPinnedAssetMissingFromItsReleaseFailsAlsoWhenSkippingUnreleased() {
    String academic = github.release("fragdia-0.2.0", "fragdia-0.2.0-windows.zip", zip("windows/fragdia.exe", "MZ"));
    Components.Resolved commercial = Components.parse(manifest(fragdia(academic, "0".repeat(64))))
        .resolve(Platform.WINDOWS, Edition.COMMERCIAL);

    ToolFetchException e = assertThrows(ToolFetchException.class, () -> skippingUnreleased().fetch(commercial, repo));

    assertTrue(e.getMessage(), e.getMessage().contains("has no asset fragdia-commercial-0.2.0-windows.zip"));
  }

  /** Once released, the asset is fetched, and its placeholder fails with the value to pin. */
  @Test
  public void aReleasedAssetWithThePlaceholderFailsWithTheActualValueAlsoWhenSkippingUnreleased() {
    String academic = github.release("fragdia-0.2.0", "fragdia-0.2.0-windows.zip", zip("windows/fragdia.exe", "MZ"));
    String released = github.release("fragdia-0.2.0", "fragdia-commercial-0.2.0-windows.zip",
        zip("windows/fragdia.exe", "MZ commercial"));
    Components.Resolved commercial = Components.parse(manifest(fragdia(academic, "<sha256>")))
        .resolve(Platform.WINDOWS, Edition.COMMERCIAL);
    ToolFetcher fetcher = skippingUnreleased();

    ToolFetchException e = assertThrows(ToolFetchException.class, () -> fetcher.fetch(commercial, repo));

    assertEquals("components.json does not match the downloaded assets:\n  fragdia-commercial-0.2.0-windows.zip"
        + " (fragdia 0.2.0): sha256 is " + released + ", components.json has <sha256>", e.getMessage());
    assertEquals(List.of(), fetcher.unreleased());
  }

  /** A redirect that names no target is the server's fault, reported like any other failed request. */
  @Test
  public void redirectWithoutLocationFailsNamingTheRequest() {
    String sha256 = github.release("msbooster-1.7.1", "msbooster-1.7.1.zip", zip("MSBooster-1.7.1.jar", "msbooster jar"));
    github.redirectWithoutLocation();

    ToolFetchException e = assertThrows(ToolFetchException.class,
        () -> fetcher().fetch(windows(manifest(anyEntry("msbooster", "supporting", "1.7.1", sha256))), repo));

    assertTrue(e.getMessage(), e.getMessage().matches(
        "GET http://127\\.0\\.0\\.1:\\d+/repos/" + FakeGitHub.REPO + "/releases/assets/\\d+ returned HTTP 302 without a Location header"));
  }

  private Path committed(String path) throws IOException {
    Path file = repo.resolve(path);
    Files.createDirectories(file.getParent());
    Files.writeString(file, "committed");
    return file;
  }

  /**
   * A fetched tool's folder becomes exactly its release, so the jar of an older version left there goes
   * (the GUI would otherwise find two versions); the other folders in tools/ stay as they are.
   */
  @Test
  public void fetchedToolReplacesItsFolderAndLeavesOtherToolsAlone() throws IOException {
    Path oldJar = committed("tools/supporting/msbooster/MSBooster-1.7.0.jar");
    Path otherTool = committed("tools/supporting/crystal-c/original-crystalc-1.5.11.jar");
    String sha256 = github.release("msbooster-1.7.1", "msbooster-1.7.1.zip", zip("MSBooster-1.7.1.jar", "msbooster jar"));

    fetcher().fetch(windows(manifest(anyEntry("msbooster", "supporting", "1.7.1", sha256))), repo);

    assertFalse(Files.exists(oldJar));
    assertTrue(Files.isRegularFile(repo.resolve("tools/supporting/msbooster/MSBooster-1.7.1.jar")));
    assertEquals("committed", Files.readString(otherTool));
  }

  /**
   * makeReleaseBoth builds the Linux zip and the Windows installer in one run, so each package fetches
   * its own platform's assets into its own folder, from one cache, and the repository's tools/ stays
   * as it is.
   */
  @Test
  public void eachPackageFetchesItsPlatformsAssetsIntoItsOwnFolder() throws IOException {
    String win = github.release("ptmprophet-rs-0.1.0", "ptmprophet-rs-0.1.0-windows.zip", zip("windows/ptmprophet-rs.exe", "w", "LICENSE", "l"));
    String linux = github.release("ptmprophet-rs-0.1.0", "ptmprophet-rs-0.1.0-linux.zip", zip("linux/ptmprophet-rs", "x", "LICENSE", "l"));
    Path committedPtmProphetRs = committed("tools/supporting/ptmprophet-rs/linux/ptmprophet-rs");
    Components components = Components.parse(manifest("{\"name\": \"ptmprophet-rs\", \"category\": \"supporting\","
        + " \"version\": \"0.1.0\", \"license\": \"MIT\", \"assets\": {"
        + " \"windows\": {\"name\": \"ptmprophet-rs-0.1.0-windows.zip\", \"sha256\": \"" + win + "\"},"
        + " \"linux\": {\"name\": \"ptmprophet-rs-0.1.0-linux.zip\", \"sha256\": \"" + linux + "\"}}}"));
    Path windowsPackage = tmp.newFolder("fetched", "windows").toPath();
    Path linuxPackage = tmp.newFolder("fetched", "linux").toPath();

    fetcher().fetch(components.resolve(Platform.WINDOWS, Edition.ACADEMIC), windowsPackage);
    fetcher().fetch(components.resolve(Platform.LINUX, Edition.ACADEMIC), linuxPackage);

    assertEquals(List.of("LICENSE", "windows/ptmprophet-rs.exe"), files(windowsPackage.resolve("tools/supporting/ptmprophet-rs")));
    assertEquals(List.of("LICENSE", "linux/ptmprophet-rs"), files(linuxPackage.resolve("tools/supporting/ptmprophet-rs")));
    assertEquals("committed", Files.readString(committedPtmProphetRs));
  }

  /**
   * A tool built by others (Percolator, SAINTexpress, Skyline) is fetched like the others, into
   * tools/third-party/&lt;name&gt;, and nothing goes to a third-party/ beside tools/. On Linux and macOS its exec paths
   * get the execute bit.
   */
  @Test
  public void thirdPartyToolIsFetchedIntoToolsThirdParty() throws IOException {
    String win = github.release("sometool-2.0", "sometool-2.0-windows.zip",
        zip("SomeTool-2.0.exe", "w", "license.txt", "l"));
    String linux = github.release("sometool-2.0", "sometool-2.0-linux.zip",
        zip("SomeTool-2.0", "x", "license.txt", "l"));
    Components components = Components.parse(manifest("{\"name\": \"sometool\", \"category\": \"third-party\","
        + " \"version\": \"2.0\", \"license\": \"MIT\", \"assets\": {"
        + " \"windows\": {\"name\": \"sometool-2.0-windows.zip\", \"sha256\": \"" + win + "\"},"
        + " \"linux\": {\"name\": \"sometool-2.0-linux.zip\", \"sha256\": \"" + linux + "\"}},"
        + " \"exec\": [\"SomeTool-2.0\"]}"));
    Path windowsPackage = tmp.newFolder("fetched", "windows").toPath();
    Path linuxPackage = tmp.newFolder("fetched", "linux").toPath();

    fetcher().fetch(components.resolve(Platform.WINDOWS, Edition.ACADEMIC), windowsPackage);
    fetcher().fetch(components.resolve(Platform.LINUX, Edition.ACADEMIC), linuxPackage);

    Path windowsFolder = windowsPackage.resolve("tools/third-party/sometool");
    Path linuxFolder = linuxPackage.resolve("tools/third-party/sometool");
    assertEquals(List.of("SomeTool-2.0.exe", "license.txt"), files(windowsFolder));
    assertEquals(List.of("SomeTool-2.0", "license.txt"), files(linuxFolder));
    assertEquals(List.of("tools"), names(windowsPackage));
    assertEquals(List.of("tools"), names(linuxPackage));
    if (linuxPackage.getFileSystem().supportedFileAttributeViews().contains("posix")) {
      assertTrue(Files.getPosixFilePermissions(linuxFolder.resolve("SomeTool-2.0"))
          .contains(PosixFilePermission.OWNER_EXECUTE));
    }
  }

  /** Every file under {@code dir}, relative to it, with / between names, sorted; LicensesTest lists with it too. */
  static List<String> files(Path dir) throws IOException {
    try (var paths = Files.walk(dir)) {
      return paths.filter(Files::isRegularFile).map(p -> dir.relativize(p).toString().replace('\\', '/')).sorted()
          .toList();
    }
  }

  private static String destEntry(String name, String dest, String version, String sha256) {
    return "{\"name\": \"" + name + "\", \"category\": \"supporting\", \"dest\": \"" + dest + "\", \"version\": \""
        + version + "\", \"license\": \"MIT\", \"assets\": {\"any\": {\"name\": \"" + name + "-" + version + ".zip\","
        + " \"sha256\": \"" + sha256 + "\"}}}";
  }

  /**
   * grppr is its own release but ships in Crystal-C's folder, and the FragNovo models are their own
   * release inside FragNovo's folder. Replacing one folder keeps every component that lands in it.
   */
  @Test
  public void componentsSharingOrNestedInAFolderAllEndUpInIt() throws IOException {
    String crystalc = github.release("crystal-c-1.5.11", "crystal-c-1.5.11.zip", zip("original-crystalc-1.5.11.jar", "c"));
    String grppr = github.release("grppr-0.3.23", "grppr-0.3.23.zip", zip("grppr-0.3.23.jar", "g"));
    String models = github.release("fragnovo-models-2026-10-01", "fragnovo-models-2026-10-01.zip", zip("m1/theta.bin", "t"));
    String fragnovo = github.release("fragnovo-2.0.0", "fragnovo-2.0.0.zip", zip("windows/fragnovo.exe", "f"));
    String manifest = manifest(
        destEntry("fragnovo-models", "tools/engines/fragnovo/models", "2026-10-01", models),
        destEntry("fragnovo", "tools/engines/fragnovo", "2.0.0", fragnovo),
        anyEntry("crystal-c", "supporting", "1.5.11", crystalc),
        destEntry("grppr", "tools/supporting/crystal-c", "0.3.23", grppr));

    fetcher().fetch(windows(manifest), repo);

    for (String file : List.of("tools/engines/fragnovo/models/m1/theta.bin", "tools/engines/fragnovo/windows/fragnovo.exe",
        "tools/supporting/crystal-c/original-crystalc-1.5.11.jar", "tools/supporting/crystal-c/grppr-0.3.23.jar")) {
      assertTrue(file, Files.isRegularFile(repo.resolve(file)));
    }
  }

  /**
   * A package carries a tool's license texts only where its zips unpack them, so components that share a folder and
   * would put different texts at one path fail the fetch, naming the path and both zips, before anything is unpacked.
   * Names that differ only in case are one path, as they are on Windows.
   */
  @Test
  public void differentLicenseTextsOfComponentsSharingAFolderFailTheFetch() throws IOException {
    String crystalc = github.release("crystal-c-1.5.11", "crystal-c-1.5.11.zip",
        zip("original-crystalc-1.5.11.jar", "c", "LICENSE", "crystal-c license"));
    String grppr = github.release("grppr-0.3.23", "grppr-0.3.23.zip",
        zip("grppr-0.3.23.jar", "g", "license", "grppr license"));
    String manifest = manifest(anyEntry("crystal-c", "supporting", "1.5.11", crystalc),
        destEntry("grppr", "tools/supporting/crystal-c", "0.3.23", grppr));

    ToolFetchException e = assertThrows(ToolFetchException.class, () -> fetcher().fetch(windows(manifest), repo));

    assertEquals("These zips would unpack different license texts to one path, so one would replace the other's; give"
        + " each text a name of its own in its zip:\n"
        + "  tools/supporting/crystal-c/LICENSE: crystal-c-1.5.11.zip (crystal-c 1.5.11),"
        + " grppr-0.3.23.zip (grppr 0.3.23)",
        e.getMessage());
    assertFalse(Files.exists(repo.resolve("tools")));
  }

  /**
   * The any zip and the platform zip of one component unpack into its folder too: different texts at one path fail,
   * also in a folder named like a license at their root, which holds license texts as well.
   */
  @Test
  public void differentLicenseTextsOfOneComponentsZipsFailTheFetch() throws IOException {
    String any = github.release("fragcast-1.0", "fragcast-1.0.zip",
        zip("fragcast.jar", "j", "licenses/onnx/LICENSE", "a"));
    String win = github.release("fragcast-1.0", "fragcast-1.0-windows.zip",
        zip("windows/fragcast.exe", "w", "licenses/onnx/LICENSE", "b"));
    String manifest = manifest("{\"name\": \"fragcast\", \"category\": \"engines\", \"version\": \"1.0\","
        + " \"license\": \"MIT\","
        + " \"assets\": {\"any\": {\"name\": \"fragcast-1.0.zip\", \"sha256\": \"" + any + "\"},"
        + " \"windows\": {\"name\": \"fragcast-1.0-windows.zip\", \"sha256\": \"" + win + "\"}}}");

    ToolFetchException e = assertThrows(ToolFetchException.class, () -> fetcher().fetch(windows(manifest), repo));

    assertTrue(e.getMessage(), e.getMessage().endsWith(":\n  tools/engines/fragcast/licenses/onnx/LICENSE:"
        + " fragcast-1.0-windows.zip (fragcast 1.0), fragcast-1.0.zip (fragcast 1.0)"));
  }

  /**
   * The same text from two zips loses nothing, and a nested component's folder is another path: FragNovo's client
   * and its models carry their own LICENSE, and all come.
   */
  @Test
  public void sameLicenseTextTwiceOrInANestedFolderIsNoClash() throws IOException {
    String fragnovo = github.release("fragnovo-2.0.0", "fragnovo-2.0.0.zip",
        zip("windows/fragnovo.exe", "f", "LICENSE", "nesvilab"));
    String client = github.release("fragnovo-client-2.0.0", "fragnovo-client-2.0.0.zip",
        zip("client/fragnovo_client.py", "c", "LICENSE", "nesvilab"));
    String models = github.release("fragnovo-models-2026-10-01", "fragnovo-models-2026-10-01.zip",
        zip("m1/theta.bin", "t", "LICENSE", "models license"));
    String manifest = manifest(destEntry("fragnovo", "tools/engines/fragnovo", "2.0.0", fragnovo),
        destEntry("fragnovo-client", "tools/engines/fragnovo", "2.0.0", client),
        destEntry("fragnovo-models", "tools/engines/fragnovo/models", "2026-10-01", models));

    fetcher().fetch(windows(manifest), repo);

    assertEquals("nesvilab", Files.readString(repo.resolve("tools/engines/fragnovo/LICENSE")));
    assertEquals("models license", Files.readString(repo.resolve("tools/engines/fragnovo/models/LICENSE")));
  }

  /**
   * The libraries all unpack into tools/lib, which no package ships: lib/THIRD-PARTY-LICENSES.txt gives each one's
   * license texts from its zip, so different texts of one name there lose nothing and the fetch goes on.
   */
  @Test
  public void librariesLicenseTextsOfOneNameAreNoClash() throws IOException {
    String batmass = github.release("batmass-io-1.38.0", "batmass-io-1.38.0.zip",
        zip("batmass-io-1.38.0.jar", "b", "LICENSE", "batmass-io license"));
    String other = github.release("other-lib-1.0", "other-lib-1.0.zip",
        zip("other-lib-1.0.jar", "o", "LICENSE", "other"));

    fetcher().fetch(windows(manifest(anyEntry("batmass-io", "library", "1.38.0", batmass),
        anyEntry("other-lib", "library", "1.0", other))), repo);

    assertTrue(Files.isRegularFile(repo.resolve("tools/lib/batmass-io-1.38.0.jar")));
    assertTrue(Files.isRegularFile(repo.resolve("tools/lib/other-lib-1.0.jar")));
  }

  /**
   * compileJava needs only batmass-io. Fetching it downloads nothing else and leaves the other tools'
   * folders alone, but its folder, tools/lib, is emptied, so every library in it comes back.
   */
  @Test
  public void fetchingOneComponentTouchesOnlyItsFolder() throws IOException {
    String batmass = github.release("batmass-io-1.38.0", "batmass-io-1.38.0.zip", zip("batmass-io-1.38.0.jar", "b"));
    String other = github.release("other-lib-1.0", "other-lib-1.0.zip", zip("other-lib-1.0.jar", "o"));
    String msbooster = github.release("msbooster-1.7.1", "msbooster-1.7.1.zip", zip("MSBooster-1.7.1.jar", "m"));
    Path committedMsbooster = committed("tools/supporting/msbooster/MSBooster-1.7.0.jar");
    Components.Resolved resolved = windows(manifest(anyEntry("batmass-io", "library", "1.38.0", batmass),
        anyEntry("other-lib", "library", "1.0", other), anyEntry("msbooster", "supporting", "1.7.1", msbooster)));

    fetcher().fetch(resolved, repo, Set.of("batmass-io"));

    assertTrue(Files.isRegularFile(repo.resolve("tools/lib/batmass-io-1.38.0.jar")));
    assertTrue(Files.isRegularFile(repo.resolve("tools/lib/other-lib-1.0.jar")));
    assertTrue(Files.isRegularFile(committedMsbooster));
    assertEquals(List.of("batmass-io-1.38.0.zip", "other-lib-1.0.zip"), github.downloads());
  }

  /**
   * The zips keep no modes, and FragPipe started from the IDE runs the tools in the checkout's tools/. So on Linux
   * and macOS each program gets the execute bit, as in the Linux package: an ELF program or library, a #! script and
   * an exec path (such as MSFragger's Thermo reader), for whoever may read it. Other files do not.
   */
  @Test
  public void programsAreExecutableOnAPosixFileSystem() throws IOException {
    assumeTrue("not a POSIX file system", repo.getFileSystem().supportedFileAttributeViews().contains("posix"));
    String sha256 = github.release("ptmprophet-rs-0.1.0", "ptmprophet-rs-0.1.0-linux.zip", zip("linux/ptmprophet-rs", "\u007FELF program",
        "linux/libx.so", "\u007FELF library", "run.sh", "#!/bin/sh\n", "ext/server", "an exec path", "README.txt", "text"));
    String entry = "{\"name\": \"ptmprophet-rs\", \"category\": \"supporting\", \"version\": \"0.1.0\", \"license\": \"MIT\","
        + " \"assets\": {\"linux\": {\"name\": \"ptmprophet-rs-0.1.0-linux.zip\", \"sha256\": \"" + sha256 + "\"}},"
        + " \"exec\": [\"ext/server\"]}";

    fetcher().fetch(Components.parse(manifest(entry)).resolve(Platform.LINUX, Edition.ACADEMIC), repo);

    Path folder = repo.resolve("tools/supporting/ptmprophet-rs");
    for (String program : List.of("linux/ptmprophet-rs", "linux/libx.so", "run.sh", "ext/server")) {
      Set<PosixFilePermission> permissions = Files.getPosixFilePermissions(folder.resolve(program));
      assertTrue(program + " " + permissions, permissions.contains(PosixFilePermission.OWNER_EXECUTE));
      assertEquals(program + " " + permissions, permissions.contains(PosixFilePermission.GROUP_READ),
          permissions.contains(PosixFilePermission.GROUP_EXECUTE));
      assertEquals(program + " " + permissions, permissions.contains(PosixFilePermission.OTHERS_READ),
          permissions.contains(PosixFilePermission.OTHERS_EXECUTE));
    }
    Set<PosixFilePermission> text = Files.getPosixFilePermissions(folder.resolve("README.txt"));
    assertFalse(text.toString(), text.contains(PosixFilePermission.OWNER_EXECUTE));
  }

  /** A program that lost its execute bit, say in a fetch from before fetchTools set it, gets it back. */
  @Test
  public void programWithoutItsExecuteBitIsFetchedAgain() throws IOException {
    assumeTrue("not a POSIX file system", repo.getFileSystem().supportedFileAttributeViews().contains("posix"));
    String sha256 = github.release("ptmprophet-rs-0.1.0", "ptmprophet-rs-0.1.0-linux.zip", zip("linux/ptmprophet-rs", "\u007FELF program"));
    Components.Resolved resolved = Components.parse(manifest("{\"name\": \"ptmprophet-rs\", \"category\": \"supporting\","
        + " \"version\": \"0.1.0\", \"license\": \"MIT\", \"assets\": {\"linux\": {\"name\": \"ptmprophet-rs-0.1.0-linux.zip\","
        + " \"sha256\": \"" + sha256 + "\"}}}")).resolve(Platform.LINUX, Edition.ACADEMIC);
    fetcher().fetch(resolved, repo);
    Path program = repo.resolve("tools/supporting/ptmprophet-rs/linux/ptmprophet-rs");
    Files.setPosixFilePermissions(program, PosixFilePermissions.fromString("rw-r--r--"));

    fetcher().fetch(resolved, repo);

    assertTrue(Files.getPosixFilePermissions(program).contains(PosixFilePermission.OWNER_EXECUTE));
  }

  /**
   * gradlew test fetches before every run. A folder that already holds exactly what its assets unpack to is left as
   * it is, so a repeated fetch writes nothing in tools/, where FragPipe started from the IDE may be running a tool.
   */
  @Test
  public void folderThatHoldsExactlyItsAssetsIsLeftAsItIs() throws IOException {
    Components.Resolved resolved = msboosterWithFolders();
    fetcher().fetch(resolved, repo);
    Path jar = repo.resolve("tools/supporting/msbooster/MSBooster-1.7.1.jar");
    FileTime written = FileTime.fromMillis(86_400_000L);
    Files.setLastModifiedTime(jar, written);

    fetcher().fetch(resolved, repo);

    assertEquals(written, Files.getLastModifiedTime(jar));
  }

  private interface Change {
    void apply() throws IOException;
  }

  /** Any file or folder more, less or changed (the same size, other bytes) makes the fetch replace the folder. */
  @Test
  public void folderThatDiffersFromItsAssetsIsReplaced() throws IOException {
    Components.Resolved resolved = msboosterWithFolders();
    fetcher().fetch(resolved, repo);
    Path folder = repo.resolve("tools/supporting/msbooster");
    List<String> fetched = List.of("MSBooster-1.7.1.jar", "empty/", "lib/", "lib/a.jar");
    assertEquals(fetched, tree(folder));
    List<Change> changes = List.of(
        () -> Files.writeString(folder.resolve("MSBooster-1.7.1.jar"), "MSBOOSTER JAR"),
        () -> Files.writeString(folder.resolve("extra.txt"), "x"),
        () -> Files.createDirectory(folder.resolve("extra")),
        () -> Files.delete(folder.resolve("lib/a.jar")),
        () -> Files.delete(folder.resolve("empty")));

    for (int i = 0; i < changes.size(); i++) {
      changes.get(i).apply();
      fetcher().fetch(resolved, repo);

      assertEquals("change " + i, fetched, tree(folder));
      assertEquals("change " + i, "msbooster jar", Files.readString(folder.resolve("MSBooster-1.7.1.jar")));
    }
  }

  /** MSBooster with a file in a folder and an empty folder. */
  private Components.Resolved msboosterWithFolders() {
    String sha256 = github.release("msbooster-1.7.1", "msbooster-1.7.1.zip",
        zip("MSBooster-1.7.1.jar", "msbooster jar", "lib/", "", "lib/a.jar", "a", "empty/", ""));
    return windows(manifest(anyEntry("msbooster", "supporting", "1.7.1", sha256)));
  }

  /** A component's folder nested in another one's is checked on its own; replacing the outer one refills it. */
  @Test
  public void nestedFolderIsCheckedOnItsOwn() throws IOException {
    String models = github.release("fragnovo-models-2026-10-01", "fragnovo-models-2026-10-01.zip", zip("m1/theta.bin", "t"));
    String fragnovo = github.release("fragnovo-2.0.0", "fragnovo-2.0.0.zip", zip("windows/fragnovo.exe", "f"));
    Components.Resolved resolved = windows(manifest(
        destEntry("fragnovo-models", "tools/engines/fragnovo/models", "2026-10-01", models),
        destEntry("fragnovo", "tools/engines/fragnovo", "2.0.0", fragnovo)));
    fetcher().fetch(resolved, repo);
    Path exe = repo.resolve("tools/engines/fragnovo/windows/fragnovo.exe");
    Path theta = repo.resolve("tools/engines/fragnovo/models/m1/theta.bin");
    FileTime written = FileTime.fromMillis(86_400_000L);
    Files.setLastModifiedTime(exe, written);
    Files.writeString(theta, "T");

    fetcher().fetch(resolved, repo);

    assertEquals("t", Files.readString(theta));
    assertEquals(written, Files.getLastModifiedTime(exe));

    Files.writeString(exe, "F");
    fetcher().fetch(resolved, repo);

    assertEquals("f", Files.readString(exe));
    assertEquals("t", Files.readString(theta));
  }

  /**
   * Windows cannot delete a file that a program holds open, as a tool that FragPipe runs from the checkout's tools/
   * holds its jar. A folder that must be replaced then fails the fetch before anything in it is deleted, and the next
   * fetch, with the file closed, replaces it.
   */
  @Test
  public void folderInUseFailsTheFetchAndIsLeftWhole() throws IOException {
    assumeTrue("Windows only: elsewhere an open file can be deleted", System.getProperty("os.name").startsWith("Windows"));
    String old = github.release("msbooster-1.7.0", "msbooster-1.7.0.zip", zip("MSBooster-1.7.0.jar", "old", "ext/lib.txt", "l"));
    String bumped = github.release("msbooster-1.7.1", "msbooster-1.7.1.zip", zip("MSBooster-1.7.1.jar", "new"));
    fetcher().fetch(windows(manifest(anyEntry("msbooster", "supporting", "1.7.0", old))), repo);
    Path folder = repo.resolve("tools/supporting/msbooster");
    Components.Resolved bump = windows(manifest(anyEntry("msbooster", "supporting", "1.7.1", bumped)));

    try (RandomAccessFile open = new RandomAccessFile(folder.resolve("MSBooster-1.7.0.jar").toFile(), "r")) {
      ToolFetchException e = assertThrows(ToolFetchException.class, () -> fetcher().fetch(bump, repo));
      assertTrue(e.getMessage(), e.getMessage().startsWith(folder + " is in use, so fetchTools cannot replace it ("));
    }
    assertEquals(List.of("MSBooster-1.7.0.jar", "ext/", "ext/lib.txt"), tree(folder));
    assertEquals(List.of("msbooster"), names(repo.resolve("tools/supporting")));

    fetcher().fetch(bump, repo);

    assertEquals(List.of("MSBooster-1.7.1.jar"), tree(folder));
  }

  /** A fetch that stopped between the two moves of the in-use check leaves the folder beside it; the next one deletes it. */
  @Test
  public void folderLeftAsideByAStoppedFetchIsDeleted() throws IOException {
    String sha256 = github.release("msbooster-1.7.1", "msbooster-1.7.1.zip", zip("MSBooster-1.7.1.jar", "msbooster jar"));
    committed("tools/supporting/msbooster.fetchTools-in-use-check/MSBooster-1.7.0.jar");

    fetcher().fetch(windows(manifest(anyEntry("msbooster", "supporting", "1.7.1", sha256))), repo);

    assertEquals(List.of("msbooster"), names(repo.resolve("tools/supporting")));
    assertEquals(List.of("MSBooster-1.7.1.jar"), tree(repo.resolve("tools/supporting/msbooster")));
  }

  /**
   * A package's build/fetched/&lt;platform&gt; holds its tools and nothing else. fetchExactly deletes what no component
   * puts there, such as the folder of a tool no longer pinned or a file beside the tools' folders, and leaves a folder
   * that holds exactly its assets as it is, so a repeated package build does not unpack it again.
   */
  @Test
  public void fetchExactlyDeletesWhatNoComponentPutsThereAndKeepsTheRest() throws IOException {
    Path fetched = tmp.newFolder("fetched", "windows").toPath();
    Components.Resolved resolved = msboosterWithFolders();
    fetcher().fetchExactly(resolved, fetched);
    Path jar = fetched.resolve("tools/supporting/msbooster/MSBooster-1.7.1.jar");
    FileTime written = FileTime.fromMillis(86_400_000L);
    Files.setLastModifiedTime(jar, written);
    Path unpinned = fetched.resolve("tools/supporting/crystal-c/original-crystalc-1.5.11.jar");
    Files.createDirectories(unpinned.getParent());
    Files.writeString(unpinned, "c");
    Files.writeString(fetched.resolve("tools/supporting/notes.txt"), "n");
    Files.createDirectories(fetched.resolve("tools/engines/msfragger"));
    Files.writeString(fetched.resolve("stray.txt"), "s");

    fetcher().fetchExactly(resolved, fetched);

    assertEquals(List.of("tools/", "tools/supporting/", "tools/supporting/msbooster/",
        "tools/supporting/msbooster/MSBooster-1.7.1.jar", "tools/supporting/msbooster/empty/",
        "tools/supporting/msbooster/lib/", "tools/supporting/msbooster/lib/a.jar"), tree(fetched));
    assertEquals(written, Files.getLastModifiedTime(jar));
  }

  /** A component's folder nested in another one's stays, and so does the outer one. */
  @Test
  public void fetchExactlyKeepsNestedFolders() throws IOException {
    String models = github.release("fragnovo-models-2026-10-01", "fragnovo-models-2026-10-01.zip", zip("m1/theta.bin", "t"));
    String fragnovo = github.release("fragnovo-2.0.0", "fragnovo-2.0.0.zip", zip("windows/fragnovo.exe", "f"));
    Components.Resolved resolved = windows(manifest(
        destEntry("fragnovo-models", "tools/engines/fragnovo/models", "2026-10-01", models),
        destEntry("fragnovo", "tools/engines/fragnovo", "2.0.0", fragnovo)));
    Path fetched = tmp.newFolder("fetched", "windows").toPath();
    Files.createDirectories(fetched.resolve("tools/engines/old-engine"));

    fetcher().fetchExactly(resolved, fetched);

    assertEquals(List.of("tools/", "tools/engines/", "tools/engines/fragnovo/", "tools/engines/fragnovo/models/",
        "tools/engines/fragnovo/models/m1/", "tools/engines/fragnovo/models/m1/theta.bin",
        "tools/engines/fragnovo/windows/", "tools/engines/fragnovo/windows/fragnovo.exe"), tree(fetched));
  }

  /**
   * Linux tells names apart by case. fetchExactly on Windows, which does not, still replaces a file or folder whose
   * name differs from the zip's or components.json's only in case, so the Linux package made there holds the names the
   * GUI looks for.
   */
  @Test
  public void fetchExactlyFixesNamesThatDifferOnlyInCase() throws IOException {
    Path fetched = tmp.newFolder("fetched", "linux").toPath();
    Components.Resolved resolved = msboosterWithFolders();
    fetcher().fetchExactly(resolved, fetched);
    Path supporting = fetched.resolve("tools/supporting");

    renameCase(supporting.resolve("msbooster/MSBooster-1.7.1.jar"), "msbooster-1.7.1.jar");
    fetcher().fetchExactly(resolved, fetched);

    assertEquals(List.of("MSBooster-1.7.1.jar", "empty", "lib"), names(supporting.resolve("msbooster")));

    renameCase(supporting.resolve("msbooster"), "MSBooster");
    fetcher().fetchExactly(resolved, fetched);

    assertEquals(List.of("msbooster"), names(supporting));
    assertEquals(List.of("MSBooster-1.7.1.jar", "empty/", "lib/", "lib/a.jar"), tree(supporting.resolve("msbooster")));
  }

  /**
   * A folder that fetchExactly deletes, because no component puts it there, fails the fetch when a program holds a
   * file in it open, as a folder to replace does (folderInUseFailsTheFetchAndIsLeftWhole), and is left whole.
   */
  @Test
  public void fetchExactlyLeavesAFolderInUseWhole() throws IOException {
    assumeTrue("Windows only: elsewhere an open file can be deleted", System.getProperty("os.name").startsWith("Windows"));
    Path fetched = tmp.newFolder("fetched", "windows").toPath();
    Components.Resolved resolved = msboosterWithFolders();
    Path unpinned = fetched.resolve("tools/supporting/crystal-c");
    Files.createDirectories(unpinned.resolve("lib"));
    Files.writeString(unpinned.resolve("lib/a.txt"), "a");
    Files.writeString(unpinned.resolve("original-crystalc-1.5.11.jar"), "c");

    try (RandomAccessFile open = new RandomAccessFile(unpinned.resolve("original-crystalc-1.5.11.jar").toFile(), "r")) {
      ToolFetchException e = assertThrows(ToolFetchException.class, () -> fetcher().fetchExactly(resolved, fetched));
      assertTrue(e.getMessage(), e.getMessage().startsWith(unpinned + " is in use, so fetchTools cannot delete it ("));
    }
    assertEquals(List.of("lib/", "lib/a.txt", "original-crystalc-1.5.11.jar"), tree(unpinned));

    fetcher().fetchExactly(resolved, fetched);

    assertEquals(List.of("msbooster"), names(fetched.resolve("tools/supporting")));
  }

  /**
   * A fetch that stopped between the two moves of the in-use check can leave a folder aside beside the one it checked,
   * which can come back. The aside folder does not stop fetchExactly from deleting either.
   */
  @Test
  public void fetchExactlyDeletesAFolderAndTheCopyLeftAsideBesideIt() throws IOException {
    Path fetched = tmp.newFolder("fetched", "windows").toPath();
    Path supporting = fetched.resolve("tools/supporting");
    Files.createDirectories(supporting.resolve("crystal-c"));
    Files.writeString(supporting.resolve("crystal-c/original-crystalc-1.5.11.jar"), "c");
    Files.createDirectories(supporting.resolve("crystal-c.fetchTools-in-use-check"));
    Files.writeString(supporting.resolve("crystal-c.fetchTools-in-use-check/original-crystalc-1.5.10.jar"), "c");

    fetcher().fetchExactly(msboosterWithFolders(), fetched);

    assertEquals(List.of("msbooster"), names(supporting));
  }

  /** Renames {@code path} to {@code name} by way of a third name, as Windows needs for a change of case alone. */
  private static void renameCase(Path path, String name) throws IOException {
    Path aside = path.resolveSibling(name + ".renaming");
    Files.move(path, aside);
    Files.move(aside, path.resolveSibling(name));
  }

  /** The names of the files and folders in {@code dir}, sorted. */
  private static List<String> names(Path dir) throws IOException {
    try (var paths = Files.list(dir)) {
      return paths.map(p -> p.getFileName().toString()).sorted().toList();
    }
  }

  /** The files and folders under {@code dir}, '/'-separated, each folder with a '/' at its end, sorted. */
  private static List<String> tree(Path dir) throws IOException {
    try (var paths = Files.walk(dir)) {
      return paths.filter(p -> !p.equals(dir))
          .map(p -> dir.relativize(p).toString().replace('\\', '/') + (Files.isDirectory(p) ? "/" : "")).sorted().toList();
    }
  }

  @Test
  public void zipEntryOutsideTheComponentsFolderIsRefused() {
    String sha256 = github.release("msbooster-1.7.1", "msbooster-1.7.1.zip", zip("../../../evil.txt", "x"));

    ToolFetchException e = assertThrows(ToolFetchException.class,
        () -> fetcher().fetch(windows(manifest(anyEntry("msbooster", "supporting", "1.7.1", sha256))), repo));

    assertEquals("msbooster-1.7.1.zip (msbooster 1.7.1) holds ../../../evil.txt, which is outside tools/supporting/msbooster",
        e.getMessage());
    assertFalse(Files.exists(repo.resolve("evil.txt")));
  }

  @Test
  public void damagedCachedAssetIsDownloadedAgain() throws IOException {
    String sha256 = github.release("msbooster-1.7.1", "msbooster-1.7.1.zip", zip("MSBooster-1.7.1.jar", "msbooster jar"));
    Components.Resolved resolved = windows(manifest(anyEntry("msbooster", "supporting", "1.7.1", sha256)));
    fetcher().fetch(resolved, repo);
    Files.writeString(cache.resolve(sha256), "truncated");

    fetcher().fetch(resolved, repo);

    assertEquals(List.of("msbooster-1.7.1.zip", "msbooster-1.7.1.zip"), github.downloads());
    assertEquals("msbooster jar", Files.readString(repo.resolve("tools/supporting/msbooster/MSBooster-1.7.1.jar")));
  }

  @Test
  public void pastingThePrintedSha256NeedsNoSecondDownload() throws IOException {
    String sha256 = github.release("msbooster-1.7.1", "msbooster-1.7.1.zip", zip("MSBooster-1.7.1.jar", "msbooster jar"));
    assertThrows(ToolFetchException.class,
        () -> fetcher().fetch(windows(manifest(anyEntry("msbooster", "supporting", "1.7.1", "0".repeat(64)))), repo));

    fetcher().fetch(windows(manifest(anyEntry("msbooster", "supporting", "1.7.1", sha256))), repo);

    assertEquals(List.of("msbooster-1.7.1.zip"), github.downloads());
    assertEquals("msbooster jar", Files.readString(repo.resolve("tools/supporting/msbooster/MSBooster-1.7.1.jar")));
  }
}
