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
import static org.junit.Assert.assertThrows;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.fragpipe.build.FakeGitHub.zip;

import com.google.gson.JsonArray;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.stream.Stream;
import java.util.zip.ZipEntry;
import java.util.zip.ZipOutputStream;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;

/**
 * Every package ships the license texts of what it holds beside what they cover: FragPipe's LICENSE and COPYING at
 * its top, the list of the GUI's Java libraries, lib/THIRD-PARTY-LICENSES.txt, which the repository keeps for the jars
 * of lib/ (the jars carry their own texts), and a tool's in its folder in tools/, as its release zips hold them, with
 * what the package adds for it (the texts the repository keeps for it in FragPipe-GUI/licenses/) in that folder too,
 * with no folder of their own. A list of the libraries made for other jars than lib/ holds fails the package; so does a
 * component that comes with no license text, unless it is listed as one that comes with none.
 */
public class LicensesTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private Path repo;
  private Path cache;
  private Path out;

  @Before
  public void setUp() throws IOException {
    repo = tmp.newFolder("repo").toPath();
    cache = repo.resolve(".tools-cache");
    Files.createDirectories(cache);
    out = repo.resolve("FragPipe-GUI/build/components/linux/license-files");
  }

  /** Puts a release zip in the cache, as fetchTools leaves it, and returns its sha256. */
  private String cached(byte[] zip) throws IOException {
    String sha256 = FakeGitHub.sha256(zip);
    Files.write(cache.resolve(sha256), zip);
    return sha256;
  }

  private static String manifest(String... components) {
    return "{\"schema\": 1, \"store\": \"https://github.com/Nesvilab/FragPipe-tools\", \"components\": ["
        + String.join(",", components) + "]}";
  }

  private static String linuxEntry(String name, String version, String sha256) {
    return "{\"name\": \"" + name + "\", \"category\": \"supporting\", \"version\": \"" + version + "\","
        + " \"license\": \"MIT\", \"assets\": {\"linux\": {\"name\": \"" + name + "-" + version + "-linux.zip\","
        + " \"sha256\": \"" + sha256 + "\"}}}";
  }

  /** An entry of batmass-io, a Java library that components.json pins, with one zip for every platform. */
  private static String batmassIoEntry(String sha256) {
    return "{\"name\": \"batmass-io\", \"category\": \"library\", \"version\": \"1.38.2\","
        + " \"license\": \"LicenseRef-Batmass-IO\", \"assets\": {\"any\": {\"name\": \"batmass-io-1.38.2.zip\","
        + " \"sha256\": \"" + sha256 + "\"}}}";
  }

  private static Components.Resolved linux(String manifest) {
    return Components.parse(manifest).resolve(Platform.LINUX, Edition.ACADEMIC);
  }

  private static Components.Resolved windows(String manifest) {
    return Components.parse(manifest).resolve(Platform.WINDOWS, Edition.ACADEMIC);
  }

  /** The names of the components of {@code manifest}. */
  private static List<String> names(String manifest) {
    return Components.parse(manifest).names();
  }

  /** Every file written, relative to the package's top. */
  private List<String> files() throws IOException {
    return ToolFetcherTest.files(out);
  }

  /** {@link Licenses#write} with no item of bundled.json. */
  private static Set<String> write(Path out, Components.Resolved resolved, Path cacheDir, Path repo,
      List<Licenses.LibraryJar> libraries) throws IOException {
    return write(out, resolved, cacheDir, repo, libraries, List.of());
  }

  /** {@link Licenses#write}, giving the ids of the standard texts left out. */
  private static Set<String> write(Path out, Components.Resolved resolved, Path cacheDir, Path repo,
      List<Licenses.LibraryJar> libraries, List<Bundled.Item> bundled) throws IOException {
    return Licenses.write(out, resolved, cacheDir, repo, libraries, bundled).texts();
  }

  /**
   * A tool's license files stay where fetchTools unpacks them, in its folder in tools/, wherever in its zip they are:
   * none is copied.
   */
  @Test
  public void toolsLicenseFilesAreNotCopied() throws IOException {
    String sha256 = cached(zip("linux/ptmprophet-rs", "binary", "LICENSE", "ptmprophet-rs license", "README.md", "readme",
        "PTMProphet-rs-3RD-PARTY-LICENSES.txt", "third party", "linux/EULA.rtf", "eula"));

    write(out, linux(manifest(linuxEntry("ptmprophet-rs", "0.1.0", sha256))), cache, repo, List.of());

    assertEquals(List.of(), files());
  }

  /**
   * A copy of a standard text in a tool's zip, wherever in it, comes as a line that names the text in license-texts/,
   * at its path, so that what refers to the file still finds the license, and its id is returned, so that
   * license-texts/ holds it. A text that names a holder, as the tool's MIT license does, is no copy and stays as the zip
   * holds it.
   */
  @Test
  public void aCopyOfAStandardTextInAToolsZipPointsToIt() throws IOException {
    committed("license-texts/Apache-2.0.txt", STANDARD_APACHE);
    String sha256 = cached(zip("ptmprophet-rs", "binary", "COPYING", APACHE_COPY, "licenses/Apache-2.0.txt",
        STANDARD_APACHE, "LICENSE", "MIT License\n\nCopyright (c) 2024 Someone\n"));

    Licenses.Written written = Licenses.write(out, linux(manifest(linuxEntry("ptmprophet-rs", "0.1.0", sha256))),
        cache, repo, List.of(), List.of());

    assertEquals(Set.of("Apache-2.0"), written.texts());
    assertEquals(Set.of(), written.leftOutFiles());
    assertEquals(List.of("tools/supporting/ptmprophet-rs/COPYING",
        "tools/supporting/ptmprophet-rs/licenses/Apache-2.0.txt"), files());
    assertEquals("Same as license-texts/Apache-2.0.txt.\n",
        Files.readString(out.resolve("tools/supporting/ptmprophet-rs/COPYING")));
  }

  /**
   * A list of what a tool bundles that its zip carries from before the repository kept one for it, named
   * &lt;name&gt;-3RD-PARTY-LICENSES.txt, wherever in the zip, is left out of the package when the repository keeps the
   * tool's list, which covers it; it stays while the repository keeps none. A readme of another's third-party licenses
   * (Bruker's THIRD-PARTY-LICENSE-README.txt) stays.
   */
  @Test
  public void aZipsOwnListIsLeftOutWhenTheRepositoryKeepsTheTools() throws IOException {
    byte[] zip = zip("opair", "binary", "O-Pair-3RD-PARTY-LICENSES.txt", "old list",
        "ext/thermo/Server-3RD-PARTY-LICENSES.txt", "old list", "ext/bruker/THIRD-PARTY-LICENSE-README.txt", "readme");
    String manifest = manifest(linuxEntry("opair", "1.0", cached(zip)));

    assertEquals(Set.of(), Licenses.write(out, linux(manifest), cache, repo, List.of(), List.of())
        .leftOutFiles());

    keptForTool("opair/" + Licenses.THIRD_PARTY_LIST, Licenses.thirdPartyListHeader("opair", "1.0") + "\n");
    Licenses.Written written = Licenses.write(out, linux(manifest), cache, repo, List.of(), List.of());

    assertEquals(Set.of("tools/supporting/opair/O-Pair-3RD-PARTY-LICENSES.txt",
        "tools/supporting/opair/ext/thermo/Server-3RD-PARTY-LICENSES.txt"), written.leftOutFiles());
    assertEquals(List.of("tools/supporting/opair/" + Licenses.THIRD_PARTY_LIST), files());
  }

  /** A zip of the entries {@code pathsAndContents}, whose contents are bytes, such as a jar. */
  private static byte[] zipOf(Map<String, byte[]> pathsAndContents) throws IOException {
    ByteArrayOutputStream bytes = new ByteArrayOutputStream();
    try (ZipOutputStream zip = new ZipOutputStream(bytes)) {
      for (Map.Entry<String, byte[]> e : pathsAndContents.entrySet()) {
        zip.putNextEntry(new ZipEntry(e.getKey()));
        zip.write(e.getValue());
        zip.closeEntry();
      }
    }
    return bytes.toByteArray();
  }

  /** A zip of a tool with jars that carry license texts of what they bundle, which are no standard texts. */
  private String msboosterWithJarTexts() throws IOException {
    committed("license-texts/Apache-2.0.txt", STANDARD_APACHE);
    Map<String, byte[]> entries = new LinkedHashMap<>();
    entries.put("MSBooster-1.4.jar", zip("META-INF/licenses/onnx.txt", "onnx\n", "META-INF/LICENSE",
        "msbooster license", "META-INF/LICENSE-2.0.txt", APACHE_COPY, "META-INF/MANIFEST.MF", "manifest",
        "msbooster/Main.class", "class"));
    entries.put("lib/ext/license-check.jar", zip("META-INF/NOTICE", "notice\n"));
    entries.put("lib/apache-only.jar", zip("META-INF/LICENSE", STANDARD_APACHE));
    entries.put("lib/plain.jar", zip("plain/Main.class", "class"));
    entries.put("lib/license.dll", "binary".getBytes(StandardCharsets.UTF_8));
    entries.put("LICENSE", "the tool's own license".getBytes(StandardCharsets.UTF_8));
    entries.put("README", "readme".getBytes(StandardCharsets.UTF_8));
    return cached(zipOf(entries));
  }

  /**
   * The license texts that the jars of a tool's zip carry stay in the jars: the package adds none of them, as the list
   * of what the tool bundles, which the repository keeps for it, gives what they say. The ids of the copies of standard
   * texts that the jars carry are returned, so that license-texts/ holds them.
   */
  @Test
  public void licenseTextsOfTheJarsInAToolsZipStayInTheJars() throws IOException {
    String sha256 = msboosterWithJarTexts();
    keptForTool("msbooster/" + Licenses.THIRD_PARTY_LIST, Licenses.thirdPartyListHeader("msbooster", "1.4") + "\n");

    Set<String> leftOut = write(out, linux(manifest(linuxEntry("msbooster", "1.4", sha256))), cache, repo, List.of());

    assertEquals(Set.of("Apache-2.0"), leftOut);
    assertEquals(List.of("tools/supporting/msbooster/" + Licenses.THIRD_PARTY_LIST), files());
  }

  /** A NOTICE that the repository keeps for the tool may give what its jars' texts say, in place of a list. */
  @Test
  public void aKeptNoticeCoversTheTextsOfTheJarsInAToolsZip() throws IOException {
    String sha256 = msboosterWithJarTexts();
    keptForTool("msbooster/NOTICE", "MSBooster 1.4: third-party notices\n");

    write(out, linux(manifest(linuxEntry("msbooster", "1.4", sha256))), cache, repo, List.of());

    assertEquals(List.of("tools/supporting/msbooster/NOTICE"), files());
  }

  /**
   * A jar of a tool's zip that carries license texts that are no copies of standard texts fails the package, naming
   * each, when the repository keeps neither a list nor a NOTICE for the tool, as nothing would give what they say. A
   * copy of a standard text, a program or library named like a license file, and the zip's own license files do not.
   */
  @Test
  public void textsOfTheJarsInAToolsZipWithoutAListFail() throws IOException {
    String sha256 = msboosterWithJarTexts();

    IllegalStateException e = assertThrows(IllegalStateException.class,
        () -> write(out, linux(manifest(linuxEntry("msbooster", "1.4", sha256))), cache, repo, List.of()));

    assertTrue(e.getMessage(), e.getMessage().contains("neither a " + Licenses.THIRD_PARTY_LIST + " nor a NOTICE"));
    assertTrue(e.getMessage(), e.getMessage().endsWith(":\n"
        + "  msbooster-1.4-linux.zip (msbooster 1.4): MSBooster-1.4.jar: META-INF/LICENSE\n"
        + "  msbooster-1.4-linux.zip (msbooster 1.4): MSBooster-1.4.jar: META-INF/licenses/onnx.txt\n"
        + "  msbooster-1.4-linux.zip (msbooster 1.4): lib/ext/license-check.jar: META-INF/NOTICE"));
  }

  /**
   * A list of what a tool bundles, in the package, gives the text of a section that an earlier list of the package
   * holds already, of 1 KB or more, as a line that names it: the Rust standard library's texts, which every Rust tool's
   * list holds, are in the first list only. A shorter text, and a text no other list holds, stay; the lists keep their
   * line ends.
   */
  @Test
  public void aListsSectionThatAnEarlierListHoldsPointsToIt() throws IOException {
    String rule = "=".repeat(100);
    String dash = "-".repeat(100);
    String shared = "Rust standard library\n" + "Copyright the Rust Project Developers.\n".repeat(40);
    String first = Licenses.thirdPartyListHeader("aaa", "1.0") + "\n\nOther license texts\n\n"
        + rule + "\n[1]\n  core 1.0\n" + dash + "\nshort, in both\n\n"
        + rule + "\n[2]\n  std 1.0\n" + dash + "\n" + shared;
    String second = Licenses.thirdPartyListHeader("bbb", "1.0") + "\n\nOther license texts\n\n"
        + rule + "\n[1]\n  only-bbb 2.0\n" + dash + "\n" + "Its own terms.\n".repeat(80) + "\n"
        + rule + "\n[2]\n  core 1.0\n" + dash + "\nshort, in both\n\n"
        + rule + "\n[3]\n  std 1.0,\n  alloc 1.0:\n    Copyright the Rust Project Developers\n" + dash + "\n" + shared;
    keptForTool("aaa/" + Licenses.THIRD_PARTY_LIST, first);
    keptForTool("bbb/" + Licenses.THIRD_PARTY_LIST, second.replace("\n", "\r\n"));
    String manifest = manifest(linuxEntry("aaa", "1.0", cached(zip("aaa", "binary"))),
        linuxEntry("bbb", "1.0", cached(zip("bbb", "binary"))));

    write(out, linux(manifest), cache, repo, List.of());

    assertEquals(first, Files.readString(out.resolve("tools/supporting/aaa/" + Licenses.THIRD_PARTY_LIST)));
    String pointer = "Same as the text of [2] in tools/supporting/aaa/" + Licenses.THIRD_PARTY_LIST + ".\n";
    assertEquals(second.replace(shared, pointer).replace("\n", "\r\n"),
        Files.readString(out.resolve("tools/supporting/bbb/" + Licenses.THIRD_PARTY_LIST)));
  }

  /** The list of the libraries, and the file names of the jars it was made for, as the repository keeps them. */
  private void keptLibraryList(String list, String... jars) throws IOException {
    committed(Licenses.LIBRARY_LIST, list);
    committed(Licenses.LIBRARY_JARS, "# the jars of lib/ that lib/THIRD-PARTY-LICENSES.txt was made for\n"
        + String.join("\n", jars) + "\n");
  }

  /**
   * The list of the GUI's libraries that the repository keeps comes with the package at its path, while lib/ holds the
   * jars it was made for. The file that names those jars stays out, and so do the texts the repository keeps in
   * lib/licenses/, which the list is made from, and the texts the jars carry, which stay in them.
   */
  @Test
  public void libraryListComesToLib() throws IOException {
    String list = "Third-party licenses of the libraries in lib/\n\nPackages by license\n";
    keptLibraryList(list, "gson-2.13.1.jar", "jsch-0.1.55.jar");
    keptForLibrary("jsch/LICENSE.txt", "revised bsd");
    List<Licenses.LibraryJar> jars = List.of(
        jar("gson-2.13.1.jar", "gson", List.of("Apache-2.0"), "META-INF/LICENSE", "apache", "META-INF/NOTICE", "n"),
        jar("jsch-0.1.55.jar", "jsch", List.of("Revised BSD"), "com/jcraft/jsch/JSch.class", "class"));

    write(out, linux(manifest()), cache, repo, jars);

    assertEquals(List.of(Licenses.LIBRARY_LIST), files());
    assertEquals(list, Files.readString(out.resolve(Licenses.LIBRARY_LIST)));
  }

  /**
   * A list of the libraries made for other jars than lib/ holds fails the package, naming the jars that differ and the
   * command that makes it again; so does lib/ with jars and no list. A package without jars needs none.
   */
  @Test
  public void libraryListOfOtherJarsFails() throws IOException {
    List<Licenses.LibraryJar> jars = List.of(
        jar("gson-2.13.2.jar", "gson", List.of("Apache-2.0"), "com/google/gson/Gson.class", "class"),
        jar("jsch-0.1.55.jar", "jsch", List.of("Revised BSD"), "com/jcraft/jsch/JSch.class", "class"));

    IllegalStateException none = assertThrows(IllegalStateException.class,
        () -> write(out, linux(manifest()), cache, repo, jars));
    write(out, linux(manifest()), cache, repo, List.of());
    keptLibraryList("Third-party licenses of the libraries in lib/\n", "gson-2.13.1.jar", "jsch-0.1.55.jar");
    IllegalStateException other = assertThrows(IllegalStateException.class,
        () -> write(out, linux(manifest()), cache, repo, jars));

    assertEquals("The repository keeps no lib/THIRD-PARTY-LICENSES.txt or no lib/THIRD-PARTY-LICENSES-jars.txt, which"
        + " list the jars of lib/ with their licenses; make them with python"
        + " FragPipe-GUI/scripts/third-party-licenses.py fragpipe-gui", none.getMessage());
    assertEquals("lib/THIRD-PARTY-LICENSES.txt was made for other jars than lib/ holds"
        + " (lib/THIRD-PARTY-LICENSES-jars.txt names them); make it again with python"
        + " FragPipe-GUI/scripts/third-party-licenses.py fragpipe-gui:\n"
        + "  in lib/, not listed: gson-2.13.2.jar\n"
        + "  listed, not in lib/: gson-2.13.1.jar", other.getMessage());
  }

  /**
   * The list of the libraries comes before the tools' lists: a section of a tool's list whose text, of 1 KB or more,
   * it holds is a line that names its section.
   */
  @Test
  public void aToolListsSectionThatTheLibraryListHoldsPointsToIt() throws IOException {
    String rule = "=".repeat(100);
    String dash = "-".repeat(100);
    String shared = "Apache Commons IO\n"
        + "This product includes software developed at The Apache Software Foundation.\n".repeat(20);
    String libraries = "Third-party licenses of the libraries in lib/\n\nOther license texts\n\n"
        + rule + "\n[1]\n  commons-io 2.21.0\n" + dash + "\n" + shared;
    String tool = Licenses.thirdPartyListHeader("msbooster", "1.4") + "\n\nOther license texts\n\n"
        + rule + "\n[1]\n  commons-io 2.21.0\n" + dash + "\n" + shared;
    keptLibraryList(libraries, "commons-io-2.21.0.jar");
    keptForTool("msbooster/" + Licenses.THIRD_PARTY_LIST, tool);
    String manifest = manifest(linuxEntry("msbooster", "1.4", cached(zip("msbooster", "binary"))));

    write(out, linux(manifest), cache, repo,
        List.of(jar("commons-io-2.21.0.jar", "commons-io", List.of("Apache-2.0"), "org/apache/IOUtils.class", "c")));

    assertEquals(libraries, Files.readString(out.resolve(Licenses.LIBRARY_LIST)));
    assertEquals(tool.replace(shared, "Same as the text of [1] in lib/THIRD-PARTY-LICENSES.txt.\n"),
        Files.readString(out.resolve("tools/supporting/msbooster/" + Licenses.THIRD_PARTY_LIST)));
  }

  /**
   * A text of 1 KB or more that the package's license files would hold twice is there once: a later copy, in the
   * licenses/ of another item of bundled.json, is a line that names where the first is. A shorter text comes in each
   * place, and so does one under 1 KB with LF line ends that CRLF line ends would take over it, so that a checkout with
   * CRLF line ends gives the package that one with LF gives.
   */
  @Test
  public void aTextTheLicenseFilesWouldHoldTwiceIsThereOnce() throws IOException {
    String big = "Big license\n" + "Terms.\n".repeat(200);
    String under = "Terms.\n".repeat(140); // 980 bytes, 1120 with CRLF
    committed(UPDATER.licensesFolder() + "/LICENSE", big);
    committed(UPDATER.licensesFolder() + "/NOTICE", "notice");
    committed(UPDATER.licensesFolder() + "/TERMS", under.replace("\n", "\r\n"));
    committed(UNIMOD.licensesFolder() + "/LICENSE.txt", big.replace("\n", "\r\n"));
    committed(UNIMOD.licensesFolder() + "/NOTICE", "notice");
    committed(UNIMOD.licensesFolder() + "/TERMS", under.replace("\n", "\r\n"));

    write(out, linux(manifest()), cache, repo, List.of(), List.of(UPDATER, UNIMOD));

    assertEquals(big, Files.readString(out.resolve("bin/licenses/updater/LICENSE")));
    assertEquals("Same as bin/licenses/updater/LICENSE.\n",
        Files.readString(out.resolve("resources/unimod/licenses/unimod/LICENSE.txt")));
    assertEquals("notice", Files.readString(out.resolve("resources/unimod/licenses/unimod/NOTICE")));
    assertEquals(under.replace("\n", "\r\n"), Files.readString(out.resolve("resources/unimod/licenses/unimod/TERMS")));
  }

  /**
   * A component's license texts are the license files at the root of its zips, such as PTMProphet-rs's LICENSE and its
   * 3RD-PARTY-LICENSES, and any file in a folder named like one there, such as FragSpecLib's licenses/; a third-party
   * tool's too, such as DIA-NN's license, which both its zips hold. One is enough, for either platform.
   */
  @Test
  public void componentWithALicenseTextAtItsZipsRootPasses() throws IOException {
    String manifest = manifest(
        linuxEntry("ptmprophet-rs", "0.1.0",
            cached(zip("linux/ptmprophet-rs", "binary", "PTMProphet-rs-3RD-PARTY-LICENSES.txt", "3rd"))),
        linuxEntry("fragspeclib", "1.0",
            cached(zip("linux/fragspeclib", "binary", "licenses/onnxruntime/LICENSE", "ort"))),
        thirdPartyEntry("diann", "1.8.2_beta_8",
            cached(zip("DIA-NN FragPipe version license.txt", "dia-nn license", "windows/DiaNN.exe", "binary")),
            cached(zip("DIA-NN FragPipe version license.txt", "dia-nn license", "linux/diann-1.8.1.8", "binary"))));

    for (Platform platform : Platform.values()) {
      Licenses.checkComponentTexts(Components.parse(manifest).resolve(platform, Edition.ACADEMIC), cache, repo,
          List.of(), names(manifest));
    }
  }

  /**
   * A component whose zips hold no license file at their root fails the package, named with its zips, all such
   * components in one message: a license file deeper in a zip (PTMProphet-rs's linux/LICENSE) is no license text of the
   * component, and SAINTexpress's zips hold none. Listed as components that come with none, they pass.
   */
  @Test
  public void componentWithoutALicenseTextFailsUnlessListed() throws IOException {
    String manifest = manifest(
        linuxEntry("ptmprophet-rs", "0.1.0",
            cached(zip("linux/ptmprophet-rs", "binary", "linux/LICENSE", "nested", "README.md", "r"))),
        thirdPartyEntry("saintexpress", "3.6.1", cached(zip("SAINTexpress-int.exe", "w")),
            cached(zip("SAINTexpress-int", "x"))));

    IllegalStateException e = assertThrows(IllegalStateException.class,
        () -> Licenses.checkComponentTexts(linux(manifest), cache, repo, List.of(), names(manifest)));
    Licenses.checkComponentTexts(linux(manifest), cache, repo, List.of("ptmprophet-rs", "saintexpress"),
        names(manifest));

    assertEquals("These components would come with no license text: none of their zips holds a license file at its root"
        + " (a LICENSE, LICENCE, NOTICE, EULA or COPYING file, or a folder named like one), and the repository keeps"
        + " none for them in FragPipe-GUI/licenses/<name>/ (lib/licenses/<name>/ for a library). Put one in each one's"
        + " release, or, for a component that has none, list it in componentsWithoutLicenseText of"
        + " FragPipe-GUI/build.gradle:\n"
        + "  ptmprophet-rs 0.1.0: ptmprophet-rs-0.1.0-linux.zip\n"
        + "  saintexpress 3.6.1: saintexpress-3.6.1-linux.zip", e.getMessage());
  }

  /**
   * A listed component whose zips hold a license text fails, named with its texts, so that the list names only
   * components that come with none; so does a name on the list that no component of components.json has.
   */
  @Test
  public void listedComponentWithALicenseTextOrUnknownFails() throws IOException {
    String manifest = manifest(
        linuxEntry("ptmprophet-rs", "0.1.0",
            cached(zip("linux/ptmprophet-rs", "binary", "LICENSE", "ptmprophet-rs license"))),
        linuxEntry("fragmeta", "1.0", cached(zip("linux/fragmeta", "binary"))));

    IllegalStateException e = assertThrows(IllegalStateException.class, () -> Licenses.checkComponentTexts(
        linux(manifest), cache, repo, List.of("ptmprophet-rs", "fragmeta", "fragmetaa"), names(manifest)));

    assertEquals("These components are listed in componentsWithoutLicenseText of FragPipe-GUI/build.gradle, but they"
        + " come with a license text; take each off the list:\n"
        + "  ptmprophet-rs 0.1.0: ptmprophet-rs-0.1.0-linux.zip: LICENSE\n"
        + "componentsWithoutLicenseText of FragPipe-GUI/build.gradle names components that components.json does not"
        + " have; take each off the list:\n"
        + "  fragmetaa", e.getMessage());
  }

  /**
   * Each component needs a text of its own, in any of its zips for the package: FragCast's platform zip holds its
   * license and its any zip none, which passes; FragNovo's models unpack inside FragNovo's folder, whose LICENSE they
   * do not borrow.
   */
  @Test
  public void eachComponentNeedsATextInOneOfItsOwnZips() throws IOException {
    String manifest = manifest(
        "{\"name\": \"fragcast\", \"category\": \"engines\", \"version\": \"1.0\", \"license\": \"MIT\", \"assets\": {"
            + " \"any\": {\"name\": \"fragcast-1.0.zip\", \"sha256\": \"" + cached(zip("fragcast.jar", "j")) + "\"},"
            + " \"linux\": {\"name\": \"fragcast-1.0-linux.zip\", \"sha256\": \""
            + cached(zip("linux/fragcast", "b", "LICENSE", "fragcast license")) + "\"}}}",
        "{\"name\": \"fragnovo\", \"category\": \"engines\", \"version\": \"2.0\", \"license\": \"MIT\", \"assets\": {"
            + " \"linux\": {\"name\": \"fragnovo-2.0-linux.zip\", \"sha256\": \""
            + cached(zip("linux/fragnovo", "b", "LICENSE", "fragnovo license")) + "\"}}}",
        "{\"name\": \"fragnovo-models\", \"category\": \"engines\", \"dest\": \"tools/engines/fragnovo/models\","
            + " \"version\": \"2026-10-01\", \"license\": \"MIT\", \"assets\": {\"any\": {\"name\":"
            + " \"fragnovo-models-2026-10-01.zip\", \"sha256\": \"" + cached(zip("m1/theta.bin", "t")) + "\"}}}");

    IllegalStateException e = assertThrows(IllegalStateException.class,
        () -> Licenses.checkComponentTexts(linux(manifest), cache, repo, List.of(), names(manifest)));

    assertTrue(e.getMessage(),
        e.getMessage().endsWith(":\n  fragnovo-models 2026-10-01: fragnovo-models-2026-10-01.zip"));
  }

  /**
   * A text the repository keeps in a component's folder of FragPipe-GUI/licenses/, such as the list of what
   * SAINTexpress bundles, is a license text of the component too: it passes unlisted, and fails listed.
   */
  @Test
  public void componentWithATextKeptInTheRepositoryPasses() throws IOException {
    String manifest = manifest(linuxEntry("saintexpress", "3.6.1", cached(zip("SAINTexpress-int", "x"))));
    keptForTool("saintexpress/" + Licenses.THIRD_PARTY_LIST,
        Licenses.thirdPartyListHeader("saintexpress", "3.6.1") + "\n");

    Licenses.checkComponentTexts(linux(manifest), cache, repo, List.of(), names(manifest));
    IllegalStateException e = assertThrows(IllegalStateException.class,
        () -> Licenses.checkComponentTexts(linux(manifest), cache, repo, List.of("saintexpress"), names(manifest)));

    assertTrue(e.getMessage(), e.getMessage().endsWith(":\n  saintexpress 3.6.1:"
        + " FragPipe-GUI/licenses/saintexpress/THIRD-PARTY-LICENSES.txt"));
  }

  /**
   * The repository keeps the texts of a library that components.json pins where the package has them, in its folder
   * of lib/licenses/: a text there is a license text of the library, whose zip holds none, which passes unlisted and
   * fails listed. A text in its folder of FragPipe-GUI/licenses/, which holds the tools' texts, is none of the
   * library's.
   */
  @Test
  public void libraryComponentsTextKeptInLibLicensesCounts() throws IOException {
    String manifest = manifest(batmassIoEntry(cached(zip("batmass-io-1.38.2.jar", "jar"))));
    keptForTool("batmass-io/LICENSE", "in the tools' folder");

    IllegalStateException missing = assertThrows(IllegalStateException.class,
        () -> Licenses.checkComponentTexts(linux(manifest), cache, repo, List.of(), names(manifest)));
    keptForLibrary("batmass-io/LICENSE", "batmass-io license");
    Licenses.checkComponentTexts(linux(manifest), cache, repo, List.of(), names(manifest));
    IllegalStateException listed = assertThrows(IllegalStateException.class,
        () -> Licenses.checkComponentTexts(linux(manifest), cache, repo, List.of("batmass-io"), names(manifest)));

    assertTrue(missing.getMessage(), missing.getMessage().endsWith(":\n  batmass-io 1.38.2: batmass-io-1.38.2.zip"));
    assertTrue(listed.getMessage(), listed.getMessage().endsWith(":\n  batmass-io 1.38.2:"
        + " lib/licenses/batmass-io/LICENSE"));
  }

  /** A commercial package is checked with the commercial zips, which can differ from the academic ones. */
  @Test
  public void commercialPackageIsCheckedWithItsOwnZips() throws IOException {
    String manifest = manifest("{\"name\": \"msfragger\", \"category\": \"engines\", \"version\": \"4.5\", \"license\":"
        + " \"LicenseRef-MSFragger-Academic\", \"editions\": {"
        + " \"academic\": {\"assets\": {\"linux\": {\"name\": \"msfragger-4.5-linux.zip\", \"sha256\": \""
        + cached(zip("MSFragger-4.5.jar", "jar", "LICENSE-ACADEMIC.pdf", "academic")) + "\"}}},"
        + " \"commercial\": {\"license\": \"LicenseRef-MSFragger-Commercial\", \"assets\": {\"linux\": {\"name\":"
        + " \"msfragger-commercial-4.5-linux.zip\", \"sha256\": \"" + cached(zip("MSFragger-4.5.jar", "commercial jar"))
        + "\"}}}}}");

    Licenses.checkComponentTexts(linux(manifest), cache, repo, List.of(), names(manifest));
    IllegalStateException e = assertThrows(IllegalStateException.class, () -> Licenses.checkComponentTexts(
        Components.parse(manifest).resolve(Platform.LINUX, Edition.COMMERCIAL), cache, repo, List.of(),
        names(manifest)));

    assertTrue(e.getMessage(), e.getMessage().endsWith(":\n  msfragger 4.5: msfragger-commercial-4.5-linux.zip"));
  }

  /**
   * The license texts come from the zips fetchTools checked. An asset without a pinned sha256 was never
   * fetched; checking the package's license texts then says so instead of failing on a missing value.
   */
  @Test
  public void assetWithoutSha256FailsNamingIt() {
    String entry = "{\"name\": \"ptmprophet-rs\", \"category\": \"supporting\", \"version\": \"0.1.0\","
        + " \"license\": \"MIT\", \"assets\": {\"linux\": {\"name\": \"ptmprophet-rs-0.1.0-linux.zip\"}}}";

    ToolFetchException e = assertThrows(ToolFetchException.class, () -> Licenses.checkComponentTexts(
        linux(manifest(entry)), cache, repo, List.of(), List.of("ptmprophet-rs")));

    assertEquals("components.json has no sha256 for ptmprophet-rs-0.1.0-linux.zip (ptmprophet-rs 0.1.0), so it was"
        + " never fetched; run gradlew fetchTools, which prints the value to pin", e.getMessage());
  }

  @Test
  public void assetMissingFromTheCacheFailsNamingIt() {
    String sha256 = "a".repeat(64);

    ToolFetchException e = assertThrows(ToolFetchException.class, () -> Licenses.checkComponentTexts(
        linux(manifest(linuxEntry("ptmprophet-rs", "0.1.0", sha256))), cache, repo, List.of(),
        List.of("ptmprophet-rs")));

    assertEquals("ptmprophet-rs-0.1.0-linux.zip (ptmprophet-rs 0.1.0) is not in " + cache
        + "; fetchTools puts it there", e.getMessage());
  }

  @Test
  public void licenseFilesAreNamedLicenseLicenceNoticeOrCopying() {
    for (String name : List.of("LICENSE", "license.txt", "Licence.md", "LICENSE-ACADEMIC.pdf", "MSFragger-3RD-PARTY-LICENSES.txt",
        "NOTICE", "THIRD-PARTY-NOTICES.TXT", "COPYING", "COPYING.LESSER", "EULA.txt")) {
      assertTrue(name, Licenses.isLicenseFile(name));
    }
    for (String name : List.of("README.md", "ptmprophet-rs", "build-info.json", "umpire-se_default.params")) {
      assertFalse(name, Licenses.isLicenseFile(name));
    }
  }

  /** In a zip, a file in a folder named like a license file is a text too; no program or library is. */
  @Test
  public void zipLicenseTextsAreFilesNamedLikeOneOrInAFolderNamedLikeOne() {
    for (String name : List.of("LICENSE", "linux/LICENSE", "licenses/onnxruntime/README", "windows/EULA.rtf")) {
      assertTrue(name, Licenses.isZipLicenseText(name));
    }
    for (String name : List.of("README.md", "licenses/libfoo.so.1", "license.dll", "licenses/check.jar", "LICENSE.exe",
        "lib/License.class")) {
      assertFalse(name, Licenses.isZipLicenseText(name));
    }
  }

  private Path committed(String path, String content) throws IOException {
    Path file = repo.resolve(path);
    Files.createDirectories(file.getParent());
    Files.writeString(file, content);
    return file;
  }

  /** A text the repository keeps for a library, in its lib/licenses/, at {@code path} in it. */
  private Path keptForLibrary(String path, String content) throws IOException {
    return committed(Licenses.LIBRARY_LICENSES + "/" + path, content);
  }

  /** A text the repository keeps for a tool, in FragPipe-GUI/licenses/, at {@code path} in it. */
  private Path keptForTool(String path, String content) throws IOException {
    return committed(Licenses.TOOL_LICENSES + "/" + path, content);
  }

  /** A text the repository keeps for launch4j, in bin/licenses/launch4j/, at {@code path} in it. */
  private Path keptForLaunch4j(String path, String content) throws IOException {
    return committed(LAUNCH4J.licensesFolder() + "/" + path, content);
  }

  /** An entry of the supporting tool {@code name} with a Windows asset only. */
  private static String windowsEntry(String name, String version, String sha256) {
    return "{\"name\": \"" + name + "\", \"category\": \"supporting\", \"version\": \"" + version + "\","
        + " \"license\": \"MIT\", \"assets\": {\"windows\": {\"name\": \"" + name + "-" + version + "-windows.zip\","
        + " \"sha256\": \"" + sha256 + "\"}}}";
  }

  /** An entry of the third-party tool {@code name} with a Windows and a Linux asset. */
  private static String thirdPartyEntry(String name, String version, String windowsSha256, String linuxSha256) {
    return "{\"name\": \"" + name + "\", \"category\": \"third-party\", \"version\": \"" + version + "\","
        + " \"license\": \"LicenseRef-" + name + "\", \"assets\": {"
        + " \"windows\": {\"name\": \"" + name + "-" + version + "-windows.zip\", \"sha256\": \"" + windowsSha256 + "\"},"
        + " \"linux\": {\"name\": \"" + name + "-" + version + "-linux.zip\", \"sha256\": \"" + linuxSha256 + "\"}}}";
  }

  /**
   * FragPipe's LICENSE and COPYING go to the top of the package, as at the root of the repository. The texts the
   * repository keeps in lib/licenses/, which the list of the libraries is made from, stay out.
   */
  @Test
  public void fragpipesLicenseFilesComeToTheTopAndTheKeptLibraryTextsStayOut() throws IOException {
    committed("LICENSE", "fragpipe license");
    committed("COPYING", "gpl");
    keptForLibrary("commons-math3/NOTICE.txt", "commons-math3 notice");
    keptForLibrary("zstd-jni/zstd/LICENSE", "bsd");

    write(out, linux(manifest()), cache, repo, List.of());

    assertEquals(List.of("COPYING", "LICENSE"), files());
  }

  /**
   * FragPipe's LICENSE, which every package carries at its top, gives FragPipe-GUI's license and its text, COPYING, and
   * names FRAGPIPE-COMPONENTS-AND-LICENSES.md and license-texts/.
   */
  @Test
  public void fragpipesLicenseNamesTheMasterLicenseAndWhereTheTextsAre() throws IOException {
    String license = Files.readString(GitWorkTree.repository().resolve("LICENSE"));

    assertTrue(license, license.contains("GPL-3.0-or-later"));
    assertTrue(license, license.contains("COPYING"));
    assertTrue(license, license.contains("FRAGPIPE-COMPONENTS-AND-LICENSES.md"));
    assertTrue(license, license.contains("license-texts/"));
    assertFalse(license, license.contains(" LICENSE.txt"));
  }

  /**
   * The repository keeps a list of what a tool bundles, with the licenses, for a tool whose zip holds none, in the
   * tool's folder of FragPipe-GUI/licenses/; the list names the version it was made for, and comes with the package,
   * in the tool's folder itself, while components.json pins that version.
   */
  @Test
  public void thirdPartyListOfThePinnedVersionComesToTheToolsFolder() throws IOException {
    String sha256 = cached(zip("ptmprophet-rs", "binary"));
    keptForTool("ptmprophet-rs/" + Licenses.THIRD_PARTY_LIST,
        Licenses.thirdPartyListHeader("ptmprophet-rs", "0.1.0") + "\n\nPackages\n");

    write(out, linux(manifest(linuxEntry("ptmprophet-rs", "0.1.0", sha256))), cache, repo, List.of());

    assertEquals(List.of("tools/supporting/ptmprophet-rs/" + Licenses.THIRD_PARTY_LIST), files());
  }

  /**
   * A kept text whose name a file of the tool's zip takes comes as &lt;tool&gt;-&lt;name&gt;, beside the zip's file,
   * whatever case either name is in (Windows ignores it): FragSpecLib's zip holds a THIRD-PARTY-LICENSES.txt of its own.
   * The tool's other kept texts keep their names.
   */
  @Test
  public void keptTextWhoseNameTheZipTakesComesWithTheToolsName() throws IOException {
    String sha256 = cached(zip("fragspeclib", "binary", "third-party-licenses.TXT", "the crates"));
    keptForTool("fragspeclib/linux/" + Licenses.THIRD_PARTY_LIST,
        Licenses.thirdPartyListHeader("fragspeclib", "0.5.1") + "\n\nWhat the linkers add\n");
    keptForTool("fragspeclib/NOTICE", "notices\n");

    write(out, linux(manifest(linuxEntry("fragspeclib", "0.5.1", sha256))), cache, repo, List.of());

    assertEquals(List.of("tools/supporting/fragspeclib/NOTICE",
        "tools/supporting/fragspeclib/fragspeclib-" + Licenses.THIRD_PARTY_LIST), files());
    assertTrue(Files.readString(out.resolve("tools/supporting/fragspeclib/fragspeclib-" + Licenses.THIRD_PARTY_LIST))
        .endsWith("What the linkers add\n"));
  }

  /**
   * A NOTICE kept for a tool whose zip holds one at its root goes into that file, at its path: the zip's text, a blank
   * line and the kept text, with the zip's line ends; the package takes it in place of the zip's. GlycoShepherd's zip
   * holds its own copyright notice, and the repository keeps the notice of the code of others its jar holds.
   */
  @Test
  public void keptNoticeGoesIntoTheNoticeOfTheToolsZip() throws IOException {
    String sha256 = cached(zip("glyco-shepherd", "binary", "NOTICE",
        "GlycoShepherd\r\nCopyright (C) 2026 The Regents of the University of Michigan\r\nAll rights reserved.\r\n"));
    keptForTool("glyco-shepherd/NOTICE", "GlycoShepherd 0.3.1: third-party notices\n\nIsotope's code.\n");

    write(out, linux(manifest(linuxEntry("glyco-shepherd", "0.3.1", sha256))), cache, repo, List.of());

    assertEquals(List.of("tools/supporting/glyco-shepherd/NOTICE"), files());
    assertEquals("GlycoShepherd\r\nCopyright (C) 2026 The Regents of the University of Michigan\r\n"
            + "All rights reserved.\r\n\r\nGlycoShepherd 0.3.1: third-party notices\r\n\r\nIsotope's code.\r\n",
        Files.readString(out.resolve("tools/supporting/glyco-shepherd/NOTICE")));
  }

  /** An engine of {@code name} with a Linux asset, in {@code dest} where it is not null. */
  private static String engineEntry(String name, String dest, String sha256) {
    return "{\"name\": \"" + name + "\", \"category\": \"engines\", \"version\": \"1.0\", \"license\": \"MIT\","
        + (dest == null ? "" : " \"dest\": \"" + dest + "\",") + " \"assets\": {\"linux\": {\"name\": \"" + name
        + "-1.0-linux.zip\", \"sha256\": \"" + sha256 + "\"}}}";
  }

  /**
   * Tools that share a folder each get their kept texts there: the tool whose folder it is (fragnovo, in
   * tools/engines/fragnovo) keeps their names, wherever components.json lists it, and the guest that components.json
   * puts there (fragnovo-client) has a text whose name the owner's takes as &lt;guest&gt;-&lt;name&gt;.
   */
  @Test
  public void toolInAnothersFolderHasItsTextsWithItsName() throws IOException {
    String manifest = manifest(
        engineEntry("fragnovo-client", "tools/engines/fragnovo", cached(zip("fragnovo-client", "binary"))),
        engineEntry("fragnovo", null, cached(zip("fragnovo", "binary"))));
    keptForTool("fragnovo-client/" + Licenses.THIRD_PARTY_LIST,
        Licenses.thirdPartyListHeader("fragnovo-client", "1.0") + "\n\nThe client's\n");
    keptForTool("fragnovo-client/NOTICE", "the client's notice\n");
    keptForTool("fragnovo/linux/" + Licenses.THIRD_PARTY_LIST,
        Licenses.thirdPartyListHeader("fragnovo", "1.0") + "\n\nThe engine's\n");

    write(out, linux(manifest), cache, repo, List.of());

    assertEquals(List.of("tools/engines/fragnovo/NOTICE", "tools/engines/fragnovo/" + Licenses.THIRD_PARTY_LIST,
        "tools/engines/fragnovo/fragnovo-client-" + Licenses.THIRD_PARTY_LIST), files());
    assertTrue(Files.readString(out.resolve("tools/engines/fragnovo/" + Licenses.THIRD_PARTY_LIST))
        .endsWith("The engine's\n"));
    assertTrue(Files.readString(out.resolve("tools/engines/fragnovo/fragnovo-client-" + Licenses.THIRD_PARTY_LIST))
        .endsWith("The client's\n"));
  }

  /**
   * A list kept in the folder of a package (linux/, windows/) comes with that package only, beside the files at the top
   * of the tool's folder, as if it were at the top.
   */
  @Test
  public void listOfThePackagesFolderComesBesideTheFilesAtTheTop() throws IOException {
    String sha256 = cached(zip("ptmprophet-rs", "binary"));
    String header = Licenses.thirdPartyListHeader("ptmprophet-rs", "0.1.0");
    keptForTool("ptmprophet-rs/NOTICE", "A notice.\n");
    keptForTool("ptmprophet-rs/linux/" + Licenses.THIRD_PARTY_LIST, header + "\nLinux\n");
    keptForTool("ptmprophet-rs/windows/" + Licenses.THIRD_PARTY_LIST, header + "\nWindows\n");

    write(out, linux(manifest(linuxEntry("ptmprophet-rs", "0.1.0", sha256))), cache, repo, List.of());

    String folder = "tools/supporting/ptmprophet-rs/";
    assertEquals(List.of(folder + "NOTICE", folder + Licenses.THIRD_PARTY_LIST), files());
    assertEquals(header + "\nLinux\n", Files.readString(out.resolve(folder + Licenses.THIRD_PARTY_LIST)));
  }

  /**
   * The folder of a platform and an edition (linux-commercial/) comes before that of the platform; files at the top
   * and of the package's folder may not take one path.
   */
  @Test
  public void folderOfThePlatformAndEditionComesFirst() throws IOException {
    keptForTool("fragcast/linux-commercial/" + Licenses.THIRD_PARTY_LIST, "commercial\n");
    keptForTool("fragcast/linux/" + Licenses.THIRD_PARTY_LIST, "linux\n");
    keptForTool("fragcast/windows-academic/" + Licenses.THIRD_PARTY_LIST, "windows academic\n");

    assertEquals("commercial\n", Files.readString(Licenses.keptFiles(repo, "fragcast", false, Platform.LINUX,
        Edition.COMMERCIAL).get(Licenses.THIRD_PARTY_LIST)));
    assertEquals("linux\n", Files.readString(Licenses.keptFiles(repo, "fragcast", false, Platform.LINUX,
        Edition.ACADEMIC).get(Licenses.THIRD_PARTY_LIST)));
    assertNull(Licenses.keptFiles(repo, "fragcast", false, Platform.WINDOWS, Edition.COMMERCIAL)
        .get(Licenses.THIRD_PARTY_LIST));
    assertEquals(3, Licenses.keptLists(repo, "fragcast", false).size());

    keptForTool("fragcast/" + Licenses.THIRD_PARTY_LIST, "top\n");
    IllegalStateException e = assertThrows(IllegalStateException.class,
        () -> Licenses.keptFiles(repo, "fragcast", false, Platform.LINUX, Edition.ACADEMIC));
    assertEquals("FragPipe-GUI/licenses/fragcast/linux/THIRD-PARTY-LICENSES.txt would take the path of"
        + " FragPipe-GUI/licenses/fragcast/THIRD-PARTY-LICENSES.txt in the package; keep a file either at the top of"
        + " the folder or in the folders of the packages", e.getMessage());
  }

  /** {@code manifest} with a listing of one row, in {@code section}, for ptmprophet-rs. */
  private static String listed(String manifest, String section) {
    return manifest.substring(0, manifest.length() - 1) + ", \"listing\": [{\"section\": \"" + section + "\","
        + " \"name\": \"PTMProphet-rs\", \"components\": [\"ptmprophet-rs\"]}]}";
  }

  /**
   * The list of a closed-source component is in the component's folder, with its other kept texts, as for any other
   * component.
   */
  @Test
  public void listOfAClosedSourceComponentIsInItsFolder() throws IOException {
    String sha256 = cached(zip("ptmprophet-rs", "binary"));
    keptForTool("ptmprophet-rs/" + Licenses.THIRD_PARTY_LIST,
        Licenses.thirdPartyListHeader("ptmprophet-rs", "0.1.0") + "\n\nPackages\n");
    keptForTool("ptmprophet-rs/NOTICE", "A notice.\n");

    write(out, linux(listed(manifest(linuxEntry("ptmprophet-rs", "0.1.0", sha256)), "supporting-closed")), cache,
        repo, List.of());

    assertEquals(List.of("tools/supporting/ptmprophet-rs/NOTICE",
        "tools/supporting/ptmprophet-rs/" + Licenses.THIRD_PARTY_LIST), files());
  }

  /**
   * An open-source supporting component or an external application gets FRAGPIPE-NOTES.txt in its folder: its
   * license, where the source code of its pinned commit is when its license asks for it, and its notes; one with
   * neither notes nor such a source gets none, nor does a component of another section.
   */
  @Test
  public void openComponentsGetTheirNotesBesideThem() throws IOException {
    String sha256 = cached(zip("ptmprophet-rs", "binary"));
    String source = " \"source\": {\"url\": \"https://github.com/Nesvilab/PTMProphet-rs\", \"commit\": \"abc\"},";
    String entry = linuxEntry("ptmprophet-rs", "0.1.0", sha256).replace("\"license\": \"MIT\",",
        "\"license\": \"LGPL-3.0-or-later\", \"notes\": [\"It holds code of TPP.\"]," + source);

    write(out, linux(listed(manifest(entry), "supporting-open")), cache, repo, List.of());

    String notes = "tools/supporting/ptmprophet-rs/" + Licenses.NOTES;
    assertEquals("FRAGPIPE-NOTES.txt", Licenses.NOTES);
    assertEquals(List.of(notes), files());
    assertEquals("ptmprophet-rs 0.1.0: license notes\n\n"
        + "License: LGPL-3.0-or-later (texts in license-texts/)\n"
        + "Source code of this version: https://github.com/Nesvilab/PTMProphet-rs/tree/abc\n\n"
        + "- It holds code of TPP.\n", Files.readString(out.resolve(notes)));

    // a license that asks for no source code (MIT), and no notes: no FRAGPIPE-NOTES.txt
    write(out, linux(listed(manifest(linuxEntry("ptmprophet-rs", "0.1.0", sha256).replace("\"license\": \"MIT\",",
        "\"license\": \"MIT\"," + source)), "supporting-open")), cache, repo, List.of());
    assertEquals(List.of(), files());

    write(out, linux(listed(manifest(entry), "engines")), cache, repo, List.of());
    assertEquals(List.of(), files());
    write(out, linux(listed(manifest(linuxEntry("ptmprophet-rs", "0.1.0", sha256)), "external")), cache, repo,
        List.of());
    assertEquals(List.of(), files());
  }

  /**
   * The standard texts a kept list gives by reference are read from its line that names them, for each component, and
   * for the list of the libraries by its name, fragpipe-gui.
   */
  @Test
  public void standardTextsOfTheKeptListsAreReadByComponent() throws IOException {
    keptForTool("ptmprophet-rs/" + Licenses.THIRD_PARTY_LIST, Licenses.thirdPartyListHeader("ptmprophet-rs", "0.1.0")
        + "\n\nPackages (name, version, license)\n  rayon  1.0  MIT OR Apache-2.0\n\n" + Licenses.STANDARD_TEXTS
        + "Apache-2.0, MIT\n[Apache-2.0]\n  rayon 1.0\n");
    keptLibraryList("Third-party licenses of the libraries in lib/\n\n" + Licenses.STANDARD_TEXTS
        + "CDDL-1.1, EPL-2.0\n", "jersey-core-1.19.jar");

    Map<String, List<String>> texts = Licenses.standardTexts(repo,
        linux(manifest(linuxEntry("ptmprophet-rs", "0.1.0", "aa"), linuxEntry("percolator", "3.7.1", "bb"))));

    assertEquals(Map.of("ptmprophet-rs", List.of("Apache-2.0", "MIT"), "fragpipe-gui", List.of("CDDL-1.1", "EPL-2.0")),
        texts);
  }

  /** A list made for another version of a component fails the package, naming the command that makes it again. */
  @Test
  public void thirdPartyListOfAnotherVersionFails() throws IOException {
    String sha256 = cached(zip("ptmprophet-rs", "binary"));
    keptForTool("ptmprophet-rs/" + Licenses.THIRD_PARTY_LIST, "Third-party licenses of ptmprophet-rs 0.0.9\n");

    IllegalStateException e = assertThrows(IllegalStateException.class,
        () -> write(out, linux(manifest(linuxEntry("ptmprophet-rs", "0.1.0", sha256))), cache, repo, List.of()));

    assertEquals(STALE + "\n  FragPipe-GUI/licenses/ptmprophet-rs/THIRD-PARTY-LICENSES.txt says \"Third-party"
        + " licenses of ptmprophet-rs 0.0.9\", but components.json pins ptmprophet-rs 0.1.0: python"
        + " FragPipe-GUI/scripts/third-party-licenses.py ptmprophet-rs", e.getMessage());
  }

  /** The start of the failure that names the stale lists and NOTICEs, before the first of them. */
  private static final String STALE = "These lists of what a component bundles, and NOTICEs kept for one, name in their"
      + " first line another version than components.json pins: they were made or checked for another release of it,"
      + " and the package build fails while one does. Fix each as given:";

  /** What {@link Licenses#staleHeaders} gives for a NOTICE that says {@code first}, of {@code name} {@code pinned}. */
  private static String staleNotice(String path, String first, String name, String pinned) {
    return path + " says \"" + first + "\", but components.json pins " + name + " " + pinned + ": check the NOTICE"
        + " against that version and change its first line; python FragPipe-GUI/scripts/notice-version.py " + name
        + " does both when the release changes nothing the NOTICE covers";
  }

  /** What {@link Licenses#staleHeaders} gives for a list that says {@code first}, of {@code name} {@code pinned}. */
  private static String staleList(String path, String first, String name, String pinned) {
    return path + " says \"" + first + "\", but components.json pins " + name + " " + pinned + ": python"
        + " FragPipe-GUI/scripts/third-party-licenses.py " + name;
  }

  /**
   * A NOTICE the repository keeps for a component, whose first line names the version it was checked against, fails
   * the package when that is not the pinned version; one of the pinned version, or one that names none, passes.
   */
  @Test
  public void keptNoticeOfAnotherVersionFails() throws IOException {
    String sha256 = cached(zip("ptmprophet-rs", "binary"));
    String manifest = manifest(linuxEntry("ptmprophet-rs", "0.1.0", sha256));
    keptForTool("ptmprophet-rs/NOTICE", "PTMProphet-rs 0.0.9: third-party code in its program\n");

    IllegalStateException e = assertThrows(IllegalStateException.class,
        () -> write(out, linux(manifest), cache, repo, List.of()));

    assertEquals(STALE + "\n  FragPipe-GUI/licenses/ptmprophet-rs/NOTICE says \"PTMProphet-rs 0.0.9: third-party"
        + " code in its program\", but components.json pins ptmprophet-rs 0.1.0: check the NOTICE against that version"
        + " and change its first line; python FragPipe-GUI/scripts/notice-version.py ptmprophet-rs does both when the"
        + " release changes nothing the NOTICE covers", e.getMessage());

    keptForTool("ptmprophet-rs/NOTICE", "PTMProphet-rs 0.1.0: third-party code in its program\n");
    write(out, linux(manifest), cache, repo, List.of());
    keptForTool("ptmprophet-rs/NOTICE", "Third-party code in PTMProphet-rs\n");
    write(out, linux(manifest), cache, repo, List.of());
  }

  /**
   * The repository keeps the list of what a library that components.json pins bundles in the library's folder of
   * lib/licenses/, with its other texts, and a list there made for another version fails the package, named with that
   * path. A list in the library's folder of FragPipe-GUI/licenses/, which holds the tools' texts, is none of its own:
   * it is not read, and it does not come with the package.
   */
  @Test
  public void libraryComponentsListOfAnotherVersionInLibLicensesFails() throws IOException {
    String manifest = manifest(batmassIoEntry(cached(zip("batmass-io-1.38.2.jar", "jar"))));
    keptForTool("batmass-io/" + Licenses.THIRD_PARTY_LIST, "Third-party licenses of batmass-io 1.38.1\n");

    write(out, linux(manifest), cache, repo, List.of());
    assertEquals(List.of(), files());
    keptForLibrary("batmass-io/" + Licenses.THIRD_PARTY_LIST, "Third-party licenses of batmass-io 1.38.1\n");
    IllegalStateException e = assertThrows(IllegalStateException.class,
        () -> write(out, linux(manifest), cache, repo, List.of()));

    assertTrue(e.getMessage(), e.getMessage().startsWith(STALE + "\n  lib/licenses/batmass-io/"
        + Licenses.THIRD_PARTY_LIST + " says \"Third-party licenses of batmass-io 1.38.1\", but components.json pins"
        + " batmass-io 1.38.2: "));
  }

  /**
   * checkLicenseHeaders checks the kept lists and NOTICEs of every package, without the release zips: each stale one is
   * named once, though the packages of several platforms and editions take it. A list in the folder of a package
   * (windows/, linux-commercial/) is named when it is stale for the package that takes it, and a current list of
   * another package's folder is not; a library's list and NOTICE are those of lib/licenses/; a NOTICE whose first line
   * names no version is not named.
   */
  @Test
  public void staleHeadersOfEveryPackageAreNamedOnce() throws IOException {
    String manifest = manifest(thirdPartyEntry("percolator", "3.7.1", "aa", "bb"),
        windowsEntry("winonly", "1.0", "cc"), linuxEntry("ptmprophet-rs", "0.1.0", "dd"), batmassIoEntry("ee"),
        linuxEntry("fragcast", "0.6.0", "ff"));
    Components components = Components.parse(manifest);
    keptForTool("percolator/" + Licenses.THIRD_PARTY_LIST, Licenses.thirdPartyListHeader("percolator", "3.7.1") + "\n");
    keptForTool("winonly/" + Licenses.THIRD_PARTY_LIST, Licenses.thirdPartyListHeader("winonly", "1.0") + "\n");
    keptForTool("ptmprophet-rs/NOTICE", "PTMProphet-rs 0.1.0: third-party code in its program\n");
    keptForTool("fragcast/NOTICE", "FragCast: its retention-time model\n");
    keptForLibrary("batmass-io/NOTICE", "batmass-io 1.38.2: code in its jar, batmass-io-1.38.2.jar\n");

    assertEquals(List.of(), Licenses.staleHeaders(repo, components));

    keptForTool("percolator/" + Licenses.THIRD_PARTY_LIST, Licenses.thirdPartyListHeader("percolator", "3.7") + "\n");
    keptForTool("ptmprophet-rs/NOTICE", "PTMProphet-rs 0.0.9: third-party code in its program\n");
    keptForTool("fragcast/NOTICE", "FragCast 0.5.0 its retention-time model\n");
    keptForLibrary("batmass-io/NOTICE", "batmass-io 1.38.1: code in its jar, batmass-io-1.38.1.jar\n");
    keptForLibrary("batmass-io/" + Licenses.THIRD_PARTY_LIST, Licenses.thirdPartyListHeader("batmass-io", "1.38.1")
        + "\n");
    // a list and a NOTICE of a library in FragPipe-GUI/licenses/ are none of its own
    keptForTool("batmass-io/" + Licenses.THIRD_PARTY_LIST, Licenses.thirdPartyListHeader("batmass-io", "1.0") + "\n");
    keptForTool("batmass-io/NOTICE", "batmass-io 1.0: a stray NOTICE\n");

    assertEquals(List.of(
        staleList("FragPipe-GUI/licenses/percolator/THIRD-PARTY-LICENSES.txt",
            "Third-party licenses of percolator 3.7", "percolator", "3.7.1"),
        staleList("lib/licenses/batmass-io/THIRD-PARTY-LICENSES.txt",
            "Third-party licenses of batmass-io 1.38.1", "batmass-io", "1.38.2"),
        staleNotice("lib/licenses/batmass-io/NOTICE", "batmass-io 1.38.1: code in its jar, batmass-io-1.38.1.jar",
            "batmass-io", "1.38.2"),
        staleNotice("FragPipe-GUI/licenses/ptmprophet-rs/NOTICE",
            "PTMProphet-rs 0.0.9: third-party code in its program", "ptmprophet-rs", "0.1.0")),
        Licenses.staleHeaders(repo, components));

    // lists of the packages' folders: linux/ for Linux academic, linux-commercial/ for Linux commercial
    Files.delete(repo.resolve(Licenses.TOOL_LICENSES + "/percolator/" + Licenses.THIRD_PARTY_LIST));
    keptForTool("percolator/linux/" + Licenses.THIRD_PARTY_LIST,
        Licenses.thirdPartyListHeader("percolator", "3.7.1") + "\n");
    keptForTool("percolator/linux-commercial/" + Licenses.THIRD_PARTY_LIST,
        Licenses.thirdPartyListHeader("percolator", "3.7") + "\n");
    keptForTool("percolator/windows/" + Licenses.THIRD_PARTY_LIST,
        Licenses.thirdPartyListHeader("percolator", "3.6") + "\n");
    keptForTool("winonly/" + Licenses.THIRD_PARTY_LIST, Licenses.thirdPartyListHeader("winonly", "0.9") + "\n");

    List<String> stale = Licenses.staleHeaders(repo, components);
    assertEquals(List.of(
        staleList("FragPipe-GUI/licenses/percolator/windows/THIRD-PARTY-LICENSES.txt",
            "Third-party licenses of percolator 3.6", "percolator", "3.7.1"),
        staleList("FragPipe-GUI/licenses/winonly/THIRD-PARTY-LICENSES.txt",
            "Third-party licenses of winonly 0.9", "winonly", "1.0"),
        staleList("lib/licenses/batmass-io/THIRD-PARTY-LICENSES.txt",
            "Third-party licenses of batmass-io 1.38.1", "batmass-io", "1.38.2"),
        staleNotice("lib/licenses/batmass-io/NOTICE", "batmass-io 1.38.1: code in its jar, batmass-io-1.38.1.jar",
            "batmass-io", "1.38.2"),
        staleNotice("FragPipe-GUI/licenses/ptmprophet-rs/NOTICE",
            "PTMProphet-rs 0.0.9: third-party code in its program", "ptmprophet-rs", "0.1.0"),
        staleList("FragPipe-GUI/licenses/percolator/linux-commercial/THIRD-PARTY-LICENSES.txt",
            "Third-party licenses of percolator 3.7", "percolator", "3.7.1")), stale);
    assertEquals(STALE + "\n  " + String.join("\n  ", stale), Licenses.staleHeadersMessage(stale));
  }

  /**
   * The list of the libraries names the jars it was made for: one made for another version of a library that
   * components.json pins (batmass-io) is named, once, with the command that makes it again, and fails the package. The
   * build checks the other jars of lib/ against it (see {@link #libraryListOfOtherJarsFails}).
   */
  @Test
  public void libraryListOfAnotherVersionOfAPinnedLibraryIsStale() throws IOException {
    String manifest = manifest(batmassIoEntry(cached(zip("batmass-io-1.38.2.jar", "jar"))));
    keptLibraryList("Third-party licenses of the libraries in lib/\n", "batmass-io-1.38.2.jar", "gson-2.13.1.jar");

    assertEquals(List.of(), Licenses.staleHeaders(repo, Components.parse(manifest)));
    assertFalse(Licenses.libraryListStale(repo, "batmass-io", "1.38.2"));

    keptLibraryList("Third-party licenses of the libraries in lib/\n", "batmass-io-1.38.1.jar", "gson-2.13.1.jar");
    String stale = "lib/THIRD-PARTY-LICENSES.txt was made for other jars than batmass-io-1.38.2.jar"
        + " (lib/THIRD-PARTY-LICENSES-jars.txt names them), but components.json pins batmass-io 1.38.2: python"
        + " FragPipe-GUI/scripts/third-party-licenses.py fragpipe-gui";

    assertTrue(Licenses.libraryListStale(repo, "batmass-io", "1.38.2"));
    assertEquals(List.of(stale), Licenses.staleHeaders(repo, Components.parse(manifest)));
    IllegalStateException e = assertThrows(IllegalStateException.class,
        () -> write(out, linux(manifest), cache, repo, List.of()));
    assertEquals(STALE + "\n  " + stale, e.getMessage());
  }

  /** launch4j's head is fragpipe.exe, in bin/ of the Windows package. */
  private static final Bundled.Item LAUNCH4J = new Bundled.Item("Windows launcher (launch4j)", "runtime",
      List.of("windows"), "bin/fragpipe.exe", "3.50", "MIT", null, "launch4j", List.of());

  /**
   * The repository keeps the texts of an item of bundled.json where the package has them, in licenses/ in the folder
   * that holds the item: launch4j's in bin/licenses/launch4j/, beside fragpipe.exe. They come with the package of a
   * platform that holds the item, Windows, and not with the Linux package.
   */
  @Test
  public void bundledItemsTextsComeWithThePackagesThatHoldIt() throws IOException {
    committed("LICENSE", "fragpipe license");
    keptForLaunch4j("LICENSE.txt", "mit");
    keptForLaunch4j("NOTICE.txt", "launch4j notice");

    write(out, linux(manifest()), cache, repo, List.of(), List.of(LAUNCH4J));
    assertEquals(List.of("LICENSE"), files());
    write(out, Components.parse(manifest()).resolve(Platform.WINDOWS, Edition.ACADEMIC), cache, repo,
        List.of(), List.of(LAUNCH4J));
    assertEquals(List.of("LICENSE", "bin/licenses/launch4j/LICENSE.txt", "bin/licenses/launch4j/NOTICE.txt"),
        files());
    assertEquals("mit", Files.readString(out.resolve("bin/licenses/launch4j/LICENSE.txt")));
  }

  /**
   * A folder of FragPipe-GUI/licenses/ comes with the package that holds its tool, in the tool's folder.
   * The folder of a tool that the package does not hold stays out of it: winonly's, whose only zip is for Windows, of
   * the Linux package, and fragviz's, of every package without fragviz.
   */
  @Test
  public void toolsTextsComeOnlyWithThePackagesThatHoldTheTool() throws IOException {
    String manifest = manifest(windowsEntry("winonly", "1.0", cached(zip("winonly.exe", "binary"))));
    committed("LICENSE", "fragpipe license");
    keptForTool("winonly/" + Licenses.THIRD_PARTY_LIST, Licenses.thirdPartyListHeader("winonly", "1.0") + "\n");
    keptForTool("fragviz/" + Licenses.THIRD_PARTY_LIST, Licenses.thirdPartyListHeader("fragviz", "1.0") + "\n");

    write(out, linux(manifest), cache, repo, List.of());
    assertEquals(List.of("LICENSE"), files());
    write(out, Components.parse(manifest).resolve(Platform.WINDOWS, Edition.ACADEMIC), cache, repo,
        List.of());
    assertEquals(List.of("LICENSE", "tools/supporting/winonly/" + Licenses.THIRD_PARTY_LIST), files());
  }

  /**
   * A text the package adds for a tool must not take a path that a zip of the package unpacks a file to, nor a path
   * another added text takes, as one would replace the other; paths that differ only in case are one, as on Windows.
   * A kept text whose name the zip takes comes as &lt;tool&gt;-&lt;name&gt;; where the zip takes that name too, the
   * package fails, naming it.
   */
  @Test
  public void addedTextThatWouldTakeAnotherFilesPathFails() throws IOException {
    String sha256 = cached(zip("ptmprophet-rs", "binary", "THIRD-PARTY-LICENSES.TXT", "in the zip",
        "PTMPROPHET-RS-third-party-licenses.txt", "in the zip too"));
    keptForTool("ptmprophet-rs/" + Licenses.THIRD_PARTY_LIST,
        Licenses.thirdPartyListHeader("ptmprophet-rs", "0.1.0") + "\n");

    IllegalStateException e = assertThrows(IllegalStateException.class,
        () -> write(out, linux(manifest(linuxEntry("ptmprophet-rs", "0.1.0", sha256))), cache, repo, List.of()));

    assertEquals("These license texts that the package adds would take a path that another file takes, and one would"
        + " replace the other (paths that differ only in case are one on Windows); rename the text the repository"
        + " keeps, or the file in the zip:\n"
        + "  tools/supporting/ptmprophet-rs/ptmprophet-rs-THIRD-PARTY-LICENSES.txt:"
        + " FragPipe-GUI/licenses/ptmprophet-rs/THIRD-PARTY-LICENSES.txt; ptmprophet-rs-0.1.0-linux.zip"
        + " (ptmprophet-rs 0.1.0), which unpacks a file there", e.getMessage());
  }

  /** A jar in lib/, the module org.example:{@code folder}, named as {@link Licenses#libraryFolder} names its folder. */
  private Licenses.LibraryJar jar(String folder, String... pathsAndContents) throws IOException {
    return jar(folder + ".jar", folder, List.of(), pathsAndContents);
  }

  /**
   * The jar {@code fileName} in lib/, the module org.example:{@code folder}, with its folder in lib/licenses/ and the
   * licenses its POM declares.
   */
  private Licenses.LibraryJar jar(String fileName, String folder, List<String> licenses, String... pathsAndContents)
      throws IOException {
    return library(fileName, "org.example:" + folder, folder, licenses, true, pathsAndContents);
  }

  /**
   * The jar {@code fileName} in lib/: the Maven module {@code module} (null for none), with its folder in
   * lib/licenses/, the licenses its POM declares, and whether its POMs could be read.
   */
  private Licenses.LibraryJar library(String fileName, String module, String folder, List<String> licenses,
      boolean pomRead, String... pathsAndContents) throws IOException {
    Path jar = tmp.getRoot().toPath().resolve("jars").resolve(fileName);
    Files.createDirectories(jar.getParent());
    Files.write(jar, zip(pathsAndContents));
    return new Licenses.LibraryJar(folder, module, jar, licenses, pomRead);
  }

  /**
   * The full text of the Apache License 2.0, cut short, as a jar or the repository may carry it, wrapped in its own
   * way: its title, version and the heading of its terms tell it from a LICENSE that only names the license.
   */
  private static final String FULL_APACHE_LICENSE = "\n                                 Apache License\n"
      + "                           Version 2.0, January 2004\n                        http://www.apache.org/licenses/\n\n"
      + "   TERMS AND CONDITIONS FOR USE, REPRODUCTION,\n   AND DISTRIBUTION\n\n   1. Definitions.\n";

  /** A standard text as the repository's license-texts/ holds it: terms, then an appendix with placeholders. */
  private static final String STANDARD_APACHE = "Apache License\nVersion 2.0, January 2004\n"
      + "http://www.apache.org/licenses/\n\nTERMS AND CONDITIONS\n\n1. Definitions.\n\nEND OF TERMS AND CONDITIONS\n\n"
      + "APPENDIX: How to apply the Apache License to your work.\n\nCopyright [yyyy] [name of copyright owner]\n";

  /**
   * A copy of {@link #STANDARD_APACHE} as a jar may carry it: wrapped and indented in its own way, with https:// for
   * http://, and without the appendix.
   */
  private static final String APACHE_COPY = "\uFEFF                 Apache License\r\n           Version 2.0, January 2004"
      + "\r\n        https://www.apache.org/licenses/\r\n\r\n   TERMS AND\r\n   CONDITIONS\r\n\r\n   1. Definitions."
      + "\r\n\r\n   END OF TERMS AND CONDITIONS\r\n";

  /**
   * A copy of a standard text of license-texts/ in the licenses/ of an item of bundled.json is left out, and its id
   * returned. A text that only looks like one (it names a holder) comes as it is.
   */
  @Test
  public void copiesOfStandardTextsAreLeftOut() throws IOException {
    committed("license-texts/Apache-2.0.txt", STANDARD_APACHE);
    committed("license-texts/same.txt", "same as Apache-2.0\n");
    String named = STANDARD_APACHE.replace("[yyyy] [name of copyright owner]", "2020 Someone");
    keptForLaunch4j("LICENSE-2.0.txt", APACHE_COPY);
    keptForLaunch4j("NOTICE.txt", "launch4j notice");
    keptForLaunch4j("w32api/LICENSE", named);

    Set<String> leftOut = write(out, windows(manifest()), cache, repo, List.of(), List.of(LAUNCH4J));

    assertEquals(Set.of("Apache-2.0"), leftOut);
    assertEquals(List.of("bin/licenses/launch4j/NOTICE.txt", "bin/licenses/launch4j/w32api/LICENSE"), files());
    assertEquals(named, Files.readString(out.resolve("bin/licenses/launch4j/w32api/LICENSE")));
  }

  /**
   * A folder in lib/licenses/ is named after the artifact id alone, so modules of two groups with one artifact id would
   * share it, and one's text would pass for the other's: org.jetbrains:annotations (Apache 2.0) and
   * com.google.code.findbugs:annotations (LGPL), in either order. That fails, naming both, before anything is
   * written; so do folder names that differ only in case, which are one folder on Windows.
   */
  @Test
  public void jarsOfTwoModulesThatWouldShareAFolderFail() throws IOException {
    Licenses.LibraryJar jetbrains = library("annotations-13.0.jar", "org.jetbrains:annotations", "annotations",
        List.of("The Apache Software License, Version 2.0"), true, "org/jetbrains/annotations/NotNull.class", "c");
    Licenses.LibraryJar findbugs = library("annotations-3.0.1.jar", "com.google.code.findbugs:annotations", "annotations",
        List.of("GNU Lesser Public License"), true, "edu/umd/cs/findbugs/annotations/NonNull.class", "c");
    Licenses.LibraryJar upper = library("jSVGIcon-1.6.jar", "io.github.bweng20:jSVGIcon", "jSVGIcon",
        List.of("unlicense"), true, "META-INF/LICENSE", "unlicense");
    Licenses.LibraryJar lower = library("jsvgicon-2.0.jar", "org.example:jsvgicon", "jsvgicon", List.of("MIT"), true,
        "META-INF/LICENSE", "mit");

    for (List<Licenses.LibraryJar> jars : List.of(List.of(jetbrains, findbugs), List.of(findbugs, jetbrains))) {
      IllegalStateException e = assertThrows(IllegalStateException.class,
          () -> write(out, linux(manifest()), cache, repo, jars));

      assertTrue(e.getMessage(), e.getMessage().endsWith(":\n  lib/licenses/annotations: annotations-13.0.jar"
          + " (org.jetbrains:annotations), annotations-3.0.1.jar (com.google.code.findbugs:annotations)"));
      assertFalse(Files.exists(out));
    }
    IllegalStateException e = assertThrows(IllegalStateException.class,
        () -> write(out, linux(manifest()), cache, repo, List.of(upper, lower)));
    assertTrue(e.getMessage(), e.getMessage().endsWith(":\n  lib/licenses/jsvgicon: jSVGIcon-1.6.jar"
        + " (io.github.bweng20:jSVGIcon), jsvgicon-2.0.jar (org.example:jsvgicon)"));
  }

  /** The start of the failure that names the folders of license texts that are not for what they keep. */
  private static final String NOT_FOR_WHAT_THEY_KEEP = "These folders of license texts are not for what they keep:"
      + " those of lib/licenses/ are for the jars of lib/ and the libraries of components.json, those of"
      + " FragPipe-GUI/licenses/ for the other components of components.json, and those of the licenses/ beside an item"
      + " of bundled.json for that item; move each to the folder named, or delete it:\n";

  /**
   * A folder of lib/licenses/ is for a jar of lib/ or a library of components.json, a folder of FragPipe-GUI/licenses/
   * for a tool of components.json, and a folder of bin/licenses/ for an item of bundled.json beside it (launch4j). Any
   * other folder of lib/licenses/ fails the package, named: the texts of a library that lib/ no longer holds,
   * FragPipe's own (now COPYING, at the root), and a folder named in another case than its library's, which the
   * Windows package would take as the library's and the Linux package would not, named with the library's folder.
   */
  @Test
  public void repositoryFolderOfNoLibraryToolOrItemFails() throws IOException {
    keptForLibrary("jsch/LICENSE.txt", "revised bsd");
    keptForLibrary("hipparchus/LICENSE.txt", "apache");
    keptForLibrary("jsvgicon/LICENSE", "unlicense");
    keptForLibrary("batmass-io/LICENSE", "a library component's");
    keptForTool("fragviz/" + Licenses.THIRD_PARTY_LIST, "a tool's");
    keptForLaunch4j("LICENSE.txt", "a bundled item's");

    Licenses.checkRepositoryFolders(repo, List.of("jsch", "hipparchus", "jsvgicon", "batmass-io"), List.of("fragviz"),
        List.of(LAUNCH4J));
    keptForLibrary("fragpipe/gpl-3.0.txt", "gpl");
    IllegalStateException e = assertThrows(IllegalStateException.class, () -> Licenses.checkRepositoryFolders(repo,
        List.of("jsch", "hipparchus-core", "jSVGIcon", "batmass-io"), List.of("fragviz"), List.of(LAUNCH4J)));

    assertEquals(NOT_FOR_WHAT_THEY_KEEP
        + "  lib/licenses/fragpipe\n"
        + "  lib/licenses/hipparchus\n"
        + "  lib/licenses/jsvgicon (the folder is lib/licenses/jSVGIcon)", e.getMessage());
  }

  /**
   * The repository keeps the texts of a library, a tool or an item in one place, which the package takes them from:
   * a library's folder left in FragPipe-GUI/licenses/, a tool's in lib/licenses/ or bin/licenses/, or launch4j's in
   * FragPipe-GUI/licenses/ would come to no package, or to the wrong place in it. Each fails, named with the folder in
   * which it belongs, all in one message.
   */
  @Test
  public void repositoryFolderInTheWrongPlaceFailsNamingWhereItBelongs() throws IOException {
    keptForTool("jsch/LICENSE.txt", "revised bsd");
    keptForTool("launch4j/LICENSE.txt", "mit");
    keptForTool("ptmprophet-rs/" + Licenses.THIRD_PARTY_LIST, "a tool's");
    keptForLibrary("commons-math3/LICENSE.txt", "apache");
    keptForLibrary("fragviz/" + Licenses.THIRD_PARTY_LIST, "a tool's");
    keptForLaunch4j("LICENSE.txt", "mit");
    committed("bin/licenses/ptmprophet-rs/" + Licenses.THIRD_PARTY_LIST, "a tool's");

    IllegalStateException e = assertThrows(IllegalStateException.class, () -> Licenses.checkRepositoryFolders(repo,
        List.of("jsch", "commons-math3"), List.of("ptmprophet-rs", "fragviz"), List.of(LAUNCH4J)));

    assertEquals(NOT_FOR_WHAT_THEY_KEEP
        + "  FragPipe-GUI/licenses/jsch (the folder is lib/licenses/jsch)\n"
        + "  FragPipe-GUI/licenses/launch4j (the folder is bin/licenses/launch4j)\n"
        + "  bin/licenses/ptmprophet-rs (the folder is FragPipe-GUI/licenses/ptmprophet-rs)\n"
        + "  lib/licenses/fragviz (the folder is FragPipe-GUI/licenses/fragviz)", e.getMessage());
  }

  /** components.json with ptmprophet-rs, a tool, and batmass-io, a Java library; their zips are not read. */
  private static final String TOOL_AND_LIBRARY =
      manifest(linuxEntry("ptmprophet-rs", "0.1.0", "a".repeat(64)), batmassIoEntry("b".repeat(64)));

  /**
   * components.json tells which of its components are libraries, whose texts the repository keeps in lib/licenses/,
   * beside those of the jars of lib/, and which are tools, whose texts it keeps in FragPipe-GUI/licenses/: kept so,
   * batmass-io's, ptmprophet-rs's and jsch's pass the check. batmass-io's folder in FragPipe-GUI/licenses/ and
   * ptmprophet-rs's in lib/licenses/ fail, each named with the folder in which it belongs.
   */
  @Test
  public void componentsFoldersBelongInLibLicensesForALibraryAndFragPipeGuiLicensesForATool() throws IOException {
    Components components = Components.parse(TOOL_AND_LIBRARY);
    keptForLibrary("batmass-io/" + Licenses.THIRD_PARTY_LIST, "a library's");
    keptForLibrary("jsch/LICENSE.txt", "revised bsd");
    keptForTool("ptmprophet-rs/" + Licenses.THIRD_PARTY_LIST, "a tool's");
    keptForLaunch4j("LICENSE.txt", "mit");

    Licenses.checkRepositoryFolders(repo, List.of("jsch"), components, List.of(LAUNCH4J));
    keptForTool("batmass-io/LICENSE", "a library's, among the tools'");
    keptForLibrary("ptmprophet-rs/LICENSE", "a tool's, among the libraries'");
    IllegalStateException e = assertThrows(IllegalStateException.class,
        () -> Licenses.checkRepositoryFolders(repo, List.of("jsch"), components, List.of(LAUNCH4J)));

    assertEquals(NOT_FOR_WHAT_THEY_KEEP
        + "  FragPipe-GUI/licenses/batmass-io (the folder is lib/licenses/batmass-io)\n"
        + "  lib/licenses/ptmprophet-rs (the folder is FragPipe-GUI/licenses/ptmprophet-rs)", e.getMessage());
  }

  /**
   * The repository keeps a component's texts in a folder named after it: a library's in lib/licenses/, where the
   * package has them, and a tool's in FragPipe-GUI/licenses/.
   */
  @Test
  public void keptFolderOfALibraryIsInLibLicensesAndOfAToolInFragPipeGuiLicenses() {
    Components components = Components.parse(TOOL_AND_LIBRARY);

    assertEquals("lib/licenses/batmass-io",
        Licenses.keptFolder("batmass-io", components.libraryNames().contains("batmass-io")));
    assertEquals("FragPipe-GUI/licenses/ptmprophet-rs",
        Licenses.keptFolder("ptmprophet-rs", components.libraryNames().contains("ptmprophet-rs")));
  }

  /** An updater beside fragpipe.exe, in both packages, whose texts the repository keeps in bin/licenses/updater/. */
  private static final Bundled.Item UPDATER = new Bundled.Item("Updater", "runtime", List.of("windows", "linux"),
      "bin/updater", "1.0", "MIT", null, "updater", List.of());

  /** Unimod's tables, in both packages, whose texts the repository keeps in resources/unimod/licenses/unimod/. */
  private static final Bundled.Item UNIMOD = new Bundled.Item("Unimod", "data", List.of("windows", "linux"),
      "resources/unimod/unimod.xml", null, "LicenseRef-DSL", null, "unimod", List.of());

  /**
   * Items of bundled.json in one folder share the licenses/ there, a folder for each: launch4j's and the updater's in
   * bin/licenses/. An item in another folder has the licenses/ of its own folder: Unimod's tables, in
   * resources/unimod/licenses/. Each item's texts come with the packages that hold it, and a folder of one item in the
   * licenses/ of another fails, named with the folder in which it belongs.
   */
  @Test
  public void itemsInOneFolderShareItsLicensesFolder() throws IOException {
    keptForLaunch4j("LICENSE.txt", "mit");
    committed(UPDATER.licensesFolder() + "/LICENSE", "updater license");
    committed(UNIMOD.licensesFolder() + "/LICENSE.txt", "dsl");
    List<Bundled.Item> items = List.of(LAUNCH4J, UPDATER, UNIMOD);

    Licenses.checkRepositoryFolders(repo, List.of(), List.of(), items);
    write(out, linux(manifest()), cache, repo, List.of(), items);
    assertEquals(List.of("bin/licenses/updater/LICENSE", "resources/unimod/licenses/unimod/LICENSE.txt"), files());
    committed("resources/unimod/licenses/launch4j/LICENSE.txt", "mit");
    IllegalStateException e = assertThrows(IllegalStateException.class,
        () -> Licenses.checkRepositoryFolders(repo, List.of(), List.of(), items));

    assertEquals(NOT_FOR_WHAT_THEY_KEEP + "  resources/unimod/licenses/launch4j (the folder is bin/licenses/launch4j)",
        e.getMessage());
  }

  /** A second head of launch4j beside fragpipe.exe, in the Windows package, whose texts are launch4j's. */
  private static final Bundled.Item LAUNCH4J_CONSOLE = new Bundled.Item("Windows console launcher (launch4j)",
      "runtime", List.of("windows"), "bin/fragpipe-console.exe", "3.50", "MIT", null, "launch4j", List.of());

  /**
   * Items in one folder may name one folder of texts, as two heads of launch4j in bin/ name bin/licenses/launch4j/.
   * The package that holds both takes those texts once, which is no clash of two texts on one path, and the check
   * takes the folder as theirs.
   */
  @Test
  public void itemsThatShareAFolderOfTextsTakeItOnce() throws IOException {
    keptForLaunch4j("LICENSE.txt", "mit");
    keptForLaunch4j("MinGW.LICENSE.txt", "public domain");
    List<Bundled.Item> items = List.of(LAUNCH4J, LAUNCH4J_CONSOLE);

    Licenses.checkRepositoryFolders(repo, List.of(), List.of(), items);
    write(out, windows(manifest()), cache, repo, List.of(), items);

    assertEquals(List.of("bin/licenses/launch4j/LICENSE.txt", "bin/licenses/launch4j/MinGW.LICENSE.txt"), files());
  }

  /**
   * The folders in which the repository keeps license texts hold folders only: a text at the root of lib/licenses/,
   * FragPipe-GUI/licenses/ or bin/licenses/ covers nothing, so a file there fails the check, named, whatever the folders
   * hold. No package takes it, even unchecked.
   */
  @Test
  public void fileAtTheRootOfAFolderOfKeptTextsFails() throws IOException {
    keptForLibrary("LICENSE-2.0.txt", FULL_APACHE_LICENSE);
    keptForLibrary("README.md", "about these folders");
    keptForLibrary("jsch/LICENSE.txt", "revised bsd");
    keptForLibrary("hipparchus/LICENSE.txt", "of a library that lib/ no longer holds");
    keptForTool("README.md", "about these folders");
    committed("bin/licenses/LICENSE.txt", "mit");
    keptForLaunch4j("LICENSE.txt", "mit");

    IllegalStateException e = assertThrows(IllegalStateException.class,
        () -> Licenses.checkRepositoryFolders(repo, List.of("jsch"), List.of(), List.of(LAUNCH4J)));
    write(out, Components.parse(manifest()).resolve(Platform.WINDOWS, Edition.ACADEMIC), cache, repo,
        List.of(), List.of(LAUNCH4J));

    assertEquals("The folders in which the repository keeps license texts hold folders only, one for each library of"
        + " lib/, tool or item of bundled.json whose texts they keep; put each of these files in the folder of what it"
        + " covers, or delete it:\n"
        + "  FragPipe-GUI/licenses/README.md\n"
        + "  bin/licenses/LICENSE.txt\n"
        + "  lib/licenses/LICENSE-2.0.txt\n"
        + "  lib/licenses/README.md", e.getMessage());
    assertEquals(List.of("bin/licenses/launch4j/LICENSE.txt"), files());
  }

  /**
   * The repository need not hold every folder of kept texts: one that holds none of them, or lib/licenses/ alone,
   * passes the check, and the folders it does hold are still checked.
   */
  @Test
  public void repositoryThatHoldsOnlySomeFoldersOfKeptTextsPasses() throws IOException {
    Licenses.checkRepositoryFolders(repo, List.of("jsch"), List.of("ptmprophet-rs"), List.of(LAUNCH4J));
    keptForLibrary("jsch/LICENSE.txt", "revised bsd");
    Licenses.checkRepositoryFolders(repo, List.of("jsch"), List.of("ptmprophet-rs"), List.of(LAUNCH4J));
    keptForLibrary("hipparchus/LICENSE.txt", "of a library that lib/ no longer holds");
    IllegalStateException e = assertThrows(IllegalStateException.class,
        () -> Licenses.checkRepositoryFolders(repo, List.of("jsch"), List.of("ptmprophet-rs"), List.of(LAUNCH4J)));

    assertEquals(NOT_FOR_WHAT_THEY_KEEP + "  lib/licenses/hipparchus", e.getMessage());
  }

  /** The repository's bundled.json. */
  private static List<Bundled.Item> repositoryBundled() throws IOException {
    return Bundled.parse(Files.readString(GitWorkTree.repository().resolve("bundled.json")));
  }

  /**
   * The folders in which the repository keeps license texts, relative to its root: lib/licenses/,
   * FragPipe-GUI/licenses/, and the licenses/ folder beside each item of {@code bundled} that names a folder of texts.
   */
  private static List<String> keptRoots(List<Bundled.Item> bundled) {
    List<String> roots = new ArrayList<>(List.of(Licenses.LIBRARY_LICENSES, Licenses.TOOL_LICENSES));
    bundled.stream().map(Bundled.Item::licensesFolder).filter(Objects::nonNull)
        .map(folder -> folder.substring(0, folder.lastIndexOf('/'))).distinct().forEach(roots::add);
    return roots;
  }

  /** Every file in {@code folder} of {@code repository}, relative to the repository, sorted. */
  private static List<String> repositoryFiles(Path repository, String folder) throws IOException {
    try (Stream<Path> paths = Files.walk(repository.resolve(folder))) {
      return paths.filter(Files::isRegularFile).map(file -> repository.relativize(file).toString().replace('\\', '/'))
          .sorted().toList();
    }
  }

  /**
   * The repository keeps no copy of a standard text of its license-texts/ in lib/licenses/, FragPipe-GUI/licenses/ or
   * bin/licenses/: the package would leave it out.
   */
  @Test
  public void repositoryKeepsNoCopyOfAStandardText() throws IOException {
    Path repository = GitWorkTree.repository();
    LicenseTexts standards = new LicenseTexts(repository.resolve(LicenseTexts.FOLDER));
    List<String> copies = new ArrayList<>();
    for (String root : keptRoots(repositoryBundled())) {
      for (String file : repositoryFiles(repository, root)) {
        String id = standards.copyOf(Files.readAllBytes(repository.resolve(file)));
        if (id != null) {
          copies.add(file + " (" + id + ")");
        }
      }
    }
    assertEquals(List.of(), copies);
  }

  /** A Maven library's folder is its artifact id; a jar that is no Maven module, its file name without the version. */
  @Test
  public void libraryFolderIsTheArtifactIdOrTheJarNameWithoutVersion() {
    assertEquals("hipparchus-core", Licenses.libraryFolder(
        new MasterLicense.Library("org.hipparchus:hipparchus-core", "1.8", List.of(), null)));
    assertEquals("batmass-io", Licenses.libraryFolder(MasterLicense.Library.ofJar("batmass-io-1.38.0.jar")));
  }

  /** The Linux and the Windows package are built one after the other in one run. */
  @Test
  public void filesLeftFromAnEarlierRunAreRemoved() throws IOException {
    Path stale = out.resolve("lib/licenses/old-library/LICENSE");
    Files.createDirectories(stale.getParent());
    Files.writeString(stale, "from the other platform");
    committed("LICENSE", "fragpipe license");

    write(out, linux(manifest()), cache, repo, List.of());

    assertEquals(List.of("LICENSE"), files());
  }

  /**
   * The repository holds FragPipe's license files at its root, LICENSE and COPYING (the GPL text); git tracks no
   * licenses/ there (PinnedFoldersTest). It keeps the other texts at their path in the package, but for the tools':
   * the list of the libraries in lib/ and launch4j's in bin/licenses/launch4j/, beside fragpipe.exe; the tools' (the
   * lists of what a tool bundles) are in FragPipe-GUI/licenses/, as fetchTools replaces each tool's folder. The texts
   * the list of the libraries is made from are in lib/licenses/, which no package holds. These folders hold folders
   * only, no file at their root, and each folder holds a file; lib/licenses/ holds no tool's or item's folder,
   * FragPipe-GUI/licenses/ only tools' folders, and bin/licenses/ only launch4j's. A package without components (the
   * tests run before fetchTools), whose lib/ holds the jars the list was made for, takes FragPipe's at its top, the
   * list as the repository keeps it, launch4j's on Windows, and no tool's, which come only with the tool. Whether the
   * list was made for the jars of lib/, and each folder of lib/licenses/ belongs to one, these tests cannot tell, since
   * they do not resolve the GUI's jars: writeLicensesWindows and writeLicensesLinux check the list.
   */
  @Test
  public void repositoryHoldsFragPipesLibraryComponentAndBundledLicenses() throws IOException {
    Path repository = GitWorkTree.repository();
    String json = Files.readString(repository.resolve("components.json"));
    Components components = Components.parse(json);
    List<String> tools = components.names().stream().filter(name -> !components.libraryNames().contains(name)).toList();
    List<Bundled.Item> bundled = repositoryBundled();
    List<String> items = bundled.stream().map(Bundled.Item::licenses).filter(Objects::nonNull).toList();
    // the jars' folders, which these tests cannot resolve: those of lib/licenses/ that are no tool's or item's
    List<String> jarFolders = new ArrayList<>();
    try (Stream<Path> paths = Files.list(repository.resolve(Licenses.LIBRARY_LICENSES))) {
      paths.filter(Files::isDirectory).map(folder -> folder.getFileName().toString())
          .filter(name -> !tools.contains(name) && !items.contains(name)).forEach(jarFolders::add);
    }
    List<String> roots = keptRoots(bundled);
    List<String> folders = new ArrayList<>();
    for (String root : roots) {
      try (Stream<Path> paths = Files.list(repository.resolve(root))) {
        paths.filter(Files::isDirectory).map(folder -> root + "/" + folder.getFileName()).forEach(folders::add);
      }
    }
    JsonObject manifest = JsonParser.parseString(json).getAsJsonObject();
    manifest.add("components", new JsonArray());
    manifest.remove("listing");

    // the jars the list was made for, by their file names, which is all the package build reads of them for the list;
    // a checkout without the list (third-party-licenses.py, which makes it, runs gradle, and so these tests) is taken
    // as one whose lib/ holds no jars, while its package build fails
    Set<String> jarNames = Licenses.listedJars(repository);
    List<Licenses.LibraryJar> listed = new ArrayList<>();
    for (String jar : jarNames == null ? Set.<String>of() : jarNames) {
      listed.add(new Licenses.LibraryJar(jar, null, Path.of(jar), List.of(), false));
    }

    assertEquals(List.of("lib/licenses", "FragPipe-GUI/licenses", "bin/licenses"), roots);
    Licenses.checkRepositoryFolders(repository, jarFolders, components, bundled);
    for (Platform platform : Platform.values()) {
      List<String> expected = new ArrayList<>(List.of("COPYING", "LICENSE"));
      if (jarNames != null) {
        expected.add(Licenses.LIBRARY_LIST);
      }
      for (Bundled.Item item : Bundled.on(bundled, platform)) {
        if (item.licensesFolder() != null) {
          expected.addAll(repositoryFiles(repository, item.licensesFolder()));
        }
      }
      expected.sort(null);

      write(out, Components.parse(manifest.toString()).resolve(platform, Edition.ACADEMIC), cache, repository,
          listed, bundled);

      assertEquals(platform.id, expected, files());
      assertEquals(platform.id, platform == Platform.WINDOWS, files().contains("bin/licenses/launch4j/NOTICE.txt"));
      if (jarNames != null) {
        assertEquals(platform.id, Files.readString(repository.resolve(Licenses.LIBRARY_LIST)),
            Files.readString(out.resolve(Licenses.LIBRARY_LIST)));
      }
    }
    // each folder holds a file: none is left empty, as git, which tracks files only, would not keep it
    List<String> foldersWithAFile = new ArrayList<>();
    for (String root : roots) {
      for (String file : repositoryFiles(repository, root)) {
        String relative = file.substring(root.length() + 1);
        foldersWithAFile.add(root + "/" + relative.substring(0, relative.indexOf('/')));
      }
    }
    assertEquals(folders.stream().sorted().toList(), foldersWithAFile.stream().distinct().sorted().toList());
  }

  @Test
  public void noticesThatLicensesRequireAreBesideTheirComponents() throws IOException {
    // these statements were notes of components.json, which no list prints now; the files beside each component keep
    // what its terms ask: msfragger's lists (jar.py) RawFileReader's
    for (String platform : List.of("windows", "linux")) {
      String msfragger = Files.readString(Path.of("../licenses/msfragger/" + platform + "/" + Licenses.THIRD_PARTY_LIST),
          StandardCharsets.UTF_8).replaceAll("\\s+", " ");
      assertTrue(platform, msfragger.contains(
          "Copyright © 2016 by Thermo Fisher Scientific, Inc. All rights reserved."));
      assertTrue(platform, msfragger.contains("users of FragPipe may not redistribute RawFileReader"));
      assertTrue(platform, msfragger.contains("Its license is the document ext/thermo/License.doc"));
    }
  }
}
