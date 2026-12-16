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

package org.nesvilab.fragpipe;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertTrue;
import static org.junit.Assume.assumeTrue;

import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Set;
import java.util.TreeSet;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import java.util.zip.ZipFile;
import org.junit.AfterClass;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.cmd.CmdPercolator;
import org.nesvilab.fragpipe.cmd.CmdSaintExpress;
import org.nesvilab.fragpipe.cmd.CmdSkyline;
import org.nesvilab.fragpipe.messages.MissingAssetsException;
import org.nesvilab.fragpipe.tabs.TabDownstream.Mode;
import org.nesvilab.fragpipe.tools.skyline.Skyline;
import org.nesvilab.utils.OsUtils;

/**
 * The tools built by others that FragPipe bundles as they are (Percolator, Skyline and SAINTexpress)
 * come from their FragPipe-tools releases into tools/third-party, one folder per tool with no version in
 * its name, as the other tools come into tools/engines and tools/supporting. Gradle tests run after fetchTools, which
 * fills the repository's tools/ for this computer's platform, so each file the GUI asks for on this platform has to be
 * there: a path left pointing at the old third-party/ beside tools/ fails here and not in a user's run. A file of the
 * other platform has to be in that platform's release zip, checked when .tools-cache holds the zip.
 */
public class ThirdPartyLayoutTest {

  private static final String THIS_PLATFORM = OsUtils.isWindows() ? "windows" : "linux";
  private static final String OTHER_PLATFORM = OsUtils.isWindows() ? "linux" : "windows";

  private static boolean wasHeadless;

  /** A missing file would otherwise open the "Missing assets" dialog and hold the test run. */
  @BeforeClass
  public static void headless() {
    wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
  }

  @AfterClass
  public static void restore() {
    Fragpipe.headless = wasHeadless;
  }

  @Test
  public void percolatorIsInToolsThirdPartyForEachPlatform() throws IOException {
    assertInThirdParty(CmdPercolator.BIN.windows(), "percolator/windows/percolator.exe");
    assertInThirdParty(CmdPercolator.BIN.linux(), "percolator/linux/percolator");
  }

  /** Skyline runs on Windows only, but its release has one zip for both packages, so the Linux one carries it too. */
  @Test
  public void skylineRunnersAndReportTemplateAreInToolsThirdParty() throws IOException {
    assertInThirdParty(Arrays.asList(Skyline.SKYLINE_RUNNER, Skyline.SKYLINE_DAILY_RUNNER, CmdSkyline.REPORT_TEMPLATE),
        Arrays.asList("skyline/SkylineRunner.exe", "skyline/SkylineDailyRunner.exe", "skyline/fragpipe_report.skyr"));
  }

  @Test
  public void saintexpressIsInToolsThirdPartyForEachPlatformAndMode() throws IOException {
    assertInThirdParty(Arrays.asList(CmdSaintExpress.bin(Mode.SPECTRAL_COUNT).windows(),
            CmdSaintExpress.bin(Mode.INTENSITY).windows(), CmdSaintExpress.bin(Mode.SPECTRAL_COUNT).linux(),
            CmdSaintExpress.bin(Mode.INTENSITY).linux()),
        Arrays.asList("saintexpress/SAINTexpress-spc.exe", "saintexpress/SAINTexpress-int.exe",
            "saintexpress/SAINTexpress-spc", "saintexpress/SAINTexpress-int"));
  }

  /**
   * components.json pins each third-party tool without naming a folder for it, so fetchTools puts it in
   * tools/third-party/&lt;name&gt;; tools/third-party holds those folders and no other.
   */
  @Test
  public void toolsThirdPartyHoldsTheFolderOfEachThirdPartyComponent() throws IOException {
    Set<String> listed = new TreeSet<>();
    for (JsonObject c : thirdPartyComponents()) {
      assertFalse(c + " names its folder", c.has("path") || c.has("dest"));
      listed.add(c.get("name").getAsString());
    }
    Set<String> folders;
    try (Stream<Path> files = Files.list(thirdParty())) {
      folders = files.filter(Files::isDirectory).map(f -> f.getFileName().toString())
          .collect(Collectors.toCollection(TreeSet::new));
    }

    assertEquals(new TreeSet<>(Arrays.asList("percolator", "saintexpress", "skyline")), folders);
    assertEquals(folders, listed);
  }

  private static Path thirdParty() {
    return FragpipeLocations.get().getDirTools().resolve("third-party");
  }

  private static List<JsonObject> thirdPartyComponents() throws IOException {
    JsonObject manifest = JsonParser.parseString(Files.readString(FragpipeLocations.get().getPathComponents()))
        .getAsJsonObject();
    List<JsonObject> components = new ArrayList<>();
    for (JsonElement c : manifest.getAsJsonArray("components")) {
      if ("third-party".equals(c.getAsJsonObject().get("category").getAsString())) {
        components.add(c.getAsJsonObject());
      }
    }
    return components;
  }

  /**
   * The files in the release zip of the third-party tool {@code name} for {@code platform}, or its one zip for both,
   * as .tools-cache beside components.json keeps it; null if it is not there.
   */
  private static Set<String> zipFiles(String name, String platform) throws IOException {
    JsonObject component = thirdPartyComponents().stream().filter(c -> c.get("name").getAsString().equals(name))
        .findFirst().orElseThrow(() -> new AssertionError("components.json has no third-party tool " + name));
    JsonObject assets = component.getAsJsonObject("assets");
    JsonObject asset = assets.has(platform) ? assets.getAsJsonObject(platform) : assets.getAsJsonObject("any");
    assertNotNull(name + " has no " + platform + " asset", asset);
    Path zip = FragpipeLocations.get().getPathComponents().resolveSibling(".tools-cache")
        .resolve(asset.get("sha256").getAsString());
    if (!Files.isRegularFile(zip)) {
      return null;
    }
    try (ZipFile zf = new ZipFile(zip.toFile())) {
      return zf.stream().filter(e -> !e.isDirectory()).map(e -> e.getName())
          .collect(Collectors.toCollection(TreeSet::new));
    }
  }

  private static void assertInThirdParty(String asset, String expected) throws IOException {
    assertInThirdParty(Collections.singletonList(asset), Collections.singletonList(expected));
  }

  /**
   * Each asset names the file at its {@code expected} path in tools/third-party. A file of this platform's release
   * is found there; one of the other platform's is in that platform's zip.
   */
  private static void assertInThirdParty(List<String> assets, List<String> expected) throws IOException {
    assertEquals(expected.size(), assets.size());
    List<String> unchecked = new ArrayList<>();
    for (int i = 0; i < assets.size(); i++) {
      String asset = assets.get(i);
      String file = expected.get(i);
      assertTrue(asset + " does not name tools/third-party/" + file,
          glob(asset).matcher("tools/third-party/" + file).matches());
      String name = file.substring(0, file.indexOf('/'));
      String inZip = file.substring(file.indexOf('/') + 1);
      Set<String> ours = zipFiles(name, THIS_PLATFORM);
      assertNotNull("The " + THIS_PLATFORM + " zip of " + name + ", which gradlew fetchTools downloads, is not in"
          + " .tools-cache", ours);
      if (ours.contains(inZip)) {
        List<Path> found;
        try {
          found = FragpipeLocations.get().tryLocate(Stream.of(asset));
        } catch (MissingAssetsException e) {
          throw new AssertionError("Missing: " + e.getNotExisting());
        }
        assertEquals(asset, Collections.singletonList(thirdParty().resolve(file)), found);
        assertTrue(found.get(0) + " is not a file", Files.isRegularFile(found.get(0)));
      } else {
        Set<String> theirs = zipFiles(name, OTHER_PLATFORM);
        if (theirs == null) {
          unchecked.add(asset);
        } else {
          assertTrue(asset + ": " + inZip + " is in neither zip of " + name, theirs.contains(inZip));
        }
      }
    }
    assumeTrue("The " + OTHER_PLATFORM + " zips are not in .tools-cache, so these are not checked: " + unchecked,
        unchecked.isEmpty());
  }

  /** {@code asset}, whose '*' stands for any part of a file name, as a pattern. */
  private static Pattern glob(String asset) {
    return Pattern.compile(
        Arrays.stream(asset.split("\\*", -1)).map(Pattern::quote).collect(Collectors.joining("[^/]*")));
  }
}
