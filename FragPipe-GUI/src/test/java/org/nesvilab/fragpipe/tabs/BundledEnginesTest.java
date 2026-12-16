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

package org.nesvilab.fragpipe.tabs;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertTrue;

import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.List;
import java.util.concurrent.TimeUnit;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import org.apache.maven.artifact.versioning.DefaultArtifactVersion;
import org.junit.Assume;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.PlatformBinary;
import org.nesvilab.fragpipe.cmd.CmdMsfragger;
import org.nesvilab.fragpipe.tabs.TabConfig.ToolBins;
import org.nesvilab.fragpipe.tools.denovo.FragNovoLocal;
import org.nesvilab.fragpipe.tools.fragcast.FragCast;
import org.nesvilab.fragpipe.tools.fragdia.FragDia;
import org.nesvilab.fragpipe.tools.fragger.Msfragger.Version;
import org.nesvilab.fragpipe.tools.probe.RustProbe.VersionLine;
import org.nesvilab.utils.OsUtils;

/**
 * FragPipe comes with MSFragger, IonQuant, diaTracer, FragDIA, FragNovo and FragCast, each in an academic and a
 * commercial build: nothing downloads them, and FragPipe looks for them only in tools/engines/&lt;name&gt; of the
 * installation. So components.json has to pin each of them for both platforms and both editions, and the tools/ that
 * fetchTools fills, as it fills each package's, has to hold the pinned version where FragPipe looks. Gradle runs
 * fetchTools before the tests.
 */
public class BundledEnginesTest {

  /** The engines of both editions, by their names in components.json. */
  private static final List<String> ENGINES = List.of("msfragger", "ionquant", "diatracer", "fragdia", "fragnovo",
      "fragcast");

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private final FragpipeLocations locations = FragpipeLocations.get();
  private final String tools = locations.getDirTools().toString();

  @Test
  public void componentsJsonPinsEachEngineForBothPlatformsAndBothEditions() throws IOException {
    for (String engine : ENGINES) {
      JsonObject c = component(engine);
      assertNotNull(engine + " is not pinned in " + locations.getPathComponents(), c);
      assertEquals(engine, "engines", c.get("category").getAsString());
      assertTrue(engine + " is not unpacked into tools/engines/" + engine,
          !c.has("dest") || c.get("dest").getAsString().equals("tools/engines/" + engine));
      for (String edition : List.of("academic", "commercial")) {
        assertTrue(engine + " has no " + edition + " assets",
            c.has("editions") && c.getAsJsonObject("editions").has(edition));
        JsonObject assets = c.getAsJsonObject("editions").getAsJsonObject(edition).getAsJsonObject("assets");
        for (String platform : List.of("windows", "linux")) {
          assertTrue(engine + " has no " + edition + " asset for " + platform,
              assets.has("any") || assets.has(platform));
        }
      }
    }
  }

  /** The version in the engine's file name is the one components.json pins, of either edition. */
  @Test
  public void theConfigTabFindsThePinnedVersionOfEachEngine() {
    ToolBins bins = TabConfig.findBins(tools);

    assertPinned("msfragger", TabConfig.MSFRAGGER_JAR, bins.msfragger);
    assertPinned("ionquant", TabConfig.IONQUANT_JAR, bins.ionquant);
    assertPinned("diatracer", TabConfig.DIATRACER_BIN, bins.diatracer);
  }

  /**
   * FragDIA, FragNovo and FragCast have the same file name in every version and in both editions, so only the binary
   * can say which it is: its -V prints the version, with -Commercial after it in the commercial build, and that version
   * is the one components.json pins. They ship for Windows and Linux only.
   */
  @Test
  public void eachFixedNameEngineReportsThePinnedVersion() throws Exception {
    Assume.assumeTrue("FragDIA, FragNovo and FragCast ship for Windows and Linux only",
        OsUtils.isWindows() || OsUtils.isUnix());

    assertReportsPinnedVersion("fragdia", FragDia.BIN, FragDia.VERSION_LINE);
    assertReportsPinnedVersion("fragnovo", FragNovoLocal.BIN, FragNovoLocal.VERSION_LINE);
    assertReportsPinnedVersion("fragcast", FragCast.BIN, FragCast.VERSION_LINE);
  }

  /**
   * The Config tab's probe of FragDIA, FragNovo and FragCast reads the pinned version and the build the edition's
   * packages carry: the academic one in FragPipe, which is valid without a license file, and the commercial one in
   * FragPipePlus.
   */
  @Test
  public void eachFixedNameEngineIsProbedAsTheEditionsBuild() throws Exception {
    Assume.assumeTrue("FragDIA, FragNovo and FragCast ship for Windows and Linux only",
        OsUtils.isWindows() || OsUtils.isUnix());

    assertProbed("fragdia", FragDia.BIN, FragDia::getVersion);
    assertProbed("fragnovo", FragNovoLocal.BIN, FragNovoLocal::getVersion);
    assertProbed("fragcast", FragCast.BIN, FragCast::getVersion);
  }

  /** Each platform's MSFragger zip holds that platform's Thermo reader, which reads .raw files for every tool. */
  @Test
  public void theThermoReaderOfThisPlatformComesWithMsfragger() {
    String msfragger = TabConfig.findBins(tools).msfragger;
    assertFalse("No MSFragger in " + TabConfig.engineFolder(tools, "msfragger"), msfragger.isEmpty());

    assertEquals(TabConfig.engineFolder(tools, "msfragger").resolve("ext").resolve("thermo"),
        norm(CmdMsfragger.searchExtLibsThermo(List.of(Paths.get(msfragger)), OsUtils.isWindows())));
  }

  /**
   * The Bruker timsdata library comes with MSFragger, for both platforms, in tools/engines/msfragger/ext/bruker,
   * where MSFragger's and diaTracer's commands find it. FragViz has to find it there too: 0.4.3 is the first
   * FragViz that looks in tools/engines/msfragger. FragViz 0.4.2 looked only in tools/MSFragger-&lt;version&gt;,
   * where FragPipe used to download MSFragger, so it found no library and could not read .d files. This test checks
   * only the FragViz version that components.json pins; it does not run FragViz, whose own tests check its lookup.
   */
  @Test
  public void brukerLibraryComesWithMsfraggerAndThePinnedFragVizLooksForItThere() {
    String msfragger = TabConfig.findBins(tools).msfragger;
    assertFalse("No MSFragger in " + TabConfig.engineFolder(tools, "msfragger"), msfragger.isEmpty());
    Path bruker = CmdMsfragger.searchExtLibsBruker(List.of(Paths.get(msfragger)));

    assertEquals(TabConfig.engineFolder(tools, "msfragger").resolve("ext").resolve("bruker"), norm(bruker));
    assertNotNull("No Windows timsdata library in " + bruker, CmdMsfragger.findBrukerTimsdataLib(bruker, true));
    assertNotNull("No Linux timsdata library in " + bruker, CmdMsfragger.findBrukerTimsdataLib(bruker, false));
    String fragviz = locations.componentVersion("fragviz");
    assertTrue("components.json pins FragViz " + fragviz + ", which does not look in tools/engines/msfragger",
        !"N/A".equals(fragviz)
            && new DefaultArtifactVersion(fragviz).compareTo(new DefaultArtifactVersion("0.4.3")) >= 0);
  }

  /**
   * Runs the engine's binary for this platform with -V: the line the Config tab's probe reads the version from
   * ({@link VersionLine}) gives the pinned version.
   */
  private void assertReportsPinnedVersion(String engine, PlatformBinary bin, Pattern versionLine) throws Exception {
    Path binary = locations.path(bin.forThisPlatform());
    assertTrue("No " + engine + " at " + binary, Files.isRegularFile(binary));
    Path out = tmp.newFile(engine + "-V.txt").toPath();
    Process p = new ProcessBuilder(binary.toString(), "-V").redirectErrorStream(true).redirectOutput(out.toFile())
        .start();
    if (!p.waitFor(60, TimeUnit.SECONDS)) {
      p.destroyForcibly();
      throw new AssertionError(binary + " -V did not exit within 60 s");
    }
    List<String> lines = Files.readAllLines(out, StandardCharsets.UTF_8);
    assertEquals(binary + " -V printed " + lines, 0, p.exitValue());
    VersionLine version = VersionLine.find(lines, versionLine);
    assertNotNull(binary + " -V printed no line like " + versionLine + ": " + lines, version);
    assertEquals(binary + " -V printed " + lines, locations.componentVersion(engine), version.version);
  }

  private void assertProbed(String engine, PlatformBinary bin, TabConfig.EngineProbe probe) throws Exception {
    Path binary = locations.path(bin.forThisPlatform());
    Version v = probe.probe(binary);
    assertEquals(binary.toString(), locations.componentVersion(engine), v.version.toString());
    if (Edition.CURRENT.acceptsLicense(Edition.ACADEMIC_LICENSE)) {
      assertEquals(binary.toString(), Edition.ACADEMIC_LICENSE, v.license);
      assertTrue(binary.toString(), v.isValid);
    } else {
      assertEquals(binary.toString(), Edition.COMMERCIAL_LICENSE, v.license);
    }
  }

  private void assertPinned(String engine, Pattern pattern, String found) {
    assertFalse("No " + engine + " in " + TabConfig.engineFolder(tools, engine), found.isEmpty());
    Path file = Paths.get(found);
    assertEquals(engine, TabConfig.engineFolder(tools, engine), file.getParent());
    Matcher m = pattern.matcher(file.getFileName().toString());
    assertTrue(file.toString(), m.matches());
    assertEquals(file.toString(), locations.componentVersion(engine), m.group(2));
  }

  /** The entry of {@code name} in components.json, or null. */
  private JsonObject component(String name) throws IOException {
    JsonObject json = JsonParser.parseString(Files.readString(locations.getPathComponents())).getAsJsonObject();
    for (JsonElement e : json.getAsJsonArray("components")) {
      JsonObject c = e.getAsJsonObject();
      if (name.equals(c.get("name").getAsString())) {
        return c;
      }
    }
    return null;
  }

  private static Path norm(Path p) {
    return p == null ? null : p.toAbsolutePath().normalize();
  }
}
