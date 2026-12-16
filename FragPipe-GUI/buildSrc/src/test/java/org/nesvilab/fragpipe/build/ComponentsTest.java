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

import com.google.gson.JsonArray;
import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import org.junit.Test;

/**
 * components.json pins every fetched tool. A package takes one platform and one edition of it: a
 * Windows package the {@code any} and {@code windows} assets, a Linux package the {@code any} and
 * {@code linux} assets.
 */
public class ComponentsTest {

  private static final String STORE = "\"schema\": 1, \"store\": \"https://github.com/Nesvilab/FragPipe-tools\"";

  private static final String PTMPROPHET_RS = "{\"name\": \"ptmprophet-rs\", \"category\": \"supporting\", \"version\": \"0.1.0\","
      + " \"license\": \"LGPL-3.0-or-later\", \"assets\": {"
      + " \"windows\": {\"name\": \"ptmprophet-rs-0.1.0-windows.zip\", \"sha256\": \"aa\"},"
      + " \"linux\": {\"name\": \"ptmprophet-rs-0.1.0-linux.zip\", \"sha256\": \"bb\"}},"
      + " \"exec\": [\"linux/ptmprophet-rs\"]}";

  private static final String MSBOOSTER = "{\"name\": \"msbooster\", \"category\": \"supporting\", \"version\": \"1.7.1\","
      + " \"license\": \"Apache-2.0\", \"assets\": {\"any\": {\"name\": \"msbooster-1.7.1.zip\", \"sha256\": \"cc\"}}}";

  private static String manifest(String... components) {
    return "{" + STORE + ", \"components\": [" + String.join(",", components) + "]}";
  }

  private static List<String> assetNames(Components.Resolved resolved) {
    return resolved.components().stream().flatMap(c -> c.assets().stream()).map(Components.Asset::name)
        .collect(Collectors.toList());
  }

  @Test
  public void windowsPackageTakesAnyAndWindowsAssets() {
    Components.Resolved resolved = Components.parse(manifest(PTMPROPHET_RS, MSBOOSTER)).resolve(Platform.WINDOWS, Edition.ACADEMIC);

    assertEquals(List.of("ptmprophet-rs-0.1.0-windows.zip", "msbooster-1.7.1.zip"), assetNames(resolved));
  }

  @Test
  public void linuxPackageTakesAnyAndLinuxAssets() {
    Components.Resolved resolved = Components.parse(manifest(PTMPROPHET_RS, MSBOOSTER)).resolve(Platform.LINUX, Edition.ACADEMIC);

    assertEquals(List.of("ptmprophet-rs-0.1.0-linux.zip", "msbooster-1.7.1.zip"), assetNames(resolved));
  }

  private static final String MSFRAGGER = "{\"name\": \"msfragger\", \"category\": \"engines\", \"version\": \"4.5-rc19\","
      + " \"license\": \"LicenseRef-MSFragger-Academic\", \"editions\": {"
      + " \"academic\": {\"assets\": {"
      + "   \"windows\": {\"name\": \"msfragger-4.5-rc19-windows.zip\", \"sha256\": \"11\"},"
      + "   \"linux\": {\"name\": \"msfragger-4.5-rc19-linux.zip\", \"sha256\": \"22\"}}},"
      + " \"commercial\": {\"assets\": {"
      + "   \"windows\": {\"name\": \"msfragger-commercial-4.5-rc19-windows.zip\", \"sha256\": \"33\"},"
      + "   \"linux\": {\"name\": \"msfragger-commercial-4.5-rc19-linux.zip\", \"sha256\": \"44\"}}}},"
      + " \"exec\": [\"ext/thermo/BatmassIoThermoServer\"]}";

  /** Entries without "editions" serve both editions. */
  @Test
  public void editionPicksItsOwnAssetsAndSharedEntriesServeBoth() {
    Components components = Components.parse(manifest(MSFRAGGER, MSBOOSTER));

    assertEquals(List.of("msfragger-4.5-rc19-linux.zip", "msbooster-1.7.1.zip"),
        assetNames(components.resolve(Platform.LINUX, Edition.ACADEMIC)));
    assertEquals(List.of("msfragger-commercial-4.5-rc19-windows.zip", "msbooster-1.7.1.zip"),
        assetNames(components.resolve(Platform.WINDOWS, Edition.COMMERCIAL)));
  }

  /**
   * The commercial build of an engine is under its commercial license, not under the academic one that the entry
   * names: an edition may name its own license, which the package's components.json and its license listing show.
   */
  @Test
  public void editionThatNamesItsOwnLicenseShipsUnderIt() {
    Components components = Components.parse(manifest(MSFRAGGER.replace("\"commercial\": {\"assets\"",
        "\"commercial\": {\"license\": \"LicenseRef-MSFragger-Commercial\", \"assets\"")));

    for (Platform platform : Platform.values()) {
      assertEquals("LicenseRef-MSFragger-Commercial", onlyLicense(components.resolve(platform, Edition.COMMERCIAL)));
      assertEquals("LicenseRef-MSFragger-Academic", onlyLicense(components.resolve(platform, Edition.ACADEMIC)));
    }
  }

  /**
   * An entry with one zip for both editions, such as FragNovo's models, may still come under another license in one
   * of them: its "editions" then name only that license, and both editions ship the entry's assets. An edition that
   * names assets beside the entry's is refused, as is an entry with neither.
   */
  @Test
  public void editionWithoutAssetsShipsTheEntrysUnderItsOwnLicense() {
    Components components = Components.parse(manifest(FRAGNOVO_MODELS.replace("\"assets\"",
        "\"editions\": {\"commercial\": {\"license\": \"LicenseRef-Nesvilab-Commercial\"}}, \"assets\"")));

    for (Platform platform : Platform.values()) {
      for (Edition edition : Edition.values()) {
        assertEquals(List.of("fragnovo-models-2026-10-01.zip"), assetNames(components.resolve(platform, edition)));
      }
      assertEquals("LicenseRef-Nesvilab-Commercial", onlyLicense(components.resolve(platform, Edition.COMMERCIAL)));
      assertEquals("LicenseRef-Nesvilab", onlyLicense(components.resolve(platform, Edition.ACADEMIC)));
    }
    String twice = FRAGNOVO_MODELS.replace("\"assets\"", "\"editions\": {\"commercial\": {\"assets\": {\"any\":"
        + " {\"name\": \"fragnovo-models-commercial-2026-10-01.zip\", \"sha256\": \"ff\"}}}}, \"assets\"");
    assertTrue(assertThrows(IllegalArgumentException.class, () -> Components.parse(manifest(twice))).getMessage()
        .contains("commercial edition names assets, and so does the entry"));
    String neither = MSFRAGGER.replace("\"academic\": {\"assets\": {", "\"academic\": {\"unused\": {");
    assertTrue(assertThrows(IllegalArgumentException.class, () -> Components.parse(manifest(neither))).getMessage()
        .contains("academic edition names no assets, nor does the entry"));
  }

  /**
   * Notes that hold for one platform's package are under its id in "platformNotes"; they come after the entry's and
   * its edition's notes in that package only, and stay out of the package's components.json, as notes do.
   */
  @Test
  public void platformNotesAreOnlyInTheirPlatformsPackage() {
    Components components = Components.parse(manifest(MSFRAGGER.replace("\"editions\": {", "\"notes\": \"Engine.\","
        + " \"platformNotes\": {\"windows\": [\"On Windows.\", \"Also on Windows.\"], \"linux\": \"On Linux.\"},"
        + " \"editions\": {").replace("\"commercial\": {\"assets\"", "\"commercial\": {\"notes\": \"Commercial.\","
        + " \"assets\"")));

    assertEquals(List.of("Engine.", "Commercial.", "On Windows.", "Also on Windows."),
        components.resolve(Platform.WINDOWS, Edition.COMMERCIAL).shipped().get(0).notes());
    assertEquals(List.of("Engine.", "On Linux."), components.resolve(Platform.LINUX, Edition.ACADEMIC).shipped().get(0)
        .notes());
    for (Platform platform : Platform.values()) {
      String json = components.resolve(platform, Edition.ACADEMIC).toJson();
      assertFalse(json, json.contains("platformNotes") || json.contains("On Linux.") || json.contains("On Windows."));
    }
  }

  /** "platformNotes" names each platform by its id, windows or linux; another key fails. */
  @Test
  public void platformNotesOfAnotherPlatformFail() {
    String entry = MSBOOSTER.replace("\"assets\"", "\"platformNotes\": {\"macos\": \"On macOS.\"}, \"assets\"");

    IllegalArgumentException e = assertThrows(IllegalArgumentException.class, () -> Components.parse(manifest(entry)));

    assertEquals("components.json: msbooster has platformNotes for macos; the platforms are windows and linux",
        e.getMessage());
  }

  /** The license of the one component of {@code resolved}, which its components.json and its listing agree on. */
  private static String onlyLicense(Components.Resolved resolved) {
    String license = JsonParser.parseString(resolved.toJson()).getAsJsonObject().getAsJsonArray("components").get(0)
        .getAsJsonObject().get("license").getAsString();
    assertEquals(license, resolved.shipped().get(0).license());
    return license;
  }

  /** The engines that come in an academic and a commercial build, by their names in components.json. */
  private static final List<String> LICENSED_ENGINES =
      List.of("msfragger", "ionquant", "diatracer", "fragdia", "fragnovo", "fragcast");

  /**
   * The repository's MSFragger, IonQuant, diaTracer, FragDIA, FragNovo and FragCast: the academic edition of each
   * under the one academic license of the suite, with FragNovo's client and models; the commercial edition of each
   * engine under its own commercial license, the first of its license expression.
   */
  @Test
  public void committedManifestLicensesEachEditionOfTheEngines() throws IOException {
    Components components = Components.parse(Files.readString(Path.of("../../components.json")));
    String suite = "LicenseRef-MSFragger-Suite-Academic";

    for (Platform platform : Platform.values()) {
      List<String> academic = components.resolve(platform, Edition.ACADEMIC).shipped().stream()
          .filter(c -> LICENSED_ENGINES.contains(c.name()) || c.name().startsWith("fragnovo-"))
          .map(c -> c.name() + " " + c.license()).toList();
      assertEquals(platform.toString(), List.of("fragcast " + suite, "fragnovo " + suite, "fragnovo-client " + suite,
          "fragnovo-models " + suite, "diatracer " + suite, "msfragger " + suite, "ionquant " + suite,
          "fragdia " + suite), academic);
      List<String> commercial = components.resolve(platform, Edition.COMMERCIAL).shipped().stream()
          .filter(c -> LICENSED_ENGINES.contains(c.name()))
          .map(c -> c.name() + " " + c.license().split(" ")[0]).toList();
      assertEquals(platform.toString(), List.of("fragcast LicenseRef-FragCast-Commercial",
          "fragnovo LicenseRef-FragNovo-Commercial", "diatracer LicenseRef-diaTracer-Commercial",
          "msfragger LicenseRef-MSFragger-Commercial", "ionquant LicenseRef-IonQuant-Commercial",
          "fragdia LicenseRef-FragDIA-Commercial"), commercial);
    }
  }

  /**
   * Each edition of an engine comes in zips of its own, named as FragPipe-tools publishes them:
   * &lt;name&gt;[-commercial]-&lt;version&gt;[-&lt;platform&gt;].zip. So FragCast's pretrained models, its "any" zip,
   * come in each edition's own zip, with that edition's binary.
   */
  @Test
  public void committedManifestGivesEachEditionOfAnEngineItsOwnZips() throws IOException {
    Components components = Components.parse(Files.readString(Path.of("../../components.json")));

    for (Platform platform : Platform.values()) {
      for (Edition edition : Edition.values()) {
        for (Components.ResolvedComponent c : components.resolve(platform, edition).components()) {
          if (!LICENSED_ENGINES.contains(c.name())) {
            continue;
          }
          String prefix = c.name() + (edition == Edition.COMMERCIAL ? "-commercial-" : "-") + c.version();
          for (Components.Asset asset : c.assets()) {
            assertTrue(platform + " " + edition + ": " + asset.name(),
                asset.name().equals(prefix + ".zip") || asset.name().equals(prefix + "-" + platform.id + ".zip"));
          }
          if (c.name().equals("fragcast")) {
            assertEquals(platform + " " + edition, List.of(prefix + ".zip", prefix + "-" + platform.id + ".zip"),
                c.assets().stream().map(Components.Asset::name).toList());
          }
        }
      }
    }
  }

  /**
   * FragPipe, the default build, fetches the academic tools, so the academic packages pin the sha256 of every asset.
   * An asset whose build is not released yet, such as a new commercial build, carries the placeholder
   * {@code <sha256>}, which is no pin, until updateTool sets the release that publishes it.
   */
  @Test
  public void committedManifestPinsEveryAssetOfTheAcademicPackages() throws IOException {
    Components components = Components.parse(Files.readString(Path.of("../../components.json")));

    for (Platform platform : Platform.values()) {
      for (Components.ResolvedComponent c : components.resolve(platform, Edition.ACADEMIC).components()) {
        for (Components.Asset asset : c.assets()) {
          assertTrue(platform + ": " + c.describe(asset) + " has sha256 " + asset.sha256(), asset.pinned());
        }
      }
    }
    assertFalse(new Components.Asset("fragdia-commercial-0.2.0-linux.zip", "<sha256>").pinned());
  }

  /**
   * FragPipe hands a commercial FragCast its license file through MSBooster's FragCastLicense parameter, and MSBooster
   * 1.8.0 stops on a parameter it does not know. So the commercial FragCast, once its release is pinned, comes with a
   * newer MSBooster. The academic FragCast is handed no license, so it runs with any MSBooster.
   */
  @Test
  public void committedManifestPinsTheCommercialFragCastWithAnMSBoosterThatHandsItTheLicense() throws IOException {
    Components components = Components.parse(Files.readString(Path.of("../../components.json")));

    for (Platform platform : Platform.values()) {
      List<Components.ResolvedComponent> commercial = components.resolve(platform, Edition.COMMERCIAL).components();
      boolean fragCastReleased = commercial.stream().filter(c -> c.name().equals("fragcast"))
          .allMatch(c -> c.assets().stream().allMatch(Components.Asset::pinned));
      String msbooster = commercial.stream().filter(c -> c.name().equals("msbooster")).findFirst().orElseThrow().version();
      assertTrue(platform + ": the commercial FragCast is pinned with MSBooster " + msbooster
              + ", which does not know FragCastLicense", !fragCastReleased || ToolUpdates.compare(msbooster, "1.8.0") > 0);
    }
  }

  private static final String BATMASS_IO = "{\"name\": \"batmass-io\", \"category\": \"library\", \"version\": \"1.38.0\","
      + " \"license\": \"LicenseRef-Batmass-IO\", \"assets\": {\"any\": {\"name\": \"batmass-io-1.38.0.zip\", \"sha256\": \"dd\"}}}";

  private static final String FRAGNOVO_MODELS = "{\"name\": \"fragnovo-models\", \"category\": \"engines\","
      + " \"dest\": \"tools/engines/fragnovo/models\", \"version\": \"2026-10-01\", \"license\": \"LicenseRef-Nesvilab\","
      + " \"assets\": {\"any\": {\"name\": \"fragnovo-models-2026-10-01.zip\", \"sha256\": \"ee\"}}}";

  /**
   * A tool is installed in tools/category/name unless "dest" names another folder, and fetched into the
   * same folder. A library is installed in lib/, beside FragPipe's jars, but fetched into tools/lib,
   * where the GUI compiles against it.
   */
  @Test
  public void destinationIsToolsCategoryNameUnlessLibraryOrGiven() {
    Components.Resolved resolved = Components.parse(manifest(MSFRAGGER, BATMASS_IO, FRAGNOVO_MODELS))
        .resolve(Platform.WINDOWS, Edition.ACADEMIC);

    assertEquals(List.of("tools/engines/msfragger", "lib", "tools/engines/fragnovo/models"),
        resolved.components().stream().map(Components.ResolvedComponent::dest).collect(Collectors.toList()));
    assertEquals(List.of("tools/engines/msfragger", "tools/lib", "tools/engines/fragnovo/models"),
        resolved.components().stream().map(Components.ResolvedComponent::fetchFolder).collect(Collectors.toList()));
  }

  /** The spec writes batmass-io with "dest": "lib"; a library has no other place in the installation. */
  @Test
  public void libraryMayNameLibAsItsDestAndNothingElse() {
    String withDest = BATMASS_IO.replace("\"category\": \"library\",", "\"category\": \"library\", \"dest\": \"lib\",");

    Components.ResolvedComponent batmass = Components.parse(manifest(withDest)).resolve(Platform.LINUX, Edition.ACADEMIC)
        .components().get(0);

    assertEquals("lib", batmass.dest());
    assertEquals("tools/lib", batmass.fetchFolder());
    for (String dest : List.of("tools/lib", "lib/batmass-io", "tools/supporting/batmass-io")) {
      String entry = BATMASS_IO.replace("\"category\": \"library\",", "\"category\": \"library\", \"dest\": \"" + dest + "\",");
      IllegalArgumentException e = assertThrows(dest, IllegalArgumentException.class, () -> Components.parse(manifest(entry)));
      assertEquals("components.json: batmass-io has dest " + dest + "; a library is installed in lib/ (and fetched into"
          + " tools/lib), so its dest must be lib or left out", e.getMessage());
    }
  }

  private static final String WINDOWS_LIBRARY = "{\"name\": \"winlib\", \"category\": \"library\", \"dest\": \"lib\","
      + " \"version\": \"1.0\", \"license\": \"MIT\", \"assets\": {\"windows\": {\"name\": \"winlib-1.0.zip\","
      + " \"sha256\": \"d1\"}}}";

  /**
   * The libraries of components.json are its components installed in lib/, beside FragPipe's jars, with or without
   * "dest": "lib": batmass-io, and winlib, whose only zip is for Windows, as the names are for any platform and
   * edition. The tools are none, MSFragger with its editions neither.
   */
  @Test
  public void libraryNamesAreTheComponentsInstalledInLib() {
    Components components =
        Components.parse(manifest(PTMPROPHET_RS, BATMASS_IO, MSFRAGGER, WINDOWS_LIBRARY, FRAGNOVO_MODELS));

    assertEquals(List.of("batmass-io", "winlib"), components.libraryNames());
    assertEquals(List.of("ptmprophet-rs", "batmass-io", "msfragger", "winlib", "fragnovo-models"), components.names());
  }

  /** The package's copy of components.json says where the library is in the installation: lib/, once. */
  @Test
  public void resolvedManifestPutsALibraryInLib() {
    JsonObject entry = JsonParser.parseString(Components.parse(manifest(BATMASS_IO)).resolve(Platform.WINDOWS, Edition.ACADEMIC)
        .toJson()).getAsJsonObject().getAsJsonArray("components").get(0).getAsJsonObject();

    assertEquals("lib", entry.get("dest").getAsString());
  }

  private static final String FRAGCAST = "{\"name\": \"fragcast\", \"category\": \"engines\", \"version\": \"0.1.0\","
      + " \"license\": \"LicenseRef-Nesvilab\", \"assets\": {"
      + " \"any\": {\"name\": \"fragcast-0.1.0-models.zip\", \"sha256\": \"f1\"},"
      + " \"windows\": {\"name\": \"fragcast-0.1.0-windows.zip\", \"sha256\": \"f2\"},"
      + " \"linux\": {\"name\": \"fragcast-0.1.0-linux.zip\", \"sha256\": \"f3\"}}}";

  /** FragCast ships its binary per platform and its models in "any": a package takes both. */
  @Test
  public void componentTakesItsAnyAssetTogetherWithItsPlatformAsset() {
    Components.Resolved resolved = Components.parse(manifest(FRAGCAST)).resolve(Platform.LINUX, Edition.ACADEMIC);

    assertEquals(List.of("fragcast-0.1.0-models.zip", "fragcast-0.1.0-linux.zip"), assetNames(resolved));
  }

  private static final String PERCOLATOR = "{\"name\": \"percolator\", \"category\": \"third-party\","
      + " \"source\": {\"url\": \"https://github.com/percolator/percolator\"}, \"version\": \"3.7.1\","
      + " \"license\": \"Apache-2.0\", \"assets\": {"
      + " \"windows\": {\"name\": \"percolator-3.7.1-windows.zip\", \"sha256\": \"p1\"},"
      + " \"linux\": {\"name\": \"percolator-3.7.1-linux.zip\", \"sha256\": \"p2\"}},"
      + " \"exec\": [\"linux/percolator\"]}";

  private static final String SKYLINE = "{\"name\": \"skyline\", \"category\": \"third-party\", \"version\": \"21.2.0.470\","
      + " \"license\": \"Apache-2.0\", \"assets\": {\"any\": {\"name\": \"skyline-21.2.0.470.zip\", \"sha256\": \"s1\"}}}";

  private static final String WINDOWS_ONLY = "{\"name\": \"winonly\", \"category\": \"supporting\", \"version\": \"1.0\","
      + " \"license\": \"MIT\", \"assets\": {\"windows\": {\"name\": \"winonly-1.0-windows.zip\", \"sha256\": \"99\"}}}";

  /**
   * A tool built by others, such as Percolator, comes from its FragPipe-tools release like any other tool: fetched,
   * for each platform its own asset (Skyline's is the same for both), into tools/third-party/&lt;name&gt;, which is
   * also its folder in the installation.
   */
  @Test
  public void thirdPartyToolIsFetchedIntoToolsThirdPartyName() {
    Components components = Components.parse(manifest(PERCOLATOR, SKYLINE));

    for (Platform platform : Platform.values()) {
      Components.Resolved resolved = components.resolve(platform, Edition.ACADEMIC);
      assertEquals(List.of("percolator-3.7.1-" + platform.id + ".zip", "skyline-21.2.0.470.zip"), assetNames(resolved));
      for (Components.ResolvedComponent c : resolved.components()) {
        assertEquals("tools/third-party/" + c.name(), c.dest());
        assertEquals("tools/third-party/" + c.name(), c.fetchFolder());
        assertEquals(c.name() + "-" + c.version(), c.tag());
      }
    }
    assertEquals(List.of("tools/third-party/percolator", "tools/third-party/skyline"), components.toolFolders());
  }

  /**
   * The package's copy of components.json names its platform and edition and holds only what the
   * package ships: one edition's assets, this platform's assets, and every install folder.
   */
  @Test
  public void resolvedManifestHoldsOnlyWhatThePackageShips() {
    String json = Components.parse(manifest(MSFRAGGER, WINDOWS_ONLY, PERCOLATOR))
        .resolve(Platform.LINUX, Edition.COMMERCIAL).toJson();

    String expected = "{\"schema\": 1, \"store\": \"https://github.com/Nesvilab/FragPipe-tools\","
        + " \"platform\": \"linux\", \"edition\": \"commercial\", \"components\": ["
        + " {\"name\": \"msfragger\", \"category\": \"engines\", \"dest\": \"tools/engines/msfragger\","
        + "  \"version\": \"4.5-rc19\", \"license\": \"LicenseRef-MSFragger-Academic\","
        + "  \"assets\": {\"linux\": {\"name\": \"msfragger-commercial-4.5-rc19-linux.zip\", \"sha256\": \"44\"}},"
        + "  \"exec\": [\"ext/thermo/BatmassIoThermoServer\"]},"
        + " {\"name\": \"percolator\", \"category\": \"third-party\", \"dest\": \"tools/third-party/percolator\","
        + "  \"source\": {\"url\": \"https://github.com/percolator/percolator\"}, \"version\": \"3.7.1\","
        + "  \"license\": \"Apache-2.0\","
        + "  \"assets\": {\"linux\": {\"name\": \"percolator-3.7.1-linux.zip\", \"sha256\": \"p2\"}},"
        + "  \"exec\": [\"linux/percolator\"]}]}";
    assertEquals(JsonParser.parseString(expected), JsonParser.parseString(json));
  }

  /**
   * The repository's own components.json: valid for every package, and fetching each third-party tool for every
   * platform into its folder in tools/third-party, from its release, with no path in the repository.
   */
  @Test
  public void committedManifestIsValidForEveryPackageAndFetchesTheThirdPartyTools() throws IOException {
    Components components = Components.parse(Files.readString(Path.of("../../components.json")));

    for (Platform platform : Platform.values()) {
      for (Edition edition : Edition.values()) {
        Components.Resolved resolved = components.resolve(platform, edition);
        JsonArray shipped = JsonParser.parseString(resolved.toJson()).getAsJsonObject().getAsJsonArray("components");
        List<JsonObject> thirdParty = shipped.asList().stream().map(JsonElement::getAsJsonObject)
            .filter(c -> c.get("category").getAsString().equals("third-party")).collect(Collectors.toList());
        assertEquals(List.of("tools/third-party/percolator", "tools/third-party/skyline", "tools/third-party/saintexpress"),
            thirdParty.stream().map(c -> c.get("dest").getAsString()).collect(Collectors.toList()));
        for (JsonObject c : thirdParty) {
          assertFalse(c.toString(), c.has("path"));
        }
        // Each from its own release, whatever version components.json pins, so that updating a tool takes only
        // components.json: <name>-<version>-<platform>.zip, or <name>-<version>.zip when one zip serves both.
        List<Components.ResolvedComponent> fetched = resolved.components().stream()
            .filter(c -> c.dest().startsWith("tools/third-party/")).collect(Collectors.toList());
        assertEquals(List.of("percolator", "skyline", "saintexpress"),
            fetched.stream().map(Components.ResolvedComponent::name).collect(Collectors.toList()));
        for (Components.ResolvedComponent c : fetched) {
          assertEquals(c.name(), 1, c.assets().size());
          String asset = c.assets().get(0).name();
          assertTrue(asset, asset.equals(c.tag() + "-" + platform.id + ".zip") || asset.equals(c.tag() + ".zip"));
        }
      }
    }
  }

  /**
   * Packages take a pinned tool's folder from its fetched assets only, never from git, also on a
   * platform the tool ships nothing for.
   */
  @Test
  public void toolFoldersAreTheFoldersOfEveryPinnedTool() {
    Components components = Components.parse(manifest(PTMPROPHET_RS, WINDOWS_ONLY, BATMASS_IO, FRAGNOVO_MODELS, PERCOLATOR));

    assertEquals(List.of("tools/supporting/ptmprophet-rs", "tools/supporting/winonly", "tools/lib", "tools/engines/fragnovo/models",
        "tools/third-party/percolator"), components.toolFolders());
  }

  @Test
  public void platformAndEditionComeFromTheirIdsAndOtherValuesFail() {
    assertEquals(Platform.LINUX, Platform.of("linux"));
    assertEquals(Edition.COMMERCIAL, Edition.of("commercial"));

    assertEquals("-Pplatform must be windows or linux, not macos",
        assertThrows(IllegalArgumentException.class, () -> Platform.of("macos")).getMessage());
    assertEquals("-Pedition must be academic or commercial, not enterprise",
        assertThrows(IllegalArgumentException.class, () -> Edition.of("enterprise")).getMessage());
  }

  /** A newer FragPipe may change the format; an older build must not misread it. */
  @Test
  public void otherSchemaIsRefused() {
    String json = "{\"schema\": 2, \"store\": \"https://github.com/Nesvilab/FragPipe-tools\", \"components\": []}";

    IllegalArgumentException e = assertThrows(IllegalArgumentException.class, () -> Components.parse(json));
    assertEquals("components.json has schema 2; this build reads schema 1", e.getMessage());
  }

  /**
   * fetchTools empties a component's folder before unpacking it, so a folder outside tools/, tools/
   * itself or a whole category folder is refused.
   */
  @Test
  public void destOutsideAToolFolderIsRefused() {
    for (String dest : List.of("lib", "..", "tools", "tools/engines", "tools/supporting/", "tools/third-party",
        "tools/../databases")) {
      String entry = "{\"name\": \"msbooster\", \"category\": \"supporting\", \"dest\": \"" + dest + "\", \"version\": \"1.7.1\","
          + " \"license\": \"Apache-2.0\", \"assets\": {\"any\": {\"name\": \"msbooster-1.7.1.zip\", \"sha256\": \"cc\"}}}";

      IllegalArgumentException e = assertThrows(dest, IllegalArgumentException.class, () -> Components.parse(manifest(entry)));
      assertEquals("components.json: msbooster has dest " + dest
          + "; it must be a tool's own folder inside tools/, such as tools/engines/<name>", e.getMessage());
    }
  }

  /** components.json is edited by hand; a slip is named instead of failing later or fetching into the wrong folder. */
  @Test
  public void entryMistakesAreRefused() {
    String engineTypo = "{\"name\": \"fragcast\", \"category\": \"engine\", \"version\": \"0.1.0\", \"license\": \"MIT\","
        + " \"assets\": {\"any\": {\"name\": \"fragcast-0.1.0.zip\", \"sha256\": \"aa\"}}}";
    String noAssets = "{\"name\": \"msbooster\", \"category\": \"supporting\", \"version\": \"1.7.1\", \"license\": \"Apache-2.0\"}";
    // a third-party entry as it was while git held third-party/: a path in the repository, nothing to fetch
    String committedThirdParty = "{\"name\": \"percolator\", \"category\": \"third-party\", \"path\": \"third-party/percolator\","
        + " \"version\": \"3.7.1\", \"license\": \"Apache-2.0\"}";

    assertEquals("components.json: fragcast has category engine; it must be engines, supporting, library or third-party",
        assertThrows(IllegalArgumentException.class, () -> Components.parse(manifest(engineTypo))).getMessage());
    assertEquals("components.json: msbooster has neither assets nor editions",
        assertThrows(IllegalArgumentException.class, () -> Components.parse(manifest(noAssets))).getMessage());
    assertEquals("components.json: percolator has neither assets nor editions",
        assertThrows(IllegalArgumentException.class, () -> Components.parse(manifest(committedThirdParty))).getMessage());
  }

  /** A commercial package must not ship without MSFragger because its entry lacks that edition. */
  @Test
  public void entryWithEditionsButNotThePackagesOneFails() {
    String academicOnly = "{\"name\": \"msfragger\", \"category\": \"engines\", \"version\": \"4.5-rc19\","
        + " \"license\": \"LicenseRef-MSFragger-Academic\", \"editions\": {\"academic\": {\"assets\": {"
        + " \"windows\": {\"name\": \"msfragger-4.5-rc19-windows.zip\", \"sha256\": \"11\"}}}}}";
    Components components = Components.parse(manifest(academicOnly));

    IllegalArgumentException e = assertThrows(IllegalArgumentException.class,
        () -> components.resolve(Platform.WINDOWS, Edition.COMMERCIAL));
    assertEquals("components.json: msfragger has no commercial edition", e.getMessage());
  }

  private static String withSource(String source) {
    return MSBOOSTER.replace("\"license\"", "\"source\": " + source + ", \"license\"");
  }

  @Test
  public void sourcesGiveTheRepositoryCommitBranchAndPaths() {
    Components components = Components.parse(manifest(PTMPROPHET_RS, withSource("{\"url\": \"https://github.com/Nesvilab/MSBooster\","
        + " \"commit\": \"abc\", \"branch\": \"dev\", \"paths\": [\"src/**\", \"pom.xml\"]}")));

    assertEquals(List.of("ptmprophet-rs", "msbooster"), List.copyOf(components.sources().keySet()));
    assertEquals(new Components.Source(null, null, null, List.of()), components.sources().get("ptmprophet-rs"));
    assertEquals(new Components.Source("https://github.com/Nesvilab/MSBooster", "abc", "dev", List.of("src/**", "pom.xml")),
        components.sources().get("msbooster"));
  }

  @Test
  public void sourceBranchAndPathsNeedACommitAndAValue() {
    for (String[] bad : new String[][] {
        {"{\"url\": \"u\", \"branch\": \"dev\"}", "has source.branch or source.paths but no source.commit"},
        {"{\"url\": \"u\", \"paths\": [\"src/**\"]}", "has source.branch or source.paths but no source.commit"},
        {"{\"commit\": \"abc\", \"branch\": \" \"}", "has an empty source.branch"},
        {"{\"commit\": \"abc\", \"paths\": []}", "has an empty source.paths"},
        {"{\"commit\": \"abc\", \"paths\": [\"/data/**\"]}", "has source path \"/data/**\"; it must be a glob relative"}}) {
      IllegalArgumentException e = assertThrows(bad[0], IllegalArgumentException.class,
          () -> Components.parse(manifest(withSource(bad[0]))));
      assertTrue(e.getMessage(), e.getMessage().startsWith("components.json: msbooster " + bad[1]));
    }
  }

  /** FragPipe ships FragDIA's KaiDev and PTM-Shepherd's dev builds, and fragnovo-models is data/{model}/ of FragNovo_Rust. */
  @Test
  public void theRepositorysManifestNamesTheBranchesAndPathsReleasesComeFrom() throws IOException {
    Map<String, Components.Source> sources = Components.parse(Files.readString(Path.of("../../components.json"))).sources();

    assertEquals("KaiDev", sources.get("fragdia").branch());
    assertEquals("dev", sources.get("ptm-shepherd").branch());
    assertEquals(List.of("data/*/**"), sources.get("fragnovo-models").paths());
    assertTrue(sources.get("fragnovo").paths().isEmpty());
  }
}
