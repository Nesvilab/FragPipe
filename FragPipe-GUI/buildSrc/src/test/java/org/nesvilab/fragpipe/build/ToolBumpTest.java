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

import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import org.junit.Test;
import org.nesvilab.fragpipe.build.ToolBump.BuildInfo;
import org.nesvilab.fragpipe.build.ToolBump.BumpException;
import org.nesvilab.fragpipe.build.ToolBump.Result;

public class ToolBumpTest {

  /** The form of FragPipe's components.json: formatted by hand, one line per asset. */
  static final String COMPONENTS = String.join("\n",
      "{",
      "  \"schema\": 1,",
      "  \"store\": \"https://github.com/Nesvilab/FragPipe-tools\",",
      "  \"components\": [",
      "    {",
      "      \"name\": \"ptmprophet-rs\",",
      "      \"category\": \"supporting\",",
      "      \"source\": { \"url\": \"https://github.com/Nesvilab/PTMProphet-rs\", \"commit\": \"cdd9e10b0d4e6cc485cc68b902ee5c168a708793\" },",
      "      \"version\": \"0.1.0\",",
      "      \"license\": \"LGPL-3.0-or-later\",",
      "      \"assets\": {",
      "        \"windows\": { \"name\": \"ptmprophet-rs-0.1.0-windows.zip\", \"sha256\": \"42a487580ab7d487bbe185fde59d39914ae56f2039bfe9f3d16c47f273b6067b\" },",
      "        \"linux\": { \"name\": \"ptmprophet-rs-0.1.0-linux.zip\", \"sha256\": \"be15585f8087f1e0a5d589a6908c7762fcab3c2c75afc88581370e403cca9caa\" }",
      "      },",
      "      \"exec\": [\"linux/ptmprophet-rs\"]",
      "    },",
      "    {",
      "      \"name\": \"philosopher\",",
      "      \"category\": \"supporting\",",
      "      \"source\": { \"url\": \"https://github.com/Nesvilab/philosopher\", \"commit\": \"a4555bcb33c983692438b0c94dcf73c7a35e8407\" },",
      "      \"version\": \"5.1.3-RC16\",",
      "      \"license\": \"GPL-3.0-only\",",
      "      \"assets\": {",
      "        \"windows\": { \"name\": \"philosopher-5.1.3-RC16-windows.zip\", \"sha256\": \"6fe923f67d9214cde982eeec0dceb753333918dc243667519046c9ab7b7fbece\" },",
      "        \"linux\": { \"name\": \"philosopher-5.1.3-RC16-linux.zip\", \"sha256\": \"c59f953230236da453245a0aa7aa9b2e117e73db435ab51a30e7d75d693d810e\" }",
      "      },",
      "      \"exec\": [\"philosopher-v5.1.3-RC16\"]",
      "    },",
      "    {",
      "      \"name\": \"fragnovo\",",
      "      \"category\": \"engines\",",
      "      \"source\": { \"url\": \"https://github.com/Nesvilab/FragNovo_Rust\", \"commit\": \"22b9bb510b928a1723c6ec5ab8ca9fbb4a3dcbbd\" },",
      "      \"version\": \"0.2.0\",",
      "      \"license\": \"LicenseRef-Nesvilab\",",
      "      \"assets\": {",
      "        \"windows\": { \"name\": \"fragnovo-0.2.0-windows.zip\", \"sha256\": \"4dd11f0987d32aba5c5f7fe27f2771ebc39be1b15ba57fa2549c8396717430f7\" },",
      "        \"linux\": { \"name\": \"fragnovo-0.2.0-linux.zip\", \"sha256\": \"85fdb021a8d6b20e12d57e134efb4b6acba8d29b1814d81f314f01c66fa36f52\" }",
      "      },",
      "      \"exec\": [\"linux/fragnovo\"]",
      "    },",
      "    {",
      "      \"name\": \"fragnovo-client\",",
      "      \"category\": \"engines\",",
      "      \"dest\": \"tools/engines/fragnovo\",",
      "      \"source\": { \"url\": \"https://github.com/Nesvilab/FragNovo-client\", \"commit\": \"3595ae507fc5c8f8604a251c235b5b83cfd35c71\" },",
      "      \"version\": \"0.2.0\",",
      "      \"license\": \"LicenseRef-Nesvilab\",",
      "      \"assets\": {",
      "        \"any\": { \"name\": \"fragnovo-client-0.2.0.zip\", \"sha256\": \"71bd75f2216a611bb65080f4abfc4e9d6e3a8bd83fe57de37fc85fcabb503001\" }",
      "      }",
      "    },",
      "    {",
      "      \"name\": \"msfragger\",",
      "      \"category\": \"engines\",",
      "      \"source\": { \"url\": \"https://github.com/Nesvilab/MSFragger-source\", \"commit\": \"e96c1ecd556c1286d92c2f569e2336c7926b03b4\" },",
      "      \"version\": \"4.5-rc19\",",
      "      \"license\": \"LicenseRef-MSFragger-Academic\",",
      "      \"editions\": {",
      "        \"academic\": { \"assets\": {",
      "          \"windows\": { \"name\": \"msfragger-4.5-rc19-windows.zip\", \"sha256\": \"ec0404435daecaf57b2e4ae7e6529f591a3e4f87ed0717f728e63185b8b1dc2e\" },",
      "          \"linux\": { \"name\": \"msfragger-4.5-rc19-linux.zip\", \"sha256\": \"49c8b26f6069763c85dfa29d7b9ecb5de663925ed409bec5388d482998786dd1\" } } },",
      "        \"commercial\": { \"license\": \"LicenseRef-MSFragger-Commercial\", \"assets\": {",
      "          \"windows\": { \"name\": \"msfragger-commercial-4.5-rc19-windows.zip\", \"sha256\": \"57016bf075c34de51112e95048fcac14d945e2d62ae7dac24a761f969f1c7669\" },",
      "          \"linux\": { \"name\": \"msfragger-commercial-4.5-rc19-linux.zip\", \"sha256\": \"3d6af5d742e5e6a52138f638537d8c4693024ae505480881bb1b1369e973dd41\" } } }",
      "      },",
      "      \"exec\": [\"ext/thermo/BatmassIoThermoServer\"]",
      "    },",
      "    {",
      "      \"name\": \"ionquant\",",
      "      \"category\": \"engines\",",
      "      \"source\": { \"url\": \"https://github.com/Nesvilab/IonQuant-source\", \"commit\": \"4fd0548864feb8389fb8e703523d3d6f1cbfb136\" },",
      "      \"version\": \"1.12.6\",",
      "      \"license\": \"LicenseRef-IonQuant-Academic\",",
      "      \"editions\": {",
      "        \"academic\": { \"assets\": {",
      "          \"any\": { \"name\": \"ionquant-1.12.6.zip\", \"sha256\": \"e918dc555012770d4be31ea19985b1bb1624781c054918330460c24edf4dd289\" } } },",
      "        \"commercial\": { \"license\": \"LicenseRef-IonQuant-Commercial\", \"assets\": {",
      "          \"any\": { \"name\": \"ionquant-commercial-1.12.6.zip\", \"sha256\": \"68338027d5eabb442412c53b633a11192c822fc83dbfd5336a3e4e6696cbf1f9\" } } }",
      "      }",
      "    },",
      "    {",
      "      \"name\": \"diann\",",
      "      \"category\": \"third-party\",",
      "      \"source\": { \"url\": \"https://github.com/vdemichev/DiaNN\" },",
      "      \"version\": \"1.8.2_beta_8\",",
      "      \"license\": \"LicenseRef-DIA-NN-FragPipe\",",
      "      \"assets\": {",
      "        \"windows\": { \"name\": \"diann-1.8.2_beta_8-windows.zip\", \"sha256\": \"9a03b1f1a96284a42b569c20253989c49762801d92af068114be3ab4b0123d0b\" },",
      "        \"linux\": { \"name\": \"diann-1.8.2_beta_8-linux.zip\", \"sha256\": \"2ae187bc8b8a20ef25213575f0a0c629a1631b1ee724d680e39ceac30ce855fe\" }",
      "      },",
      "      \"exec\": [\"linux/diann-1.8.1.8\"]",
      "    }",
      "  ]",
      "}",
      "");

  static final String COMMIT = "0123456789abcdef0123456789abcdef01234567";

  static String sha(int n) {
    return String.format("%064x", n);
  }

  /** A release built from the tool's own repository in COMPONENTS. */
  static BuildInfo built(String tool, String version) {
    JsonObject entry = entry(COMPONENTS, tool);
    return new BuildInfo(tool, version, entry.getAsJsonObject("source").get("url").getAsString(), COMMIT);
  }

  static Map<String, String> sums(String... namesAndShas) {
    Map<String, String> sums = new LinkedHashMap<>();
    for (int i = 0; i < namesAndShas.length; i += 2) {
      sums.put(namesAndShas[i], namesAndShas[i + 1]);
    }
    return sums;
  }

  static JsonObject entry(String text, String tool) {
    for (var e : JsonParser.parseString(text).getAsJsonObject().getAsJsonArray("components")) {
      if (tool.equals(e.getAsJsonObject().get("name").getAsString())) {
        return e.getAsJsonObject();
      }
    }
    throw new AssertionError(tool + " is not in components.json");
  }

  /** The original with exactly these (old, new) replacements, each of a text found once. */
  private static String replaced(String... oldAndNew) {
    String expected = COMPONENTS;
    for (int i = 0; i < oldAndNew.length; i += 2) {
      assertEquals(oldAndNew[i], 1, expected.split(java.util.regex.Pattern.quote(oldAndNew[i]), -1).length - 1);
      expected = expected.replace(oldAndNew[i], oldAndNew[i + 1]);
    }
    return expected;
  }

  @Test
  public void aPlatformToolGetsItsVersionAssetsAndCommitAndNothingElseChanges() {
    Result r = ToolBump.bump(COMPONENTS, built("ptmprophet-rs", "0.2.0"),
        sums("ptmprophet-rs-0.2.0-windows.zip", sha(1), "ptmprophet-rs-0.2.0-linux.zip", sha(2)));

    assertEquals("0.1.0", r.pinned());
    assertEquals(List.of(), r.notes());
    assertEquals(replaced(
        "\"commit\": \"cdd9e10b0d4e6cc485cc68b902ee5c168a708793\"", "\"commit\": \"" + COMMIT + "\"",
        "\"version\": \"0.1.0\"", "\"version\": \"0.2.0\"",
        "\"name\": \"ptmprophet-rs-0.1.0-windows.zip\", \"sha256\": \"42a487580ab7d487bbe185fde59d39914ae56f2039bfe9f3d16c47f273b6067b\"",
        "\"name\": \"ptmprophet-rs-0.2.0-windows.zip\", \"sha256\": \"" + sha(1) + "\"",
        "\"name\": \"ptmprophet-rs-0.1.0-linux.zip\", \"sha256\": \"be15585f8087f1e0a5d589a6908c7762fcab3c2c75afc88581370e403cca9caa\"",
        "\"name\": \"ptmprophet-rs-0.2.0-linux.zip\", \"sha256\": \"" + sha(2) + "\""), r.text());
  }

  @Test
  public void bothEditionsOfAnEngineChange() {
    Result r = ToolBump.bump(COMPONENTS, built("msfragger", "4.5-rc20"), sums(
        "msfragger-4.5-rc20-windows.zip", sha(1), "msfragger-4.5-rc20-linux.zip", sha(2),
        "msfragger-commercial-4.5-rc20-windows.zip", sha(3), "msfragger-commercial-4.5-rc20-linux.zip", sha(4)));

    JsonObject e = entry(r.text(), "msfragger");
    assertEquals("4.5-rc20", e.get("version").getAsString());
    assertEquals(COMMIT, e.getAsJsonObject("source").get("commit").getAsString());
    assertEquals(JsonParser.parseString("{\"windows\": {\"name\": \"msfragger-4.5-rc20-windows.zip\", \"sha256\": \"" + sha(1)
            + "\"}, \"linux\": {\"name\": \"msfragger-4.5-rc20-linux.zip\", \"sha256\": \"" + sha(2) + "\"}}"),
        e.getAsJsonObject("editions").getAsJsonObject("academic").get("assets"));
    assertEquals(JsonParser.parseString("{\"windows\": {\"name\": \"msfragger-commercial-4.5-rc20-windows.zip\", \"sha256\": \""
            + sha(3) + "\"}, \"linux\": {\"name\": \"msfragger-commercial-4.5-rc20-linux.zip\", \"sha256\": \"" + sha(4) + "\"}}"),
        e.getAsJsonObject("editions").getAsJsonObject("commercial").get("assets"));
    assertEquals("LicenseRef-MSFragger-Commercial",
        e.getAsJsonObject("editions").getAsJsonObject("commercial").get("license").getAsString());
  }

  @Test
  public void aPlatformIndependentEngineChanges() {
    Result r = ToolBump.bump(COMPONENTS, built("ionquant", "1.12.7"),
        sums("ionquant-1.12.7.zip", sha(1), "ionquant-commercial-1.12.7.zip", sha(2)));

    assertEquals(replaced(
        "\"commit\": \"4fd0548864feb8389fb8e703523d3d6f1cbfb136\"", "\"commit\": \"" + COMMIT + "\"",
        "\"version\": \"1.12.6\"", "\"version\": \"1.12.7\"",
        "\"name\": \"ionquant-1.12.6.zip\", \"sha256\": \"e918dc555012770d4be31ea19985b1bb1624781c054918330460c24edf4dd289\"",
        "\"name\": \"ionquant-1.12.7.zip\", \"sha256\": \"" + sha(1) + "\"",
        "\"name\": \"ionquant-commercial-1.12.6.zip\", \"sha256\": \"68338027d5eabb442412c53b633a11192c822fc83dbfd5336a3e4e6696cbf1f9\"",
        "\"name\": \"ionquant-commercial-1.12.7.zip\", \"sha256\": \"" + sha(2) + "\""), r.text());
  }

  /**
   * FragCast with a commercial edition whose build has no release yet: listed at the pinned version with the
   * placeholder sha256, as the academic edition's zips are pinned.
   */
  static final String FRAGCAST = String.join("\n",
      "{",
      "  \"schema\": 1,",
      "  \"store\": \"https://github.com/Nesvilab/FragPipe-tools\",",
      "  \"components\": [",
      "    {",
      "      \"name\": \"fragcast\",",
      "      \"category\": \"engines\",",
      "      \"source\": { \"url\": \"https://github.com/Nesvilab/FragCast_Rust\", \"commit\": \"5acaacaae7ec428edf9b7691fd254411f62cc96b\" },",
      "      \"version\": \"0.2.0\",",
      "      \"license\": \"LicenseRef-FragCast-Academic\",",
      "      \"editions\": {",
      "        \"academic\": { \"assets\": {",
      "          \"any\": { \"name\": \"fragcast-0.2.0.zip\", \"sha256\": \"" + sha(1) + "\" },",
      "          \"windows\": { \"name\": \"fragcast-0.2.0-windows.zip\", \"sha256\": \"" + sha(2) + "\" },",
      "          \"linux\": { \"name\": \"fragcast-0.2.0-linux.zip\", \"sha256\": \"" + sha(3) + "\" } } },",
      "        \"commercial\": { \"license\": \"LicenseRef-FragCast-Commercial\", \"assets\": {",
      "          \"any\": { \"name\": \"fragcast-commercial-0.2.0.zip\", \"sha256\": \"<sha256>\" },",
      "          \"windows\": { \"name\": \"fragcast-commercial-0.2.0-windows.zip\", \"sha256\": \"<sha256>\" },",
      "          \"linux\": { \"name\": \"fragcast-commercial-0.2.0-linux.zip\", \"sha256\": \"<sha256>\" } } }",
      "      },",
      "      \"exec\": [\"linux/fragcast\"]",
      "    }",
      "  ]",
      "}",
      "");

  /**
   * An edition whose build has no release yet, such as the commercial FragCast, is listed at the pinned version with
   * the placeholder sha256. The first release that publishes it sets its assets, as it sets the other edition's;
   * FragCast's "any" zip, its pretrained models, is one of each edition's assets.
   */
  @Test
  public void anEditionWithThePlaceholderSha256GetsTheRelease() {
    Result r = ToolBump.bump(FRAGCAST, new BuildInfo("fragcast", "0.2.1", "https://github.com/Nesvilab/FragCast_Rust", COMMIT),
        sums("fragcast-0.2.1.zip", sha(11), "fragcast-0.2.1-windows.zip", sha(12), "fragcast-0.2.1-linux.zip", sha(13),
            "fragcast-commercial-0.2.1.zip", sha(14), "fragcast-commercial-0.2.1-windows.zip", sha(15),
            "fragcast-commercial-0.2.1-linux.zip", sha(16)));

    assertEquals(List.of(), r.notes());
    JsonObject commercial = entry(r.text(), "fragcast").getAsJsonObject("editions").getAsJsonObject("commercial");
    assertEquals(JsonParser.parseString("{\"any\": {\"name\": \"fragcast-commercial-0.2.1.zip\", \"sha256\": \"" + sha(14)
        + "\"}, \"windows\": {\"name\": \"fragcast-commercial-0.2.1-windows.zip\", \"sha256\": \"" + sha(15)
        + "\"}, \"linux\": {\"name\": \"fragcast-commercial-0.2.1-linux.zip\", \"sha256\": \"" + sha(16) + "\"}}"),
        commercial.get("assets"));
    assertEquals("LicenseRef-FragCast-Commercial", commercial.get("license").getAsString());
    Components bumped = Components.parse(r.text());
    for (Platform platform : Platform.values()) {
      for (Edition edition : Edition.values()) {
        for (Components.Asset asset : bumped.resolve(platform, edition).components().get(0).assets()) {
          assertTrue(platform + " " + edition + ": " + asset, asset.pinned());
        }
      }
    }
  }

  /**
   * A release made before FragPipe-tools builds an edition, such as FragCast's with the academic zips only, sets the
   * edition it has. The other one's assets, whose sha256 is the placeholder, take the new version's names and keep the
   * placeholder, and a note says so; a release that has them later sets them.
   */
  @Test
  public void anEditionNotReleasedYetKeepsThePlaceholderUnderTheNewVersion() {
    Result r = ToolBump.bump(FRAGCAST, new BuildInfo("fragcast", "0.2.1", "https://github.com/Nesvilab/FragCast_Rust", COMMIT),
        sums("fragcast-0.2.1.zip", sha(11), "fragcast-0.2.1-windows.zip", sha(12), "fragcast-0.2.1-linux.zip", sha(13)));

    JsonObject editions = entry(r.text(), "fragcast").getAsJsonObject("editions");
    assertEquals(JsonParser.parseString("{\"any\": {\"name\": \"fragcast-0.2.1.zip\", \"sha256\": \"" + sha(11)
        + "\"}, \"windows\": {\"name\": \"fragcast-0.2.1-windows.zip\", \"sha256\": \"" + sha(12)
        + "\"}, \"linux\": {\"name\": \"fragcast-0.2.1-linux.zip\", \"sha256\": \"" + sha(13) + "\"}}"),
        editions.getAsJsonObject("academic").get("assets"));
    assertEquals(JsonParser.parseString("{\"any\": {\"name\": \"fragcast-commercial-0.2.1.zip\", \"sha256\": \"<sha256>\"},"
        + " \"windows\": {\"name\": \"fragcast-commercial-0.2.1-windows.zip\", \"sha256\": \"<sha256>\"},"
        + " \"linux\": {\"name\": \"fragcast-commercial-0.2.1-linux.zip\", \"sha256\": \"<sha256>\"}}"),
        editions.getAsJsonObject("commercial").get("assets"));
    assertEquals(List.of("The release has no `fragcast-commercial-0.2.1.zip`, `fragcast-commercial-0.2.1-windows.zip`, "
        + "`fragcast-commercial-0.2.1-linux.zip`. `components.json` pinned no sha256 for them, as for a build "
        + "FragPipe-tools does not publish yet, so they take this version's names and keep their sha256 as it was. "
        + "Verify components skips them, and a build that needs them fails at fetchTools, until a release that has them "
        + "is set."), r.notes());

    Result later = ToolBump.bump(r.text(), new BuildInfo("fragcast", "0.2.2", "https://github.com/Nesvilab/FragCast_Rust",
        COMMIT), sums("fragcast-0.2.2.zip", sha(21), "fragcast-0.2.2-windows.zip", sha(22), "fragcast-0.2.2-linux.zip",
        sha(23), "fragcast-commercial-0.2.2.zip", sha(24), "fragcast-commercial-0.2.2-windows.zip", sha(25),
        "fragcast-commercial-0.2.2-linux.zip", sha(26)));
    assertEquals(List.of(), later.notes());
    assertEquals(sha(26), entry(later.text(), "fragcast").getAsJsonObject("editions").getAsJsonObject("commercial")
        .getAsJsonObject("assets").getAsJsonObject("linux").get("sha256").getAsString());
  }

  /** Only an asset with no sha256 pinned may be missing: a pinned one the release lacks fails the bump. */
  @Test
  public void aPinnedEditionMissingFromTheReleaseFails() {
    BumpException e = assertThrows(BumpException.class, () -> ToolBump.bump(FRAGCAST.replace("<sha256>", sha(9)),
        new BuildInfo("fragcast", "0.2.1", "https://github.com/Nesvilab/FragCast_Rust", COMMIT),
        sums("fragcast-0.2.1.zip", sha(11), "fragcast-0.2.1-windows.zip", sha(12), "fragcast-0.2.1-linux.zip", sha(13))));

    assertTrue(e.getMessage(), e.getMessage().startsWith(
        "The release has no fragcast-commercial-0.2.1.zip for editions.commercial.assets.any of fragcast; it has "));
  }

  /** fragnovo and fragnovo-client both pin 0.2.0. */
  @Test
  public void aToolWhoseNameStartsAnothersChangesAlone() {
    Result r = ToolBump.bump(COMPONENTS, built("fragnovo", "0.3.0"),
        sums("fragnovo-0.3.0-windows.zip", sha(1), "fragnovo-0.3.0-linux.zip", sha(2)));

    assertEquals("0.3.0", entry(r.text(), "fragnovo").get("version").getAsString());
    assertEquals(entry(COMPONENTS, "fragnovo-client"), entry(r.text(), "fragnovo-client"));
  }

  @Test
  public void aPayloadChangesWithoutACommitAndKeepsItsExecPaths() {
    Result r = ToolBump.bump(COMPONENTS, new BuildInfo("diann", "2.0", null, null),
        sums("diann-2.0-windows.zip", sha(1), "diann-2.0-linux.zip", sha(2)));

    JsonObject e = entry(r.text(), "diann");
    assertEquals("2.0", e.get("version").getAsString());
    assertEquals(JsonParser.parseString("{\"url\": \"https://github.com/vdemichev/DiaNN\"}"), e.get("source"));
    assertEquals(JsonParser.parseString("[\"linux/diann-1.8.1.8\"]"), e.get("exec"));
    assertEquals(List.of(), r.notes());
  }

  @Test
  public void anExecPathWithTheVersionFollowsIt() {
    Result r = ToolBump.bump(COMPONENTS, built("philosopher", "5.1.3-RC17"),
        sums("philosopher-5.1.3-RC17-windows.zip", sha(1), "philosopher-5.1.3-RC17-linux.zip", sha(2)));

    assertEquals(JsonParser.parseString("[\"philosopher-v5.1.3-RC17\"]"), entry(r.text(), "philosopher").get("exec"));
    assertEquals(List.of(
        "The exec path `philosopher-v5.1.3-RC16` carried the old version, so it is now `philosopher-v5.1.3-RC17`."),
        r.notes());
  }

  @Test
  public void aToolComponentsJsonDoesNotListChangesNothing() {
    Result r = ToolBump.bump(COMPONENTS, new BuildInfo("fp-pdv", "1.6.0", "https://github.com/Nesvilab/FP-PDV", COMMIT),
        sums("fp-pdv-1.6.0.zip", sha(1)));

    assertFalse(r.listed());
    assertFalse(r.changed());
  }

  @Test
  public void thePinnedVersionOrAnOlderOneChangesNothing() {
    Result same = ToolBump.bump(COMPONENTS, built("ptmprophet-rs", "0.1.0"),
        sums("ptmprophet-rs-0.1.0-windows.zip", sha(1), "ptmprophet-rs-0.1.0-linux.zip", sha(2)));
    Result sameButCase = ToolBump.bump(COMPONENTS, built("philosopher", "5.1.3-rc16"),
        sums("philosopher-5.1.3-rc16-windows.zip", sha(1), "philosopher-5.1.3-rc16-linux.zip", sha(2)));
    // An open pull request at 4.5-rc19 is not taken back to 4.5-rc18.
    Result older = ToolBump.bump(COMPONENTS, built("msfragger", "4.5-rc18"), sums());

    for (Result r : List.of(same, sameButCase, older)) {
      assertTrue(r.listed());
      assertNull(r.text());
    }
    assertEquals("4.5-rc19", older.pinned());
  }

  @Test
  public void aReleaseAfterAReleaseCandidateChangesIt() {
    Result r = ToolBump.bump(COMPONENTS, built("msfragger", "4.5"), sums(
        "msfragger-4.5-windows.zip", sha(1), "msfragger-4.5-linux.zip", sha(2),
        "msfragger-commercial-4.5-windows.zip", sha(3), "msfragger-commercial-4.5-linux.zip", sha(4)));

    assertEquals("4.5", entry(r.text(), "msfragger").get("version").getAsString());
  }

  @Test
  public void aReleaseWithoutAnAssetComponentsJsonNeedsFails() {
    BumpException e = assertThrows(BumpException.class,
        () -> ToolBump.bump(COMPONENTS, built("ptmprophet-rs", "0.2.0"), sums("ptmprophet-rs-0.2.0-windows.zip", sha(1))));

    assertEquals("The release has no ptmprophet-rs-0.2.0-linux.zip for assets.linux of ptmprophet-rs; it has ptmprophet-rs-0.2.0-windows.zip",
        e.getMessage());
  }

  @Test
  public void anAssetComponentsJsonDoesNotUseIsNoted() {
    Result r = ToolBump.bump(COMPONENTS, built("ionquant", "1.12.7"),
        sums("ionquant-1.12.7.zip", sha(1), "ionquant-commercial-1.12.7.zip", sha(2), "ionquant-1.12.7-linux.zip", sha(3)));

    assertEquals(List.of("The release also has `ionquant-1.12.7-linux.zip`, which components.json does not use. Add it "
        + "by hand if FragPipe should ship it."), r.notes());
  }

  @Test
  public void anotherSourceRepositoryIsNoted() {
    Result r = ToolBump.bump(COMPONENTS, new BuildInfo("ptmprophet-rs", "0.2.0", "https://github.com/Nesvilab/PTMProphet-rs-fork", COMMIT),
        sums("ptmprophet-rs-0.2.0-windows.zip", sha(1), "ptmprophet-rs-0.2.0-linux.zip", sha(2)));

    assertEquals(List.of("This release was built from https://github.com/Nesvilab/PTMProphet-rs-fork, but components.json names "
        + "https://github.com/Nesvilab/PTMProphet-rs."), r.notes());
  }

  @Test
  public void windowsLineEndingsStay() {
    Result r = ToolBump.bump(COMPONENTS.replace("\n", "\r\n"), built("ptmprophet-rs", "0.2.0"),
        sums("ptmprophet-rs-0.2.0-windows.zip", sha(1), "ptmprophet-rs-0.2.0-linux.zip", sha(2)));

    assertEquals(COMPONENTS.split("\n", -1).length - 1, r.text().split("\r\n", -1).length - 1);
    assertTrue(r.text().contains("\"version\": \"0.2.0\",\r\n"));
  }

  @Test
  public void sha256SumsAreReadAsSha256sumPrintsThem() {
    assertEquals(sums("a.zip", sha(10), "b c.zip", sha(11)),
        ToolBump.sums(sha(10).toUpperCase() + "  a.zip\n" + sha(11) + "  b c.zip\r\n\n"));
    assertThrows(BumpException.class, () -> ToolBump.sums(sha(10) + " a.zip\n"));
  }

  @Test
  public void theDescriptionLinksTheReleaseAndListsWhatIsLeft() {
    String body = ToolBump.body(built("ptmprophet-rs", "0.3.0"), "0.1.0",
        "https://github.com/Nesvilab/FragPipe-tools/releases/tag/ptmprophet-rs-0.3.0", "https://run", "https://verify",
        List.of("A note."));

    assertTrue(body, body.startsWith("Sets ptmprophet-rs from 0.1.0 to 0.3.0 in `components.json`, as published in "
        + "[ptmprophet-rs-0.3.0](https://github.com/Nesvilab/FragPipe-tools/releases/tag/ptmprophet-rs-0.3.0).\n\n"
        + "Built from https://github.com/Nesvilab/PTMProphet-rs/commit/" + COMMIT + ".\n"));
    assertTrue(body, body.contains("- [ ] Change FragPipe's code if this version needs it"));
    assertTrue(body, body.contains("- [ ] [Verify components](https://verify) passes on the last commit that changed "
        + "`components.json` or a file of `FragPipe-GUI/licenses/`, `lib/licenses/` or the list of `lib/`."));
    assertTrue(body, body.contains("Notes:\n\n- A note.\n"));
    assertTrue(body, body.contains("Opened by [Tool updates](https://run), which looks for new releases daily."));
    assertTrue(body, body.contains("Closing it without merging declines 0.3.0"));
  }

  @Test
  public void aPayloadsDescriptionSaysItWasUploaded() {
    String body = ToolBump.body(new BuildInfo("diann", "2.0", null, null), "1.8.2_beta_8", "https://release", null, null,
        List.of());

    assertTrue(body, body.contains("\n\nA payload, uploaded by hand.\n\n"));
    assertTrue(body, body.contains("- [ ] Verify components passes"));
    assertFalse(body, body.contains("Notes:"));
  }
}
