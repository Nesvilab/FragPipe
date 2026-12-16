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
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import org.junit.Test;
import org.nesvilab.fragpipe.build.GitHubReleases.Release;
import org.nesvilab.fragpipe.build.ToolUpdates.Newer;
import org.nesvilab.fragpipe.build.ToolUpdates.Update;

public class ToolUpdatesTest {

  private static final String STORE = "https://github.com/Nesvilab/FragPipe-tools";
  private static final String REPO = "Nesvilab/FragPipe-tools";

  private static Map<String, String> pinned(String... namesAndVersions) {
    Map<String, String> pinned = new LinkedHashMap<>();
    for (int i = 0; i < namesAndVersions.length; i += 2) {
      pinned.put(namesAndVersions[i], namesAndVersions[i + 1]);
    }
    return pinned;
  }

  private static Release r(String tag) {
    return new Release(tag, false);
  }

  private static Release pre(String tag) {
    return new Release(tag, true);
  }

  @Test
  public void aNewerReleaseIsListedAndAnOlderOrTheSameIsNot() {
    List<Update> updates = ToolUpdates.find(pinned("ionquant", "1.12.6", "msbooster", "1.7.1"),
        List.of(r("ionquant-1.12.5"), r("ionquant-1.12.6"), r("ionquant-1.12.7"), r("msbooster-1.7.1"), r("msbooster-1.6.0")));

    assertEquals(List.of(new Update("ionquant", "1.12.6", List.of(new Newer("1.12.7", "ionquant-1.12.7", false)))), updates);
  }

  @Test
  public void newerReleasesAreNewestFirstWithPrereleasesMarked() {
    List<Update> updates = ToolUpdates.find(pinned("msfragger", "4.5-rc19"),
        List.of(pre("msfragger-4.5-rc20"), r("msfragger-4.5"), pre("msfragger-4.6-rc1"), pre("msfragger-4.5-rc18")));

    assertEquals(List.of(new Newer("4.6-rc1", "msfragger-4.6-rc1", true), new Newer("4.5", "msfragger-4.5", false),
        new Newer("4.5-rc20", "msfragger-4.5-rc20", true)), updates.get(0).newer());
  }

  /** fragnovo-client-2.0.0 and fragnovo-models-2026-10-14 are other tools' releases, not newer fragnovo ones. */
  @Test
  public void aTagIsAToolsOnlyWhenADigitFollowsItsName() {
    List<Update> updates = ToolUpdates.find(pinned("fragnovo", "0.2.0", "fragmeta", "1.0.15"),
        List.of(r("fragnovo-client-2.0.0"), r("fragnovo-models-2026-10-14"), r("fragmeta-taxonomy-2025-01"),
            r("fragnovo-"), r("fragnovo"), r("upload-fragnovo-0.3.0")));

    assertEquals(List.of(), updates);
  }

  @Test
  public void versionsAreOrderedAsTheGuiOrdersThem() {
    assertTrue(ToolUpdates.compare("4.5-rc19", "4.5-rc20") < 0);
    assertTrue(ToolUpdates.compare("4.5-rc20", "4.5") < 0);
    assertTrue(ToolUpdates.compare("5.1.3-RC16", "5.1.3-rc16") == 0);
    assertTrue(ToolUpdates.compare("5.1.3-RC9", "5.1.3-RC16") < 0);
    assertTrue(ToolUpdates.compare("1.8.2_beta_8", "1.8.2") < 0);
    assertTrue(ToolUpdates.compare("1.8.2_beta_8", "1.8.2_beta_9") < 0);
    assertTrue(ToolUpdates.compare("1.12.6", "1.12.10") < 0);
    assertTrue(ToolUpdates.compare("2024-11", "2025-01") < 0);
    assertTrue(ToolUpdates.compare("2026-10-14", "2026-11-02") < 0);
    assertTrue(ToolUpdates.compare("21.2.0.470", "21.2.0.1000") < 0);
  }

  @Test
  public void theReportsNameEachNewerVersion() {
    List<Update> updates = ToolUpdates.find(pinned("ionquant", "1.12.6", "msfragger", "4.5-rc19", "fragviz", "0.4.4"),
        List.of(r("ionquant-1.12.7"), pre("msfragger-4.5-rc20"), r("fragviz-0.4.4")));

    assertEquals("2 of 3 tools in components.json have a newer release in Nesvilab/FragPipe-tools:\n"
        + "  ionquant   1.12.6 -> 1.12.7\n"
        + "  msfragger  4.5-rc19 -> 4.5-rc20 (pre)", ToolUpdates.text(updates, 3, REPO));
    assertEquals("### Tool updates\n\n"
        + "2 of 3 tools in components.json have a newer release in [Nesvilab/FragPipe-tools](" + STORE + "/releases)."
        + " \"pre\" marks a prerelease.\n\n"
        + "| Tool | In components.json | Newer releases |\n|---|---|---|\n"
        + "| ionquant | 1.12.6 | [1.12.7](" + STORE + "/releases/tag/ionquant-1.12.7) |\n"
        + "| msfragger | 4.5-rc19 | [4.5-rc20](" + STORE + "/releases/tag/msfragger-4.5-rc20) pre |\n",
        ToolUpdates.markdown(updates, 3, STORE, REPO));
  }

  @Test
  public void theReportsSayWhenEveryToolIsAtItsNewestRelease() {
    assertEquals("All 2 tools in components.json are at their newest release in Nesvilab/FragPipe-tools.",
        ToolUpdates.text(List.of(), 2, REPO));
    assertEquals("### Tool updates\n\nAll 2 tools in components.json are at their newest release in [Nesvilab/FragPipe-tools]("
        + STORE + "/releases).\n", ToolUpdates.markdown(List.of(), 2, STORE, REPO));
  }

  /** tool-updates.yml opens a pull request for each tool's newest release. */
  @Test
  public void theJsonGivesEachToolsNewestRelease() {
    List<Update> updates = ToolUpdates.find(pinned("msfragger", "4.5-rc19", "fragviz", "0.4.4"),
        List.of(pre("msfragger-4.5-rc20"), r("msfragger-4.5"), r("fragviz-0.4.4")));

    assertEquals(com.google.gson.JsonParser.parseString("[{\"name\": \"msfragger\", \"pinned\": \"4.5-rc19\", "
            + "\"version\": \"4.5\", \"tag\": \"msfragger-4.5\", \"prerelease\": false}]"),
        com.google.gson.JsonParser.parseString(ToolUpdates.json(updates)));
    assertEquals("[]\n", ToolUpdates.json(List.of()));
  }

  /** The repository's components.json: every tool it pins has a version, which the check compares. */
  @Test
  public void everyToolInTheRepositorysComponentsJsonPinsAVersion() throws IOException {
    Components components = Components.parse(Files.readString(Path.of("../../components.json")));
    assertEquals(components.names(), List.copyOf(components.versions().keySet()));
    assertEquals("https://github.com/Nesvilab/FragPipe-tools", components.store());
  }
}
