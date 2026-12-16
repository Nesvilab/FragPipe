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

package org.nesvilab.fragpipe.tools.fragdia;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.io.Reader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import java.util.Set;
import java.util.TreeMap;
import org.junit.Assume;
import org.junit.Test;
import org.nesvilab.fragpipe.api.FragpipeCacheUtils;
import org.nesvilab.fragpipe.cmd.CmdFragDia;
import org.nesvilab.utils.PropertiesUtils;

/**
 * The built-in MultiplexedDIA-EmpLib workflow builds its library as DIA-EmpLib does and quantifies its three SILAC
 * channels with FragDIA in multiplexed DIA mode, as FragPipe no longer comes with DIA-NN: FragDIA on and DIA-NN off,
 * the labels of the "SILAC 3-plex (K4R6, K8R10)" preset and run-specific channel normalization. Like every built-in
 * workflow it asks for no MSstats input, which FragDIA does not write for channels anyway. Its other FragDIA settings
 * are DIA-EmpLib's.
 */
public class MultiplexedDiaEmpLibWorkflowTest {

  /** The FragDIA settings in which MultiplexedDIA-EmpLib differs from DIA-EmpLib. */
  private static final Set<String> PLEX_KEYS = Set.of("fragdia.run-plex", "fragdia.light", "fragdia.medium",
      "fragdia.heavy", "fragdia.channel-normalization");

  /** The built-in workflow {@code name}, from the repository's workflows/ beside FragPipe-GUI/, where the tests run. */
  private static Map<String, String> load(String name) throws IOException {
    final Path file = Paths.get("..", "workflows", name + ".workflow");
    Assume.assumeTrue("no " + file + " next to the GUI project", Files.isRegularFile(file));
    final Properties props = new Properties();
    try (Reader r = Files.newBufferedReader(file, StandardCharsets.UTF_8)) {
      props.load(r);
    }
    return PropertiesUtils.toMap(props);
  }

  @Test
  public void quantifiesTheThreeSilacChannelsWithFragDiaMultiplexedDia() throws IOException {
    final Map<String, String> workflow = load("MultiplexedDIA-EmpLib");

    assertEquals("true", workflow.get("fragdia.run-fragdia"));
    assertEquals("false", workflow.get("diann.run-diann"));
    assertEquals("true", workflow.get("fragdia.run-plex"));
    assertEquals(FragDiaPanel.PLEX_PRESETS.get("SILAC 3-plex (K4R6, K8R10)"),
        List.of(workflow.get("fragdia.light"), workflow.get("fragdia.medium"), workflow.get("fragdia.heavy")));
    assertEquals("false", workflow.get("fragdia.generate-msstats"));
  }

  /** Saved as FragDIA's own word for it, which ui.translations shows as the combo's "Per file". */
  @Test
  public void normalizesTheChannelsPerFile() throws IOException {
    final String saved = load("MultiplexedDIA-EmpLib").get("fragdia.channel-normalization");

    assertEquals(CmdFragDia.CHANNEL_NORMALIZATION_FILE, saved);
    assertEquals(FragDiaPanel.CHANNEL_NORMALIZATION_RUN, FragpipeCacheUtils.translateValuesToUi(
        Collections.singletonMap("fragdia.channel-normalization", saved)).get("fragdia.channel-normalization"));
  }

  @Test
  public void itsOtherFragDiaSettingsAreDiaEmpLibs() throws IOException {
    final Map<String, String> plex = otherFragDiaSettings(load("MultiplexedDIA-EmpLib"));

    assertFalse(plex.isEmpty());
    assertEquals(otherFragDiaSettings(load("DIA-EmpLib")), plex);
  }

  @Test
  public void itsDescriptionNamesFragDiaAsTheQuantifier() throws IOException {
    final String description = load("MultiplexedDIA-EmpLib").get("workflow.description");

    assertTrue(description, description.contains("quantification of"));
    assertTrue(description, description.contains("with FragDIA"));
    assertTrue(description, description.contains("FragDIA in multiplexed DIA mode searches the library as it is"));
    assertTrue(description, description.contains("quantifies every library precursor in all channels"));
    assertFalse(description, description.contains("light form only"));
    assertFalse(description, description.contains("DIA-NN"));
  }

  /** The workflow's fragdia.* settings but {@link #PLEX_KEYS}. */
  private static Map<String, String> otherFragDiaSettings(Map<String, String> workflow) {
    final Map<String, String> settings = new TreeMap<>();
    workflow.forEach((k, v) -> {
      if (k.startsWith("fragdia.") && !PLEX_KEYS.contains(k)) {
        settings.put(k, v);
      }
    });
    return settings;
  }
}
