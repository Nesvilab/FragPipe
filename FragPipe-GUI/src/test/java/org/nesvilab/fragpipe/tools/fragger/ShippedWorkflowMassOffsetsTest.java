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

package org.nesvilab.fragpipe.tools.fragger;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertTrue;

import java.io.Reader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.junit.Test;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.Severity;
import org.nesvilab.fragpipe.util.MassOffsetUtils;
import org.nesvilab.utils.PropertiesUtils;

/**
 * The built-in workflows describe their mass offsets the current way: a detailed offset list and the fixed-mod
 * adjustment setting, with valid offsets for their precursor window, and none of the offset settings MSFragger
 * 4.5-rc22 deprecates.
 */
public class ShippedWorkflowMassOffsetsTest {

  private static List<Path> workflows() throws Exception {
    // the repository's workflows/, beside FragPipe-GUI/, where the tests run
    Path dir = Paths.get("..", "workflows").toAbsolutePath().normalize();
    try (Stream<Path> files = Files.list(dir)) {
      return files.filter(f -> f.getFileName().toString().endsWith(".workflow")).sorted().collect(Collectors.toList());
    }
  }

  private static Map<String, String> load(Path f) throws Exception {
    Properties p = new Properties();
    try (Reader r = Files.newBufferedReader(f, StandardCharsets.UTF_8)) {
      p.load(r);
    }
    return new HashMap<>(PropertiesUtils.toMap(p));
  }

  @Test
  public void shippedWorkflowsHaveCurrentMassOffsetSettings() throws Exception {
    List<Path> files = workflows();
    assertFalse(files.isEmpty());
    for (Path f : files) {
      String name = f.getFileName().toString();
      Map<String, String> props = load(f);
      assertNotNull(name + ": no fixed-mod adjustment setting", props.get(LegacyMassOffsets.WORKFLOW_KEY_ADJUST));
      assertFalse(name + ": would be converted on load", LegacyMassOffsets.migrateWorkflow(new HashMap<>(props)));

      for (String k : LegacyMassOffsets.LEGACY_PROPS) {
        assertFalse(name + ": deprecated " + k, props.containsKey("msfragger." + k));
      }

      String detailed = props.get("msfragger." + MsfraggerParams.PROP_mass_offsets_detailed);
      assertNotNull(name, detailed);
      MassOffsetSearch search = MassOffsetSearch.fromWorkflow(props);
      List<MassOffsetRow> rows = MassOffsetUtils.parseList(detailed).stream().map(MassOffsetRow::of).collect(Collectors.toList());
      MassOffsetsCheck.Context ctx = new MassOffsetsCheck.Context();
      ctx.openSearch = search.isOpenSearch();
      MassOffsetsCheck check = MassOffsetsCheck.run(rows, Boolean.parseBoolean(props.get(LegacyMassOffsets.WORKFLOW_KEY_ADJUST)), ctx);
      assertEquals(name + ": " + check.getIssues(), 0, check.count(Severity.ERROR));
      assertTrue(name + ": no zero offset", MassOffsetUtils.parseList(detailed).stream().anyMatch(MassOffsetUtils.MassOffset::isZero));
      assertFalse(name + ": zero offset rules outside an open search", search.hasUnusedZeroOffsetRules());
    }
  }

  @Test
  public void oGlycoWorkflowsWithoutYInTheIonSeriesSearchNoYIons() throws Exception {
    for (String name : new String[]{"glyco-O-HCD", "glyco-O-Pair", "glyco-O-DIA-HCD", "glyco-O-DIA-OPair", "glyco-O-open-HCD"}) {
      Map<String, String> props = load(Paths.get("..", "workflows", name + ".workflow"));
      MassOffsetSearch search = MassOffsetSearch.fromWorkflow(props);
      assertFalse(name, search.hasPeptideRemainders());
      assertEquals(name, MassOffsetSearch.LabileMode.LABILE, search.getLabileMode());
    }
  }

  @Test
  public void glycoOpenWorkflowsGiveNewMsfraggerTheirZeroOffset() throws Exception {
    for (String name : new String[]{"glyco-N-open-HCD", "glyco-N-open-Hybrid", "glyco-O-open-HCD"}) {
      Map<String, String> props = load(Paths.get("..", "workflows", name + ".workflow"));
      MassOffsetSearch search = MassOffsetSearch.fromWorkflow(props);
      assertTrue(name, search.isOpenSearch());
      assertEquals(name, 1, search.getSearched().size());
      assertEquals(name, MassOffsetSearch.LabileMode.LABILE, search.getLabileMode());
      Map<String, String> params = search.paramValues();
      assertEquals(name, java.util.Collections.singleton(MsfraggerParams.PROP_mass_offsets_detailed), params.keySet());
      assertEquals(name, MassOffsetUtils.toListString(MassOffsetUtils.parseList(props.get("msfragger." + MsfraggerParams.PROP_mass_offsets_detailed))),
          params.get(MsfraggerParams.PROP_mass_offsets_detailed));
    }
    // the '-' (unlocalized delta masses) is not needed: an open search always allows them
    assertEquals("ST", MassOffsetSearch.fromWorkflow(load(Paths.get("..", "workflows", "glyco-O-open-HCD.workflow"))).getSearched().get(0).allowedResidues);
  }
}
