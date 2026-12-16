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
import static org.junit.Assert.assertTrue;

import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.junit.Assume;
import org.junit.Test;
import org.nesvilab.fragpipe.api.PropsFile;
import org.nesvilab.fragpipe.tools.fragger.RemovedDigestMassRange;

/**
 * The MSFragger tab no longer has the peptide mass range ({@code digest_mass_range}): its settings are dropped from the
 * UI cache, no built-in workflow or example job carries them, and a workflow that sets a range other than 500-5000 Da
 * is warned of. The built-in workflows set the precursor m/z range in its place, 300-1800 Th. A workflow's predicted
 * library may cover a narrower range inside it, such as the DIA isolation windows of the data.
 */
public class RemovedDigestMassRangeTest {

  private static final String LO = "msfragger.misc.fragger.digest-mass-lo";
  private static final String HI = "msfragger.misc.fragger.digest-mass-hi";

  @Test
  public void theUiCacheDropsThem() {
    final Properties cache = new Properties();
    cache.setProperty(LO, "200");
    cache.setProperty(HI, "5000");
    cache.setProperty("msfragger.misc.fragger.precursor-mz-lo", "300");

    Fragpipe.dropRemovedSettings(cache);

    assertEquals(List.of(LO, HI), RemovedDigestMassRange.KEYS);
    assertFalse(cache.containsKey(LO));
    assertFalse(cache.containsKey(HI));
    assertEquals("300", cache.getProperty("msfragger.misc.fragger.precursor-mz-lo"));
  }

  @Test
  public void aWorkflowWithoutTheRangeOrWith500To5000IsNotWarnedOf() {
    assertEquals(List.of(), RemovedDigestMassRange.workflowNotes(Map.of("msfragger.digest_min_length", "7")));
    assertEquals(List.of(), RemovedDigestMassRange.workflowNotes(Map.of(LO, "500", HI, "5000")));
    assertEquals(List.of(), RemovedDigestMassRange.workflowNotes(Map.of(LO, " 500.0 ", HI, "5000.0")));
    assertEquals("an end left out counts as that end", List.of(),
        RemovedDigestMassRange.workflowNotes(Map.of(LO, "500")));
  }

  @Test
  public void aWorkflowWithAnotherRangeIsToldItIsIgnored() {
    assertEquals(Collections.singletonList("WARNING: MSFragger no longer limits peptides by mass. This workflow's "
            + "peptide mass range, 200-5000 Da (" + LO + ", " + HI + "), is ignored: peptides are limited by length "
            + "only, and the precursor m/z range on the MSFragger tab limits the precursors searched."),
        RemovedDigestMassRange.workflowNotes(Map.of(LO, "200", HI, "5000")));
    assertTrue(RemovedDigestMassRange.workflowNotes(Map.of(HI, "12000")).get(0).contains(" 500-12000 Da "));
    assertTrue(RemovedDigestMassRange.workflowNotes(Map.of(LO, "400")).get(0).contains(" 400-5000 Da "));
    assertTrue(RemovedDigestMassRange.workflowNotes(Map.of(LO, "abc", HI, "5000")).get(0).contains(" abc-5000 Da "));
  }

  @Test
  public void noBuiltInWorkflowOrExampleJobCarriesThemAndAllSearch300To1800Th() throws Exception {
    final Path dir = Paths.get("..", "workflows");
    Assume.assumeTrue("no built-in workflows next to the GUI project", Files.isDirectory(dir));
    final List<Path> workflows;
    try (Stream<Path> s = Files.list(dir)) {
      workflows = s.filter(p -> p.toString().endsWith(".workflow")).sorted().collect(Collectors.toCollection(ArrayList::new));
    }
    assertFalse(workflows.isEmpty());
    final List<Path> files = new ArrayList<>(workflows);
    final Path exampleJob = Paths.get("..", "jobs", "example_job.workflow");
    if (Files.isRegularFile(exampleJob)) {
      files.add(exampleJob);
    }

    for (Path file : files) {
      final PropsFile workflow = new PropsFile(file, "test");
      workflow.load();
      for (String key : RemovedDigestMassRange.KEYS) {
        assertFalse(file + ": " + key, workflow.containsKey(key));
      }
      assertEquals(file.toString(), "300", workflow.getProperty("msfragger.misc.fragger.precursor-mz-lo"));
      assertEquals(file.toString(), "1800", workflow.getProperty("msfragger.misc.fragger.precursor-mz-hi"));
      if (workflows.contains(file)) {
        final double lo = Double.parseDouble(workflow.getProperty("pred-spec-lib.min-precursor-mz"));
        final double hi = Double.parseDouble(workflow.getProperty("pred-spec-lib.max-precursor-mz"));
        assertTrue(file + ": predicted library m/z " + lo + "-" + hi + " is not inside 300-1800",
            300 <= lo && lo < hi && hi <= 1800);
      }
    }
  }
}
