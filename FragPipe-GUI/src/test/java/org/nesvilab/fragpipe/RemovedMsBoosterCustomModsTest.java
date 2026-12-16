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

import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.List;
import java.util.Properties;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.junit.Assume;
import org.junit.Test;
import org.nesvilab.fragpipe.api.PropsFile;

/**
 * MSBooster's card of the Validation tab no longer has a custom modifications field: a Custom model fine-tuned with
 * FragCast carries the modifications it was trained with, which FragCast reads from it, and the bundled model predicts
 * a mass shift outside UniMod as if unmodified. Its setting is dropped from the UI cache, and no built-in workflow or
 * example job carries it. A workflow that still has it loads as if it did not: no control takes the setting, and no
 * note says so.
 */
public class RemovedMsBoosterCustomModsTest {

  private static final String KEY = "msbooster.custom-mods";
  private static final String MODS = "BiotinTagL@C,C(21)H(33)N(7)O(3)S(1),,463.23657";

  @Test
  public void theUiCacheDropsIt() {
    final Properties cache = new Properties();
    cache.setProperty(KEY, MODS);
    cache.setProperty("transfer-learning.custom-mods", MODS);
    cache.setProperty("msbooster.custom-model-path", "model.zip");

    Fragpipe.dropRemovedSettings(cache);

    assertEquals(KEY, Fragpipe.OLD_MSBOOSTER_CUSTOM_MODS_KEY);
    assertFalse(cache.containsKey(KEY));
    assertEquals("the Library Builder's field stays", MODS, cache.getProperty("transfer-learning.custom-mods"));
    assertEquals("model.zip", cache.getProperty("msbooster.custom-model-path"));
  }

  @Test
  public void noBuiltInWorkflowOrExampleJobCarriesIt() throws Exception {
    for (Path file : builtInWorkflows()) {
      final PropsFile workflow = new PropsFile(file, "test");
      workflow.load();
      assertFalse(file + ": " + KEY, workflow.containsKey(KEY));
    }
  }

  /** Each built-in workflow, with the setting put back, has the notes it has without it: none says it is ignored. */
  @Test
  public void aWorkflowThatSetsItLoadsWithoutANote() throws Exception {
    final Properties alone = new Properties();
    alone.setProperty(KEY, MODS);
    assertEquals(List.of(), Fragpipe.workflowNotesOf(alone));
    for (Path file : builtInWorkflows()) {
      final PropsFile workflow = new PropsFile(file, "test");
      workflow.load();
      final List<String> without = Fragpipe.workflowNotesOf(workflow);
      workflow.setProperty(KEY, MODS);
      assertEquals(file.toString(), without, Fragpipe.workflowNotesOf(workflow));
    }
  }

  /** The workflows next to the GUI project and the example job. */
  private static List<Path> builtInWorkflows() throws Exception {
    final Path dir = Paths.get("..", "workflows");
    Assume.assumeTrue("no built-in workflows next to the GUI project", Files.isDirectory(dir));
    final List<Path> files;
    try (Stream<Path> s = Files.list(dir)) {
      files = s.filter(p -> p.toString().endsWith(".workflow")).sorted().collect(Collectors.toCollection(ArrayList::new));
    }
    assertFalse(files.isEmpty());
    final Path exampleJob = Paths.get("..", "jobs", "example_job.workflow");
    if (Files.isRegularFile(exampleJob)) {
      files.add(exampleJob);
    }
    return files;
  }
}
