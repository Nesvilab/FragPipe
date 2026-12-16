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
 * The Workflow tab no longer has the MS data type radio buttons (Regular MS, IM-MS): a {@code .d} input makes a run an
 * ion mobility one. Their settings are dropped from the UI cache, and no built-in workflow or example job carries them.
 */
public class RemovedMsDataTypeTest {

  private static final List<String> KEYS = List.of("workflow.input.data-type.im-ms", "workflow.input.data-type.regular-ms");

  @Test
  public void theUiCacheDropsThem() {
    final Properties cache = new Properties();
    cache.setProperty("workflow.input.data-type.im-ms", "true");
    cache.setProperty("workflow.input.data-type.regular-ms", "false");
    cache.setProperty("workflow.ram", "0");

    Fragpipe.dropRemovedSettings(cache);

    assertEquals(KEYS, Fragpipe.OLD_MS_DATA_TYPE_KEYS);
    for (String key : KEYS) {
      assertFalse(key, cache.containsKey(key));
    }
    assertEquals("0", cache.getProperty("workflow.ram"));
  }

  @Test
  public void noBuiltInWorkflowOrExampleJobCarriesThem() throws Exception {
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

    for (Path file : files) {
      final PropsFile workflow = new PropsFile(file, "test");
      workflow.load();
      for (String key : KEYS) {
        assertFalse(file + ": " + key, workflow.containsKey(key));
      }
    }
  }
}
