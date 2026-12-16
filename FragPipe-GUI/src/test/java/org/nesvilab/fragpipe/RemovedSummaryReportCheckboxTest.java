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
 * The Run tab no longer has the "Write summary report" check box: every run writes the summary report. Its setting is
 * dropped from the UI cache, and no built-in workflow or example job carries it. A workflow that still has it loads as
 * before: no control takes the setting.
 */
public class RemovedSummaryReportCheckboxTest {

  private static final String KEY = "tab-run.write_summary_report";

  @Test
  public void theUiCacheDropsIt() {
    final Properties cache = new Properties();
    cache.setProperty(KEY, "true");
    cache.setProperty("tab-run.save_fragviz_project", "true");

    Fragpipe.dropRemovedSettings(cache);

    assertEquals(KEY, Fragpipe.OLD_WRITE_SUMMARY_REPORT_KEY);
    assertFalse(cache.containsKey(KEY));
    assertEquals("true", cache.getProperty("tab-run.save_fragviz_project"));
  }

  @Test
  public void noBuiltInWorkflowOrExampleJobCarriesIt() throws Exception {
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
      assertFalse(file + ": " + KEY, workflow.containsKey(KEY));
    }
  }
}
