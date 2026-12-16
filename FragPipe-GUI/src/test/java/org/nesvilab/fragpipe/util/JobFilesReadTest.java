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

package org.nesvilab.fragpipe.util;

import static java.nio.charset.StandardCharsets.UTF_8;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;

/** Reading a job file without asking anything: what FragPipe does as it closes or starts. */
public class JobFilesReadTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void aLineThatIsNotAJobIsLeftOutAndABadNumberReadAsZero() throws IOException {
    final Path file = Files.write(tmp.getRoot().toPath().resolve("jobs.job"), String.join("\n",
        "# header",
        "",
        "short\tw.workflow\tm.fp-manifest",
        "ok\tw.workflow\tm.fp-manifest\tout\t\t\t16\t4",
        "badram\tw.workflow\tm.fp-manifest\tout\t\t\tmany\t4",
        "noram\tw.workflow\tm.fp-manifest\tout\t\t\t\t8").getBytes(UTF_8));
    final List<String> problems = new ArrayList<>();

    final List<BatchRun> jobs = JobFiles.readJobFile(file, problems::add);

    assertEquals(3, jobs.size());
    assertEquals("ok", jobs.get(0).name);
    assertEquals(16, jobs.get(0).ram);
    assertEquals(4, jobs.get(0).threads);
    assertEquals("badram", jobs.get(1).name);
    assertEquals(0, jobs.get(1).ram);
    assertEquals("only the column that is not a number is read as 0", 4, jobs.get(1).threads);
    assertEquals("a blank RAM column is 0, and no problem", 0, jobs.get(2).ram);
    assertEquals("a blank RAM column is 0, and no problem", 8, jobs.get(2).threads);
    assertEquals(problems.toString(), 2, problems.size());
    assertTrue(problems.get(0), problems.get(0).contains("line 3"));
    assertTrue(problems.get(1), problems.get(1).contains("line 5"));
  }

  @Test
  public void aJobsFilesAreNotChecked() throws IOException {
    final Path file = Files.write(tmp.getRoot().toPath().resolve("gone.job"),
        "gone\tno-such.workflow\tno-such.fp-manifest\tout\n".getBytes(UTF_8));

    final List<BatchRun> jobs = JobFiles.readJobFile(file, problem -> {
      throw new AssertionError(problem);
    });

    assertEquals(1, jobs.size());
    assertNull("the workflow does not exist", jobs.get(0).workflowPath);
  }
}
