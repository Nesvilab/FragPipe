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
import static org.junit.Assert.assertNotEquals;
import static org.junit.Assert.assertNull;

import java.io.IOException;
import java.io.Reader;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Properties;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;

/** The workflow a queued job runs with: jobs in the queue can share a workflow file, and each is configured as it starts. */
public class JobFilesWorkflowTest {

  private static final String DB_PATH = "database.db-path";
  private static final String WORKFLOW = "database.db-path=old.fasta\ndatabase.decoy-tag=rev_\nmsfragger.search_enzyme_name_1=trypsin\n";

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void jobsThatShareAWorkflowAndAnOutputDirEachRunWithTheirOwnFasta() throws IOException {
    final Path workflow = file("shared.workflow", WORKFLOW);
    final Path out = tmp.newFolder("out").toPath();
    final Path human = file("human.fasta", ">p\nPEPTIDE\n");
    final Path mouse = file("mouse.fasta", ">p\nPEPTIDE\n");

    // the second job is configured before the first one has read its workflow
    final Path humanRan = JobFiles.editWorkflowFasta(workflow, human, out);
    final Path mouseRan = JobFiles.editWorkflowFasta(workflow, mouse, out);

    assertEquals(human.toAbsolutePath().normalize().toString(), load(humanRan).getProperty(DB_PATH));
    assertEquals(mouse.toAbsolutePath().normalize().toString(), load(mouseRan).getProperty(DB_PATH));
    assertNotEquals("the job runs with the workflow file it shares", workflow, humanRan);
    assertEquals("the rest of the workflow", "trypsin", load(humanRan).getProperty("msfragger.search_enzyme_name_1"));
    assertEquals("a job changed the workflow file it shares", WORKFLOW, new String(Files.readAllBytes(workflow), UTF_8));
  }

  /** A job's FASTA is set in a workflow that names none: it was left out, and the job ran without it. */
  @Test
  public void aWorkflowWithoutAFastaIsGivenTheJobsFasta() throws IOException {
    final Path workflow = file("no-fasta.workflow", "database.decoy-tag=rev_\n");
    final Path human = file("human.fasta", ">p\nPEPTIDE\n");

    final Path ran = JobFiles.editWorkflowFasta(workflow, human, tmp.newFolder("out").toPath());

    assertEquals(human.toAbsolutePath().normalize().toString(), load(ran).getProperty(DB_PATH));
    assertEquals("rev_", load(ran).getProperty("database.decoy-tag"));
  }

  /** A second-pass workflow, written by a run, sets no decoy tag: the Database tab's is used then. */
  @Test
  public void anEmptyDecoyTagIsNoTag() throws IOException {
    assertNull(JobFiles.getDecoyTagFromWorkflow(file("second-pass.workflow", "database.decoy-tag=\n")));
    assertEquals("rev_", JobFiles.getDecoyTagFromWorkflow(file("first-pass.workflow", WORKFLOW)));
  }

  private Path file(String name, String content) throws IOException {
    return Files.write(tmp.getRoot().toPath().resolve(name), content.getBytes(UTF_8));
  }

  private static Properties load(Path workflow) throws IOException {
    final Properties props = new Properties();
    try (Reader in = Files.newBufferedReader(workflow, UTF_8)) {
      props.load(in);
    }
    return props;
  }
}
