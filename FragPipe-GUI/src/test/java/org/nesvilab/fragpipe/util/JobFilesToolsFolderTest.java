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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import ch.qos.logback.classic.Level;
import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;
import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.stream.Collectors;
import org.junit.After;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.cmd.CmdBatch;
import org.nesvilab.fragpipe.tabs.ToolsFolder;
import org.slf4j.LoggerFactory;

/**
 * The tools folder a queued job runs with: every edition runs every job with the tools folder in its
 * installation, whatever the job's Tools folder column says, and the job's headless run is not given
 * --config-tools-folder. The job keeps the column as its file has it, so that the queue can say, as
 * the job starts, which column it ignored.
 */
public class JobFilesToolsFolderTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private final ListAppender<ILoggingEvent> logged = new ListAppender<>();
  private boolean wasHeadless;

  @Before
  public void listen() {
    wasHeadless = Fragpipe.headless;
    logged.start();
    jobFilesLog().addAppender(logged);
  }

  @After
  public void stopListening() {
    jobFilesLog().detachAppender(logged);
    Fragpipe.headless = wasHeadless;
  }

  @Test
  public void everyEditionRunsEveryJobWithTheInstallationsFolder() throws IOException {
    final Path installation = Paths.get(ToolsFolder.installation());
    for (Edition edition : Edition.values()) {
      for (String column : new String[]{tmp.newFolder().toString(), "", tmp.getRoot().toPath().resolve("missing").toString()}) {
        final BatchRun run = job(column);

        assertTrue(column, JobFiles.checkPaths(null, run, false, edition));
        assertEquals(edition + " " + column, installation, run.toolsPath);
      }
    }
  }

  /** Loading a job says nothing about its tools folder: the console is cleared as the job starts, and the note is printed then. */
  @Test
  public void nothingIsSaidWhenAJobLoads() throws IOException {
    for (Edition edition : Edition.values()) {
      assertTrue(JobFiles.checkPaths(null, job(tmp.newFolder().toString()), false, edition));
    }

    assertEquals(Collections.emptyList(), messagesLogged());
  }

  /**
   * Checking a job's paths changes the folder it runs with, not its column, so the job still knows,
   * as it starts, which column named another folder than the one it uses.
   */
  @Test
  public void everyEditionNotesAtRunTimeEachJobWhoseColumnNamedAnotherFolder() throws IOException {
    final String installation = ToolsFolder.installation();
    for (Edition edition : Edition.values()) {
      final String other = tmp.newFolder().toString();
      final List<BatchRun> runs = Arrays.asList(
          job("exp1", other),
          job("exp2", ""),
          job("exp3", installation + File.separator),
          job("exp4", tmp.getRoot().toPath().resolve("missing").toString()));
      for (BatchRun run : runs) {
        assertTrue(JobFiles.checkPaths(null, run, false, edition));
      }

      assertEquals(other, runs.get(0).toolsStr);
      assertEquals("", runs.get(1).toolsStr);
      assertEquals(Arrays.asList(
              ToolsFolder.ignoredJobFolderNote(edition, "exp1", other, installation),
              ToolsFolder.ignoredJobFolderNote(edition, "exp4", runs.get(3).toolsStr, installation)),
          JobFiles.ignoredToolsFolderNotes(runs, edition));
      for (BatchRun run : runs) {
        assertTrue(JobFiles.checkPaths(null, run, true, edition));
        assertEquals("the folder the job runs with", Paths.get(installation), run.toolsPath);
      }
    }
  }

  /** A job's headless run finds its tools where every run does, so it is not given the flag, which it would ignore. */
  @Test
  public void aJobsHeadlessRunIsNotGivenTheToolsFolder() throws IOException {
    final BatchRun run = job(tmp.newFolder().toString());
    assertTrue(JobFiles.checkPaths(null, run, false, Edition.CURRENT));

    final List<String> command = CmdBatch.command(Paths.get("fragpipe"), run.workflowPath, run);

    assertFalse(command.toString(), command.contains("--config-tools-folder"));
    assertFalse(command.toString(), command.contains(run.toolsPath.toAbsolutePath().normalize().toString()));
    assertEquals(Arrays.asList(Paths.get("fragpipe").toAbsolutePath().normalize().toString(), "--headless",
            "--workflow", run.workflowPath.toAbsolutePath().normalize().toString(),
            "--manifest", run.manifestPath.toAbsolutePath().normalize().toString(),
            "--workdir", run.outputPath.toAbsolutePath().normalize().toString(),
            "--ram", "8", "--threads", "4"),
        command);
  }

  /** A run of the queue that resumes the run before it is a headless run given --resume. */
  @Test
  public void aJobThatResumesIsGivenTheResumeFlag() throws IOException {
    final BatchRun run = job(tmp.newFolder().toString());
    assertTrue(JobFiles.checkPaths(null, run, false, Edition.CURRENT));

    final List<String> resuming = CmdBatch.command(Paths.get("fragpipe"), run.workflowPath, run, true);
    final List<String> notResuming = CmdBatch.command(Paths.get("fragpipe"), run.workflowPath, run, false);

    assertEquals("--resume", resuming.get(resuming.size() - 1));
    assertEquals(notResuming, resuming.subList(0, resuming.size() - 1));
    assertFalse(notResuming.contains("--resume"));
  }

  /** A job file holds what it was saved with: the queue saves its runs and loads them back the same. */
  @Test
  public void aJobListLoadsBackAsSaved() throws IOException {
    final List<BatchRun> saved = Arrays.asList(job("exp1", ""), job("", tmp.newFolder().toString()));
    final Path file = tmp.getRoot().toPath().resolve("queue.job");

    JobFiles.saveJobsToFile(saved, file);
    final List<BatchRun> loaded = JobFiles.parseJobFile(null, file.toString());

    assertEquals(saved.stream().map(BatchRun::toString).collect(Collectors.toList()),
        loaded.stream().map(BatchRun::toString).collect(Collectors.toList()));
    assertEquals("a job without a name is shown by its output folder", saved.get(1).outputStr, JobFiles.jobLabel(loaded.get(1)));
  }

  private BatchRun job(String toolsFolder) throws IOException {
    return job("exp1", toolsFolder);
  }

  private BatchRun job(String name, String toolsFolder) throws IOException {
    final Path workflow = Files.createFile(tmp.getRoot().toPath().resolve("job" + System.nanoTime() + ".workflow"));
    final Path manifest = Files.createFile(tmp.getRoot().toPath().resolve("job" + System.nanoTime() + ".fp-manifest"));
    return new BatchRun(name, workflow.toString(), manifest.toString(), tmp.getRoot().toString(), toolsFolder, "", 8, 4);
  }

  private List<String> messagesLogged() {
    return logged.list.stream().filter(e -> e.getLevel().isGreaterOrEqual(Level.WARN))
        .map(ILoggingEvent::getFormattedMessage).collect(Collectors.toList());
  }

  private static Logger jobFilesLog() {
    return (Logger) LoggerFactory.getLogger(JobFiles.class);
  }
}
