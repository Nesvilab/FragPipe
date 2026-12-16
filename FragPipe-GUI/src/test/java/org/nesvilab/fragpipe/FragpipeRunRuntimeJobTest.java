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

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.stream.Collectors;
import org.greenrobot.eventbus.Subscribe;
import org.junit.After;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.messages.MessageSaveUiState;
import org.nesvilab.fragpipe.util.BatchRun;
import org.nesvilab.fragpipe.util.JobFiles;
import org.nesvilab.utils.swing.UiText;

/**
 * The job a run saves in its output folder as {@code fragpipe.job}, for the run queue to run the
 * analysis again. It has to name the files the run saved next to it, since a job whose workflow file
 * does not exist is skipped when the queue loads it, and the tools folder the run used, in a
 * headless run as well as in the GUI.
 *
 * <p>The test stands in for {@link Fragpipe}, which writes the UI state to the path a
 * {@link MessageSaveUiState} names. It runs as a headless run would, so loading the job reports a
 * skipped job in the log rather than in a modal dialog.
 */
public class FragpipeRunRuntimeJobTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private final List<Path> saved = new CopyOnWriteArrayList<>();
  private boolean wasHeadless;
  private String flagToolsFolder;

  @Subscribe
  public void on(MessageSaveUiState m) throws IOException {
    saved.add(m.path);
    Files.write(m.path, new byte[0]);
  }

  @Before
  public void listen() {
    wasHeadless = Fragpipe.headless;
    flagToolsFolder = Fragpipe.toolsFolderPath;
    Fragpipe.headless = true;
    Bus.register(this);
  }

  @After
  public void stopListening() {
    Bus.unregister(this);
    Fragpipe.toolsFolderPath = flagToolsFolder;
    Fragpipe.headless = wasHeadless;
  }

  @Test
  public void theJobNamesTheWorkflowFileTheRunSaved() throws IOException {
    final Path wd = tmp.newFolder("output").toPath();
    final Path manifest = Files.createFile(wd.resolve("fragpipe-files.fp-manifest"));

    FragpipeRun.saveRuntimeConfig(wd);
    final BatchRun job = FragpipeRun.runtimeJob(wd, manifest, new UiText(tmp.newFolder("tools").toString()), "", 8, 4);

    assertEquals(saved.toString(), 1, saved.size());
    assertEquals(saved.get(0).toString(), job.workflow);
    assertEquals(saved.get(0), job.workflowPath);
  }

  @Test
  public void theRunQueueLoadsTheSavedJob() throws IOException {
    final Path wd = tmp.newFolder("output").toPath();
    final Path manifest = Files.createFile(wd.resolve("fragpipe-files.fp-manifest"));
    final Path jobFile = wd.resolve("fragpipe.job");

    FragpipeRun.saveRuntimeConfig(wd);
    JobFiles.saveJobsToFile(Collections.singletonList(
        FragpipeRun.runtimeJob(wd, manifest, new UiText(tmp.newFolder("tools").toString()), "", 8, 4)), jobFile);
    final List<BatchRun> loaded = JobFiles.parseJobFile(null, jobFile.toString());

    assertEquals("the job is skipped when its workflow file is missing", 1, loaded.size());
    assertEquals(saved.get(0), loaded.get(0).workflowPath);
    assertEquals(manifest, loaded.get(0).manifestPath);
  }

  /**
   * A headless run loads its tools folder into the Config tab before it runs: the one given with
   * --config-tools-folder, else the workflow's, else the cached one, else the default. Without the
   * flag the job used to record the word "null" instead.
   */
  @Test
  public void aHeadlessRunWithoutTheFlagRecordsTheConfigTabsToolsFolder() throws IOException {
    final String tools = tmp.newFolder("tools").toString();
    final Path wd = tmp.newFolder("output").toPath();
    final Path manifest = Files.createFile(wd.resolve("fragpipe-files.fp-manifest"));
    final Path jobFile = wd.resolve("fragpipe.job");
    Fragpipe.toolsFolderPath = null;

    FragpipeRun.saveRuntimeConfig(wd);
    JobFiles.saveJobsToFile(Collections.singletonList(
        FragpipeRun.runtimeJob(wd, manifest, new UiText(tools), "", 8, 4)), jobFile);

    assertEquals(tools, toolsColumn(jobFile));
  }

  /** The tools folder of the one job in {@code jobFile}: the fifth column, as the run queue reads it. */
  private static String toolsColumn(Path jobFile) throws IOException {
    final List<String> jobs = Files.readAllLines(jobFile).stream()
        .filter(line -> !line.startsWith("#"))
        .collect(Collectors.toList());
    assertEquals(jobs.toString(), 1, jobs.size());
    return jobs.get(0).split("\t")[4];
  }
}
