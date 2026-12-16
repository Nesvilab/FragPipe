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

import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import ch.qos.logback.classic.Level;
import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import org.junit.After;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.utils.SwingUtils;
import org.slf4j.LoggerFactory;

/** The FASTA column of a job: a job whose FASTA cannot be found is skipped, not run with the workflow's FASTA. */
public class JobFilesFastaTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private final ListAppender<ILoggingEvent> logged = new ListAppender<>();
  private boolean wasHeadless;

  @Before
  public void listen() {
    wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true; // the error is logged, not shown in a dialog
    logged.start();
    swingLog().addAppender(logged);
  }

  @After
  public void stopListening() {
    swingLog().detachAppender(logged);
    Fragpipe.headless = wasHeadless;
  }

  @Test
  public void aJobWhoseFastaDoesNotExistIsSkipped() throws IOException {
    final String missing = tmp.getRoot().toPath().resolve("missing.fasta").toString();
    final BatchRun run = job(missing);
    assertNull(run.fastaPath);

    assertFalse(JobFiles.checkPaths(null, run, false, Edition.CURRENT));
    assertTrue(logged.list.toString(), logged.list.stream().anyMatch(e -> e.getLevel() == Level.ERROR
        && e.getFormattedMessage().contains("Fasta file path not found: " + missing)));
  }

  @Test
  public void aJobWithoutAFastaRunsWithTheWorkflowsFasta() throws IOException {
    assertTrue(JobFiles.checkPaths(null, job(""), false, Edition.CURRENT));
  }

  private BatchRun job(String fasta) throws IOException {
    final Path workflow = Files.createFile(tmp.getRoot().toPath().resolve("job" + System.nanoTime() + ".workflow"));
    final Path manifest = Files.createFile(tmp.getRoot().toPath().resolve("job" + System.nanoTime() + ".fp-manifest"));
    return new BatchRun("exp1", workflow.toString(), manifest.toString(), tmp.getRoot().toString(), "", fasta, 8, 4);
  }

  private static Logger swingLog() {
    return (Logger) LoggerFactory.getLogger(SwingUtils.class);
  }
}
