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

package org.nesvilab.fragpipe.runqueue;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.stream.Collectors;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.util.BatchRun;

/**
 * The runs of the queue that had not finished when FragPipe closed come back, in order, as it starts
 * again, and only once.
 */
public class QueueStoreTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private Path store;

  @Before
  public void setUp() {
    store = tmp.getRoot().toPath().resolve("cache").resolve("fragpipe-run-queue.job");
  }

  /** A job whose workflow and manifest exist, writing into a folder named {@code name}. */
  private BatchRun job(String name) throws IOException {
    final Path dir = tmp.getRoot().toPath();
    final Path workflow = Files.write(dir.resolve(name + ".workflow"), new byte[0]);
    final Path manifest = Files.write(dir.resolve(name + ".fp-manifest"), new byte[0]);
    return new BatchRun(name, workflow.toString(), manifest.toString(), dir.resolve("out-" + name).toString(), "", "", 32, 8);
  }

  private static List<String> described(List<QueueStore.Saved> saved) {
    return saved.stream().map(s -> s.job.name + (s.wasRunning ? " (was running)" : "")).collect(Collectors.toList());
  }

  @Test
  public void unfinishedRunsComeBackInOrderWithTheRunningOneMarked() throws IOException {
    final BatchRun a = job("a");
    final List<BatchRun> jobs = Arrays.asList(a, job("b"), job("c"));

    QueueStore.save(store, jobs, a);
    final List<QueueStore.Saved> back = QueueStore.take(store);

    assertEquals(Arrays.asList("a (was running)", "b", "c"), described(back));
    assertEquals("every column comes back", jobs.stream().map(BatchRun::toString).collect(Collectors.toList()),
        back.stream().map(s -> s.job.toString()).collect(Collectors.toList()));
  }

  @Test
  public void theRunsComeBackOnlyOnce() throws IOException {
    QueueStore.save(store, Collections.singletonList(job("a")), null);

    assertEquals(1, QueueStore.take(store).size());
    assertFalse("a FragPipe started later would put the same runs in its queue", Files.exists(store));
    assertTrue(QueueStore.take(store).isEmpty());
  }

  @Test
  public void aSecondFragPipeClosingKeepsTheRunsTheFirstSaved() throws IOException {
    final BatchRun b = job("b");
    QueueStore.save(store, Collections.singletonList(job("a")), null);

    QueueStore.save(store, Collections.emptyList(), null); // closes with nothing to keep
    QueueStore.save(store, Collections.singletonList(b), b);

    assertEquals(Arrays.asList("a", "b (was running)"), described(QueueStore.take(store)));
  }

  @Test
  public void aRunWhoseWorkflowIsGoneIsLeftOut() throws IOException {
    final BatchRun gone = job("gone");
    QueueStore.save(store, Arrays.asList(job("a"), gone, job("c")), null);
    Files.delete(gone.workflowPath);

    assertEquals(Arrays.asList("a", "c"), described(QueueStore.take(store)));
  }

  @Test
  public void withNoFileNoRunComesBack() throws IOException {
    assertTrue(QueueStore.take(store).isEmpty());
  }

  @Test
  public void aRunThatResumesComesBackResuming() throws IOException {
    final BatchRun a = job("a");
    final BatchRun c = job("c");
    QueueStore.save(store, Arrays.asList(a, job("b"), c), a, Arrays.asList(a, c));

    final List<QueueStore.Saved> back = QueueStore.take(store);

    assertEquals(Arrays.asList("a (was running) (resumes)", "b", "c (resumes)"),
        back.stream().map(s -> s.job.name + (s.wasRunning ? " (was running)" : "") + (s.resumes ? " (resumes)" : "")).collect(Collectors.toList()));
  }
}
