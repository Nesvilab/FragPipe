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

import java.io.BufferedReader;
import java.io.IOException;
import java.io.InputStreamReader;
import java.io.PrintWriter;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import org.nesvilab.fragpipe.util.BatchRun;
import org.nesvilab.fragpipe.util.JobFiles;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * The runs of the queue that had not finished when FragPipe closed, kept for its next start: a job
 * list, in the order they were to run, in which comment lines mark a run that was running and runs that
 * resume the run before them in their output folder. The GUI
 * saves its runs as it closes, after what any other FragPipe saved, and takes them all as it starts,
 * deleting the file, so that a second FragPipe started later does not put the same runs in its queue
 * too. A headless FragPipe, which runs one run of the queue, neither saves nor takes it.
 */
public final class QueueStore {

  private static final Logger log = LoggerFactory.getLogger(QueueStore.class);
  static final String HEADER = "# FragPipe run queue: the runs that had not finished when FragPipe closed, in order";
  /** Marks the next job as the run that was running when FragPipe closed. */
  static final String WAS_RUNNING = "# was running when FragPipe closed";
  /** Marks the next job as a run that resumes the run before it in its output folder. */
  static final String RESUMES = "# resumes the run before it in its output folder";

  private QueueStore() {
  }

  /** A run saved in the store, whether it was running when FragPipe closed, and whether it resumes. */
  public static final class Saved {
    public final BatchRun job;
    public final boolean wasRunning;
    public final boolean resumes;

    Saved(BatchRun job, boolean wasRunning, boolean resumes) {
      this.job = job;
      this.wasRunning = wasRunning;
      this.resumes = resumes;
    }
  }

  /**
   * Saves {@code jobs}, the runs that have not finished, in order, in {@code file}; {@code running} is
   * the one of them that is running, or null. They go after the runs already saved there, which another
   * FragPipe saved as it closed, so that the next start puts back the runs of both. With no run to save,
   * the file is left as it is.
   */
  public static void save(Path file, List<BatchRun> jobs, BatchRun running) throws IOException {
    save(file, jobs, running, Collections.emptyList());
  }

  /** As {@link #save(Path, List, BatchRun)}; the jobs of {@code resuming} resume the run before them in their output folder. */
  public static void save(Path file, List<BatchRun> jobs, BatchRun running, List<BatchRun> resuming) throws IOException {
    if (jobs.isEmpty()) {
      return;
    }
    Files.createDirectories(file.toAbsolutePath().getParent());
    final boolean fresh = !Files.exists(file) || Files.size(file) == 0;
    try (PrintWriter out = new PrintWriter(Files.newBufferedWriter(file, StandardCharsets.UTF_8, StandardOpenOption.CREATE, StandardOpenOption.APPEND))) {
      if (fresh) {
        out.print(HEADER + "\n");
        out.print("# " + String.join("\t", JobFiles.COLUMNS) + "\n");
      }
      for (BatchRun job : jobs) {
        if (job == running) {
          out.print(WAS_RUNNING + "\n");
        }
        if (resuming.stream().anyMatch(r -> r == job)) {
          out.print(RESUMES + "\n");
        }
        out.print(job + "\n");
      }
    }
  }

  /**
   * The runs saved in {@code file}, in order, which is then deleted; none if there is no file. A run
   * whose workflow or manifest no longer exists is left out, as is a line that is not a job; the log
   * says which. Nothing else is checked: a run's files are checked as it starts.
   */
  public static List<Saved> take(Path file) throws IOException {
    if (!Files.isRegularFile(file)) {
      return Collections.emptyList();
    }
    final List<Saved> saved = new ArrayList<>();
    try (BufferedReader in = new BufferedReader(new InputStreamReader(Files.newInputStream(file), StandardCharsets.UTF_8))) {
      String line;
      int lineIndex = 0;
      boolean nextWasRunning = false;
      boolean nextResumes = false;
      while ((line = in.readLine()) != null) {
        lineIndex++;
        if (line.equals(WAS_RUNNING)) {
          nextWasRunning = true;
          continue;
        }
        if (line.equals(RESUMES)) {
          nextResumes = true;
          continue;
        }
        if (line.startsWith("#") || line.trim().isEmpty()) {
          continue;
        }
        final BatchRun job = JobFiles.parseLine(line, "line " + lineIndex + " of " + file, problem -> log.warn("{}", problem));
        if (job != null) {
          if (job.workflowPath == null || job.manifestPath == null) {
            log.warn("Not putting the run of {} back in the queue: its workflow ({}) or manifest ({}) no longer exists", job.outputStr, job.workflow, job.manifest);
          } else {
            saved.add(new Saved(job, nextWasRunning, nextResumes));
          }
        }
        nextWasRunning = false;
        nextResumes = false;
      }
    }
    Files.deleteIfExists(file);
    return saved;
  }
}
