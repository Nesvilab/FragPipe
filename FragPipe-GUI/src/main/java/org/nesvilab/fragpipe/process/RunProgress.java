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

package org.nesvilab.fragpipe.process;

import java.io.BufferedWriter;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.AtomicMoveNotSupportedException;
import java.nio.file.Files;
import java.nio.file.NoSuchFileException;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * The steps of a run, in the order they run, and which of them finished: kept in the run's output
 * folder as {@value #FILE_NAME}, and written again as each step finishes, so that a run that failed or
 * was stopped can be resumed from its first step that did not finish ({@code --resume}, or Resume in
 * the Run tab's queue). A step is a tool of the run, as the run's "Execution order" lists it; it has
 * finished once each of its tasks has ended without stopping the run.
 */
public final class RunProgress {

  private static final Logger log = LoggerFactory.getLogger(RunProgress.class);
  public static final String FILE_NAME = "fragpipe-progress.tsv";
  static final String COMMENT = "# The steps of the FragPipe run in this folder, in order, and whether each finished."
      + " A resumed run (--resume) skips the steps before the first that did not.";
  static final String COLUMNS = "step\tfinished\tname";

  /** A step of a run as recorded: its name, and whether it finished. */
  public static final class Step {
    public final String name;
    public final boolean finished;

    public Step(String name, boolean finished) {
      this.name = name;
      this.finished = finished;
    }

    @Override
    public String toString() {
      return name + (finished ? " (finished)" : "");
    }
  }

  private final Path file;
  private final List<String> names;
  private final boolean[] finished;
  private final int[] tasksLeft;

  private RunProgress(Path file, List<String> names, boolean[] finished, int[] tasksLeft) {
    this.file = file;
    this.names = names;
    this.finished = finished;
    this.tasksLeft = tasksLeft;
  }

  /** The file the steps of the run in the output folder {@code wd} are recorded in. */
  public static Path file(Path wd) {
    return wd.resolve(FILE_NAME);
  }

  // ---- reading ----

  /** The steps of the run recorded in the output folder {@code wd}, in order; none if no run recorded them. */
  public static List<Step> read(Path wd) throws IOException {
    final List<String> lines;
    try {
      lines = Files.readAllLines(file(wd), StandardCharsets.UTF_8);
    } catch (NoSuchFileException e) {
      return Collections.emptyList();
    }
    final List<Step> steps = new ArrayList<>();
    for (String line : lines) {
      if (line.startsWith("#") || line.trim().isEmpty() || line.equals(COLUMNS)) {
        continue;
      }
      final String[] parts = line.split("\t", 3);
      if (parts.length < 3) {
        throw new IOException("Not a step of a run in " + file(wd) + ": " + line);
      }
      steps.add(new Step(parts[2], parts[1].trim().equalsIgnoreCase("yes")));
    }
    return steps;
  }

  /** The index of the first of {@code steps} that did not finish, or their number if all did. */
  public static int firstUnfinished(List<Step> steps) {
    for (int i = 0; i < steps.size(); i++) {
      if (!steps.get(i).finished) {
        return i;
      }
    }
    return steps.size();
  }

  /**
   * How many of {@code names}, the steps of a resumed run in order, the run skips: as many of the first
   * as had finished in the run before, {@code recorded}, before its first step that did not finish. A step
   * is matched by its name, and each finished step once. The resumed run runs the first of its steps that
   * did not finish, or that the run before did not have, and every step after it. A finished step the
   * resumed run does not have (diaTracer, when it reuses its output) is passed over.
   */
  public static int toSkip(List<Step> recorded, List<String> names) {
    return toSkip(recorded, names, Collections.emptySet());
  }

  /**
   * As {@link #toSkip(List, List)}, but the steps named in {@code runAgain}, which finished before but
   * left output this run reads and does not find ({@code CmdBase#runAgainReason}), run again, and so
   * does every step after the first of them.
   */
  public static int toSkip(List<Step> recorded, List<String> names, Collection<String> runAgain) {
    final Map<String, Integer> done = new HashMap<>();
    final int first = firstUnfinished(recorded);
    for (int i = 0; i < first; i++) {
      done.merge(recorded.get(i).name, 1, Integer::sum);
    }
    int skip = 0;
    for (String name : names) {
      final Integer n = done.get(name);
      if (n == null || n == 0 || runAgain.contains(name)) {
        break;
      }
      done.put(name, n - 1);
      skip++;
    }
    return skip;
  }

  // ---- writing ----

  /**
   * Starts recording the run of the steps {@code names} in the output folder {@code wd}, and writes
   * the file: the first {@code skipped} of them finished in an earlier run, which this one resumes, and
   * step {@code i} runs {@code tasks[i]} tasks. A step without tasks has finished.
   */
  public static RunProgress start(Path wd, List<String> names, int skipped, int[] tasks) throws IOException {
    if (tasks.length != names.size()) {
      throw new IllegalArgumentException(names.size() + " steps, but tasks for " + tasks.length);
    }
    final boolean[] finished = new boolean[names.size()];
    for (int i = 0; i < finished.length; i++) {
      finished[i] = i < skipped || tasks[i] == 0;
    }
    final RunProgress progress = new RunProgress(file(wd), Collections.unmodifiableList(new ArrayList<>(names)), finished, Arrays.copyOf(tasks, tasks.length));
    progress.write();
    return progress;
  }

  /**
   * A task of the step {@code step} ended without stopping the run: the step finishes with its last
   * task. A file that cannot be written is logged; the run goes on.
   */
  public synchronized void taskFinished(int step) {
    if (finished[step] || --tasksLeft[step] > 0) {
      return;
    }
    finished[step] = true;
    try {
      write();
    } catch (IOException e) {
      log.warn("Could not record in {} that step {} ({}) finished", file, step + 1, names.get(step), e);
    }
  }

  /** The steps as recorded now. */
  public synchronized List<Step> steps() {
    final List<Step> steps = new ArrayList<>();
    for (int i = 0; i < names.size(); i++) {
      steps.add(new Step(names.get(i), finished[i]));
    }
    return steps;
  }

  /** Writes the file whole, replacing the one before in one step where the file system can. */
  private synchronized void write() throws IOException {
    final Path temp = file.resolveSibling(FILE_NAME + ".tmp");
    try (BufferedWriter w = Files.newBufferedWriter(temp, StandardCharsets.UTF_8)) {
      w.write(COMMENT + "\n");
      w.write(COLUMNS + "\n");
      for (int i = 0; i < names.size(); i++) {
        w.write((i + 1) + "\t" + (finished[i] ? "yes" : "no") + "\t" + names.get(i) + "\n");
      }
    }
    try {
      Files.move(temp, file, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE);
    } catch (AtomicMoveNotSupportedException e) {
      Files.move(temp, file, StandardCopyOption.REPLACE_EXISTING);
    }
  }
}
