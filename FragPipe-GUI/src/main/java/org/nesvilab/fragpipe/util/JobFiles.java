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

import static org.nesvilab.utils.PropertiesUtils.saveConvert;

import java.awt.Component;
import java.io.BufferedReader;
import java.io.BufferedWriter;
import java.io.IOException;
import java.io.InputStreamReader;
import java.io.PrintWriter;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.InvalidPathException;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.List;
import java.util.function.Consumer;
import java.util.stream.Collectors;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.tabs.TabConfig;
import org.nesvilab.fragpipe.tabs.TabDatabase;
import org.nesvilab.fragpipe.tabs.TabWorkflow;
import org.nesvilab.fragpipe.tabs.ToolsFolder;
import org.nesvilab.utils.PathUtils;
import org.nesvilab.utils.SwingUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * Job files: a {@code .job} file lists one {@link BatchRun} per line, tab-separated in the order of
 * {@link #COLUMNS}, after an optional header line starting with {@code #}. A run saves its own job in
 * its output folder ({@code fragpipe.job}), "Save as job" saves one in the jobs folder, and the Run
 * tab's queue saves and loads lists of them.
 */
public final class JobFiles {

  private static final Logger log = LoggerFactory.getLogger(JobFiles.class);

  /** The columns of a job file, written as its header. */
  public static final String[] COLUMNS = {"Job name (optional)", "Workflow file path", "Manifest file path", "Output directory",
      "Tools folder path (optional)", "Fasta path (optional)", "RAM (optional)", "Threads (optional)"};

  private JobFiles() {
  }

  /** Reads {@code path} as UTF-8, replacing what is not UTF-8 rather than failing on it. */
  private static BufferedReader reader(Path path) throws IOException {
    return new BufferedReader(new InputStreamReader(Files.newInputStream(path), StandardCharsets.UTF_8));
  }

  public static void saveJobsToFile(List<BatchRun> runs, Path savePath) throws IOException {
    try (PrintWriter out = new PrintWriter(Files.newBufferedWriter(savePath))) {
      out.print("# " + String.join("\t", COLUMNS) + "\n");
      for (BatchRun run : runs) {
        out.print(run.toString());
        out.print("\n");
      }
    }
  }

  /**
   * The jobs in the job file {@code path}. A job whose files cannot be found ({@link #checkPaths}) is
   * left out, after a dialog that says why; so is every job of a file that cannot be read.
   */
  public static List<BatchRun> parseJobFile(Component parent, String path) {
    final List<BatchRun> runs = new ArrayList<>();
    try {
      for (BatchRun run : readJobFile(Paths.get(path), problem -> SwingUtils.showErrorDialog(parent, problem, "Job file problem"))) {
        if (checkPaths(parent, run, false)) {
          runs.add(run);
        }
      }
    } catch (IOException e) {
      log.error("Error reading job file {}: {}", path, e.getMessage());
      SwingUtils.showErrorDialogWithStacktrace(e, parent);
    }
    return runs;
  }

  /**
   * The jobs in the job file {@code path}, as it has them: their files are not checked. A line that
   * is not a job is left out, and a RAM or threads column that is not a number is read as 0, after
   * {@code problem} is told what is wrong. Comment lines, which start with {@code #}, are skipped.
   */
  public static List<BatchRun> readJobFile(Path path, Consumer<String> problem) throws IOException {
    final List<BatchRun> runs = new ArrayList<>();
    try (BufferedReader in = reader(path)) {
      String line;
      int lineIndex = 0;
      while ((line = in.readLine()) != null) {
        lineIndex++;
        if (line.startsWith("#") || line.trim().isEmpty()) {
          continue; // a comment, or the header
        }
        final BatchRun run = parseLine(line, "line " + lineIndex + " of " + path, problem);
        if (run != null) {
          runs.add(run);
        }
      }
    }
    return runs;
  }

  /**
   * The job a line of a job file holds, or null if it has fewer than the 4 columns a job needs (name,
   * workflow, manifest, output directory), after {@code problem} is told; {@code where} names the line.
   */
  public static BatchRun parseLine(String line, String where, Consumer<String> problem) {
    final String[] splits = line.split("\t");
    if (splits.length < 4) {
      problem.accept("The " + where + " has fewer than 4 columns (name, workflow, manifest, output directory). It is skipped.");
      return null;
    }
    final String name = splits[0];
    final String workflowPath = splits[1].replace("\"", "");
    final String manifestPath = splits[2].replace("\"", "");
    final String outputDir = splits[3].replace("\"", "");
    final String toolsFolderPath = splits.length > 4 ? splits[4].replace("\"", "") : "";
    final String fastaPath = splits.length > 5 ? splits[5].replace("\"", "") : "";
    final int ram = number(splits, 6, "RAM", where, problem);
    final int threads = number(splits, 7, "threads", where, problem);
    try {
      return new BatchRun(name, workflowPath, manifestPath, outputDir, toolsFolderPath, fastaPath, ram, threads);
    } catch (InvalidPathException e) {
      problem.accept("The output directory in the " + where + " is not a path: " + outputDir + ". It is skipped.");
      return null;
    }
  }

  /**
   * Column {@code i} of a job line's {@code splits} as a whole number. 0 when the line has no such column or it is
   * blank, as a job file leaves a column it does not set, and when it is not a number, after {@code problem} is told.
   */
  private static int number(String[] splits, int i, String column, String where, Consumer<String> problem) {
    final String value = splits.length > i ? splits[i].trim() : "";
    if (value.isEmpty()) {
      return 0;
    }
    try {
      return Integer.parseInt(value);
    } catch (NumberFormatException e) {
      problem.accept("The " + column + " column in the " + where + " is not a whole number: " + value + "\nIt is read as 0, the default.");
      return 0;
    }
  }

  public static boolean checkPaths(Component parent, BatchRun run, boolean makeDirs) {
    return checkPaths(parent, run, makeDirs, Edition.CURRENT);
  }

  /**
   * {@link #checkPaths(Component, BatchRun, boolean)} as {@code edition} checks them. Where the
   * edition locks the tools folder, the job runs with the installation's, whatever its Tools folder
   * column says; the run notes a column it ignored ({@link #ignoredToolsFolderNotes}), not this
   * check, which loading a job makes too.
   */
  static boolean checkPaths(Component parent, BatchRun run, boolean makeDirs, Edition edition) {
    if (run.workflowPath == null) {
      SwingUtils.showErrorDialog(parent, String.format("Workflow file path not found: %s\n This job will be skipped.", run.workflow), "File Not Found");
      return false;
    }
    if (run.manifestPath == null) {
      SwingUtils.showErrorDialog(parent, String.format("Manifest file path not found: %s\n This job will be skipped.", run.manifest), "File Not Found");
      return false;
    }
    if (edition.locksToolsFolder()) {
      run.toolsPath = Paths.get(ToolsFolder.installation());
    } else if (run.toolsPath == null || !(Files.exists(run.toolsPath) && Files.isDirectory(run.toolsPath))) {
      TabConfig tabConfig = Fragpipe.getStickyStrict(TabConfig.class);
      String defaultToolsStr = tabConfig.uiTextToolsFolder.getNonGhostText();
      Path defaultToolsPath = PathUtils.existing(defaultToolsStr);
      if (defaultToolsPath == null) {
        SwingUtils.showErrorDialog(parent, "Tools folder path not found: " + run.toolsPath +
            "\n and the default tools folder path was not configured on the Config tab. This job could not be added and will be skipped.", "Tools folder Not Found");
        return false;
      } else {
        run.toolsPath = defaultToolsPath;
      }
    }
    if (!(Files.exists(run.outputPath) && Files.isDirectory(run.outputPath))) {
      if (makeDirs) {
        if (!run.outputPath.toFile().mkdirs()) {
          SwingUtils.showErrorDialog(parent, "Could not create output directory: " + run.outputPath, "Directory Creation Failed");
          return false;
        }
      }
    }
    // only check fasta path if provided. One that does not exist leaves fastaPath null: the job is skipped rather
    // than run with the workflow's FASTA.
    if (run.fastaPath == null && run.fastaStr != null && !run.fastaStr.trim().isEmpty()) {
      SwingUtils.showErrorDialog(parent, String.format("Fasta file path not found: %s\n This job will be skipped.", run.fastaStr), "File Not Found");
      return false;
    }
    if (run.fastaPath != null) {
      if (!(Files.exists(run.fastaPath))) {
        SwingUtils.showErrorDialog(parent, String.format("Fasta file path not found: %s\n This job will be skipped.", run.fastaPath), "File Not Found");
        return false;
      }
      TabDatabase tabDatabase = Fragpipe.getStickyStrict(TabDatabase.class);
      try {
        String decoyTag = getDecoyTagFromWorkflow(run.workflowPath);
        tabDatabase.validateFastaForBatch(run.fastaPath.toAbsolutePath().normalize().toString(), decoyTag);
      } catch (Exception e) {
        SwingUtils.showErrorDialog(parent, String.format("Fasta file %s could not be validated due to the following error:\n %s\n This job will be skipped.", run.fastaPath, e.getMessage()), "Fasta file validation failed");
        return false;
      }
    }
    return true;
  }

  /**
   * What running the {@code runs} in {@code edition} says about those whose Tools folder column named
   * another folder than the installation's, which an edition that locks the folder runs every job
   * with: one note per job ({@link ToolsFolder#ignoredJobFolderNote}). Empty in an edition that does
   * not lock it.
   */
  static List<String> ignoredToolsFolderNotes(List<BatchRun> runs, Edition edition) {
    final String installation = ToolsFolder.installation();
    return runs.stream()
        .map(run -> ToolsFolder.ignoredJobFolderNote(edition, jobLabel(run), run.toolsStr, installation))
        .filter(note -> !note.isEmpty())
        .collect(Collectors.toList());
  }

  /** {@link #ignoredToolsFolderNotes(List, Edition)} for the job {@code run} in this edition. */
  public static List<String> ignoredToolsFolderNotes(BatchRun run) {
    return ignoredToolsFolderNotes(List.of(run), Edition.CURRENT);
  }

  /** The job's name, or its output folder when it has none. */
  public static String jobLabel(BatchRun run) {
    return run.name != null && !run.name.trim().isEmpty() ? run.name : run.outputStr;
  }

  public static String getDecoyTagFromWorkflow(Path workflowPath) throws IOException {
    String tag = null;
    try (BufferedReader in = reader(workflowPath)) {
      String line;
      while ((line = in.readLine()) != null) {
        if (line.startsWith("database.decoy-tag")) {
          tag = line.split("=", 2)[1].trim();
          break;
        }
      }
    }
    return tag == null || tag.isEmpty() ? null : tag;   // empty (second-pass workflow): use the Database tab's tag
  }

  /** Writes a copy with the FASTA path: other jobs may share the workflow, and each reads it only as it starts. */
  public static Path editWorkflowFasta(Path workflowPath, Path fastaPath, Path dir) throws IOException {
    final StringBuilder sb = new StringBuilder();
    final String dbPath = "database.db-path=" + saveConvert(fastaPath.toAbsolutePath().normalize().toString(), false, true); // save absolute path of the fasta file
    boolean set = false;
    try (BufferedReader in = reader(workflowPath)) {
      String line;
      while ((line = in.readLine()) != null) {
        if (line.startsWith("database.db-path=")) {
          line = dbPath;
          set = true;
        }
        sb.append(line).append("\n");
      }
    }
    if (!set) {
      sb.append(dbPath).append("\n"); // the workflow has no database.db-path line
    }
    final Path copy = dir.resolve("fragpipe-batch-input_" + Integer.toHexString((workflowPath.toAbsolutePath().normalize() + "\n" + fastaPath.toAbsolutePath().normalize()).hashCode()) + TabWorkflow.workflowExt);
    try (BufferedWriter out = Files.newBufferedWriter(copy, StandardCharsets.UTF_8)) {
      out.write(sb.toString());
    }
    return copy;
  }
}
