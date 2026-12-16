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

package org.nesvilab.fragpipe.tools.fragviz;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.FileTime;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import org.jooq.lambda.Seq;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.cmd.PbiBuilder;
import org.nesvilab.fragpipe.cmd.ProcessBuilderInfo;
import org.nesvilab.fragpipe.messages.MissingAssetsException;
import org.nesvilab.fragpipe.tabs.TabRun;

/**
 * The summary report every run writes, {@value #FILE_NAME} in the output directory, written by FragViz
 * headlessly ({@code fragviz --summary <output dir>}) — a PDF of the Summary tab FragViz shows for the
 * result: the counts, the experiment design, the search settings and the workflow timing, every PSM
 * distribution, MSFragger's mass calibration, Percolator's feature weights, MSBooster's plots, a page
 * per run and every parameter. It replaced FragSummarizer's fragpipe-report.html, and the Run tab's
 * "Write summary report" check box ({@code tab-run.write_summary_report}) that turned it on is gone.
 *
 * <p>It is no step of the run's graph: the report reads the run's LOG (the timing, the calibration
 * tables, Percolator's weights), which the finalizer writes after every step — so a step would read an
 * earlier run's log, or none. The finalizer runs it once that log is saved, and adds what it prints to
 * the end of the log once it has ended ({@code FragpipeRun}). Every result is written by then, so a
 * report that is not written — FragViz missing, failing or stopped — is a warning, and fails nothing.
 *
 * <p>FragViz's headless commands never start a webview, so this also runs on display-less nodes.
 */
public final class FragVizSummary {

  public static final String NAME = "FragViz summary report";
  public static final String FILE_NAME = "fragpipe-report.pdf";
  /** Said when Stop was pressed while the report was written. */
  public static final String STOPPED_NOTE = "WARNING: Stopped while writing the summary report: " + FILE_NAME
      + " was not written. The run's results are complete.";
  /** Said when Stop was pressed as FragViz ended, once it had written the report. */
  public static final String STOPPED_AFTER_NOTE = "Stopped after the summary report was written: " + FILE_NAME
      + " and the run's results are complete.";

  private FragVizSummary() {
  }

  /** The report a run in {@code workDir} writes: {@value #FILE_NAME}, inside it. */
  public static Path reportPath(Path workDir) {
    return workDir.toAbsolutePath().normalize().resolve(FILE_NAME);
  }

  /**
   * When the report in {@code workDir} was last written, or null if there is none. FragViz writes a report
   * beside it and renames it over the report, so a report with a new time is whole.
   */
  public static FileTime reportTime(Path workDir) {
    try {
      return Files.getLastModifiedTime(reportPath(workDir));
    } catch (IOException e) {
      return null;
    }
  }

  /**
   * FragViz's arguments, after the binary, for the report of {@code workDir}.
   *
   * @param glycanTypes the Glyco tab's glycan types in their compact form, given as {@code --glycan-types}; null while
   *     they are the defaults
   */
  static List<String> summaryArgs(Path workDir, String glycanTypes) {
    final Path wd = workDir.toAbsolutePath().normalize();
    final List<String> args = new ArrayList<>(Arrays.asList("--summary", wd.toString(), "--out", reportPath(wd).toString()));
    if (glycanTypes != null && !glycanTypes.isEmpty()) {
      args.add("--glycan-types");
      args.add(glycanTypes);
    }
    // --overwrite: the report an earlier run in this folder wrote.
    args.add("--overwrite");
    return args;
  }

  /**
   * This OS's FragViz binary, or null when it is not in the tools folder. A run without it runs on, and
   * says at its end that it wrote no report ({@link #notFoundNote()}): no dialog, as the report is no step
   * a user turned on.
   */
  public static Path locate() {
    try {
      final List<Path> bin = FragpipeLocations.get().tryLocate(Seq.of(TabRun.FRAGVIZ.forThisPlatform()));
      return bin.isEmpty() ? null : bin.get(0);
    } catch (MissingAssetsException e) {
      return null;
    }
  }

  /** Said at the end of a run when {@link #locate()} found no FragViz. */
  public static String notFoundNote() {
    return "WARNING: The summary report (" + FILE_NAME + ") was not written: FragViz ("
        + TabRun.FRAGVIZ.forThisPlatform() + ") is not in the tools folder.";
  }

  /**
   * The process that writes the report. Every result is already written by then, so a report that
   * cannot be written is said on the console and fails nothing.
   */
  public static ProcessBuilderInfo processInfo(Path binary, Path workDir, String glycanTypes) {
    final List<String> cmd = new ArrayList<>();
    cmd.add(binary.toAbsolutePath().normalize().toString());
    cmd.addAll(summaryArgs(workDir, glycanTypes));
    final ProcessBuilder pb = new ProcessBuilder(cmd);
    pb.directory(workDir.toFile());
    return new PbiBuilder().setPb(pb).setName(NAME).setIgnoreNonZeroExit(true).create();
  }
}
