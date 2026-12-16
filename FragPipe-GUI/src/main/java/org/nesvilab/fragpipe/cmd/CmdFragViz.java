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

package org.nesvilab.fragpipe.cmd;

import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import org.jooq.lambda.Seq;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.tabs.TabRun;

/**
 * Packages the finished results into a FragViz project, {@code <output dir name>.fragviz} in the
 * output directory, by running FragViz headlessly ({@code fragviz --pack}). The project carries the
 * result files FragViz reads, so it can be opened on another computer. A linked project records
 * where the raw files are; an embedded one also carries them (mzML converted to FragViz's mzBIN,
 * Bruker .d folders stored whole), and can be much larger.
 *
 * <p>The summary report is not written here but by
 * {@link org.nesvilab.fragpipe.tools.fragviz.FragVizSummary}, once the finalizer has saved the run's
 * log, which the report reads.
 *
 * <p>FragViz's headless commands never start a webview, so this also runs on display-less nodes.
 * It reads every tool's output, so it runs after every other tool.
 */
public class CmdFragViz extends CmdBase {

  public static final String NAME = "FragViz project";
  public static final String EXTENSION = ".fragviz";

  public CmdFragViz(boolean isRun, Path workDir) {
    super(isRun, workDir);
  }

  @Override
  public String getCmdName() {
    return NAME;
  }

  /** The project file a run in {@code workDir} writes: named after the folder, inside it. */
  public static Path projectPath(Path workDir) {
    final Path wd = workDir.toAbsolutePath().normalize();
    final Path folderName = wd.getFileName(); // null for a drive root
    return wd.resolve((folderName == null ? "fragpipe" : folderName.toString()) + EXTENSION);
  }

  /**
   * FragViz's arguments, after the binary, for packing {@code workDir}.
   *
   * @param glycanTypes the Glyco tab's glycan types in their compact form, given as {@code --glycan-types}; null while
   *     they are the defaults
   */
  static List<String> packArgs(Path workDir, boolean embedRaw, String glycanTypes) {
    final Path wd = workDir.toAbsolutePath().normalize();
    List<String> args = new ArrayList<>();
    args.add("--pack");
    args.add(wd.toString());
    args.add("--out");
    args.add(projectPath(wd).toString());
    args.add("--raw");
    args.add(embedRaw ? "embed" : "link");
    if (glycanTypes != null && !glycanTypes.isEmpty()) {
      args.add("--glycan-types");
      args.add(glycanTypes);
    }
    args.add("--overwrite"); // the project an earlier run in this folder wrote
    return args;
  }

  /**
   * @param glycanTypes the Glyco tab's glycan types in their compact form; null while they are the defaults
   */
  public boolean configure(Path workDir, boolean embedRaw, String glycanTypes) {
    initPreConfig();

    final List<Path> bin = FragpipeLocations.checkMissing(Seq.of(TabRun.FRAGVIZ.forThisPlatform()));
    if (bin == null || bin.isEmpty()) {
      return false;
    }

    List<String> cmd = new ArrayList<>();
    cmd.add(bin.get(0).toAbsolutePath().normalize().toString());
    cmd.addAll(packArgs(workDir, embedRaw, glycanTypes));

    ProcessBuilder pb = new ProcessBuilder(cmd);
    pb.directory(workDir.toFile());
    // Every result is already written by now: a project that could not be packed (no room for the
    // embedded raw data, say) is reported, but does not fail the run or skip the steps after it.
    pbis.add(new PbiBuilder().setPb(pb).setName(NAME).setIgnoreNonZeroExit(true).create());

    isConfigured = true;
    return true;
  }
}
