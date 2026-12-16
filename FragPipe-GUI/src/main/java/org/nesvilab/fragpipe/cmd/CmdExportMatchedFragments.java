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

import java.awt.Component;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import org.jooq.lambda.Seq;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.tabs.TabRun;
import org.nesvilab.fragpipe.tools.fragviz.FragVizAnnotateParams;
import org.nesvilab.utils.SwingUtils;

/**
 * The Run tab's "Export matched fragments": writes each PSM's matched fragment ions into psm.tsv by
 * running FragViz headlessly ({@code fragviz --annotate <result folder>}). FragViz appends five
 * columns per ion group to every experiment's psm.tsv, in place (the ions, their observed m/z and
 * intensities, their theoretical m/z and ppm errors; the {@code frag_rem_}, {@code pep_rem_},
 * {@code diag_} and {@code paired_} groups where the result has them), and replaces the columns an
 * earlier annotation wrote, so a re-run is safe. It reads the ion series, tolerance and glycan and
 * labile settings from the result's own fragpipe.workflow, MSFragger pepXML or log; the Run tab's
 * annotation settings ({@link FragVizAnnotateParams}) only override FragViz's defaults. FragViz names
 * a glycopeptide's ions by composition with FragPipe's glycan tables, which it carries, and the
 * glycan residues and modifications the workflow adds.
 *
 * <p>FragViz's headless commands never start a webview, so this also runs on display-less nodes.
 */
public class CmdExportMatchedFragments extends CmdBase {

  public static final String NAME = "ExportMatchedFragments";

  public CmdExportMatchedFragments(boolean isRun, Path workDir) {
    super(isRun, workDir);
  }

  @Override
  public String getCmdName() {
    return NAME;
  }

  /** FragViz's arguments, after the binary, for annotating the psm.tsv files of {@code workDir}. */
  static List<String> annotateArgs(Path workDir, int nThreads, FragVizAnnotateParams params) {
    List<String> args = new ArrayList<>();
    args.add("--annotate");
    args.add(workDir.toAbsolutePath().normalize().toString());
    args.add("--threads");
    args.add(Integer.toString(nThreads));
    args.addAll(params.toCliArgs());
    return args;
  }

  /**
   * @param unreadable the saved settings that could not be read (a workflow edited by hand), each
   *     a line naming the key: the run stops on them rather than annotate with other settings.
   */
  public boolean configure(Component comp, Path workDir, int nThreads, FragVizAnnotateParams params,
      List<String> unreadable) {
    initPreConfig();

    final List<String> problems = new ArrayList<>(unreadable);
    problems.addAll(params.check());
    if (!problems.isEmpty()) {
      SwingUtils.showErrorDialog(comp, "The annotation settings for 'Export matched fragments' (Run tab) "
          + "cannot be used:\n" + String.join("\n", problems), getCmdName() + " error");
      return false;
    }

    final List<Path> bin = FragpipeLocations.checkMissing(Seq.of(TabRun.FRAGVIZ.forThisPlatform()));
    if (bin == null || bin.isEmpty()) {
      return false;
    }

    List<String> cmd = new ArrayList<>();
    cmd.add(bin.get(0).toAbsolutePath().normalize().toString());
    cmd.addAll(annotateArgs(workDir, nThreads, params));

    ProcessBuilder pb = new ProcessBuilder(cmd);
    pb.directory(workDir.toFile());
    // The matched fragments are a result the user asked for, as FragAnnotator's were: a failed
    // annotation fails the run rather than leave psm.tsv without them unnoticed.
    pbis.add(new PbiBuilder().setPb(pb).setName(NAME).create());

    isConfigured = true;
    return true;
  }
}
