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

import static org.nesvilab.fragpipe.tabs.TabWorkflow.manifestExt;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.tools.diann.FragReporterPanel;
import org.nesvilab.utils.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * FragReporter: rolls a precursor report up to gene / protein / peptide / modified-peptide /
 * site level. Two callers produce two nodes of this type, differing only in which report they
 * read and how much of the report configuration applies:
 * <ul>
 *   <li>{@link #configureDiaReport} — DIA-NN's {@code dia-quant-output/report.tsv},
 *       configured from the DIA-NN panel's Reports group in the Quant tab.</li>
 *   <li>{@link #configureSkylineReport} — Skyline's exported
 *       {@code skyline_files/fragpipe_skyline_quant.csv}, configured from the Skyline panel,
 *       which exposes only a mod tag, a site probability and one q-value.</li>
 * </ul>
 * A node of its own rather than a step inside the command that produced its input, because
 * FragReporter is nobody's private business: it reads a file off disk, its settings live in
 * their own panel, and "skip quantification, run FragReporter only" is then simply this node
 * running while the engine node does not.
 * <p>
 * On the DIA side only DIA-NN drives it. FragDIA writes its own peptide, protein, gene and site
 * reports, and no {@code report.tsv}.
 */
public class CmdFragReporter extends CmdBase {

  private static final Logger log = LoggerFactory.getLogger(CmdFragReporter.class);
  public static final String NAME = "FragReporter";
  /** Node name for the Skyline-side instance, so the two are told apart in the log. */
  public static final String NAME_SKYLINE = "FragReporter (Skyline)";
  public static final String JAR = "tools/supporting/fragreporter/FragReporter-*.jar";

  private final String cmdName;

  public CmdFragReporter(boolean isRun, Path workDir) {
    this(isRun, workDir, NAME);
  }

  public CmdFragReporter(boolean isRun, Path workDir, String cmdName) {
    super(isRun, workDir);
    this.cmdName = cmdName;
  }

  @Override
  public String getCmdName() {
    return cmdName;
  }

  /**
   * Reports over the precursor report DIA-NN wrote.
   * <p>
   * The reports an earlier run left in the folder are deleted first; see
   * {@link #listReports(Path)}.
   *
   * @param jarFragpipe runs the step that deletes the earlier reports
   * @param normalizeIntensity {@link FragReporterPanel#effectiveNormalizeIntensity}, which
   *     applies DIA-NN's normalization setting to the user's choice.
   * @param isTransferLearningPrediction suppresses PTM localization, which a predicted
   *     library's precursor report cannot support.
   */
  public boolean configureDiaReport(Path jarFragpipe, int ramGb, String fastaFile,
      String decoyTag, FragReporterPanel panel, boolean normalizeIntensity,
      boolean isTransferLearningPrediction) {

    initPreConfig();

    // The folder DIA-NN writes to; see CmdFragDia.OUTPUT_DIR for why the engines share it.
    final Path outDir = wd.resolve(CmdFragDia.OUTPUT_DIR);
    final List<String> cmd = baseCmd(ramGb, outDir.resolve("report.tsv"), outDir);
    if (cmd == null) {
      return false;
    }

    cmd.add("--fasta");
    cmd.add(fastaFile);
    cmd.add("--mod-tag");
    cmd.add(panel.getModTag());
    cmd.add("--min-site-prob");
    cmd.add(String.valueOf(panel.getSiteProb()));
    cmd.add("--level");
    cmd.add(panel.getReportLevels());
    cmd.add("--qvalue");
    cmd.add(String.valueOf(panel.getRunSpecificPrecursorQvalue()));
    cmd.add("--global-qvalue");
    cmd.add(String.valueOf(panel.getGlobalPrecursorQvalue()));
    cmd.add("--pg-qvalue");
    cmd.add(String.valueOf(panel.getRunSpecificProteinQvalue()));
    cmd.add("--global-pg-qvalue");
    cmd.add(String.valueOf(panel.getGlobalProteinQvalue()));
    if (decoyTag != null && !decoyTag.isEmpty()) {
      cmd.add("--decoy-tag");
      cmd.add(decoyTag);
    }
    cmd.add("--cross-run-norm");
    // Selects the normalized arrays rather than computing them: off for DIA-NN run with --no-norm.
    cmd.add(normalizeIntensity ? "1" : "0");
    if (panel.isUseMaxLFQ()) {
      cmd.add("--agg-method");
      cmd.add("maxlfq");
    }
    if (panel.isRecalculateQvalue()) {
      cmd.add("--recalculate");
      cmd.add("1");
    }
    if (isTransferLearningPrediction) {
      cmd.add("--ptm-loc");
      cmd.add("0");
    }
    final String extraOpts = panel.getFragReporterCmdOpts();
    if (extraOpts != null && !extraOpts.isEmpty()) {
      // Split into separate argv entries; see the note in CmdDiann for why one element does
      // not work. No FragReporter argument contains a space, so whitespace is a safe delimiter.
      cmd.addAll(StringUtils.splitCommandLine(extraOpts));
    }

    // The earlier reports are deleted as this node's first step rather than now, so that a dry
    // run, or a run that stops before FragReporter, leaves them in place. Non-fatal: a report
    // still open in another program (Excel locks it on Windows) cannot be deleted, and that must
    // not stop a run whose engine has already finished. FragReporter fails on its own if it has
    // to overwrite such a file.
    final List<Path> earlierReports = listReports(outDir);
    if (!earlierReports.isEmpty()) {
      for (ProcessBuilder pb : ToolingUtils.pbsDeleteFiles(jarFragpipe, true, earlierReports)) {
        pbis.add(new PbiBuilder().setPb(pb).setName(getCmdName() + " delete earlier reports")
            .setIgnoreNonZeroExit(true).create());
      }
    }
    addProcess(cmd, outDir);
    isConfigured = true;
    return true;
  }

  /**
   * The reports in {@code dir} that FragReporter wrote in an earlier run. It names each report
   * after the settings that produced it ({@code abundance_protein_MS2quant_Norm_maxlfq.tsv} and
   * so on) and writes only the ones a run asks for, so reports from earlier runs with other
   * settings would otherwise sit next to the new ones, looking just as current. FragReporter is
   * the only step that writes {@code abundance_*.tsv} into the DIA output folder, and nothing
   * reads them before it runs.
   */
  private static List<Path> listReports(Path dir) {
    if (!Files.isDirectory(dir)) {
      return Collections.emptyList();
    }
    try (Stream<Path> files = Files.list(dir)) {
      return files
          .filter(f -> {
            final String name = f.getFileName().toString();
            return name.startsWith("abundance_") && name.endsWith(".tsv") && Files.isRegularFile(f);
          })
          .sorted()
          .collect(Collectors.toList());
    } catch (IOException e) {
      log.warn("Could not list the reports of an earlier run in {}: {}", dir, e.getMessage());
      return Collections.emptyList();
    }
  }

  /**
   * Reports over the quant result Skyline exported. The Skyline panel exposes only these three
   * settings, so the DIA-side report levels, aggregation and q-value filters do not apply here
   * and FragReporter is left on its defaults for them.
   */
  public boolean configureSkylineReport(int ramGb, String modTag, float siteProb, float qValue) {

    initPreConfig();

    final Path outDir = wd.resolve(CmdSkyline.OUTPUT_DIR);
    final List<String> cmd = baseCmd(ramGb, outDir.resolve("fragpipe_skyline_quant.csv"), outDir);
    if (cmd == null) {
      return false;
    }

    cmd.add("--qvalue");
    cmd.add(String.valueOf(qValue));
    cmd.add("--mod-tag");
    cmd.add(modTag);
    cmd.add("--min-site-prob");
    cmd.add(String.valueOf(siteProb));

    addProcess(cmd, outDir);
    isConfigured = true;
    return true;
  }

  /**
   * The invocation both variants share: the JVM, the jar, and the three arguments that say
   * what to read and where to write. Returns null if the jar is missing, which
   * {@code checkMissing} has already reported.
   */
  private List<String> baseCmd(int ramGb, Path prFile, Path outDir) {
    final List<Path> classpathJars = FragpipeLocations.checkMissing(Stream.of(JAR));
    if (classpathJars == null) {
      return null;
    }
    final List<String> cmd = new ArrayList<>();
    cmd.addAll(Fragpipe.getJavaCmd());
    cmd.add("-Xmx" + ramGb + "G");
    cmd.add("-jar");
    cmd.add(constructClasspathString(classpathJars));
    cmd.add("--pr");
    cmd.add(prFile.toAbsolutePath().normalize().toString());
    cmd.add("--exp-ann");
    cmd.add(wd.resolve("fragpipe-files" + manifestExt).toAbsolutePath().normalize().toString());
    cmd.add("--out-dir");
    cmd.add(outDir.toAbsolutePath().normalize().toString());
    return cmd;
  }

  private void addProcess(List<String> cmd, Path outDir) {
    final ProcessBuilder pb = new ProcessBuilder(cmd);
    pb.directory(outDir.toFile());
    pbis.add(new PbiBuilder().setPb(pb).setName(getCmdName() + " generate site reports").create());
  }
}
