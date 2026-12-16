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

import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.messages.MissingAssetsException;
import org.nesvilab.fragpipe.tools.fpopreporter.FpopReporterParams;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModSyntax;
import org.nesvilab.utils.StringUtils;
import org.nesvilab.utils.SwingUtils;

import java.awt.Component;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.stream.Stream;

import org.jooq.lambda.Seq;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * Runs FPOP-Reporter, the post-quant extent-of-modification (EOM) report generator for FPOP (fast
 * photochemical oxidation of proteins) data. EOM = modified intensity / (modified + unmodified
 * intensity); FPOP-Reporter rolls the quant tables up to peptide- and site-level EOM tables, written
 * to {@value #OUTPUT_DIR_NAME} in the results folder.
 *
 * <p>It reads a quant tool's output rather than the raw data, so it must run after every quant tool
 * has finished, and the tool matching the selected mode must have run (IonQuant for LFQ, the
 * TMT/Philosopher psm.tsv channels for TMT, FragDIA or DIA-NN for DIA). Its options are all user choices from
 * the Special Reports tab's FPOP-Reporter panel — unlike GlycoReporter, it does not mirror the upstream
 * tool's processing settings — so {@code configure} only supplies the paths the run determines.
 */
public class CmdFpopReporter extends CmdBase {
  private static final Logger log = LoggerFactory.getLogger(CmdFpopReporter.class);
  public static final String NAME = "FPOP-Reporter";
  public static final String JAR_NAME = "tools/supporting/fpop-reporter/fpopreporter-*.jar";
  private static final String JAR_MAIN_CLASS = "fpopreporter.FpopReporter";
  /** FPOP-Reporter is self-contained: it reads only TSV tables, so it needs no other jars. */
  private static final String[] JAR_DEPS = {};
  public static final String OUTPUT_DIR_NAME = "fpop-reports";
  /** FragDIA's precursor table, which FPOP-Reporter reads in DIA mode. */
  static final String FRAGDIA_TABLE = "combined_precursor.tsv";
  /**
   * DIA-NN's long report, which FPOP-Reporter also reads in DIA mode. The panel has no options for it,
   * so FPOP-Reporter reads it with its defaults: precursor q-value 0.01, the MS2 quantity, normalized.
   */
  static final String DIANN_REPORT = "report.tsv";

  /** The table FPOP-Reporter reads in DIA mode: FragDIA's when FragDIA runs, else DIA-NN's. */
  public static Path diaInput(Path workdir, boolean fragDia) {
    return workdir.resolve(CmdFragDia.OUTPUT_DIR).resolve(fragDia ? FRAGDIA_TABLE : DIANN_REPORT);
  }

  public CmdFpopReporter(boolean isRun, Path workDir) {
    super(isRun, workDir);
  }

  @Override
  public String getCmdName() {
    return NAME;
  }

  /**
   * @param params            the panel's options, with {@code AUTO} already resolved to a concrete mode.
   * @param sourceToolRunning whether the quant tool matching the selected mode is enabled in the
   *                          workflow. FPOP-Reporter rolls up that tool's output, so it must run or
   *                          have been run previously in this result folder.
   * @param diaReportTsv      the table FPOP-Reporter reads in DIA mode, from {@link #diaInput}.
   * @param diaFastaFile      the protein FASTA used for DIA protein-position resolution.
   */
  public boolean configure(Component comp,
                           Path workdir,
                           int ramGb,
                           FpopReporterParams params,
                           boolean sourceToolRunning,
                           Path diaReportTsv,
                           String diaFastaFile) {
    initPreConfig();

    final List<Path> classpathJars = FragpipeLocations.checkMissing(Seq.of(JAR_NAME).concat(JAR_DEPS));
    if (classpathJars == null) {
      return false;
    }

    final FpopReporterParams.Mode mode = params.getMode();

    // The FPOP labels are the numerator of every number FPOP-Reporter writes, so there is nothing to
    // report without them.
    final String fpopMods = params.fpopModsArg();
    if (fpopMods == null) {
      showError(comp, String.format("%s is set to run with custom FPOP modifications, but no specification was given. "
              + "Enter the modifications to treat as FPOP labels in the 'Custom modifications' box on the Special Reports tab "
              + "(e.g. \"15.9949@MWYFHILV,-30.0106@DE\"), or pick one of the built-in labelling chemistries.", NAME));
      return false;
    }
    // A chemistry may be written in the custom modification syntax FragCast and MSBooster read too; FPOP-Reporter
    // refuses an entry that does not follow it, so it is refused before the run starts.
    final String fpopModsProblem = CustomModSyntax.fpopProblem(fpopMods);
    if (fpopModsProblem != null) {
      showError(comp, fpopModsProblem);
      return false;
    }

    // Background subtraction needs a sample side and a background side; one alone can only be a
    // half-finished setup, and FPOP-Reporter rejects it.
    if (params.hasPartialBackgroundSubtraction()) {
      showError(comp, String.format("%s background subtraction needs both the sample and the background run labels, "
              + "but only the %s labels were given on the Special Reports tab. Fill in both, or clear both.",
          NAME, StringUtils.isNotBlank(params.getSampleLabel()) ? "sample" : "background"));
      return false;
    }

    // FPOP-Reporter is a pure rollup over the upstream quant tool's output, so that tool must run.
    // Do not prevent the run in case the quant tool was run previously, but do warn the user.
    if (!sourceToolRunning) {
      String tool;
      switch (mode) {
        case TMT:
          tool = "TMT-Integrator (isobaric quantification)";
          break;
        case DIA:
          tool = "FragDIA (DIA quantification)";
          break;
        case LFQ:
        default:
          tool = "IonQuant";
          break;
      }
      String msg = String.format("%s is set to run in %s mode, but %s is not enabled in the workflow. "
              + "%s computes the extent of modification from that tool's output, so it must run or have been run "
              + "previously in this result folder. Please confirm that %s was previously run, or enable it.",
          NAME, mode.name(), tool, NAME, tool);
      if (Fragpipe.headless) {
        log.warn(msg);
      } else {
        SwingUtils.showInfoDialog(comp, msg, NAME + " warning");
      }
    }

    // FPOP-Reporter writes its tables into --out, but does not create the directory itself.
    final Path outDir = workdir.resolve(OUTPUT_DIR_NAME).toAbsolutePath().normalize();
    try {
      Files.createDirectories(outDir);
    } catch (IOException ex) {
      showError(comp, String.format("Could not create the %s output directory %s: %s", NAME, outDir, ex.getMessage()));
      return false;
    }

    List<String> cmd = new ArrayList<>();
    cmd.addAll(Fragpipe.getJavaCmd());
    cmd.add("-Xmx" + ramGb + "G");
    cmd.add("-cp");
    cmd.add(constructClasspathString(classpathJars));
    cmd.add(JAR_MAIN_CLASS);

    cmd.add("--mode");
    cmd.add(mode.cliValue());
    cmd.add("--out");
    cmd.add(outDir.toString());
    cmd.add("--fpop-mods");
    cmd.add(fpopMods);
    cmd.add("--charge-states");
    cmd.add(params.chargeStatesArg());
    cmd.add("--report-metric");
    cmd.add(params.reportMetricArg());
    if (params.getTopN() > 0) {
      cmd.add("--top-n");
      cmd.add(String.valueOf(params.getTopN()));
    }

    switch (mode) {
      case LFQ:
        cmd.add("--folder");
        cmd.add(workdir.toAbsolutePath().normalize().toString());
        addSiteLocalization(cmd, params);
        break;
      case TMT:
        cmd.add("--folder");
        cmd.add(workdir.toAbsolutePath().normalize().toString());
        addPositive(cmd, "--min-prob", params.getMinProbability());
        addPositive(cmd, "--min-purity", params.getMinPurity());
        addPositive(cmd, "--min-channel-intensity", params.getMinChannelIntensity());
        addSiteLocalization(cmd, params);
        break;
      case DIA:
        cmd.add("--report");
        cmd.add(diaReportTsv.toAbsolutePath().normalize().toString());
        if (StringUtils.isNotBlank(diaFastaFile)) {
          cmd.add("--fasta");
          cmd.add(diaFastaFile);
        }
        // FragDIA has already applied its q-value thresholds, chosen the quantity and resolved every
        // modification to a mass, so its table needs no more options. The localization probabilities
        // come from the psm.tsv of the library search, which FPOP-Reporter finds in the result folder.
        // DIA-NN's report is read with FPOP-Reporter's defaults for --qvalue, --quant and --normalize;
        // it names modifications by UniMod accession, so it gets FragPipe's own UniMod table for the
        // accessions the built-in list does not know, and its localization is copied in by the
        // propagation step.
        if (DIANN_REPORT.equals(String.valueOf(diaReportTsv.getFileName()))) {
          try {
            final Path unimod = FragpipeLocations.get().tryLocate(Stream.of(ToolingUtils.UNIMOD_OBO)).get(0);
            cmd.add("--unimod");
            cmd.add(unimod.toString());
          } catch (MissingAssetsException e) {
            log.warn("{} runs without FragPipe's UniMod table, which is missing: {}", NAME, e.getNotExisting());
          }
        }
        addSiteLocalization(cmd, params);
        break;
    }

    if (params.hasBackgroundSubtraction()) {
      cmd.add("--sample-label");
      cmd.add(params.getSampleLabel());
      cmd.add("--background-label");
      cmd.add(params.getBackgroundLabel());
      if (StringUtils.isNotBlank(params.getBackgroundMods())) {
        cmd.add("--background-mods");
        cmd.add(params.getBackgroundMods());
      }
    }

    // User-provided advanced options are appended last so they override all derived values
    // (FPOP-Reporter's option parser keeps the last occurrence of each --option).
    cmd.addAll(tokenizeAdvancedOptions(params.getAdvancedOptions()));

    ProcessBuilder pb = new ProcessBuilder(cmd);
    pb.directory(wd.toFile());
    pbis.add(PbiBuilder.from(pb));

    isConfigured = true;
    return true;
  }

  /**
   * Append the site-localization options (every mode). The threshold gates the other two:
   * FPOP-Reporter treats either without it as an error, since it can only mean the user expected a
   * filter that would not have been applied.
   */
  private static void addSiteLocalization(List<String> cmd, FpopReporterParams params) {
    if (!params.isSiteLocalizationFiltering()) {
      return;
    }
    cmd.add("--min-site-prob");
    cmd.add(String.valueOf(params.getMinSiteProb()));
    cmd.add("--site-prob-runs");
    cmd.add(params.siteProbRunsArg());
    cmd.add("--unlocalized-mods");
    cmd.add(params.unlocalizedModsArg());
  }

  /** Add {@code --flag value} only for a filter that is actually on; zero means "no filtering". */
  private static void addPositive(List<String> cmd, String flag, double value) {
    if (value > 0) {
      cmd.add(flag);
      cmd.add(String.valueOf(value));
    }
  }

  private void showError(Component comp, String msg) {
    if (Fragpipe.headless) {
      log.error(msg);
    } else {
      SwingUtils.showErrorDialog(comp, msg, NAME + " error");
    }
  }

  /** Split the free-form advanced-options string into individual command-line tokens. */
  private static List<String> tokenizeAdvancedOptions(String advancedOptions) {
    List<String> tokens = new ArrayList<>();
    if (StringUtils.isBlank(advancedOptions)) {
      return tokens;
    }
    for (String token : advancedOptions.trim().split("\\s+")) {
      if (!token.isEmpty()) {
        tokens.add(token);
      }
    }
    return tokens;
  }
}
