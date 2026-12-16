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

import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.fragpipe.cmd.CmdTransferLearning.Credential;
import org.nesvilab.fragpipe.tools.denovo.DeNovoPanel;
import org.nesvilab.fragpipe.tools.denovo.FragNovoLocal;
import org.nesvilab.fragpipe.tools.enums.MassTolUnits;
import org.nesvilab.utils.StringUtils;
import org.nesvilab.utils.SwingUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.awt.*;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.InvalidPathException;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;

/**
 * FragNovo de novo sequencing of the DDA files. Every step runs the bundled binary
 * ({@link FragNovoLocal}), except fine-tuning and prediction with "Remote server", which
 * FragNovo-client sends to the server. Fine-tuning and prediction read {@value #CONFIG_FILE};
 * selecting the training run and FASTA augmentation take their inputs as options. Every step writes
 * into {@value #OUTPUT_DIR}. Prediction writes FragNovo's top 5 candidates of each spectrum, ranked 1
 * to 5 in {@code candidate_rank} (fewer when fewer pass its filters, such as the precursor mass
 * match and the peptide length range), each with its per-residue {@code AA_post_score}.
 * {@link CmdDeNovoMerge} then merges the predictions into psm.tsv, giving each PSM the best of its
 * spectrum's candidates.
 *
 * <p>FASTA augmentation runs here only when the predictions are not merged into psm.tsv, and then
 * adds the peptide of each spectrum's rank-1 candidate only. A run that merges augments the FASTA in
 * {@link CmdDeNovoMerge} instead, after the merge, with only the candidates the merge wrote to
 * psm.tsv whose DB vs FragNovo is {@code differ} or {@code denovo_only}. Either way it writes
 * {@link #augmentedFasta}.
 *
 * <p>Prediction writes every candidate, whatever its score. The tab's score threshold is applied
 * after it, each time with {@code --min-score}: by FASTA augmentation to every peptide it adds, and
 * by the merge only to the candidates of the scans it appends as new rows, not to those of database
 * PSMs.
 */
public class CmdDeNovo extends CmdBase {

  private static final Logger log = LoggerFactory.getLogger(CmdDeNovo.class);
  /** Found by its version in FragNovo's folder in tools/, so upgrading it takes only swapping the jar. */
  public static final String JAR_FRAGNOVO_CLIENT = "tools/engines/fragnovo/FragNovo-client-*.jar";
  public static final String JAR_FRAGNOVO_MAIN_CLASS = "fragnovo.client.FragNovoCli";
  public static String NAME = "FragNovo";
  static final String OUTPUT_DIR = "FragNovo";
  static final String CONFIG_FILE = "fragnovo_config.yml";
  static final String MZML_LIST_FILE = "filelist_fragnovo.txt";
  static final String PSM_LIST_FILE = "filelist_fragnovo_psm.txt";
  static final String RESULTS_LIST_FILE = "filelist_fragnovo_results.txt";
  private static final String LORA_WEIGHTS = "lora_weights.tar";

  /** What a run predicts with, and whether it fine-tunes that first. */
  public enum Source {
    /** The built-in model. */
    BUILT_IN(false, true),
    /** A LoRA adapter fine-tuned on this run's PSMs, then prediction with it. */
    FINE_TUNE_AND_PREDICT(true, true),
    /** A LoRA adapter fine-tuned on this run's PSMs, without prediction. */
    FINE_TUNE_ONLY(true, false),
    /** The LoRA adapter in the {@code lora_weights.tar} named on the tab. */
    LORA_WEIGHTS(false, true);

    final boolean fineTunes;
    final boolean predicts;

    Source(boolean fineTunes, boolean predicts) {
      this.fineTunes = fineTunes;
      this.predicts = predicts;
    }
  }

  public CmdDeNovo(boolean isRun, Path workDir) {
    super(isRun, workDir);
  }

  @Override
  public String getCmdName() {
    return NAME;
  }

  /**
   * @param dirTools         the tools folder holding the binary, the models and the client jar
   * @param msboosterCalFile the calibration curve MSBooster writes during this run
   *                         ({@link CmdMSBooster#rtCalibrationFile}), or null when MSBooster is
   *                         not part of it
   * @param remoteRequests   the tab's settings that ask for the FragNovo server outright in an
   *                         edition without one ({@code DeNovoPanel.remoteRequests()}); the run
   *                         stops on any
   * @param loraWeightsPath  the adapter {@link Source#LORA_WEIGHTS} applies; ignored by the others
   * @param timeout          the tab's prediction timeout: how long, in seconds, each prediction job
   *                         may run on the server. Fine-tuning on the server gets
   *                         {@link DeNovoPanel#MAX_TIMEOUT_SECONDS} instead, 24 h, since fine-tuning
   *                         on this computer has no time limit. Ignored in local mode.
   * @param scoreThreshold   the tab's score threshold: only rank-1 candidates scoring at least this
   *                         add their peptides to the FASTA; prediction itself keeps every score
   * @param merges           the predictions are merged into psm.tsv ({@link CmdDeNovoMerge#runs}),
   *                         which then augments the FASTA itself, so this run does not
   * @param minLength        the shortest peptide prediction writes, from the MSFragger tab
   * @param maxLength        the longest peptide prediction writes, from the MSFragger tab
   * @param license          the license file FragPipe found
   *                         ({@link org.nesvilab.fragpipe.FragpipeLocations#locateLicense}), named
   *                         with {@code --license} to every step the binary runs here, or null for
   *                         none; FragpipeRun names it to a commercial FragNovo only, and
   *                         FragNovo-client is never given it
   */
  public boolean configure(Component comp,
      Path dirTools,
      boolean isLocalMode,
      Path msboosterCalFile,
      String credentialPath,
      List<String> remoteRequests,
      Collection<LcmsFileGroup> lcmsFileGroups,
      Source source,
      int precursorMassTol,
      int isotopeErrorMin,
      int isotopeErrorMax,
      boolean useIrt,
      String newTokens,
      String loraWeightsPath,
      String calFilePath,
      String modelName,
      int timeout,
      float scoreThreshold,
      String fastaPath,
      String decoyPrefix,
      boolean merges,
      int threads,
      double fragTol,
      MassTolUnits fragTolUnit,
      int minLength,
      int maxLength,
      Path license) {

    initPreConfig();

    if (refuseRemoteRequests(comp, remoteRequests)) {
      return false;
    }

    final List<InputLcmsFile> ddaFiles = lcmsFileGroups.stream()
        .flatMap(group -> group.lcmsFiles.stream())
        .filter(CmdDeNovo::isDda)
        .collect(Collectors.toList());
    if (ddaFiles.isEmpty()) {
      return error(comp, "No DDA LCMS files found for de novo sequencing.");
    }
    final String collision = runNameCollision(ddaFiles);
    if (collision != null) {
      return error(comp, collision);
    }
    final List<Path> mzmlFiles = ddaFiles.stream()
        .map(CmdDeNovo::resolveUncalibratedMzml)
        .collect(Collectors.toList());

    final boolean augmentsFasta = source.predicts && StringUtils.isNotBlank(fastaPath) && !merges;

    Credential credential = null;
    final String missing;
    if (isLocalMode) {
      missing = FragNovoLocal.missingAssetsMessage(dirTools, modelName, Edition.CURRENT);
    } else {
      if (StringUtils.isBlank(credentialPath)) {
        return error(comp, "A credential file is required for De Novo sequencing.");
      }
      try {
        credential = CmdTransferLearning.parseCredential(credentialPath);
      } catch (Exception e) {
        return error(comp, "Failed to read the credential file: " + e.getMessage());
      }
      if (StringUtils.isBlank(credential.url)) {
        return error(comp, "URL is required for De Novo sequencing.");
      }
      if (StringUtils.isBlank(credential.apiKey)) {
        return error(comp, "API key is required for De Novo sequencing.");
      }
      // the binary for this node's own steps; a merge checks for it itself (CmdDeNovoMerge)
      missing = FragNovoLocal.missingRemoteAssetsMessage(dirTools, JAR_FRAGNOVO_CLIENT,
          source.fineTunes || augmentsFasta);
    }
    if (missing != null) {
      return error(comp, missing);
    }

    // Each model's RT branch is part of its theta.bin, so "Use RT" alone decides whether retention
    // time reaches the model, and it does only through a calibration file. Refuse a run without one
    // now rather than after MSFragger and validation have run.
    final String rtProblem = rtCalibrationProblem(useIrt, calFilePath, msboosterCalFile != null);
    if (rtProblem != null) {
      return error(comp, rtProblem);
    }
    final Path calFile = resolveCalFile(useIrt, calFilePath, msboosterCalFile);

    // Prediction stops on a minimum above the maximum; refuse now rather than after MSFragger has run.
    final String lengthProblem = lengthRangeProblem(source.predicts, minLength, maxLength);
    if (lengthProblem != null) {
      return error(comp, lengthProblem);
    }

    final Path outputDir = wd.resolve(OUTPUT_DIR);
    Path lora = source.fineTunes ? outputDir.resolve(LORA_WEIGHTS) : null;
    if (source == Source.LORA_WEIGHTS) {
      final String loraProblem = loraWeightsProblem(loraWeightsPath);
      if (loraProblem != null) {
        return error(comp, loraProblem);
      }
      lora = Paths.get(loraWeightsPath.trim());
    }

    final Path configFile = wd.resolve(CONFIG_FILE);
    final Path mzmlListFile = wd.resolve(MZML_LIST_FILE);
    // list files rather than one argument per experiment or run, which can exceed Windows' command-line limit
    final Path psmListFile = wd.resolve(PSM_LIST_FILE);
    final Path resultsListFile = wd.resolve(RESULTS_LIST_FILE);
    try {
      Files.createDirectories(outputDir);
      Files.writeString(configFile, config(modelName, precursorMassTol, isotopeErrorMin, isotopeErrorMax, useIrt,
          fragTol, fragTolUnit, minLength, maxLength, source.fineTunes ? newTokens : null));
      writeList(mzmlListFile, mzmlFiles);
      if (source.fineTunes) {
        writeList(psmListFile, lcmsFileGroups.stream()
            .filter(group -> group.lcmsFiles.stream().anyMatch(CmdDeNovo::isDda))
            .map(group -> group.outputDir(wd).resolve("psm.tsv"))
            .collect(Collectors.toList()));
      }
      if (augmentsFasta) {
        writeList(resultsListFile, mzmlFiles.stream()
            .map(mzml -> denovoTsv(outputDir, mzml))
            .collect(Collectors.toList()));
      }
    } catch (Exception ex) {
      log.error("Failed to write the FragNovo input files", ex);
      return error(comp, "Failed to write the FragNovo input files: " + ex.getMessage());
    }

    final String bin = abs(FragNovoLocal.binPath(dirTools));
    final String models = abs(FragNovoLocal.modelsDir(dirTools));
    final String classpath = isLocalMode ? null
        : constructClasspathString(List.of(FragNovoLocal.clientJar(dirTools, JAR_FRAGNOVO_CLIENT)));

    if (source.fineTunes) {
      List<String> cmd = fragnovo(bin, license, "select-training-run", "--mzml-list", abs(mzmlListFile),
          "--psm-list", abs(psmListFile), "--out-dir", abs(outputDir));
      addStep("select training run", cmd);

      final String trainList = abs(outputDir.resolve("train_mzml.txt"));
      final String trainPsm = abs(outputDir.resolve("train_psm.tsv"));
      if (isLocalMode) {
        cmd = fragnovo(bin, license, "train", "--models", models, "--config", abs(configFile),
            "--train-list", trainList, "--psm", trainPsm, "--out", abs(outputDir));
        addOption(cmd, "--rt-calibration", calFile);
        cmd.add("--threads");
        cmd.add(String.valueOf(threads));
      } else {
        cmd = client(classpath, "lora-fine-tune", credential);
        cmd.addAll(List.of("--mzml-list", trainList, "--psm", trainPsm));
        addOption(cmd, "--cal", calFile);
        cmd.addAll(List.of("--config", abs(configFile),
            "--timeout", String.valueOf(DeNovoPanel.MAX_TIMEOUT_SECONDS), "--output-dir", abs(outputDir)));
      }
      addStep("fine-tuning", cmd);
    }

    if (source.predicts) {
      if (isLocalMode) {
        for (Path mzml : mzmlFiles) {
          List<String> cmd = fragnovo(bin, license, "predict", "--models", models, "--config", abs(configFile),
              "--input", abs(mzml), "--output", abs(denovoTsv(outputDir, mzml)));
          addOption(cmd, "--lora", lora);
          addOption(cmd, "--rt-calibration", calFile);
          cmd.add("--threads");
          cmd.add(String.valueOf(threads));
          // one name for every run, so Task Runtimes sums them in one line; --input names the run
          addStep("prediction", cmd);
        }
      } else {
        List<String> cmd = client(classpath, lora == null ? "predict" : "lora-predict", credential);
        cmd.addAll(List.of("--mzml-list", abs(mzmlListFile)));
        addOption(cmd, "--cal", calFile);
        cmd.addAll(List.of("--config", abs(configFile), "--timeout", String.valueOf(timeout),
            "--output-dir", abs(outputDir)));
        addOption(cmd, "--lora-weights", lora);
        addStep("prediction", cmd);
      }

      if (augmentsFasta) {
        addStep(FASTA_AUGMENTATION, augmentFasta(bin, license, fastaPath, outputDir, decoyPrefix,
            "--results-list", resultsListFile, scoreThreshold));
      }
    }

    isConfigured = true;
    return true;
  }

  /**
   * {@value #CONFIG_FILE}: the tab's settings, and the MSFragger tab's fragment tolerance and peptide
   * length range, under the binary's config keys, read by fine-tuning and prediction in both execution
   * modes. Prediction writes no peptide shorter than {@code minLength} or longer than {@code maxLength};
   * fine-tuning ignores the range. Both are written as given, even a maximum above the model's 40
   * residues. {@code newTokens} ({@code token:mass; ...}) only where the run fine-tunes.
   *
   * <p>{@code min_score} is always 0, so prediction writes every candidate whatever its score, on
   * this computer and on the server alike, even a server whose engine still cuts at 0.95 by default.
   * The tab's score threshold goes to FASTA augmentation and to the merge's appended rows instead
   * ({@link #minScore}).
   *
   * <p>It has no {@code fragmentation} key. FragNovo after 0.9.1 scores AA_post_score with b and y
   * ions only and rejects the key, as does the server's engine; 0.9.1 without it tells EThcD from the
   * spectrum file's name.
   */
  static String config(String modelName, int precursorMassTol, int isotopeErrorMin, int isotopeErrorMax,
      boolean rt, double fragTol, MassTolUnits fragTolUnit, int minLength, int maxLength, String newTokens) {
    StringBuilder sb = new StringBuilder();
    sb.append("model: ").append(modelName).append('\n');
    sb.append("mass_control_tol: ").append(precursorMassTol).append("ppm\n");
    sb.append("isotope_min: ").append(isotopeErrorMin).append('\n');
    sb.append("isotope_max: ").append(isotopeErrorMax).append('\n');
    sb.append("use_irt: ").append(rt ? "on" : "off").append('\n');
    sb.append("min_score: 0\n");
    sb.append("frag_tol: ").append(formatFragTol(fragTol, fragTolUnit)).append('\n');
    sb.append("min_length: ").append(minLength).append('\n');
    sb.append("max_length: ").append(maxLength).append('\n');
    List<String> tokens = new ArrayList<>();
    if (newTokens != null) {
      for (String entry : newTokens.split(";")) {
        String e = entry.trim();
        int colon = e.lastIndexOf(':');
        if (colon > 0) {
          tokens.add("  \"" + e.substring(0, colon).trim() + "\": " + e.substring(colon + 1).trim() + "\n");
        }
      }
    }
    if (!tokens.isEmpty()) {
      sb.append("new_tokens:\n");
      tokens.forEach(sb::append);
    }
    return sb.toString();
  }

  /**
   * The tab's score threshold as {@code augment-fasta} and {@code merge-psm} take it with
   * {@code --min-score}: 0.95, never 0,95, whatever the locale.
   */
  static String minScore(float scoreThreshold) {
    return Float.toString(scoreThreshold);
  }

  /**
   * The step name of FASTA augmentation, after {@link #NAME}, whichever node runs it ({@link CmdDeNovoMerge}
   * when the predictions are merged), so Task Runtimes names it alike.
   */
  static final String FASTA_AUGMENTATION = "FASTA augmentation";

  /**
   * The FASTA augmentation writes: {@code <FASTA name without its extension>_fragnovo.fasta} in
   * {@code outputDir}, whichever node augments it.
   */
  static Path augmentedFasta(Path outputDir, String fastaPath) {
    final String name = Paths.get(fastaPath.trim()).getFileName().toString();
    final String baseName = StringUtils.upToLastDot(name);
    return outputDir.resolve((baseName.isEmpty() ? name : baseName) + "_fragnovo.fasta");
  }

  /**
   * FASTA augmentation of {@code fastaPath} into {@link #augmentedFasta}: the peptides of the files
   * {@code listFile} names, the prediction tables ({@code --results-list}, each spectrum's rank-1
   * candidate) or the merged psm.tsv files ({@code --psm-list}, the FragNovo Peptide of their
   * {@code differ} and {@code denovo_only} rows), scoring at least the tab's threshold.
   */
  static List<String> augmentFasta(String bin, Path license, String fastaPath, Path outputDir,
      String decoyPrefix, String listOption, Path listFile, float scoreThreshold) {
    return fragnovo(bin, license, "augment-fasta", "--fasta", abs(Paths.get(fastaPath.trim())),
        "--out-fasta", abs(augmentedFasta(outputDir, fastaPath)), "--decoy-prefix", decoyPrefix,
        listOption, abs(listFile), "--min-score", minScore(scoreThreshold));
  }

  /**
   * The calibration file fine-tuning and prediction receive (local {@code --rt-calibration}, remote
   * {@code --cal}), or null when "Use RT" is off: the file named on the tab, else the one MSBooster
   * writes during this run.
   */
  static Path resolveCalFile(boolean useIrt, String calFilePath, Path msboosterCalFile) {
    if (!useIrt) {
      return null;
    }
    if (StringUtils.isNotBlank(calFilePath)) {
      return Paths.get(calFilePath.trim());
    }
    return msboosterCalFile;
  }

  /**
   * Why the run cannot honour "Use RT", or null when it can. A named file has to exist already;
   * without one the calibration comes from MSBooster, which then has to be part of this run.
   */
  static String rtCalibrationProblem(boolean useIrt, String calFilePath, boolean isMsBoosterRun) {
    if (!useIrt) {
      return null;
    }
    if (StringUtils.isNotBlank(calFilePath)) {
      return namedFileProblem(calFilePath.trim());
    }
    if (isMsBoosterRun) {
      return null;
    }
    return "\"Use RT\" needs an RT calibration file, and this run has none: MSBooster is not part "
        + "of it, and no calibration file is given on the FragNovo tab.\n\n"
        + "Enable MSBooster on the Validation tab, select an existing _RTcalibration.txt as the "
        + "RT calibration file, or uncheck \"Use RT\".";
  }

  private static String namedFileProblem(String calFilePath) {
    String fix = "\n\nSelect an existing _RTcalibration.txt, clear the field to use the one MSBooster "
        + "writes during this run, or uncheck \"Use RT\".";
    try {
      if (Files.isRegularFile(Paths.get(calFilePath))) {
        return null;
      }
      return "The RT calibration file on the FragNovo tab does not exist:\n" + calFilePath + fix;
    } catch (InvalidPathException e) {
      return "The RT calibration file on the FragNovo tab is not a valid path:\n" + calFilePath + fix;
    }
  }

  /**
   * Why prediction cannot take the MSFragger tab's peptide length range, or null when it can, or when
   * the run does not predict (fine-tuning ignores the range). One length, minimum equal to maximum, is
   * a range.
   */
  static String lengthRangeProblem(boolean predicts, int minLength, int maxLength) {
    if (!predicts || minLength <= maxLength) {
      return null;
    }
    return "The peptide length range on the MSFragger tab is empty: the minimum, " + minLength
        + ", is above the maximum, " + maxLength + ".\n\n"
        + "FragNovo writes only predictions within that range. Set a minimum peptide length no larger "
        + "than the maximum on the MSFragger tab.";
  }

  /** Why {@link Source#LORA_WEIGHTS} cannot apply the file named on the tab, or null when it can. */
  static String loraWeightsProblem(String loraWeightsPath) {
    String fix = "\n\nSelect the " + LORA_WEIGHTS + " a FragNovo fine-tuning run wrote.";
    if (StringUtils.isBlank(loraWeightsPath)) {
      return "\"Use existing LoRA weights\" needs a LoRA weights file, and none is given on the FragNovo tab." + fix;
    }
    String path = loraWeightsPath.trim();
    try {
      Path p = Paths.get(path);
      if (!Files.isRegularFile(p)) {
        return "The LoRA weights file on the FragNovo tab does not exist:\n" + path + fix;
      }
      if (!p.getFileName().toString().toLowerCase().endsWith(".tar")) {
        return "The LoRA weights file on the FragNovo tab is not a .tar file:\n" + path + fix;
      }
      return null;
    } catch (InvalidPathException e) {
      return "The LoRA weights file on the FragNovo tab is not a valid path:\n" + path + fix;
    }
  }

  /**
   * The run a spectrum file holds, as FragNovo names its output: the file name without its extension
   * and without a trailing {@code _uncalibrated} or {@code _calibrated}.
   */
  static String runName(Path spectrumFile) {
    String name = StringUtils.upToLastDot(spectrumFile.getFileName().toString());
    for (String suffix : List.of("_uncalibrated", "_calibrated")) {
      if (name.endsWith(suffix)) {
        return name.substring(0, name.length() - suffix.length());
      }
    }
    return name;
  }

  /**
   * Why the DDA files cannot go into one FragNovo run, or null when they can. FragNovo tells runs
   * apart by {@link #runName}: each run's predictions go to {@code <run>.denovo.tsv}, and selecting
   * the training run counts each run's PSMs by it. Two files with one run name (X.mzML and
   * X_calibrated.mzML, or one file name in two folders) would overwrite each other's predictions.
   * The output paths are compared, so the file system decides whether case matters.
   */
  static String runNameCollision(List<InputLcmsFile> ddaFiles) {
    final Map<Path, InputLcmsFile> byOutput = new HashMap<>();
    for (InputLcmsFile file : ddaFiles) {
      final Path mzml = resolveUncalibratedMzml(file);
      final InputLcmsFile other = byOutput.putIfAbsent(denovoTsv(Paths.get(OUTPUT_DIR), mzml), file);
      if (other != null) {
        final String run = runName(mzml);
        return "Two DDA files have the same run name, " + run + ":\n"
            + abs(other.getPath()) + "\n" + abs(file.getPath()) + "\n\n"
            + "FragNovo names a run after its file, without the extension and without a trailing "
            + "_uncalibrated or _calibrated, so both runs would write " + run + ".denovo.tsv and one "
            + "would overwrite the other.\n\n"
            + "Rename one of the files, or remove one of them from the input LC-MS files.";
      }
    }
    return null;
  }

  /** Where prediction writes the run {@code mzml} holds, in both execution modes. */
  static Path denovoTsv(Path outputDir, Path mzml) {
    return outputDir.resolve(runName(mzml) + ".denovo.tsv");
  }

  /**
   * What the binary does on this computer when a run predicts on the server, in the words a refused
   * run names it with, empty when FragNovo-client alone does the work: choosing the runs to
   * fine-tune on, adding the predictions to the FASTA, and merging them into psm.tsv, which
   * {@link CmdDeNovoMerge} does here whichever mode predicts. A run that merges adds to the FASTA,
   * after the merge, only the predictions that differ from the database search. A run in local mode
   * does all here.
   *
   * @param hasFasta the run has a FASTA, to which a run that predicts adds the predictions
   * @param merges the predictions are merged into psm.tsv ({@link CmdDeNovoMerge#runs})
   */
  public static List<String> serverRunLocalSteps(Source source, boolean hasFasta, boolean merges) {
    final List<String> steps = new ArrayList<>();
    if (source.fineTunes) {
      steps.add("choose the runs to fine-tune on");
    }
    if (merges) {
      steps.add("merge the predictions into psm.tsv");
    }
    if (source.predicts && hasFasta) {
      steps.add(merges
          ? "add the de novo peptides that differ from the database search to the FASTA"
          : "add the predictions to the FASTA");
    }
    return steps;
  }

  /** A list file the binary reads: one absolute path per line. */
  static void writeList(Path file, List<Path> paths) throws IOException {
    Files.writeString(file, paths.stream().map(p -> abs(p) + "\n").collect(Collectors.joining()));
  }

  /**
   * A step of the binary here, {@link CmdDeNovoMerge}'s included: the binary, the license file
   * ({@link #licenseArgs}), which every subcommand takes, the subcommand, then its options.
   */
  static List<String> fragnovo(String bin, Path license, String subcommand, String... options) {
    final List<String> cmd = new ArrayList<>();
    cmd.add(bin);
    cmd.addAll(licenseArgs(license));
    cmd.add(subcommand);
    cmd.addAll(Arrays.asList(options));
    return cmd;
  }

  private static List<String> client(String classpath, String command, Credential credential) {
    List<String> cmd = new ArrayList<>();
    cmd.addAll(Fragpipe.getJavaCmd());
    if (Fragpipe.headless) {
      cmd.add("-Djava.awt.headless=true");
    }
    cmd.addAll(List.of("-cp", classpath, JAR_FRAGNOVO_MAIN_CLASS, command,
        "--url", credential.url, "--api-key", credential.apiKey));
    return cmd;
  }

  private static void addOption(List<String> cmd, String option, Path value) {
    if (value != null) {
      cmd.add(option);
      cmd.add(abs(value));
    }
  }

  private void addStep(String step, List<String> cmd) {
    ProcessBuilder pb = new ProcessBuilder(cmd);
    pb.directory(wd.toFile());
    pbis.add(new PbiBuilder().setPb(pb).setName(getCmdName() + " " + step).create());
  }

  private boolean error(Component comp, String message) {
    SwingUtils.showErrorDialog(comp, message, NAME + " error");
    return false;
  }

  static String abs(Path p) {
    return p.toAbsolutePath().normalize().toString();
  }

  private static String formatFragTol(double fragTol, MassTolUnits unit) {
    String suffix = unit == MassTolUnits.Da ? "Da" : "ppm";
    return fragTol + suffix;
  }

  static boolean isDda(InputLcmsFile lcmsFile) {
    return lcmsFile.getDataType().contentEquals("DDA");
  }

  static Path resolveUncalibratedMzml(InputLcmsFile lcmsFile) {
    String fileName = lcmsFile.getPath().getFileName().toString().toLowerCase();
    if (fileName.endsWith(".mzml")) {
      return lcmsFile.getPath().toAbsolutePath().normalize();
    }
    // For raw/d/wiff files, use the _uncalibrated.mzML generated by MSFragger
    String pathStr = lcmsFile.getPath().toAbsolutePath().normalize().toString();
    return Paths.get(StringUtils.upToLastDot(pathStr) + "_uncalibrated.mzML");
  }
}
