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

import static org.nesvilab.fragpipe.cmd.CmdDeNovo.abs;

import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.fragpipe.cmd.CmdDeNovo.Source;
import org.nesvilab.fragpipe.tools.denovo.FragNovoLocal;
import org.nesvilab.fragpipe.tools.fragger.MsfraggerParams;
import org.nesvilab.utils.StringUtils;
import org.nesvilab.utils.SwingUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.awt.*;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Collection;
import java.util.List;
import java.util.Locale;
import java.util.stream.Collectors;

/**
 * Merges FragNovo's predictions into each experiment's psm.tsv with the bundled binary's
 * {@code merge-psm}. Prediction writes FragNovo's top 5 candidates of each spectrum, and the merge
 * gives each database PSM the best of the candidates of its run, scan and charge, whatever they
 * score: the one whose DB vs FragNovo comes first in the order {@code agree},
 * {@code agree_different_scan}, {@code ptm_differ}, {@code isobaric}, {@code aa_shuffle},
 * {@code differ}, then the highest-scoring one, then the one FragNovo ranked higher. The PSM gets
 * that candidate's FragNovo Peptide, FragNovo Score, FragNovo BCS, FragNovo AA Scores and DB vs
 * FragNovo columns. FragNovo AA Scores is the candidate's {@code AA_post_score} as prediction wrote
 * it, one score per residue, N- to C-terminus (empty when prediction wrote none: for a spectrum without
 * usable peaks, for every candidate of a server engine older than the score, and, with FragNovo
 * 0.9.1 and older, for a candidate that starts with an N-terminal modification). A run,
 * scan and charge without a PSM there is appended as one new row with its best candidate that
 * scores at least the tab's score threshold ({@code --min-score}): an {@code agree_different_scan}
 * one before a {@code denovo_only} one, then the highest-scoring one; with no candidate that
 * scores that much, nothing is appended. FragNovo BCS is the candidate's backbone cleavage score as
 * prediction wrote it, by MSFragger's rule but on the raw spectrum, at the MSFragger tab's fragment
 * tolerance (frag_tol) and with b and y ions, so it is not directly comparable to the BCS column
 * MSFragger computes on its processed spectrum. Prediction writes every candidate whatever its
 * score, so the merge applies the tab's score threshold to the appended rows only, and FASTA
 * augmentation to every peptide it adds (below). Prediction already dropped every candidate outside
 * the MSFragger tab's peptide length range, so the merge takes no length range of its own.
 *
 * <p>DB vs FragNovo is {@code agree_different_scan} where the candidate differs from the PSM's
 * database peptide but is the database peptide of another PSM of the same run. An appended row is
 * {@code agree_different_scan} where a PSM of the same run has its peptide, {@code denovo_only}
 * otherwise, and its search scores are placeholders (Probability 0, Hyperscore 0, ...). No column
 * marks it: a row is an appended one when it is {@code denovo_only}, or {@code agree_different_scan}
 * with Probability and Hyperscore both 0.
 *
 * <p>An appended row takes its protein columns from a database PSM with the same peptide (I and L
 * alike), or else from the proteins of the search FASTA, targets and decoys, that the peptide fits
 * under the MSFragger tab's digestion rules ({@link #digestionArgs}). A peptide that fits no
 * protein is assigned to the protein FragNovo.
 *
 * <p>After the merges, FASTA augmentation runs here rather than in {@link CmdDeNovo}: one step that
 * reads every merged psm.tsv ({@code augment-fasta --psm-list}) and adds the FragNovo Peptide of the
 * rows whose DB vs FragNovo is {@code differ} or {@code denovo_only}, scoring at least the tab's
 * threshold, to {@link CmdDeNovo#augmentedFasta}, the file a run without the merge writes. It reads
 * the one candidate the merge wrote to each row, so a PSM is {@code differ} there only when every
 * one of its candidates is. A candidate the search explains ({@code agree},
 * {@code agree_different_scan}) or that only remodifies, isobarically substitutes or reorders its
 * PSM's residues ({@code ptm_differ}, {@code isobaric}, {@code aa_shuffle}) adds no peptide.
 *
 * <p>A node of its own after {@link CmdDeNovo}. It runs the binary on this computer in both
 * execution modes, since the server's predictions come back as the same {@code <run>.denovo.tsv}.
 * psm.tsv is rewritten in place, so every tool that reads it after Philosopher's report runs after
 * this one.
 */
public class CmdDeNovoMerge extends CmdBase {

  private static final Logger log = LoggerFactory.getLogger(CmdDeNovoMerge.class);
  public static final String NAME = "FragNovo merge PSMs";
  /**
   * The predictions each merge reads, in {@link CmdDeNovo#OUTPUT_DIR}. Numbered by the experiments
   * that merge, in their order, rather than named after them, so no two share a file whatever the
   * experiments are called.
   */
  static final String RESULTS_LIST_FILE = "filelist_fragnovo_merge_%d.txt";
  /** The merged psm.tsv files FASTA augmentation reads, in {@link CmdDeNovo#OUTPUT_DIR}. */
  static final String FASTA_PSM_LIST_FILE = "filelist_fragnovo_fasta_psm.txt";

  public CmdDeNovoMerge(boolean isRun, Path workDir) {
    super(isRun, workDir);
  }

  @Override
  public String getCmdName() {
    return NAME;
  }

  /**
   * Whether a run merges the predictions into psm.tsv: FragNovo runs and predicts, the tab asks for
   * the merge, and Philosopher's report writes psm.tsv in this run. The tab greys the checkbox out
   * otherwise, but a headless run reads the workflow without looking at the tab, so this decides.
   */
  public static boolean runs(boolean isDeNovoRun, boolean isMergePsm, Source source, boolean isReportRun) {
    return isDeNovoRun && isMergePsm && source.predicts && isReportRun;
  }

  /**
   * One merge per experiment with DDA files: its psm.tsv, and the predictions for its DDA runs where
   * {@link CmdDeNovo} has them written. Then, with a FASTA, one FASTA augmentation from every merged
   * psm.tsv.
   *
   * @param dirTools the tools folder holding the binary
   * @param scoreThreshold the tab's score threshold, the lowest score of a candidate that is appended
   *     as a new row (a database PSM gets the best of its candidates whatever their scores) and of a
   *     {@code differ} or {@code denovo_only} row whose FragNovo Peptide is added to the FASTA
   * @param fastaPath the FASTA the appended rows are mapped to and that is augmented: with extended
   *     amino acids the edited one, whose X residues and positions psm.tsv still holds here
   *     ({@link org.nesvilab.fragpipe.util.ExtendedAAResultsEdit} restores the names later)
   * @param decoyPrefix the FASTA's decoy prefix
   * @param fraggerParams the MSFragger tab's parameters, whose digestion rules decide where in a
   *     protein a peptide fits ({@link #digestionArgs})
   * @param modMassList IonQuant's {@code --modlist} file, which gains the modification masses of the
   *     appended rows (IonQuant fails on a psm.tsv modification it does not list), or {@code null}
   *     when no IonQuant reads one
   * @param license the license file FragPipe found
   *     ({@link org.nesvilab.fragpipe.FragpipeLocations#locateLicense}), named to every merge with
   *     {@code --license}, or null for none; FragpipeRun names it to a commercial FragNovo only
   */
  public boolean configure(Component comp, Path dirTools, Collection<LcmsFileGroup> lcmsFileGroups,
      float scoreThreshold, String fastaPath, String decoyPrefix, MsfraggerParams fraggerParams, Path modMassList,
      Path license) {
    initPreConfig();

    final String missing = FragNovoLocal.missingMergeAssetsMessage(dirTools, StringUtils.isNotBlank(fastaPath));
    if (missing != null) {
      return error(comp, missing);
    }

    final String bin = abs(FragNovoLocal.binPath(dirTools));
    final Path outputDir = wd.resolve(CmdDeNovo.OUTPUT_DIR);
    final List<String> proteinArgs = new ArrayList<>(List.of(
        "--fasta", abs(Paths.get(fastaPath.trim())), "--decoy-prefix", decoyPrefix));
    proteinArgs.addAll(digestionArgs(fraggerParams));
    final List<Path> merged = new ArrayList<>();
    int experiment = 0;
    for (LcmsFileGroup group : lcmsFileGroups) {
      final List<Path> results = group.lcmsFiles.stream()
          .filter(CmdDeNovo::isDda)
          .map(file -> CmdDeNovo.denovoTsv(outputDir, CmdDeNovo.resolveUncalibratedMzml(file)))
          .collect(Collectors.toList());
      if (results.isEmpty()) {
        continue;
      }
      // a list file rather than one argument per run, which can exceed Windows' command-line limit
      final Path resultsListFile = outputDir.resolve(String.format(Locale.ROOT, RESULTS_LIST_FILE, ++experiment));
      try {
        Files.createDirectories(outputDir);
        CmdDeNovo.writeList(resultsListFile, results);
      } catch (Exception ex) {
        log.error("Failed to write the FragNovo merge PSMs input files", ex);
        return error(comp, "Failed to write the FragNovo merge PSMs input files: " + ex.getMessage());
      }

      final Path psm = group.outputDir(wd).resolve("psm.tsv");
      merged.add(psm);
      final List<String> cmd = CmdDeNovo.fragnovo(bin, license, "merge-psm",
          "--psm", abs(psm), "--results-list", abs(resultsListFile),
          "--min-score", CmdDeNovo.minScore(scoreThreshold));
      cmd.addAll(proteinArgs);
      if (modMassList != null) {
        cmd.add("--mod-masses");
        cmd.add(abs(modMassList));
      }
      final ProcessBuilder pb = new ProcessBuilder(cmd);
      pb.directory(wd.toFile());
      // one name for every experiment, so Task Runtimes sums them in one line; --psm names the experiment
      pbis.add(new PbiBuilder().setPb(pb).setName(getCmdName()).create());
    }

    // one FASTA for every experiment, so it reads every merged psm.tsv, once all are merged
    if (!merged.isEmpty() && StringUtils.isNotBlank(fastaPath)) {
      final Path psmListFile = outputDir.resolve(FASTA_PSM_LIST_FILE);
      try {
        CmdDeNovo.writeList(psmListFile, merged);
      } catch (Exception ex) {
        log.error("Failed to write the FragNovo FASTA augmentation input file", ex);
        return error(comp, "Failed to write the FragNovo FASTA augmentation input file: " + ex.getMessage());
      }
      final ProcessBuilder pb = new ProcessBuilder(CmdDeNovo.augmentFasta(bin, license, fastaPath, outputDir,
          decoyPrefix, "--psm-list", psmListFile, scoreThreshold));
      pb.directory(wd.toFile());
      pbis.add(new PbiBuilder().setPb(pb).setName(CmdDeNovo.NAME + " " + CmdDeNovo.FASTA_AUGMENTATION).create());
    }

    isConfigured = true;
    return true;
  }

  /**
   * The MSFragger tab's digestion rules as {@code merge-psm} takes them: enzyme 1, and enzyme 2 when
   * its cut is not blank (the test PeptideProphet uses), each as a cut, a no-cut and a sense, with a
   * blank cut or no-cut passed as MSFragger's '@', which matches no residue; how many ends of a
   * peptide must be enzymatic; and whether a peptide right after a protein's initial M counts as
   * starting at the protein's N-terminus. With both cuts blank MSFragger searches strict trypsin, so
   * enzyme 1 is then strict trypsin here too. The enzymes come from {@link SearchEnzymes}, passed
   * as written.
   */
  static List<String> digestionArgs(MsfraggerParams params) {
    final List<String> args = new ArrayList<>();
    for (SearchEnzymes.Enzyme e : SearchEnzymes.of(params)) {
      args.addAll(List.of("--cut", e.cut(), "--no-cut", e.noCut(), "--sense", e.sense()));
    }
    args.add("--num-enzyme-termini");
    args.add(Integer.toString(params.getNumEnzymeTermini().valueInParamsFile()));
    if (params.getClipNTermM()) {
      args.add("--clip-n-term-m");
    }
    return args;
  }

  private boolean error(Component comp, String message) {
    SwingUtils.showErrorDialog(comp, message, CmdDeNovo.NAME + " error");
    return false;
  }
}
