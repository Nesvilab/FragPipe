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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import javax.swing.SwingUtilities;
import org.junit.After;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.tools.diann.FragReporterPanel;
import org.nesvilab.utils.FileDelete;
import org.nesvilab.utils.SwingUtils;

/**
 * The DIA-side FragReporter command, which only DIA-NN drives: the normalized or raw quantities
 * it is told to read, and the reports an earlier run left behind.
 * <p>
 * The normalization cases set the Reports panel the way loading a workflow does and fire none
 * of the events that lock its box, so they show that what FragReporter is given does not depend
 * on the lock; the lock itself is covered by {@code FragReporterPanelTest}.
 */
public class CmdFragReporterTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private boolean wasHeadless;
  private Path wd;

  @Before
  public void setUp() throws Exception {
    wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    wd = tmp.newFolder("wd").toPath();
  }

  @After
  public void restore() {
    Fragpipe.headless = wasHeadless;
  }

  // ── normalized or raw quantities ──────────────────────────────────────

  @Test
  public void normalizationIsTheUsersChoiceWhileDiannNormalizes() throws Exception {
    assertTrue(panel(true, false).effectiveNormalizeIntensity(true, true));
    assertFalse(panel(false, false).effectiveNormalizeIntensity(true, true));
  }

  /**
   * DIA-NN run with --no-norm writes the raw values into its normalized columns too, so reading
   * them would only name raw reports Norm.
   */
  @Test
  public void normalizationIsOffForDiannRunWithoutIt() throws Exception {
    assertFalse(panel(true, false).effectiveNormalizeIntensity(true, false));
  }

  /**
   * DIA-NN does not run with "Skip quantification", and the report being re-read may have been
   * normalized. DIA-NN's box reads as off then only because its options are greyed out.
   */
  @Test
  public void skipQuantKeepsTheUsersChoice() throws Exception {
    assertTrue(panel(true, true).effectiveNormalizeIntensity(true, false));
    assertFalse(panel(false, true).effectiveNormalizeIntensity(true, false));
  }

  /** No engine runs, so there is no report of this run's to constrain the choice by. */
  @Test
  public void noEngineLeavesTheUsersChoice() throws Exception {
    assertTrue(panel(true, false).effectiveNormalizeIntensity(false, false));
    assertFalse(panel(false, false).effectiveNormalizeIntensity(false, false));
  }

  /** The command carries the value it is given, not the box's, so GlycoReporter can share it. */
  @Test
  public void crossRunNormCarriesTheResolvedValue() throws Exception {
    assertEquals("0", valueOf("--cross-run-norm", diaReport(panel(true, false), false)));
    assertEquals("1", valueOf("--cross-run-norm", diaReport(panel(false, false), true)));
  }

  /** The decoy tag goes to FragReporter whenever there is one; DIA-NN's report keeps decoys. */
  @Test
  public void passesTheDecoyTag() throws Exception {
    assertEquals("rev_", valueOf("--decoy-tag", diaReport(panel(true, false), true)));
  }

  /** "Recalculate q-values" follows the panel; nothing else switches it on. */
  @Test
  public void recalculateFollowsThePanel() throws Exception {
    assertFalse(diaReport(panel(true, false), true).contains("--recalculate"));
  }

  /** The DIA-side node reads DIA-NN's precursor report in the shared output folder. */
  @Test
  public void readsDiannsPrecursorReport() throws Exception {
    assertEquals(abs(wd.resolve(CmdFragDia.OUTPUT_DIR).resolve("report.tsv")),
        valueOf("--pr", diaReport(panel(true, false), true)));
  }

  // ── reports of an earlier run ─────────────────────────────────────────

  /**
   * FragReporter writes only the reports its settings name, so those an earlier run wrote with
   * other settings are deleted: as this node's first steps, at run time, and nothing but them.
   */
  @Test
  public void deletesTheReportsOfAnEarlierRunFirst() throws Exception {
    final Path out = Files.createDirectories(wd.resolve(CmdFragDia.OUTPUT_DIR));
    final Path protein = touch(out.resolve("abundance_protein_MS2quant_None.tsv"));
    final Path peptide = touch(out.resolve("abundance_peptide_MS1quant_Norm_maxlfq_STY_79.9663.tsv"));
    touch(out.resolve("report.tsv"));
    touch(out.resolve("report.pr_matrix.tsv"));
    touch(out.resolve("protein_grouped_ion_MS2Norm.tsv"));
    touch(out.resolve("abundance_notes.txt"));
    Files.createDirectories(out.resolve("abundance_kept.tsv"));

    final List<List<String>> commands = commands(configure(panel(true, false), true));

    assertEquals(3, commands.size());
    for (List<String> c : commands.subList(0, 2)) {
      assertEquals(c.toString(), FileDelete.class.getCanonicalName(), c.get(3));
    }
    assertEquals(List.of(abs(peptide), abs(protein)), commands.subList(0, 2).stream()
        .map(c -> c.get(c.size() - 1)).collect(Collectors.toList()));
    assertTrue("FragReporter must run after the deletions",
        commands.get(2).contains("--cross-run-norm"));
    assertTrue("configuring must not delete anything; a dry run stops there",
        Files.exists(protein) && Files.exists(peptide));
  }

  /**
   * A report still open in another program cannot be deleted, and that must not stop a run whose
   * engine has already finished. FragReporter itself stays fatal.
   */
  @Test
  public void aReportThatCannotBeDeletedDoesNotStopTheRun() throws Exception {
    final Path out = Files.createDirectories(wd.resolve(CmdFragDia.OUTPUT_DIR));
    touch(out.resolve("abundance_protein_MS2quant_None.tsv"));
    touch(out.resolve("abundance_peptide_MS2quant_None.tsv"));

    final List<ProcessBuilderInfo> pbis =
        configure(panel(true, false), true).getBuilderDescriptor().pbis;

    assertEquals(3, pbis.size());
    for (ProcessBuilderInfo pbi : pbis.subList(0, 2)) {
      assertTrue(pbi.name + " must be non-fatal", pbi.ignoreNonZeroExit);
    }
    assertFalse("FragReporter must stay fatal", pbis.get(2).ignoreNonZeroExit);
  }

  @Test
  public void runsFragReporterAloneWithoutEarlierReports() throws Exception {
    assertEquals(1, commands(configure(panel(true, false), true)).size());
    Files.createDirectories(wd.resolve(CmdFragDia.OUTPUT_DIR));
    assertEquals(1, commands(configure(panel(true, false), true)).size());
  }

  /**
   * A Reports panel set the way loading a workflow sets it, by component name, with none of the
   * events {@code DiaQuantification} and {@code DiannPanel} would fire.
   */
  private static FragReporterPanel panel(boolean normalizeIntensity, boolean skipQuant)
      throws Exception {
    final FragReporterPanel[] holder = new FragReporterPanel[1];
    SwingUtilities.invokeAndWait(() -> {
      holder[0] = new FragReporterPanel();
      SwingUtils.valuesSet(holder[0], Map.of(
          "diann.normalize-intensity", String.valueOf(normalizeIntensity),
          "diann.skip-quant", String.valueOf(skipQuant)));
    });
    // Drain the enablement pass the constructor queued, which isSkipQuant() reads.
    SwingUtilities.invokeAndWait(() -> {});
    return holder[0];
  }

  private CmdFragReporter configure(FragReporterPanel panel, boolean normalizeIntensity) {
    final CmdFragReporter cmd = new CmdFragReporter(true, wd);
    assertTrue(cmd.configureDiaReport(tmp.getRoot().toPath().resolve("fragpipe.jar"), 4,
        "db.fasta", "rev_", panel, normalizeIntensity, false));
    return cmd;
  }

  /** The FragReporter invocation, the last process the DIA-side node runs. */
  private List<String> diaReport(FragReporterPanel panel, boolean normalizeIntensity) {
    final List<List<String>> commands = commands(configure(panel, normalizeIntensity));
    return commands.get(commands.size() - 1);
  }

  private static List<List<String>> commands(CmdBase cmd) {
    return cmd.getBuilderDescriptor().pbis.stream().map(pbi -> pbi.pb.command())
        .collect(Collectors.toList());
  }

  private static Path touch(Path file) throws Exception {
    return Files.writeString(file, "");
  }

  private static String abs(Path p) {
    return p.toAbsolutePath().normalize().toString();
  }

  private static String valueOf(String option, List<String> args) {
    final int i = args.indexOf(option);
    assertTrue(option + " missing from " + args, i >= 0 && i + 1 < args.size());
    return args.get(i + 1);
  }
}
