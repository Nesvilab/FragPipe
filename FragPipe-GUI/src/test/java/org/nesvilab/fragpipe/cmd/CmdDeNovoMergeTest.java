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

import ch.qos.logback.classic.Level;
import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Locale;
import java.util.stream.Collectors;
import org.junit.After;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.fragpipe.cmd.CmdDeNovo.Source;
import org.nesvilab.fragpipe.tools.denovo.FragNovoLocal;
import org.nesvilab.fragpipe.tools.enums.CleavageType;
import org.nesvilab.fragpipe.tools.enums.MassTolUnits;
import org.nesvilab.fragpipe.tools.fragger.MsfraggerParams;
import org.nesvilab.utils.SwingUtils;
import org.slf4j.LoggerFactory;

/**
 * The FragNovo merge into psm.tsv: one merge per experiment with DDA files, each reading that
 * experiment's psm.tsv and the predictions for its DDA runs from a list file of its own; the tab's
 * score threshold each merge applies; the FASTA and the MSFragger tab's digestion rules the appended
 * rows are mapped to proteins by; the same merge whichever execution mode predicted; and when a run
 * merges at all. A tools folder with a stand-in for the binary replaces the installed one; nothing
 * is executed.
 */
public class CmdDeNovoMergeTest {

  private static final String MODEL = "DDA";
  private static final String DECOY_PREFIX = "decoy_";

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private final ListAppender<ILoggingEvent> shown = new ListAppender<>();
  private boolean wasHeadless;
  private Path tools;
  private Path wd;
  private Path out;
  private Path fasta;
  /** The tab's score threshold every merge is configured with. */
  private float scoreThreshold = 0.85f;
  /** The license file every merge is configured with, none unless a test names one. */
  private Path license;

  @Before
  public void setUp() throws IOException {
    wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    shown.start();
    swingUtilsLog().addAppender(shown);

    tools = tmp.newFolder("tools").toPath();
    write(FragNovoLocal.binPath(tools));
    write(tools.resolve("engines/fragnovo/FragNovo-client-2.0.0.jar"));
    wd = tmp.newFolder("wd").toPath();
    out = wd.resolve("FragNovo");
    fasta = tmp.getRoot().toPath().resolve("db").resolve("search.fasta");
  }

  @After
  public void restore() {
    swingUtilsLog().detachAppender(shown);
    Fragpipe.headless = wasHeadless;
  }

  // ── the commands ──────────────────────────────────────────────────────

  @Test
  public void eachExperimentWithDdaFilesMergesItsOwnPsmTsv() {
    final CmdDeNovoMerge cmd = merge(groups());
    final List<List<String>> commands = mergeCommands(cmd);
    assertEquals(2, commands.size());
    assertEquals(Arrays.asList(bin(), "merge-psm", "--psm", abs(wd.resolve("exp1").resolve("psm.tsv")),
        "--results-list", abs(out.resolve("filelist_fragnovo_merge_1.txt"))), commands.get(0).subList(0, 6));
    assertEquals(Arrays.asList(bin(), "merge-psm", "--psm", abs(wd.resolve("exp2").resolve("psm.tsv")),
        "--results-list", abs(out.resolve("filelist_fragnovo_merge_2.txt"))), commands.get(1).subList(0, 6));
    // the same score threshold, FASTA and digestion rules for every experiment
    assertEquals(commands.get(0).subList(6, commands.get(0).size()), commands.get(1).subList(6, commands.get(1).size()));
    // one name for every experiment, so the Task Runtimes summary sums them in one line; then the FASTA
    assertEquals(Arrays.asList("FragNovo merge PSMs", "FragNovo merge PSMs", "FragNovo FASTA augmentation"), names(cmd));
    assertEquals("FragNovo merge PSMs", cmd.getCmdName());
  }

  /**
   * Every step names the license file FragPipe found right after the binary, absolute and
   * normalized, and is otherwise the step without one.
   */
  @Test
  public void everyStepNamesTheLicenseFileRightAfterTheBinary() {
    final List<List<String>> without = commands(merge(groups()));
    assertTrue(without.stream().noneMatch(c -> c.contains("--license")));

    license = tmp.getRoot().toPath().resolve("fragpipe").resolve("tools").resolve("..").resolve("license.dat");
    final List<List<String>> with = commands(merge(groups()));
    assertEquals(3, with.size());
    final List<String> subcommands = new ArrayList<>();
    for (int i = 0; i < with.size(); i++) {
      final List<String> c = with.get(i);
      assertEquals(c.toString(), Arrays.asList(bin(), "--license", abs(license)), c.subList(0, 3));
      subcommands.add(c.get(3));
      final List<String> rest = new ArrayList<>(c);
      rest.subList(1, 3).clear();
      assertEquals(without.get(i), rest);
    }
    assertEquals(Arrays.asList("merge-psm", "merge-psm", "augment-fasta"), subcommands);
  }

  @Test
  public void theIonQuantModListGainsTheAppendedRowsMasses() {
    final Path modList = wd.resolve(CmdIonquant.MOD_MASS_LIST_FILE);
    final CmdDeNovoMerge cmd = merge(groups(), new MsfraggerParams(), modList);
    for (List<String> c : mergeCommands(cmd)) {
      assertEquals(Arrays.asList("--mod-masses", abs(modList)), c.subList(c.size() - 2, c.size()));
      assertTrue(c.toString(), c.contains("--fasta"));
    }
    // FASTA augmentation appends no row
    assertFalse(augmentCommand(cmd).contains("--mod-masses"));
    // without an IonQuant that reads a --modlist, nothing is written to one
    assertTrue(commands(merge(groups())).stream().noneMatch(c -> c.contains("--mod-masses")));
  }

  /**
   * Prediction writes every score, so each merge itself leaves out the candidates below the tab's
   * score threshold that it would append as new rows (a database PSM gets the best of its candidates
   * whatever their scores), and FASTA augmentation the differ and denovo_only rows below it, with
   * '.' as the decimal separator the binary reads, whatever the locale.
   */
  @Test
  public void everyMergeAndTheFastaAugmentationTakeTheTabsScoreThreshold() {
    final Locale before = Locale.getDefault();
    try {
      Locale.setDefault(Locale.GERMANY);
      scoreThreshold = 0.95f;
      final List<List<String>> commands = commands(merge(groups()));
      assertEquals(3, commands.size());
      for (List<String> c : commands) {
        assertEquals(Collections.singletonList("0.95"), valuesOf("--min-score", c));
      }
    } finally {
      Locale.setDefault(before);
    }
    scoreThreshold = 0.5f;
    assertEquals(Collections.singletonList("0.5"), valuesOf("--min-score", commands(merge(groups())).get(0)));
  }

  // ── the FASTA augmentation after the merges ───────────────────────────

  /**
   * Once every experiment is merged, one step augments the search FASTA from every merged psm.tsv,
   * listed in a file, with the FragNovo Peptide of its differ and denovo_only rows ({@code --psm-list}).
   */
  @Test
  public void afterTheMergesOneFastaAugmentationReadsEveryMergedPsmTsv() throws IOException {
    final CmdDeNovoMerge cmd = merge(groups());
    final List<List<String>> commands = commands(cmd);
    assertEquals(Arrays.asList(bin(), "augment-fasta", "--fasta", abs(fasta),
        "--out-fasta", abs(out.resolve("search_fragnovo.fasta")), "--decoy-prefix", DECOY_PREFIX,
        "--psm-list", abs(out.resolve(CmdDeNovoMerge.FASTA_PSM_LIST_FILE)), "--min-score", "0.85"),
        commands.get(commands.size() - 1));
    assertEquals(abs(wd.resolve("exp1").resolve("psm.tsv")) + "\n" + abs(wd.resolve("exp2").resolve("psm.tsv")) + "\n",
        Files.readString(out.resolve(CmdDeNovoMerge.FASTA_PSM_LIST_FILE)));
    assertEquals(Collections.singletonList("FragNovo FASTA augmentation"),
        names(cmd).subList(names(cmd).size() - 1, names(cmd).size()));
  }

  /** The merge writes the FASTA a run without the merge has FragNovo write, under the same step name. */
  @Test
  public void theFastaIsTheOneARunWithoutTheMergeWrites() throws IOException {
    writeModel();
    write(fasta);
    final CmdDeNovo deNovo = predict(true, fasta.toString(), false);
    final List<String> unmerged = commands(deNovo).get(commands(deNovo).size() - 1);
    assertEquals("augment-fasta", unmerged.get(1));
    final List<String> merged = augmentCommand(merge(groups()));
    assertEquals(valuesOf("--out-fasta", unmerged), valuesOf("--out-fasta", merged));
    assertEquals(valuesOf("--fasta", unmerged), valuesOf("--fasta", merged));
    final List<String> names = names(deNovo);
    assertEquals("FragNovo FASTA augmentation", names.get(names.size() - 1));
    // a run that merges has FragNovo leave the FASTA alone
    assertTrue(commands(predict(true, fasta.toString(), true)).stream().noneMatch(c -> c.contains("augment-fasta")));
  }

  @Test
  public void noFastaIsAugmentedWithoutOne() {
    fasta = Path.of("");
    assertTrue(commands(merge(groups())).stream().noneMatch(c -> c.contains("augment-fasta")));
    assertFalse(Files.exists(out.resolve(CmdDeNovoMerge.FASTA_PSM_LIST_FILE)));
  }

  @Test
  public void eachListNamesThePredictionsForItsExperimentsDdaRunsOnly() throws IOException {
    // B.raw is predicted from the _uncalibrated.mzML MSFragger writes, under B's run name
    merge(groups());
    assertEquals(abs(out.resolve("A.denovo.tsv")) + "\n" + abs(out.resolve("B.denovo.tsv")) + "\n",
        Files.readString(out.resolve("filelist_fragnovo_merge_1.txt")));
    assertEquals(abs(out.resolve("C.denovo.tsv")) + "\n", Files.readString(out.resolve("filelist_fragnovo_merge_2.txt")));
    // exp3 has DIA files only: nothing was predicted for it
    assertFalse(Files.exists(out.resolve("filelist_fragnovo_merge_3.txt")));
  }

  @Test
  public void listFilesAreNumberedByTheExperimentsThatMerge() throws IOException {
    // an experiment without DDA files takes no number, whatever its place
    final CmdDeNovoMerge cmd = merge(Arrays.asList(
        new LcmsFileGroup("exp3", Collections.singletonList(lcms("E.mzML", "DIA"))),
        new LcmsFileGroup("exp2", Collections.singletonList(lcms("C.mzML", "DDA")))));
    assertEquals(abs(out.resolve("filelist_fragnovo_merge_1.txt")), commands(cmd).get(0).get(5));
    assertEquals(abs(out.resolve("C.denovo.tsv")) + "\n", Files.readString(out.resolve("filelist_fragnovo_merge_1.txt")));
  }

  @Test
  public void aSingleUnnamedExperimentMergesThePsmTsvInTheWorkDir() {
    final CmdDeNovoMerge cmd = merge(Collections.singletonList(
        new LcmsFileGroup("", Collections.singletonList(lcms("A.mzML", "DDA")))));
    assertEquals(abs(wd.resolve("psm.tsv")), commands(cmd).get(0).get(3));
    assertEquals(Arrays.asList("FragNovo merge PSMs", "FragNovo FASTA augmentation"), names(cmd));
  }

  @Test
  public void noExperimentWithDdaFilesMeansNoMerge() {
    assertEquals(Collections.emptyList(), commands(merge(Collections.singletonList(
        new LcmsFileGroup("exp3", Collections.singletonList(lcms("E.mzML", "DIA")))))));
  }

  // ── the proteins of the appended rows ─────────────────────────────────

  /** The shipped closed search: strict trypsin, no enzyme 2, fully enzymatic, the initial M clipped. */
  @Test
  public void aTrypsinSearchMapsToTheGivenFastaUnderEnzyme1Only() {
    assertEquals(Arrays.asList(bin(), "merge-psm", "--psm", abs(wd.resolve("exp1").resolve("psm.tsv")),
        "--results-list", abs(out.resolve("filelist_fragnovo_merge_1.txt")), "--min-score", "0.85",
        "--fasta", abs(fasta), "--decoy-prefix", DECOY_PREFIX,
        "--cut", "KR", "--no-cut", "@", "--sense", "C",
        "--num-enzyme-termini", "2", "--clip-n-term-m"), commands(merge(groups())).get(0));
  }

  @Test
  public void enzyme2JoinsWhenItsCutIsNotBlank() {
    final MsfraggerParams params = new MsfraggerParams();
    params.getProps().setProp(MsfraggerParams.PROP_search_enzyme_nocut_1, "P");
    params.getProps().setProp(MsfraggerParams.PROP_search_enzyme_name_2, "aspn");
    params.getProps().setProp(MsfraggerParams.PROP_search_enzyme_cut_2, "D");
    params.getProps().setProp(MsfraggerParams.PROP_search_enzyme_sense_2, "N");
    assertEquals(Arrays.asList("--fasta", abs(fasta), "--decoy-prefix", DECOY_PREFIX,
        "--cut", "KR", "--no-cut", "P", "--sense", "C",
        "--cut", "D", "--no-cut", "@", "--sense", "N",
        "--num-enzyme-termini", "2", "--clip-n-term-m"), proteinArgs(params));
  }

  @Test
  public void enzyme2WithABlankCutIsLeftOutWhateverItsOtherFields() {
    // as glyco-N-DIA ships it: a name and a no-cut, but no cut
    final MsfraggerParams params = new MsfraggerParams();
    params.getProps().setProp(MsfraggerParams.PROP_search_enzyme_name_2, "argc");
    params.getProps().setProp(MsfraggerParams.PROP_search_enzyme_cut_2, "");
    params.getProps().setProp(MsfraggerParams.PROP_search_enzyme_nocut_2, "P");
    params.getProps().setProp(MsfraggerParams.PROP_search_enzyme_sense_2, "N");
    assertEquals(Collections.singletonList("KR"), valuesOf("--cut", proteinArgs(params)));
    assertEquals(Collections.singletonList("C"), valuesOf("--sense", proteinArgs(params)));
  }

  @Test
  public void aBlankCutOrNoCutIsPassedAsTheAtThatMatchesNoResidue() {
    final MsfraggerParams params = new MsfraggerParams();
    params.getProps().setProp(MsfraggerParams.PROP_search_enzyme_cut_1, "");
    params.getProps().setProp(MsfraggerParams.PROP_search_enzyme_nocut_1, "");
    // as the Nonspecific workflows ship enzyme 2: '@' is a cut, not a blank one
    params.getProps().setProp(MsfraggerParams.PROP_search_enzyme_cut_2, "@");
    params.getProps().setProp(MsfraggerParams.PROP_search_enzyme_nocut_2, "");
    params.getProps().setProp(MsfraggerParams.PROP_search_enzyme_sense_2, "C");
    final List<String> args = proteinArgs(params);
    assertEquals(Arrays.asList("@", "@"), valuesOf("--cut", args));
    assertEquals(Arrays.asList("@", "@"), valuesOf("--no-cut", args));
    assertEquals(Arrays.asList("C", "C"), valuesOf("--sense", args));
  }

  /** MSFragger skips an enzyme with a blank cut and, with neither left, searches strict trypsin. */
  @Test
  public void bothCutsBlankAreStrictTrypsinAsInMsfragger() {
    final MsfraggerParams params = new MsfraggerParams();
    params.getProps().setProp(MsfraggerParams.PROP_search_enzyme_cut_1, " ");
    params.getProps().setProp(MsfraggerParams.PROP_search_enzyme_nocut_1, "P");
    params.getProps().setProp(MsfraggerParams.PROP_search_enzyme_sense_1, "N");
    params.getProps().setProp(MsfraggerParams.PROP_search_enzyme_cut_2, "");
    assertEquals(Arrays.asList("--fasta", abs(fasta), "--decoy-prefix", DECOY_PREFIX,
        "--cut", "KR", "--no-cut", "@", "--sense", "C",
        "--num-enzyme-termini", "2", "--clip-n-term-m"), proteinArgs(params));
  }

  @Test
  public void theEnzymaticTerminiAreMsfraggersParameterValue() {
    final List<CleavageType> types = Arrays.asList(
        CleavageType.ENZYMATIC, CleavageType.SEMI, CleavageType.SEMI_N_TERM, CleavageType.NONSPECIFIC);
    final List<String> expected = Arrays.asList("2", "1", "3", "0");
    for (int i = 0; i < types.size(); i++) {
      final MsfraggerParams params = new MsfraggerParams();
      params.setNumEnzymeTermini(types.get(i));
      assertEquals(types.get(i).toString(), Collections.singletonList(expected.get(i)),
          valuesOf("--num-enzyme-termini", proteinArgs(params)));
    }
  }

  @Test
  public void theInitialMetClipIsAFlagOfItsOwn() {
    final MsfraggerParams params = new MsfraggerParams();
    params.setClipNTermM(true);
    assertTrue(proteinArgs(params).contains("--clip-n-term-m"));
    params.setClipNTermM(false);
    final List<String> args = proteinArgs(params);
    assertFalse(args.toString(), args.contains("--clip-n-term-m"));
    assertEquals("2", args.get(args.size() - 1));
  }

  // ── both execution modes ──────────────────────────────────────────────

  /**
   * The merge takes no execution mode: it reads the files prediction writes in either one, a local
   * run's {@code --output} for each run, or the folder the client writes the server's results into.
   */
  @Test
  public void theMergeReadsWhatEitherModesPredictionWrote() throws IOException {
    writeModel();
    merge(groups());
    final List<String> listed = new ArrayList<>(Files.readAllLines(out.resolve("filelist_fragnovo_merge_1.txt")));
    listed.addAll(Files.readAllLines(out.resolve("filelist_fragnovo_merge_2.txt")));

    final List<String> localOutputs = commands(predict(true)).stream()
        .map(c -> c.get(c.indexOf("--output") + 1))
        .collect(Collectors.toList());
    assertEquals(localOutputs, listed);

    final List<String> remote = commands(predict(false)).get(0);
    final String outputDir = remote.get(remote.indexOf("--output-dir") + 1);
    for (String file : listed) {
      assertEquals(file, outputDir, abs(Path.of(file).getParent()));
    }
  }

  @Test
  public void aMissingBinaryIsRefusedEvenWhereTheServerPredicts() throws IOException {
    // a server prediction without fine-tuning or a FASTA needs no binary here, but its merge does
    Files.delete(FragNovoLocal.binPath(tools));
    predict(false);
    shown.list.clear();
    assertFalse(configure(new CmdDeNovoMerge(true, wd), groups(), new MsfraggerParams(), null));
    assertEquals(1, errorsShown().size());
    final String problem = errorsShown().get(0);
    assertTrue(problem, problem.contains(FragNovoLocal.binPath(tools).toString()));
    // with a FASTA, unchecking the merge would have FragNovo augment it with the same binary instead
    assertTrue(problem, problem.contains("to the FASTA"));
    assertFalse(problem, problem.contains("uncheck"));

    fasta = Path.of("");
    shown.list.clear();
    assertFalse(configure(new CmdDeNovoMerge(true, wd), groups(), new MsfraggerParams(), null));
    assertTrue(errorsShown().get(0), errorsShown().get(0).contains("uncheck \"Merge de novo results into psm.tsv\""));
  }

  @Test
  public void aGitLfsPointerIsNotTheBinary() throws IOException {
    Files.writeString(FragNovoLocal.binPath(tools), "version https://git-lfs.github.com/spec/v1\noid sha256:00\nsize 1\n");
    shown.list.clear();
    assertFalse(configure(new CmdDeNovoMerge(true, wd), groups(), new MsfraggerParams(), null));
    assertTrue(errorsShown().get(0), errorsShown().get(0).contains("gradlew fetchTools"));
  }

  // ── when a run merges ─────────────────────────────────────────────────

  @Test
  public void everySourceThatPredictsMerges() {
    for (Source source : Source.values()) {
      assertEquals(source.toString(), source != Source.FINE_TUNE_ONLY, CmdDeNovoMerge.runs(true, true, source, true));
    }
  }

  @Test
  public void nothingMergesWithoutFragNovoTheCheckboxOrPhilosophersReport() {
    for (Source source : Source.values()) {
      assertFalse(source.toString(), CmdDeNovoMerge.runs(false, true, source, true));
      assertFalse(source.toString(), CmdDeNovoMerge.runs(true, false, source, true));
      // without the report, this run writes no psm.tsv to merge into
      assertFalse(source.toString(), CmdDeNovoMerge.runs(true, true, source, false));
    }
  }

  // ── helpers ───────────────────────────────────────────────────────────

  /** The merge of these groups after the shipped closed search. */
  private CmdDeNovoMerge merge(List<LcmsFileGroup> groups) {
    return merge(groups, new MsfraggerParams(), null);
  }

  private CmdDeNovoMerge merge(List<LcmsFileGroup> groups, MsfraggerParams params, Path modMassList) {
    final CmdDeNovoMerge cmd = new CmdDeNovoMerge(true, wd);
    assertTrue(errorsShown().toString(), configure(cmd, groups, params, modMassList));
    return cmd;
  }

  private boolean configure(CmdDeNovoMerge cmd, List<LcmsFileGroup> groups, MsfraggerParams params, Path modMassList) {
    return cmd.configure(null, tools, groups, scoreThreshold, fasta.toString(), DECOY_PREFIX, params, modMassList,
        license);
  }

  /** What follows the score threshold in the first merge of {@link #groups()} with these parameters. */
  private List<String> proteinArgs(MsfraggerParams params) {
    final List<String> c = commands(merge(groups(), params, null)).get(0);
    return c.subList(8, c.size());
  }

  /** The value after each occurrence of the option, in order. */
  private static List<String> valuesOf(String option, List<String> args) {
    final List<String> values = new ArrayList<>();
    for (int i = 0; i < args.size() - 1; i++) {
      if (args.get(i).equals(option)) {
        values.add(args.get(i + 1));
      }
    }
    return values;
  }

  /** Built-in prediction of {@link #groups()}, with nothing else that needs the binary. */
  private CmdDeNovo predict(boolean local) throws IOException {
    return predict(local, "", false);
  }

  /** Built-in prediction of {@link #groups()} with this FASTA, by a run that merges or not. */
  private CmdDeNovo predict(boolean local, String fastaPath, boolean merges) throws IOException {
    final Path credential = tmp.getRoot().toPath().resolve("fragnovo.key");
    Files.writeString(credential, "http://fragnovo:8080\nKEY\n");
    final CmdDeNovo cmd = new CmdDeNovo(true, wd);
    assertTrue(errorsShown().toString(), cmd.configure(null, tools, local, null, credential.toString(),
        Collections.emptyList(), groups(), Source.BUILT_IN, 50, 0, 1, false, "", "", "", MODEL, 600, 0.85f, fastaPath,
        "rev_", merges, 4, 20, MassTolUnits.PPM, 7, 50, null));
    return cmd;
  }

  /** The merge-psm commands of {@code cmd}, without the FASTA augmentation after them. */
  private static List<List<String>> mergeCommands(CmdDeNovoMerge cmd) {
    return commands(cmd).stream().filter(c -> c.contains("merge-psm")).collect(Collectors.toList());
  }

  /** The FASTA augmentation of {@code cmd}, its last command. */
  private static List<String> augmentCommand(CmdDeNovoMerge cmd) {
    final List<List<String>> commands = commands(cmd);
    final List<String> last = commands.get(commands.size() - 1);
    assertTrue(last.toString(), last.contains("augment-fasta"));
    return last;
  }

  /** Two groups with DDA files, of which one raw, and a DIA file in each of them and in a third group. */
  private List<LcmsFileGroup> groups() {
    return Arrays.asList(
        new LcmsFileGroup("exp1", Arrays.asList(lcms("A.mzML", "DDA"), lcms("B.raw", "DDA"), lcms("D.mzML", "DIA"))),
        new LcmsFileGroup("exp2", Arrays.asList(lcms("C.mzML", "DDA"), lcms("F.mzML", "DIA"))),
        new LcmsFileGroup("exp3", Collections.singletonList(lcms("E.mzML", "DIA"))));
  }

  private InputLcmsFile lcms(String name, String dataType) {
    return new InputLcmsFile(tmp.getRoot().toPath().resolve("data").resolve(name), "exp", null, dataType);
  }

  private static List<List<String>> commands(CmdBase cmd) {
    return cmd.getBuilderDescriptor().pbis.stream().map(pbi -> pbi.pb.command()).collect(Collectors.toList());
  }

  private static List<String> names(CmdBase cmd) {
    return cmd.getBuilderDescriptor().pbis.stream().map(pbi -> pbi.name).collect(Collectors.toList());
  }

  private String bin() {
    return abs(FragNovoLocal.binPath(tools));
  }

  private static String abs(Path p) {
    return p.toAbsolutePath().normalize().toString();
  }

  private static Path write(Path file) throws IOException {
    Files.createDirectories(file.getParent());
    return Files.write(file, new byte[] {1, 2, 3});
  }

  /** Stand-ins for the weights and the manifest of {@link #MODEL}; its RT branch is part of the weights. */
  private void writeModel() throws IOException {
    final Path dir = FragNovoLocal.modelsDir(tools).resolve(MODEL);
    for (String f : List.of("theta.bin", "theta_manifest.json")) {
      write(dir.resolve(f));
    }
  }

  private List<String> errorsShown() {
    return shown.list.stream().filter(e -> e.getLevel() == Level.ERROR)
        .map(ILoggingEvent::getFormattedMessage).collect(Collectors.toList());
  }

  private static Logger swingUtilsLog() {
    return (Logger) LoggerFactory.getLogger(SwingUtils.class);
  }
}
