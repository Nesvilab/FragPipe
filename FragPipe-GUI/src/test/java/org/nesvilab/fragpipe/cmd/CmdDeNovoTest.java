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
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import ch.qos.logback.classic.Level;
import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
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
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.FragpipeLocations.VersionedTool;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.fragpipe.cmd.CmdDeNovo.Source;
import org.nesvilab.fragpipe.tools.denovo.FragNovoLocal;
import org.nesvilab.fragpipe.tools.enums.MassTolUnits;
import org.nesvilab.utils.SwingUtils;
import org.slf4j.LoggerFactory;

/**
 * The FragNovo commands a run gets for each source in both execution modes, the license file each
 * step of the binary is handed, the config file fine-tuning and prediction read, where the tab's
 * score threshold goes, and when a run is refused before it starts. A tools folder with stand-ins
 * for the binary, one model and the client jar replaces the installed one; nothing is executed.
 */
public class CmdDeNovoTest {

  private static final String MODEL = "DDA";
  private static final int THREADS = 4;
  /**
   * A peptide length range other than the MSFragger tab's default (7 to 50), so a hard-coded one fails,
   * whose maximum is above the model's 40 residues.
   */
  private static final int MIN_LENGTH = 8;
  private static final int MAX_LENGTH = 45;

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private final ListAppender<ILoggingEvent> shown = new ListAppender<>();
  private boolean wasHeadless;
  private Path tools;
  /** The FragNovo-client jar in {@link #tools}. */
  private Path client;
  private Path wd;
  private Path out;
  private Path credential;
  /** The model every run is configured with. */
  private String model = MODEL;
  /** The MSFragger tab's peptide length range every run is configured with. */
  private int minLength = MIN_LENGTH;
  private int maxLength = MAX_LENGTH;
  /** The tab's score threshold every run is configured with. */
  private float scoreThreshold = 0.85f;
  /** The license file every run is configured with, none unless a test names one. */
  private Path license;
  /** Whether every run is configured as one whose predictions are merged into psm.tsv. */
  private boolean merges;

  @Before
  public void setUp() throws IOException {
    wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    shown.start();
    swingUtilsLog().addAppender(shown);

    tools = tmp.newFolder("tools").toPath();
    write(FragNovoLocal.binPath(tools));
    writeModel(MODEL);
    client = write(tools.resolve("engines/fragnovo/FragNovo-client-2.0.0.jar"));
    wd = tmp.newFolder("wd").toPath();
    out = wd.resolve("FragNovo");
    credential = tmp.newFile("fragnovo.key").toPath();
    Files.writeString(credential, "http://fragnovo:8080\nKEY\n");
  }

  @After
  public void restore() {
    swingUtilsLog().detachAppender(shown);
    Fragpipe.headless = wasHeadless;
  }

  private Path msboosterCalFile() {
    return tmp.getRoot().toPath().resolve("exp1").resolve("MSBooster").resolve("_RTcalibration.txt");
  }

  // ── local commands ────────────────────────────────────────────────────

  @Test
  public void localBuiltInPredictsEachDdaRunWithTheBinary() {
    final CmdDeNovo cmd = run(true, Source.BUILT_IN);
    assertEquals(Arrays.asList(
        localPredict(mzml("A.mzML"), "A", null, null),
        localPredict(mzml("B_uncalibrated.mzML"), "B", null, null),
        localPredict(mzml("C.mzML"), "C", null, null)), commands(cmd));
    // one name for every run, so the Task Runtimes summary sums them in one line
    assertEquals(Collections.nCopies(3, "FragNovo prediction"), names(cmd));
  }

  @Test
  public void localFineTuningSelectsTheTrainingRunTrainsAndPredictsWithTheAdapter() {
    final Path lora = out.resolve("lora_weights.tar");
    assertEquals(Arrays.asList(
        selectTrainingRun(),
        localTrain(null),
        localPredict(mzml("A.mzML"), "A", lora, null),
        localPredict(mzml("B_uncalibrated.mzML"), "B", lora, null),
        localPredict(mzml("C.mzML"), "C", lora, null)), commands(run(true, Source.FINE_TUNE_AND_PREDICT)));
  }

  @Test
  public void localFineTuningOnlyStopsAfterTraining() {
    final CmdDeNovo cmd = run(true, Source.FINE_TUNE_ONLY);
    assertEquals(Arrays.asList(selectTrainingRun(), localTrain(null)), commands(cmd));
    assertEquals(Arrays.asList("FragNovo select training run", "FragNovo fine-tuning"), names(cmd));
  }

  @Test
  public void localExistingLoraPredictsWithTheNamedAdapter() throws IOException {
    final Path lora = write(tmp.getRoot().toPath().resolve("adapter").resolve("lora_weights.tar"));
    assertEquals(Arrays.asList(
        localPredict(mzml("A.mzML"), "A", lora, null),
        localPredict(mzml("B_uncalibrated.mzML"), "B", lora, null),
        localPredict(mzml("C.mzML"), "C", lora, null)),
        commands(run(true, Source.LORA_WEIGHTS, false, "", null, lora.toString(), "")));
  }

  @Test
  public void theLoraWeightsFileIsReadOnlyByTheExistingLoraSource() throws IOException {
    final String stale = write(tmp.getRoot().toPath().resolve("old").resolve("lora_weights.tar")).toString();
    for (List<String> c : commands(run(true, Source.BUILT_IN, false, "", null, stale, ""))) {
      assertFalse(c.toString(), c.contains("--lora"));
    }
    final String fineTuned = abs(out.resolve("lora_weights.tar"));
    for (List<String> c : commands(run(true, Source.FINE_TUNE_AND_PREDICT, false, "", null, stale, ""))) {
      if (c.contains("predict")) {
        assertEquals(fineTuned, c.get(c.indexOf("--lora") + 1));
      }
    }
  }

  @Test
  public void aFastaIsAugmentedWithEveryRunsPredictionsAfterPrediction() throws IOException {
    final Path fasta = write(tmp.getRoot().toPath().resolve("db").resolve("human.fasta"));
    final List<List<String>> commands = commands(run(true, Source.BUILT_IN, false, "", null, "", fasta.toString()));
    assertEquals(4, commands.size());
    assertEquals(Arrays.asList(bin(), "augment-fasta", "--fasta", abs(fasta),
        "--out-fasta", abs(out.resolve("human_fragnovo.fasta")), "--decoy-prefix", "rev_",
        "--results-list", abs(wd.resolve(CmdDeNovo.RESULTS_LIST_FILE)), "--min-score", "0.85"), commands.get(3));
  }

  @Test
  public void fineTuningOnlyAugmentsNoFasta() throws IOException {
    final Path fasta = write(tmp.getRoot().toPath().resolve("db").resolve("human.fasta"));
    for (List<String> c : commands(run(true, Source.FINE_TUNE_ONLY, false, "", null, "", fasta.toString()))) {
      assertFalse(c.toString(), c.contains("augment-fasta"));
    }
  }

  /**
   * A run that merges the predictions into psm.tsv augments the FASTA after the merge, from the merged
   * psm.tsv files ({@link CmdDeNovoMergeTest}), so FragNovo itself neither augments it nor lists the
   * prediction tables for it, in either mode.
   */
  @Test
  public void aRunThatMergesLeavesFastaAugmentationToTheMerge() throws IOException {
    final Path fasta = write(tmp.getRoot().toPath().resolve("db").resolve("human.fasta"));
    merges = true;
    for (boolean local : new boolean[] {true, false}) {
      for (Source source : new Source[] {Source.BUILT_IN, Source.FINE_TUNE_AND_PREDICT}) {
        Files.deleteIfExists(wd.resolve(CmdDeNovo.RESULTS_LIST_FILE));
        final CmdDeNovo cmd = run(local, source, false, "", null, "", fasta.toString());
        for (List<String> c : commands(cmd)) {
          assertFalse(local + " " + source + ": " + c, c.contains("augment-fasta"));
        }
        assertFalse(names(cmd).toString(), names(cmd).contains("FragNovo FASTA augmentation"));
        assertFalse(Files.exists(wd.resolve(CmdDeNovo.RESULTS_LIST_FILE)));
      }
    }
  }

  @Test
  public void aServerRunThatMergesNeedsNoBinaryForTheFastaHere() throws IOException {
    // the merge needs it and checks for it itself (CmdDeNovoMergeTest)
    final Path fasta = write(tmp.getRoot().toPath().resolve("db").resolve("human.fasta"));
    Files.delete(FragNovoLocal.binPath(tools));
    merges = true;
    assertEquals(1, commands(run(false, Source.BUILT_IN, false, "", null, "", fasta.toString())).size());
    merges = false;
    final String problem = refusal(false, Source.BUILT_IN, false, "", null, "", fasta.toString());
    assertTrue(problem, problem.contains(FragNovoLocal.binPath(tools).toString()));
  }

  @Test
  public void theAugmentedFastaIsNamedAfterTheSearchFasta() {
    final Path dir = Paths.get("wd", "FragNovo");
    assertEquals(dir.resolve("human_fragnovo.fasta"), CmdDeNovo.augmentedFasta(dir, " db/human.fasta "));
    assertEquals(dir.resolve("2024.human_fragnovo.fasta"), CmdDeNovo.augmentedFasta(dir, "2024.human.fas"));
    assertEquals(dir.resolve("human_fragnovo.fasta"), CmdDeNovo.augmentedFasta(dir, "human"));
  }

  // ── remote commands ───────────────────────────────────────────────────

  @Test
  public void remoteBuiltInSendsEveryRunToTheServerInOneClientCall() {
    final CmdDeNovo cmd = run(false, Source.BUILT_IN);
    final List<List<String>> commands = commands(cmd);
    assertEquals(1, commands.size());
    assertEquals(remote("predict", list(), null), clientArgs(commands.get(0)));
    assertEquals(Collections.singletonList("FragNovo prediction"), names(cmd));
  }

  @Test
  public void remoteFineTuningSelectsTheTrainingRunHereAndTrainsAndPredictsOnTheServer() {
    final List<List<String>> commands = commands(run(false, Source.FINE_TUNE_AND_PREDICT));
    assertEquals(3, commands.size());
    assertEquals(selectTrainingRun(), commands.get(0));
    assertEquals(remoteTrain(), clientArgs(commands.get(1)));
    assertEquals(remote("lora-predict", list(), out.resolve("lora_weights.tar")), clientArgs(commands.get(2)));
  }

  @Test
  public void remoteFineTuningOnlyStopsAfterTraining() {
    final List<List<String>> commands = commands(run(false, Source.FINE_TUNE_ONLY));
    assertEquals(2, commands.size());
    assertEquals(selectTrainingRun(), commands.get(0));
    assertEquals(remoteTrain(), clientArgs(commands.get(1)));
  }

  /**
   * Fine-tuning on the server may run 24 h, as fine-tuning here has no time limit; the tab's timeout,
   * 600 s in these runs, applies to each prediction job only.
   */
  @Test
  public void remoteFineTuningRunsUpToADayWhilePredictionKeepsTheTabsTimeout() {
    final List<List<String>> commands = commands(run(false, Source.FINE_TUNE_AND_PREDICT));
    final List<String> train = clientArgs(commands.get(1));
    final List<String> predict = clientArgs(commands.get(2));
    assertEquals("lora-fine-tune", train.get(0));
    assertEquals("86400", train.get(train.indexOf("--timeout") + 1));
    assertEquals("lora-predict", predict.get(0));
    assertEquals("600", predict.get(predict.indexOf("--timeout") + 1));
  }

  @Test
  public void remoteExistingLoraSendsTheNamedAdapter() throws IOException {
    final Path lora = write(tmp.getRoot().toPath().resolve("adapter").resolve("lora_weights.tar"));
    final List<List<String>> commands = commands(run(false, Source.LORA_WEIGHTS, false, "", null, lora.toString(), ""));
    assertEquals(1, commands.size());
    assertEquals(remote("lora-predict", list(), lora), clientArgs(commands.get(0)));
  }

  @Test
  public void theClientRunsAloneOnItsClasspathWithoutAHeapLimit() {
    for (List<String> c : commands(run(false, Source.FINE_TUNE_AND_PREDICT))) {
      assertTrue(c.toString(), c.stream().noneMatch(a -> a.startsWith("-Xmx")));
      if (c.contains(CmdDeNovo.JAR_FRAGNOVO_MAIN_CLASS)) {
        assertEquals(abs(client), c.get(c.indexOf("-cp") + 1));
      }
    }
  }

  /** The client is found by its version in FragNovo's folder, so upgrading it takes only swapping the jar. */
  @Test
  public void theClientIsFoundByItsVersion() throws IOException {
    Files.delete(client);
    final Path newer = write(tools.resolve("engines/fragnovo/FragNovo-client-2.1.0.jar"));
    for (List<String> c : commands(run(false, Source.FINE_TUNE_AND_PREDICT))) {
      if (c.contains(CmdDeNovo.JAR_FRAGNOVO_MAIN_CLASS)) {
        assertEquals(abs(newer), c.get(c.indexOf("-cp") + 1));
      }
    }
  }

  @Test
  public void remoteRunsAugmentTheFastaHere() throws IOException {
    final Path fasta = write(tmp.getRoot().toPath().resolve("db").resolve("human.fasta"));
    final List<List<String>> commands = commands(run(false, Source.BUILT_IN, false, "", null, "", fasta.toString()));
    assertEquals(2, commands.size());
    assertEquals(Arrays.asList(bin(), "augment-fasta"), commands.get(1).subList(0, 2));
  }

  // ── FragPipe's license file ───────────────────────────────────────────

  /**
   * The license file FragPipe found goes, right after the binary, to every step the binary runs
   * here, in both execution modes, and to no FragNovo-client call.
   */
  @Test
  public void everyStepOfTheBinaryNamesTheLicenseFileAndNoClientCallDoes() throws IOException {
    license = tmp.getRoot().toPath().resolve("fragpipe").resolve("tools").resolve("..").resolve("license.dat");
    final Path fasta = write(tmp.getRoot().toPath().resolve("db").resolve("human.fasta"));
    for (boolean local : new boolean[] {true, false}) {
      final List<String> steps = new ArrayList<>();
      for (List<String> c : commands(run(local, Source.FINE_TUNE_AND_PREDICT, false, "", null, "", fasta.toString()))) {
        if (c.contains(CmdDeNovo.JAR_FRAGNOVO_MAIN_CLASS)) {
          assertFalse(c.toString(), c.contains("--license"));
        } else {
          assertEquals(c.toString(), Arrays.asList(bin(), "--license", abs(license)), c.subList(0, 3));
          steps.add(c.get(3));
        }
      }
      assertEquals(local
              ? Arrays.asList("select-training-run", "train", "predict", "predict", "predict", "augment-fasta")
              : Arrays.asList("select-training-run", "augment-fasta"),
          steps);
    }
  }

  @Test
  public void aStepOfTheBinaryIsTheBinaryTheLicenseFileTheSubcommandAndItsOptions() {
    assertEquals(Arrays.asList("fragnovo", "merge-psm", "--psm", "psm.tsv"),
        CmdDeNovo.fragnovo("fragnovo", null, "merge-psm", "--psm", "psm.tsv"));
    final Path license = Paths.get("FragPipe", "tools", "..", "license.dat");
    assertEquals(Arrays.asList("fragnovo", "--license", abs(license), "merge-psm", "--psm", "psm.tsv"),
        CmdDeNovo.fragnovo("fragnovo", license, "merge-psm", "--psm", "psm.tsv"));
  }

  // ── the config file fine-tuning and prediction read ───────────────────

  @Test
  public void theConfigCarriesTheTabsSettingsUnderTheBinarysKeys() {
    assertEquals("model: DDA\n"
            + "mass_control_tol: 50ppm\n"
            + "isotope_min: -1\n"
            + "isotope_max: 2\n"
            + "use_irt: on\n"
            // not the tab's score threshold: prediction writes every score
            + "min_score: 0\n"
            + "frag_tol: 0.02Da\n"
            + "min_length: 7\n"
            + "max_length: 50\n",
        CmdDeNovo.config(MODEL, 50, -1, 2, true, 0.02, MassTolUnits.Da, 7, 50, null));
    // 0, no lower limit, is written as it is too
    assertTrue(CmdDeNovo.config(MODEL, 50, -1, 2, true, 0.02, MassTolUnits.Da, 0, 25, null)
        .endsWith("frag_tol: 0.02Da\nmin_length: 0\nmax_length: 25\n"));
  }

  @Test
  public void theConfigListsTheNewTokensQuoted() {
    String config = CmdDeNovo.config(MODEL, 50, 0, 1, false, 20, MassTolUnits.PPM, 7, 50,
        " S[79.9663]:166.998358; n[42.0106]:42.010565;; not-a-token ");
    assertTrue(config, config.contains("use_irt: off\n"));
    assertTrue(config, config.contains("frag_tol: 20.0ppm\n"));
    assertTrue(config, config.endsWith("new_tokens:\n"
        + "  \"S[79.9663]\": 166.998358\n"
        + "  \"n[42.0106]\": 42.010565\n"));
    assertFalse(CmdDeNovo.config(MODEL, 50, 0, 1, false, 20, MassTolUnits.PPM, 7, 50, " ; nothing ")
        .contains("new_tokens"));
  }

  @Test
  public void theConfigNamesNoFragmentation() throws IOException {
    // FragNovo after 0.9.1 rejects the key, on this computer and on the server alike
    for (boolean local : new boolean[] {true, false}) {
      for (Source source : new Source[] {Source.BUILT_IN, Source.FINE_TUNE_AND_PREDICT}) {
        run(local, source);
        final String config = Files.readString(wd.resolve(CmdDeNovo.CONFIG_FILE));
        assertFalse(local + " " + source + ": " + config, config.contains("fragmentation"));
      }
    }
  }

  @Test
  public void theRunWritesTheConfigAndTheListOfDdaFiles() throws IOException {
    run(true, Source.FINE_TUNE_ONLY);
    assertEquals(CmdDeNovo.config(MODEL, 50, 0, 1, false, 20, MassTolUnits.PPM, MIN_LENGTH, MAX_LENGTH,
            "C:103.009185"),
        Files.readString(wd.resolve(CmdDeNovo.CONFIG_FILE)));
    assertEquals(abs(mzml("A.mzML")) + "\n" + abs(mzml("B_uncalibrated.mzML")) + "\n" + abs(mzml("C.mzML")) + "\n",
        Files.readString(wd.resolve(CmdDeNovo.MZML_LIST_FILE)));
  }

  @Test
  public void theRunListsEachDdaExperimentsPsmsAndEachRunsPredictions() throws IOException {
    // in files, not as one argument each, so a large analysis stays within Windows' command-line limit
    final Path fasta = write(tmp.getRoot().toPath().resolve("db").resolve("human.fasta"));
    run(true, Source.FINE_TUNE_AND_PREDICT, false, "", null, "", fasta.toString());
    assertEquals(abs(wd.resolve("exp1").resolve("psm.tsv")) + "\n" + abs(wd.resolve("exp2").resolve("psm.tsv")) + "\n",
        Files.readString(wd.resolve(CmdDeNovo.PSM_LIST_FILE)));
    assertEquals(abs(out.resolve("A.denovo.tsv")) + "\n" + abs(out.resolve("B.denovo.tsv")) + "\n"
        + abs(out.resolve("C.denovo.tsv")) + "\n", Files.readString(wd.resolve(CmdDeNovo.RESULTS_LIST_FILE)));
  }

  @Test
  public void onlyFineTuningReadsTheNewTokens() throws IOException {
    run(true, Source.BUILT_IN);
    assertFalse(Files.readString(wd.resolve(CmdDeNovo.CONFIG_FILE)).contains("new_tokens"));
    run(true, Source.FINE_TUNE_AND_PREDICT);
    assertTrue(Files.readString(wd.resolve(CmdDeNovo.CONFIG_FILE)).contains("new_tokens"));
  }

  @Test
  public void everyRunWritesThePeptideLengthRangeAsGiven() throws IOException {
    // prediction reads it and fine-tuning skips it; a maximum above the model's 40 residues is not capped
    final String lora = write(tmp.getRoot().toPath().resolve("adapter").resolve("lora_weights.tar")).toString();
    for (boolean local : new boolean[] {true, false}) {
      for (Source source : Source.values()) {
        run(local, source, false, "", null, lora, "");
        final String config = Files.readString(wd.resolve(CmdDeNovo.CONFIG_FILE));
        assertTrue(local + " " + source + ": " + config,
            config.contains("min_length: " + MIN_LENGTH + "\nmax_length: " + MAX_LENGTH + "\n"));
      }
    }
  }

  // ── the score threshold ───────────────────────────────────────────────

  /**
   * Prediction writes every score in both modes, even on a server whose engine still cuts at 0.95 by
   * default, and the tab's threshold goes to FASTA augmentation instead (and to the merge,
   * {@link CmdDeNovoMergeTest}).
   */
  @Test
  public void predictionKeepsEveryScoreAndFastaAugmentationTakesTheTabsThreshold() throws IOException {
    final Path fasta = write(tmp.getRoot().toPath().resolve("db").resolve("human.fasta"));
    scoreThreshold = 0.7f;
    for (boolean local : new boolean[] {true, false}) {
      final List<List<String>> commands = commands(run(local, Source.BUILT_IN, false, "", null, "", fasta.toString()));
      final String config = Files.readString(wd.resolve(CmdDeNovo.CONFIG_FILE));
      assertTrue(config, config.contains("min_score: 0\n"));
      final List<String> augment = commands.get(commands.size() - 1);
      assertEquals(Arrays.asList(bin(), "augment-fasta"), augment.subList(0, 2));
      assertEquals(Arrays.asList("--min-score", "0.7"), augment.subList(augment.size() - 2, augment.size()));
      for (List<String> c : commands.subList(0, commands.size() - 1)) {
        assertFalse(c.toString(), c.contains("--min-score"));
      }
    }
  }

  /** The binary reads '.' as the decimal separator, whatever the system locale. */
  @Test
  public void theThresholdIsWrittenWithADecimalPointInAnyLocale() throws IOException {
    final Path fasta = write(tmp.getRoot().toPath().resolve("db").resolve("human.fasta"));
    final Locale before = Locale.getDefault();
    try {
      Locale.setDefault(Locale.GERMANY);
      scoreThreshold = 0.95f;
      final List<String> augment = commands(run(true, Source.BUILT_IN, false, "", null, "", fasta.toString())).get(3);
      assertEquals("0.95", augment.get(augment.indexOf("--min-score") + 1));
    } finally {
      Locale.setDefault(before);
    }
  }

  // ── retention time ────────────────────────────────────────────────────

  @Test
  public void useRtWithTheBuiltInModelNeedsAndSendsTheCalibration() throws IOException {
    // each model's RT branch is part of its theta.bin, so "Use RT" alone decides, whatever the model and the source
    final Path cal = write(tmp.getRoot().toPath().resolve("_RTcalibration.txt"));
    assertEquals(localPredict(mzml("A.mzML"), "A", null, cal),
        commands(run(true, Source.BUILT_IN, true, cal.toString(), null, "", "")).get(0));
    assertEquals(CmdDeNovo.config(MODEL, 50, 0, 1, true, 20, MassTolUnits.PPM, MIN_LENGTH, MAX_LENGTH, null),
        Files.readString(wd.resolve(CmdDeNovo.CONFIG_FILE)));

    final String problem = refusal(true, Source.BUILT_IN, true, "", null, "", "");
    assertTrue(problem, problem.contains("MSBooster"));
  }

  @Test
  public void useRtOnTheServerNeedsAndSendsTheCalibrationForAModelNotInstalledHere() throws IOException {
    // the server predicts with its own models, so whether this tools folder has the model has no say
    model = "ServerOnly";
    assertFalse(Files.exists(FragNovoLocal.modelsDir(tools).resolve(model)));
    final Path cal = write(tmp.getRoot().toPath().resolve("_RTcalibration.txt"));
    assertEquals(remote("predict", list(), null, cal),
        clientArgs(commands(run(false, Source.BUILT_IN, true, cal.toString(), null, "", "")).get(0)));
    final String config = Files.readString(wd.resolve(CmdDeNovo.CONFIG_FILE));
    assertTrue(config, config.contains("model: ServerOnly\n"));
    assertTrue(config, config.contains("use_irt: on\n"));

    final String problem = refusal(false, Source.BUILT_IN, true, "", null, "", "");
    assertTrue(problem, problem.contains("MSBooster"));
  }

  @Test
  public void useRtSendsTheCalibrationToEveryStep() {
    final Path msbooster = wd.resolve("exp1").resolve("MSBooster").resolve("_RTcalibration.txt");
    final List<List<String>> local = commands(run(true, Source.FINE_TUNE_AND_PREDICT, true, "", msbooster, "", ""));
    assertEquals(localTrain(msbooster), local.get(1));
    assertEquals(localPredict(mzml("A.mzML"), "A", out.resolve("lora_weights.tar"), msbooster), local.get(2));

    final List<List<String>> remote = commands(run(false, Source.FINE_TUNE_AND_PREDICT, true, "", msbooster, "", ""));
    assertTrue(clientArgs(remote.get(1)).containsAll(Arrays.asList("--cal", abs(msbooster))));
    assertEquals(remote("lora-predict", list(), out.resolve("lora_weights.tar"), msbooster), clientArgs(remote.get(2)));
  }

  // ── which file, if any, the FragNovo commands receive ─────────────────

  @Test
  public void useRtOffSendsNoCalibrationFileEvenWhenOneIsNamed() {
    Path msbooster = msboosterCalFile();
    assertNull(CmdDeNovo.resolveCalFile(false, "", msbooster));
    assertNull(CmdDeNovo.resolveCalFile(false, null, msbooster));
    assertNull(CmdDeNovo.resolveCalFile(false, tmp.getRoot().toPath().resolve("my_cal.txt").toString(), msbooster));
  }

  @Test
  public void useRtOnPrefersTheNamedFile() {
    Path named = tmp.getRoot().toPath().resolve("elsewhere").resolve("_RTcalibration.txt");
    assertEquals(named, CmdDeNovo.resolveCalFile(true, "  " + named + "  ", msboosterCalFile()));
  }

  @Test
  public void useRtOnFallsBackToTheFileMsBoosterWritesThisRun() {
    // wherever that is: CmdMSBooster works out the folder and the name, CmdDeNovo does not guess
    Path msbooster = msboosterCalFile();
    assertEquals(msbooster, CmdDeNovo.resolveCalFile(true, "", msbooster));
    assertEquals(msbooster, CmdDeNovo.resolveCalFile(true, "   ", msbooster));
    assertEquals(msbooster, CmdDeNovo.resolveCalFile(true, null, msbooster));
  }

  // ── refusing a run that cannot honour "Use RT" ────────────────────────

  @Test
  public void useRtOffNeverBlocksTheRun() {
    assertNull(CmdDeNovo.rtCalibrationProblem(false, "", false));
    assertNull(CmdDeNovo.rtCalibrationProblem(false, tmp.getRoot().toPath().resolve("absent.txt").toString(), false));
  }

  @Test
  public void useRtOnWithMsBoosterInTheRunNeedsNoNamedFile() {
    assertNull(CmdDeNovo.rtCalibrationProblem(true, "", true));
    assertNull(CmdDeNovo.rtCalibrationProblem(true, null, true));
  }

  @Test
  public void useRtOnWithoutMsBoosterAndWithoutAFileIsRefusedNamingTheFixes() {
    String problem = CmdDeNovo.rtCalibrationProblem(true, "", false);
    assertNotNull(problem);
    assertTrue(problem, problem.contains("MSBooster"));
    assertTrue(problem, problem.contains("Use RT"));
    assertTrue(problem, problem.contains("calibration file"));
  }

  @Test
  public void useRtOnWithAnExistingNamedFileNeedsNoMsBooster() throws IOException {
    Path cal = tmp.newFile("_RTcalibration.txt").toPath();
    assertNull(CmdDeNovo.rtCalibrationProblem(true, cal.toString(), false));
  }

  @Test
  public void useRtOnWithANamedFileThatDoesNotExistIsRefused() {
    Path absent = tmp.getRoot().toPath().resolve("nope").resolve("_RTcalibration.txt");
    String problem = CmdDeNovo.rtCalibrationProblem(true, absent.toString(), true);
    assertNotNull(problem);
    assertTrue(problem, problem.contains(absent.toString()));
  }

  @Test
  public void aNamedDirectoryIsNotACalibrationFile() throws IOException {
    Path dir = tmp.newFolder("MSBooster").toPath();
    String problem = CmdDeNovo.rtCalibrationProblem(true, dir.toString(), true);
    assertNotNull(problem);
    assertTrue(problem, problem.contains(dir.toString()));
  }

  @Test
  public void textThatIsNotAPathIsRefusedWithAMessageNotAnException() {
    // a NUL byte is rejected by every file system's path parser, so this holds on Windows and Linux
    String junk = "cal\u0000file.txt";
    String problem = CmdDeNovo.rtCalibrationProblem(true, junk, true);
    assertNotNull(problem);
    assertTrue(problem, problem.contains("not a valid path"));
    assertTrue(problem, problem.contains("Use RT"));
  }

  // ── refusals ──────────────────────────────────────────────────────────

  @Test
  public void existingLoraNeedsAnExistingTarFile() throws IOException {
    assertTrue(CmdDeNovo.loraWeightsProblem("").contains("needs a LoRA weights file"));
    final Path absent = tmp.getRoot().toPath().resolve("absent.tar");
    assertTrue(CmdDeNovo.loraWeightsProblem(absent.toString()).contains(absent.toString()));
    final Path pt = write(tmp.getRoot().toPath().resolve("lora_weights.pt"));
    assertTrue(CmdDeNovo.loraWeightsProblem(pt.toString()).contains("not a .tar file"));
    assertNull(CmdDeNovo.loraWeightsProblem(write(tmp.getRoot().toPath().resolve("lora_weights.tar")).toString()));

    final String problem = refusal(true, Source.LORA_WEIGHTS, false, "", null, absent.toString(), "");
    assertTrue(problem, problem.contains(absent.toString()));
  }

  @Test
  public void aLocalRunWithAGitLfsPointerForWeightsIsRefusedNamingIt() throws IOException {
    final Path file = FragNovoLocal.modelsDir(tools).resolve(MODEL).resolve("theta.bin");
    Files.writeString(file, "version https://git-lfs.github.com/spec/v1\noid sha256:00\nsize 1\n");
    final String problem = refusal(true, Source.BUILT_IN, false, "", null, "", "");
    assertTrue(problem, problem.contains(abs(file)));
    assertTrue(problem, problem.contains("gradlew fetchTools"));
  }

  @Test
  public void aLocalRunOfAModelWithoutItsManifestIsRefusedNamingIt() throws IOException {
    final Path manifest = FragNovoLocal.modelsDir(tools).resolve(MODEL).resolve("theta_manifest.json");
    Files.delete(manifest);
    final String problem = refusal(true, Source.BUILT_IN, false, "", null, "", "");
    assertTrue(problem, problem.contains(abs(manifest)));
    // the server runs its own models
    run(false, Source.BUILT_IN);
  }

  @Test
  public void aServerRunNeedsTheBinaryOnlyForTheStepsThatRunHere() throws IOException {
    Files.delete(FragNovoLocal.binPath(tools));
    run(false, Source.BUILT_IN);
    final String problem = refusal(false, Source.FINE_TUNE_AND_PREDICT, false, "", null, "", "");
    assertTrue(problem, problem.contains(FragNovoLocal.binPath(tools).toString()));
  }

  @Test
  public void aMinimumPeptideLengthAboveTheMaximumIsRefusedWhereTheRunPredicts() {
    assertNull(CmdDeNovo.lengthRangeProblem(true, 9, 9));
    assertNull(CmdDeNovo.lengthRangeProblem(true, 0, 0));
    assertNull(CmdDeNovo.lengthRangeProblem(false, 30, 7));
    final String message = CmdDeNovo.lengthRangeProblem(true, 30, 7);
    assertTrue(message, message.contains("MSFragger tab") && message.contains("30") && message.contains("7"));

    minLength = 30;
    maxLength = 7;
    for (boolean local : new boolean[] {true, false}) {
      for (Source source : Source.values()) {
        if (source.predicts) {
          // refused before the LoRA weights file is looked at
          final String problem = refusal(local, source, false, "", null, "", "");
          assertTrue(problem, problem.contains("the minimum, 30, is above the maximum, 7."));
          assertTrue(problem, problem.contains("on the MSFragger tab."));
        } else {
          run(local, source);
        }
      }
    }
  }

  @Test
  public void aServerRunNeedsACredential() {
    final CmdDeNovo cmd = new CmdDeNovo(true, wd);
    assertFalse(configure(cmd, false, "", Source.BUILT_IN, false, "", null, "", ""));
    assertTrue(errorsShown().get(0), errorsShown().get(0).contains("credential file"));
  }

  @Test
  public void ddaFilesThatShareARunNameAreRefusedInBothModesNamingBothFiles() {
    final InputLcmsFile x = lcms("X.mzML", "DDA");
    final InputLcmsFile calibrated = lcms("X_calibrated.mzML", "DDA");
    final InputLcmsFile elsewhere = new InputLcmsFile(
        tmp.getRoot().toPath().resolve("other").resolve("X.mzML"), "exp", null, "DDA");
    assertRunNameClash(x, calibrated,
        Collections.singletonList(new LcmsFileGroup("exp1", Arrays.asList(x, calibrated))));
    assertRunNameClash(x, elsewhere, Arrays.asList(new LcmsFileGroup("exp1", Collections.singletonList(x)),
        new LcmsFileGroup("exp2", Collections.singletonList(elsewhere))));

    // a DIA file is not de novo sequenced, so its run name is free
    final List<LcmsFileGroup> withDia = Collections.singletonList(
        new LcmsFileGroup("exp1", Arrays.asList(x, lcms("X_calibrated.mzML", "DIA"))));
    final CmdDeNovo cmd = new CmdDeNovo(true, wd);
    shown.list.clear();
    assertTrue(errorsShown().toString(),
        configure(cmd, withDia, true, credential.toString(), Source.BUILT_IN, false, "", null, "", ""));
    assertEquals(Collections.singletonList(localPredict(mzml("X.mzML"), "X", null, null)), commands(cmd));
  }

  @Test
  public void runNamesDropTheExtensionAndATrailingCalibrationSuffix() {
    assertEquals("X", CmdDeNovo.runName(Paths.get("X_uncalibrated.mzML")));
    assertEquals("X", CmdDeNovo.runName(Paths.get("X_calibrated.mzML")));
    assertEquals("run.v2", CmdDeNovo.runName(Paths.get("dir", "run.v2.mzML")));
    assertEquals("HeLa_calibrated_rep1", CmdDeNovo.runName(Paths.get("HeLa_calibrated_rep1.mzML")));
  }

  @Test
  public void theBundledClientIsTheOneForTheRustServer() {
    final VersionedTool bundled = FragpipeLocations.get().versioned(CmdDeNovo.JAR_FRAGNOVO_CLIENT);
    assertTrue(CmdDeNovo.JAR_FRAGNOVO_CLIENT + " is not in tools/", bundled != null);
    assertTrue(bundled.version, bundled.version.startsWith("2."));
  }

  // ── helpers ───────────────────────────────────────────────────────────

  private CmdDeNovo run(boolean local, Source source) {
    return run(local, source, false, "", null, "", "");
  }

  private CmdDeNovo run(boolean local, Source source, boolean useIrt, String calFile, Path msbooster,
      String lora, String fasta) {
    final CmdDeNovo cmd = new CmdDeNovo(true, wd);
    assertTrue(errorsShown().toString(),
        configure(cmd, local, credential.toString(), source, useIrt, calFile, msbooster, lora, fasta));
    return cmd;
  }

  /** The error a run that is refused shows. */
  private String refusal(boolean local, Source source, boolean useIrt, String calFile, Path msbooster,
      String lora, String fasta) {
    return refusal(groups(), local, source, useIrt, calFile, msbooster, lora, fasta);
  }

  private String refusal(List<LcmsFileGroup> groups, boolean local, Source source, boolean useIrt, String calFile,
      Path msbooster, String lora, String fasta) {
    shown.list.clear();
    assertFalse(configure(new CmdDeNovo(true, wd), groups, local, credential.toString(), source, useIrt, calFile,
        msbooster, lora, fasta));
    assertEquals(1, errorsShown().size());
    return errorsShown().get(0);
  }

  /** Every source in both modes refuses {@code groups}, naming both files and their run name, X. */
  private void assertRunNameClash(InputLcmsFile first, InputLcmsFile second, List<LcmsFileGroup> groups) {
    for (boolean local : new boolean[] {true, false}) {
      for (Source source : Source.values()) {
        final String problem = refusal(groups, local, source, false, "", null, "", "");
        assertTrue(problem, problem.contains("same run name, X:"));
        assertTrue(problem, problem.contains(abs(first.getPath())));
        assertTrue(problem, problem.contains(abs(second.getPath())));
      }
    }
  }

  private boolean configure(CmdDeNovo cmd, boolean local, String credentialPath, Source source, boolean useIrt,
      String calFile, Path msbooster, String lora, String fasta) {
    return configure(cmd, groups(), local, credentialPath, source, useIrt, calFile, msbooster, lora, fasta);
  }

  private boolean configure(CmdDeNovo cmd, List<LcmsFileGroup> groups, boolean local, String credentialPath,
      Source source, boolean useIrt, String calFile, Path msbooster, String lora, String fasta) {
    return cmd.configure(null, tools, local, msbooster, credentialPath, Collections.emptyList(), groups, source,
        50, 0, 1, useIrt, "C:103.009185", lora, calFile, model, 600, scoreThreshold, fasta, "rev_", merges, THREADS,
        20, MassTolUnits.PPM, minLength, maxLength, license);
  }

  /** Two groups with DDA files, of which one raw, and a DIA file in each of them and in a third group. */
  private List<LcmsFileGroup> groups() {
    return Arrays.asList(
        new LcmsFileGroup("exp1", Arrays.asList(lcms("A.mzML", "DDA"), lcms("B.raw", "DDA"), lcms("D.mzML", "DIA"))),
        new LcmsFileGroup("exp2", Arrays.asList(lcms("C.mzML", "DDA"))),
        new LcmsFileGroup("exp3", Arrays.asList(lcms("E.mzML", "DIA"))));
  }

  private InputLcmsFile lcms(String name, String dataType) {
    return new InputLcmsFile(mzml(name), "exp", null, dataType);
  }

  private Path mzml(String name) {
    return tmp.getRoot().toPath().resolve("data").resolve(name);
  }

  private List<String> selectTrainingRun() {
    return Arrays.asList(bin(), "select-training-run", "--mzml-list", list(),
        "--psm-list", abs(wd.resolve(CmdDeNovo.PSM_LIST_FILE)), "--out-dir", abs(out));
  }

  private List<String> localTrain(Path cal) {
    List<String> cmd = new ArrayList<>(Arrays.asList(bin(), "train", "--models", models(), "--config", config(),
        "--train-list", abs(out.resolve("train_mzml.txt")), "--psm", abs(out.resolve("train_psm.tsv")),
        "--out", abs(out)));
    if (cal != null) {
      cmd.addAll(Arrays.asList("--rt-calibration", abs(cal)));
    }
    cmd.addAll(Arrays.asList("--threads", String.valueOf(THREADS)));
    return cmd;
  }

  private List<String> localPredict(Path mzml, String run, Path lora, Path cal) {
    List<String> cmd = new ArrayList<>(Arrays.asList(bin(), "predict", "--models", models(), "--config", config(),
        "--input", abs(mzml), "--output", abs(out.resolve(run + ".denovo.tsv"))));
    if (lora != null) {
      cmd.addAll(Arrays.asList("--lora", abs(lora)));
    }
    if (cal != null) {
      cmd.addAll(Arrays.asList("--rt-calibration", abs(cal)));
    }
    cmd.addAll(Arrays.asList("--threads", String.valueOf(THREADS)));
    return cmd;
  }

  private List<String> remoteTrain() {
    return Arrays.asList("lora-fine-tune", "--url", "http://fragnovo:8080", "--api-key", "KEY",
        "--mzml-list", abs(out.resolve("train_mzml.txt")), "--psm", abs(out.resolve("train_psm.tsv")),
        "--config", config(), "--timeout", "86400", "--output-dir", abs(out));
  }

  private List<String> remote(String command, String mzmlList, Path lora) {
    return remote(command, mzmlList, lora, null);
  }

  private List<String> remote(String command, String mzmlList, Path lora, Path cal) {
    List<String> cmd = new ArrayList<>(Arrays.asList(command, "--url", "http://fragnovo:8080", "--api-key", "KEY",
        "--mzml-list", mzmlList));
    if (cal != null) {
      cmd.addAll(Arrays.asList("--cal", abs(cal)));
    }
    cmd.addAll(Arrays.asList("--config", config(), "--timeout", "600", "--output-dir", abs(out)));
    if (lora != null) {
      cmd.addAll(Arrays.asList("--lora-weights", abs(lora)));
    }
    return cmd;
  }

  /** What a client call passes after the main class. */
  private static List<String> clientArgs(List<String> cmd) {
    return cmd.subList(cmd.indexOf(CmdDeNovo.JAR_FRAGNOVO_MAIN_CLASS) + 1, cmd.size());
  }

  private static List<List<String>> commands(CmdDeNovo cmd) {
    return cmd.getBuilderDescriptor().pbis.stream().map(pbi -> pbi.pb.command()).collect(Collectors.toList());
  }

  private static List<String> names(CmdDeNovo cmd) {
    return cmd.getBuilderDescriptor().pbis.stream().map(pbi -> pbi.name).collect(Collectors.toList());
  }

  private String bin() {
    return abs(FragNovoLocal.binPath(tools));
  }

  private String models() {
    return abs(FragNovoLocal.modelsDir(tools));
  }

  private String config() {
    return abs(wd.resolve(CmdDeNovo.CONFIG_FILE));
  }

  private String list() {
    return abs(wd.resolve(CmdDeNovo.MZML_LIST_FILE));
  }

  private static String abs(Path p) {
    return p.toAbsolutePath().normalize().toString();
  }

  private static Path write(Path file) throws IOException {
    Files.createDirectories(file.getParent());
    return Files.write(file, new byte[] {1, 2, 3});
  }

  /** Stand-ins for the weights and the manifest of model {@code id}; its RT branch is part of the weights. */
  private void writeModel(String id) throws IOException {
    final Path dir = FragNovoLocal.modelsDir(tools).resolve(id);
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
