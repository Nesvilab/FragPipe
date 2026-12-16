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
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertThrows;
import static org.junit.Assert.assertTrue;

import ch.qos.logback.classic.Level;
import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;
import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.apache.parquet.conf.PlainParquetConfiguration;
import org.apache.parquet.example.data.Group;
import org.apache.parquet.example.data.simple.SimpleGroupFactory;
import org.apache.parquet.hadoop.ParquetFileWriter;
import org.apache.parquet.hadoop.ParquetWriter;
import org.apache.parquet.hadoop.example.ExampleParquetWriter;
import org.apache.parquet.io.LocalOutputFile;
import org.apache.parquet.schema.MessageType;
import org.apache.parquet.schema.MessageTypeParser;
import org.junit.Assume;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.fragpipe.tools.fragger.MsfraggerParams;
import org.nesvilab.fragpipe.tools.fragspeclib.LibraryToTsv;
import org.nesvilab.fragpipe.tools.fragspeclib.TrainingFilter;
import org.nesvilab.fragpipe.tools.transferlearning.PredSpecLibPanel;
import org.nesvilab.utils.FileCopy;
import org.nesvilab.utils.OsUtils;
import org.nesvilab.utils.SwingUtils;
import org.slf4j.LoggerFactory;

/**
 * Whether a run refuses to train on a Parquet library on a prediction server, in each edition the
 * message a local run stops with on an OS that FragCast does not support, the refusal of a run on a
 * prediction server that is given no credential file, and the format the predicted library is
 * written in: all decided before either command line is built, so pinned down without starting a
 * process. And the backend the Config tab's checkbox selects, whatever the credential file, with the
 * library metadata each predictor is handed, the digestion rule and the FASTA for the library footer
 * FragDIA reads, which the trainers are not, the license file only a local run hands FragCast, and
 * when a resumed run predicts again on this computer; those commands are built from the installed
 * tools, as fetchTools puts them in place, and not run. And where the predicted library goes when
 * "Save library as" names it, with the paths refused.
 */
public class CmdTransferLearningTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  /** FragPipe's jar, which only goes into the command lines of the delete steps. */
  private static final Path JAR = Path.of("fragpipe.jar");
  private static final String NO_CREDENTIAL = "<b>Use an AlphaPeptDeep prediction server</b> is checked in the "
      + "<b>Config</b> tab, but no credential file is given. Give one, or uncheck the box to run FragCast on this "
      + "computer.";
  private static final String NO_CREDENTIAL_HEADLESS = NO_CREDENTIAL + "\nIn a headless run, set it in the workflow "
      + "file instead: fragpipe-config.prediction-server-credential=<credential file>, or "
      + "fragpipe-config.use-prediction-server=false";

  @Test
  public void theServerBackendRefusesToTrainOnAParquetLibrary() {
    // the server trainer converts its input from TSV to Parquet, so one that already is fails late
    assertTrue(CmdTransferLearning.refusesParquetLibrary(false, true, "C:\\data\\library.parquet"));
    assertTrue(CmdTransferLearning.refusesParquetLibrary(false, true, "/data/LIBRARY.PARQUET "));
  }

  @Test
  public void fragCastTrainsOnAParquetLibrary() {
    assertFalse(CmdTransferLearning.refusesParquetLibrary(true, true, "/data/library.parquet"));
  }

  @Test
  public void theServerBackendTrainsOnATsvLibrary() {
    assertFalse(CmdTransferLearning.refusesParquetLibrary(false, true, "/data/library.tsv"));
    assertFalse(CmdTransferLearning.refusesParquetLibrary(false, true, "/data/parquet/library.tsv"));
    assertFalse(CmdTransferLearning.refusesParquetLibrary(false, true, ""));
    assertFalse(CmdTransferLearning.refusesParquetLibrary(false, true, null));
  }

  @Test
  public void aRunWithNoTrainingStepIgnoresTheLibrary() {
    assertFalse(CmdTransferLearning.refusesParquetLibrary(false, false, "/data/library.parquet"));
  }

  /** Training fine-tunes on the run's own empirical spectral library only with no library named. */
  @Test
  public void trainingReadsTheEmpLibOnlyWithNoLibraryNamed() {
    assertTrue(CmdTransferLearning.trainsOnEmpLib(true, ""));
    assertTrue(CmdTransferLearning.trainsOnEmpLib(true, null));
    assertFalse(CmdTransferLearning.trainsOnEmpLib(true, "/data/library.tsv"));
    assertFalse(CmdTransferLearning.trainsOnEmpLib(false, ""));
  }

  /**
   * With no library named, training is handed the EmpLib in the format of its backend:
   * library.parquet for FragCast on this computer, and for a prediction server, whose trainer
   * converts a TSV library itself, the TSV FragPipe writes from library.parquet just before
   * training, transfer_learning_library.tsv, never the library.tsv DIA-NN reads.
   */
  @Test
  public void trainingFallsBackToTheEmpLibInTheFormatOfItsBackend() throws Exception {
    for (boolean isLocal : new boolean[]{true, false}) {
      final Path wd = tmp.newFolder().toPath();
      // the library.tsv an earlier run left does not count
      Files.writeString(wd.resolve("library.tsv"), "");
      final Path expected = wd.resolve(isLocal ? "library.parquet" : "transfer_learning_library.tsv")
          .toAbsolutePath().normalize();
      assertEquals(isLocal ? "local" : "server", List.of(expected.toString()), trainingLibraries(wd, isLocal));
    }
  }

  /**
   * A prediction server training on the EmpLib is given the TSV that FragPipe writes from
   * library.parquet just before the trainer starts, without the decoys, by the run's decoy tag, the
   * in-source fragments, and the precursors whose sites are not all localized at or above the
   * Transfer Learning panel's threshold. At 0, only the decoys and the in-source fragments are left
   * out, which LibraryToTsv does without being told.
   */
  @Test
  public void aServerTrainsOnATsvWrittenFromTheParquetWithTheFilter() throws Exception {
    final Path wd = tmp.newFolder().toPath();
    final Path parquet = wd.resolve("library.parquet").toAbsolutePath().normalize();
    final Path tsv = wd.resolve("transfer_learning_library.tsv").toAbsolutePath().normalize();
    final List<List<String>> commands = commands(trainingRun(wd, false, "", TrainingFilter.DEFAULT));
    assertEquals(2, commands.size());
    final List<String> toTsv = commands.get(0);
    assertTrue(toTsv.toString(), toTsv.contains(LibraryToTsv.class.getCanonicalName()));
    assertEquals(List.of(parquet.toString(), tsv.toString(), "--decoy-prefix", "rev_", "--min-site-prob", "0.9"),
        toTsv.subList(toTsv.indexOf(LibraryToTsv.class.getCanonicalName()) + 1, toTsv.size()));
    assertEquals(tsv.toString(), valueOf("--library", commands.get(1)));
    // a server is told nothing in the parameter file
    final List<String> params = Files.readAllLines(wd.resolve("transfer_learning_params.txt"));
    assertEquals(List.of(), linesOf("FragCastMinSiteProb", params));
    assertEquals(List.of(), linesOf("decoyPrefix", params));

    final Path atZero = tmp.newFolder().toPath();
    final List<String> toTsvAtZero = commands(trainingRun(atZero, false, "", new TrainingFilter(0))).get(0);
    assertEquals(List.of(CmdFragSpecLib.libraryParquet(atZero).toString(),
        atZero.resolve("transfer_learning_library.tsv").toAbsolutePath().normalize().toString(), "--decoy-prefix", "rev_"),
        toTsvAtZero.subList(toTsvAtZero.indexOf(LibraryToTsv.class.getCanonicalName()) + 1, toTsvAtZero.size()));
  }

  /**
   * FragCast on this computer trains on library.parquet itself, and is told the site probability
   * through MSBooster's parameter file; it leaves the in-source fragments out without being told,
   * so no key carries them. Before it, FragPipe counts what it would train on, by the same rule a
   * server's TSV is written with, decoys included, and writes nothing, so that a filter that leaves
   * too few precursors stops the run before FragCast starts.
   */
  @Test
  public void fragCastIsToldTheSiteProbabilityWhenItTrainsOnTheEmpLib() throws Exception {
    final Path wd = tmp.newFolder().toPath();
    final List<ProcessBuilderInfo> pbis = trainingRun(wd, true, "", TrainingFilter.DEFAULT)
        .getBuilderDescriptor().pbis;
    final List<List<String>> commands = pbis.stream().map(pbi -> pbi.pb.command()).collect(Collectors.toList());
    assertEquals("the check, then FragCast, which reads the Parquet itself", 2, commands.size());
    final List<String> check = commands.get(0);
    assertTrue(check.toString(), check.contains(LibraryToTsv.class.getCanonicalName()));
    assertEquals(List.of(CmdFragSpecLib.libraryParquet(wd).toString(), "--check", "--decoy-prefix", "rev_",
        "--min-site-prob", "0.9"),
        check.subList(check.indexOf(LibraryToTsv.class.getCanonicalName()) + 1, check.size()));
    assertEquals("Transfer Learning check library.parquet", pbis.get(0).name);
    assertFalse("too few precursors stop the run", pbis.get(0).ignoreNonZeroExit);
    assertEquals(CmdFragSpecLib.libraryParquet(wd).toString(), valueOf("--library", commands.get(1)));
    assertEquals(CmdTransferLearning.STEP_TRAINING, pbis.get(1).name);
    final List<String> params = Files.readAllLines(wd.resolve("transfer_learning_params.txt"));
    assertEquals(List.of("FragCastMinSiteProb = 0.9"), linesOf("FragCastMinSiteProb", params));
    assertEquals(List.of(), linesOf("FragCastExcludeInSourceFragments", params));

    final Path atZero = tmp.newFolder().toPath();
    trainingRun(atZero, true, "", new TrainingFilter(0));
    assertEquals(List.of("FragCastMinSiteProb = 0.0"),
        linesOf("FragCastMinSiteProb", Files.readAllLines(atZero.resolve("transfer_learning_params.txt"))));

    assertEquals(List.of(), CmdTransferLearning.trainingFilterParams(true, false, TrainingFilter.DEFAULT));
    assertEquals(List.of(), CmdTransferLearning.trainingFilterParams(false, true, TrainingFilter.DEFAULT));
  }

  /**
   * A run that trains with no filter given, as a run configured without the Transfer Learning panel,
   * takes the panel's default, 0.9.
   */
  @Test
  public void noFilterIsTheDefault() throws Exception {
    final Path wd = tmp.newFolder().toPath();
    trainingRun(wd, true, "", null);
    assertEquals(List.of("FragCastMinSiteProb = 0.9"),
        linesOf("FragCastMinSiteProb", Files.readAllLines(wd.resolve("transfer_learning_params.txt"))));
  }

  /**
   * A library named on the Transfer Learning panel: FragCast on this computer is told the site
   * probability, as for the EmpLib, and leaves the in-source fragments of a library.parquet out
   * itself, but nothing is counted before it, and nothing is written from this run's library.parquet.
   * A server is given the file named, decoys and all, as transfer_learning_library.tsv, a copy
   * FragPipe writes just before training with the 'n' and 'c' terminal markers written as '_' and
   * each mass's '+' dropped, which the server does not read in a library such as FragSpecLib's
   * library.tsv ({@link LibraryToTsv#copyForTraining}).
   */
  @Test
  public void aLibraryNamedOnThePanelIsFilteredByFragCastAndGoesToAServerAsItIs() throws Exception {
    final TrainingFilter filter = new TrainingFilter(0.5);
    final Path local = tmp.newFolder().toPath();
    final List<List<String>> localCommands = commands(trainingRun(local, true, "/data/my.parquet", filter));
    assertEquals(1, localCommands.size());
    assertEquals("/data/my.parquet", valueOf("--library", localCommands.get(0)));
    final List<String> params = Files.readAllLines(local.resolve("transfer_learning_params.txt"));
    assertEquals(List.of("FragCastMinSiteProb = 0.5"), linesOf("FragCastMinSiteProb", params));

    final Path server = tmp.newFolder().toPath();
    final Path copy = server.resolve("transfer_learning_library.tsv").toAbsolutePath().normalize();
    final List<ProcessBuilderInfo> serverPbis = trainingRun(server, false, "/data/my.tsv", filter)
        .getBuilderDescriptor().pbis;
    assertEquals(2, serverPbis.size());
    final List<String> toTsv = serverPbis.get(0).pb.command();
    assertEquals(List.of("/data/my.tsv", copy.toString(), LibraryToTsv.FLAG_FROM_TSV),
        toTsv.subList(toTsv.indexOf(LibraryToTsv.class.getCanonicalName()) + 1, toTsv.size()));
    assertEquals("Transfer Learning write transfer_learning_library.tsv", serverPbis.get(0).name);
    assertFalse(serverPbis.get(0).ignoreNonZeroExit);
    assertEquals(copy.toString(), valueOf("--library", serverPbis.get(1).pb.command()));
    assertEquals(CmdTransferLearning.STEP_TRAINING, serverPbis.get(1).name);
    assertEquals(List.of(), linesOf("FragCastMinSiteProb",
        Files.readAllLines(server.resolve("transfer_learning_params.txt"))));
  }

  /**
   * FragCast on this computer leaves out the decoys of whatever library it fine-tunes on, by the
   * run's decoy tag, which MSBooster is told in the parameter file it hands every fine-tune: for
   * this run's empirical library and for a library named on the panel alike. A server, and a run
   * that does not train, are not told it there.
   */
  @Test
  public void fragCastIsToldTheDecoyTagWheneverItTrains() throws Exception {
    for (String libraryPath : List.of("", "/data/my.parquet")) {
      final Path wd = tmp.newFolder().toPath();
      trainingRun(wd, true, libraryPath, TrainingFilter.DEFAULT, "DECOY_");
      assertEquals("\"" + libraryPath + "\"", List.of("decoyPrefix = DECOY_"),
          linesOf("decoyPrefix", Files.readAllLines(wd.resolve("transfer_learning_params.txt"))));
    }
    assertEquals(List.of("decoyPrefix = rev_"), CmdTransferLearning.decoyPrefixParams(true, true, "rev_"));
    assertEquals(List.of(), CmdTransferLearning.decoyPrefixParams(false, true, "rev_"));
    assertEquals(List.of(), CmdTransferLearning.decoyPrefixParams(true, false, "rev_"));
    final List<String> prediction = paramsWithCmdOpts(true, false, false, true, "", "");
    assertEquals(List.of(), linesOf("decoyPrefix", prediction));
  }

  /**
   * The model an earlier run's training left in the work directory is deleted just before the
   * trainer runs, on either backend, so that prediction never reads it in place of this run's, as
   * when FragCast skips every fine-tune and writes none. A failed delete stops the run. It is listed
   * when the run is configured, so nothing is deleted then, or in a dry run, which runs no step; and
   * it is a task of the Transfer Learning step, so a resumed run that skips the step skips it too.
   * Without an earlier model there is nothing to delete, and a run that predicts without training
   * deletes nothing: the model it predicts with may be that one.
   */
  @Test
  public void anEarlierModelIsDeletedJustBeforeTraining() throws Exception {
    for (boolean isLocal : List.of(true, false)) {
      for (String libraryPath : List.of("", "/data/my.tsv")) {
        final String label = (isLocal ? "local" : "server") + ", library \"" + libraryPath + "\"";
        final Path wd = tmp.newFolder().toPath();
        final Path model = wd.resolve("fragpipe-transfer-learning-model.zip");
        Files.writeString(model, "an earlier run's model");

        final List<ProcessBuilderInfo> pbis = trainingRun(wd, isLocal, libraryPath, TrainingFilter.DEFAULT)
            .getBuilderDescriptor().pbis;
        assertTrue(label, Files.exists(model));
        final ProcessBuilderInfo trainer = pbis.get(pbis.size() - 1);
        assertEquals(label, CmdTransferLearning.STEP_TRAINING, trainer.name);
        final ProcessBuilderInfo delete = pbis.get(pbis.size() - 2);
        assertEquals(label, "Transfer Learning training delete earlier model", delete.name);
        assertFalse(label, delete.ignoreNonZeroExit);
        final List<String> command = delete.pb.command();
        assertEquals(label, model.toAbsolutePath().normalize().toString(), command.get(command.size() - 1));
        assertEquals(label, 1, pbis.stream().filter(pbi -> pbi.name.endsWith(" delete earlier model")).count());

        final Path noModel = tmp.newFolder().toPath();
        assertEquals(label, 0, trainingRun(noModel, isLocal, libraryPath, TrainingFilter.DEFAULT).getBuilderDescriptor()
            .pbis.stream().filter(pbi -> pbi.name.endsWith(" delete earlier model")).count());
      }

      // prediction alone, with the model an earlier run's training left
      final String label = (isLocal ? "local" : "server") + ", prediction alone";
      final Path wd = tmp.newFolder().toPath();
      final Path model = wd.resolve("fragpipe-transfer-learning-model.zip");
      Files.writeString(model, "an earlier run's model");
      final List<ProcessBuilderInfo> pbis = predictionRun(wd, isLocal, model.toString()).getBuilderDescriptor().pbis;
      assertEquals(label, 0, pbis.stream().filter(pbi -> pbi.name.endsWith(" delete earlier model")).count());
      final ProcessBuilderInfo predictor = pbis.get(pbis.size() - 1);
      assertEquals(label, CmdTransferLearning.STEP_PREDICTION, predictor.name);
      assertEquals(label, model.toString(), valueOf("--model", predictor.pb.command()));
      assertTrue(label, Files.exists(model));
    }
  }

  /** A run that predicts and does not train, on this backend, with this model. */
  private CmdTransferLearning predictionRun(Path wd, boolean isLocal, String modelPath) throws Exception {
    final boolean wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    try {
      String credentialPath = "";
      if (!isLocal) {
        final Path credential = tmp.newFile().toPath();
        Files.writeString(credential, "http://server:8080\nKEY\n");
        credentialPath = credential.toString();
      }
      final CmdTransferLearning cmd = new CmdTransferLearning(true, wd);
      assertTrue(cmd.configure(null, false, 8, 1, Collections.emptyMap(), isLocal, credentialPath, List.of(),
          false, true, true, "", TrainingFilter.DEFAULT, "", modelPath, "tsv", "", List.of(), false, PredSpecLibPanel.PEPTIDES_FROM_FASTA,
          2, 3, 300, 1800, "QE", 30, "", false, "", "", "db.fasta", "rev_", LibraryMeta.of(trypsin(), "db.fasta"), false, JAR, null));
      return cmd;
    } finally {
      Fragpipe.headless = wasHeadless;
    }
  }

  /** A run that trains and does not predict, on this backend, with this library named and this filter. */
  private CmdTransferLearning trainingRun(Path wd, boolean isLocal, String libraryPath, TrainingFilter filter)
      throws Exception {
    return trainingRun(wd, isLocal, libraryPath, filter, "rev_");
  }

  /** {@link #trainingRun(Path, boolean, String, TrainingFilter)} with this decoy tag. */
  private CmdTransferLearning trainingRun(Path wd, boolean isLocal, String libraryPath, TrainingFilter filter,
      String decoyTag) throws Exception {
    final CmdTransferLearning cmd = new CmdTransferLearning(true, wd);
    assertTrue(configureTraining(cmd, isLocal, libraryPath, filter, decoyTag, ""));
    return cmd;
  }

  /**
   * Configures {@code cmd} to train and not predict, on this backend, with this library named, this filter and this
   * decoy tag, "Save model as" naming {@code modelOutputPath}: whether the run may start.
   */
  private boolean configureTraining(CmdTransferLearning cmd, boolean isLocal, String libraryPath,
      TrainingFilter filter, String decoyTag, String modelOutputPath) throws Exception {
    final boolean wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    try {
      String credentialPath = "";
      if (!isLocal) {
        final Path credential = tmp.newFile().toPath();
        Files.writeString(credential, "http://server:8080\nKEY\n");
        credentialPath = credential.toString();
      }
      return cmd.configure(null, false, 8, 1, Collections.emptyMap(), isLocal, credentialPath, List.of(),
          true, false, true, libraryPath, filter, modelOutputPath, "", "tsv", "", List.of(), false, PredSpecLibPanel.PEPTIDES_FROM_FASTA,
          2, 3, 300, 1800, "QE", 30, "", false, "", "", "db.fasta", decoyTag, LibraryMeta.of(trypsin(), "db.fasta"), false, JAR, null);
    } finally {
      Fragpipe.headless = wasHeadless;
    }
  }

  /** The steps of a run that trains and does not predict, on this backend, "Save model as" naming this path. */
  private List<ProcessBuilderInfo> savingModel(Path wd, boolean isLocal, String modelOutputPath) throws Exception {
    final CmdTransferLearning cmd = new CmdTransferLearning(true, wd);
    assertTrue(modelOutputPath, configureTraining(cmd, isLocal, "", TrainingFilter.DEFAULT, "rev_", modelOutputPath));
    return cmd.getBuilderDescriptor().pbis;
  }

  private static long count(List<ProcessBuilderInfo> pbis, String name) {
    return pbis.stream().filter(pbi -> name.equals(pbi.name)).count();
  }

  private static String last(List<String> command) {
    return command.get(command.size() - 1);
  }

  /**
   * With "Save model as" naming a path, the trainer still writes the model into the work directory, which prediction
   * reads, and a step after it copies the model there as {@code <name>.zip}, making its folder and replacing a file
   * there, and copying nothing when the trainer wrote no model; a failed copy stops the run. An earlier model at the
   * path is deleted just before the trainer runs, as the work directory's is, but nothing is deleted or made when the
   * run is configured. On either backend.
   */
  @Test
  public void aSavedModelIsCopiedAfterTraining() throws Exception {
    for (boolean isLocal : List.of(true, false)) {
      final String label = isLocal ? "local" : "server";
      final Path wd = tmp.newFolder().toPath();
      final Path folder = tmp.getRoot().toPath().resolve("models-" + label).resolve("new");
      final Path saved = folder.resolve("hela.zip").toAbsolutePath().normalize();

      List<ProcessBuilderInfo> pbis = savingModel(wd, isLocal, folder.resolve("hela").toString());
      assertEquals(label, 0, count(pbis, CmdTransferLearning.STEP_DELETE_EARLIER_SAVED_MODEL));
      final ProcessBuilderInfo copy = pbis.get(pbis.size() - 1);
      assertEquals(label, CmdTransferLearning.STEP_SAVE_MODEL, copy.name);
      assertFalse(label, copy.ignoreNonZeroExit);
      assertEquals(label, CmdTransferLearning.STEP_TRAINING, pbis.get(pbis.size() - 2).name);
      final List<String> command = copy.pb.command();
      assertEquals(label, List.of(FileCopy.class.getCanonicalName(), FileCopy.NO_ERR, FileCopy.MAKE_DIRS,
              CmdTransferLearning.trainedModel(wd).toString(), saved.toString()),
          command.subList(command.size() - 5, command.size()));
      assertFalse(label + ": nothing is made when the run is configured", Files.exists(folder));

      Files.createDirectories(folder);
      Files.writeString(saved, "an earlier run's model");
      pbis = savingModel(wd, isLocal, folder.resolve("hela.ZIP").toString());
      final ProcessBuilderInfo delete = pbis.get(pbis.size() - 3);
      assertEquals(label, CmdTransferLearning.STEP_DELETE_EARLIER_SAVED_MODEL, delete.name);
      assertFalse(label, delete.ignoreNonZeroExit);
      assertEquals(label, saved.toString(), last(delete.pb.command()));
      assertEquals(label, CmdTransferLearning.STEP_TRAINING, pbis.get(pbis.size() - 2).name);
      assertEquals(label, CmdTransferLearning.STEP_SAVE_MODEL, pbis.get(pbis.size() - 1).name);
      assertTrue(label, Files.exists(saved));
    }
  }

  /** Blank, or naming the work directory's own model, "Save model as" adds no step: the trainer is the last. */
  @Test
  public void noModelIsSavedWithTheBoxBlankOrNamingTheWorkDirectorysModel() throws Exception {
    final Path wd = tmp.newFolder().toPath();
    for (String none : List.of("", "  ", CmdTransferLearning.trainedModel(wd).toString(),
        wd.resolve(CmdTransferLearning.MODEL_BASENAME).toString())) {
      final List<ProcessBuilderInfo> pbis = savingModel(wd, true, none);
      assertEquals(none, CmdTransferLearning.STEP_TRAINING, pbis.get(pbis.size() - 1).name);
      assertEquals(none, 0, count(pbis, CmdTransferLearning.STEP_SAVE_MODEL));
      assertEquals(none, 0, count(pbis, CmdTransferLearning.STEP_DELETE_EARLIER_SAVED_MODEL));
    }
  }

  /** The model is saved as {@code <name>.zip}, the box's extension dropped only when it is .zip, in any case. */
  @Test
  public void theSavedModelIsAZip() {
    final Path wd = Path.of("wd").toAbsolutePath();
    final Path dir = Path.of("models").toAbsolutePath();
    assertNull(CmdTransferLearning.savedModel(wd, null));
    assertNull(CmdTransferLearning.savedModel(wd, " "));
    assertEquals(dir.resolve("hela.zip"), CmdTransferLearning.savedModel(wd, " " + dir.resolve("hela") + " "));
    assertEquals(dir.resolve("hela.zip"), CmdTransferLearning.savedModel(wd, dir.resolve("hela.zip").toString()));
    assertEquals(dir.resolve("hela.zip"), CmdTransferLearning.savedModel(wd, dir.resolve("hela.ZIP").toString()));
    assertEquals(dir.resolve("hela.onnx.zip"), CmdTransferLearning.savedModel(wd, dir.resolve("hela.onnx").toString()));
    assertNull(CmdTransferLearning.savedModel(wd, wd.resolve("fragpipe-transfer-learning-model.zip").toString()));
  }

  /**
   * "Save model as" is refused when the model cannot be copied there: no full path, a name of dots alone or none, a
   * {@code <name>.zip} that is a folder, and on Windows a folder whose name ends in a dot. A folder not made yet and
   * a file already there are fine. A training run stops on a refused path; a run that does not train ignores it.
   */
  @Test
  public void aModelPathThatCannotBeCopiedToIsRefused() throws Exception {
    final Path wd = tmp.newFolder().toPath();
    final Path dir = tmp.newFolder("models").toPath();
    final String which = "<b>Save model as (optional)</b> of <b>Transfer Learning</b> in the <b>Library Builder</b> tab";
    assertNull(CmdTransferLearning.modelOutputPathRefusal(wd, ""));
    assertNull(CmdTransferLearning.modelOutputPathRefusal(wd, dir.resolve("hela").toString()));
    assertNull(CmdTransferLearning.modelOutputPathRefusal(wd, dir.resolve("new").resolve("hela.zip").toString()));
    Files.writeString(dir.resolve("old.zip"), "an earlier model");
    assertNull(CmdTransferLearning.modelOutputPathRefusal(wd, dir.resolve("old").toString()));

    final String relative = Path.of("models", "hela.zip").toString();
    assertEquals(which + " is not a full path:\n" + relative + "\nPlease give the path from the drive or the root "
        + "folder, such as one Browse picks.", CmdTransferLearning.modelOutputPathRefusal(wd, relative));
    for (String noName : List.of(dir.resolve(".zip").toString(), dir.resolve("..zip").toString(),
        dir + File.separator + ".", dir.getRoot().toString())) {
      assertEquals(noName, which + " names no file:\n" + noName + "\nPlease give the name of the model file.",
          CmdTransferLearning.modelOutputPathRefusal(wd, noName));
    }
    Files.createDirectories(dir.resolve("folder.zip"));
    assertEquals(which + " names the model " + dir.resolve("folder.zip") + ", which is a folder.\nPlease give the "
        + "model another name.", CmdTransferLearning.modelOutputPathRefusal(wd, dir.resolve("folder").toString()));
    if (OsUtils.isWindows()) {
      final String dot = dir.resolve("dot.").resolve("hela").toString();
      assertEquals(which + " names the model " + dot + ".\nA folder name cannot end in a space or a dot, which "
          + "Windows drops, but \"dot.\" does.\nPlease give the folder's name without it.",
          CmdTransferLearning.modelOutputPathRefusal(wd, dot));
    }

    assertFalse(configureTraining(new CmdTransferLearning(true, wd), true, "", TrainingFilter.DEFAULT, "rev_",
        relative));
    final Path model = wd.resolve("fragpipe-transfer-learning-model.zip");
    Files.writeString(model, "an earlier run's model");
    final boolean wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    try {
      assertTrue("no training, no check", new CmdTransferLearning(true, wd).configure(null, false, 8, 1,
          Collections.emptyMap(), true, "", List.of(), false, true, true, "", TrainingFilter.DEFAULT, relative,
          model.toString(), "tsv", "", List.of(), false, PredSpecLibPanel.PEPTIDES_FROM_FASTA, 2, 3, 300, 1800, "QE",
          30, "", false, "", "", "db.fasta", "rev_", LibraryMeta.of(trypsin(), "db.fasta"), false, JAR, null));
    } finally {
      Fragpipe.headless = wasHeadless;
    }
  }

  private static List<List<String>> commands(CmdTransferLearning cmd) {
    return cmd.getBuilderDescriptor().pbis.stream().map(pbi -> pbi.pb.command()).collect(Collectors.toList());
  }

  /**
   * The libraries the training commands of a run with no library named are handed, or null if the
   * run refuses to start.
   */
  private List<String> trainingLibraries(Path wd, boolean isLocal) throws Exception {
    final boolean wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    try {
      String credentialPath = "";
      if (!isLocal) {
        final Path credential = tmp.newFile().toPath();
        Files.writeString(credential, "http://server:8080\nKEY\n");
        credentialPath = credential.toString();
      }
      final CmdTransferLearning cmd = new CmdTransferLearning(true, wd);
      if (!cmd.configure(null, false, 8, 1, Collections.emptyMap(), isLocal, credentialPath, List.of(),
          true, false, true, "", TrainingFilter.DEFAULT, "", "", "tsv", "", List.of(), false, PredSpecLibPanel.PEPTIDES_FROM_FASTA,
          2, 3, 300, 1800, "QE", 30, "", false, "", "", "db.fasta", "rev_", LibraryMeta.of(trypsin(), "db.fasta"), false, JAR, null)) {
        return null;
      }
      return cmd.getBuilderDescriptor().pbis.stream()
          .map(pbi -> pbi.pb.command())
          .filter(c -> c.contains("--library"))
          .map(c -> c.get(c.indexOf("--library") + 1))
          .collect(Collectors.toList());
    } finally {
      Fragpipe.headless = wasHeadless;
    }
  }

  @Test
  public void fragpipePointsAnUnsupportedOsAtThePredictionServer() {
    assertEquals("FragCast is only supported on Windows and Linux.\nPlease check <b>Use an AlphaPeptDeep prediction "
            + "server</b> in the <b>Config</b> tab and give a credential file to use a prediction server instead.",
        CmdTransferLearning.unsupportedOsMessage(Edition.FRAGPIPE));
  }

  /**
   * The refusal of a run on a prediction server that is given no credential file. A headless run has no
   * checkbox to uncheck, and is told the two settings of its workflow file instead.
   */
  @Test
  public void theRefusalForNoCredentialFileNamesTheCheckboxAndBothWaysOut() {
    assertEquals(NO_CREDENTIAL, CmdTransferLearning.noCredentialMessage(false));
    assertEquals(NO_CREDENTIAL_HEADLESS, CmdTransferLearning.noCredentialMessage(true));
  }

  /**
   * The Config tab's checkbox selects the server, and only the credential file says where it is. A run on the
   * server with none is refused, before any check of its own, and not sent to FragCast, which would fine-tune and
   * predict with another model than the one asked for. Read where a headless run shows it: in the log.
   */
  @Test
  public void aServerRunWithoutACredentialFileIsRefused() throws Exception {
    final ListAppender<ILoggingEvent> shown = new ListAppender<>();
    final Logger swingUtilsLog = (Logger) LoggerFactory.getLogger(SwingUtils.class);
    final boolean wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    shown.start();
    swingUtilsLog.addAppender(shown);
    try {
      for (String blank : new String[]{"", "  ", null}) {
        shown.list.clear();
        final CmdTransferLearning cmd = new CmdTransferLearning(true, tmp.newFolder().toPath());
        assertFalse("\"" + blank + "\"", cmd.configure(null, false, 8, 1, Collections.emptyMap(), false, blank,
            List.of(), true, true, true, "", TrainingFilter.DEFAULT, "", "", "tsv", "", List.of(), false, PredSpecLibPanel.PEPTIDES_FROM_FASTA,
            2, 3, 300, 1800, "QE", 30, "", false, "", "", "db.fasta", "rev_", LibraryMeta.of(trypsin(), "db.fasta"), false, JAR, null));
        assertEquals("\"" + blank + "\"", List.of(SwingUtils.stripHtml(NO_CREDENTIAL_HEADLESS)),
            shown.list.stream().filter(e -> e.getLevel() == Level.ERROR).map(ILoggingEvent::getFormattedMessage)
                .collect(Collectors.toList()));
        assertThrows("\"" + blank + "\"", IllegalStateException.class, cmd::getBuilderDescriptor);
      }
    } finally {
      swingUtilsLog.detachAppender(shown);
      Fragpipe.headless = wasHeadless;
    }
  }

  /**
   * The checkbox decides the backend and the credential file does not: unchecked, a run is FragCast's whatever
   * credential file the Config tab keeps under it, which is not even read; checked, it is the server the file names.
   */
  @Test
  public void theBackendIsTheOneAskedForWhateverTheCredentialFile() throws Exception {
    final boolean wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    try {
      final Path credential = tmp.newFile("server.key").toPath();
      Files.writeString(credential, "http://server:8080\nKEY\n");
      final String noSuchFile = tmp.getRoot().toPath().resolve("no-such.key").toString();
      for (String kept : List.of(credential.toString(), noSuchFile, "")) {
        final List<List<String>> local = configuredCommands(true, kept);
        for (List<String> command : local) {
          assertFalse(kept + ": " + command, command.contains("--url"));
          assertFalse(kept + ": " + command, command.contains("--api-key"));
        }
        assertTrue(kept + ": " + local.get(0), local.get(0).contains("transferlearn.FragCastLocalWorkflow"));
        assertTrue(kept + ": " + local.get(1), local.get(1).contains("transferlearn.FragCastPredictor"));
      }

      final List<List<String>> server = configuredCommands(false, credential.toString());
      assertTrue(server.get(0).toString(), server.get(0).contains("transferlearn.Trainer"));
      assertTrue(server.get(1).toString(), server.get(1).contains("transferlearn.Predictor"));
      for (List<String> command : server) {
        assertEquals(command.toString(), "http://server:8080", valueOf("--url", command));
        assertEquals(command.toString(), "KEY", valueOf("--api-key", command));
      }
    } finally {
      Fragpipe.headless = wasHeadless;
    }
  }

  /** The training and prediction commands of a run on the backend asked for, given this credential file. */
  private List<List<String>> configuredCommands(boolean isLocal, String credentialPath) throws Exception {
    final CmdTransferLearning cmd = new CmdTransferLearning(true, tmp.newFolder().toPath());
    assertTrue((isLocal ? "local, " : "server, ") + credentialPath, cmd.configure(null, false, 8, 1,
        Collections.emptyMap(), isLocal, credentialPath, List.of(), true, true, true, "", TrainingFilter.DEFAULT, "", "", "parquet", "", List.of(), true,
        PredSpecLibPanel.PEPTIDES_FROM_FASTA, 2, 3, 300, 1800, "QE", 30, "", false, "", "", "db.fasta", "rev_",
        LibraryMeta.of(trypsin(), "db.fasta"), false, JAR, null));
    final List<List<String>> commands = withoutTrainingLibrary(commands(cmd), isLocal);
    assertEquals(commands.toString(), 2, commands.size());
    return commands;
  }

  /**
   * {@code commands} without the step that reads library.parquet before training on it, which comes
   * first in a run that trains on the EmpLib: a server's training library written from it
   * ({@link #aServerTrainsOnATsvWrittenFromTheParquetWithTheFilter}), or the count of what FragCast
   * would train on in it ({@link #fragCastIsToldTheFilterWhenItTrainsOnTheEmpLib}).
   */
  private static List<List<String>> withoutTrainingLibrary(List<List<String>> commands, boolean isLocal) {
    final String toTsv = LibraryToTsv.class.getCanonicalName();
    assertEquals(commands.toString(), 1, commands.stream().filter(c -> c.contains(toTsv)).count());
    assertTrue(commands.toString(), commands.get(0).contains(toTsv));
    assertEquals(commands.toString(), isLocal, commands.get(0).contains(LibraryToTsv.FLAG_CHECK));
    return commands.stream().filter(c -> !c.contains(toTsv)).collect(Collectors.toList());
  }

  /** FragDIA takes the digestion rule from a Parquet library's footer; a TSV library has none. */
  @Test
  public void fragDiaIsAlwaysPredictedAParquetLibrary() {
    for (boolean isLocal : List.of(true, false)) {
      assertEquals("parquet", CmdTransferLearning.predictedLibraryFormat("tsv", true, false, isLocal));
      assertEquals("parquet", CmdTransferLearning.predictedLibraryFormat("parquet", true, false, isLocal));
    }
    assertTrue(PredictedLibrary.of(Path.of("wd"), "", CmdTransferLearning.predictedLibraryFormat("tsv", true, false, true),
        true, true).library().toString().endsWith(".parquet"));
  }

  /**
   * A prediction server writes a Parquet library of more than 500,000 peptides as several files,
   * which DIA-NN cannot read, but appends every chunk to one TSV.
   */
  @Test
  public void diannIsPredictedATsvLibraryOnAServer() {
    assertEquals("tsv", CmdTransferLearning.predictedLibraryFormat("parquet", false, true, false));
    assertEquals("tsv", CmdTransferLearning.predictedLibraryFormat("tsv", false, true, false));
  }

  /** FragCast for DIA-NN, or no DIA quantification: the Predicted Library panel's format is kept. */
  @Test
  public void otherwiseThePredictedLibraryPanelsFormatIsKept() {
    for (String panelFormat : List.of("tsv", "parquet")) {
      assertEquals(panelFormat, CmdTransferLearning.predictedLibraryFormat(panelFormat, false, true, true));
      assertEquals(panelFormat, CmdTransferLearning.predictedLibraryFormat(panelFormat, false, false, true));
      assertEquals(panelFormat, CmdTransferLearning.predictedLibraryFormat(panelFormat, false, false, false));
    }
  }

  /**
   * Both backends and both peptide sources: FragCast here, or AlphaPeptDeep on a server; the PredLib
   * from the FASTA digest, or the Screened PredLib from the search. Each predictor is handed the
   * library metadata, written into the work directory, and the FASTA it reads gene names from, in
   * the one form FragDIA is given it, absolute and normalized, as the metadata records it as
   * database_name.
   */
  @Test
  public void everyPredictorIsHandedTheLibraryMetadataAndNoTrainerIs() throws Exception {
    final boolean wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    try {
      final Path credential = tmp.newFile("server.key").toPath();
      Files.writeString(credential, "http://server:8080\nKEY\n");
      final String fastaPath = Path.of("db", "..", "db.fasta").toString();
      final LibraryMeta meta = LibraryMeta.of(trypsin(), fastaPath);
      final String fasta = Path.of("db.fasta").toAbsolutePath().normalize().toString();
      assertEquals(fasta, meta.pairs().get("database_name"));
      for (boolean isLocal : List.of(true, false)) {
        final String credentialPath = isLocal ? "" : credential.toString();
        for (int peptides : List.of(PredSpecLibPanel.PEPTIDES_FROM_FASTA, PredSpecLibPanel.PEPTIDES_FROM_SEARCH)) {
          final String label = (isLocal ? "local" : "server") + ", peptides " + peptides;
          final Path wd = tmp.newFolder().toPath();
          final CmdTransferLearning cmd = new CmdTransferLearning(true, wd);
          assertTrue(label, cmd.configure(null, false, 8, 1, Collections.emptyMap(), isLocal, credentialPath,
              List.of(), true, true, true, "", TrainingFilter.DEFAULT, "", "",
              CmdTransferLearning.predictedLibraryFormat("tsv", true, false, isLocal),
              "", List.of(), true, peptides, 2, 3, 300, 1800, "QE", 30, "", false, "", "", fastaPath, "rev_", meta, false, JAR, null));
          final List<List<String>> commands = withoutTrainingLibrary(commands(cmd), isLocal);
          assertEquals(label, 2, commands.size());

          final List<String> training = commands.get(0);
          assertFalse(label + ": " + training, training.contains("--meta"));

          final List<String> prediction = commands.get(1);
          final Path metaFile = wd.resolve("fragcast.meta").toAbsolutePath().normalize();
          assertEquals(label, metaFile.toString(), valueOf("--meta", prediction));
          // the digestion rule and the FASTA; for FragCast the notation of its modified sequences, which
          // a server's library does not record; then the mark FragDIA's site localization reads
          assertEquals(label, (isLocal ? meta.and(Map.of("fragcast.modified-sequence-format", "2")) : meta)
              .and(PredictedLibrary.FOOTER).text(), Files.readString(metaFile));
          assertEquals(label, fasta, valueOf("--fasta", prediction));
          assertEquals(label, "parquet", prediction.get(prediction.indexOf("--output-format") + 1));
          // for FragDIA, a server predicts into the folder FragDIA is given, FragCast into wd
          assertEquals(label, (isLocal ? wd.toAbsolutePath().normalize()
                  : wd.resolve("fragpipe-predicted-speclib").toAbsolutePath().normalize()).toString(),
              prediction.get(prediction.indexOf("--output-dir") + 1));
          assertEquals(label, "fragpipe-predicted-speclib",
              prediction.get(prediction.indexOf("--basename") + 1));
        }
      }
    } finally {
      Fragpipe.headless = wasHeadless;
    }
  }

  /**
   * The PredLib's predictor is handed the precursor m/z range beside the charge range, on both
   * backends, in the form MSBooster reads whatever the locale; the Screened PredLib's, which takes
   * its precursors from the search, is handed neither.
   */
  @Test
  public void onlyThePredLibIsHandedThePrecursorMzRange() throws Exception {
    final boolean wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    try {
      final Path credential = tmp.newFile("server.key").toPath();
      Files.writeString(credential, "http://server:8080\nKEY\n");
      for (boolean isLocal : List.of(true, false)) {
        for (int peptides : List.of(PredSpecLibPanel.PEPTIDES_FROM_FASTA, PredSpecLibPanel.PEPTIDES_FROM_SEARCH)) {
          final String label = (isLocal ? "local" : "server") + ", peptides " + peptides;
          final CmdTransferLearning cmd = new CmdTransferLearning(true, tmp.newFolder().toPath());
          assertTrue(label, cmd.configure(null, false, 8, 1, Collections.emptyMap(), isLocal,
              isLocal ? "" : credential.toString(), List.of(), false, true, false, "", TrainingFilter.DEFAULT, "", "",
              "parquet", "", List.of(), false, peptides, 2, 3, 350.5, 1600, "QE", 30, "", false, "", "", "db.fasta", "rev_",
              LibraryMeta.of(trypsin(), "db.fasta"), false, JAR, null));
          final List<List<String>> commands = commands(cmd);
          assertEquals(label, 1, commands.size());
          final List<String> prediction = commands.get(0);
          if (peptides == PredSpecLibPanel.PEPTIDES_FROM_FASTA) {
            final int i = prediction.indexOf("--min-charge");
            assertEquals(label, List.of("--min-charge", "2", "--max-charge", "3", "--min-precursor-mz", "350.5",
                "--max-precursor-mz", "1600", "--peptide-list-to-predict"), prediction.subList(i, i + 9));
          } else {
            assertFalse(label, prediction.contains("--min-precursor-mz"));
            assertFalse(label, prediction.contains("--max-precursor-mz"));
          }
        }
      }
    } finally {
      Fragpipe.headless = wasHeadless;
    }
  }

  /**
   * MSBooster refuses a precursor m/z range whose min is negative or not below its max, so the PredLib
   * stops before it starts, dry run or not; the Screened PredLib, which is not handed the range, runs.
   * The spinners stop at 0, but a loaded workflow can set a negative min.
   */
  @Test
  public void aPredLibWhoseMzRangeIsEmptyIsRefused() throws Exception {
    assertEquals("The precursor m/z range of <b>Spectral library prediction</b> in the <b>Library Builder</b> "
            + "tab is 1800-300.5 Th.\nIts min must be at least 0 and below its max.",
        CmdTransferLearning.precursorMzRangeRefusal(1800, 300.5));
    assertTrue(CmdTransferLearning.precursorMzRangeRefusal(500, 500) != null);
    assertTrue(CmdTransferLearning.precursorMzRangeRefusal(-100, 1800) != null);
    assertNull(CmdTransferLearning.precursorMzRangeRefusal(0, 1800));
    assertNull(CmdTransferLearning.precursorMzRangeRefusal(300, 1800));

    final ListAppender<ILoggingEvent> shown = new ListAppender<>();
    final Logger swingUtilsLog = (Logger) LoggerFactory.getLogger(SwingUtils.class);
    final boolean wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    shown.start();
    swingUtilsLog.addAppender(shown);
    try {
      for (boolean isDryRun : List.of(false, true)) {
        for (int peptides : List.of(PredSpecLibPanel.PEPTIDES_FROM_FASTA, PredSpecLibPanel.PEPTIDES_FROM_SEARCH)) {
          final String label = (isDryRun ? "dry run, " : "") + "peptides " + peptides;
          shown.list.clear();
          final CmdTransferLearning cmd = new CmdTransferLearning(true, tmp.newFolder().toPath());
          final boolean configured = cmd.configure(null, isDryRun, 8, 1, Collections.emptyMap(), true, "", List.of(),
              false, true, false, "", TrainingFilter.DEFAULT, "", "", "parquet", "", List.of(), false, peptides, 2, 3, 1800, 300, "QE", 30,
              "", false, "", "", "db.fasta", "rev_", LibraryMeta.of(trypsin(), "db.fasta"), false, JAR, null);
          if (peptides == PredSpecLibPanel.PEPTIDES_FROM_FASTA) {
            assertFalse(label, configured);
            assertEquals(label, List.of(SwingUtils.stripHtml(CmdTransferLearning.precursorMzRangeRefusal(1800, 300))),
                errors(shown));
          } else {
            assertTrue(label, configured);
            assertEquals(label, List.of(), errors(shown));
          }
        }
      }
    } finally {
      swingUtilsLog.detachAppender(shown);
      Fragpipe.headless = wasHeadless;
    }
  }

  /**
   * The license file FragPipe found goes into the parameter file both local steps read, beside the
   * FragCast executable, for MSBooster to hand every FragCast it starts. A server run, which starts
   * no FragCast, never names it, nor does a local run without a license file.
   */
  @Test
  public void onlyALocalRunNamesTheLicenseFileForFragCast() throws Exception {
    final boolean wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    try {
      final Path credential = tmp.newFile("server.key").toPath();
      Files.writeString(credential, "http://server:8080\nKEY\n");
      final Path license = tmp.getRoot().toPath().resolve("fragpipe").resolve("tools").resolve("..")
          .resolve("license.dat");
      final String line = "FragCastLicense = " + license.toAbsolutePath().normalize();
      for (boolean isLocal : List.of(true, false)) {
        final String credentialPath = isLocal ? "" : credential.toString();
        for (Path given : Arrays.asList(license, null)) {
          final String label = (isLocal ? "local" : "server") + ", license " + given;
          final Path wd = tmp.newFolder().toPath();
          assertTrue(label, new CmdTransferLearning(true, wd).configure(null, false, 8, 1,
              Collections.emptyMap(), isLocal, credentialPath, List.of(), true, true, true, "", TrainingFilter.DEFAULT, "", "",
              CmdTransferLearning.predictedLibraryFormat("tsv", true, false, isLocal), "", List.of(), true,
              PredSpecLibPanel.PEPTIDES_FROM_FASTA, 2, 3, 300, 1800, "QE", 30, "", false, "", "", "db.fasta", "rev_",
              LibraryMeta.of(trypsin(), "db.fasta"), false, JAR, given));
          final List<String> params = Files.readAllLines(wd.resolve("transfer_learning_params.txt"));
          assertEquals(label, isLocal && given != null ? List.of(line) : List.of(),
              params.stream().filter(p -> p.startsWith("FragCastLicense")).collect(Collectors.toList()));
        }
      }
    } finally {
      Fragpipe.headless = wasHeadless;
    }
  }

  /**
   * Each panel's Cmd line opts go into the parameter file under a key of their own, as typed, for
   * MSBooster to append to the FragCast commands of that step: only for FragCast on this computer,
   * since a prediction server starts no FragCast, and only for a step that runs.
   */
  @Test
  public void cmdLineOptsAreWrittenOnlyForALocalStepThatRuns() throws Exception {
    final String training = "--epochs 5 --topk 1000 --lr 1e-4";
    final String prediction = "--max-memory 16 --no-im";
    final boolean wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    try {
      for (boolean isLocal : List.of(true, false)) {
        for (boolean[] steps : new boolean[][]{{true, false}, {false, true}, {true, true}}) {
          final boolean isRunTraining = steps[0];
          final boolean isRunPrediction = steps[1];
          final String label = (isLocal ? "local" : "server") + ", training " + isRunTraining
              + ", prediction " + isRunPrediction;
          final List<String> params = paramsWithCmdOpts(isLocal, false, isRunTraining, isRunPrediction,
              training, prediction);
          assertEquals(label, isLocal && isRunTraining ? List.of("FragCastFineTuneCmdOpts = " + training)
              : List.of(), linesOf("FragCastFineTuneCmdOpts", params));
          assertEquals(label, isLocal && isRunPrediction ? List.of("FragCastLibraryCmdOpts = " + prediction)
              : List.of(), linesOf("FragCastLibraryCmdOpts", params));
        }
      }
    } finally {
      Fragpipe.headless = wasHeadless;
    }
  }

  /**
   * An empty box writes no line: the MSBooster FragPipe ships may not know the keys, and refuses
   * any key it does not know.
   */
  @Test
  public void emptyCmdLineOptsWriteNoLine() throws Exception {
    final boolean wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    try {
      for (String blank : new String[]{"", "   ", null}) {
        final List<String> params = paramsWithCmdOpts(true, false, true, true, blank, blank);
        assertEquals("\"" + blank + "\"", List.of(), linesOf("FragCastFineTuneCmdOpts", params));
        assertEquals("\"" + blank + "\"", List.of(), linesOf("FragCastLibraryCmdOpts", params));
      }
    } finally {
      Fragpipe.headless = wasHeadless;
    }
  }

  /**
   * MSBooster cuts every line of the parameter file at a '#' and reads it one line per key, so
   * options with a '#' or a line break would reach FragCast cut short. A run whose options would be
   * written is refused, dry or not, and told which panel's; options that are not written, on a
   * server or for a step that does not run, are not looked at.
   */
  @Test
  public void cmdLineOptsTheParameterFileCannotHoldAreRefused() throws Exception {
    assertEquals("The <b>Cmd line opts</b> of <b>Transfer learning</b> in the <b>Library Builder</b> tab "
            + "contain a '#'.\nMSBooster reads them from its parameter file, where a '#' starts a comment, "
            + "so everything after it would be lost. Please remove it.",
        CmdTransferLearning.cmdOptsRefusal("Transfer learning", "--epochs 5 # five"));
    assertEquals("The <b>Cmd line opts</b> of <b>Spectral library prediction</b> in the <b>Library "
            + "Builder</b> tab contain a line break.\nMSBooster reads them from its parameter file, one line "
            + "per setting, so the options would end at the line break. Please put them on one line.",
        CmdTransferLearning.cmdOptsRefusal("Spectral library prediction", "--top-n 12\n--no-im"));
    assertNull(CmdTransferLearning.cmdOptsRefusal("Transfer learning",
        "--epochs 5 --save-onnx \"C:\\My models\\rt.onnx\" --x=y"));

    final ListAppender<ILoggingEvent> shown = new ListAppender<>();
    final Logger swingUtilsLog = (Logger) LoggerFactory.getLogger(SwingUtils.class);
    final boolean wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    shown.start();
    swingUtilsLog.addAppender(shown);
    try {
      for (String bad : List.of("--epochs 5 #5", "--epochs 5\n--lr 1e-4", "--epochs 5\r--lr 1e-4",
          "--epochs 5\r\n")) {
        for (boolean isDryRun : List.of(false, true)) {
          final String label = (isDryRun ? "dry run, " : "") + "\"" + bad + "\"";
          shown.list.clear();
          assertNull(label, paramsWithCmdOpts(true, isDryRun, true, true, bad, ""));
          assertEquals(label, List.of(SwingUtils.stripHtml(
              CmdTransferLearning.cmdOptsRefusal("Transfer learning", bad))), errors(shown));

          shown.list.clear();
          assertNull(label, paramsWithCmdOpts(true, isDryRun, true, true, "", bad));
          assertEquals(label, List.of(SwingUtils.stripHtml(
              CmdTransferLearning.cmdOptsRefusal("Spectral library prediction", bad))), errors(shown));
        }

        shown.list.clear();
        final List<String> onAServer = paramsWithCmdOpts(false, false, true, true, bad, bad);
        assertEquals(bad, List.of(), linesOf("FragCastFineTuneCmdOpts", onAServer));
        assertEquals(bad, List.of(), linesOf("FragCastLibraryCmdOpts", onAServer));
        assertEquals(bad, List.of(), linesOf("FragCastFineTuneCmdOpts",
            paramsWithCmdOpts(true, false, false, true, bad, "")));
        assertEquals(bad, List.of(), linesOf("FragCastLibraryCmdOpts",
            paramsWithCmdOpts(true, false, true, false, "", bad)));
        assertEquals(bad, List.of(), errors(shown));
      }
    } finally {
      swingUtilsLog.detachAppender(shown);
      Fragpipe.headless = wasHeadless;
    }
  }

  /**
   * The parameter file of a run on this backend with these steps and Cmd line opts, the Empirical
   * Library step on to train on, or null if the run is refused.
   */
  private List<String> paramsWithCmdOpts(boolean isLocal, boolean isDryRun, boolean isRunTraining,
      boolean isRunPrediction, String trainingCmdOpts, String predictionCmdOpts) throws Exception {
    String credentialPath = "";
    if (!isLocal) {
      final Path credential = tmp.newFile().toPath();
      Files.writeString(credential, "http://server:8080\nKEY\n");
      credentialPath = credential.toString();
    }
    final Path wd = tmp.newFolder().toPath();
    final CmdTransferLearning cmd = new CmdTransferLearning(true, wd);
    if (!cmd.configure(null, isDryRun, 8, 1, Collections.emptyMap(), isLocal, credentialPath, List.of(),
        isRunTraining, isRunPrediction, true, "", TrainingFilter.DEFAULT, "", "", "parquet", "", List.of(), true, PredSpecLibPanel.PEPTIDES_FROM_FASTA,
        2, 3, 300, 1800, "QE", 30, "", false, trainingCmdOpts, predictionCmdOpts, "db.fasta", "rev_",
        LibraryMeta.of(trypsin(), "db.fasta"), false, JAR, null)) {
      assertThrows(IllegalStateException.class, cmd::getBuilderDescriptor);
      assertFalse(Files.exists(wd.resolve("transfer_learning_params.txt")));
      return null;
    }
    return Files.readAllLines(wd.resolve("transfer_learning_params.txt"));
  }

  /** The lines of {@code params} that set {@code key}. */
  private static List<String> linesOf(String key, List<String> params) {
    return params.stream().filter(p -> p.startsWith(key + " =")).collect(Collectors.toList());
  }

  /** The error dialogs a headless run logged. */
  private static List<String> errors(ListAppender<ILoggingEvent> shown) {
    return shown.list.stream().filter(e -> e.getLevel() == Level.ERROR).map(ILoggingEvent::getFormattedMessage)
        .collect(Collectors.toList());
  }

  /**
   * Only a prediction server writes a library of more than 500,000 peptides as several files, and
   * only FragDIA reads a folder of them: FragCast writes one file, and DIA-NN reads one.
   */
  @Test
  public void onlyAServerPredictsIntoAFolderAndOnlyForFragDia() {
    assertTrue(CmdTransferLearning.predictsIntoFolder(false, true));
    assertFalse(CmdTransferLearning.predictsIntoFolder(true, true));
    assertFalse(CmdTransferLearning.predictsIntoFolder(false, false));
    assertFalse(CmdTransferLearning.predictsIntoFolder(true, false));
  }

  @Test
  public void fragDiaIsGivenTheServersFolderOrFragCastsFile() {
    final Path wd = Path.of("wd");
    assertEquals(wd.resolve("fragpipe-predicted-speclib").toAbsolutePath().normalize(),
        PredictedLibrary.forFragDia(wd, "", false).library());
    assertEquals(wd.resolve("fragpipe-predicted-speclib.parquet").toAbsolutePath().normalize(),
        PredictedLibrary.forFragDia(wd, "", true).library());
  }

  /**
   * FragDIA would search every Parquet file in the folder as part of the library, so the ones an
   * earlier prediction left - chunks it made more of, or a footer MSBooster staged beside a chunk -
   * are deleted before this one runs, and a failed delete stops the run. Nothing else is touched,
   * the library of one file of that name beside the folder neither, with "Save library as" blank.
   */
  @Test
  public void aServerPredictionForFragDiaFirstDeletesTheParquetFilesLeftInItsFolder() throws Exception {
    final Path wd = tmp.newFolder().toPath();
    final Path dir = Files.createDirectories(wd.resolve("fragpipe-predicted-speclib"));
    final List<String> stale = List.of("fragpipe-predicted-speclib3.parquet",
        "fragpipe-predicted-speclib0.parquet.footer.parquet", "old.PARQUET");
    for (String name : stale) {
      Files.writeString(dir.resolve(name), "");
    }
    Files.writeString(dir.resolve("notes.txt"), "");
    Files.writeString(wd.resolve("peptide_list.parquet"), "");
    Files.writeString(wd.resolve("fragpipe-predicted-speclib.parquet"), "");
    Files.writeString(wd.resolve("fragpipe-predicted-speclib.tsv"), "");

    final List<ProcessBuilderInfo> pbis = configuredPrediction(wd, false, true);
    final ProcessBuilderInfo prediction = pbis.get(pbis.size() - 1);
    assertTrue(prediction.name, prediction.name.endsWith(" prediction"));
    final List<ProcessBuilderInfo> deletes = pbis.subList(0, pbis.size() - 1);
    assertEquals(stale.stream().map(n -> dir.resolve(n).toAbsolutePath().normalize().toString())
            .sorted().collect(Collectors.toList()),
        deletes.stream().map(pbi -> pbi.pb.command().get(pbi.pb.command().size() - 1))
            .sorted().collect(Collectors.toList()));
    for (ProcessBuilderInfo delete : deletes) {
      assertTrue(delete.name, delete.name.endsWith(" delete earlier library"));
      assertFalse(delete.name, delete.ignoreNonZeroExit);
    }
    final List<String> cmd = prediction.pb.command();
    assertEquals(dir.toString(), cmd.get(cmd.indexOf("--output-dir") + 1));
  }

  /** Without FragDIA, for DIA-NN or no DIA quantification, a server predicts into wd and deletes nothing. */
  @Test
  public void aServerPredictionWithoutFragDiaKeepsToTheWorkDirectory() throws Exception {
    final Path wd = tmp.newFolder().toPath();
    final Path dir = Files.createDirectories(wd.resolve("fragpipe-predicted-speclib"));
    Files.writeString(dir.resolve("fragpipe-predicted-speclib1.parquet"), "");

    final List<ProcessBuilderInfo> pbis = configuredPrediction(wd, false, false);
    assertEquals(1, pbis.size());
    final List<String> cmd = pbis.get(0).pb.command();
    assertEquals(wd.toAbsolutePath().normalize().toString(), cmd.get(cmd.indexOf("--output-dir") + 1));
  }

  /**
   * A dry run writes no metadata file, though the predictor is told it all the same: not into a
   * work directory it does not make, as the parameter file is not, nor over the file an earlier
   * run left in one that exists, which records what that run's library footer holds.
   */
  @Test
  public void aDryRunWritesNoMetadataFile() throws Exception {
    final Path notMade = tmp.getRoot().toPath().resolve("not-made");
    final List<ProcessBuilderInfo> pbis = configuredPrediction(notMade, true, true);
    final List<String> cmd = pbis.get(pbis.size() - 1).pb.command();
    assertEquals(notMade.resolve(CmdTransferLearning.META).toAbsolutePath().normalize().toString(),
        valueOf("--meta", cmd));
    assertFalse(Files.exists(notMade));

    final Path wd = tmp.newFolder().toPath();
    final Path metaFile = wd.resolve(CmdTransferLearning.META);
    final String earlier = "num_enzyme_termini = 2\n";
    Files.writeString(metaFile, earlier);
    final List<ProcessBuilderInfo> dry = configuredPrediction(wd, true, true);
    assertEquals(metaFile.toAbsolutePath().normalize().toString(),
        valueOf("--meta", dry.get(dry.size() - 1).pb.command()));
    assertEquals(earlier, Files.readString(metaFile));
  }

  /** Metadata that would not read back as it is written stops the run, dry or not. */
  @Test
  public void metadataThatWouldNotReadBackStopsThePrediction() throws Exception {
    final LibraryMeta unreadable = new LibraryMeta(Map.of("database_name", "/data/db.fasta "));
    for (boolean isDryRun : List.of(false, true)) {
      for (Path wd : List.of(tmp.newFolder().toPath(), tmp.getRoot().toPath().resolve("not-made"))) {
        final String label = (isDryRun ? "dry run, " : "") + wd;
        final CmdTransferLearning cmd = new CmdTransferLearning(true, wd);
        assertFalse(label, configurePrediction(cmd, isDryRun, false, unreadable));
        assertFalse(label, Files.exists(wd.resolve(CmdTransferLearning.META)));
      }
    }
  }

  /**
   * A run that resumes after this step finished predicts again on this computer when the library
   * FragCast predicted is not there, or its footer records no notation of its modified sequences,
   * as when an older FragCast predicted it, records another, or cannot be read; it skips the step
   * when the footer records the notation FragCast writes, as this run's metadata file gives it. A
   * prediction server's library records none, and is not predicted again for it, nor is anything in
   * a run that does not resume.
   */
  @Test
  public void aResumedRunPredictsAgainALibraryWithoutTheNotationFragCastWrites() throws Exception {
    final Path wd = tmp.newFolder().toPath();
    final Path library = wd.resolve("fragpipe-predicted-speclib.parquet").toAbsolutePath().normalize();
    assertEquals("the earlier run did not write " + library + ", which this run reads",
        resumedPrediction(wd, true, true));

    final Map<String, String> older = LibraryMeta.of(trypsin(), "db.fasta").pairs();
    writeLibrary(library, older);
    assertEquals(library + " records no notation of its modified sequences, as when an older FragCast "
        + "predicted it, which marked no terminal modification and wrote a mass unsigned, as [123.4567]PEPTIDEK, "
        + "where FragCast now writes n[+123.4567]PEPTIDEK",
        resumedPrediction(wd, true, true));
    assertEquals("a run that does not resume", "", resumedPrediction(wd, true, false));
    assertEquals("a prediction server", "", resumedPrediction(wd, false, true));

    final Map<String, String> other = new LinkedHashMap<>(older);
    other.put("fragcast.modified-sequence-format", "1");
    writeLibrary(library, other);
    assertEquals(library + " records its modified sequences in notation 1, where FragCast now writes notation 2",
        resumedPrediction(wd, true, true));

    writeLibrary(library, CmdTransferLearning.predictorMeta(LibraryMeta.of(trypsin(), "db.fasta"), true).pairs());
    assertEquals("", resumedPrediction(wd, true, true));

    Files.writeString(library, "");
    final String unreadable = resumedPrediction(wd, true, true);
    assertTrue(unreadable, unreadable.startsWith("the footer of " + library
        + ", which records the notation of its modified sequences, cannot be read ("));
  }

  /**
   * With a path in "Save library as", a resumed run reads the footer of the library there, the
   * Parquet file the path names with FragDIA's extension, not of one in the work directory.
   */
  @Test
  public void aResumedRunReadsTheLibraryWhereSaveLibraryAsPutsIt() throws Exception {
    final Path wd = tmp.newFolder().toPath();
    final Path libs = tmp.newFolder("libs").toPath();
    final String outputPath = libs.resolve("hela.tsv").toString();
    final Path library = libs.resolve("hela.parquet").toAbsolutePath().normalize();
    final Map<String, String> current =
        CmdTransferLearning.predictorMeta(LibraryMeta.of(trypsin(), "db.fasta"), true).pairs();

    writeLibrary(wd.resolve("fragpipe-predicted-speclib.parquet"), current);
    assertEquals("the earlier run did not write " + library + ", which this run reads",
        resumedPrediction(wd, true, true, outputPath));

    writeLibrary(library, current);
    assertEquals("", resumedPrediction(wd, true, true, outputPath));

    writeLibrary(library, LibraryMeta.of(trypsin(), "db.fasta").pairs());
    assertTrue(resumedPrediction(wd, true, true, outputPath)
        .startsWith(library + " records no notation of its modified sequences"));
  }

  /**
   * Why a PredLib prediction for FragDIA, with no training step, on this computer or a server,
   * resuming an earlier run in {@code wd} or not, runs again, "" if it does not.
   */
  private String resumedPrediction(Path wd, boolean isLocal, boolean isResumed) throws Exception {
    return resumedPrediction(wd, isLocal, isResumed, "");
  }

  /** {@link #resumedPrediction(Path, boolean, boolean)} with this "Save library as", blank for none. */
  private String resumedPrediction(Path wd, boolean isLocal, boolean isResumed, String outputPath)
      throws Exception {
    final boolean wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    try {
      final Path credential = tmp.newFile().toPath();
      Files.writeString(credential, "http://server:8080\nKEY\n");
      final CmdTransferLearning cmd = new CmdTransferLearning(true, wd);
      assertTrue(cmd.configure(null, false, 8, 1, Collections.emptyMap(), isLocal, isLocal ? "" : credential.toString(),
          List.of(), false, true, true, "", TrainingFilter.DEFAULT, "", "", "parquet", outputPath, List.of(), true,
          PredSpecLibPanel.PEPTIDES_FROM_FASTA, 2, 3, 300, 1800, "QE", 30, "", false, "", "", "db.fasta", "rev_",
          LibraryMeta.of(trypsin(), "db.fasta"), isResumed, JAR, null));
      return cmd.runAgainReason();
    } finally {
      Fragpipe.headless = wasHeadless;
    }
  }

  /** Writes {@code library}, one precursor, with {@code footer} in its footer. */
  private static void writeLibrary(Path library, Map<String, String> footer) throws Exception {
    final MessageType schema = MessageTypeParser.parseMessageType(
        "message arrow_schema {\n  required binary ModifiedPeptideSequence (STRING);\n}");
    try (ParquetWriter<Group> writer = ExampleParquetWriter.builder(new LocalOutputFile(library))
        .withConf(new PlainParquetConfiguration()).withType(schema).withWriteMode(ParquetFileWriter.Mode.OVERWRITE)
        .withExtraMetaData(footer).build()) {
      writer.write(new SimpleGroupFactory(schema).newGroup().append("ModifiedPeptideSequence", "n[+42.0106]PEPTIDEK"));
    }
  }

  /**
   * A server predicting the PredLib, with no training step, in the format a run gives it: Parquet
   * for FragDIA, else TSV, as for DIA-NN.
   */
  private List<ProcessBuilderInfo> configuredPrediction(Path wd, boolean isDryRun,
      boolean isFragDiaQuant) throws Exception {
    final CmdTransferLearning cmd = new CmdTransferLearning(true, wd);
    assertTrue(configurePrediction(cmd, isDryRun, isFragDiaQuant,
        LibraryMeta.of(trypsin(), "db.fasta")));
    return cmd.getBuilderDescriptor().pbis;
  }

  /** {@link #configuredPrediction}'s configuration, with this metadata; whether it succeeded. */
  private boolean configurePrediction(CmdTransferLearning cmd, boolean isDryRun,
      boolean isFragDiaQuant, LibraryMeta meta) throws Exception {
    return configurePrediction(cmd, isDryRun, false, isFragDiaQuant, isFragDiaQuant ? "parquet" : "tsv", "", meta);
  }

  /**
   * The prediction of the PredLib alone, on this backend, in this format and to the library the
   * Predicted Library panel's "Save library as" names ({@code outputPath}, blank for the default);
   * whether it was configured. A refusal is logged, as a headless run shows it.
   */
  private boolean configurePrediction(CmdTransferLearning cmd, boolean isDryRun, boolean isLocal,
      boolean isFragDiaQuant, String outputFormat, String outputPath, LibraryMeta meta) throws Exception {
    return configurePrediction(cmd, isDryRun, isLocal, isFragDiaQuant, outputFormat, outputPath, List.of(), meta);
  }

  /** As above, for these experiments, whose folders the run writes Parquet files into. */
  private boolean configurePrediction(CmdTransferLearning cmd, boolean isDryRun, boolean isLocal,
      boolean isFragDiaQuant, String outputFormat, String outputPath, List<LcmsFileGroup> groups,
      LibraryMeta meta) throws Exception {
    final boolean wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    try {
      String credentialPath = "";
      if (!isLocal) {
        final Path credential = tmp.newFile().toPath();
        Files.writeString(credential, "http://server:8080\nKEY\n");
        credentialPath = credential.toString();
      }
      return cmd.configure(null, isDryRun, 8, 1, Collections.emptyMap(), isLocal, credentialPath, List.of(),
          false, true, true, "", TrainingFilter.DEFAULT, "", "", outputFormat, outputPath, groups, isFragDiaQuant,
          PredSpecLibPanel.PEPTIDES_FROM_FASTA,
          2, 3, 300, 1800, "QE", 30, "", false, "", "", "db.fasta", "rev_", meta, false, JAR, null);
    } finally {
      Fragpipe.headless = wasHeadless;
    }
  }

  // ── the custom modifications ──

  /** Custom modifications with several sites and *, as FragCast and the prediction server read them. */
  private static final String MODS = "SEE-CITE@*,C(20)H(32)N(6)O(3)S(1),,436.22565;"
      + "SEE-CITE@STY,C(20)H(32)N(6)O(3)S(1),,436.22565";
  /** Custom modifications FragCast and the prediction server refuse. */
  private static final String[] BAD_MODS = {"SEE-CITE@STB,C(1),,1.0", "X@STY,C(1),,1.0;X@S,C(1),,2.0", "X@K,C(1),1.0"};

  /**
   * Training hands the custom modifications on, on either backend, and prediction on the prediction server, whose
   * client in MSBooster cannot predict a mass it does not know; FragCast is handed them to train only, as it stores them
   * in the model it fine-tunes and reads them from it when it predicts. A blank field is handed to no step.
   */
  @Test
  public void customModsParamsFollowTheStepAndTheBackend() {
    final List<String> handed = List.of("--custom-mods", MODS);
    assertEquals("trimmed", handed, CmdTransferLearning.customModsParams(false, false, " " + MODS + "\t"));
    assertEquals(handed, CmdTransferLearning.customModsParams(false, true, MODS));
    assertEquals(handed, CmdTransferLearning.customModsParams(true, true, MODS));
    assertEquals("FragCast predicting", List.of(), CmdTransferLearning.customModsParams(true, false, MODS));
    for (String blank : new String[]{null, "", "  "}) {
      for (boolean isLocal : new boolean[]{true, false}) {
        for (boolean isTraining : new boolean[]{true, false}) {
          assertEquals(List.of(), CmdTransferLearning.customModsParams(isLocal, isTraining, blank));
        }
      }
    }
  }

  /**
   * Custom modifications the prediction server would refuse stop a run that hands them to it before it starts; ones
   * that follow the syntax, several sites and * included, are handed on as they are, trimmed.
   */
  @Test
  public void customModsOutsideTheSyntaxAreRefusedBeforeTheRun() throws Exception {
    final CmdTransferLearning cmd = new CmdTransferLearning(true, tmp.newFolder().toPath());
    assertTrue(configureWithMods(cmd, false, false, true, " " + MODS + " "));
    assertEquals(MODS, customModsOf(cmd, CmdTransferLearning.STEP_PREDICTION));
    for (String bad : BAD_MODS) {
      assertFalse(bad, configureWithMods(new CmdTransferLearning(true, tmp.newFolder().toPath()), false, false, true, bad));
    }
  }

  /**
   * Library prediction on this computer hands FragCast no custom modifications, so ones it would refuse do not stop
   * the run: FragCast reads them from a model it fine-tuned, and its base model predicts a mass outside UniMod as
   * unmodified, though the mass is still used for m/z.
   */
  @Test
  public void localPredictionHandsFragCastNoCustomMods() throws Exception {
    final CmdTransferLearning cmd = new CmdTransferLearning(true, tmp.newFolder().toPath());
    assertTrue(configureWithMods(cmd, true, false, true, MODS));
    assertNull(customModsOf(cmd, CmdTransferLearning.STEP_PREDICTION));
    for (String bad : BAD_MODS) {
      assertTrue(bad, configureWithMods(new CmdTransferLearning(true, tmp.newFolder().toPath()), true, false, true, bad));
    }
  }

  /**
   * Training is handed the custom modifications on either backend, and ones the trainer would refuse stop the run.
   * With prediction after it, FragCast's predictor reads them from the model just fine-tuned, while the server's is
   * handed them too.
   */
  @Test
  public void trainingHandsTheCustomModsOnOnEitherBackend() throws Exception {
    for (boolean isLocal : new boolean[]{true, false}) {
      final String backend = isLocal ? "FragCast" : "prediction server";
      CmdTransferLearning cmd = new CmdTransferLearning(true, tmp.newFolder().toPath());
      assertTrue(backend, configureWithMods(cmd, isLocal, true, false, " " + MODS));
      assertEquals(backend, MODS, customModsOf(cmd, CmdTransferLearning.STEP_TRAINING));

      cmd = new CmdTransferLearning(true, tmp.newFolder().toPath());
      assertTrue(backend, configureWithMods(cmd, isLocal, true, true, MODS));
      assertEquals(backend, MODS, customModsOf(cmd, CmdTransferLearning.STEP_TRAINING));
      assertEquals(backend, isLocal ? null : MODS, customModsOf(cmd, CmdTransferLearning.STEP_PREDICTION));

      for (String bad : BAD_MODS) {
        assertFalse(backend + ": " + bad,
            configureWithMods(new CmdTransferLearning(true, tmp.newFolder().toPath()), isLocal, true, false, bad));
        assertFalse(backend + ": " + bad,
            configureWithMods(new CmdTransferLearning(true, tmp.newFolder().toPath()), isLocal, true, true, bad));
      }
    }
  }

  /**
   * Configures {@code cmd} to train, predict the PredLib, or both, on this backend, given these custom modifications;
   * whether the run may start. A refusal is logged, as a headless run shows it.
   */
  private boolean configureWithMods(CmdTransferLearning cmd, boolean isLocal, boolean isRunTraining,
      boolean isRunPrediction, String customMods) throws Exception {
    final boolean wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    try {
      String credentialPath = "";
      if (!isLocal) {
        final Path credential = tmp.newFile().toPath();
        Files.writeString(credential, "http://server:8080\nKEY\n");
        credentialPath = credential.toString();
      }
      return cmd.configure(null, false, 8, 1, Collections.emptyMap(), isLocal, credentialPath, List.of(),
          isRunTraining, isRunPrediction, true, "", TrainingFilter.DEFAULT, "", "", "tsv", "", List.of(), false,
          PredSpecLibPanel.PEPTIDES_FROM_FASTA,
          2, 3, 300, 1800, "QE", 30, customMods, false, "", "", "db.fasta", "rev_",
          LibraryMeta.of(trypsin(), "db.fasta"), false, JAR, null);
    } finally {
      Fragpipe.headless = wasHeadless;
    }
  }

  /** What {@code --custom-mods} hands the step named {@code step}, of which {@code cmd} has one; null for nothing. */
  private static String customModsOf(CmdTransferLearning cmd, String step) {
    final List<List<String>> commands = cmd.getBuilderDescriptor().pbis.stream().filter(pbi -> step.equals(pbi.name))
        .map(pbi -> pbi.pb.command()).collect(Collectors.toList());
    assertEquals(step, 1, commands.size());
    final List<String> command = commands.get(0);
    final int at = command.indexOf("--custom-mods");
    return at < 0 ? null : command.get(at + 1);
  }

  // ── "Save library as": where the predicted library goes ──

  /** How the refusals name the box. */
  private static final String SAVE_AS = "<b>Save library as (optional)</b> of <b>Spectral library prediction</b> "
      + "in the <b>Library Builder</b> tab";

  /**
   * A path in the Predicted Library panel's "Save library as" moves the library alone: the
   * predictor is told its folder and its name, a prediction server's chunks for FragDIA going into
   * a folder of that name beside it, in the format the run writes, whatever extension was typed;
   * the metadata, the parameter file and the working directory stay in the work directory, and
   * nothing is made before the predictor runs. The run log names the library the engine is given.
   */
  @Test
  public void aSavedLibraryGoesWhereTheBoxSaysAndNothingElseMoves() throws Exception {
    final Path libs = tmp.newFolder("libs").toPath().toAbsolutePath().normalize();
    final String typed = libs.resolve("hela.tsv").toString();
    for (boolean isLocal : List.of(true, false)) {
      for (boolean isFragDiaQuant : List.of(true, false)) {
        final String label = (isLocal ? "local, " : "server, ") + (isFragDiaQuant ? "FragDIA" : "DIA-NN");
        final String format = CmdTransferLearning.predictedLibraryFormat("parquet", isFragDiaQuant,
            !isFragDiaQuant, isLocal);
        final Path wd = tmp.newFolder().toPath();
        final Path abs = wd.toAbsolutePath().normalize();
        final CmdTransferLearning cmd = new CmdTransferLearning(true, wd);
        assertTrue(label, configurePrediction(cmd, false, isLocal, isFragDiaQuant, format, typed,
            LibraryMeta.of(trypsin(), "db.fasta")));
        final List<ProcessBuilderInfo> pbis = cmd.getBuilderDescriptor().pbis;
        assertEquals(label, 1, pbis.size());
        final ProcessBuilder prediction = pbis.get(0).pb;
        final List<String> command = prediction.command();
        final boolean chunks = !isLocal && isFragDiaQuant;
        assertEquals(label, (chunks ? libs.resolve("hela") : libs).toString(), valueOf("--output-dir", command));
        assertEquals(label, "hela", valueOf("--basename", command));
        assertEquals(label, abs.resolve(CmdTransferLearning.META).toString(), valueOf("--meta", command));
        assertEquals(label, abs.resolve("transfer_learning_params.txt").toString(), valueOf("--paramsList", command));
        assertEquals(label, wd.toFile(), prediction.directory());
        assertTrue(label, Files.exists(wd.resolve(CmdTransferLearning.META)));
        assertEquals(label, chunks
                ? "Spectral library prediction writes the predicted library into the folder " + libs.resolve("hela")
                    + ", one Parquet file per chunk."
                : "Spectral library prediction writes the predicted library to " + libs.resolve("hela." + format) + ".",
            cmd.libraryNote());
        try (Stream<Path> made = Files.list(libs)) {
          assertEquals(label, List.of(), made.collect(Collectors.toList()));
        }
      }
    }
  }

  /**
   * With the box blank the run log names the library in the work directory, where it always went;
   * a run that predicts nothing says nothing.
   */
  @Test
  public void aBlankBoxNamesTheLibraryInTheWorkDirectory() throws Exception {
    final Path wd = tmp.newFolder().toPath();
    final Path abs = wd.toAbsolutePath().normalize();
    final CmdTransferLearning local = new CmdTransferLearning(true, wd);
    assertTrue(configurePrediction(local, false, true, false, "tsv", "  ", LibraryMeta.of(trypsin(), "db.fasta")));
    assertEquals("Spectral library prediction writes the predicted library to "
        + abs.resolve("fragpipe-predicted-speclib.tsv") + ".", local.libraryNote());
    final List<String> command = local.getBuilderDescriptor().pbis.get(0).pb.command();
    assertEquals(abs.toString(), valueOf("--output-dir", command));
    assertEquals("fragpipe-predicted-speclib", valueOf("--basename", command));

    final CmdTransferLearning server = new CmdTransferLearning(true, wd);
    assertTrue(configurePrediction(server, true, false, true, "parquet", "", LibraryMeta.of(trypsin(), "db.fasta")));
    assertEquals("Spectral library prediction writes the predicted library into the folder "
        + abs.resolve("fragpipe-predicted-speclib") + ", one Parquet file per chunk.", server.libraryNote());

    assertEquals("", trainingRun(tmp.newFolder().toPath(), true, "", TrainingFilter.DEFAULT).libraryNote());
  }

  /**
   * Before a prediction server writes its chunks for FragDIA into the folder the box names, this
   * prediction's own Parquet files there are deleted, and the library of one file of that name
   * beside it, {@code <name>.parquet} and {@code <name>.tsv}, which a reader looking for the
   * library by its name there would take for this one, when the run gets that far, and never in a
   * dry run: not another library's files beside it, nor the folder FragPipe names in the work
   * directory.
   */
  @Test
  public void aServerPredictionIntoANamedFolderDeletesItsOwnFilesAndTheLibraryOfItsName() throws Exception {
    final Path libs = tmp.newFolder("libs").toPath().toAbsolutePath().normalize();
    final Path chunks = Files.createDirectories(libs.resolve("hela"));
    final List<String> own = List.of("hela.parquet", "hela2.parquet", "HELA0.parquet.footer.parquet");
    for (String name : own) {
      Files.writeString(chunks.resolve(name), "");
    }
    Files.writeString(chunks.resolve("notes.txt"), "");
    final List<String> beside = List.of("hela.parquet", "hela.tsv");
    for (String name : beside) {
      Files.writeString(libs.resolve(name), "an earlier library");
    }
    Files.writeString(libs.resolve("hela_old.tsv"), "");
    Files.writeString(libs.resolve("other.parquet"), "");
    final Path wd = tmp.newFolder().toPath();
    final Path blankDir = Files.createDirectories(wd.resolve("fragpipe-predicted-speclib"));
    Files.writeString(blankDir.resolve("fragpipe-predicted-speclib1.parquet"), "");
    final List<String> expected = new ArrayList<>();
    own.forEach(n -> expected.add(chunks.resolve(n).toString()));
    beside.forEach(n -> expected.add(libs.resolve(n).toString()));
    expected.sort(null);

    for (boolean isDryRun : List.of(false, true)) {
      final String label = isDryRun ? "dry run" : "run";
      final CmdTransferLearning cmd = new CmdTransferLearning(true, wd);
      assertTrue(label, configurePrediction(cmd, isDryRun, false, true, "parquet",
          libs.resolve("hela.parquet").toString(), LibraryMeta.of(trypsin(), "db.fasta")));
      final List<ProcessBuilderInfo> pbis = cmd.getBuilderDescriptor().pbis;
      final List<ProcessBuilderInfo> deletes = pbis.subList(0, pbis.size() - 1);
      assertEquals(label, expected, deletes.stream().map(pbi -> pbi.pb.command().get(pbi.pb.command().size() - 1))
          .sorted().collect(Collectors.toList()));
      for (ProcessBuilderInfo delete : deletes) {
        assertTrue(delete.name, delete.name.endsWith(" delete earlier library"));
        assertFalse(delete.name, delete.ignoreNonZeroExit);
      }
      assertEquals(label, chunks.toString(), valueOf("--output-dir", pbis.get(pbis.size() - 1).pb.command()));
      for (String file : expected) {
        assertTrue(label + ": deleted only when the run gets that far", Files.exists(Path.of(file)));
      }
    }
  }

  /**
   * A backend, the format it writes the library in, and whether FragDIA quantifies, which makes a
   * prediction server write a folder of chunks.
   */
  private record Mode(boolean isLocal, String format, boolean isFragDiaQuant) {

    /** Why "Save library as" holding {@code text} stops a run in this mode, as for no experiments. */
    String refusal(Path wd, String text) {
      return refusal(wd, text, List.of());
    }

    /** As above, for the experiments whose folders are {@code groupDirs}. */
    String refusal(Path wd, String text, List<Path> groupDirs) {
      return CmdTransferLearning.outputPathRefusal(wd, text, format, isLocal, isFragDiaQuant, groupDirs);
    }

    @Override
    public String toString() {
      return (isLocal ? "FragCast, " : "server, ") + format + (isFragDiaQuant ? ", FragDIA" : "");
    }
  }

  /**
   * Every backend, in every format, for FragDIA or not: FragCast for FragDIA, a server's chunks for
   * FragDIA, FragCast and a server in TSV and in Parquet, as for DIA-NN or for no DIA engine.
   */
  private static final List<Mode> EVERY_MODE = List.of(new Mode(true, "parquet", true),
      new Mode(false, "parquet", true), new Mode(true, "tsv", false), new Mode(true, "parquet", false),
      new Mode(false, "tsv", false), new Mode(false, "parquet", false));

  /**
   * How the run refuses a box whose library of one file, {@code <stem>.parquet} and
   * {@code <stem>.tsv} in {@code folder}, holds the folders {@code folders}.
   */
  private static String folderOfTheNameRefusal(String text, Path folder, String stem, List<Path> folders) {
    return SAVE_AS + " names the library " + text + ".\nBefore predicting, " + stem + ".parquet and " + stem
        + ".tsv in " + folder + " are deleted, but " + folders.stream().map(Path::toString)
        .collect(Collectors.joining(" and ")) + (folders.size() == 1
        ? " is a folder.\nPlease choose another name, or move the folder."
        : " are folders.\nPlease choose another name, or move the folders.");
  }

  /**
   * A box whose library of one file, {@code <name>.parquet} or {@code <name>.tsv} in its folder,
   * is a folder is refused, whichever backend predicts, in whichever format, for whichever engine:
   * the run deletes an earlier library of the name there before predicting, but not a folder, which
   * the predictor cannot write the library over, and a reader looking for the library by its name
   * would take for this one. The run stops before anything is written, dry or not. A file of that
   * name is not refused, nor a folder of a name in another case where the file system tells cases
   * apart, nor anything with the box blank.
   */
  @Test
  public void aFolderOfEitherNameOfTheLibraryIsRefusedInEveryMode() throws Exception {
    final Path wd = tmp.newFolder("wd").toPath();
    final Path libs = tmp.newFolder("libs").toPath().toAbsolutePath().normalize();
    final Path tsvFolder = Files.createDirectories(libs.resolve("hela.tsv"));
    Files.writeString(libs.resolve("hela.parquet"), "an earlier library");
    for (Mode mode : EVERY_MODE) {
      for (String typed : List.of("hela.parquet", "hela")) {
        final String text = libs.resolve(typed).toString();
        assertEquals(mode + ", " + text, folderOfTheNameRefusal(text, libs, "hela", List.of(tsvFolder)),
            mode.refusal(wd, text));
      }
      assertEquals(mode + ", the typed path itself", SAVE_AS + " names a folder:\n" + tsvFolder
          + "\nPlease give the name of the library file in it.", mode.refusal(wd, tsvFolder.toString()));
    }

    Files.delete(libs.resolve("hela.parquet"));
    final Path parquetFolder = Files.createDirectories(libs.resolve("hela.parquet"));
    final String hela = libs.resolve("hela").toString();
    for (Mode mode : EVERY_MODE) {
      assertEquals(mode.toString(), folderOfTheNameRefusal(hela, libs, "hela", List.of(parquetFolder, tsvFolder)),
          mode.refusal(wd, hela));
    }

    // a name in another case is the same name only where the file system ignores case
    final boolean ignoresCase = PredictedLibraryTest.ignoresCase(libs);
    final String upper = libs.resolve("HELA").toString();
    for (Mode mode : EVERY_MODE) {
      assertEquals(mode.toString(), ignoresCase ? folderOfTheNameRefusal(upper, libs, "HELA",
          List.of(libs.resolve("HELA.parquet"), libs.resolve("HELA.tsv"))) : null, mode.refusal(wd, upper));
    }

    for (boolean isDryRun : List.of(false, true)) {
      for (Mode mode : EVERY_MODE) {
        final String label = (isDryRun ? "dry run, " : "") + mode;
        final CmdTransferLearning cmd = new CmdTransferLearning(true, wd);
        assertFalse(label, configurePrediction(cmd, isDryRun, mode.isLocal(), mode.isFragDiaQuant(), mode.format(),
            hela, LibraryMeta.of(trypsin(), "db.fasta")));
        assertFalse(label, Files.exists(wd.resolve(CmdTransferLearning.META)));
        assertFalse(label, Files.exists(libs.resolve("hela")));
      }
    }

    Files.createDirectories(wd.resolve("fragpipe-predicted-speclib.tsv"));
    Files.createDirectories(wd.resolve("fragpipe-predicted-speclib.parquet"));
    for (Mode mode : EVERY_MODE) {
      for (String blank : Arrays.asList(null, "", "  ")) {
        assertNull(mode + ", \"" + blank + "\"", mode.refusal(wd, blank));
      }
    }
    assertTrue(configurePrediction(new CmdTransferLearning(true, wd), true, false, true, "parquet", "",
        LibraryMeta.of(trypsin(), "db.fasta")));
  }

  /**
   * With a path in the box, {@code <name>.parquet} and {@code <name>.tsv} in its folder are deleted
   * just before the predictor runs, whichever backend predicts, in whichever format, for whichever
   * engine, though the predictor deletes some of them itself, when the run gets that far, and never
   * in a dry run; a failed delete stops the run. Nothing else in the folder is, and with the box
   * blank nothing beside the library of one file in the work directory, as before.
   */
  @Test
  public void theLibraryOfTheNameIsDeletedBeforePredictingInEveryMode() throws Exception {
    final Path libs = tmp.newFolder("libs").toPath().toAbsolutePath().normalize();
    final List<String> beside = List.of("hela.parquet", "hela.tsv");
    for (String name : beside) {
      Files.writeString(libs.resolve(name), "an earlier library");
    }
    for (String name : List.of("hela_old.tsv", "hela.tsv.bak", "hela0.parquet", "other.parquet")) {
      Files.writeString(libs.resolve(name), "");
    }
    final List<String> expected = beside.stream().map(n -> libs.resolve(n).toString()).sorted()
        .collect(Collectors.toList());
    final LibraryMeta meta = LibraryMeta.of(trypsin(), "db.fasta");
    for (boolean isDryRun : List.of(false, true)) {
      for (Mode mode : EVERY_MODE) {
        final String label = (isDryRun ? "dry run, " : "") + mode;
        final CmdTransferLearning cmd = new CmdTransferLearning(true, tmp.newFolder().toPath());
        assertTrue(label, configurePrediction(cmd, isDryRun, mode.isLocal(), mode.isFragDiaQuant(), mode.format(),
            libs.resolve("hela.tsv").toString(), meta));
        final List<ProcessBuilderInfo> pbis = cmd.getBuilderDescriptor().pbis;
        assertEquals(label, CmdTransferLearning.STEP_PREDICTION, pbis.get(pbis.size() - 1).name);
        final List<ProcessBuilderInfo> deletes = pbis.subList(0, pbis.size() - 1);
        assertEquals(label, expected, deletes.stream().map(pbi -> pbi.pb.command().get(pbi.pb.command().size() - 1))
            .sorted().collect(Collectors.toList()));
        for (ProcessBuilderInfo delete : deletes) {
          assertEquals(label, "Spectral library prediction delete earlier library", delete.name);
          assertFalse(label, delete.ignoreNonZeroExit);
        }
        for (String name : beside) {
          assertTrue(label + ": deleted only when the run gets that far", Files.exists(libs.resolve(name)));
        }
      }
    }

    for (Mode mode : EVERY_MODE) {
      if (mode.isFragDiaQuant() && !mode.isLocal()) {
        continue; // the folder of chunks: aServerPredictionForFragDiaFirstDeletesTheParquetFilesLeftInItsFolder
      }
      final Path wd = tmp.newFolder().toPath();
      Files.writeString(wd.resolve("fragpipe-predicted-speclib.parquet"), "");
      Files.writeString(wd.resolve("fragpipe-predicted-speclib.tsv"), "");
      final CmdTransferLearning cmd = new CmdTransferLearning(true, wd);
      assertTrue(mode.toString(), configurePrediction(cmd, false, mode.isLocal(), mode.isFragDiaQuant(),
          mode.format(), "", meta));
      assertEquals(mode + ", the box blank", List.of(CmdTransferLearning.STEP_PREDICTION),
          cmd.getBuilderDescriptor().pbis.stream().map(pbi -> pbi.name).collect(Collectors.toList()));
    }
  }

  /** How the run refuses a folder of chunks it writes Parquet files of its own into. */
  private static String ownParquetRefusal(String text, Path chunks) {
    return SAVE_AS + " names the library " + text + ".\nOn a prediction server, the library FragDIA searches is "
        + "written as the folder " + chunks + ", one Parquet file per chunk, and FragDIA reads every Parquet file "
        + "in it as part of the library, but the run writes Parquet files of its own there.\nPlease choose "
        + "another name.";
  }

  /**
   * The box is refused when the library cannot be saved as it says: not a full path, or no path
   * here; an existing folder, but for a server's folder of chunks named with no extension; no file
   * name; a name other than a predicted library's in the output directory, though in another folder
   * in it, not one of the run's own, any name will do
   * ({@link #aLibraryInTheRunsOwnFoldersIsNamedAsFragPipeNamesAPredictedLibrary}); and on a
   * prediction server for FragDIA, a folder of chunks that is the output directory, that is a file,
   * or holds another library's Parquet files. A blank box, a file in any other place, and an
   * earlier library of the name are not.
   */
  @Test
  public void aBoxTheLibraryCannotBeSavedAsIsRefused() throws Exception {
    final Path wd = tmp.newFolder("wd").toPath();
    final Path abs = wd.toAbsolutePath().normalize();
    final Path libs = tmp.newFolder("libs").toPath().toAbsolutePath().normalize();
    for (String blank : Arrays.asList(null, "", "   ")) {
      assertNull(String.valueOf(blank), CmdTransferLearning.outputPathRefusal(wd, blank, "parquet", false, true, List.of()));
    }

    final String relative = Path.of("libs", "hela.parquet").toString();
    assertEquals(SAVE_AS + " is not a full path:\n" + relative + "\nPlease give the path from the drive or the "
            + "root folder, such as one Browse picks.",
        CmdTransferLearning.outputPathRefusal(wd, " " + relative + " ", "parquet", true, true, List.of()));
    assertTrue(CmdTransferLearning.outputPathRefusal(wd, "lib\u0000.parquet", "parquet", true, true, List.of())
        .startsWith(SAVE_AS + " is not a valid path:\nlib\u0000.parquet\n"));
    assertEquals(SAVE_AS + " names a folder:\n" + libs + "\nPlease give the name of the library file in it.",
        CmdTransferLearning.outputPathRefusal(wd, libs.toString(), "tsv", true, false, List.of()));
    assertEquals(SAVE_AS + " names no file:\n" + libs.resolve(".tsv") + "\nPlease give the name of the library file.",
        CmdTransferLearning.outputPathRefusal(wd, libs.resolve(".tsv").toString(), "parquet", true, true, List.of()));

    for (String name : List.of("library.parquet", "LIBRARY.tsv", "library", "peptide_list.parquet",
        "Peptide_List.tsv", "spectraRT.tsv", "SPECTRART.parquet", "library2.parquet", "my_library.tsv",
        "peptide_list.parquet.parquet")) {
      final String text = abs.resolve(name).toString();
      assertEquals(text, runFolderRefusal(text, abs),
          CmdTransferLearning.outputPathRefusal(wd, text, "tsv", true, false, List.of()));
      for (Path folder : List.of(abs.resolve("group1"), abs.resolve("a").resolve("b"), libs)) {
        assertNull(name, CmdTransferLearning.outputPathRefusal(wd, folder.resolve(name).toString(), "tsv", true,
            false, List.of()));
      }
    }
    assertNull(CmdTransferLearning.outputPathRefusal(wd, abs.resolve("fragpipe-predicted-speclib.parquet").toString(),
        "parquet", false, true, List.of()));

    final String fileText = libs.resolve("file.parquet").toString();
    Files.writeString(libs.resolve("file"), "");
    assertEquals(SAVE_AS + " names the library " + fileText + ".\nOn a prediction server, the library FragDIA "
            + "searches is written as the folder " + libs.resolve("file") + ", one Parquet file per chunk, but "
            + "that is a file.\nPlease choose another name, or move the file.",
        CmdTransferLearning.outputPathRefusal(wd, fileText, "parquet", false, true, List.of()));
    assertNull("FragCast writes one file", CmdTransferLearning.outputPathRefusal(wd, fileText, "parquet", true, true, List.of()));
    assertNull("DIA-NN is written one file", CmdTransferLearning.outputPathRefusal(wd, fileText, "tsv", false, false, List.of()));

    final Path chunks = Files.createDirectories(libs.resolve("hela"));
    final String hela = libs.resolve("hela.parquet").toString();
    Files.writeString(libs.resolve("hela.parquet"), "an earlier library");
    Files.writeString(chunks.resolve("hela0.parquet"), "");
    Files.writeString(chunks.resolve("notes.txt"), "");
    assertNull("an earlier library of this name is overwritten",
        CmdTransferLearning.outputPathRefusal(wd, hela, "parquet", false, true, List.of()));
    assertNull("the server's own folder, named with no extension",
        CmdTransferLearning.outputPathRefusal(wd, chunks.toString(), "parquet", false, true, List.of()));
    assertEquals(SAVE_AS + " names a folder:\n" + chunks + "\nPlease give the name of the library file in it.",
        CmdTransferLearning.outputPathRefusal(wd, chunks.toString(), "parquet", true, true, List.of()));
    assertEquals("the output directory, which the run writes Parquet files of its own into",
        ownParquetRefusal(abs.toString(), abs),
        CmdTransferLearning.outputPathRefusal(wd, abs.toString(), "parquet", false, true, List.of()));

    Files.writeString(chunks.resolve("other.parquet"), "");
    Files.createDirectories(chunks.resolve("z.PARQUET"));
    final String foreign = ", one Parquet file per chunk, and FragDIA reads every Parquet file in it as part of "
        + "the library, but it holds Parquet files of another:\nother.parquet\nz.PARQUET\nPlease choose another "
        + "name, or move them.";
    assertEquals(SAVE_AS + " names the library " + hela + ".\nOn a prediction server, the library FragDIA "
            + "searches is written as the folder " + chunks + foreign,
        CmdTransferLearning.outputPathRefusal(wd, hela, "parquet", false, true, List.of()));
    assertEquals(SAVE_AS + " names the library " + chunks + ".\nOn a prediction server, the library FragDIA "
            + "searches is written as the folder " + chunks + foreign,
        CmdTransferLearning.outputPathRefusal(wd, chunks.toString(), "parquet", false, true, List.of()));
    assertNull("FragCast writes hela.parquet beside the folder",
        CmdTransferLearning.outputPathRefusal(wd, hela, "parquet", true, true, List.of()));
  }

  /**
   * The folders the run writes Parquet files of its own into: the output directory and each
   * experiment's folder, once each, and in each MSBooster's folder and dia-quant-output.
   */
  @Test
  public void theRunWritesParquetFilesIntoItsOwnFolders() {
    final Path wd = Path.of("run").toAbsolutePath().normalize();
    final List<Path> expected = new ArrayList<>();
    for (Path root : List.of(wd, wd.resolve("exp1"))) {
      expected.addAll(List.of(root, root.resolve("MSBooster"), root.resolve("dia-quant-output")));
    }
    assertEquals(new LinkedHashSet<>(expected), CmdTransferLearning.runParquetFolders(Path.of("run"),
        List.of(Path.of("run", "exp1"), Path.of("run", "."), Path.of("run", "exp1", "..", "exp1"))));
  }

  /**
   * On a prediction server for FragDIA, a folder of chunks that is one of the run's own folders is
   * refused, empty as a fresh run finds it, however the box reaches it: the output directory, by a
   * library named after it beside it or by the folder itself, and an experiment's folder by a name
   * a library in the output directory may have, starting with fragpipe-predicted-speclib, in any
   * case where the file system ignores case. Any other folder of the run's own is in one of these,
   * where a library named after it is refused for its name first
   * ({@link #aLibraryInTheRunsOwnFoldersIsNamedAsFragPipeNamesAPredictedLibrary}). FragCast's one
   * file, and DIA-NN's, may go beside the folder, and a folder of chunks of a name of its own is
   * not refused.
   */
  @Test
  public void aFolderOfChunksTheRunWritesParquetFilesIntoIsRefused() throws Exception {
    final Path root = tmp.newFolder("proj").toPath().toAbsolutePath().normalize();
    final Path wd = Files.createDirectories(root.resolve("hela"));
    final Path exp = wd.resolve("exp1");
    final Path predictedExp = wd.resolve("fragpipe-predicted-speclib-exp");
    final List<Path> groups = List.of(exp, predictedExp);
    final boolean ignoresCase = Path.of("A").equals(Path.of("a"));
    for (Path folder : List.of(wd, predictedExp)) {
      for (String text : List.of(folder + ".parquet", folder + ".TSV", folder.toString())) {
        assertEquals(text, ownParquetRefusal(text, folder),
            CmdTransferLearning.outputPathRefusal(wd, text, "parquet", false, true, groups));
      }
      final String upper = folder.getParent().resolve(folder.getFileName().toString().toUpperCase()) + ".parquet";
      final String refusal = CmdTransferLearning.outputPathRefusal(wd, upper, "parquet", false, true, groups);
      if (ignoresCase) {
        assertEquals(upper, ownParquetRefusal(upper, Path.of(upper.replaceAll("\\.parquet$", ""))), refusal);
      } else {
        assertNull(upper, refusal);
      }
      assertNull("FragCast", CmdTransferLearning.outputPathRefusal(wd, folder + ".parquet", "parquet", true, true, groups));
      assertNull("DIA-NN", CmdTransferLearning.outputPathRefusal(wd, folder + ".parquet", "tsv", false, false, groups));
    }
    for (Path folder : List.of(exp, wd.resolve("MSBooster"), exp.resolve("MSBooster"), wd.resolve("dia-quant-output"),
        exp.resolve("dia-quant-output"))) {
      final String text = folder + ".parquet";
      assertEquals(text, runFolderRefusal(text, folder.getParent()),
          CmdTransferLearning.outputPathRefusal(wd, text, "parquet", false, true, groups));
    }
    assertNull(CmdTransferLearning.outputPathRefusal(wd, wd.resolve("fragpipe-predicted-speclib-mylib.parquet")
        .toString(), "parquet", false, true, groups));
    assertNull(CmdTransferLearning.outputPathRefusal(wd, exp.resolve("libs").resolve("exp1.parquet").toString(),
        "parquet", false, true, groups));
    assertNull("not an experiment of this run", CmdTransferLearning.outputPathRefusal(wd,
        wd.resolve("fragpipe-predicted-speclib-exp2.parquet").toString(), "parquet", false, true, groups));

    // the run, given the experiments, stops before anything is written
    final CmdTransferLearning cmd = new CmdTransferLearning(true, wd);
    final List<LcmsFileGroup> lcmsFileGroups = List.of(new LcmsFileGroup(predictedExp.getFileName().toString(),
        List.of(new InputLcmsFile(root.resolve("run.mzML"), "exp1", null, "DIA"))));
    assertFalse(configurePrediction(cmd, false, false, true, "parquet", predictedExp + ".parquet", lcmsFileGroups,
        LibraryMeta.of(trypsin(), "db.fasta")));
    assertFalse(Files.exists(wd.resolve(CmdTransferLearning.META)));
    assertTrue(configurePrediction(new CmdTransferLearning(true, wd), true, false, true, "parquet",
        wd.resolve("fragpipe-predicted-speclib-exp2.parquet").toString(), lcmsFileGroups,
        LibraryMeta.of(trypsin(), "db.fasta")));
  }

  /** How the run refuses a library in a folder of its own whose name is not a predicted library's. */
  private static String runFolderRefusal(String text, Path folder) {
    return SAVE_AS + " names the library " + text + ".\nFragPipe and the tools it runs write files of their own in "
        + folder + ", so a library there has to be named fragpipe-predicted-speclib, or a name that starts with "
        + "it.\nPlease leave the box blank, which saves the library in the output directory as "
        + "fragpipe-predicted-speclib, or choose another folder.";
  }

  /**
   * In a folder of the run's own, the output directory, an experiment's folder, or MSBooster's
   * folder or dia-quant-output in either, a library has to be named as FragPipe names a predicted
   * library, starting with fragpipe-predicted-speclib in any case: any other name, psm.tsv,
   * peptide.tsv, the empirical spectral library's and the peptides the predictor reads among them,
   * is refused, whichever backend predicts, in whichever format, for whichever engine, in any case
   * of the folder where the file system ignores case, and the run stops before anything is
   * written, dry or not. Anywhere else, another folder in the output directory included, and a
   * folder in dia-quant-output, such as plex-library, any name will do. A blank box is not checked,
   * nor the box of a run that does not predict.
   */
  @Test
  public void aLibraryInTheRunsOwnFoldersIsNamedAsFragPipeNamesAPredictedLibrary() throws Exception {
    final Path wd = tmp.newFolder("wd").toPath();
    final Path abs = wd.toAbsolutePath().normalize();
    final Path exp = abs.resolve("exp1");
    final List<Path> groups = List.of(exp);
    final List<Path> own = new ArrayList<>();
    for (Path root : List.of(abs, exp)) {
      own.addAll(List.of(root, root.resolve("MSBooster"), root.resolve("dia-quant-output")));
    }
    final List<String> refused = List.of("psm.tsv", "peptide.tsv", "library.parquet", "LIBRARY.tsv",
        "peptide_list.parquet", "spectraRT.tsv", "hela.parquet", "hela", "predicted-speclib.tsv",
        "my-fragpipe-predicted-speclib.tsv");
    final List<String> allowed = List.of("fragpipe-predicted-speclib.parquet", "fragpipe-predicted-speclib-hela.tsv",
        "FragPipe-Predicted-SpecLib_HeLa", "fragpipe-predicted-speclib2.parquet");
    for (Mode mode : EVERY_MODE) {
      for (Path folder : own) {
        for (String name : refused) {
          final String text = folder.resolve(name).toString();
          assertEquals(mode + ", " + text, runFolderRefusal(text, folder), mode.refusal(wd, text, groups));
        }
        for (String name : allowed) {
          final String text = folder.resolve(name).toString();
          assertNull(mode + ", " + text, mode.refusal(wd, text, groups));
        }
      }
      for (Path folder : List.of(abs.resolve("libs"), exp.resolve("libs"), abs.resolve("MSBooster").resolve("libs"),
          abs.resolve("exp2"), exp.resolve("dia-quant-output").resolve("plex-library"))) {
        for (String name : refused) {
          final String text = folder.resolve(name).toString();
          assertNull(mode + ", " + text, mode.refusal(wd, text, groups));
        }
      }
      for (String blank : Arrays.asList(null, "", "  ")) {
        assertNull(mode + ", \"" + blank + "\"", mode.refusal(wd, blank, groups));
      }
      final Path upper = abs.resolve("EXP1");
      final String text = upper.resolve("psm.tsv").toString();
      assertEquals(mode.toString(), Path.of("A").equals(Path.of("a")) ? runFolderRefusal(text, upper) : null,
          mode.refusal(wd, text, groups));
    }

    final List<LcmsFileGroup> lcmsFileGroups = List.of(new LcmsFileGroup("exp1",
        List.of(new InputLcmsFile(abs.resolve("run.mzML"), "exp1", null, "DIA"))));
    final String psm = exp.resolve("psm.tsv").toString();
    final ListAppender<ILoggingEvent> shown = new ListAppender<>();
    final Logger swingUtilsLog = (Logger) LoggerFactory.getLogger(SwingUtils.class);
    shown.start();
    swingUtilsLog.addAppender(shown);
    try {
      for (boolean isDryRun : List.of(false, true)) {
        for (Mode mode : EVERY_MODE) {
          final String label = (isDryRun ? "dry run, " : "") + mode;
          shown.list.clear();
          final CmdTransferLearning cmd = new CmdTransferLearning(true, wd);
          assertFalse(label, configurePrediction(cmd, isDryRun, mode.isLocal(), mode.isFragDiaQuant(), mode.format(),
              psm, lcmsFileGroups, LibraryMeta.of(trypsin(), "db.fasta")));
          assertEquals(label, List.of(SwingUtils.stripHtml(runFolderRefusal(psm, exp))), errors(shown));
          assertFalse(label, Files.exists(wd.resolve(CmdTransferLearning.META)));
          assertFalse(label, Files.exists(wd.resolve("transfer_learning_params.txt")));
        }
      }
      shown.list.clear();
      final Path credential = tmp.newFile().toPath();
      Files.writeString(credential, "http://server:8080\nKEY\n");
      final boolean wasHeadless = Fragpipe.headless;
      Fragpipe.headless = true;
      try {
        assertTrue("no prediction, no check", new CmdTransferLearning(true, tmp.newFolder().toPath()).configure(null,
            true, 8, 1, Collections.emptyMap(), false, credential.toString(), List.of(), true, false, true, "",
            TrainingFilter.DEFAULT, "", "", "tsv", psm, lcmsFileGroups, true, PredSpecLibPanel.PEPTIDES_FROM_FASTA, 2, 3,
            300, 1800, "QE", 30, "", false, "", "", "db.fasta", "rev_", LibraryMeta.of(trypsin(), "db.fasta"), false, JAR,
            null));
      } finally {
        Fragpipe.headless = wasHeadless;
      }
      assertEquals(List.of(), errors(shown));
    } finally {
      swingUtilsLog.detachAppender(shown);
    }
  }

  /** How the run refuses a library in {@code folder}, the folder of chunks a blank box writes into. */
  private static String blankChunkFolderRefusal(String text, Path folder) {
    return SAVE_AS + " names the library " + text + ".\n" + folder + " is the folder a prediction server writes "
        + "the library FragDIA searches into, one Parquet file per chunk, with this box blank, deleting the Parquet "
        + "files there first, so no library can be saved in it.\nPlease choose another folder.";
  }

  /**
   * In the output directory's fragpipe-predicted-speclib, the folder a prediction server writes
   * FragDIA's library into with the box blank, no library can be saved, whatever its name, a
   * predicted library's included, whichever backend predicts, in whichever format, for whichever
   * engine, in any case of the folder where the file system ignores case: a later run that does so
   * deletes every Parquet entry there first. The run stops before anything is written, dry or not,
   * and what an earlier prediction left there is left as it was. The box may still name the library
   * a blank box writes, beside the folder, and a folder of that name in an experiment's folder,
   * where no blank box writes, is any folder.
   */
  @Test
  public void aLibraryInTheFolderOfChunksOfABlankBoxIsRefusedWhateverItsName() throws Exception {
    final Path wd = tmp.newFolder("wd").toPath();
    final Path abs = wd.toAbsolutePath().normalize();
    final Path exp = abs.resolve("exp1");
    final List<Path> groups = List.of(exp);
    final Path folder = abs.resolve("fragpipe-predicted-speclib");
    final List<String> names = List.of("fragpipe-predicted-speclib.parquet", "fragpipe-predicted-speclib0.parquet",
        "fragpipe-predicted-speclib-hela.tsv", "hela.parquet", "hela", "psm.tsv");
    for (Mode mode : EVERY_MODE) {
      for (String name : names) {
        final String text = folder.resolve(name).toString();
        assertEquals(mode + ", " + text, blankChunkFolderRefusal(text, folder), mode.refusal(wd, text, groups));
        final String inExp = exp.resolve("fragpipe-predicted-speclib").resolve(name).toString();
        assertNull(mode + ", " + inExp, mode.refusal(wd, inExp, groups));
      }
      final Path upper = abs.resolve("FRAGPIPE-PREDICTED-SPECLIB");
      final String text = upper.resolve("hela.parquet").toString();
      assertEquals(mode.toString(), Path.of("A").equals(Path.of("a")) ? blankChunkFolderRefusal(text, upper) : null,
          mode.refusal(wd, text, groups));
      assertNull(mode.toString(), mode.refusal(wd, folder + ".parquet", groups));
    }

    final Path chunk = Files.writeString(Files.createDirectories(folder).resolve("fragpipe-predicted-speclib0.parquet"),
        "an earlier prediction's chunk");
    final String saveAs = folder.resolve("hela.parquet").toString();
    final ListAppender<ILoggingEvent> shown = new ListAppender<>();
    final Logger swingUtilsLog = (Logger) LoggerFactory.getLogger(SwingUtils.class);
    shown.start();
    swingUtilsLog.addAppender(shown);
    try {
      for (boolean isDryRun : List.of(false, true)) {
        for (Mode mode : EVERY_MODE) {
          final String label = (isDryRun ? "dry run, " : "") + mode;
          shown.list.clear();
          assertFalse(label, configurePrediction(new CmdTransferLearning(true, wd), isDryRun, mode.isLocal(),
              mode.isFragDiaQuant(), mode.format(), saveAs, LibraryMeta.of(trypsin(), "db.fasta")));
          assertEquals(label, List.of(SwingUtils.stripHtml(blankChunkFolderRefusal(saveAs, folder))), errors(shown));
          assertFalse(label, Files.exists(wd.resolve(CmdTransferLearning.META)));
          assertTrue(label, Files.exists(chunk));
        }
      }
    } finally {
      swingUtilsLog.detachAppender(shown);
    }
  }

  /** How the run refuses, on Windows, a box with a folder whose name ends in a dot or a space. */
  private static String folderNameRefusal(String text, String folderName) {
    return SAVE_AS + " names the library " + text + ".\nA folder name cannot end in a space or a dot, which Windows "
        + "drops, but \"" + folderName + "\" does.\nPlease give the folder's name without it.";
  }

  /**
   * On Windows, a box with a folder whose name ends in a dot is refused, whichever backend predicts,
   * in whichever format, for whichever engine: Windows drops the dot, so {@code <wd>.\psm.tsv} is
   * the psm.tsv an earlier run left in the output directory, though the path names another folder,
   * which the prediction would delete as an earlier library of the name. The run stops before
   * anything is written, dry or not, and that psm.tsv is left. Java refuses a space there when it
   * reads the path. Skipped elsewhere, where a dot is part of the name.
   */
  @Test
  public void aFolderNameEndingInADotIsRefusedOnWindows() throws Exception {
    Assume.assumeTrue("Windows drops a dot at the end of a folder's name", OsUtils.isWindows());
    final Path wd = tmp.newFolder("wd").toPath();
    final Path abs = wd.toAbsolutePath().normalize();
    final Path psm = Files.writeString(abs.resolve("psm.tsv"), "an earlier run's PSMs");
    final Path libs = tmp.newFolder("libs").toPath().toAbsolutePath().normalize();
    final String dotted = abs + ".\\psm.tsv";
    final Map<String, String> refused = Map.of(dotted, abs.getFileName() + ".",
        abs + "..\\fragpipe-predicted-speclib.parquet", abs.getFileName() + "..",
        libs + "\\a.\\b\\hela.parquet", "a.",
        libs + "\\a\\b...\\hela.tsv", "b...");
    for (Mode mode : EVERY_MODE) {
      for (Map.Entry<String, String> e : refused.entrySet()) {
        assertEquals(mode + ", " + e.getKey(), folderNameRefusal(e.getKey(), e.getValue()),
            mode.refusal(wd, e.getKey()));
      }
      assertTrue(mode.toString(), mode.refusal(wd, abs + " \\psm.tsv").startsWith(SAVE_AS + " is not a valid path:\n"));
      assertNull(mode.toString(), mode.refusal(wd, libs + "\\a.b\\hela.parquet"));
    }

    final ListAppender<ILoggingEvent> shown = new ListAppender<>();
    final Logger swingUtilsLog = (Logger) LoggerFactory.getLogger(SwingUtils.class);
    shown.start();
    swingUtilsLog.addAppender(shown);
    try {
      for (boolean isDryRun : List.of(false, true)) {
        for (Mode mode : EVERY_MODE) {
          final String label = (isDryRun ? "dry run, " : "") + mode;
          shown.list.clear();
          assertFalse(label, configurePrediction(new CmdTransferLearning(true, wd), isDryRun, mode.isLocal(),
              mode.isFragDiaQuant(), mode.format(), dotted, LibraryMeta.of(trypsin(), "db.fasta")));
          assertEquals(label, List.of(SwingUtils.stripHtml(folderNameRefusal(dotted, abs.getFileName() + "."))),
              errors(shown));
          assertFalse(label, Files.exists(wd.resolve(CmdTransferLearning.META)));
          assertTrue(label, Files.exists(psm));
        }
      }
    } finally {
      swingUtilsLog.detachAppender(shown);
    }
  }

  /**
   * A folder of the run's own that exists is known by another path that reaches it too, as a link
   * or a Windows junction does: a library in the output directory, or in dia-quant-output in it,
   * reached so is held to the name a predicted library has there, and on a prediction server for
   * FragDIA a folder of chunks that is the output directory is refused, whichever backend predicts,
   * in whichever format, for whichever engine. An experiment's folder that is itself a link is
   * known by the folder it reaches, and so are the run's folders in it, made yet or not. Skipped
   * where no link can be made.
   */
  @Test
  public void aFolderOfTheRunsOwnIsKnownByAnotherPathThatReachesIt() throws Exception {
    final Path wd = tmp.newFolder("wd").toPath();
    final Path abs = wd.toAbsolutePath().normalize();
    final Path quant = Files.createDirectories(abs.resolve("dia-quant-output"));
    final Path links = tmp.newFolder("links").toPath().toAbsolutePath().normalize();
    final Path data = tmp.newFolder("data").toPath().toAbsolutePath().normalize();
    final List<Path> made = new ArrayList<>();
    try {
      final Path toWd = link(links.resolve("to-wd"), abs, made);
      final Path toQuant = link(links.resolve("to-quant"), quant, made);
      final List<Path> groups = List.of(link(abs.resolve("exp1"), data, made));
      for (Mode mode : EVERY_MODE) {
        for (Path folder : List.of(toWd, toQuant)) {
          final String psm = folder.resolve("psm.tsv").toString();
          assertEquals(mode + ", " + psm, runFolderRefusal(psm, folder), mode.refusal(wd, psm));
          final String predicted = folder.resolve("fragpipe-predicted-speclib-hela.parquet").toString();
          assertNull(mode + ", " + predicted, mode.refusal(wd, predicted));
        }
        for (Path folder : List.of(data, data.resolve("MSBooster"), data.resolve("dia-quant-output"))) {
          final String text = folder.resolve("psm.tsv").toString();
          assertEquals(mode + ", " + text, runFolderRefusal(text, folder), mode.refusal(wd, text, groups));
          assertNull(mode + ", " + text, mode.refusal(wd, text));
        }
      }
      final String chunks = toWd + ".parquet";
      assertEquals(ownParquetRefusal(chunks, toWd),
          CmdTransferLearning.outputPathRefusal(wd, chunks, "parquet", false, true, List.of()));
      assertNull("FragCast writes one file beside it",
          CmdTransferLearning.outputPathRefusal(wd, chunks, "parquet", true, true, List.of()));
    } finally {
      for (Path link : made) {
        Files.deleteIfExists(link);
      }
    }
  }

  /**
   * A folder of the run's own that a fresh run has not made yet is known by another path that
   * reaches it through the folder above it that exists, as a link or a Windows junction to the
   * output directory does: a library in an experiment's folder, or in MSBooster's folder or
   * dia-quant-output in either, reached so is held to the name a predicted library has there, and
   * one in the folder of chunks a blank box writes into is refused whatever its name; on a
   * prediction server for FragDIA a folder of chunks that is an experiment's folder is refused.
   * Whichever backend predicts, in whichever format, for whichever engine, and nothing is made.
   * Skipped where no link can be made.
   */
  @Test
  public void aFolderOfTheRunsOwnNotMadeYetIsKnownByAnotherPathThatReachesIt() throws Exception {
    final Path wd = tmp.newFolder("wd").toPath();
    final Path abs = wd.toAbsolutePath().normalize();
    final Path exp = abs.resolve("exp1");
    final Path predictedExp = abs.resolve("fragpipe-predicted-speclib-exp");
    final List<Path> groups = List.of(exp, predictedExp);
    final Path links = tmp.newFolder("links").toPath().toAbsolutePath().normalize();
    final List<Path> made = new ArrayList<>();
    try {
      final Path toWd = link(links.resolve("to-wd"), abs, made);
      final Path toExp = toWd.resolve("exp1");
      final List<Path> own = new ArrayList<>(List.of(toExp, toWd.resolve("MSBooster"), toExp.resolve("MSBooster"),
          toWd.resolve("dia-quant-output"), toExp.resolve("dia-quant-output")));
      if (Path.of("A").equals(Path.of("a"))) {
        own.add(toWd.resolve("EXP1"));
      }
      for (Mode mode : EVERY_MODE) {
        for (Path folder : own) {
          final String text = folder.resolve("library.tsv").toString();
          assertEquals(mode + ", " + text, runFolderRefusal(text, folder), mode.refusal(wd, text, groups));
          final String predicted = folder.resolve("fragpipe-predicted-speclib-hela.parquet").toString();
          assertNull(mode + ", " + predicted, mode.refusal(wd, predicted, groups));
        }
        final Path blankChunks = toWd.resolve("fragpipe-predicted-speclib");
        final String inBlank = blankChunks.resolve("hela.parquet").toString();
        assertEquals(mode + ", " + inBlank, blankChunkFolderRefusal(inBlank, blankChunks),
            mode.refusal(wd, inBlank, groups));
        final String elsewhere = toWd.resolve("libs").resolve("library.tsv").toString();
        assertNull(mode + ", " + elsewhere, mode.refusal(wd, elsewhere, groups));
      }
      final String chunks = toWd.resolve("fragpipe-predicted-speclib-exp") + ".parquet";
      assertEquals(ownParquetRefusal(chunks, toWd.resolve("fragpipe-predicted-speclib-exp")),
          CmdTransferLearning.outputPathRefusal(wd, chunks, "parquet", false, true, groups));
      assertNull("FragCast writes one file beside it",
          CmdTransferLearning.outputPathRefusal(wd, chunks, "parquet", true, true, groups));
      try (Stream<Path> entries = Files.list(abs)) {
        assertEquals("nothing is made", List.of(), entries.collect(Collectors.toList()));
      }
    } finally {
      for (Path link : made) {
        Files.deleteIfExists(link);
      }
    }
  }

  /**
   * A folder of the run's own is known by a UNC path that reaches it too, whose real path Java keeps
   * as it is, as it keeps a mapped or a subst drive's: here the output directory through its drive's
   * administrative share on this computer. A library in the output directory, in an experiment's
   * folder, or in MSBooster's folder or dia-quant-output in either, reached so, made yet or not, is
   * held to the name a predicted library has there, in any case of the folder; one in the folder
   * of chunks a blank box writes into is refused whatever its name; and on a prediction server for
   * FragDIA a folder of chunks that is the output directory is refused. Whichever backend predicts,
   * in whichever format, for whichever engine, and the run stops before anything is written, dry or
   * not, the psm.tsv an earlier run left there kept. A folder in one of them, plex-library in
   * dia-quant-output included, is any folder. Skipped elsewhere than on Windows, and where the
   * share cannot be reached.
   */
  @Test
  public void aFolderOfTheRunsOwnIsKnownByAUncPathThatReachesIt() throws Exception {
    final Path wd = tmp.newFolder("wd").toPath();
    final Path abs = wd.toAbsolutePath().normalize();
    final Path exp = abs.resolve("exp1");
    Files.createDirectories(exp.resolve("dia-quant-output").resolve("plex-library"));
    final Path psm = Files.writeString(abs.resolve("psm.tsv"), "an earlier run's PSMs");
    final List<Path> groups = List.of(exp, abs.resolve("exp2"));
    final Path uncWd = unc(abs);
    final Path uncExp = uncWd.resolve("exp1");
    final Path uncExp2 = uncWd.resolve("exp2");
    // each folder of the run's own on a prediction server for FragDIA, and two in every mode below,
    // as a UNC path takes milliseconds to read
    final Mode server = new Mode(false, "parquet", true);
    for (Path folder : List.of(uncExp, uncWd.resolve("EXP1"), uncExp.resolve("dia-quant-output"),
        uncWd.resolve("MSBooster"), uncExp2, uncExp2.resolve("dia-quant-output"))) {
      final String text = folder.resolve("library.tsv").toString();
      assertEquals(text, runFolderRefusal(text, folder), server.refusal(wd, text, groups));
    }
    for (Mode mode : EVERY_MODE) {
      for (Path folder : List.of(uncWd, uncExp2.resolve("MSBooster"))) {
        final String text = folder.resolve("library.tsv").toString();
        assertEquals(mode + ", " + text, runFolderRefusal(text, folder), mode.refusal(wd, text, groups));
        final String predicted = folder.resolve("fragpipe-predicted-speclib-hela.parquet").toString();
        assertNull(mode + ", " + predicted, mode.refusal(wd, predicted, groups));
      }
      final Path blankChunks = uncWd.resolve("fragpipe-predicted-speclib");
      final String inBlank = blankChunks.resolve("hela.parquet").toString();
      assertEquals(mode + ", " + inBlank, blankChunkFolderRefusal(inBlank, blankChunks),
          mode.refusal(wd, inBlank, groups));
      for (Path folder : List.of(uncWd.resolve("libs"), uncExp.resolve("libs"),
          uncExp.resolve("dia-quant-output").resolve("plex-library"), uncWd.resolve("exp3"))) {
        final String text = folder.resolve("library.tsv").toString();
        assertNull(mode + ", " + text, mode.refusal(wd, text, groups));
      }
    }
    final String chunks = uncWd + ".parquet";
    assertEquals(ownParquetRefusal(chunks, uncWd),
        CmdTransferLearning.outputPathRefusal(wd, chunks, "parquet", false, true, groups));
    assertNull("FragCast writes one file beside it",
        CmdTransferLearning.outputPathRefusal(wd, chunks, "parquet", true, true, groups));

    final String uncPsm = uncWd.resolve("psm.tsv").toString();
    final ListAppender<ILoggingEvent> shown = new ListAppender<>();
    final Logger swingUtilsLog = (Logger) LoggerFactory.getLogger(SwingUtils.class);
    shown.start();
    swingUtilsLog.addAppender(shown);
    try {
      for (boolean isDryRun : List.of(false, true)) {
        for (Mode mode : EVERY_MODE) {
          final String label = (isDryRun ? "dry run, " : "") + mode;
          shown.list.clear();
          assertFalse(label, configurePrediction(new CmdTransferLearning(true, wd), isDryRun, mode.isLocal(),
              mode.isFragDiaQuant(), mode.format(), uncPsm, LibraryMeta.of(trypsin(), "db.fasta")));
          assertEquals(label, List.of(SwingUtils.stripHtml(runFolderRefusal(uncPsm, uncWd))), errors(shown));
          assertFalse(label, Files.exists(wd.resolve(CmdTransferLearning.META)));
          assertTrue(label, Files.exists(psm));
        }
      }
    } finally {
      swingUtilsLog.detachAppender(shown);
    }
  }

  /**
   * The UNC path that reaches {@code folder}, an existing folder on a drive of this computer,
   * through the drive's administrative share, as {@code \\localhost\C$\...} does, whose real path
   * Java keeps as it is, as it keeps a mapped or a subst drive's. The test is skipped elsewhere than
   * on Windows, and where the share cannot be reached, as without the rights to it.
   */
  static Path unc(Path folder) throws Exception {
    Assume.assumeTrue("UNC paths are Windows'", OsUtils.isWindows());
    final String text = folder.toAbsolutePath().normalize().toString();
    Assume.assumeTrue("not on a drive: " + text, text.length() > 2 && text.charAt(1) == ':');
    final Path unc = Path.of("\\\\localhost\\" + text.charAt(0) + "$" + text.substring(2));
    boolean reached;
    try {
      reached = Files.isDirectory(unc) && Files.isSameFile(unc, folder);
    } catch (IOException | SecurityException e) {
      reached = false;
    }
    Assume.assumeTrue("cannot reach " + unc, reached);
    return unc;
  }

  /**
   * Makes {@code link} reach the folder {@code target}, and adds it to {@code made}: a symbolic
   * link, or on Windows, which lets administrators and developer mode alone make one, a junction.
   * The test is skipped where neither can be made.
   */
  static Path link(Path link, Path target, List<Path> made) throws Exception {
    try {
      made.add(Files.createSymbolicLink(link, target));
      return link;
    } catch (IOException | UnsupportedOperationException e) {
      // no privilege for a symbolic link
    }
    if (OsUtils.isWindows()) {
      final Process mklink = new ProcessBuilder("cmd", "/c", "mklink", "/J", link.toString(), target.toString())
          .redirectErrorStream(true).start();
      mklink.getInputStream().readAllBytes();
      if (mklink.waitFor() == 0 && Files.isDirectory(link)) {
        made.add(link);
        return link;
      }
    }
    Assume.assumeTrue("no link can be made to " + target, false);
    return link;
  }

  /**
   * On a prediction server for FragDIA, a folder in the folder of chunks the box names whose name
   * is one of this prediction's own, as a partitioned Parquet dataset's is, is refused, not deleted
   * with this prediction's files, and the run stops before anything is written, dry or not, the
   * folder and what is in it left as they were. FragCast and DIA-NN, which write one file beside
   * the folder, do not look in it. With the box blank, the Parquet entries in the folder FragPipe
   * names itself are deleted before predicting, a folder included, as before.
   */
  @Test
  public void aFolderOfAnOwnNameInTheFolderOfChunksIsRefused() throws Exception {
    final Path wd = tmp.newFolder("wd").toPath();
    final Path libs = tmp.newFolder("libs").toPath().toAbsolutePath().normalize();
    final Path chunks = Files.createDirectories(libs.resolve("hela"));
    final Path dataset = Files.createDirectories(chunks.resolve("hela0.parquet"));
    final Path part = Files.writeString(dataset.resolve("part-0.parquet"), "");
    Files.writeString(chunks.resolve("hela1.parquet"), "");
    final String text = libs.resolve("hela.parquet").toString();
    final String intro = SAVE_AS + " names the library " + text + ".\nOn a prediction server, the library FragDIA "
        + "searches is written as the folder " + chunks + ", one Parquet file per chunk. Before predicting, the "
        + "Parquet files an earlier prediction of the name left in it are deleted, but ";
    assertEquals(intro + dataset + " is a folder.\nPlease choose another name, or move the folder.",
        CmdTransferLearning.outputPathRefusal(wd, text, "parquet", false, true, List.of()));
    assertNull("FragCast", CmdTransferLearning.outputPathRefusal(wd, text, "parquet", true, true, List.of()));
    assertNull("DIA-NN", CmdTransferLearning.outputPathRefusal(wd, text, "tsv", false, false, List.of()));
    final Path footer = Files.createDirectories(chunks.resolve("hela2.parquet.footer.parquet"));
    assertEquals(intro + dataset + " and " + footer + " are folders.\nPlease choose another name, or move the "
        + "folders.", CmdTransferLearning.outputPathRefusal(wd, text, "parquet", false, true, List.of()));

    for (boolean isDryRun : List.of(false, true)) {
      final String label = isDryRun ? "dry run" : "run";
      assertFalse(label, configurePrediction(new CmdTransferLearning(true, wd), isDryRun, false, true, "parquet", text,
          LibraryMeta.of(trypsin(), "db.fasta")));
      assertFalse(label, Files.exists(wd.resolve(CmdTransferLearning.META)));
      assertTrue(label, Files.exists(part));
    }

    final Path blankDataset = Files.createDirectories(wd.resolve("fragpipe-predicted-speclib")
        .resolve("fragpipe-predicted-speclib0.parquet"));
    final List<ProcessBuilderInfo> pbis = configuredPrediction(wd, false, true);
    assertEquals(List.of(blankDataset.toAbsolutePath().normalize().toString()), pbis.subList(0, pbis.size() - 1)
        .stream().map(pbi -> pbi.pb.command().get(pbi.pb.command().size() - 1)).collect(Collectors.toList()));
  }

  /**
   * With "Save library as" naming the library the Transfer Learning panel trains on, which the
   * prediction step deletes before predicting as an earlier library of the name, the step that reads
   * it runs before every delete step, and every delete step before the predictor, so that the
   * library is read before it is deleted: whichever backend, in whichever format, for whichever
   * engine. On this computer the trainer reads it; for a prediction server, the step that copies it
   * to {@value CmdTransferLearning#SERVER_TRAINING_LIBRARY}, which the trainer uploads.
   */
  @Test
  public void theTrainingLibraryIsReadBeforeThePredictionDeletesIt() throws Exception {
    final Path libs = tmp.newFolder("libs").toPath().toAbsolutePath().normalize();
    final Path training = Files.writeString(libs.resolve("hela.tsv"), "the library trained on");
    Files.writeString(libs.resolve("hela.parquet"), "an earlier library");
    final Path credential = tmp.newFile().toPath();
    Files.writeString(credential, "http://server:8080\nKEY\n");
    final boolean wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    try {
      for (Mode mode : EVERY_MODE) {
        final String label = mode.toString();
        final Path wd = tmp.newFolder().toPath();
        final CmdTransferLearning cmd = new CmdTransferLearning(true, wd);
        assertTrue(label, cmd.configure(null, false, 8, 1, Collections.emptyMap(), mode.isLocal(),
            mode.isLocal() ? "" : credential.toString(), List.of(), true, true, true, training.toString(),
            TrainingFilter.DEFAULT, "", "", mode.format(), training.toString(), List.of(), mode.isFragDiaQuant(),
            PredSpecLibPanel.PEPTIDES_FROM_FASTA, 2, 3, 300, 1800, "QE", 30, "", false, "", "", "db.fasta", "rev_",
            LibraryMeta.of(trypsin(), "db.fasta"), false, JAR, null));
        final List<ProcessBuilderInfo> pbis = cmd.getBuilderDescriptor().pbis;
        final List<String> names = pbis.stream().map(pbi -> pbi.name).collect(Collectors.toList());
        final int trainer = names.indexOf(CmdTransferLearning.STEP_TRAINING);
        final int predictor = names.indexOf(CmdTransferLearning.STEP_PREDICTION);
        final int reader = mode.isLocal() ? trainer
            : names.indexOf(CmdTransferLearning.NAME + " write " + CmdTransferLearning.SERVER_TRAINING_LIBRARY);
        assertTrue(label + ": " + names, 0 <= reader && reader <= trainer && predictor >= 0);
        if (mode.isLocal()) {
          assertEquals(label, training.toString(), valueOf("--library", pbis.get(trainer).pb.command()));
        } else {
          final List<String> copy = pbis.get(reader).pb.command();
          assertEquals(label, training.toString(), copy.get(copy.indexOf(LibraryToTsv.class.getCanonicalName()) + 1));
          assertEquals(label, CmdTransferLearning.serverTrainingLibrary(wd).toString(),
              valueOf("--library", pbis.get(trainer).pb.command()));
        }
        final List<String> deleted = new ArrayList<>();
        for (int i = 0; i < pbis.size(); i++) {
          if (names.get(i).equals("Spectral library prediction delete earlier library")) {
            assertTrue(label + ": " + names, trainer < i && i < predictor);
            final List<String> command = pbis.get(i).pb.command();
            deleted.add(command.get(command.size() - 1));
          }
        }
        assertTrue(label + ": " + deleted, deleted.contains(training.toString()));
        assertTrue(label, Files.exists(training));
      }
    } finally {
      Fragpipe.headless = wasHeadless;
    }
  }

  /**
   * A file name of dots alone names no file. On a prediction server for FragDIA, a name ending in a
   * space or a dot names no folder of chunks, refused before anything resolves it, which would
   * throw on the space; FragCast and DIA-NN write a file of that name.
   */
  @Test
  public void aNameNoFolderOfChunksCanHaveIsRefused() throws Exception {
    final Path wd = tmp.newFolder("wd").toPath();
    final Path libs = tmp.newFolder("libs").toPath().toAbsolutePath().normalize();
    for (String name : List.of("..parquet", "...parquet", "...tsv")) {
      final String text = libs.resolve(name).toString();
      for (boolean isLocal : List.of(true, false)) {
        assertEquals(text, SAVE_AS + " names no file:\n" + text + "\nPlease give the name of the library file.",
            CmdTransferLearning.outputPathRefusal(wd, text, "parquet", isLocal, true, List.of()));
      }
    }
    for (String name : List.of("hela .parquet", "hela..parquet", "hela. .tsv")) {
      final String text = libs.resolve(name).toString();
      final String stem = name.replaceAll("\\.(tsv|parquet)$", "");
      assertEquals(text, SAVE_AS + " names the library " + text + ".\nOn a prediction server, the library FragDIA "
              + "searches is written as a folder named \"" + stem + "\", one Parquet file per chunk, but a folder "
              + "name cannot end in a space or a dot.\nPlease choose another name.",
          CmdTransferLearning.outputPathRefusal(wd, text, "parquet", false, true, List.of()));
      assertNull(text, CmdTransferLearning.outputPathRefusal(wd, text, "parquet", true, true, List.of()));
      assertNull(text, CmdTransferLearning.outputPathRefusal(wd, text, "tsv", false, false, List.of()));
    }
  }

  /**
   * Without FragDIA, a prediction server leaves a Parquet library of more than 500,000 peptides as
   * one file per chunk beside where the one file would be, which the run log says too, with the box
   * blank or not; one file in TSV, or from FragCast, is the file alone.
   */
  @Test
  public void theRunLogSaysWhereAServerLeavesItsChunksWithoutFragDia() throws Exception {
    final Path libs = tmp.newFolder("libs").toPath().toAbsolutePath().normalize();
    final String typed = libs.resolve("hela.tsv").toString();
    final LibraryMeta meta = LibraryMeta.of(trypsin(), "db.fasta");
    final Path wd = tmp.newFolder().toPath();
    final Path abs = wd.toAbsolutePath().normalize();

    final CmdTransferLearning named = new CmdTransferLearning(true, wd);
    assertTrue(configurePrediction(named, true, false, false, "parquet", typed, meta));
    assertEquals("Spectral library prediction writes the predicted library to " + libs.resolve("hela.parquet")
        + "; a prediction server writes a library of more than 500,000 peptides as one Parquet file per chunk in "
        + libs + " instead, hela0.parquet, hela1.parquet and so on.", named.libraryNote());

    final CmdTransferLearning blank = new CmdTransferLearning(true, wd);
    assertTrue(configurePrediction(blank, true, false, false, "parquet", "", meta));
    assertEquals("Spectral library prediction writes the predicted library to "
        + abs.resolve("fragpipe-predicted-speclib.parquet") + "; a prediction server writes a library of more "
        + "than 500,000 peptides as one Parquet file per chunk in " + abs + " instead, "
        + "fragpipe-predicted-speclib0.parquet, fragpipe-predicted-speclib1.parquet and so on.", blank.libraryNote());

    final CmdTransferLearning tsv = new CmdTransferLearning(true, wd);
    assertTrue(configurePrediction(tsv, true, false, false, "tsv", typed, meta));
    assertEquals("Spectral library prediction writes the predicted library to " + libs.resolve("hela.tsv") + ".",
        tsv.libraryNote());

    final CmdTransferLearning local = new CmdTransferLearning(true, wd);
    assertTrue(configurePrediction(local, true, true, false, "parquet", typed, meta));
    assertEquals("Spectral library prediction writes the predicted library to " + libs.resolve("hela.parquet") + ".",
        local.libraryNote());
  }

  /**
   * A refused box stops the run before anything is written, dry or not, with the refusal shown;
   * a run that does not predict does not look at it, and a dry run that predicts into a folder that
   * does not exist yet makes none.
   */
  @Test
  public void aRefusedBoxStopsTheRunBeforeAnythingIsWritten() throws Exception {
    final Path libs = tmp.newFolder("libs").toPath().toAbsolutePath().normalize();
    Files.writeString(Files.createDirectories(libs.resolve("hela")).resolve("other.parquet"), "");
    final Path folder = Files.createDirectories(libs.resolve("folder.parquet"));
    final ListAppender<ILoggingEvent> shown = new ListAppender<>();
    final Logger swingUtilsLog = (Logger) LoggerFactory.getLogger(SwingUtils.class);
    shown.start();
    swingUtilsLog.addAppender(shown);
    try {
      for (boolean isDryRun : List.of(false, true)) {
        final Path wd = tmp.newFolder().toPath();
        for (String text : List.of("hela.parquet", wd.toAbsolutePath().normalize().resolve("library.parquet").toString(),
            folder.toString(), libs.resolve("hela.parquet").toString(), wd.toAbsolutePath().normalize() + ".parquet")) {
          final String label = (isDryRun ? "dry run, " : "") + text;
          shown.list.clear();
          final CmdTransferLearning cmd = new CmdTransferLearning(true, wd);
          assertFalse(label, configurePrediction(cmd, isDryRun, false, true, "parquet", text,
              LibraryMeta.of(trypsin(), "db.fasta")));
          assertEquals(label, List.of(SwingUtils.stripHtml(
              CmdTransferLearning.outputPathRefusal(wd, text, "parquet", false, true, List.of()))), errors(shown));
          assertThrows(label, IllegalStateException.class, cmd::getBuilderDescriptor);
          assertFalse(label, Files.exists(wd.resolve("transfer_learning_params.txt")));
          assertFalse(label, Files.exists(wd.resolve(CmdTransferLearning.META)));
          assertEquals(label, "", cmd.libraryNote());
        }
      }

      final Path trainingWd = tmp.newFolder().toPath();
      final Path credential = tmp.newFile().toPath();
      Files.writeString(credential, "http://server:8080\nKEY\n");
      shown.list.clear();
      final boolean wasHeadless = Fragpipe.headless;
      Fragpipe.headless = true;
      try {
        assertTrue("no prediction, no check", new CmdTransferLearning(true, trainingWd).configure(null, false, 8, 1,
            Collections.emptyMap(), false, credential.toString(), List.of(), true, false, true, "", TrainingFilter.DEFAULT, "",
            "", "tsv", "hela.parquet", List.of(), true, PredSpecLibPanel.PEPTIDES_FROM_FASTA, 2, 3, 300, 1800, "QE", 30, "",
            false, "", "", "db.fasta", "rev_", LibraryMeta.of(trypsin(), "db.fasta"), false, JAR, null));
      } finally {
        Fragpipe.headless = wasHeadless;
      }
      assertEquals(List.of(), errors(shown));
    } finally {
      swingUtilsLog.detachAppender(shown);
    }

    final Path notMade = libs.resolve("new").resolve("hela.parquet");
    final Path wd = tmp.newFolder().toPath();
    for (boolean isLocal : List.of(true, false)) {
      final CmdTransferLearning cmd = new CmdTransferLearning(true, wd);
      assertTrue(configurePrediction(cmd, true, isLocal, true, "parquet", notMade.toString(),
          LibraryMeta.of(trypsin(), "db.fasta")));
      assertFalse(Files.exists(notMade.getParent()));
    }
  }

  /** Trypsin, cutting after K or R but not before P. */
  private static MsfraggerParams trypsin() {
    final MsfraggerParams params = new MsfraggerParams();
    params.getProps().setProp(MsfraggerParams.PROP_search_enzyme_name_1, "trypsin");
    params.getProps().setProp(MsfraggerParams.PROP_search_enzyme_nocut_1, "P");
    return params;
  }

  /** The value after {@code option}. */
  private static String valueOf(String option, List<String> cmd) {
    final int i = cmd.indexOf(option);
    assertTrue(option + " in " + cmd, i >= 0 && i + 1 < cmd.size());
    return cmd.get(i + 1);
  }

  @Test
  public void plusOffersNoServerOnAnUnsupportedOs() {
    // FragPipePlus has no prediction server to fall back on, so there is nothing to suggest
    assertEquals("FragCast is only supported on Windows and Linux.",
        CmdTransferLearning.unsupportedOsMessage(Edition.FRAGPIPEPLUS));
  }
}
