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

import org.jooq.lambda.Seq;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.fragpipe.tools.fragcast.FragCast;
import org.nesvilab.fragpipe.tools.fragspeclib.LibraryToTsv;
import org.nesvilab.fragpipe.tools.fragspeclib.TrainingFilter;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModSyntax;
import org.nesvilab.fragpipe.tools.transferlearning.PredSpecLibPanel;
import org.nesvilab.fragpipe.tools.transferlearning.PredictionServerPanel;
import org.nesvilab.fragpipe.tools.transferlearning.TransferLearningPanel;
import org.nesvilab.utils.OsUtils;
import org.nesvilab.utils.SwingUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.awt.*;
import java.io.BufferedWriter;
import java.io.IOException;
import java.math.BigDecimal;
import java.nio.file.Files;
import java.nio.file.InvalidPathException;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.*;
import java.util.List;
import java.util.Map.Entry;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;

public class CmdTransferLearning extends CmdBase {

  private static final Logger log = LoggerFactory.getLogger(CmdTransferLearning.class);
  /** AlphaPeptDeep on a prediction server: reached when the Config tab's checkbox selects one. */
  private static final String JAR_MSBOOSTER_TRAINER = "transferlearn.Trainer";
  private static final String JAR_MSBOOSTER_PREDICTOR = "transferlearn.Predictor";
  /** FragCast on this machine: the default, used unless the Config tab's checkbox selects a prediction server. */
  private static final String MSBOOSTER_FRAGCAST_TRAINER = "transferlearn.FragCastLocalWorkflow";
  private static final String MSBOOSTER_FRAGCAST_PREDICTOR = "transferlearn.FragCastPredictor";
  /** Stem of the model zip a training step writes and a prediction step reads back. */
  public static final String MODEL_BASENAME = "fragpipe-transfer-learning-model";
  /** The extension of a model zip, which "Save model as (optional)" replaces in any case. */
  private static final Pattern MODEL_EXTENSION = Pattern.compile("\\.zip$", Pattern.CASE_INSENSITIVE);
  private static final Pattern pattern1 = Pattern.compile("\\.pepXML$");
  private static final Pattern pattern2 = Pattern.compile("_rank[0-9]+\\.pepXML$");

  public static String NAME = "Transfer Learning";
  /** The training step's name; Stop matches it exactly to cancel the job on a prediction server. */
  public static final String STEP_TRAINING = NAME + " training";
  /**
   * The prediction step's name; Stop matches it exactly to cancel the job on a prediction server. It
   * runs whenever Predicted Library is checked, with or without transfer learning, so it is
   * not named after this command.
   */
  public static final String STEP_PREDICTION = "Spectral library prediction";
  private static final String STEP_DELETE_EARLIER_LIBRARY = STEP_PREDICTION + " delete earlier library";
  /** The step that deletes the model an earlier run's training left, just before the trainer runs. */
  private static final String STEP_DELETE_EARLIER_MODEL = STEP_TRAINING + " delete earlier model";
  /**
   * The step that deletes the model an earlier run saved where "Save model as (optional)" names, just before the
   * trainer runs.
   */
  static final String STEP_DELETE_EARLIER_SAVED_MODEL = STEP_TRAINING + " delete earlier saved model";
  /** The step that copies the model training wrote into the work directory to where "Save model as (optional)" names. */
  static final String STEP_SAVE_MODEL = STEP_TRAINING + " save model";
  /**
   * The step that counts what FragCast on this computer would train on in this run's empirical
   * spectral library, and stops the run before the trainer when that is too few ({@link LibraryToTsv#check}).
   */
  private static final String STEP_CHECK_EMP_LIB = NAME + " check " + CmdFragSpecLib.LIBRARY_PARQUET;
  /** Dialog titles: a check either step makes is titled after the backend that fails it. */
  private static final String TITLE_FRAGCAST = "FragCast error";
  private static final String TITLE_SERVER = "Prediction server error";
  private static final String TITLE_TRAINING = NAME + " error";
  private static final String TITLE_PREDICTION = STEP_PREDICTION + " error";
  /**
   * The parameter-file keys that carry a panel's Cmd line opts to MSBooster, which appends them to
   * the FragCast commands of that step only: every fine-tune, or the build-library.
   */
  static final String KEY_FINE_TUNE_CMD_OPTS = "FragCastFineTuneCmdOpts";
  static final String KEY_LIBRARY_CMD_OPTS = "FragCastLibraryCmdOpts";
  /**
   * The parameter-file key that carries the site probability of the Transfer Learning panel's
   * {@link TrainingFilter} to MSBooster, which hands every fine-tune of FragCast
   * {@code --min-site-prob}: written whenever FragCast on this computer trains, whatever the library
   * ({@link #trainingFilterParams}). FragCast leaves the in-source fragments out without being told.
   */
  static final String KEY_MIN_SITE_PROB = "FragCastMinSiteProb";
  /**
   * The parameter-file key that carries FragPipe's decoy tag to MSBooster, which hands it to every
   * fine-tune of FragCast as {@code --decoy-prefix}, so that FragCast leaves out the decoys of the
   * library it trains on by the tag the run's database has, not by its own {@code rev_}: written
   * whenever FragCast on this computer trains, whatever the library ({@link #decoyPrefixParams}).
   * It is MSBooster's own key for the decoy tag, so an MSBooster that does not hand it to FragCast
   * still takes it.
   */
  static final String KEY_DECOY_PREFIX = "decoyPrefix";
  /**
   * The TSV library a prediction server trains on, which FragPipe writes into the work directory
   * just before training, with the terminal markers of its modified sequences written as '_' and
   * each mass without its '+', as the server reads them ({@link LibraryToTsv#trainingNotation}).
   * When training uses this run's empirical spectral library, it is
   * {@value CmdFragSpecLib#LIBRARY_PARQUET} in TSV, with the columns of
   * {@value CmdFragSpecLib#LIBRARY_TSV}, less the decoys and the precursors the Transfer Learning
   * panel's {@link TrainingFilter} leaves out ({@link LibraryToTsv}); when a TSV library is named on
   * the Transfer Learning panel, as an earlier run's {@value CmdFragSpecLib#LIBRARY_TSV}, it is a
   * copy of that library ({@link LibraryToTsv#copyForTraining}).
   */
  public static final String SERVER_TRAINING_LIBRARY = "transfer_learning_library.tsv";

  public static class Credential {
    public final String url;
    public final String apiKey;
    
    public Credential(String url, String apiKey) {
      this.url = url;
      this.apiKey = apiKey;
    }
  }

  public static Credential parseCredential(String credentialPath) throws Exception {
    List<String> lines = Files.readAllLines(Paths.get(credentialPath));
    List<String> nonEmptyLines = new ArrayList<>();
    for (String line : lines) {
      if (!line.trim().isEmpty()) {
        nonEmptyLines.add(line.trim());
      }
    }
    
    String url = null;
    String apiKey = null;
    
    if (nonEmptyLines.size() > 0) {
      url = nonEmptyLines.get(0);
      // Handle BOM (Byte Order Mark) which might be present in Windows files
      if (url.startsWith("\uFEFF")) {
        url = url.substring(1);
      }
    }
    if (nonEmptyLines.size() > 1) {
      apiKey = nonEmptyLines.get(1);
    }
    
    return new Credential(url, apiKey);
  }


  /**
   * Basename of the predicted library when the Predicted Library panel's "Save library as
   * (optional)" is blank ({@link PredictedLibrary}).
   */
  public static final String SPECLIB_BASENAME = "fragpipe-predicted-speclib";

  /**
   * The library metadata ({@link LibraryMeta}) the predictor is handed with {@code --meta}, written
   * into the work directory and left there after the run, wherever the library goes. It holds the
   * pairs of {@link LibraryMeta#of}, for FragCast on this computer the notation of its modified
   * sequences ({@link #NOTATION_KEY}), and then {@link PredictedLibrary#FOOTER}, which marks the
   * library as predicted ({@link #predictorMeta}).
   */
  public static final String META = "fragcast.meta";

  /**
   * The footer key that records the notation of the modified sequences of the library FragCast
   * predicts on this computer ({@link LibraryMeta#MODIFIED_SEQUENCE_FORMAT}), after the pairs of
   * {@link LibraryMeta#of} ({@link #predictorMeta}). FragCast is not told it: it is the notation the
   * FragCast FragPipe runs writes, an 'n' or a 'c' before a terminal modification and a mass signed
   * with 4 decimals ({@code n[+123.4567]PEPTIDEK}), where FragCast 0.6.0 and older wrote a terminal
   * modification with no marker and a mass unsigned, and its library's footer records none. The 'c'
   * before a C-terminal modification also needs the MSBooster FragPipe runs, which hands FragCast
   * the peptides with the pin's own n[...] and c[...] markers. A prediction server is not handed it.
   */
  static final String NOTATION_KEY = "fragcast.modified-sequence-format";

  /**
   * The library metadata the predictor is handed in {@value #META}: {@code libraryMeta}, then for
   * FragCast on this computer the notation of its modified sequences ({@link #NOTATION_KEY}), and
   * then {@link PredictedLibrary#FOOTER}, which marks the library as predicted.
   */
  static LibraryMeta predictorMeta(LibraryMeta libraryMeta, boolean isLocal) {
    final LibraryMeta meta = isLocal
        ? libraryMeta.and(Map.of(NOTATION_KEY, LibraryMeta.MODIFIED_SEQUENCE_FORMAT)) : libraryMeta;
    return meta.and(PredictedLibrary.FOOTER);
  }

  /**
   * Why prediction on this computer runs again in a resumed run, given {@code library}, the Parquet
   * library FragCast predicted in an earlier run, where this run writes it ({@link PredictedLibrary}:
   * the work directory, or the path in "Save library as"), or null when it need
   * not: it is not there, its footer cannot be read, or it records its modified sequences in another
   * notation than FragCast writes ({@link #NOTATION_KEY}), or in none, as when an older FragCast
   * predicted it.
   */
  static String predictionAgainReason(Path library) {
    if (!Files.isReadable(library)) {
      return "the earlier run did not write " + library + ", which this run reads";
    }
    final Map<String, String> recorded;
    try {
      recorded = LibraryMeta.footer(library);
    } catch (IOException | RuntimeException e) {
      return "the footer of " + library + ", which records the notation of its modified sequences, cannot "
          + "be read (" + (e.getMessage() == null ? e.toString() : e.getMessage()) + ")";
    }
    final String notation = recorded.get(NOTATION_KEY);
    if (notation == null) {
      return library + " records no notation of its modified sequences, as when an older FragCast "
          + "predicted it, which marked no terminal modification and wrote a mass unsigned, as "
          + "[123.4567]PEPTIDEK, where FragCast now writes n[+123.4567]PEPTIDEK";
    }
    return notation.equals(LibraryMeta.MODIFIED_SEQUENCE_FORMAT) ? null : library
        + " records its modified sequences in notation " + (notation.isEmpty() ? "(none)" : notation)
        + ", where FragCast now writes notation " + LibraryMeta.MODIFIED_SEQUENCE_FORMAT;
  }

  private String runAgainReason = "";

  /**
   * The file extension MSBooster gives a predicted library in {@code outputFormat}, or null if it
   * writes no library in that format.
   *
   * <p>The two the panel offers happen to be named after their own extensions, but that is
   * MSBooster's choice rather than a rule, so the mapping is stated here instead of assumed. Any
   * other format - {@code mgf}, which no DIA engine could read as a library, or {@code speclib}
   * from an older workflow, which MSBooster no longer writes - maps to nothing, and the caller
   * stops.
   */
  public static String speclibExtension(String outputFormat) {
    if (outputFormat == null) {
      return null;
    }
    switch (outputFormat.toLowerCase()) {
      case "tsv":
        return ".tsv";
      case "parquet":
        return ".parquet";
      default:
        return null;
    }
  }

  /** The output format of a predicted library whose footer carries the digestion rule. */
  public static final String FORMAT_PARQUET = "parquet";

  /** The output format a prediction server always writes as one file. */
  public static final String FORMAT_TSV = "tsv";

  /**
   * The format the prediction step writes the predicted library in. Parquet whenever FragDIA
   * quantifies, since FragDIA takes the digestion rule from a Parquet library's footer and a TSV
   * library carries none. TSV when DIA-NN quantifies a library a prediction server predicts: the
   * server writes a Parquet library of more than 500,000 peptides as several files
   * ({@link PredictedLibrary#intoChunkFolder}), which DIA-NN cannot read, but appends every chunk to
   * one TSV. Otherwise the Predicted Library panel's choice. The library's extension is this
   * format's, whatever "Save library as" says ({@link PredictedLibrary}).
   */
  public static String predictedLibraryFormat(String panelFormat, boolean isFragDiaQuant,
      boolean isDiannQuant, boolean isLocal) {
    if (isFragDiaQuant) {
      return FORMAT_PARQUET;
    }
    return isDiannQuant && !isLocal ? FORMAT_TSV : panelFormat;
  }

  /**
   * Whether the prediction writes a folder of chunks ({@link PredictedLibrary#intoChunkFolder})
   * instead of one file: on a prediction server when FragDIA quantifies. MSBooster's server
   * predictor splits a peptide list of more than 500,000 peptides, as a whole-proteome digest is,
   * into chunks, and leaves each as {@code <basename><i>.parquet}, every one with the same footer,
   * unless it merges them, which takes as much memory as the whole library; a single chunk is
   * written as {@code <basename>.parquet}. FragDIA reads every Parquet file directly in a folder as
   * one library, so the folder holds this prediction's files only: the Parquet files an earlier one
   * left in it are deleted first ({@link PredictedLibrary#filesToDelete}). FragCast writes one file
   * whatever the number of peptides, and DIA-NN cannot read a folder.
   */
  static boolean predictsIntoFolder(boolean isLocal, boolean isFragDiaQuant) {
    return !isLocal && isFragDiaQuant;
  }

  /**
   * The run's own folders, which this run, or a tool it runs, writes files of its own directly
   * into, Parquet files among them: the output directory, where MSFragger's digest writes
   * {@code peptide_list.parquet}, FragCast's predictor reads {@code spectraRT.tsv} and the server
   * predictor writes its input, {@code spectraRT<i>.parquet}; each experiment's folder, the output
   * directory itself for an experiment with no name, where FragSpecLib writes
   * {@value CmdFragSpecLib#LIBRARY_PARQUET} and {@value CmdFragSpecLib#LIBRARY_TSV}, which FragPipe
   * tells apart from any other library only by that path ({@link CmdFragSpecLib#isEmpLib}), and
   * Philosopher writes psm.tsv, peptide.tsv and its filter's {@code peptide_target_decoy.parquet};
   * and in each of these, MSBooster's folder ({@link CmdMSBooster#outputDir}), where it writes the
   * Screened PredLib's peptides and the predictions it rescores with,
   * and {@value CmdFragDia#OUTPUT_DIR}, where FragDIA and DIA-NN write their reports. A library
   * saved in one of them has to be named as FragPipe names a predicted library; a
   * prediction server's folder of chunks for FragDIA cannot be one of them, as FragDIA would read
   * the run's Parquet files there as part of the library ({@link #outputPathRefusal}). Named whether
   * or not this run writes them, as a fresh run's folder holds none of its files yet; absolute and
   * normalized.
   *
   * @param groupDirs the experiments' folders ({@link LcmsFileGroup#outputDir})
   */
  static Set<Path> runParquetFolders(Path wd, Collection<Path> groupDirs) {
    final Set<Path> folders = new LinkedHashSet<>();
    for (Path root : runRoots(wd, groupDirs)) {
      folders.add(root);
      folders.add(root.resolve(CmdMSBooster.OUTPUT_DIR));
      folders.add(root.resolve(CmdFragDia.OUTPUT_DIR));
    }
    return folders;
  }

  /** The output directory and each experiment's folder, once each; absolute and normalized. */
  private static Set<Path> runRoots(Path wd, Collection<Path> groupDirs) {
    final Set<Path> roots = new LinkedHashSet<>();
    roots.add(wd.toAbsolutePath().normalize());
    for (Path groupDir : groupDirs) {
      roots.add(groupDir.toAbsolutePath().normalize());
    }
    return roots;
  }

  /**
   * Whether {@code folder} is one of {@code folders}: the same path, in any case on Windows; the
   * same real path ({@link PredictedLibrary#realPath}), which tells the same folder by another path,
   * as a link, a Windows junction or a short name reaches it, whether it exists yet or not: a fresh
   * run's folder not made yet is reached through the folder above it that exists; or, for a UNC
   * path, a mapped drive or a subst drive, which keep their real paths, the same folder by what the
   * file system says it is ({@link PredictedLibrary.SameFiles}), made yet or not likewise. Each is
   * asked only when the one before does not tell. A path that cannot be resolved or read so is told
   * by its text alone.
   *
   * @param folder absolute and normalized, as {@link PredictedLibrary} resolves it
   * @param folders the run's own, absolute and normalized, as {@link #runParquetFolders} names them
   * @param realPaths the real paths of this check
   */
  static boolean isAmongFolders(Path folder, Collection<Path> folders, RealPaths realPaths) {
    if (folders.contains(folder)) {
      return true;
    }
    final Path real = realPaths.of(folder);
    return folders.stream().anyMatch(own -> real.equals(realPaths.ofOwn(own)))
        || folders.stream().anyMatch(own -> realPaths.areSame(folder, own));
  }

  /**
   * The real paths ({@link PredictedLibrary#realPath}) one check of the box compares, each worked
   * out once. The box's folders and the output directory are resolved in full. A folder of the
   * run's own in the output directory is worked out from the real path of the folder above it, with
   * its name added as FragPipe gives it, unless it is a link or a Windows junction, which is
   * resolved in full. That is its real path in full, but for the case of the name, which Windows
   * ignores, and a short name, which FragPipe never gives. So a run of hundreds of experiments reads
   * one attribute of each of its folders, rather than every name on the path of each, which takes
   * seconds even on a local disk. Whether the box's folder is one of them by what the file system
   * says it is ({@link #areSame}) is told from the same attributes, read once, so that only a
   * folder with the creation time of the box's is opened.
   */
  static final class RealPaths {

    private final Path wd;
    private final Map<Path, Path> full = new HashMap<>();
    private final Map<Path, Path> own = new HashMap<>();
    private final PredictedLibrary.SameFiles sameFiles = new PredictedLibrary.SameFiles();

    /** @param wd the output directory */
    RealPaths(Path wd) {
      this.wd = wd.toAbsolutePath().normalize();
    }

    /** The real path of {@code path}, absolute and normalized, resolved in full. */
    Path of(Path path) {
      Path real = full.get(path);
      if (real == null) {
        real = PredictedLibrary.realPath(path);
        full.put(path, real);
      }
      return real;
    }

    /** The real path of {@code folder}, one of the run's own, absolute and normalized. */
    Path ofOwn(Path folder) {
      Path real = own.get(folder);
      if (real == null) {
        final Path parent = folder.getParent();
        // a link, a junction or another reparse point, read once with the attributes areSame
        // compares; one not there or not readable is not, so that the folder above it decides
        real = parent == null || folder.equals(wd) || !folder.startsWith(wd)
            || sameFiles.isLink(folder) ? of(folder) : ofOwn(parent).resolve(folder.getFileName());
        own.put(folder, real);
      }
      return real;
    }

    /**
     * Whether {@code folder} and {@code own}, a folder of the run's own, both absolute and
     * normalized, reach the same folder, made yet or not, by what the file system says they are
     * ({@link PredictedLibrary.SameFiles}).
     */
    boolean areSame(Path folder, Path own) {
      return sameFiles.areSame(folder, own);
    }
  }

  /**
   * Why the Predicted Library panel's "Save library as" stops the run, or null when the library can
   * be written there, as {@link PredictedLibrary} resolves it. A blank box writes into the work
   * directory as it always did, and is not checked. The run is refused for a path that is not
   * absolute, or not a path here; one that names no file; on Windows, one with a folder whose name
   * ends in a dot or a space, which Windows drops, so that the folder written would not be the
   * folder checked; one that names an existing folder, other than the folder of a prediction
   * server's chunks that a name with no extension names; one whose {@code <stem>.parquet} or
   * {@code <stem>.tsv} in its folder is a folder, whatever the backend, the format and the engine,
   * as the run deletes an earlier library of the name there before predicting but not a folder
   * ({@link PredictedLibrary#siblingLibraries}); one in
   * {@code <wd>/}{@value #SPECLIB_BASENAME}, the folder a prediction server writes FragDIA's
   * library into with the box blank, emptying it of every Parquet entry first
   * ({@link PredictedLibrary#filesToDelete}), whatever its name; one in another folder of the run's
   * own ({@link #runParquetFolders}) whose name does not start with {@value #SPECLIB_BASENAME}, in
   * any case, as FragPipe and the tools it runs write files of their own there, which a library of
   * another name could be one of, though anywhere else, other folders in the output directory
   * included, any name will do; and, on a prediction server when FragDIA quantifies, a folder of
   * chunks whose name ends in a space or a dot, that is a folder of the run's own, that is a file,
   * that holds Parquet files of another library, all of which FragDIA would search as part of this
   * one, or that holds a folder named as one of this prediction's own files, which the run does not
   * delete ({@link PredictedLibrary#ownFolders}). Each of these folders is known by its path, or by
   * any other path that reaches it as a link, a Windows junction, a UNC path, a mapped drive or a
   * subst drive does, made yet or not ({@link #isAmongFolders}). Anything else already there is
   * overwritten: an earlier library of that name, or a library named in DIA-NN's own panel that is
   * this library; one that the run deletes before predicting and is not, DIA-NN refuses
   * ({@link #deletedLibraryRefusal}).
   *
   * <p>Checked when the run starts, before anything runs, by reading only, so a dry run makes and
   * deletes nothing: the predictor makes the folder.
   *
   * @param outputPath the box's text, as typed
   * @param outputFormat the format the library is written in ({@link #predictedLibraryFormat})
   * @param groupDirs the experiments' folders ({@link LcmsFileGroup#outputDir}), which the run
   *     writes files of its own into
   */
  static String outputPathRefusal(Path wd, String outputPath, String outputFormat, boolean isLocal,
      boolean isFragDiaQuant, Collection<Path> groupDirs) {
    if (outputPath == null || outputPath.trim().isEmpty()) {
      return null;
    }
    final String text = outputPath.trim();
    final String which = "<b>" + PredSpecLibPanel.NAME_OUTPUT_PATH + "</b> of <b>" + STEP_PREDICTION
        + "</b> in the <b>Library Builder</b> tab";
    final Path path;
    try {
      path = Paths.get(text);
    } catch (InvalidPathException e) {
      return which + " is not a valid path:\n" + text + "\n" + e.getMessage();
    }
    if (!path.isAbsolute()) {
      return which + " is not a full path:\n" + text + "\nPlease give the path from the drive or the "
          + "root folder, such as one Browse picks.";
    }
    final PredictedLibrary library = PredictedLibrary.of(wd, text, outputFormat, isLocal, isFragDiaQuant);
    // A name of dots alone names the folder it is in, or the one above, not a library in it.
    if (library.stem().chars().allMatch(c -> c == '.')) {
      return which + " names no file:\n" + text + "\nPlease give the name of the library file.";
    }
    // Windows drops a dot or a space at the end of a folder's name, so <wd>.\psm.tsv is psm.tsv in
    // the output directory, though the path names another folder, which no check below would see.
    // Java refuses the space already when it reads the path.
    if (OsUtils.isWindows()) {
      for (Path name : library.folder()) {
        final String folderName = name.toString();
        if (folderName.endsWith(".") || folderName.endsWith(" ")) {
          return which + " names the library " + text + ".\nA folder name cannot end in a space or a dot, "
              + "which Windows drops, but \"" + folderName + "\" does.\nPlease give the folder's name without "
              + "it.";
        }
      }
    }
    // A prediction server's folder of chunks is named after the library, checked before anything
    // resolves it: Java refuses a space at the end of a folder's name, and Windows drops a dot
    // there, so the folder made would not be the folder checked below.
    if (library.intoChunkFolder() && (library.stem().endsWith(" ") || library.stem().endsWith("."))) {
      return which + " names the library " + text + ".\nOn a prediction server, the library "
          + CmdFragDia.NAME + " searches is written as a folder named \"" + library.stem()
          + "\", one Parquet file per chunk, but a folder name cannot end in a space or a dot.\n"
          + "Please choose another name.";
    }
    // A name with no extension is, for a prediction server's chunks, the folder they go into, which
    // an earlier run with the same name made: that folder is checked below, not refused as a folder.
    if (Files.isDirectory(path)
        && !(library.intoChunkFolder() && library.outputDir().equals(path.normalize()))) {
      return which + " names a folder:\n" + text + "\nPlease give the name of the library file in it.";
    }
    // <stem>.parquet and <stem>.tsv in the folder, which the run deletes before predicting, whatever
    // the backend, the format and the engine (PredictedLibrary#filesToDelete): a folder of either
    // name is not deleted, and the predictor would fail on it only after predicting when it is the
    // file the library is written as, or a reader looking for the library by its name there would
    // take it for this one.
    final List<Path> folders = library.siblingLibraries().stream().filter(Files::isDirectory)
        .collect(Collectors.toList());
    if (!folders.isEmpty()) {
      return which + " names the library " + text + ".\nBefore predicting, " + library.stem()
          + ".parquet and " + library.stem() + ".tsv in " + library.folder() + " are deleted, but "
          + folders.stream().map(Path::toString).collect(Collectors.joining(" and "))
          + (folders.size() == 1 ? " is a folder" : " are folders") + ".\nPlease choose another name, "
          + "or move the " + (folders.size() == 1 ? "folder." : "folders.");
    }
    final RealPaths realPaths = new RealPaths(wd);
    // In the folder a prediction server writes FragDIA's library into with the box blank, no name
    // will do: a later run that does so deletes every Parquet entry there first, whatever its
    // name (PredictedLibrary#filesToDelete).
    final Path blankChunks = PredictedLibrary.forFragDia(wd, null, false).outputDir();
    if (isAmongFolders(library.folder(), List.of(blankChunks), realPaths)) {
      return which + " names the library " + text + ".\n" + library.folder() + " is the folder a prediction "
          + "server writes the library " + CmdFragDia.NAME + " searches into, one Parquet file per chunk, with "
          + "this box blank, deleting the Parquet files there first, so no library can be saved in it.\nPlease "
          + "choose another folder.";
    }
    // In a folder of the run's own, a library of another name could be one of the files FragPipe or
    // a tool it runs writes or reads there, which the run would delete before predicting as an
    // earlier library of the name, or another step write over or take for its own: library.parquet,
    // the empirical spectral library, psm.tsv, or the peptide_list.parquet and spectraRT.tsv the
    // predictor reads. None of them is named as FragPipe names a predicted library. Whatever is
    // there now, as a fresh run's folder holds none of them yet.
    final Set<Path> runFolders = runParquetFolders(wd, groupDirs);
    if (!library.stem().toLowerCase(Locale.ROOT).startsWith(SPECLIB_BASENAME)
        && isAmongFolders(library.folder(), runFolders, realPaths)) {
      return which + " names the library " + text + ".\nFragPipe and the tools it runs write files of "
          + "their own in " + library.folder() + ", so a library there has to be named " + SPECLIB_BASENAME
          + ", or a name that starts with it.\nPlease leave the box blank, which saves the library in the "
          + "output directory as " + SPECLIB_BASENAME + ", or choose another folder.";
    }
    if (library.intoChunkFolder()) {
      final Path chunks = library.outputDir();
      final String serverIntro = "On a prediction server, the library " + CmdFragDia.NAME
          + " searches is written as the folder " + chunks + ", one Parquet file per chunk";
      // Whatever is there now: the run writes Parquet files of its own into these folders later,
      // which a fresh run's folder holds none of yet.
      if (isAmongFolders(chunks, runFolders, realPaths)) {
        return which + " names the library " + text + ".\n" + serverIntro + ", and " + CmdFragDia.NAME
            + " reads every Parquet file in it as part of the library, but the run writes Parquet "
            + "files of its own there.\nPlease choose another name.";
      }
      if (Files.exists(chunks) && !Files.isDirectory(chunks)) {
        return which + " names the library " + text + ".\n" + serverIntro + ", but that is a file.\n"
            + "Please choose another name, or move the file.";
      }
      final List<Path> foreign;
      final List<Path> ownFolders;
      try {
        foreign = library.foreignParquetFiles();
        ownFolders = library.ownFolders();
      } catch (IOException e) {
        return "Could not list the files in the folder of the predicted library:\n" + chunks + "\n"
            + e.getMessage();
      }
      if (!foreign.isEmpty()) {
        return which + " names the library " + text + ".\n" + serverIntro + ", and " + CmdFragDia.NAME
            + " reads every Parquet file in it as part of the library, but it holds Parquet files of "
            + "another:\n" + foreign.stream().map(f -> f.getFileName().toString())
            .collect(Collectors.joining("\n")) + "\nPlease choose another name, or move them.";
      }
      // A folder named as one of this prediction's own files, which FragDIA would search as part of
      // the library too: the run deletes an earlier prediction's files there, but not a folder
      // (PredictedLibrary#filesToDelete).
      if (!ownFolders.isEmpty()) {
        return which + " names the library " + text + ".\n" + serverIntro + ". Before predicting, the "
            + "Parquet files an earlier prediction of the name left in it are deleted, but "
            + ownFolders.stream().map(Path::toString).collect(Collectors.joining(" and "))
            + (ownFolders.size() == 1 ? " is a folder" : " are folders") + ".\nPlease choose another "
            + "name, or move the " + (ownFolders.size() == 1 ? "folder." : "folders.");
      }
    }
    return null;
  }

  /**
   * Why a library named in DIA-NN's own panel stops the run, or null when it does not: with a path
   * in "Save library as", the prediction step deletes it before predicting, as an earlier library
   * of the name ({@link PredictedLibrary#deletedBeforePredicting}), so DIA-NN, for which the panel's
   * library takes precedence, would find it gone only after the prediction; and under plexDIA,
   * where DIA-NN does not read the panel's library, the library would be deleted without a word.
   * The library the step writes, which the panel may name, written yet or not, is not refused, nor
   * anything with the box blank, which deletes as it always did. Checked when the run starts, by
   * reading only, so a dry run deletes nothing. FragDIA needs no such check: a run whose FragDIA
   * panel names a library is refused while this step is on.
   *
   * @param library the library the prediction step writes for DIA-NN ({@link PredictedLibrary#forDiann})
   * @param libraryPath the DIA-NN panel's "Spectral library (optional)", as typed
   */
  static String deletedLibraryRefusal(PredictedLibrary library, String libraryPath) {
    final Path deleted;
    try {
      deleted = library.deletedBeforePredicting(libraryPath);
    } catch (IOException e) {
      return "Could not list the files in the folder of the predicted library:\n" + library.outputDir()
          + "\n" + e.getMessage();
    }
    if (deleted == null) {
      return null;
    }
    return "<b>Spectral library (optional)</b> in the <b>DIA-NN</b> panel of the <b>Quant</b> "
        + "tab names " + libraryPath.trim() + ", which <b>" + STEP_PREDICTION + "</b> deletes before it "
        + "predicts the library <b>" + PredSpecLibPanel.NAME_OUTPUT_PATH + "</b> in the <b>Library "
        + "Builder</b> tab names.\nThe library the prediction writes is " + library.library()
        + ".\nPlease name that library in the box, or clear the box.";
  }

  /**
   * What the run log says about the library the prediction writes: the file, or for a prediction
   * server's chunks for FragDIA the folder, FragDIA or DIA-NN is given; an empty string when the
   * format writes no library an engine reads. A prediction server writes a Parquet library of more
   * than 500,000 peptides as one file per chunk, {@code <stem><i>.parquet}, beside where the one
   * file would be, which is then not written, so the note says that too.
   *
   * @param isLocal FragCast predicts on this computer, which always writes one file
   * @param outputFormat the format the library is written in ({@link #predictedLibraryFormat})
   */
  static String libraryNote(PredictedLibrary library, boolean isLocal, String outputFormat) {
    final Path path = library.library();
    if (path == null) {
      return "";
    }
    if (library.intoChunkFolder()) {
      return STEP_PREDICTION + " writes the predicted library into the folder " + path
          + ", one Parquet file per chunk.";
    }
    final String note = STEP_PREDICTION + " writes the predicted library to " + path;
    if (isLocal || !FORMAT_PARQUET.equalsIgnoreCase(outputFormat)) {
      return note + ".";
    }
    return note + "; a prediction server writes a library of more than 500,000 peptides as one "
        + "Parquet file per chunk in " + library.folder() + " instead, " + library.stem() + "0.parquet, "
        + library.stem() + "1.parquet and so on.";
  }

  /** What the run log says about where the predicted library goes ({@link #libraryNote()}). */
  private String libraryNote = "";

  public CmdTransferLearning(boolean isRun, Path workDir) {
    super(isRun, workDir);
  }

  @Override
  public String getCmdName() {
    return NAME;
  }

  @Override
  public String runAgainReason() {
    return runAgainReason;
  }

  /**
   * Where the prediction writes the library FragDIA or DIA-NN is given, for the run log, set by
   * {@link #configure} whenever the prediction runs
   * ({@link #libraryNote(PredictedLibrary, boolean, String)}), or an
   * empty string when it does not.
   */
  public String libraryNote() {
    return libraryNote;
  }

  /**
   * Why a local run cannot start on this OS. The prediction server is offered as the way out only in
   * an edition that can reach one; without remote services there is no alternative to suggest.
   */
  static String unsupportedOsMessage(Edition edition) {
    return "FragCast is only supported on Windows and Linux."
        + edition.onlyWithRemoteServices("\nPlease check <b>" + PredictionServerPanel.NAME_USE_SERVER
            + "</b> in the <b>Config</b> tab and give a credential file to use a prediction server instead.");
  }

  /**
   * Why a run on a prediction server cannot start without a credential file: the Config tab's checkbox selects the
   * server, and only the credential file says where it is. The run is refused rather than sent to FragCast, which
   * would fine-tune and predict with another model than the one asked for.
   *
   * @param headless a headless run, which has no checkbox to uncheck: it is told the two settings instead
   */
  static String noCredentialMessage(boolean headless) {
    return "<b>" + PredictionServerPanel.NAME_USE_SERVER + "</b> is checked in the <b>Config</b> tab, but no "
        + "credential file is given. Give one, or uncheck the box to run FragCast on this computer."
        + (headless ? "\nIn a headless run, set it in the workflow file instead: "
        + PredictionServerPanel.PREFIX + PredictionServerPanel.KEY_CREDENTIAL + "=<credential file>, or "
        + PredictionServerPanel.PREFIX + PredictionServerPanel.KEY_USE_SERVER + "=false" : "");
  }

  /**
   * Whether a run has to stop because it trains on a Parquet library on a prediction server. Only the
   * local FragCast trainer reads Parquet; the server trainer converts whatever it is given from TSV
   * to Parquet before uploading it, so one that already is fails there - after the search has run.
   */
  static boolean refusesParquetLibrary(boolean isLocal, boolean isRunTraining, String libraryPath) {
    return isRunTraining && !isLocal && libraryPath != null
        && libraryPath.trim().toLowerCase(Locale.ROOT).endsWith(".parquet");
  }

  /**
   * Whether training fine-tunes on the empirical spectral library this run builds: training
   * runs with no library named on the Transfer Learning panel.
   */
  public static boolean trainsOnEmpLib(boolean isRunTraining, String libraryPath) {
    return isRunTraining && (libraryPath == null || libraryPath.isEmpty());
  }

  /**
   * The empirical spectral library training falls back to: FragSpecLib's
   * {@value CmdFragSpecLib#LIBRARY_PARQUET}, which FragCast fine-tunes on here, told by MSBooster
   * what to leave out ({@link #KEY_MIN_SITE_PROB}, {@link #KEY_DECOY_PREFIX}), or for a prediction
   * server {@value #SERVER_TRAINING_LIBRARY}, which FragPipe writes from it without the decoys and
   * the precursors left out, and the server trainer converts to Parquet itself
   * ({@link #refusesParquetLibrary}). FragSpecLib writes
   * {@value CmdFragSpecLib#LIBRARY_PARQUET} in every run, so a run that resumes after FragSpecLib
   * finished finds it, whichever the backend.
   */
  static Path empLibForTraining(Path wd, boolean isLocal) {
    return isLocal ? CmdFragSpecLib.libraryParquet(wd) : serverTrainingLibrary(wd);
  }

  /** {@value #SERVER_TRAINING_LIBRARY} in {@code wd}, the library a prediction server trains on. */
  static Path serverTrainingLibrary(Path wd) {
    return wd.resolve(SERVER_TRAINING_LIBRARY).toAbsolutePath().normalize();
  }

  /**
   * The model zip training writes into {@code wd}, which prediction reads back when the Predicted
   * Library panel names no model.
   */
  static Path trainedModel(Path wd) {
    return wd.resolve(MODEL_BASENAME + ".zip").toAbsolutePath().normalize();
  }

  /**
   * Where the Transfer Learning panel's "Save model as (optional)" saves a copy of {@link #trainedModel}: the box's
   * folder, and its file name less one trailing {@code .zip}, in any case, with {@code .zip} put back, so
   * {@code D:\models\hela} and {@code D:\models\hela.ZIP} are both {@code D:\models\hela.zip}. Null when the box is
   * blank, or names {@link #trainedModel} itself, which needs no copy. The run refuses a path this cannot resolve
   * first ({@link #modelOutputPathRefusal}).
   */
  static Path savedModel(Path wd, String modelOutputPath) {
    if (modelOutputPath == null || modelOutputPath.trim().isEmpty()) {
      return null;
    }
    final Path path = Paths.get(modelOutputPath.trim());
    final Path model = path.resolveSibling(modelStem(path) + ".zip").toAbsolutePath().normalize();
    return model.equals(trainedModel(wd)) ? null : model;
  }

  /** The file name of {@code path} less one trailing {@code .zip}, in any case; empty for a path with no name. */
  private static String modelStem(Path path) {
    final Path name = path.getFileName();
    return name == null ? "" : MODEL_EXTENSION.matcher(name.toString()).replaceFirst("");
  }

  /**
   * The message refusing the Transfer Learning panel's "Save model as (optional)", or null when the model can be
   * copied there, as it can when the box is blank. Refused: text that is no path here, or no full path; a name with
   * nothing but dots before {@code .zip}, which names a folder, not a file; on Windows, a folder whose name ends in a
   * dot, which Windows drops (Java refuses a space there already); and a {@code <name>.zip} that is a folder. Any
   * file already there is replaced, and a folder that does not exist is made. Checked when the run starts, by reading
   * only.
   */
  static String modelOutputPathRefusal(Path wd, String modelOutputPath) {
    if (modelOutputPath == null || modelOutputPath.trim().isEmpty()) {
      return null;
    }
    final String text = modelOutputPath.trim();
    final String which = "<b>" + TransferLearningPanel.NAME_OUTPUT_PATH + "</b> of <b>" + NAME
        + "</b> in the <b>Library Builder</b> tab";
    final Path path;
    try {
      path = Paths.get(text);
    } catch (InvalidPathException e) {
      return which + " is not a valid path:\n" + text + "\n" + e.getMessage();
    }
    if (!path.isAbsolute()) {
      return which + " is not a full path:\n" + text + "\nPlease give the path from the drive or the "
          + "root folder, such as one Browse picks.";
    }
    final String stem = modelStem(path);
    if (stem.chars().allMatch(c -> c == '.')) {
      return which + " names no file:\n" + text + "\nPlease give the name of the model file.";
    }
    if (OsUtils.isWindows() && path.getParent() != null) {
      for (Path name : path.getParent()) {
        final String folderName = name.toString();
        if (folderName.endsWith(".") || folderName.endsWith(" ")) {
          return which + " names the model " + text + ".\nA folder name cannot end in a space or a dot, "
              + "which Windows drops, but \"" + folderName + "\" does.\nPlease give the folder's name without "
              + "it.";
        }
      }
    }
    final Path model = savedModel(wd, text);
    if (model != null && Files.isDirectory(model)) {
      return which + " names the model " + model + ", which is a folder.\nPlease give the model another name.";
    }
    return null;
  }

  /**
   * The line of the parameter file that tells MSBooster FragPipe's decoy tag, which it hands every
   * fine-tune of FragCast ({@link #KEY_DECOY_PREFIX}): whenever FragCast on this computer trains,
   * on this run's empirical spectral library or a library named on the Transfer Learning panel, and
   * none for a prediction server, which is not told it.
   */
  static List<String> decoyPrefixParams(boolean isLocal, boolean isRunTraining, String decoyTag) {
    if (!isLocal || !isRunTraining) {
      return List.of();
    }
    return List.of(KEY_DECOY_PREFIX + " = " + decoyTag);
  }

  /**
   * The line of the parameter file that tells MSBooster the site probability below which FragCast
   * leaves a precursor out of the library it fine-tunes on ({@link #KEY_MIN_SITE_PROB}): whenever
   * FragCast on this computer trains, on this run's empirical spectral library or a library named on
   * the Transfer Learning panel, and none for a prediction server, which is not told it.
   */
  static List<String> trainingFilterParams(boolean isLocal, boolean isRunTraining, TrainingFilter filter) {
    if (!isLocal || !isRunTraining) {
      return List.of();
    }
    return List.of(KEY_MIN_SITE_PROB + " = " + filter.minSiteProb());
  }

  /**
   * The flag that hands a step the Library Builder tab's custom modifications, trimmed, on MSBooster's command line:
   * the trainer's on this computer and on a prediction server, and the predictor's on a prediction server alone;
   * nothing when the field is blank. A model FragCast fine-tunes stores the modifications it was trained with, and
   * FragCast registers them again when it loads the model, so FragCast predicting on this computer reads them from
   * the model it predicts with, the one this run trains or one named on the Predicted Library panel. With the
   * pretrained model, a mass shift FragCast finds in no UniMod modification is predicted as if unmodified, its mass
   * still counted in the m/z. The prediction server still needs them to predict: MSBooster's client for it stops on
   * a mass shift it cannot place.
   *
   * @param isTraining the trainer's command, or else the predictor's
   */
  static List<String> customModsParams(boolean isLocal, boolean isTraining, String customMods) {
    if (isLocal && !isTraining || customMods == null || customMods.trim().isEmpty()) {
      return List.of();
    }
    return List.of("--custom-mods", customMods.trim());
  }

  /**
   * Whether a panel's Cmd line opts go into the parameter file: for FragCast on this computer, which
   * a prediction server never runs, when the panel's step runs and the box holds something. An
   * empty box writes no line, so that an MSBooster that knows neither key, and refuses any key it
   * does not know, still runs a workflow that leaves both boxes empty.
   */
  static boolean writesCmdOpts(boolean isLocal, boolean isRunStep, String cmdOpts) {
    return isLocal && isRunStep && cmdOpts != null && !cmdOpts.trim().isEmpty();
  }

  /**
   * Why a panel's Cmd line opts cannot be written into the parameter file, or null when they can.
   * MSBooster cuts every line of that file at its first '#' and reads it one line per key, so the
   * options would reach FragCast cut short, or the rest would be read as a line of its own.
   *
   * @param panel the title of the panel the options were typed into
   */
  static String cmdOptsRefusal(String panel, String cmdOpts) {
    final String which = "The <b>Cmd line opts</b> of <b>" + panel + "</b> in the <b>Library Builder</b> tab";
    if (cmdOpts.indexOf('#') >= 0) {
      return which + " contain a '#'.\nMSBooster reads them from its parameter file, where a '#' starts a "
          + "comment, so everything after it would be lost. Please remove it.";
    }
    if (cmdOpts.indexOf('\n') >= 0 || cmdOpts.indexOf('\r') >= 0) {
      return which + " contain a line break.\nMSBooster reads them from its parameter file, one line per "
          + "setting, so the options would end at the line break. Please put them on one line.";
    }
    return null;
  }

  /**
   * Why the precursor m/z range of the PredLib stops the run, or null when MSBooster takes it: MSBooster refuses a
   * negative end, and a range whose low end is not below its high end. The spinners offer neither, but a workflow can
   * load one, as a spinner takes a loaded value as it is.
   */
  static String precursorMzRangeRefusal(double minPrecursorMz, double maxPrecursorMz) {
    if (minPrecursorMz >= 0 && minPrecursorMz < maxPrecursorMz) {
      return null;
    }
    return "The precursor m/z range of <b>Spectral library prediction</b> in the <b>Library Builder</b> tab is "
        + mz(minPrecursorMz) + "-" + mz(maxPrecursorMz) + " Th.\nIts min must be at least 0 and below its max.";
  }

  /** An m/z as MSBooster reads it: without trailing zeros, and with a '.' whatever the locale. */
  static String mz(double mz) {
    return BigDecimal.valueOf(mz).stripTrailingZeros().toPlainString();
  }

  /**
   * @param isDryRun a dry run, which writes no {@value #META}
   * @param isLocal FragCast runs the steps on this computer, not a prediction server: what the Config tab's checkbox
   *     says ({@code PredictionServerPanel.isLocalBackend}), and nothing else decides it
   * @param credentialPath the prediction server's credential file, read only for a run on the server, which stops
   *     when none is given ({@link #noCredentialMessage})
   * @param libraryPath the library named on the Transfer Learning panel, used as it is, but for a
   *     prediction server, which trains on a copy of it whose terminal markers are '_' and whose
   *     masses have no '+' ({@value #SERVER_TRAINING_LIBRARY}); null or empty to train on this run's
   *     empirical spectral library ({@link #empLibForTraining})
   * @param trainingFilter the Transfer Learning panel's {@link TrainingFilter}, or null for
   *     {@link TrainingFilter#DEFAULT}: what training leaves out, told to FragCast through MSBooster
   *     on this computer, whatever the library, and left out of {@value #SERVER_TRAINING_LIBRARY}
   *     written from this run's empirical spectral library for a prediction server. The run stops
   *     before the trainer starts when it and the decoys leave fewer than
   *     {@value LibraryToTsv#MIN_PRECURSORS} precursors of this run's empirical spectral library
   *     ({@link LibraryToTsv})
   * @param modelOutputPath the Transfer Learning panel's "Save model as (optional)": blank to keep the model in the
   *     work directory alone, as before, or where training's model is copied once the trainer finishes
   *     ({@link #savedModel}), an earlier model there deleted just before the trainer runs; the run stops when it
   *     cannot be copied there ({@link #modelOutputPathRefusal})
   * @param outputFormat the predicted library's format, from {@link #predictedLibraryFormat}
   * @param outputPath the Predicted Library panel's "Save library as (optional)": blank to write the
   *     library into the work directory as {@value #SPECLIB_BASENAME}, as before, or the library's
   *     path, its extension the format's ({@link PredictedLibrary}); the run stops when it cannot
   *     be written there ({@link #outputPathRefusal})
   * @param lcmsFileGroups the experiments, into whose folders the run writes Parquet files of its
   *     own, which a prediction server's folder of chunks for FragDIA cannot be
   *     ({@link #runParquetFolders})
   * @param isFragDiaQuant FragDIA quantifies, so a prediction server predicts into a folder of
   *     chunks ({@link PredictedLibrary#intoChunkFolder})
   * @param fastaPath the FASTA MSBooster's predictor reads gene names from
   * @param decoyTag the Database tab's decoy tag, which marks the decoys: handed to the predictor, to
   *     every fine-tune of FragCast on this computer ({@link #KEY_DECOY_PREFIX}), which leaves them out
   *     of whatever library it trains on, and used to leave them out of this run's empirical spectral
   *     library, in {@value #SERVER_TRAINING_LIBRARY} and in the count made before FragCast trains on
   *     it; a library named on the panel goes to a prediction server with its decoys
   * @param minPrecursorMz the low end of the PredLib's precursor m/z range, handed to the predictor
   *     with the charge range, for the PredLib only; the run stops unless it is below
   *     {@code maxPrecursorMz} ({@link #precursorMzRangeRefusal})
   * @param maxPrecursorMz the high end of that range
   * @param customMods the Library Builder tab's custom modifications, handed to training on either backend and to
   *     prediction on a prediction server ({@link #customModsParams}); the run stops before it starts when a step
   *     they are handed to would refuse them ({@link CustomModSyntax#problem})
   * @param libraryMeta the MSFragger tab's digestion rule and the FASTA ({@link LibraryMeta}), which
   *     the predictor records in the footer of the library it builds, for both peptide sources, the
   *     PredLib and the Screened PredLib, FragCast on this computer with the notation of its modified
   *     sequences after them, and then {@link PredictedLibrary#FOOTER} ({@link #predictorMeta});
   *     training does not take it
   * @param isResumed the run resumes an earlier one in which this step finished: with prediction on
   *     this computer, it runs again ({@link #runAgainReason}) unless the footer of the library that
   *     run predicted records the notation of the modified sequences FragCast writes
   *     ({@link #predictionAgainReason})
   * @param trainingCmdOpts the Transfer learning panel's Cmd line opts, which MSBooster appends to
   *     every fine-tune of FragCast on this computer; a prediction server is never told them
   * @param predictionCmdOpts the Spectral library prediction panel's Cmd line opts, which MSBooster
   *     appends to the build-library of FragCast on this computer; likewise local only
   * @param jarFragpipe FragPipe's jar, which deletes an earlier library's files before predicting
   *     ({@link PredictedLibrary#filesToDelete})
   * @param license the license file FragPipe found ({@link FragpipeLocations#locateLicense}), for
   *     the FragCast the local steps start ({@link CmdMSBooster#fragCastLicenseParams}), or null for
   *     none; FragpipeRun names it for a commercial FragCast only, and a prediction server is
   *     never told it
   */
  public boolean configure(Component comp,
    boolean isDryRun,
    int ramGb,
    int threads,
    Map<InputLcmsFile, List<Path>> lcmsToFraggerPepxml,
    boolean isLocal,
    String credentialPath,
    List<String> remoteRequests,
    boolean isRunTraining,
    boolean isRunPrediction,
    boolean isRunExpSpecLib,
    String libraryPath,
    TrainingFilter trainingFilter,
    String modelOutputPath,
    String modelPath,
    String outputFormat,
    String outputPath,
    Collection<LcmsFileGroup> lcmsFileGroups,
    boolean isFragDiaQuant,
    int peptidesToPredict,
    int minCharge,
    int maxCharge,
    double minPrecursorMz,
    double maxPrecursorMz,
    String instrument,
    int nce,
    String customMods,
    boolean keepDecoys,
    String trainingCmdOpts,
    String predictionCmdOpts,
    String fastaPath,
    String decoyTag,
    LibraryMeta libraryMeta,
    boolean isResumed,
    Path jarFragpipe,
    Path license) {

    initPreConfig();
    libraryNote = "";
    if (trainingFilter == null) {
      trainingFilter = TrainingFilter.DEFAULT;
    }

    // The Config tab's checkbox, checked with a credential file, asks for a prediction server.
    if (refuseRemoteRequests(comp, remoteRequests, TITLE_SERVER)) {
      return false;
    }

    // Which backend runs is decided by the Config tab's checkbox and nothing else (isLocal). FragCast
    // fine-tunes and predicts on this machine, so it has no server to name and nothing to
    // authenticate against; the credential file is read only for AlphaPeptDeep on a server.
    String url = null;
    String apiKey = null;

    if (isLocal) {
      if (!FragCast.isSupportedOs()) {
        SwingUtils.showErrorDialog(comp, unsupportedOsMessage(Edition.CURRENT), TITLE_FRAGCAST);
        return false;
      }
      if (!FragCast.exists()) {
        SwingUtils.showErrorDialog(comp, "FragCast executable not found at:\n" + FragCast.getFragCastPath() + "\nPlease make sure the FragCast executable is placed in the tools folder.", TITLE_FRAGCAST);
        return false;
      }
    } else {
      if (credentialPath == null || credentialPath.trim().isEmpty()) {
        SwingUtils.showErrorDialog(comp, noCredentialMessage(Fragpipe.headless), TITLE_SERVER);
        return false;
      }
      Credential credential;
      try {
        credential = parseCredential(credentialPath);
      } catch (Exception e) {
        SwingUtils.showErrorDialog(comp, "Failed to read the credential file: " + e.getMessage(), TITLE_SERVER);
        return false;
      }

      url = credential.url;
      apiKey = credential.apiKey;

      if (url == null || url.isEmpty()) {
        SwingUtils.showErrorDialog(comp, "The prediction server credential file gives no URL.", TITLE_SERVER);
        return false;
      }

      if (apiKey == null || apiKey.isEmpty()) {
        SwingUtils.showErrorDialog(comp, "The prediction server credential file gives no API key.", TITLE_SERVER);
        return false;
      }
    }

    // Training with no library named falls back to this run's own empirical spectral library,
    // library.parquet or for a prediction server the TSV written from it (empLibForTraining), which
    // only exists if something builds it. Nothing downstream notices the difference until the
    // trainer opens a file that was never written, by which point the search has already run.
    final boolean isEmpLibTraining = trainsOnEmpLib(isRunTraining, libraryPath);
    if (isEmpLibTraining) {
      if (!isRunExpSpecLib) {
        SwingUtils.showErrorDialog(comp,
            "<b>Transfer Learning</b> is checked, so <b>Empirical Library</b> has to be "
                + "checked in the <b>Library Builder</b> tab to build an empirical spectral library "
                + "for training.",
            TITLE_TRAINING);
        return false;
      }
      libraryPath = empLibForTraining(wd, isLocal).toString();
    }

    // Where training's model is copied, checked only when training runs, by reading only.
    final String modelOutputPathRefusal = isRunTraining ? modelOutputPathRefusal(wd, modelOutputPath) : null;
    if (modelOutputPathRefusal != null) {
      SwingUtils.showErrorDialog(comp, modelOutputPathRefusal, TITLE_TRAINING);
      return false;
    }

    if (refusesParquetLibrary(isLocal, isRunTraining, libraryPath)) {
      SwingUtils.showErrorDialog(comp,
          "A Parquet library cannot be used for transfer learning on a prediction server:\n" + libraryPath
              + "\nPlease give a TSV library, or uncheck <b>" + PredictionServerPanel.NAME_USE_SERVER + "</b> "
              + "in the <b>Config</b> tab to train with FragCast on this computer.",
          TITLE_TRAINING);
      return false;
    }

    // Only the options the parameter file would carry are checked, in a dry run as well.
    final boolean writesTrainingCmdOpts = writesCmdOpts(isLocal, isRunTraining, trainingCmdOpts);
    final boolean writesPredictionCmdOpts = writesCmdOpts(isLocal, isRunPrediction, predictionCmdOpts);
    final String trainingCmdOptsRefusal = writesTrainingCmdOpts
        ? cmdOptsRefusal("Transfer learning", trainingCmdOpts) : null;
    if (trainingCmdOptsRefusal != null) {
      SwingUtils.showErrorDialog(comp, trainingCmdOptsRefusal, TITLE_TRAINING);
      return false;
    }
    final String predictionCmdOptsRefusal = writesPredictionCmdOpts
        ? cmdOptsRefusal("Spectral library prediction", predictionCmdOpts) : null;
    if (predictionCmdOptsRefusal != null) {
      SwingUtils.showErrorDialog(comp, predictionCmdOptsRefusal, TITLE_PREDICTION);
      return false;
    }
    // Training hands the custom modifications to FragCast or the prediction server, and prediction to the
    // prediction server alone (customModsParams), which refuse text that does not follow the syntax, so it is
    // refused before the run starts. FragCast predicting on this computer is not handed the field, which then
    // cannot stop its run.
    final boolean handsOnCustomMods = isRunTraining && !customModsParams(isLocal, true, customMods).isEmpty()
        || isRunPrediction && !customModsParams(isLocal, false, customMods).isEmpty();
    final String customModsRefusal = handsOnCustomMods
        ? CustomModSyntax.problem(customMods, CustomModSyntax.FIELD_LIBRARY_BUILDER) : null;
    if (customModsRefusal != null) {
      SwingUtils.showErrorDialog(comp, customModsRefusal, isRunTraining ? TITLE_TRAINING : TITLE_PREDICTION);
      return false;
    }
    // The range is handed to the predictor only for the PredLib, so only the PredLib checks it.
    final String mzRangeRefusal = isRunPrediction && peptidesToPredict == PredSpecLibPanel.PEPTIDES_FROM_FASTA
        ? precursorMzRangeRefusal(minPrecursorMz, maxPrecursorMz) : null;
    if (mzRangeRefusal != null) {
      SwingUtils.showErrorDialog(comp, mzRangeRefusal, TITLE_PREDICTION);
      return false;
    }
    // Where the library goes, checked only when the prediction runs and the box names a path, and
    // by reading only, so that a dry run leaves the folder as it was.
    final String outputPathRefusal = isRunPrediction
        ? outputPathRefusal(wd, outputPath, outputFormat, isLocal, isFragDiaQuant,
            lcmsFileGroups.stream().map(group -> group.outputDir(wd)).collect(Collectors.toList()))
        : null;
    if (outputPathRefusal != null) {
      SwingUtils.showErrorDialog(comp, outputPathRefusal, TITLE_PREDICTION);
      return false;
    }

    if (isRunPrediction && isRunTraining && (modelPath == null || modelPath.isEmpty())) {
      modelPath = trainedModel(wd).toString();
    }

    final List<Path> classpathJars = FragpipeLocations.checkMissing(Seq.of(CmdMSBooster.JAR_MSBOOSTER_NAME).concat(CmdMSBooster.JAR_DEPS));
    if (classpathJars == null) {
      return false;
    }

    // The parameter file both backends read. It is written before either step because the local
    // trainer takes it too - that is where it learns where the FragCast executable is - while the
    // server trainer is told everything on its command line.
    final Path paramPath = wd.resolve("transfer_learning_params.txt");
    if (Files.exists(paramPath.toAbsolutePath().getParent())) { // Dry run does not make directories, so does not write the file.
      try {
        BufferedWriter bufferedWriter = Files.newBufferedWriter(paramPath);
        if (isRunPrediction && peptidesToPredict == 0) {
          bufferedWriter.write("mzmlDirectory = ");
          Set<Path> lcmsDirsUnique = Seq.seq(lcmsToFraggerPepxml.keySet()).map(lcms -> lcms.getPath().toAbsolutePath().getParent()).toSet();
          for (Path path : lcmsDirsUnique) {
            bufferedWriter.write(path.toString() + " ");
          }
          bufferedWriter.write("\n");

          bufferedWriter.write("pinPepXMLDirectory = ");
          Set<String> pinFiles = new HashSet<>();
          for (Entry<InputLcmsFile, List<Path>> e : lcmsToFraggerPepxml.entrySet()) {
            for (Path pepxml : e.getValue()) {
              if (e.getKey().getDataType().contentEquals("DDA")) {
                Matcher matcher = pattern1.matcher(wd.relativize(pepxml).toString());
                pinFiles.add(matcher.replaceAll(".pin"));
              } else {
                Matcher matcher = pattern2.matcher(wd.relativize(pepxml).toString());
                pinFiles.add(matcher.replaceAll(".pin"));
              }
            }
          }
          bufferedWriter.write(String.join(" ", pinFiles) + "\n");
        }
        bufferedWriter.write("instrument = " + instrument + "\n");
        bufferedWriter.write("NCE = " + nce + "\n");
        if (isLocal) {
          // what the local backend cannot be told on a command line: the FragCast it starts, with
          // the license file it hands FragCast, and the number of threads
          bufferedWriter.write("FragCast = " + FragCast.getFragCastPath() + "\n");
          for (String line : CmdMSBooster.fragCastLicenseParams(true, license)) {
            bufferedWriter.write(line + "\n");
          }
          bufferedWriter.write("numThreads = " + threads + "\n");
          // One line serves both steps: the trainer starts its MS2 fine-tune from the named Spec
          // weights, and the predictor falls back to them when no model zip is given, or when the
          // one given carries no MS2 weights of its own.
          bufferedWriter.write("spectraModel = " + FragCast.MODEL_NAME + "\n");
          // The site probability FragCast leaves the precursors of any library it trains on out by,
          // and the decoy tag it leaves the decoys out by.
          for (String line : trainingFilterParams(true, isRunTraining, trainingFilter)) {
            bufferedWriter.write(line + "\n");
          }
          for (String line : decoyPrefixParams(true, isRunTraining, decoyTag)) {
            bufferedWriter.write(line + "\n");
          }
          // Each panel's own options under a key of its own: both steps read this one file, and
          // MSBooster hands FragCast only the options of the key for the commands it starts. A line
          // is written only when writesCmdOpts says so.
          if (writesTrainingCmdOpts) {
            bufferedWriter.write(KEY_FINE_TUNE_CMD_OPTS + " = " + trainingCmdOpts + "\n");
          }
          if (writesPredictionCmdOpts) {
            bufferedWriter.write(KEY_LIBRARY_CMD_OPTS + " = " + predictionCmdOpts + "\n");
          }
        }
        bufferedWriter.close();
      } catch (Exception ex) {
        ex.printStackTrace();
        return false;
      }
    }

    // training
    if (isRunTraining) {
      // This run's empirical spectral library, without the decoys, the in-source fragments and the
      // precursors the Transfer Learning panel's site probability leaves out: a prediction server
      // trains on it as a TSV library written from library.parquet just before, and FragCast here,
      // which leaves them out itself, is preceded by a count of what it would train on. Either step
      // fails when fewer than 2 precursors are left (LibraryToTsv), so the run stops before the
      // trainer starts and says what left them out. FragCast can still skip a fine-tune for the
      // precursors it leaves out itself, those it cannot featurize or with no finite target, as
      // with no ion mobility.
      if (isEmpLibTraining) {
        final List<String> empLib = new ArrayList<>(Fragpipe.getJavaCmd());
        empLib.add("-cp");
        empLib.add(ToolingUtils.fragpipeLibsClasspath(jarFragpipe));
        empLib.add(LibraryToTsv.class.getCanonicalName());
        empLib.add(CmdFragSpecLib.libraryParquet(wd).toString());
        empLib.add(isLocal ? LibraryToTsv.FLAG_CHECK : libraryPath);
        empLib.addAll(LibraryToTsv.trainingArgs(decoyTag, trainingFilter));
        final ProcessBuilder pbEmpLib = new ProcessBuilder(empLib);
        pbEmpLib.directory(wd.toFile());
        pbis.add(new PbiBuilder().setPb(pbEmpLib)
            .setName(isLocal ? STEP_CHECK_EMP_LIB : NAME + " write " + SERVER_TRAINING_LIBRARY).create());
      } else if (!isLocal) {
        // A TSV library named on the panel, as an earlier run's library.tsv, may write the 'n' and
        // 'c' terminal markers and a mass with the '+', which the prediction server does not read,
        // and MSBooster uploads the file it is given as it is: the server trains on a copy whose
        // markers are '_' and whose masses have no '+' (LibraryToTsv.copyForTraining).
        final Path copy = serverTrainingLibrary(wd);
        final List<String> toServer = new ArrayList<>(Fragpipe.getJavaCmd());
        toServer.add("-cp");
        toServer.add(ToolingUtils.fragpipeLibsClasspath(jarFragpipe));
        toServer.add(LibraryToTsv.class.getCanonicalName());
        toServer.add(libraryPath);
        toServer.add(copy.toString());
        toServer.add(LibraryToTsv.FLAG_FROM_TSV);
        final ProcessBuilder pbToServer = new ProcessBuilder(toServer);
        pbToServer.directory(wd.toFile());
        pbis.add(new PbiBuilder().setPb(pbToServer).setName(NAME + " write " + SERVER_TRAINING_LIBRARY).create());
        libraryPath = copy.toString();
      }

      // The model an earlier run's training left, which prediction would read in place of this run's
      // if this one writes none, as when FragCast skips every fine-tune: listed now and deleted just
      // before the trainer runs, so a dry run deletes nothing, and a resumed run that skips training
      // skips this too. Not ignored when it fails, as the model left in place would be used.
      final Path earlierModel = trainedModel(wd);
      if (Files.exists(earlierModel)) {
        for (ProcessBuilder pb : ToolingUtils.pbsDeleteFiles(jarFragpipe, true, List.of(earlierModel))) {
          pbis.add(new PbiBuilder().setPb(pb).setName(STEP_DELETE_EARLIER_MODEL).create());
        }
      }
      // Likewise the model an earlier run saved under the name "Save model as (optional)" gives, so that a run whose
      // trainer writes no model leaves none there that looks like its own.
      final Path savedModel = savedModel(wd, modelOutputPath);
      if (savedModel != null && Files.exists(savedModel)) {
        for (ProcessBuilder pb : ToolingUtils.pbsDeleteFiles(jarFragpipe, true, List.of(savedModel))) {
          pbis.add(new PbiBuilder().setPb(pb).setName(STEP_DELETE_EARLIER_SAVED_MODEL).create());
        }
      }

      List<String> cmdTrain = new ArrayList<>();
      cmdTrain.addAll(Fragpipe.getJavaCmd());
      if (Fragpipe.headless) {
        cmdTrain.add("-Djava.awt.headless=true");
      }
      cmdTrain.add("-Xmx" + ramGb + "G");
      cmdTrain.add("-cp");
      cmdTrain.add(constructClasspathString(classpathJars));
      // Both entry points fine-tune a library into one model zip under the same --output-dir and
      // --basename, so everything downstream of here is written the same way whichever ran.
      cmdTrain.add(isLocal ? MSBOOSTER_FRAGCAST_TRAINER : JAR_MSBOOSTER_TRAINER);
      if (isLocal) {
        cmdTrain.add("--paramsList");
        cmdTrain.add(paramPath.toAbsolutePath().normalize().toString());
      } else {
        cmdTrain.add("--url");
        cmdTrain.add(url);
        cmdTrain.add("--api-key");
        cmdTrain.add(apiKey);
      }
      cmdTrain.add("--library");
      cmdTrain.add(libraryPath);
      cmdTrain.add("--output-dir");
      cmdTrain.add(wd.toAbsolutePath().normalize().toString());
      cmdTrain.add("--basename");
      cmdTrain.add(MODEL_BASENAME);
      if (!isLocal) {
        // FragCast learns the fragmentation it is shown, so neither flag has anything to select
        cmdTrain.add("--instrument");
        cmdTrain.add(instrument);
        cmdTrain.add("--nce");
        cmdTrain.add(String.valueOf(nce));
      }
      cmdTrain.addAll(customModsParams(isLocal, true, customMods));

      ProcessBuilder pbTrain = new ProcessBuilder(cmdTrain);
      pbTrain.directory(wd.toFile());
      pbis.add(new PbiBuilder().setPb(pbTrain).setName(STEP_TRAINING).create());

      // The trainer writes its model into the work directory, with the loose ONNX files it bundles there, whatever
      // the box names, and prediction reads it there; the box gets a copy, made only when the trainer wrote one.
      if (savedModel != null) {
        final ProcessBuilder pbSave = ToolingUtils.pbCopyFileIfExists(jarFragpipe, trainedModel(wd), savedModel);
        pbSave.directory(wd.toFile());
        pbis.add(new PbiBuilder().setPb(pbSave).setName(STEP_SAVE_MODEL).create());
      }
    }

    // prediction
    if (isRunPrediction) {
      // The library metadata, with the pair that marks the library as predicted, which only this
      // step adds: FragSpecLib's empirical library records the rest too. A dry run checks it but
      // writes nothing, not even into a work directory that exists: an earlier run's file there
      // records what its library's footer holds.
      final Path metaPath = wd.resolve(META).toAbsolutePath().normalize();
      try {
        predictorMeta(libraryMeta, isLocal).write(metaPath, isDryRun);
      } catch (IllegalArgumentException | IOException e) {
        SwingUtils.showErrorDialog(comp, "Could not write the library metadata " + metaPath + ":\n"
            + e.getMessage(), TITLE_PREDICTION);
        return false;
      }

      // A run that resumes after this step finished skips it. FragCast on this computer predicts
      // again when the library the earlier run predicted is not where this run writes it, or its
      // footer, not the metadata file this run has just written again, does not record the
      // notation of the modified sequences FragCast writes. FragCast always writes the Parquet
      // library, the TSV one from it. A prediction server's library records none.
      if (isResumed && isLocal) {
        final String again = predictionAgainReason(PredictedLibrary.of(wd, outputPath, FORMAT_PARQUET,
            isLocal, isFragDiaQuant).library());
        if (again != null) {
          runAgainReason = again;
        }
      }

      List<String> cmdPredict = new ArrayList<>();
      cmdPredict.addAll(Fragpipe.getJavaCmd());
      if (Fragpipe.headless) {
        cmdPredict.add("-Djava.awt.headless=true");
      }
      cmdPredict.add("-Xmx" + ramGb + "G");
      cmdPredict.add("-cp");
      cmdPredict.add(constructClasspathString(classpathJars));
      // The two predictors take the same flags for everything except how they are reached, so the
      // rest of this command is built once.
      cmdPredict.add(isLocal ? MSBOOSTER_FRAGCAST_PREDICTOR : JAR_MSBOOSTER_PREDICTOR);
      if (!isLocal) {
        cmdPredict.add("--url");
        cmdPredict.add(url);
        cmdPredict.add("--api-key");
        cmdPredict.add(apiKey);
      }
      if (modelPath != null && !modelPath.trim().isEmpty()) {
        cmdPredict.add("--model");
        cmdPredict.add(modelPath);
      }
      // no --ms2/--rt/--im: both backends predict all three properties together, and both default
      // to returning all of them
      cmdPredict.add("--output-format");
      cmdPredict.add(outputFormat.contentEquals("tsv") ? "librarytsv" : outputFormat);
      cmdPredict.add("--paramsList");
      cmdPredict.add(paramPath.toAbsolutePath().normalize().toString());
      cmdPredict.add("--decoy-prefix");
      cmdPredict.add(decoyTag);
      if (peptidesToPredict > 0) {
        cmdPredict.add("--min-charge");
        cmdPredict.add(String.valueOf(minCharge));
        cmdPredict.add("--max-charge");
        cmdPredict.add(String.valueOf(maxCharge));
        cmdPredict.add("--min-precursor-mz");
        cmdPredict.add(mz(minPrecursorMz));
        cmdPredict.add("--max-precursor-mz");
        cmdPredict.add(mz(maxPrecursorMz));
        cmdPredict.add("--peptide-list-to-predict");
        if (peptidesToPredict == 1) {
          cmdPredict.add(wd.resolve("peptide_list.parquet").toAbsolutePath().normalize().toString());
        }
      }
      // Both sources honour it: for the predicted library of MSFragger-screened peptide candidates
      // it keeps the decoy PSMs in the prediction input, and for the full
      // FASTA-based predicted library it tells FragCast to keep the peptide list's
      // is_decoy rows in the library (the AlphaPeptDeep server keeps them regardless).
      cmdPredict.add("--keep-decoys");
      cmdPredict.add(keepDecoys ? "1" : "0");
      // Where the library goes: the work directory, or the path in the panel's box, as the engines
      // are given it (PredictedLibrary). On a prediction server for FragDIA, into a folder of its
      // own, which the predictor makes. An earlier library's files are listed now and deleted just
      // before this one runs, so a dry run deletes nothing (PredictedLibrary#filesToDelete): the
      // Parquet files an earlier prediction left in a folder of chunks, and with a path in the box
      // <stem>.parquet and <stem>.tsv in its folder, whichever backend predicts, though the
      // predictor deletes some of them itself. Not ignored when it fails: a stale chunk left in
      // place would be searched as part of this library, and a stale library of the name read for
      // it, or appended to. They come after the training step, which may read one of them as the
      // Transfer Learning panel's library, and before the predictor.
      final PredictedLibrary library = PredictedLibrary.of(wd, outputPath, outputFormat, isLocal,
          isFragDiaQuant);
      final Path predictDir = library.outputDir();
      final List<Path> stale;
      try {
        stale = library.filesToDelete();
      } catch (IOException e) {
        SwingUtils.showErrorDialog(comp, "Could not list the files an earlier prediction left in:\n"
            + predictDir + "\n" + e.getMessage(), TITLE_PREDICTION);
        return false;
      }
      if (!stale.isEmpty()) {
        for (ProcessBuilder pb : ToolingUtils.pbsDeleteFiles(jarFragpipe, true, stale)) {
          pbis.add(new PbiBuilder().setPb(pb).setName(STEP_DELETE_EARLIER_LIBRARY).create());
        }
      }
      cmdPredict.add("--output-dir");
      cmdPredict.add(predictDir.toString());
      cmdPredict.add("--basename");
      cmdPredict.add(library.stem());
      // The FASTA, which MSBooster reads gene names from, in the form FragDIA is given it and the
      // library metadata records it; and the library metadata, for both predictors and both peptide
      // sources, which ends up in the Parquet library's footer, where FragDIA reads the digestion rule.
      cmdPredict.add("--fasta");
      cmdPredict.add(fastaPath == null || fastaPath.isEmpty() ? fastaPath : CmdFragSpecLib.fastaArg(fastaPath));
      cmdPredict.add("--meta");
      cmdPredict.add(metaPath.toString());
      // for the prediction server alone: FragCast reads them from the model it predicts with
      cmdPredict.addAll(customModsParams(isLocal, false, customMods));

      ProcessBuilder pbPredict = new ProcessBuilder(cmdPredict);
      pbPredict.directory(wd.toFile());
      pbis.add(new PbiBuilder().setPb(pbPredict).setName(STEP_PREDICTION).create());
      libraryNote = libraryNote(library, isLocal, outputFormat);
    }

    isConfigured = true;
    return true;
  }
}

