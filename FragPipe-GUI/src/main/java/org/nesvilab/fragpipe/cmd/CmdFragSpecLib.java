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
import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.fragpipe.tabs.TabWorkflow.InputDataType;
import org.nesvilab.fragpipe.tools.fragspeclib.FragSpecLib;
import org.nesvilab.fragpipe.tools.fragspeclib.FragSpecLibPanel;
import org.nesvilab.fragpipe.tools.fragspeclib.LibraryToTsv;
import java.awt.Component;
import java.io.BufferedWriter;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.file.Files;
import java.nio.file.InvalidPathException;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Map.Entry;
import java.util.Objects;
import java.util.function.Predicate;
import java.util.stream.Collectors;
import javax.swing.JOptionPane;
import org.apache.commons.io.FilenameUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * Builds and runs the standalone Rust <b>FragSpecLib</b> generator of the empirical spectral
 * library. All input files build a single combined library regardless of how
 * many experiments/groups are defined:
 * {@link org.nesvilab.fragpipe.api.InputLcmsFile#getGroup()} collapses
 * them into one empty-named group, so the library is written to the root
 * output directory (no per-experiment subfolders) for downstream tools to consume.
 * <p>
 * FragSpecLib writes the library in Parquet alone, {@value #LIBRARY_PARQUET}, with the MSFragger
 * tab's digestion rule and the FASTA ({@link LibraryMeta}), then the panel's settings it was built
 * with ({@link #settings}) and the notation of its modified sequences ({@link #NOTATION_KEY}),
 * handed over in {@value #META}, in its footer. A resumed run builds it again when that footer does
 * not record the run's own settings, or that notation ({@link #settingsChanged}). FragDIA
 * is handed that file: FragDIA takes the digestion rule from the library, and a TSV
 * library carries none. When DIA-NN, which reads no Parquet library, reads it ({@link #isTsvRead}),
 * FragPipe writes {@value #LIBRARY_TSV} from it ({@link LibraryToTsv}), and for training on a
 * prediction server {@link CmdTransferLearning} writes the TSV library it uploads from it too, so
 * nothing depends on FragSpecLib writing TSV.
 * <p>
 * FragSpecLib records in {@value #LIBRARY_PARQUET}, for each precursor, whether one of its PSMs is an
 * in-source fragment, and its best localization of each PTMProphet-rs localization column psm.tsv
 * has, picked at a site probability of 0.75; without PTM site localization psm.tsv has none. The
 * library keeps every precursor. Transfer learning leaves the in-source fragments out when it
 * fine-tunes on it, and the precursors whose sites are localized below the Transfer Learning panel's
 * threshold ({@link org.nesvilab.fragpipe.tools.fragspeclib.TrainingFilter}).
 */
public class CmdFragSpecLib extends CmdBase {

  private static final Logger log = LoggerFactory.getLogger(CmdFragSpecLib.class);
  public static final String NAME = "FragSpecLib";

  /**
   * The empirical spectral library in TSV, which FragPipe writes from
   * {@value #LIBRARY_PARQUET} when a step reads it ({@link #isTsvRead}), and the file DIA-NN falls
   * back to when no other library is named. The name is the one FragSpecLib gives the library in
   * TSV, kept so that a library an earlier run wrote is found where it was.
   */
  public static final String LIBRARY_TSV = "library.tsv";
  /**
   * The library in Parquet, with the digestion rule in its footer, which FragSpecLib writes with
   * {@code --format parquet}. The name is FragSpecLib's own - it is not passed on the command line -
   * so it is fixed here rather than configured.
   */
  public static final String LIBRARY_PARQUET = "library.parquet";
  /** FragSpecLib's {@code --format} for {@value #LIBRARY_PARQUET} alone, which every run states. */
  public static final String FORMAT_PARQUET = "parquet";
  /**
   * The library metadata ({@link LibraryMeta}) FragSpecLib is handed with {@code --meta}, written
   * into the group's directory, where {@value #LIBRARY_PARQUET} lands, and left there after the run.
   */
  public static final String META = "fragspeclib.meta";
  /**
   * What the footer key of each setting {@value #LIBRARY_PARQUET} records ({@link #settings}) starts
   * with, as no other key of a library's footer does: FragDIA reads only the digestion rule's keys.
   */
  static final String SETTING_PREFIX = "fragspeclib.";
  /**
   * The footer key that records the notation of the modified sequences of {@value #LIBRARY_PARQUET}
   * ({@link LibraryMeta#MODIFIED_SEQUENCE_FORMAT}), after the settings ({@link #settings}). FragSpecLib
   * is not told it: it is the notation the FragSpecLib FragPipe runs writes, an 'n' or a 'c' before a
   * terminal modification and a mass signed with 4 decimals ({@code n[+123.4567]PEPTIDEK}), where
   * FragSpecLib 0.6.0 and older wrote a '_' and the mass unsigned with its trailing zeros trimmed
   * ({@code _[123.4567]PEPTIDEK}, {@code PEPTIDEK_[-12.34]}) and its library's footer records none.
   */
  static final String NOTATION_KEY = SETTING_PREFIX + "modified-sequence-format";
  /**
   * The flags {@link #settingsArgs} passes, in its order, each with the label of its setting in the
   * Empirical Library panel.
   */
  private static final Map<String, String> SETTING_LABELS = new LinkedHashMap<>();

  static {
    SETTING_LABELS.put("--rt-ref", "RT calibration");
    SETTING_LABELS.put("--im-ref", "IM calibration");
    SETTING_LABELS.put("--max-delta-ppm", "Fragment annotation tol (ppm)");
  }

  /** Where {@value #LIBRARY_TSV} lands for one group. */
  public static Path libraryTsv(Path groupWd) {
    return groupWd.resolve(LIBRARY_TSV).toAbsolutePath().normalize();
  }

  /** Where {@value #LIBRARY_PARQUET} lands for one group. */
  public static Path libraryParquet(Path groupWd) {
    return groupWd.resolve(LIBRARY_PARQUET).toAbsolutePath().normalize();
  }

  /**
   * The empirical spectral library FragDIA is handed for this group, or null if there is
   * none. When this run builds it: {@value #LIBRARY_PARQUET}, whose footer carries the digestion
   * rule, which FragSpecLib always writes. Otherwise what an earlier run into the same output
   * directory left: its {@value #LIBRARY_PARQUET}, unless a {@value #LIBRARY_TSV} is there too and
   * newer, as when a later run of an older FragPipe, which deleted neither format
   * ({@link #notWritten}), built the library again in TSV alone and
   * left the Parquet of an older library behind; then, or with no
   * Parquet at all, the {@value #LIBRARY_TSV}, which FragDIA searches with its default rule, strict
   * trypsin. As with {@link #libraryTsvWillExist}, null means the caller must refuse to configure
   * rather than name a file that will not be there.
   */
  public static Path fragDiaLibrary(Path groupWd, boolean isRunExpSpecLib) {
    final Path parquet = libraryParquet(groupWd);
    if (isRunExpSpecLib) {
      return parquet;
    }
    final Path tsv = libraryTsv(groupWd);
    final boolean hasTsv = Files.isReadable(tsv);
    if (Files.isReadable(parquet) && (!hasTsv || isNotOlder(parquet, tsv))) {
      return parquet;
    }
    return hasTsv ? tsv : null;
  }

  /** Whether {@code file} was last modified no earlier than {@code other}; false if either is unreadable. */
  private static boolean isNotOlder(Path file, Path other) {
    try {
      return Files.getLastModifiedTime(file).compareTo(Files.getLastModifiedTime(other)) >= 0;
    } catch (IOException e) {
      log.warn("Could not compare the modification times of {} and {}: {}", file, other, e.getMessage());
      return false;
    }
  }

  /** Whether {@code library} is this group's empirical spectral library, in either format. */
  public static boolean isEmpLib(String library, Path groupWd) {
    return library != null
        && (library.equals(libraryTsv(groupWd).toString()) || library.equals(libraryParquet(groupWd).toString()));
  }

  /**
   * Whether an engine defaulting to {@value #LIBRARY_TSV} will find one for this group.
   *
   * <p>Nothing but this step writes that file, and it writes it whenever such an engine reads the
   * library ({@link #isTsvRead}), so with the Empirical Library step switched off the
   * only way it can be there is a previous run into the same output directory - which is a
   * supported way to re-quantify, hence the check on disk rather than on the checkbox alone. Callers
   * that get {@code false} must refuse to configure: the alternative is a search that runs to
   * completion and only then hands the engine a path that was never written.
   */
  public static boolean libraryTsvWillExist(Path groupWd, boolean isRunExpSpecLib) {
    return isRunExpSpecLib || Files.isReadable(libraryTsv(groupWd));
  }

  /**
   * Whether a step of this run reads the empirical spectral library as
   * {@value #LIBRARY_TSV}, which FragPipe then writes from {@value #LIBRARY_PARQUET}: DIA-NN reads no
   * Parquet library. So does a step whose panel names this run's {@value #LIBRARY_TSV}, as FragPipe
   * writes it again before the step reads it. FragDIA, FragCast training on this computer, and
   * everything else read {@value #LIBRARY_PARQUET}, and so does training on a prediction server,
   * which is given a TSV library FragPipe writes from it without the precursors transfer learning
   * leaves out ({@link CmdTransferLearning#empLibForTraining}).
   *
   * @param isDiannReading DIA-NN quantifies against the EmpLib or builds plexDIA's library from it
   *     ({@link CmdDiann#searchesEmpLib})
   * @param wd the directory the library is written into
   * @param namedLibraries the libraries named on the panels of the steps that run
   */
  public static boolean isTsvRead(boolean isDiannReading, Path wd, Collection<String> namedLibraries) {
    return isDiannReading || namedLibraries.stream().anyMatch(l -> names(l, libraryTsv(wd)));
  }

  /**
   * The flags of the panel's settings that decide what {@value #LIBRARY_PARQUET} holds, besides the
   * input files and the MSFragger parameter file: the RT and the IM calibration, each a reference
   * or the path of a calibration file, and the fragment annotation tolerance.
   */
  static List<String> settingsArgs(String rtRef, String imRef, double maxDeltaPpm) {
    return List.of("--rt-ref", rtRef, "--im-ref", imRef, "--max-delta-ppm", String.valueOf(maxDeltaPpm));
  }

  /**
   * The settings {@value #LIBRARY_PARQUET} records in its footer, after the digestion rule and the
   * FASTA ({@link LibraryMeta#and}), as FragSpecLib is given them ({@code settingsArgs}, from
   * {@link #settingsArgs}): for each flag, its name without the dashes after
   * {@value #SETTING_PREFIX}, with its value as passed. A calibration file is recorded by its path.
   * Then the notation of the library's modified sequences, under {@value #NOTATION_KEY}.
   */
  static Map<String, String> settings(List<String> settingsArgs) {
    final Map<String, String> passed = new HashMap<>();
    for (int i = 0; i + 1 < settingsArgs.size(); i += 2) {
      passed.put(settingsArgs.get(i), settingsArgs.get(i + 1));
    }
    final Map<String, String> settings = new LinkedHashMap<>();
    for (String flag : SETTING_LABELS.keySet()) {
      settings.put(settingKey(flag), passed.getOrDefault(flag, ""));
    }
    settings.put(NOTATION_KEY, LibraryMeta.MODIFIED_SEQUENCE_FORMAT);
    return settings;
  }

  private static String settingKey(String flag) {
    return SETTING_PREFIX + flag.substring(2);
  }

  /**
   * Why FragSpecLib runs again in a resumed run with these {@code settings} ({@link #settings}),
   * given {@code parquet}, the library an earlier run built, or null when it need not: its footer
   * cannot be read, records none of the settings, as when an older FragPipe built it, records
   * one that differs, or records its modified sequences in another notation than FragSpecLib
   * writes, or in none, as when an older FragSpecLib built it ({@value #NOTATION_KEY}). Each is
   * compared as the string FragPipe writes, so that only a setting that changed differs, never how
   * a number is written.
   */
  static String settingsChanged(Path parquet, Map<String, String> settings) {
    final Map<String, String> recorded;
    try {
      recorded = LibraryMeta.footer(parquet);
    } catch (IOException | RuntimeException e) {
      return "the footer of " + parquet + ", which records the Empirical Library settings it was built "
          + "with, cannot be read (" + (e.getMessage() == null ? e.toString() : e.getMessage()) + ")";
    }
    if (settings.keySet().stream().noneMatch(recorded::containsKey)) {
      return parquet + " records none of the Empirical Library settings it was built with, as when an "
          + "older FragPipe built it";
    }
    final List<String> changed = new ArrayList<>();
    for (Entry<String, String> label : SETTING_LABELS.entrySet()) {
      final String key = settingKey(label.getKey());
      final String before = recorded.get(key);
      final String now = settings.get(key);
      if (!Objects.equals(before, now)) {
        changed.add("\"" + label.getValue() + "\" " + shown(before) + " -> " + shown(now));
      }
    }
    if (!changed.isEmpty()) {
      return "the earlier run built " + parquet + " with other Empirical Library settings: "
          + String.join("; ", changed);
    }
    final String notation = recorded.get(NOTATION_KEY);
    final String now = settings.get(NOTATION_KEY);
    if (notation == null) {
      return parquet + " records no notation of its modified sequences, as when an older FragSpecLib "
          + "built it, which wrote a '_' before a terminal modification and a mass unsigned, as "
          + "_[123.4567]PEPTIDEK, where FragSpecLib now writes n[+123.4567]PEPTIDEK";
    }
    return notation.equals(now) ? null : parquet + " records its modified sequences in notation "
        + shown(notation) + ", where FragSpecLib now writes notation " + now;
  }

  /** A setting's value as a reason tells it: "(none)" when empty, "(not recorded)" when absent. */
  private static String shown(String value) {
    return value == null ? "(not recorded)" : value.isEmpty() ? "(none)" : value;
  }

  /** Whether {@code library}, as a panel gives it, is {@code file}, compared as absolute, normalized paths. */
  static boolean names(String library, Path file) {
    if (library == null || library.trim().isEmpty()) {
      return false;
    }
    try {
      return Paths.get(library.trim()).toAbsolutePath().normalize().equals(file);
    } catch (InvalidPathException e) {
      return false;
    }
  }

  /**
   * The library files of a group that this step does not write, which are deleted before
   * FragSpecLib runs: {@value #LIBRARY_TSV} when no step reads it ({@link #isTsvRead}). Left in
   * place, an earlier run's library would sit beside this run's looking just as current, and DIA-NN,
   * re-quantifying without the Empirical Library step, or FragViz could read it.
   */
  static List<Path> notWritten(boolean isTsvRead, Path groupWd) {
    return isTsvRead ? List.of() : List.of(libraryTsv(groupWd));
  }

  /** The library files of a group that this step writes: {@value #LIBRARY_PARQUET}, and {@value #LIBRARY_TSV} when it is read. */
  static List<Path> written(boolean isTsvRead, Path groupWd) {
    return isTsvRead ? List.of(libraryParquet(groupWd), libraryTsv(groupWd)) : List.of(libraryParquet(groupWd));
  }

  private String runAgainReason = "";

  public CmdFragSpecLib(boolean isRun, Path workDir) {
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
   * @param isDryRun a dry run, which writes no {@value #META}
   * @param fraggerParams the MSFragger parameter file of the search, which FragSpecLib reads the
   *     fragment ion types, labile rules and precursor tolerance from
   * @param meta the MSFragger tab's digestion rule and the FASTA the DIA engines are given, which
   *     FragSpecLib records in the Parquet footer, followed there by the panel's settings
   *     ({@link #settings})
   * @param isTsvRead a step of this run reads {@value #LIBRARY_TSV}, which FragPipe then writes from
   *     {@value #LIBRARY_PARQUET} once FragSpecLib has written it ({@link #isTsvRead})
   * @param isResumed the run resumes an earlier one in which FragSpecLib finished: it runs again
   *     ({@link #runAgainReason}) unless that run wrote every library file this one reads, and the
   *     footer of its {@value #LIBRARY_PARQUET} records the settings the panel has
   *     ({@link #settingsChanged})
   * @param jarFragpipe FragPipe's jar, which deletes the library file this run does not write
   *     ({@link #notWritten}) and writes {@value #LIBRARY_TSV}
   */
  public boolean configure(Component comp, boolean isDryRun, Map<LcmsFileGroup, Path> mapGroupsToProtxml, InputDataType dataType, int threads, Path fraggerParams, boolean isRunMsfragger,
      LibraryMeta meta, boolean isTsvRead, boolean isResumed, Path jarFragpipe) {

    initPreConfig();

    final String binPath = FragSpecLib.getBinPath();
    if (binPath == null) {
      showError(comp, "FragSpecLib not found", "Could not locate the FragSpecLib binary in the tools directory (expected " + FragSpecLib.BIN.forThisPlatform() + ").");
      return false;
    }

    final Path dataDir = FragSpecLib.getDataDir();
    if (!Files.isDirectory(dataDir) || !Files.isRegularFile(dataDir.resolve("unimod.xml"))) {
      showError(comp, "FragSpecLib data missing", "FragSpecLib data assets were not found in " + dataDir + " (expected unimod.xml). The installation may be incomplete.");
      return false;
    }

    // FragSpecLib reads mzML only (timsTOF .d and Thermo .raw are parsed to _uncalibrated.mzML upstream).
    final String[] compatibleExts = new String[]{".d", ".mzml", ".raw"};
    final Predicate<String> isFileCompatible = fn -> Arrays.stream(compatibleExts).anyMatch(ext -> fn.toLowerCase().endsWith(ext));

    boolean isIncompatibleInputs = mapGroupsToProtxml.keySet().stream()
        .flatMap(g -> g.lcmsFiles.stream())
        .anyMatch(lcms -> isFileCompatible.negate().test(lcms.getPath().getFileName().toString()));
    if (isIncompatibleInputs) {
      final String msg = String.format("Empirical spectral library generation with %s is currently only compatible with %s input files. You can convert your data using msconvert from ProteoWizard.", "FragSpecLib", String.join(", ", compatibleExts));
      if (Fragpipe.headless) {
        log.error(msg);
      } else {
        JOptionPane.showMessageDialog(comp, msg, "Incompatible input data", JOptionPane.WARNING_MESSAGE);
      }
      return false;
    }

    final FragSpecLibPanel panel = Fragpipe.getStickyStrict(FragSpecLibPanel.class);

    // Validate inputs the standalone binary would otherwise reject mid-run with an opaque error.
    if (fraggerParams == null) {
      showError(comp, "No MSFragger parameter file", "FragSpecLib: there are no DDA, DIA, GPF-DIA, DIA-Lib, or DDA+ data, so there is no MSFragger parameter file to read the search settings from.");
      return false;
    }
    // MSFragger writes the file while it is configured, so it only has to be on disk already when
    // this run re-uses the results of an earlier search.
    if (!isRunMsfragger && !Files.isReadable(fraggerParams)) {
      showError(comp, "MSFragger parameter file missing", "FragSpecLib reads the MSFragger search settings from " + fraggerParams
          + ", which does not exist, and MSFragger is not enabled in this run to write it. "
          + "Please enable MSFragger, or, to re-use an earlier search, copy that search's MSFragger parameter file to this path.");
      return false;
    }

    // When "User provided ... file" is selected, ensure a real file was actually given.
    if (panel.isRtCalFile()) {
      final String err = validateCalFilePath(panel.getRtRef(), "RT");
      if (err != null) {
        showError(comp, "Invalid calibration file", err);
        return false;
      }
    }
    if (panel.isImCalFile()) {
      final String err = validateCalFilePath(panel.getImRef(), "IM");
      if (err != null) {
        showError(comp, "Invalid calibration file", err);
        return false;
      }
    }

    final List<String> settingsArgs = settingsArgs(panel.getRtRef(), panel.getImRef(), panel.getMaxDeltaPpm());
    final Map<String, String> settings = settings(settingsArgs);

    for (Entry<LcmsFileGroup, Path> e : mapGroupsToProtxml.entrySet()) {
      final LcmsFileGroup group = e.getKey();
      final Path groupWd = group.outputDir(wd);

      // FragSpecLib is psm.tsv-based: it reads psm.tsv + peptide.tsv from the group output dir.
      final Path psmTsv = groupWd.resolve("psm.tsv");
      final Path peptideTsv = groupWd.resolve("peptide.tsv");
      final Path filelist = groupWd.resolve("filelist_fragspeclib.txt");
      final Path metaFile = groupWd.resolve(META);

      // Resolve the mzML spectra for each input run (timsTOF .d and Thermo .raw are
      // parsed to <stem>_uncalibrated.mzML earlier in the pipeline).
      final List<String> lcmsfiles = group.lcmsFiles.stream()
          .map(lcms -> {
            final String fn = lcms.getPath().getFileName().toString();
            final String fnSansExt = FilenameUtils.removeExtension(fn);
            final boolean isTimsTOF = dataType == InputDataType.ImMsTimsTof;
            final boolean isRaw = fn.toLowerCase().endsWith(".raw");
            final String sansSuffix = lcms.getPath().toAbsolutePath().getParent().resolve(fnSansExt).toString();
            if ((isTimsTOF && fn.toLowerCase().endsWith(".d")) || isRaw) {
              return sansSuffix + "_uncalibrated.mzML";
            } else {
              return lcms.getPath().toString();
            }
          }).collect(Collectors.toList());

      // Real runs create the group directory before configuration; dry runs do not, so guard on it.
      if (Files.exists(groupWd)) {
        try (BufferedWriter bw = Files.newBufferedWriter(filelist)) {
          for (String f : lcmsfiles) {
            bw.write(f);
            bw.newLine();
          }
        } catch (IOException ex) {
          throw new UncheckedIOException(ex);
        }
      }
      // The library metadata, with the settings after it, beside it. A dry run checks it but writes
      // nothing, not even into a directory that exists: an earlier run's file there records what its
      // library's footer holds.
      try {
        meta.and(settings).write(metaFile, isDryRun);
      } catch (IllegalArgumentException | IOException ex) {
        showError(comp, "Library metadata not written", "FragSpecLib: could not write " + metaFile + ": " + ex.getMessage());
        return false;
      }

      // A run that resumes after FragSpecLib finished skips it, and its steps read what the earlier
      // run wrote. FragSpecLib runs again when that is not every file they read, as when the
      // workflow was edited in between, or when the library's footer does not record the settings
      // this run has, or the notation of the modified sequences FragSpecLib writes. The footer, not
      // the metadata file, which this run has just written again.
      if (isResumed) {
        final List<Path> missing = written(isTsvRead, groupWd).stream()
            .filter(f -> !Files.isReadable(f)).collect(Collectors.toList());
        if (!missing.isEmpty()) {
          runAgainReason = "the earlier run did not write "
              + missing.stream().map(Path::toString).collect(Collectors.joining(" or ")) + ", which this run reads";
        } else {
          final String changed = settingsChanged(libraryParquet(groupWd), settings);
          if (changed != null) {
            runAgainReason = changed;
          }
        }
      }

      // The library.tsv an earlier run left, when no step of this run reads one: deleted just before
      // FragSpecLib runs, so a dry run leaves it in place; non-fatal, as a file open elsewhere
      // cannot be deleted on Windows.
      final List<Path> notWritten = notWritten(isTsvRead, groupWd);
      if (!notWritten.isEmpty()) {
        for (ProcessBuilder pbDelete : ToolingUtils.pbsDeleteFiles(jarFragpipe, true, notWritten)) {
          pbis.add(new PbiBuilder().setPb(pbDelete).setName(getCmdName() + " delete the library no step reads")
              .setIgnoreNonZeroExit(true).create());
        }
      }

      final List<String> cmd = new ArrayList<>();
      cmd.add(binPath);
      cmd.add("--psm");
      cmd.add(psmTsv.toString());
      cmd.add("--peptide");
      cmd.add(peptideTsv.toString());
      cmd.add("--spectra-list");
      cmd.add(filelist.toString());
      cmd.add("--workdir");
      cmd.add(groupWd.toString());
      cmd.add("--data-dir");
      cmd.add(dataDir.toString());
      cmd.add("--threads");
      cmd.add(String.valueOf(threads));
      cmd.add("--fragger-params");
      cmd.add(fraggerParams.toString());
      cmd.addAll(settingsArgs);
      cmd.addAll(libraryArgs(metaFile));

      final ProcessBuilder pb = new ProcessBuilder(cmd);
      pb.directory(groupWd.toFile());
      pbis.add(PbiBuilder.from(pb));

      // library.tsv for the steps that read no Parquet, written from the library.parquet just written
      if (isTsvRead) {
        final List<String> toTsv = new ArrayList<>(Fragpipe.getJavaCmd());
        toTsv.add("-cp");
        toTsv.add(ToolingUtils.fragpipeLibsClasspath(jarFragpipe));
        toTsv.add(LibraryToTsv.class.getCanonicalName());
        toTsv.add(libraryParquet(groupWd).toString());
        toTsv.add(libraryTsv(groupWd).toString());
        final ProcessBuilder pbTsv = new ProcessBuilder(toTsv);
        pbTsv.directory(groupWd.toFile());
        pbis.add(new PbiBuilder().setPb(pbTsv).setName(getCmdName() + " write " + LIBRARY_TSV).create());
      }
    }

    isConfigured = true;
    return true;
  }

  /**
   * What a command states about the library it writes: its {@code --format}, Parquet, so that
   * FragSpecLib's own default never decides, and the library metadata file ({@value #META}),
   * absolute.
   */
  static List<String> libraryArgs(Path metaFile) {
    final List<String> args = new ArrayList<>();
    args.add("--format");
    args.add(FORMAT_PARQUET);
    args.add("--meta");
    args.add(metaFile.toAbsolutePath().normalize().toString());
    return args;
  }

  /**
   * The FASTA as FragDIA and MSBooster's predictors are given it, and as every library builder
   * records it in {@code database_name} ({@link LibraryMeta}): absolute and normalized, so that a
   * Parquet library's footer has one form whichever tool wrote it.
   */
  static String fastaArg(String fastaFile) {
    return Paths.get(fastaFile).toAbsolutePath().normalize().toString();
  }

  private static void showError(Component comp, String title, String msg) {
    if (Fragpipe.headless) {
      log.error(msg);
    } else {
      JOptionPane.showMessageDialog(comp, msg, title, JOptionPane.ERROR_MESSAGE);
    }
  }

  /** Returns an error message if a user-provided calibration file path is blank or missing, else null. */
  private static String validateCalFilePath(String path, String which) {
    if (path == null || path.trim().isEmpty()) {
      return "FragSpecLib: " + which + " calibration is set to \"User provided ... file\", but no file was selected.";
    }
    if (!Files.isRegularFile(Paths.get(path.trim()))) {
      return "FragSpecLib: " + which + " calibration file does not exist: " + path;
    }
    return null;
  }
}
