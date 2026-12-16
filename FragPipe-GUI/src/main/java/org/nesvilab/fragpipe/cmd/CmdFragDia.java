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

import static org.nesvilab.fragpipe.Version.PROGRAM_TITLE;
import static org.nesvilab.fragpipe.cmd.ToolingUtils.generateLFQExperimentAnnotation;
import static org.nesvilab.fragpipe.tabs.TabWorkflow.manifestExt;
import static org.nesvilab.utils.OsUtils.isUnix;
import static org.nesvilab.utils.OsUtils.isWindows;
import static org.nesvilab.utils.SwingUtils.showErrorDialogWithStacktrace;

import java.awt.Component;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.Collections;
import java.util.Comparator;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.function.Predicate;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import javax.swing.JOptionPane;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.fragpipe.tabs.TabLibraryBuilder;
import org.nesvilab.fragpipe.tabs.ToolsFolder;
import org.nesvilab.fragpipe.tools.fragdia.FragDia;
import org.nesvilab.fragpipe.tools.fragger.Mod;
import org.nesvilab.fragpipe.tools.fragger.MsfraggerParams;
import org.nesvilab.fragpipe.util.MassOffsetUtils;
import org.nesvilab.utils.StringUtils;
import org.nesvilab.utils.SwingUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * Builds and runs the standalone Rust <b>FragDIA</b> DIA search &amp; quantification engine, an
 * alternative to {@link CmdDiann}. The two are radios in one group in
 * {@link org.nesvilab.fragpipe.tools.DiaQuantification}, so at most one is enabled.
 * <p>
 * FragDIA writes its own reports into {@code <group>/}{@value #OUTPUT_DIR}: {@code
 * precursor.parquet}, {@code pass_2_library.tsv} under two-pass library refinement, and one set of
 * combined files — {@code combined_{precursor,peptide,protein,gene}.tsv} and, with a mod tag, two
 * site files, each one for all tags, whose {@code Modification} column names each row's tag:
 * {@code combined_site.tsv}, a row per site, and {@code combined_multi_site.tsv}, a row per
 * peptide's span of tag residues, number of tag modifications and the sites localized among them,
 * as in TMT-Integrator's multi-site reports — holding the quantity the panel's intensity mode
 * names: the MS1/fragment blend, the fragment quantity or the MS1 quantity. When the blend
 * cannot be fitted, the files hold the fragment quantity, without a warning; the footer of
 * precursor.parquet records why.
 * It annotates them from the FASTA and the library itself and places the sites of the mod tags
 * itself, so neither the DIA-NN propagation step nor FragReporter runs on its output. A mod tag
 * alone has FragDIA localize the sites itself, from the DIA data, with any library: it writes its
 * decisions into {@value #SITE_LOCALIZATION_TSV} and places the sites of the site files from them.
 * No localization is carried over from psm.tsv or from the library's modification positions, so
 * FragDIA is never named psm.tsv.
 * With "Generate MSstats input", {@code --msstats 1}, it also writes the MSstats input,
 * {@value #MSSTATS_CSV}, and {@value #MSSTATS_PTM_CSV} with a mod tag, from FragPipe's manifest,
 * named with {@code --manifest}: each file's experiment is MSstats's Condition and its
 * bioreplicate the BioReplicate.
 * <p>
 * A normal run is one invocation per group, in FragDIA's {@code two-pass} mode unless the panel's
 * two-pass library refinement box is cleared. Turning it off is not a flag: it is the absence
 * of the {@code two-pass} subcommand.
 * With "Reuse existing precursor.parquet" the run is instead {@code report-from-parquet} over the
 * {@code precursor.parquet} an earlier run wrote, which writes the combined and site reports again
 * at the panel's thresholds and site settings without searching. With a mod tag it reads the
 * {@value #SITE_LOCALIZATION_TSV} that search wrote, so the search must have had a mod tag too: a
 * re-report whose output folder has no such file is refused before it runs. So is a re-report of a
 * parquet whose footer records no {@value #REPORT_FORMAT_KEY} or one other than
 * {@value #REPORT_FORMAT}, the only one the pinned FragDIA reads, as one an older FragDIA wrote
 * ({@link #oldParquetRefusal}).
 * <p>
 * FragDIA quantifies the files typed DIA and DIA-Quant, and runs only when a group has one. Under
 * two-pass library refinement, and not under multiplexed DIA, it is given the group's DIA-Lib
 * files too ({@link Settings#searchesDiaLib}), which it searches in Pass 1 only:
 * they count in the library-formation FDR and the two-pass library and seed Pass 2, and are neither
 * searched in Pass 2 nor reported. FragDIA tells them apart by the data type in FragPipe's
 * manifest, which every search names with {@code --manifest}. Otherwise they are left out, as
 * FragDIA refuses a library-only input without a second pass and under multiplexed DIA, and the
 * run log says so ({@link #diaLibNote()}).
 * <p>
 * FragDIA takes no digestion flag: it reads the digestion rule from the footer of the Parquet
 * library it searches, where the library builders record the MSFragger tab's rule
 * ({@link LibraryMeta}), and searches a library without one, a TSV library included, as
 * strict trypsin. So the library this run builds is handed over as Parquet: the EmpLib's
 * {@value CmdFragSpecLib#LIBRARY_PARQUET}, and the predicted library, which is written in Parquet
 * whenever FragDIA quantifies ({@link CmdTransferLearning#predictedLibraryFormat}), and from a
 * prediction server as the folder of its Parquet files, where the Predicted Library panel's "Save
 * library as" puts it ({@link PredictedLibrary#forFragDia}). A library named
 * on the panel is handed over as it is.
 * <p>
 * With "Multiplexed DIA" checked, the search is given the panel's light, medium and heavy labels,
 * and FragDIA reports each channel of a run as a run of its own, {@code <file>@L},
 * {@code <file>@M} and {@code <file>@H}. FragDIA searches the library this run builds as it is,
 * though it holds precursors of several channels: it merges the channels' entries of each peptide
 * form into one, searched in every channel at its channel's masses. It refuses such a library whose
 * own decoy rows are labelled as another channel than the one it searches the library from, as a
 * predicted library's decoys are, so "Use library decoys" is refused with the predicted library
 * before the run ({@link #plexLibDecoysRefusal}). FragDIA writes no MSstats
 * input for the channels, so none is asked for with "Multiplexed DIA" checked, whatever "Generate
 * MSstats input" says. A mod tag still has FragDIA localize the sites of each channel, mostly at
 * the channel's own masses.
 * <p>
 * Every flag FragPipe builds goes before the mode name and the user's own options after it.
 */
public class CmdFragDia extends CmdBase {

  private static final Logger log = LoggerFactory.getLogger(CmdFragDia.class);
  public static final String NAME = "FragDIA";
  /**
   * Output folder, relative to the group working directory. The same folder DIA-NN writes to: the
   * two engines are mutually exclusive, and everything downstream has one path to look at.
   */
  public static final String OUTPUT_DIR = "dia-quant-output";
  /** The precursor table a search writes and {@code report-from-parquet} reads back. */
  public static final String PRECURSOR_PARQUET = "precursor.parquet";
  /** The key of {@value #PRECURSOR_PARQUET}'s footer that records the format of its reports. */
  static final String REPORT_FORMAT_KEY = "report:format";
  /**
   * The {@value #REPORT_FORMAT_KEY} of the FragDIA {@code components.json} pins, the only one its
   * {@code report-from-parquet} reads (FragDIA's {@code REPORT_FORMAT}, in
   * {@code crates/fd-core/src/output/report/table.rs}). Update it with each pin that bumps it.
   */
  static final String REPORT_FORMAT = "5";
  /**
   * The flags FragDIA 0.12 renamed, which it refuses under their old names since, in the order a
   * search states them. FragPipe sets all of them itself ({@link #oldFlagRefusal}).
   */
  static final List<RenamedFlag> RENAMED_FLAGS = List.of(
      new RenamedFlag("--threads", "--num-threads", "0.12",
          "from Parallelism in the Workflow tab"),
      new RenamedFlag("--lib", "--spectral-library", "0.12", "to the library this run builds, or "
          + "to the one in \"Spectral library (optional)\" in the FragDIA panel"),
      new RenamedFlag("--out", "--output-dir", "0.12", "to the group's " + OUTPUT_DIR + " folder"),
      new RenamedFlag("--fasta", "--protein-database", "0.12", "from the Database tab"),
      new RenamedFlag("--report-decoys", "--include-decoys", "0.12",
          "from \"Include decoys in reports\" in the FragDIA panel"));
  /**
   * The flags FragDIA removed, which it refuses since as an unexpected argument
   * ({@link #oldFlagRefusal}).
   */
  static final List<RemovedFlag> REMOVED_FLAGS = List.of(
      new RemovedFlag("--fragment-shift-decoys", "0.13", "as " + NAME + " now runs the "
          + "modification-form check itself, in every search but a multiplexed DIA one"));
  /**
   * FragDIA's combined files, one set whatever the intensity mode; its site files, written only
   * with a mod tag, are {@link #SITE_FILES}.
   */
  static final Set<String> COMBINED_FILES = Set.of("combined_precursor.tsv",
      "combined_peptide.tsv", "combined_protein.tsv", "combined_gene.tsv");
  /**
   * FragDIA's site file, one for all mod tags: the rows of each tag together, in the order the tags
   * are given, its {@code Modification} column, the second, naming the row's tag as given
   * ({@code STY:79.96633}). Written whenever a tag is given, a header only when no site passes.
   */
  static final String COMBINED_SITE_TSV = "combined_site.tsv";
  /**
   * FragDIA's multi-site file, written beside {@value #COMBINED_SITE_TSV} whenever that is, one for
   * all mod tags in the same way: a row per tag, protein, peptide's span of tag residues, number of
   * tag modifications and the sites localized among them, its {@code Index}
   * {@code <Protein ID>_<start>_<end>_<sites>_<localized>[_<localized sites>]}
   * ({@code P12345_123_128_2_1_S123}), as in TMT-Integrator's multi-site reports. A precursor that
   * localizes none of its sites still has a row, its Index ending in {@code _0}. A header only when
   * no tag has a row.
   */
  static final String COMBINED_MULTI_SITE_TSV = "combined_multi_site.tsv";
  /** FragDIA's site files, which it writes only with a mod tag. */
  static final Set<String> SITE_FILES = Set.of(COMBINED_SITE_TSV, COMBINED_MULTI_SITE_TSV);
  /**
   * The MSstats input FragDIA writes into {@value #OUTPUT_DIR} under "Generate MSstats input", and
   * DIA-NN's conversion too under its own box.
   */
  public static final String MSSTATS_CSV = "msstats.csv";
  /**
   * The MSstatsPTM input, written beside {@value #MSSTATS_CSV} with a mod tag, its sites placed by
   * FragDIA's own site localization.
   */
  public static final String MSSTATS_PTM_CSV = "msstats_ptm.csv";
  static final Set<String> MSSTATS_FILES = Set.of(MSSTATS_CSV, MSSTATS_PTM_CSV);
  /**
   * FragDIA's site localization decisions, which a search with a mod tag writes into
   * {@value #OUTPUT_DIR} and places the sites of the site files and {@value #MSSTATS_PTM_CSV} from,
   * and which {@code report-from-parquet} with a mod tag reads back.
   */
  public static final String SITE_LOCALIZATION_TSV = "site_localization.tsv";
  /** Run labels FragDIA refuses, since its combined files name columns after them. */
  static final List<String> RESERVED_RUN_LABELS = List.of("Combined", "Combined Total", "Combined Unique");
  /** FragDIA's tolerance for matching a mod tag to a library modification, in Da. */
  static final double MOD_TAG_TOLERANCE = 0.01;
  /** {@code --channel-normalization}: each channel of each file normalized on its own. */
  public static final String CHANNEL_NORMALIZATION_CHANNEL = "channel";
  /** {@code --channel-normalization}: one correction per file, keeping the ratios between its channels. */
  public static final String CHANNEL_NORMALIZATION_FILE = "file";
  /**
   * {@code --intensity-mode}: the MS1 and fragment quantities blended, FragDIA's default; the
   * fragment quantity when the blend cannot be fitted.
   */
  public static final String INTENSITY_MODE_BLEND = "blend";
  /** {@code --intensity-mode}: the fragment quantity, never blended. */
  public static final String INTENSITY_MODE_MS2 = "ms2";
  /** {@code --intensity-mode}: the MS1 isotope area. */
  public static final String INTENSITY_MODE_MS1 = "ms1";
  /** FragDIA's protein inference switch, {@code 1} on, {@code 0} off ({@link #proteinInferenceArgs}). */
  public static final String PROTEIN_INFERENCE = "--protein-inference";

  /**
   * The formats FragDIA is given, always the files of the Workflow tab as they are: never the
   * {@code _uncalibrated.mzML} or {@code _calibrated.mzML} MSFragger writes, nor diaTracer's or
   * DIA-Umpire's output. A Thermo {@code .raw} is read through MSFragger's Thermo reader
   * ({@code ext/thermo/BatmassIoThermoServer[.exe]}) and a Bruker {@code .d} through Bruker's
   * timsdata library, each named to FragDIA with {@code --lib-path}.
   */
  private static final List<String> SUPPORTED_FORMATS = Arrays.asList("mzML", "d", "raw");

  /**
   * One trimmed {@code <residues>:<mass>} item of a mod tag list, as FragDIA parses it: the
   * residues run up to the colon, and the mass after it is trimmed.
   */
  static final Pattern MOD_TAG = Pattern.compile(
      "([A-Za-z]+):\\s*([+-]?(?:\\d+(?:\\.\\d*)?|\\.\\d+)(?:[eE][+-]?\\d+)?)");

  /**
   * The FragDIA panel's values that a command line is built from, so that the command can be
   * built, and tested, without the panel.
   *
   * @param twoPass two-pass library refinement as checked: FragDIA's {@code two-pass} mode, whose
   *     search is given the DIA-Lib files too, but for multiplexed DIA ({@link #searchesDiaLib})
   * @param libDecoys the library's own decoy rows, tagged with FragPipe's decoy tag, are the FDR
   *     null instead of the decoys FragDIA generates
   * @param normalization a search normalizes the quantities across runs at FragDIA's default
   *     level; false reports them raw, with {@code --normalization 0}
   * @param cmdOpts the user's own FragDIA options as typed, passed after FragPipe's flags and the
   *     mode name, {@code two-pass}, when there is one; a
   *     {@value #PROTEIN_INFERENCE} among them replaces FragPipe's ({@link #proteinInferenceArgs}),
   *     and a flag FragDIA renamed, under its old name, or removed is refused ({@link #oldFlagRefusal})
   * @param modTag the mod tag list as typed, trimmed; empty or {@code none} for no site reports.
   *     Any other has FragDIA localize the sites of the tags itself, from the DIA data
   * @param minSiteProb the probability a site is localized at, FragDIA's {@code --min-site-prob}
   * @param cleavageBlock FragDIA's {@code --cleavage-block}, {@code hard}, {@code soft} or
   *     {@code off}: whether a modification that blocks the enzyme may sit on the residue the
   *     enzyme cut at ({@link #cleavageBlockArgs})
   * @param intensityMode FragDIA's {@code --intensity-mode}, the quantity the combined files hold:
   *     {@value #INTENSITY_MODE_BLEND}, {@value #INTENSITY_MODE_MS2} or {@value #INTENSITY_MODE_MS1}
   * @param maxlfq fill the MaxLFQ columns of the combined peptide, protein, gene and site files
   * @param reportDecoys write the decoy matches into precursor.parquet and the combined precursor,
   *     peptide, protein and gene files, marked by an {@code Is Decoy} column
   * @param msstats "Generate MSstats input" as checked; FragDIA is asked for the MSstats input,
   *     {@value #MSSTATS_CSV}, and {@value #MSSTATS_PTM_CSV} with a mod tag, from FragPipe's
   *     manifest, only without multiplexed DIA ({@link #writesMsstats})
   * @param plex quantify the multiplexed DIA channels named by {@code light}, {@code medium} and
   *     {@code heavy}
   * @param light the light channel's labels as FragDIA takes them, such as {@code K0;R0}; empty for
   *     no light channel
   * @param medium the medium channel's labels; empty for none
   * @param heavy the heavy channel's labels; empty for none
   * @param channelNormalization FragDIA's {@code --channel-normalization},
   *     {@value #CHANNEL_NORMALIZATION_CHANNEL} or {@value #CHANNEL_NORMALIZATION_FILE}
   * @param channelQ the threshold on the channel q-value, FragDIA's {@code --channel-q}
   */
  public record Settings(double precursorTol, double fragmentTol, boolean autoTol, boolean twoPass,
      boolean libDecoys, boolean normalization,
      String cmdOpts,
      String modTag, double minSiteProb, String cleavageBlock, double runPrecursorQ,
      double globalPrecursorQ, double runPeptideQ, double globalPeptideQ, double runProteinQ,
      double globalProteinQ,
      String intensityMode, boolean maxlfq, boolean reportDecoys,
      boolean msstats, boolean plex, String light, String medium, String heavy,
      String channelNormalization, double channelQ) {

    /** Whether site reports were asked for: a tag list other than nothing or FragDIA's {@code none}. */
    public boolean hasModTag() {
      return modTag != null && !modTag.isEmpty() && !modTag.equals("none");
    }

    /**
     * How many of the light, medium and heavy channels have labels; multiplexed DIA needs two at
     * least.
     */
    public int plexChannelCount() {
      return (int) Stream.of(light, medium, heavy).filter(l -> l != null && !l.isEmpty()).count();
    }

    /**
     * Whether FragDIA is asked for the MSstats input, with {@code --msstats 1}: "Generate MSstats
     * input" checked, and not multiplexed DIA, whose channels FragDIA writes no MSstats input
     * for. It refuses {@code --msstats 1} in a search given channels, and on the precursor.parquet
     * of one, which "Reuse existing precursor.parquet" reports from with "Multiplexed DIA" checked.
     */
    public boolean writesMsstats() {
      return msstats && !plex;
    }

    /**
     * Whether a search is given the DIA-Lib files: two-pass library refinement checked, and not
     * "Multiplexed DIA". FragDIA searches a DIA-Lib file in Pass 1 only, where it refines the
     * two-pass library, and reports none; it refuses one without a second pass, and under
     * multiplexed DIA.
     */
    public boolean searchesDiaLib() {
      return twoPass && !plex;
    }

    /**
     * Whether the user's options state {@value #PROTEIN_INFERENCE} themselves, as
     * {@code --protein-inference 0} or {@code --protein-inference=0}. FragDIA refuses the flag
     * twice, so FragPipe's own is then left out; the value is FragDIA's to check.
     */
    public boolean optsStateProteinInference() {
      if (cmdOpts == null || cmdOpts.isEmpty()) {
        return false;
      }
      return StringUtils.splitCommandLine(cmdOpts).stream().anyMatch(
          t -> t.equals(PROTEIN_INFERENCE) || t.startsWith(PROTEIN_INFERENCE + "="));
    }
  }

  /** A parsed mod tag: residues as typed (upper case) and the mass. */
  record ModTag(String residues, double mass) {
  }

  /**
   * A flag FragDIA renamed ({@link #RENAMED_FLAGS}).
   *
   * @param version the FragDIA version that renamed it
   * @param setBy how FragPipe sets it, as the refusal names it after "FragPipe sets"
   */
  record RenamedFlag(String oldName, String newName, String version, String setBy) {
  }

  /**
   * A flag FragDIA removed ({@link #REMOVED_FLAGS}).
   *
   * @param version the FragDIA version that removed it
   * @param why why it is no longer needed, as the refusal names it
   */
  record RemovedFlag(String name, String version, String why) {
  }

  /** What the run log says about the DIA-Lib files a search leaves out ({@link #diaLibNote()}). */
  private String diaLibNote = "";

  public CmdFragDia(boolean isRun, Path workDir) {
    super(isRun, workDir);
  }

  /**
   * What the run log says about the DIA-Lib files the search leaves out, set by {@link #configure},
   * or an empty string if it leaves none out: without two-pass library refinement, or under
   * multiplexed DIA, FragDIA is not given them ({@link Settings#searchesDiaLib}). A re-report
   * searches nothing, so it says nothing.
   */
  public String diaLibNote() {
    return diaLibNote;
  }

  /**
   * The note on {@code diaLibFiles} DIA-Lib files a search with these settings leaves out, or an
   * empty string if it leaves none out. Without two-pass library refinement the note names that
   * box, whether or not "Multiplexed DIA" is checked too, as it alone keeps them out.
   */
  static String diaLibNote(Settings s, int diaLibFiles) {
    if (diaLibFiles == 0 || s.searchesDiaLib()) {
      return "";
    }
    final String which = diaLibFiles == 1 ? "the DIA-Lib file is"
        : "the " + diaLibFiles + " DIA-Lib files are";
    return (s.twoPass() ? "\"Multiplexed DIA\" is checked" : NAME + " two-pass is off") + ", so " + which
        + " not searched by " + NAME + ".";
  }

  @Override
  public String getCmdName() {
    return NAME;
  }

  /**
   * @param extLibsBruker MSFragger's {@code ext/bruker} folder, for a diaPASEF {@code .d}
   * @param extLibsThermo MSFragger's {@code ext/thermo} folder holding the Thermo reader of this
   *     platform ({@link CmdMsfragger#searchExtLibsThermo}), for a {@code .raw} input
   * @param libraryPath the panel's "Spectral library (optional)", null or blank for the library
   *     this run builds
   * @param fastaFile the FASTA the reports are annotated from, the one DIA-NN and the reporters get
   * @param isTransferLearningPrediction the Predicted Library step predicts a library in
   *     this run, which FragDIA is then fed as {@link CmdTransferLearning#FORMAT_PARQUET} unless the
   *     panel names a library
   * @param isLocalPrediction FragCast predicts it on this machine, into one file, rather than a
   *     prediction server, into a folder of Parquet files ({@link PredictedLibrary#forFragDia})
   * @param predictedLibraryPath the Predicted Library panel's "Save library as (optional)", where
   *     the predicted library is written, resolved as the prediction step resolves it
   *     ({@link PredictedLibrary#forFragDia}); blank for the output directory
   * @param decoyTag FragPipe's decoy tag, named to FragDIA when the panel uses the library's decoys
   * @param msfraggerParams the MSFragger tab's settings, for checking the mod tags against the
   *     searched modifications
   * @param settings the FragDIA panel's settings
   * @param skipQuant re-report from an earlier run's {@value #PRECURSOR_PARQUET} instead of
   *     searching; with a mod tag, from its {@value #SITE_LOCALIZATION_TSV} too, without which the
   *     run is refused
   * @param license the license file FragPipe found
   *     ({@link org.nesvilab.fragpipe.FragpipeLocations#locateLicense}), named to FragDIA with
   *     {@code --license}, or null for none; FragpipeRun names it to a commercial FragDIA only
   */
  public boolean configure(Component comp,
      Collection<LcmsFileGroup> lcmsFileGroups,
      int nThreads,
      String libraryPath,
      boolean isRunExpSpecLib,
      Path extLibsBruker,
      Path extLibsThermo,
      boolean isTransferLearningPrediction,
      boolean isLocalPrediction,
      String predictedLibraryPath,
      String fastaFile,
      String decoyTag,
      MsfraggerParams msfraggerParams,
      Path jarFragpipe,
      boolean isDryRun,
      Settings settings,
      boolean skipQuant,
      Path license) {

    initPreConfig();
    diaLibNote = "";

    final String binPath = FragDia.getBinPath();
    if (binPath == null) {
      showError(comp, "FragDIA not found",
          "Could not locate the FragDIA binary in the tools directory (expected "
              + FragDia.getExpectedBinRelPath() + ").");
      return false;
    }

    if (!isWindows() && !isUnix()) {
      log.error("FragDIA only works in Windows and Linux.");
      return false;
    }

    if (fastaFile == null || fastaFile.isEmpty()) {
      showError(comp, "No FASTA for " + NAME,
          NAME + " annotates its reports from the protein database. Please set a FASTA file in the Database tab.");
      return false;
    }

    // The channels are search flags: "Reuse existing precursor.parquet" writes the reports again
    // from precursor.parquet, which keeps the channels of the search that wrote it, and takes none.
    final boolean isPlexSearch = settings.plex() && !skipQuant;
    if (isPlexSearch && settings.plexChannelCount() < 2) {
      showError(comp, "Too few multiplexed DIA channels",
          "\"Multiplexed DIA\" is checked in the FragDIA panel of the Quant tab, but fewer than "
              + "two of Light, Medium and Heavy have labels, and " + NAME + " quantifies two "
              + "channels at least.\nPlease fill in the labels of two or three channels, or "
              + "uncheck \"Multiplexed DIA\".");
      return false;
    }

    final List<ModTag> modTags;
    if (settings.hasModTag()) {
      final String error = modTagError(settings.modTag());
      if (error != null) {
        showError(comp, "Invalid target modification", error
            + "\nPlease correct \"Target modifications\" in the FragDIA panel of the Quant tab.");
        return false;
      }
      modTags = parseModTags(settings.modTag());
    } else {
      modTags = Collections.emptyList();
    }

    // A flag FragDIA renamed, typed under its old name, or removed stops FragDIA at its start,
    // after the whole upstream pipeline has run. A re-report does not use the user's options.
    if (!skipQuant) {
      final String oldFlags = oldFlagRefusal(settings.cmdOpts(), Fragpipe.headless);
      if (oldFlags != null) {
        showError(comp, "Outdated " + NAME + " options", oldFlags);
        return false;
      }
    }

    // FragDIA refuses a run without an experiment in the manifest, MSstats's Condition, before it
    // searches anything; named here with the files as the Workflow tab lists them. A re-report is
    // checked too: its runs are those of the earlier search, which these files stand for. Not
    // under multiplexed DIA, which writes no MSstats input. A DIA-Lib file, which FragDIA never
    // reports, needs none.
    if (settings.writesMsstats()) {
      final List<Path> noExperiment = filesWithoutExperiment(lcmsFileGroups);
      if (!noExperiment.isEmpty()) {
        final String which = noExperiment.size() == 1 ? "this file has" : "these files have";
        showError(comp, "No experiment for MSstats",
            "\"Generate MSstats input\" in the FragDIA panel writes msstats.csv, whose Condition "
                + "is each file's experiment, but " + which + " none:\n"
                + noExperiment.stream().map(Path::toString).collect(Collectors.joining("\n"))
                + "\nPlease set the experiment of every DIA file in the Workflow tab, or uncheck "
                + "\"Generate MSstats input\" in the FragDIA panel of the Quant tab.");
        return false;
      }
    }
    final Path manifest = wd.resolve("fragpipe-files" + manifestExt);

    // Which library this engine is fed, in order: a library named on its own panel; then the
    // predicted library whenever the Predicted Library step runs, whether or not the
    // Transfer Learning step fine-tuned the model, and whichever peptides it predicts
    // (PredLib or Screened PredLib), always in Parquet, as the prediction writes it whenever FragDIA
    // quantifies, and from a prediction server as the folder of its Parquet files, where the
    // Predicted Library panel's "Save library as" puts it; then
    // library.parquet, the empirical spectral library that the Empirical Library step
    // builds, or else what an earlier run left: its library.parquet, unless its library.tsv is newer
    // (CmdFragSpecLib.fragDiaLibrary). With "Reuse existing precursor.parquet" nothing is searched.
    final String predictedSpeclibPath = isTransferLearningPrediction
        ? PredictedLibrary.forFragDia(wd, predictedLibraryPath, isLocalPrediction).library().toString()
        : null;

    final boolean hasCustomLibrary = libraryPath != null && !libraryPath.trim().isEmpty();
    if (hasCustomLibrary && !skipQuant) {
      final Path lib = Paths.get(libraryPath.trim());
      if (!Files.isRegularFile(lib) || !Files.isReadable(lib)) {
        showError(comp, libraryPath + " is not readable",
            "The custom library file does not exist or is not readable: " + libraryPath
                + "\nPlease double check the \"Spectral library (optional)\" box in the FragDIA panel "
                + "of the Quant tab.");
        return false;
      }
    }

    // Under multiplexed DIA, the predicted library holds precursors of several channels, and with
    // "Keep decoys" decoys of several channels too, which FragDIA refuses at its start, after the
    // whole upstream pipeline has run; refused here instead. The EmpLib holds no decoys, and a
    // library named on the panel is FragDIA's to judge.
    if (isPlexSearch && !hasCustomLibrary && predictedSpeclibPath != null && settings.libDecoys()) {
      showError(comp, "Library decoys with multiplexed DIA", plexLibDecoysRefusal(Fragpipe.headless));
      return false;
    }

    // Without a second pass, or under multiplexed DIA, the DIA-Lib files are left out of the search,
    // which the run log says, with no dialog: the run goes on without them. A re-report searches
    // nothing.
    diaLibNote = skipQuant ? "" : diaLibNote(settings, (int) lcmsFileGroups.stream()
        .flatMap(group -> group.lcmsFiles.stream()).filter(CmdFragDia::isDiaLib).count());

    // FragDIA reads the files of the Workflow tab as they are, whether or not MSFragger converted them.
    for (LcmsFileGroup group : lcmsFileGroups) {
      final Path groupWd = group.outputDir(wd);

      // FragDIA runs only on a group with a file it quantifies: DIA-Lib files alone would leave it
      // nothing to report.
      if (group.lcmsFiles.stream().noneMatch(CmdFragDia::isQuantified)) {
        continue;
      }
      final List<InputLcmsFile> inputLcmsFiles = group.lcmsFiles.stream()
          .filter(f -> isSearchInput(f, settings))
          .collect(Collectors.toList());

      final Path outputDir = groupWd.resolve(OUTPUT_DIR);
      final Path empLib = CmdFragSpecLib.fragDiaLibrary(groupWd, isRunExpSpecLib);
      final String chosenLibrary;
      if (hasCustomLibrary) {
        chosenLibrary = Paths.get(libraryPath.trim()).toAbsolutePath().normalize().toString();
      } else if (predictedSpeclibPath != null) {
        chosenLibrary = predictedSpeclibPath;
      } else if (empLib != null) {
        chosenLibrary = empLib.toString();
      } else if (skipQuant) {
        chosenLibrary = null;
      } else {
        // Nothing else writes those files, so naming one here would mean running the whole search
        // first and only then failing on a path that was never going to be there.
        showError(comp, "No spectral library for " + NAME,
            NAME + " has no spectral library to run against: the empirical spectral library, "
                + CmdFragSpecLib.libraryParquet(groupWd) + " or " + CmdFragSpecLib.libraryTsv(groupWd)
                + ", does not exist and nothing in this run writes it."
                + "\nPlease check \"Empirical Library\" in the Library Builder tab to build it, "
                + "check \"Predicted Library\" there, or select a file in the "
                + "\"Spectral library (optional)\" box.");
        return false;
      }
      final boolean isExpSpecLib = CmdFragSpecLib.isEmpLib(chosenLibrary, groupWd);

      final List<String> cmd;
      if (skipQuant) {
        final Path parquet = outputDir.resolve(PRECURSOR_PARQUET);
        if (!Files.isRegularFile(parquet)) {
          showError(comp, "No " + PRECURSOR_PARQUET + " to report from",
              "\"Reuse existing precursor.parquet\" in the FragDIA panel writes the reports again "
                  + "from the " + PRECURSOR_PARQUET + " an earlier " + NAME + " run left, but "
                  + parquet + " does not exist.\nPlease run the search and quantification, or "
                  + "point the run at the folder of the earlier run.");
          return false;
        }
        // FragDIA refuses a parquet written in another report format, at its start, after the
        // whole upstream pipeline has run; refused here instead.
        final String oldParquet = oldParquetRefusal(parquet, Fragpipe.headless);
        if (oldParquet != null) {
          showError(comp, PRECURSOR_PARQUET + " from another " + NAME + " version", oldParquet);
          return false;
        }
        // With a mod tag the sites come from the decisions the search wrote, which FragDIA reads
        // beside the parquet; a search without a mod tag wrote none, and FragDIA would stop.
        final String noTableRefusal = settings.hasModTag()
            ? noSiteLocalizationTableRefusal(outputDir.resolve(SITE_LOCALIZATION_TSV), Fragpipe.headless)
            : null;
        if (noTableRefusal != null) {
          showError(comp, "No " + SITE_LOCALIZATION_TSV + " to report from", noTableRefusal);
          return false;
        }
        cmd = reportFromParquetCommand(binPath, license, nThreads, parquet, fastaFile, settings,
            manifest);
      } else {
        if (!checkCompatibleFormats(comp, inputLcmsFiles, SUPPORTED_FORMATS)) {
          return false;
        }
        final List<Path> inputs = sortBySizeDescending(inputLcmsFiles);
        final String labelError = runLabelError(inputs);
        if (labelError != null) {
          showError(comp, NAME + " run names", labelError);
          return false;
        }
        // FragDIA takes each input's data type from the manifest rows of its run name, the rows of
        // files it is not given included, and refuses a run whose rows differ, at its start, after
        // the whole upstream pipeline has run; refused here instead, with every Workflow file.
        final String typeError = runLabelTypeError(inputs, lcmsFileGroups);
        if (typeError != null) {
          showError(comp, NAME + " run names", typeError);
          return false;
        }
        if (isExpSpecLib && !modTags.isEmpty()) {
          final List<ModTag> unmatched = tagsWithoutSearchedMod(modTags, msfraggerParams);
          if (!unmatched.isEmpty()) {
            final boolean one = unmatched.size() == 1;
            showError(comp, one ? "Target modification matches no modification"
                    : "Target modifications match no modification",
                "No modification searched in the MSFragger tab matches the target modification"
                    + (one ? " " : "s ")
                    + unmatched.stream().map(t -> t.residues() + ":" + t.mass()).collect(Collectors.joining(", "))
                    + ": a variable or fixed modification, or a mass offset, on one of " + (one ? "its" : "their")
                    + " residues within " + MOD_TAG_TOLERANCE + " Da.\n" + NAME + " would stop on "
                    + (one ? "it" : "them") + " after the search. Please correct \"Target modifications\" in "
                    + "the FragDIA panel of the Quant tab.");
            return false;
          }
        }

        // The Bruker timsdata library ships with MSFragger, in its `ext/bruker` folder — the same
        // source the Rust diaTracer uses. FragDIA loads it by file path, so it needs the file for
        // the running platform, not the directory. Resolve it up front rather than letting the
        // search die mid-run on a dlopen error.
        final boolean hasDiaPasef = inputLcmsFiles.stream()
            .anyMatch(f -> f.getPath().getFileName().toString().toLowerCase().endsWith(".d"));
        final Path brukerTimsdataLib =
            hasDiaPasef ? CmdMsfragger.findBrukerTimsdataLib(extLibsBruker) : null;
        if (hasDiaPasef && brukerTimsdataLib == null) {
          showError(comp, "FragDIA cannot read Bruker .d",
              "FragDIA requires the Bruker timsdata library (timsdata.dll / libtimsdata.so) to read "
                  + "diaPASEF .d data, but it was not found in "
                  + (extLibsBruker == null ? "MSFragger's ext/bruker folder" : extLibsBruker.toString())
                  + ".\n" + ToolsFolder.reinstallAdvice());
          return false;
        }

        // A Thermo .raw is read through MSFragger's Thermo reader, BatmassIoThermoServer, which
        // FragDIA finds in the folder --lib-path names; FragDIA bundles no Thermo library.
        // searchExtLibsThermo found that folder only if it holds this platform's reader, so a
        // missing one stops here rather than at FragDIA's start.
        final boolean hasRaw = inputLcmsFiles.stream()
            .anyMatch(f -> f.getPath().getFileName().toString().toLowerCase(Locale.ROOT).endsWith(".raw"));
        if (hasRaw && extLibsThermo == null) {
          showError(comp, "FragDIA cannot read Thermo .raw",
              "FragDIA reads Thermo .raw files through MSFragger's Thermo reader "
                  + "(BatmassIoThermoServer), but it was not found in MSFragger's ext/thermo folder."
                  + "\nIt comes with MSFragger 4.5 or newer, for Windows and Linux. "
                  + ToolsFolder.reinstallAdvice());
          return false;
        }
        final Path thermoReaderDir = hasRaw ? extLibsThermo : null;

        cmd = searchCommand(binPath, license, nThreads, chosenLibrary, outputDir, fastaFile, settings,
            brukerTimsdataLib, thermoReaderDir, decoyTag, manifest, inputs);
      }

      try {
        if (Files.exists(groupWd)) { // Dry runs do not create directories.
          Files.createDirectories(outputDir);
        }
      } catch (IOException ex) {
        throw new UncheckedIOException(ex);
      }

      // Reports an earlier run left that this one does not overwrite: DIA-NN's and FragReporter's,
      // whose report.tsv the DIA reporters would otherwise still find, DIA-NN's MSstats input,
      // which FragDIA writes again only under "Generate MSstats input", and the site files, which it
      // writes again only with a mod tag. Listed now, deleted as the node's first step, so that a
      // dry run, or a run that stops earlier, leaves them in place. Non-fatal, as a file open
      // elsewhere cannot be deleted on Windows. The site localization decisions, which a re-report
      // reads, are never among them.
      final List<Path> stale = staleFilesBeforeFragDia(outputDir, chosenLibrary);
      if (!stale.isEmpty()) {
        for (ProcessBuilder pb : ToolingUtils.pbsDeleteFiles(jarFragpipe, true, stale)) {
          pbis.add(new PbiBuilder().setPb(pb).setName(getCmdName() + " delete earlier reports")
              .setIgnoreNonZeroExit(true).create());
        }
      }

      final ProcessBuilder pb = new ProcessBuilder(cmd);
      pb.directory(groupWd.toFile());
      pbis.add(new PbiBuilder().setPb(pb)
          .setName(getCmdName() + (skipQuant ? " report from " + PRECURSOR_PARQUET : " run FragDIA")).create());
    }

    if (!isDryRun) {
      try {
        generateLFQExperimentAnnotation(wd, 1);
      } catch (Exception ex) {
        showErrorDialogWithStacktrace(ex, comp);
        return false;
      }
    }

    isConfigured = true;
    return true;
  }

  /**
   * A search: the global flags, then the {@code two-pass} mode under two-pass library refinement,
   * at FragDIA's own library q-value, then the user's options, then the spectra. No digestion
   * flag: FragDIA reads the rule from the library.
   *
   * @param license FragPipe's license file, named first with {@code --license}, or null for none
   * @param brukerTimsdataLib Bruker's timsdata library for a diaPASEF {@code .d}, or null
   * @param thermoReaderDir MSFragger's {@code ext/thermo} folder, whose Thermo reader FragDIA reads a
   *     {@code .raw} through, or null without a {@code .raw} input
   * @param decoyTag FragPipe's decoy tag, which spells the library's decoy accessions under
   *     {@link Settings#libDecoys()}; null or empty leaves FragDIA's built-in {@code rev_} and
   *     {@code xxx_}
   * @param manifest FragPipe's manifest in the work directory, always named
   *     ({@link #manifestArgs})
   * @param inputs the spectra, the DIA-Lib files among them under
   *     {@link Settings#searchesDiaLib()}
   */
  static List<String> searchCommand(String bin, Path license, int threads, String library,
      Path outDir, String fasta, Settings s, Path brukerTimsdataLib, Path thermoReaderDir,
      String decoyTag, Path manifest, List<Path> inputs) {
    final List<String> cmd = new ArrayList<>();
    cmd.add(bin);
    cmd.addAll(licenseArgs(license));
    cmd.add("--num-threads");
    cmd.add(String.valueOf(threads));
    cmd.add("--spectral-library");
    cmd.add(library);
    cmd.add("--output-dir");
    cmd.add(outDir.toAbsolutePath().normalize().toString());
    cmd.add("--protein-database");
    cmd.add(CmdFragSpecLib.fastaArg(fasta));
    cmd.add("--ms1-tol");
    cmd.add(String.valueOf(s.precursorTol()));
    cmd.add("--ms2-tol");
    cmd.add(String.valueOf(s.fragmentTol()));
    if (s.autoTol()) {
      cmd.add("--auto-tol");
    }
    // One --lib-path per vendor: FragDIA tells them apart by name, a shared library being Bruker's
    // and a folder Thermo's.
    if (brukerTimsdataLib != null) {
      cmd.add("--lib-path");
      cmd.add(brukerTimsdataLib.toAbsolutePath().normalize().toString());
    }
    if (thermoReaderDir != null) {
      cmd.add("--lib-path");
      cmd.add(thermoReaderDir.toAbsolutePath().normalize().toString());
    }
    // The prefix REPLACES FragDIA's built-in rev_ and xxx_, which is what keeps entrapment
    // xxx_ENTRAP accessions targets when FragPipe's decoys are rev_.
    if (s.libDecoys()) {
      cmd.add("--lib-decoys");
      if (decoyTag != null && !decoyTag.isEmpty()) {
        cmd.add("--decoy-prefix");
        cmd.add(decoyTag);
      }
    }
    cmd.addAll(proteinInferenceArgs(s));
    // Normalization is an off-only switch: on leaves FragDIA's default level, which a level typed
    // in the user's options can still change.
    if (!s.normalization()) {
      cmd.add("--normalization");
      cmd.add("0");
    }
    cmd.addAll(plexArgs(s));
    cmd.addAll(thresholdArgs(s));
    cmd.addAll(intensityArgs(s));
    cmd.addAll(maxlfqArgs(s));
    cmd.addAll(reportDecoysArgs(s));
    cmd.addAll(manifestArgs(manifest));
    cmd.addAll(msstatsArgs(s));
    if (s.hasModTag()) {
      cmd.addAll(siteArgs(s));
    }
    cmd.addAll(cleavageBlockArgs(s));
    if (s.twoPass()) {
      cmd.add("two-pass");
    }
    final String extraOpts = s.cmdOpts();
    if (extraOpts != null && !extraOpts.isEmpty()) {
      // Split into separate argv entries: passing the whole string as one argument only
      // happens to work on Windows, where the child re-splits it.
      cmd.addAll(StringUtils.splitCommandLine(extraOpts));
    }
    // Positional inputs come last, largest first so the longest run starts earliest.
    for (Path p : inputs) {
      cmd.add(p.toAbsolutePath().normalize().toString());
    }
    return cmd;
  }

  /**
   * {@code report-from-parquet}: the combined and site reports written again from an earlier run's
   * precursor table, with the settings of the panel's Quantification group, but cross-run
   * normalization, and of its FDR filters, PTM site reporting and Reports groups: intensity mode,
   * MaxLFQ, the thresholds, the site settings, decoy reporting and the MSstats input. Everything
   * else, from the digestion rule the search read from its library to protein inference, stays what
   * the search used, which the parquet records; FragDIA
   * takes no digestion flag and never opens the library here, and it refuses an inference flag
   * that differs from the parquet. The quantities stay normalized as the search left them, so
   * {@code --normalization}, which FragDIA refuses here, is never stated; nor is any multiplexed DIA
   * flag ({@link #plexArgs}), which FragDIA refuses here too, as the parquet keeps the channels of
   * the search that wrote it, nor {@code --cleavage-block} ({@link #cleavageBlockArgs}), refused as
   * well: the sites are the ones the search placed. The site flags and {@code --msstats} are always
   * stated, {@code --mod-tag none} and {@code --msstats 0} included, so that what the panel shows is
   * what is written, never the footer's. With a tag, FragDIA reads the
   * {@value #SITE_LOCALIZATION_TSV} the search wrote beside the parquet. {@code --include-decoys} is
   * always stated too: with {@code 0} the decoys the search wrote are left out, and with {@code 1}
   * FragDIA stops on a parquet whose search wrote none. The reports cover the runs the search
   * reported, which the parquet holds, so the DIA-Lib files, which it searched in Pass 1 only, play
   * no part here.
   *
   * @param license FragPipe's license file, named first with {@code --license}, or null for none
   * @param manifest FragPipe's manifest in the work directory, named with {@code --manifest} under
   *     {@link Settings#writesMsstats()} only ({@link #msstatsArgs})
   */
  static List<String> reportFromParquetCommand(String bin, Path license, int threads, Path parquet,
      String fasta, Settings s, Path manifest) {
    final List<String> cmd = new ArrayList<>();
    cmd.add(bin);
    cmd.addAll(licenseArgs(license));
    cmd.add("--num-threads");
    cmd.add(String.valueOf(threads));
    cmd.add("--protein-database");
    cmd.add(CmdFragSpecLib.fastaArg(fasta));
    cmd.addAll(thresholdArgs(s));
    cmd.addAll(intensityArgs(s));
    cmd.addAll(maxlfqArgs(s));
    cmd.addAll(reportDecoysArgs(s));
    if (s.writesMsstats()) {
      cmd.addAll(manifestArgs(manifest));
    }
    cmd.addAll(msstatsArgs(s));
    if (s.hasModTag()) {
      cmd.addAll(siteArgs(s));
    } else {
      cmd.add("--mod-tag");
      cmd.add("none");
    }
    cmd.add("report-from-parquet");
    cmd.add(parquet.toAbsolutePath().normalize().toString());
    return cmd;
  }

  /**
   * The flags of multiplexed DIA, none without it: each channel with labels, under FragDIA's fixed
   * channel names; how the channels are normalized, stated only with cross-run normalization on,
   * as with {@code --normalization 0} the quantities are reported raw; and the channel q-value
   * threshold, which FragDIA refuses when the run-specific precursor threshold is 1, i.e. no filter.
   */
  static List<String> plexArgs(Settings s) {
    final List<String> args = new ArrayList<>();
    if (!s.plex()) {
      return args;
    }
    for (String[] channel : new String[][] {{"--light", s.light()}, {"--medium", s.medium()},
        {"--heavy", s.heavy()}}) {
      if (channel[1] != null && !channel[1].isEmpty()) {
        args.add(channel[0]);
        args.add(channel[1]);
      }
    }
    if (s.normalization()) {
      args.add("--channel-normalization");
      args.add(s.channelNormalization());
    }
    if (s.runPrecursorQ() < 1) {
      args.add("--channel-q");
      args.add(String.valueOf(s.channelQ()));
    }
    return args;
  }

  /** The six report thresholds, always stated. */
  static List<String> thresholdArgs(Settings s) {
    return List.of(
        "--run-precursor-q", String.valueOf(s.runPrecursorQ()),
        "--global-precursor-q", String.valueOf(s.globalPrecursorQ()),
        "--run-peptide-q", String.valueOf(s.runPeptideQ()),
        "--global-peptide-q", String.valueOf(s.globalPeptideQ()),
        "--run-protein-q", String.valueOf(s.runProteinQ()),
        "--global-protein-q", String.valueOf(s.globalProteinQ()));
  }

  /**
   * Which quantity the combined files hold, always stated, so that neither FragDIA's
   * {@code FD_INTENSITY_MODE} variable nor, in {@code report-from-parquet}, the parquet footer's
   * intensity mode decides in the panel's place.
   */
  static List<String> intensityArgs(Settings s) {
    return List.of("--intensity-mode", s.intensityMode());
  }

  /**
   * Whether MaxLFQ runs, always stated, so that neither FragDIA's {@code FD_MAXLFQ} variable nor,
   * in {@code report-from-parquet}, the parquet footer decides in the panel's place.
   */
  static List<String> maxlfqArgs(Settings s) {
    return List.of("--maxlfq", s.maxlfq() ? "1" : "0");
  }

  /**
   * Protein inference, which a search always runs: {@code --protein-inference 1}, stated so that
   * FragDIA's {@code FD_PROTEIN_INFERENCE} variable never decides. Nothing when the user's options
   * state the flag themselves ({@link Settings#optsStateProteinInference}), which they do to turn
   * inference off and keep the library's protein groups, as with an empirical library whose
   * proteins were already inferred; FragDIA refuses the flag twice. {@code report-from-parquet}
   * states none: it keeps the inference of the search that wrote the parquet.
   */
  static List<String> proteinInferenceArgs(Settings s) {
    return s.optsStateProteinInference() ? List.of() : List.of(PROTEIN_INFERENCE, "1");
  }

  /**
   * Whether the decoy matches are written into the reports, always stated, so that in
   * {@code report-from-parquet} the parquet footer never decides in the panel's place.
   */
  static List<String> reportDecoysArgs(Settings s) {
    return List.of("--include-decoys", s.reportDecoys() ? "1" : "0");
  }

  /**
   * FragPipe's manifest, {@code --manifest}, which every search names, a multiplexed DIA one
   * included: FragDIA reads each input's data type from it, searching a DIA-Lib file in Pass 1 only
   * and reporting the DIA and DIA-Quant files, and under {@code --msstats 1} each run's experiment
   * and bioreplicate too. It ignores the rows of files it is not given, such as DDA and GPF-DIA
   * files. {@code report-from-parquet} names it only under {@code --msstats 1}
   * ({@link #msstatsArgs}).
   */
  static List<String> manifestArgs(Path manifest) {
    return List.of("--manifest", manifest.toAbsolutePath().normalize().toString());
  }

  /**
   * Whether FragDIA writes the MSstats input, always stated: {@code --msstats 1} under "Generate
   * MSstats input", from the manifest {@link #manifestArgs} names, and {@code 0} otherwise. In
   * {@code report-from-parquet}, {@code 0} keeps the MSstats input the parquet footer recorded
   * from being written in the panel's place, and {@code 1} comes with the manifest, without which
   * FragDIA refuses it. With "Multiplexed DIA" checked, "Generate MSstats input" is treated as
   * cleared, checked or not ({@link Settings#writesMsstats}): a multiplexed DIA search and a
   * re-report alike state {@code 0}, which FragDIA takes on channels and on a multiplexed
   * precursor.parquet, where it refuses {@code 1}.
   */
  static List<String> msstatsArgs(Settings s) {
    return List.of("--msstats", s.writesMsstats() ? "1" : "0");
  }

  /**
   * The tag list and its site probability. The tag alone has FragDIA localize the sites itself,
   * from the DIA data, with any library and under multiplexed DIA too.
   */
  private static List<String> siteArgs(Settings s) {
    return List.of("--mod-tag", s.modTag(), "--min-site-prob", String.valueOf(s.minSiteProb()));
  }

  /**
   * {@code --cleavage-block}, stated on every search, with or without a mod tag: FragDIA rules with
   * it on the sites of the mod tags, and under two-pass library refinement on the site evidence for
   * the forms of the second pass's library. {@code report-from-parquet} refuses it, as the sites
   * there are the ones the search placed.
   */
  static List<String> cleavageBlockArgs(Settings s) {
    return List.of("--cleavage-block", s.cleavageBlock());
  }

  /**
   * Why a re-report with a mod tag is refused, or null when it is not: FragDIA places its sites
   * from the {@value #SITE_LOCALIZATION_TSV} the search wrote, and {@code table} is not there, as
   * when that search had no mod tag, or ran before FragDIA localized every tag itself. A headless
   * run, which shows no panel, is told the workflow keys.
   *
   * @param table {@value #SITE_LOCALIZATION_TSV} in the output folder of the earlier run
   */
  static String noSiteLocalizationTableRefusal(Path table, boolean headless) {
    if (Files.isRegularFile(table)) {
      return null;
    }
    return "\"Reuse existing precursor.parquet\" in the FragDIA panel writes the site reports of the "
        + "target modifications from the site localization the earlier " + NAME + " search wrote, but "
        + table + " does not exist: that search had no target modifications, or ran before " + NAME
        + " localized the sites of every target modification itself.\nPlease uncheck \"Reuse "
        + "existing precursor.parquet\" to search again, or clear \"Target modifications\", in the "
        + "FragDIA panel of the Quant tab."
        + (headless ? "\nIn a headless run, set it in the workflow file instead: "
        + "fragdia.skip-quant=false; or an empty fragdia.mod-tag" : "");
  }

  /**
   * Why a re-report of {@code parquet} is refused, or null when it is not: its footer records no
   * {@value #REPORT_FORMAT_KEY}, or one other than {@value #REPORT_FORMAT}, as when an older FragDIA
   * wrote it, and FragDIA's {@code report-from-parquet} reads its own format only. A file whose
   * footer cannot be read is left to FragDIA, which says why. A headless run, which shows no panel,
   * is told the workflow key.
   *
   * @param parquet {@value #PRECURSOR_PARQUET} in the output folder of the earlier run
   */
  static String oldParquetRefusal(Path parquet, boolean headless) {
    final Map<String, String> footer;
    try {
      footer = LibraryMeta.footer(parquet);
    } catch (IOException | RuntimeException ex) {
      log.debug("Could not read the footer of {}", parquet, ex);
      return null;
    }
    final String format = footer.get(REPORT_FORMAT_KEY);
    if (REPORT_FORMAT.equals(format)) {
      return null;
    }
    return "\"Reuse existing precursor.parquet\" in the FragDIA panel writes the reports again from "
        + parquet + ", but another version of " + NAME + " wrote it: "
        + (format == null ? "its footer records no " + REPORT_FORMAT_KEY
            : "its " + REPORT_FORMAT_KEY + " is " + format)
        + ", and the " + NAME + " bundled with " + PROGRAM_TITLE + " reads format " + REPORT_FORMAT
        + " only.\nPlease uncheck \"Reuse existing precursor.parquet\" in the FragDIA panel of the "
        + "Quant tab to search again."
        + (headless ? "\nIn a headless run, set it in the workflow file instead: "
        + "fragdia.skip-quant=false" : "");
  }

  /**
   * Why the user's options are refused, or null when they are not: they name, as {@code --fasta x}
   * or {@code --fasta=x}, a flag FragDIA renamed under its old name ({@link #RENAMED_FLAGS}) or a
   * flag it removed ({@link #REMOVED_FLAGS}), which FragDIA refuses. FragPipe sets each renamed
   * flag itself and a removed one is not needed, so the user is told to remove it, not to rename
   * it. A headless run, which shows no panel, is told the workflow key.
   */
  static String oldFlagRefusal(String cmdOpts, boolean headless) {
    if (cmdOpts == null || cmdOpts.isEmpty()) {
      return null;
    }
    final List<String> tokens = StringUtils.splitCommandLine(cmdOpts);
    final Predicate<String> given = name -> tokens.stream()
        .anyMatch(t -> t.equals(name) || t.startsWith(name + "="));
    final List<String> found = new ArrayList<>();
    RENAMED_FLAGS.stream().filter(f -> given.test(f.oldName()))
        .forEach(f -> found.add(f.oldName() + ": renamed in " + f.version() + " to " + f.newName()
            + ", which " + PROGRAM_TITLE + " sets " + f.setBy()));
    REMOVED_FLAGS.stream().filter(f -> given.test(f.name()))
        .forEach(f -> found.add(f.name() + ": removed in " + f.version() + ", " + f.why()));
    if (found.isEmpty()) {
      return null;
    }
    final boolean one = found.size() == 1;
    return "\"Additional command-line options\" in the FragDIA panel of the Quant tab "
        + (one ? "names a flag " : "names flags ") + NAME + " no longer takes:\n"
        + String.join("\n", found) + "\nPlease remove " + (one ? "it" : "them")
        + " from \"Additional command-line options\"."
        + (headless ? "\nIn a headless run, edit fragdia.cmd-opts in the workflow file instead." : "");
  }

  /**
   * Why a multiplexed DIA search of the predicted library is refused with "Use library decoys": the
   * library holds precursors of several channels, which FragDIA merges into one entry a peptide
   * form, and with "Keep decoys" decoys predicted for every channel, and FragDIA refuses such a
   * library when its own decoy rows are labelled as another channel than the one it searches the
   * library from. Unchecking "Use library decoys" alone would leave the decoys in the library, which
   * FragDIA would then search as targets, so the user is told to uncheck "Keep decoys", which
   * unchecks "Use library decoys" too. A headless run, which shows no panel, is told the workflow
   * keys.
   */
  static String plexLibDecoysRefusal(boolean headless) {
    return "\"Use library decoys\" is checked in the FragDIA panel of the Quant tab, with "
        + "\"Multiplexed DIA\" and the predicted library, which holds precursors of several "
        + "channels, and with \"Keep decoys\" decoys of several channels too. " + NAME
        + " refuses such a library when its own decoys are labelled as another channel than the "
        + "one it searches the library from.\nPlease uncheck \"Keep decoys\" under Predicted "
        + "Library in the " + TabLibraryBuilder.TAB_NAME + " tab, which unchecks \"Use library "
        + "decoys\" too, and " + NAME + " makes its own decoys."
        + (headless ? "\nIn a headless run, set them in the workflow file instead: "
        + "pred-spec-lib.keep-decoys=false and fragdia.lib-decoys=false" : "");
  }

  /**
   * Why FragDIA would refuse this mod tag list, or null if it would not: a comma-separated list of
   * {@code <residues>:<mass>}, residues in upper case, no item empty, and no item given twice, as
   * the two would write the same rows into the site files under one {@code Modification}, the
   * item as written.
   */
  static String modTagError(String modTag) {
    final Set<String> seen = new HashSet<>();
    for (String item : modTag.split(",", -1)) {
      final String t = item.trim();
      if (t.isEmpty()) {
        return "The target modifications \"" + modTag + "\" have an empty item. Separate the "
            + "modifications with a comma, as in STY:79.96633,K:114.04293.";
      }
      final Matcher m = MOD_TAG.matcher(t);
      if (!m.matches()) {
        return "The target modification \"" + t + "\" is not <residues>:<mass>, as in STY:79.96633. "
            + "UniMod accessions are not accepted.";
      }
      if (!m.group(1).equals(m.group(1).toUpperCase(Locale.ROOT))) {
        return "The target modification \"" + t + "\" names its residues in lower case. Residues are "
            + "upper case, and a target modification is never on a terminus.";
      }
      if (!Double.isFinite(Double.parseDouble(m.group(2)))) {
        return "The target modification \"" + t + "\" has no finite mass.";
      }
      if (!seen.add(t)) {
        return "The target modification \"" + t + "\" is listed twice.";
      }
    }
    return null;
  }

  /** The tags of a list {@link #modTagError} accepts. */
  static List<ModTag> parseModTags(String modTag) {
    final List<ModTag> tags = new ArrayList<>();
    for (String item : modTag.split(",")) {
      final Matcher m = MOD_TAG.matcher(item.trim());
      if (m.matches()) {
        tags.add(new ModTag(m.group(1), Double.parseDouble(m.group(2))));
      }
    }
    return tags;
  }

  /**
   * The tags no modification searched in the MSFragger tab could have put into the empirical
   * spectral library FragSpecLib builds: none of the enabled variable and fixed
   * modifications, mass offsets and detailed mass offsets is within {@link #MOD_TAG_TOLERANCE} of
   * the tag's mass on one of its residues. On a residue with a fixed modification, MSFragger
   * reports a variable modification or a mass offset as one summed mass, and the EmpLib annotates
   * that sum, so the sums count too. Lenient where the parameters do not say a residue (a mass
   * offset allowed on {@code all}, a site list with no residue letter is not), since FragDIA's own
   * check after the search is the authority and this one only spares a run that is bound to stop.
   */
  static List<ModTag> tagsWithoutSearchedMod(List<ModTag> tags, MsfraggerParams params) {
    // Residues a searched mass can sit on, by mass; null residues means any.
    final Map<Double, List<String>> searched = new LinkedHashMap<>();
    final java.util.function.BiConsumer<Double, String> add =
        (mass, residues) -> searched.computeIfAbsent(mass, k -> new ArrayList<>()).add(residues);
    // The fixed mass on each residue that has one: add_C_cysteine and the like. The terminal ones
    // are never a tag's target.
    final Map<Character, Double> fixed = new LinkedHashMap<>();
    for (String name : MsfraggerParams.ADDON_NAMES) {
      if (name.length() > 2 && name.charAt(1) == '_' && Character.isUpperCase(name.charAt(0))) {
        final var prop = params.getProps().getProp(MsfraggerParams.PROP_add + "_" + name);
        if (prop != null && prop.isEnabled) {
          try {
            final double mass = Double.parseDouble(prop.value.trim());
            if (mass != 0) {
              fixed.put(name.charAt(0), mass);
              add.accept(mass, name.substring(0, 1));
            }
          } catch (NumberFormatException ignored) {
            // Not a number: MSFragger would refuse it too.
          }
        }
      }
    }
    // A variable mass, and its sum with the fixed mass of each of its residues that has one.
    final java.util.function.BiConsumer<Double, String> addVariable = (mass, residues) -> {
      add.accept(mass, residues);
      fixed.forEach((residue, fixedMass) -> {
        if (residues == null || residues.indexOf(residue) >= 0) {
          add.accept(mass + fixedMass, String.valueOf(residue));
        }
      });
    };
    for (Mod mod : params.getVariableMods()) {
      if (mod.isEnabled && mod.massDelta != 0) {
        addVariable.accept((double) mod.massDelta, upperLetters(mod.sites));
      }
    }
    // The mass offsets are written as mass_offsets_detailed alone (MSFragger 4.5-rc22 and later).
    if (!params.getMassOffsetsDetailed().trim().isEmpty()) {
      try {
        for (MassOffsetUtils.MassOffset offset : params.getDetailedMassOffsets()) {
          if (offset.mass != 0) {
            final String r = offset.allowedResidues == null ? "" : offset.allowedResidues.trim();
            addVariable.accept((double) offset.mass, r.isEmpty() || r.equalsIgnoreCase("all") ? null : upperLetters(r));
          }
        }
      } catch (RuntimeException ex) {
        // An offset table this cannot read says nothing either way.
        return Collections.emptyList();
      }
    }

    final List<ModTag> unmatched = new ArrayList<>();
    for (ModTag tag : tags) {
      final boolean matched = searched.entrySet().stream()
          .filter(e -> Math.abs(e.getKey() - tag.mass()) <= MOD_TAG_TOLERANCE + 1e-6)
          .flatMap(e -> e.getValue().stream())
          .anyMatch(residues -> residues == null || residues.contains("*")
              || tag.residues().chars().anyMatch(c -> residues.indexOf(c) >= 0));
      if (!matched) {
        unmatched.add(tag);
      }
    }
    return unmatched;
  }

  /** The upper-case residue letters of an MSFragger site list, and {@code *} for any residue. */
  private static String upperLetters(String sites) {
    return sites.chars().filter(c -> (c >= 'A' && c <= 'Z') || c == '*')
        .collect(StringBuilder::new, StringBuilder::appendCodePoint, StringBuilder::append).toString();
  }

  /**
   * The name FragDIA gives an input's run in its reports: the file stem without the
   * {@code _uncalibrated} or {@code _calibrated} suffix of FragPipe's converted mzML, which FragDIA
   * strips ({@code fd_core::output::run_label}) though FragPipe never gives it such a file.
   */
  static String runLabel(Path input) {
    final String name = input.getFileName().toString();
    final int dot = name.lastIndexOf('.');
    String stem = dot > 0 ? name.substring(0, dot) : name;
    for (String suffix : new String[]{"_uncalibrated", "_calibrated"}) {
      if (stem.endsWith(suffix)) {
        stem = stem.substring(0, stem.length() - suffix.length());
        break;
      }
    }
    return stem;
  }

  /**
   * Why FragDIA would refuse these inputs' run names, or null: two inputs it would give the same
   * name, whose outputs would overwrite each other, or a name its combined files reserve.
   */
  static String runLabelError(List<Path> inputs) {
    final Map<String, Path> seen = new LinkedHashMap<>();
    final List<String> problems = new ArrayList<>();
    for (Path input : inputs) {
      final String label = runLabel(input);
      if (RESERVED_RUN_LABELS.contains(label)) {
        problems.add(input + " would be run \"" + label + "\", a name " + NAME
            + "'s combined files reserve for their own columns.");
      }
      final Path first = seen.putIfAbsent(label, input);
      if (first != null) {
        problems.add(first + " and " + input + " would both be run \"" + label + "\".");
      }
    }
    if (problems.isEmpty()) {
      return null;
    }
    return NAME + " names each run after its file without the extension and without an "
        + "_uncalibrated or _calibrated suffix. Please rename the files:\n" + String.join("\n", problems);
  }

  /**
   * Why FragDIA would refuse these inputs' data types, or null. It takes an input's data type from
   * the rows of FragPipe's manifest whose file has the input's run name ({@link #runLabel}),
   * whatever their data types, and refuses an input whose rows give different data types, their
   * case ignored. The manifest lists every file of the Workflow tab, so a file FragDIA is not
   * given, such as a DDA or GPF-DIA file, or a DIA-Lib file without two-pass, refuses an input of
   * its run name and another data type. Files whose run name no input has are never looked at, and
   * the same file listed twice with one data type is one run.
   *
   * @param inputs the spectra FragDIA is given
   * @param workflow every file of the Workflow tab, of every group and data type, as the manifest
   *     lists them
   */
  static String runLabelTypeError(List<Path> inputs, Collection<LcmsFileGroup> workflow) {
    final Map<String, List<InputLcmsFile>> byLabel = new LinkedHashMap<>();
    for (LcmsFileGroup group : workflow) {
      for (InputLcmsFile f : group.lcmsFiles) {
        byLabel.computeIfAbsent(runLabel(f.getPath()), k -> new ArrayList<>()).add(f);
      }
    }
    final Set<String> settled = new HashSet<>();
    final List<String> problems = new ArrayList<>();
    for (Path input : inputs) {
      final String label = runLabel(input);
      final List<InputLcmsFile> files = byLabel.getOrDefault(label, List.of());
      if (!settled.add(label) || files.isEmpty()) {
        continue;
      }
      final String first = manifestDataType(files.get(0));
      if (files.stream().allMatch(f -> manifestDataType(f).equalsIgnoreCase(first))) {
        continue;
      }
      final List<String> named = files.stream()
          .map(f -> f.getPath() + " (" + (manifestDataType(f).isEmpty() ? "no data type"
              : manifestDataType(f)) + ")")
          .collect(Collectors.toList());
      problems.add(String.join(", ", named.subList(0, named.size() - 1)) + " and "
          + named.get(named.size() - 1) + " would " + (named.size() == 2 ? "both" : "all")
          + " be run \"" + label + "\".");
    }
    if (problems.isEmpty()) {
      return null;
    }
    return NAME + " names each run after its file without the extension and without an "
        + "_uncalibrated or _calibrated suffix, and takes the run's data type from every file of "
        + "that name in the Workflow tab, files it is not given, such as DDA files, included. It "
        + "refuses a run whose files have different data types. Please rename one of the files"
        + (problems.size() == 1 ? ":\n" : " in each line:\n") + String.join("\n", problems);
  }

  /** A file's data type as FragPipe's manifest gives it to FragDIA: trimmed, and empty for none. */
  private static String manifestDataType(InputLcmsFile f) {
    return f.getDataType() == null ? "" : f.getDataType().trim();
  }

  /** Whether FragDIA quantifies a file: every data type but DDA, DDA+, GPF-DIA and DIA-Lib. */
  private static boolean isQuantified(InputLcmsFile f) {
    return !f.getDataType().contentEquals("DDA")
        && !f.getDataType().contentEquals("DDA+")
        && !f.getDataType().contentEquals("GPF-DIA")
        && !isDiaLib(f);
  }

  /** Whether a file is typed DIA-Lib: DIA runs for the spectral library only, never quantified. */
  private static boolean isDiaLib(InputLcmsFile f) {
    return f.getDataType().contentEquals("DIA-Lib");
  }

  /**
   * Whether a search with these settings is given a file: every file FragDIA quantifies
   * ({@link #isQuantified}), and the DIA-Lib files under {@link Settings#searchesDiaLib}, which it
   * searches in Pass 1 only. The run names of all of them must be distinct ({@link #runLabelError}).
   */
  static boolean isSearchInput(InputLcmsFile f, Settings s) {
    return isQuantified(f) || (isDiaLib(f) && s.searchesDiaLib());
  }

  /**
   * The files FragDIA quantifies that have no experiment, which the MSstats input needs as each
   * run's Condition: FragDIA refuses a run whose manifest row has none. Files of other data types,
   * which FragDIA never sees or, typed DIA-Lib, never reports, may have none.
   */
  static List<Path> filesWithoutExperiment(Collection<LcmsFileGroup> lcmsFileGroups) {
    return lcmsFileGroups.stream()
        .flatMap(group -> group.lcmsFiles.stream())
        .filter(f -> isQuantified(f) && StringUtils.isNullOrWhitespace(f.getExperiment()))
        .map(InputLcmsFile::getPath)
        .collect(Collectors.toList());
  }

  /**
   * Files in the output folder that a FragDIA run does not write and that would mislead whoever
   * reads the folder after it: DIA-NN's reports and libraries ({@code report*.tsv},
   * {@code report*.parquet}, {@code report*.speclib}), FragReporter's {@code abundance_*.tsv},
   * FragDIA's own {@code mbr_library.tsv} of older versions, the MSstats input
   * ({@value #MSSTATS_CSV}, {@value #MSSTATS_PTM_CSV}), DIA-NN's or that of a FragDIA run asked for
   * it, which FragDIA writes again only under "Generate MSstats input", never for multiplexed DIA,
   * and the site files ({@value #COMBINED_SITE_TSV}, {@value #COMBINED_MULTI_SITE_TSV}), matched by
   * their exact names, which a run writes only when it is given a mod tag. The library
   * being searched is never listed, should it have been put in this folder, nor is
   * {@value #SITE_LOCALIZATION_TSV}, which {@code report-from-parquet} reads with a mod tag, and
   * which a search that writes none removes itself. Only files directly in the folder are listed.
   */
  static List<Path> staleFilesBeforeFragDia(Path outDir, String libraryInUse) {
    return listFiles(outDir, libraryInUse, name ->
        (name.startsWith("report") && (name.endsWith(".tsv") || name.endsWith(".parquet") || name.endsWith(".speclib")))
            || (name.startsWith("abundance_") && name.endsWith(".tsv"))
            || name.equals("mbr_library.tsv")
            || MSSTATS_FILES.contains(name)
            || SITE_FILES.contains(name));
  }

  /**
   * FragDIA's reports, which a DIA-NN run does not overwrite: the precursor table, the combined
   * reports, the site files ({@value #COMBINED_SITE_TSV}, {@value #COMBINED_MULTI_SITE_TSV}), the
   * site localization decisions ({@value #SITE_LOCALIZATION_TSV}), the two-pass
   * library ({@code pass_2_library.tsv}) and the MSstats input ({@value #MSSTATS_CSV},
   * {@value #MSSTATS_PTM_CSV}), which DIA-NN's own conversion writes later in the run when its box
   * asks for it. The library DIA-NN is given is never listed.
   */
  public static List<Path> staleFilesBeforeDiann(Path outDir, String libraryInUse) {
    return listFiles(outDir, libraryInUse, name ->
        name.equals(PRECURSOR_PARQUET)
            || COMBINED_FILES.contains(name)
            || SITE_FILES.contains(name)
            || name.equals(SITE_LOCALIZATION_TSV)
            || name.equals("pass_2_library.tsv")
            || MSSTATS_FILES.contains(name));
  }

  private static List<Path> listFiles(Path dir, String exclude, Predicate<String> nameFilter) {
    if (!Files.isDirectory(dir)) {
      return Collections.emptyList();
    }
    final Path excluded = exclude == null || exclude.isEmpty() ? null : Paths.get(exclude).toAbsolutePath().normalize();
    try (Stream<Path> files = Files.list(dir)) {
      return files
          .filter(f -> Files.isRegularFile(f) && nameFilter.test(f.getFileName().toString()))
          .filter(f -> excluded == null || !f.toAbsolutePath().normalize().equals(excluded))
          .sorted()
          .collect(Collectors.toList());
    } catch (IOException e) {
      log.warn("Could not list the files of an earlier run in {}: {}", dir, e.getMessage());
      return Collections.emptyList();
    }
  }

  /**
   * Input paths ordered largest first. FragDIA searches the runs in the order given, so
   * starting with the biggest file keeps the long tail off the end of the run.
   */
  private static List<Path> sortBySizeDescending(List<InputLcmsFile> inputLcmsFiles) {
    final TreeMap<Long, List<Path>> bySize = new TreeMap<>(Comparator.reverseOrder());
    for (InputLcmsFile f : inputLcmsFiles) {
      bySize.computeIfAbsent(sizeOf(f.getPath()), k -> new ArrayList<>()).add(f.getPath());
    }
    return bySize.values().stream().flatMap(List::stream).collect(Collectors.toList());
  }

  /** Size of a file, or the recursive size of a directory (Bruker {@code .d}). 0 if unreadable. */
  private static long sizeOf(Path path) {
    try {
      if (!Files.exists(path) || !Files.isReadable(path)) {
        return 0;
      }
      if (Files.isDirectory(path)) {
        try (Stream<Path> walk = Files.walk(path)) {
          return walk.filter(p -> Files.isRegularFile(p) && Files.isReadable(p)).mapToLong(p -> {
            try {
              return Files.size(p);
            } catch (IOException ex) {
              return 0;
            }
          }).sum();
        }
      }
      return Files.size(path);
    } catch (IOException ex) {
      log.warn("Could not determine the size of {}", path, ex);
      return 0;
    }
  }

  private boolean checkCompatibleFormats(Component comp, List<InputLcmsFile> inputLcmsFiles, List<String> supportedFormats) {
    final List<String> notSupportedExts = getNotSupportedExts(inputLcmsFiles, supportedFormats);
    if (notSupportedExts.isEmpty()) {
      return true;
    }
    final String msg = String.format(
        "%s can't work with '.%s' files. Compatible formats are: %s. Either remove those files from the "
            + "input or disable %s. You can convert files using msconvert from ProteoWizard.",
        getCmdName(), String.join(", ", notSupportedExts), String.join(", ", supportedFormats), getCmdName());
    if (Fragpipe.headless) {
      log.error(msg);
    } else {
      JOptionPane.showMessageDialog(comp, SwingUtils.makeHtml(msg), getCmdName() + " error", JOptionPane.WARNING_MESSAGE);
    }
    return false;
  }

  private static void showError(Component comp, String title, String msg) {
    if (Fragpipe.headless) {
      log.error(msg);
    } else {
      JOptionPane.showMessageDialog(comp, SwingUtils.makeHtml(msg), title, JOptionPane.ERROR_MESSAGE);
    }
  }
}
