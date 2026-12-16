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

import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.FileTime;
import java.time.Instant;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.function.Consumer;
import java.util.stream.Collectors;
import javax.swing.SwingUtilities;
import org.apache.parquet.conf.PlainParquetConfiguration;
import org.apache.parquet.example.data.Group;
import org.apache.parquet.example.data.simple.SimpleGroupFactory;
import org.apache.parquet.hadoop.ParquetFileWriter;
import org.apache.parquet.hadoop.ParquetWriter;
import org.apache.parquet.hadoop.example.ExampleParquetWriter;
import org.apache.parquet.io.LocalOutputFile;
import org.apache.parquet.schema.MessageType;
import org.apache.parquet.schema.MessageTypeParser;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.fragpipe.tabs.TabWorkflow.InputDataType;
import org.nesvilab.fragpipe.tools.fragger.MsfraggerParams;
import org.nesvilab.fragpipe.tools.fragspeclib.FragSpecLibPanel;
import org.nesvilab.fragpipe.tools.fragspeclib.LibraryToTsv;
import org.nesvilab.utils.FileDelete;
import org.nesvilab.utils.swing.PanelTestSupport;
import org.nesvilab.utils.swing.UiSpinnerDouble;

/**
 * What FragSpecLib is told about the library it writes - Parquet, and the library metadata file,
 * with the digestion rule, the FASTA and the panel's settings for the footer, on every run, and no
 * mod tag or site probability - when a resumed
 * run builds it again, what FragPipe writes from it for the steps that read TSV, and which of its
 * libraries FragDIA is handed: library.parquet, which carries the rule, before library.tsv, unless
 * an earlier run's library.tsv is newer than its library.parquet.
 */
public class CmdFragSpecLibTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  /** The metadata file of a group, given as a path still to be normalized. */
  private static final Path META = Path.of("wd", "..", "wd", CmdFragSpecLib.META);

  // ── the command ───────────────────────────────────────────────────────

  /**
   * Parquet, and the metadata file's absolute path, whatever the metadata holds: FragSpecLib's own
   * default format never decides.
   */
  @Test
  public void everyRunAsksForParquetAndHandsOverTheMetadataFile() {
    assertEquals("fragspeclib.meta", CmdFragSpecLib.META);
    assertEquals(List.of("--format", "parquet", "--meta", abs(Path.of("wd", "fragspeclib.meta"))),
        CmdFragSpecLib.libraryArgs(META));
  }

  /** DIA-NN reads no Parquet library. */
  @Test
  public void diannReadsTsv() {
    assertTrue(tsvIsRead(true));
  }

  /**
   * FragDIA, transfer learning, and a run where nothing reads the library, as a DDA run with
   * Skyline, read Parquet alone: a prediction server trains on a TSV library of its own, which the
   * Transfer Learning step writes from library.parquet without the precursors it leaves out.
   */
  @Test
  public void otherwiseNoStepReadsTsv() {
    assertFalse(tsvIsRead(false));
  }

  /**
   * A panel that names this run's library.tsv, however the path is spelled, reads it; one that
   * names its library.parquet, or any other library, does not.
   */
  @Test
  public void aNamedLibraryThatIsTheEmpLibsTsvIsRead() {
    final Path wd = Path.of("run").toAbsolutePath();
    assertTrue(CmdFragSpecLib.isTsvRead(false, wd,
        List.of(wd.resolve("x").resolve("..").resolve("library.tsv").toString())));
    assertFalse(CmdFragSpecLib.isTsvRead(false, wd, Arrays.asList(null, "",
        wd.resolve("library.parquet").toString(), wd.resolve("other").resolve("library.tsv").toString(),
        "C:/libs/my.tsv", "not\0a path")));
  }

  /**
   * library.parquet is always written. library.tsv is written when a step reads it, and otherwise
   * deleted, as an earlier run may have left it.
   */
  @Test
  public void theTsvIsWrittenWhenReadAndDeletedWhenNot() {
    final Path wd = Path.of("run").toAbsolutePath();
    assertEquals(List.of(CmdFragSpecLib.libraryParquet(wd), CmdFragSpecLib.libraryTsv(wd)),
        CmdFragSpecLib.written(true, wd));
    assertEquals(List.of(), CmdFragSpecLib.notWritten(true, wd));
    assertEquals(List.of(CmdFragSpecLib.libraryParquet(wd)), CmdFragSpecLib.written(false, wd));
    assertEquals(List.of(CmdFragSpecLib.libraryTsv(wd)), CmdFragSpecLib.notWritten(false, wd));
  }

  /** The delete step comes before FragSpecLib, so a dry run, which runs neither, leaves the file. */
  @Test
  public void theDeleteStepRunsBeforeFragSpecLib() throws Exception {
    final Path wd = tmp.newFolder("parquet-only").toPath();
    final List<List<String>> cmds = commands(wd, meta(), true, false);
    assertEquals(2, cmds.size());
    assertEquals(abs(wd.resolve("library.tsv")), cmds.get(0).get(cmds.get(0).size() - 1));
    assertTrue(cmds.get(0).contains(FileDelete.class.getCanonicalName()));
    assertEquals("parquet", cmds.get(1).get(cmds.get(1).indexOf("--format") + 1));
  }

  /** FragPipe writes library.tsv from the library.parquet FragSpecLib has just written. */
  @Test
  public void theTsvIsWrittenAfterFragSpecLibFromItsParquet() throws Exception {
    final Path wd = tmp.newFolder("tsv-read").toPath();
    final List<List<String>> cmds = commands(wd, meta(), true, true);
    assertEquals(2, cmds.size());
    assertEquals("parquet", cmds.get(0).get(cmds.get(0).indexOf("--format") + 1));
    final List<String> toTsv = cmds.get(1);
    assertTrue(toTsv.toString(), toTsv.contains(LibraryToTsv.class.getCanonicalName()));
    assertEquals(List.of(abs(wd.resolve("library.parquet")), abs(wd.resolve("library.tsv"))),
        toTsv.subList(toTsv.size() - 2, toTsv.size()));
  }

  private static boolean tsvIsRead(boolean isDiannReading) {
    return CmdFragSpecLib.isTsvRead(isDiannReading, Path.of("run").toAbsolutePath(), List.of());
  }

  // ── what the library records ──────────────────────────────────────────

  /**
   * FragSpecLib is told neither a mod tag nor a site probability, and nothing of in-source
   * fragments: it records every PTMProphet-rs localization column, picked at 0.75, and flags the
   * in-source fragments, whatever the panel says, and transfer learning decides what it leaves out.
   */
  @Test
  public void theCommandCarriesNoModTagSiteProbabilityOrInSourceFragmentFlag() throws Exception {
    final List<String> command = fragSpecLib(tmp.newFolder("plain").toPath(), meta(), true, false, false)
        .getBuilderDescriptor().pbis.get(1).pb.command();
    for (String flag : List.of("--mod-tag", "--min-site-prob", "--exclude-in-source-fragments")) {
      assertFalse(command.toString(), command.contains(flag));
    }
  }

  private static LibraryMeta meta() {
    return LibraryMeta.of(new MsfraggerParams(), "db.fasta");
  }

  /**
   * A run writes the metadata file into the group's directory, where library.parquet lands, and
   * hands FragSpecLib its absolute path: the digestion rule and the FASTA, then the panel's settings,
   * and not the mark of a predicted library.
   * Built from the installed FragSpecLib, as fetchTools puts it in place, and not run.
   */
  @Test
  public void aRunWritesTheMetadataFileWhereTheLibraryLands() throws Exception {
    final Path wd = tmp.newFolder("run").toPath();
    final LibraryMeta meta = LibraryMeta.of(new MsfraggerParams(), "db.fasta");
    final List<String> cmd = configured(wd, meta, false);
    final Path metaFile = wd.resolve("fragspeclib.meta");
    assertEquals(abs(metaFile), cmd.get(cmd.indexOf("--meta") + 1));
    assertEquals(meta.and(DEFAULT_SETTINGS).text(), Files.readString(metaFile));
    // the mark of a predicted library is the prediction step's alone
    assertFalse(Files.readString(metaFile).contains(PredictedLibrary.FOOTER_KEY));
    assertTrue(Files.exists(wd.resolve("filelist_fragspeclib.txt")));
  }

  /**
   * The footer records each setting that decides what the library holds as the command passes it,
   * under the flag's name: a calibration file by its path, and the numbers as written on the command
   * line.
   */
  @Test
  public void theFooterRecordsEachSettingAsTheCommandPassesIt() throws Exception {
    final Path rtFile = tmp.newFile("irt.tsv").toPath();
    final Path imFile = tmp.newFile("im.tsv").toPath();
    final Path wd = tmp.newFolder("settings").toPath();
    final CmdFragSpecLib cmd = fragSpecLib(wd, meta(), false, false, false, panel -> {
      calibrationFiles(panel, rtFile, imFile);
      tolerance(panel, 12.5);
    });
    assertNotNull(cmd);
    final List<String> command = cmd.getBuilderDescriptor().pbis.get(1).pb.command();
    final Map<String, String> recorded = metaPairs(wd);
    final List<String> keys = new ArrayList<>(recorded.keySet());
    assertEquals(new ArrayList<>(meta().pairs().keySet()), keys.subList(0, keys.size() - 4));
    assertEquals(new ArrayList<>(DEFAULT_SETTINGS.keySet()), keys.subList(keys.size() - 4, keys.size()));
    for (String flag : List.of("--rt-ref", "--im-ref", "--max-delta-ppm")) {
      assertEquals(flag, command.get(command.indexOf(flag) + 1), recorded.get("fragspeclib." + flag.substring(2)));
    }
    assertEquals(rtFile.toString(), recorded.get("fragspeclib.rt-ref"));
    assertEquals(imFile.toString(), recorded.get("fragspeclib.im-ref"));
    assertEquals("12.5", recorded.get("fragspeclib.max-delta-ppm"));
    assertEquals("the notation of the modified sequences, last", "2", recorded.get("fragspeclib.modified-sequence-format"));

    assertEquals(DEFAULT_SETTINGS, CmdFragSpecLib.settings(CmdFragSpecLib.settingsArgs("auto", "auto", 15)));
  }

  /**
   * A dry run names the metadata file but writes none: not into a group directory it does not make,
   * nor over the file an earlier run left in one that exists, which records that run's footer.
   */
  @Test
  public void aDryRunWritesNoMetadataFile() throws Exception {
    final Path notMade = tmp.getRoot().toPath().resolve("not-made");
    final List<String> cmd = configured(notMade, LibraryMeta.of(new MsfraggerParams(), "db.fasta"), true);
    assertEquals(abs(notMade.resolve("fragspeclib.meta")), cmd.get(cmd.indexOf("--meta") + 1));
    assertFalse(Files.exists(notMade));

    final Path wd = tmp.newFolder("earlier").toPath();
    final Path metaFile = wd.resolve("fragspeclib.meta");
    final String earlier = LibraryMeta.of(new MsfraggerParams(), "earlier.fasta").text();
    Files.writeString(metaFile, earlier);
    final List<String> dry = configured(wd, LibraryMeta.of(new MsfraggerParams(), "db.fasta"), true);
    assertEquals(abs(metaFile), dry.get(dry.indexOf("--meta") + 1));
    assertEquals(earlier, Files.readString(metaFile));
  }

  /**
   * A run that resumes after FragSpecLib finished skips it only when the earlier run wrote every
   * library file this one reads, as when a workflow edited in between makes DIA-NN read library.tsv
   * that an earlier FragDIA run never wrote. Otherwise FragSpecLib runs again, and says why.
   */
  @Test
  public void aResumedRunRunsFragSpecLibAgainWhenALibraryItReadsIsMissing() throws Exception {
    final Path wd = tmp.newFolder("resumed").toPath();
    final LibraryMeta meta = LibraryMeta.of(new MsfraggerParams(), "db.fasta");
    build(wd, panel -> {
    });
    assertEquals("every file is there", "", fragSpecLib(wd, meta, false, false, true).runAgainReason());

    final String reason = fragSpecLib(wd, meta, false, true, true).runAgainReason();
    assertTrue(reason, reason.contains(abs(wd.resolve("library.tsv"))));
    assertFalse(reason, reason.contains("library.parquet"));

    assertEquals("a run that does not resume runs it anyway", "",
        fragSpecLib(wd, meta, false, true, false).runAgainReason());
  }

  /**
   * A run resuming with the settings the library was built with skips FragSpecLib, whichever they
   * are. They reach it through the workflow file, which keeps two decimals of a spinner: a tolerance
   * of 20 saved as "20" is the setting the library records, as the footer holds each as FragPipe
   * writes it.
   */
  @Test
  public void aResumedRunWithTheSettingsTheLibraryWasBuiltWithSkipsFragSpecLib() throws Exception {
    final Path rtFile = tmp.newFile("irt.tsv").toPath();
    final Path imFile = tmp.newFile("im.tsv").toPath();
    final List<Consumer<FragSpecLibPanel>> settings = List.of(
        panel -> {
        },
        panel -> {
          rtCalibration(panel, 2);
          calibrationFiles(panel, null, imFile);
          tolerance(panel, 12.5);
        },
        panel -> calibrationFiles(panel, rtFile, null));
    for (int i = 0; i < settings.size(); i++) {
      final Path wd = tmp.newFolder().toPath();
      build(wd, settings.get(i));
      assertEquals(String.valueOf(i), "", resumed(wd, settings.get(i)));
    }

    final Path wd = tmp.newFolder("through-the-workflow").toPath();
    build(wd, panel -> tolerance(panel, 20));
    assertEquals("", resumed(wd,
        panel -> ((UiSpinnerDouble) PanelTestSupport.find(panel, "max_delta_ppm")).fromString("20")));
  }

  /**
   * A library an earlier FragPipe built with a mod tag and its site probability, which its footer
   * records, is not built again for them: neither is a setting any longer.
   */
  @Test
  public void aResumedRunIgnoresTheModTagAnEarlierRunRecorded() throws Exception {
    final Path wd = tmp.newFolder("tagged").toPath();
    final Map<String, String> settings = new LinkedHashMap<>(DEFAULT_SETTINGS);
    settings.put("fragspeclib.mod-tag", "M:15.9949");
    settings.put("fragspeclib.min-site-prob", "0.75");
    writeLibrary(wd, meta().and(settings).pairs());
    assertEquals("", resumed(wd, panel -> {
    }));
  }

  /**
   * A run resuming with other settings than the library was built with runs FragSpecLib again, and
   * says which changed, from what to what.
   */
  @Test
  public void aResumedRunWithOtherSettingsRunsFragSpecLibAgain() throws Exception {
    final Path imFile = tmp.newFile("im.tsv").toPath();
    final Path wd = tmp.newFolder("defaults").toPath();
    build(wd, panel -> {
    });
    final String changed = "the earlier run built " + abs(wd.resolve("library.parquet"))
        + " with other Empirical Library settings: ";
    assertEquals(changed + "\"RT calibration\" auto -> cirt", resumed(wd, panel -> rtCalibration(panel, 2)));
    assertEquals(changed + "\"IM calibration\" auto -> " + imFile,
        resumed(wd, panel -> calibrationFiles(panel, null, imFile)));
    assertEquals(changed + "\"Fragment annotation tol (ppm)\" 15.0 -> 20.0", resumed(wd, panel -> tolerance(panel, 20)));
  }

  /**
   * A library that records none of the settings, as one an older FragPipe built, runs FragSpecLib
   * again, and so does one that records only some of them, or whose footer cannot be read, as of an
   * empty file.
   */
  @Test
  public void aResumedRunRunsFragSpecLibAgainOnALibraryThatDoesNotRecordItsSettings() throws Exception {
    final Path wd = tmp.newFolder("older").toPath();
    final String parquet = abs(wd.resolve("library.parquet"));
    writeLibrary(wd, meta().pairs());
    assertEquals(parquet + " records none of the Empirical Library settings it was built with, as when an "
        + "older FragPipe built it", resumed(wd, panel -> {
        }));

    writeLibrary(wd, meta().and(Map.of("fragspeclib.rt-ref", "auto")).pairs());
    assertEquals("the earlier run built " + parquet + " with other Empirical Library settings: "
        + "\"IM calibration\" (not recorded) -> auto; \"Fragment annotation tol (ppm)\" (not recorded) -> 15.0",
        resumed(wd, panel -> {
        }));

    Files.writeString(wd.resolve("library.parquet"), "");
    final String unreadable = resumed(wd, panel -> {
    });
    assertTrue(unreadable, unreadable.startsWith("the footer of " + parquet
        + ", which records the Empirical Library settings it was built with, cannot be read ("));
  }

  /**
   * A library whose footer records the run's settings but no notation of its modified sequences, as
   * when the FragPipe before this one ran FragSpecLib 0.6.0 or older, which wrote a '_' before a
   * terminal modification and a mass unsigned, runs FragSpecLib again, and so does one that records
   * another notation. A setting that changed
   * too is told instead.
   */
  @Test
  public void aResumedRunRunsFragSpecLibAgainOnALibraryInAnotherNotation() throws Exception {
    final Path wd = tmp.newFolder("notation").toPath();
    final String parquet = abs(wd.resolve("library.parquet"));
    final Map<String, String> settings = new LinkedHashMap<>(DEFAULT_SETTINGS);
    settings.remove("fragspeclib.modified-sequence-format");
    writeLibrary(wd, meta().and(settings).pairs());
    assertEquals(parquet + " records no notation of its modified sequences, as when an older FragSpecLib built "
        + "it, which wrote a '_' before a terminal modification and a mass unsigned, as _[123.4567]PEPTIDEK, where "
        + "FragSpecLib now writes n[+123.4567]PEPTIDEK", resumed(wd, panel -> {
        }));

    settings.put("fragspeclib.modified-sequence-format", "1");
    writeLibrary(wd, meta().and(settings).pairs());
    assertEquals(parquet + " records its modified sequences in notation 1, where FragSpecLib now writes notation 2",
        resumed(wd, panel -> {
        }));
    assertEquals("the earlier run built " + parquet + " with other Empirical Library settings: "
        + "\"Fragment annotation tol (ppm)\" 15.0 -> 20.0", resumed(wd, panel -> tolerance(panel, 20)));

    writeLibrary(wd, meta().and(DEFAULT_SETTINGS).pairs());
    assertEquals("", resumed(wd, panel -> {
    }));
  }

  /** The settings a library built with the panel's defaults records, then the notation of its modified sequences. */
  private static final Map<String, String> DEFAULT_SETTINGS = new LinkedHashMap<>();

  static {
    DEFAULT_SETTINGS.put("fragspeclib.rt-ref", "auto");
    DEFAULT_SETTINGS.put("fragspeclib.im-ref", "auto");
    DEFAULT_SETTINGS.put("fragspeclib.max-delta-ppm", "15.0");
    DEFAULT_SETTINGS.put("fragspeclib.modified-sequence-format", "2");
  }

  /**
   * The group's library.parquet as FragSpecLib writes it, after a real run with these settings has
   * written the metadata file: the file's pairs in its footer ({@link #writeLibrary}).
   */
  private static void build(Path wd, Consumer<FragSpecLibPanel> settings) throws Exception {
    assertNotNull(fragSpecLib(wd, meta(), false, false, false, settings));
    writeLibrary(wd, metaPairs(wd));
  }

  /** Why a run resuming in {@code wd} with these settings runs FragSpecLib again, "" if it does not. */
  private static String resumed(Path wd, Consumer<FragSpecLibPanel> settings) throws Exception {
    final CmdFragSpecLib cmd = fragSpecLib(wd, meta(), false, false, true, settings);
    assertNotNull(cmd);
    return cmd.runAgainReason();
  }

  /**
   * The pairs of the group's metadata file as FragSpecLib reads them into the footer: blank lines and
   * those starting with '#' skipped, every other one split at its first '=', key and value trimmed of
   * space, tab and carriage return.
   */
  private static Map<String, String> metaPairs(Path wd) throws Exception {
    final Map<String, String> pairs = new LinkedHashMap<>();
    for (String line : Files.readString(wd.resolve(CmdFragSpecLib.META)).split("\n")) {
      final String trimmed = line.replaceAll("^[ \t\r]+|[ \t\r]+$", "");
      if (trimmed.isEmpty() || trimmed.startsWith("#")) {
        continue;
      }
      final int eq = trimmed.indexOf('=');
      pairs.put(trimmed.substring(0, eq).replaceAll("[ \t\r]+$", ""),
          trimmed.substring(eq + 1).replaceAll("^[ \t\r]+", ""));
    }
    return pairs;
  }

  /** Writes the group's library.parquet, one precursor, with {@code footer} in its footer. */
  private static void writeLibrary(Path wd, Map<String, String> footer) throws Exception {
    final MessageType schema = MessageTypeParser.parseMessageType(
        "message arrow_schema {\n  required binary ModifiedPeptideSequence (STRING);\n}");
    try (ParquetWriter<Group> writer = ExampleParquetWriter.builder(new LocalOutputFile(wd.resolve("library.parquet")))
        .withConf(new PlainParquetConfiguration()).withType(schema).withWriteMode(ParquetFileWriter.Mode.OVERWRITE)
        .withExtraMetaData(footer).build()) {
      writer.write(new SimpleGroupFactory(schema).newGroup().append("ModifiedPeptideSequence", "PEPTIDEK"));
    }
  }

  /** RT calibration as the combo box's option {@code index}: 0 is automatic, 2 is ciRT. */
  private static void rtCalibration(FragSpecLibPanel panel, int index) {
    PanelTestSupport.combo(panel, "rt-cal").setSelectedIndex(index);
  }

  /** "User provided ... file" for RT and IM calibration, with these files; null leaves one automatic. */
  private static void calibrationFiles(FragSpecLibPanel panel, Path rtFile, Path imFile) {
    if (rtFile != null) {
      rtCalibration(panel, 4);
      PanelTestSupport.text(panel, "select-file.text").setText(rtFile.toString());
    }
    if (imFile != null) {
      PanelTestSupport.combo(panel, "im-cal").setSelectedIndex(1);
      PanelTestSupport.text(panel, "select-im-file.text").setText(imFile.toString());
    }
  }

  private static void tolerance(FragSpecLibPanel panel, double ppm) {
    ((UiSpinnerDouble) PanelTestSupport.find(panel, "max_delta_ppm")).setValue(ppm);
  }

  /**
   * The FragSpecLib command for one group of one mzML file, the experiment unnamed, so its directory
   * is wd, with library.tsv read, so nothing is deleted before it.
   */
  private static List<String> configured(Path wd, LibraryMeta meta, boolean isDryRun) throws Exception {
    final List<List<String>> cmds = commands(wd, meta, isDryRun, true);
    assertEquals(2, cmds.size());
    return cmds.get(0);
  }

  /** The commands of that group's FragSpecLib step, with library.tsv read or not. */
  private static List<List<String>> commands(Path wd, LibraryMeta meta, boolean isDryRun, boolean isTsvRead)
      throws Exception {
    return fragSpecLib(wd, meta, isDryRun, isTsvRead, false).getBuilderDescriptor().pbis.stream()
        .map(pbi -> pbi.pb.command()).collect(Collectors.toList());
  }

  /** That group's FragSpecLib step, configured with library.tsv read or not and the panel's defaults. */
  private static CmdFragSpecLib fragSpecLib(Path wd, LibraryMeta meta, boolean isDryRun, boolean isTsvRead,
      boolean isResumed) throws Exception {
    final CmdFragSpecLib cmd = fragSpecLib(wd, meta, isDryRun, isTsvRead, isResumed, panel -> {
    });
    assertNotNull(cmd);
    return cmd;
  }

  /**
   * That group's FragSpecLib step, configured with the panel as {@code settings} leaves it, or null if
   * it is refused.
   */
  private static CmdFragSpecLib fragSpecLib(Path wd, LibraryMeta meta, boolean isDryRun, boolean isTsvRead,
      boolean isResumed, Consumer<FragSpecLibPanel> settings) throws Exception {
    final boolean wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    final FragSpecLibPanel[] panel = new FragSpecLibPanel[1];
    // The panel puts itself on the bus, where configure takes it from.
    SwingUtilities.invokeAndWait(() -> {
      panel[0] = new FragSpecLibPanel();
      settings.accept(panel[0]);
    });
    try {
      final LcmsFileGroup group = new LcmsFileGroup("",
          List.of(new InputLcmsFile(Path.of("data", "a.mzML"), "", null, "DDA")));
      final CmdFragSpecLib cmd = new CmdFragSpecLib(true, wd);
      return cmd.configure(null, isDryRun, Map.of(group, wd.resolve("combined.prot.xml")),
          InputDataType.RegularMs, 1, wd.resolve("fragger.params"), true, meta, isTsvRead, isResumed,
          Path.of("fragpipe.jar"))
          ? cmd : null;
    } finally {
      Bus.unregister(panel[0]);
      Bus.removeStickyEvent(panel[0]);
      Fragpipe.headless = wasHeadless;
    }
  }

  // ── the library FragDIA is handed ─────────────────────────────────────

  /** This run writes both files again, so what an earlier run left, and when, does not count. */
  @Test
  public void aLibraryThisRunBuildsIsHandedOverAsParquet() throws Exception {
    final Path wd = tmp.newFolder("built").toPath();
    assertEquals(CmdFragSpecLib.libraryParquet(wd), CmdFragSpecLib.fragDiaLibrary(wd, true));
    Files.writeString(wd.resolve("library.tsv"), "");
    assertEquals(CmdFragSpecLib.libraryParquet(wd), CmdFragSpecLib.fragDiaLibrary(wd, true));
    // an older library.parquet beside a newer library.tsv
    writeAt(wd.resolve("library.parquet"), 0);
    writeAt(wd.resolve("library.tsv"), 60);
    assertEquals(CmdFragSpecLib.libraryParquet(wd), CmdFragSpecLib.fragDiaLibrary(wd, true));
  }

  /** The two files of one earlier run with FragDIA: the Parquet is written last, or with the TSV. */
  @Test
  public void anEarlierRunsParquetIsPreferredToAnOlderOrEquallyOldTsv() throws Exception {
    final Path wd = tmp.newFolder("earlier").toPath();
    writeAt(wd.resolve("library.tsv"), 0);
    writeAt(wd.resolve("library.parquet"), 60);
    assertEquals(CmdFragSpecLib.libraryParquet(wd), CmdFragSpecLib.fragDiaLibrary(wd, false));
    writeAt(wd.resolve("library.tsv"), 60);
    assertEquals(CmdFragSpecLib.libraryParquet(wd), CmdFragSpecLib.fragDiaLibrary(wd, false));
  }

  /**
   * A later run of an older FragPipe wrote library.tsv alone and left the Parquet of the library before:
   * the TSV is the library the search behind psm.tsv built, so it is handed over.
   */
  @Test
  public void aParquetOlderThanTheTsvIsStale() throws Exception {
    final Path wd = tmp.newFolder("stale").toPath();
    writeAt(wd.resolve("library.parquet"), 0);
    writeAt(wd.resolve("library.tsv"), 60);
    assertEquals(CmdFragSpecLib.libraryTsv(wd), CmdFragSpecLib.fragDiaLibrary(wd, false));
  }

  @Test
  public void anEarlierRunsParquetAloneIsUsed() throws Exception {
    final Path wd = tmp.newFolder("parquet-only").toPath();
    writeAt(wd.resolve("library.parquet"), 0);
    assertEquals(CmdFragSpecLib.libraryParquet(wd), CmdFragSpecLib.fragDiaLibrary(wd, false));
  }

  /** A library.tsv alone, as FragSpecLib wrote it before it wrote Parquet for FragDIA. */
  @Test
  public void anEarlierRunsTsvAloneIsStillUsed() throws Exception {
    final Path wd = tmp.newFolder("tsv-only").toPath();
    Files.writeString(wd.resolve("library.tsv"), "");
    assertEquals(CmdFragSpecLib.libraryTsv(wd), CmdFragSpecLib.fragDiaLibrary(wd, false));
  }

  @Test
  public void noLibraryAtAllIsNull() throws Exception {
    assertNull(CmdFragSpecLib.fragDiaLibrary(tmp.newFolder("empty").toPath(), false));
  }

  /** psm.tsv places FragDIA's sites only for the EmpLib, whichever format it is handed in. */
  @Test
  public void theEmpLibIsRecognizedInEitherFormat() throws Exception {
    final Path wd = tmp.newFolder("emplib").toPath();
    assertTrue(CmdFragSpecLib.isEmpLib(abs(wd.resolve("library.parquet")), wd));
    assertTrue(CmdFragSpecLib.isEmpLib(abs(wd.resolve("library.tsv")), wd));
    assertFalse(CmdFragSpecLib.isEmpLib(abs(wd.resolve("fragpipe-predicted-speclib.parquet")), wd));
    assertFalse(CmdFragSpecLib.isEmpLib(abs(wd.resolve("sub").resolve("library.parquet")), wd));
    assertFalse(CmdFragSpecLib.isEmpLib(null, wd));
  }

  private static String abs(Path p) {
    return p.toAbsolutePath().normalize().toString();
  }

  /** Writes an empty file last modified {@code seconds} after a fixed instant. */
  private static void writeAt(Path file, long seconds) throws Exception {
    Files.writeString(file, "");
    Files.setLastModifiedTime(file, FileTime.from(Instant.parse("2026-01-01T00:00:00Z").plusSeconds(seconds)));
  }
}
