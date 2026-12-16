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
import static org.nesvilab.fragpipe.Version.PROGRAM_TITLE;

import ch.qos.logback.classic.Level;
import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.FileTime;
import java.time.Instant;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import org.apache.parquet.conf.PlainParquetConfiguration;
import org.apache.parquet.example.data.Group;
import org.apache.parquet.example.data.simple.SimpleGroupFactory;
import org.apache.parquet.hadoop.ParquetWriter;
import org.apache.parquet.hadoop.example.ExampleParquetWriter;
import org.apache.parquet.io.LocalOutputFile;
import org.apache.parquet.schema.MessageType;
import org.apache.parquet.schema.MessageTypeParser;
import org.junit.After;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.fragpipe.cmd.CmdFragDia.ModTag;
import org.nesvilab.fragpipe.cmd.CmdFragDia.Settings;
import org.nesvilab.fragpipe.tools.diann.PlexDiaHelper;
import org.nesvilab.fragpipe.tools.fragdia.FragDia;
import org.nesvilab.fragpipe.tools.fragger.Mod;
import org.nesvilab.fragpipe.tools.fragger.MsfraggerParams;
import org.slf4j.LoggerFactory;

/**
 * The FragDIA command lines FragPipe builds — a search, with or without two-pass library
 * refinement's {@code two-pass} mode, and {@code report-from-parquet} — and the checks made before them: the
 * mod tag syntax, a tag no searched modification could have put into the empirical spectral
 * library, a re-report with a mod tag whose search wrote no site decisions, run names
 * FragDIA would refuse, a DIA file without the experiment the MSstats
 * input needs, and the files of an earlier run each engine deletes before it writes its own. And,
 * through {@link CmdFragDia#configure}, the library a search is handed, as it is under multiplexed
 * DIA too, the multiplexed DIA settings a run is refused for, library decoys among them, the
 * manifest every search names and the MSstats input is written from, the DIA-Lib files a two-pass
 * search is given, and the license file every command names: built with the installed FragDIA, as
 * fetchTools puts it in place, and not run.
 */
public class CmdFragDiaTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private final ListAppender<ILoggingEvent> shown = new ListAppender<>();
  private boolean wasHeadless;
  /** The license file every configured run is handed, none unless a test names one. */
  private Path license;
  /** The work directory and the one experiment's folder in it, for {@link #configuredSearch}. */
  private Path runWd;
  private Path groupWd;

  @Before
  public void setUp() throws Exception {
    wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    shown.start();
    cmdFragDiaLog().addAppender(shown);
    runWd = tmp.newFolder("run").toPath();
    groupWd = runWd.resolve("exp");
  }

  @After
  public void restore() {
    cmdFragDiaLog().detachAppender(shown);
    Fragpipe.headless = wasHeadless;
  }

  /**
   * Every flag a digestion rule was ever stated with, the library builders' {@code --meta} file
   * among them; FragDIA reads the rule from the library.
   */
  private static final List<String> DIGESTION_FLAGS = List.of("--cut", "--no-cut", "--sense",
      "--num-enzyme-termini", "--clip-n-term-m", "--enzyme-name", "--meta");
  private final Path out = Path.of("wd", "dia-quant-output");
  private final List<Path> inputs = List.of(Path.of("big.mzML"), Path.of("small.mzML"));
  private final Path manifest = Path.of("wd", "fragpipe-files.fp-manifest");

  private static Settings settings(boolean twoPass, String cmdOpts, String modTag) {
    return new Settings(10.0, 20.0, false, twoPass, false, true,
        cmdOpts, modTag, 0.75, "hard", 0.011, 0.012, 0.013, 0.014, 0.015, 0.016,
        CmdFragDia.INTENSITY_MODE_BLEND, true, false, false, false, "", "", "",
        CmdFragDia.CHANNEL_NORMALIZATION_CHANNEL, 0.01);
  }

  /** The panel's defaults but for the intensity mode. */
  private static Settings intensityMode(String intensityMode) {
    return new Settings(10.0, 20.0, false, false, false, true, "", "", 0.75, "hard",
        0.011, 0.012, 0.013, 0.014, 0.015, 0.016, intensityMode, true, false, false, false, "", "",
        "", CmdFragDia.CHANNEL_NORMALIZATION_CHANNEL, 0.01);
  }

  /** The panel's defaults but for "Use MaxLFQ". */
  private static Settings maxlfq(boolean maxlfq) {
    return new Settings(10.0, 20.0, false, true, false, true, "", "", 0.75, "hard",
        0.011, 0.012, 0.013, 0.014, 0.015, 0.016, CmdFragDia.INTENSITY_MODE_BLEND, maxlfq, false,
        false, false, "", "", "", CmdFragDia.CHANNEL_NORMALIZATION_CHANNEL, 0.01);
  }

  /** The panel's defaults but for "Include decoys in reports". */
  private static Settings reportDecoys(boolean reportDecoys) {
    return new Settings(10.0, 20.0, false, true, false, true, "", "", 0.75, "hard",
        0.011, 0.012, 0.013, 0.014, 0.015, 0.016, CmdFragDia.INTENSITY_MODE_BLEND, true,
        reportDecoys, false, false, "", "", "", CmdFragDia.CHANNEL_NORMALIZATION_CHANNEL, 0.01);
  }

  /** The panel's defaults but for "Use library decoys". */
  private static Settings libDecoys(boolean libDecoys) {
    return new Settings(10.0, 20.0, false, false, libDecoys, true, "", "", 0.75, "hard", 0.011, 0.012, 0.013, 0.014, 0.015, 0.016, CmdFragDia.INTENSITY_MODE_BLEND, true,
        false, false, false, "", "", "", CmdFragDia.CHANNEL_NORMALIZATION_CHANNEL, 0.01);
  }

  /** The panel's defaults but for "Cross-run normalization" and two-pass library refinement. */
  private static Settings normalization(boolean normalization, boolean twoPass) {
    return new Settings(10.0, 20.0, false, twoPass, false, normalization, "--foo 1",
        "", 0.75, "hard", 0.011, 0.012, 0.013, 0.014, 0.015, 0.016,
        CmdFragDia.INTENSITY_MODE_BLEND, true, false, false, false, "", "", "",
        CmdFragDia.CHANNEL_NORMALIZATION_CHANNEL, 0.01);
  }

  /**
   * The panel's defaults, with two-pass and the user's options, but for "Generate MSstats input",
   * which every other helper here but the multiplexed DIA one leaves cleared, so that their
   * commands state {@code --msstats 0}.
   */
  private static Settings msstats(boolean msstats) {
    return new Settings(10.0, 20.0, false, true, false, true, "--foo 1", "", 0.75, "hard", 0.011, 0.012, 0.013, 0.014, 0.015, 0.016, CmdFragDia.INTENSITY_MODE_BLEND, true,
        false, msstats, false, "", "", "", CmdFragDia.CHANNEL_NORMALIZATION_CHANNEL, 0.01);
  }

  /**
   * The panel's defaults, with two-pass, the user's options and a mod tag the default search's
   * oxidized M matches, which has FragDIA localize the sites itself.
   */
  private static Settings tagged() {
    return new Settings(10.0, 20.0, false, true, false, true, "--foo 1", "M:15.9949",
        0.75, "hard", 0.011, 0.012, 0.013, 0.014, 0.015, 0.016,
        CmdFragDia.INTENSITY_MODE_BLEND, true, false, false, false, "", "", "",
        CmdFragDia.CHANNEL_NORMALIZATION_CHANNEL, 0.01);
  }

  /**
   * Multiplexed DIA with these labels, under two-pass library refinement with the user's
   * {@code --foo 1}, a mod tag the default search's oxidized M matches, and a channel normalization
   * and channel threshold that are not the panel's defaults. "Generate MSstats input" is checked,
   * as a workflow may set it, which "Multiplexed DIA" greys out and asks FragDIA for nothing under.
   */
  private static Settings plex(String light, String medium, String heavy, boolean normalization,
      double runPrecursorQ) {
    return new Settings(10.0, 20.0, false, true, false, normalization,
        "--foo 1", "M:15.9949", 0.75, "hard", runPrecursorQ, 0.012, 0.013, 0.014, 0.015,
        0.016, CmdFragDia.INTENSITY_MODE_BLEND, true, false, true, true, light, medium, heavy,
        CmdFragDia.CHANNEL_NORMALIZATION_FILE, 0.02);
  }

  /** Multiplexed DIA with these labels, cross-run normalization and a run-specific threshold below 1. */
  private static Settings plex(String light, String medium, String heavy) {
    return plex(light, medium, heavy, true, 0.011);
  }

  /**
   * Multiplexed DIA with SILAC light and heavy labels, as {@link #plex(String, String, String)},
   * but for the mod tag and "Use library decoys".
   */
  private static Settings plex(String modTag, boolean libDecoys) {
    return new Settings(10.0, 20.0, false, true, libDecoys, true,
        "--foo 1", modTag, 0.75, "hard", 0.011, 0.012, 0.013, 0.014, 0.015,
        0.016, CmdFragDia.INTENSITY_MODE_BLEND, true, false, true, true, SILAC_LIGHT, "", SILAC_HEAVY,
        CmdFragDia.CHANNEL_NORMALIZATION_FILE, 0.02);
  }

  private static Settings plain() {
    return settings(false, "", "");
  }

  private List<String> search(Settings s, String decoyTag) {
    return CmdFragDia.searchCommand("fragdia", null, 4, "lib.tsv", out, "db.fasta", s, null, null,
        decoyTag, manifest, inputs);
  }

  // ── a search ──────────────────────────────────────────────────────────

  @Test
  public void aSearchStatesTheLibraryOutputFastaAndTolerancesFirst() {
    final List<String> cmd = search(plain(), null);
    assertEquals(List.of("fragdia", "--num-threads", "4", "--spectral-library", "lib.tsv",
        "--output-dir", abs(out), "--protein-database", abs(Path.of("db.fasta")), "--ms1-tol", "10.0",
        "--ms2-tol", "20.0"),
        cmd.subList(0, 13));
    assertEquals("the spectra come last", List.of(abs(inputs.get(0)), abs(inputs.get(1))),
        cmd.subList(cmd.size() - 2, cmd.size()));
  }

  // ── FragPipe's license file ───────────────────────────────────────────

  /**
   * The license file FragPipe found is named to every FragDIA command, right after the binary,
   * absolute and normalized: a search, with or without the {@code two-pass} mode, and
   * {@code report-from-parquet}.
   */
  @Test
  public void everyCommandNamesTheLicenseFileFirst() {
    final Path license = Path.of("FragPipe", "tools", "..", "license.dat");
    final List<String> first = List.of("fragdia", "--license", abs(license));
    for (Settings s : List.of(plain(), settings(true, "--foo 1", "M:15.9949"))) {
      final List<String> searched = CmdFragDia.searchCommand("fragdia", license, 4, "lib.tsv", out,
          "db.fasta", s, null, null, null, manifest, inputs);
      assertEquals(searched.toString(), first, searched.subList(0, 3));
      final List<String> reported = CmdFragDia.reportFromParquetCommand("fragdia", license, 4,
          out.resolve("precursor.parquet"), "db.fasta", s, manifest);
      assertEquals(reported.toString(), first, reported.subList(0, 3));
    }
  }

  @Test
  public void withoutALicenseFileNoCommandStatesTheFlag() {
    assertFalse(search(plain(), null).contains("--license"));
    assertFalse(CmdFragDia.reportFromParquetCommand("fragdia", null, 4, out.resolve("precursor.parquet"),
        "db.fasta", plain(), manifest).contains("--license"));
  }

  /** Configured, a search and a re-report alike are handed the license file the run was given. */
  @Test
  public void aConfiguredSearchAndReReportNameTheLicenseFile() throws Exception {
    license = tmp.getRoot().toPath().resolve("fragpipe").resolve("license.dat");
    assertEquals(List.of("--license", abs(license)), configuredSearch(false, true).subList(1, 3));

    final Path outputDir = Files.createDirectories(groupWd.resolve("dia-quant-output"));
    Files.writeString(outputDir.resolve("precursor.parquet"), "");
    final List<String> reported = lastCommand(reReport(plain()));
    assertTrue(reported.toString(), reported.contains("report-from-parquet"));
    assertEquals(List.of("--license", abs(license)), reported.subList(1, 3));
  }

  @Test
  public void aSearchStatesTheSixThresholds() {
    final List<String> cmd = search(plain(), null);
    assertEquals("0.011", valueOf("--run-precursor-q", cmd));
    assertEquals("0.012", valueOf("--global-precursor-q", cmd));
    assertEquals("0.013", valueOf("--run-peptide-q", cmd));
    assertEquals("0.014", valueOf("--global-peptide-q", cmd));
    assertEquals("0.015", valueOf("--run-protein-q", cmd));
    assertEquals("0.016", valueOf("--global-protein-q", cmd));
  }

  /** FragDIA reads the digestion rule from the library's Parquet footer and takes no flag for it. */
  @Test
  public void aSearchStatesNoDigestionFlag() {
    for (Settings s : List.of(plain(), settings(true, "", "STY:79.96633"))) {
      final List<String> cmd = search(s, "rev_");
      for (String flag : DIGESTION_FLAGS) {
        assertFalse(flag + " in " + cmd, cmd.contains(flag));
      }
    }
  }

  /** Each optional switch is stated only in its non-default state. */
  @Test
  public void aPlainSearchStatesNoOptionalFlag() {
    final List<String> cmd = search(plain(), null);
    for (String flag : List.of("--auto-tol", "--lib-path", "--lib-decoys", "--decoy-prefix",
        "--normalization", "--mod-tag", "--min-site-prob", "two-pass")) {
      assertFalse(flag + " in " + cmd, cmd.contains(flag));
    }
  }

  /**
   * No search is given {@code --fragment-shift-decoys}, which FragDIA 0.13 removed: it runs the
   * modification-form check itself, in every search but a multiplexed DIA one.
   */
  @Test
  public void noSearchStatesTheRemovedFragmentShiftDecoys() {
    for (Settings s : List.of(plain(), settings(true, "--foo 1", "STY:79.96633"),
        tagged(), libDecoys(true), plex(SILAC_LIGHT, "", SILAC_HEAVY))) {
      final List<String> cmd = search(s, null);
      for (CmdFragDia.RemovedFlag f : CmdFragDia.REMOVED_FLAGS) {
        assertFalse(f.name() + " in " + cmd, cmd.contains(f.name()));
      }
    }
  }

  /** A search always runs protein inference, and states it, whatever FragDIA's environment says. */
  @Test
  public void aSearchStatesProteinInferenceOn() {
    final List<String> cmd = search(plain(), null);
    assertEquals("1", valueOf("--protein-inference", cmd));
    assertEquals(cmd.toString(), 1, Collections.frequency(cmd, "--protein-inference"));
  }

  /**
   * A {@code --protein-inference} in the user's options replaces FragPipe's, which FragDIA would
   * refuse twice: the user's value is the only one, after the mode name with the user's other
   * options.
   */
  @Test
  public void theUsersProteinInferenceReplacesFragPipes() {
    final List<String> cmd = search(settings(true, "--protein-inference 0", ""), null);
    assertEquals(cmd.toString(), 1, Collections.frequency(cmd, "--protein-inference"));
    assertEquals("0", valueOf("--protein-inference", cmd));
    assertTrue(cmd.toString(), cmd.indexOf("--protein-inference") > cmd.indexOf("two-pass"));
  }

  /** The {@code --flag=value} form of the user's option replaces FragPipe's too. */
  @Test
  public void theUsersProteinInferenceWithAnEqualsSignReplacesFragPipes() {
    final List<String> cmd = search(settings(false, "--protein-inference=0", ""), null);
    assertFalse(cmd.toString(), cmd.contains("--protein-inference"));
    assertTrue(cmd.toString(), cmd.contains("--protein-inference=0"));
  }

  /** Every flag FragPipe states goes before {@code two-pass}, and the user's own options after it. */
  @Test
  public void twoPassRefinementRunsTheTwoPassModeAfterEveryFlagFragPipeStates() {
    final List<String> cmd = search(settings(true, "--foo 1", "STY:79.96633"),
        null);
    final int mode = cmd.indexOf("two-pass");
    assertTrue(cmd.toString(), mode > 0);
    for (String flag : List.of("--spectral-library", "--protein-database", "--protein-inference",
        "--intensity-mode",
        "--global-protein-q", "--mod-tag", "--min-site-prob")) {
      assertTrue(flag + " must come before two-pass in " + cmd, cmd.indexOf(flag) < mode);
    }
    assertEquals(List.of("--foo", "1"), cmd.subList(mode + 1, mode + 3));
    assertEquals(abs(inputs.get(0)), cmd.get(mode + 3));
  }

  /** The two-pass library forms at FragDIA's own q-value, so no command states one. */
  @Test
  public void noCommandStatesTheTwoPassLibraryQValue() {
    final Path parquet = out.resolve("precursor.parquet");
    for (Settings s : List.of(plain(), settings(true, "", ""),
        settings(true, "--foo 1", "STY:79.96633"))) {
      final List<String> searched = search(s, "rev_");
      assertFalse(searched.toString(), searched.contains("--two-pass-global-q"));
      final List<String> reported = CmdFragDia.reportFromParquetCommand("fragdia", null, 4, parquet,
          "db.fasta", s, manifest);
      assertFalse(reported.toString(), reported.contains("--two-pass-global-q"));
    }
  }

  @Test
  public void theUsersOptionsGoBeforeTheSpectraWithoutTwoPass() {
    final List<String> cmd = search(settings(false, "--foo 1", ""), null);
    assertEquals(List.of("--foo", "1", abs(inputs.get(0)), abs(inputs.get(1))),
        cmd.subList(cmd.size() - 4, cmd.size()));
  }

  /**
   * A tag is stated with its site probability, and nothing else: the tag alone has FragDIA
   * localize the sites itself, so no psm.tsv and no switch for that is ever stated, whatever the
   * library, under multiplexed DIA too.
   */
  @Test
  public void aTagStatesItsSiteProbabilityAlone() {
    for (Settings s : List.of(settings(false, "", "STY:79.96633"), tagged(),
        plex(SILAC_LIGHT, "", SILAC_HEAVY))) {
      final List<String> cmd = search(s, null);
      assertEquals(s.modTag(), valueOf("--mod-tag", cmd));
      assertEquals("0.75", valueOf("--min-site-prob", cmd));
      for (String flag : REMOVED_SITE_FLAGS) {
        assertFalse(flag + " in " + cmd, cmd.contains(flag));
      }
    }
  }

  /** The site flags FragDIA no longer takes, which no command states. */
  private static final List<String> REMOVED_SITE_FLAGS = List.of("--psmtsv", "--site-localization");

  /**
   * An empty tag, or FragDIA's own {@code none}, asks for no site reports, and states no site flag.
   */
  @Test
  public void noTagStatesNoSiteFlag() {
    for (String tag : new String[] {"", "none"}) {
      final Settings s = new Settings(10.0, 20.0, false, false, false, true, "", tag,
          0.75, "hard", 0.011, 0.012, 0.013, 0.014, 0.015, 0.016,
          CmdFragDia.INTENSITY_MODE_BLEND, true, false, false, false, "", "", "",
          CmdFragDia.CHANNEL_NORMALIZATION_CHANNEL, 0.01);
      final List<String> cmd = search(s, null);
      for (String flag : List.of("--mod-tag", "--min-site-prob", "--site-localization",
          "--psmtsv")) {
        assertFalse(tag + ": " + flag + " in " + cmd, cmd.contains(flag));
      }
    }
  }

  /** The panel's defaults but for "Mods affecting cleavage", with two-pass and the user's options. */
  private static Settings cleavageBlock(String mode, String modTag) {
    return new Settings(10.0, 20.0, false, true, false, true, "--foo 1", modTag, 0.75, mode,
        0.011, 0.012, 0.013, 0.014, 0.015, 0.016, CmdFragDia.INTENSITY_MODE_BLEND, true, false,
        false, false, "", "", "", CmdFragDia.CHANNEL_NORMALIZATION_CHANNEL, 0.01);
  }

  /**
   * Every search states {@code --cleavage-block} once, with or without a tag, one pass or two, under
   * multiplexed DIA too: FragDIA rules with it on the tag's sites and on the two-pass library's. It
   * goes before the mode, and the user's options after.
   */
  @Test
  public void everySearchStatesTheCleavageBlockMode() {
    for (String mode : List.of("hard", "soft", "off")) {
      for (String tag : List.of("", "STY:79.96633")) {
        final List<String> cmd = search(cleavageBlock(mode, tag), null);
        assertEquals(cmd.toString(), 1, Collections.frequency(cmd, "--cleavage-block"));
        assertEquals(mode, valueOf("--cleavage-block", cmd));
        assertTrue(cmd.toString(), cmd.indexOf("--cleavage-block") < cmd.indexOf("two-pass"));
        assertTrue(cmd.toString(), cmd.indexOf("--cleavage-block") < cmd.indexOf("--foo"));
      }
    }
    for (Settings s : List.of(plain(), tagged(), plex(SILAC_LIGHT, "", SILAC_HEAVY))) {
      assertEquals("hard", valueOf("--cleavage-block", search(s, null)));
    }
  }

  /**
   * {@code report-from-parquet} never states {@code --cleavage-block}, which FragDIA refuses there: the
   * reports keep the sites the search placed.
   */
  @Test
  public void reportFromParquetStatesNoCleavageBlock() {
    for (Settings s : List.of(cleavageBlock("soft", ""), cleavageBlock("off", "K:114.04293"), plain())) {
      final List<String> cmd = CmdFragDia.reportFromParquetCommand("fragdia", null, 4,
          out.resolve("precursor.parquet"), "db.fasta", s, manifest);
      assertFalse(cmd.toString(), cmd.contains("--cleavage-block"));
    }
  }

  /** "Use library decoys" names FragPipe's decoy tag, which replaces FragDIA's built-in ones. */
  @Test
  public void libraryDecoysNameTheDecoyTag() {
    final List<String> cmd = search(libDecoys(true), "rev_");
    final int at = cmd.indexOf("--lib-decoys");
    assertTrue(cmd.toString(), at > 0);
    assertEquals(List.of("--decoy-prefix", "rev_"), cmd.subList(at + 1, at + 3));
  }

  /** The box alone decides: a decoy tag is always at hand, and states nothing on its own. */
  @Test
  public void noLibraryDecoysWhenUnchecked() {
    final List<String> cmd = search(libDecoys(false), "rev_");
    assertFalse(cmd.toString(), cmd.contains("--lib-decoys"));
    assertFalse(cmd.toString(), cmd.contains("--decoy-prefix"));
  }

  /** Without a decoy tag, FragDIA's built-in rev_ and xxx_ apply. */
  @Test
  public void libraryDecoysWithoutATagLeaveTheBuiltInTags() {
    final List<String> cmd = search(libDecoys(true), "");
    assertTrue(cmd.toString(), cmd.contains("--lib-decoys"));
    assertFalse(cmd.toString(), cmd.contains("--decoy-prefix"));
  }

  /** A search flag that {@code report-from-parquet} does not take. */
  @Test
  public void reReportingStatesNoLibraryDecoys() {
    final List<String> cmd = CmdFragDia.reportFromParquetCommand("fragdia", null, 4,
        Path.of("precursor.parquet"), "db.fasta", libDecoys(true), manifest);
    assertFalse(cmd.toString(), cmd.contains("--lib-decoys"));
    assertFalse(cmd.toString(), cmd.contains("--decoy-prefix"));
  }

  @Test
  public void theBrukerLibraryIsPassedByPath() {
    final Path lib = Path.of("ext", "bruker", "timsdata.dll");
    final List<String> cmd = CmdFragDia.searchCommand("fragdia", null, 4, "lib.tsv", out, "db.fasta",
        plain(), lib, null, null, manifest, inputs);
    assertEquals(abs(lib), valueOf("--lib-path", cmd));
  }

  /**
   * A {@code .raw} is read through MSFragger's Thermo reader, named by its {@code ext/thermo}
   * folder; with a {@code .d} too, each vendor gets its own {@code --lib-path}, before the mode
   * and the spectra like every flag FragPipe states.
   */
  @Test
  public void theThermoReaderIsPassedByItsFolder() {
    final Path thermo = Path.of("MSFragger-4.5", "ext", "thermo");
    final List<Path> raw = List.of(Path.of("run.raw"));
    final List<String> cmd = CmdFragDia.searchCommand("fragdia", null, 4, "lib.tsv", out, "db.fasta",
        settings(true, "", ""), null, thermo, null, manifest, raw);
    assertEquals(abs(thermo), valueOf("--lib-path", cmd));
    assertTrue(cmd.toString(), cmd.indexOf("--lib-path") < cmd.indexOf("two-pass"));

    final Path bruker = Path.of("MSFragger-4.5", "ext", "bruker", "timsdata.dll");
    final List<String> both = CmdFragDia.searchCommand("fragdia", null, 4, "lib.tsv", out, "db.fasta",
        plain(), bruker, thermo, null, manifest,
        List.of(Path.of("run.raw"), Path.of("run.d")));
    final List<String> libPaths = java.util.stream.IntStream.range(0, both.size() - 1)
        .filter(i -> both.get(i).equals("--lib-path"))
        .mapToObj(i -> both.get(i + 1))
        .collect(Collectors.toList());
    assertEquals(List.of(abs(bruker), abs(thermo)), libPaths);
  }

  // ── the library a configured search is handed ─────────────────────────

  /**
   * Whenever the Predicted Library step predicts, the predicted library in the work
   * directory, as Parquet whatever the panel's output format, before the EmpLib this run builds too.
   */
  @Test
  public void aPredictedLibraryIsHandedOverAsParquet() {
    final List<String> cmd = configuredSearch(true, true);
    assertEquals(abs(runWd.resolve("fragpipe-predicted-speclib.parquet")), valueOf("--spectral-library", cmd));
  }

  /**
   * From a prediction server, the folder its Parquet files go into: one per chunk of more than
   * 500,000 peptides, which FragDIA reads as one library.
   */
  @Test
  public void aServerPredictedLibraryIsHandedOverAsItsFolder() {
    final List<String> cmd = configuredSearch(true, false, true);
    assertEquals(abs(runWd.resolve("fragpipe-predicted-speclib")), valueOf("--spectral-library", cmd));
  }

  /**
   * The EmpLib this run builds goes over as the experiment's library.parquet, and its mod tag has
   * FragDIA localize the sites itself: no psm.tsv is named, though PTMProphet-rs's localization
   * is behind the EmpLib.
   */
  @Test
  public void theEmpLibThisRunBuildsIsHandedOverAsParquetWithoutPsmTsv() {
    final List<String> cmd = configuredSearch(false, true);
    assertEquals(abs(groupWd.resolve("library.parquet")), valueOf("--spectral-library", cmd));
    assertEquals("M:15.9949", valueOf("--mod-tag", cmd));
    for (String flag : REMOVED_SITE_FLAGS) {
      assertFalse(flag + " in " + cmd, cmd.contains(flag));
    }
  }

  /**
   * Without the Empirical Library step, an earlier run's library.tsv newer than its
   * library.parquet.
   */
  @Test
  public void anEarlierRunsNewerTsvIsHandedOverBeforeItsStaleParquet() throws Exception {
    Files.createDirectories(groupWd);
    writeAt(groupWd.resolve("library.parquet"), 0);
    writeAt(groupWd.resolve("library.tsv"), 60);
    final List<String> cmd = configuredSearch(false, false);
    assertEquals(abs(groupWd.resolve("library.tsv")), valueOf("--spectral-library", cmd));
  }

  /** FragDIA reads the digestion rule from the library, so no configured search states it. */
  @Test
  public void noConfiguredSearchStatesADigestionFlag() {
    for (boolean isPrediction : new boolean[] {true, false}) {
      final List<String> cmd = configuredSearch(isPrediction, true);
      for (String flag : DIGESTION_FLAGS) {
        assertFalse(flag + " in " + cmd, cmd.contains(flag));
      }
    }
  }

  /** The FASTA in the form the library metadata records it, as every library's footer does. */
  @Test
  public void aConfiguredSearchStatesTheFastaAsTheLibraryMetadataRecordsIt() {
    final List<String> cmd = configuredSearch(false, true);
    assertEquals(LibraryMeta.of(new MsfraggerParams(), FASTA).pairs().get("database_name"),
        valueOf("--protein-database", cmd));
    assertEquals(abs(Path.of("db.fasta")), valueOf("--protein-database", cmd));
  }

  // ── cross-run normalization ───────────────────────────────────────────

  /**
   * Cleared, {@code --normalization 0} goes among the global flags, before the mode and the
   * user's options, like every flag FragPipe states.
   */
  @Test
  public void clearedNormalizationStatesLevelZeroBeforeTheMode() {
    final List<String> twoPass = search(normalization(false, true), null);
    assertEquals("0", valueOf("--normalization", twoPass));
    final int at = twoPass.indexOf("--normalization");
    assertTrue(twoPass.toString(), twoPass.indexOf("--spectral-library") < at);
    assertTrue(twoPass.toString(), at < twoPass.indexOf("two-pass"));
    assertTrue(twoPass.toString(), at < twoPass.indexOf("--foo"));

    final List<String> onePass = search(normalization(false, false), null);
    assertEquals("0", valueOf("--normalization", onePass));
    assertTrue(onePass.toString(), onePass.indexOf("--normalization") < onePass.indexOf("--foo"));
  }

  /** Checked, FragDIA's own default level applies, so nothing is stated. */
  @Test
  public void checkedNormalizationStatesNothing() {
    for (boolean twoPass : new boolean[] {true, false}) {
      final List<String> cmd = search(normalization(true, twoPass), null);
      assertFalse(cmd.toString(), cmd.contains("--normalization"));
    }
  }

  /**
   * {@code report-from-parquet} refuses the flag, and its reports keep the normalization of the
   * search that wrote precursor.parquet, so a re-report never states it, whatever the box holds.
   */
  @Test
  public void reportFromParquetNeverStatesNormalization() {
    for (boolean normalization : new boolean[] {true, false}) {
      final List<String> cmd = CmdFragDia.reportFromParquetCommand("fragdia", null, 4,
          out.resolve("precursor.parquet"), "db.fasta", normalization(normalization, true),
          manifest);
      assertFalse(cmd.toString(), cmd.contains("--normalization"));
    }
  }

  // ── intensity mode ────────────────────────────────────────────────────

  /**
   * The intensity mode is always stated, the default included, so that FragDIA's
   * {@code FD_INTENSITY_MODE} variable never decides; before the mode, like every flag FragPipe
   * states.
   */
  @Test
  public void aSearchStatesTheIntensityMode() {
    assertEquals("blend", valueOf("--intensity-mode", search(plain(), null)));
    for (String mode : List.of(CmdFragDia.INTENSITY_MODE_MS2, CmdFragDia.INTENSITY_MODE_MS1)) {
      assertEquals(mode, valueOf("--intensity-mode", search(intensityMode(mode), null)));
    }

    final List<String> twoPass = search(settings(true, "", ""), null);
    assertTrue(twoPass.toString(), twoPass.indexOf("--intensity-mode") < twoPass.indexOf("two-pass"));
  }

  /** The panel's intensity mode overrides the parquet footer's, which a re-report would otherwise take. */
  @Test
  public void reportFromParquetStatesTheIntensityMode() {
    for (String mode : List.of(CmdFragDia.INTENSITY_MODE_BLEND, CmdFragDia.INTENSITY_MODE_MS2,
        CmdFragDia.INTENSITY_MODE_MS1)) {
      final List<String> cmd = CmdFragDia.reportFromParquetCommand("fragdia", null, 4,
          out.resolve("precursor.parquet"), "db.fasta", intensityMode(mode), manifest);
      assertEquals(mode, valueOf("--intensity-mode", cmd));
      assertTrue(cmd.toString(), cmd.indexOf("--intensity-mode") < cmd.indexOf("report-from-parquet"));
    }
  }

  /** The three switches the intensity mode replaced, which FragDIA now refuses, are never stated. */
  @Test
  public void noCommandStatesTheOldIntensitySwitches() {
    final List<String> searched = search(plain(), null);
    final List<String> reported = CmdFragDia.reportFromParquetCommand("fragdia", null, 4,
        out.resolve("precursor.parquet"), "db.fasta", plain(), manifest);
    for (String flag : List.of("--ms1-intensity", "--ms2-intensity", "--blend-intensity")) {
      assertFalse(flag + " in " + searched, searched.contains(flag));
      assertFalse(flag + " in " + reported, reported.contains(flag));
    }
  }

  /**
   * MaxLFQ is always stated, on or off, so that FragDIA's {@code FD_MAXLFQ} variable never
   * decides; before the mode, like every flag FragPipe states.
   */
  @Test
  public void aSearchStatesWhetherMaxLfqRuns() {
    final List<String> on = search(maxlfq(true), null);
    assertEquals("1", valueOf("--maxlfq", on));
    assertTrue(on.toString(), on.indexOf("--maxlfq") < on.indexOf("two-pass"));
    assertEquals("0", valueOf("--maxlfq", search(maxlfq(false), null)));
  }

  /** The panel's MaxLFQ overrides the parquet footer's, either way. */
  @Test
  public void reportFromParquetStatesWhetherMaxLfqRuns() {
    final Path parquet = out.resolve("precursor.parquet");
    for (boolean on : new boolean[] {true, false}) {
      final List<String> cmd = CmdFragDia.reportFromParquetCommand("fragdia", null, 4, parquet,
          "db.fasta", maxlfq(on), manifest);
      assertEquals(on ? "1" : "0", valueOf("--maxlfq", cmd));
      assertTrue(cmd.toString(), cmd.indexOf("--maxlfq") < cmd.indexOf("report-from-parquet"));
    }
  }

  /**
   * Whether the decoys are reported is always stated, on or off; before the mode, like every flag
   * FragPipe states.
   */
  @Test
  public void aSearchStatesWhetherDecoysAreReported() {
    final List<String> on = search(reportDecoys(true), null);
    assertEquals("1", valueOf("--include-decoys", on));
    assertTrue(on.toString(), on.indexOf("--include-decoys") < on.indexOf("two-pass"));
    assertEquals("0", valueOf("--include-decoys", search(reportDecoys(false), null)));
  }

  /**
   * The panel's "Include decoys in reports" is always stated, so the parquet footer's never
   * decides: 0 leaves out the decoys the search wrote, and 1 needs a search that wrote them.
   */
  @Test
  public void reportFromParquetStatesWhetherDecoysAreReported() {
    final Path parquet = out.resolve("precursor.parquet");
    for (boolean on : new boolean[] {true, false}) {
      final List<String> cmd = CmdFragDia.reportFromParquetCommand("fragdia", null, 4, parquet,
          "db.fasta", reportDecoys(on), manifest);
      assertEquals(on ? "1" : "0", valueOf("--include-decoys", cmd));
      assertTrue(cmd.toString(),
          cmd.indexOf("--include-decoys") < cmd.indexOf("report-from-parquet"));
    }
  }

  // ── report-from-parquet ───────────────────────────────────────────────

  @Test
  public void reportFromParquetStatesNoSearchFlag() {
    final Path parquet = out.resolve("precursor.parquet");
    final List<String> cmd = CmdFragDia.reportFromParquetCommand("fragdia", null, 4, parquet,
        "db.fasta", settings(true, "--foo 1", ""), manifest);
    assertEquals(List.of("report-from-parquet", abs(parquet)),
        cmd.subList(cmd.size() - 2, cmd.size()));
    assertEquals("4", valueOf("--num-threads", cmd));
    assertEquals(abs(Path.of("db.fasta")), valueOf("--protein-database", cmd));
    assertEquals("0.011", valueOf("--run-precursor-q", cmd));
    assertEquals("0.016", valueOf("--global-protein-q", cmd));
    for (String flag : List.of("--spectral-library", "--output-dir", "-l", "-o", "--cut", "--no-cut", "--sense",
        "--num-enzyme-termini", "--protein-inference", "--fragment-shift-decoys", "--pg-top-n", "two-pass", "--foo", "--ms1-tol")) {
      assertFalse(flag + " in " + cmd, cmd.contains(flag));
    }
  }

  /**
   * The site flags are always stated, so the parquet footer's own tag is never used unseen; without
   * a tag, {@code --mod-tag none} alone.
   */
  @Test
  public void reportFromParquetWithoutATagSaysNone() {
    final List<String> cmd = CmdFragDia.reportFromParquetCommand("fragdia", null, 4,
        out.resolve("precursor.parquet"), "db.fasta", plain(), manifest);
    assertEquals("none", valueOf("--mod-tag", cmd));
    for (String flag : List.of("--min-site-prob", "--site-localization", "--psmtsv")) {
      assertFalse(flag + " in " + cmd, cmd.contains(flag));
    }
  }

  /**
   * With a tag, the tag and its site probability, before the mode; FragDIA then reads the site
   * decisions the search wrote, so no psm.tsv, not even {@code none}, is named.
   */
  @Test
  public void reportFromParquetWithATagStatesItsSiteProbabilityAlone() {
    final Settings s = settings(false, "", "K:114.04293");
    final List<String> cmd = CmdFragDia.reportFromParquetCommand("fragdia", null, 4,
        out.resolve("precursor.parquet"), "db.fasta", s, manifest);
    assertEquals("K:114.04293", valueOf("--mod-tag", cmd));
    assertEquals("0.75", valueOf("--min-site-prob", cmd));
    assertTrue("every flag goes before the mode",
        cmd.indexOf("--min-site-prob") < cmd.indexOf("report-from-parquet"));
    for (String flag : REMOVED_SITE_FLAGS) {
      assertFalse(flag + " in " + cmd, cmd.contains(flag));
    }
  }

  // ── multiplexed DIA ───────────────────────────────────────────────────

  private static final List<String> PLEX_FLAGS = List.of("--light", "--medium", "--heavy",
      "--channel-normalization", "--channel-q");
  private static final String SILAC_LIGHT = "K0;R0";
  private static final String SILAC_MEDIUM = "K4.025107;R6.020129";
  private static final String SILAC_HEAVY = "K8.014199;R10.008269";

  /** Without multiplexed DIA nothing about channels is stated, even with labels left in the fields. */
  @Test
  public void aSearchWithoutMultiplexedDiaStatesNoChannelFlag() {
    final Settings labelsLeft = new Settings(10.0, 20.0, false, true, false, true, "",
        "", 0.75, "hard", 0.011, 0.012, 0.013, 0.014, 0.015, 0.016, CmdFragDia.INTENSITY_MODE_BLEND,
        true, false, false, false, SILAC_LIGHT, "", SILAC_HEAVY,
        CmdFragDia.CHANNEL_NORMALIZATION_FILE, 0.02);
    for (Settings s : List.of(plain(), labelsLeft)) {
      final List<String> cmd = search(s, null);
      for (String flag : PLEX_FLAGS) {
        assertFalse(flag + " in " + cmd, cmd.contains(flag));
      }
    }
  }

  /**
   * Each channel with labels, under FragDIA's own name for it, then how the channels are normalized
   * and their threshold: global flags, before {@code two-pass} and the user's options.
   */
  @Test
  public void aPlexSearchStatesEachChannelWithLabelsBeforeTheMode() {
    final List<String> cmd = search(plex(SILAC_LIGHT, "", SILAC_HEAVY), null);
    assertEquals(SILAC_LIGHT, valueOf("--light", cmd));
    assertFalse("a channel without labels is left out: " + cmd, cmd.contains("--medium"));
    assertEquals(SILAC_HEAVY, valueOf("--heavy", cmd));
    assertEquals("file", valueOf("--channel-normalization", cmd));
    assertEquals("0.02", valueOf("--channel-q", cmd));
    final int mode = cmd.indexOf("two-pass");
    assertTrue(cmd.toString(), mode > 0);
    for (String flag : List.of("--light", "--heavy", "--channel-normalization", "--channel-q")) {
      assertTrue(flag + " must come before two-pass in " + cmd, cmd.indexOf(flag) < mode);
    }
    assertEquals(List.of("--foo", "1"), cmd.subList(mode + 1, mode + 3));
  }

  @Test
  public void aPlexSearchStatesThreeChannelsInOrder() {
    final List<String> cmd = search(plex("nK140.0949630177", "nK144.1020624177",
        "nK148.1091618309"), null);
    final int at = cmd.indexOf("--light");
    assertEquals(List.of("--light", "nK140.0949630177", "--medium", "nK144.1020624177", "--heavy",
        "nK148.1091618309"), cmd.subList(at, at + 6));
  }

  /** With cross-run normalization cleared the quantities are raw: no channel normalization. */
  @Test
  public void channelNormalizationOnlyWithCrossRunNormalization() {
    final List<String> raw = search(plex(SILAC_LIGHT, "", SILAC_HEAVY, false, 0.011), null);
    assertEquals("0", valueOf("--normalization", raw));
    assertFalse(raw.toString(), raw.contains("--channel-normalization"));
    assertEquals("the threshold does not depend on it", "0.02", valueOf("--channel-q", raw));
  }

  /** FragDIA refuses a channel threshold when the run-specific precursor threshold is 1. */
  @Test
  public void noChannelThresholdWhenTheRunPrecursorThresholdIsOne() {
    final List<String> cmd = search(plex(SILAC_LIGHT, "", SILAC_HEAVY, true, 1.0), null);
    assertEquals("1.0", valueOf("--run-precursor-q", cmd));
    assertFalse(cmd.toString(), cmd.contains("--channel-q"));
    assertEquals(SILAC_LIGHT, valueOf("--light", cmd));
    assertEquals("file", valueOf("--channel-normalization", cmd));
  }

  /** report-from-parquet takes none of them: precursor.parquet keeps the search's channels. */
  @Test
  public void reportFromParquetStatesNoChannelFlag() {
    final List<String> cmd = CmdFragDia.reportFromParquetCommand("fragdia", null, 4,
        out.resolve("precursor.parquet"), "db.fasta",
        plex(SILAC_LIGHT, "K4.025107;R6.020129", SILAC_HEAVY), manifest);
    for (String flag : PLEX_FLAGS) {
      assertFalse(flag + " in " + cmd, cmd.contains(flag));
    }
  }

  @Test
  public void countsTheChannelsWithLabels() {
    assertEquals(0, plex("", "", "").plexChannelCount());
    assertEquals(1, plex("", "", SILAC_HEAVY).plexChannelCount());
    assertEquals(2, plex(SILAC_LIGHT, "", SILAC_HEAVY).plexChannelCount());
    assertEquals(3, plex(SILAC_LIGHT, "K4.025107;R6.020129", SILAC_HEAVY).plexChannelCount());
  }

  // ── the multiplexed DIA library ───────────────────────────────────────

  /**
   * A multiplexed DIA search is handed the EmpLib this run builds as it is, its precursors of every
   * channel, as a search without multiplexed DIA is: the search is the only step, and no
   * PlexDiaHelper runs. Its mod tag has FragDIA localize the sites of the channels itself.
   */
  @Test
  public void aPlexSearchIsHandedTheEmpLibAsItIs() {
    final List<ProcessBuilder> pbs = configure(false, true, true, "",
        plex(SILAC_LIGHT, "", SILAC_HEAVY), false);
    assertNotNull(errorsShown().toString(), pbs);
    assertEquals(1, pbs.size());
    final List<String> search = pbs.get(0).command();
    assertFalse(search.toString(), search.contains(PlexDiaHelper.class.getCanonicalName()));
    assertEquals(FragDia.getBinPath(), search.get(0));
    assertEquals(groupWd.toFile(), pbs.get(0).directory());
    assertEquals(abs(groupWd.resolve("library.parquet")), valueOf("--spectral-library", search));
    assertEquals(valueOf("--spectral-library", configuredSearch(false, true)),
        valueOf("--spectral-library", search));
    assertEquals(SILAC_LIGHT, valueOf("--light", search));
    assertFalse(search.toString(), search.contains("--medium"));
    assertEquals(SILAC_HEAVY, valueOf("--heavy", search));
    assertEquals("M:15.9949", valueOf("--mod-tag", search));
    for (String flag : REMOVED_SITE_FLAGS) {
      assertFalse(flag + " in " + search, search.contains(flag));
    }
  }

  /**
   * A prediction server's folder of Parquet files is handed to a multiplexed DIA search as it is,
   * as to a search without multiplexed DIA.
   */
  @Test
  public void aPlexSearchIsHandedTheServerPredictedLibrarysFolder() {
    final List<ProcessBuilder> pbs = configure(true, false, true, "",
        plex(SILAC_LIGHT, "", SILAC_HEAVY), false);
    assertNotNull(errorsShown().toString(), pbs);
    assertEquals(1, pbs.size());
    final List<String> search = pbs.get(0).command();
    assertEquals(FragDia.getBinPath(), search.get(0));
    assertEquals(abs(runWd.resolve("fragpipe-predicted-speclib")),
        valueOf("--spectral-library", search));
    assertEquals(valueOf("--spectral-library", configuredSearch(true, false, true)),
        valueOf("--spectral-library", search));
  }

  /** FragCast's one file is handed to a multiplexed DIA search as it is too. */
  @Test
  public void aPlexSearchIsHandedTheLocallyPredictedLibraryAsItIs() {
    final List<ProcessBuilder> pbs = configure(true, true, false, "",
        plex(SILAC_LIGHT, "", SILAC_HEAVY), false);
    assertNotNull(errorsShown().toString(), pbs);
    assertEquals(1, pbs.size());
    final List<String> search = pbs.get(0).command();
    assertEquals(FragDia.getBinPath(), search.get(0));
    assertEquals(abs(runWd.resolve("fragpipe-predicted-speclib.parquet")),
        valueOf("--spectral-library", search));
    assertEquals(valueOf("--spectral-library", configuredSearch(true, true, false)),
        valueOf("--spectral-library", search));
  }

  /** A library named on the panel is searched as it is, the search the only step. */
  @Test
  public void aLibraryNamedOnThePanelIsSearchedAsItIsUnderPlex() throws Exception {
    final Path lib = tmp.newFile("labelled.parquet").toPath();
    final List<ProcessBuilder> pbs = configure(false, true, true, lib.toString(),
        plex(SILAC_LIGHT, "", SILAC_HEAVY), false);
    assertNotNull(errorsShown().toString(), pbs);
    assertEquals(1, pbs.size());
    final List<String> search = pbs.get(0).command();
    assertEquals(abs(lib), valueOf("--spectral-library", search));
    assertEquals(SILAC_LIGHT, valueOf("--light", search));
  }

  /**
   * "Reuse existing precursor.parquet" searches nothing, so no channel flag is stated; nor is a
   * single channel refused, as none is passed.
   */
  @Test
  public void skipQuantStatesNoChannelFlag() throws Exception {
    final Path outputDir = Files.createDirectories(groupWd.resolve("dia-quant-output"));
    Files.writeString(outputDir.resolve("precursor.parquet"), "");
    Files.writeString(outputDir.resolve("site_localization.tsv"), "");
    final List<ProcessBuilder> pbs = configure(false, true, true, "",
        plex(SILAC_LIGHT, "", "", true, 0.011), true);
    assertNotNull(errorsShown().toString(), pbs);
    assertEquals(1, pbs.size());
    final List<String> cmd = pbs.get(0).command();
    assertTrue(cmd.toString(), cmd.contains("report-from-parquet"));
    for (String flag : PLEX_FLAGS) {
      assertFalse(flag + " in " + cmd, cmd.contains(flag));
    }
    assertEquals("M:15.9949", valueOf("--mod-tag", cmd));
  }

  @Test
  public void multiplexedDiaWithFewerThanTwoChannelsIsRefused() {
    for (Settings s : List.of(plex(SILAC_LIGHT, "", ""), plex("", "", ""))) {
      assertNull(configure(false, true, true, "", s, false));
      assertTrue(errorsShown().toString(),
          errorsShown().stream().anyMatch(m -> m.contains("fewer than two")));
    }
  }

  /**
   * FragDIA reads a TSV library too, so a multiplexed DIA search is handed an earlier run's TSV
   * EmpLib as it is.
   */
  @Test
  public void aPlexSearchIsHandedAnEarlierRunsTsvEmpLibAsItIs() throws Exception {
    Files.createDirectories(groupWd);
    Files.writeString(groupWd.resolve("library.tsv"), "");
    final List<ProcessBuilder> pbs = configure(false, true, false, "",
        plex(SILAC_LIGHT, "", SILAC_HEAVY), false);
    assertNotNull(errorsShown().toString(), pbs);
    assertEquals(1, pbs.size());
    final List<String> search = pbs.get(0).command();
    assertEquals(abs(groupWd.resolve("library.tsv")), valueOf("--spectral-library", search));
    assertEquals(SILAC_LIGHT, valueOf("--light", search));
  }

  /**
   * FragDIA needs any two channels, Light among them or not, so Medium and Heavy alone are searched
   * on the library this run builds, the EmpLib or the predicted library, as on one named on the
   * panel.
   */
  @Test
  public void aPlexSearchWithoutLightIsHandedTheLibraryThisRunBuilds() throws Exception {
    final Settings mediumAndHeavy = plex("", SILAC_MEDIUM, SILAC_HEAVY);
    for (boolean isPrediction : new boolean[] {false, true}) {
      final List<ProcessBuilder> pbs = configure(isPrediction, true, true, "", mediumAndHeavy,
          false);
      assertNotNull(errorsShown().toString(), pbs);
      assertEquals(1, pbs.size());
      final List<String> search = pbs.get(0).command();
      assertEquals(abs(isPrediction ? runWd.resolve("fragpipe-predicted-speclib.parquet")
          : groupWd.resolve("library.parquet")), valueOf("--spectral-library", search));
      assertFalse(search.toString(), search.contains("--light"));
      assertEquals(SILAC_MEDIUM, valueOf("--medium", search));
      assertEquals(SILAC_HEAVY, valueOf("--heavy", search));
    }

    final Path lib = tmp.newFile("medium.parquet").toPath();
    final List<ProcessBuilder> pbs = configure(false, true, true, lib.toString(), mediumAndHeavy,
        false);
    assertNotNull(errorsShown().toString(), pbs);
    assertEquals(1, pbs.size());
    final List<String> search = pbs.get(0).command();
    assertEquals(abs(lib), valueOf("--spectral-library", search));
    assertFalse(search.toString(), search.contains("--light"));
    assertEquals(SILAC_MEDIUM, valueOf("--medium", search));
  }

  /**
   * FragDIA reads labels on the C terminus, c or every site's *, as well as on the N terminus and
   * residues, so a C-terminal label is searched on the library this run builds, as on one named on
   * the panel.
   */
  @Test
  public void aCTerminalLabelIsSearchedOnTheLibraryThisRunBuilds() throws Exception {
    for (Settings s : List.of(plex("c0", "", "c4.008491"), plex(SILAC_LIGHT, "", "Kc8.014199"),
        plex("*0", "", SILAC_HEAVY))) {
      final List<ProcessBuilder> pbs = configure(false, true, true, "", s, false);
      assertNotNull(errorsShown().toString(), pbs);
      assertEquals(1, pbs.size());
      final List<String> search = pbs.get(0).command();
      assertEquals(abs(groupWd.resolve("library.parquet")), valueOf("--spectral-library", search));
      assertEquals(s.light(), valueOf("--light", search));
      assertEquals(s.heavy(), valueOf("--heavy", search));
    }

    final Path lib = tmp.newFile("o18.parquet").toPath();
    assertNotNull(errorsShown().toString(),
        configure(false, true, true, lib.toString(), plex("c0", "", "c4.008491"), false));
  }

  /**
   * A multiplexed DIA search of the predicted library, a prediction server's folder or FragCast's
   * file, is refused with "Use library decoys" before it runs: with "Keep decoys" its decoys are
   * predicted for every channel, and FragDIA refuses such a library whose own decoys are labelled as
   * another channel than the one it searches the library from. The EmpLib, which holds no decoys,
   * is searched with the box as it is.
   */
  @Test
  public void libraryDecoysAreRefusedForThePlexPredictedLibrary() {
    final boolean[][] predicted = {{true, false, true}, {true, true, false}};
    for (boolean[] l : predicted) {
      assertNull(configure(l[0], l[1], l[2], "", plex("M:15.9949", true), false));
      assertEquals(List.of(CmdFragDia.plexLibDecoysRefusal(true)), errorsShown());
    }

    final List<ProcessBuilder> pbs = configure(false, true, true, "", plex("M:15.9949", true), false);
    assertNotNull(errorsShown().toString(), pbs);
    final List<String> search = lastCommand(pbs);
    assertEquals(abs(groupWd.resolve("library.parquet")), valueOf("--spectral-library", search));
    assertTrue(search.toString(), search.contains("--lib-decoys"));
  }

  /** A library named on the panel is FragDIA's to judge: searched with its own decoys. */
  @Test
  public void libraryDecoysAreSearchedWithALibraryNamedOnThePanelUnderPlex() throws Exception {
    final Path lib = tmp.newFile("labelled.parquet").toPath();
    final List<ProcessBuilder> pbs = configure(false, true, true, lib.toString(),
        plex("M:15.9949", true), false);
    assertNotNull(errorsShown().toString(), pbs);
    final List<String> search = lastCommand(pbs);
    assertEquals(abs(lib), valueOf("--spectral-library", search));
    assertEquals(SILAC_LIGHT, valueOf("--light", search));
    assertTrue(search.toString(), search.contains("--lib-decoys"));
    assertEquals("rev_", valueOf("--decoy-prefix", search));
  }

  /** Without multiplexed DIA, the library this run builds is searched with its own decoys. */
  @Test
  public void libraryDecoysAreSearchedWithoutMultiplexedDia() {
    final List<ProcessBuilder> pbs = configure(false, true, true, "", libDecoys(true), false);
    assertNotNull(errorsShown().toString(), pbs);
    final List<String> search = lastCommand(pbs);
    assertEquals(abs(groupWd.resolve("library.parquet")), valueOf("--spectral-library", search));
    assertTrue(search.toString(), search.contains("--lib-decoys"));
    assertEquals(List.of(), errorsShown());
  }

  /** A re-report searches nothing, so "Use library decoys" refuses no multiplexed DIA re-report. */
  @Test
  public void libraryDecoysRefuseNoPlexReReport() throws Exception {
    final Path outputDir = Files.createDirectories(groupWd.resolve("dia-quant-output"));
    Files.writeString(outputDir.resolve("precursor.parquet"), "");
    // the mod tag's site decisions, which the search wrote
    Files.writeString(outputDir.resolve("site_localization.tsv"), "");
    final List<String> cmd = lastCommand(reReport(plex("M:15.9949", true)));
    assertTrue(cmd.toString(), cmd.contains("report-from-parquet"));
    assertFalse(cmd.toString(), cmd.contains("--lib-decoys"));
  }

  /**
   * The refusal names the box, why FragDIA refuses the library, and what to change: "Keep decoys",
   * as unchecking "Use library decoys" alone would leave the decoys in the library, searched as
   * targets. A headless run is told both workflow keys.
   */
  @Test
  public void thePlexLibDecoysRefusalSaysWhatToChange() {
    final String msg = CmdFragDia.plexLibDecoysRefusal(false);
    assertEquals("\"Use library decoys\" is checked in the FragDIA panel of the Quant tab, with "
        + "\"Multiplexed DIA\" and the predicted library, which holds precursors of several "
        + "channels, and with \"Keep decoys\" decoys of several channels too. FragDIA refuses such a "
        + "library when its own decoys are labelled as another channel than the one it searches the "
        + "library from.\nPlease uncheck \"Keep decoys\" under Predicted Library in the Library "
        + "Builder tab, which unchecks \"Use library decoys\" too, and FragDIA makes its own decoys.",
        msg);
    assertEquals(msg + "\nIn a headless run, set them in the workflow file instead: "
        + "pred-spec-lib.keep-decoys=false and fragdia.lib-decoys=false",
        CmdFragDia.plexLibDecoysRefusal(true));
  }

  /**
   * A mod tag that no modification searched in the MSFragger tab matches is refused for the EmpLib
   * this run builds, which a multiplexed DIA search is handed as it is: the same error with
   * "Multiplexed DIA" checked as without.
   */
  @Test
  public void aTagNoSearchedModMatchesIsRefusedForTheEmpLibUnderPlexToo() {
    assertNull(configure(false, true, true, "", settings(true, "--foo 1", "STY:79.96633"), false));
    final List<String> plain = errorsShown();
    assertEquals(plain.toString(), 1, plain.size());
    assertTrue(plain.get(0), plain.get(0).startsWith("No modification searched in the MSFragger "
        + "tab matches the target modification STY:79.96633: "));

    assertNull(configure(false, true, true, "", plex("STY:79.96633", false), false));
    assertEquals(plain, errorsShown());
  }

  // ── FragPipe's manifest and the MSstats input ─────────────────────────

  /**
   * Every search names FragPipe's manifest, from which FragDIA reads each input's data type, among
   * the global flags, before the mode and the user's options, like every flag FragPipe states:
   * with or without two-pass, the MSstats input or multiplexed DIA.
   */
  @Test
  public void everySearchNamesTheManifestBeforeTheMode() {
    for (Settings s : List.of(plain(), settings(false, "--foo 1", ""), msstats(true),
        msstats(false), plex(SILAC_LIGHT, "", SILAC_HEAVY))) {
      final List<String> cmd = search(s, null);
      assertEquals(cmd.toString(), abs(manifest), valueOf("--manifest", cmd));
      final int at = cmd.indexOf("--manifest");
      assertTrue(cmd.toString(), !s.twoPass() || at < cmd.indexOf("two-pass"));
      assertTrue(cmd.toString(), !cmd.contains("--foo") || at < cmd.indexOf("--foo"));
    }
  }

  /**
   * Checked, a search states {@code --msstats 1} among the global flags, before the mode and the
   * user's options, beside the manifest the MSstats input is written from.
   */
  @Test
  public void aCheckedMsstatsBoxStatesOneBeforeTheMode() {
    final List<String> cmd = search(msstats(true), null);
    assertEquals("1", valueOf("--msstats", cmd));
    assertEquals(abs(manifest), valueOf("--manifest", cmd));
    final int at = cmd.indexOf("--msstats");
    assertTrue(cmd.toString(), at < cmd.indexOf("two-pass"));
    assertTrue(cmd.toString(), at < cmd.indexOf("--foo"));
  }

  /**
   * Cleared, a search states {@code --msstats 0}, and still names the manifest, which FragDIA reads
   * the data types from.
   */
  @Test
  public void aClearedMsstatsBoxStatesZeroInASearch() {
    final List<String> cmd = search(msstats(false), null);
    assertEquals("0", valueOf("--msstats", cmd));
    assertEquals(abs(manifest), valueOf("--manifest", cmd));
    assertTrue(cmd.toString(), cmd.indexOf("--msstats") < cmd.indexOf("two-pass"));
  }

  /**
   * Every command states {@code --msstats} once, {@code 1} under "Generate MSstats input" without
   * multiplexed DIA and {@code 0} otherwise: never a path or {@code none}, the forms FragDIA no
   * longer takes.
   */
  @Test
  public void everyCommandStatesMsstatsOnceAsZeroOrOne() {
    final Path parquet = out.resolve("precursor.parquet");
    for (Settings s : List.of(plain(), msstats(true), msstats(false),
        plex(SILAC_LIGHT, "", SILAC_HEAVY))) {
      for (List<String> cmd : List.of(search(s, null), CmdFragDia.reportFromParquetCommand(
          "fragdia", null, 4, parquet, "db.fasta", s, manifest))) {
        assertEquals(cmd.toString(), 1, Collections.frequency(cmd, "--msstats"));
        assertEquals(cmd.toString(), s.writesMsstats() ? "1" : "0", valueOf("--msstats", cmd));
        assertTrue(cmd.toString(), Collections.frequency(cmd, "--manifest") <= 1);
      }
    }
  }

  /**
   * A re-report always states {@code --msstats}: {@code 1} with the manifest when checked, which
   * FragDIA writes the MSstats input from, and {@code 0} without it when cleared, so that the
   * manifest the parquet footer recorded never writes the files in the panel's place.
   */
  @Test
  public void reportFromParquetStatesOneWithTheManifestOrZeroWithout() {
    final Path parquet = out.resolve("precursor.parquet");
    final List<String> on = CmdFragDia.reportFromParquetCommand("fragdia", null, 4, parquet,
        "db.fasta", msstats(true), manifest);
    assertEquals("1", valueOf("--msstats", on));
    assertEquals(abs(manifest), valueOf("--manifest", on));
    assertTrue(on.toString(), on.indexOf("--msstats") < on.indexOf("report-from-parquet"));
    assertTrue(on.toString(), on.indexOf("--manifest") < on.indexOf("report-from-parquet"));

    final List<String> off = CmdFragDia.reportFromParquetCommand("fragdia", null, 4, parquet,
        "db.fasta", msstats(false), manifest);
    assertEquals("0", valueOf("--msstats", off));
    assertFalse(off.toString(), off.contains("--manifest"));
    assertFalse(off.toString(), off.contains(abs(manifest)));
    assertTrue(off.toString(), off.indexOf("--msstats") < off.indexOf("report-from-parquet"));
  }

  /**
   * A configured run names the manifest FragPipe saves in the work directory: a search whether or
   * not the box is checked, and a re-report with it checked.
   */
  @Test
  public void aConfiguredRunNamesTheWorkDirectorysManifest() throws Exception {
    final InputLcmsFile dia = new InputLcmsFile(dataFile("run.mzML"), "exp", null, "DIA");
    final Path manifestInWd = runWd.resolve("fragpipe-files.fp-manifest");
    for (boolean checked : new boolean[] {true, false}) {
      final CmdFragDia search = new CmdFragDia(true, runWd);
      assertTrue(errorsShown().toString(), configure(search, msstats(checked), false, dia));
      final List<String> searched = lastCommand(search);
      assertEquals(abs(manifestInWd), valueOf("--manifest", searched));
      assertEquals(checked ? "1" : "0", valueOf("--msstats", searched));
    }

    Files.createDirectories(groupWd.resolve("dia-quant-output"));
    Files.writeString(groupWd.resolve("dia-quant-output").resolve("precursor.parquet"), "");
    final CmdFragDia reReport = new CmdFragDia(true, runWd);
    assertTrue(errorsShown().toString(), configure(reReport, msstats(true), true, dia));
    final List<String> cmd = lastCommand(reReport);
    assertTrue(cmd.toString(), cmd.contains("report-from-parquet"));
    assertEquals(abs(manifestInWd), valueOf("--manifest", cmd));
    assertEquals("1", valueOf("--msstats", cmd));
  }

  /**
   * MSstats's Condition is each run's experiment, so a DIA file without one refuses the run, named
   * in the error; a file FragDIA never sees, typed DDA, may have none.
   */
  @Test
  public void aDiaFileWithoutAnExperimentRefusesTheMsstatsInput() {
    final Path noExperiment = dataFile("a.mzML");
    final Path dda = dataFile("dda.mzML");
    final InputLcmsFile[] files = {new InputLcmsFile(noExperiment, "", null, "DIA"),
        new InputLcmsFile(dataFile("b.mzML"), "exp", null, "DIA"),
        new InputLcmsFile(dda, "", null, "DDA")};

    assertFalse(configure(new CmdFragDia(true, runWd), msstats(true), false, files));
    final String error = String.join("\n", errorsShown());
    assertTrue(error, error.contains(noExperiment.toString()));
    assertFalse(error, error.contains(dda.toString()));
    assertFalse(error, error.contains("b.mzML"));
    assertTrue(error, error.contains("Generate MSstats input"));

    assertTrue("without the MSstats input the files run as they are: " + errorsShown(),
        configure(new CmdFragDia(true, runWd), msstats(false), false, files));
  }

  /** A re-report is refused too: its runs are those the files stand for. */
  @Test
  public void aReReportWithoutAnExperimentIsRefusedToo() {
    assertFalse(configure(new CmdFragDia(true, runWd), msstats(true), true,
        new InputLcmsFile(dataFile("a.mzML"), " ", null, "DIA-Quant")));
    assertTrue(errorsShown().toString(), String.join("\n", errorsShown()).contains("a.mzML"));
  }

  @Test
  public void onlyTheFilesFragDiaQuantifiesNeedAnExperiment() {
    final Path dia = Path.of("dia.mzML");
    final Path diaQuant = Path.of("quant.raw");
    final List<InputLcmsFile> files = List.of(new InputLcmsFile(dia, "", null, "DIA"),
        new InputLcmsFile(diaQuant, "", null, "DIA-Quant"),
        new InputLcmsFile(Path.of("named.mzML"), "exp", 1, "DIA"),
        new InputLcmsFile(Path.of("dda.mzML"), "", null, "DDA"),
        new InputLcmsFile(Path.of("ddaplus.mzML"), "", null, "DDA+"),
        new InputLcmsFile(Path.of("gpf.mzML"), "", null, "GPF-DIA"),
        new InputLcmsFile(Path.of("lib.mzML"), "", null, "DIA-Lib"));
    assertEquals(List.of(dia, diaQuant),
        CmdFragDia.filesWithoutExperiment(List.of(new LcmsFileGroup("", files))));
  }

  // ── the MSstats input under multiplexed DIA ───────────────────────────

  /**
   * FragDIA writes no MSstats input for multiplexed DIA channels, and refuses {@code --msstats 1}
   * in a search given channels, so a multiplexed DIA search states {@code 0}, even with the box
   * checked. It still names the manifest, as every search does.
   */
  @Test
  public void aPlexSearchStatesZeroWithTheBoxChecked() {
    final Settings s = plex(SILAC_LIGHT, "", SILAC_HEAVY);
    assertTrue("the box is checked", s.msstats());
    assertFalse(s.writesMsstats());
    final List<String> cmd = search(s, null);
    assertEquals(SILAC_LIGHT, valueOf("--light", cmd));
    assertEquals("0", valueOf("--msstats", cmd));
    assertEquals(abs(manifest), valueOf("--manifest", cmd));
  }

  /**
   * A re-report with "Multiplexed DIA" checked reads a multiplexed precursor.parquet, on which
   * FragDIA refuses {@code --msstats 1}: it states {@code 0}, which FragDIA takes there, and no
   * manifest, with the box checked too.
   */
  @Test
  public void aPlexReReportStatesZero() {
    final List<String> cmd = CmdFragDia.reportFromParquetCommand("fragdia", null, 4,
        out.resolve("precursor.parquet"), "db.fasta", plex(SILAC_LIGHT, "", SILAC_HEAVY),
        manifest);
    assertEquals("0", valueOf("--msstats", cmd));
    assertFalse(cmd.toString(), cmd.contains("--manifest"));
    assertTrue(cmd.toString(), cmd.indexOf("--msstats") < cmd.indexOf("report-from-parquet"));
  }

  /**
   * Configured with the box checked, a multiplexed DIA search and a re-report with
   * "Multiplexed DIA" checked state {@code 0}; a DIA file without an experiment refuses neither.
   */
  @Test
  public void aPlexRunStatesZeroAndNeedsNoExperiment() throws Exception {
    final InputLcmsFile noExperiment = new InputLcmsFile(dataFile("a.mzML"), "", null, "DIA");
    final Settings s = plex(SILAC_LIGHT, "", SILAC_HEAVY);
    final CmdFragDia search = new CmdFragDia(true, runWd);
    assertTrue(errorsShown().toString(), configure(search, s, false, noExperiment));
    final List<String> searched = lastCommand(search);
    assertEquals(FragDia.getBinPath(), searched.get(0));
    assertEquals(SILAC_LIGHT, valueOf("--light", searched));
    assertEquals("0", valueOf("--msstats", searched));

    final Path outputDir = Files.createDirectories(groupWd.resolve("dia-quant-output"));
    Files.writeString(outputDir.resolve("precursor.parquet"), "");
    // the mod tag's site decisions, which the search wrote
    Files.writeString(outputDir.resolve("site_localization.tsv"), "");
    final CmdFragDia reReport = new CmdFragDia(true, runWd);
    assertTrue(errorsShown().toString(), configure(reReport, s, true, noExperiment));
    final List<String> reported = lastCommand(reReport);
    assertTrue(reported.toString(), reported.contains("report-from-parquet"));
    assertEquals("0", valueOf("--msstats", reported));
    assertFalse(reported.toString(), reported.contains("--manifest"));
  }

  /**
   * An earlier run's MSstats input, DIA-NN's or FragDIA's, is deleted before a multiplexed DIA
   * search too, which writes none: first, before the search, the only other step.
   */
  @Test
  public void aPlexSearchDeletesAnEarlierMsstatsInputFirst() throws Exception {
    final Path outputDir = Files.createDirectories(groupWd.resolve("dia-quant-output"));
    touchAll(outputDir, List.of("msstats.csv", "msstats_ptm.csv"));
    final List<ProcessBuilder> pbs = configure(false, true, true, "",
        plex(SILAC_LIGHT, "", SILAC_HEAVY), false);
    assertNotNull(errorsShown().toString(), pbs);
    assertEquals(3, pbs.size());
    final List<String> deleted = pbs.subList(0, 2).stream()
        .map(pb -> pb.command().get(pb.command().size() - 1)).collect(Collectors.toList());
    assertEquals(List.of(abs(outputDir.resolve("msstats.csv")),
        abs(outputDir.resolve("msstats_ptm.csv"))), deleted);
    for (ProcessBuilder pb : pbs) {
      assertFalse(pb.command().toString(),
          pb.command().contains(PlexDiaHelper.class.getCanonicalName()));
    }
    assertEquals(FragDia.getBinPath(), pbs.get(2).command().get(0));
  }

  // ── DIA-Lib files ─────────────────────────────────────────────────────

  /**
   * Under two-pass library refinement, a search is given the DIA-Lib files beside the DIA files,
   * each as it is: a Thermo .raw is the .raw itself, never the _uncalibrated.mzML MSFragger writes,
   * read through MSFragger's Thermo reader, whose folder --lib-path names. DDA and GPF-DIA files are
   * never given. The run log has nothing to say.
   */
  @Test
  public void aTwoPassSearchIsGivenTheDiaLibFiles() {
    final Path thermo = Path.of("MSFragger-4.5", "ext", "thermo");
    final CmdFragDia cmd = new CmdFragDia(true, runWd);
    assertTrue(errorsShown().toString(), configure(cmd, settings(true, "", ""), false, thermo,
        new InputLcmsFile(dataFile("dia.raw"), "exp", null, "DIA"),
        new InputLcmsFile(dataFile("lib.raw"), "", null, "DIA-Lib"),
        new InputLcmsFile(dataFile("dda.mzML"), "", null, "DDA"),
        new InputLcmsFile(dataFile("boost.mzML"), "", null, "DIA-Lib"),
        new InputLcmsFile(dataFile("gpf.mzML"), "", null, "GPF-DIA")));
    final List<String> searched = lastCommand(cmd);
    final int mode = searched.indexOf("two-pass");
    assertTrue(searched.toString(), mode > 0);
    assertEquals(List.of(abs(dataFile("dia.raw")),
        abs(dataFile("lib.raw")), abs(dataFile("boost.mzML"))),
        searched.subList(mode + 1, searched.size()));
    assertEquals(abs(thermo), valueOf("--lib-path", searched));
    assertEquals("", cmd.diaLibNote());
  }

  /**
   * Without MSFragger's Thermo reader a .raw cannot be read, so the run is refused before it starts
   * rather than when FragDIA does.
   */
  @Test
  public void aRawNeedsTheThermoReader() {
    assertFalse(configure(new CmdFragDia(true, runWd), settings(true, "", ""), false,
        (Path) null, new InputLcmsFile(dataFile("dia.raw"), "exp", null, "DIA")));
    assertTrue(errorsShown().toString(),
        String.join("\n", errorsShown()).contains("MSFragger's Thermo reader"));
  }

  /**
   * Without two-pass library refinement FragDIA refuses a library-only input, so the search is
   * given the DIA files alone and the run goes on, with a note in the run log rather than an error.
   */
  @Test
  public void aSearchWithoutTwoPassLeavesTheDiaLibFilesOutAndSaysSo() {
    final Path dia = dataFile("dia.mzML");
    final CmdFragDia cmd = new CmdFragDia(true, runWd);
    assertTrue(errorsShown().toString(), configure(cmd, settings(false, "", ""), false,
        new InputLcmsFile(dia, "exp", null, "DIA"),
        new InputLcmsFile(dataFile("lib1.mzML"), "", null, "DIA-Lib"),
        new InputLcmsFile(dataFile("lib2.mzML"), "", null, "DIA-Lib")));
    final List<String> searched = lastCommand(cmd);
    assertFalse(searched.toString(), searched.contains("two-pass"));
    assertEquals(abs(dia), searched.get(searched.size() - 1));
    assertFalse(searched.toString(), searched.contains(abs(dataFile("lib1.mzML"))));
    assertFalse(searched.toString(), searched.contains(abs(dataFile("lib2.mzML"))));
    assertEquals("FragDIA two-pass is off, so the 2 DIA-Lib files are not searched by FragDIA.",
        cmd.diaLibNote());
    assertEquals(List.of(), errorsShown());
  }

  /**
   * Under multiplexed DIA, FragDIA refuses a library-only input too, so a multiplexed DIA search
   * is given the DIA files alone, two-pass or not, and the run log names "Multiplexed DIA".
   */
  @Test
  public void aPlexSearchLeavesTheDiaLibFilesOutAndSaysSo() {
    final Path dia = dataFile("dia.mzML");
    final Path lib = dataFile("lib.mzML");
    final Settings s = plex(SILAC_LIGHT, "", SILAC_HEAVY);
    assertTrue("two-pass is checked", s.twoPass());
    assertFalse(s.searchesDiaLib());
    final CmdFragDia cmd = new CmdFragDia(true, runWd);
    assertTrue(errorsShown().toString(), configure(cmd, s, false,
        new InputLcmsFile(dia, "exp", null, "DIA"), new InputLcmsFile(lib, "", null, "DIA-Lib")));
    final List<String> searched = lastCommand(cmd);
    assertEquals(SILAC_LIGHT, valueOf("--light", searched));
    assertTrue(searched.toString(), searched.contains("two-pass"));
    assertEquals(abs(dia), searched.get(searched.size() - 1));
    assertFalse(searched.toString(), searched.contains(abs(lib)));
    assertEquals("\"Multiplexed DIA\" is checked, so the DIA-Lib file is not searched by FragDIA.",
        cmd.diaLibNote());
  }

  /**
   * The note counts the DIA-Lib files and names what keeps them out: two-pass when it is off,
   * "Multiplexed DIA" checked or not, as that alone keeps them out, else "Multiplexed DIA".
   * Nothing when they are searched, or when there are none.
   */
  @Test
  public void theDiaLibNoteNamesWhatKeepsTheFilesOut() {
    final Settings twoPass = settings(true, "", "");
    final Settings onePass = settings(false, "", "");
    final Settings onePassPlex = new Settings(10.0, 20.0, false, false, false, true,
        "", "", 0.75, "hard", 0.011, 0.012, 0.013, 0.014, 0.015, 0.016,
        CmdFragDia.INTENSITY_MODE_BLEND, true, false, false, true, SILAC_LIGHT, "", SILAC_HEAVY,
        CmdFragDia.CHANNEL_NORMALIZATION_FILE, 0.02);
    assertTrue(twoPass.searchesDiaLib());
    assertEquals("", CmdFragDia.diaLibNote(twoPass, 3));
    assertEquals("", CmdFragDia.diaLibNote(onePass, 0));
    assertEquals("", CmdFragDia.diaLibNote(plex(SILAC_LIGHT, "", SILAC_HEAVY), 0));
    assertEquals("FragDIA two-pass is off, so the DIA-Lib file is not searched by FragDIA.",
        CmdFragDia.diaLibNote(onePass, 1));
    assertEquals("FragDIA two-pass is off, so the 2 DIA-Lib files are not searched by FragDIA.",
        CmdFragDia.diaLibNote(onePassPlex, 2));
    assertEquals("\"Multiplexed DIA\" is checked, so the 3 DIA-Lib files are not searched by FragDIA.",
        CmdFragDia.diaLibNote(plex(SILAC_LIGHT, "", SILAC_HEAVY), 3));
  }

  /** A re-report searches nothing, so the run log says nothing of the DIA-Lib files. */
  @Test
  public void aReReportSaysNothingOfTheDiaLibFiles() throws Exception {
    final Path outputDir = Files.createDirectories(groupWd.resolve("dia-quant-output"));
    Files.writeString(outputDir.resolve("precursor.parquet"), "");
    final CmdFragDia cmd = new CmdFragDia(true, runWd);
    assertTrue(errorsShown().toString(), configure(cmd, settings(false, "", ""), true,
        new InputLcmsFile(dataFile("dia.mzML"), "exp", null, "DIA"),
        new InputLcmsFile(dataFile("lib.mzML"), "", null, "DIA-Lib")));
    final List<String> reported = lastCommand(cmd);
    assertTrue(reported.toString(), reported.contains("report-from-parquet"));
    assertFalse(reported.toString(), reported.contains(abs(dataFile("lib.mzML"))));
    assertEquals("", cmd.diaLibNote());
  }

  /**
   * FragDIA runs only on a group with a DIA or DIA-Quant file: DIA-Lib files alone, which it would
   * search for the library and report none of, start no search, two-pass or not.
   */
  @Test
  public void diaLibFilesAloneStartNoSearch() {
    for (boolean twoPass : new boolean[] {true, false}) {
      final CmdFragDia cmd = new CmdFragDia(true, runWd);
      assertTrue(errorsShown().toString(), configure(cmd,
          settings(twoPass, "", ""), false,
          new InputLcmsFile(dataFile("lib1.mzML"), "", null, "DIA-Lib"),
          new InputLcmsFile(dataFile("lib2.mzML"), "", null, "DIA-Lib")));
      assertEquals(List.of(), cmd.getBuilderDescriptor().pbis);
    }
  }

  /**
   * FragDIA refuses two inputs of one run name, so the run names of the DIA-Lib files a two-pass
   * search is given are checked with the others'. Without two-pass, or under multiplexed DIA, a
   * DIA-Lib file is not given, but its manifest row still names the DIA file's run with another
   * data type, which FragDIA refuses too, so the run is refused either way, naming both files.
   */
  @Test
  public void aDiaLibFileNamedLikeADiaFileIsRefusedWithOrWithoutTwoPass() {
    final InputLcmsFile dia = new InputLcmsFile(
        tmp.getRoot().toPath().resolve("x").resolve("a.mzML"), "exp", null, "DIA");
    final InputLcmsFile lib = new InputLcmsFile(
        tmp.getRoot().toPath().resolve("y").resolve("a.raw"), "", null, "DIA-Lib");
    assertFalse(configure(new CmdFragDia(true, runWd), settings(true, "", ""), false,
        dia, lib));
    final String error = String.join("\n", errorsShown());
    assertTrue(error, error.contains("\"a\""));
    assertTrue(error, error.contains(lib.getPath().toString()));

    for (Settings s : List.of(settings(false, "", ""),
        plex(SILAC_LIGHT, "", SILAC_HEAVY))) {
      assertFalse(s.searchesDiaLib());
      assertFalse(configure(new CmdFragDia(true, runWd), s, false, dia, lib));
      final String typeError = String.join("\n", errorsShown());
      assertTrue(typeError, typeError.contains(dia.getPath() + " (DIA) and " + lib.getPath()
          + " (DIA-Lib) would both be run \"a\"."));
    }
  }

  /**
   * FragDIA takes a run's data type from every manifest row of its run name, the rows of files it
   * is not given included, so a DDA, DDA+ or GPF-DIA file named like a DIA file refuses the run,
   * naming both files; a DDA file of another name does not.
   */
  @Test
  public void aFileFragDiaIsNotGivenNamedLikeADiaFileIsRefused() {
    final InputLcmsFile dia = new InputLcmsFile(
        tmp.getRoot().toPath().resolve("x").resolve("a.mzML"), "exp", null, "DIA");
    for (String type : List.of("DDA", "DDA+", "GPF-DIA")) {
      final InputLcmsFile other = new InputLcmsFile(
          tmp.getRoot().toPath().resolve("y").resolve("a.raw"), "", null, type);
      assertFalse(type, configure(new CmdFragDia(true, runWd), settings(true, "", ""),
          false, dia, other));
      final String error = String.join("\n", errorsShown());
      assertTrue(error, error.contains(dia.getPath() + " (DIA) and " + other.getPath() + " ("
          + type + ") would both be run \"a\"."));
    }

    final CmdFragDia cmd = new CmdFragDia(true, runWd);
    assertTrue(errorsShown().toString(), configure(cmd, settings(true, "", ""), false,
        dia, new InputLcmsFile(tmp.getRoot().toPath().resolve("y").resolve("b.raw"), "", null,
            "DDA")));
    final List<String> searched = lastCommand(cmd);
    assertEquals(abs(dia.getPath()), searched.get(searched.size() - 1));
  }

  /**
   * A DIA-Lib file is never reported, so it needs no experiment for the MSstats input, even when
   * a two-pass search is given it.
   */
  @Test
  public void aDiaLibFileNeedsNoExperimentForTheMsstatsInput() {
    final Path lib = dataFile("lib.mzML");
    final CmdFragDia cmd = new CmdFragDia(true, runWd);
    assertTrue(errorsShown().toString(), configure(cmd, msstats(true), false,
        new InputLcmsFile(dataFile("a.mzML"), "exp", null, "DIA"),
        new InputLcmsFile(lib, "", null, "DIA-Lib")));
    final List<String> searched = lastCommand(cmd);
    assertEquals(abs(lib), searched.get(searched.size() - 1));
    assertEquals("1", valueOf("--msstats", searched));
  }

  /**
   * A search is given every file FragDIA quantifies, DIA and DIA-Quant, and a DIA-Lib file only
   * under two-pass library refinement without multiplexed DIA; DDA, DDA+ and GPF-DIA files never.
   */
  @Test
  public void aSearchIsGivenTheDiaLibFilesOnlyUnderTwoPassWithoutMultiplexedDia() {
    final InputLcmsFile lib = new InputLcmsFile(Path.of("lib.mzML"), "", null, "DIA-Lib");
    assertTrue(CmdFragDia.isSearchInput(lib, settings(true, "", "")));
    assertFalse(CmdFragDia.isSearchInput(lib, settings(false, "", "")));
    assertFalse(CmdFragDia.isSearchInput(lib, plex(SILAC_LIGHT, "", SILAC_HEAVY)));
    for (String type : List.of("DIA", "DIA-Quant")) {
      final InputLcmsFile f = new InputLcmsFile(Path.of("run.mzML"), "", null, type);
      assertTrue(type, CmdFragDia.isSearchInput(f, settings(false, "", "")));
      assertTrue(type, CmdFragDia.isSearchInput(f, plex(SILAC_LIGHT, "", SILAC_HEAVY)));
    }
    for (String type : List.of("DDA", "DDA+", "GPF-DIA")) {
      final InputLcmsFile f = new InputLcmsFile(Path.of("run.mzML"), "", null, type);
      assertFalse(type, CmdFragDia.isSearchInput(f, settings(true, "", "")));
    }
  }

  // ── FragDIA's own site localization ───────────────────────────────────

  /**
   * A mod tag has FragDIA localize the sites itself with every library: the EmpLib this run builds,
   * though PTMProphet-rs's localization is behind it, the predicted library, and a library named
   * on the panel. No psm.tsv and no switch is named, only the tag and its site probability, among
   * the global flags before the mode and the user's options.
   */
  @Test
  public void aTagHasFragDiaLocalizeTheSitesWithEveryLibrary() throws Exception {
    final Path named = tmp.newFile("named.parquet").toPath();
    for (List<ProcessBuilder> pbs : List.of(configure(false, true, true, "", tagged(), false),
        configure(true, true, true, "", tagged(), false),
        configure(false, true, true, named.toString(), tagged(), false))) {
      final List<String> cmd = lastCommand(pbs);
      assertEquals(cmd.toString(), "M:15.9949", valueOf("--mod-tag", cmd));
      assertEquals("0.75", valueOf("--min-site-prob", cmd));
      for (String flag : REMOVED_SITE_FLAGS) {
        assertFalse(flag + " in " + cmd, cmd.contains(flag));
      }
      assertTrue(cmd.toString(), cmd.indexOf("--min-site-prob") < cmd.indexOf("two-pass"));
      assertTrue(cmd.toString(), cmd.indexOf("--min-site-prob") < cmd.indexOf("--foo"));
    }
  }

  /**
   * A re-report with a mod tag places the sites from the site_localization.tsv the search wrote
   * beside precursor.parquet, so it is refused before it runs when there is none, as after a search
   * without a mod tag. With the table it goes ahead, and the table, which it reads, is not deleted
   * first.
   */
  @Test
  public void aReReportWithATagNeedsTheSearchsSiteDecisions() throws Exception {
    final Path outputDir = Files.createDirectories(groupWd.resolve("dia-quant-output"));
    Files.writeString(outputDir.resolve("precursor.parquet"), "");
    final Path table = outputDir.resolve("site_localization.tsv");

    assertNull(reReport(tagged()));
    assertEquals(List.of(CmdFragDia.noSiteLocalizationTableRefusal(table, true)), errorsShown());

    Files.writeString(table, "");
    final List<ProcessBuilder> pbs = reReport(tagged());
    assertNotNull(errorsShown().toString(), pbs);
    assertEquals("nothing is deleted first", 1, pbs.size());
    final List<String> cmd = pbs.get(0).command();
    assertTrue(cmd.toString(), cmd.contains("report-from-parquet"));
    assertEquals("M:15.9949", valueOf("--mod-tag", cmd));
    for (String flag : REMOVED_SITE_FLAGS) {
      assertFalse(flag + " in " + cmd, cmd.contains(flag));
    }
    assertTrue(Files.isRegularFile(table));
  }

  /** A re-report without a mod tag reads no site decisions, so it needs no table. */
  @Test
  public void aReReportWithoutATagNeedsNoSiteDecisions() throws Exception {
    final Path outputDir = Files.createDirectories(groupWd.resolve("dia-quant-output"));
    Files.writeString(outputDir.resolve("precursor.parquet"), "");
    final List<String> cmd = lastCommand(reReport(plain()));
    assertEquals("none", valueOf("--mod-tag", cmd));
  }

  /**
   * The refusal names the missing table, why it can be missing, and what to change; a headless run
   * is told the workflow keys. A table that is there refuses nothing.
   */
  @Test
  public void theNoSiteLocalizationTableRefusalSaysWhatToChange() throws Exception {
    final Path table = groupWd.resolve("dia-quant-output").resolve("site_localization.tsv");
    final String msg = CmdFragDia.noSiteLocalizationTableRefusal(table, true);
    assertEquals("\"Reuse existing precursor.parquet\" in the FragDIA panel writes the site reports of "
        + "the target modifications from the site localization the earlier FragDIA search wrote, but "
        + table + " does not exist: that search had no target modifications, or ran before FragDIA "
        + "localized the sites of every target modification itself.\nPlease uncheck \"Reuse existing "
        + "precursor.parquet\" to search again, or clear \"Target modifications\", in the FragDIA "
        + "panel of the Quant tab.\nIn a headless run, set it in the workflow file instead: "
        + "fragdia.skip-quant=false; or an empty fragdia.mod-tag", msg);
    assertFalse(CmdFragDia.noSiteLocalizationTableRefusal(table, false).contains("workflow file"));

    Files.createDirectories(table.getParent());
    Files.writeString(table, "");
    assertNull(CmdFragDia.noSiteLocalizationTableRefusal(table, true));
  }

  /**
   * A re-report of a parquet whose footer records another report format, or none, as one an older
   * FragDIA wrote, is refused before it runs; one in the format the pinned FragDIA reads goes ahead.
   * A file whose footer cannot be read, as an empty one, is left to FragDIA.
   */
  @Test
  public void aReReportOfAParquetInAnotherReportFormatIsRefused() throws Exception {
    final Path parquet = Files.createDirectories(groupWd.resolve("dia-quant-output"))
        .resolve("precursor.parquet");
    writeParquet(parquet, Map.of("report:format", "4"));
    assertNull(reReport(plain()));
    assertEquals(List.of(CmdFragDia.oldParquetRefusal(parquet, true)), errorsShown());

    writeParquet(parquet, Map.of("version", "0.10.0"));
    assertNull(reReport(plain()));
    assertEquals(List.of(CmdFragDia.oldParquetRefusal(parquet, true)), errorsShown());

    writeParquet(parquet, Map.of("report:format", CmdFragDia.REPORT_FORMAT));
    assertTrue(lastCommand(reReport(plain())).contains("report-from-parquet"));

    Files.writeString(parquet, "");
    assertNull(CmdFragDia.oldParquetRefusal(parquet, true));
  }

  /**
   * The refusal names the parquet, its format or the lack of one, the format FragDIA reads, and
   * what to change; a headless run is told the workflow key.
   */
  @Test
  public void theOldParquetRefusalSaysWhatToChange() throws Exception {
    final Path parquet = tmp.newFolder().toPath().resolve("precursor.parquet");
    writeParquet(parquet, Map.of("report:format", "4"));
    assertEquals("\"Reuse existing precursor.parquet\" in the FragDIA panel writes the reports again "
        + "from " + parquet + ", but another version of FragDIA wrote it: its report:format is 4, and "
        + "the FragDIA bundled with " + PROGRAM_TITLE + " reads format 5 only.\nPlease uncheck \"Reuse "
        + "existing precursor.parquet\" in the FragDIA panel of the Quant tab to search again.\nIn a "
        + "headless run, set it in the workflow file instead: fragdia.skip-quant=false",
        CmdFragDia.oldParquetRefusal(parquet, true));
    assertFalse(CmdFragDia.oldParquetRefusal(parquet, false).contains("workflow file"));

    writeParquet(parquet, Map.of());
    final String noFormat = CmdFragDia.oldParquetRefusal(parquet, false);
    assertTrue(noFormat, noFormat.contains("wrote it: its footer records no report:format, and"));
  }

  // ── flags FragDIA 0.12 renamed ────────────────────────────────────────

  /**
   * No command FragPipe builds states a flag under the name FragDIA 0.12 took from it: a search
   * states every renamed flag under its new name, and a re-report the three it takes.
   */
  @Test
  public void noCommandStatesAFlagUnderItsOldName() {
    final List<String> onePass = search(plain(), null);
    final List<String> twoPass = search(settings(true, "", "STY:79.96633"), null);
    final List<String> reReport = CmdFragDia.reportFromParquetCommand("fragdia", null, 4,
        out.resolve("precursor.parquet"), "db.fasta", reportDecoys(true), manifest);
    for (List<String> cmd : List.of(onePass, twoPass, reReport)) {
      for (CmdFragDia.RenamedFlag f : CmdFragDia.RENAMED_FLAGS) {
        assertFalse(f.oldName() + " in " + cmd, cmd.contains(f.oldName()));
        if (cmd != reReport) {
          assertTrue(f.newName() + " missing from " + cmd, cmd.contains(f.newName()));
        }
      }
    }
    for (String flag : List.of("--num-threads", "--protein-database", "--include-decoys")) {
      assertTrue(flag + " missing from " + reReport, reReport.contains(flag));
    }
  }

  /**
   * An old name among the user's options, or a removed flag, alone or with its value after
   * {@code =}, is refused: a renamed flag named with its new name and how FragPipe sets it, in the
   * order a search states them, then a removed one with why it is not needed. A flag whose name
   * only starts like one, and a new name, are not.
   */
  @Test
  public void theUsersOptionsRefuseAFlagUnderItsOldNameOrARemovedOne() {
    assertNull(CmdFragDia.oldFlagRefusal(null, true));
    assertNull(CmdFragDia.oldFlagRefusal("", true));
    assertNull(CmdFragDia.oldFlagRefusal("--lib-path x --lib-decoys --fasta-x 1 --threadsx 2 "
        + "--outx --report-decoys-x --output-dir y --num-threads 2 --protein-database z "
        + "--fragment-shift-decoys-x", true));

    assertEquals("\"Additional command-line options\" in the FragDIA panel of the Quant tab names a "
        + "flag FragDIA no longer takes:\n"
        + "--fasta: renamed in 0.12 to --protein-database, which " + PROGRAM_TITLE
        + " sets from the Database tab\n"
        + "Please remove it from \"Additional command-line options\".\n"
        + "In a headless run, edit fragdia.cmd-opts in the workflow file instead.",
        CmdFragDia.oldFlagRefusal("--foo 1 --fasta=db.fasta", true));

    assertEquals("\"Additional command-line options\" in the FragDIA panel of the Quant tab names a "
        + "flag FragDIA no longer takes:\n"
        + "--fragment-shift-decoys: removed in 0.13, as FragDIA now runs the modification-form "
        + "check itself, in every search but a multiplexed DIA one\n"
        + "Please remove it from \"Additional command-line options\".",
        CmdFragDia.oldFlagRefusal("--fragment-shift-decoys --foo 1", false));

    final String all = CmdFragDia.oldFlagRefusal("--fragment-shift-decoys=1 "
        + "--report-decoys 1 --fasta x --out o --lib=l --threads 4", false);
    assertEquals("\"Additional command-line options\" in the FragDIA panel of the Quant tab names "
        + "flags FragDIA no longer takes:\n"
        + "--threads: renamed in 0.12 to --num-threads, which " + PROGRAM_TITLE
        + " sets from Parallelism in the Workflow tab\n"
        + "--lib: renamed in 0.12 to --spectral-library, which " + PROGRAM_TITLE + " sets to the "
        + "library this run builds, or to the one in \"Spectral library (optional)\" in the "
        + "FragDIA panel\n"
        + "--out: renamed in 0.12 to --output-dir, which " + PROGRAM_TITLE
        + " sets to the group's dia-quant-output folder\n"
        + "--fasta: renamed in 0.12 to --protein-database, which " + PROGRAM_TITLE
        + " sets from the Database tab\n"
        + "--report-decoys: renamed in 0.12 to --include-decoys, which " + PROGRAM_TITLE
        + " sets from \"Include decoys in reports\" in the FragDIA panel\n"
        + "--fragment-shift-decoys: removed in 0.13, as FragDIA now runs the modification-form "
        + "check itself, in every search but a multiplexed DIA one\n"
        + "Please remove them from \"Additional command-line options\".", all);
  }

  /**
   * A search whose options name a flag by its old name, or a removed flag, is refused before it
   * runs; a re-report, which does not use the options, is not.
   */
  @Test
  public void aSearchWithAnOldNameInTheUsersOptionsIsRefused() throws Exception {
    assertNull(configure(false, false, true, "", settings(true, "--threads 8", ""), false));
    assertEquals(List.of(CmdFragDia.oldFlagRefusal("--threads 8", true)), errorsShown());
    assertNull(configure(false, false, true, "",
        settings(true, "--fragment-shift-decoys", ""), false));
    assertEquals(List.of(CmdFragDia.oldFlagRefusal("--fragment-shift-decoys", true)),
        errorsShown());

    Files.writeString(Files.createDirectories(groupWd.resolve("dia-quant-output"))
        .resolve("precursor.parquet"), "");
    final List<String> cmd = lastCommand(reReport(settings(true, "--threads 8", "")));
    assertFalse(cmd.toString(), cmd.contains("--threads"));
    final List<String> removed = lastCommand(reReport(settings(true, "--fragment-shift-decoys", "")));
    assertFalse(removed.toString(), removed.contains("--fragment-shift-decoys"));
  }

  // ── mod tags ──────────────────────────────────────────────────────────

  @Test
  public void acceptsTheTagsFragDiaAccepts() {
    for (String tag : new String[] {"STY:79.96633", "STY:79.96633,K:114.04293", "K:+114.0429",
        "C:57", "M:.5", " STY:79.96633 , K:114.04293 ", "STY:79.966,STY:79.9660", "N:-0.98",
        "STY: 79.96633", "STY:79.966,TSY:79.966", "S:1,SS:1"}) {
      assertNull(tag, CmdFragDia.modTagError(tag));
    }
  }

  @Test
  public void refusesTheTagsFragDiaRefuses() {
    for (String tag : new String[] {"", "STY", "STY:", ":79.966", "sty:79.966", "Sty:79.966",
        "STY:79.966,", ",STY:79.966", "UniMod:21", "STY:79.966, STY:79.966", "S:1e999",
        "STY 79.966", "n:42.0106", "STY :79.966"}) {
      assertNotNull(tag, CmdFragDia.modTagError(tag));
    }
  }

  @Test
  public void parsesEachTag() {
    assertEquals(List.of(new ModTag("STY", 79.96633), new ModTag("K", 114.04293)),
        CmdFragDia.parseModTags("STY:79.96633, K:114.04293"));
  }

  /** The default closed search: oxidized M, N-terminal acetyl, carbamidomethyl C. */
  @Test
  public void aTagMatchesAVariableOrFixedModOnOneOfItsResidues() {
    final MsfraggerParams params = new MsfraggerParams();
    assertEquals(List.of(), unmatched(params, "M:15.9949"));
    assertEquals(List.of(), unmatched(params, "C:57.02146"));
    assertEquals("one of the tag's residues is enough", List.of(), unmatched(params, "MW:15.9949"));
    assertEquals("not on another residue", List.of("S:15.9949"), unmatched(params, "S:15.9949"));
    assertEquals("a terminal mod is never a tag's", List.of("K:42.0106"),
        unmatched(params, "K:42.0106"));
    assertEquals(List.of("STY:79.96633"), unmatched(params, "STY:79.96633,M:15.9949"));
  }

  /**
   * On a residue with a fixed modification MSFragger reports a variable one, or a mass offset, as
   * one summed mass, and that sum is what the library annotates.
   */
  @Test
  public void aTagMatchesAFixedAndVariableSum() {
    final MsfraggerParams params = new MsfraggerParams();
    params.setVariableMods(List.of(new Mod(296.1848f, "C", true, 1)));
    assertEquals(List.of(), unmatched(params, "C:353.20626"));
    assertEquals("only on the residue with the fixed mass", List.of("K:353.20626"),
        unmatched(params, "K:353.20626"));
    params.getProps().setProp(MsfraggerParams.PROP_mass_offsets_detailed, "0(aa=);100(aa=)");
    assertEquals(List.of(), unmatched(params, "C:157.02146"));
  }

  @Test
  public void aTagMatchesWithin0Point01Da() {
    final MsfraggerParams params = new MsfraggerParams();
    assertEquals(List.of(), unmatched(params, "M:15.9849"));
    assertEquals(List.of(), unmatched(params, "M:16.0049"));
    assertEquals(List.of("M:16.0149"), unmatched(params, "M:16.0149"));
  }

  @Test
  public void aDisabledModMatchesNothing() {
    // The default parameters fill all 16 slots, phospho among the disabled ones.
    final MsfraggerParams params = new MsfraggerParams();
    params.setVariableMods(List.of(new Mod(15.9949f, "M", true, 3),
        new Mod(79.96633f, "STY", false, 3)));
    assertEquals(List.of("STY:79.96633"), unmatched(params, "STY:79.96633"));
    params.setVariableMods(List.of(new Mod(15.9949f, "M", true, 3),
        new Mod(79.96633f, "STY", true, 3)));
    assertEquals(List.of(), unmatched(params, "STY:79.96633"));
  }

  @Test
  public void aMassOffsetMatchesOnTheResiduesItIsAllowedOn() {
    final MsfraggerParams params = new MsfraggerParams();
    params.getProps().setProp(MsfraggerParams.PROP_mass_offsets_detailed, "0(aa=);79.96633(aa=);114.04293(aa=)");
    assertEquals("allowed on all", List.of(), unmatched(params, "STY:79.96633,K:114.04293"));
    params.getProps().setProp(MsfraggerParams.PROP_mass_offsets_detailed, "0(aa=);79.96633(aa=K);114.04293(aa=K)");
    assertEquals(List.of("STY:79.96633"), unmatched(params, "STY:79.96633,K:114.04293"));
  }

  private static List<String> unmatched(MsfraggerParams params, String tags) {
    return CmdFragDia.tagsWithoutSearchedMod(CmdFragDia.parseModTags(tags), params).stream()
        .map(t -> t.residues() + ":" + t.mass()).collect(Collectors.toList());
  }

  // ── run names ─────────────────────────────────────────────────────────

  @Test
  public void aRunIsNamedAfterItsFileWithoutFragPipesSuffix() {
    assertEquals("a", CmdFragDia.runLabel(Path.of("x", "a_uncalibrated.mzML")));
    assertEquals("b", CmdFragDia.runLabel(Path.of("b_calibrated.mzML")));
    assertEquals("c", CmdFragDia.runLabel(Path.of("c.d")));
    assertEquals("x.y", CmdFragDia.runLabel(Path.of("x.y.mzML")));
    assertEquals("d_uncalibrated_1", CmdFragDia.runLabel(Path.of("d_uncalibrated_1.mzML")));
  }

  @Test
  public void distinctRunNamesPass() {
    assertNull(CmdFragDia.runLabelError(List.of(Path.of("a.mzML"), Path.of("b.d"),
        Path.of("Combined_1.mzML"))));
  }

  @Test
  public void twoFilesWithOneRunNameAreRefused() {
    final String error = CmdFragDia.runLabelError(List.of(Path.of("x", "a_uncalibrated.mzML"),
        Path.of("y", "a.d")));
    assertNotNull(error);
    assertTrue(error, error.contains("\"a\""));
  }

  @Test
  public void aReservedRunNameIsRefused() {
    for (String name : new String[] {"Combined.mzML", "Combined Total_uncalibrated.mzML",
        "Combined Unique.d"}) {
      assertNotNull(name, CmdFragDia.runLabelError(List.of(Path.of(name))));
    }
  }

  /**
   * A run's data type comes from every Workflow file of its run name, so a file of another data
   * type refuses the run, a file FragDIA is not given included, named with each file and its data
   * type. DIA and DIA-Quant are two data types to FragDIA too.
   */
  @Test
  public void aRunWhoseFilesHaveDifferentDataTypesIsRefused() {
    final Path raw = Path.of("x", "a.raw");
    final Path other = Path.of("y", "a.d");
    for (String type : List.of("DIA-Lib", "DDA", "DDA+", "GPF-DIA", "DIA-Quant")) {
      final String error = CmdFragDia.runLabelTypeError(List.of(raw), List.of(new LcmsFileGroup(
          "", List.of(new InputLcmsFile(raw, "exp", null, "DIA"),
              new InputLcmsFile(other, "", null, type)))));
      assertNotNull(type, error);
      assertTrue(error, error.contains(raw + " (DIA) and " + other + " (" + type
          + ") would both be run \"a\"."));
      assertTrue(error, error.contains("Please rename one of the files:"));
    }
  }

  /**
   * The manifest lists the files of every group, so they all count, each named; and each run that
   * fails is a line of its own.
   */
  @Test
  public void everyFileOfARunIsNamedWhateverItsGroup() {
    final String error = CmdFragDia.runLabelTypeError(
        List.of(Path.of("x", "a.raw"), Path.of("x", "b.mzML")),
        List.of(new LcmsFileGroup("g1", List.of(new InputLcmsFile(Path.of("x", "a.raw"), "e1", null,
                "DIA"), new InputLcmsFile(Path.of("x", "b.mzML"), "e1", null, "DIA"))),
            new LcmsFileGroup("g2", List.of(new InputLcmsFile(Path.of("y", "a.mzML"), "", null,
                "DDA"), new InputLcmsFile(Path.of("z", "a.d"), "", null, "GPF-DIA"),
                new InputLcmsFile(Path.of("y", "b.raw"), "", null, "DIA-Lib")))));
    assertNotNull(error);
    assertTrue(error, error.contains(Path.of("x", "a.raw") + " (DIA), " + Path.of("y", "a.mzML")
        + " (DDA) and " + Path.of("z", "a.d") + " (GPF-DIA) would all be run \"a\".\n"));
    assertTrue(error, error.endsWith(Path.of("x", "b.mzML") + " (DIA) and " + Path.of("y", "b.raw")
        + " (DIA-Lib) would both be run \"b\"."));
    assertTrue(error, error.contains("Please rename one of the files in each line:"));
  }

  /**
   * Files of other names, the same file listed twice with one data type, its case ignored as FragDIA
   * ignores it, and files of one run name and different data types that no input has all pass.
   */
  @Test
  public void runsWithOneDataTypePass() {
    final List<LcmsFileGroup> workflow = List.of(new LcmsFileGroup("", List.of(
        new InputLcmsFile(Path.of("x", "a.raw"), "exp", null, "DIA"),
        new InputLcmsFile(Path.of("x", "a.raw"), "exp", null, "dia"),
        new InputLcmsFile(Path.of("y", "b.raw"), "", null, "DDA"),
        new InputLcmsFile(Path.of("c.mzML"), "", null, "DDA"),
        new InputLcmsFile(Path.of("z", "c.raw"), "", null, "GPF-DIA"))));
    assertNull(CmdFragDia.runLabelTypeError(List.of(Path.of("x", "a.raw")), workflow));
  }

  // ── files of an earlier run ───────────────────────────────────────────

  /**
   * DIA-NN's MSstats input too, which FragDIA writes again only when asked to, and the site files,
   * the site and multi-site ones, which it writes again only with a mod tag, matched by their exact
   * names, so no other file whose name starts with one; never the site localization decisions,
   * which a re-report reads.
   */
  @Test
  public void fragDiaDeletesDiannsAndFragReportersReportsAndOldSiteFiles() throws Exception {
    final Path dir = tmp.newFolder("dia-quant-output").toPath();
    final List<String> stale = List.of("abundance_protein_MS2quant_None.tsv",
        "combined_multi_site.tsv", "combined_site.tsv", "mbr_library.tsv", "msstats.csv",
        "msstats_ptm.csv", "report-lib.parquet", "report.parquet", "report.pr_matrix.tsv",
        "report.speclib", "report.tsv");
    final List<String> kept = List.of("combined_peptide.tsv", "combined_protein.tsv",
        "combined_glycosite.tsv", "combined_site_STY_79.96633.tsv", "combined_site.tsv.tmp",
        "combined_multi_site.tsv.tmp", "combined_multi_site_STY_79.96633.tsv",
        "pass_2_library.tsv", "precursor.parquet", "library.tsv", "report.log.txt",
        "abundance_notes.txt", "msstats_expected.csv", "MSstatsTMT_annotation.csv",
        "site_localization.tsv");
    touchAll(dir, stale);
    touchAll(dir, kept);
    Files.createDirectories(dir.resolve("report_dir.tsv"));

    assertEquals(stale, names(CmdFragDia.staleFilesBeforeFragDia(dir, null)));
  }

  /**
   * FragDIA's MSstats input too, which DIA-NN's own conversion writes later in the run, and its site
   * localization decisions. The site files, the site and multi-site ones, are matched by their exact
   * names.
   */
  @Test
  public void diannDeletesFragDiasReports() throws Exception {
    final Path dir = tmp.newFolder("dia-quant-output").toPath();
    final List<String> stale = List.of("combined_gene.tsv", "combined_multi_site.tsv",
        "combined_peptide.tsv", "combined_precursor.tsv", "combined_protein.tsv",
        "combined_site.tsv", "msstats.csv", "msstats_ptm.csv", "pass_2_library.tsv",
        "precursor.parquet", "site_localization.tsv");
    final List<String> kept = List.of("report.tsv", "report.parquet",
        "combined_peptide_label_quant.tsv", "combined_glycosite.tsv",
        "combined_site_STY_79.96633.tsv", "combined_site.tsv.tmp",
        "combined_multi_site.tsv.tmp", "combined_multi_site_STY_79.96633.tsv",
        "abundance_protein_MS2quant_None.tsv", "library.tsv");
    touchAll(dir, stale);
    touchAll(dir, kept);

    assertEquals(stale, names(CmdFragDia.staleFilesBeforeDiann(dir, null)));
  }

  /** A library put into the output folder is never deleted by the engine that searches it. */
  @Test
  public void theLibraryInUseIsNeverListed() throws Exception {
    final Path dir = tmp.newFolder("dia-quant-output").toPath();
    touchAll(dir, List.of("report.speclib", "report.tsv", "pass_2_library.tsv", "precursor.parquet"));

    assertEquals(List.of("report.tsv"), names(CmdFragDia.staleFilesBeforeFragDia(dir,
        dir.resolve("report.speclib").toString())));
    assertEquals(List.of("precursor.parquet"), names(CmdFragDia.staleFilesBeforeDiann(dir,
        dir.resolve("pass_2_library.tsv").toString())));
  }

  /**
   * Only files directly in the output folder are listed, so a plex-library folder an older run left
   * stays before either engine, and the files in it too.
   */
  @Test
  public void aPlexLibraryFolderAnOlderRunLeftIsNeverListed() throws Exception {
    final Path dir = tmp.newFolder("dia-quant-output").toPath();
    final Path plexLibrary = Files.createDirectories(dir.resolve("plex-library"));
    touchAll(plexLibrary, List.of("library.parquet", "report.parquet", "precursor.parquet"));
    touchAll(dir, List.of("report.tsv", "precursor.parquet", "library.tsv"));

    assertEquals(List.of(dir.resolve("report.tsv")), CmdFragDia.staleFilesBeforeFragDia(dir, null));
    assertEquals(List.of(dir.resolve("precursor.parquet")),
        CmdFragDia.staleFilesBeforeDiann(dir, dir.resolve("library.tsv").toString()));
    assertEquals(List.of(dir.resolve("precursor.parquet")),
        CmdFragDia.staleFilesBeforeDiann(dir, null));
  }

  @Test
  public void aMissingFolderListsNothing() {
    final Path dir = tmp.getRoot().toPath().resolve("missing");
    assertEquals(List.of(), CmdFragDia.staleFilesBeforeFragDia(dir, null));
    assertEquals(List.of(), CmdFragDia.staleFilesBeforeDiann(dir, ""));
  }

  private static void touchAll(Path dir, List<String> names) throws Exception {
    for (String name : names) {
      Files.writeString(dir.resolve(name), "");
    }
  }

  private static List<String> names(List<Path> files) {
    return files.stream().map(f -> f.getFileName().toString()).collect(Collectors.toList());
  }

  private static String abs(Path p) {
    return p.toAbsolutePath().normalize().toString();
  }

  private static String valueOf(String option, List<String> args) {
    final int i = args.indexOf(option);
    assertTrue(option + " missing from " + args, i >= 0 && i + 1 < args.size());
    return args.get(i + 1);
  }

  /** The FASTA a configured search is given, not normalized. */
  private static final String FASTA = Path.of("db", "..", "db.fasta").toString();

  /**
   * The FragDIA command a dry run configures for one experiment of one DIA file, in
   * {@link #groupWd}, with no library named on the panel, and sites asked for under a tag the
   * default search's oxidized M matches.
   *
   * @param isPrediction the Predicted Library step predicts a library in this run
   * @param isRunExpSpecLib the Empirical Library step builds the EmpLib in this run
   */
  private List<String> configuredSearch(boolean isPrediction, boolean isRunExpSpecLib) {
    return configuredSearch(isPrediction, true, isRunExpSpecLib);
  }

  /** @param isLocalPrediction FragCast predicts on this machine rather than a prediction server */
  private List<String> configuredSearch(boolean isPrediction, boolean isLocalPrediction,
      boolean isRunExpSpecLib) {
    final LcmsFileGroup group = new LcmsFileGroup(groupWd.getFileName().toString(), List.of(
        new InputLcmsFile(tmp.getRoot().toPath().resolve("data").resolve("run.mzML"), "exp", null, "DIA")));
    final CmdFragDia cmd = new CmdFragDia(true, runWd);
    shown.list.clear();
    assertTrue(errorsShown().toString(), cmd.configure(null, List.of(group), 4, "", isRunExpSpecLib,
        null, null, isPrediction, isLocalPrediction, "", FASTA, "rev_", new MsfraggerParams(),
        null, true, settings(false, "", "M:15.9949"), false, license));
    final List<List<String>> commands = cmd.getBuilderDescriptor().pbis.stream()
        .map(pbi -> pbi.pb.command()).collect(Collectors.toList());
    // no earlier report to delete first, so the search is the only command
    assertEquals(commands.toString(), 1, commands.size());
    assertEquals(FragDia.getBinPath(), commands.get(0).get(0));
    return commands.get(0);
  }

  /**
   * The steps a dry run configures for one experiment of one DIA file, in {@link #groupWd}, with
   * FragPipe run from a jar, or null when the run is refused.
   *
   * @param library the panel's "Spectral library (optional)", empty for the library this run builds
   */
  private List<ProcessBuilder> configure(boolean isPrediction, boolean isLocalPrediction,
      boolean isRunExpSpecLib, String library, Settings s, boolean skipQuant) {
    final LcmsFileGroup group = new LcmsFileGroup(groupWd.getFileName().toString(), List.of(
        new InputLcmsFile(tmp.getRoot().toPath().resolve("data").resolve("run.mzML"), "exp", null, "DIA")));
    final CmdFragDia cmd = new CmdFragDia(true, runWd);
    shown.list.clear();
    if (!cmd.configure(null, List.of(group), 4, library, isRunExpSpecLib, null, null,
        isPrediction, isLocalPrediction, "", FASTA, "rev_", new MsfraggerParams(),
        tmp.getRoot().toPath().resolve("fragpipe.jar"), true, s, skipQuant, license)) {
      return null;
    }
    return cmd.getBuilderDescriptor().pbis.stream().map(pbi -> pbi.pb).collect(Collectors.toList());
  }

  /**
   * The command a dry run configures for one experiment of one DIA file, in {@link #groupWd}, with
   * the EmpLib this run builds and FragPipe run from a jar; the run must be accepted.
   *
   * @param library the panel's "Spectral library (optional)", empty for the library this run builds
   */
  private CmdFragDia configured(boolean isPrediction, boolean isLocalPrediction, String library,
      Settings s, boolean skipQuant) {
    return configured(isPrediction, isLocalPrediction, "", library, s, skipQuant);
  }

  /**
   * As above, with the library the Predicted Library step saves.
   *
   * @param predictedLibraryPath the Predicted Library panel's "Save library as (optional)", empty
   *     for the work directory
   */
  private CmdFragDia configured(boolean isPrediction, boolean isLocalPrediction,
      String predictedLibraryPath, String library, Settings s, boolean skipQuant) {
    final LcmsFileGroup group = new LcmsFileGroup(groupWd.getFileName().toString(), List.of(
        new InputLcmsFile(dataFile("run.mzML"), "exp", null, "DIA")));
    final CmdFragDia cmd = new CmdFragDia(true, runWd);
    shown.list.clear();
    assertTrue(errorsShown().toString(), cmd.configure(null, List.of(group), 4, library, true,
        null, null, isPrediction, isLocalPrediction, predictedLibraryPath, FASTA, "rev_",
        new MsfraggerParams(), tmp.getRoot().toPath().resolve("fragpipe.jar"), true, s,
        skipQuant, license));
    return cmd;
  }

  /**
   * Configures a dry run of {@code files} as one experiment in {@link #groupWd}, with the EmpLib
   * this run builds, MSFragger searching the files and FragPipe run from a jar; whether it was
   * accepted.
   *
   * @param skipQuant re-report from the experiment's precursor.parquet instead of searching
   */
  private boolean configure(CmdFragDia cmd, Settings s, boolean skipQuant, InputLcmsFile... files) {
    return configure(cmd, s, skipQuant, null, files);
  }

  /** As above, with MSFragger's {@code ext/thermo} folder, or null for none. */
  private boolean configure(CmdFragDia cmd, Settings s, boolean skipQuant, Path extLibsThermo,
      InputLcmsFile... files) {
    shown.list.clear();
    final LcmsFileGroup group = new LcmsFileGroup(groupWd.getFileName().toString(), List.of(files));
    return cmd.configure(null, List.of(group), 4, "", true, null, extLibsThermo,
        false, true, "", FASTA, "rev_", new MsfraggerParams(),
        tmp.getRoot().toPath().resolve("fragpipe.jar"), true, s, skipQuant, license);
  }

  /**
   * The steps a dry run configures to re-report from the experiment's precursor.parquet in
   * {@link #groupWd}, with the EmpLib this run builds and FragPipe run from a jar, or null when the
   * run is refused.
   */
  private List<ProcessBuilder> reReport(Settings s) {
    final LcmsFileGroup group = new LcmsFileGroup(groupWd.getFileName().toString(), List.of(
        new InputLcmsFile(dataFile("run.mzML"), "exp", null, "DIA")));
    final CmdFragDia cmd = new CmdFragDia(true, runWd);
    shown.list.clear();
    if (!cmd.configure(null, List.of(group), 4, "", true, null, null, false, true, "", FASTA,
        "rev_", new MsfraggerParams(), tmp.getRoot().toPath().resolve("fragpipe.jar"),
        true, s, true, license)) {
      return null;
    }
    return cmd.getBuilderDescriptor().pbis.stream().map(pbi -> pbi.pb).collect(Collectors.toList());
  }

  /** The last command a configured run would start: FragDIA's, after any deletion. */
  private static List<String> lastCommand(CmdFragDia cmd) {
    final List<List<String>> commands = cmd.getBuilderDescriptor().pbis.stream()
        .map(pbi -> pbi.pb.command()).collect(Collectors.toList());
    assertFalse(commands.isEmpty());
    return commands.get(commands.size() - 1);
  }

  /** The last of the steps {@link #configure} returned, FragDIA's; they must not be null. */
  private List<String> lastCommand(List<ProcessBuilder> pbs) {
    assertNotNull(errorsShown().toString(), pbs);
    assertFalse(pbs.isEmpty());
    return pbs.get(pbs.size() - 1).command();
  }

  /** A spectral file under the temporary folder, which a dry run never opens. */
  private Path dataFile(String name) {
    return tmp.getRoot().toPath().resolve("data").resolve(name);
  }

  /** Writes {@code parquet} anew, one row, its footer holding {@code pairs}. */
  private static void writeParquet(Path parquet, Map<String, String> pairs) throws Exception {
    Files.deleteIfExists(parquet);
    final MessageType schema = MessageTypeParser.parseMessageType(
        "message arrow_schema {\n  required binary Precursor (STRING);\n}");
    try (ParquetWriter<Group> writer = ExampleParquetWriter.builder(new LocalOutputFile(parquet))
        .withConf(new PlainParquetConfiguration()).withType(schema).withExtraMetaData(pairs).build()) {
      writer.write(new SimpleGroupFactory(schema).newGroup().append("Precursor", "PEPTIDEK2"));
    }
  }

  /** Writes an empty file last modified {@code seconds} after a fixed instant. */
  private static void writeAt(Path file, long seconds) throws Exception {
    Files.writeString(file, "");
    Files.setLastModifiedTime(file, FileTime.from(Instant.parse("2026-01-01T00:00:00Z").plusSeconds(seconds)));
  }

  private List<String> errorsShown() {
    return shown.list.stream().filter(e -> e.getLevel() == Level.ERROR)
        .map(ILoggingEvent::getFormattedMessage).collect(Collectors.toList());
  }

  private static Logger cmdFragDiaLog() {
    return (Logger) LoggerFactory.getLogger(CmdFragDia.class);
  }
}
