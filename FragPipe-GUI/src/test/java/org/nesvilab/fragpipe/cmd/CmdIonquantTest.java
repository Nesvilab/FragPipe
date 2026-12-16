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
import static org.junit.Assert.assertNotEquals;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import ch.qos.logback.classic.Level;
import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;
import java.io.BufferedReader;
import java.nio.charset.StandardCharsets;
import java.nio.file.DirectoryStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.stream.Collectors;
import org.junit.After;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.fragpipe.cmd.CmdIonquant.UnmatchedLabelMass;
import org.nesvilab.fragpipe.messages.NoteConfigIonQuant;
import org.nesvilab.fragpipe.messages.NoteConfigStatics;
import org.nesvilab.fragpipe.tabs.TabWorkflow.InputDataType;
import org.nesvilab.fragpipe.tools.fragger.LegacyMassOffsets;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetSearch;
import org.nesvilab.fragpipe.tools.fragger.Mod;
import org.nesvilab.fragpipe.util.AppendToFile;
import org.nesvilab.fragpipe.util.MassOffsetUtils;
import org.nesvilab.utils.SwingUtils;
import org.slf4j.LoggerFactory;

public class CmdIonquantTest {

  /** The keys CmdIonquant reads from QuantPanelLabelfree, each left blank, so passed as no flag, unless a test sets it. */
  private static final List<String> PANEL_KEYS = Arrays.asList("mbr", "maxlfq", "requantify", "mztol", "imtol", "rttol",
      "mbrmincorr", "mbrrttol", "mbrimtol", "mbrtoprun", "ionfdr", "proteinfdr", "peptidefdr", "normalization", "minisotopes",
      "intensitymode", "minscans", "writeindex", "light", "medium", "heavy", "tp", "minfreq", "minions", "excludemods",
      "locprob", "uniqueness", "formula");

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Rule
  public NoteConfigStatics noteConfigStatics = new NoteConfigStatics();

  private final ListAppender<ILoggingEvent> logged = new ListAppender<>();
  private boolean wasHeadless;

  @Before
  public void headless() {
    wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    logged.start();
    swingUtilsLog().addAppender(logged);
  }

  @After
  public void restore() {
    swingUtilsLog().detachAppender(logged);
    Fragpipe.headless = wasHeadless;
  }

  /**
   * psm.tsv reports a site's whole mod mass, so a variable mod or mass offset on a fixed-mod site is reported summed with the
   * fixed mod, and IonQuant exits on a mass its --modlist lacks.
   */
  @Test
  public void modMassesHoldEveryVariableModAndOffsetSummedWithEachFixedSiteMass() {
    List<Mod> fixedMods = Arrays.asList(
        new Mod(57.02146f, "C (cysteine)", true, -1),
        new Mod(229.16293f, "K (lysine)", true, -1),
        new Mod(229.16293f, "N-Term Peptide", true, -1),
        new Mod(42.0106f, "N-Term Protein", true, -1),
        new Mod(0f, "G (glycine)", true, -1),
        new Mod(100f, "M (methionine)", false, -1));
    Set<Float> masses = CmdIonquant.modMasses(fixedMods, floats(15.9949f, 114.04293f), floats(-9.0367f), floats(10f));

    assertTrue("searched masses", masses.containsAll(floats(15.9949f, 114.04293f, -9.0367f, 10f, 57.02146f, 229.16293f, 42.0106f)));
    assertTrue("offset on carbamidomethyl C", masses.contains(57.02146f + -9.0367f));
    assertTrue("GG on TMT-K", masses.contains(229.16293f + 114.04293f));
    assertTrue("protein N-terminus", masses.contains(229.16293f + 42.0106f));
    assertTrue("protein N-terminus with a variable mod", masses.contains(229.16293f + 42.0106f + 15.9949f));
    assertTrue("extended amino acid with a variable mod", masses.contains(10f + 15.9949f));
    assertFalse("a disabled fixed mod", masses.contains(100f) || masses.contains(100f + 15.9949f));
  }

  @Test
  public void modMassesWithoutFixedModsAreTheSearchedMasses() {
    assertEquals(floats(15.9949f, -9.0367f),
        CmdIonquant.modMasses(Collections.emptyList(), floats(15.9949f), floats(-9.0367f), floats()));
  }

  @Test
  public void extendedAAFlagNeedsIonQuant1_12_5() {
    assertTrue(CmdIonquant.passExtendedAA(true, "1.12.5", false));
    assertTrue(CmdIonquant.passExtendedAA(true, "1.13.0", false));
    assertTrue(CmdIonquant.passExtendedAA(true, "2.0", false));
    assertFalse("IonQuant before 1.12.5 exits on --extended-aa", CmdIonquant.passExtendedAA(true, "1.12.4", false));
    assertFalse(CmdIonquant.passExtendedAA(true, "1.11.20", false));
    assertFalse(CmdIonquant.passExtendedAA(true, "N/A", false));
    assertFalse(CmdIonquant.passExtendedAA(true, null, false));
  }

  @Test
  public void extendedAAFlagOnlyWithExtendedAAsAndWithoutLabelling() {
    assertFalse(CmdIonquant.passExtendedAA(false, "1.12.5", false));
    assertFalse("IonQuant exits on --extended-aa with --light/--medium/--heavy", CmdIonquant.passExtendedAA(true, "1.12.5", true));
  }

  /** IonQuant reads each run's Experiment from the manifest FragPipe writes to the work dir before the tools run. */
  @Test
  public void mbrWithinTheSameExperimentPassesItsFlagAndTheManifestInTheWorkDir() {
    NoteConfigIonQuant.version = "1.12.7";
    final CmdIonquant cmd = new CmdIonquant(true, wd());

    assertTrue(errorsLogged().toString(), configure(cmd, panel(true, true), "a1.mzML", "b1.mzML"));

    final List<String> command = command(cmd);
    final List<String> expected = Arrays.asList("--mbrwithingroup", "1",
        "--manifest", wd().resolve("fragpipe-files.fp-manifest").toAbsolutePath().normalize().toString());
    assertNotEquals(command.toString(), -1, Collections.indexOfSubList(command, expected));
    assertEquals("--mbr 1 is passed too", "1", command.get(command.indexOf("--mbr") + 1));
  }

  /** IonQuant before 1.12.7 exits on unknown flags, so neither flag is passed unless MBR within the same Experiment is on. */
  @Test
  public void neitherFlagIsPassedWhenMbrWithinTheSameExperimentIsUnchecked() {
    NoteConfigIonQuant.version = "1.12.6";
    final CmdIonquant cmd = new CmdIonquant(true, wd());

    assertTrue(errorsLogged().toString(), configure(cmd, panel(true, false), "a1.mzML", "b1.mzML"));

    assertNoMbrWithinGroupFlags(command(cmd));
  }

  /** The box is greyed out without MBR but keeps its value, which then does not pass the flags. */
  @Test
  public void neitherFlagIsPassedWithoutMbr() {
    NoteConfigIonQuant.version = "1.12.7";
    final CmdIonquant cmd = new CmdIonquant(true, wd());

    assertTrue(errorsLogged().toString(), configure(cmd, panel(false, true), "a1.mzML", "b1.mzML"));

    assertNoMbrWithinGroupFlags(command(cmd));
  }

  /** Without MBR the greyed-out box has no effect, so it does not need IonQuant 1.12.7. */
  @Test
  public void anOlderIonQuantRunsWithTheBoxCheckedWithoutMbr() {
    NoteConfigIonQuant.version = "1.12.6";
    final CmdIonquant cmd = new CmdIonquant(true, wd());

    assertTrue(errorsLogged().toString(), configure(cmd, panel(false, true), "a1.mzML", "b1.mzML"));

    assertNoMbrWithinGroupFlags(command(cmd));
  }

  @Test
  public void mbrWithinTheSameExperimentNeedsIonQuant1_12_7() {
    assertTrue(CmdIonquant.supportsMbrWithinGroup("1.12.7"));
    assertTrue(CmdIonquant.supportsMbrWithinGroup("1.13.0"));
    assertTrue(CmdIonquant.supportsMbrWithinGroup("2.0"));
    assertFalse(CmdIonquant.supportsMbrWithinGroup("1.12.6"));
    assertFalse(CmdIonquant.supportsMbrWithinGroup("1.11.20"));
    assertFalse(CmdIonquant.supportsMbrWithinGroup("N/A"));
    assertFalse(CmdIonquant.supportsMbrWithinGroup(null));
  }

  /** Dropping the flag would take donor runs from every Experiment, so an older IonQuant stops the run instead. */
  @Test
  public void anOlderIonQuantStopsTheRunWithMbrWithinTheSameExperiment() {
    NoteConfigIonQuant.version = "1.12.6";

    assertFalse(configure(new CmdIonquant(true, wd()), panel(true, true), "a1.mzML", "b1.mzML"));

    assertEquals(1, errorsLogged().size());
    final String error = errorsLogged().get(0);
    assertTrue(error, error.contains("IonQuant 1.12.7 or newer") && error.contains("1.12.6"));
  }

  /** MBR needs at least two runs, so with one file it is turned off for the run instead of stopping the run. */
  @Test
  public void mbrIsTurnedOffForOneFileWithoutAnExperiment() {
    final CmdIonquant cmd = new CmdIonquant(true, wd());

    assertTrue(errorsLogged().toString(), configureWithoutExperiments(cmd, panel(true, false), "a1.mzML"));

    final List<String> command = command(cmd);
    assertEquals(command.toString(), "0", command.get(command.indexOf("--mbr") + 1));
  }

  @Test
  public void mbrIsTurnedOffForOneFileInAnExperiment() {
    final CmdIonquant cmd = new CmdIonquant(true, wd());

    assertTrue(errorsLogged().toString(), configure(cmd, panel(true, false), "a1.mzML"));

    final List<String> command = command(cmd);
    assertEquals(command.toString(), "0", command.get(command.indexOf("--mbr") + 1));
  }

  /** With MBR turned off for one file, the box has no effect, as without MBR, so it does not need IonQuant 1.12.7. */
  @Test
  public void anOlderIonQuantRunsOneFileWithMbrWithinTheSameExperimentChecked() {
    NoteConfigIonQuant.version = "1.12.6";
    final CmdIonquant cmd = new CmdIonquant(true, wd());

    assertTrue(errorsLogged().toString(), configure(cmd, panel(true, true), "a1.mzML"));

    assertNoMbrWithinGroupFlags(command(cmd));
  }

  /** MBR is not turned off for several files: without Experiments the run stops and says how to fix it. */
  @Test
  public void mbrStopsTheRunOfSeveralFilesWithoutExperiments() {
    assertFalse(configureWithoutExperiments(new CmdIonquant(true, wd()), panel(true, false), "a1.mzML", "b1.mzML"));

    assertEquals(1, errorsLogged().size());
    final String error = errorsLogged().get(0);
    assertTrue(error, error.contains("requires designating LCMS runs to experiments")
        && error.contains("uncheck 'Match between runs (MBR)' in the Quant tab"));
  }

  @Test
  public void globalPeptideFdrNeedsIonQuant1_16_2() {
    assertTrue(CmdIonquant.supportsGlobalPeptideFdr("1.16.2"));
    assertTrue(CmdIonquant.supportsGlobalPeptideFdr("1.17.0"));
    assertTrue(CmdIonquant.supportsGlobalPeptideFdr("2.0"));
    assertFalse("IonQuant before 1.16.2 exits on --globalpepfdr", CmdIonquant.supportsGlobalPeptideFdr("1.16.1"));
    assertFalse(CmdIonquant.supportsGlobalPeptideFdr("1.12.7"));
    assertFalse(CmdIonquant.supportsGlobalPeptideFdr("N/A"));
    assertFalse(CmdIonquant.supportsGlobalPeptideFdr(null));
  }

  /**
   * The label-free IonQuant filters the combined tables at the --pep of philosopher filter, the Peptide FDR of the FDR
   * filter and report panel, written as philosopher filter gets it.
   */
  @Test
  public void globalPeptideFdrIsThePepOfPhilosopherFilter() {
    NoteConfigIonQuant.version = "1.16.2";
    final double[] fdrs = {0.05, 0.001, 0.1};
    final String[] expected = {"0.05", "0.001", "0.1"};
    for (int i = 0; i < fdrs.length; ++i) {
      logged.list.clear();
      final CmdIonquant cmd = new CmdIonquant(true, wd());
      cmd.setPhilosopherFilter(true, fdrs[i]);

      assertTrue(errorsLogged().toString(), configure(cmd, panel(false, false), "a1.mzML", "b1.mzML"));

      assertGlobalPeptideFdr(expected[i], command(cmd));
    }
  }

  @Test
  public void theMs1LabelingIonQuantTakesGlobalPeptideFdr() {
    NoteConfigIonQuant.version = "1.16.2";
    final CmdIonquant cmd = new CmdIonquant(true, wd());
    cmd.setPhilosopherFilter(true, 0.01);

    assertTrue(errorsLogged().toString(), configure(cmd, labelingPanel("*436.2256", "*442.2633"), "a1.mzML", "b1.mzML"));

    assertGlobalPeptideFdr("0.01", command(cmd));
  }

  /** IonQuant before 1.16.2 exits on unknown flags, so it runs without the filter. */
  @Test
  public void anOlderIonQuantRunsWithoutGlobalPeptideFdr() {
    NoteConfigIonQuant.version = "1.16.1";
    final CmdIonquant cmd = new CmdIonquant(true, wd());
    cmd.setPhilosopherFilter(true, 0.05);

    assertTrue(errorsLogged().toString(), configure(cmd, panel(false, false), "a1.mzML", "b1.mzML"));

    assertFalse(command(cmd).toString(), command(cmd).contains("--globalpepfdr"));
  }

  /** The TMT IonQuants (MS1 and isobaric) are never given the philosopher filter, so they take no --globalpepfdr. */
  @Test
  public void theTmtIonQuantsRunWithoutGlobalPeptideFdr() {
    NoteConfigIonQuant.version = "1.16.2";
    final Inputs in = new Inputs(true, "a1.mzML", "b1.mzML");

    final CmdIonquant ms1 = new CmdIonquant(true, wd());
    assertTrue(errorsLogged().toString(), ms1.configure(null, null, null, Paths.get("IonQuant.jar"), 4, null, InputDataType.RegularMs,
        in.lcmsToPepxml, in.groupsToProtxml, 2, null, false, true, false, false, false, false));
    assertFalse(command(ms1).toString(), command(ms1).contains("--globalpepfdr"));

    final CmdIonquant isobaric = new CmdIonquant(true, wd());
    assertTrue(errorsLogged().toString(), isobaric.configure(null, null, null, Paths.get("IonQuant.jar"), 4, null, InputDataType.RegularMs,
        in.lcmsToPepxml, in.groupsToProtxml, 2, null, false, true, false, true, false, false, 20, "MS2", "tmt10", null, false,
        null, null, null, false));
    assertFalse(command(isobaric).toString(), command(isobaric).contains("--globalpepfdr"));
  }

  /**
   * A workflow can load a Peptide FDR outside the spin box's range. Philosopher filter takes one outside [0, 1] and
   * IonQuant does not, so IonQuant runs without --globalpepfdr.
   */
  @Test
  public void aPepIonQuantCannotTakeLeavesTheCombinedTablesUnfiltered() {
    NoteConfigIonQuant.version = "1.16.2";
    for (double fdr : new double[] {1.5, -0.01}) {
      logged.list.clear();
      final CmdIonquant cmd = new CmdIonquant(true, wd());
      cmd.setPhilosopherFilter(true, fdr);

      assertTrue(fdr + ": " + errorsLogged(), configure(cmd, panel(false, false), "a1.mzML", "b1.mzML"));

      assertFalse(fdr + ": " + command(cmd), command(cmd).contains("--globalpepfdr"));
    }
  }

  /** --pep 1 is in IonQuant's range: IonQuant takes it and leaves the combined tables unfiltered, as without the flag. */
  @Test
  public void aPepOfOneIsPassed() {
    NoteConfigIonQuant.version = "1.16.2";
    final CmdIonquant cmd = new CmdIonquant(true, wd());
    cmd.setPhilosopherFilter(true, 1);

    assertTrue(errorsLogged().toString(), configure(cmd, panel(false, false), "a1.mzML", "b1.mzML"));

    assertGlobalPeptideFdr("1", command(cmd));
  }

  /** --pep 0 is in IonQuant's range, as in Philosopher's: IonQuant keeps only the peptides at a q-value of 0. */
  @Test
  public void aPepOfZeroIsPassed() {
    NoteConfigIonQuant.version = "1.16.2";
    for (double fdr : new double[] {0.0, -0.0}) {
      logged.list.clear();
      final CmdIonquant cmd = new CmdIonquant(true, wd());
      cmd.setPhilosopherFilter(true, fdr);

      assertTrue(fdr + ": " + errorsLogged(), configure(cmd, panel(false, false), "a1.mzML", "b1.mzML"));

      assertGlobalPeptideFdr("0", command(cmd));
    }
  }

  /**
   * A run without the philosopher filter step (re-quantifying an older workspace) may have no peptide_target_decoy.parquet,
   * or one from another filter, so IonQuant runs without --globalpepfdr, whatever the Peptide FDR.
   */
  @Test
  public void aRunWithoutPhilosopherFilterRunsWithoutGlobalPeptideFdr() {
    NoteConfigIonQuant.version = "1.16.2";
    for (double fdr : new double[] {0.05, 0.01, 1.5}) {
      logged.list.clear();
      final CmdIonquant cmd = new CmdIonquant(true, wd());
      cmd.setPhilosopherFilter(false, fdr);

      assertTrue(fdr + ": " + errorsLogged(), configure(cmd, panel(false, false), "a1.mzML", "b1.mzML"));

      assertFalse(fdr + ": " + command(cmd), command(cmd).contains("--globalpepfdr"));
    }
  }

  /** IonQuant reads peptide_target_decoy.parquet with the Parquet and Hadoop jars of FragPipe, ahead of its own jar. */
  @Test
  public void theParquetReaderJarsAreOnIonQuantsClassPath() {
    NoteConfigIonQuant.version = "1.16.2";
    final CmdIonquant cmd = new CmdIonquant(true, wd());

    assertTrue(errorsLogged().toString(), configure(cmd, panel(false, false), "a1.mzML"));

    final List<String> command = command(cmd);
    final List<String> classPath = Arrays.asList(command.get(command.indexOf("-cp") + 1).replace("\"", "").split(java.io.File.pathSeparator));
    for (String pattern : ToolingUtils.PARQUET_READER_JARS) {
      final String prefix = pattern.substring("lib/".length(), pattern.indexOf('*'));
      assertTrue(pattern + " in " + classPath, classPath.stream().anyMatch(e -> Paths.get(e).getFileName().toString().startsWith(prefix)));
    }
    assertEquals(Paths.get("IonQuant.jar").toAbsolutePath().normalize().toString(), classPath.get(classPath.size() - 1));
  }

  /** diaTracer output takes the place of every .d typed DIA, GPF-DIA or DIA-Lib, and IonQuant cannot quantify it, MBR or not. */
  @Test
  public void diaTracerOutputStopsTheRun() {
    NoteConfigIonQuant.version = "1.12.7";

    assertFalse(configure(new CmdIonquant(true, wd()), panel(false, false), "a1.mzML", "b1_diatracer.mzML"));

    assertEquals(1, errorsLogged().size());
    final String error = errorsLogged().get(0);
    assertTrue(error, error.contains("does not support DIA-Umpire/diaTracer pseudo-MS/MS spectra") && error.contains("b1_diatracer.mzML"));
  }

  /** The IonQuant that extracts the intensities for TMT-Integrator is configured without the panel's values. */
  @Test
  public void diaTracerOutputStopsTheRunOfEveryIonQuant() {
    NoteConfigIonQuant.version = "1.12.7";

    assertFalse(configure(new CmdIonquant(true, wd()), null, "a1_diatracer.mzML"));

    assertEquals(1, errorsLogged().size());
    assertTrue(errorsLogged().get(0), errorsLogged().get(0).contains("a1_diatracer.mzML"));
  }

  /** IonQuant fails on a label mass its --modlist lacks, which used to happen after MSFragger and the other tools had finished. */
  @Test
  public void aLabelMassMissingFromTheModListStopsTheRun() {
    NoteConfigIonQuant.version = "1.12.7";

    assertFalse(configure(new CmdIonquant(true, wd()), labelingPanel("*436.2256", "*442.2633"), floats(57.02146f, 436.22565f), false, "a1.mzML"));

    assertEquals(1, errorsLogged().size());
    assertTrue(errorsLogged().get(0), errorsLogged().get(0).contains("heavy: 442.2633 (closest: 436.22565)"));
  }

  @Test
  public void labelMassesInTheModListPass() {
    NoteConfigIonQuant.version = "1.12.7";

    assertTrue(errorsLogged().toString(), configure(new CmdIonquant(true, wd()), labelingPanel("*436.2256", "*442.2633"), floats(57.02146f, 436.22565f, 442.2633f), false, "a1.mzML"));
  }

  /** The --modlist file keeps the masses already in it, so IonQuant can correct a label to a mass from an earlier run. */
  @Test
  public void aLabelMassAlreadyInTheModListFilePasses() throws Exception {
    NoteConfigIonQuant.version = "1.12.7";
    Files.write(wd().resolve(CmdIonquant.MOD_MASS_LIST_FILE), Arrays.asList("436.22565", "442.2633"));

    assertTrue(errorsLogged().toString(), configure(new CmdIonquant(true, wd()), labelingPanel("*436.2256", "*442.2633"), floats(57.02146f, 436.22565f), false, "a1.mzML"));
  }

  /** GlycoShepherd (via AppendFile) and MBG append masses to the --modlist file at run time, so it is incomplete before. */
  @Test
  public void noLabelCheckWhenMassesAreAppendedToTheModListLater() {
    NoteConfigIonQuant.version = "1.12.7";

    assertTrue(errorsLogged().toString(), configure(new CmdIonquant(true, wd()), labelingPanel("*436.2256", "*442.2633"), floats(57.02146f), true, "a1.mzML"));
  }

  /**
   * With "Prepare PSM tables for IonQuant", PTM-Shepherd writes its mass shifts into Assigned Modifications and lists them in
   * ptm-shepherd-output/ionquant_mod_masses.txt; IonQuant fails on an assigned mass more than 0.001 Da from every mass in its
   * --modlist. IonQuant writes that list when it is configured, so the append FragPipe runs between PTM-Shepherd and IonQuant
   * finds it, and adds the shifts the list lacks: one within 0.001 Da of a listed mass is not added. A resumed run configures
   * IonQuant again after the append, and the list keeps what was added.
   */
  @Test
  public void ptmShepherdsMassShiftsAreAppendedToTheModListIonQuantReads() throws Exception {
    NoteConfigIonQuant.version = "1.16.4";
    final Set<Float> searched = floats(57.02146f, 15.9949f);
    final CmdIonquant cmd = new CmdIonquant(true, wd());
    assertTrue(errorsLogged().toString(), configure(cmd, panel(false, false), searched, true, "a1.mzML"));
    final Path modList = wd().resolve(CmdIonquant.MOD_MASS_LIST_FILE);
    assertEquals(modList.toAbsolutePath().normalize().toString(), command(cmd).get(command(cmd).indexOf("--modlist") + 1));
    assertEquals(masses(15.9949f, 57.02146f), Files.readAllLines(modList));

    final Path shifts = wd().resolve(CmdPtmshepherd.IONQUANT_MOD_MASS_LIST);
    Files.createDirectories(shifts.getParent());
    Files.write(shifts, Arrays.asList("15.9953", "79.9663", "-17.0265"));
    final CmdAppendFile append = new CmdAppendFile(true, wd());
    assertTrue(append.configure(null, Paths.get("fragpipe.jar"), CmdIonquant.MOD_MASS_LIST_FILE, CmdPtmshepherd.IONQUANT_MOD_MASS_LIST));
    final List<String> appendCommand = append.getBuilderDescriptor().pbis.get(0).pb.command();
    final List<String> appendArgs = appendCommand.subList(appendCommand.indexOf(AppendToFile.class.getCanonicalName()) + 1, appendCommand.size());
    assertEquals(Arrays.asList(modList.toString(), shifts.toString()), appendArgs);
    AppendToFile.main(appendArgs.toArray(new String[0]));
    final List<String> appended = Arrays.asList("15.9949", "57.02146", "79.9663", "-17.0265");
    assertEquals(appended, Files.readAllLines(modList));

    assertTrue(errorsLogged().toString(), configure(new CmdIonquant(true, wd()), panel(false, false), searched, true, "a1.mzML"));
    assertEquals(appended, Files.readAllLines(modList));
  }

  /** Without --modlist (O-Pair), IonQuant takes the masses from psm.tsv. */
  @Test
  public void noLabelCheckWithoutModList() {
    NoteConfigIonQuant.version = "1.12.7";

    assertTrue(errorsLogged().toString(), configure(new CmdIonquant(true, wd()), labelingPanel("*436.2256", "*442.2633"), null, false, "a1.mzML"));
  }

  /** The labels are not passed to IonQuant without labeling. */
  @Test
  public void noLabelCheckWithoutLabeling() {
    NoteConfigIonQuant.version = "1.12.7";
    final Map<String, String> panel = labelingPanel("*436.2256", "*442.2633");
    panel.put("ionquant.use-labeling", "false");

    assertTrue(errorsLogged().toString(), configure(new CmdIonquant(true, wd()), panel, floats(57.02146f), false, "a1.mzML"));
  }

  /** The TMT hyperplexing labels are passed as --light, --medium, and --heavy too. */
  @Test
  public void aHyperplexingLabelMassMissingFromTheModListStopsTheRun() {
    NoteConfigIonQuant.version = "1.12.7";
    final CmdIonquant cmd = new CmdIonquant(true, wd());
    final Inputs in = new Inputs(true, "a1.mzML");

    assertFalse(cmd.configure(null, null, null, Paths.get("IonQuant.jar"), 4, null, InputDataType.RegularMs, in.lcmsToPepxml,
        in.groupsToProtxml, 2, floats(229.16293f, 8.014199f), false, true, false, true, false, false, 20, "MS2", "tmt10", null, false,
        "K0", null, "K8.014199;R10.008269", false));

    assertEquals(1, errorsLogged().size());
    assertTrue(errorsLogged().get(0), errorsLogged().get(0).contains("heavy: 10.008269 (closest: 8.014199)"));
  }

  @Test
  public void palHeavyProbeMissingFromMassOffsets() {
    // The heavy probe mass is not in the mass offsets, which makes IonQuant fail with "Failed to correct the modification mass 442.2633056640625. The closest theoretical mass is 436.22565".
    List<UnmatchedLabelMass> unmatched = CmdIonquant.findUnmatchedLabelMasses(labels("*436.2256", null, "*442.2633"), masses(57.02146f, 15.9949f, 436.22565f));
    assertEquals(1, unmatched.size());
    assertEquals("heavy", unmatched.get(0).label);
    assertEquals("442.2633", unmatched.get(0).mass);
    assertEquals("436.22565", unmatched.get(0).closest);

    String message = CmdIonquant.formatUnmatchedLabelMasses(unmatched);
    assertTrue(message, message.contains("heavy: 442.2633 (closest: 436.22565)"));
  }

  @Test
  public void palWithBothProbesInMassOffsets() {
    assertTrue(CmdIonquant.findUnmatchedLabelMasses(labels("*436.2256", null, "*442.2633"), masses(57.02146f, 15.9949f, 436.22565f, 442.2633f)).isEmpty());
  }

  @Test
  public void silac() {
    List<String> modMasses = masses(57.02146f, 15.9949f, 42.0106f, 4.025107f, 6.020129f, 8.014199f, 10.008269f);
    assertTrue(CmdIonquant.findUnmatchedLabelMasses(labels("K0;R0", "K4.025107;R6.020129", "K8.014199;R10.008269"), modMasses).isEmpty());

    modMasses.remove(String.valueOf(10.008269f));
    List<UnmatchedLabelMass> unmatched = CmdIonquant.findUnmatchedLabelMasses(labels("K0;R0", "K4.025107;R6.020129", "K8.014199;R10.008269"), modMasses);
    assertEquals(1, unmatched.size());
    assertEquals("heavy", unmatched.get(0).label);
    assertEquals("10.008269", unmatched.get(0).mass);
    assertEquals("8.014199", unmatched.get(0).closest);
  }

  @Test
  public void residuesSharingOneMass() {
    // Dimethyl labeling example from the tooltip: one mass for K and the N-terminus.
    assertTrue(CmdIonquant.findUnmatchedLabelMasses(labels("Kn28.0313", null, "Kn36.0757"), masses(28.0313f, 36.0757f)).isEmpty());

    List<UnmatchedLabelMass> unmatched = CmdIonquant.findUnmatchedLabelMasses(labels("Kn28.0313", null, "Kn36.0757"), masses(28.0313f));
    assertEquals(1, unmatched.size());
    assertEquals("36.0757", unmatched.get(0).mass);

    unmatched = CmdIonquant.findUnmatchedLabelMasses(labels("K28.0313;n28.0313", null, "K36.0757;n36.0757"), masses(28.0313f));
    assertEquals(1, unmatched.size()); // reported once, not once per residue
    assertEquals("36.0757", unmatched.get(0).mass);
  }

  @Test
  public void laterMassOverwritesEarlierMassForTheSameResidue() {
    // IonQuant keeps one mass per residue, so it never corrects the overwritten masses.
    assertTrue(CmdIonquant.findUnmatchedLabelMasses(labels("K0;R0", null, "K100.5;K8.014199;R10.008269"), masses(8.014199f, 10.008269f)).isEmpty());
    assertTrue(CmdIonquant.findUnmatchedLabelMasses(labels("n0;K0", null, "n28.0313;Kn36.0757"), masses(36.0757f)).isEmpty());
    assertTrue(CmdIonquant.findUnmatchedLabelMasses(labels(null, null, "C463.2366;*0"), masses(57.02146f)).isEmpty());

    // '*' is overwritten only for the residues listed after it.
    List<UnmatchedLabelMass> unmatched = CmdIonquant.findUnmatchedLabelMasses(labels(null, null, "*100.5;K8.014199"), masses(8.014199f));
    assertEquals(1, unmatched.size());
    assertEquals("100.5", unmatched.get(0).mass);
  }

  @Test
  public void reportsEveryUnmatchedLabel() {
    List<UnmatchedLabelMass> unmatched = CmdIonquant.findUnmatchedLabelMasses(labels("C463.2366", "C465.0", "C467.2529"), masses(57.02146f));
    assertEquals(3, unmatched.size());
    assertEquals(Arrays.asList("light", "medium", "heavy"), Arrays.asList(unmatched.get(0).label, unmatched.get(1).label, unmatched.get(2).label));
  }

  @Test
  public void toleranceMatchesIonQuant() {
    assertTrue(CmdIonquant.findUnmatchedLabelMasses(labels(null, null, "C100.0009"), masses(100f)).isEmpty());
    assertEquals(1, CmdIonquant.findUnmatchedLabelMasses(labels(null, null, "C100.0011"), masses(100f)).size());
    assertTrue(CmdIonquant.findUnmatchedLabelMasses(labels(null, null, "C99.9991"), masses(100f)).isEmpty());
    assertEquals(1, CmdIonquant.findUnmatchedLabelMasses(labels(null, null, "C99.9989"), masses(100f)).size());

    // IonQuant parses a label mass as float (100.001f is 100.00099945...), so it is within the tolerance.
    assertTrue(CmdIonquant.findUnmatchedLabelMasses(labels(null, null, "C100.001"), masses(100f)).isEmpty());
    // IonQuant parses the mass list file as double (100.001), so it is not within the tolerance.
    assertEquals(1, CmdIonquant.findUnmatchedLabelMasses(labels(null, null, "C100"), masses(100.001f)).size());
  }

  @Test
  public void zeroMassesAreUnmodified() {
    assertTrue(CmdIonquant.findUnmatchedLabelMasses(labels("K0;R0", null, "K0.0009"), masses()).isEmpty());
  }

  @Test
  public void emptyModMassList() {
    List<UnmatchedLabelMass> unmatched = CmdIonquant.findUnmatchedLabelMasses(labels(null, null, "K8.014199"), masses());
    assertEquals(1, unmatched.size());
    assertNull(unmatched.get(0).closest);
    assertTrue(CmdIonquant.formatUnmatchedLabelMasses(unmatched).contains("heavy: 8.014199\n"));
  }

  @Test
  public void malformedLabelsAreLeftToIonQuant() {
    assertTrue(CmdIonquant.findUnmatchedLabelMasses(labels("K8.0.1", "xyz", "K-"), masses(57.02146f)).isEmpty());
  }

  @Test
  public void shippedLabelingWorkflows() throws Exception {
    Path workflowDir = Paths.get("../workflows");
    if (!Files.isDirectory(workflowDir)) {
      workflowDir = Paths.get("workflows");
    }
    assertTrue("Cannot find the workflows directory from " + Paths.get("").toAbsolutePath(), Files.isDirectory(workflowDir));

    List<String> checked = new ArrayList<>();
    try (DirectoryStream<Path> ds = Files.newDirectoryStream(workflowDir, "*.workflow")) {
      for (Path path : ds) {
        Properties p = new Properties();
        try (BufferedReader reader = Files.newBufferedReader(path, StandardCharsets.UTF_8)) {
          p.load(reader);
        }
        if (!Boolean.parseBoolean(p.getProperty("ionquant.use-labeling", "false"))) {
          continue;
        }

        Map<String, String> labels = new LinkedHashMap<>();
        for (String label : Arrays.asList("light", "medium", "heavy")) {
          String v = p.getProperty("ionquant." + label, "");
          if (!v.trim().isEmpty()) {
            labels.put(label, v);
          }
        }

        List<UnmatchedLabelMass> unmatched = CmdIonquant.findUnmatchedLabelMasses(labels, CmdIonquant.modListMasses(modMassSet(p), tmp.getRoot().toPath().resolve("absent.txt")));
        assertTrue(path.getFileName() + ": " + (unmatched.isEmpty() ? "" : CmdIonquant.formatUnmatchedLabelMasses(unmatched)), unmatched.isEmpty());
        checked.add(path.getFileName().toString());
      }
    }

    assertTrue("Expected to check the shipped labeling workflows, but only checked " + checked, checked.contains("chemprot-PAL.workflow") && checked.contains("SILAC3.workflow"));
  }

  // Mirrors how FragpipeRun builds the mass list from TabMsfragger: CmdIonquant.modMasses(fixed mods, getVarModMassSet(), getMassOffsetSet(), getExtendedAAMassSet()).
  private static Set<Float> modMassSet(Properties props) throws Exception {
    Map<String, String> p = new HashMap<>();
    props.stringPropertyNames().forEach(k -> p.put(k, props.getProperty(k)));
    LegacyMassOffsets.migrateWorkflow(p); // as loading a workflow from an earlier FragPipe version does

    List<Mod> fixedMods = new ArrayList<>();
    for (String s : p.getOrDefault("msfragger.table.fix-mods", "").split(";")) {
      if (!s.trim().isEmpty()) {
        fixedMods.add(Mod.fromString(s.trim()));
      }
    }

    Set<Float> varModMasses = new TreeSet<>();
    for (String s : p.getOrDefault("msfragger.table.var-mods", "").split(";")) {
      if (s.trim().isEmpty()) {
        continue;
      }
      Mod mod = Mod.fromString(s.trim());
      if (mod.isEnabled && mod.sites != null && !mod.sites.trim().isEmpty() && Math.abs(mod.massDelta) > 0.01) {
        varModMasses.add(mod.massDelta);
      }
    }

    Set<Float> massOffsets = MassOffsetSearch.of(
        MassOffsetUtils.parseList(p.get("msfragger.mass_offsets_detailed")),
        Boolean.parseBoolean(p.get(LegacyMassOffsets.WORKFLOW_KEY_ADJUST)),
        MassOffsetSearch.residueFixedMods(fixedMods),
        LegacyMassOffsets.isOpenSearch(p.get("msfragger.precursor_mass_units"), p.getOrDefault("msfragger.precursor_mass_lower", ""), p.getOrDefault("msfragger.precursor_mass_upper", "")))
        .nonZeroMasses();

    Set<Float> extendedAAMasses = new TreeSet<>();
    String extendedAAs = p.getOrDefault("msfragger.extended_amino_acids", "").trim();
    if (!extendedAAs.isEmpty()) {
      for (String entry : extendedAAs.split(",\\s*")) {
        String[] parts = entry.split(":");
        if (parts.length >= 2 && Math.abs(Float.parseFloat(parts[1].trim())) > 0.01f) {
          extendedAAMasses.add(Float.parseFloat(parts[1].trim()));
        }
      }
    }

    return CmdIonquant.modMasses(fixedMods, varModMasses, massOffsets, extendedAAMasses);
  }

  private Path wd() {
    return tmp.getRoot().toPath();
  }

  /**
   * Configures label-free IonQuant on the files, as a dry run. A file whose name starts with "a" is in Experiment A, any other
   * in Experiment B.
   */
  private boolean configure(CmdIonquant cmd, Map<String, String> panel, String... fileNames) {
    return configure(cmd, panel, null, false, fileNames);
  }

  private boolean configure(CmdIonquant cmd, Map<String, String> panel, Set<Float> modMassSet, boolean modMassListAppendedLater, String... fileNames) {
    return configureInputs(cmd, panel, modMassSet, modMassListAppendedLater, new Inputs(true, fileNames));
  }

  /** Configures label-free IonQuant on the files, as a dry run, with no file in an Experiment. */
  private boolean configureWithoutExperiments(CmdIonquant cmd, Map<String, String> panel, String... fileNames) {
    return configureInputs(cmd, panel, null, false, new Inputs(false, fileNames));
  }

  private boolean configureInputs(CmdIonquant cmd, Map<String, String> panel, Set<Float> modMassSet, boolean modMassListAppendedLater, Inputs in) {
    return cmd.configure(null, null, null, Paths.get("IonQuant.jar"), 4, panel, InputDataType.RegularMs, in.lcmsToPepxml,
        in.groupsToProtxml, 2, modMassSet, modMassListAppendedLater, true, false, false, false, false);
  }

  /**
   * The LC-MS files and their Experiments: a file whose name starts with "a" is in Experiment A, any other in Experiment B.
   * Without Experiments, every file has a blank Experiment, and all files are in one group with a blank name.
   */
  private class Inputs {

    final Map<InputLcmsFile, List<Path>> lcmsToPepxml = new TreeMap<>();
    final Map<LcmsFileGroup, Path> groupsToProtxml = new TreeMap<>();

    Inputs(boolean withExperiments, String... fileNames) {
      final Map<String, List<InputLcmsFile>> experiments = new TreeMap<>();
      for (String fileName : fileNames) {
        final String experiment = !withExperiments ? "" : fileName.startsWith("a") ? "A" : "B";
        final InputLcmsFile f = new InputLcmsFile(wd().resolve(fileName), experiment, null, "DDA");
        lcmsToPepxml.put(f, Collections.singletonList(wd().resolve(experiment).resolve(fileName.replace(".mzML", ".pepXML"))));
        experiments.computeIfAbsent(experiment, e -> new ArrayList<>()).add(f);
      }
      experiments.forEach((name, files) -> groupsToProtxml.put(new LcmsFileGroup(name, files), wd().resolve("combined.prot.xml")));
    }
  }

  /** The DDA MS1 (IonQuant) panel's values with label-free quantification. */
  private static Map<String, String> panel(boolean mbr, boolean mbrWithinGroup) {
    final Map<String, String> m = new HashMap<>();
    for (String key : PANEL_KEYS) {
      m.put("ionquant." + key, "");
    }
    m.put("ionquant.use-labeling", "false");
    m.put("ionquant.mbr", mbr ? "1" : "0");
    m.put("ionquant.mbrwithingroup", mbrWithinGroup ? "1" : "0");
    return m;
  }

  /** The DDA MS1 (IonQuant) panel's values with labeling quantification. */
  private static Map<String, String> labelingPanel(String light, String heavy) {
    final Map<String, String> m = panel(false, false);
    m.put("ionquant.use-labeling", "true");
    m.put("ionquant.light", light);
    m.put("ionquant.heavy", heavy);
    return m;
  }

  private static Map<String, String> labels(String light, String medium, String heavy) {
    Map<String, String> m = new LinkedHashMap<>();
    if (light != null) {
      m.put("light", light);
    }
    if (medium != null) {
      m.put("medium", medium);
    }
    if (heavy != null) {
      m.put("heavy", heavy);
    }
    return m;
  }

  /** The --modlist lines FragPipe writes for the masses. */
  private static List<String> masses(float... masses) {
    List<String> lines = new ArrayList<>();
    for (float m : masses) {
      lines.add(String.valueOf(m));
    }
    return lines;
  }

  private static List<String> command(CmdIonquant cmd) {
    return cmd.getBuilderDescriptor().pbis.get(0).pb.command();
  }

  private static void assertGlobalPeptideFdr(String expected, List<String> command) {
    assertEquals(command.toString(), 1, Collections.frequency(command, "--globalpepfdr"));
    assertEquals(command.toString(), expected, command.get(command.indexOf("--globalpepfdr") + 1));
  }

  private static void assertNoMbrWithinGroupFlags(List<String> command) {
    assertFalse(command.toString(), command.contains("--mbrwithingroup"));
    assertFalse(command.toString(), command.contains("--manifest"));
  }

  private List<String> errorsLogged() {
    return logged.list.stream().filter(e -> e.getLevel() == Level.ERROR)
        .map(ILoggingEvent::getFormattedMessage).collect(Collectors.toList());
  }

  private static Logger swingUtilsLog() {
    return (Logger) LoggerFactory.getLogger(SwingUtils.class);
  }

  private static Set<Float> floats(Float... values) {
    return new TreeSet<>(Arrays.asList(values));
  }
}
