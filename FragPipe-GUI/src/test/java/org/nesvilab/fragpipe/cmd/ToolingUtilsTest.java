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

import java.io.File;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.stream.Stream;
import org.junit.After;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.Version;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.fragpipe.messages.MissingAssetsException;
import org.nesvilab.fragpipe.tools.diann.PlexDiaHelper;

public class ToolingUtilsTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private boolean wasHeadless;

  @Before
  public void setUp() {
    wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
  }

  @After
  public void restore() {
    Fragpipe.headless = wasHeadless;
  }

  /** MSBooster, the DIA-NN report steps and the SDRF table all read FragPipe's own copy of unimod.obo. */
  @Test
  public void unimodOboIsFragpipesCopyInResources() throws Exception {
    assertEquals(FragpipeLocations.get().getDirResources().resolve("unimod/unimod.obo"),
        ToolingUtils.getUnimodOboPath(ToolingUtils.UNIMOD_OBO));
  }

  /** As in IonQuant's MSstats output, a folder name ending in _<digits> is split at its last underscore. */
  @Test
  public void aFolderEndingInDigitsIsTheConditionAndReplicate() {
    assertConditionReplicate("WT_day1_1", "WT_day1", "1");
    assertConditionReplicate("WT_day1_2", "WT_day1", "2");
    assertConditionReplicate("day_7", "day", "7");
    assertConditionReplicate("exp_3", "exp", "3");
    assertConditionReplicate("A_2", "A", "2");
    assertConditionReplicate("A_1", "A", "1");
    assertConditionReplicate("__1", "_", "1");
  }

  /** The replicate is written as the folder name has it, as IonQuant writes the BioReplicate. */
  @Test
  public void theReplicateKeepsItsLeadingZeros() {
    assertConditionReplicate("WT_01", "WT", "01");
  }

  /** A folder name that does not end in _<digits> is the condition, with replicate 1. */
  @Test
  public void anyOtherFolderIsTheConditionWithReplicate1() {
    assertConditionReplicate("A", "A", "1");
    assertConditionReplicate("_", "_", "1");
  }

  /**
   * An isobaric sample's condition and replicate, which experiment_annotation.tsv and MSstatsTMT_annotation.csv share.
   * MSstatsTMT_annotation.csv had condition 1 for WT_1, and none for a name without exactly one underscore.
   */
  @Test
  public void anIsobaricSampleNameGivesTheConditionAndReplicate() {
    assertIsobaric("plex1_WT_2", "WT", "2");
    assertIsobaric("WT_2", "WT", "2");
    assertIsobaric("WT_02", "WT", "2");
    assertIsobaric("S1_WT", "WT", "1");
    assertIsobaric("plex1_S1_WT", "WT", "1");
    assertIsobaric("sample-01", "sample-01", "1");
    assertIsobaric("a_b_c_1", "a_b_c_1", "1");
  }

  private static void assertIsobaric(String sample, String condition, String replicate) {
    final ToolingUtils.ConditionReplicate actual = ToolingUtils.isobaricConditionReplicate(sample);
    assertEquals("condition of " + sample, condition, actual.condition());
    assertEquals("replicate of " + sample, replicate, actual.replicate());
  }

  /** IonQuant's rows: the folder name is the sample and the sample_name, and gives the condition and replicate. */
  @Test
  public void ionquantRowsTakeTheConditionAndReplicateFromTheFolderName() throws Exception {
    final Path wd = tmp.newFolder("wd").toPath();
    final InputLcmsFile wtDay1Rep1 = input("run1.mzML", "WT_day1", 1, "DDA");
    final InputLcmsFile wtDay1Rep2 = input("run2.mzML", "WT_day1_2", null, "DDA");
    final InputLcmsFile day7 = input("run3.mzML", "day_7", null, "DDA");
    final InputLcmsFile blankRep3 = input("run4.mzML", "", 3, "DDA");
    final InputLcmsFile a = input("run5.mzML", "A", null, "DDA");
    final InputLcmsFile wt01 = input("run6.mzML", "WT_01", null, "DDA");

    ToolingUtils.generateLFQExperimentAnnotation(wd, 0, groups(wtDay1Rep1, wtDay1Rep2, day7, blankRep3, a, wt01));

    assertEquals(Arrays.asList(
        "file\tsample\tsample_name\tcondition\treplicate",
        a.getPath().toAbsolutePath() + "\tA\tA\tA\t1",
        wt01.getPath().toAbsolutePath() + "\tWT_01\tWT_01\tWT\t01",
        wtDay1Rep1.getPath().toAbsolutePath() + "\tWT_day1_1\tWT_day1_1\tWT_day1\t1",
        wtDay1Rep2.getPath().toAbsolutePath() + "\tWT_day1_2\tWT_day1_2\tWT_day1\t2",
        day7.getPath().toAbsolutePath() + "\tday_7\tday_7\tday\t7",
        blankRep3.getPath().toAbsolutePath() + "\texp_3\texp_3\texp\t3"),
        Files.readAllLines(wd.resolve("experiment_annotation.tsv")));
  }

  /**
   * DIA-NN's, FragDIA's and Skyline's rows: the file is the sample, the folder name is the sample_name
   * and gives the condition and replicate by the same rule. The GPF-DIA and DDA runs are still left out.
   */
  @Test
  public void diaRowsTakeTheConditionAndReplicateFromTheFolderName() throws Exception {
    final Path wd = tmp.newFolder("wd").toPath();
    final InputLcmsFile wtDay1Rep2 = input("run1.mzML", "WT_day1", 2, "DIA");
    final InputLcmsFile underscoreRep1 = input("run2.mzML", "-", 1, "DIA"); // the Experiment becomes "_"
    final InputLcmsFile b = input("run3.mzML", "B", null, "DIA");
    final InputLcmsFile gpf = input("gpf.mzML", "B", null, "GPF-DIA");
    final InputLcmsFile dda = input("dda.mzML", "B", null, "DDA");

    ToolingUtils.generateLFQExperimentAnnotation(wd, 1, groups(wtDay1Rep2, underscoreRep1, b, gpf, dda));

    assertEquals(Arrays.asList(
        "file\tsample\tsample_name\tcondition\treplicate",
        b.getPath().toAbsolutePath() + "\t" + b.getPath().toAbsolutePath() + "\tB\tB\t1",
        wtDay1Rep2.getPath().toAbsolutePath() + "\t" + wtDay1Rep2.getPath().toAbsolutePath() + "\tWT_day1_2\tWT_day1\t2",
        underscoreRep1.getPath().toAbsolutePath() + "\t" + underscoreRep1.getPath().toAbsolutePath() + "\t__1\t_\t1"),
        Files.readAllLines(wd.resolve("experiment_annotation.tsv")));
  }

  /**
   * DIA-NN's plexDIA library step: PlexDiaHelper on batmass-io and the lib folder, the labels given, and the library
   * made into library_2.tsv in the group's folder, the command CmdDiann built before the launcher was shared.
   */
  @Test
  public void thePlexDiaHelperBuildsDiannsLibraryInTheGroupFolder() throws Exception, MissingAssetsException {
    final Path groupWd = tmp.newFolder("wd", "group1").toPath();
    final ProcessBuilder pb = ToolingUtils.pbPlexDiaHelper(tmp.getRoot().toPath().resolve("fragpipe.jar"), groupWd, 8,
        "K0;R0", "K4.025107;R6.020129", "K8.014199;R10.008269", "library.tsv", "library_2.tsv");

    final List<String> expected = new ArrayList<>(Fragpipe.getJavaCmd());
    expected.addAll(Arrays.asList("-cp", pb.command().get(expected.size() + 1), PlexDiaHelper.class.getCanonicalName(),
        "--threads", "8", "--light", "K0;R0", "--medium", "K4.025107;R6.020129", "--heavy", "K8.014199;R10.008269",
        "--library", "library.tsv", "--out", "library_2.tsv"));
    assertEquals(expected, pb.command());
    assertEquals(groupWd.toFile(), pb.directory());
    assertEquals(new HashSet<>(Arrays.asList(batmassIoJar(), FragpipeLocations.get().getDirFragpipeRoot().resolve("lib").toAbsolutePath().normalize() + "/*")),
        classpath(pb));
  }

  /** A channel with no labels, empty or null, is left out of the command, as for a 2-plex. */
  @Test
  public void thePlexDiaHelperLeavesOutAChannelWithNoLabels() throws Exception, MissingAssetsException {
    final Path groupWd = tmp.newFolder("wd", "group1").toPath();
    for (String medium : Arrays.asList("", null)) {
      final ProcessBuilder pb = ToolingUtils.pbPlexDiaHelper(tmp.getRoot().toPath().resolve("fragpipe.jar"), groupWd,
          8, "K0;R0", medium, "K8.014199;R10.008269", "library.tsv", "library_2.tsv");
      final List<String> expected = new ArrayList<>(Fragpipe.getJavaCmd());
      expected.addAll(Arrays.asList("-cp", pb.command().get(expected.size() + 1), PlexDiaHelper.class.getCanonicalName(),
          "--threads", "8", "--light", "K0;R0", "--heavy", "K8.014199;R10.008269",
          "--library", "library.tsv", "--out", "library_2.tsv"));
      assertEquals(expected, pb.command());
    }
  }

  /** Run from the IDE, where FragPipe is a folder of classes, the libs are those of the Gradle install. */
  @Test
  public void thePlexDiaHelperTakesTheInstallsLibsInTheIde() throws Exception, MissingAssetsException {
    final Path classes = tmp.newFolder("FragPipe-GUI", "build", "classes", "java", "main").toPath();
    final ProcessBuilder pb = ToolingUtils.pbPlexDiaHelper(classes, tmp.getRoot().toPath(), 1, "K0", null, "K8.014199",
        "library.tsv", "library_2.tsv");

    assertEquals(new HashSet<>(Arrays.asList(batmassIoJar(),
            tmp.getRoot().toPath().resolve("FragPipe-GUI/build/install/fragpipe-" + Version.version() + "/lib").toAbsolutePath().normalize() + "/*")),
        classpath(pb));
  }

  private static String batmassIoJar() throws MissingAssetsException {
    return FragpipeLocations.get().tryLocate(Stream.of(ToolingUtils.BATMASS_IO_JAR)).get(0).toAbsolutePath().normalize().toString();
  }

  /** The entries of the class path a Java tool's command gives after -cp. */
  private static Set<String> classpath(ProcessBuilder pb) {
    final String classpath = pb.command().get(pb.command().indexOf("-cp") + 1).replace("\"", "");
    return new HashSet<>(Arrays.asList(classpath.split(File.pathSeparator)));
  }

  private static void assertConditionReplicate(String group, String condition, String replicate) {
    final ToolingUtils.ConditionReplicate actual = ToolingUtils.conditionReplicate(group);
    assertEquals("condition of " + group, condition, actual.condition());
    assertEquals("replicate of " + group, replicate, actual.replicate());
  }

  private InputLcmsFile input(String name, String experiment, Integer replicate, String dataType) {
    return new InputLcmsFile(tmp.getRoot().toPath().resolve(name), experiment, replicate, dataType);
  }

  /** The files' groups as the Workflow tab gives them: by folder name, in name order ({@code TabWorkflow.getLcmsFileGroups2}). */
  private static List<LcmsFileGroup> groups(InputLcmsFile... files) {
    final Map<String, List<InputLcmsFile>> byGroup = new TreeMap<>();
    for (InputLcmsFile f : files) {
      byGroup.computeIfAbsent(f.getGroup2(), k -> new ArrayList<>()).add(f);
    }
    final List<LcmsFileGroup> groups = new ArrayList<>();
    byGroup.forEach((name, groupFiles) -> groups.add(new LcmsFileGroup(name, groupFiles)));
    return groups;
  }
}
