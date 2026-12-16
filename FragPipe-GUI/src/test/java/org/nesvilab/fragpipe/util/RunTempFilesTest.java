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

package org.nesvilab.fragpipe.util;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import org.junit.Assume;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.utils.FileDelete;
import org.nesvilab.utils.OsUtils;

/**
 * A finished run always deletes the temp files its tools leave behind, in the output folder and next to its inputs,
 * and with "Delete temp files" ticked also the pepXML, pin and per-run .tsv files. It never deletes an input.
 */
public class RunTempFilesTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private Path wd;
  private Path data;

  @Before
  public void setUp() throws IOException {
    wd = tmp.newFolder("out").toPath().toRealPath();
    data = tmp.newFolder("data").toPath().toRealPath();
  }

  private static Path file(Path p) throws IOException {
    Files.createDirectories(p.getParent());
    Files.write(p, new byte[]{1});
    return p;
  }

  private static Path dir(Path p) throws IOException {
    return Files.createDirectories(p);
  }

  private static Set<Path> set(Path... paths) {
    return new HashSet<>(Arrays.asList(paths));
  }

  private Set<Path> find(boolean deleteTempFiles, Path... inputs) throws IOException {
    final List<Path> found = RunTempFiles.find(wd, Arrays.asList(inputs), deleteTempFiles, () -> false);
    assertEquals("a path found twice: " + found, found.size(), new HashSet<>(found).size());
    return new HashSet<>(found);
  }

  @Test
  public void everyRunDeletesTheTempFilesAndTheCheckboxAddsPepxmlPinAndTsv() throws IOException {
    final Path input = file(data.resolve("run1.mzML"));

    final Path meta = dir(wd.resolve(".meta"));
    file(meta.resolve("meta.bin"));
    file(meta.resolve("db.bin"));
    final Path experimentMeta = dir(wd.resolve("exp1").resolve(".meta"));
    file(experimentMeta.resolve("psm.bin"));
    final Set<Path> always = set(meta, experimentMeta,
        file(wd.resolve("exp1").resolve("run1_Q1_calibrated.mzML")),
        file(wd.resolve("exp1").resolve("run1_Q1_calibrated.mzBIN")),
        file(wd.resolve("db.bin__0")),
        file(wd.resolve("exp1").resolve("run1_temp-psm.tsv")),
        file(wd.resolve("run1.pair")),
        file(data.resolve("run1_calibrated.mzML")),
        file(data.resolve("run1_calibrated.mzBIN")));
    final Set<Path> withCheckbox = set(
        file(wd.resolve("exp1").resolve("run1.pepXML")),
        file(wd.resolve("exp1").resolve("run1.pin")),
        file(wd.resolve("exp1").resolve("run1_edited.pin")),
        file(wd.resolve("exp1").resolve("run1.tsv")));

    // results, files named like temp files, and the files of other runs next to the input
    file(wd.resolve("exp1").resolve("psm.tsv"));
    file(wd.resolve("exp1").resolve("interact-run1.pep.xml"));
    file(wd.resolve("fragspeclib.meta"));
    file(wd.resolve("run1.pairs"));
    file(data.resolve("run1_uncalibrated.mzML"));
    file(data.resolve("run2_calibrated.mzML"));
    file(data.resolve("run1.tsv"));

    assertEquals("without the checkbox", always, find(false, input));
    final Set<Path> all = new HashSet<>(always);
    all.addAll(withCheckbox);
    assertEquals("with the checkbox", all, find(true, input));
  }

  @Test
  public void theCalibratedSpectraOfADiaPasefRunAreNamedAfterDiaTracersOutput() throws IOException {
    final Path d = dir(data.resolve("run2.d"));
    file(d.resolve("analysis.tdf"));
    file(data.resolve("run2_diatracer.mzML"));
    file(data.resolve("run2.mzBIN")); // MSFragger's conversion of the .d, which later runs reuse

    final Set<Path> always = set(
        file(data.resolve("run2_diatracer_calibrated.mzML")),
        file(data.resolve("run2_diatracer_calibrated.mzBIN")),
        file(data.resolve("run2_calibrated.mzML")),
        file(data.resolve("run2_calibrated.mzBIN")));
    // MSFragger's outputs are named after the diaTracer output it searched
    final Set<Path> withCheckbox = set(
        file(wd.resolve("exp1").resolve("run2_diatracer.pepXML")),
        file(wd.resolve("exp1").resolve("run2_diatracer.pin")),
        file(wd.resolve("exp1").resolve("run2_diatracer.tsv")));

    assertEquals("without the checkbox", always, find(false, d));
    final Set<Path> all = new HashSet<>(always);
    all.addAll(withCheckbox);
    assertEquals("with the checkbox", all, find(true, d));
  }

  @Test
  public void theInputsAndTheMzbinOfAnInputDotDAreKept() throws IOException {
    // an input in the output folder, named like calibrated spectra
    final Path inWd = file(wd.resolve("in").resolve("a_calibrated.mzML"));
    // two inputs, one named like the calibrated spectra of the other
    final Path x = file(data.resolve("x.mzML"));
    final Path xCalibrated = file(data.resolve("x_calibrated.mzML"));
    // a .d named like calibrated spectra, in the output folder and out of it: MSFragger converts each into an mzBIN
    // named like calibrated spectra, and reuses it. Out of the output folder, that mzBIN is also named like the
    // calibrated spectra of another input, bar.mzML.
    final Path dInWd = dir(wd.resolve("in").resolve("foo_calibrated.d"));
    file(dInWd.resolve("foo_calibrated.pair"));
    file(wd.resolve("in").resolve("foo_calibrated.mzBIN"));
    final Path dInData = dir(data.resolve("bar_calibrated.d"));
    file(data.resolve("bar_calibrated.mzBIN"));
    final Path bar = file(data.resolve("bar.mzML"));
    final Path barCalibrated = file(data.resolve("bar_calibrated_calibrated.mzML"));

    assertEquals(set(barCalibrated), find(true, inWd, x, xCalibrated, dInWd, dInData, bar));
  }

  @Test
  public void anInputReachedByAnotherSpellingIsKept() throws IOException {
    file(wd.resolve("in").resolve("a_calibrated.mzML"));
    final Path spelled = wd.resolve("in").resolve("..").resolve("in").resolve("a_calibrated.mzML");

    assertEquals(Collections.emptySet(), find(true, spelled));
  }

  @Test
  public void calibratedSpectraAreLookedForNextToALinkedInputNotNextToWhatItLinksTo() throws IOException {
    final Path target = file(data.resolve("archive").resolve("run3.raw"));
    final Path link = data.resolve("project").resolve("run3.raw");
    dir(link.getParent());
    try {
      Files.createSymbolicLink(link, target);
    } catch (IOException | UnsupportedOperationException e) {
      Assume.assumeNoException("symbolic links cannot be made here", e);
    }
    final Path written = file(data.resolve("project").resolve("run3_calibrated.mzML")); // where MSFragger writes
    file(data.resolve("archive").resolve("run3_calibrated.mzML")); // another run's, which searched the target

    assertEquals(set(written), find(false, link));
  }

  @Test
  public void theWalkStaysInTheOutputFolderThroughAJunction() throws IOException, InterruptedException {
    Assume.assumeTrue("junctions are Windows'", OsUtils.isWindows());
    file(data.resolve("other_calibrated.mzML"));
    dir(data.resolve(".meta"));
    final Path toData = wd.resolve("raw");
    final Path toParent = wd.resolve("up"); // leads to the folder the output folder is in
    try {
      junction(toData, data);
      junction(toParent, wd.getParent());
      final Path pair = file(wd.resolve("run1.pair"));

      assertEquals(set(pair), find(true));
    } finally {
      // the junction to a parent would have TemporaryFolder delete round and round
      Files.deleteIfExists(toData);
      Files.deleteIfExists(toParent);
    }
  }

  private static void junction(Path link, Path target) throws IOException, InterruptedException {
    final Process p = new ProcessBuilder("cmd", "/c", "mklink", "/J", link.toString(), target.toString())
        .redirectErrorStream(true).start();
    p.getInputStream().readAllBytes();
    Assume.assumeTrue("mklink /J failed", p.waitFor() == 0 && Files.isDirectory(link));
  }

  @Test
  public void nothingIsFoundOnceTheRunIsStopped() throws IOException {
    file(wd.resolve("run1.pair"));
    dir(wd.resolve(".meta"));
    final Path input = file(data.resolve("run1.mzML"));
    file(data.resolve("run1_calibrated.mzML"));

    assertEquals(Collections.emptyList(), RunTempFiles.find(wd, List.of(input), true, () -> true));
  }

  @Test
  public void deletingWhatIsFoundLeavesTheResultsAndTheInputs() throws IOException {
    final Path input = file(data.resolve("run1.mzML"));
    final Path meta = dir(wd.resolve("exp1").resolve(".meta"));
    file(dir(meta.resolve("sub")).resolve("psm.bin"));
    final Path calibrated = file(data.resolve("run1_calibrated.mzML"));
    final Path pepxml = file(wd.resolve("exp1").resolve("run1.pepXML"));
    final Path psm = file(wd.resolve("exp1").resolve("psm.tsv"));

    for (Path p : RunTempFiles.find(wd, List.of(input), false, () -> false)) {
      FileDelete.deleteFileOrFolder(p);
    }

    assertFalse(Files.exists(meta));
    assertFalse(Files.exists(calibrated));
    assertTrue(Files.exists(pepxml));
    assertTrue(Files.exists(psm));
    assertTrue(Files.exists(input));
  }

  @Test
  public void aMissingOutputFolderOrInputFindsNothingThere() throws IOException {
    final Path missing = wd.resolve("missing");
    assertEquals(Collections.emptyList(),
        RunTempFiles.find(missing, List.of(data.resolve("gone.mzML")), true, () -> false));
  }
}
