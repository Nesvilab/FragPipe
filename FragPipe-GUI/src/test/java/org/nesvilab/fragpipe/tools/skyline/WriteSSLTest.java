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

package org.nesvilab.fragpipe.tools.skyline;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertThrows;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.TreeSet;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;

/**
 * Which spectrum file and scan each row of psm.ssl names, for the input files a run's manifest lists and
 * the Spectrum values its psm.tsv files hold, and the data type the manifest gives each input file.
 */
public class WriteSSLTest {

  private static final String PSM_TSV_HEADER = "Spectrum\tSpectrum File\tPeptide\tCharge\tRetention\tAssigned Modifications\tProbability\tProtein";
  /** The native id of a DIA-Umpire pseudo-MS/MS spectrum up to its scan number. */
  private static final String UMPIRE_NATIVE_ID = "controllerType=0 controllerNumber=1 scan=";

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  /** Where the input files sit. */
  private Path data;
  /** The run folder, which holds the manifest and psm.tsv. */
  private Path run;
  /** Whether the run's workflow runs DIA-Umpire. */
  private boolean diaUmpire;

  @Before
  public void setUp() throws IOException {
    data = tmp.newFolder("data").toPath();
    run = tmp.newFolder("run").toPath();
  }

  @Test
  public void diaUmpirePseudoSpectraPointToThePseudoMsMsFilesNextToPsmTsv() throws IOException {
    diaUmpire = true;
    writeManifest(line("run1.mzML", "DIA"));
    Path psmTsv = writePsmTsv(run, "run1_Q1.00010.00010.2", "run1_Q2.00020.00020.3", "run1_Q3.00030.00030.2");

    assertEquals(Arrays.asList(ssl(run.resolve("run1_Q1.mzML")), ssl(run.resolve("run1_Q2.mzML")), ssl(run.resolve("run1_Q3.mzML"))), sslFiles(psmTsv));
  }

  @Test
  public void diaUmpirePseudoSpectraOfAnExperimentPointToItsFolder() throws IOException {
    diaUmpire = true;
    writeManifest(line("run1.mzML", "DIA"), line("run2.raw", "GPF-DIA"), line("run3.mzML", "DIA-Lib"));
    Path psmTsv = writePsmTsv(Files.createDirectories(run.resolve("exp1")), "run1_Q1.00010.00010.2", "run2_Q2.00011.00011.2", "run3_Q3.00012.00012.2");

    Path exp1 = run.resolve("exp1");
    assertEquals(Arrays.asList(ssl(exp1.resolve("run1_Q1.mzML")), ssl(exp1.resolve("run2_Q2.mzML")), ssl(exp1.resolve("run3_Q3.mzML"))), sslFiles(psmTsv));
  }

  @Test
  public void diaUmpirePseudoSpectraOfEachExperimentPointToItsOwnFolderAndNameTheScanByItsNativeId() throws IOException {
    diaUmpire = true;
    writeManifest(line("run1.mzML", "DIA"), line("run2.mzML", "DIA"), line("dda1.mzML", "DDA"));
    Path e1 = Files.createDirectories(run.resolve("e1"));
    Path e2 = Files.createDirectories(run.resolve("e2"));
    Path psmTsv1 = writePsmTsv(e1, "run1_Q1.00010.00010.2", "dda1.00005.00005.2");
    Path psmTsv2 = writePsmTsv(e2, "run2_Q2.00002.00002.3", "run2_Q3.00123.00123.2");

    assertEquals(Arrays.asList(ssl(e1.resolve("run1_Q1.mzML")), ssl(data.resolve("dda1.mzML")), ssl(e2.resolve("run2_Q2.mzML")), ssl(e2.resolve("run2_Q3.mzML"))),
        sslFiles(psmTsv1, psmTsv2));
    assertEquals(Arrays.asList(UMPIRE_NATIVE_ID + "10", "00005", UMPIRE_NATIVE_ID + "2", UMPIRE_NATIVE_ID + "123"), sslScans(psmTsv1, psmTsv2));
  }

  @Test
  public void diaUmpireNamesAreGivenOnlyWhenTheWorkflowRunsDiaUmpire() throws IOException {
    writeManifest(line("run1.mzML", "DIA"));
    Path psmTsv = writePsmTsv(run, "run1_Q1.00010.00010.2");

    IllegalStateException e = assertThrows(IllegalStateException.class, () -> writeSsl(psmTsv));
    assertTrue(e.getMessage(), e.getMessage().endsWith("are: run1"));
  }

  @Test
  public void aDiaQuantFileGivesNoDiaUmpireNames() throws IOException {
    // DIA-Umpire converts only the files typed DIA, GPF-DIA or DIA-Lib
    diaUmpire = true;
    writeManifest(line("quant1.mzML", "DIA-Quant"));
    Path psmTsv = writePsmTsv(run, "quant1_Q1.00010.00010.2");

    IllegalStateException e = assertThrows(IllegalStateException.class, () -> writeSsl(psmTsv));
    assertTrue(e.getMessage(), e.getMessage().endsWith("are: quant1"));
  }

  @Test
  public void anInputFileNamedLikeDiaUmpireOutputPointsToItself() throws IOException {
    diaUmpire = true;
    writeManifest(line("run1.mzML", "DIA"), line("run1_Q1.mzML", "DDA"));
    Path psmTsv = writePsmTsv(run, "run1_Q1.00010.00010.2", "run1_Q2.00020.00020.2");

    assertEquals(Arrays.asList(ssl(data.resolve("run1_Q1.mzML")), ssl(run.resolve("run1_Q2.mzML"))), sslFiles(psmTsv));
    assertEquals(Arrays.asList("00010", UMPIRE_NATIVE_ID + "20"), sslScans(psmTsv));
  }

  @Test
  public void aHybridRunPointsDdaDotDToTheUncalibratedMzmlAndDiaDotDToTheDiaTracerOutput() throws IOException {
    // DIA-Umpire does not convert a .d, so its rows keep the scan number when the workflow runs DIA-Umpire
    diaUmpire = true;
    writeManifest(line("dda1.d", "DDA"), line("dia1.d", "DIA"));
    Path psmTsv = writePsmTsv(run, "dda1.00005.00005.2", "dia1_diatracer.00007.00007.2");

    assertEquals(Arrays.asList(ssl(data.resolve("dda1_uncalibrated.mzML")), ssl(data.resolve("dia1_diatracer.mzML"))), sslFiles(psmTsv));
    assertEquals(Arrays.asList("00005", "00007"), sslScans(psmTsv));
  }

  @Test
  public void aHybridRunPointsDdaFilesToThemselvesAndDiaUmpireSpectraToThePseudoMsMsFiles() throws IOException {
    diaUmpire = true;
    writeManifest(line("dda1.raw", "DDA"), line("dda2.mzML", "DDA"), line("dia1.mzML", "DIA"));
    Path psmTsv = writePsmTsv(run, "dda1.00005.00005.2", "dda2.00006.00006.2", "dia1_Q1.00007.00007.2");

    assertEquals(Arrays.asList(ssl(data.resolve("dda1.raw")), ssl(data.resolve("dda2.mzML")), ssl(run.resolve("dia1_Q1.mzML"))), sslFiles(psmTsv));
  }

  @Test
  public void ddaFilesPointToThemselvesAndADotDToTheUncalibratedMzml() throws IOException {
    writeManifest(line("a.mzML", "DDA"), line("b.raw", "DDA"), line("c.d", "DDA"), line("d.d", "DDA+"));
    Path psmTsv = writePsmTsv(run, "a.00001.00001.2", "b.00002.00002.2", "c.00003.00003.2", "d.00004.00004.2");

    assertEquals(Arrays.asList(ssl(data.resolve("a.mzML")), ssl(data.resolve("b.raw")), ssl(data.resolve("c_uncalibrated.mzML")), ssl(data.resolve("d_uncalibrated.mzML"))), sslFiles(psmTsv));
  }

  @Test
  public void aDdaDotDInUpperCasePointsToTheUncalibratedMzml() throws IOException {
    writeManifest(line("c.D", "DDA"), line("d.D", "DDA+"));
    Path psmTsv = writePsmTsv(run, "c.00003.00003.2", "d.00004.00004.2");

    assertEquals(Arrays.asList(ssl(data.resolve("c_uncalibrated.mzML")), ssl(data.resolve("d_uncalibrated.mzML"))), sslFiles(psmTsv));
  }

  @Test
  public void aDiaFileSearchedDirectlyPointsToItself() throws IOException {
    writeManifest(line("dia1.mzML", "DIA"), line("dia2.raw", "DIA"));
    Path psmTsv = writePsmTsv(run, "dia1.00012.00012.2", "dia2.00013.00013.3");

    assertEquals(Arrays.asList(ssl(data.resolve("dia1.mzML")), ssl(data.resolve("dia2.raw"))), sslFiles(psmTsv));
  }

  @Test
  public void aDiaDotDPointsToItsDiaTracerOutput() throws IOException {
    writeManifest(line("dia1.d", "DIA"));
    Path psmTsv = writePsmTsv(run, "dia1_diatracer.00012.00012.2");

    assertEquals(Arrays.asList(ssl(data.resolve("dia1_diatracer.mzML"))), sslFiles(psmTsv));
  }

  @Test
  public void gpfDiaAndDiaLibFilesAreMappedAsDia() throws IOException {
    writeManifest(line("gpf1.d", "GPF-DIA"), line("gpf2.mzML", "GPF-DIA"), line("lib1.d", "DIA-Lib"), line("lib2.mzML", "DIA-Lib"));
    Path psmTsv = writePsmTsv(run, "gpf1_diatracer.00001.00001.2", "gpf2.00002.00002.2", "lib1_diatracer.00003.00003.2", "lib2.00004.00004.2");

    assertEquals(Arrays.asList(ssl(data.resolve("gpf1_diatracer.mzML")), ssl(data.resolve("gpf2.mzML")), ssl(data.resolve("lib1_diatracer.mzML")), ssl(data.resolve("lib2.mzML"))), sslFiles(psmTsv));
  }

  @Test
  public void diaQuantFilesAreMappedAsDia() throws IOException {
    // psm.tsv does not name DIA-Quant files, which no search reads; they are mapped as any DIA file
    writeManifest(line("dda1.mzML", "DDA"), line("quant1.d", "DIA-Quant"), line("quant2.mzML", "DIA-Quant"));
    Path psmTsv = writePsmTsv(run, "dda1.00001.00001.2", "quant1_diatracer.00002.00002.2", "quant2.00003.00003.2");

    assertEquals(Arrays.asList(ssl(data.resolve("dda1.mzML")), ssl(data.resolve("quant1_diatracer.mzML")), ssl(data.resolve("quant2.mzML"))), sslFiles(psmTsv));
  }

  @Test
  public void theRestOfTheRowIsTakenFromPsmTsv() throws IOException {
    writeManifest(line("a.mzML", "DDA"));
    Path psmTsv = writePsmTsv(run, "a.00010.00010.2");

    List<String> lines = Files.readAllLines(writeSsl(psmTsv), StandardCharsets.UTF_8);
    assertEquals("file\tscan\tcharge\tsequence\tscore-type\tscore\tretention-time", lines.get(0));
    assertEquals(ssl(data.resolve("a.mzML")) + "\t00010\t2\tPEPTIDEK\tPEPTIDE PROPHET SOMETHING\t0.99\t10.0\t", lines.get(1));
  }

  @Test
  public void aSpectrumFileNoInputGivesIsAnErrorThatNamesIt() throws IOException {
    writeManifest(line("a.mzML", "DDA"), line("b.d", "DIA"));
    Path psmTsv = writePsmTsv(run, "a.00001.00001.2", "zzz.00002.00002.2");

    IllegalStateException e = assertThrows(IllegalStateException.class, () -> writeSsl(psmTsv));
    assertTrue(e.getMessage(), e.getMessage().contains("zzz"));
    assertTrue(e.getMessage(), e.getMessage().contains(psmTsv.toString()));
    assertTrue(e.getMessage(), e.getMessage().contains("a, b_diatracer"));
  }

  @Test
  public void theErrorListsOnlyTheFirstNamesOfALongManifest() throws IOException {
    String[] lines = new String[30];
    for (int i = 0; i < lines.length; ++i) {
      lines[i] = line(String.format("f%02d.mzML", i), "DDA");
    }
    writeManifest(lines);
    Path psmTsv = writePsmTsv(run, "zzz.00001.00001.2");

    IllegalStateException e = assertThrows(IllegalStateException.class, () -> writeSsl(psmTsv));
    assertTrue(e.getMessage(), e.getMessage().contains("f00, f01"));
    assertTrue(e.getMessage(), e.getMessage().contains("and 20 more"));
    assertTrue(e.getMessage(), !e.getMessage().contains("f29"));
  }

  @Test
  public void aFileListedTwiceIsDiaWhenAnyOfItsLinesIs() throws IOException {
    writeManifest(line("a.mzML", "DDA"), line("a.mzML", "DIA"), line("b.mzML", "GPF-DIA"), line("b.mzML", "DDA"), line("c.mzML", "DDA"), line("c.mzML", "DDA+"));
    Map<String, String> files = Skyline.readManifest(run.resolve("fragpipe-files.fp-manifest"));

    assertEquals("DIA", files.get(data.resolve("a.mzML").toString()));
    assertEquals("GPF-DIA", files.get(data.resolve("b.mzML").toString()));
    assertEquals("DDA+", files.get(data.resolve("c.mzML").toString()));
  }

  /** A manifest line for an input file in data/: no experiment or bioreplicate, and its data type. */
  private String line(String fileName, String dataType) {
    return data.resolve(fileName) + "\t\t\t" + dataType;
  }

  private void writeManifest(String... lines) throws IOException {
    Files.write(run.resolve("fragpipe-files.fp-manifest"), Arrays.asList(lines), StandardCharsets.UTF_8);
  }

  /** Writes psm.tsv in the folder with one PSM of PEPTIDEK for each Spectrum value. */
  private static Path writePsmTsv(Path dir, String... spectra) throws IOException {
    List<String> lines = new ArrayList<>();
    lines.add(PSM_TSV_HEADER);
    for (String spectrum : spectra) {
      String charge = spectrum.substring(spectrum.lastIndexOf('.') + 1);
      lines.add(spectrum + "\tinteract.pep.xml\tPEPTIDEK\t" + charge + "\t600.0\t\t0.99\tsp|P00001|PROT_HUMAN");
    }
    Path psmTsv = dir.resolve("psm.tsv");
    Files.write(psmTsv, lines, StandardCharsets.UTF_8);
    return psmTsv;
  }

  /** The file column of each row WriteSSL writes for the psm.tsv files. */
  private List<String> sslFiles(Path... psmTsvFiles) throws IOException {
    return sslColumn(0, psmTsvFiles);
  }

  /** The scan column of each row WriteSSL writes for the psm.tsv files. */
  private List<String> sslScans(Path... psmTsvFiles) throws IOException {
    return sslColumn(1, psmTsvFiles);
  }

  /** One column of each row WriteSSL writes for the psm.tsv files. */
  private List<String> sslColumn(int column, Path... psmTsvFiles) throws IOException {
    List<String> values = new ArrayList<>();
    List<String> lines = Files.readAllLines(writeSsl(psmTsvFiles), StandardCharsets.UTF_8);
    for (String line : lines.subList(1, lines.size())) {
      values.add(line.split("\t")[column]);
    }
    return values;
  }

  /** Runs WriteSSL over the run's manifest and the psm.tsv files, as Skyline does, and returns psm.ssl. */
  private Path writeSsl(Path... psmTsvFiles) throws IOException {
    Path ssl = run.resolve("psm.ssl");
    new WriteSSL().writeSSL(new TreeSet<>(Arrays.asList(psmTsvFiles)), ssl, false, Skyline.readManifest(run.resolve("fragpipe-files.fp-manifest")), diaUmpire);
    return ssl;
  }

  /** A path as psm.ssl writes it, with forward slashes. */
  private static String ssl(Path p) {
    return p.toString().replace('\\', '/');
  }
}
