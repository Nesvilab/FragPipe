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
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Set;
import java.util.TreeSet;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;

/**
 * The search results the Skyline step reads: the psm.tsv files under the output folder, and the PSMs psm.ssl takes
 * from them. Without a PSM the step stops with a message of its own, before BlibBuild stops with "No spectra were
 * found for the new library". An empty psm.tsv, or one with only its header, is skipped.
 */
public class SkylineSearchResultsTest {

  private static final String HEADER = "Spectrum\tSpectrum File\tPeptide\tCharge\tRetention\tHyperscore\tProbability\tAssigned Modifications\tProtein";
  private static final String MERGED_HEADER = "Spectrum\tSpectrum File\tPeptide\tCharge\tRetention\tHyperscore\tProbability\tAssigned Modifications\tFragNovo Peptide\tFragNovo Score\tFragNovo BCS\tDB vs FragNovo\tProtein";

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private Path data;
  private Path run;

  @Before
  public void setUp() throws IOException {
    data = tmp.newFolder("data").toPath();
    run = tmp.newFolder("run").toPath();
    Files.write(run.resolve("fragpipe-files.fp-manifest"), Collections.singletonList(data.resolve("a.mzML") + "\texp\t1\tDDA"), StandardCharsets.UTF_8);
  }

  @Test
  public void findsThePsmTsvOfEachExperiment() throws IOException {
    Path e1 = write(Files.createDirectories(run.resolve("e1")), HEADER);
    Path e2 = write(Files.createDirectories(run.resolve("e2")), HEADER);
    Files.write(run.resolve("psm.tsv.bak"), Collections.singletonList(HEADER), StandardCharsets.UTF_8);
    Files.write(run.resolve("e1").resolve("ion.tsv"), Collections.singletonList(HEADER), StandardCharsets.UTF_8);

    assertEquals(new TreeSet<>(Arrays.asList(e1, e2)), Skyline.psmTsvFiles(run));
    assertTrue(Skyline.hasPsmTsv(run));
  }

  @Test
  public void findsNoneInAFolderWithoutSearchResults() throws IOException {
    // a FragDIA-only run: its reports, and no psm.tsv
    Path diaQuant = Files.createDirectories(run.resolve("dia-quant-output"));
    Files.write(diaQuant.resolve("precursor.parquet"), new byte[0]);
    Files.write(diaQuant.resolve("combined_precursor.tsv"), Collections.singletonList("Precursor"), StandardCharsets.UTF_8);

    assertTrue(Skyline.psmTsvFiles(run).isEmpty());
    assertFalse(Skyline.hasPsmTsv(run));
  }

  @Test
  public void findsNoneInAFolderThatDoesNotExist() throws IOException {
    Path missing = run.resolve("not-yet");
    assertTrue(Skyline.psmTsvFiles(missing).isEmpty());
    assertFalse(Skyline.hasPsmTsv(missing));
  }

  @Test
  public void aPsmTsvWithOnlyItsHeaderIsSkipped() throws IOException {
    Path empty = write(Files.createDirectories(run.resolve("e1")), HEADER);
    Path full = write(Files.createDirectories(run.resolve("e2")), HEADER,
        String.join("\t", "a.00001.00001.2", "interact.pep.xml", "PEPTIDEK", "2", "600.0", "30.1", "0.9990", "", "sp|P00001|ONE_HUMAN"));

    WriteSSL writer = writeSsl(empty, full);
    assertEquals(1, writer.psms);
    assertEquals(2, Files.readAllLines(run.resolve("psm.ssl"), StandardCharsets.UTF_8).size());
    assertEquals(Arrays.asList(">>sp|P00001|ONE_HUMAN", "PEPTIDEK++"), peptideList(empty, full));
  }

  @Test
  public void onlyEmptyPsmTsvFilesGiveNoPsms() throws IOException {
    Path headerOnly = write(Files.createDirectories(run.resolve("e1")), HEADER);
    Path noBytes = Files.createDirectories(run.resolve("e2")).resolve("psm.tsv");
    Files.write(noBytes, new byte[0]);

    WriteSSL writer = writeSsl(headerOnly, noBytes);
    assertEquals(0, writer.psms);
    assertEquals(0, writer.deNovoRows);
    assertEquals(1, Files.readAllLines(run.resolve("psm.ssl"), StandardCharsets.UTF_8).size());
    assertTrue(peptideList(headerOnly, noBytes).isEmpty());
  }

  @Test
  public void onlyDeNovoRowsGiveNoPsms() throws IOException {
    Path psmTsv = write(run, MERGED_HEADER,
        String.join("\t", "a.00006.00006.3", "interact.pep.xml", "PEPTIDEK", "3", "600.0", "0", "0", "", "PEPTIDEK", "0.97", "5", "agree_different_scan", "sp|P00001|ONE_HUMAN"),
        String.join("\t", "a.00007.00007.2", "interact.pep.xml", "DENQVQK", "2", "600.0", "0", "0", "", "DENQVQK", "0.98", "5", "denovo_only", "FragNovo"));

    WriteSSL writer = writeSsl(psmTsv);
    assertEquals(0, writer.psms);
    assertEquals(2, writer.deNovoRows);
  }

  @Test
  public void theMessagesNameTheFolder() {
    String noFile = Skyline.noPsmTsvMessage(run);
    assertTrue(noFile, noFile.startsWith("Skyline found no psm.tsv under " + run.toAbsolutePath() + "."));
    assertTrue(noFile, noFile.contains("not from FragDIA's or DIA-NN's"));

    assertEquals("The psm.tsv files under " + run.toAbsolutePath() + " hold no PSMs (1 file).", Skyline.noPsmsMessage(run, 1, 0));
    assertEquals("The psm.tsv files under " + run.toAbsolutePath() + " hold no PSMs (3 files; 2 de novo rows left out).",
        Skyline.noPsmsMessage(run, 3, 2));
  }

  private static Path write(Path dir, String header, String... rows) throws IOException {
    List<String> lines = new ArrayList<>();
    lines.add(header);
    lines.addAll(Arrays.asList(rows));
    Path psmTsv = dir.resolve("psm.tsv");
    Files.write(psmTsv, lines, StandardCharsets.UTF_8);
    return psmTsv;
  }

  /** WriteSSL run over the psm.tsv files as the Skyline step runs it. */
  private WriteSSL writeSsl(Path... psmTsvFiles) throws IOException {
    WriteSSL writer = new WriteSSL();
    writer.writeSSL(sorted(psmTsvFiles), run.resolve("psm.ssl"), false, Skyline.readManifest(run.resolve("fragpipe-files.fp-manifest")), false);
    return writer;
  }

  /** The lines of peptide_list.txt WritePeptideList writes over the psm.tsv files. */
  private List<String> peptideList(Path... psmTsvFiles) throws IOException {
    Path list = run.resolve("peptide_list.txt");
    new WritePeptideList().writePeptideList(sorted(psmTsvFiles), list);
    return Files.readAllLines(list, StandardCharsets.UTF_8);
  }

  private static Set<Path> sorted(Path... paths) {
    return new TreeSet<>(Arrays.asList(paths));
  }
}
