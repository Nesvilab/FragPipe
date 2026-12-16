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

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;
import java.util.TreeSet;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;

/**
 * The rows FragNovo's merge appends to psm.tsv are de novo candidates that no FDR control validated (Probability 0,
 * Hyperscore 0), so neither psm.ssl nor peptide_list.txt takes them. The database PSMs keep their rows whatever their
 * DB vs FragNovo verdict.
 */
public class DeNovoRowsTest {

  /** The four columns the merge inserts before Protein, as it names them. */
  private static final String MERGED_HEADER = "Spectrum\tSpectrum File\tPeptide\tCharge\tRetention\tHyperscore\tProbability\tAssigned Modifications\tFragNovo Peptide\tFragNovo Score\tFragNovo BCS\tDB vs FragNovo\tProtein";
  private static final String PLAIN_HEADER = "Spectrum\tSpectrum File\tPeptide\tCharge\tRetention\tHyperscore\tProbability\tAssigned Modifications\tProtein";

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
  public void neitherWriterTakesTheRowsTheMergeAppended() throws IOException {
    Path psmTsv = write(MERGED_HEADER,
        row("a.00001.00001.2", "PEPTIDEK", "30.1", "0.9990", "", "", "db_only", "sp|P00001|ONE_HUMAN"),
        row("a.00002.00002.2", "PEPTIDER", "25.0", "0.9800", "PEPTIDER", "0.99", "agree", "sp|P00001|ONE_HUMAN"),
        // a database PSM whose de novo peptide is another PSM's peptide keeps its search scores
        row("a.00003.00003.2", "ELVISK", "22.0", "0.9700", "PEPTIDEK", "0.96", "agree_different_scan", "sp|P00002|TWO_HUMAN"),
        row("a.00004.00004.2", "ELVISR", "12.5", "0", "PEPTIDER", "0.96", "agree_different_scan", "sp|P00002|TWO_HUMAN"),
        row("a.00005.00005.2", "LIVEK", "18.0", "0.9500", "LIVEQ", "0.96", "differ", "sp|P00003|THREE_HUMAN"),
        // appended: the merge writes 0 for the search scores
        row("a.00006.00006.3", "PEPTIDEK", "0", "0", "PEPTIDEK", "0.97", "agree_different_scan", "sp|P00001|ONE_HUMAN"),
        row("a.00007.00007.2", "DENQVQK", "0", "0.0000", "DENQVQK", "0.98", "denovo_only", "FragNovo"),
        row("a.00008.00008.2", "NEWPEPK", "0", "0", "NEWPEPK", "0.99", "denovo_only", "rev_sp|P00009|NINE_HUMAN"));

    assertEquals(Arrays.asList("00001", "00002", "00003", "00004", "00005"), sslScans(psmTsv));
    Map<String, List<String>> expected = new TreeMap<>();
    expected.put("sp|P00001|ONE_HUMAN", Arrays.asList("PEPTIDEK++", "PEPTIDER++"));
    expected.put("sp|P00002|TWO_HUMAN", Arrays.asList("ELVISK++", "ELVISR++"));
    expected.put("sp|P00003|THREE_HUMAN", Collections.singletonList("LIVEK++"));
    assertEquals(expected, peptideList(psmTsv));
  }

  @Test
  public void withoutTheMergeEveryRowIsTaken() throws IOException {
    // no DB vs FragNovo column: FragNovo did not merge, and a row with scores of 0 is a database PSM
    Path psmTsv = write(PLAIN_HEADER,
        String.join("\t", "a.00001.00001.2", "interact.pep.xml", "PEPTIDEK", "2", "600.0", "30.1", "0.9990", "", "sp|P00001|ONE_HUMAN"),
        String.join("\t", "a.00002.00002.2", "interact.pep.xml", "DENQVQK", "2", "600.0", "0", "0", "", "sp|P00004|FOUR_HUMAN"));

    assertEquals(Arrays.asList("00001", "00002"), sslScans(psmTsv));
    Map<String, List<String>> expected = new TreeMap<>();
    expected.put("sp|P00001|ONE_HUMAN", Collections.singletonList("PEPTIDEK++"));
    expected.put("sp|P00004|FOUR_HUMAN", Collections.singletonList("DENQVQK++"));
    assertEquals(expected, peptideList(psmTsv));
  }

  private static String row(String spectrum, String peptide, String hyperscore, String probability, String deNovoPeptide, String deNovoScore, String verdict, String protein) {
    String charge = spectrum.substring(spectrum.lastIndexOf('.') + 1);
    String bcs = deNovoPeptide.isEmpty() ? "" : "5";
    return String.join("\t", spectrum, "interact.pep.xml", peptide, charge, "600.0", hyperscore, probability, "", deNovoPeptide, deNovoScore, bcs, verdict, protein);
  }

  private Path write(String header, String... rows) throws IOException {
    List<String> lines = new ArrayList<>();
    lines.add(header);
    lines.addAll(Arrays.asList(rows));
    Path psmTsv = run.resolve("psm.tsv");
    Files.write(psmTsv, lines, StandardCharsets.UTF_8);
    return psmTsv;
  }

  /** The scan column of each row WriteSSL writes for psm.tsv, run as Skyline runs it. */
  private List<String> sslScans(Path psmTsv) throws IOException {
    Path ssl = run.resolve("psm.ssl");
    new WriteSSL().writeSSL(new TreeSet<>(Collections.singleton(psmTsv)), ssl, false, Skyline.readManifest(run.resolve("fragpipe-files.fp-manifest")), false);
    List<String> scans = new ArrayList<>();
    List<String> lines = Files.readAllLines(ssl, StandardCharsets.UTF_8);
    for (String line : lines.subList(1, lines.size())) {
      scans.add(line.split("\t")[1]);
    }
    return scans;
  }

  /**
   * peptide_list.txt as WritePeptideList writes it for psm.tsv, by protein. Proteins with as many peptides come in no
   * set order, so the order of the groups is not compared.
   */
  private Map<String, List<String>> peptideList(Path psmTsv) throws IOException {
    Path list = run.resolve("peptide_list.txt");
    new WritePeptideList().writePeptideList(new TreeSet<>(Collections.singleton(psmTsv)), list);
    Map<String, List<String>> groups = new TreeMap<>();
    List<String> peptides = null;
    for (String line : Files.readAllLines(list, StandardCharsets.UTF_8)) {
      if (line.startsWith(">>")) {
        peptides = new ArrayList<>();
        groups.put(line.substring(2), peptides);
      } else {
        peptides.add(line);
      }
    }
    return groups;
  }
}
