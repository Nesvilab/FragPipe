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

package org.nesvilab.fragpipe.tools.diann;

import static org.junit.Assert.assertArrayEquals;
import static org.junit.Assert.assertEquals;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.NavigableMap;
import java.util.stream.Stream;
import org.junit.BeforeClass;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.cmd.ToolingUtils;
import org.nesvilab.fragpipe.messages.MissingAssetsException;

/**
 * {@link Propagation} against a report shaped like FragDIA's rather than DIA-NN's: it carries
 * {@code Protein.Group} and {@code Protein.Ids} but no {@code Genes}, {@code Protein.Names} or
 * {@code First.Protein.Description}. Both DIA engines run this step, so the columns it appends
 * have to land on that shape too, and the columns it fills in place have to no-op rather than
 * corrupt the file when their targets are absent.
 */
public class PropagationTest {

  private static final Map<String, Float> NO_LABELS = Collections.emptyMap();

  /**
   * FragDIA's long report columns, as the {@code fd_core::output::report} string table in the
   * shipped binary lists them. {@code PG.TopN} is the column FragReporter keys on to tell a
   * FragDIA report from a DIA-NN one, so it belongs in the fixture even though nothing here reads
   * it; there is no {@code Genes}, {@code Protein.Names} or {@code First.Protein.Description}.
   */
  private static final String REPORT_HEADER =
      "Run\tRun.Index\tProtein.Group\tProtein.Ids\tPrecursor.Id\tModified.Sequence"
          + "\tStripped.Sequence\tPrecursor.Charge\tPrecursor.Mz\tRT\tRT.Start\tRT.Stop"
          + "\tPredicted.RT\tIM\tPredicted.IM\tPrecursor.Normalised\tPG.TopN\tPG.MaxLFQ"
          + "\tQ.Value\tGlobal.Q.Value\tLib.Q.Value\tPG.Q.Value\tGlobal.PG.Q.Value";

  /** The per-row values for those columns after Precursor.Charge, which no assertion reads. */
  private static final String REPORT_TAIL =
      "\t520.1\t30.1\t29.9\t30.4\t30.0\t0.90\t0.91\t1000\t1000\t1000"
          + "\t0.001\t0.001\t0.001\t0.01\t0.01";

  /**
   * A localized PSM and an unmodified one. The second row stops after Protein Description, which
   * is what {@code String.split("\t")} leaves of a row whose trailing columns are all empty.
   */
  private static final String PSM =
      "Spectrum\tSpectrum File\tPeptide\tModified Peptide\tCharge\tAssigned Modifications"
          + "\tProtein\tProtein ID\tEntry Name\tGene\tProtein Description\tMapped Proteins"
          + "\tMapped Genes\tSTY:79.9663\n"
          + "run1.00123.00123.2\trun1.mzML\tSPEPTIDEK\tS(79.9663)PEPTIDEK\t2\t1S(79.9663)"
          + "\tsp|P12345|AAA_HUMAN\tP12345\tAAA_HUMAN\tAAA\tAlpha protein"
          + "\tsp|Q99999|BBB_HUMAN\tBBB\tS(1.000)PEPTIDEK\n"
          + "run1.00200.00200.2\trun1.mzML\tPEPTIDER\tPEPTIDER\t2\t"
          + "\tsp|P67890|CCC_HUMAN\tP67890\tCCC_HUMAN\tCCC\tGamma protein\n";

  @Rule
  public TemporaryFolder wd = new TemporaryFolder();

  @BeforeClass
  public static void requireUnimod() throws MissingAssetsException {
    // Propagation reads FragPipe's copy of unimod.obo in resources/. Located without going through
    // getUnimodOboPath, whose failure path opens a dialog; a missing file fails the class instead of skipping it.
    FragpipeLocations.get().tryLocate(Stream.of(ToolingUtils.UNIMOD_OBO));
  }

  /**
   * An FPOP PSM with His +4.9735 (the FPOP workflow's mass offset) and an oxidation. FragSpecLib
   * swaps the His offset for UniMod:1917 (Formylasparagine, 4.978931), the closest entry within
   * its 0.02 Da window, so the library and the report carry a mass 0.0054 Da off the searched one.
   */
  private static final String PSM_FPOP =
      "Spectrum\tSpectrum File\tPeptide\tModified Peptide\tCharge\tAssigned Modifications"
          + "\tProtein\tProtein ID\tEntry Name\tGene\tProtein Description\tMapped Proteins"
          + "\tMapped Genes\tH:4.9735\tH:4.9735 Best Localization\tM:15.9949"
          + "\tM:15.9949 Best Localization\n"
          + "run1.00321.00321.2\trun1.mzML\tPEPHMIDEK\tPEPH[142]M[147]IDEK\t2"
          + "\t4H(4.9735), 5M(15.9949)"
          + "\tsp|P12345|AAA_HUMAN\tP12345\tAAA_HUMAN\tAAA\tAlpha protein\t\t"
          + "\tPEPH(0.9000)MIDEK\t0.900\tPEPHM(1.0000)IDEK\t1.000\n";

  private Path run(String reportName, String reportBody) throws Exception {
    return run(PSM, reportName, reportBody);
  }

  private Path run(String psmBody, String reportName, String reportBody) throws Exception {
    final Path psm = wd.getRoot().toPath().resolve("psm.tsv");
    Files.write(psm, psmBody.getBytes());
    final Path outDir = wd.newFolder("dia-quant-output").toPath();
    final Path report = outDir.resolve(reportName);
    Files.write(report, reportBody.getBytes());

    new Propagation("", "", "").propagate(psm, outDir);
    return report;
  }

  private static List<String[]> read(Path p) throws IOException {
    final List<String[]> rows = new ArrayList<>();
    for (String line : Files.readAllLines(p)) {
      if (!line.trim().isEmpty()) {
        rows.add(line.split("\t", -1));
      }
    }
    return rows;
  }

  /** The five appended columns, and the values they carry for a localized and a bare precursor. */
  @Test
  public void appendsMappedProteinsGenesAndLocalizationToAFragDiaReport() throws Exception {
    final Path report = run("report.tsv",
        REPORT_HEADER + "\n"
            + "run1\t0\tP12345\tP12345\tS(UniMod:21)PEPTIDEK2\tS(UniMod:21)PEPTIDEK\tSPEPTIDEK\t2"
            + REPORT_TAIL + "\n"
            + "run1\t0\tP67890\tP67890\tPEPTIDER2\tPEPTIDER\tPEPTIDER\t2"
            + REPORT_TAIL + "\n");

    final List<String[]> rows = read(report);
    assertEquals(3, rows.size());

    final int n = REPORT_HEADER.split("\t").length;
    assertArrayEquals(
        new String[]{"All Mapped Proteins", "All Mapped Genes", "STY:79.9663",
            "STY:79.9663 Best Localization", "STY:79.9663 Best Scan"},
        Arrays.copyOfRange(rows.get(0), n, rows.get(0).length));

    // Protein plus Mapped Proteins, and Gene plus Mapped Genes, each as a sorted union.
    assertArrayEquals(
        new String[]{"sp|P12345|AAA_HUMAN,sp|Q99999|BBB_HUMAN", "AAA,BBB", "S(1.000)PEPTIDEK",
            "1.0", "run1.00123.00123.2"},
        Arrays.copyOfRange(rows.get(1), n, rows.get(1).length));

    // Mapped without a localization: the mod triple is empty, the protein and gene are not.
    assertArrayEquals(
        new String[]{"sp|P67890|CCC_HUMAN", "CCC", "", "", ""},
        Arrays.copyOfRange(rows.get(2), n, rows.get(2).length));
  }

  /** The wide precursor matrix takes the same columns; only its own column set differs. */
  @Test
  public void appendsTheSameColumnsToThePrecursorMatrix() throws Exception {
    final Path report = run("report.pr_matrix.tsv",
        "Precursor.Id\tModified.Sequence\tStripped.Sequence\tPrecursor.Charge\tProtein.Group"
            + "\tProtein.Ids\tIs.Decoy\tGlobal.Q.Value\trun1\n"
            + "S(UniMod:21)PEPTIDEK2\tS(UniMod:21)PEPTIDEK\tSPEPTIDEK\t2\tP12345\tP12345\t0"
            + "\t0.001\t1000\n");

    final List<String[]> rows = read(report);
    assertEquals(2, rows.size());
    assertArrayEquals(
        new String[]{"All Mapped Proteins", "All Mapped Genes", "STY:79.9663",
            "STY:79.9663 Best Localization", "STY:79.9663 Best Scan"},
        Arrays.copyOfRange(rows.get(0), 9, rows.get(0).length));
    assertArrayEquals(
        new String[]{"sp|P12345|AAA_HUMAN,sp|Q99999|BBB_HUMAN", "AAA,BBB", "S(1.000)PEPTIDEK",
            "1.0", "run1.00123.00123.2"},
        Arrays.copyOfRange(rows.get(1), 9, rows.get(1).length));
  }

  /**
   * A terminal modification the way FragSpecLib writes it, in a report that copies the library's
   * modified sequence as FragDIA's does; FragPipe hands this step DIA-NN's reports only, which carry
   * no marker, so this is the tolerance it keeps. Without
   * {@link Propagation#stripTerminalModMarker} the leading {@code n} makes the precursor parser
   * overrun its modification array, and {@code editReport}'s catch-all turns that into a
   * {@code System.exit(1)} that fails the run.
   */
  @Test
  public void readsATerminalModificationWrittenWithFragSpecLibsLeadingMarker() throws Exception {
    final Path report = run("report.tsv",
        REPORT_HEADER + "\n"
            + "run1\t0\tP12345\tP12345\tn(UniMod:1)SPEPTIDEK2\tn(UniMod:1)SPEPTIDEK\tSPEPTIDEK\t2"
            + REPORT_TAIL + "\n");

    final List<String[]> rows = read(report);
    assertEquals(2, rows.size());
    final int n = REPORT_HEADER.split("\t").length;
    // Reaching the assertion at all is the regression check; the values confirm the precursor
    // still resolved to the same peptide rather than merely surviving.
    assertArrayEquals(
        new String[]{"sp|P12345|AAA_HUMAN,sp|Q99999|BBB_HUMAN", "AAA,BBB", "", "", ""},
        Arrays.copyOfRange(rows.get(1), n, rows.get(1).length));
  }

  /**
   * A precursor whose library UniMod mass rounds differently from the mass psm.tsv searched it as.
   * The lookup key formats each mass to two decimals, so before the fix 4.978931 ("4.98") never
   * met 4.9735 ("4.97") and the row lost every localization column, the oxidation's included.
   */
  @Test
  public void matchesAPrecursorWhoseUniModMassRoundsAwayFromTheSearchedMass() throws Exception {
    final Path report = run(PSM_FPOP, "report.tsv",
        REPORT_HEADER + "\n"
            + "run1\t0\tP12345\tP12345\tPEPH(UniMod:1917)M(UniMod:35)IDEK2"
            + "\tPEPH(UniMod:1917)M(UniMod:35)IDEK\tPEPHMIDEK\t2" + REPORT_TAIL + "\n");

    final List<String[]> rows = read(report);
    assertEquals(2, rows.size());
    final int n = REPORT_HEADER.split("\t").length;
    assertArrayEquals(
        new String[]{"All Mapped Proteins", "All Mapped Genes",
            "H:4.9735", "H:4.9735 Best Localization", "H:4.9735 Best Scan",
            "M:15.9949", "M:15.9949 Best Localization", "M:15.9949 Best Scan"},
        Arrays.copyOfRange(rows.get(0), n, rows.get(0).length));
    assertArrayEquals(
        new String[]{"sp|P12345|AAA_HUMAN", "AAA",
            "PEPH(0.9000)MIDEK", "0.9", "run1.00321.00321.2",
            "PEPHM(1.0000)IDEK", "1.0", "run1.00321.00321.2"},
        Arrays.copyOfRange(rows.get(1), n, rows.get(1).length));
  }

  /**
   * Each report modification becomes the closest mass searched on its site within 0.02 Da; one
   * with no such mass, or a plexDIA label, is left for the precursor parser to read as before.
   */
  @Test
  public void rewritesReportModificationsAsTheirSearchedMasses() {
    final Map<Character, NavigableMap<Double, String>> searched = new HashMap<>();
    Propagation.collectSearchedMasses("4H(4.9735), 5M(15.9949), 6H(4.9800)", searched);
    Propagation.collectSearchedMasses("N-term(42.0106), 1C(57.0214)", searched);
    final Map<String, Float> unimod = new HashMap<>();
    unimod.put("unimod:1", 42.010565f);
    unimod.put("unimod:4", 57.021464f);
    unimod.put("unimod:35", 15.994915f);
    unimod.put("unimod:1917", 4.978931f);
    unimod.put("unimod:21", 79.966331f);

    // The closer of two His masses wins; the terminal token is matched against N-term masses.
    assertEquals("(42.0106)C(57.0214)PEPH(4.9800)M(15.9949)K",
        Propagation.toSearchedMasses("(UniMod:1)C(UniMod:4)PEPH(UniMod:1917)M(UniMod:35)K",
            searched, unimod));
    // A numeric token is snapped too, so a mass written to fewer decimals still lands.
    assertEquals("PEPM(15.9949)K", Propagation.toSearchedMasses("PEPM(15.995)K", searched, unimod));
    // and one with its sign, as DIA-NN renders a library's [+42.0106]
    assertEquals("(42.0106)C(57.0214)PEPM(15.9949)K",
        Propagation.toSearchedMasses("(+42.0106)C(UniMod:4)PEPM(+15.9949)K", searched, unimod));
    // Nothing searched on that residue, out of the window, a label, or an unknown id: unchanged.
    assertEquals("PEPS(UniMod:21)K",
        Propagation.toSearchedMasses("PEPS(UniMod:21)K", searched, unimod));
    assertEquals("PEPM(16.0200)K", Propagation.toSearchedMasses("PEPM(16.0200)K", searched, unimod));
    assertEquals("PEPK(label-K-H)", Propagation.toSearchedMasses("PEPK(label-K-H)", searched, unimod));
    assertEquals("PEPM(UniMod:99999)K",
        Propagation.toSearchedMasses("PEPM(UniMod:99999)K", searched, unimod));
  }

  /**
   * The marker is removed only where it would otherwise break parsing: the 'n' FragSpecLib and
   * FragCast write, and the '_' or '.' of an older library.
   */
  @Test
  public void stripsOnlyALeadingMarkerInFrontOfAModificationToken() {
    assertEquals("(UniMod:1)PEPTIDEK", Propagation.stripTerminalModMarker("n(UniMod:1)PEPTIDEK"));
    assertEquals("(UniMod:1)PEPTIDEK", Propagation.stripTerminalModMarker("_(UniMod:1)PEPTIDEK"));
    assertEquals("(UniMod:1)PEPTIDEK", Propagation.stripTerminalModMarker(".(UniMod:1)PEPTIDEK"));
    // DIA-NN's own notation, (+42.0106) for a signed mass among it, and anything else, is passed
    // through untouched.
    assertEquals("(UniMod:1)PEPTIDEK", Propagation.stripTerminalModMarker("(UniMod:1)PEPTIDEK"));
    assertEquals("(+42.0106)PEPTIDEK", Propagation.stripTerminalModMarker("(+42.0106)PEPTIDEK"));
    assertEquals("PEPTIC(UniMod:4)DEK", Propagation.stripTerminalModMarker("PEPTIC(UniMod:4)DEK"));
    assertEquals("n[+42.0106]PEPTIDEK", Propagation.stripTerminalModMarker("n[+42.0106]PEPTIDEK"));
    assertEquals("_[+42.0106]PEPTIDEK", Propagation.stripTerminalModMarker("_[+42.0106]PEPTIDEK"));
    assertEquals(".[42.0106]PEPTIDEK", Propagation.stripTerminalModMarker(".[42.0106]PEPTIDEK"));
    assertEquals("n", Propagation.stripTerminalModMarker("n"));
    assertEquals(".", Propagation.stripTerminalModMarker("."));
    assertEquals("", Propagation.stripTerminalModMarker(""));
  }

  /**
   * The protein matrix only ever gets values written into existing columns, and FragDIA writes
   * neither of the two it targets, so the file has to come back byte for byte.
   */
  @Test
  public void leavesAProteinMatrixWithoutNameOrDescriptionColumnsUntouched() throws Exception {
    final String body =
        "Protein.Group\tProtein.Ids\tGlobal.PG.Q.Value\tPG.Quantity\tN.Peptides\tN.Precursors\trun1\n"
            + "P12345\tP12345\t0.01\t1000\t1\t1\t1000\n"
            + "P67890\tP67890\t0.01\t500\t1\t1\t500\n";
    final Path report = run("report.pg_matrix.tsv", body);
    assertEquals(body, new String(Files.readAllBytes(report)));
  }

  /**
   * An N-terminal pyro-carbamidomethyl cysteine as older MSFragger versions reported it: the
   * ammonia-loss offset and the fixed carbamidomethyl as two psm.tsv entries at one position, and
   * as two stacked groups after one residue in the library and the report.
   */
  private static final String PSM_TWO_MODS_ON_ONE_RESIDUE =
      "Spectrum\tSpectrum File\tPeptide\tModified Peptide\tCharge\tAssigned Modifications"
          + "\tProtein\tProtein ID\tEntry Name\tGene\tProtein Description\tMapped Proteins"
          + "\tMapped Genes\tM:15.9949\tM:15.9949 Best Localization\n"
          + "run1.00321.00321.2\trun1.mzML\tCPEPMIDEK\tC[143]PEPM[147]IDEK\t2"
          + "\t1C(-17.0265), 1C(57.0214), 5M(15.9949)"
          + "\tsp|P12345|AAA_HUMAN\tP12345\tAAA_HUMAN\tAAA\tAlpha protein\t\t"
          + "\tCPEPM(1.0000)IDEK\t1.000\n";

  /**
   * Two modifications on one residue used to overrun the precursor parser's modification array,
   * and {@code editReport}'s catch-all then exited the whole run. Both sides now carry the
   * residue's summed mass, so the precursor also finds its localization.
   */
  @Test
  public void matchesAPrecursorWithTwoModificationsOnOneResidue() throws Exception {
    final Path report = run(PSM_TWO_MODS_ON_ONE_RESIDUE, "report.tsv",
        REPORT_HEADER + "\n"
            + "run1\t0\tP12345\tP12345\tC(UniMod:385)(UniMod:4)PEPM(UniMod:35)IDEK2"
            + "\tC(UniMod:385)(UniMod:4)PEPM(UniMod:35)IDEK\tCPEPMIDEK\t2" + REPORT_TAIL + "\n");

    final List<String[]> rows = read(report);
    assertEquals(2, rows.size());
    final int n = REPORT_HEADER.split("\t").length;
    assertArrayEquals(
        new String[]{"sp|P12345|AAA_HUMAN", "AAA", "CPEPM(1.0000)IDEK", "1.0", "run1.00321.00321.2"},
        Arrays.copyOfRange(rows.get(1), n, rows.get(1).length));
  }

  /**
   * Two entries on one residue that cancel: the psm.tsv side keys the residue unmodified, so the report side must too
   * for the precursor to find its localization. A sum written as 9.9E-5 used to leave the two keys apart.
   */
  @Test
  public void matchesAPrecursorWhoseModificationsOnOneResidueCancel() throws Exception {
    final Path report = run(PSM_TWO_MODS_ON_ONE_RESIDUE.replace("1C(-17.0265), 1C(57.0214)", "1C(57.0215), 1C(-57.0214)"),
        "report.tsv",
        REPORT_HEADER + "\n"
            + "run1\t0\tP12345\tP12345\tC(57.0215)(-57.0214)PEPM(UniMod:35)IDEK2"
            + "\tC(57.0215)(-57.0214)PEPM(UniMod:35)IDEK\tCPEPMIDEK\t2" + REPORT_TAIL + "\n");

    final List<String[]> rows = read(report);
    final int n = REPORT_HEADER.split("\t").length;
    assertArrayEquals(
        new String[]{"sp|P12345|AAA_HUMAN", "AAA", "CPEPM(1.0000)IDEK", "1.0", "run1.00321.00321.2"},
        Arrays.copyOfRange(rows.get(1), n, rows.get(1).length));
  }

  /** Stacked groups become one group holding their summed mass; anything unreadable is left. */
  @Test
  public void sumsTheStackedModificationsOfOneSite() {
    final Map<String, Float> unimod = new HashMap<>();
    unimod.put("unimod:1", 42.010565f);
    unimod.put("unimod:4", 57.021464f);
    unimod.put("unimod:5", 43.005814f);

    assertEquals("C(39.9949)PEPK", Propagation.sumStackedModifications("C(-17.0265)(57.0214)PEPK", unimod, NO_LABELS));
    assertEquals("(85.0164)C(39.9950)PEPK",
        Propagation.sumStackedModifications("(UniMod:1)(UniMod:5)C(-17.0265)(UniMod:4)PEPK", unimod, NO_LABELS));
    // One group per site, a label the run does not define, or an unknown id: unchanged.
    assertEquals("C(UniMod:4)PEPK", Propagation.sumStackedModifications("C(UniMod:4)PEPK", unimod, NO_LABELS));
    assertEquals("PEPK(UniMod:4)(label-K-H)",
        Propagation.sumStackedModifications("PEPK(UniMod:4)(label-K-H)", unimod, NO_LABELS));
    assertEquals("C(UniMod:99999)(UniMod:4)PEPK",
        Propagation.sumStackedModifications("C(UniMod:99999)(UniMod:4)PEPK", unimod, NO_LABELS));

    assertEquals("1C(39.9949), 5M(15.9949)",
        Propagation.sumModificationsPerPosition("1C(-17.0265), 1C(57.0214), 5M(15.9949)"));
    assertEquals("N-term(42.0106), 1C(57.0214)",
        Propagation.sumModificationsPerPosition("N-term(42.0106), 1C(57.0214)"));
  }

  /**
   * Mods that cancel leave the site unmodified on both sides. A sum written as 1.0E-4 used to key the report side as
   * C[0.00] while the psm.tsv side could not parse it and keyed the residue unmodified.
   */
  @Test
  public void stackedModificationsThatCancelLeaveTheSiteUnmodifiedOnBothSides() {
    final Map<String, Float> unimod = new HashMap<>();
    assertEquals("5M(15.9949)", Propagation.sumModificationsPerPosition("1C(57.0215), 1C(-57.0214), 5M(15.9949)"));
    assertEquals("CPEPM(15.9949)IDEK", Propagation.sumStackedModifications("C(57.0215)(-57.0214)PEPM(15.9949)IDEK", unimod, NO_LABELS));
  }

  /** A summed site is written with four decimals, never in scientific notation. */
  @Test
  public void summedSitesAreWrittenWithFourDecimals() {
    final Map<String, Float> unimod = new HashMap<>();
    assertEquals("1C(39.9949), 5M(15.9949)", Propagation.sumModificationsPerPosition("1C(-17.0265), 1C(57.0214), 5M(15.9949)"));
    assertEquals("C(39.9949)PEPK", Propagation.sumStackedModifications("C(-17.0265)(57.0214)PEPK", unimod, NO_LABELS));
    assertEquals("C(0.0040)PEPK", Propagation.sumStackedModifications("C(57.0254)(-57.0214)PEPK", unimod, NO_LABELS));
  }

  /**
   * A plexDIA label stacked with another mod, e.g. SILAC on a ubiquitinated K, is summed with the label's mass, as psm.tsv
   * reports the site; Precursor would overrun its modification array on the second token.
   */
  @Test
  public void aLabelStackedWithAnotherModIsSummedWithTheLabelMass() {
    final Map<String, Float> unimod = new HashMap<>();
    unimod.put("unimod:121", 114.042927f);
    final Map<String, Float> labels = new HashMap<>();
    labels.put("label-K-H", 8.014199f);
    assertEquals("PEPK(122.0571)", Propagation.sumStackedModifications("PEPK(UniMod:121)(label-K-H)", unimod, labels));
    assertEquals("PEPK(label-K-H)", Propagation.sumStackedModifications("PEPK(label-K-H)", unimod, labels));
  }

  /**
   * The searched masses include each site's summed mass, so a library token the builder swapped for the closest UniMod
   * entry of that sum (here UniMod:26, 39.994915, for -17.0265 + 57.0214) maps back to the psm.tsv side's text.
   */
  @Test
  public void searchedMassesIncludeTheSummedMassOfASiteListedTwice() {
    final Map<Character, NavigableMap<Double, String>> searched = new HashMap<>();
    Propagation.collectSearchedMasses("1C(-17.0265), 1C(57.0214), 5M(15.9949)", searched);
    final Map<String, Float> unimod = new HashMap<>();
    unimod.put("unimod:26", 39.994915f);
    assertEquals("C(39.9949)PEPM(15.9949)IDEK", Propagation.toSearchedMasses("C(UniMod:26)PEPM(15.9949)IDEK", searched, unimod));
  }
}
