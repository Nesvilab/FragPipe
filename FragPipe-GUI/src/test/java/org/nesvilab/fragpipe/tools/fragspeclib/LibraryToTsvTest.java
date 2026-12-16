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

package org.nesvilab.fragpipe.tools.fragspeclib;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertThrows;
import static org.junit.Assert.assertTrue;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.apache.parquet.conf.PlainParquetConfiguration;
import org.apache.parquet.example.data.Group;
import org.apache.parquet.example.data.simple.SimpleGroupFactory;
import org.apache.parquet.hadoop.ParquetWriter;
import org.apache.parquet.hadoop.example.ExampleParquetWriter;
import org.apache.parquet.io.LocalOutputFile;
import org.apache.parquet.schema.MessageType;
import org.apache.parquet.schema.MessageTypeParser;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;

/**
 * FragSpecLib's library.parquet written as the library.tsv DIA-NN reads, and as the library a
 * prediction server's trainer reads: the Parquet's columns in its order, but for the three
 * FragSpecLib writes to Parquet alone, numbers in plain notation, nulls as empty cells, a library
 * without gene names refused, and, for training, the terminal markers written as '_' and the '+' of
 * a mass dropped, the decoys and the
 * precursors transfer learning skips left out, the same counted without writing anything for FragCast, and a library that keeps
 * fewer than 2 precursors refused.
 */
public class LibraryToTsvTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  /** Some of FragSpecLib's columns, in its types: Float32, text, Int16, and a nullable Float32. */
  private static final MessageType SCHEMA = MessageTypeParser.parseMessageType("message arrow_schema {\n"
      + "  required float PrecursorMz;\n"
      + "  required binary ProteinId (STRING);\n"
      + "  required binary GeneName (STRING);\n"
      + "  required int32 PrecursorCharge (INTEGER(16,true));\n"
      + "  optional float AverageExperimentalRetentionTime;\n"
      + "  required float LibraryIntensity;\n"
      + "}");

  @Test
  public void theTsvHasTheParquetsColumnsAndValues() throws Exception {
    final Path parquet = library(SCHEMA, true);
    final Path tsv = parquet.resolveSibling("library.tsv");

    assertEquals(2, LibraryToTsv.convert(parquet, tsv));

    assertEquals(List.of(
        "PrecursorMz\tProteinId\tGeneName\tPrecursorCharge\tAverageExperimentalRetentionTime\tLibraryIntensity",
        "500.25\tsp|P1|A_HUMAN\tGENE1\t2\t\t0.0001",
        "1234.5677\tP2;P3\t\t3\t10.5\t1"), Files.readAllLines(tsv, StandardCharsets.UTF_8));
    assertEquals("nothing but the TSV is left beside the library", List.of("library.parquet", "library.tsv"), names(parquet.getParent()));
  }

  /** A library.tsv an earlier run left is replaced. */
  @Test
  public void anEarlierTsvIsReplaced() throws Exception {
    final Path parquet = library(SCHEMA, true);
    final Path tsv = parquet.resolveSibling("library.tsv");
    Files.writeString(tsv, "an earlier run's library\n");

    LibraryToTsv.convert(parquet, tsv);

    assertTrue(Files.readString(tsv).startsWith("PrecursorMz\t"));
  }

  /**
   * DIA-NN takes gene names from GeneName: a library without it, as an older FragSpecLib wrote, is
   * refused, and nothing is written.
   */
  @Test
  public void aLibraryWithoutGeneNamesIsRefused() throws Exception {
    final MessageType noGenes = MessageTypeParser.parseMessageType("message arrow_schema {\n"
        + "  required float PrecursorMz;\n"
        + "  required binary ProteinId (STRING);\n"
        + "}");
    final Path parquet = library(noGenes, false);
    final Path tsv = parquet.resolveSibling("library.tsv");

    final IOException e = assertThrows(IOException.class, () -> LibraryToTsv.convert(parquet, tsv));

    assertTrue(e.getMessage(), e.getMessage().contains("GeneName"));
    assertFalse(Files.exists(tsv));
    assertEquals(List.of("library.parquet"), names(parquet.getParent()));
  }

  /**
   * A library to train on is refused a TSV without GeneName, as DIA-NN's is, but the check before
   * FragCast trains on it counts it, as FragCast reads no gene name.
   */
  @Test
  public void aCheckDoesNotNeedGeneNames() throws Exception {
    final MessageType noGenes = MessageTypeParser.parseMessageType("message arrow_schema {\n"
        + "  required binary ProteinId (STRING);\n"
        + "  required binary ModifiedPeptideSequence (STRING);\n"
        + "  required int32 PrecursorCharge (INTEGER(16,true));\n"
        + "}");
    final Path parquet = tmp.newFolder().toPath().resolve("library.parquet");
    final SimpleGroupFactory rows = new SimpleGroupFactory(noGenes);
    try (ParquetWriter<Group> writer = ExampleParquetWriter.builder(new LocalOutputFile(parquet))
        .withConf(new PlainParquetConfiguration()).withType(noGenes).build()) {
      for (String peptide : List.of("PEPK", "PEPTIDEK", "DECOYK")) {
        writer.write(rows.newGroup().append("ProteinId", peptide.equals("DECOYK") ? "rev_P2" : "P1")
            .append("ModifiedPeptideSequence", peptide).append("PrecursorCharge", 2));
      }
    }

    assertEquals(new LibraryToTsv.Written(2, 2, 1, 0, 0, List.of("IsInSourceFragment")),
        LibraryToTsv.check(parquet, "rev_", new TrainingFilter(0)));
    final Path tsv = parquet.resolveSibling("transfer_learning_library.tsv");
    final IOException e = assertThrows(IOException.class,
        () -> LibraryToTsv.convert(parquet, tsv, "rev_", new TrainingFilter(0)));
    assertTrue(e.getMessage(), e.getMessage().contains("GeneName"));
    assertEquals(List.of("library.parquet"), names(parquet.getParent()));
  }

  /**
   * FragSpecLib's library.parquet, its 22 columns in its types: library.tsv's 19, then the three it
   * writes to Parquet alone.
   */
  private static final MessageType FRAGSPECLIB = MessageTypeParser.parseMessageType("message arrow_schema {\n"
      + "  required float PrecursorMz;\n"
      + "  required float ProductMz;\n"
      + "  required binary Annotation (STRING);\n"
      + "  required binary ProteinId (STRING);\n"
      + "  required binary GeneName (STRING);\n"
      + "  required binary PeptideSequence (STRING);\n"
      + "  required binary ModifiedPeptideSequence (STRING);\n"
      + "  required int32 PrecursorCharge (INTEGER(16,true));\n"
      + "  required float LibraryIntensity;\n"
      + "  required float NormalizedRetentionTime;\n"
      + "  required float PrecursorIonMobility;\n"
      + "  required binary FragmentType (STRING);\n"
      + "  required int32 FragmentCharge (INTEGER(16,true));\n"
      + "  required int32 FragmentSeriesNumber (INTEGER(16,true));\n"
      + "  required binary FragmentLossType (STRING);\n"
      + "  optional float AverageExperimentalRetentionTime;\n"
      + "  required binary AllMappedProteins (STRING);\n"
      + "  required binary AllMappedGenes (STRING);\n"
      + "  required int32 Proteotypic (INTEGER(16,true));\n"
      + "  required int32 IsInSourceFragment (INTEGER(16,true));\n"
      + "  required binary ParentPeptide (STRING);\n"
      + "  required binary Localization (STRING);\n"
      + "}");

  /** The 19 columns of the library.tsv FragSpecLib writes, in its order. */
  private static final String TSV_HEADER = String.join("\t", "PrecursorMz", "ProductMz", "Annotation",
      "ProteinId", "GeneName", "PeptideSequence", "ModifiedPeptideSequence", "PrecursorCharge",
      "LibraryIntensity", "NormalizedRetentionTime", "PrecursorIonMobility", "FragmentType",
      "FragmentCharge", "FragmentSeriesNumber", "FragmentLossType", "AverageExperimentalRetentionTime",
      "AllMappedProteins", "AllMappedGenes", "Proteotypic");

  /** The TSV leaves out the three columns FragSpecLib writes to Parquet alone, and keeps every row. */
  @Test
  public void theTsvHasTheNineteenColumnsOfFragSpecLibsTsv() throws Exception {
    final Path parquet = fragSpecLibLibrary();
    final Path tsv = parquet.resolveSibling("library.tsv");

    assertEquals(8, LibraryToTsv.convert(parquet, tsv));

    final List<String> lines = Files.readAllLines(tsv, StandardCharsets.UTF_8);
    assertEquals(TSV_HEADER, lines.get(0));
    assertEquals(19, lines.get(0).split("\t", -1).length);
    assertEquals("500.25\t300.5\ty3^1\tP1\tGENE1\tPEPTIDEK\tPEPTIDEK\t2\t1\t10.5\t0.9\ty\t1\t3\t\t\tP1\tGENE1\t1",
        lines.get(1));
    assertEquals(List.of("PEPTIDEK", "PEPTIDEK", "S[80]PEPK", "S[80]PEPK", "AAAK", "AAAK", "T[80]K", "T[80]K"),
        modifiedPeptides(lines));
  }

  /**
   * The modified sequence is copied as FragSpecLib writes it to DIA-NN's library: 'n' before an
   * N-terminal modification and 'c' before a C-terminal one, by UniMod id or by mass, a mass signed
   * with 4 decimals, and a library FragSpecLib 0.6.0 or older wrote, with '_' and a mass unsigned, or
   * one with '.' as it is. The library to train on has the 'n' and the 'c' written as '_' and each
   * mass without its '+', which the prediction server does not read, and the rest of the sequence as
   * it is.
   */
  @Test
  public void theModifiedSequenceIsCopiedAsItIsButForTheMarkersAndTheSignOfAMassToTrainOn() throws Exception {
    final List<String> sequences = List.of("n(UniMod:1)PEPTIDEKc(UniMod:2)", "n[+123.4567]SAMPLEK[+280.1899]",
        "TESTKc[-12.3456]", "M(UniMod:35)ZEROK[+0.0000]", "_[123.4567]OLDERK_[-12.34]", ".(UniMod:1)DOTK.(UniMod:2)");
    final List<String> trainingSequences = List.of("_(UniMod:1)PEPTIDEK_(UniMod:2)", "_[123.4567]SAMPLEK[280.1899]",
        "TESTK_[-12.3456]", "M(UniMod:35)ZEROK[0.0000]", "_[123.4567]OLDERK_[-12.34]", ".(UniMod:1)DOTK.(UniMod:2)");
    final Object[][] precursors = sequences.stream()
        .map(s -> new Object[] {s, 2, 0, "", ""}).toArray(Object[][]::new);
    final Path parquet = fragSpecLibLibrary(precursors);

    final Path tsv = parquet.resolveSibling("library.tsv");
    assertEquals(12, LibraryToTsv.convert(parquet, tsv));
    final List<String> lines = Files.readAllLines(tsv, StandardCharsets.UTF_8);
    assertEquals(twice(sequences), modifiedPeptides(lines));
    assertEquals(twice(List.of("PEPTIDEK", "SAMPLEK", "TESTK", "MZEROK", "OLDERK", "DOTK")),
        lines.stream().skip(1).map(l -> l.split("\t", -1)[5]).collect(Collectors.toList()));

    final Path training = parquet.resolveSibling("transfer_learning_library.tsv");
    LibraryToTsv.convert(parquet, training, "rev_", TrainingFilter.DEFAULT);
    assertEquals(twice(trainingSequences), modifiedPeptides(Files.readAllLines(training)));
  }

  /**
   * The 'n' before an N-terminal modification and the 'c' before a C-terminal one, one before
   * stacked tokens too, are written as '_', and only the '+' that opens a mass is dropped: a negative
   * mass, a UniMod id, the 'n' and 'c' inside a bracket and a '_' or '.' of an older library are kept
   * as they are, and so is a 'c' before a token a residue follows.
   */
  @Test
  public void theLibraryToTrainOnWritesTheMarkersAsUnderscoresAndAMassWithoutItsPlus() {
    assertEquals("_[42.0106]PEPTM[15.9949]IDEK[114.0429]_[-0.9840]",
        LibraryToTsv.trainingNotation("n[+42.0106]PEPTM[+15.9949]IDEK[+114.0429]c[-0.9840]"));
    assertEquals("_(UniMod:1)PEPTIDEK(UniMod:121)_(UniMod:2)",
        LibraryToTsv.trainingNotation("n(UniMod:1)PEPTIDEK(UniMod:121)c(UniMod:2)"));
    assertEquals("_(UniMod:1)M(UniMod:35)PEPTIDEK", LibraryToTsv.trainingNotation("n(UniMod:1)M(UniMod:35)PEPTIDEK"));
    assertEquals("PEPC[280.1899]TIDEK", LibraryToTsv.trainingNotation("PEPC[+280.1899]TIDEK"));
    assertEquals("PEPTIDEK_(UniMod:2)[12.3456]", LibraryToTsv.trainingNotation("PEPTIDEKc(UniMod:2)[+12.3456]"));
    assertEquals("PEPTIDEK[0.0000]", LibraryToTsv.trainingNotation("PEPTIDEK[+0.0000]"));
    assertEquals("PEPTIDEK", LibraryToTsv.trainingNotation("PEPTIDEK"));
    // An older library: '_', '.', no marker, and a mass unsigned.
    assertEquals("_[42.0106]PEPTM[15.9949]IDEK_[-0.9840]",
        LibraryToTsv.trainingNotation("_[+42.0106]PEPTM[+15.9949]IDEK_[-0.9840]"));
    assertEquals(".(UniMod:1)PEPTIDEK.(UniMod:2)", LibraryToTsv.trainingNotation(".(UniMod:1)PEPTIDEK.(UniMod:2)"));
    assertEquals("(UniMod:1)PEPTIDEK(UniMod:2)", LibraryToTsv.trainingNotation("(UniMod:1)PEPTIDEK(UniMod:2)"));
    assertEquals("S[80]PEPK", LibraryToTsv.trainingNotation("S[80]PEPK"));
    // Not markers: a letter inside a bracket, an n that does not open the sequence, a c a residue follows.
    assertEquals("PEPTIDEK(nc:1)", LibraryToTsv.trainingNotation("PEPTIDEK(nc:1)"));
    assertEquals("PEPTIDEK[Acetyl (Protein N-term) c]", LibraryToTsv.trainingNotation("PEPTIDEK[Acetyl (Protein N-term) c]"));
    assertEquals("Pn(UniMod:1)EPTIDEK", LibraryToTsv.trainingNotation("Pn(UniMod:1)EPTIDEK"));
    assertEquals("PEPc(UniMod:4)TIDEK", LibraryToTsv.trainingNotation("PEPc(UniMod:4)TIDEK"));
    assertEquals("PEPTIDEKc", LibraryToTsv.trainingNotation("PEPTIDEKc"));
    assertEquals("n", LibraryToTsv.trainingNotation("n"));
  }

  /**
   * A TSV library named for training on a prediction server, as an earlier run's library.tsv, is
   * copied with the terminal markers of its ModifiedPeptideSequence written as '_' and each mass
   * without its '+', and every other cell,
   * a '+' in another column and text that is not UTF-8 among them, and every row as it is,
   * replacing an earlier copy. A library without that column is copied as it is, one with no
   * header refused.
   */
  @Test
  public void aNamedTsvLibraryIsCopiedWithItsMassesUnsignedForAServer() throws Exception {
    final Path named = tmp.newFolder().toPath().resolve("library.tsv");
    final byte[] latin1 = "Protéine".getBytes(StandardCharsets.ISO_8859_1);
    final ByteArrayOutputStream bytes = new ByteArrayOutputStream();
    bytes.write(("PrecursorMz\tModifiedPeptideSequence\tProteinId\tNote\r\n"
        + "500.25\tn[+123.4567]PEPTIDEK[+1234.5678]c[-12.3456]\tP1\tn[+1.0]\r\n"
        + "\r\n"
        + "600.5\t_(UniMod:1)SAMPLEK_(UniMod:2)\t").getBytes(StandardCharsets.ISO_8859_1));
    bytes.write(latin1);
    bytes.write("\n700\tS[80]PEPK".getBytes(StandardCharsets.ISO_8859_1));
    Files.write(named, bytes.toByteArray());
    final Path copy = tmp.newFolder().toPath().resolve("transfer_learning_library.tsv");
    Files.writeString(copy, "an earlier copy");

    assertEquals(4, LibraryToTsv.copyForTraining(named, copy));
    final ByteArrayOutputStream expected = new ByteArrayOutputStream();
    expected.write(("PrecursorMz\tModifiedPeptideSequence\tProteinId\tNote\n"
        + "500.25\t_[123.4567]PEPTIDEK[1234.5678]_[-12.3456]\tP1\tn[+1.0]\n"
        + "\n"
        + "600.5\t_(UniMod:1)SAMPLEK_(UniMod:2)\t").getBytes(StandardCharsets.ISO_8859_1));
    expected.write(latin1);
    expected.write("\n700\tS[80]PEPK\n".getBytes(StandardCharsets.ISO_8859_1));
    assertEquals(expected.toString(StandardCharsets.ISO_8859_1),
        new String(Files.readAllBytes(copy), StandardCharsets.ISO_8859_1));
    assertFalse(Files.exists(copy.resolveSibling(copy.getFileName() + ".part")));

    final Path other = tmp.newFolder().toPath().resolve("other.tsv");
    Files.writeString(other, "Modified.Sequence\tPrecursor.Charge\nn[+42.0106]PEPTIDEK\t2\n");
    LibraryToTsv.copyForTraining(other, copy);
    assertEquals(Files.readString(other), Files.readString(copy));

    final Path empty = tmp.newFolder().toPath().resolve("empty.tsv");
    Files.writeString(empty, "");
    assertThrows(IOException.class, () -> LibraryToTsv.copyForTraining(empty, copy));
    assertEquals(Files.readString(other), Files.readString(copy));
  }

  /**
   * The library a prediction server trains on leaves out every row of the precursors the filter
   * skips, counting each precursor once: the in-source fragments always, and those whose sites are
   * not all localized at or above the threshold, a site at exactly the threshold counting as
   * localized and an empty string as probability 0. At 0 only the in-source fragments are left out.
   */
  @Test
  public void theFilterLeavesOutEveryRowOfTheSkippedPrecursors() throws Exception {
    final Path parquet = fragSpecLibLibrary();
    final Path tsv = parquet.resolveSibling("transfer_learning_library.tsv");

    final LibraryToTsv.Written atZero = LibraryToTsv.convert(parquet, tsv, "rev_", new TrainingFilter(0));
    assertEquals(new LibraryToTsv.Written(6, 3, 0, 1, 0, List.of()), atZero);
    assertEquals(List.of("PEPTIDEK", "PEPTIDEK", "S[80]PEPK", "S[80]PEPK", "T[80]K", "T[80]K"),
        modifiedPeptides(Files.readAllLines(tsv)));

    final LibraryToTsv.Written atThreshold = LibraryToTsv.convert(parquet, tsv, "rev_", TrainingFilter.DEFAULT);
    assertEquals(new LibraryToTsv.Written(4, 2, 0, 1, 1, List.of()), atThreshold);
    final List<String> lines = Files.readAllLines(tsv);
    assertEquals(TSV_HEADER, lines.get(0));
    assertEquals(List.of("PEPTIDEK", "PEPTIDEK", "S[80]PEPK", "S[80]PEPK"), modifiedPeptides(lines));

    assertEquals("the whole library, as for DIA-NN, keeps them", 8, LibraryToTsv.convert(parquet, tsv));
  }

  /**
   * A library FragSpecLib wrote before 0.6.0 has neither column: nothing is left out, and the
   * columns the filter would read are named for the warning, the localization only when the site
   * probability is above 0.
   */
  @Test
  public void aLibraryWithoutTheFilterColumnsIsWrittenWhole() throws Exception {
    final Path parquet = library(SCHEMA, true);
    final Path tsv = parquet.resolveSibling("transfer_learning_library.tsv");

    assertEquals(new LibraryToTsv.Written(2, 2, 0, 0, 0, List.of("IsInSourceFragment", "Localization")),
        LibraryToTsv.convert(parquet, tsv, "rev_", TrainingFilter.DEFAULT));
    assertEquals(new LibraryToTsv.Written(2, 2, 0, 0, 0, List.of("IsInSourceFragment")),
        LibraryToTsv.convert(parquet, tsv, "rev_", new TrainingFilter(0)));
    assertEquals("a check, which reads fewer columns, counts the same",
        LibraryToTsv.convert(parquet, tsv, "rev_", TrainingFilter.DEFAULT),
        LibraryToTsv.check(parquet, "rev_", TrainingFilter.DEFAULT));
  }

  /** A library without ProteinId tells no decoy, so none is left out, as FragCast trains on it whole. */
  @Test
  public void aLibraryWithoutProteinIdHasNoDecoy() throws Exception {
    final MessageType noProteins = MessageTypeParser.parseMessageType("message arrow_schema {\n"
        + "  required binary GeneName (STRING);\n"
        + "  required binary ModifiedPeptideSequence (STRING);\n"
        + "  required int32 PrecursorCharge (INTEGER(16,true));\n"
        + "}");
    final Path parquet = tmp.newFolder().toPath().resolve("library.parquet");
    final SimpleGroupFactory rows = new SimpleGroupFactory(noProteins);
    try (ParquetWriter<Group> writer = ExampleParquetWriter.builder(new LocalOutputFile(parquet))
        .withConf(new PlainParquetConfiguration()).withType(noProteins).build()) {
      for (String peptide : List.of("rev_PEPK", "rev_PEPTIDEK")) {
        writer.write(rows.newGroup().append("GeneName", "rev_GENE1").append("ModifiedPeptideSequence", peptide)
            .append("PrecursorCharge", 2));
      }
    }

    assertEquals(new LibraryToTsv.Written(2, 2, 0, 0, 0, List.of("IsInSourceFragment")),
        LibraryToTsv.check(parquet, "rev_", new TrainingFilter(0)));
  }

  /**
   * The command line's options are FragCast's, the probability within [0, 1]. With none, the TSV is
   * the whole library, as for DIA-NN; with any, a library to train on, which leaves out the
   * in-source fragments, and no decoy unless it is given the tag. Neither takes a flag for the
   * in-source fragments any longer.
   */
  @Test
  public void theOptionsAreFragCastsOptions() {
    assertNull(LibraryToTsv.parseTraining(List.of()));
    assertEquals(new LibraryToTsv.Training("rev_", TrainingFilter.DEFAULT),
        LibraryToTsv.parseTraining(List.of("--decoy-prefix", "rev_", "--min-site-prob", "0.9")));
    assertEquals(new LibraryToTsv.Training("", new TrainingFilter(0.5)),
        LibraryToTsv.parseTraining(List.of("--min-site-prob", "0.5")));
    assertEquals(new LibraryToTsv.Training("DECOY_", new TrainingFilter(0)),
        LibraryToTsv.parseTraining(List.of("--decoy-prefix", "DECOY_")));
    assertEquals(List.of("--decoy-prefix", "rev_", "--min-site-prob", "0.9"),
        LibraryToTsv.trainingArgs("rev_", TrainingFilter.DEFAULT));
    assertEquals(List.of("--decoy-prefix", "rev_"), LibraryToTsv.trainingArgs("rev_", new TrainingFilter(0)));
    assertEquals(new LibraryToTsv.Training("rev_", TrainingFilter.DEFAULT),
        LibraryToTsv.parseTraining(LibraryToTsv.trainingArgs("rev_", TrainingFilter.DEFAULT)));
    for (List<String> bad : List.of(List.of("--min-site-prob"), List.of("--min-site-prob", "x"),
        List.of("--min-site-prob", "1.5"), List.of("--min-site-prob", "-0.1"), List.of("--other"),
        List.of("--decoy-prefix"), List.of("--exclude-in-source-fragments"))) {
      assertThrows(bad.toString(), IllegalArgumentException.class, () -> LibraryToTsv.parseTraining(bad));
    }
  }

  /** An option last, with no value after it, is refused as missing its value, not as unknown. */
  @Test
  public void anOptionWithoutValueIsRefusedAsMissingIt() {
    for (List<String> options : List.of(List.of("--min-site-prob"),
        List.of("--decoy-prefix", "rev_", "--min-site-prob"))) {
      final IllegalArgumentException e = assertThrows(options.toString(), IllegalArgumentException.class,
          () -> LibraryToTsv.parseTraining(options));
      assertEquals("--min-site-prob takes a number, which is missing", e.getMessage());
    }
    assertEquals("--decoy-prefix takes the decoy tag, which is missing", assertThrows(IllegalArgumentException.class,
        () -> LibraryToTsv.parseTraining(List.of("--min-site-prob", "0.5", "--decoy-prefix"))).getMessage());
    assertEquals("Unknown option: --other",
        assertThrows(IllegalArgumentException.class, () -> LibraryToTsv.parseTraining(List.of("--other"))).getMessage());
  }

  /**
   * A filter that leaves out every precursor is refused, and writes nothing: the trainer would be
   * given a library with only its header. The message says no precursor is left to train on, what
   * was left out, and the Transfer Learning panel's setting to change; the in-source fragments are
   * always left out, so no setting is named for them. Leaving nothing out, as for DIA-NN, writes the
   * library whole.
   */
  @Test
  public void aFilterThatLeavesOutEveryPrecursorIsRefused() throws Exception {
    final Path parquet = fragSpecLibLibrary(new Object[][] {AAAK_IN_SOURCE_FRAGMENT, T80K_UNLOCALIZED});
    final Path tsv = parquet.resolveSibling("transfer_learning_library.tsv");

    final IOException e = assertThrows(IOException.class,
        () -> LibraryToTsv.convert(parquet, tsv, "rev_", TrainingFilter.DEFAULT));
    assertEquals("every precursor is left out, so no precursor is left to train on (1 in-source fragment, which "
        + "transfer learning always leaves out; 1 with a site localized below the \"Min site localization "
        + "probability\" of 0.9). To train on this library, lower \"Min site localization probability\" in the "
        + "Transfer Learning panel of the Library Builder tab.", e.getMessage());
    assertEquals("nothing is written", List.of("library.parquet"), names(parquet.getParent()));

    assertEquals(4, LibraryToTsv.convert(parquet, tsv));

    // an earlier TSV is left as it was
    final IOException again = assertThrows(IOException.class,
        () -> LibraryToTsv.convert(parquet, tsv, "rev_", TrainingFilter.DEFAULT));
    assertEquals(e.getMessage(), again.getMessage());
    assertEquals(5, Files.readAllLines(tsv).size());
  }

  /**
   * Training needs at least 2 precursors, which FragCast splits into the ones it trains on and the
   * ones it selects its model with: a filter that keeps 1 is refused too, and the message names the
   * site probability only when it left a precursor out, as it would otherwise change nothing.
   */
  @Test
  public void aFilterThatKeepsOnePrecursorIsRefused() throws Exception {
    final Path parquet = fragSpecLibLibrary(new Object[][] {AAAK_IN_SOURCE_FRAGMENT, T80K_UNLOCALIZED});
    final Path tsv = parquet.resolveSibling("transfer_learning_library.tsv");

    final IOException e = assertThrows(IOException.class,
        () -> LibraryToTsv.convert(parquet, tsv, "rev_", new TrainingFilter(0)));
    assertEquals("every precursor but 1 is left out, so only 1 is left to train on, and training needs at least 2"
        + " (1 in-source fragment, which transfer learning always leaves out)", e.getMessage());
    assertEquals("nothing is written", List.of("library.parquet"), names(parquet.getParent()));

    final Path unlocalized = fragSpecLibLibrary(new Object[][] {PEPTIDEK, T80K_UNLOCALIZED});
    assertEquals("every precursor but 1 is left out, so only 1 is left to train on, and training needs at least 2"
        + " (1 with a site localized below the \"Min site localization probability\" of 0.5). To train on this"
        + " library, lower \"Min site localization probability\" in the Transfer Learning panel of the Library"
        + " Builder tab.", assertThrows(IOException.class,
        () -> LibraryToTsv.check(unlocalized, "rev_", new TrainingFilter(0.5))).getMessage());

    // with a third precursor, 2 are left
    final Path three = fragSpecLibLibrary(new Object[][] {AAAK_IN_SOURCE_FRAGMENT, T80K_UNLOCALIZED, PEPTIDEK});
    assertEquals(new LibraryToTsv.Written(4, 2, 0, 1, 0, List.of()), LibraryToTsv.convert(three,
        three.resolveSibling("transfer_learning_library.tsv"), "rev_", new TrainingFilter(0)));
  }

  /**
   * A library with no precursor, or 1, leaves too few to train on whatever the filter; as for
   * DIA-NN, it is written.
   */
  @Test
  public void aLibraryWithTooFewPrecursorsIsRefused() throws Exception {
    final Path parquet = fragSpecLibLibrary(new Object[0][]);
    final Path tsv = parquet.resolveSibling("transfer_learning_library.tsv");

    for (TrainingFilter filter : List.of(new TrainingFilter(0), TrainingFilter.DEFAULT)) {
      final IOException e = assertThrows(IOException.class, () -> LibraryToTsv.convert(parquet, tsv, "rev_", filter));
      assertEquals("the library has no precursor, so no precursor is left to train on", e.getMessage());
      assertFalse(Files.exists(tsv));
    }
    assertEquals(0, LibraryToTsv.convert(parquet, tsv));
    assertEquals(List.of(TSV_HEADER), Files.readAllLines(tsv));

    final Path one = fragSpecLibLibrary(new Object[][] {PEPTIDEK});
    assertEquals("the library has only 1 precursor, and training needs at least 2", assertThrows(IOException.class,
        () -> LibraryToTsv.check(one, "rev_", TrainingFilter.DEFAULT)).getMessage());
  }

  /**
   * Transfer learning leaves out the decoys, as FragCast does: the precursors every protein of which
   * starts with the decoy tag, counted before the in-source fragments, so a decoy that is an
   * in-source fragment is counted as a decoy. An empty tag leaves none out, and DIA-NN's library
   * keeps them.
   */
  @Test
  public void theDecoysAreLeftOut() throws Exception {
    final Path parquet = fragSpecLibLibrary(new Object[][] {
        PEPTIDEK,
        {"DECOYK", 2, 0, "", "", "rev_P2"},
        {"SHAREDK", 2, 0, "", "", "rev_P3;P4"},
        {"DECOYSK", 2, 1, "DECOYSKLLR", "", " rev_P5 ; rev_P6 ;"},
        {"NOPROTEINK", 2, 0, "", "", ""},
    });
    final Path tsv = parquet.resolveSibling("transfer_learning_library.tsv");

    assertEquals(new LibraryToTsv.Written(6, 3, 2, 0, 0, List.of()),
        LibraryToTsv.convert(parquet, tsv, "rev_", new TrainingFilter(0)));
    assertEquals(List.of("PEPTIDEK", "PEPTIDEK", "SHAREDK", "SHAREDK", "NOPROTEINK", "NOPROTEINK"),
        modifiedPeptides(Files.readAllLines(tsv)));

    assertEquals(new LibraryToTsv.Written(8, 4, 0, 1, 0, List.of()),
        LibraryToTsv.convert(parquet, tsv, "", new TrainingFilter(0)));
    assertEquals(10, LibraryToTsv.convert(parquet, tsv));
    assertTrue(modifiedPeptides(Files.readAllLines(tsv)).contains("DECOYK"));
  }

  /**
   * Decoys and in-source fragments that leave too few precursors are named in the message, but no
   * setting is: they are always left out.
   */
  @Test
  public void decoysThatLeaveTooFewAreNamedWithNoSettingToChange() throws Exception {
    final Path parquet = fragSpecLibLibrary(new Object[][] {PEPTIDEK, {"DECOYK", 2, 0, "", "", "DECOY_P2"}});

    assertEquals("every precursor but 1 is left out, so only 1 is left to train on, and training needs at least 2"
        + " (1 decoy, whose proteins all start with the decoy tag \"DECOY_\")", assertThrows(IOException.class,
        () -> LibraryToTsv.check(parquet, "DECOY_", TrainingFilter.DEFAULT)).getMessage());
    assertEquals("every precursor is left out, so no precursor is left to train on (2 decoys, whose proteins all start"
            + " with the decoy tag \"DECOY_\"; 1 with a site localized below the \"Min site localization probability\""
            + " of 0.9). To train on this library, lower \"Min site localization probability\" in the Transfer"
            + " Learning panel of the Library Builder tab.",
        LibraryToTsv.tooFewLeftMessage("DECOY_", TrainingFilter.DEFAULT, 0, 2, 0, 1));
    assertEquals("every precursor is left out, so no precursor is left to train on (1 decoy, whose proteins all start"
            + " with the decoy tag \"rev_\"; 2 in-source fragments, which transfer learning always leaves out)",
        LibraryToTsv.tooFewLeftMessage("rev_", TrainingFilter.DEFAULT, 0, 1, 2, 0));
  }

  /**
   * Before FragCast trains on library.parquet itself, the same precursors are counted, and refused,
   * as for a prediction server, and nothing is written.
   */
  @Test
  public void aCheckCountsWhatAConversionWouldWriteAndWritesNothing() throws Exception {
    final Path parquet = fragSpecLibLibrary();
    final Path tsv = parquet.resolveSibling("transfer_learning_library.tsv");
    for (TrainingFilter filter : List.of(new TrainingFilter(0), TrainingFilter.DEFAULT)) {
      final LibraryToTsv.Written counted = LibraryToTsv.check(parquet, "rev_", filter);
      assertEquals(List.of("library.parquet"), names(parquet.getParent()));
      assertEquals(filter.toString(), LibraryToTsv.convert(parquet, tsv, "rev_", filter), counted);
      Files.delete(tsv);
    }

    final IOException checked = assertThrows(IOException.class,
        () -> LibraryToTsv.check(parquet, "rev_", new TrainingFilter(0.91)));
    final IOException converted = assertThrows(IOException.class,
        () -> LibraryToTsv.convert(parquet, tsv, "rev_", new TrainingFilter(0.91)));
    assertEquals(converted.getMessage(), checked.getMessage());
    assertEquals(List.of("library.parquet"), names(parquet.getParent()));
  }

  /** The ModifiedPeptideSequence of each row of a TSV library, the header left out. */
  private static List<String> modifiedPeptides(List<String> lines) {
    return lines.stream().skip(1).map(l -> l.split("\t", -1)[6]).collect(Collectors.toList());
  }

  /** Each of {@code values} twice, as the two rows of a precursor have it. */
  private static List<String> twice(List<String> values) {
    return values.stream().flatMap(s -> Stream.of(s, s)).collect(Collectors.toList());
  }

  /** A peptide carrying no localized modification. */
  private static final Object[] PEPTIDEK = {"PEPTIDEK", 2, 0, "", ""};
  /** An in-source fragment of AAAKLLR, carrying no localized modification. */
  private static final Object[] AAAK_IN_SOURCE_FRAGMENT = {"AAAK", 2, 1, "AAAKLLR", ""};
  /** A phospho peptide whose PSMs had no localization. */
  private static final Object[] T80K_UNLOCALIZED = {"T[80]K", 3, 0, "", "STY:79.9663="};

  /**
   * A library.parquet as FragSpecLib writes it, two fragments per precursor: PEPTIDEK, carrying no
   * localized modification; S[80]PEPK, its phospho site at exactly 0.9, the default; AAAK, an in-source fragment of AAAKLLR; and
   * T[80]K, whose PSMs had no localization.
   */
  private Path fragSpecLibLibrary() throws IOException {
    return fragSpecLibLibrary(new Object[][] {
        PEPTIDEK,
        {"S[80]PEPK", 2, 0, "", "STY:79.9663=S(0.9000)PEPK"},
        AAAK_IN_SOURCE_FRAGMENT,
        T80K_UNLOCALIZED,
    });
  }

  /**
   * A library.parquet as FragSpecLib writes it, two fragments for each of {@code precursors}: its
   * modified sequence, charge, IsInSourceFragment, ParentPeptide and Localization, and its
   * ProteinId when given, P1 otherwise.
   */
  private Path fragSpecLibLibrary(Object[][] precursors) throws IOException {
    final Path parquet = tmp.newFolder().toPath().resolve("library.parquet");
    final SimpleGroupFactory rows = new SimpleGroupFactory(FRAGSPECLIB);
    try (ParquetWriter<Group> writer = ExampleParquetWriter.builder(new LocalOutputFile(parquet))
        .withConf(new PlainParquetConfiguration())
        .withType(FRAGSPECLIB)
        .build()) {
      for (Object[] p : precursors) {
        final String modified = (String) p[0];
        final String bare = modified.replaceAll("\\[[^]]*]|\\([^)]*\\)|[._nc]", "");
        for (int number = 3; number <= 4; ++number) {
          writer.write(rows.newGroup().append("PrecursorMz", 500.25f).append("ProductMz", 300.5f)
              .append("Annotation", "y" + number + "^1").append("ProteinId", p.length > 5 ? (String) p[5] : "P1")
              .append("GeneName", "GENE1")
              .append("PeptideSequence", bare).append("ModifiedPeptideSequence", modified)
              .append("PrecursorCharge", (int) p[1]).append("LibraryIntensity", 1f)
              .append("NormalizedRetentionTime", 10.5f).append("PrecursorIonMobility", 0.9f)
              .append("FragmentType", "y").append("FragmentCharge", 1).append("FragmentSeriesNumber", number)
              .append("FragmentLossType", "").append("AllMappedProteins", "P1").append("AllMappedGenes", "GENE1")
              .append("Proteotypic", 1).append("IsInSourceFragment", (int) p[2])
              .append("ParentPeptide", (String) p[3]).append("Localization", (String) p[4]));
        }
      }
    }
    return parquet;
  }

  /** library.parquet in a folder of its own, with two rows of {@code schema}'s columns. */
  private Path library(MessageType schema, boolean withGenes) throws IOException {
    final Path parquet = tmp.newFolder().toPath().resolve("library.parquet");
    final SimpleGroupFactory rows = new SimpleGroupFactory(schema);
    try (ParquetWriter<Group> writer = ExampleParquetWriter.builder(new LocalOutputFile(parquet))
        .withConf(new PlainParquetConfiguration())
        .withType(schema)
        .build()) {
      if (withGenes) {
        writer.write(rows.newGroup().append("PrecursorMz", 500.25f).append("ProteinId", "sp|P1|A_HUMAN")
            .append("GeneName", "GENE1").append("PrecursorCharge", 2).append("LibraryIntensity", 1.0E-4f));
        writer.write(rows.newGroup().append("PrecursorMz", 1234.5677f).append("ProteinId", "P2;P3")
            .append("GeneName", "").append("PrecursorCharge", 3)
            .append("AverageExperimentalRetentionTime", 10.5f).append("LibraryIntensity", 1f));
      } else {
        writer.write(rows.newGroup().append("PrecursorMz", 500.25f).append("ProteinId", "P1"));
      }
    }
    return parquet;
  }

  private static List<String> names(Path dir) throws IOException {
    try (Stream<Path> files = Files.list(dir)) {
      return files.map(p -> p.getFileName().toString()).sorted().collect(Collectors.toList());
    }
  }
}
