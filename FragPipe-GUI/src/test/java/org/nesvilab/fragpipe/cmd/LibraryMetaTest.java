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

import static org.junit.Assert.assertArrayEquals;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertThrows;
import static org.junit.Assert.assertTrue;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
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
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.tools.enums.CleavageType;
import org.nesvilab.fragpipe.tools.fragger.MsfraggerParams;

/**
 * The library metadata the spectral library builders write into the Parquet footer FragDIA reads:
 * the enzymes {@link CmdDeNovoMerge#digestionArgs} would pass, but upper-cased, with a blank sense as
 * C, the initial-Met clip as a value, the enzymes' names when every one has a name, and the FASTA;
 * in the order the builders wrote them when they took them as flags. And the file it is handed over
 * in, which reads back as those pairs under the builders' rules, a builder's own settings added
 * after them, and the footer they are read back from.
 */
public class LibraryMetaTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  // ── the pairs ─────────────────────────────────────────────────────────

  /** The shipped closed search: strict trypsin, no enzyme 2, fully enzymatic, the initial M clipped. */
  @Test
  public void theDefaultSearchIsStrictTrypsin() {
    assertEquals(List.of("search_enzyme_name_1 = stricttrypsin", "search_enzyme_cut_1 = KR",
        "search_enzyme_nocut_1 = @", "search_enzyme_sense_1 = C", "num_enzyme_termini = 2",
        "clip_nTerm_M = 1"), lines(LibraryMeta.of(new MsfraggerParams(), null)));
  }

  /** As the Nonspecific workflows ship it: '@' is a cut that cuts nothing, not a blank one. */
  @Test
  public void aNonspecificSearchCutsAtTheAt() {
    final MsfraggerParams params = new MsfraggerParams();
    set(params, MsfraggerParams.PROP_search_enzyme_name_1, "nonspecific");
    set(params, MsfraggerParams.PROP_search_enzyme_cut_1, "@");
    set(params, MsfraggerParams.PROP_search_enzyme_nocut_1, "");
    params.setNumEnzymeTermini(CleavageType.NONSPECIFIC);
    assertEquals(List.of("search_enzyme_name_1 = nonspecific", "search_enzyme_cut_1 = @",
        "search_enzyme_nocut_1 = @", "search_enzyme_sense_1 = C", "num_enzyme_termini = 0",
        "clip_nTerm_M = 1"), lines(LibraryMeta.of(params, null)));
  }

  @Test
  public void trypsinKeepsItsNoCut() {
    final MsfraggerParams params = new MsfraggerParams();
    set(params, MsfraggerParams.PROP_search_enzyme_name_1, "trypsin");
    set(params, MsfraggerParams.PROP_search_enzyme_nocut_1, "P");
    assertEquals(List.of("search_enzyme_name_1 = trypsin", "search_enzyme_cut_1 = KR",
        "search_enzyme_nocut_1 = P", "search_enzyme_sense_1 = C", "num_enzyme_termini = 2",
        "clip_nTerm_M = 1"), lines(LibraryMeta.of(params, null)));
  }

  @Test
  public void aBlankNoCutIsTheAtThatMatchesNoResidue() {
    final MsfraggerParams params = new MsfraggerParams();
    set(params, MsfraggerParams.PROP_search_enzyme_nocut_1, "  ");
    assertEquals("@", LibraryMeta.of(params, null).pairs().get("search_enzyme_nocut_1"));
  }

  /**
   * Every key there can be, in the order the builders wrote the footer when they took the rule as
   * flags: enzyme by enzyme, then the two settings both share, then the FASTA.
   */
  @Test
  public void enzyme2JoinsWhenItsCutIsNotBlank() {
    final MsfraggerParams params = new MsfraggerParams();
    set(params, MsfraggerParams.PROP_search_enzyme_name_1, "trypsin");
    set(params, MsfraggerParams.PROP_search_enzyme_nocut_1, "P");
    set(params, MsfraggerParams.PROP_search_enzyme_name_2, "aspn");
    set(params, MsfraggerParams.PROP_search_enzyme_cut_2, "D");
    set(params, MsfraggerParams.PROP_search_enzyme_nocut_2, "");
    set(params, MsfraggerParams.PROP_search_enzyme_sense_2, "N");
    final Path fasta = Path.of("db", "search.fasta");
    assertEquals(List.of(
        "search_enzyme_name_1 = trypsin", "search_enzyme_cut_1 = KR", "search_enzyme_nocut_1 = P",
        "search_enzyme_sense_1 = C",
        "search_enzyme_name_2 = aspn", "search_enzyme_cut_2 = D", "search_enzyme_nocut_2 = @",
        "search_enzyme_sense_2 = N",
        "num_enzyme_termini = 2", "clip_nTerm_M = 1", "database_name = " + abs(fasta)),
        lines(LibraryMeta.of(params, fasta.toString())));
  }

  /** As glyco-N-DIA ships enzyme 2: a name, a no-cut and a sense, but no cut. */
  @Test
  public void enzyme2WithABlankCutIsLeftOutWhateverItsOtherFields() {
    final MsfraggerParams params = new MsfraggerParams();
    set(params, MsfraggerParams.PROP_search_enzyme_name_2, "argc");
    set(params, MsfraggerParams.PROP_search_enzyme_cut_2, " ");
    set(params, MsfraggerParams.PROP_search_enzyme_nocut_2, "P");
    set(params, MsfraggerParams.PROP_search_enzyme_sense_2, "N");
    assertEquals(lines(LibraryMeta.of(new MsfraggerParams(), null)),
        lines(LibraryMeta.of(params, null)));
  }

  /** With enzyme 2 there, a blank cut of enzyme 1 is the '@', as MSFragger reads it. */
  @Test
  public void aBlankCut1BesideEnzyme2IsTheAt() {
    final MsfraggerParams params = new MsfraggerParams();
    set(params, MsfraggerParams.PROP_search_enzyme_name_1, "none");
    set(params, MsfraggerParams.PROP_search_enzyme_cut_1, "");
    set(params, MsfraggerParams.PROP_search_enzyme_name_2, "gluc");
    set(params, MsfraggerParams.PROP_search_enzyme_cut_2, "DE");
    set(params, MsfraggerParams.PROP_search_enzyme_sense_2, "C");
    final Map<String, String> pairs = LibraryMeta.of(params, null).pairs();
    assertEquals(List.of("@", "DE"), values("search_enzyme_cut_", pairs));
    assertEquals(List.of("none", "gluc"), values("search_enzyme_name_", pairs));
  }

  /** MSFragger skips an enzyme with a blank cut and, with neither left, searches strict trypsin. */
  @Test
  public void bothCutsBlankAreStrictTrypsinWhateverEnzyme1Says() {
    final MsfraggerParams params = new MsfraggerParams();
    set(params, MsfraggerParams.PROP_search_enzyme_name_1, "custom");
    set(params, MsfraggerParams.PROP_search_enzyme_cut_1, " ");
    set(params, MsfraggerParams.PROP_search_enzyme_nocut_1, "P");
    set(params, MsfraggerParams.PROP_search_enzyme_sense_1, "N");
    set(params, MsfraggerParams.PROP_search_enzyme_cut_2, "");
    assertEquals(List.of("search_enzyme_name_1 = stricttrypsin", "search_enzyme_cut_1 = KR",
        "search_enzyme_nocut_1 = @", "search_enzyme_sense_1 = C", "num_enzyme_termini = 2",
        "clip_nTerm_M = 1"), lines(LibraryMeta.of(params, null)));
  }

  /** One name per enzyme or none, so one enzyme without a name drops them all. */
  @Test
  public void aBlankOrNullNameNamesNoEnzyme() {
    final MsfraggerParams blank = new MsfraggerParams();
    set(blank, MsfraggerParams.PROP_search_enzyme_name_1, " ");
    final Map<String, String> blankPairs = LibraryMeta.of(blank, null).pairs();
    assertEquals(List.of(), values("search_enzyme_name_", blankPairs));
    assertEquals(List.of("KR"), values("search_enzyme_cut_", blankPairs));

    // MSFragger's parameter files name an unset enzyme 2 "null"
    final MsfraggerParams nullName2 = new MsfraggerParams();
    set(nullName2, MsfraggerParams.PROP_search_enzyme_name_2, "null");
    set(nullName2, MsfraggerParams.PROP_search_enzyme_cut_2, "D");
    set(nullName2, MsfraggerParams.PROP_search_enzyme_sense_2, "N");
    final Map<String, String> pairs = LibraryMeta.of(nullName2, null).pairs();
    assertEquals(pairs.toString(), List.of(), values("search_enzyme_name_", pairs));
    assertEquals(List.of("KR", "D"), values("search_enzyme_cut_", pairs));

    final MsfraggerParams nullName1 = new MsfraggerParams();
    set(nullName1, MsfraggerParams.PROP_search_enzyme_name_1, "null");
    assertEquals(List.of(), values("search_enzyme_name_", LibraryMeta.of(nullName1, null).pairs()));
  }

  /** An enzyme 2 left out is never asked for a name, "null" or not. */
  @Test
  public void theNameOfAnEnzymeLeftOutDoesNotCount() {
    final MsfraggerParams params = new MsfraggerParams();
    set(params, MsfraggerParams.PROP_search_enzyme_name_2, "null");
    set(params, MsfraggerParams.PROP_search_enzyme_cut_2, "");
    assertEquals(List.of("stricttrypsin"),
        values("search_enzyme_name_", LibraryMeta.of(params, null).pairs()));
  }

  @Test
  public void theInitialMetClipIsAlwaysStatedAsAValue() {
    final MsfraggerParams params = new MsfraggerParams();
    params.setClipNTermM(true);
    assertEquals("1", LibraryMeta.of(params, null).pairs().get("clip_nTerm_M"));
    params.setClipNTermM(false);
    assertEquals("0", LibraryMeta.of(params, null).pairs().get("clip_nTerm_M"));
  }

  @Test
  public void theEnzymaticTerminiAreMsfraggersParameterValue() {
    final List<CleavageType> types = List.of(
        CleavageType.ENZYMATIC, CleavageType.SEMI, CleavageType.SEMI_N_TERM, CleavageType.NONSPECIFIC);
    final List<String> expected = List.of("2", "1", "3", "0");
    for (int i = 0; i < types.size(); i++) {
      final MsfraggerParams params = new MsfraggerParams();
      params.setNumEnzymeTermini(types.get(i));
      assertEquals(types.get(i).toString(), expected.get(i),
          LibraryMeta.of(params, null).pairs().get("num_enzyme_termini"));
    }
  }

  /** The builders took no lower case: the residues and the sense are upper-cased, the names are not. */
  @Test
  public void lowerCaseResiduesAndSenseAreUpperCased() {
    final MsfraggerParams params = new MsfraggerParams();
    set(params, MsfraggerParams.PROP_search_enzyme_name_1, "Trypsin");
    set(params, MsfraggerParams.PROP_search_enzyme_cut_1, " kr ");
    set(params, MsfraggerParams.PROP_search_enzyme_nocut_1, "p");
    set(params, MsfraggerParams.PROP_search_enzyme_sense_1, "c");
    set(params, MsfraggerParams.PROP_search_enzyme_name_2, "lysn");
    set(params, MsfraggerParams.PROP_search_enzyme_cut_2, "k");
    set(params, MsfraggerParams.PROP_search_enzyme_sense_2, "n");
    final Map<String, String> pairs = LibraryMeta.of(params, null).pairs();
    assertEquals(List.of("KR", "K"), values("search_enzyme_cut_", pairs));
    assertEquals(List.of("P", "@"), values("search_enzyme_nocut_", pairs));
    assertEquals(List.of("C", "N"), values("search_enzyme_sense_", pairs));
    assertEquals(List.of("Trypsin", "lysn"), values("search_enzyme_name_", pairs));
  }

  /**
   * The MSFragger tab turns each character it refuses into '@', which matches no residue, but the
   * residues are letters only or a lone '@': the '@' and anything else that is not a letter go.
   */
  @Test
  public void residuesKeepOnlyTheirLettersOrAreTheAt() {
    final MsfraggerParams params = new MsfraggerParams();
    set(params, MsfraggerParams.PROP_search_enzyme_name_1, "custom");
    set(params, MsfraggerParams.PROP_search_enzyme_cut_1, "@KR");
    set(params, MsfraggerParams.PROP_search_enzyme_nocut_1, "P@");
    set(params, MsfraggerParams.PROP_search_enzyme_name_2, "custom2");
    set(params, MsfraggerParams.PROP_search_enzyme_cut_2, "d,e");
    set(params, MsfraggerParams.PROP_search_enzyme_nocut_2, "@@");
    set(params, MsfraggerParams.PROP_search_enzyme_sense_2, "N");
    final Map<String, String> pairs = LibraryMeta.of(params, null).pairs();
    assertEquals(List.of("KR", "DE"), values("search_enzyme_cut_", pairs));
    assertEquals(List.of("P", "@"), values("search_enzyme_nocut_", pairs));

    final MsfraggerParams atAt = new MsfraggerParams();
    set(atAt, MsfraggerParams.PROP_search_enzyme_cut_1, "@@");
    assertEquals(List.of("@"), values("search_enzyme_cut_", LibraryMeta.of(atAt, null).pairs()));
  }

  /** No default sense; MSFragger's is C. */
  @Test
  public void aBlankSenseIsC() {
    final MsfraggerParams params = new MsfraggerParams();
    set(params, MsfraggerParams.PROP_search_enzyme_sense_1, "");
    set(params, MsfraggerParams.PROP_search_enzyme_cut_2, "D");
    set(params, MsfraggerParams.PROP_search_enzyme_name_2, "aspn");
    set(params, MsfraggerParams.PROP_search_enzyme_sense_2, " ");
    assertEquals(List.of("C", "C"), values("search_enzyme_sense_", LibraryMeta.of(params, null).pairs()));
  }

  /** The FASTA in the one form FragDIA is given it, last. */
  @Test
  public void theFastaIsRecordedAbsoluteAndNormalized() {
    final String fasta = Path.of("db", "..", "db", "search.fasta").toString();
    final Map<String, String> pairs = LibraryMeta.of(new MsfraggerParams(), fasta).pairs();
    assertEquals(abs(Path.of("db", "search.fasta")), pairs.get("database_name"));
    assertEquals(CmdFragSpecLib.fastaArg(fasta), pairs.get("database_name"));
    assertEquals("database_name", new ArrayList<>(pairs.keySet()).get(pairs.size() - 1));
  }

  @Test
  public void noFastaRecordsNoDatabase() {
    assertFalse(LibraryMeta.of(new MsfraggerParams(), null).pairs().containsKey("database_name"));
    assertFalse(LibraryMeta.of(new MsfraggerParams(), "").pairs().containsKey("database_name"));
  }

  // ── the file ──────────────────────────────────────────────────────────

  @Test
  public void theFileIsACommentLineThenOneKeyValueLinePerPair() {
    final LibraryMeta meta = LibraryMeta.of(new MsfraggerParams(), "search.fasta");
    final String text = meta.text();
    assertTrue(text, text.startsWith("# "));
    assertTrue(text, text.endsWith("\n"));
    assertFalse(text, text.contains("\r"));
    final List<String> lines = Arrays.asList(text.split("\n"));
    assertEquals(lines(meta), lines.subList(1, lines.size()));
  }

  /** Read by the rules the builders read it by, the file gives back every pair, in order. */
  @Test
  public void theFileReadsBackAsThePairsInOrder() {
    final MsfraggerParams params = new MsfraggerParams();
    set(params, MsfraggerParams.PROP_search_enzyme_cut_2, "D");
    set(params, MsfraggerParams.PROP_search_enzyme_name_2, "aspn");
    final LibraryMeta meta = LibraryMeta.of(params, "search.fasta");
    assertEquals(entries(meta.pairs()), readBack(meta.text()));
  }

  /** No inline comment and a split at the first '=': a FASTA path may hold either, and an empty value is one. */
  @Test
  public void aHashOrAnEqualsSignInAValueAndAnEmptyValueReadBack() {
    final Map<String, String> pairs = new LinkedHashMap<>();
    pairs.put("database_name", "C:\\db #2\\a=b.fasta");
    pairs.put("search_enzyme_name_1", "");
    final LibraryMeta meta = new LibraryMeta(pairs);
    assertEquals(entries(pairs), readBack(meta.text()));
  }

  /** A pair that would not read back as it is: a line break, a trimmed end, or a key that is no key. */
  @Test
  public void aPairThatWouldNotReadBackIsRefused() {
    for (String value : List.of("a\nb", " C:\\db.fasta", "/data/db.fasta ", "db.fasta\t", "db.fasta\r")) {
      final LibraryMeta meta = new LibraryMeta(Map.of("database_name", value));
      final IllegalArgumentException e = assertThrows(value, IllegalArgumentException.class, meta::text);
      assertTrue(e.getMessage(), e.getMessage().contains("database_name"));
    }
    for (String key : List.of("", "#key", "a=b", " key", "key\t", "k\ney")) {
      assertThrows(key, IllegalArgumentException.class, new LibraryMeta(Map.of(key, "v"))::text);
    }
  }

  @Test
  public void theFileIsWrittenInUtf8WithoutABom() throws Exception {
    final LibraryMeta meta = LibraryMeta.of(new MsfraggerParams(), Path.of("données", "db.fasta").toString());
    final Path file = tmp.getRoot().toPath().resolve("fragspeclib.meta");
    meta.write(file, false);
    final byte[] bytes = Files.readAllBytes(file);
    assertArrayEquals(meta.text().getBytes(StandardCharsets.UTF_8), bytes);
    assertEquals('#', bytes[0]);
  }

  /**
   * A dry run writes nothing, even into a directory that exists, where the file an earlier run left
   * is kept as it was; the pairs are checked all the same.
   */
  @Test
  public void aDryRunWritesNothingButChecksThePairs() throws Exception {
    final Path file = tmp.newFolder("earlier").toPath().resolve("fragcast.meta");
    final LibraryMeta meta = LibraryMeta.of(new MsfraggerParams(), "search.fasta");
    meta.write(file, true);
    assertFalse(Files.exists(file));
    final String earlier = "num_enzyme_termini = 2\n";
    Files.writeString(file, earlier);
    meta.write(file, true);
    assertEquals(earlier, Files.readString(file));
    assertThrows(IllegalArgumentException.class,
        () -> new LibraryMeta(Map.of("database_name", "db.fasta ")).write(file, true));
    assertEquals(earlier, Files.readString(file));
  }

  /** Nothing is written into a directory that was not made, but the pairs are checked. */
  @Test
  public void nothingIsWrittenIntoADirectoryNotMade() throws Exception {
    final Path dir = tmp.getRoot().toPath().resolve("not-made");
    final Path file = dir.resolve("fragcast.meta");
    LibraryMeta.of(new MsfraggerParams(), "search.fasta").write(file, false);
    assertFalse(Files.exists(dir));
    assertThrows(IllegalArgumentException.class,
        () -> new LibraryMeta(Map.of("database_name", "db.fasta ")).write(file, false));
    assertFalse(Files.exists(dir));
  }

  // ── a builder's own settings, and the footer ──────────────────────────

  /**
   * A builder's own settings follow the pairs, in their order, and read back from the file, an empty
   * value as one. The metadata they are added to is left as it was, so the predictors, which are
   * handed it, record none of FragSpecLib's settings; a key it has already is refused.
   */
  @Test
  public void settingsFollowThePairsAndLeaveTheMetadataAsItWas() {
    final LibraryMeta meta = LibraryMeta.of(new MsfraggerParams(), "search.fasta");
    final Map<String, String> before = new LinkedHashMap<>(meta.pairs());
    final Map<String, String> settings = new LinkedHashMap<>();
    settings.put("fragspeclib.rt-ref", "auto");
    settings.put("fragspeclib.mod-tag", "");
    final LibraryMeta built = meta.and(settings);
    final List<String> expected = new ArrayList<>(lines(meta));
    expected.addAll(List.of("fragspeclib.rt-ref = auto", "fragspeclib.mod-tag = "));
    assertEquals(expected, lines(built));
    assertEquals(entries(built.pairs()), readBack(built.text()));
    assertEquals(before, meta.pairs());
    assertTrue(meta.pairs().keySet().stream().noneMatch(k -> k.startsWith(CmdFragSpecLib.SETTING_PREFIX)));
    assertThrows(IllegalArgumentException.class, () -> meta.and(Map.of("database_name", "other.fasta")));
  }

  /**
   * The notation of the modified sequences, format 2 ('n' or 'c' before a terminal modification, a
   * mass signed with 4 decimals), is recorded under each builder's own key: the last of FragSpecLib's
   * settings, and after the pairs for FragCast on this computer. A prediction server is handed the
   * pairs alone, and the metadata they are added to is left as it was.
   */
  @Test
  public void theNotationOfTheModifiedSequencesIsRecordedUnderEachBuildersOwnKey() {
    assertEquals("2", LibraryMeta.MODIFIED_SEQUENCE_FORMAT);
    final LibraryMeta meta = LibraryMeta.of(new MsfraggerParams(), "search.fasta");
    final Map<String, String> before = new LinkedHashMap<>(meta.pairs());

    final List<String> fragSpecLib = lines(meta.and(
        CmdFragSpecLib.settings(CmdFragSpecLib.settingsArgs("auto", "auto", 15))));
    assertEquals("fragspeclib.modified-sequence-format = 2", fragSpecLib.get(fragSpecLib.size() - 1));

    // FragCast on this computer: the notation, then the mark of a predicted library; a server: the mark
    final List<String> fragCast = new ArrayList<>(lines(meta));
    fragCast.add("fragcast.modified-sequence-format = 2");
    fragCast.add("fragpipe.library = predicted");
    assertEquals(fragCast, lines(CmdTransferLearning.predictorMeta(meta, true)));
    final List<String> server = new ArrayList<>(lines(meta));
    server.add("fragpipe.library = predicted");
    assertEquals(server, lines(CmdTransferLearning.predictorMeta(meta, false)));
    assertEquals(before, meta.pairs());
  }

  /**
   * A Parquet file's footer reads back as the pairs it was written with, an empty value as one,
   * beside the key parquet-java adds; a file that is not Parquet, as an empty one, throws.
   */
  @Test
  public void aFooterReadsBackAsThePairsItWasWrittenWith() throws Exception {
    final Map<String, String> pairs = new LinkedHashMap<>(LibraryMeta.of(new MsfraggerParams(), "search.fasta").pairs());
    pairs.put("fragspeclib.rt-ref", "C:\\irt #2\\a=b.tsv");
    pairs.put("fragspeclib.mod-tag", "");
    final Path parquet = tmp.newFolder().toPath().resolve("library.parquet");
    final MessageType schema = MessageTypeParser.parseMessageType(
        "message arrow_schema {\n  required binary ModifiedPeptideSequence (STRING);\n}");
    try (ParquetWriter<Group> writer = ExampleParquetWriter.builder(new LocalOutputFile(parquet))
        .withConf(new PlainParquetConfiguration()).withType(schema).withExtraMetaData(pairs).build()) {
      writer.write(new SimpleGroupFactory(schema).newGroup().append("ModifiedPeptideSequence", "PEPTIDEK"));
    }
    final Map<String, String> footer = LibraryMeta.footer(parquet);
    assertEquals("example", footer.remove("writer.model.name"));
    assertEquals(pairs, footer);

    Files.writeString(parquet, "");
    assertThrows(RuntimeException.class, () -> LibraryMeta.footer(parquet));
  }

  // ── helpers ───────────────────────────────────────────────────────────

  private static void set(MsfraggerParams params, String key, String value) {
    params.getProps().setProp(key, value);
  }

  private static String abs(Path p) {
    return p.toAbsolutePath().normalize().toString();
  }

  /** The pairs as the file's lines state them, in order. */
  private static List<String> lines(LibraryMeta meta) {
    return meta.pairs().entrySet().stream()
        .map(e -> e.getKey() + " = " + e.getValue())
        .collect(Collectors.toList());
  }

  /** The values of {@code <prefix>1}, then {@code <prefix>2}, of those there are. */
  private static List<String> values(String prefix, Map<String, String> pairs) {
    final List<String> values = new ArrayList<>();
    for (int k = 1; k <= 2; k++) {
      if (pairs.containsKey(prefix + k)) {
        values.add(pairs.get(prefix + k));
      }
    }
    return values;
  }

  private static List<String> entries(Map<String, String> pairs) {
    return pairs.entrySet().stream().map(e -> e.getKey() + "\u0000" + e.getValue())
        .collect(Collectors.toList());
  }

  /**
   * The pairs as the builders read the file: a leading BOM dropped, lines split at '\n', each
   * trimmed of space, tab and carriage return; blank lines and those starting with '#' skipped;
   * every other one split at its first '=', key and value trimmed the same way.
   */
  private static List<String> readBack(String text) {
    final List<String> pairs = new ArrayList<>();
    final String s = text.startsWith("\uFEFF") ? text.substring(1) : text;
    for (String line : s.split("\n", -1)) {
      final String trimmed = trim(line);
      if (trimmed.isEmpty() || trimmed.startsWith("#")) {
        continue;
      }
      final int eq = trimmed.indexOf('=');
      assertTrue(line, eq >= 0);
      pairs.add(trim(trimmed.substring(0, eq)) + "\u0000" + trim(trimmed.substring(eq + 1)));
    }
    return pairs;
  }

  private static String trim(String s) {
    int start = 0;
    int end = s.length();
    while (start < end && " \t\r".indexOf(s.charAt(start)) >= 0) {
      start++;
    }
    while (end > start && " \t\r".indexOf(s.charAt(end - 1)) >= 0) {
      end--;
    }
    return s.substring(start, end);
  }
}
