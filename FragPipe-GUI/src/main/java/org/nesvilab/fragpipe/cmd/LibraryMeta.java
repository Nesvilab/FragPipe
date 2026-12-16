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

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import org.apache.parquet.ParquetReadOptions;
import org.apache.parquet.conf.PlainParquetConfiguration;
import org.apache.parquet.hadoop.ParquetFileReader;
import org.apache.parquet.io.LocalInputFile;
import org.nesvilab.fragpipe.tools.fragger.MsfraggerParams;

/**
 * What the spectral library builders record in the footer (key-value metadata) of each Parquet
 * library they build: the MSFragger tab's digestion rule, which FragDIA reads back from there, and
 * the FASTA. The builders, FragSpecLib and FragCast through MSBooster's predictors, are handed it
 * as a {@code .meta} file ({@code --meta <file>}) and write each of its pairs into the footer as it
 * is, in file order, without knowing any key. So the keys, the values and their order here are the
 * footer's, and are those the builders wrote when they took the rule as flags.
 *
 * <p>The enzymes are the ones {@link CmdDeNovoMerge#digestionArgs} passes FragNovo's merge, both
 * taken from {@link SearchEnzymes}: enzyme 1, and enzyme 2 when its cut is not blank (the test
 * PeptideProphet uses), with a blank cut or no-cut written as MSFragger's '@'; with both cuts blank
 * MSFragger searches strict trypsin, so enzyme 1 is then strict trypsin. For each, in order, its
 * {@code search_enzyme_name_<k>}, {@code search_enzyme_cut_<k>}, {@code search_enzyme_nocut_<k>}
 * and {@code search_enzyme_sense_<k>}; then {@code num_enzyme_termini} (0 to 3) and
 * {@code clip_nTerm_M} ({@code 1} or {@code 0}), always stated; then {@code database_name}, the
 * FASTA as FragDIA is given it ({@link CmdFragSpecLib#fastaArg}), when there is one. The values
 * have the form the builders accepted when they took the rule as flags, which, unlike
 * {@code merge-psm}'s, had no defaults and refused lower case: the residues and the sense are
 * upper-cased, and a blank sense is MSFragger's {@code C}. Residues are letters only, or a lone
 * '@': the MSFragger tab's fields turn each character they refuse into '@', which matches no
 * residue, so a cut or no-cut such as {@code @KR} or {@code P@} is written as its letters, and one
 * with none as '@'.
 *
 * <p>Each enzyme is named after its {@code search_enzyme_name_*}, the strict trypsin fallback
 * {@value SearchEnzymes#STRICT_TRYPSIN}; when any enzyme here has a blank or {@code null} name,
 * none is named, as the builders took one name per enzyme or none at all.
 *
 * <p>The file ({@link #text}) is UTF-8 without a BOM: a {@code #} comment line saying what it is,
 * then one {@code key = value} line per pair. The builders skip blank lines and lines whose first
 * character is '#', split every other line at its first '=', and trim space, tab and carriage
 * return from both ends of the key and of the value.
 *
 * <p>FragSpecLib's library records the settings it was built with after these pairs
 * ({@link #and}, {@link CmdFragSpecLib#settings}), the notation of its modified sequences
 * ({@link #MODIFIED_SEQUENCE_FORMAT}) among them, which a resumed run reads back from its footer
 * ({@link #footer}). A predicted library records the pairs of {@link #of}, then, when FragCast
 * predicts it on this computer, that notation, and then {@link PredictedLibrary#FOOTER}, which marks
 * it as predicted, added by the prediction step only, so that it is not on the empirical library
 * ({@link CmdTransferLearning#predictorMeta}).
 */
public final class LibraryMeta {

  /**
   * The notation of the modified sequences ({@code ModifiedPeptideSequence}) of a library that
   * FragSpecLib, or FragCast on this computer, builds, which FragPipe records in its footer under
   * a key of the builder's own ({@link CmdFragSpecLib#NOTATION_KEY},
   * {@link CmdTransferLearning#NOTATION_KEY}), so that a resumed run builds again a library whose
   * footer records another notation, or none. Format 2 is the FragPipe notation: an 'n' directly
   * before an N-terminal modification and a 'c' directly before a C-terminal one,
   * {@code n(UniMod:1)PEPTIDEKc(UniMod:2)}, nothing at a terminus without one, and a mass with its
   * sign and 4 decimals, {@code n[+123.4567]PEPTC[+280.1899]IDEK}, as
   * docs/modified-sequence-notation.md describes. FragPipe, not the builder, writes it, as the
   * notation of the FragSpecLib, FragCast and MSBooster it ships, which write format 2: a library
   * whose footer records none was built by an older one, FragSpecLib 0.6.0 and older writing a '_'
   * before a terminal modification and a mass unsigned, FragCast 0.6.0 and older a terminal
   * modification with no marker and a mass unsigned.
   */
  public static final String MODIFIED_SEQUENCE_FORMAT = "2";

  /** The name MSFragger's parameter files give an enzyme 2 that is not set. */
  private static final String UNSET_NAME = "null";

  /** The characters the builders trim from both ends of a line, a key and a value. */
  private static final String TRIMMED = " \t\r";

  private final Map<String, String> pairs;

  /** These pairs, in their iteration order; {@link #of} makes the ones FragPipe writes. */
  LibraryMeta(Map<String, String> pairs) {
    this.pairs = Collections.unmodifiableMap(new LinkedHashMap<>(pairs));
  }

  /**
   * The digestion rule of {@code params} and, unless {@code fastaFile} is null or empty, the FASTA.
   */
  public static LibraryMeta of(MsfraggerParams params, String fastaFile) {
    final List<SearchEnzymes.Enzyme> enzymes = SearchEnzymes.of(params);
    final boolean named = enzymes.stream()
        .noneMatch(e -> e.name().isEmpty() || e.name().equals(UNSET_NAME));
    final Map<String, String> pairs = new LinkedHashMap<>();
    for (int i = 0; i < enzymes.size(); i++) {
      final SearchEnzymes.Enzyme e = enzymes.get(i);
      final int k = i + 1;
      if (named) {
        pairs.put("search_enzyme_name_" + k, e.name());
      }
      pairs.put("search_enzyme_cut_" + k, residues(e.cut()));
      pairs.put("search_enzyme_nocut_" + k, residues(e.noCut()));
      pairs.put("search_enzyme_sense_" + k, e.sense().isEmpty() ? "C" : upper(e.sense()));
    }
    pairs.put("num_enzyme_termini", Integer.toString(params.getNumEnzymeTermini().valueInParamsFile()));
    pairs.put("clip_nTerm_M", params.getClipNTermM() ? "1" : "0");
    if (fastaFile != null && !fastaFile.isEmpty()) {
      pairs.put("database_name", CmdFragSpecLib.fastaArg(fastaFile));
    }
    return new LibraryMeta(pairs);
  }

  /** The pairs, in the order they are written. */
  public Map<String, String> pairs() {
    return pairs;
  }

  /**
   * These pairs, then those of {@code more}, in its order; this one is left as it is.
   *
   * @throws IllegalArgumentException if a key of {@code more} is one of these, as the builders
   *     refuse a key given twice
   */
  public LibraryMeta and(Map<String, String> more) {
    final Map<String, String> all = new LinkedHashMap<>(pairs);
    for (Map.Entry<String, String> e : more.entrySet()) {
      if (all.containsKey(e.getKey())) {
        throw new IllegalArgumentException("The library metadata has " + e.getKey() + " already.");
      }
      all.put(e.getKey(), e.getValue());
    }
    return new LibraryMeta(all);
  }

  /**
   * The pairs the footer (key-value metadata) of the Parquet file {@code parquet} records, as
   * parquet-java reads them, the writer's own keys among them.
   *
   * @throws IOException if the file cannot be read
   * @throws RuntimeException as parquet-java throws it for a file that is not Parquet, as an empty one
   */
  public static Map<String, String> footer(Path parquet) throws IOException {
    try (ParquetFileReader reader = ParquetFileReader.open(new LocalInputFile(parquet),
        ParquetReadOptions.builder(new PlainParquetConfiguration()).build())) {
      return new LinkedHashMap<>(reader.getFooter().getFileMetaData().getKeyValueMetaData());
    }
  }

  /**
   * The file's text.
   *
   * @throws IllegalArgumentException if a pair would not read back from the file as it is: a value
   *     with a line break in it or a space, tab or carriage return at either end, as a FASTA path
   *     can have
   */
  public String text() {
    final StringBuilder sb = new StringBuilder(
        "# Spectral library metadata from FragPipe: each pair goes into the Parquet library's footer.\n");
    for (Map.Entry<String, String> e : pairs.entrySet()) {
      final String why = unreadable(e.getKey(), e.getValue());
      if (why != null) {
        throw new IllegalArgumentException("The library metadata cannot record " + e.getKey()
            + " as \"" + e.getValue() + "\": " + why + ".");
      }
      sb.append(e.getKey()).append(" = ").append(e.getValue()).append('\n');
    }
    return sb.toString();
  }

  /**
   * Writes the file ({@link #text}) to {@code file}, UTF-8 without a BOM, unless this is a dry run
   * or the directory it goes in does not exist; the text is checked all the same. A dry run writes
   * nothing even into a directory that exists: the file an earlier run left there records what that
   * run's library footers hold.
   *
   * @throws IllegalArgumentException as {@link #text} does
   */
  void write(Path file, boolean isDryRun) throws IOException {
    final String text = text();
    if (!isDryRun && Files.isDirectory(file.toAbsolutePath().getParent())) {
      Files.writeString(file, text);
    }
  }

  /** Why a pair would not read back from its line as it is, or null if it would. */
  private static String unreadable(String key, String value) {
    if (key.isEmpty() || key.startsWith("#") || key.indexOf('=') >= 0) {
      return "a key must not be empty, start with '#' or contain '='";
    }
    for (String s : List.of(key, value)) {
      if (s.indexOf('\n') >= 0) {
        return "it has a line break";
      }
      if (!s.isEmpty() && (TRIMMED.indexOf(s.charAt(0)) >= 0
          || TRIMMED.indexOf(s.charAt(s.length() - 1)) >= 0)) {
        return "a space, tab or carriage return at either end would be trimmed";
      }
    }
    return null;
  }

  /** The residues' letters, upper-cased, or '@' when there are none. */
  private static String residues(String s) {
    final String letters = upper(s).replaceAll("[^A-Z]", "");
    return letters.isEmpty() ? "@" : letters;
  }

  private static String upper(String s) {
    return s.toUpperCase(Locale.ROOT);
  }
}
