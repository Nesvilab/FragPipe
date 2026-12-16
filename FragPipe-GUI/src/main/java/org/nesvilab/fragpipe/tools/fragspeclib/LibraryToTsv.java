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

import java.io.BufferedReader;
import java.io.BufferedWriter;
import java.io.IOException;
import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;
import java.nio.file.AtomicMoveNotSupportedException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.nio.file.StandardCopyOption;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashSet;
import java.util.List;
import java.util.Locale;
import java.util.Objects;
import java.util.Set;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import java.util.stream.IntStream;
import org.apache.parquet.ParquetReadOptions;
import org.apache.parquet.column.page.PageReadStore;
import org.apache.parquet.conf.PlainParquetConfiguration;
import org.apache.parquet.example.data.Group;
import org.apache.parquet.example.data.simple.convert.GroupRecordConverter;
import org.apache.parquet.hadoop.ParquetFileReader;
import org.apache.parquet.io.ColumnIOFactory;
import org.apache.parquet.io.LocalInputFile;
import org.apache.parquet.io.MessageColumnIO;
import org.apache.parquet.io.RecordReader;
import org.apache.parquet.schema.MessageType;
import org.apache.parquet.schema.Type;

/**
 * Writes FragSpecLib's empirical spectral library, {@code library.parquet}, as a TSV library, for
 * the steps of a run that read no Parquet library: {@code library.tsv} for DIA-NN, which is the
 * whole library, and the library MSBooster's trainer uploads to a prediction server, a library to
 * train on, which leaves out the precursors transfer learning skips: the decoys
 * ({@link TrainingFilter#isDecoy}), the in-source fragments, and the precursors the Transfer
 * Learning panel's site probability leaves out ({@link TrainingFilter}). Before FragCast fine-tunes
 * on {@code library.parquet} on this computer, leaving the same precursors out itself, the
 * precursors it would train on are counted the same way, and nothing is written ({@link #check}).
 * The TSV has the Parquet's columns in the Parquet's order but those FragSpecLib writes to Parquet
 * alone ({@link #PARQUET_ONLY}), which are the columns of the {@code library.tsv} FragSpecLib writes
 * itself, so FragSpecLib need not write one.
 *
 * <p>Text is copied as it is: the {@code ModifiedPeptideSequence} keeps FragSpecLib's notation, the
 * FragPipe notation, an 'n' directly before an N-terminal modification, a 'c' directly before a
 * C-terminal one, and a mass signed with 4 decimals ({@code n(UniMod:1)PEPTC[+280.1899]IDEKc[-12.3456]}),
 * or '_' and a mass unsigned in a library FragSpecLib 0.6.0 or older wrote. The one exception is the
 * library to train on, whose terminal markers are written as '_' and whose masses lose their '+'
 * ({@link #trainingNotation}): the prediction server reads no other. For the same reason, a TSV
 * library named for training on a prediction server is copied with its modified sequences so
 * written, and the rest as it is ({@link #copyForTraining}).
 *
 * <p>Numbers are written in plain notation, never with an exponent, as FragSpecLib writes them, each
 * with the fewest digits that read back as the same Float32 (m/z, intensities, retention times, ion
 * mobility) or integer. A null, as {@code AverageExperimentalRetentionTime} is where it is unknown and
 * {@code PrecursorIonMobility} is with no ion mobility, is an empty cell.
 *
 * <p>A library without {@value #GENE_NAME}, as FragSpecLib wrote it before it wrote that column to
 * Parquet, is refused a TSV: DIA-NN takes protein groups' gene names from that column, and a TSV
 * without it would leave its {@code Genes} column empty without a word. A check, for FragCast, which
 * reads no gene name, reads only the columns it counts by. A library without a column a
 * {@link TrainingFilter} reads, as FragSpecLib wrote it before 0.6.0, is written with nothing left
 * out for that column, and a warning; one without {@value #PROTEIN_ID} has no decoy, as for FragCast.
 * A library to train on that keeps fewer than {@value #MIN_PRECURSORS} precursors is refused, as the
 * trainer would be given too few to train on.
 */
public final class LibraryToTsv {

  /** The column DIA-NN reads gene names from, which a FragSpecLib library has to carry. */
  static final String GENE_NAME = "GeneName";
  /** The column of the proteins a precursor maps to, which tell a decoy ({@link TrainingFilter#isDecoy}). */
  static final String PROTEIN_ID = "ProteinId";
  /**
   * The fewest precursors a library to train on has to keep. FragCast holds out a slice of them to
   * select its model with, and with fewer it skips the fine-tune (exit 3), which MSBooster passes
   * over without stopping the run, so that no model is written. Only the decoys and the
   * {@link TrainingFilter} are counted against it: FragCast leaves out more of a task's precursors
   * itself, those it cannot featurize and those whose target is missing or not finite, as with no
   * ion mobility, so it can still skip a fine-tune of a library that keeps this many.
   */
  public static final int MIN_PRECURSORS = 2;
  /** {@link #main}'s flag, in place of the TSV, to count what a library to train on keeps and write nothing. */
  public static final String FLAG_CHECK = "--check";
  /**
   * {@link #main}'s flag, after a TSV library in place of the Parquet and the TSV, to copy that
   * library for training on a prediction server ({@link #copyForTraining}).
   */
  public static final String FLAG_FROM_TSV = "--from-tsv";
  /**
   * The columns FragSpecLib writes to {@code library.parquet} but not to its {@code library.tsv},
   * which the TSV leaves out, so that it has the 19 columns of FragSpecLib's.
   */
  public static final List<String> PARQUET_ONLY =
      List.of(TrainingFilter.IS_IN_SOURCE_FRAGMENT, "ParentPeptide", TrainingFilter.LOCALIZATION);
  /** The columns that identify a precursor, all of whose rows a library to train on leaves out. */
  private static final String MODIFIED_PEPTIDE = "ModifiedPeptideSequence";
  private static final String PRECURSOR_CHARGE = "PrecursorCharge";
  /** The '+' of a mass token, as in [+42.0106]. */
  private static final Pattern MASS_PLUS = Pattern.compile("\\[\\+(?=[0-9.])");
  private static final Pattern TAB = Pattern.compile("\t");

  private LibraryToTsv() {
  }

  /**
   * {@code modifiedPeptide} as the library to train on has it: the 'n' before an N-terminal
   * modification and the 'c' before a C-terminal one written as '_' ({@link #serverMarkers}), and
   * each mass without its '+', as {@code _[123.4567]PEPTC[280.1899]IDEK_(UniMod:2)} for
   * {@code n[+123.4567]PEPTC[+280.1899]IDEKc(UniMod:2)}; the rest as it is, a negative mass and the
   * '_' or '.' of an older library among it. The prediction server's training reader takes a
   * terminal modification after a '_', or at the N terminus with no marker, and a mass as an optional
   * '-' and digits only (FragPipe_transfer_learn, process_custom_mods): with the 'n', the 'c' or the
   * '+' it would leave the modification out of the mapping of the custom modifications, and of the
   * masses it filters by.
   */
  static String trainingNotation(String modifiedPeptide) {
    return MASS_PLUS.matcher(serverMarkers(modifiedPeptide)).replaceAll("[");
  }

  /**
   * {@code modifiedPeptide} with its terminal markers written as '_': an 'n' that opens it directly
   * before a '(' or '[', and a 'c' outside every bracket directly before the bracket tokens that
   * close it, one or more. A letter inside a bracket, as the n of UniMod, is never one, nor is a
   * 'c' before a token that a residue follows. The rest, a '_' or '.' among it, is kept as it is.
   */
  static String serverMarkers(String modifiedPeptide) {
    final char[] chars = modifiedPeptide.toCharArray();
    if (chars.length > 1 && chars[0] == 'n' && isTokenStart(chars[1])) {
      chars[0] = '_';
    }
    int depth = 0;
    for (int i = 0; i < chars.length; ++i) {
      final char c = chars[i];
      if (c == '(' || c == '[' || c == '{') {
        ++depth;
      } else if (c == ')' || c == ']' || c == '}') {
        depth = Math.max(0, depth - 1);
      } else if (depth == 0 && c == 'c' && i > 0 && tokensToEnd(modifiedPeptide, i + 1)) {
        chars[i] = '_';
      }
    }
    return new String(chars);
  }

  /** Whether {@code c} opens a modification token, as '(' or '[' do. */
  private static boolean isTokenStart(char c) {
    return c == '(' || c == '[';
  }

  /** Whether {@code s} from {@code start} on is one or more bracket tokens, each closed, and nothing else. */
  private static boolean tokensToEnd(String s, int start) {
    if (start >= s.length() || !isTokenStart(s.charAt(start))) {
      return false;
    }
    int i = start;
    while (i < s.length()) {
      if (!isTokenStart(s.charAt(i))) {
        return false;
      }
      int depth = 0;
      int close = -1;
      for (int j = i; j < s.length(); ++j) {
        final char c = s.charAt(j);
        if (c == '(' || c == '[' || c == '{') {
          ++depth;
        } else if ((c == ')' || c == ']' || c == '}') && --depth == 0) {
          close = j;
          break;
        }
      }
      if (close < 0) {
        return false;
      }
      i = close + 1;
    }
    return true;
  }

  /**
   * What a conversion wrote, or a check counted: the number of rows, and for a library to train on
   * the number of precursors kept, and the number left out as decoys, as in-source fragments and as
   * unlocalized ({@link TrainingFilter}), a precursor counted under the first of these that applies,
   * and the columns the filter reads that the library lacks, for which nothing was left out.
   */
  public record Written(long rows, int precursors, int decoys, int inSourceFragments, int unlocalized,
      List<String> missingColumns) {
  }

  /**
   * A library to train on as {@link #main}'s options give it: the decoys left out by
   * {@code decoyTag}, none when it is empty, and what {@code filter} leaves out.
   */
  record Training(String decoyTag, TrainingFilter filter) {
  }

  /**
   * {@code library.parquet (library.tsv | --check) [--decoy-prefix <tag>] [--min-site-prob <p>]},
   * the options those of FragCast ({@link #trainingArgs}). With none of them the TSV is the whole
   * library, as for DIA-NN; with any, it is a library to train on, which leaves out the in-source
   * fragments too, and {@value #FLAG_CHECK} only counts what it keeps. Or
   * {@code named.tsv library.tsv --from-tsv}, a TSV library named for training on a prediction
   * server, copied ({@link #copyForTraining}). Exits with
   * 1 and the reason if it cannot write the TSV, or a library to train on keeps fewer than
   * {@value #MIN_PRECURSORS} precursors, so the step that runs it stops the run.
   */
  public static void main(String[] args) {
    Locale.setDefault(Locale.US);
    final String usage = "Usage: " + LibraryToTsv.class.getName() + " <library.parquet> (<library.tsv> | "
        + FLAG_CHECK + ") [" + TrainingFilter.OPTION_DECOY_PREFIX + " <tag>] ["
        + TrainingFilter.OPTION_MIN_SITE_PROB + " <p>]\n"
        + "       " + LibraryToTsv.class.getName() + " <named.tsv> <library.tsv> " + FLAG_FROM_TSV;
    if (args.length < 2) {
      System.err.println(usage);
      System.exit(1);
    }
    if (args.length == 3 && args[2].equals(FLAG_FROM_TSV)) {
      final Path named = Paths.get(args[0]);
      final Path tsv = Paths.get(args[1]);
      try {
        System.out.println("Wrote " + copyForTraining(named, tsv) + " rows of " + named + " to " + tsv
            + ", the terminal markers of its modified sequences as '_' and each mass without its '+'");
      } catch (IOException | RuntimeException e) {
        System.err.println("Could not write " + tsv + " from " + named + ": " + e.getMessage());
        System.exit(1);
      }
      return;
    }
    final boolean isCheck = args[1].equals(FLAG_CHECK);
    Training training;
    try {
      training = parseTraining(Arrays.asList(args).subList(2, args.length));
    } catch (IllegalArgumentException e) {
      System.err.println(e.getMessage());
      System.err.println(usage);
      System.exit(1);
      return;
    }
    if (training == null && isCheck) {
      training = new Training("", new TrainingFilter(0));
    }
    final Path parquet = Paths.get(args[0]);
    final Path tsv = isCheck ? null : Paths.get(args[1]);
    try {
      if (training == null) {
        System.out.println("Wrote " + convert(parquet, tsv) + " rows of " + parquet + " to " + tsv);
        return;
      }
      final TrainingFilter filter = training.filter();
      final Written written = isCheck ? check(parquet, training.decoyTag(), filter)
          : convert(parquet, tsv, training.decoyTag(), filter);
      for (String column : written.missingColumns()) {
        System.out.println("WARNING: " + parquet + " has no " + column + " column, as FragSpecLib wrote it before"
            + " 0.6.0, so " + (column.equals(TrainingFilter.IS_IN_SOURCE_FRAGMENT)
            ? "no in-source fragment is left out" : "no precursor is left out for its site localization"));
      }
      if (!training.decoyTag().isEmpty()) {
        System.out.println("Left out " + written.decoys() + " decoys, whose proteins all start with "
            + training.decoyTag());
      }
      System.out.println("Left out " + written.inSourceFragments() + " in-source fragments");
      if (filter.minSiteProb() > 0) {
        System.out.println("Left out " + written.unlocalized() + " precursors with a site localized below "
            + filter.minSiteProb());
      }
      System.out.println(isCheck ? written.precursors() + " precursors of " + parquet + " are left to train on"
          : "Wrote " + written.rows() + " rows of " + written.precursors() + " precursors of " + parquet + " to " + tsv);
    } catch (IOException | RuntimeException e) {
      System.err.println((isCheck ? "Cannot train on " + parquet : "Could not write " + tsv + " from " + parquet)
          + ": " + e.getMessage());
      System.exit(1);
    }
  }

  /**
   * The library to train on that {@link #main}'s options after the two paths give, or null when
   * there are none, for the whole library; refused with the reason.
   */
  static Training parseTraining(List<String> options) {
    if (options.isEmpty()) {
      return null;
    }
    String decoyTag = "";
    double minSiteProb = 0;
    for (int i = 0; i < options.size(); ++i) {
      final String option = options.get(i);
      if (option.equals(TrainingFilter.OPTION_MIN_SITE_PROB)) {
        if (i + 1 == options.size()) {
          throw new IllegalArgumentException(TrainingFilter.OPTION_MIN_SITE_PROB + " takes a number, which is missing");
        }
        final String value = options.get(++i);
        try {
          minSiteProb = Double.parseDouble(value);
        } catch (NumberFormatException e) {
          throw new IllegalArgumentException(TrainingFilter.OPTION_MIN_SITE_PROB + " takes a number, not " + value);
        }
      } else if (option.equals(TrainingFilter.OPTION_DECOY_PREFIX)) {
        if (i + 1 == options.size()) {
          throw new IllegalArgumentException(TrainingFilter.OPTION_DECOY_PREFIX + " takes the decoy tag, which is missing");
        }
        decoyTag = options.get(++i);
      } else {
        throw new IllegalArgumentException("Unknown option: " + option);
      }
    }
    return new Training(decoyTag, new TrainingFilter(minSiteProb));
  }

  /**
   * {@link #main}'s options for a library to train on: the decoy tag, which leaves out the decoys,
   * and those of {@code filter} ({@link TrainingFilter#args}).
   */
  public static List<String> trainingArgs(String decoyTag, TrainingFilter filter) {
    final List<String> args = new ArrayList<>(List.of(TrainingFilter.OPTION_DECOY_PREFIX, decoyTag));
    args.addAll(filter.args());
    return args;
  }

  /** Writes {@code parquet} as {@code tsv}, replacing it, the whole library, as for DIA-NN: the number of rows. */
  public static long convert(Path parquet, Path tsv) throws IOException {
    return read(parquet, tsv, null, null).rows();
  }

  /**
   * Writes {@code parquet} as {@code tsv}, replacing it, a library to train on: without the decoys,
   * by {@code decoyTag}, none when it is empty, and the precursors {@code filter} leaves out, with
   * the terminal markers of a modified sequence as '_' and each mass without its '+'
   * ({@link #trainingNotation}). Refused when that
   * keeps fewer than {@value #MIN_PRECURSORS} precursors, and nothing is written
   * ({@link #tooFewLeftMessage}).
   */
  public static Written convert(Path parquet, Path tsv, String decoyTag, TrainingFilter filter) throws IOException {
    return read(parquet, tsv, Objects.requireNonNull(decoyTag), filter);
  }

  /**
   * Writes {@code named}, a TSV library named for training on a prediction server, as {@code tsv},
   * replacing it: line by line as it is, but for the {@value #MODIFIED_PEPTIDE} of each row, whose
   * terminal markers are written as '_' and whose masses lose their '+' ({@link #trainingNotation}),
   * as in the library to train on written from
   * {@code library.parquet}, since MSBooster's trainer uploads the file it is given as it is. A
   * library without that column, which the server reads modified sequences from, is copied as it
   * is. Its bytes are read and written as ISO-8859-1, so whatever encoding it has is kept. The
   * number of rows, the header not counted.
   */
  public static long copyForTraining(Path named, Path tsv) throws IOException {
    final Path part = tsv.resolveSibling(tsv.getFileName() + ".part");
    long rows = 0;
    try (BufferedReader in = Files.newBufferedReader(named, StandardCharsets.ISO_8859_1);
        BufferedWriter out = Files.newBufferedWriter(part, StandardCharsets.ISO_8859_1)) {
      String line = in.readLine();
      if (line == null) {
        throw new IOException("it is empty");
      }
      final int peptideField = Arrays.asList(TAB.split(line, -1)).indexOf(MODIFIED_PEPTIDE);
      out.write(line);
      out.write('\n');
      while ((line = in.readLine()) != null) {
        if (peptideField >= 0) {
          final String[] cells = TAB.split(line, -1);
          if (peptideField < cells.length) {
            cells[peptideField] = trainingNotation(cells[peptideField]);
            line = String.join("\t", cells);
          }
        }
        out.write(line);
        out.write('\n');
        ++rows;
      }
    } catch (IOException | RuntimeException e) {
      Files.deleteIfExists(part);
      throw e;
    }
    replace(part, tsv);
    return rows;
  }

  /**
   * What {@link #convert(Path, Path, String, TrainingFilter)} would write, and refuse, but nothing
   * is written: for FragCast, which leaves the same precursors out of {@code parquet} itself. Only the
   * columns counted by are read, and a library without {@value #GENE_NAME}, which FragCast does not
   * read, is not refused.
   */
  public static Written check(Path parquet, String decoyTag, TrainingFilter filter) throws IOException {
    return read(parquet, null, Objects.requireNonNull(decoyTag), filter);
  }

  /**
   * Reads {@code parquet}, writes it as {@code tsv} unless that is null, and says what it wrote: with
   * {@code decoyTag} null the whole library, and {@code filter} unused, and otherwise a library to
   * train on, which leaves out what {@code filter} does, refused with fewer than
   * {@value #MIN_PRECURSORS} precursors. The TSV is written beside it under another name first,
   * so {@code tsv} is never half written: it is the old file or the new one. With {@code tsv} null,
   * only the columns counted by are read ({@link #counted}).
   */
  private static Written read(Path parquet, Path tsv, String decoyTag, TrainingFilter filter) throws IOException {
    final boolean isTraining = decoyTag != null;
    final Path part = tsv == null ? null : tsv.resolveSibling(tsv.getFileName() + ".part");
    long rows = 0;
    final Set<String> kept = new HashSet<>();
    final Set<String> decoys = new HashSet<>();
    final Set<String> inSourceFragments = new HashSet<>();
    final Set<String> unlocalized = new HashSet<>();
    final List<String> missingColumns = new ArrayList<>();
    try (ParquetFileReader reader = ParquetFileReader.open(new LocalInputFile(parquet),
        ParquetReadOptions.builder(new PlainParquetConfiguration()).build());
        BufferedWriter out = part == null ? null : Files.newBufferedWriter(part, StandardCharsets.UTF_8)) {
      final MessageType fileSchema = reader.getFooter().getFileMetaData().getSchema();
      // A check reads only the columns it counts by, which FragCast reads too; a TSV every column.
      final MessageType schema = out == null ? counted(fileSchema) : fileSchema;
      if (schema != fileSchema) {
        reader.setRequestedSchema(schema);
      }
      final List<String> columns = schema.getFields().stream().map(Type::getName).collect(Collectors.toList());
      if (out != null && !columns.contains(GENE_NAME)) {
        throw new IOException("it has no " + GENE_NAME + " column, which DIA-NN takes gene names from;"
            + " it was written by a FragSpecLib older than this FragPipe works with");
      }
      final int[] fields = IntStream.range(0, columns.size())
          .filter(field -> !PARQUET_ONLY.contains(columns.get(field))).toArray();
      final int proteinField = isTraining && !decoyTag.isEmpty() ? columns.indexOf(PROTEIN_ID) : -1;
      final int isfField = filterField(columns, TrainingFilter.IS_IN_SOURCE_FRAGMENT, isTraining, missingColumns);
      final int localizationField = filterField(columns, TrainingFilter.LOCALIZATION,
          isTraining && filter.minSiteProb() > 0, missingColumns);
      final int peptideField = columns.indexOf(MODIFIED_PEPTIDE);
      final int chargeField = columns.indexOf(PRECURSOR_CHARGE);
      if (out != null) {
        out.write(Arrays.stream(fields).mapToObj(columns::get).collect(Collectors.joining("\t")));
        out.write('\n');
      }
      final MessageColumnIO columnIO = new ColumnIOFactory().getColumnIO(schema, fileSchema);
      final StringBuilder line = new StringBuilder();
      long rowIndex = 0;
      PageReadStore rowGroup;
      while ((rowGroup = reader.readNextRowGroup()) != null) {
        final RecordReader<Group> records = columnIO.getRecordReader(rowGroup, new GroupRecordConverter(schema));
        for (long i = 0, n = rowGroup.getRowCount(); i < n; ++i, ++rowIndex) {
          final Group row = records.read();
          // The three columns hold one value per precursor, on each of its rows. A precursor is
          // counted under the first reason that leaves it out, in FragCast's order.
          final boolean decoy = proteinField >= 0 && TrainingFilter.isDecoy(cell(row, proteinField), decoyTag);
          final boolean isf = !decoy && isfField >= 0 && TrainingFilter.skipsInSourceFragment(intOf(row, isfField));
          final boolean leftOut = decoy || isf
              || (localizationField >= 0 && filter.skipsUnlocalized(cell(row, localizationField)));
          if (leftOut || isTraining) {
            final String precursor = peptideField < 0 || chargeField < 0 ? Long.toString(rowIndex)
                : cell(row, peptideField) + "\t" + cell(row, chargeField);
            if (leftOut) {
              (decoy ? decoys : isf ? inSourceFragments : unlocalized).add(precursor);
              continue;
            }
            kept.add(precursor);
          }
          if (out != null) {
            line.setLength(0);
            for (int k = 0; k < fields.length; ++k) {
              if (k > 0) {
                line.append('\t');
              }
              final String value = cell(row, fields[k]);
              line.append(isTraining && fields[k] == peptideField ? trainingNotation(value) : value);
            }
            line.append('\n');
            out.write(line.toString());
          }
          ++rows;
        }
      }
      if (isTraining && kept.size() < MIN_PRECURSORS) {
        throw new IOException(tooFewLeftMessage(decoyTag, filter, kept.size(), decoys.size(),
            inSourceFragments.size(), unlocalized.size()));
      }
    } catch (IOException | RuntimeException e) {
      if (part != null) {
        Files.deleteIfExists(part);
      }
      throw e;
    }
    if (part != null) {
      replace(part, tsv);
    }
    return new Written(rows, kept.size(), decoys.size(), inSourceFragments.size(), unlocalized.size(),
        List.copyOf(missingColumns));
  }

  /** Moves {@code part}, written in full, onto {@code tsv}, so that {@code tsv} is the old file or the new one. */
  private static void replace(Path part, Path tsv) throws IOException {
    try {
      Files.move(part, tsv, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE);
    } catch (AtomicMoveNotSupportedException e) {
      Files.move(part, tsv, StandardCopyOption.REPLACE_EXISTING);
    }
  }

  /**
   * Why a library to train on that keeps {@code left} precursors, fewer than
   * {@value #MIN_PRECURSORS}, is refused: as many precursors as were left out as decoys, by
   * {@code decoyTag}, as in-source fragments, and by the site probability of {@code filter}, each
   * named when it left any out, with the Transfer Learning panel's setting to lower for the last; or
   * that the library has too few. The decoys and the in-source fragments are always left out, so no
   * setting is named for them.
   */
  static String tooFewLeftMessage(String decoyTag, TrainingFilter filter, int left, int decoys,
      int inSourceFragments, int unlocalized) {
    final String needs = ", and training needs at least " + MIN_PRECURSORS;
    if (decoys + inSourceFragments + unlocalized == 0) {
      return left == 0 ? "the library has no precursor, so no precursor is left to train on"
          : "the library has only " + left + (left == 1 ? " precursor" : " precursors") + needs;
    }
    final List<String> leftOut = new ArrayList<>();
    if (decoys > 0) {
      leftOut.add(decoys + (decoys == 1 ? " decoy" : " decoys") + ", whose proteins all start with the decoy tag \""
          + decoyTag + "\"");
    }
    if (inSourceFragments > 0) {
      leftOut.add(inSourceFragments + (inSourceFragments == 1 ? " in-source fragment" : " in-source fragments")
          + ", which transfer learning always leaves out");
    }
    if (unlocalized > 0) {
      leftOut.add(unlocalized + " with a site localized below the \"Min site localization probability\" of "
          + filter.minSiteProb());
    }
    return (left == 0 ? "every precursor is left out, so no precursor is left to train on"
        : "every precursor but " + left + " is left out, so only " + left + (left == 1 ? " is" : " are")
            + " left to train on" + needs)
        + " (" + String.join("; ", leftOut) + ")"
        + (unlocalized == 0 ? "" : ". To train on this library, lower \"Min site localization probability\""
            + " in the Transfer Learning panel of the Library Builder tab.");
  }

  /**
   * {@code schema} with only the columns a check reads ({@link #check}), those of them it has: the
   * proteins, the two the filter reads, and the two that identify a precursor. {@code schema} itself
   * when it has none of them.
   */
  private static MessageType counted(MessageType schema) {
    final List<String> read = List.of(PROTEIN_ID, TrainingFilter.IS_IN_SOURCE_FRAGMENT, TrainingFilter.LOCALIZATION,
        MODIFIED_PEPTIDE, PRECURSOR_CHARGE);
    final List<Type> fields = schema.getFields().stream().filter(field -> read.contains(field.getName()))
        .collect(Collectors.toList());
    return fields.isEmpty() ? schema : new MessageType(schema.getName(), fields);
  }

  /**
   * The field of {@code column} when the filter reads it, else -1; a column the filter reads but the
   * library lacks is added to {@code missing}.
   */
  private static int filterField(List<String> columns, String column, boolean isRead, List<String> missing) {
    if (!isRead) {
      return -1;
    }
    final int field = columns.indexOf(column);
    if (field < 0) {
      missing.add(column);
    }
    return field;
  }

  /** An integer field of {@code row}, 0 when it has no value. */
  private static int intOf(Group row, int field) {
    return row.getFieldRepetitionCount(field) == 0 ? 0 : row.getInteger(field, 0);
  }

  /** Field {@code field} of {@code row} as a TSV cell: "" when it has no value. */
  static String cell(Group row, int field) {
    if (row.getFieldRepetitionCount(field) == 0) {
      return "";
    }
    switch (row.getType().getType(field).asPrimitiveType().getPrimitiveTypeName()) {
      case FLOAT:
        return plain(Float.toString(row.getFloat(field, 0)));
      case DOUBLE:
        return plain(Double.toString(row.getDouble(field, 0)));
      case INT32:
        return Integer.toString(row.getInteger(field, 0));
      case INT64:
        return Long.toString(row.getLong(field, 0));
      case BINARY:
      case FIXED_LEN_BYTE_ARRAY:
        return row.getBinary(field, 0).toStringUsingUTF8();
      default:
        return row.getValueToString(field, 0);
    }
  }

  /** A finite number Java wrote, as 1.0E-4 or 500.0, in plain notation: 0.0001, 500. */
  private static String plain(String javaNumber) {
    try {
      return new BigDecimal(javaNumber).stripTrailingZeros().toPlainString();
    } catch (NumberFormatException e) { // NaN, Infinity
      return javaNumber;
    }
  }
}
