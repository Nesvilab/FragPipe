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

import java.io.BufferedReader;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.nio.file.StandardCopyOption;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.regex.Pattern;
import java.util.stream.Stream;

/**
 * Command-line utility that undoes MSFragger "extended amino acid" encoding in downstream result
 * files. When extended-AA mode is used, the search database contains extended residues written as
 * parenthesized names (e.g. {@code PEP(modA)TIDE}); {@link ExtendedAAFastaEdit} replaces each of
 * those with a literal {@code X} before the search, so every downstream tool sees {@code PEPXTIDE}
 * and reports peptides with {@code X} placeholders. This tool runs after all tools finish and
 * substitutes each result-file {@code X} back to the original parenthesized name, using the
 * <b>original (parenthesized) FASTA</b> as the source of truth.
 *
 * <p>Matching is done by protein name and position: for a given result row the protein is looked up
 * by name in the original FASTA, and each {@code X} is mapped to the parenthesized name found at the
 * corresponding protein position. This is required because two distinct parenthesized entries can
 * collapse to the same sequence once {@code X} is substituted in — only the protein name (plus
 * position) disambiguates which original name to restore.
 *
 * <p>Supported result files and the columns edited in each are documented on {@link Kind} and
 * {@link ColIdx}. Files are edited in place. The tool is safe to re-run: a file whose plain-peptide
 * column already contains a parenthesized name is treated as already-edited and skipped, and the
 * modification-column edits (which only remove {@code X} entries) are idempotent. In FragDIA's
 * tables a row whose {@code Is Decoy} column reads {@code true} is left as written: a decoy's
 * {@code X} has no name to restore, and FragDIA gives it its target's Start/End. Philosopher's
 * reports have an {@code Is Decoy} column too, but place a decoy in its {@code rev_} protein, so
 * their decoy rows are edited like any other.
 *
 * <p>A restored name is always written exactly as the FASTA spells it. Where a table marks a site by
 * lowercasing its residue (the {@code Sequence Window} and {@code Peptides} of FragDIA's site and
 * multi-site files), a lowercase {@code x} on an extended residue is restored to the name in its
 * FASTA case too, so the name always matches the FASTA; the site is still given by that row's
 * Residue, Position and Index.
 *
 * <p>Usage: {@code ExtendedAAResultsEdit <original_fasta> <edited_fasta> <results_dir> [results_dir ...]}
 * <br>Either FASTA argument may be the parenthesized or the {@code _toX} file — the parenthesized one
 * (the one that actually contains {@code (name)} tokens) is detected automatically and used.
 */
public class ExtendedAAResultsEdit {

  /** Extended-AA name as written in the FASTA, e.g. {@code (modA)}. Matches {@link ExtendedAAFastaEdit}. */
  private static final Pattern EXTENDED_AA_PATTERN = Pattern.compile("\\([^)]+\\)");

  /** One Assigned/Razor-Modifications entry that sits on an {@code X} residue, e.g. {@code 12X(71.0371)}. */
  private static final Pattern ASSIGNED_MOD_ON_X = Pattern.compile("^\\d+X\\(");

  public ExtendedAAResultsEdit() {
  }

  // ---------------------------------------------------------------------------------------------
  // FASTA model
  // ---------------------------------------------------------------------------------------------

  /**
   * One protein from the original (parenthesized) FASTA, stored compactly: the {@code X}-form
   * sequence (each residue one char, extended residues as {@code X}) plus, for the (sparse) extended
   * positions, parallel arrays of position and restored parenthesized name.
   */
  static final class ProteinSeq {
    final String xform;      // X-form protein sequence (what the search/results see)
    final int[] extPos;      // 0-based positions of extended residues, ascending
    final String[] extTok;   // parallel restored names, e.g. "(modA)"

    ProteinSeq(String xform, int[] extPos, String[] extTok) {
      this.xform = xform;
      this.extPos = extPos;
      this.extTok = extTok;
    }

    /** Restored name at the given 0-based position, or {@code null} if that position is not extended. */
    String tokenAt(int pos) {
      int k = Arrays.binarySearch(extPos, pos);
      return k >= 0 ? extTok[k] : null;
    }

    int length() {
      return xform.length();
    }
  }

  /**
   * Loads whichever of the two provided FASTA files is the parenthesized one (contains {@code (name)}
   * extended residues) and returns a map from protein name (first whitespace-delimited header token)
   * to its {@link ProteinSeq}. The argument order (original vs {@code _toX}) does not matter.
   */
  static Map<String, ProteinSeq> loadFasta(Path fastaA, Path fastaB) throws IOException {
    Path parenthesized = containsExtendedAA(fastaA) ? fastaA
        : (containsExtendedAA(fastaB) ? fastaB : null);
    if (parenthesized == null) {
      throw new IOException("Neither FASTA contains parenthesized extended amino acids: " + fastaA
          + " , " + fastaB);
    }
    return parseFasta(parenthesized);
  }

  /** True if any sequence line of the FASTA contains a parenthesized extended-AA name. */
  static boolean containsExtendedAA(Path fasta) throws IOException {
    if (fasta == null || !Files.exists(fasta)) {
      return false;
    }
    try (BufferedReader r = Files.newBufferedReader(fasta, StandardCharsets.UTF_8)) {
      String line;
      while ((line = r.readLine()) != null) {
        if (!line.isEmpty() && line.charAt(0) != '>' && line.indexOf('(') >= 0
            && EXTENDED_AA_PATTERN.matcher(line).find()) {
          return true;
        }
      }
    }
    return false;
  }

  /** Parses a parenthesized FASTA into name -&gt; {@link ProteinSeq}. Sequence lines are concatenated. */
  static Map<String, ProteinSeq> parseFasta(Path fasta) throws IOException {
    Map<String, ProteinSeq> map = new HashMap<>();
    try (BufferedReader r = Files.newBufferedReader(fasta, StandardCharsets.UTF_8)) {
      String name = null;
      StringBuilder seq = new StringBuilder();
      String line;
      while ((line = r.readLine()) != null) {
        if (!line.isEmpty() && line.charAt(0) == '>') {
          if (name != null) {
            map.put(name, buildProteinSeq(seq.toString()));
          }
          name = firstToken(line.substring(1));
          seq.setLength(0);
        } else {
          seq.append(line.trim());
        }
      }
      if (name != null) {
        map.put(name, buildProteinSeq(seq.toString()));
      }
    }
    return map;
  }

  private static String firstToken(String header) {
    int i = 0;
    while (i < header.length() && !Character.isWhitespace(header.charAt(i))) {
      i++;
    }
    return header.substring(0, i);
  }

  /** Parses one parenthesized sequence string into a {@link ProteinSeq}. */
  static ProteinSeq buildProteinSeq(String seq) {
    StringBuilder xform = new StringBuilder(seq.length());
    List<Integer> pos = new ArrayList<>();
    List<String> tok = new ArrayList<>();
    int i = 0;
    int residueIndex = 0;
    int n = seq.length();
    while (i < n) {
      char c = seq.charAt(i);
      if (c == '(') {
        int j = seq.indexOf(')', i);
        if (j < 0) { // malformed; treat rest as literal so nothing is lost
          xform.append(seq, i, n);
          break;
        }
        pos.add(residueIndex);
        tok.add(seq.substring(i, j + 1));
        xform.append('X');
        i = j + 1;
      } else {
        xform.append(c);
        i++;
      }
      residueIndex++;
    }
    int[] posArr = new int[pos.size()];
    String[] tokArr = tok.toArray(new String[0]);
    for (int k = 0; k < posArr.length; k++) {
      posArr[k] = pos.get(k);
    }
    return new ProteinSeq(xform.toString(), posArr, tokArr);
  }

  // ---------------------------------------------------------------------------------------------
  // File classification
  // ---------------------------------------------------------------------------------------------

  /**
   * Position strategy for a result file. Which columns are actually present is decided per-file from
   * the header (see {@link ColIdx}); the kind only decides how peptide positions are obtained.
   */
  enum Kind {
    /**
     * Standard Philosopher tables where the row's Start column is the peptide's first-residue protein
     * position (psm/ion/peptide/protein, their {@code combined_*} forms, the DIA
     * {@code abundance_(modified-)peptide_*} tables, and FragDIA's
     * {@code combined_(precursor|peptide).tsv}).
     * Positions come directly from Start/End
     * (1-based, End the last residue, in the row's Protein).
     */
    STD,
    /**
     * TMT-Integrator {@code (abundance|ratio)_(single|multi)-site_*} files. The Peptide column is a
     * {@code ;}-separated list located by sequence search; SequenceWindow is an underscore/dash-padded
     * contiguous protein window, also located by search.
     */
    TMT_SITE,
    /**
     * TMT-Integrator {@code (abundance|ratio)_peptide_*} files. Peptide located by search;
     * SequenceWindow is a dotted {@code prefix.core.suffix} whose core spans Start..End.
     */
    TMT_PEP,
    /**
     * FragDIA's {@code combined_site.tsv}, one row per protein site and mod tag, the rows of each
     * tag together. Its Modification column names the row's tag as given ({@code STY:79.96633},
     * {@code X:71.0371}) and is never edited, so a row is still told by its Index and
     * Modification once its {@code X} is restored. Position is the
     * site's 1-based position in the row's Protein; Sequence Window is the residues centred on it
     * ({@code _} past either protein end, the site lowercase); each Peptides entry (stripped, its
     * precursor's sites lowercase) is placed by one of its lowercase residues sitting at Position;
     * Precursors and Best Precursor ({@code modseq/charge} ids) are placed through their peptide.
     */
    DIA_SITE,
    /**
     * FragDIA's {@code combined_multi_site.tsv}, one row per mod tag, protein, span of a peptide's
     * tag sites, number of sites and localized sites, the rows of each tag together. Its columns are
     * those of {@link #DIA_SITE}, its Modification column likewise never edited, but a row holds
     * the localized sites of the span, none or several: Index is
     * {@code <Protein ID>_<start>_<end>_<sites>_<localized>}, followed, when any site is localized,
     * by {@code _} and each localized site's residue and 1-based protein position with no
     * separator ({@code P4_6_8_2_2_X6X8}); Residue and Position list the localized sites,
     * {@code ;}-joined, in position order, both empty in a row that localizes none; Sequence Window
     * runs from the same number of residues before the first localized site to as many after the
     * last ({@code _} past either protein end, the sites lowercase); each Peptides entry (stripped,
     * its localized sites lowercase, or all uppercase in a row that localizes none) is placed by its
     * first lowercase residue sitting at the first Position, else as covering the Index's
     * {@code start..end}; Precursors and Best Precursor are placed through their peptide.
     */
    DIA_MULTI_SITE,
    /**
     * The MSstats input in {@code dia-quant-output}, {@code msstats.csv} and
     * {@code msstats_ptm.csv}, FragDIA's or DIA-NN's: comma-separated, a field quoted only when it
     * holds a comma, a quote or a line break (RFC 4180). PeptideSequence is a modified sequence
     * ({@code n[42.0106]PEPX[71.0371]K} from FragDIA, DIA-NN's UniMod notation from DIA-NN)
     * placed at Protein.Start (1-based, {@code NA} when unknown) in ProteinName, and restored like
     * a Modified Peptide. The localization columns of msstats_ptm.csv, named after their psm.tsv
     * column ({@code STY:79.9663}), or after the mod tag as given when FragDIA localizes the sites
     * itself ({@code STY:79.96633}, {@code STY: 79.96633}, {@code STY:7.996633e1}: any form the
     * FragDIA panel accepts), hold the peptide with each candidate site's probability behind
     * it ({@code AS(0.0012)DS(0.9988)K}); their {@code X} residues are restored in place, every
     * probability kept.
     */
    MSSTATS
  }

  /** Returns the {@link Kind} for a result file, or {@code null} if the file is not one we edit. */
  static Kind classify(Path file) {
    String name = file.getFileName().toString();
    switch (name) {
      case "psm.tsv":
      case "ion.tsv":
      case "peptide.tsv":
      case "protein.tsv":
      case "combined_ion.tsv":
      case "combined_modified_peptide.tsv":
      case "combined_peptide.tsv":
      case "combined_protein.tsv":
        return Kind.STD;
      default:
        // fall through to directory-scoped patterns
    }
    Path parent = file.getParent();
    String dir = parent == null || parent.getFileName() == null ? "" : parent.getFileName().toString();
    if (dir.equals("tmt-report")) {
      if (name.matches("(abundance|ratio)_(single|multi)-site_.*\\.tsv")) {
        return Kind.TMT_SITE;
      }
      if (name.matches("(abundance|ratio)_peptide_.*\\.tsv")) {
        return Kind.TMT_PEP;
      }
    } else if (dir.equals("dia-quant-output")) {
      // FragReporter's abundance tables, and FragDIA's own combined files. Matched in this folder
      // only (where CmdFragDia writes them), like the abundance tables. FragDIA's combined_gene.tsv
      // carries no sequences and is left alone; its combined_peptide.tsv and combined_protein.tsv,
      // which share IonQuant's names, are classified above, the latter with no Start to edit.
      if (name.matches("abundance_modified-peptide_.*\\.tsv")
          || name.matches("abundance_peptide_.*\\.tsv")
          || FRAGDIA_STD.matcher(name).matches()) {
        return Kind.STD;
      }
      if (name.equals(FRAGDIA_SITE)) {
        return Kind.DIA_SITE;
      }
      if (name.equals(FRAGDIA_MULTI_SITE)) {
        return Kind.DIA_MULTI_SITE;
      }
      // The MSstats input FragDIA, or DIA-NN's conversion, writes into the same folder.
      if (name.equals("msstats.csv") || name.equals("msstats_ptm.csv")) {
        return Kind.MSSTATS;
      }
    }
    return null;
  }

  /**
   * FragDIA's files carry no MS level, whatever its intensity mode: {@code combined_precursor.tsv},
   * {@code combined_site.tsv}, {@code combined_multi_site.tsv}. The site and multi-site files are
   * each one for all mod tags, matched by their exact names: in dia-quant-output only, as IonQuant
   * writes a {@code combined_site.tsv} of its own into the results folder, which is never edited.
   */
  private static final Pattern FRAGDIA_STD = Pattern.compile("combined_(precursor|peptide)\\.tsv");
  private static final String FRAGDIA_SITE = "combined_site.tsv";
  private static final String FRAGDIA_MULTI_SITE = "combined_multi_site.tsv";
  /**
   * A localization column of msstats_ptm.csv, named as psm.tsv names it, {@code STY:79.9663}, or as
   * the target modification is given when FragDIA localizes the sites itself, in any form the
   * FragDIA panel's "Target modifications" accepts ({@code CmdFragDia.MOD_TAG}): FragDIA trims only
   * the ends of each one, so a space after the colon ({@code STY: 79.96633}) and an exponent
   * ({@code STY:7.996633e1}) stay in the column's name. No other MSstats column has a colon in its
   * name.
   */
  private static final Pattern LOCALIZATION_COLUMN =
      Pattern.compile("[A-Za-z]+:\\s*[+-]?[\\d.]+(?:[eE][+-]?\\d+)?");
  /**
   * A restored name in an MSstats PeptideSequence: any parenthesized group but DIA-NN's own
   * {@code (UniMod:..)} annotations. FragDIA's notation has square brackets only.
   */
  private static final Pattern MSSTATS_RESTORED = Pattern.compile("\\((?!UniMod:)");

  /** Whether a file is one of FragDIA's own tables, which only it writes into dia-quant-output. */
  static boolean isFragDiaTable(Path file) {
    Path parent = file.getParent();
    String dir = parent == null || parent.getFileName() == null ? "" : parent.getFileName().toString();
    String name = file.getFileName().toString();
    return dir.equals("dia-quant-output")
        && (FRAGDIA_STD.matcher(name).matches() || name.equals(FRAGDIA_SITE)
            || name.equals(FRAGDIA_MULTI_SITE));
  }

  // ---------------------------------------------------------------------------------------------
  // Column indices
  // ---------------------------------------------------------------------------------------------

  /**
   * Resolves the target column indices for a file from its header. Absent columns are {@code -1} and
   * simply skipped, which is how the same code handles the natural variation between file types
   * (e.g. peptide tables lack Modified Peptide, {@code combined_*} tables lack Localization, protein
   * tables have only Razor Assigned Modifications). FragDIA's precursor and peptide tables use the
   * same names as IonQuant's ({@code Peptide Sequence}, {@code Modified Sequence}, {@code Start},
   * {@code End}); the columns of its site and multi-site files ({@code combined_site.tsv},
   * {@code combined_multi_site.tsv}), which share their names, are resolved for
   * {@link Kind#DIA_SITE} and {@link Kind#DIA_MULTI_SITE} only, so a same-named column elsewhere
   * (TMT's {@code Index}) is never touched. The MSstats input's columns
   * ({@code ProteinName}, {@code PeptideSequence}, {@code Protein.Start}, {@code Protein.End} and
   * the localization columns) are resolved for {@link Kind#MSSTATS} only, the first four into the
   * protein, modified peptide, start and end of the other kinds.
   */
  static final class ColIdx {
    final int pep;        // plain peptide: "Peptide" / "Peptide Sequence"
    final int modpep;     // "Modified Peptide" / "Modified Sequence"
    final int prev;       // "Prev AA"
    final int next;       // "Next AA"
    final int extendedpep;        // "Extended Peptide"
    final int start;      // "Protein Start" / "Start"
    final int end;        // "Protein End" / "End"
    final int assignedmod;       // "Assigned Modifications"
    final int razor;      // "Razor Assigned Modifications"
    final int localization;        // "Localization"
    final int protein;       // "Protein"
    final int seqwindow;         // "SequenceWindow" (TMT)
    final int decoy;      // "Is Decoy", FragDIA's tables only: a row reading "true" is left as written
    // FragDIA combined_site.tsv and combined_multi_site.tsv columns (DIA_SITE, DIA_MULTI_SITE only;
    // -1 otherwise). Their Modification column (the row's mod tag, X:71.0371 included) is not
    // resolved, so no pass ever edits it.
    final int index;      // "Index": <Protein ID>_<Residue><Position>, or for the multi-site
                          // file <Protein ID>_<start>_<end>_<n>_<k>[_<Residue><Position>...]
    final int residue;    // "Residue" (multi-site: ';'-joined)
    final int position;   // "Position", 1-based (multi-site: ';'-joined)
    final int sitewindow;        // "Sequence Window"
    final int peptides;   // "Peptides": ';'-joined, sites lowercase
    final int precursors;        // "Precursors": ';'-joined modseq/charge
    final int bestprecursor;     // "Best Precursor": modseq/charge
    // MSstats input localization columns, e.g. "STY:79.9663" (MSSTATS only; empty otherwise)
    final int[] siteprobs;
    /**
     * Column used for the already-edited guard (a restored '(' name here means already restored):
     * the plain peptide, a FragDIA site table's Peptides, the MSstats input's PeptideSequence.
     */
    final int guardCol;

    ColIdx(String[] header, Kind kind, boolean fragDia) {
      boolean msstats = kind == Kind.MSSTATS;
      pep = indexOf(header, "Peptide", "Peptide Sequence");
      modpep = msstats ? indexOf(header, "PeptideSequence")
          : indexOf(header, "Modified Peptide", "Modified Sequence");
      prev = indexOf(header, "Prev AA");
      next = indexOf(header, "Next AA");
      extendedpep = indexOf(header, "Extended Peptide");
      start = msstats ? indexOf(header, "Protein.Start")
          : indexOf(header, "Protein Start", "Start");
      end = msstats ? indexOf(header, "Protein.End") : indexOf(header, "Protein End", "End");
      assignedmod = indexOf(header, "Assigned Modifications");
      razor = indexOf(header, "Razor Assigned Modifications");
      localization = indexOf(header, "Localization");
      protein = msstats ? indexOf(header, "ProteinName") : indexOf(header, "Protein");
      seqwindow = indexOf(header, "SequenceWindow");
      decoy = fragDia ? indexOf(header, "Is Decoy") : -1;
      boolean site = kind == Kind.DIA_SITE || kind == Kind.DIA_MULTI_SITE;
      index = site ? indexOf(header, "Index") : -1;
      residue = site ? indexOf(header, "Residue") : -1;
      position = site ? indexOf(header, "Position") : -1;
      sitewindow = site ? indexOf(header, "Sequence Window") : -1;
      peptides = site ? indexOf(header, "Peptides") : -1;
      precursors = site ? indexOf(header, "Precursors") : -1;
      bestprecursor = site ? indexOf(header, "Best Precursor") : -1;
      List<Integer> probs = new ArrayList<>();
      for (int i = 0; msstats && i < header.length; i++) {
        if (LOCALIZATION_COLUMN.matcher(header[i]).matches()) {
          probs.add(i);
        }
      }
      siteprobs = probs.stream().mapToInt(Integer::intValue).toArray();
      // TMT tables call their plain-peptide column "Peptide" too (index found by `pep` above).
      // A FragDIA site or multi-site table has none; its Peptides list holds stripped sequences,
      // never a '('.
      // The MSstats input has none either; its PeptideSequence holds no '(' but DIA-NN's UniMod.
      guardCol = site ? peptides : msstats ? modpep : pep;
    }

    private static int indexOf(String[] header, String... names) {
      for (String want : names) {
        for (int i = 0; i < header.length; i++) {
          if (header[i].equals(want)) {
            return i;
          }
        }
      }
      return -1;
    }
  }

  // ---------------------------------------------------------------------------------------------
  // File editing
  // ---------------------------------------------------------------------------------------------

  /** Outcome of editing one file. */
  static final class Result {
    final boolean skipped;   // true if the file was already edited (guard tripped)
    final int rowsChanged;

    Result(boolean skipped, int rowsChanged) {
      this.skipped = skipped;
      this.rowsChanged = rowsChanged;
    }
  }

  /**
   * Reads {@code in}, restores extended amino acids, and writes to {@code out} (may equal {@code in}).
   * Preserves the original line terminator, trailing newline, and exact field count of every row;
   * only the target columns are ever changed. Returns a skipped {@link Result} without writing if the
   * file is detected as already edited.
   */
  static Result editFile(Path in, Path out, Map<String, ProteinSeq> fasta, Kind kind)
      throws IOException {
    String content = new String(Files.readAllBytes(in), StandardCharsets.UTF_8);
    if (content.isEmpty()) {
      if (!in.equals(out)) {
        Files.copy(in, out, StandardCopyOption.REPLACE_EXISTING);
      }
      return new Result(false, 0);
    }
    // Determine the file's line terminator from its first line ending (robust to a stray CRLF in a
    // field flipping the whole file), then preserve it exactly on write.
    int firstNl = content.indexOf('\n');
    String eol = (firstNl > 0 && content.charAt(firstNl - 1) == '\r') ? "\r\n" : "\n";
    boolean trailingEol = content.endsWith(eol);
    String[] lines = content.split(Pattern.quote(eol), -1);
    int nLines = lines.length - (trailingEol ? 1 : 0);
    if (nLines <= 0) {
      if (!in.equals(out)) {
        Files.copy(in, out, StandardCopyOption.REPLACE_EXISTING);
      }
      return new Result(false, 0);
    }

    String[] header = fields(lines[0], kind);
    ColIdx colIdx = new ColIdx(header, kind, isFragDiaTable(in));

    // Already-edited guard: a restored '(' name in the guard column (the plain peptide, mostly)
    // means names were already restored.
    if (colIdx.guardCol >= 0) {
      for (int i = 1; i < nLines; i++) {
        String[] f = fields(lines[i], kind);
        if (colIdx.guardCol < f.length && isRestored(f[colIdx.guardCol], kind)) {
          return new Result(true, 0);
        }
      }
    }

    int changed = 0;
    StringBuilder sb = new StringBuilder(content.length() + 64);
    sb.append(lines[0]);
    for (int i = 1; i < nLines; i++) {
      String edited = kind == Kind.MSSTATS ? editMsstatsRow(lines[i], colIdx, fasta)
          : editRow(lines[i], colIdx, fasta, kind);
      sb.append(eol).append(edited);
      if (!edited.equals(lines[i])) {
        changed++;
      }
    }
    if (trailingEol) {
      sb.append(eol);
    }

    if (in.equals(out)) {
      Path tmp = Files.createTempFile(in.toAbsolutePath().getParent(), in.getFileName().toString(),
          ".extaa.tmp");
      Files.write(tmp, sb.toString().getBytes(StandardCharsets.UTF_8));
      Files.move(tmp, out, StandardCopyOption.REPLACE_EXISTING);
    } else {
      Files.write(out, sb.toString().getBytes(StandardCharsets.UTF_8));
    }
    return new Result(false, changed);
  }

  /**
   * A row's fields: tab-separated, or for {@link Kind#MSSTATS} comma-separated, their quotes
   * undone.
   */
  private static String[] fields(String line, Kind kind) {
    if (kind != Kind.MSSTATS) {
      return line.split("\t", -1);
    }
    return csvSplit(line).stream().map(ExtendedAAResultsEdit::csvUnquote).toArray(String[]::new);
  }

  /** Whether a guard column's value already holds a restored name. */
  private static boolean isRestored(String value, Kind kind) {
    return kind == Kind.MSSTATS ? MSSTATS_RESTORED.matcher(value).find() : value.indexOf('(') >= 0;
  }

  /**
   * Edits one row of the MSstats input, returning the (possibly unchanged) line. PeptideSequence is
   * restored like a Modified Peptide, and each localization column in place, both at Protein.Start
   * in ProteinName; nothing changes in a row without both. An unchanged field is written back
   * exactly as it was read, quotes included, and a changed one quoted only if it needs to be.
   */
  static String editMsstatsRow(String line, ColIdx colIdx, Map<String, ProteinSeq> fasta) {
    List<String> raw = csvSplit(line);
    String[] values = raw.stream().map(ExtendedAAResultsEdit::csvUnquote).toArray(String[]::new);
    ProteinSeq prot = has(values, colIdx.protein) ? fasta.get(values[colIdx.protein]) : null;
    int start = intAt(values, colIdx.start);
    if (prot == null || start < 1) {
      return line;
    }
    int off0 = start - 1;
    String[] edited = values.clone();
    if (has(values, colIdx.modpep)) {
      String modpep = values[colIdx.modpep];
      edited[colIdx.modpep] = mapModPeptide(modpep, tokensFromModpep(modpep, prot, off0));
    }
    for (int c : colIdx.siteprobs) {
      if (has(values, c)) {
        edited[c] = mapLocalizedPeptide(values[c], prot, off0);
      }
    }
    if (Arrays.equals(values, edited)) {
      return line;
    }
    StringBuilder sb = new StringBuilder(line.length() + 16);
    for (int i = 0; i < edited.length; i++) {
      if (i > 0) {
        sb.append(',');
      }
      sb.append(edited[i].equals(values[i]) ? raw.get(i) : csvQuote(edited[i]));
    }
    return sb.toString();
  }

  /**
   * The fields of a comma-separated line exactly as written, quotes included: a comma inside a
   * quoted field does not separate, and a doubled quote inside one is part of it (RFC 4180). A
   * quoted line break is not supported, as the file is read line by line.
   */
  static List<String> csvSplit(String line) {
    List<String> out = new ArrayList<>();
    boolean quoted = false;
    int from = 0;
    for (int i = 0; i < line.length(); i++) {
      char c = line.charAt(i);
      if (c == '"') {
        quoted = !quoted; // a doubled quote toggles twice
      } else if (c == ',' && !quoted) {
        out.add(line.substring(from, i));
        from = i + 1;
      }
    }
    out.add(line.substring(from));
    return out;
  }

  /** A field's value: a quoted field without its quotes, its doubled quotes made single. */
  static String csvUnquote(String raw) {
    if (raw.length() >= 2 && raw.charAt(0) == '"' && raw.charAt(raw.length() - 1) == '"') {
      return raw.substring(1, raw.length() - 1).replace("\"\"", "\"");
    }
    return raw;
  }

  /** A value as a field, quoted only when it holds a comma, a quote or a line break (RFC 4180). */
  static String csvQuote(String value) {
    if (value.indexOf(',') < 0 && value.indexOf('"') < 0 && value.indexOf('\n') < 0
        && value.indexOf('\r') < 0) {
      return value;
    }
    return '"' + value.replace("\"", "\"\"") + '"';
  }

  /** Edits one data row, returning the (possibly unchanged) tab-joined line. */
  static String editRow(String line, ColIdx colIdx, Map<String, ProteinSeq> fasta, Kind kind) {
    String[] splits = line.split("\t", -1);
    // A decoy's X residues have no name to restore (and FragDIA reads its Start/End in the target),
    // so a decoy row is left exactly as written, its X mass entries included.
    if (has(splits, colIdx.decoy) && splits[colIdx.decoy].trim().equalsIgnoreCase("true")) {
      return line;
    }
    ProteinSeq prot = (colIdx.protein >= 0 && colIdx.protein < splits.length) ? fasta.get(splits[colIdx.protein]) : null;

    if (prot != null) {
      if (kind == Kind.STD) {
        editStdRow(splits, colIdx, prot);
      } else if (kind == Kind.TMT_SITE || kind == Kind.TMT_PEP) {
        editTmtRow(splits, colIdx, prot, kind);
      } else if (kind == Kind.DIA_SITE) {
        editDiaSiteRow(splits, colIdx, prot);
      } else if (kind == Kind.DIA_MULTI_SITE) {
        editDiaMultiSiteRow(splits, colIdx, prot);
      }
    }

    // Modification-list columns are position-independent: just drop entries on X residues.
    if (has(splits, colIdx.assignedmod) && splits[colIdx.assignedmod].contains("X(")) {
      splits[colIdx.assignedmod] = removeXMods(splits[colIdx.assignedmod]);
    }
    if (has(splits, colIdx.razor) && splits[colIdx.razor].contains("X(")) {
      splits[colIdx.razor] = removeXMods(splits[colIdx.razor]);
    }
    if (has(splits, colIdx.localization) && splits[colIdx.localization].contains("X:")) {
      splits[colIdx.localization] = removeXLocalization(splits[colIdx.localization]);
    }

    return String.join("\t", splits);
  }

  private static void editStdRow(String[] splits, ColIdx colIdx, ProteinSeq prot) {
    int start = intAt(splits, colIdx.start);
    int end = intAt(splits, colIdx.end);
    if (start < 0) {
      return; // no peptide coordinates (e.g. protein.tsv) — nothing position-based to do
    }
    int off0 = start - 1;

    String plainPep = has(splits, colIdx.pep) ? splits[colIdx.pep] : null;
    List<String> tokens = (plainPep != null && plainPep.indexOf('X') >= 0)
        ? tokensFor(plainPep, prot, off0) : null;

    if (plainPep != null && plainPep.indexOf('X') >= 0) {
      splits[colIdx.pep] = mapPlainByOffset(plainPep, prot, off0);
    }
    if (has(splits, colIdx.modpep) && splits[colIdx.modpep].indexOf('X') >= 0) {
      List<String> t = tokens != null ? tokens : tokensFromModpep(splits[colIdx.modpep], prot, off0);
      splits[colIdx.modpep] = mapModPeptide(splits[colIdx.modpep], t);
    }
    if (has(splits, colIdx.extendedpep) && splits[colIdx.extendedpep].indexOf('X') >= 0) {
      splits[colIdx.extendedpep] = mapExtendedPeptide(splits[colIdx.extendedpep], prot, start, end);
    }
    if (has(splits, colIdx.prev) && splits[colIdx.prev].equals("X")) {
      String t = prot.tokenAt(start - 2);
      if (t != null) {
        splits[colIdx.prev] = t;
      }
    }
    if (has(splits, colIdx.next) && splits[colIdx.next].equals("X") && end >= 0) {
      String t = prot.tokenAt(end); // 0-based index just past the peptide
      if (t != null) {
        splits[colIdx.next] = t;
      }
    }
  }

  private static void editTmtRow(String[] splits, ColIdx colIdx, ProteinSeq prot, Kind kind) {
    if (has(splits, colIdx.pep) && splits[colIdx.pep].indexOf('X') >= 0) {
      splits[colIdx.pep] = mapTmtPeptides(splits[colIdx.pep], prot);
    }
    if (has(splits, colIdx.seqwindow) && splits[colIdx.seqwindow].indexOf('X') >= 0) {
      if (kind == Kind.TMT_PEP && splits[colIdx.seqwindow].indexOf('.') >= 0) {
        int start = intAt(splits, colIdx.start);
        int end = intAt(splits, colIdx.end);
        if (start >= 0) {
          splits[colIdx.seqwindow] = mapExtendedPeptide(splits[colIdx.seqwindow], prot, start, end);
        }
      } else {
        splits[colIdx.seqwindow] = mapWindowSearch(splits[colIdx.seqwindow], prot);
      }
    }
  }

  /**
   * Edits one FragDIA site row. Residue and Index change only when the site itself is an extended
   * residue ({@code X} with a name at Position): Residue becomes the name, and an Index ending in
   * {@code _X<Position>} becomes {@code _<name><Position>}. Sequence Window is mapped at its fixed
   * offset from Position; Peptides by the lowercase site they share with the row; Precursors and Best
   * Precursor through the Peptides entry of the same stripped sequence (search if none).
   */
  private static void editDiaSiteRow(String[] splits, ColIdx colIdx, ProteinSeq prot) {
    int position = intAt(splits, colIdx.position);
    if (position < 1 || position > prot.length()) {
      return;
    }
    String siteTok = prot.tokenAt(position - 1);
    if (siteTok != null && has(splits, colIdx.residue) && splits[colIdx.residue].equals("X")) {
      splits[colIdx.residue] = siteTok;
      if (has(splits, colIdx.index)) {
        String index = splits[colIdx.index];
        String suffix = "_X" + position;
        if (index.endsWith(suffix)) {
          splits[colIdx.index] = index.substring(0, index.length() - suffix.length()) + "_" + siteTok
              + position;
        }
      }
    }
    if (has(splits, colIdx.sitewindow) && hasX(splits[colIdx.sitewindow])) {
      splits[colIdx.sitewindow] = mapSiteWindow(splits[colIdx.sitewindow], prot, position);
    }
    // Offsets of this row's peptides (stripped, uppercase), to place its precursors.
    Map<String, Integer> offsets = new HashMap<>();
    if (has(splits, colIdx.peptides) && hasX(splits[colIdx.peptides])) {
      splits[colIdx.peptides] = mapSitePeptides(splits[colIdx.peptides], prot, position, offsets);
    }
    if (has(splits, colIdx.precursors) && hasX(splits[colIdx.precursors])) {
      splits[colIdx.precursors] = mapPrecursorIds(splits[colIdx.precursors], prot, offsets);
    }
    if (has(splits, colIdx.bestprecursor) && hasX(splits[colIdx.bestprecursor])) {
      splits[colIdx.bestprecursor] = mapPrecursorIds(splits[colIdx.bestprecursor], prot, offsets);
    }
  }

  /**
   * Edits one FragDIA multi-site row. Residue and the site list that ends Index change only where a
   * localized site is itself an extended residue ({@code X} with a name at its Position): that
   * Residue entry becomes the name, and the Index's {@code _<Residue><Position>...} list is
   * written again from the restored residues, e.g. {@code _X6X8} becoming
   * {@code _(modA)6(modA)8}; Residue is left alone unless it lists one residue per Position, and
   * Index unless it ends in that list. Sequence Window is mapped at its fixed offset from the first
   * localized site; Peptides by the lowercase site they share with the row, or, in a row that
   * localizes none, as covering the Index's {@code start..end}; Precursors and Best Precursor
   * through the Peptides entry of the same stripped sequence (search if none).
   */
  private static void editDiaMultiSiteRow(String[] splits, ColIdx colIdx, ProteinSeq prot) {
    int[] positions = positionList(has(splits, colIdx.position) ? splits[colIdx.position] : "");
    if (positions == null) {
      return; // a Position that does not read as protein positions
    }
    int[] span = has(splits, colIdx.index)
        ? multiSiteSpan(splits[colIdx.index], positions.length) : null;
    if (positions.length > 0 && has(splits, colIdx.residue)) {
      String[] residues = splits[colIdx.residue].split(";", -1);
      if (residues.length == positions.length) {
        String[] restored = residues.clone();
        for (int i = 0; i < residues.length; i++) {
          String tok = residues[i].equals("X") ? prot.tokenAt(positions[i] - 1) : null;
          if (tok != null) {
            restored[i] = tok;
          }
        }
        if (!Arrays.equals(residues, restored)) {
          splits[colIdx.residue] = String.join(";", restored);
          if (has(splits, colIdx.index)) {
            String index = splits[colIdx.index];
            String suffix = "_" + siteList(residues, positions);
            if (index.endsWith(suffix)) {
              splits[colIdx.index] = index.substring(0, index.length() - suffix.length()) + "_"
                  + siteList(restored, positions);
            }
          }
        }
      }
    }
    if (positions.length > 0 && has(splits, colIdx.sitewindow)
        && hasX(splits[colIdx.sitewindow])) {
      splits[colIdx.sitewindow] = mapSpanWindow(splits[colIdx.sitewindow], prot, positions[0],
          positions[positions.length - 1]);
    }
    // Offsets of this row's peptides (stripped, uppercase), to place its precursors.
    Map<String, Integer> offsets = new HashMap<>();
    if (has(splits, colIdx.peptides) && hasX(splits[colIdx.peptides])) {
      splits[colIdx.peptides] = mapMultiSitePeptides(splits[colIdx.peptides], prot, positions,
          span, offsets);
    }
    if (has(splits, colIdx.precursors) && hasX(splits[colIdx.precursors])) {
      splits[colIdx.precursors] = mapPrecursorIds(splits[colIdx.precursors], prot, offsets);
    }
    if (has(splits, colIdx.bestprecursor) && hasX(splits[colIdx.bestprecursor])) {
      splits[colIdx.bestprecursor] = mapPrecursorIds(splits[colIdx.bestprecursor], prot, offsets);
    }
  }

  /**
   * A multi-site Position: the 1-based protein positions of the localized sites, {@code ;}-joined;
   * none when empty, as in a row that localizes none. {@code null} if an entry is not a positive
   * integer.
   */
  static int[] positionList(String val) {
    if (val.trim().isEmpty()) {
      return new int[0];
    }
    String[] parts = val.split(";", -1);
    int[] out = new int[parts.length];
    for (int i = 0; i < parts.length; i++) {
      try {
        out[i] = Integer.parseInt(parts[i].trim());
      } catch (NumberFormatException e) {
        return null;
      }
      if (out[i] < 1) {
        return null;
      }
    }
    return out;
  }

  /** A multi-site Index's site list: each residue followed by its position, no separator. */
  private static String siteList(String[] residues, int[] positions) {
    StringBuilder sb = new StringBuilder();
    for (int i = 0; i < positions.length; i++) {
      sb.append(residues[i]).append(positions[i]);
    }
    return sb.toString();
  }

  /**
   * The {@code start} and {@code end} of a multi-site Index,
   * {@code <Protein ID>_<start>_<end>_<n>_<k>[_<sites>]}, read from its end, as a Protein ID may
   * hold an underscore: the site list is there only when {@code k}, the number of localized sites,
   * is above 0, and {@code k} must equal {@code localized}, the row's number of Positions.
   * {@code null} if the Index does not read so.
   */
  static int[] multiSiteSpan(String index, int localized) {
    String head = index;
    if (localized > 0) {
      int u = head.lastIndexOf('_');
      if (u < 0) {
        return null;
      }
      head = head.substring(0, u);
    }
    int[] nums = new int[4]; // start, end, n, k
    for (int k = 3; k >= 0; k--) {
      int u = head.lastIndexOf('_');
      if (u < 0) {
        return null;
      }
      try {
        nums[k] = Integer.parseInt(head.substring(u + 1));
      } catch (NumberFormatException e) {
        return null;
      }
      head = head.substring(0, u);
    }
    if (nums[3] != localized || nums[0] < 1 || nums[1] < nums[0]) {
      return null;
    }
    return new int[]{nums[0], nums[1]};
  }

  // ---------------------------------------------------------------------------------------------
  // Sequence mappers
  // ---------------------------------------------------------------------------------------------

  /**
   * Replaces each {@code X} in a plain sequence with the restored name, where the residue at
   * sequence index {@code i} is protein position {@code off0 + i}. A character is substituted only
   * when an extended residue actually exists at that protein position; genuine unknown-{@code X}
   * residues and all other characters (normal AAs, {@code .}, {@code _}, {@code -}) pass through
   * unchanged.
   */
  static String mapPlainByOffset(String seq, ProteinSeq prot, int off0) {
    return mapByOffset(seq, prot, off0, false);
  }

  /**
   * As {@link #mapPlainByOffset}, but a lowercase {@code x} (a site marked by lowercasing its
   * residue) is restored too, to the name exactly as the FASTA spells it. Other residues keep
   * their case.
   */
  static String mapMarkedByOffset(String seq, ProteinSeq prot, int off0) {
    return mapByOffset(seq, prot, off0, true);
  }

  private static String mapByOffset(String seq, ProteinSeq prot, int off0, boolean lowercaseToo) {
    StringBuilder sb = new StringBuilder(seq.length() + 8);
    for (int i = 0; i < seq.length(); i++) {
      char c = seq.charAt(i);
      int pos = off0 + i;
      boolean isX = c == 'X' || (lowercaseToo && c == 'x');
      // Substitute only where an extended residue actually exists. A genuine "unknown" X residue
      // (a literal X in the FASTA, with no parenthesized name) has no token and is left as X.
      String tok = (isX && pos >= 0 && pos < prot.length()) ? prot.tokenAt(pos) : null;
      sb.append(tok != null ? tok : String.valueOf(c));
    }
    return sb.toString();
  }

  /** Restored names for each {@code X} in a plain peptide, in order of appearance. */
  static List<String> tokensFor(String plainPep, ProteinSeq prot, int off0) {
    List<String> out = new ArrayList<>();
    for (int i = 0; i < plainPep.length(); i++) {
      if (plainPep.charAt(i) == 'X') {
        int pos = off0 + i;
        String t = (pos >= 0 && pos < prot.length()) ? prot.tokenAt(pos) : null;
        out.add(t != null ? t : "X");
      }
    }
    return out;
  }

  /**
   * Restores a Modified Peptide by replacing each {@code X} residue (and the one mod annotation
   * directly after it, {@code X[71.0371]} or {@code X(UniMod:..)}) with the corresponding restored
   * name, in order, which drops the now-meaningless mass. The k-th {@code X} residue in the modified
   * peptide is the k-th {@code X} in the plain peptide, so the tokens computed from the plain peptide
   * apply directly regardless of terminal mods ({@code n[43]}, {@code n(UniMod:1)},
   * {@code c[-12.3456]}, {@code _(UniMod:1)}) or other residue mods ({@code M[147]}); an {@code X}
   * inside an annotation ({@code [Xyl(1)]}) is not a residue (see {@link #scanModSeq}). A
   * {@code null} or {@code "X"} token (no name at that position) keeps the residue and its
   * annotation as written.
   */
  static String mapModPeptide(String modpep, List<String> tokens) {
    List<int[]> xs = scanModSeq(modpep).xs;
    if (xs.isEmpty()) {
      return modpep;
    }
    StringBuilder sb = new StringBuilder(modpep.length() + 8);
    int last = 0;
    for (int k = 0; k < xs.size(); k++) {
      String t = k < tokens.size() ? tokens.get(k) : null;
      if (t == null || t.equals("X")) {
        continue;
      }
      int[] x = xs.get(k);
      sb.append(modpep, last, x[1]).append(t);
      last = x[2];
    }
    sb.append(modpep, last, modpep.length());
    return sb.toString();
  }

  /**
   * Restores a peptide with a probability behind each candidate site, as psm.tsv's localization
   * columns write it ({@code AS(0.0012)DS(0.9988)K}), placed at {@code off0}: each {@code X}
   * residue is replaced by its name, and an annotation behind it is kept, as it is a probability
   * rather than a mass. An {@code X} with no name at its position stays. {@code NA} has no residue
   * to restore.
   */
  static String mapLocalizedPeptide(String val, ProteinSeq prot, int off0) {
    ModSeq m = scanModSeq(val);
    if (m.xs.isEmpty()) {
      return val;
    }
    List<String> tokens = tokensAt(m, prot, off0);
    StringBuilder sb = new StringBuilder(val.length() + 8);
    int last = 0;
    for (int k = 0; k < m.xs.size(); k++) {
      if (tokens.get(k).equals("X")) {
        continue;
      }
      int at = m.xs.get(k)[1];
      sb.append(val, last, at).append(tokens.get(k));
      last = at + 1;
    }
    sb.append(val, last, val.length());
    return sb.toString();
  }

  /** Fallback token extraction by walking a Modified Peptide when no plain peptide column exists. */
  static List<String> tokensFromModpep(String modpep, ProteinSeq prot, int off0) {
    return tokensAt(scanModSeq(modpep), prot, off0);
  }

  /** Restored names of a scanned modified sequence's {@code X} residues placed at {@code off0}. */
  private static List<String> tokensAt(ModSeq m, ProteinSeq prot, int off0) {
    List<String> out = new ArrayList<>(m.xs.size());
    for (int[] x : m.xs) {
      int pos = off0 + x[0];
      String t = (pos >= 0 && pos < prot.length()) ? prot.tokenAt(pos) : null;
      out.add(t != null ? t : "X");
    }
    return out;
  }

  /** A modified sequence's residues and the place of each of its {@code X} residues. */
  static final class ModSeq {
    /** The residues, uppercase: the stripped peptide. */
    final String stripped;
    /**
     * Per {@code X} residue, in order: {residue index in {@link #stripped}, start of the X in the
     * string, end (exclusive) of the X with the one annotation directly after it}.
     */
    final List<int[]> xs;

    ModSeq(String stripped, List<int[]> xs) {
      this.stripped = stripped;
      this.xs = xs;
    }
  }

  /**
   * Walks a modified sequence in any of the notations a DIA library may carry verbatim (MSFragger
   * {@code n[43]PEPTX[71]IDEc[16]}; UniMod ids and signed masses behind the same {@code n} and
   * {@code c}, {@code n(UniMod:1)PEPTX[+71.0371]IDEc(UniMod:2)}, as FragSpecLib and FragCast write
   * them, or behind {@code _} or {@code .}, or at the N terminus no marker, in older libraries; an
   * underscore-wrapped notation with named modifications, {@code _[Acetyl (Protein N-term)]PEPTIDE_};
   * braces {@code {Phospho}}). As FragDIA reads it: the residues are the ASCII letters outside every
   * bracket, uppercased; an annotation is a {@code (..)}, {@code [..]} or {@code {..}} group, nesting
   * allowed; a lowercase {@code n} opening the sequence with an annotation behind it, or a
   * {@code c} after the first character whose annotations, one or a run of them
   * ({@code PEPTIDEKc(UniMod:2)[-12.3456]}), close it, is a terminus; separators ({@code .},
   * {@code _}, {@code -}) are not residues.
   */
  static ModSeq scanModSeq(String s) {
    StringBuilder stripped = new StringBuilder(s.length());
    List<int[]> xs = new ArrayList<>();
    int n = s.length();
    int i = 0;
    while (i < n) {
      char c = s.charAt(i);
      if (isOpen(c)) {
        i = annotationEnd(s, i);
        continue;
      }
      boolean annotated = i + 1 < n && isOpen(s.charAt(i + 1));
      if (annotated
          && ((c == 'n' && i == 0) || (c == 'c' && i > 0 && annotationsEnd(s, i + 1) == n))) {
        i++; // terminus marker, not a residue
        continue;
      }
      if (c < 128 && Character.isLetter(c)) {
        char r = Character.toUpperCase(c);
        if (r == 'X') {
          xs.add(new int[]{stripped.length(), i, annotated ? annotationEnd(s, i + 1) : i + 1});
        }
        stripped.append(r);
      }
      i++;
    }
    return new ModSeq(stripped.toString(), xs);
  }

  private static boolean isOpen(char c) {
    return c == '[' || c == '(' || c == '{';
  }

  /** End (exclusive) of the annotation opening at {@code open}; the string's end if it never closes. */
  private static int annotationEnd(String s, int open) {
    int depth = 0;
    for (int i = open; i < s.length(); i++) {
      char c = s.charAt(i);
      if (isOpen(c)) {
        depth++;
      } else if ((c == ']' || c == ')' || c == '}') && --depth == 0) {
        return i + 1;
      }
    }
    return s.length();
  }

  /** End (exclusive) of the run of annotations directly behind each other from {@code open}. */
  private static int annotationsEnd(String s, int open) {
    int end = annotationEnd(s, open);
    while (end < s.length() && isOpen(s.charAt(end))) {
      end = annotationEnd(s, end);
    }
    return end;
  }

  private static boolean hasX(String s) {
    return s.indexOf('X') >= 0 || s.indexOf('x') >= 0;
  }

  /**
   * Restores a FragDIA site Sequence Window: the residues centred on the 1-based site
   * {@code position}, {@code _} past either protein end, the site itself lowercase. The window sits
   * at a fixed offset from the site, so it is mapped there directly; a lowercase {@code x} centre (a
   * site on an extended residue) is restored to the name in its FASTA case, like every other
   * {@code X} (see the class notes). A window that does not read as the protein at that offset (an
   * even length, a different FASTA, an already restored window) is left untouched rather than
   * corrupted.
   */
  static String mapSiteWindow(String window, ProteinSeq prot, int position) {
    return mapSpanWindow(window, prot, position, position);
  }

  /**
   * Restores a FragDIA multi-site Sequence Window: the residues from the 1-based {@code first}
   * localized site to the {@code last}, with as many residues before the first as after the last
   * ({@code _} past either protein end, the sites lowercase). The window sits at a fixed offset
   * from the first site, so it is mapped there directly, as {@link #mapSiteWindow}, which is the
   * span of one site; a window that does not read as the protein at that offset (flanks of unequal
   * length, a different FASTA, an already restored window) is left untouched.
   */
  static String mapSpanWindow(String window, ProteinSeq prot, int first, int last) {
    int len = window.length();
    int span = last - first + 1;
    if (span < 1 || len < span || (len - span) % 2 != 0) {
      return window;
    }
    int off0 = (first - 1) - (len - span) / 2;
    for (int j = 0; j < len; j++) {
      char c = window.charAt(j);
      int pos = off0 + j;
      boolean inside = pos >= 0 && pos < prot.length();
      boolean fits = c == '_' ? !inside
          : inside && Character.toUpperCase(c) == Character.toUpperCase(prot.xform.charAt(pos));
      if (!fits) {
        return window;
      }
    }
    return mapMarkedByOffset(window, prot, off0);
  }

  /**
   * Restores a FragDIA site Peptides list ({@code ;}-joined stripped peptides, each with its
   * precursor's sites lowercase). Each peptide is placed where one of its lowercase residues sits at
   * the row's {@code position} (so a peptide occurring twice in the protein takes the occurrence of
   * this site), else by search; {@code X} and a lowercase {@code x} site are restored. Each placed
   * peptide's offset is recorded in {@code offsets} under its uppercase sequence, for
   * {@link #mapPrecursorIds}.
   */
  static String mapSitePeptides(String val, ProteinSeq prot, int position,
      Map<String, Integer> offsets) {
    String[] parts = val.split(";", -1);
    for (int i = 0; i < parts.length; i++) {
      if (!hasX(parts[i])) {
        continue;
      }
      String upper = parts[i].toUpperCase(Locale.ROOT);
      int off = -1;
      for (int k = 0; k < parts[i].length() && off < 0; k++) {
        if (Character.isLowerCase(parts[i].charAt(k)) && matchesAt(prot, upper, position - 1 - k)) {
          off = position - 1 - k;
        }
      }
      if (off < 0) {
        off = findOffset(prot, upper, -1);
      }
      if (off >= 0) {
        offsets.put(upper, off);
        parts[i] = mapMarkedByOffset(parts[i], prot, off);
      }
    }
    return String.join(";", parts);
  }

  /**
   * Restores a FragDIA multi-site Peptides list ({@code ;}-joined stripped peptides, each with the
   * row's localized sites lowercase, or all uppercase in a row that localizes none). Each peptide
   * is placed where its first lowercase residue sits at the row's first position; else, from the
   * row's Index {@code span} ({@code start}, {@code end}; {@code null} if unread), at the first
   * place it covers both, as every peptide of a row holds the tag sites the Index spans; else by
   * search. A peptide occurring twice in the protein so takes the occurrence of this row.
   * {@code X} and a lowercase {@code x} site are restored, and each placed peptide's offset is
   * recorded in {@code offsets} under its uppercase sequence, for {@link #mapPrecursorIds}.
   */
  static String mapMultiSitePeptides(String val, ProteinSeq prot, int[] positions, int[] span,
      Map<String, Integer> offsets) {
    String[] parts = val.split(";", -1);
    for (int i = 0; i < parts.length; i++) {
      if (!hasX(parts[i])) {
        continue;
      }
      String upper = parts[i].toUpperCase(Locale.ROOT);
      int off = -1;
      int firstSite = firstLowercase(parts[i]);
      if (firstSite >= 0 && positions.length > 0
          && matchesAt(prot, upper, positions[0] - 1 - firstSite)) {
        off = positions[0] - 1 - firstSite;
      }
      if (off < 0 && span != null) {
        // covering 1-based start..end: off <= start - 1 and off + length - 1 >= end - 1
        for (int o = Math.max(0, span[1] - upper.length()); o <= span[0] - 1 && off < 0; o++) {
          if (matchesAt(prot, upper, o)) {
            off = o;
          }
        }
      }
      if (off < 0) {
        off = findOffset(prot, upper, -1);
      }
      if (off >= 0) {
        offsets.put(upper, off);
        parts[i] = mapMarkedByOffset(parts[i], prot, off);
      }
    }
    return String.join(";", parts);
  }

  /** Index of the first lowercase letter, or -1. */
  private static int firstLowercase(String s) {
    for (int k = 0; k < s.length(); k++) {
      if (Character.isLowerCase(s.charAt(k))) {
        return k;
      }
    }
    return -1;
  }

  /**
   * Restores a {@code ;}-joined list of FragDIA precursor ids, {@code <modified sequence>/<charge>}
   * (site Precursors and Best Precursor). Each is placed at the offset its stripped sequence got in
   * {@code offsets}, else by search, and its {@code X} residues restored as in
   * {@link #mapModPeptide}; the {@code /charge} is kept.
   */
  static String mapPrecursorIds(String val, ProteinSeq prot, Map<String, Integer> offsets) {
    String[] parts = val.split(";", -1);
    for (int i = 0; i < parts.length; i++) {
      String id = parts[i];
      int slash = id.lastIndexOf('/');
      String modseq = slash >= 0 ? id.substring(0, slash) : id;
      ModSeq m = scanModSeq(modseq);
      if (m.xs.isEmpty()) {
        continue;
      }
      Integer known = offsets.get(m.stripped);
      int off = known != null ? known : findOffset(prot, m.stripped, -1);
      if (off < 0) {
        continue;
      }
      String charge = slash >= 0 ? id.substring(slash) : "";
      parts[i] = mapModPeptide(modseq, tokensAt(m, prot, off)) + charge;
    }
    return String.join(";", parts);
  }

  /**
   * True if {@code seqUpper} reads as the protein X-form at 0-based {@code off}, I and L taken as one
   * residue (FragDIA places a peptide at an I/L-equivalent occurrence when the exact one is absent).
   */
  private static boolean matchesAt(ProteinSeq prot, String seqUpper, int off) {
    if (off < 0 || off + seqUpper.length() > prot.length()) {
      return false;
    }
    for (int i = 0; i < seqUpper.length(); i++) {
      char a = Character.toUpperCase(prot.xform.charAt(off + i));
      char b = seqUpper.charAt(i);
      if (a != b && !((a == 'I' || a == 'L') && (b == 'I' || b == 'L'))) {
        return false;
      }
    }
    return true;
  }

  /**
   * Restores a dotted {@code prefix.core.suffix} string (psm "Extended Peptide" or TMT peptide-file
   * "SequenceWindow"). The core spans protein positions {@code start..end}; the prefix ends just
   * before the core and the suffix begins just after it.
   */
  static String mapExtendedPeptide(String val, ProteinSeq prot, int start, int end) {
    int d1 = val.indexOf('.');
    int d2 = val.lastIndexOf('.');
    if (d1 < 0 || d1 == d2) {
      return val; // not the expected 3-part form; leave untouched
    }
    String pre = val.substring(0, d1);
    String core = val.substring(d1 + 1, d2);
    String suf = val.substring(d2 + 1);
    String pre2 = mapPlainByOffset(pre, prot, (start - 1) - pre.length());
    String core2 = mapPlainByOffset(core, prot, start - 1);
    String suf2 = mapPlainByOffset(suf, prot, end); // end is 1-based last residue; next 0-based index = end
    return pre2 + "." + core2 + "." + suf2;
  }

  /**
   * Restores a TMT contiguous SequenceWindow. The window is a slice of the protein X-form padded at
   * protein termini with {@code _} and a {@code -} terminus marker; strip that padding, locate the
   * core in the protein by search, then map the full window back at the recovered offset.
   */
  static String mapWindowSearch(String window, ProteinSeq prot) {
    int lpad = 0;
    while (lpad < window.length() && (window.charAt(lpad) == '_' || window.charAt(lpad) == '-')) {
      lpad++;
    }
    int rEnd = window.length();
    while (rEnd > lpad && (window.charAt(rEnd - 1) == '_' || window.charAt(rEnd - 1) == '-')) {
      rEnd--;
    }
    String core = window.substring(lpad, rEnd);
    if (core.indexOf('X') < 0) {
      return window;
    }
    int off = findOffset(prot, core.toUpperCase(Locale.ROOT), -1);
    if (off < 0) {
      return window; // not found; leave untouched rather than corrupt
    }
    return mapPlainByOffset(window, prot, off - lpad);
  }

  /**
   * Restores a TMT "Peptide" column value, which may be a {@code ;}-separated list of peptide forms
   * (each possibly carrying lowercase localized-mod residues). Each sub-peptide is located by search
   * and its {@code X} residues restored; case of all other residues is preserved.
   */
  static String mapTmtPeptides(String val, ProteinSeq prot) {
    String[] parts = val.split(";", -1);
    for (int i = 0; i < parts.length; i++) {
      if (parts[i].indexOf('X') >= 0) {
        int off = findOffset(prot, parts[i].toUpperCase(Locale.ROOT), -1);
        if (off >= 0) {
          parts[i] = mapPlainByOffset(parts[i], prot, off);
        }
      }
    }
    return String.join(";", parts);
  }

  /**
   * Finds the 0-based offset of {@code seqUpper} (an X-form sequence) within the protein X-form. Uses
   * {@code hint0} when it matches; otherwise searches. On multiple matches the first is returned
   * (matches are only ambiguous when they restore identical names in practice).
   */
  static int findOffset(ProteinSeq prot, String seqUpper, int hint0) {
    String xform = prot.xform;
    int len = seqUpper.length();
    if (len == 0 || len > xform.length()) {
      return -1;
    }
    if (hint0 >= 0 && hint0 + len <= xform.length() && xform.regionMatches(hint0, seqUpper, 0, len)) {
      return hint0;
    }
    return xform.indexOf(seqUpper);
  }

  // ---------------------------------------------------------------------------------------------
  // Modification-list mappers
  // ---------------------------------------------------------------------------------------------

  /** Removes Assigned/Razor-Modifications entries that sit on an {@code X} residue, preserving order and separator. */
  static String removeXMods(String val) {
    String sep = val.contains(", ") ? ", " : ",";
    String[] parts = val.split(Pattern.quote(sep), -1);
    StringBuilder sb = new StringBuilder(val.length());
    boolean first = true;
    for (String part : parts) {
      if (ASSIGNED_MOD_ON_X.matcher(part.trim()).find()) {
        continue;
      }
      if (!first) {
        sb.append(sep);
      }
      sb.append(part);
      first = false;
    }
    return sb.toString();
  }

  /**
   * Removes Localization entries (semicolon-separated {@code residue:mass@sequence}) that describe an
   * {@code X} modification. Entries for other residues — including any {@code X} characters inside
   * their sequence display — are left exactly as-is.
   */
  static String removeXLocalization(String val) {
    String[] parts = val.split(";", -1);
    StringBuilder sb = new StringBuilder(val.length());
    boolean first = true;
    for (String part : parts) {
      int colon = part.indexOf(':');
      if (colon > 0 && part.substring(0, colon).equals("X")) {
        continue;
      }
      if (!first) {
        sb.append(';');
      }
      sb.append(part);
      first = false;
    }
    return sb.toString();
  }

  // ---------------------------------------------------------------------------------------------
  // Directory walking / entry point
  // ---------------------------------------------------------------------------------------------

  private static boolean has(String[] f, int idx) {
    return idx >= 0 && idx < f.length;
  }

  private static int intAt(String[] f, int idx) {
    if (!has(f, idx)) {
      return -1;
    }
    String s = f[idx].trim();
    if (s.isEmpty()) {
      return -1;
    }
    try {
      return Integer.parseInt(s);
    } catch (NumberFormatException e) {
      return -1;
    }
  }

  /**
   * Edits, in place, every recognized result file found under the given directories.
   *
   * @param fastaA one of the two FASTA files passed by FragPipe (order does not matter)
   * @param fastaB the other FASTA file
   * @param resultDirs directories to scan recursively for result files
   */
  public static void editResults(Path fastaA, Path fastaB, List<Path> resultDirs) throws IOException {
    Map<String, ProteinSeq> fasta = loadFasta(fastaA, fastaB);
    System.out.println("[ExtendedAAResultsEdit] loaded " + fasta.size() + " proteins from FASTA");
    int files = 0;
    int edited = 0;
    for (Path dir : resultDirs) {
      if (!Files.isDirectory(dir)) {
        continue;
      }
      try (Stream<Path> walk = Files.walk(dir)) {
        List<Path> candidates = new ArrayList<>();
        walk.filter(Files::isRegularFile).forEach(candidates::add);
        for (Path file : candidates) {
          Kind kind = classify(file);
          if (kind == null) {
            continue;
          }
          files++;
          try {
            Result r = editFile(file, file, fasta, kind);
            if (r.skipped) {
              System.out.println("[ExtendedAAResultsEdit] skip (already edited): " + file);
            } else {
              edited++;
              System.out.println("[ExtendedAAResultsEdit] edited " + r.rowsChanged + " rows: " + file);
            }
          } catch (IOException e) {
            throw new UncheckedIOException("Failed editing " + file, e);
          }
        }
      }
    }
    System.out.println("[ExtendedAAResultsEdit] done: " + edited + " files edited of " + files
        + " recognized");
  }

  public static void main(String[] args) {
    Locale.setDefault(Locale.US);
    if (args.length < 3) {
      System.err.println(
          "Usage: ExtendedAAResultsEdit <original_fasta> <edited_fasta> <results_dir> [results_dir ...]");
      System.exit(1);
    }
    try {
      Path fastaA = Paths.get(args[0].trim());
      Path fastaB = Paths.get(args[1].trim());
      List<Path> dirs = new ArrayList<>();
      for (int i = 2; i < args.length; i++) {
        dirs.add(Paths.get(args[i].trim()));
      }
      editResults(fastaA, fastaB, dirs);
    } catch (Exception e) {
      e.printStackTrace();
      System.exit(1);
    }
  }
}
