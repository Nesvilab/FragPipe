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

import static org.junit.Assert.assertArrayEquals;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.regex.Pattern;
import org.junit.Before;
import org.junit.Test;
import org.nesvilab.fragpipe.cmd.CmdFragDia;
import org.nesvilab.fragpipe.util.ExtendedAAResultsEdit.Kind;
import org.nesvilab.fragpipe.util.ExtendedAAResultsEdit.ProteinSeq;
import org.nesvilab.fragpipe.util.ExtendedAAResultsEdit.Result;

/**
 * Unit and regression tests for {@link ExtendedAAResultsEdit}.
 *
 * <p>The FASTA fixture is designed to exercise the tricky cases:
 * <ul>
 *   <li>P1/P2 have the SAME X-form ({@code ACXDEFK}) but different extended names ({@code (modA)} vs
 *       {@code (modB)}) — the "collapse" case that forces protein-name+position matching.</li>
 *   <li>P4 mixes several extended residues so prefix/core/suffix and window mapping must pick the
 *       right name per position.</li>
 *   <li>P5 contains a genuine unknown-{@code X} residue (no parenthesized name) that must be left
 *       untouched.</li>
 *   <li>P6 ({@code MSXKRSXK}) holds the X-form peptide {@code SXK} twice: {@code S(modA)K} at 2..4
 *       (after M, not tryptic) and {@code S(modB)K} at 6..8 (after R, tryptic, where FragDIA places
 *       it). A FragDIA site row must place its peptide by the site; a search finds the first.</li>
 * </ul>
 *
 * <p>The regression tests assert the general contract independently of the tool's own code paths:
 * every sequence column round-trips (restored names turned back to {@code X} reproduce the original
 * X-form) and has no leftover {@code X}; modification columns equal the original with only the
 * {@code X} entries removed; every other column is byte-identical.
 */
public class ExtendedAAResultsEditTest {

  private static final String FASTA =
      ">sp|P1|ONE_HUMAN one\n"
          + "AC(modA)DEFK\n"
          + ">sp|P2|TWO_HUMAN two\n"
          + "AC(modB)DEFK\n"
          + ">sp|P3|THREE_HUMAN three\n"
          + "MK(modA)PE(modA)PTIDER\n"
          + ">sp|P4|FOUR_HUMAN four\n"
          + "MAAAK(modA)C(modA)DEFKPRT(modA)WYQ\n"
          + ">sp|P5|FIVE_HUMAN five\n"
          + "MXK(modA)PEK\n"
          + ">sp|P6|SIX_HUMAN six\n"
          + "MS(modA)KRS(modB)K\n";

  private static final String P1_PROT = "sp|P1|ONE_HUMAN";
  private static final String P2_PROT = "sp|P2|TWO_HUMAN";
  private static final String P3_PROT = "sp|P3|THREE_HUMAN";
  private static final String P4_PROT = "sp|P4|FOUR_HUMAN";
  private static final String P6_PROT = "sp|P6|SIX_HUMAN";

  /** Extended-AA name in a "Modified Peptide" (with optional [mass] or (mod) annotation). */
  private static final Pattern MODPEP_X = Pattern.compile("X(\\[[^\\]]*\\]|\\([^)]*\\))?");

  private static final Set<String> PLAIN_COLS = new HashSet<>(Arrays.asList(
      "Peptide", "Peptide Sequence", "Prev AA", "Next AA", "Extended Peptide", "SequenceWindow",
      "Residue"));
  /** Sequences whose sites are lowercase (FragDIA's site file): a lowercase x is restored too. */
  private static final Set<String> MARKED_COLS = new HashSet<>(Arrays.asList(
      "Sequence Window", "Peptides"));
  private static final Set<String> MODPEP_COLS = new HashSet<>(Arrays.asList(
      "Modified Peptide", "Modified Sequence", "Precursors", "Best Precursor"));
  /** Row keys that embed a residue (FragDIA site Index): round-trip only, ids may contain X. */
  private static final Set<String> ID_COLS = new HashSet<>(Arrays.asList("Index"));
  private static final Set<String> MOD_COLS = new HashSet<>(Arrays.asList(
      "Assigned Modifications", "Razor Assigned Modifications"));

  private Map<String, ProteinSeq> fasta;
  private ProteinSeq p1, p2, p3, p4, p5, p6;
  /** Alternation of all distinct restored names, longest first, for round-trip reconstruction. */
  private Pattern knownTokens;

  @Before
  public void setUp() throws IOException {
    Path f = Files.createTempFile("extaa-fasta", ".fas");
    Files.write(f, FASTA.getBytes(StandardCharsets.UTF_8));
    fasta = ExtendedAAResultsEdit.parseFasta(f);
    Files.deleteIfExists(f);
    p1 = fasta.get(P1_PROT);
    p2 = fasta.get(P2_PROT);
    p3 = fasta.get(P3_PROT);
    p4 = fasta.get(P4_PROT);
    p5 = fasta.get("sp|P5|FIVE_HUMAN");
    p6 = fasta.get(P6_PROT);

    Set<String> toks = new HashSet<>();
    for (ProteinSeq ps : fasta.values()) {
      Collections.addAll(toks, ps.extTok);
    }
    List<String> sorted = new ArrayList<>(toks);
    sorted.sort((a, b) -> b.length() - a.length());
    StringBuilder alt = new StringBuilder();
    for (String t : sorted) {
      if (alt.length() > 0) {
        alt.append('|');
      }
      alt.append(Pattern.quote(t));
    }
    knownTokens = Pattern.compile(alt.toString());
  }

  // -------------------------------------------------------------------------------------------
  // FASTA parsing
  // -------------------------------------------------------------------------------------------

  @Test
  public void buildProteinSeqParsesXformAndTokens() {
    assertEquals("ACXDEFK", p1.xform);
    assertArrayEquals(new int[]{2}, p1.extPos);
    assertArrayEquals(new String[]{"(modA)"}, p1.extTok);
    assertEquals("(modA)", p1.tokenAt(2));
    assertNull(p1.tokenAt(0));

    assertEquals("MAAAKXCXDEFKPRTXWYQ", p4.xform);
    assertArrayEquals(new int[]{5, 7, 15}, p4.extPos);
    assertEquals("(modA)", p4.tokenAt(5));
    assertEquals("(modA)", p4.tokenAt(15));
    assertNull(p4.tokenAt(6));

    // genuine unknown-X at index 1 has no token; the extended residue is at index 3
    assertEquals("MXKXPEK", p5.xform);
    assertNull(p5.tokenAt(1));
    assertEquals("(modA)", p5.tokenAt(3));
  }

  @Test
  public void loadFastaIsOrderIndependentAndDetectsParenthesized() throws IOException {
    Path paren = Files.createTempFile("orig", ".fas");
    Path tox = Files.createTempFile("edited_toX", ".fas");
    Files.write(paren, FASTA.getBytes(StandardCharsets.UTF_8));
    Files.write(tox, toX(FASTA).getBytes(StandardCharsets.UTF_8)); // X-version, no parentheses

    assertTrue(ExtendedAAResultsEdit.loadFasta(paren, tox).containsKey(P1_PROT));
    assertTrue(ExtendedAAResultsEdit.loadFasta(tox, paren).containsKey(P1_PROT));
    assertFalse(ExtendedAAResultsEdit.containsExtendedAA(tox));
    assertTrue(ExtendedAAResultsEdit.containsExtendedAA(paren));

    Files.deleteIfExists(paren);
    Files.deleteIfExists(tox);
  }

  // -------------------------------------------------------------------------------------------
  // Sequence mappers
  // -------------------------------------------------------------------------------------------

  @Test
  public void mapPlainByOffsetRestoresByPosition() {
    // collapse case: same X-form maps to different names by protein
    assertEquals("AC(modA)DEFK", ExtendedAAResultsEdit.mapPlainByOffset("ACXDEFK", p1, 0));
    assertEquals("AC(modB)DEFK", ExtendedAAResultsEdit.mapPlainByOffset("ACXDEFK", p2, 0));
    // internal peptide of P4 starting at residue index 6 (1-based Start=7)
    assertEquals("C(modA)DEFK", ExtendedAAResultsEdit.mapPlainByOffset("CXDEFK", p4, 6));
    // multiple different-position names in one protein
    assertEquals("(modA)PE(modA)PTIDER",
        ExtendedAAResultsEdit.mapPlainByOffset("XPEXPTIDER", p3, 2));
  }

  @Test
  public void mapPlainByOffsetLeavesGenuineUnknownXAlone() {
    // P5 xform MXKXPEK: index1 is genuine X (no name), index3 is (modA)
    assertEquals("MXK(modA)PEK", ExtendedAAResultsEdit.mapPlainByOffset("MXKXPEK", p5, 0));
  }

  @Test
  public void tokensForReturnsNamesInOrder() {
    assertEquals(Arrays.asList("(modA)", "(modA)"),
        ExtendedAAResultsEdit.tokensFor("XPEXPTIDER", p3, 2));
    assertEquals(Collections.singletonList("(modA)"),
        ExtendedAAResultsEdit.tokensFor("CXDEFK", p4, 6));
  }

  @Test
  public void mapModPeptideReplacesXAndDropsMass() {
    List<String> one = Collections.singletonList("(modA)");
    assertEquals("n[229]C[57](modA)DEFK",
        ExtendedAAResultsEdit.mapModPeptide("n[229]C[57]X[71]DEFK", one));
    assertEquals("C[57.0215](modA)DEFK",
        ExtendedAAResultsEdit.mapModPeptide("C[57.0215]X[71.0371]DEFK", one));
    // parenthesized (UniMod-style) mod on the X residue is also consumed
    assertEquals("(modA)DEFK",
        ExtendedAAResultsEdit.mapModPeptide("X(UniMod:9999)DEFK", one));
    // multiple X's in order
    assertEquals("(modA)PE(modA)PTIDER",
        ExtendedAAResultsEdit.mapModPeptide("X[71]PEX[71]PTIDER", Arrays.asList("(modA)", "(modA)")));
  }

  @Test
  public void mapExtendedPeptideRestoresAllThreeSegments() {
    // P4, peptide CXDEFK at Start=7 End=12: prefix MAAAKX, core CXDEFK, suffix PRTXWYQ
    assertEquals("MAAAK(modA).C(modA)DEFK.PRT(modA)WYQ",
        ExtendedAAResultsEdit.mapExtendedPeptide("MAAAKX.CXDEFK.PRTXWYQ", p4, 7, 12));
  }

  @Test
  public void mapWindowSearchHandlesUnderscoreAndDashPadding() {
    assertEquals("__MAAAK(modA)C(modA)D",
        ExtendedAAResultsEdit.mapWindowSearch("__MAAAKXCXD", p4));
    // right dash terminus marker + underscore padding (C-terminal window)
    assertEquals("T(modA)WYQ-___",
        ExtendedAAResultsEdit.mapWindowSearch("TXWYQ-___", p4));
  }

  @Test
  public void mapTmtPeptidesHandlesMultiAndLowercase() {
    // ';'-separated list, and a lowercase localized-mod residue that must keep its case
    assertEquals("C(modA)DEFK;c(modA)DEFKPR",
        ExtendedAAResultsEdit.mapTmtPeptides("CXDEFK;cXDEFKPR", p4));
  }

  @Test
  public void findOffsetLocatesAndRespectsHint() {
    assertEquals(6, ExtendedAAResultsEdit.findOffset(p4, "CXDEFK", -1));
    assertEquals(6, ExtendedAAResultsEdit.findOffset(p4, "CXDEFK", 6));
    assertEquals(0, ExtendedAAResultsEdit.findOffset(p4, "MAAAKXCX", -1));
    assertEquals(-1, ExtendedAAResultsEdit.findOffset(p4, "NOTHERE", -1));
  }

  @Test
  public void mapModPeptideReadsEveryLibraryNotation() {
    List<String> one = Collections.singletonList("(modA)");
    // an X inside an annotation is not a residue: only the residue X takes the name
    assertEquals("_C[HexNAc(1)Xyl(1)](modA)DEFK_",
        ExtendedAAResultsEdit.mapModPeptide("_C[HexNAc(1)Xyl(1)]XDEFK_", one));
    // brace and nested annotations on the X are consumed whole
    assertEquals("(modA)DEFK", ExtendedAAResultsEdit.mapModPeptide("X{Foo}DEFK", one));
    assertEquals("(modA)DEFK", ExtendedAAResultsEdit.mapModPeptide("X[Foo (bar)]DEFK", one));
    // UniMod N-terminus behind a '.' separator, as in an older library
    assertEquals(".(UniMod:1)AC(modA)DEFK",
        ExtendedAAResultsEdit.mapModPeptide(".(UniMod:1)ACX[+71.0371]DEFK", one));
    // both termini behind 'n' and 'c', by UniMod id or by a signed mass, as FragSpecLib and FragCast
    // write them, the C terminus after a residue mod, or right after the X
    assertEquals("n(UniMod:1)AC(modA)DEFKc(UniMod:2)",
        ExtendedAAResultsEdit.mapModPeptide("n(UniMod:1)ACX[+71.0371]DEFKc(UniMod:2)", one));
    assertEquals("n[+123.4567]AC(modA)DEFK(UniMod:121)c[-12.3456]",
        ExtendedAAResultsEdit.mapModPeptide("n[+123.4567]ACX[+71.0371]DEFK(UniMod:121)c[-12.3456]", one));
    assertEquals("n(UniMod:1)M(UniMod:35)ACDEF(modA)c(UniMod:2)",
        ExtendedAAResultsEdit.mapModPeptide("n(UniMod:1)M(UniMod:35)ACDEFX[+71.0371]c(UniMod:2)", one));
    assertEquals("ACDEF(modA)c(UniMod:2)[+12.3456]",
        ExtendedAAResultsEdit.mapModPeptide("ACDEFX[+71.0371]c(UniMod:2)[+12.3456]", one));
    // both termini behind '_', an unsigned mass as FragSpecLib 0.6.0 wrote it, and an N terminus
    // with no marker, as FragCast 0.6.0 wrote it
    assertEquals("_(UniMod:1)AC(modA)DEFK_(UniMod:2)",
        ExtendedAAResultsEdit.mapModPeptide("_(UniMod:1)ACX[+71.0371]DEFK_(UniMod:2)", one));
    assertEquals("_[123.4567]AC(modA)DEFK_[-12.34]",
        ExtendedAAResultsEdit.mapModPeptide("_[123.4567]ACX[71.0371]DEFK_[-12.34]", one));
    assertEquals("(UniMod:1)AC(modA)DEFK",
        ExtendedAAResultsEdit.mapModPeptide("(UniMod:1)ACX[+71.0371]DEFK", one));
    // no name at that position ("X" token): the residue and its annotation stay as written
    assertEquals("MX[71]K",
        ExtendedAAResultsEdit.mapModPeptide("MX[71]K", Collections.singletonList("X")));
  }

  @Test
  public void scanModSeqCountsResiduesOnly() {
    ExtendedAAResultsEdit.ModSeq m = ExtendedAAResultsEdit.scanModSeq("n[43]AC[57]X[71]DEc[16]");
    assertEquals("ACXDE", m.stripped);
    assertEquals(1, m.xs.size());
    assertArrayEquals(new int[]{2, 11, 16}, m.xs.get(0));
    assertEquals("PEPTIDE",
        ExtendedAAResultsEdit.scanModSeq("_[Acetyl (Protein N-term)]PEPTIDE_").stripped);
    assertEquals("PEPTIDEK",
        ExtendedAAResultsEdit.scanModSeq("n(UniMod:1)PEPTIDEKc(UniMod:2)").stripped);
    assertEquals("PEPTIDEK",
        ExtendedAAResultsEdit.scanModSeq("n[+42.0106]PEPTIDEK[+114.0429]c[-0.9840]").stripped);
    // one 'c' before a run of C-terminal annotations; a 'c' with a residue after its annotation,
    // or one opening the sequence, is a residue
    assertEquals("PEPTIDEK",
        ExtendedAAResultsEdit.scanModSeq("PEPTIDEKc(UniMod:2)[+12.3456]").stripped);
    assertEquals("PEPTIDEKCK",
        ExtendedAAResultsEdit.scanModSeq("PEPTIDEKc(UniMod:2)[+12.3456]K").stripped);
    assertEquals("C", ExtendedAAResultsEdit.scanModSeq("c(UniMod:2)").stripped);
    assertEquals("PEPTIDEK",
        ExtendedAAResultsEdit.scanModSeq("_(UniMod:1)PEPTIDEK_(UniMod:2)").stripped);
    assertEquals("PEPTIDEK",
        ExtendedAAResultsEdit.scanModSeq(".(UniMod:1)PEPTIDEK.[-0.984]").stripped);
    // separators and terminal annotations do not shift the residue index
    assertEquals(Arrays.asList("(modA)", "(modA)"),
        ExtendedAAResultsEdit.tokensFromModpep(".(UniMod:1)X[71]PEX[71]PTIDER", p3, 2));
    assertEquals(Arrays.asList("(modA)", "(modA)"),
        ExtendedAAResultsEdit.tokensFromModpep("n(UniMod:1)X[+71.0371]PEX[+71.0371]PTIDERc[-0.9840]", p3, 2));
    assertEquals(Arrays.asList("(modA)", "(modA)"),
        ExtendedAAResultsEdit.tokensFromModpep("_(UniMod:1)X[+71.0371]PEX[+71.0371]PTIDER_[-0.9840]", p3, 2));
  }

  @Test
  public void mapSiteWindowRestoresAtTheSiteOffset() {
    // P4 site X8 (1-based): window 1..15, lowercase centre x restored to the name in FASTA case
    assertEquals("MAAAK(modA)C(modA)DEFKPRT",
        ExtendedAAResultsEdit.mapSiteWindow("MAAAKXCxDEFKPRT", p4, 8));
    // C-terminal padding; centre t is an ordinary residue and keeps its case
    assertEquals("(modA)DEFKPRt(modA)WYQ___",
        ExtendedAAResultsEdit.mapSiteWindow("XDEFKPRtXWYQ___", p4, 15));
    // N-terminal padding; a genuine unknown x/X (no name) is left as written
    assertEquals("______MxK(modA)PEK__",
        ExtendedAAResultsEdit.mapSiteWindow("______MxKXPEK__", p5, 2));
    // a window that does not read as the protein at that position is left untouched
    assertEquals("MAAAKXCxDEFKPRT",
        ExtendedAAResultsEdit.mapSiteWindow("MAAAKXCxDEFKPRT", p4, 9));
  }

  @Test
  public void mapSitePeptidesPlacesByTheSiteNotBySearch() {
    // SXK occurs twice in P6: S(modA)K at 2..4 and S(modB)K at 6..8
    Map<String, Integer> offsets = new HashMap<>();
    assertEquals("s(modB)K", ExtendedAAResultsEdit.mapSitePeptides("sXK", p6, 6, offsets));
    assertEquals(Integer.valueOf(5), offsets.get("SXK"));
    offsets.clear();
    assertEquals("s(modA)K", ExtendedAAResultsEdit.mapSitePeptides("sXK", p6, 2, offsets));
    // several sites, one per X: the one at the row's position places the peptide
    assertEquals("MAAAK(modA)C(modA)DEFK;C(modA)DEFK",
        ExtendedAAResultsEdit.mapSitePeptides("MAAAKxCxDEFK;CxDEFK", p4, 8, new HashMap<>()));
  }

  @Test
  public void mapPrecursorIdsUsesThePeptideOffsetAndKeepsCharge() {
    Map<String, Integer> offsets = new HashMap<>();
    offsets.put("SXK", 5);
    assertEquals("S[+79.9663](modB)K/2;S(UniMod:21)(modB)K/3",
        ExtendedAAResultsEdit.mapPrecursorIds("S[+79.9663]X[+71.0371]K/2;S(UniMod:21)XK/3", p6,
            offsets));
    // a run of C-terminal annotations behind one 'c': the stripped sequence is still SXK
    assertEquals("S[+79.9663](modB)Kc(UniMod:2)[+12.3456]/2",
        ExtendedAAResultsEdit.mapPrecursorIds("S[+79.9663]X[+71.0371]Kc(UniMod:2)[+12.3456]/2", p6,
            offsets));
    // no recorded offset: placed by search (first occurrence)
    assertEquals("S[+79.9663](modA)K/2",
        ExtendedAAResultsEdit.mapPrecursorIds("S[+79.9663]X[+71.0371]K/2", p6, new HashMap<>()));
    // no X residue: untouched
    assertEquals("DLS(UniMod:21)ALR/2",
        ExtendedAAResultsEdit.mapPrecursorIds("DLS(UniMod:21)ALR/2", p6, offsets));
  }

  @Test
  public void mapSpanWindowRestoresAtTheFirstSiteOffset() {
    // P4 sites T15 and Y18: 7 residues before 15, the span 15..18, 7 after 18, past the C-terminus
    assertEquals("(modA)DEFKPRt(modA)WyQ______",
        ExtendedAAResultsEdit.mapSpanWindow("XDEFKPRtXWyQ______", p4, 15, 18));
    // P4 sites X6 and X8, both lowercase x restored, past the N-terminus
    assertEquals("__MAAAK(modA)C(modA)DEFKPRT",
        ExtendedAAResultsEdit.mapSpanWindow("__MAAAKxCxDEFKPRT", p4, 6, 8));
    // the span of one site is the site window
    assertEquals(ExtendedAAResultsEdit.mapSiteWindow("XDEFKPRtXWYQ___", p4, 15),
        ExtendedAAResultsEdit.mapSpanWindow("XDEFKPRtXWYQ___", p4, 15, 15));
    // flanks of unequal length, or a window that does not read as the protein there: untouched
    assertEquals("XDEFKPRtXWyQ_____",
        ExtendedAAResultsEdit.mapSpanWindow("XDEFKPRtXWyQ_____", p4, 15, 18));
    assertEquals("XDEFKPRtXWyQ______",
        ExtendedAAResultsEdit.mapSpanWindow("XDEFKPRtXWyQ______", p4, 14, 17));
  }

  @Test
  public void mapMultiSitePeptidesPlacesByTheFirstSiteOrTheIndexSpan() {
    // SXK occurs twice in P6: S(modA)K at 2..4 and S(modB)K at 6..8
    Map<String, Integer> offsets = new HashMap<>();
    assertEquals("s(modB)K", ExtendedAAResultsEdit.mapMultiSitePeptides("sXK", p6,
        new int[]{6}, new int[]{6, 6}, offsets));
    assertEquals(Integer.valueOf(5), offsets.get("SXK"));
    // a row that localizes none: placed as covering the Index's start..end
    offsets.clear();
    assertEquals("S(modB)K", ExtendedAAResultsEdit.mapMultiSitePeptides("SXK", p6,
        new int[0], new int[]{6, 6}, offsets));
    assertEquals(Integer.valueOf(5), offsets.get("SXK"));
    assertEquals("S(modA)K", ExtendedAAResultsEdit.mapMultiSitePeptides("SXK", p6,
        new int[0], new int[]{2, 2}, new HashMap<>()));
    // no Index span: by search, the first occurrence
    assertEquals("S(modA)K", ExtendedAAResultsEdit.mapMultiSitePeptides("SXK", p6,
        new int[0], null, new HashMap<>()));
    // two sites, the first at the row's first position, in each of several peptides
    offsets.clear();
    assertEquals("MAAAK(modA)C(modA)DEFK;AAAK(modA)C(modA)DEFK",
        ExtendedAAResultsEdit.mapMultiSitePeptides("MAAAKxCxDEFK;AAAKxCxDEFK", p4,
            new int[]{6, 8}, new int[]{6, 8}, offsets));
    assertEquals(Integer.valueOf(0), offsets.get("MAAAKXCXDEFK"));
    assertEquals(Integer.valueOf(1), offsets.get("AAAKXCXDEFK"));
  }

  @Test
  public void multiSiteSpanReadsTheIndexFromItsEnd() {
    assertArrayEquals(new int[]{15, 18},
        ExtendedAAResultsEdit.multiSiteSpan("P4_15_18_2_2_T15Y18", 2));
    assertArrayEquals(new int[]{15, 18},
        ExtendedAAResultsEdit.multiSiteSpan("P4_15_18_2_1_T15", 1));
    assertArrayEquals(new int[]{6, 6}, ExtendedAAResultsEdit.multiSiteSpan("P6_6_6_1_0", 0));
    // a Protein ID with underscores and digits of its own
    assertArrayEquals(new int[]{3, 8},
        ExtendedAAResultsEdit.multiSiteSpan("CON_P1_2_3_8_2_1_S3", 1));
    assertArrayEquals(new int[]{3, 8}, ExtendedAAResultsEdit.multiSiteSpan("CON_P1_2_3_8_2_0", 0));
    // the localized count must be the number of Positions
    assertNull(ExtendedAAResultsEdit.multiSiteSpan("P4_15_18_2_1_T15", 2));
    assertNull(ExtendedAAResultsEdit.multiSiteSpan("P4_T15", 1));
    assertNull(ExtendedAAResultsEdit.multiSiteSpan("P4_15_18_2_x", 0));
  }

  @Test
  public void positionListReadsSemicolonJoinedPositions() {
    assertArrayEquals(new int[0], ExtendedAAResultsEdit.positionList(""));
    assertArrayEquals(new int[]{15}, ExtendedAAResultsEdit.positionList("15"));
    assertArrayEquals(new int[]{15, 18}, ExtendedAAResultsEdit.positionList("15;18"));
    assertNull(ExtendedAAResultsEdit.positionList("15;"));
    assertNull(ExtendedAAResultsEdit.positionList("0"));
    assertNull(ExtendedAAResultsEdit.positionList("S15"));
  }

  // -------------------------------------------------------------------------------------------
  // Modification-list mappers
  // -------------------------------------------------------------------------------------------

  @Test
  public void removeXModsKeepsOthersAndSeparator() {
    assertEquals("N-term(229.1629),1C(57.0215)",
        ExtendedAAResultsEdit.removeXMods("N-term(229.1629),1C(57.0215),2X(71.0371)"));
    assertEquals("21M(15.9949)",
        ExtendedAAResultsEdit.removeXMods("21M(15.9949), 6X(71.0371)"));
    assertEquals("10C(57.0215),13C(57.0215)",
        ExtendedAAResultsEdit.removeXMods("10C(57.0215),11X(71.0371),13C(57.0215),9X(71.0371)"));
    assertEquals("", ExtendedAAResultsEdit.removeXMods("5X(71.0371)"));
  }

  @Test
  public void removeXLocalizationDropsXEntryOnly() {
    assertEquals("C:57.0215@C(1)C(1)PXEXGVLLXYNK;",
        ExtendedAAResultsEdit.removeXLocalization(
            "C:57.0215@C(1)C(1)PXEXGVLLXYNK;X:71.0371@CCPX(1)EX(1)GVLLX(1)YNK;"));
  }

  // -------------------------------------------------------------------------------------------
  // File classification
  // -------------------------------------------------------------------------------------------

  @Test
  public void classifyRecognizesKnownFilesAndSkipsOthers() {
    assertEquals(Kind.STD, ExtendedAAResultsEdit.classify(Path.of("run", "psm.tsv")));
    assertEquals(Kind.STD, ExtendedAAResultsEdit.classify(Path.of("run", "exp1", "peptide.tsv")));
    assertEquals(Kind.STD, ExtendedAAResultsEdit.classify(Path.of("run", "combined_ion.tsv")));
    assertEquals(Kind.STD, ExtendedAAResultsEdit.classify(Path.of("run", "combined_protein.tsv")));
    assertEquals(Kind.TMT_SITE,
        ExtendedAAResultsEdit.classify(Path.of("tmt-report", "abundance_single-site_MD.tsv")));
    assertEquals(Kind.TMT_SITE,
        ExtendedAAResultsEdit.classify(Path.of("tmt-report", "ratio_multi-site_MD.tsv")));
    assertEquals(Kind.TMT_PEP,
        ExtendedAAResultsEdit.classify(Path.of("tmt-report", "abundance_peptide_MD.tsv")));
    assertEquals(Kind.STD, ExtendedAAResultsEdit.classify(
        Path.of("dia-quant-output", "abundance_modified-peptide_MS1quant_None.tsv")));
    assertEquals(Kind.STD, ExtendedAAResultsEdit.classify(
        Path.of("dia-quant-output", "abundance_peptide_MS2quant_None.tsv")));

    // must NOT touch
    assertNull(ExtendedAAResultsEdit.classify(Path.of("run", "sdrf.tsv")));
    assertNull(ExtendedAAResultsEdit.classify(Path.of("tmt-report", "abundance_gene_MD.tsv")));
    assertNull(ExtendedAAResultsEdit.classify(Path.of("tmt-report", "abundance_protein_MD.tsv")));
    assertNull(ExtendedAAResultsEdit.classify(
        Path.of("dia-quant-output", "abundance_protein_MS1quant_None.tsv")));
    // a site file counts only directly in dia-quant-output, not in a folder below it
    assertNull(ExtendedAAResultsEdit.classify(
        Path.of("dia-quant-output", "old", "combined_site.tsv")));
    assertNull(ExtendedAAResultsEdit.classify(
        Path.of("dia-quant-output", "old", "combined_multi_site.tsv")));
    assertNull(ExtendedAAResultsEdit.classify(Path.of("dia-quant-output", "report.tsv")));
  }

  @Test
  public void classifyRecognizesFragDiaOutputs() {
    // FragDIA's files carry no MS level, whatever its intensity mode
    assertEquals(Kind.STD, ExtendedAAResultsEdit.classify(
        Path.of("grp", "dia-quant-output", "combined_precursor.tsv")));
    assertEquals(Kind.STD, ExtendedAAResultsEdit.classify(
        Path.of("grp", "dia-quant-output", "combined_peptide.tsv")));
    assertEquals(Kind.DIA_SITE, ExtendedAAResultsEdit.classify(
        Path.of("grp", "dia-quant-output", "combined_site.tsv")));
    assertEquals(Kind.DIA_MULTI_SITE, ExtendedAAResultsEdit.classify(
        Path.of("grp", "dia-quant-output", "combined_multi_site.tsv")));
    // one site file and one multi-site file for all mod tags, matched by their exact names
    assertNull(ExtendedAAResultsEdit.classify(
        Path.of("grp", "dia-quant-output", "combined_site_STY_79.96633.tsv")));
    assertNull(ExtendedAAResultsEdit.classify(
        Path.of("grp", "dia-quant-output", "combined_multi_site_STY_79.96633.tsv")));
    assertNull(ExtendedAAResultsEdit.classify(
        Path.of("grp", "dia-quant-output", "combined_multi_site.tsv.tmp")));
    assertNull(ExtendedAAResultsEdit.classify(
        Path.of("grp", "dia-quant-output", "combined_glycosite.tsv")));
    // no sequences in FragDIA's gene table
    assertNull(ExtendedAAResultsEdit.classify(
        Path.of("grp", "dia-quant-output", "combined_gene.tsv")));
    // FragDIA names count only in FragDIA's folder: IonQuant writes a combined_site.tsv too
    assertNull(ExtendedAAResultsEdit.classify(Path.of("run", "combined_precursor.tsv")));
    assertNull(ExtendedAAResultsEdit.classify(Path.of("run", "combined_site.tsv")));
    assertNull(ExtendedAAResultsEdit.classify(Path.of("run", "combined_multi_site.tsv")));
    assertNull(ExtendedAAResultsEdit.classify(Path.of("dia-quant-output", "precursor.parquet")));
    // FragDIA's site localization decisions keep the library's X residues, which a re-report
    // matches against precursor.parquet's
    assertNull(ExtendedAAResultsEdit.classify(
        Path.of("grp", "dia-quant-output", CmdFragDia.SITE_LOCALIZATION_TSV)));
    // IonQuant's exact names still match anywhere
    assertEquals(Kind.STD, ExtendedAAResultsEdit.classify(Path.of("run", "combined_peptide.tsv")));
    assertEquals(Kind.STD,
        ExtendedAAResultsEdit.classify(Path.of("run", "combined_modified_peptide.tsv")));
  }

  // -------------------------------------------------------------------------------------------
  // Regression: whole-file editing
  // -------------------------------------------------------------------------------------------

  @Test
  public void psmRegression() throws IOException {
    String[] header = {"Spectrum", "Peptide", "Modified Peptide", "Extended Peptide", "Prev AA",
        "Next AA", "Protein Start", "Protein End", "Assigned Modifications", "Protein", "Intensity"};
    String[] r1 = {"scan1", "CXDEFK", "n[229]C[57]X[71]DEFK", "MAAAKX.CXDEFK.PRTXWYQ", "X", "P",
        "7", "12", "N-term(229.1629),1C(57.0215),2X(71.0371)", P4_PROT, "123.4"};
    // collapse: identical X-form ACXDEFK, different proteins -> different restored names
    String[] r2 = {"scan2", "ACXDEFK", "ACX[71]DEFK", "-.ACXDEFK.-", "-", "-", "1", "7",
        "3X(71.0371)", P1_PROT, "5"};
    String[] r3 = {"scan3", "ACXDEFK", "ACX[71]DEFK", "-.ACXDEFK.-", "-", "-", "1", "7",
        "3X(71.0371)", P2_PROT, "9"};
    Path file = writeTsv("psm.tsv", header, r1, r2, r3);

    String orig = read(file);
    Result res = ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.STD);
    assertFalse(res.skipped);
    validateColumnwise(orig, read(file));

    List<String[]> rows = rows(file);
    assertEquals("C(modA)DEFK", rows.get(1)[1]);
    assertEquals("n[229]C[57](modA)DEFK", rows.get(1)[2]);
    assertEquals("MAAAK(modA).C(modA)DEFK.PRT(modA)WYQ", rows.get(1)[3]);
    assertEquals("(modA)", rows.get(1)[4]);        // Prev AA restored
    assertEquals("P", rows.get(1)[5]);             // Next AA unchanged (normal residue)
    assertEquals("N-term(229.1629),1C(57.0215)", rows.get(1)[8]);
    assertEquals("AC(modA)DEFK", rows.get(2)[1]);  // collapse -> modA for P1
    assertEquals("AC(modB)DEFK", rows.get(3)[1]);  // collapse -> modB for P2
  }

  /**
   * Philosopher's reports have an Is Decoy column too, but a decoy sits in its rev_ protein, so its
   * row is edited like a target's; only FragDIA's tables leave decoy rows as written.
   */
  @Test
  public void philosopherDecoyRowsAreStillEdited() throws IOException {
    String[] header = {"Spectrum", "Peptide", "Modified Peptide", "Protein Start", "Protein End",
        "Assigned Modifications", "Is Decoy", "Protein"};
    String[] r1 = {"scan1", "CXDEFK", "C[57]X[71]DEFK", "7", "12", "1C(57.0215),2X(71.0371)",
        "true", P4_PROT};
    Path file = writeTsv("psm.tsv", header, r1);

    ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.STD);

    assertEquals("C(modA)DEFK", rows(file).get(1)[1]);
    assertEquals("1C(57.0215)", rows(file).get(1)[5]);
  }

  @Test
  public void ionRegressionWithLocalization() throws IOException {
    String[] header = {"Peptide Sequence", "Modified Sequence", "Prev AA", "Next AA", "Start",
        "End", "Assigned Modifications", "Protein", "Localization"};
    String[] r1 = {"CXDEFK", "C[57.0215]X[71.0371]DEFK", "X", "P", "7", "12",
        "1C(57.0215),2X(71.0371)", P4_PROT, "C:57.0215@C(1)XDEFK;X:71.0371@CX(1)DEFK;"};
    Path file = writeTsv("ion.tsv", header, r1);

    String orig = read(file);
    ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.STD);
    validateColumnwise(orig, read(file));

    List<String[]> rows = rows(file);
    assertEquals("C(modA)DEFK", rows.get(1)[0]);
    assertEquals("C[57.0215](modA)DEFK", rows.get(1)[1]);
    assertEquals("(modA)", rows.get(1)[2]);
    assertEquals("1C(57.0215)", rows.get(1)[6]);
    // X localization entry removed; C entry kept verbatim (still shows X in its sequence)
    assertEquals("C:57.0215@C(1)XDEFK;", rows.get(1)[8]);
  }

  @Test
  public void peptideRegressionNoModifiedColumn() throws IOException {
    String[] header = {"Peptide", "Prev AA", "Next AA", "Start", "End", "Assigned Modifications",
        "Protein"};
    String[] r1 = {"CXDEFK", "X", "P", "7", "12", "1C(57.0215),2X(71.0371)", P4_PROT};
    Path file = writeTsv("peptide.tsv", header, r1);

    String orig = read(file);
    ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.STD);
    validateColumnwise(orig, read(file));

    List<String[]> rows = rows(file);
    assertEquals("C(modA)DEFK", rows.get(1)[0]);
    assertEquals("(modA)", rows.get(1)[1]);
    assertEquals("1C(57.0215)", rows.get(1)[5]);
  }

  @Test
  public void proteinRegressionRazorModsOnlyAndIdempotent() throws IOException {
    String[] header = {"Protein", "Protein ID", "Razor Assigned Modifications",
        "Indistinguishable Proteins"};
    String[] r1 = {P4_PROT, "P4", "6X(71.0371),1M(15.9949),8X(71.0371)", ""};
    Path file = writeTsv("protein.tsv", header, r1);

    String orig = read(file);
    ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.STD);
    validateColumnwise(orig, read(file));
    assertEquals("1M(15.9949)", rows(file).get(1)[2]);

    // protein.tsv has no plain-peptide guard column; mod removal is naturally idempotent
    Result again = ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.STD);
    assertEquals(0, again.rowsChanged);
    assertEquals("1M(15.9949)", rows(file).get(1)[2]);
  }

  @Test
  public void tmtSiteRegression() throws IOException {
    String[] header = {"Index", "Peptide", "SequenceWindow", "Start", "End", "Protein",
        "ReferenceIntensity"};
    // Start/End are the site (unreliable as peptide coords) -> mapping is by search
    String[] r1 = {"P4_S8", "CXDEFK;cXDEFKPR", "__MAAAKXCXD", "8", "8", P4_PROT, "1.0"};
    String[] r2 = {"P4_S16", "PRTXWYQ", "TXWYQ-___", "16", "16", P4_PROT, "2.0"};
    Path file = writeTsv("abundance_single-site_MD.tsv", header, r1, r2);

    String orig = read(file);
    ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.TMT_SITE);
    validateColumnwise(orig, read(file));

    List<String[]> rows = rows(file);
    assertEquals("C(modA)DEFK;c(modA)DEFKPR", rows.get(1)[1]);
    assertEquals("__MAAAK(modA)C(modA)D", rows.get(1)[2]);
    assertEquals("T(modA)WYQ-___", rows.get(2)[2]);
  }

  @Test
  public void tmtPeptideRegression() throws IOException {
    String[] header = {"Index", "Peptide", "SequenceWindow", "Start", "End", "Protein",
        "ReferenceIntensity"};
    // dotted SequenceWindow whose core spans Start..End (7..12)
    String[] r1 = {"P4_7_12", "CXDEFK", "MAAAKX.CXDEFK.PRTXWY", "7", "12", P4_PROT, "1.0"};
    Path file = writeTsv("abundance_peptide_MD.tsv", header, r1);

    String orig = read(file);
    ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.TMT_PEP);
    validateColumnwise(orig, read(file));

    List<String[]> rows = rows(file);
    assertEquals("C(modA)DEFK", rows.get(1)[1]);
    assertEquals("MAAAK(modA).C(modA)DEFK.PRT(modA)WY", rows.get(1)[2]);
  }

  @Test
  public void diaModifiedPeptideLeavesUnimodRowsUntouchedButRestoresFlankingX() throws IOException {
    String[] header = {"Modified Peptide", "Peptide Sequence", "Assigned Modifications", "Prev AA",
        "Next AA", "Start", "End", "Protein"};
    // No extended-AA X in the peptide; a UniMod-style mod must be preserved. The extended residue is
    // the flanking Next AA (P4 index 5 = (modA)) right after MAAAK (protein 1..5).
    String[] r1 = {"MAAAK(UniMod:1)", "MAAAK", "5K(42.0106)", "-", "X", "1", "5", P4_PROT};
    Path file = writeTsv("abundance_modified-peptide_MS1quant_None.tsv", header, r1);

    String orig = read(file);
    ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.STD);
    validateColumnwise(orig, read(file));

    List<String[]> rows = rows(file);
    assertEquals("MAAAK(UniMod:1)", rows.get(1)[0]); // untouched
    assertEquals("MAAAK", rows.get(1)[1]);           // untouched
    assertEquals("5K(42.0106)", rows.get(1)[2]);     // untouched
    assertEquals("(modA)", rows.get(1)[4]);          // flanking Next AA restored
  }

  /** FragDIA 0.1.8 combined_precursor header (combined.rs), one run "A", decoys reported. */
  private static final String[] FRAGDIA_PRECURSOR_HEADER = {"Peptide Sequence",
      "Modified Sequence", "Prev AA", "Next AA", "Start", "End", "Peptide Length", "M/Z", "Charge",
      "Assigned Modifications", "Protein", "Protein ID", "Entry Name", "Gene",
      "Protein Description", "Mapped Genes", "Mapped Proteins", "Is Decoy",
      "Global Precursor Q Value", "A Apex Retention Time", "A Retention Time Start",
      "A Retention Time End", "A Intensity"};

  /**
   * FragDIA's combined_site.tsv header (site.rs), one run "A": one file for all mod tags, the
   * second column, Modification, naming the row's tag as given.
   */
  private static final String[] FRAGDIA_SITE_HEADER = {"Index", "Modification", "Protein",
      "Protein ID", "Entry Name", "Gene", "Protein Description", "Mapped Genes",
      "Mapped Proteins", "Residue", "Position", "Sequence Window", "Peptides", "Multiplicity",
      "Best Localization", "Best Scan", "Precursors", "Global Protein Q Value",
      "Combined Precursors", "MaxLFQ Components", "Best Precursor", "A Intensity",
      "A MaxLFQ Intensity", "A Precursors"};
  private static final String STY_TAG = "STY:79.96633";
  /** A tag on the extended residues themselves, kept as given while its sites are restored. */
  private static final String X_TAG = "X:71.0371";

  /** A FragDIA combined_precursor target row of P4's CXDEFK (Start 7, End 12). */
  private static String[] fragDiaP4Precursor() {
    return new String[]{"CXDEFK", "C[+57.0215]X[+71.0371]DEFK", "X", "P", "7", "12", "6",
        "400.18301", "2", "1C(57.0215),2X(71.0371)", P4_PROT, "P4", "FOUR_HUMAN", "FOUR", "four",
        "", "", "false", "0.0010", "1200.5000", "1190.0000", "1210.0000", "1000.0"};
  }

  /** A FragDIA STY site row: P6 S6, its peptide SXK placed at the second (tryptic) occurrence. */
  private static String[] fragDiaP6Site() {
    return new String[]{"P6_S6", STY_TAG, P6_PROT, "P6", "SIX_HUMAN", "SIX", "six", "", "", "S",
        "6", "__MSXKRsXK_____", "sXK", "1", "0.9900", "A.200.200.2", "S[+79.9663]X[+71.0371]K/2",
        "0.0010", "1", "", "S[+79.9663]X[+71.0371]K/2", "100.0", "", "1"};
  }

  /** A FragDIA STY site row: P4 T15, an ordinary site with extended residues around it. */
  private static String[] fragDiaP4T15Site() {
    return new String[]{"P4_T15", STY_TAG, P4_PROT, "P4", "FOUR_HUMAN", "FOUR", "four", "", "",
        "T", "15", "XDEFKPRtXWYQ___", "PRtXWYQ", "1", "0.9500", "A.100.100.2",
        "PRT[+79.9663]X[+71.0371]WYQ/2;PRT[+79.9663]X[+71.0371]WYQ/3", "0.0010", "2", "",
        "PRT[+79.9663]X[+71.0371]WYQ/2", "900.0", "", "2"};
  }

  /** A FragDIA X:71.0371 site row: P4's extended residue at 6 (lowercase x) is the site. */
  private static String[] fragDiaP4X6Site() {
    return new String[]{"P4_X6", X_TAG, P4_PROT, "P4", "FOUR_HUMAN", "FOUR", "four", "", "", "X",
        "6", "__MAAAKxCXDEFKP", "MAAAKxCxDEFK", "2", "", "", "MAAAKX[+71.0371]CX[+71.0371]DEFK/3",
        "0.0010", "1", "", "MAAAKX[+71.0371]CX[+71.0371]DEFK/3", "400.0", "", "1"};
  }

  /** A FragDIA X:71.0371 site row: P4's extended residue at 8 is the site. */
  private static String[] fragDiaP4X8Site() {
    return new String[]{"P4_X8", X_TAG, P4_PROT, "P4", "FOUR_HUMAN", "FOUR", "four", "", "", "X",
        "8", "MAAAKXCxDEFKPRT", "CxDEFK", "1", "", "", "CX[+71.0371]DEFK/2", "0.0010", "1", "",
        "CX[+71.0371]DEFK/2", "500.0", "", "1"};
  }

  /** A second X tag, of negative mass. */
  private static final String X_MINUS_TAG = "X:-18.0106";

  /** A FragDIA X:-18.0106 site row: P4's X at 8, the same site as the X:71.0371 row's. */
  private static String[] fragDiaP4X8MinusSite() {
    return new String[]{"P4_X8", X_MINUS_TAG, P4_PROT, "P4", "FOUR_HUMAN", "FOUR", "four", "", "",
        "X", "8", "MAAAKXCxDEFKPRT", "CxDEFK", "1", "", "", "CX[-18.0106]DEFK/2", "0.0010", "1",
        "", "CX[-18.0106]DEFK/2", "200.0", "", "1"};
  }

  /** FragDIA site rows of three tags, the rows of each tag together: STY, X:71.0371, X:-18.0106. */
  private static String[][] fragDiaSiteGroups() {
    return new String[][]{fragDiaP4T15Site(), fragDiaP6Site(), fragDiaP4X6Site(),
        fragDiaP4X8Site(), fragDiaP4X8MinusSite()};
  }

  /**
   * FragDIA's combined_multi_site.tsv header, one run "A": the columns of combined_site.tsv, one
   * file for all mod tags, but a row per span of a peptide's tag sites, its Index
   * {@code <Protein ID>_<start>_<end>_<sites>_<localized>[_<localized sites>]}, Residue and
   * Position {@code ;}-joined.
   */
  private static final String[] FRAGDIA_MULTI_SITE_HEADER = {"Index", "Modification", "Protein",
      "Protein ID", "Entry Name", "Gene", "Protein Description", "Mapped Genes",
      "Mapped Proteins", "Residue", "Position", "Sequence Window", "Peptides", "Multiplicity",
      "Best Localization", "Best Scan", "Precursors", "Global Protein Q Value",
      "Combined Precursors", "MaxLFQ Components", "Best Precursor", "A Intensity",
      "A MaxLFQ Intensity", "A Precursors"};

  /** A FragDIA STY multi-site row: P4 PRTXWYQ, two sites, T15 localized, Y18 not. */
  private static String[] fragDiaMultiP4T15Of2() {
    return new String[]{"P4_15_18_2_1_T15", STY_TAG, P4_PROT, "P4", "FOUR_HUMAN", "FOUR", "four",
        "", "", "T", "15", "XDEFKPRtXWYQ___", "PRtXWYQ", "2", "0.9500", "A.110.110.3",
        "PRT[+79.9663]X[+71.0371]WY[+79.9663]Q/3", "0.0010", "1", "",
        "PRT[+79.9663]X[+71.0371]WY[+79.9663]Q/3", "300.0", "", "1"};
  }

  /** A FragDIA STY multi-site row: P4 PRTXWYQ, both sites, T15 and Y18, localized. */
  private static String[] fragDiaMultiP4T15Y18() {
    return new String[]{"P4_15_18_2_2_T15Y18", STY_TAG, P4_PROT, "P4", "FOUR_HUMAN", "FOUR",
        "four", "", "", "T;Y", "15;18", "XDEFKPRtXWyQ______", "PRtXWyQ", "2", "0.9500;0.9900",
        "A.100.100.2", "PRT[+79.9663]X[+71.0371]WY[+79.9663]Q/2", "0.0010", "1", "",
        "PRT[+79.9663]X[+71.0371]WY[+79.9663]Q/2", "900.0", "", "1"};
  }

  /**
   * A FragDIA STY multi-site row that localizes none: P6 S6, its peptide SXK at the second
   * (tryptic) occurrence, which only the Index's span places; no Residue, Position, Sequence
   * Window, Best Localization or Best Scan.
   */
  private static String[] fragDiaMultiP6None() {
    return new String[]{"P6_6_6_1_0", STY_TAG, P6_PROT, "P6", "SIX_HUMAN", "SIX", "six", "", "",
        "", "", "", "SXK", "1", "", "", "S[+79.9663]X[+71.0371]K/2", "0.0010", "1", "",
        "S[+79.9663]X[+71.0371]K/2", "100.0", "", "1"};
  }

  /** A FragDIA X:71.0371 multi-site row: P4's extended residues at 6 and 8, X8 localized. */
  private static String[] fragDiaMultiP4X8Of2() {
    return new String[]{"P4_6_8_2_1_X8", X_TAG, P4_PROT, "P4", "FOUR_HUMAN", "FOUR", "four", "",
        "", "X", "8", "MAAAKXCxDEFKPRT", "MAAAKXCxDEFK", "2", "0.9000", "A.300.300.2",
        "MAAAKX[+71.0371]CX[+71.0371]DEFK/2", "0.0010", "1", "",
        "MAAAKX[+71.0371]CX[+71.0371]DEFK/2", "200.0", "", "1"};
  }

  /** A FragDIA X:71.0371 multi-site row: P4's extended residues at 6 and 8, both localized. */
  private static String[] fragDiaMultiP4X6X8() {
    return new String[]{"P4_6_8_2_2_X6X8", X_TAG, P4_PROT, "P4", "FOUR_HUMAN", "FOUR", "four",
        "", "", "X;X", "6;8", "__MAAAKxCxDEFKPRT", "MAAAKxCxDEFK", "2", "0.9900;0.9800",
        "A.400.400.3", "MAAAKX[+71.0371]CX[+71.0371]DEFK/3", "0.0010", "1", "",
        "MAAAKX[+71.0371]CX[+71.0371]DEFK/3", "400.0", "", "1"};
  }

  /**
   * FragDIA multi-site rows of two tags, in FragDIA's order: by tag, then protein, start, end,
   * number of sites and of localized sites, then the localized positions.
   */
  private static String[][] fragDiaMultiSiteGroups() {
    return new String[][]{fragDiaMultiP4T15Of2(), fragDiaMultiP4T15Y18(), fragDiaMultiP6None(),
        fragDiaMultiP4X8Of2(), fragDiaMultiP4X6X8()};
  }

  @Test
  public void fragDiaPrecursorRegression() throws IOException {
    // collapse case, in two more library notations: UniMod behind a '.' separator, and one that
    // wraps the peptide in underscores
    String[] r2 = {"ACXDEFK", ".(UniMod:1)ACX[+71.0371]DEFK", "-", "-", "1", "7", "7", "450.1",
        "2", "N-term(42.0106),3X(71.0371)", P1_PROT, "P1", "ONE_HUMAN", "ONE", "one", "", "",
        "false", "0.0010", "1300.0000", "1290.0000", "1310.0000", "500.0"};
    String[] r3 = {"ACXDEFK", "_ACX[+71.0371]DEFK_", "-", "-", "1", "7", "7", "429.1", "2",
        "3X(71.0371)", P2_PROT, "P2", "TWO_HUMAN", "TWO", "two", "", "", "false", "0.0010",
        "1400.0000", "1390.0000", "1410.0000", "250.0"};
    Path dir = Files.createDirectories(tmpDir().resolve("dia-quant-output"));
    Path file = writeTsvAt(dir.resolve("combined_precursor.tsv"), FRAGDIA_PRECURSOR_HEADER,
        fragDiaP4Precursor(), r2, r3);
    assertEquals(Kind.STD, ExtendedAAResultsEdit.classify(file));

    String orig = read(file);
    Result res = ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.STD);
    assertFalse(res.skipped);
    assertEquals(3, res.rowsChanged);
    validateColumnwise(orig, read(file));

    List<String[]> rows = rows(file);
    assertEquals("C(modA)DEFK", rows.get(1)[0]);
    assertEquals("C[+57.0215](modA)DEFK", rows.get(1)[1]);
    assertEquals("(modA)", rows.get(1)[2]);          // Prev AA restored
    assertEquals("P", rows.get(1)[3]);
    assertEquals("6", rows.get(1)[6]);               // Peptide Length counts residues: unchanged
    assertEquals("1C(57.0215)", rows.get(1)[9]);
    assertEquals("AC(modA)DEFK", rows.get(2)[0]);    // collapse -> modA for P1
    assertEquals(".(UniMod:1)AC(modA)DEFK", rows.get(2)[1]);
    assertEquals("N-term(42.0106)", rows.get(2)[9]);
    assertEquals("AC(modB)DEFK", rows.get(3)[0]);    // collapse -> modB for P2
    assertEquals("_AC(modB)DEFK_", rows.get(3)[1]);
    assertEquals("", rows.get(3)[9]);

    // second run: the Peptide Sequence guard trips and the file stays byte-identical
    byte[] afterFirst = Files.readAllBytes(file);
    assertTrue(ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.STD).skipped);
    assertArrayEquals(afterFirst, Files.readAllBytes(file));
  }

  @Test
  public void fragDiaDecoyRowsAreLeftAsWritten() throws IOException {
    // a decoy read at its target's place: without the guard its X would take P4's name at 8, and
    // its X mass entry would be dropped
    String[] decoy = {"DXCEFK", "DX[+71.0371]CEFK", "X", "P", "7", "12", "6", "400.1", "2",
        "2X(71.0371)", P4_PROT, "P4", "FOUR_HUMAN", "FOUR", "four", "", "", "true", "0.5000",
        "1250.0000", "1240.0000", "1260.0000", ""};
    Path dir = Files.createDirectories(tmpDir().resolve("dia-quant-output"));
    Path file = writeTsvAt(dir.resolve("combined_precursor.tsv"), FRAGDIA_PRECURSOR_HEADER,
        fragDiaP4Precursor(), decoy);

    String decoyLine = read(file).split("\n", -1)[2];
    Result res = ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.STD);
    assertEquals(1, res.rowsChanged);
    assertEquals("C(modA)DEFK", rows(file).get(1)[0]);
    assertEquals(decoyLine, read(file).split("\n", -1)[2]);
  }

  /**
   * FragDIA's tables are told by their folder: its combined_peptide.tsv shares IonQuant's name and
   * is FragDIA's, its decoy rows left as written, only in FragDIA's folder.
   */
  @Test
  public void fragDiaTablesAreFragDiasOwnInItsFolderOnly() {
    for (String name : new String[]{"combined_precursor.tsv", "combined_peptide.tsv",
        "combined_site.tsv", "combined_multi_site.tsv"}) {
      assertTrue(name, ExtendedAAResultsEdit.isFragDiaTable(Path.of("grp", "dia-quant-output", name)));
    }
    assertFalse(ExtendedAAResultsEdit.isFragDiaTable(Path.of("grp", "combined_peptide.tsv")));
    assertFalse(ExtendedAAResultsEdit.isFragDiaTable(Path.of("grp", "combined_site.tsv")));
    assertFalse(ExtendedAAResultsEdit.isFragDiaTable(Path.of("grp", "combined_multi_site.tsv")));
    assertFalse(ExtendedAAResultsEdit.isFragDiaTable(
        Path.of("grp", "dia-quant-output", "combined_site_STY_79.96633.tsv")));
    assertFalse(ExtendedAAResultsEdit.isFragDiaTable(
        Path.of("grp", "dia-quant-output", "combined_protein.tsv")));
  }

  @Test
  public void fragDiaPeptideRegression() throws IOException {
    String[] header = {"Peptide Sequence", "Prev AA", "Next AA", "Start", "End", "Peptide Length",
        "Charges", "Protein", "Protein ID", "Entry Name", "Gene", "Protein Description",
        "Mapped Genes", "Mapped Proteins", "Global Peptide Q Value", "Global Protein Q Value",
        "Combined Precursors", "MaxLFQ Components", "A Intensity", "A MaxLFQ Intensity",
        "A Precursors"};
    String[] r1 = {"XPEXPTIDER", "K", "-", "3", "12", "10", "2,3", P3_PROT, "P3", "THREE_HUMAN",
        "THREE", "three", "", "", "0.0010", "0.0010", "2", "", "800.0", "", "2"};
    // no extended residue inside; the flanking Next AA is one (P4 index 5)
    String[] r2 = {"MAAAK", "-", "X", "1", "5", "5", "2", P4_PROT, "P4", "FOUR_HUMAN", "FOUR",
        "four", "", "", "0.0010", "0.0010", "1", "", "300.0", "", "1"};
    Path dir = Files.createDirectories(tmpDir().resolve("dia-quant-output"));
    Path file = writeTsvAt(dir.resolve("combined_peptide.tsv"), header, r1, r2);
    assertEquals(Kind.STD, ExtendedAAResultsEdit.classify(file));

    String orig = read(file);
    ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.STD);
    validateColumnwise(orig, read(file));

    List<String[]> rows = rows(file);
    assertEquals("(modA)PE(modA)PTIDER", rows.get(1)[0]);
    assertEquals("K", rows.get(1)[1]);
    assertEquals("-", rows.get(1)[2]);
    assertEquals("MAAAK", rows.get(2)[0]);
    assertEquals("(modA)", rows.get(2)[2]);           // flanking Next AA restored

    byte[] afterFirst = Files.readAllBytes(file);
    assertTrue(ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.STD).skipped);
    assertArrayEquals(afterFirst, Files.readAllBytes(file));
  }

  @Test
  public void fragDiaSiteRegression() throws IOException {
    // P4 T15: an ordinary site with extended residues around it, two precursors
    Path dir = Files.createDirectories(tmpDir().resolve("dia-quant-output"));
    Path file = writeTsvAt(dir.resolve("combined_site.tsv"), FRAGDIA_SITE_HEADER,
        fragDiaP4T15Site(), fragDiaP6Site());
    assertEquals(Kind.DIA_SITE, ExtendedAAResultsEdit.classify(file));

    String orig = read(file);
    Result res = ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.DIA_SITE);
    assertFalse(res.skipped);
    assertEquals(2, res.rowsChanged);
    validateColumnwise(orig, read(file));

    List<String[]> rows = rows(file);
    assertEquals("P4_T15", rows.get(1)[0]);          // the site is not extended: Index, Residue kept
    assertEquals(STY_TAG, rows.get(1)[1]);
    assertEquals("T", rows.get(1)[9]);
    assertEquals("(modA)DEFKPRt(modA)WYQ___", rows.get(1)[11]);
    assertEquals("PRt(modA)WYQ", rows.get(1)[12]);
    assertEquals("0.9500", rows.get(1)[14]);         // Best Localization: a probability
    assertEquals("PRT[+79.9663](modA)WYQ/2;PRT[+79.9663](modA)WYQ/3", rows.get(1)[16]);
    assertEquals("PRT[+79.9663](modA)WYQ/2", rows.get(1)[20]);
    // P6 S6: placed by the site at the second SXK, so modB (a search would find modA first)
    assertEquals(STY_TAG, rows.get(2)[1]);
    assertEquals("__MS(modA)KRs(modB)K_____", rows.get(2)[11]);
    assertEquals("s(modB)K", rows.get(2)[12]);
    assertEquals("S[+79.9663](modB)K/2", rows.get(2)[16]);
    assertEquals("S[+79.9663](modB)K/2", rows.get(2)[20]);

    // second run: the Peptides guard trips and the file stays byte-identical
    byte[] afterFirst = Files.readAllBytes(file);
    assertTrue(ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.DIA_SITE).skipped);
    assertArrayEquals(afterFirst, Files.readAllBytes(file));
  }

  @Test
  public void fragDiaSiteOnExtendedResidueRestoresResidueAndIndex() throws IOException {
    // an X:71.0371 tag: the sites are P4's extended residues themselves (lowercase x)
    Path dir = Files.createDirectories(tmpDir().resolve("dia-quant-output"));
    Path file = writeTsvAt(dir.resolve("combined_site.tsv"), FRAGDIA_SITE_HEADER,
        fragDiaP4X6Site(), fragDiaP4X8Site());

    String orig = read(file);
    ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.DIA_SITE);
    validateColumnwise(orig, read(file));

    List<String[]> rows = rows(file);
    assertEquals("P4_(modA)6", rows.get(1)[0]);
    // the tag as given: its X is the tag's residue, not a protein's, and is kept
    assertEquals(X_TAG, rows.get(1)[1]);
    assertEquals("(modA)", rows.get(1)[9]);
    assertEquals("6", rows.get(1)[10]);
    // the centre x takes the name in its FASTA case, like every other X
    assertEquals("__MAAAK(modA)C(modA)DEFKP", rows.get(1)[11]);
    assertEquals("MAAAK(modA)C(modA)DEFK", rows.get(1)[12]);
    assertEquals("MAAAK(modA)C(modA)DEFK/3", rows.get(1)[16]);
    assertEquals("MAAAK(modA)C(modA)DEFK/3", rows.get(1)[20]);
    assertEquals("P4_(modA)8", rows.get(2)[0]);
    assertEquals(X_TAG, rows.get(2)[1]);
    assertEquals("(modA)", rows.get(2)[9]);
    assertEquals("MAAAK(modA)C(modA)DEFKPRT", rows.get(2)[11]);
    assertEquals("C(modA)DEFK", rows.get(2)[12]);
    assertEquals("C(modA)DEFK/2", rows.get(2)[16]);
  }

  /**
   * FragDIA's one site file for all mod tags: the rows of each tag together, its Modification
   * column naming the row's tag. Each row is restored on its own, whatever its tag; Modification,
   * an X tag's included, and the order of the rows and their groups are kept, and a second run
   * leaves the file byte-identical. One site under two tags keeps a row per tag, both restored to
   * the same Index and told apart by Modification.
   */
  @Test
  public void fragDiaSiteFileWithSeveralModificationGroups() throws IOException {
    // P4's X at 8 under a second X tag, of negative mass: the same site as the X:71.0371 row
    Path dir = Files.createDirectories(tmpDir().resolve("dia-quant-output"));
    Path file = writeTsvAt(dir.resolve("combined_site.tsv"), FRAGDIA_SITE_HEADER,
        fragDiaSiteGroups());
    assertEquals(Kind.DIA_SITE, ExtendedAAResultsEdit.classify(file));
    assertTrue(ExtendedAAResultsEdit.isFragDiaTable(file));

    String orig = read(file);
    Result res = ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.DIA_SITE);
    assertFalse(res.skipped);
    assertEquals(5, res.rowsChanged);
    validateColumnwise(orig, read(file));

    List<String[]> rows = rows(file);
    assertEquals(6, rows.size());
    assertArrayEquals(FRAGDIA_SITE_HEADER, rows.get(0));
    // Index, Modification, Residue, Peptides, Precursors per row, in the order written
    String[][] expected = {
        {"P4_T15", STY_TAG, "T", "PRt(modA)WYQ",
            "PRT[+79.9663](modA)WYQ/2;PRT[+79.9663](modA)WYQ/3"},
        {"P6_S6", STY_TAG, "S", "s(modB)K", "S[+79.9663](modB)K/2"},
        {"P4_(modA)6", X_TAG, "(modA)", "MAAAK(modA)C(modA)DEFK", "MAAAK(modA)C(modA)DEFK/3"},
        {"P4_(modA)8", X_TAG, "(modA)", "C(modA)DEFK", "C(modA)DEFK/2"},
        {"P4_(modA)8", X_MINUS_TAG, "(modA)", "C(modA)DEFK", "C(modA)DEFK/2"}};
    for (int i = 0; i < expected.length; i++) {
      String[] row = rows.get(i + 1);
      assertArrayEquals("row " + (i + 1), expected[i],
          new String[]{row[0], row[1], row[9], row[12], row[16]});
    }
    // the rest of the row under the second tag is its own
    assertEquals("200.0", rows.get(5)[21]);

    byte[] afterFirst = Files.readAllBytes(file);
    assertTrue(ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.DIA_SITE).skipped);
    assertArrayEquals(afterFirst, Files.readAllBytes(file));
  }

  /**
   * The site file with CRLF line endings is edited as with LF, its CRLF kept, and a second run
   * leaves it byte-identical.
   */
  @Test
  public void fragDiaSiteFileKeepsCrlf() throws IOException {
    Path lfDir = Files.createDirectories(tmpDir().resolve("dia-quant-output"));
    Path lf = writeTsvAt(lfDir.resolve("combined_site.tsv"), FRAGDIA_SITE_HEADER,
        fragDiaSiteGroups());
    Path crlfDir = Files.createDirectories(tmpDir().resolve("dia-quant-output"));
    Path crlf = crlfDir.resolve("combined_site.tsv");
    Files.write(crlf, read(lf).replace("\n", "\r\n").getBytes(StandardCharsets.UTF_8));

    ExtendedAAResultsEdit.editFile(lf, lf, fasta, Kind.DIA_SITE);
    Result res = ExtendedAAResultsEdit.editFile(crlf, crlf, fasta, Kind.DIA_SITE);
    assertFalse(res.skipped);
    assertEquals(5, res.rowsChanged);
    assertEquals(read(lf).replace("\n", "\r\n"), read(crlf));

    byte[] afterFirst = Files.readAllBytes(crlf);
    assertTrue(ExtendedAAResultsEdit.editFile(crlf, crlf, fasta, Kind.DIA_SITE).skipped);
    assertArrayEquals(afterFirst, Files.readAllBytes(crlf));
  }

  /**
   * The site file FragDIA writes when no site of any tag passes, its header only, is left as
   * written.
   */
  @Test
  public void fragDiaSiteFileOfHeaderOnlyIsLeftAsWritten() throws IOException {
    Path dir = Files.createDirectories(tmpDir().resolve("dia-quant-output"));
    Path file = writeTsvAt(dir.resolve("combined_site.tsv"), FRAGDIA_SITE_HEADER);
    assertEquals(Kind.DIA_SITE, ExtendedAAResultsEdit.classify(file));

    byte[] orig = Files.readAllBytes(file);
    Result res = ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.DIA_SITE);
    assertFalse(res.skipped);
    assertEquals(0, res.rowsChanged);
    assertArrayEquals(orig, Files.readAllBytes(file));
  }

  /**
   * FragDIA's multi-site file, rows of two tags. Each row is restored on its own: the Index's site
   * list and Residue where a localized site is an extended residue, the span Sequence Window at
   * the first site's offset, Peptides placed by the first site or, in the row that localizes none,
   * by the Index's span, Precursors and Best Precursor through their peptide; Modification, an X
   * tag's included, Position and the order of the rows are kept, and a second run leaves the file
   * byte-identical.
   */
  @Test
  public void fragDiaMultiSiteRegression() throws IOException {
    Path dir = Files.createDirectories(tmpDir().resolve("dia-quant-output"));
    Path file = writeTsvAt(dir.resolve("combined_multi_site.tsv"), FRAGDIA_MULTI_SITE_HEADER,
        fragDiaMultiSiteGroups());
    assertEquals(Kind.DIA_MULTI_SITE, ExtendedAAResultsEdit.classify(file));
    assertTrue(ExtendedAAResultsEdit.isFragDiaTable(file));

    String orig = read(file);
    Result res = ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.DIA_MULTI_SITE);
    assertFalse(res.skipped);
    assertEquals(5, res.rowsChanged);
    validateColumnwise(orig, read(file));

    List<String[]> rows = rows(file);
    assertEquals(6, rows.size());
    assertArrayEquals(FRAGDIA_MULTI_SITE_HEADER, rows.get(0));
    // Index, Modification, Residue, Position, Sequence Window, Peptides, Precursors, Best Precursor
    String[][] expected = {
        {"P4_15_18_2_1_T15", STY_TAG, "T", "15", "(modA)DEFKPRt(modA)WYQ___", "PRt(modA)WYQ",
            "PRT[+79.9663](modA)WY[+79.9663]Q/3", "PRT[+79.9663](modA)WY[+79.9663]Q/3"},
        {"P4_15_18_2_2_T15Y18", STY_TAG, "T;Y", "15;18", "(modA)DEFKPRt(modA)WyQ______",
            "PRt(modA)WyQ", "PRT[+79.9663](modA)WY[+79.9663]Q/2",
            "PRT[+79.9663](modA)WY[+79.9663]Q/2"},
        // placed by the Index's span at the second SXK, so modB (a search would find modA first)
        {"P6_6_6_1_0", STY_TAG, "", "", "", "S(modB)K", "S[+79.9663](modB)K/2",
            "S[+79.9663](modB)K/2"},
        // a localized site on an extended residue: its Residue and the Index's site list restored
        {"P4_6_8_2_1_(modA)8", X_TAG, "(modA)", "8", "MAAAK(modA)C(modA)DEFKPRT",
            "MAAAK(modA)C(modA)DEFK", "MAAAK(modA)C(modA)DEFK/2", "MAAAK(modA)C(modA)DEFK/2"},
        {"P4_6_8_2_2_(modA)6(modA)8", X_TAG, "(modA);(modA)", "6;8",
            "__MAAAK(modA)C(modA)DEFKPRT", "MAAAK(modA)C(modA)DEFK", "MAAAK(modA)C(modA)DEFK/3",
            "MAAAK(modA)C(modA)DEFK/3"}};
    for (int i = 0; i < expected.length; i++) {
      String[] row = rows.get(i + 1);
      assertArrayEquals("row " + (i + 1), expected[i], new String[]{row[0], row[1], row[9],
          row[10], row[11], row[12], row[16], row[20]});
    }
    // the probabilities and scan of the best member are kept
    assertEquals("0.9500;0.9900", rows.get(2)[14]);
    assertEquals("A.100.100.2", rows.get(2)[15]);

    byte[] afterFirst = Files.readAllBytes(file);
    assertTrue(ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.DIA_MULTI_SITE).skipped);
    assertArrayEquals(afterFirst, Files.readAllBytes(file));
  }

  /**
   * A multi-site row whose Residue does not list one residue per Position, or whose Index does not
   * end in its site list, keeps those columns as written; the rest of the row is still restored.
   */
  @Test
  public void fragDiaMultiSiteRowOfUnexpectedSitesKeepsResidueAndIndex() throws IOException {
    String[] fewerResidues = fragDiaMultiP4X6X8();
    fewerResidues[9] = "X";
    String[] otherIndex = fragDiaMultiP4X6X8();
    otherIndex[0] = "P4_6_8_2_2";
    Path dir = Files.createDirectories(tmpDir().resolve("dia-quant-output"));
    Path file = writeTsvAt(dir.resolve("combined_multi_site.tsv"), FRAGDIA_MULTI_SITE_HEADER,
        fewerResidues, otherIndex);

    ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.DIA_MULTI_SITE);

    List<String[]> rows = rows(file);
    assertEquals("P4_6_8_2_2_X6X8", rows.get(1)[0]);
    assertEquals("X", rows.get(1)[9]);
    assertEquals("MAAAK(modA)C(modA)DEFK", rows.get(1)[12]);
    assertEquals("P4_6_8_2_2", rows.get(2)[0]);
    assertEquals("(modA);(modA)", rows.get(2)[9]);
    assertEquals("__MAAAK(modA)C(modA)DEFKPRT", rows.get(2)[11]);
  }

  /** The multi-site file FragDIA writes when no tag has a row, its header only, is left as written. */
  @Test
  public void fragDiaMultiSiteFileOfHeaderOnlyIsLeftAsWritten() throws IOException {
    Path dir = Files.createDirectories(tmpDir().resolve("dia-quant-output"));
    Path file = writeTsvAt(dir.resolve("combined_multi_site.tsv"), FRAGDIA_MULTI_SITE_HEADER);
    assertEquals(Kind.DIA_MULTI_SITE, ExtendedAAResultsEdit.classify(file));

    byte[] orig = Files.readAllBytes(file);
    Result res = ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.DIA_MULTI_SITE);
    assertFalse(res.skipped);
    assertEquals(0, res.rowsChanged);
    assertArrayEquals(orig, Files.readAllBytes(file));
  }

  // -------------------------------------------------------------------------------------------
  // The MSstats input (msstats.csv, msstats_ptm.csv)
  // -------------------------------------------------------------------------------------------

  private static final String MSSTATS_HEADER = "ProteinName,PeptideSequence,Protein.Start,"
      + "Protein.End,PrecursorCharge,FragmentIon,ProductCharge,IsotopeLabelType,Condition,"
      + "BioReplicate,Run,Intensity";

  @Test
  public void classifyRecognizesTheMsstatsInputInItsFolderOnly() {
    for (String name : new String[]{"msstats.csv", "msstats_ptm.csv"}) {
      assertEquals(name, Kind.MSSTATS,
          ExtendedAAResultsEdit.classify(Path.of("grp", "dia-quant-output", name)));
      assertNull(name, ExtendedAAResultsEdit.classify(Path.of("grp", name)));
    }
    assertNull(ExtendedAAResultsEdit.classify(Path.of("dia-quant-output", "msstats_expected.csv")));
    assertNull(ExtendedAAResultsEdit.classify(Path.of("dia-quant-output", "msstats.tsv")));
  }

  /**
   * FragDIA's msstats.csv: PeptideSequence in IonQuant's notation is restored at Protein.Start in
   * ProteinName, the masses of the extended residues dropped as in a Modified Sequence, terminal
   * and other residue masses kept; a row whose Start is NA, or whose protein the FASTA lacks, is
   * left as written, quotes included.
   */
  @Test
  public void fragDiaMsstatsRegression() throws IOException {
    Path dir = Files.createDirectories(tmpDir().resolve("dia-quant-output"));
    Path file = dir.resolve("msstats.csv");
    String unplaced = P4_PROT + ",CX[71.0371]DEFK,NA,NA,2,NA,NA,L,A,A,run1,99.5";
    String foreign = "\"sp|P9|NINE_HUMAN,x\",ACX[71.0371]DEFK,1,7,2,NA,NA,L,A,A,run1,12";
    writeLines(file, MSSTATS_HEADER,
        P4_PROT + ",C[57.0215]X[71.0371]DEFK,7,12,2,NA,NA,L,A,1,run1,1234.5678",
        P1_PROT + ",n[42.0106]ACX[71.0371]DEFK,1,7,2,NA,NA,L,A,1,run1,500",
        P2_PROT + ",ACX[71.0371]DEFK,1,7,3,CV-35,NA,L,\"B,1\",2,run2,250",
        P6_PROT + ",SX[71.0371]Kc[-0.9840],6,8,2,NA,NA,L,B,2,run2,7.25E7",
        unplaced, foreign);
    assertEquals(Kind.MSSTATS, ExtendedAAResultsEdit.classify(file));

    Result res = ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.MSSTATS);
    assertFalse(res.skipped);
    assertEquals(4, res.rowsChanged);

    String[] lines = read(file).split("\n", -1);
    assertEquals(MSSTATS_HEADER, lines[0]);
    assertEquals(P4_PROT + ",C[57.0215](modA)DEFK,7,12,2,NA,NA,L,A,1,run1,1234.5678", lines[1]);
    // the collapse case: the protein decides the name
    assertEquals(P1_PROT + ",n[42.0106]AC(modA)DEFK,1,7,2,NA,NA,L,A,1,run1,500", lines[2]);
    // a quoted field the edit does not touch keeps its quotes
    assertEquals(P2_PROT + ",AC(modB)DEFK,1,7,3,CV-35,NA,L,\"B,1\",2,run2,250", lines[3]);
    // placed by Protein.Start at the second SXK (a search would find the first, modA)
    assertEquals(P6_PROT + ",S(modB)Kc[-0.9840],6,8,2,NA,NA,L,B,2,run2,7.25E7", lines[4]);
    assertEquals(unplaced, lines[5]);
    assertEquals(foreign, lines[6]);
    assertEquals("", lines[7]);

    // second run: the PeptideSequence guard trips and the file stays byte-identical
    byte[] afterFirst = Files.readAllBytes(file);
    assertTrue(ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.MSSTATS).skipped);
    assertArrayEquals(afterFirst, Files.readAllBytes(file));
  }

  /**
   * msstats_ptm.csv: the same restoration, and each localization column's X residues restored in
   * place, each probability kept; NA stays NA.
   */
  @Test
  public void fragDiaMsstatsPtmRegression() throws IOException {
    Path dir = Files.createDirectories(tmpDir().resolve("dia-quant-output"));
    Path file = dir.resolve("msstats_ptm.csv");
    writeLines(file, MSSTATS_HEADER + ",STY:79.9663,K:114.0429",
        P4_PROT + ",PRT[79.9663]X[71.0371]WYQ,13,19,2,NA,NA,L,A,1,run1,900,PRT(1.0000)XWYQ,NA",
        P4_PROT + ",MAAAKX[71.0371]C[57.0215]X[71.0371]DEFK,1,12,3,NA,NA,L,A,1,run1,800,NA,"
            + "MAAAK(0.9000)XCXDEFK(0.1000)",
        P3_PROT + ",PT[79.9663]IDER,7,12,2,NA,NA,L,A,1,run1,700,PT(1.0000)IDER,NA");
    Result res = ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.MSSTATS);
    assertEquals(2, res.rowsChanged);

    String[] lines = read(file).split("\n", -1);
    assertEquals(MSSTATS_HEADER + ",STY:79.9663,K:114.0429", lines[0]);
    assertEquals(P4_PROT + ",PRT[79.9663](modA)WYQ,13,19,2,NA,NA,L,A,1,run1,900,"
        + "PRT(1.0000)(modA)WYQ,NA", lines[1]);
    assertEquals(P4_PROT + ",MAAAK(modA)C[57.0215](modA)DEFK,1,12,3,NA,NA,L,A,1,run1,800,NA,"
        + "MAAAK(0.9000)(modA)C(modA)DEFK(0.1000)", lines[2]);
    assertEquals(P3_PROT + ",PT[79.9663]IDER,7,12,2,NA,NA,L,A,1,run1,700,PT(1.0000)IDER,NA",
        lines[3]);

    byte[] afterFirst = Files.readAllBytes(file);
    assertTrue(ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.MSSTATS).skipped);
    assertArrayEquals(afterFirst, Files.readAllBytes(file));
  }

  /**
   * msstats_ptm.csv written from FragDIA's own site localization: each localization column is named
   * after the mod tag as given, a space after the colon and an exponent included, as the FragDIA
   * panel accepts both, and its X residues are restored like those of a psm.tsv-named column.
   */
  @Test
  public void fragDiaMsstatsPtmColumnsNamedAfterTheTagAsGiven() throws IOException {
    Path dir = Files.createDirectories(tmpDir().resolve("dia-quant-output"));
    Path file = dir.resolve("msstats_ptm.csv");
    final String header = MSSTATS_HEADER + ",STY: 79.96633,K:1.1404293e2";
    writeLines(file, header,
        P4_PROT + ",PRT[79.9663]X[71.0371]WYQ,13,19,2,NA,NA,L,A,1,run1,900,PRT(0.9990)XWYQ,NA",
        P4_PROT + ",MAAAKX[71.0371]C[57.0215]X[71.0371]DEFK,1,12,3,NA,NA,L,A,1,run1,800,NA,"
            + "MAAAK(0.9000)XCXDEFK(0.1000)");
    Result res = ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.MSSTATS);
    assertEquals(2, res.rowsChanged);

    String[] lines = read(file).split("\n", -1);
    assertEquals(header, lines[0]);
    assertEquals(P4_PROT + ",PRT[79.9663](modA)WYQ,13,19,2,NA,NA,L,A,1,run1,900,"
        + "PRT(0.9990)(modA)WYQ,NA", lines[1]);
    assertEquals(P4_PROT + ",MAAAK(modA)C[57.0215](modA)DEFK,1,12,3,NA,NA,L,A,1,run1,800,NA,"
        + "MAAAK(0.9000)(modA)C(modA)DEFK(0.1000)", lines[2]);
  }

  /**
   * DIA-NN's msstats.csv, in its UniMod notation: a (UniMod:..) annotation is not a restored name,
   * so the guard lets the file be edited once, and a restored name trips it the second time.
   */
  @Test
  public void diannMsstatsUnimodIsNotTakenForARestoredName() throws IOException {
    Path dir = Files.createDirectories(tmpDir().resolve("dia-quant-output"));
    Path file = dir.resolve("msstats.csv");
    writeLines(file, MSSTATS_HEADER, P4_PROT + ",C(UniMod:4)XDEFK,7,12,2,y4,1,L,A,1,run1,100.5",
        P4_PROT + ",M(UniMod:35)AAAK,1,5,2,b3,1,L,A,1,run1,20");
    Result res = ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.MSSTATS);
    assertFalse(res.skipped);
    assertEquals(1, res.rowsChanged);
    String[] lines = read(file).split("\n", -1);
    assertEquals(P4_PROT + ",C(UniMod:4)(modA)DEFK,7,12,2,y4,1,L,A,1,run1,100.5", lines[1]);
    assertEquals(P4_PROT + ",M(UniMod:35)AAAK,1,5,2,b3,1,L,A,1,run1,20", lines[2]);

    assertTrue(ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.MSSTATS).skipped);
  }

  @Test
  public void msstatsKeepsCrlf() throws IOException {
    Path dir = Files.createDirectories(tmpDir().resolve("dia-quant-output"));
    Path file = dir.resolve("msstats.csv");
    Files.write(file, (MSSTATS_HEADER + "\r\n" + P4_PROT
        + ",CX[71.0371]DEFK,7,12,2,NA,NA,L,A,1,run1,1\r\n").getBytes(StandardCharsets.UTF_8));
    ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.MSSTATS);
    assertEquals(MSSTATS_HEADER + "\r\n" + P4_PROT + ",C(modA)DEFK,7,12,2,NA,NA,L,A,1,run1,1\r\n",
        read(file));
  }

  @Test
  public void csvFieldsFollowRfc4180() {
    assertEquals(Arrays.asList("a", "\"b,c\"", "", "\"d\"\"e\"", "f"),
        ExtendedAAResultsEdit.csvSplit("a,\"b,c\",,\"d\"\"e\",f"));
    assertEquals("b,c", ExtendedAAResultsEdit.csvUnquote("\"b,c\""));
    assertEquals("d\"e", ExtendedAAResultsEdit.csvUnquote("\"d\"\"e\""));
    assertEquals("plain", ExtendedAAResultsEdit.csvUnquote("plain"));
    assertEquals("C(modA)DEFK", ExtendedAAResultsEdit.csvQuote("C(modA)DEFK"));
    assertEquals("\"(mod,A)\"", ExtendedAAResultsEdit.csvQuote("(mod,A)"));
    assertEquals("\"(mod\"\"A)\"", ExtendedAAResultsEdit.csvQuote("(mod\"A)"));
  }

  @Test
  public void mapLocalizedPeptideKeepsEveryProbability() {
    // P4 7..12 CXDEFK: X at 8 is (modA); a probability on the X itself is kept behind the name
    assertEquals("C(0.2000)(modA)(0.8000)DEFK",
        ExtendedAAResultsEdit.mapLocalizedPeptide("C(0.2000)X(0.8000)DEFK", p4, 6));
    assertEquals("NA", ExtendedAAResultsEdit.mapLocalizedPeptide("NA", p4, 6));
    // P5's genuine unknown X (position 2) has no name and stays
    assertEquals("MXK(0.5000)", ExtendedAAResultsEdit.mapLocalizedPeptide("MXK(0.5000)", p5, 0));
  }

  @Test
  public void alreadyEditedGuardSkipsSecondRun() throws IOException {
    String[] header = {"Peptide", "Prev AA", "Next AA", "Start", "End", "Assigned Modifications",
        "Protein"};
    String[] r1 = {"CXDEFK", "X", "P", "7", "12", "1C(57.0215),2X(71.0371)", P4_PROT};
    Path file = writeTsv("peptide.tsv", header, r1);

    Result first = ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.STD);
    assertFalse(first.skipped);
    byte[] afterFirst = Files.readAllBytes(file);

    Result second = ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.STD);
    assertTrue(second.skipped);
    assertArrayEquals("guard must leave the file byte-identical", afterFirst, Files.readAllBytes(file));
  }

  @Test
  public void preservesCrlfAndTrailingNewline() throws IOException {
    String content = "Peptide\tStart\tEnd\tProtein\r\nCXDEFK\t7\t12\t" + P4_PROT + "\r\n";
    Path file = tmpDir().resolve("peptide.tsv");
    Files.write(file, content.getBytes(StandardCharsets.UTF_8));
    ExtendedAAResultsEdit.editFile(file, file, fasta, Kind.STD);
    assertEquals("Peptide\tStart\tEnd\tProtein\r\nC(modA)DEFK\t7\t12\t" + P4_PROT + "\r\n",
        read(file));
  }

  @Test
  public void editResultsWalksTreeAndOnlyTouchesKnownFiles() throws IOException {
    Path root = tmpDir();
    Path fastaPath = root.resolve("db_altAs.fas");
    Path toxPath = root.resolve("db_altAs_toX.fas");
    Files.write(fastaPath, FASTA.getBytes(StandardCharsets.UTF_8));
    Files.write(toxPath, toX(FASTA).getBytes(StandardCharsets.UTF_8));

    Path exp = Files.createDirectories(root.resolve("exp1"));
    Path pep = writeTsvAt(exp.resolve("peptide.tsv"),
        new String[]{"Peptide", "Prev AA", "Next AA", "Start", "End", "Protein"},
        new String[]{"CXDEFK", "X", "P", "7", "12", P4_PROT});
    Path tmtDir = Files.createDirectories(root.resolve("tmt-report"));
    Path site = writeTsvAt(tmtDir.resolve("ratio_single-site_MD.tsv"),
        new String[]{"Index", "Peptide", "SequenceWindow", "Start", "End", "Protein"},
        new String[]{"P4_S16", "PRTXWYQ", "TXWYQ-___", "16", "16", P4_PROT});
    // an UNRELATED file that must be left byte-identical
    Path other = writeTsvAt(root.resolve("sdrf.tsv"), new String[]{"col"}, new String[]{"XXXX"});
    byte[] otherBefore = Files.readAllBytes(other);

    ExtendedAAResultsEdit.editResults(fastaPath, toxPath, Collections.singletonList(root));

    assertEquals("C(modA)DEFK", rows(pep).get(1)[0]);
    assertEquals("T(modA)WYQ-___", rows(site).get(1)[2]);
    assertArrayEquals("unrelated file must be untouched", otherBefore, Files.readAllBytes(other));
  }

  @Test
  public void editResultsEditsFragDiaFilesInTheirFolderOnly() throws IOException {
    Path root = tmpDir();
    Path fastaPath = root.resolve("db_altAs.fas");
    Path toxPath = root.resolve("db_altAs_toX.fas");
    Files.write(fastaPath, FASTA.getBytes(StandardCharsets.UTF_8));
    Files.write(toxPath, toX(FASTA).getBytes(StandardCharsets.UTF_8));

    Path dia = Files.createDirectories(root.resolve("grp").resolve("dia-quant-output"));
    Path precursor = writeTsvAt(dia.resolve("combined_precursor.tsv"),
        FRAGDIA_PRECURSOR_HEADER, fragDiaP4Precursor());
    Path site = writeTsvAt(dia.resolve("combined_site.tsv"), FRAGDIA_SITE_HEADER,
        fragDiaP6Site());
    Path multiSite = writeTsvAt(dia.resolve("combined_multi_site.tsv"), FRAGDIA_MULTI_SITE_HEADER,
        fragDiaMultiP6None());
    // the multi-site file's name outside FragDIA's folder: never edited
    Path strayMultiSite = writeTsvAt(root.resolve("combined_multi_site.tsv"),
        FRAGDIA_MULTI_SITE_HEADER, fragDiaMultiP6None());
    // IonQuant's site file, of the same name in the results folder: never edited
    Path ionquantSite = writeTsvAt(root.resolve("combined_site.tsv"),
        new String[]{"Index", "Modification", "Gene", "Protein", "Protein ID", "Peptide",
            "Best Localization Probability", "A Intensity"},
        new String[]{"P4_X8", "X:71.0371", "FOUR", P4_PROT, "P4", "CxDEFK", "1.0", "500.0"});
    // no sequences: never edited, whatever it holds
    Path gene = writeTsvAt(dia.resolve("combined_gene.tsv"),
        new String[]{"Protein", "Indistinguishable Proteins"},
        new String[]{P4_PROT, "sp|XP1|X_HUMAN"});
    // a FragDIA name outside FragDIA's folder
    Path stray = writeTsvAt(root.resolve("combined_precursor.tsv"), FRAGDIA_PRECURSOR_HEADER,
        fragDiaP4Precursor());
    // the MSstats input, in FragDIA's folder and out of it
    String msstatsRow = P4_PROT + ",CX[71.0371]DEFK,7,12,2,NA,NA,L,A,1,run1,1";
    Path msstats = writeLines(dia.resolve("msstats.csv"), MSSTATS_HEADER, msstatsRow);
    Path strayMsstats = writeLines(root.resolve("msstats.csv"), MSSTATS_HEADER, msstatsRow);
    byte[] geneBefore = Files.readAllBytes(gene);
    byte[] strayBefore = Files.readAllBytes(stray);
    byte[] strayMsstatsBefore = Files.readAllBytes(strayMsstats);
    byte[] ionquantSiteBefore = Files.readAllBytes(ionquantSite);
    byte[] strayMultiSiteBefore = Files.readAllBytes(strayMultiSite);

    ExtendedAAResultsEdit.editResults(fastaPath, toxPath, Collections.singletonList(root));

    assertEquals("C(modA)DEFK", rows(precursor).get(1)[0]);
    assertEquals("s(modB)K", rows(site).get(1)[12]);
    assertEquals("S(modB)K", rows(multiSite).get(1)[12]);
    assertEquals("S[+79.9663](modB)K/2", rows(multiSite).get(1)[16]);
    assertArrayEquals(strayMultiSiteBefore, Files.readAllBytes(strayMultiSite));
    assertArrayEquals(ionquantSiteBefore, Files.readAllBytes(ionquantSite));
    assertEquals(P4_PROT + ",C(modA)DEFK,7,12,2,NA,NA,L,A,1,run1,1",
        read(msstats).split("\n", -1)[1]);
    assertArrayEquals(geneBefore, Files.readAllBytes(gene));
    assertArrayEquals(strayBefore, Files.readAllBytes(stray));
    assertArrayEquals(strayMsstatsBefore, Files.readAllBytes(strayMsstats));
  }

  // -------------------------------------------------------------------------------------------
  // Helpers
  // -------------------------------------------------------------------------------------------

  private static String toX(String fastaText) {
    return fastaText.replaceAll("\\([^)]+\\)", "X");
  }

  private Path tmpDir() throws IOException {
    Path d = Files.createTempDirectory("extaa-test");
    d.toFile().deleteOnExit();
    return d;
  }

  private Path writeTsv(String name, String[] header, String[]... rows) throws IOException {
    return writeTsvAt(tmpDir().resolve(name), header, rows);
  }

  private static Path writeTsvAt(Path file, String[] header, String[]... rows) throws IOException {
    StringBuilder sb = new StringBuilder();
    sb.append(String.join("\t", header)).append('\n');
    for (String[] r : rows) {
      sb.append(String.join("\t", r)).append('\n');
    }
    Files.write(file, sb.toString().getBytes(StandardCharsets.UTF_8));
    return file;
  }

  /** Writes the lines as they are, each ended with {@code \n}. */
  private static Path writeLines(Path file, String... lines) throws IOException {
    Files.write(file, (String.join("\n", lines) + "\n").getBytes(StandardCharsets.UTF_8));
    return file;
  }

  private static String read(Path file) throws IOException {
    return new String(Files.readAllBytes(file), StandardCharsets.UTF_8);
  }

  private static List<String[]> rows(Path file) throws IOException {
    List<String[]> out = new ArrayList<>();
    for (String line : read(file).split("\n", -1)) {
      if (!line.isEmpty()) {
        out.add(stripCr(line).split("\t", -1));
      }
    }
    return out;
  }

  private static String stripCr(String s) {
    return s.endsWith("\r") ? s.substring(0, s.length() - 1) : s;
  }

  private String tokensToX(String s) {
    return knownTokens.matcher(s).replaceAll("X");
  }

  private String stripTokens(String s) {
    return knownTokens.matcher(s).replaceAll("");
  }

  /**
   * Column-by-column regression check comparing original and edited file content. Verifies that the
   * only differences are the defined X -&gt; extended-AA substitutions.
   */
  private void validateColumnwise(String origContent, String editedContent) {
    String[] o = origContent.split("\n", -1);
    String[] e = editedContent.split("\n", -1);
    assertEquals("line count", o.length, e.length);
    String[] header = stripCr(o[0]).split("\t", -1);
    for (int li = 1; li < o.length; li++) {
      String ol = stripCr(o[li]);
      String el = stripCr(e[li]);
      if (ol.isEmpty() && el.isEmpty()) {
        continue;
      }
      String[] of = ol.split("\t", -1);
      String[] ef = el.split("\t", -1);
      assertEquals("field count line " + li, of.length, ef.length);
      for (int c = 0; c < header.length && c < of.length; c++) {
        String name = header[c];
        String ov = of[c];
        String ev = ef[c];
        if (PLAIN_COLS.contains(name)) {
          assertEquals(name + " round-trip line " + li, ov, tokensToX(ev));
          assertFalse(name + " leftover X line " + li, hasBareX(stripTokens(ev)));
        } else if (MARKED_COLS.contains(name)) {
          // a lowercase x (site on an extended residue) is restored to the name like an X
          assertEquals(name + " round-trip line " + li, ov.replace('x', 'X'), tokensToX(ev));
          assertFalse(name + " leftover X line " + li,
              hasBareX(stripTokens(ev).replace('x', 'X')));
        } else if (ID_COLS.contains(name)) {
          assertEquals(name + " round-trip line " + li, ov, tokensToX(ev));
        } else if (MODPEP_COLS.contains(name)) {
          assertEquals(name + " round-trip line " + li,
              MODPEP_X.matcher(ov).replaceAll("X"), tokensToX(ev));
          assertFalse(name + " leftover X line " + li, hasBareX(stripTokens(ev)));
        } else if (MOD_COLS.contains(name)) {
          String exp = ov.contains("X(") ? ExtendedAAResultsEdit.removeXMods(ov) : ov;
          assertEquals(name + " line " + li, exp, ev);
        } else if (name.equals("Localization")) {
          String exp = ov.contains("X:") ? ExtendedAAResultsEdit.removeXLocalization(ov) : ov;
          assertEquals(name + " line " + li, exp, ev);
        } else {
          assertEquals(name + " untouched line " + li, ov, ev);
        }
      }
    }
  }

  /** True if the string contains a standalone 'X' residue (padding/terminus chars excluded). */
  private static boolean hasBareX(String s) {
    return s.indexOf('X') >= 0;
  }
}
