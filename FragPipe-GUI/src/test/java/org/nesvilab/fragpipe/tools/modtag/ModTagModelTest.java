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

package org.nesvilab.fragpipe.tools.modtag;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import java.util.List;
import java.util.Map;
import org.junit.Test;
import org.nesvilab.fragpipe.cmd.CmdFragDia;
import org.nesvilab.fragpipe.cmd.CmdPtmProphetRs;
import org.nesvilab.fragpipe.tools.fragger.Mod;
import org.nesvilab.fragpipe.tools.modtag.ModTagRow.Kind;
import org.nesvilab.fragpipe.tools.ptmprophetrs.PtmModsUtils;

/**
 * The mod tag editor's rows, and the tags they make in each tool's syntax: read from what a field holds, and written
 * back.
 */
public class ModTagModelTest {

  /** Oxidation, phospho, protein N-terminal acetylation and GG, as a phospho workflow has them. */
  private static final List<Mod> VAR_MODS = List.of(new Mod(15.9949f, "M", true, 3),
      new Mod(79.96633f, "STY", true, 3), new Mod(42.0106f, "[^", true, 1), new Mod(114.04293f, "K", true, 2),
      new Mod(-17.0265f, "nQnC", false, 1), new Mod(0f, "site_06", true, 1));

  private static ModTagModel model(ModTagTool tool) {
    return model(tool, VAR_MODS, List.of(), Map.of(), List.of());
  }

  private static ModTagModel model(ModTagTool tool, List<Mod> varMods, List<Mod> offsets,
      Map<Character, Double> fixed, List<String> ptmColumns) {
    return ModTagModel.of(tool, PtmModsUtils.entries(varMods, offsets), fixed, ptmColumns, e -> null);
  }

  private static ModTagRow row(ModTagModel m, String massText) {
    return m.rows().stream().filter(r -> r.massText.equals(massText)).findFirst().orElseThrow();
  }

  /** The rows are the enabled modifications with a mass, in the order PTMProphet-rs gets them. */
  @Test
  public void theRowsAreTheModificationsPtmProphetRsIsGiven() {
    final ModTagModel m = model(ModTagTool.FRAGDIA);
    assertEquals(List.of("15.9949", "79.96633", "42.0106", "114.04293"),
        m.rows().stream().map(r -> r.massText).toList());
    assertEquals(List.of("M", "STY", "", "K"), m.rows().stream().map(ModTagRow::getSites).toList());
    assertEquals(List.of("M", "STY", "n", "K"), m.rows().stream().map(r -> r.ptmSites).toList());
    assertEquals(0, m.includedCount());
    assertEquals("", m.value());
  }

  /** A mass offset of a variable modification's mass is one row, of both; another is a row of its own. */
  @Test
  public void anOffsetOfAVariableModificationsMassIsMergedIntoIt() {
    final ModTagModel m = model(ModTagTool.PTMPROPHET_RS, List.of(new Mod(79.96633f, "ST", true, 3)),
        List.of(new Mod(79.96633f, "Y", true, 1), new Mod(203.07937f, ModTagModel.ALL_RESIDUES, true, 1)),
        Map.of(), List.of());
    assertEquals(2, m.rows().size());
    final ModTagRow phospho = m.rows().get(0);
    assertEquals(Kind.VARIABLE_AND_OFFSET, phospho.kind);
    assertEquals("STY", phospho.getSites());
    assertEquals("ST; offset Y", phospho.msfraggerSites);
    final ModTagRow hexnac = m.rows().get(1);
    assertEquals(Kind.OFFSET, hexnac.kind);
    assertEquals("any residue", hexnac.msfraggerSites);
  }

  /** FragDIA's tags: residues and the mass as MSFragger's table holds it; never a terminus. */
  @Test
  public void fragDiaTagsNameResiduesOnly() {
    final ModTagModel m = model(ModTagTool.FRAGDIA);
    m.read("STY:79.96633");
    assertTrue(row(m, "79.96633").isIncluded());
    assertEquals("STY:79.96633", m.value());

    m.setIncluded(row(m, "114.04293"), true);
    assertEquals("STY:79.96633,K:114.04293", m.value());

    final ModTagRow acetyl = row(m, "42.0106");
    assertFalse(m.isUsable(acetyl));
    m.setIncluded(acetyl, true);
    assertFalse(acetyl.isIncluded());
    assertTrue(m.whyNotUsable(acetyl).contains("terminus"));
  }

  /** A tag on fewer residues keeps them; a tag no modification has is kept as written, after the rows. */
  @Test
  public void readingKeepsTheSitesTypedAndTheTagsNoModificationHas() {
    final ModTagModel m = model(ModTagTool.FRAGDIA);
    m.read(" sT:79.9663 , C:296.1848 ,UniMod:21");
    final ModTagRow phospho = row(m, "79.96633");
    assertTrue(phospho.isIncluded());
    assertEquals("ST", phospho.getSites());
    assertTrue(phospho.sitesChanged());
    assertEquals(List.of("C:296.1848", "UniMod:21"),
        m.rows().stream().filter(r -> r.kind == Kind.FIELD).map(m::tagText).toList());
    assertEquals("ST:79.96633,C:296.1848,UniMod:21", m.value());

    // reading again starts over
    m.read("");
    assertEquals(4, m.rows().size());
    assertEquals("STY", phospho.getSites());
    assertEquals("", m.value());
  }

  /** A tag is matched to a modification on one of its residues, never to another one of its mass. */
  @Test
  public void aTagOnOtherResiduesIsNotAModificationOfItsMass() {
    final ModTagModel m = model(ModTagTool.FRAGDIA);
    m.read("K:42.0106");
    assertFalse(row(m, "42.0106").isIncluded());
    assertEquals("K:42.0106", m.value());
  }

  /** TMT-Integrator's tags: one per residue, 4 decimals, the fixed mass on the residue added; none when empty. */
  @Test
  public void tmtIntegratorTagsAddTheFixedMassOnTheirResidue() {
    final Map<Character, Double> fixed = ModTagModel.fixedMassesByResidue(List.of(
        new Mod(57.02146f, "C (cysteine)", true, -1), new Mod(229.16293f, "K (lysine)", true, -1),
        new Mod(229.16293f, "N-Term Peptide", true, -1), new Mod(0f, "S (serine)", true, -1)));
    assertEquals(Map.of('C', (double) 57.02146f, 'K', (double) 229.16293f), fixed);

    final ModTagModel m = model(ModTagTool.TMT_INTEGRATOR, VAR_MODS, List.of(), fixed, List.of());
    assertEquals("none", m.value());
    m.read("S(79.9663),T(79.9663)");
    assertEquals("ST", row(m, "79.96633").getSites());
    assertEquals("S(79.9663),T(79.9663)", m.value());

    m.setSites(row(m, "79.96633"), "STY");
    m.setIncluded(row(m, "114.04293"), true);
    assertEquals("S(79.9663),T(79.9663),Y(79.9663),K(343.2059)", m.value());

    // a tag of the mass without the fixed one names no modification of the MSFragger tab: it is kept
    m.read("K(343.2059),K(114.0429)");
    assertTrue(row(m, "114.04293").isIncluded());
    assertEquals("K(343.2059),K(114.0429)", m.value());

    m.read("N-glyco");
    assertEquals(0, m.rows().stream().filter(r -> r.isFromMsfragger() && r.isIncluded()).count());
    assertEquals("N-glyco", m.value());

    m.read("none");
    assertEquals("none", m.value());
  }

  /** The --mods PTMProphet-rs gets by default is read back as it is: every row, with its sites and termini. */
  @Test
  public void ptmProphetRsReadsItsDefaultModsBackAsTheyAre() {
    final List<Mod> offsets = List.of(new Mod(15.9949f, "W", true, 1), new Mod(0.984f, "NQ", true, 1));
    final String mods = PtmModsUtils.modsOption(VAR_MODS, offsets);
    final ModTagModel m = model(ModTagTool.PTMPROPHET_RS, VAR_MODS, offsets, Map.of(), List.of());
    m.read(mods);
    assertEquals(m.rows().size(), m.includedCount());
    assertEquals(mods, m.value());

    final ModTagRow acetyl = row(m, "42.0106");
    assertEquals("n", acetyl.getSites());
    assertTrue(m.isUsable(acetyl));
    assertEquals("", m.setSites(acetyl, "nK"));
    assertEquals("nK:42.0106", m.tagText(acetyl));
  }

  /** --mods in a command line: read, replaced where it is, or added at the end. */
  @Test
  public void theModsOfAPtmProphetRsCommandLine() {
    final String cmd = "--no-stack --static --mods STY:79.966331,M:15.9949 --min-prob 0.5";
    assertEquals("STY:79.966331,M:15.9949", ModTagModel.modsOf(cmd));
    assertEquals("--no-stack --static --mods K:114.04293 --min-prob 0.5", ModTagModel.withMods(cmd, "K:114.04293"));
    assertEquals("--em 1 --mods=K:114.04293", ModTagModel.withMods("--em 1 --mods=M:15.9949", "K:114.04293"));
    assertEquals("--em 1 --mods K:114.04293", ModTagModel.withMods("--em  1", "K:114.04293"));
    assertEquals("--mods K:114.04293 --em 1", ModTagModel.withMods("--mods --em 1", "K:114.04293"));
    assertEquals("", ModTagModel.modsOf("--em 1"));
    assertEquals("", ModTagModel.modsOf(null));
  }

  /**
   * FragReporter's tags are the names of PTMProphet-rs's columns, which it finds by them: the modifications of one
   * mass share one, with all their residues; a column of the command line in use wins.
   */
  @Test
  public void fragReporterTagsAreThePtmProphetRsColumns() {
    final List<Mod> varMods = List.of(new Mod(15.9949f, "M", true, 3), new Mod(15.9949f, "W", true, 1),
        new Mod(79.96633f, "STY", true, 3));
    final ModTagModel m = model(ModTagTool.FRAGREPORTER_SKYLINE, varMods, List.of(), Map.of(), List.of());
    final List<String> columns = CmdPtmProphetRs.localizationColumns(
        "--mods " + PtmModsUtils.modsOption(varMods, List.of()));
    assertEquals(columns.get(0), m.tagText(m.rows().get(0)));
    assertEquals("WM:15.9949", m.tagText(m.rows().get(0)));
    assertEquals("WM:15.9949", m.tagText(m.rows().get(1)));
    assertFalse(ModTagTool.FRAGREPORTER_SKYLINE.sitesEditable());

    m.read("M:15.9949");
    assertTrue(m.rows().get(0).isIncluded());
    assertTrue(m.rows().get(1).isIncluded());
    assertEquals("WM:15.9949", m.value());

    final ModTagModel overridden = model(ModTagTool.FRAGREPORTER_DIANN, varMods, List.of(), Map.of(),
        List.of("STY:79.9663", "M:15.9949"));
    assertEquals("STY:79.9663", overridden.tagText(overridden.rows().get(2)));
    assertEquals("M:15.9949", overridden.tagText(overridden.rows().get(0)));
  }

  /** Every tag the editor writes for FragDIA is one FragDIA accepts. */
  @Test
  public void fragDiaAcceptsTheTagsWritten() throws Exception {
    final ModTagModel m = model(ModTagTool.FRAGDIA);
    m.rows().forEach(r -> m.setIncluded(r, true));
    final java.lang.reflect.Method check = CmdFragDia.class.getDeclaredMethod("modTagError", String.class);
    check.setAccessible(true);
    assertEquals("M:15.9949,STY:79.96633,K:114.04293", m.value());
    assertNull(check.invoke(null, m.value()));
  }

  /** Sites as typed: residues in upper case, each once, termini only where the syntax has them. */
  @Test
  public void sitesAreNormalizedAsTheSyntaxTakesThem() {
    assertEquals(new ModTagModel.Sites("STY", ""), ModTagModel.normalizeSites("s t,y", false));
    assertEquals(new ModTagModel.Sites("nSTY", "^"), ModTagModel.normalizeSites("n^STYS", true));
    assertEquals(new ModTagModel.Sites("STY", "nc"), ModTagModel.normalizeSites("nSTYc", false));
    assertEquals(new ModTagModel.Sites("", "1[]"), ModTagModel.normalizeSites("1[]", true));

    final ModTagModel m = model(ModTagTool.FRAGDIA);
    final ModTagRow phospho = row(m, "79.96633");
    m.setIncluded(phospho, true);
    assertEquals("n", m.setSites(phospho, "n"));
    assertFalse(phospho.isIncluded());
    m.resetSites(phospho);
    assertEquals("STY", phospho.getSites());
  }

  /** The filter finds rows on any of its sites and within its mass range; with neither, none. */
  @Test
  public void theFilterFindsRowsBySitesAndMass() {
    final ModTagModel m = model(ModTagTool.FRAGDIA);
    final ModTagRow phospho = row(m, "79.96633");
    final ModTagRow acetyl = row(m, "42.0106");
    assertTrue(ModTagModel.matches(phospho, "YK", null, null));
    assertFalse(ModTagModel.matches(phospho, "K", null, null));
    assertTrue(ModTagModel.matches(acetyl, "n", null, null));
    assertTrue(ModTagModel.matches(phospho, "", 79.9, 80.0));
    assertFalse(ModTagModel.matches(phospho, "", 80.0, null));
    assertTrue(ModTagModel.matches(phospho, "", null, 79.97));
    assertFalse(ModTagModel.matches(phospho, "", null, 79.9));
    assertTrue(ModTagModel.matches(phospho, "S", 50.0, null));
    assertFalse(ModTagModel.matches(phospho, "", null, null));
  }

  /**
   * Philosopher's Common list: one residue:mass per site, the termini as n and c, the mass to 4 decimals; a row is in it
   * on all of its sites, which cannot be changed.
   */
  @Test
  public void philosophersListNamesEachSiteWithFourDecimals() {
    final ModTagModel m = model(ModTagTool.PHILOSOPHER_GROUP_FDR, VAR_MODS,
        List.of(new Mod(-18.0106f, "c^", true, 1)), Map.of(), List.of());
    assertFalse(ModTagTool.PHILOSOPHER_GROUP_FDR.sitesEditable());
    assertTrue(ModTagTool.PHILOSOPHER_GROUP_FDR.allowsTermini());
    assertEquals("", m.value());
    m.setIncluded(row(m, "79.96633"), true);
    m.setIncluded(row(m, "42.0106"), true);
    m.setIncluded(row(m, "-18.0106"), true);
    assertEquals("S:79.9663,T:79.9663,Y:79.9663,n:42.0106,c:-18.0106", m.value());
    assertEquals("M:15.9949", m.tagText(row(m, "15.9949")));
  }

  /**
   * Reading the list: a site names the closest row on it within 0.01 Da, which is Common on the sites the list names
   * and Rare on its others; n is the N-terminus, never asparagine; a part no row matches is kept as written.
   */
  @Test
  public void readingPhilosophersListPutsEachRowInOnTheSitesItNames() {
    final ModTagModel m = model(ModTagTool.PHILOSOPHER_GROUP_FDR,
        List.of(new Mod(15.9949f, "M", true, 3), new Mod(79.96633f, "STY", true, 3), new Mod(0.984016f, "NQ", true, 2),
            new Mod(42.0106f, "n^", true, 1)), List.of(), Map.of(), List.of());
    m.read("M:15.9949,S:79.9663,n:0.9840,K:114.0429");
    assertTrue(row(m, "15.9949").isIncluded());
    final ModTagRow phospho = row(m, "79.96633");
    assertEquals("Common on S only", "S", m.includedSites(phospho));
    assertEquals("TY", m.excludedSites(phospho));
    assertFalse("n is not asparagine", row(m, "0.984016").isIncluded());
    assertFalse(row(m, "42.0106").isIncluded());
    assertEquals(List.of("n:0.9840", "K:114.0429"), m.rows().stream().filter(r -> !r.isFromMsfragger())
        .map(r -> m.tagText(r)).toList());
    assertEquals("M:15.9949,S:79.9663,n:0.9840,K:114.0429", m.value());

    m.read("N:0.9840,n:42.0106,Y:79.9663,S:79.9663");
    assertEquals("N", m.includedSites(row(m, "0.984016")));
    assertTrue(row(m, "42.0106").isIncluded());
    assertFalse(row(m, "15.9949").isIncluded());
    assertEquals("the sites in the row's order", "SY", m.includedSites(phospho));
    assertEquals("S:79.9663,Y:79.9663,N:0.9840,n:42.0106", m.value());
  }

  /**
   * A row can be in Philosopher's list on some of its sites: they go in, in the row's order, and the others stay out;
   * with none, the row goes out with all its sites back. A site the row is not on is not added.
   */
  @Test
  public void aRowGoesInOnSomeOfItsSites() {
    final ModTagModel m = model(ModTagTool.PHILOSOPHER_GROUP_FDR, List.of(new Mod(15.9949f, "MW", true, 3)),
        List.of(), Map.of(), List.of());
    final ModTagRow oxidation = m.rows().get(0);
    assertEquals("", m.includedSites(oxidation));
    assertEquals("MW", m.excludedSites(oxidation));

    m.setIncludedSites(oxidation, "M");
    assertTrue(oxidation.isIncluded());
    assertEquals("M", m.includedSites(oxidation));
    assertEquals("W", m.excludedSites(oxidation));
    assertEquals("M:15.9949", m.value());

    m.setIncludedSites(oxidation, "WMK");
    assertEquals("MW", m.includedSites(oxidation));
    assertEquals("", m.excludedSites(oxidation));
    assertEquals("M:15.9949,W:15.9949", m.value());

    m.setIncludedSites(oxidation, "K");
    assertFalse(oxidation.isIncluded());
    assertEquals("MW", oxidation.getSites());
    assertEquals("", m.value());
  }

  /** A row with no residue or terminus cannot be in Philosopher's list. */
  @Test
  public void aRowWithoutSitesCannotBeInPhilosophersList() {
    final ModTagModel m = model(ModTagTool.PHILOSOPHER_GROUP_FDR, List.of(new Mod(42.0106f, "n", true, 1)),
        List.of(), Map.of(), List.of());
    final ModTagRow row = m.rows().get(0);
    assertFalse(m.isUsable(row));
    m.setIncluded(row, true);
    assertFalse(row.isIncluded());
    assertTrue(m.whyNotUsable(row).contains("Philosopher"));
  }
}
