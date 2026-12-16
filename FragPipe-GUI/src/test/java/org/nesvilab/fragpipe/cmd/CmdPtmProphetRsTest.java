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

import static org.junit.Assert.assertEquals;

import java.util.Arrays;
import java.util.List;
import org.junit.Test;
import org.nesvilab.fragpipe.tools.fragger.Mod;
import org.nesvilab.fragpipe.tools.ptmprophetrs.PtmModsUtils;

/**
 * The localization columns psm.tsv can have when PTMProphet-rs runs with the options the PTM site
 * localization panel gives it: one per modification of its {@code --mods}, labelled as
 * PTMProphet-rs labels it and headed as Philosopher heads it, and the {@code --mods} the panel makes
 * of the MSFragger tab.
 */
public class CmdPtmProphetRsTest {

  /** The panel's default options. */
  private static final String DEFAULTS =
      "--no-stack --static --frag-ppm-tol 10 --em 1 --n-ions b --mods STY:79.966331,M:15.9949 --min-prob 0.5";

  /**
   * Each modification of --mods, in its order, residues and mass as written, but a label with
   * STY:79.966331 in it, which Philosopher heads STY:79.9663.
   */
  @Test
  public void eachModificationOfModsIsAColumn() {
    assertEquals(List.of("STY:79.9663", "M:15.9949"), CmdPtmProphetRs.localizationColumns(DEFAULTS));
    assertEquals(List.of("STY:79.9663", "STY:79.96633"),
        CmdPtmProphetRs.localizationColumns("--mods STY:79.966331,H:79.966331,STY:79.96633"));
    assertEquals(List.of("M:15.9949", "n:42.0106"),
        CmdPtmProphetRs.localizationColumns("--static --mods=M:15.9949,n:42.0106 --min-prob 0.5"));
  }

  /**
   * Entries whose masses are written alike are one modification, the residues of the later ones
   * first, as PTMProphet-rs reads them; masses written differently stay apart, however close.
   */
  @Test
  public void entriesWithOneMassAsWrittenAreOneColumn() {
    assertEquals(List.of("M:15.9949", "Kn:42.0106"),
        CmdPtmProphetRs.localizationColumns("--mods M:15.9949,n:42.0106,K:42.0106"));
    assertEquals(List.of("M:15.9949", "C:15.99490"),
        CmdPtmProphetRs.localizationColumns("--mods M:15.9949,C:15.99490"));
  }

  /**
   * No --mods, an empty one as when the MSFragger tab has no variable modification, or entries
   * PTMProphet-rs refuses give no column.
   */
  @Test
  public void noModificationGivesNoColumn() {
    assertEquals(List.of(), CmdPtmProphetRs.localizationColumns(null));
    assertEquals(List.of(), CmdPtmProphetRs.localizationColumns("--static --min-prob 0.5"));
    assertEquals(List.of(), CmdPtmProphetRs.localizationColumns("--static --mods  --min-prob 0.5"));
    assertEquals(List.of(), CmdPtmProphetRs.localizationColumns("--static --mods"));
    assertEquals(List.of("M:15.9949"),
        CmdPtmProphetRs.localizationColumns("--mods STY:79.966331:97.9769,M:15.9949,STY"));
  }

  /**
   * A --cleavage-block typed in the options is dropped with its value, in either form: the panel's
   * combo gives it, as --threads and --filelist are given by the command.
   */
  @Test
  public void aTypedCleavageBlockIsDropped() {
    assertEquals(List.of("--static", "--min-prob", "0.5"),
        CmdPtmProphetRs.parsePtmProphetRsOpts("--static --cleavage-block soft --min-prob 0.5"));
    assertEquals(List.of("--static", "--min-prob", "0.5"),
        CmdPtmProphetRs.parsePtmProphetRsOpts("--static --cleavage-block=off --threads 4 --min-prob 0.5"));
    assertEquals(List.of("--static"), CmdPtmProphetRs.parsePtmProphetRsOpts("--static --cleavage-block"));
  }

  /**
   * The panel's --mods: the enabled variable modifications with a mass, terminal sites as n and c
   * and an empty site as every residue, then each mass offset, merged into a variable modification
   * of the same mass. Masses are written as floats are.
   */
  @Test
  public void theModsOfTheMsfraggerTab() {
    final List<Mod> varMods = List.of(new Mod(15.9949f, "M", true, 3), new Mod(42.0106f, "[^", true, 1),
        new Mod(79.96633f, "STY", false, 3), new Mod(0f, "site_04", true, 1), new Mod(-17.0265f, "nQ", true, 1));
    assertEquals("M:15.9949,n:42.0106,Q:-17.0265", PtmModsUtils.modsOption(varMods, List.of()));
    assertEquals("n:42.0106,Q:-17.0265,MC:15.9949,K:114.04293", PtmModsUtils.modsOption(varMods,
        List.of(new Mod(15.9949f, "C", true, 1), new Mod(114.04293f, "K", true, 1))));
  }

  /**
   * Where several variable modifications have an offset's mass, the offset joins the one with its sites, else
   * one sharing a site, else the first. The citrullination workflow's offset on R joins citrullination on R,
   * not deamidation on NQ, which made {@code R:0.984016,NQR:0.984016}: R twice, deamidation and
   * citrullination one modification.
   */
  @Test
  public void anOffsetJoinsTheModificationOfItsMassWithItsSites() {
    final List<Mod> varMods = List.of(new Mod(15.9949f, "M", true, 3), new Mod(42.0106f, "[^", true, 1),
        new Mod(0.984016f, "NQ", true, 2), new Mod(0.984016f, "R", true, 2));
    final List<Mod> citOffset = List.of(new Mod(0.98402f, "R", true, 1));
    assertEquals("M:15.9949,n:42.0106,NQ:0.984016,R:0.984016", PtmModsUtils.modsOption(varMods, citOffset));
    assertEquals(Arrays.asList(null, null, null, "R"),
        PtmModsUtils.entries(varMods, citOffset).stream().map(PtmModsUtils.Entry::offsetSites).toList());
    // one sharing a site, then the first of its mass
    assertEquals("M:15.9949,n:42.0106,NQ:0.984016,RS:0.984016",
        PtmModsUtils.modsOption(varMods, List.of(new Mod(0.98402f, "RS", true, 1))));
    assertEquals("M:15.9949,n:42.0106,R:0.984016,NQK:0.984016",
        PtmModsUtils.modsOption(varMods, List.of(new Mod(0.98402f, "K", true, 1))));
  }
}
