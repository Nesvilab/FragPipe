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

package org.nesvilab.fragpipe;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import java.util.List;
import org.junit.Test;
import org.nesvilab.fragpipe.tools.fragger.Mod;
import org.nesvilab.fragpipe.tools.tmtintegrator.QuantLabel;

/**
 * A run quantifying TMT has to search the TMT tag mass in MSFragger, as a fixed or variable mod.
 */
public class FragpipeRunTmtMassTest {

  @Test
  public void tmtLabelsNeedTheirTagMass() {
    for (String label : List.of("TMT-6", "TMT-10", "TMT-11")) {
      assertEquals(label, 229.1629f, QuantLabel.TMT_SEARCH_MASSES.get(label), 0.0001f);
    }
    for (String label : List.of("TMT-16", "TMT-18", "TMT-35")) {
      assertEquals(label, 304.2071f, QuantLabel.TMT_SEARCH_MASSES.get(label), 0.0001f);
    }
    assertNull(QuantLabel.TMT_SEARCH_MASSES.get("TMT-0"));
    assertNull(QuantLabel.TMT_SEARCH_MASSES.get("iTRAQ-8"));
  }

  @Test
  public void anEnabledFixedOrVariableModWithTheTagMassIsSearched() {
    assertTrue("fixed on K", FragpipeRun.isTmtMassSearched(229.16293f, List.of(
        new Mod(57.02146f, "C (cysteine)", true, -1),
        new Mod(229.16293f, "K (lysine)", true, -1))));
    assertTrue("variable on n^", FragpipeRun.isTmtMassSearched(304.20715f, List.of(
        new Mod(15.9949f, "M", true, 3),
        new Mod(304.2071f, "n^", true, 1))));
    assertTrue("within tolerance", FragpipeRun.isTmtMassSearched(229.16293f, List.of(new Mod(229.1669f, "K (lysine)", true, -1))));
  }

  @Test
  public void aDisabledOrOtherMassModIsNotSearched() {
    assertFalse("disabled", FragpipeRun.isTmtMassSearched(229.16293f, List.of(new Mod(229.16293f, "K (lysine)", false, -1))));
    assertFalse("TMT10 mass for TMTpro", FragpipeRun.isTmtMassSearched(304.20715f, List.of(new Mod(229.16293f, "K (lysine)", true, -1))));
    assertFalse("outside tolerance", FragpipeRun.isTmtMassSearched(229.16293f, List.of(new Mod(229.1689f, "K (lysine)", true, -1))));
    assertFalse("no mods", FragpipeRun.isTmtMassSearched(229.16293f, List.of()));
  }

  @Test
  public void theEnabledModsWithTheOtherTmtMassAreFound() {
    Mod tmt10Nterm = new Mod(229.16293f, "n^", true, 1);
    List<Mod> varMods = List.of(
        new Mod(15.9949f, "M", true, 3),
        tmt10Nterm,
        new Mod(229.16293f, "S", false, 1),
        new Mod(304.20715f, "K", true, 1));
    assertEquals("TMT10 mass when TMT16 is selected", List.of(tmt10Nterm), FragpipeRun.otherTmtMassMods(304.20715f, varMods));
    assertEquals("TMTpro mass when TMT10 is selected", List.of(varMods.get(3)), FragpipeRun.otherTmtMassMods(229.16293f, varMods));
    assertTrue("only the selected TMT mass", FragpipeRun.otherTmtMassMods(304.20715f, List.of(varMods.get(3))).isEmpty());
  }
}
