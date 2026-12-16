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

import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import org.junit.Test;

public class CmdMsfraggerModSitesTest {

  @Test
  public void residuesAndTerminiAreValidInEveryBuild() {
    for (boolean extendedAminoAcids : new boolean[]{false, true}) {
      assertTrue(CmdMsfragger.validVariableModSites("STY", extendedAminoAcids));
      assertTrue(CmdMsfragger.validVariableModSites("M", extendedAminoAcids));
      assertTrue(CmdMsfragger.validVariableModSites("n^", extendedAminoAcids));
      assertTrue(CmdMsfragger.validVariableModSites("[^", extendedAminoAcids));
      assertTrue(CmdMsfragger.validVariableModSites("*", extendedAminoAcids));
    }
  }

  @Test
  public void anExtendedAminoAcidSiteIsValidOnlyInABuildWithThem() {
    assertTrue(CmdMsfragger.validVariableModSites("(modA)", true));
    assertFalse(CmdMsfragger.validVariableModSites("(modA)", false));
    assertTrue(CmdMsfragger.validVariableModSites("(mod_2)", true));
    assertFalse(CmdMsfragger.validVariableModSites("(mod_2)", false));
  }

  @Test
  public void otherSitesAreInvalidInEveryBuild() {
    for (boolean extendedAminoAcids : new boolean[]{false, true}) {
      assertFalse(CmdMsfragger.validVariableModSites("", extendedAminoAcids));
      assertFalse(CmdMsfragger.validVariableModSites("sty", extendedAminoAcids));
      assertFalse(CmdMsfragger.validVariableModSites("(modA)(modB)", extendedAminoAcids));
      assertFalse(CmdMsfragger.validVariableModSites("S(modA)", extendedAminoAcids));
      assertFalse(CmdMsfragger.validVariableModSites("(mod-A)", extendedAminoAcids));
    }
  }
}
