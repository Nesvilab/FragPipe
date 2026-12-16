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

package org.nesvilab.fragpipe.tools.fragger;

import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import org.junit.Test;

/**
 * Whether a search's settings put intact-peptide Y ions into the empirical spectral library
 * FragSpecLib builds, which decides whether DIA-NN is warned about it. The detailed offset
 * lists are the ones shipped workflows use, written the way they reach the params file: the
 * detailed offsets alone. MSFragger searches Y ions for every offset with peptide remainders,
 * whatever the fragment ion series says.
 */
public class MsfraggerParamsYIonSearchTest {

  private static final String GLYCO_N_OFFSETS = "0.0000(aa=);892.3172(aa={N[^P][ST]}_d=204.08665,366.13947_p=0.0,203.07937,406.15874)";
  private static final String GLYCO_O_OFFSETS = "0.0000(aa=);203.07937(aa=ST_d=204.08665_p=0.0,203.07937_f=0)";
  private static final String FRAGMENT_REMAINDERS_ONLY = "0.0000(aa=);79.96633(aa=STY_f=-18.01056)";

  private static MsfraggerParams params(String ionSeries, String offsets) {
    final MsfraggerParams p = new MsfraggerParams();
    p.setFragmentIonSeries(ionSeries);
    p.getProps().setProp(MsfraggerParams.PROP_mass_offsets_detailed, offsets);
    return p;
  }

  private static MsfraggerParams openWindow(MsfraggerParams p) {
    p.getProps().setProp(MsfraggerParams.PROP_precursor_mass_units, "0");
    p.getProps().setProp(MsfraggerParams.PROP_precursor_mass_lower, "-200");
    p.getProps().setProp(MsfraggerParams.PROP_precursor_mass_upper, "4000");
    return p;
  }

  @Test
  public void aSearchWithoutOffsetsHasNoYIons() {
    assertFalse(new MsfraggerParams().isYIonSearch());
    assertFalse(params("b,y,Y", "0.0000(aa=)").isYIonSearch());
  }

  @Test
  public void peptideRemaindersAreSearchedAsYIons() {
    // with or without Y in the ion series
    assertTrue(params("b,y", GLYCO_O_OFFSETS).isYIonSearch());
    assertTrue(params("b,y,Y", GLYCO_N_OFFSETS).isYIonSearch());
    assertFalse(params("b,y,Y", FRAGMENT_REMAINDERS_ONLY).isYIonSearch());
  }

  @Test
  public void theZeroOffsetsRemaindersCountOnlyInOpenSearches() {
    final String zero = "0.00000(aa={N[^P][ST]}_d=204.08665_p=0.00000,203.07937_f=203.07937)";
    assertFalse(params("b,y", zero).isYIonSearch());
    assertFalse(params("b,y", zero).hasSearchedFragmentRemainders());
    assertTrue(openWindow(params("b,y", zero)).isYIonSearch());
    assertTrue(openWindow(params("b,y", zero)).hasSearchedFragmentRemainders());
  }
}
