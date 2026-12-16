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

package org.nesvilab.fragpipe.tools.msbooster;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertTrue;

import java.util.Arrays;
import java.util.LinkedHashSet;
import java.util.Map;
import java.util.Set;
import org.junit.Test;

/**
 * Every model the Koina box offers has a text in {@link MSBoosterPanel#KOINA_MODEL_MODS} saying what
 * it does with mods, and the map names no model the box does not offer. A model added to a combo
 * without its text would show only the shared sentence, so the user would not learn which of the
 * search's mods reach the prediction.
 */
public class KoinaModelModsTest {

  @Test
  public void everyOfferedModelHasItsModsText() {
    for (Map<String, String> models : Arrays.asList(
        MSBoosterPanel.RT_MODELS, MSBoosterPanel.SPECTRA_MODELS, MSBoosterPanel.IM_MODELS)) {
      for (String model : models.values()) {
        final String mods = MSBoosterPanel.KOINA_MODEL_MODS.get(model);
        assertNotNull(model + " has no KOINA_MODEL_MODS entry", mods);
        assertFalse(model + " has an empty KOINA_MODEL_MODS entry", mods.trim().isEmpty());
      }
    }
  }

  @Test
  public void namesOnlyModelsTheKoinaBoxOffers() {
    final Set<String> offered = new LinkedHashSet<>();
    offered.addAll(MSBoosterPanel.RT_MODELS.values());
    offered.addAll(MSBoosterPanel.SPECTRA_MODELS.values());
    offered.addAll(MSBoosterPanel.IM_MODELS.values());
    assertEquals(offered, MSBoosterPanel.KOINA_MODEL_MODS.keySet());
  }

  /** The texts are shown as HTML tooltips, where these characters would be read as markup. */
  @Test
  public void theTextsAreSafeAsHtml() {
    MSBoosterPanel.KOINA_MODEL_MODS.forEach((model, mods) -> {
      for (char c : new char[]{'<', '>', '&'}) {
        assertTrue(model + " text holds '" + c + "'", mods.indexOf(c) < 0);
      }
    });
  }
}
