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

import java.util.List;

/**
 * What the MSBooster panel hands the run. {@code model} is the dropdown entry, and it decides which
 * of the other fields are read: each one belongs to a single entry and is carried as the panel shows
 * it, hidden or not, so the run can ignore it unless that entry is chosen. One is not an entry's:
 * the fragmentation type, read whatever the model. The path and the URL are trimmed, and empty when
 * not filled in.
 *
 * @param model one of the {@code MSBoosterPanel.MODEL_*} entries, or
 *     {@link MSBoosterPanel#REMOVED_MODEL_DIANN} while the panel keeps a workflow's or the UI cache's
 *     request for that removed model; the run refuses it
 * @param customModelPath the zipped model, read for {@link MSBoosterPanel#MODEL_CUSTOM}
 * @param koinaUrl the Koina server, read for {@link MSBoosterPanel#MODEL_KOINA} while a Koina model is used
 *     ({@link #koinaBoxUsesKoina})
 * @param koinaRtModel MSBooster's name for the RT model, read for {@link MSBoosterPanel#MODEL_KOINA}: a Koina
 *     model, or {@link MSBoosterPanel#MODEL_FRAGCAST}
 * @param koinaSpectraModel MSBooster's name for the MS2 model, read for {@link MSBoosterPanel#MODEL_KOINA}, as
 *     {@code koinaRtModel}
 * @param koinaImModel MSBooster's name for the IM model, read for {@link MSBoosterPanel#MODEL_KOINA}, as
 *     {@code koinaRtModel}
 * @param rtSearch the search for the best RT model, read for {@link MSBoosterPanel#MODEL_KOINA}
 * @param spectraSearch the search for the best MS2 model, read for {@link MSBoosterPanel#MODEL_KOINA}
 * @param imSearch the search for the best IM model, read for {@link MSBoosterPanel#MODEL_KOINA}
 * @param fragmentationType MSBooster's {@code FragmentationType}, read whatever the model
 */
public record MSBoosterSettings(
    String model,
    String customModelPath,
    String koinaUrl,
    String koinaRtModel,
    String koinaSpectraModel,
    String koinaImModel,
    ModelSearch rtSearch,
    ModelSearch spectraSearch,
    ModelSearch imSearch,
    String fragmentationType) {

  /**
   * MSBooster's search for the best model of one property: when {@code on}, it tries each of the
   * {@code candidates} on the run's PSMs and predicts with the one that fits best, in place of the
   * model the Koina box's dropdown names.
   *
   * @param candidates MSBooster's names for the models to try, in the panel's order; the bundled
   *     {@link MSBoosterPanel#MODEL_FRAGCAST} among them runs on this machine
   */
  public record ModelSearch(boolean on, List<String> candidates) {

    /** No search: the dropdown's model predicts. */
    public static final ModelSearch OFF = new ModelSearch(false, List.of());

    public ModelSearch {
      candidates = List.copyOf(candidates);
    }

    /** Whether this search runs and tries FragCast, which then has to be usable here. */
    public boolean triesFragCast() {
      return on && candidates.contains(MSBoosterPanel.MODEL_FRAGCAST);
    }

    /** Whether this search runs and tries a Koina model, which then needs the Koina server. */
    public boolean triesKoina() {
      return on && candidates.stream().anyMatch(c -> !MSBoosterPanel.MODEL_FRAGCAST.equals(c));
    }
  }

  /**
   * Whether one property of the Koina box makes MSBooster start FragCast: the search for its best
   * model tries FragCast, or, with no search, its dropdown names it.
   */
  public static boolean usesFragCast(ModelSearch search, String model) {
    return search.on() ? search.triesFragCast() : MSBoosterPanel.MODEL_FRAGCAST.equals(model);
  }

  /**
   * Whether one property of the Koina box calls a Koina model: the search for its best model tries
   * one, or, with no search, its dropdown names one.
   */
  public static boolean usesKoina(ModelSearch search, String model) {
    return search.on() ? search.triesKoina() : !MSBoosterPanel.MODEL_FRAGCAST.equals(model);
  }

  /**
   * Whether the Koina box makes MSBooster start FragCast ({@link #usesFragCast(ModelSearch, String)}),
   * read for {@link MSBoosterPanel#MODEL_KOINA}. The IM model is used only for data that carries ion
   * mobility.
   */
  public boolean koinaBoxUsesFragCast(boolean hasIonMobility) {
    return usesFragCast(rtSearch, koinaRtModel) || usesFragCast(spectraSearch, koinaSpectraModel)
        || (hasIonMobility && usesFragCast(imSearch, koinaImModel));
  }

  /**
   * Whether the Koina box calls a Koina model ({@link #usesKoina(ModelSearch, String)}), which needs
   * the Koina server, read for {@link MSBoosterPanel#MODEL_KOINA}. The IM model is used only for data
   * that carries ion mobility.
   */
  public boolean koinaBoxUsesKoina(boolean hasIonMobility) {
    return usesKoina(rtSearch, koinaRtModel) || usesKoina(spectraSearch, koinaSpectraModel)
        || (hasIonMobility && usesKoina(imSearch, koinaImModel));
  }
}
