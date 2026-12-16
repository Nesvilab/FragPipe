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

package org.nesvilab.fragpipe.tools.tmtintegrator;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.fragpipe.tools.tmtintegrator.QuantLabel.HYPERPLEX_PROBE_MASSES;
import static org.nesvilab.fragpipe.tools.tmtintegrator.QuantLabel.labelModMap;

import com.google.common.base.Joiner;
import java.util.Arrays;
import java.util.Collection;
import java.util.List;
import java.util.Set;
import java.util.stream.Collectors;
import org.junit.Test;

public class QuantLabelTest {

  /**
   * A hyperplexing PSM carries the cysteine probe, which has the TMT tag built in, instead of 229.1629 or 304.2071, so
   * TMT-Integrator with allow_unlabeled=false drops it unless label_masses lists the probe masses.
   */
  @Test
  public void everyTmtLabelAcceptsTheHyperplexProbes() {
    for (String name : List.of("TMT-0", "TMT-2", "TMT-6", "TMT-10", "TMT-11", "TMT-16", "TMT-18", "TMT-35")) {
      assertTrue(name, labelModMap.get(name).containsAll(HYPERPLEX_PROBE_MASSES));
    }
    assertEquals(Set.of(304.2071f, 826.535f, 831.5455f, 836.5559f), labelModMap.get("TMT-35"));
    assertEquals(Set.of(229.162932f, 826.535f, 831.5455f, 836.5559f), labelModMap.get("TMT-11"));
    assertEquals(Set.of(295.1896f, 224.152478f, 826.535f, 831.5455f, 836.5559f), labelModMap.get("TMT-0"));
  }

  @Test
  public void otherLabelsDoNotAcceptTheHyperplexProbes() {
    for (String name : List.of("iodoTMT-6", "iTRAQ-4", "iTRAQ-8", "sCLIP-6", "IBT-16", "DeAla-13")) {
      assertEquals(name, 1, labelModMap.get(name).size());
    }
    for (String name : List.of("iodoTMT-6", "iTRAQ-4", "iTRAQ-8", "sCLIP-6", "IBT-16", "DeAla-13", "Trp-2")) {
      assertFalse(name, labelModMap.get(name).stream().anyMatch(HYPERPLEX_PROBE_MASSES::contains));
    }
  }

  /**
   * IonQuant accepts a Trp-2 PSM if a modification mass starts with 875, 887, or 797.4, and a DeAla-13 PSM if one starts
   * with 203.1. TMT-Integrator accepts a mass within 0.1 Da of a label mass, so it has to accept the same ranges.
   */
  @Test
  public void trp2AndDeAla13CoverTheIonQuantLabelMasses() {
    for (float mass : new float[]{875.3903f, 887.0f, 887.2f, 887.4f, 887.4306f, 887.6f, 887.8f, 887.9999f, 797.457f}) {
      assertTrue(String.valueOf(mass), matches(mass, labelModMap.get("Trp-2")));
    }
    assertFalse(matches(869.3702f, labelModMap.get("Trp-2")));
    for (float mass : new float[]{203.1f, 203.15f, 203.1999f}) {
      assertTrue(String.valueOf(mass), matches(mass, labelModMap.get("DeAla-13")));
    }
  }

  @Test
  public void dileuHasNoLabelMasses() {
    assertFalse(labelModMap.containsKey("DiLeu-12"));
    assertFalse(labelModMap.containsKey("DiLeu-1"));
  }

  private static boolean matches(float mass, Collection<Float> labelMasses) { // Same as TMT-Integrator's Utils.matchMass with a tolerance of 0.1 Da.
    return labelMasses.stream().anyMatch(m -> Math.abs(mass - m) < 0.1f);
  }

  /**
   * TmtiPanel joins the masses with "," and TMT-Integrator splits them on "," and parses each with Float.parseFloat.
   */
  @Test
  public void labelMassesRoundTripThroughTheConfigString() {
    String labelMasses = Joiner.on(",").join(labelModMap.get("TMT-35"));
    Set<Float> parsed = Arrays.stream(labelMasses.split(",")).map(Float::parseFloat).collect(Collectors.toSet());
    assertEquals(labelModMap.get("TMT-35"), parsed);
    assertTrue(labelMasses, labelMasses.contains("826.535") && labelMasses.contains("831.5455") && labelMasses.contains("836.5559"));
  }
}
