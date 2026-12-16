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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import java.io.Reader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import java.util.stream.Collectors;
import org.junit.Test;
import org.nesvilab.fragpipe.tools.fragger.CommonMassOffsets.Entry;
import org.nesvilab.fragpipe.util.MassOffsetUtils;
import org.nesvilab.fragpipe.util.MassOffsetUtils.MassOffset;

public class CommonMassOffsetsTest {

  private static final Map<Character, Double> CAM = Collections.singletonMap('C', 57.02146);
  private static final Map<Character, Double> NONE = Collections.emptyMap();

  private static Properties workflow() throws Exception {
    Properties p = new Properties();
    try (Reader r = Files.newBufferedReader(Paths.get("..", "workflows", CommonMassOffsets.WORKFLOW + ".workflow"), StandardCharsets.UTF_8)) {
      p.load(r);
    }
    return p;
  }

  private static Entry byName(String name) {
    return CommonMassOffsets.ALL.stream().filter(e -> e.name.equals(name)).findFirst().orElseThrow(IllegalArgumentException::new);
  }

  /** Same mass, sites in any order, and ions (to 5 decimals, as written) */
  private static void assertSameOffset(String message, MassOffset expected, MassOffset actual) {
    assertTrue(message + ": " + expected + " vs " + actual, CommonMassOffsets.isSame(expected, actual));
    assertEquals(message, MassOffsetUtils.floatArrToString(expected.diagnosticIons), MassOffsetUtils.floatArrToString(actual.diagnosticIons));
    assertEquals(message, MassOffsetUtils.floatArrToString(expected.peptideRemainderIons), MassOffsetUtils.floatArrToString(actual.peptideRemainderIons));
    assertEquals(message, MassOffsetUtils.floatArrToString(expected.fragmentRemainderIons), MassOffsetUtils.floatArrToString(actual.fragmentRemainderIons));
  }

  @Test
  public void theOffsetsAreThoseOfTheWorkflow() throws Exception {
    Properties p = workflow();
    assertEquals("false", p.getProperty(LegacyMassOffsets.WORKFLOW_KEY_ADJUST));
    assertEquals(CommonMassOffsets.WORKFLOW_FIXED_MODS, MassOffsetSearch.residueFixedMods(p.getProperty("msfragger.table.fix-mods")));

    List<String> inWorkflow = MassOffsetUtils.parseList(p.getProperty("msfragger." + MsfraggerParams.PROP_mass_offsets_detailed))
        .stream().filter(o -> !o.isZero()).map(MassOffset::toString).sorted().collect(Collectors.toList());
    for (String leftOut : CommonMassOffsets.LEFT_OUT) {
      assertTrue(leftOut, inWorkflow.remove(leftOut));
    }
    List<String> common = CommonMassOffsets.ALL.stream().map(e -> e.searched.toString()).sorted().collect(Collectors.toList());
    assertEquals(inWorkflow, common);
  }

  @Test
  public void namesAreUniqueAndSorted() {
    List<String> names = CommonMassOffsets.ALL.stream().map(e -> e.name).collect(Collectors.toList());
    assertEquals(names.size(), new HashSet<>(names).size());
    List<String> sorted = new ArrayList<>(names);
    sorted.sort(String.CASE_INSENSITIVE_ORDER);
    assertEquals(sorted, names);
  }

  @Test
  public void searchedAsInTheWorkflowWhenAdjusting() {
    for (Entry e : CommonMassOffsets.ALL) {
      List<MassOffset> entered = CommonMassOffsets.toEnter(e, true, CAM);
      List<MassOffset> searched = MassOffsetSearch.of(entered, true, CAM, false).getSearched().stream()
          .filter(o -> !o.isZero()).collect(Collectors.toList());
      List<MassOffset> merged = CommonMassOffsets.merge(searched);
      assertEquals(e.name, 1, merged.size());
      assertSameOffset(e.name, e.searched, merged.get(0));
    }
  }

  @Test
  public void enteredAsInTheWorkflowWhenNotAdjusting() {
    for (Entry e : CommonMassOffsets.ALL) {
      List<MassOffset> entered = CommonMassOffsets.toEnter(e, false, CAM);
      assertEquals(e.name, 1, entered.size());
      assertSameOffset(e.name, e.searched, entered.get(0));
    }
  }

  @Test
  public void offsetsOnCAreFullModificationsOfUnmodifiedC() {
    Entry oxidation = byName("Oxidation (C)");
    assertEquals("-41.0265 on C", MassOffsetUtils.formatMass(oxidation.searched.mass) + " on " + oxidation.searched.allowedResidues);
    List<MassOffset> full = CommonMassOffsets.toEnter(oxidation, true, CAM);
    assertEquals(1, full.size());
    // the workflow's offsets on C are shifts from carbamidomethyl C to 4 decimals: 15.99496, not 15.9949
    assertEquals(15.99496, full.get(0).mass, 1e-6);
    // with no fixed modification on C, the full modification is searched with or without adjusting
    assertEquals(15.99496, CommonMassOffsets.toEnter(oxidation, false, NONE).get(0).mass, 1e-6);

    Entry deamidation = byName("Deamidation (NQ) / carboxymethyl (C)");
    List<MassOffset> split = CommonMassOffsets.toEnter(deamidation, true, CAM);
    assertEquals(2, split.size());
    assertEquals("NQ", split.get(0).allowedResidues);
    assertEquals(0.984, split.get(0).mass, 1e-5);
    assertEquals("C", split.get(1).allowedResidues);
    assertEquals(58.00546, split.get(1).mass, 1e-5);
    assertEquals("0.984 on NQ; 58.00546 on C", deamidation.definition());

    // terminal sites are not adjusted: nC stays with the rest
    Entry ammonia = byName("Ammonia loss (N-term Q/C, QTS)");
    assertEquals(1, ammonia.full.size());
    assertEquals("nQnCQTS", ammonia.full.get(0).allowedResidues);
  }

  @Test
  public void adpRibosylationOfCIsThatOfOtherResidues() {
    // the workflow's offset on C is a shift from carbamidomethyl C, remainders included: as full modifications of
    // unmodified C they are those of the other residues
    MassOffset c = byName("ADP-ribosylation (C)").full.get(0);
    MassOffset others = byName("ADP-ribosylation (DKETSNRH)").full.get(0);
    assertEquals(others.mass, c.mass, 1e-4);
    assertEquals(MassOffsetUtils.floatArrToString(others.peptideRemainderIons), MassOffsetUtils.floatArrToString(c.peptideRemainderIons));
    assertEquals(MassOffsetUtils.floatArrToString(others.fragmentRemainderIons), MassOffsetUtils.floatArrToString(c.fragmentRemainderIons));
    // diagnostic ions are m/z values: not shifted
    assertEquals(MassOffsetUtils.floatArrToString(others.diagnosticIons), MassOffsetUtils.floatArrToString(c.diagnosticIons));
    assertTrue(byName("ADP-ribosylation (C)").definition().endsWith("labile (with diagnostic or remainder ions)"));
  }

  @Test
  public void anOffsetAlreadyEnteredIsNotAddedAgain() {
    Entry deamidation = byName("Deamidation (NQ) / carboxymethyl (C)");
    List<MassOffset> current = new ArrayList<>(List.of(new MassOffset(0), new MassOffset(0.984, "QN", null, null, null)));
    List<MassOffset> missing = CommonMassOffsets.missing(current, CommonMassOffsets.toEnter(deamidation, true, CAM));
    assertEquals(1, missing.size());
    assertEquals("C", missing.get(0).allowedResidues);
    current.addAll(missing);
    assertTrue(CommonMassOffsets.missing(current, CommonMassOffsets.toEnter(deamidation, true, CAM)).isEmpty());
    // a different mass on the same sites is a different offset
    assertFalse(CommonMassOffsets.missing(current, List.of(new MassOffset(0.985, "NQ", null, null, null))).isEmpty());
  }
}
