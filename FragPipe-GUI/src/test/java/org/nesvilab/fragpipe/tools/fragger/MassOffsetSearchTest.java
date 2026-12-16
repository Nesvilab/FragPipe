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

import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;
import org.junit.Test;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetSearch.LabileMode;
import org.nesvilab.fragpipe.util.MassOffsetUtils;
import org.nesvilab.fragpipe.util.MassOffsetUtils.MassOffset;

/** The offsets MSFragger searches for the entered ones, and the parameters describing them */
public class MassOffsetSearchTest {

  private static final double CAM = 57.02146;

  private static Map<Character, Double> camC() {
    Map<Character, Double> m = new TreeMap<>();
    m.put('C', CAM);
    return m;
  }

  private static List<MassOffset> list(String detailed) {
    return MassOffsetUtils.parseList(detailed);
  }

  private static String searched(String detailed, boolean adjust, Map<Character, Double> fixed) {
    return MassOffsetUtils.toListString(MassOffsetSearch.of(list(detailed), adjust, fixed, false).getSearched());
  }

  private static MassOffsetSearch closed(String detailed) {
    return MassOffsetSearch.of(list(detailed), true, camC(), false);
  }

  private static MassOffsetSearch open(String detailed) {
    return MassOffsetSearch.of(list(detailed), true, camC(), true);
  }

  private static final String GLYCO_N_OPEN_ZERO = "0.00000(aa={N[^P][ST]}_d=204.08665,366.13947_p=0.00000,203.07937_f=203.07937)";

  @Test
  public void residuesWithAFixedModGetAnOffsetOfTheirOwn() {
    // the example: +100 on A and C, with C +57.02146 fixed
    assertEquals("0.00000(aa=);100.00000(aa=A);42.97854(aa=C)", searched("0(aa=);100(aa=AC)", true, camC()));
    // not adjusted when switched off
    assertEquals("0.00000(aa=);100.00000(aa=AC)", searched("0(aa=);100(aa=AC)", false, camC()));
    // only C
    assertEquals("0.00000(aa=);42.97854(aa=C)", searched("0(aa=);100(aa=C)", true, camC()));
  }

  @Test
  public void remaindersShiftWithTheOffsetButDiagnosticIonsDoNot() {
    String s = searched("0(aa=);500(aa=C_d=300.1_p=0,100_f=0)", true, camC());
    assertEquals("0.00000(aa=);442.97854(aa=C_d=300.10000_p=-57.02146,42.97854_f=-57.02146)", s);
  }

  @Test
  public void unlocalizedMarkerStaysWithEveryPart() {
    assertEquals("0.00000(aa=);100.00000(aa=S-);42.97854(aa=C-)", searched("0(aa=);100(aa=SC-)", true, camC()));
  }

  @Test
  public void onlyPlainResiduesAreAdjusted() {
    List<String> notes = new ArrayList<>();
    // anywhere, any residue, terminal sites, sequons, and the zero offset stay as entered
    for (String o : new String[]{"100(aa=)", "100(aa=*)", "100(aa=nC)", "100(aa={C[^P]})", "0(aa=C)"}) {
      MassOffset in = new MassOffset(o);
      assertEquals(o, Collections.singletonList(in), MassOffsetSearch.adjust(in, camC(), notes));
    }
    // but a note says that C was not adjusted
    assertTrue(notes.stream().anyMatch(n -> n.contains("C has a fixed modification")));
  }

  @Test
  public void residuesWithTheSameFixedModShareAnOffset() {
    Map<Character, Double> tmt = new HashMap<>();
    tmt.put('K', 229.16293);
    tmt.put('S', 229.16293);
    assertEquals("0.00000(aa=);100.00000(aa=T);-129.16293(aa=KS)", searched("0(aa=);100(aa=KTS)", true, tmt));
  }

  @Test
  public void fixedModsComeFromResidueRowsOfTheTable() {
    List<Mod> table = Arrays.asList(new Mod(229.16293f, "N-Term Peptide", true, -1), new Mod(57.02146f, "C (cysteine)", true, -1),
        new Mod(0f, "K (lysine)", true, -1), new Mod(15.99f, "M (methionine)", false, -1), new Mod(1f, "B ", true, -1));
    Map<Character, Double> m = MassOffsetSearch.residueFixedMods(table);
    assertEquals(2, m.size());
    assertEquals(CAM, m.get('C'), 0);
    assertEquals(1, m.get('B'), 0);
    assertEquals(m, MassOffsetSearch.residueFixedMods("229.16293,N-Term Peptide,true,-1; 57.02146,C (cysteine),true,-1; 1.0,B ,true,-1"));
  }

  @Test
  public void labileModeFollowsTheOffsetsIons() {
    assertEquals(LabileMode.OFF, closed("0(aa=);79.96633(aa=STY)").getLabileMode());
    assertEquals(LabileMode.LABILE, closed("0(aa=);203.07937(aa=ST_d=204.08667);365.13(aa=ST_f=0)").getLabileMode());
    assertEquals(LabileMode.PARTIAL_LABILE, closed("0(aa=);15.9949(aa=M);541.06(aa=S_p=0)").getLabileMode());
  }

  @Test
  public void theZeroOffsetsRulesCountOnlyInOpenSearches() {
    // closed: MSFragger searches the zero offset without its ions, so they do not make the search labile
    MassOffsetSearch c = closed("0(aa=_d=204.08667_p=0);79.96633(aa=STY)");
    assertEquals(LabileMode.OFF, c.getLabileMode());
    assertFalse(c.hasPeptideRemainders());
    assertFalse(c.hasDiagnosticIons());
    assertTrue(c.hasUnusedZeroOffsetRules());
    assertFalse(closed("0(aa=_f=203.07937);79.96633(aa=STY)").hasSearchedFragmentRemainders());
    // sites alone are unused too
    assertTrue(closed("0(aa=STY)").hasUnusedZeroOffsetRules());
    assertFalse(closed("0(aa=);79.96633(aa=STY)").hasUnusedZeroOffsetRules());

    // open: the zero offset carries the delta mass and its rules
    MassOffsetSearch o = open(GLYCO_N_OPEN_ZERO);
    assertEquals(LabileMode.LABILE, o.getLabileMode());
    assertTrue(o.hasPeptideRemainders());
    assertTrue(o.hasSearchedFragmentRemainders());
    assertFalse(o.hasUnusedZeroOffsetRules());
    assertEquals(LabileMode.OFF, open("0(aa=STY)").getLabileMode());
  }

  @Test
  public void offsetsAreWrittenAsTheDetailedListAlone() {
    // the zero offset alone, closed
    assertEquals(Collections.singletonMap(MsfraggerParams.PROP_mass_offsets_detailed, "0.00000(aa=)"), closed("0(aa=)").paramValues());
    // a glyco open search: the zero offset with its rules (what the glyco open workflows carry)
    assertEquals(Collections.singletonMap(MsfraggerParams.PROP_mass_offsets_detailed, GLYCO_N_OPEN_ZERO), open(GLYCO_N_OPEN_ZERO).paramValues());
    // offsets, with the zero offset added
    MassOffsetSearch s = closed("79.96633(aa=STY_f=-18.01056,79.96633)");
    assertTrue(s.isMassOffsetSearch());
    assertEquals(Collections.singletonMap(MsfraggerParams.PROP_mass_offsets_detailed, "0.00000(aa=);79.96633(aa=STY_f=-18.01056,79.96633)"),
        s.paramValues());
  }

  @Test
  public void applyingTheOffsetsRemovesTheDeprecatedParameters() {
    MsfraggerParams params = new MsfraggerParams();
    for (String k : LegacyMassOffsets.LEGACY_PROPS) {
      params.getProps().setProp(k, "0");
    }
    closed("0(aa=);79.96633(aa=STY_f=-18.01056,79.96633)").applyTo(params);
    for (String k : LegacyMassOffsets.LEGACY_PROPS) {
      assertFalse(k, params.getProps().getMap().containsKey(k));
    }
    assertEquals("0.00000(aa=);79.96633(aa=STY_f=-18.01056,79.96633)", params.getMassOffsetsDetailed());
    assertEquals(2, params.getDetailedMassOffsets().size());
    assertTrue(params.hasSearchedFragmentRemainders());
    // and the defaults have none of them
    for (org.nesvilab.fragpipe.api.SearchTypeProp t : Arrays.asList(org.nesvilab.fragpipe.api.SearchTypeProp.open,
        org.nesvilab.fragpipe.api.SearchTypeProp.closed, org.nesvilab.fragpipe.api.SearchTypeProp.nonspecific,
        org.nesvilab.fragpipe.api.SearchTypeProp.offset)) {
      for (String k : LegacyMassOffsets.LEGACY_PROPS) {
        assertFalse(t.name() + " " + k, MsfraggerParams.getDefault(t).getProps().getMap().containsKey(k));
      }
    }
  }

  @Test
  public void searchFromAWorkflowAppliesTheAdjustment() {
    Map<String, String> w = new HashMap<>();
    w.put("msfragger.mass_offsets_detailed", "0.00000(aa=);100.00000(aa=AC)");
    w.put(LegacyMassOffsets.WORKFLOW_KEY_ADJUST, "true");
    w.put("msfragger.table.fix-mods", "0.0,C-Term Peptide,true,-1; 57.02146,C (cysteine),true,-1");
    assertEquals("0.00000(aa=);100.00000(aa=A);42.97854(aa=C)", MassOffsetUtils.toListString(MassOffsetSearch.fromWorkflow(w).getSearched()));
    w.put(LegacyMassOffsets.WORKFLOW_KEY_ADJUST, "false");
    assertEquals("0.00000(aa=);100.00000(aa=AC)", MassOffsetUtils.toListString(MassOffsetSearch.fromWorkflow(w).getSearched()));
  }

  @Test
  public void searchFromAWorkflowKnowsAnOpenSearch() {
    Map<String, String> w = new HashMap<>();
    w.put("msfragger.mass_offsets_detailed", GLYCO_N_OPEN_ZERO);
    w.put(LegacyMassOffsets.WORKFLOW_KEY_ADJUST, "true");
    w.put("msfragger.precursor_mass_units", "0");
    w.put("msfragger.precursor_mass_lower", "-200");
    w.put("msfragger.precursor_mass_upper", "4000");
    assertTrue(MassOffsetSearch.fromWorkflow(w).isOpenSearch());
    assertEquals(LabileMode.LABILE, MassOffsetSearch.fromWorkflow(w).getLabileMode());
    w.put("msfragger.precursor_mass_units", "1");
    w.put("msfragger.precursor_mass_lower", "-20");
    w.put("msfragger.precursor_mass_upper", "20");
    assertFalse(MassOffsetSearch.fromWorkflow(w).isOpenSearch());
    assertEquals(LabileMode.OFF, MassOffsetSearch.fromWorkflow(w).getLabileMode());
  }

  @Test
  public void massOffsetsListForPtmShepherd() {
    assertEquals("0/79.96633/100/42.97854", closed("0(aa=);79.96633(aa=STY);100(aa=AC)").massOffsetsList());
  }
}
