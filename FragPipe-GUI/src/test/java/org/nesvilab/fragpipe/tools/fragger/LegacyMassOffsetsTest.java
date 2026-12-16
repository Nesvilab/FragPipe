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

import java.util.HashMap;
import java.util.Map;
import org.junit.Test;
import org.nesvilab.fragpipe.util.MassOffsetUtils;

/** Mass offset settings of earlier versions, converted to the detailed offsets MSFragger searched with them */
public class LegacyMassOffsetsTest {

  private static final String FIX_C = "0.0,C-Term Peptide,true,-1; 57.02146,C (cysteine),true,-1; 0.0,K (lysine),true,-1";

  /** A workflow as saved by earlier versions, with a regular (not detailed) offset list */
  private static Map<String, String> regular(String massOffsets, String labileMode, String restrict, boolean los) {
    Map<String, String> m = new HashMap<>();
    m.put("msfragger.mass_offsets", massOffsets);
    m.put("msfragger.use_detailed_offsets", "false");
    m.put("msfragger.mass_offsets_detailed", "");
    m.put("msfragger.labile_search_mode", labileMode);
    m.put("msfragger.restrict_deltamass_to", restrict);
    m.put("msfragger.diagnostic_fragments", "");
    m.put("msfragger.Y_type_masses", "");
    m.put("msfragger.remainder_fragment_masses", "");
    m.put("msfragger.localize_delta_mass", Boolean.toString(los));
    m.put("msfragger.fragment_ion_series", "b,y");
    m.put("msfragger.precursor_mass_units", "PPM");
    m.put("msfragger.precursor_mass_lower", "-20");
    m.put("msfragger.precursor_mass_upper", "20");
    m.put("msfragger.table.fix-mods", FIX_C);
    return m;
  }

  private static String migrated(Map<String, String> m) {
    assertTrue(LegacyMassOffsets.migrateWorkflow(m));
    return m.get("msfragger.mass_offsets_detailed");
  }

  @Test
  public void aClosedSearchHasOnlyTheZeroOffset() {
    Map<String, String> m = regular("0", "off", "all", false);
    // ignored by MSFragger with the labile mode off
    m.put("msfragger.remainder_fragment_masses", "-18.01056 79.96633");
    assertEquals("0.00000(aa=)", migrated(m));
    assertEquals("true", m.get(LegacyMassOffsets.WORKFLOW_KEY_ADJUST));
    for (String k : LegacyMassOffsets.LEGACY_PROPS) {
      if (!k.equals(MsfraggerParams.PROP_mass_offsets_detailed)) {
        assertFalse(k, m.containsKey("msfragger." + k));
      }
    }
    // a closed search with a labile mode: MSFragger turned it off
    assertEquals("0.00000(aa=)", migrated(regular("0", "labile", "STY", true)));
  }

  @Test
  public void plainMassOffsetsAreAllowedAnywhere() {
    assertEquals("0.00000(aa=);436.22565(aa=);442.26330(aa=)", migrated(regular("0/436.22565/442.2633", "off", "all", true)));
    // sites only count when localizing (or in a labile search)
    assertEquals("0.00000(aa=);79.96633(aa=STY)", migrated(regular("0 79.96633", "off", "STY", true)));
    assertEquals("0.00000(aa=);79.96633(aa=)", migrated(regular("0 79.96633", "off", "STY", false)));
  }

  @Test
  public void theGlobalIonsGoToEachOffset() {
    Map<String, String> m = regular("0/79.966331", "labile", "STY", true);
    m.put("msfragger.remainder_fragment_masses", "-18.01056 79.96633");
    assertEquals("0.00000(aa=);79.96633(aa=STY_f=-18.01056,79.96633)", migrated(m));

    Map<String, String> cit = regular("0/0.984016", "labile", "R", true);
    cit.put("msfragger.diagnostic_fragments", "130.0975");
    cit.put("msfragger.remainder_fragment_masses", "-42.026");
    assertEquals("0.00000(aa=);0.98402(aa=R_d=130.09750_f=-42.02600)", migrated(cit));
  }

  @Test
  public void aLabileOffsetWithoutIonsIsMarkedLabile() {
    assertEquals("0.00000(aa=);203.07937(aa=ST-_f=0.00000)", migrated(regular("0 203.07937", "labile", "ST-", true)));
  }

  @Test
  public void nglycanModeBecomesTheSequon() {
    Map<String, String> m = regular("0 892.3172", "nglycan", "all", true);
    m.put("msfragger.fragment_ion_series", "b,y,Y");
    m.put("msfragger.Y_type_masses", "0 203.07937");
    assertEquals("0.00000(aa=);892.31720(aa={N[^P][ST]}_p=0.00000,203.07937)", migrated(m));
    // a sequon given in restrict_deltamass_to is kept
    Map<String, String> custom = regular("0 892.3172", "nglycan", "{N[^P][STC]}", true);
    custom.put("msfragger.fragment_ion_series", "b,y,Y");
    custom.put("msfragger.Y_type_masses", "0");
    assertEquals("0.00000(aa=);892.31720(aa={N[^P][STC]}_p=0.00000)", migrated(custom));
  }

  @Test
  public void inAnOpenSearchTheZeroOffsetGetsTheGlobalSettings() {
    Map<String, String> m = regular("0", "nglycan", "{N[^P][ST]}", true);
    m.put("msfragger.precursor_mass_units", "Da");
    m.put("msfragger.precursor_mass_lower", "-200");
    m.put("msfragger.precursor_mass_upper", "4000");
    m.put("msfragger.diagnostic_fragments", "204.086646 366.139466");
    m.put("msfragger.Y_type_masses", "0 203.07937");
    m.put("msfragger.remainder_fragment_masses", "203.07937");
    m.put("msfragger.fragment_ion_series", "b,y,Y");
    String offsets = migrated(m);
    assertEquals("0.00000(aa={N[^P][ST]}_d=204.08665,366.13947_p=0.00000,203.07937_f=203.07937)", offsets);
    // which is written as the zero offset of the same open search
    MassOffsetSearch search = MassOffsetSearch.of(MassOffsetUtils.parseList(offsets), true, MassOffsetSearch.residueFixedMods(FIX_C), true);
    assertEquals(MassOffsetSearch.LabileMode.LABILE, search.getLabileMode());
    assertEquals(offsets, search.paramValues().get(MsfraggerParams.PROP_mass_offsets_detailed));
  }

  @Test
  public void detailedOffsetsAreKept() {
    Map<String, String> m = regular("0", "nglycan", "N", true);
    m.put("msfragger.fragment_ion_series", "b,y,Y");
    m.put("msfragger.use_detailed_offsets", "true");
    m.put("msfragger.mass_offsets_detailed", "0.0000(aa=);892.3172(aa={N[^P][ST]}_d=204.08665_p=0.0,203.07937_f=203.07937)");
    assertEquals("0.00000(aa=);892.31720(aa={N[^P][ST]}_d=204.08665_p=0.00000,203.07937_f=203.07937)", migrated(m));
  }

  @Test
  public void inALabileModeEveryDetailedOffsetStaysLabile() {
    Map<String, String> m = regular("0", "labile", "all", true);
    m.put("msfragger.use_detailed_offsets", "true");
    m.put("msfragger.mass_offsets_detailed", "0(aa=);203.07937(aa=ST_d=204.08665);15.9949(aa=M)");
    assertEquals("0.00000(aa=);203.07937(aa=ST_d=204.08665);15.99490(aa=M_f=0.00000)", migrated(m));
  }

  @Test
  public void peptideRemaindersStayOnlyWhereMsfraggerSearchedThemAsYIons() {
    // MSFragger now searches Y ions for every offset with peptide remainders. In a labile mode it used to need Y in the
    // fragment ion series, so without Y they are dropped (and an offset left without ions stays labile)
    Map<String, String> labile = regular("0", "labile", "all", true);
    labile.put("msfragger.use_detailed_offsets", "true");
    labile.put("msfragger.mass_offsets_detailed", "0(aa=);203.07937(aa=ST_d=204.08665_p=0,203.07937_f=0);365.13(aa=ST_p=0)");
    assertEquals("0.00000(aa=);203.07937(aa=ST_d=204.08665_f=0.00000);365.13000(aa=ST_f=0.00000)", migrated(labile));
    assertEquals("b,y", labile.get("msfragger.fragment_ion_series"));
    Map<String, String> regularOpen = regular("0", "labile", "ST-", true);
    regularOpen.put("msfragger.precursor_mass_units", "Da");
    regularOpen.put("msfragger.precursor_mass_lower", "-200");
    regularOpen.put("msfragger.precursor_mass_upper", "4000");
    regularOpen.put("msfragger.Y_type_masses", "0 203.07937");
    regularOpen.put("msfragger.remainder_fragment_masses", "0");
    assertEquals("0.00000(aa=ST-_f=0.00000)", migrated(regularOpen));

    // with Y they are kept
    Map<String, String> withY = regular("0", "labile", "all", true);
    withY.put("msfragger.fragment_ion_series", "b,y,Y");
    withY.put("msfragger.use_detailed_offsets", "true");
    withY.put("msfragger.mass_offsets_detailed", "0(aa=);203.07937(aa=ST_p=0,203.07937)");
    assertEquals("0.00000(aa=);203.07937(aa=ST_p=0.00000,203.07937)", migrated(withY));

    // with the labile mode off, MSFragger switched to partial labile and searched them without Y: kept
    Map<String, String> off = regular("0", "off", "all", true);
    off.put("msfragger.use_detailed_offsets", "true");
    off.put("msfragger.mass_offsets_detailed", "0(aa=);15.9949(aa=M);541.0611(aa=SK_d=136.06232_p=0,114.03169_f=0)");
    assertEquals("0.00000(aa=);15.99490(aa=M);541.06110(aa=SK_d=136.06232_p=0.00000,114.03169_f=0.00000)", migrated(off));
    assertEquals("b,y", off.get("msfragger.fragment_ion_series"));
  }

  @Test
  public void massesStayAsEnteredWhereAdjustingWouldChangeThem() {
    Map<String, String> m = regular("0", "off", "all", true);
    m.put("msfragger.use_detailed_offsets", "true");
    m.put("msfragger.mass_offsets_detailed", "0(aa=);-43.9898(aa=DE);15.9949(aa=MC)");
    migrated(m);
    assertEquals("false", m.get(LegacyMassOffsets.WORKFLOW_KEY_ADJUST));
  }

  @Test
  public void workflowsOfThisVersionAreNotConverted() {
    Map<String, String> m = new HashMap<>();
    m.put("msfragger.mass_offsets_detailed", "0.00000(aa=);79.96633(aa=STY)");
    m.put(LegacyMassOffsets.WORKFLOW_KEY_ADJUST, "true");
    // derived keys saved for other tools
    m.put("msfragger.use_detailed_offsets", "true");
    m.put("msfragger.labile_search_mode", "off");
    assertFalse(LegacyMassOffsets.migrateWorkflow(m));
    assertEquals("0.00000(aa=);79.96633(aa=STY)", m.get("msfragger.mass_offsets_detailed"));
    // nor workflows without offset settings
    assertFalse(LegacyMassOffsets.migrateWorkflow(new HashMap<>()));
  }

  @Test
  public void veryOldStandardModeIsOff() {
    assertEquals("0.00000(aa=);79.96633(aa=STY)", migrated(regular("0 79.96633", "standard", "STY", true)));
  }

  @Test
  public void paramsFilesAreConvertedToo() {
    MsfraggerParams p = MsfraggerParams.getDefault(org.nesvilab.fragpipe.api.SearchTypeProp.offset);
    LegacyMassOffsets.Result r = LegacyMassOffsets.fromParams(p);
    assertTrue(r.offsets.size() > 50);
    assertTrue(r.offsets.get(0).isZero());
    assertTrue(r.offsets.stream().allMatch(o -> o.allowedResidues.isEmpty() && !o.hasLabileIons()));

    LegacyMassOffsets.Result closed = LegacyMassOffsets.fromParams(MsfraggerParams.getDefault(org.nesvilab.fragpipe.api.SearchTypeProp.closed));
    assertEquals("0.00000(aa=)", MassOffsetUtils.toListString(closed.offsets));
  }

  @Test
  public void paramsWithOnlyDetailedOffsetsAreReadAsTheyAre() {
    // as FragPipe writes them for MSFragger 4.5-rc22 and later: no use_detailed_offsets, no labile search mode
    MsfraggerParams p = new MsfraggerParams();
    p.getProps().setProp(MsfraggerParams.PROP_mass_offsets_detailed, "0.00000(aa=);79.96633(aa=STY_f=-18.01056,79.96633)");
    assertEquals("0.00000(aa=);79.96633(aa=STY_f=-18.01056,79.96633)", MassOffsetUtils.toListString(LegacyMassOffsets.fromParams(p).offsets));
    // use_detailed_offsets = 0 still means the regular list
    p.getProps().setProp(MsfraggerParams.PROP_use_detailed_offsets, "0");
    assertEquals("0.00000(aa=)", MassOffsetUtils.toListString(LegacyMassOffsets.fromParams(p).offsets));
  }

  @Test
  public void openSearchAsMsfraggerDefinesIt() {
    assertTrue(LegacyMassOffsets.isOpenSearch("Da", "-150", "500"));
    assertTrue(LegacyMassOffsets.isOpenSearch("0", "-20", "500"));
    assertFalse(LegacyMassOffsets.isOpenSearch("Da", "-1", "3"));
    assertFalse(LegacyMassOffsets.isOpenSearch("PPM", "-20", "20"));
    assertTrue(LegacyMassOffsets.isOpenSearch("1", "-5000", "20"));
  }
}
