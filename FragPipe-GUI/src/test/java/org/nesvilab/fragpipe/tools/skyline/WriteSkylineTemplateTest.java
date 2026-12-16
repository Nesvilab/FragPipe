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

package org.nesvilab.fragpipe.tools.skyline;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.fragpipe.tools.skyline.WriteSkylineTemplate.convertDetailedMassOffsets;
import static org.nesvilab.fragpipe.tools.skyline.WriteSkylineTemplate.convertMods;
import static org.nesvilab.fragpipe.tools.skyline.WriteSkylineTemplate.glycoSites;
import static org.nesvilab.fragpipe.tools.skyline.WriteSkylineTemplate.parseMods;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.InputStreamReader;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import java.util.Set;
import java.util.TreeSet;
import org.junit.Test;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetSearch;
import org.nesvilab.fragpipe.tools.skyline.WriteSkylineTemplate.Mod;
import org.nesvilab.utils.PropertiesUtils;

public class WriteSkylineTemplateTest {

  @Test
  public void testConvertMods() {
    Set<UnimodData> unimods = new TreeSet<>();
    List<Mod> nonUnimods = new ArrayList<>(1);
    convertMods("[^", true, 10, 10, new ArrayList<>(1), new ArrayList<>(1), true, unimods, nonUnimods);
    Mod mod = nonUnimods.get(0);
    assertEquals("_N_true_10.0", mod.name);
    assertEquals("", mod.aas);
    assertEquals('N', mod.terminus);

    unimods.clear();
    nonUnimods.clear();
    convertMods("n^nEcC", true, 10, 10, new ArrayList<>(1), new ArrayList<>(1), true, unimods, nonUnimods);
    mod = nonUnimods.get(0);
    assertEquals("_N_true_10.0", mod.name);
    assertTrue(unimods.isEmpty());
    assertEquals('N', mod.terminus);
    mod = nonUnimods.get(1);
    assertEquals("E_N_true_10.0", mod.name);
    assertEquals("E", mod.aas);
    assertEquals('N', mod.terminus);
    mod = nonUnimods.get(2);
    assertEquals("C_C_true_10.0", mod.name);
    assertEquals("C", mod.aas);
    assertEquals('C', mod.terminus);

    unimods.clear();
    nonUnimods.clear();
    convertMods("[RF", true, 10, 10, new ArrayList<>(1), new ArrayList<>(1), true, unimods, nonUnimods);
    mod = nonUnimods.get(0);
    assertEquals("R_N_true_10.0", mod.name);
    assertEquals("R", mod.aas);
    assertEquals('N', mod.terminus);
    mod = nonUnimods.get(1);
    assertEquals("F__true_10.0", mod.name);
    assertEquals("F", mod.aas);
    assertEquals('\0', mod.terminus);

    unimods.clear();
    nonUnimods.clear();
    convertMods("KcH]E", true, 10, 10, new ArrayList<>(1), new ArrayList<>(1), true, unimods, nonUnimods);
    mod = nonUnimods.get(0);
    assertEquals("E,H_C_true_10.0", mod.name);
    assertEquals("E,H", mod.aas);
    assertEquals('C', mod.terminus);
    mod = nonUnimods.get(1);
    assertEquals("K__true_10.0", mod.name);
    assertEquals("K", mod.aas);
    assertEquals('\0', mod.terminus);

    unimods.clear();
    nonUnimods.clear();
    convertMods("KcH[E", true, 10, 10, new ArrayList<>(1), new ArrayList<>(1), true, unimods, nonUnimods);
    mod = nonUnimods.get(0);
    assertEquals("E_N_true_10.0", mod.name);
    assertEquals("E", mod.aas);
    assertEquals('N', mod.terminus);
    mod = nonUnimods.get(1);
    assertEquals("H_C_true_10.0", mod.name);
    assertEquals("H", mod.aas);
    assertEquals('C', mod.terminus);
    mod = nonUnimods.get(2);
    assertEquals("K__true_10.0", mod.name);
    assertEquals("K", mod.aas);
    assertEquals('\0', mod.terminus);

    unimods.clear();
    nonUnimods.clear();
    convertMods("[*", true, 10, 10, new ArrayList<>(1), new ArrayList<>(1), true, unimods, nonUnimods);
    mod = nonUnimods.get(0);
    assertEquals("A,C,D,E,F,G,H,I,K,L,M,N,P,Q,R,S,T,V,W,Y_N_true_10.0", mod.name);
    assertEquals("A,C,D,E,F,G,H,I,K,L,M,N,P,Q,R,S,T,V,W,Y", mod.aas);
    assertEquals('N', mod.terminus);

    unimods.clear();
    nonUnimods.clear();
    convertMods("R*", true, 10, 10, new ArrayList<>(1), new ArrayList<>(1), true, unimods, nonUnimods);
    mod = nonUnimods.get(0);
    assertEquals("A,C,D,E,F,G,H,I,K,L,M,N,P,Q,R,S,T,V,W,Y__true_10.0", mod.name);
    assertEquals("A,C,D,E,F,G,H,I,K,L,M,N,P,Q,R,S,T,V,W,Y", mod.aas);
    assertEquals('\0', mod.terminus);

    unimods.clear();
    nonUnimods.clear();
    convertMods("all", true, 10, 10, new ArrayList<>(1), new ArrayList<>(1), true, unimods, nonUnimods);
    mod = nonUnimods.get(0);
    assertEquals("A,C,D,E,F,G,H,I,K,L,M,N,P,Q,R,S,T,V,W,Y__true_10.0", mod.name);
    assertEquals("A,C,D,E,F,G,H,I,K,L,M,N,P,Q,R,S,T,V,W,Y", mod.aas);
    assertEquals('\0', mod.terminus);

    unimods.clear();
    nonUnimods.clear();
    convertMods("AB-", true, 10, 10, new ArrayList<>(1), new ArrayList<>(1), true, unimods, nonUnimods);
    mod = nonUnimods.get(0);
    assertEquals("A,B__true_10.0", mod.name);
    assertEquals("A,B", mod.aas);
    assertEquals('\0', mod.terminus);

    unimods.clear();
    nonUnimods.clear();
    parseMods(null, "C", '\0', true, 57.02146f, 57.02146f, new ArrayList<>(1), new ArrayList<>(1), "", new ArrayList<>(1), true, unimods, nonUnimods);
    assertTrue(unimods.isEmpty());
    assertEquals(1, nonUnimods.size());
    assertEquals("C__true_57.02146", nonUnimods.iterator().next().name);
    assertEquals("C", nonUnimods.iterator().next().aas);
    assertEquals('\0', nonUnimods.iterator().next().terminus);
  }

  /**
   * mass_offsets_detailed is stored in fragpipe.workflow with its '=' characters escaped, and
   * java.util.Properties unescapes them again on load. The Skyline template writer therefore has to parse
   * the bare "aa=" form; matching "aa\=" silently converted zero offsets.
   */
  @Test
  public void testDetailedMassOffsetsSurviveWorkflowRoundTrip() throws Exception {
    final String key = "msfragger.mass_offsets_detailed";
    final String offsets = "0.00000(aa=);-43.98980(aa=DE);79.96633(aa=ST_f=-18.01056);67.98739(aa=MFWYH )";

    Properties toStore = new Properties();
    toStore.setProperty(key, offsets);
    ByteArrayOutputStream baos = new ByteArrayOutputStream();
    PropertiesUtils.storeSorted(toStore, baos, new String[]{"test"}, true);

    // sanity check: the on-disk form is escaped, which is what the old pattern was written against
    assertTrue(baos.toString("UTF-8").contains("(aa\\="));

    Properties loaded = new Properties();
    loaded.load(new InputStreamReader(new ByteArrayInputStream(baos.toByteArray()), StandardCharsets.UTF_8));
    String reloaded = loaded.getProperty(key);
    assertEquals(offsets, reloaded);
    assertFalse(reloaded.contains("\\="));

    Set<UnimodData> unimods = new TreeSet<>();
    List<Mod> nonUnimods = new ArrayList<>(1);
    convertDetailedMassOffsets(reloaded, true, unimods, nonUnimods);

    // 0.0 is dropped, 79.96633 on S/T is a known Unimod, the other two are not
    assertEquals(1, unimods.size());
    assertEquals("Phospho (ST)", unimods.iterator().next().name);
    assertEquals(2, nonUnimods.size());

    Mod mod = nonUnimods.get(0);
    assertEquals("D,E__true_-43.9898", mod.name);
    assertEquals("D,E", mod.aas);
    assertEquals('\0', mod.terminus);
    assertTrue(mod.isVariable);
    assertTrue(mod.lossMonoMasses.isEmpty());

    // trailing whitespace in the site list must not truncate it (cleanupSites cuts at the first space)
    mod = nonUnimods.get(1);
    assertEquals("F,H,M,W,Y__true_67.98739", mod.name);
    assertEquals("F,H,M,W,Y", mod.aas);
  }

  /** Fragment remainder masses (_f=) become Skyline neutral losses: offset mass - remainder mass. */
  @Test
  public void testDetailedMassOffsetNeutralLosses() {
    Set<UnimodData> unimods = new TreeSet<>();
    List<Mod> nonUnimods = new ArrayList<>(1);
    convertDetailedMassOffsets("365.13220(aa=ST_d=204.08660,366.14000_p=203.07937_f=203.07937,0.00000)", false, unimods, nonUnimods);

    assertEquals(1, nonUnimods.size());
    Mod mod = nonUnimods.get(0);
    assertEquals("S, T", mod.aas);
    assertEquals(2, mod.lossMonoMasses.size());
    assertEquals(162.05283f, mod.lossMonoMasses.get(0), 0.0001f);
    assertEquals(365.1322f, mod.lossMonoMasses.get(1), 0.0001f);
    assertEquals(mod.lossMonoMasses, mod.lossAvgMasses);
  }

  /**
   * A labile offset (one with diagnostic or remainder ions) is searched with its fragments unshifted too, so it also
   * loses all of its mass; an offset without ions loses nothing.
   */
  @Test
  public void testLabileOffsetLosesWholeMass() {
    Set<UnimodData> unimods = new TreeSet<>();
    List<Mod> nonUnimods = new ArrayList<>(1);
    convertDetailedMassOffsets("541.06110(aa=SKTYHDE_d=136.06232,250.09401_p=0.00000,114.03169);"
        + "-43.98980(aa=DE);"
        + "79.96633(aa=STY_f=-18.01056)", false, unimods, nonUnimods);

    assertEquals(3, nonUnimods.size());
    // diagnostic and peptide remainder ions only: the whole offset is the loss
    assertEquals(List.of(541.0611f), nonUnimods.get(0).lossMonoMasses);
    assertEquals(nonUnimods.get(0).lossMonoMasses, nonUnimods.get(0).lossAvgMasses);
    // no ions: not labile, no loss
    assertTrue(nonUnimods.get(1).lossMonoMasses.isEmpty());
    // a fragment remainder: its loss, then the whole offset
    Mod phospho = nonUnimods.get(2);
    assertEquals(2, phospho.lossMonoMasses.size());
    assertEquals(97.97689f, phospho.lossMonoMasses.get(0), 0.0001f);
    assertEquals(79.96633f, phospho.lossMonoMasses.get(1), 0.0001f);
  }

  /**
   * Glycans go on the sites of the offsets that carry the delta mass. In an open search that is the zero offset, whose
   * sites are the open search's (they were restrict_deltamass_to before MSFragger 4.5-rc20); elsewhere the zero offset's
   * sites are not searched and do not count.
   */
  @Test
  public void testGlycoSitesFromWorkflow() {
    Map<String, String> openN = new HashMap<>();
    openN.put("msfragger.precursor_mass_units", "0");
    openN.put("msfragger.precursor_mass_lower", "-200");
    openN.put("msfragger.precursor_mass_upper", "4000");
    openN.put("msfragger.mass_offsets_detailed", "0.00000(aa={N[^P][ST]}_d=204.08665_p=0.00000,203.07937_f=203.07937)");
    assertEquals("N", glycoSites(MassOffsetSearch.fromWorkflow(openN).getSearchedWithDeltaMass()));

    Map<String, String> openO = new HashMap<>(openN);
    openO.put("msfragger.mass_offsets_detailed", "0.00000(aa=ST_d=204.08665_f=0.00000)");
    assertEquals("ST", glycoSites(MassOffsetSearch.fromWorkflow(openO).getSearchedWithDeltaMass()));

    Map<String, String> openAnywhere = new HashMap<>(openN);
    openAnywhere.put("msfragger.mass_offsets_detailed", "0.00000(aa=)");
    assertEquals("*", glycoSites(MassOffsetSearch.fromWorkflow(openAnywhere).getSearchedWithDeltaMass()));

    Map<String, String> offsetSearch = new HashMap<>();
    offsetSearch.put("msfragger.precursor_mass_units", "1");
    offsetSearch.put("msfragger.precursor_mass_lower", "-20");
    offsetSearch.put("msfragger.precursor_mass_upper", "20");
    offsetSearch.put("msfragger.mass_offsets_detailed", "0.00000(aa=C);203.07937(aa=ST);365.13220(aa={N[^P][ST]})");
    assertEquals("STN", glycoSites(MassOffsetSearch.fromWorkflow(offsetSearch).getSearchedWithDeltaMass()));
  }

  /** An empty site list means the offset can occur on any residue. */
  @Test
  public void testDetailedMassOffsetWithoutSites() {
    Set<UnimodData> unimods = new TreeSet<>();
    List<Mod> nonUnimods = new ArrayList<>(1);
    convertDetailedMassOffsets("-43.98980(aa=);-30.01060(aa= )", false, unimods, nonUnimods);

    assertEquals(2, nonUnimods.size());
    assertEquals("A, C, D, E, F, G, H, I, K, L, M, N, P, Q, R, S, T, V, W, Y", nonUnimods.get(0).aas);
    assertEquals("A, C, D, E, F, G, H, I, K, L, M, N, P, Q, R, S, T, V, W, Y", nonUnimods.get(1).aas);
  }

  @Test
  public void testUnimod() {
    Set<UnimodData> unimods = new TreeSet<>();
    List<Mod> nonUnimods = new ArrayList<>(1);

    parseMods(null, "M", 'C', true, 15.994915f, 15.9949f, new ArrayList<>(1), new ArrayList<>(1), "", new ArrayList<>(1), true, unimods, nonUnimods);
    assertEquals(1, unimods.size());
    assertEquals(35, unimods.iterator().next().id);

    unimods.clear();
    nonUnimods.clear();
    parseMods(null, "M", '\0', true, 15.994915f, 15.994915f, new ArrayList<>(1), new ArrayList<>(1), "", new ArrayList<>(1), true, unimods, nonUnimods);
    assertEquals(1, unimods.size());
    assertEquals("Oxidation (M)", unimods.iterator().next().name);

    unimods.clear();
    nonUnimods.clear();
    parseMods(null, "S, T, Y", 'C', true, 79.966331f, 79.966331f, Arrays.asList(97.976896f, 11f), Arrays.asList(97.976896f, 11f), "", new ArrayList<>(1), true, unimods, nonUnimods);
    assertEquals(2, unimods.size());
    assertEquals("Phospho (ST)", unimods.toArray(new UnimodData[0])[0].name);
    assertEquals("Phospho (Y)", unimods.toArray(new UnimodData[0])[1].name);

    unimods.clear();
    nonUnimods.clear();
    parseMods(null, "S", 'C', true, 79.966331f, 79.966331f, java.util.List.of(97.976896f), java.util.List.of(97.976896f), "", new ArrayList<>(1), true, unimods, nonUnimods);
    assertEquals(1, unimods.size());
    assertEquals(21, unimods.iterator().next().id);
    assertEquals("Phospho (ST)", unimods.iterator().next().name);

    unimods.clear();
    nonUnimods.clear();
    parseMods(null, "S, T", 'C', true, 79.966331f, 79.966331f, Arrays.asList(97.976896f, 11f), Arrays.asList(97.976896f, 11f), "", new ArrayList<>(1), true, unimods, nonUnimods);
    assertEquals(1, unimods.size());
    assertEquals(21, unimods.iterator().next().id);
    assertEquals("Phospho (ST)", unimods.iterator().next().name);

    unimods.clear();
    nonUnimods.clear();
    parseMods(null, "W, H", '\0', true, 15.994915f, 15.994915f, new ArrayList<>(1), new ArrayList<>(1), "", new ArrayList<>(1), true, unimods, nonUnimods);
    assertEquals(1, unimods.size());
    assertEquals("Oxidation (HW)", unimods.iterator().next().name);

    unimods.clear();
    nonUnimods.clear();
    parseMods(null, "E", '\0', true, -18.010565f, -18.010565f, new ArrayList<>(1), new ArrayList<>(1), "", new ArrayList<>(1), true, unimods, nonUnimods);
    assertEquals(1, unimods.size());
    assertEquals("Glu->pyro-Glu (N-term E)", unimods.iterator().next().name);

    unimods.clear();
    nonUnimods.clear();
    parseMods(null, "", 'N', true, 42.010565f, 42.010565f, new ArrayList<>(1), new ArrayList<>(1), "", new ArrayList<>(1), true, unimods, nonUnimods);
    assertEquals(1, unimods.size());
    assertEquals("Acetyl (N-term)", unimods.iterator().next().name);

    unimods.clear();
    nonUnimods.clear();
    parseMods(null, "Q", 'N', true, -17.026549f, -17.026549f, new ArrayList<>(1), new ArrayList<>(1), "", new ArrayList<>(1), true, unimods, nonUnimods);
    assertEquals(1, unimods.size());
    assertEquals("Gln->pyro-Glu (N-term Q)", unimods.iterator().next().name);

    unimods.clear();
    nonUnimods.clear();
    parseMods(null, "E", 'N', true, -18.010565f, -18.010565f, new ArrayList<>(1), new ArrayList<>(1), "", new ArrayList<>(1), true, unimods, nonUnimods);
    assertEquals(1, unimods.size());
    assertEquals("Glu->pyro-Glu (N-term E)", unimods.iterator().next().name);

    unimods.clear();
    nonUnimods.clear();
    parseMods(null, "C", '\0', false, 57.02146f, 57.02146f, new ArrayList<>(1), new ArrayList<>(1), "", new ArrayList<>(1), true, unimods, nonUnimods);
    assertTrue(nonUnimods.isEmpty());
    assertEquals(1, unimods.size());
    assertEquals("Carbamidomethyl (C)", unimods.iterator().next().name);
  }

  @Test
  public void testHybrid() {
    Set<UnimodData> unimods = new TreeSet<>();
    List<Mod> nonUnimods = new ArrayList<>(1);

    parseMods(null, "M, C, J, O", '\0', true, 15.994915f, 15.994915f, new ArrayList<>(1), new ArrayList<>(1), "", new ArrayList<>(1), true, unimods, nonUnimods);
    assertEquals(2, unimods.size());
    assertEquals("Oxidation (M)",  unimods.toArray(new UnimodData[0])[0].name);
    assertEquals("Oxidation (C)",  unimods.toArray(new UnimodData[0])[1].name);
    assertEquals(1, nonUnimods.size());
    Mod mod = nonUnimods.get(0);
    assertEquals("J,O__true_15.994915", mod.name);
    assertEquals("J,O", mod.aas);

    unimods.clear();
    nonUnimods.clear();
    parseMods(null, "S, T, Y, M", 'C', true, 79.966331f, 79.966331f, Arrays.asList(97.976896f, 11f), Arrays.asList(97.976896f, 11f), "", new ArrayList<>(1), true, unimods, nonUnimods);
    assertEquals(2, unimods.size());
    assertEquals("Phospho (ST)", unimods.toArray(new UnimodData[0])[0].name);
    assertEquals("Phospho (Y)", unimods.toArray(new UnimodData[0])[1].name);
    assertEquals(1, nonUnimods.size());
    mod = nonUnimods.get(0);
    assertEquals("M_C_true_79.96633", mod.name);
    assertEquals("M", mod.aas);
  }

  /**
   * A Unimod entry tied to a terminus covers only that terminus in Skyline: "Gln->pyro-Glu (N-term Q)" applies to an
   * N-terminal Q only. So -17.0265 on Q anywhere (Mass-Offset-CommonPTMs) takes it for an N-terminal Q and gets a
   * modification of its own for an internal Q, or Skyline cannot interpret an internal Q[-17.0] in the peptide list.
   * A modification tied to the other terminus never takes it.
   */
  @Test
  public void aUnimodEntryOfAnotherTerminusCoversOnlyThatTerminus() {
    Set<UnimodData> unimods = new TreeSet<>();
    List<Mod> nonUnimods = new ArrayList<>(1);

    parseMods(null, "Q, S, T", '\0', true, -17.0265f, -17.0265f, new ArrayList<>(1), new ArrayList<>(1), "", new ArrayList<>(1), true, unimods, nonUnimods);
    assertTrue(unimods.toString(), unimods.stream().anyMatch(u -> u.name.equals("Gln->pyro-Glu (N-term Q)")));
    assertEquals(1, nonUnimods.size());
    assertEquals("Q,S,T", nonUnimods.get(0).aas);
    assertEquals('\0', nonUnimods.get(0).terminus);

    unimods.clear();
    nonUnimods.clear();
    parseMods(null, "E", 'C', true, -18.0106f, -18.0106f, new ArrayList<>(1), new ArrayList<>(1), "", new ArrayList<>(1), true, unimods, nonUnimods);
    assertTrue(unimods.toString(), unimods.isEmpty());
    assertEquals(1, nonUnimods.size());
    assertEquals("E_C_true_-18.0106", nonUnimods.get(0).name);

    // the same terminus still takes the Unimod entry
    unimods.clear();
    nonUnimods.clear();
    parseMods(null, "Q", 'N', true, -17.0265f, -17.0265f, new ArrayList<>(1), new ArrayList<>(1), "", new ArrayList<>(1), true, unimods, nonUnimods);
    assertEquals(1, unimods.size());
    assertEquals("Gln->pyro-Glu (N-term Q)", unimods.iterator().next().name);
    assertTrue(nonUnimods.isEmpty());
  }
}