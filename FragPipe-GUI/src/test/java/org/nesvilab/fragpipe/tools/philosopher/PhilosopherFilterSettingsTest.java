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

package org.nesvilab.fragpipe.tools.philosopher;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import java.util.HashMap;
import java.util.List;
import java.util.Map;
import org.junit.Test;
import org.nesvilab.fragpipe.api.FragpipeCacheUtils;

/**
 * Settings saved before the FDR filter and report panel had its Method and FDR rows, which set the method, the picked
 * protein FDR and the thresholds in the Filter field's text, load with them in their own keys; a 2D workflow with a
 * group FDR loads as Sequential; and a 2D workflow with a group FDR, or with a protein FDR other than 0.01, is noted.
 */
public class PhilosopherFilterSettingsTest {

  private static final String FILTER = "phi-report.filter";
  private static final String METHOD = "phi-report.filter-method";
  private static final String PICKED = "phi-report.picked-fdr";
  private static final String PSM = "phi-report.psm-fdr";
  private static final String ION = "phi-report.ion-fdr";
  private static final String PEP = "phi-report.pep-fdr";
  private static final String PROT = "phi-report.prot-fdr";
  private static final String DONT_USE_PROTXML = "phi-report.dont-use-prot-proph-file";
  private static final String GROUP_FDR = "phi-report.group-fdr";

  private static Map<String, String> migrated(String... keyValues) {
    final Map<String, String> settings = new HashMap<>();
    for (int i = 0; i < keyValues.length; i += 2) {
      settings.put(keyValues[i], keyValues[i + 1]);
    }
    PhilosopherFilterSettings.migrateWorkflow(settings);
    return settings;
  }

  /** The Filter text of an old HLA workflow: Sequential, protein FDR 1, no picked FDR, and the other flags kept. */
  @Test
  public void anOldFilterTextGivesItsThresholdsMethodAndPicked() {
    assertEquals(Map.of(FILTER, "--mods M:15.9949,n:42.0106", METHOD, "Sequential", PICKED, "false", PROT, "1"),
        migrated(FILTER, "--sequential --prot 1 --mods M:15.9949,n:42.0106"));
    assertEquals(Map.of(FILTER, "--mapmods", METHOD, "Sequential", PICKED, "true", PSM, "0.02", ION, "0.03", PEP,
        "0.04", PROT, "0.05"),
        migrated(FILTER, "--psm 0.02 --sequential --ion=0.03 --picked --pep 0.04 --prot 0.05 --mapmods"));
  }

  /** Philosopher filters in 2D given a prot.xml and neither flag, so an old DIA workflow's text gives 2D. */
  @Test
  public void neitherFlagGives2D() {
    assertEquals(Map.of(FILTER, "--minPepLen 8", METHOD, "2D", PICKED, "true", PROT, "0.01"),
        migrated(FILTER, "--picked --prot 0.01 --minPepLen 8"));
    assertEquals(Map.of(FILTER, "", METHOD, "2D", PICKED, "false"), migrated(FILTER, ""));
  }

  @Test
  public void eachMethodFlagGivesItsMethodAndLeavesTheText() {
    assertEquals(Map.of(FILTER, "--mapmods", METHOD, "2D", PICKED, "false"), migrated(FILTER, "--2d --mapmods"));
    assertEquals(Map.of(FILTER, "--mapmods", METHOD, "2D", PICKED, "false"),
        migrated(FILTER, "--sequential=false --mapmods"));
    assertEquals(Map.of(FILTER, "--mapmods", METHOD, "Sequential", PICKED, "false"),
        migrated(FILTER, "--sequential=true --mapmods"));
    // Philosopher's sequential filter goes first
    assertEquals(Map.of(FILTER, "--mapmods", METHOD, "Sequential", PICKED, "false"),
        migrated(FILTER, "--2d --mapmods --sequential"));
  }

  @Test
  public void pickedGivesThePickedProteinFdrAndLeavesTheText() {
    assertEquals(Map.of(FILTER, "--mapmods", METHOD, "Sequential", PICKED, "true"),
        migrated(FILTER, "--sequential --picked --mapmods"));
    assertEquals(Map.of(FILTER, "--mapmods", METHOD, "Sequential", PICKED, "false"),
        migrated(FILTER, "--sequential --picked=false --mapmods"));
    // settings that have the key keep it
    assertEquals(Map.of(FILTER, "--mapmods", METHOD, "Sequential", PICKED, "true"),
        migrated(FILTER, "--sequential --mapmods", PICKED, "true"));
  }

  /** A key the settings have keeps its value, and the text its flag, which the run ignores with a warning. */
  @Test
  public void aKeyTheSettingsHaveWins() {
    assertEquals(Map.of(FILTER, "--sequential --prot 1 --picked", METHOD, "2D", PICKED, "false", PROT, "0.05"),
        migrated(FILTER, "--sequential --prot 1 --picked", METHOD, "2D", PICKED, "false", PROT, "0.05"));
  }

  /** Settings without the Filter text are left as they are, but for the case of a method written by hand. */
  @Test
  public void settingsWithoutTheFilterTextAreLeftAsTheyAre() {
    assertEquals(Map.of(PROT, "0.05"), migrated(PROT, "0.05"));
    assertEquals(Map.of(METHOD, "2D"), migrated(METHOD, "2d"));
    assertEquals(Map.of(METHOD, "Sequential"), migrated(METHOD, " sequential"));
    assertEquals(Map.of(METHOD, "--2d"), migrated(METHOD, "--2d"));
  }

  /** A threshold flag without a number leaves the text and sets nothing; the last of two flags sets the threshold. */
  @Test
  public void aThresholdFlagWithoutANumberSetsNothing() {
    assertEquals(Map.of(FILTER, "--mapmods", METHOD, "Sequential", PICKED, "false"),
        migrated(FILTER, "--prot --mapmods --sequential"));
    assertEquals(Map.of(FILTER, "--mapmods", METHOD, "Sequential", PICKED, "false", PROT, "1"),
        migrated(FILTER, "--sequential --prot 0.01 --mapmods --prot 1"));
    assertEquals(Map.of(FILTER, "--mapmods", METHOD, "Sequential", PICKED, "false"),
        migrated(FILTER, "--sequential --prot=x --mapmods"));
  }

  /** Flags that start like the method, picked and threshold flags are other flags. */
  @Test
  public void otherFlagsAreKept() {
    assertEquals(Map.of(FILTER, "--protProb 0.9 --pepProb 0.5 --sequentialx --pickedx", METHOD, "2D", PICKED,
        "false"), migrated(FILTER, "--protProb 0.9 --pepProb 0.5 --sequentialx --pickedx"));
  }

  /** Settings whose method is 2D get its protein FDR, 0.01; others are left as they are. */
  @Test
  public void twoDSettingsGetProteinFdr001() {
    for (Map<String, String> twoD : List.of(Map.of(METHOD, "2D", PROT, "0.05"), Map.of(METHOD, "2D"),
        Map.of(METHOD, "2D", PROT, "0.05", DONT_USE_PROTXML, "true"))) {
      final Map<String, String> settings = new HashMap<>(twoD);
      PhilosopherFilterSettings.fixTwoDProtFdr(settings);
      final Map<String, String> expected = new HashMap<>(twoD);
      expected.put(PROT, "0.01");
      assertEquals(twoD.toString(), expected, settings);
    }
    for (Map<String, String> other : List.of(Map.of(METHOD, "Sequential", PROT, "0.05"), Map.of(PROT, "0.05"),
        Map.of(METHOD, "--2d", PROT, "0.05"), Map.<String, String>of())) {
      final Map<String, String> settings = new HashMap<>(other);
      PhilosopherFilterSettings.fixTwoDProtFdr(settings);
      assertEquals(other.toString(), other, settings);
    }
  }

  @Test
  public void aTwoDWorkflowWithAnotherProteinFdrIsNoted() {
    final List<String> notes = PhilosopherFilterSettings.workflowNotes(Map.of(METHOD, "2D", PROT, "0.05"));
    assertEquals(1, notes.size());
    assertTrue(notes.get(0), notes.get(0).startsWith("WARNING: "));
    assertTrue(notes.get(0), notes.get(0).contains("filters at protein FDR 0.01"));
    assertTrue(notes.get(0), notes.get(0).contains("protein FDR, 0.05, is not used"));
    // an old DIA workflow's text
    assertEquals(1, PhilosopherFilterSettings.workflowNotes(Map.of(FILTER, "--picked --prot 0.05")).size());
  }

  /**
   * Settings whose method is 2D and whose Group FDR is not None, by its value in any case or its label as loading reads
   * it, become Sequential; others are left as they are.
   */
  @Test
  public void twoDSettingsWithAGroupFdrBecomeSequential() {
    for (String group : List.of("ntt", "pe", "mods", "MODS", "Modifications")) {
      final Map<String, String> settings = new HashMap<>(Map.of(METHOD, "2D", GROUP_FDR, group, PROT, "0.05"));
      assertTrue(group, PhilosopherFilterSettings.fixGroupFdrMethod(settings));
      assertEquals(group, Map.of(METHOD, "Sequential", GROUP_FDR, group, PROT, "0.05"), settings);
    }
    for (Map<String, String> other : List.of(Map.of(METHOD, "2D", GROUP_FDR, "none"), Map.of(METHOD, "2D"),
        Map.of(METHOD, "2D", GROUP_FDR, "other"), Map.of(METHOD, "Sequential", GROUP_FDR, "mods"),
        Map.of(GROUP_FDR, "mods"), Map.of(METHOD, "--2d", GROUP_FDR, "mods"), Map.<String, String>of())) {
      final Map<String, String> settings = new HashMap<>(other);
      assertFalse(other.toString(), PhilosopherFilterSettings.fixGroupFdrMethod(settings));
      assertEquals(other.toString(), other, settings);
    }
  }

  /**
   * Loading turns a 2D workflow with a group FDR Sequential before the 2D method's protein FDR is set, so it keeps its
   * own; so too an old workflow whose Filter text grouped by --mods without --sequential, which Philosopher ran in 2D.
   */
  @Test
  public void loadingTurnsTwoDWithAGroupFdrSequentialAndKeepsItsProteinFdr() {
    final Map<String, String> settings = new HashMap<>(Map.of(METHOD, "2D", GROUP_FDR, "pe", PROT, "0.05"));
    FragpipeCacheUtils.migrateSettings(settings);
    assertEquals("Sequential", settings.get(METHOD));
    assertEquals("0.05", settings.get(PROT));

    final Map<String, String> old = new HashMap<>(Map.of(FILTER, "--mods M:15.9949 --prot 0.05 --mapmods"));
    FragpipeCacheUtils.migrateSettings(old);
    assertEquals("mods", old.get(GROUP_FDR));
    assertEquals("Sequential", old.get(METHOD));
    assertEquals("0.05", old.get(PROT));
    assertEquals("--mapmods", old.get(FILTER));

    final Map<String, String> twoD = new HashMap<>(Map.of(METHOD, "2D", GROUP_FDR, "none", PROT, "0.05"));
    FragpipeCacheUtils.migrateSettings(twoD);
    assertEquals("2D", twoD.get(METHOD));
    assertEquals("0.01", twoD.get(PROT));
  }

  /** A 2D workflow with a group FDR is noted once, for its method, whatever its protein FDR. */
  @Test
  public void aTwoDWorkflowWithAGroupFdrIsNoted() {
    for (Map<String, String> workflow : List.of(Map.of(METHOD, "2D", GROUP_FDR, "mods", PROT, "0.05"),
        Map.of(METHOD, "2D", GROUP_FDR, "mods", PROT, "0.01"),
        Map.of(METHOD, "2D", GROUP_FDR, "mods", DONT_USE_PROTXML, "true"),
        Map.of(FILTER, "--mods M:15.9949 --prot 0.05"))) {
      final List<String> notes = PhilosopherFilterSettings.workflowNotes(workflow);
      assertEquals(workflow.toString(), 1, notes.size());
      assertTrue(notes.get(0), notes.get(0).startsWith("WARNING: "));
      assertTrue(notes.get(0), notes.get(0).contains("Sequential method only"));
      assertTrue(notes.get(0), notes.get(0).contains("Group FDR is 'Modifications'"));
      assertTrue(notes.get(0), notes.get(0).contains("its method, 2D, loads as Sequential"));
    }
    assertEquals(List.of(), PhilosopherFilterSettings.workflowNotes(
        Map.of(METHOD, "Sequential", GROUP_FDR, "mods", PROT, "0.05")));
  }

  @Test
  public void otherWorkflowsAreNotNoted() {
    for (Map<String, String> workflow : List.of(Map.of(METHOD, "2D", PROT, "0.01"), Map.of(METHOD, "2D", PROT, "0.010"),
        Map.of(METHOD, "Sequential", PROT, "0.05"), Map.of(METHOD, "2D"), Map.of(FILTER, "--sequential --prot 1"),
        Map.of(FILTER, "--picked --prot 0.01"), Map.of(METHOD, "2D", PROT, "0.05", DONT_USE_PROTXML, "true"),
        Map.<String, String>of())) {
      assertEquals(workflow.toString(), List.of(), PhilosopherFilterSettings.workflowNotes(workflow));
    }
  }
}
