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
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.junit.Assume;
import org.junit.Test;
import org.nesvilab.fragpipe.api.FragpipeCacheUtils;
import org.nesvilab.fragpipe.api.PropsFile;
import org.nesvilab.fragpipe.tools.philosopher.GroupFdr.Mode;
import org.nesvilab.fragpipe.tools.philosopher.GroupFdr.Setting;
import org.nesvilab.utils.StringUtils;

/**
 * The Group FDR row's flags for philosopher filter, and the settings saved before it: the MSFragger tab's group
 * variable with the Filter field's {@code --group}, or the Filter field's {@code --mods}, load as the row.
 */
public class GroupFdrTest {

  private static Map<String, String> settings(String... kv) {
    final Map<String, String> m = new HashMap<>();
    for (int i = 0; i < kv.length; i += 2) {
      m.put(kv[i], kv[i + 1]);
    }
    return m;
  }

  /** A saved mode reads as loading reads it: its value in any case, or its label; anything else is None. */
  @Test
  public void aSavedModeReadsAsLoadingReadsIt() {
    for (Mode m : Mode.values()) {
      assertEquals(m, Mode.ofSaved(m.value));
      assertEquals(m, Mode.ofSaved(m.value.toUpperCase()));
      assertEquals(m, Mode.ofSaved(m.label));
    }
    assertEquals(Mode.NONE, Mode.ofSaved(null));
    assertEquals(Mode.NONE, Mode.ofSaved(""));
    assertEquals(Mode.NONE, Mode.ofSaved("delta"));
    assertEquals(Mode.NONE, Mode.ofSaved("modifications"));
  }

  @Test
  public void noneAddsNoFlag() {
    assertEquals(List.of(), GroupFdr.filterArgs(Setting.NONE));
    assertEquals(List.of(), GroupFdr.filterArgs(new Setting(Mode.NONE, "M:15.9949")));
  }

  @Test
  public void eachModeNamesItsVariable() {
    assertEquals(List.of("--group", "ntt"), GroupFdr.filterArgs(new Setting(Mode.ENZYMATIC_TERMINI, "")));
    assertEquals(List.of("--group", "pe"), GroupFdr.filterArgs(new Setting(Mode.PROTEIN_EVIDENCE, "M:15.9949")));
    assertEquals(List.of("--group", "mods", "--mods", "M:15.9949,n:42.0106"),
        GroupFdr.filterArgs(new Setting(Mode.MODIFICATIONS, " M:15.9949,n:42.0106 ")));
  }

  /** With no Common modification, every modified PSM is in one group: no --mods. */
  @Test
  public void modificationsWithoutCommonOnesPassNoList() {
    assertEquals(List.of("--group", "mods"), GroupFdr.filterArgs(new Setting(Mode.MODIFICATIONS, "")));
    assertEquals(List.of("--group", "mods"), GroupFdr.filterArgs(new Setting(Mode.MODIFICATIONS, null)));
  }

  /** Grouping by protein evidence needs the alternative proteins in the pepXML, which MSFragger only reports if asked. */
  @Test
  public void proteinEvidenceWithoutAlternativeProteinsIsWarnedOf() {
    final Setting pe = new Setting(Mode.PROTEIN_EVIDENCE, "");
    assertTrue(GroupFdr.alternativeProteinsWarning(pe, true, false).contains("Report alternative proteins"));
    assertNull(GroupFdr.alternativeProteinsWarning(pe, true, true));
    assertNull("pepXML files from an earlier run", GroupFdr.alternativeProteinsWarning(pe, false, false));
    for (Mode m : List.of(Mode.NONE, Mode.ENZYMATIC_TERMINI, Mode.MODIFICATIONS)) {
      assertNull(m.label, GroupFdr.alternativeProteinsWarning(new Setting(m, ""), true, false));
    }
  }

  @Test
  public void theComboItemsAreTheModesLabels() {
    assertEquals(List.of("None", "Number of enzymatic termini", "Protein evidence from FASTA file", "Modifications"),
        Mode.labels());
    for (Mode m : Mode.values()) {
      assertEquals(m, Mode.ofLabel(m.label));
    }
    assertEquals(Mode.NONE, Mode.ofLabel("something else"));
    assertEquals(Mode.NONE, Mode.ofLabel(null));
  }

  /**
   * Each item text has a translation to the value workflows save, so that saving a workflow does not fail, and the
   * value loads as the item.
   */
  @Test
  public void eachItemTranslatesToItsValue() {
    for (Mode m : Mode.values()) {
      assertEquals(m.label, m.value, FragpipeCacheUtils.translateValueFromUi(GroupFdr.KEY, m.label));
      assertEquals(m.value, m.label,
          FragpipeCacheUtils.translateValuesToUi(new HashMap<>(Map.of(GroupFdr.KEY, m.value))).get(GroupFdr.KEY));
    }
  }

  /** Group variable 2 with --group: grouped by the protein evidence. */
  @Test
  public void groupVariableTwoWithGroupIsProteinEvidence() {
    final Map<String, String> s = settings(GroupFdr.OLD_MSFRAGGER_KEY, "2", GroupFdr.KEY_FILTER,
        "--sequential --group");
    assertTrue(GroupFdr.migrateWorkflow(s));
    assertEquals("pe", s.get(GroupFdr.KEY));
    assertEquals("", s.get(GroupFdr.KEY_COMMON_MODS));
    assertEquals("--sequential", s.get(GroupFdr.KEY_FILTER));
    assertFalse(s.containsKey(GroupFdr.OLD_MSFRAGGER_KEY));
  }

  @Test
  public void groupVariableOneWithGroupIsEnzymaticTermini() {
    final Map<String, String> s = settings(GroupFdr.OLD_MSFRAGGER_KEY, "1", GroupFdr.KEY_FILTER,
        "--group --sequential --picked");
    assertTrue(GroupFdr.migrateWorkflow(s));
    assertEquals("ntt", s.get(GroupFdr.KEY));
    assertEquals("--sequential --picked", s.get(GroupFdr.KEY_FILTER));
  }

  /** --mods with its list: grouped by modifications, the list the Common ones. */
  @Test
  public void modsIsModificationsWithItsCommonList() {
    final Map<String, String> s = settings(GroupFdr.OLD_MSFRAGGER_KEY, "0", GroupFdr.KEY_FILTER,
        "--sequential --mods M:15.9949,n:42.0106,N:0.9840 --picked");
    assertTrue(GroupFdr.migrateWorkflow(s));
    assertEquals("mods", s.get(GroupFdr.KEY));
    assertEquals("M:15.9949,n:42.0106,N:0.9840", s.get(GroupFdr.KEY_COMMON_MODS));
    assertEquals("--sequential --picked", s.get(GroupFdr.KEY_FILTER));
  }

  @Test
  public void modsWithAnEqualsSignIsReadToo() {
    final Map<String, String> s = settings(GroupFdr.KEY_FILTER, "--mods=M:15.9949 --sequential");
    assertTrue(GroupFdr.migrateWorkflow(s));
    assertEquals("mods", s.get(GroupFdr.KEY));
    assertEquals("M:15.9949", s.get(GroupFdr.KEY_COMMON_MODS));
    assertEquals("--sequential", s.get(GroupFdr.KEY_FILTER));
  }

  /** With group variable 0, MSFragger gave every PSM one group, so --group grouped nothing: it goes. */
  @Test
  public void groupWithGroupVariableZeroGroupedNothing() {
    final Map<String, String> s = settings(GroupFdr.OLD_MSFRAGGER_KEY, "0", GroupFdr.KEY_FILTER,
        "--sequential --group");
    assertTrue(GroupFdr.migrateWorkflow(s));
    assertEquals("none", s.get(GroupFdr.KEY));
    assertEquals("--sequential", s.get(GroupFdr.KEY_FILTER));
  }

  /** A group variable without --group was never used by the filter. */
  @Test
  public void groupVariableWithoutGroupIsNone() {
    final Map<String, String> s = settings(GroupFdr.OLD_MSFRAGGER_KEY, "2", GroupFdr.KEY_FILTER, "--sequential");
    assertTrue(GroupFdr.migrateWorkflow(s));
    assertEquals("none", s.get(GroupFdr.KEY));
    assertEquals("--sequential", s.get(GroupFdr.KEY_FILTER));
  }

  /** Settings saved with the row keep it, and their Filter field, as they are. */
  @Test
  public void settingsWithTheRowAreLeftAsTheyAre() {
    final Map<String, String> s = settings(GroupFdr.OLD_MSFRAGGER_KEY, "2", GroupFdr.KEY, "ntt",
        GroupFdr.KEY_FILTER, "--sequential --group");
    assertFalse(GroupFdr.migrateWorkflow(s));
    assertEquals("ntt", s.get(GroupFdr.KEY));
    assertEquals("--sequential --group", s.get(GroupFdr.KEY_FILTER));
    assertFalse("the old key goes", s.containsKey(GroupFdr.OLD_MSFRAGGER_KEY));
  }

  /** Philosopher 5.2 dropped --delta and stops at it: it goes from the Filter field, whether the row is set or not. */
  @Test
  public void deltaGoesFromTheFilterField() {
    final Map<String, String> withRow = settings(GroupFdr.KEY, "pe", GroupFdr.KEY_FILTER, "--sequential --delta");
    assertTrue(GroupFdr.migrateWorkflow(withRow));
    assertEquals("pe", withRow.get(GroupFdr.KEY));
    assertEquals("--sequential", withRow.get(GroupFdr.KEY_FILTER));

    final Map<String, String> withoutRow = settings(GroupFdr.KEY_FILTER, "--delta --sequential");
    assertTrue(GroupFdr.migrateWorkflow(withoutRow));
    assertNull("--delta says nothing about the row", withoutRow.get(GroupFdr.KEY));
    assertEquals("--sequential", withoutRow.get(GroupFdr.KEY_FILTER));

    final Properties cache = new Properties();
    cache.setProperty(GroupFdr.KEY, "none");
    cache.setProperty(GroupFdr.KEY_FILTER, "--sequential --delta");
    GroupFdr.migrateCache(cache);
    assertEquals("--sequential", cache.getProperty(GroupFdr.KEY_FILTER));
    assertEquals("none", cache.getProperty(GroupFdr.KEY));
  }

  /** Settings with neither the old key nor a group flag say nothing about the row. */
  @Test
  public void settingsThatSayNothingAreLeftAlone() {
    final Map<String, String> s = settings(GroupFdr.KEY_FILTER, "--sequential --picked");
    assertFalse(GroupFdr.migrateWorkflow(s));
    assertNull(s.get(GroupFdr.KEY));
    assertEquals("--sequential --picked", s.get(GroupFdr.KEY_FILTER));
  }

  /** The UI cache gets the row, and loses the old key whatever it held. */
  @Test
  public void theUiCacheGetsTheRowAndLosesTheOldKey() {
    final Properties cache = new Properties();
    cache.setProperty(GroupFdr.OLD_MSFRAGGER_KEY, "1");
    cache.setProperty(GroupFdr.KEY_FILTER, "--sequential --group");
    cache.setProperty("workflow.ram", "0");
    GroupFdr.migrateCache(cache);
    assertEquals("ntt", cache.getProperty(GroupFdr.KEY));
    assertEquals("", cache.getProperty(GroupFdr.KEY_COMMON_MODS));
    assertEquals("--sequential", cache.getProperty(GroupFdr.KEY_FILTER));
    assertFalse(cache.containsKey(GroupFdr.OLD_MSFRAGGER_KEY));
    assertEquals("0", cache.getProperty("workflow.ram"));

    final Properties saved = new Properties();
    saved.setProperty(GroupFdr.OLD_MSFRAGGER_KEY, "0");
    saved.setProperty(GroupFdr.KEY, "pe");
    GroupFdr.migrateCache(saved);
    assertEquals("pe", saved.getProperty(GroupFdr.KEY));
    assertFalse(saved.containsKey(GroupFdr.OLD_MSFRAGGER_KEY));
  }

  /**
   * The built-in workflows and the example job carry the row and not the old key, and leave the group FDR to the row:
   * their Filter fields have no --group or --mods, and no --delta, which Philosopher no longer takes.
   */
  @Test
  public void theBuiltInWorkflowsCarryTheRow() throws Exception {
    final Path dir = Paths.get("..", "workflows");
    Assume.assumeTrue("no built-in workflows next to the GUI project", Files.isDirectory(dir));
    final List<Path> files;
    try (Stream<Path> s = Files.list(dir)) {
      files = s.filter(p -> p.toString().endsWith(".workflow")).sorted().collect(Collectors.toCollection(ArrayList::new));
    }
    assertFalse(files.isEmpty());
    final Path exampleJob = Paths.get("..", "jobs", "example_job.workflow");
    if (Files.isRegularFile(exampleJob)) {
      files.add(exampleJob);
    }
    final Map<String, String> grouped = new HashMap<>();
    for (Path file : files) {
      final PropsFile workflow = new PropsFile(file, "test");
      workflow.load();
      assertFalse(file.toString(), workflow.containsKey(GroupFdr.OLD_MSFRAGGER_KEY));
      final String mode = workflow.getProperty(GroupFdr.KEY);
      assertTrue(file + ": " + mode, Stream.of(Mode.values()).anyMatch(m -> m.value.equals(mode)));
      assertTrue(file.toString(), workflow.containsKey(GroupFdr.KEY_COMMON_MODS));
      final List<String> filter = StringUtils.splitCommandLine(workflow.getProperty(GroupFdr.KEY_FILTER, ""));
      for (String flag : List.of(GroupFdr.FLAG_GROUP, GroupFdr.FLAG_MODS, GroupFdr.FLAG_DELTA)) {
        assertTrue(file + ": " + flag, filter.stream().noneMatch(t -> t.equals(flag) || t.startsWith(flag + "=")));
      }
      if (!mode.equals("none")) {
        grouped.put(file.getFileName().toString(), mode + " " + workflow.getProperty(GroupFdr.KEY_COMMON_MODS));
      }
    }
    assertEquals(Map.of("FPOP.workflow", "mods M:15.9949,n:42.0106",
        "HiP-Frag.workflow", "mods M:15.9949,n:42.0106,n:56.0262,K:56.0262,S:56.0262,T:56.0262,Y:56.0262,K:70.0419,"
            + "K:42.0106,K:42.047,K:28.0313,R:10.0083,n:119.0371,S:-18.0106,E:-18.0106",
        "Nonspecific-HLA-customDB-groupFDR.workflow", "pe ",
        "Nonspecific-HLA-glyco.workflow", "mods M:15.9949,n:42.0106",
        "Nonspecific-HLA-phospho.workflow", "mods M:15.9949,n:42.0106",
        "citrullination.workflow", "mods M:15.9949,n:42.0106,N:0.9840,Q:0.9840"), grouped);
  }
}
