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

package org.nesvilab.fragpipe;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;

import java.util.Map;
import java.util.Properties;
import org.junit.Test;
import org.nesvilab.fragpipe.tools.philosopher.GroupFdr;

/**
 * The MSFragger tab no longer has Group variable: Philosopher groups the PSMs for the group FDR itself, as the Group
 * FDR row of the FDR filter and report panel sets. A workflow or UI cache that grouped with it, or with the Filter
 * field's --mods, loads with the row set to match, and the UI cache drops the old key.
 */
public class RemovedGroupVariableTest {

  /** The defaults a workflow without a setting loads it at, as the built tabs give them. */
  private static final Map<String, String> DEFAULTS = Map.of(GroupFdr.KEY, "none", GroupFdr.KEY_COMMON_MODS, "",
      "phi-report.filter", "", "phi-report.filter-method", "Sequential");

  /** A workflow is migrated before the defaults fill the row in, which would leave its old settings unread. */
  @Test
  public void aWorkflowLoadsTheRowItGroupedWith() {
    final Properties workflow = new Properties();
    workflow.setProperty(GroupFdr.OLD_MSFRAGGER_KEY, "2");
    workflow.setProperty("phi-report.filter", "--sequential --group");
    final Map<String, String> settings = Fragpipe.settingsToLoad(workflow, true, DEFAULTS);
    assertEquals("pe", settings.get(GroupFdr.KEY));
    assertEquals("", settings.get(GroupFdr.KEY_COMMON_MODS));
    // --sequential goes to the Method row
    assertEquals("", settings.get("phi-report.filter"));
    assertEquals("Sequential", settings.get("phi-report.filter-method"));
    assertFalse(settings.containsKey(GroupFdr.OLD_MSFRAGGER_KEY));
  }

  @Test
  public void aWorkflowWithModsLoadsModifications() {
    final Properties workflow = new Properties();
    workflow.setProperty("phi-report.filter", "--sequential --mods M:15.9949,n:42.0106");
    final Map<String, String> settings = Fragpipe.settingsToLoad(workflow, true, DEFAULTS);
    assertEquals("mods", settings.get(GroupFdr.KEY));
    assertEquals("M:15.9949,n:42.0106", settings.get(GroupFdr.KEY_COMMON_MODS));
    assertEquals("", settings.get("phi-report.filter"));
    assertEquals("Sequential", settings.get("phi-report.filter-method"));
  }

  /** A workflow that says nothing of grouping loads the defaults. */
  @Test
  public void aWorkflowWithoutGroupingLoadsTheDefaults() {
    final Properties workflow = new Properties();
    workflow.setProperty("phi-report.filter", "--picked");
    final Map<String, String> settings = Fragpipe.settingsToLoad(workflow, true, DEFAULTS);
    assertEquals("none", settings.get(GroupFdr.KEY));
    // --picked goes to the Picked protein FDR check box
    assertEquals("", settings.get("phi-report.filter"));
    assertEquals("true", settings.get("phi-report.picked-fdr"));
  }

  @Test
  public void theUiCacheGetsTheRowAndDropsTheOldKey() {
    final Properties cache = new Properties();
    cache.setProperty(GroupFdr.OLD_MSFRAGGER_KEY, "1");
    cache.setProperty("phi-report.filter", "--sequential --group");
    cache.setProperty("workflow.ram", "0");

    Fragpipe.dropRemovedSettings(cache);

    assertFalse(cache.containsKey(GroupFdr.OLD_MSFRAGGER_KEY));
    assertEquals("ntt", cache.getProperty(GroupFdr.KEY));
    assertEquals("--sequential", cache.getProperty("phi-report.filter"));
    assertEquals("0", cache.getProperty("workflow.ram"));
  }
}
