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
import static org.junit.Assert.assertTrue;

import java.util.HashMap;
import java.util.Map;
import java.util.Properties;
import org.junit.Test;
import org.nesvilab.fragpipe.tools.diann.DiannPanel;

/**
 * The DIA-NN executable, which FragPipe does not include, is set in the DIA panel of the Quant tab
 * and names a file on this computer. It lives in the UI cache, no saved workflow carries it, and a workflow without it
 * leaves it as it is; a headless run's workflow file can set it, and one that sets it blank leaves it as it is. The
 * Config tab's old key for it is dropped from the UI cache, and the command line no longer sets it.
 */
public class DiannExecutableSettingTest {

  private static final String KEY = DiannPanel.KEY_EXECUTABLE_PATH;
  private static final String PATH = "/opt/diann/diann-linux";

  @Test
  public void theKeyIsTheQuantTabsAndNoWorkflowCarriesIt() {
    assertEquals("diann.executable-path", KEY);
    assertFalse(WorkflowDefaults.isCarried(KEY));
    assertTrue("the tab's other settings are carried", WorkflowDefaults.isCarried("diann.run-diann"));
  }

  /** So loading a workflow, in the GUI or headless, never blanks the executable the UI cache set. */
  @Test
  public void aWorkflowWithoutItLeavesItAsItIs() {
    final Properties workflow = new Properties();
    workflow.setProperty("diann.run-diann", "true");

    final Map<String, String> settings = Fragpipe.settingsToLoad(workflow, true, defaults());

    assertFalse(settings.containsKey(KEY));
    assertEquals("false", settings.get("fragdia.run-fragdia"));
  }

  /** A headless run loads its workflow file as it is, so the file can name the DIA-NN to run. */
  @Test
  public void aWorkflowThatSetsItIsLoadedWithIt() {
    final Properties workflow = new Properties();
    workflow.setProperty(KEY, PATH);

    Fragpipe.removeBlankDiannExecutable(workflow);

    assertEquals(PATH, Fragpipe.settingsToLoad(workflow, true, defaults()).get(KEY));
  }

  /**
   * A headless run's workflow that sets it blank, as a run's own fragpipe.workflow does when no DIA-NN executable was
   * set, sets none, so the path the UI cache set stays.
   */
  @Test
  public void aWorkflowThatSetsItBlankKeepsTheCachedOne() {
    for (String blank : new String[] {"", "  "}) {
      final Properties workflow = new Properties();
      workflow.setProperty(KEY, blank);
      workflow.setProperty("diann.run-diann", "true");

      Fragpipe.removeBlankDiannExecutable(workflow);
      final Map<String, String> settings = Fragpipe.settingsToLoad(workflow, true, defaults());

      assertFalse("[" + blank + "]", settings.containsKey(KEY));
      assertEquals("true", settings.get("diann.run-diann"));
    }
  }

  @Test
  public void theUiCacheLoadsIt() {
    final Properties cache = new Properties();
    cache.setProperty(KEY, PATH);

    assertEquals(Map.of(KEY, PATH), Fragpipe.settingsToLoad(cache, false, defaults()));
  }

  /** The path the Config tab saved is not carried over: the user sets DIA-NN again in the Quant tab. */
  @Test
  public void theConfigTabsOldKeyIsDroppedFromTheUiCache() {
    final Properties cache = new Properties();
    cache.setProperty("fragpipe-config.bin-diann", "C:\\DIA-NN\\1.9.2\\DiaNN.exe");
    cache.setProperty("fragpipe-config.bin-python", "python3");
    cache.setProperty("ptmprophet.run-ptmprophet", "true");
    cache.setProperty(KEY, PATH);

    Fragpipe.dropRemovedSettings(cache);

    assertFalse(cache.containsKey("fragpipe-config.bin-diann"));
    assertFalse(cache.containsKey("ptmprophet.run-ptmprophet"));
    assertEquals("python3", cache.getProperty("fragpipe-config.bin-python"));
    assertEquals(PATH, cache.getProperty(KEY));
  }

  @Test
  public void theCommandLineNoLongerSetsIt() {
    final String help = Fragpipe.help();
    assertFalse(help, help.contains("--config-diann"));
  }

  /** The tabs' defaults: the executable's field is blank until it is set. */
  private static Map<String, String> defaults() {
    final Map<String, String> defaults = new HashMap<>();
    defaults.put(KEY, "");
    defaults.put("diann.run-diann", "false");
    defaults.put("fragdia.run-fragdia", "false");
    return defaults;
  }
}
