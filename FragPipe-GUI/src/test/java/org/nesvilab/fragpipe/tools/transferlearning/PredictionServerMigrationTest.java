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

package org.nesvilab.fragpipe.tools.transferlearning;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import java.util.HashMap;
import java.util.Map;
import org.junit.Test;

/**
 * Settings saved before the Config tab had the "Use an AlphaPeptDeep prediction server" checkbox,
 * this computer's UI cache or a workflow file, have the credential file's key and not the
 * checkbox's. The credential file was then the whole of the backend decision, so they load with the
 * checkbox as it says: checked when it names a file, unchecked when it is blank. Settings that have
 * the checkbox's key keep it, and settings without the credential file's key say nothing about the
 * checkbox. No panel is built, so none of this needs a display; TabConfigPredictionServerTest loads
 * such settings into the tab.
 */
public class PredictionServerMigrationTest {

  private static final String KEY_USE_SERVER = PredictionServerPanel.PREFIX + PredictionServerPanel.KEY_USE_SERVER;
  private static final String KEY_CREDENTIAL = PredictionServerPanel.PREFIX + PredictionServerPanel.KEY_CREDENTIAL;

  @Test
  public void theKeysAreTheConfigTabs() {
    assertEquals("fragpipe-config.use-prediction-server", KEY_USE_SERVER);
    assertEquals("fragpipe-config.prediction-server-credential", KEY_CREDENTIAL);
  }

  @Test
  public void settingsNamingACredentialFileCheckTheBox() {
    final Map<String, String> settings = new HashMap<>(Map.of(KEY_CREDENTIAL, "C:\\keys\\server.key", "workdir", "out"));
    assertTrue(PredictionServerPanel.migrateWorkflow(settings));
    assertEquals(Map.of(KEY_USE_SERVER, "true", KEY_CREDENTIAL, "C:\\keys\\server.key", "workdir", "out"), settings);
  }

  /** The fragpipe.workflow an earlier FragCast run wrote carries the credential file's key empty. */
  @Test
  public void settingsWithABlankCredentialFileUncheckTheBox() {
    for (String blank : new String[]{"", "  ", null}) {
      final Map<String, String> settings = new HashMap<>();
      settings.put(KEY_CREDENTIAL, blank);
      assertTrue("\"" + blank + "\"", PredictionServerPanel.migrateWorkflow(settings));
      assertEquals("\"" + blank + "\"", "false", settings.get(KEY_USE_SERVER));
      assertEquals(blank, settings.get(KEY_CREDENTIAL));
    }
  }

  /** A saved workflow leaves the Config tab out; loading one leaves the checkbox as it is. */
  @Test
  public void settingsWithoutTheCredentialFileSayNothingAboutTheBox() {
    final Map<String, String> settings = new HashMap<>(Map.of("workdir", "out"));
    assertFalse(PredictionServerPanel.migrateWorkflow(settings));
    assertEquals(Map.of("workdir", "out"), settings);

    final Map<String, String> none = new HashMap<>();
    assertFalse(PredictionServerPanel.migrateWorkflow(none));
    assertTrue(none.isEmpty());
  }

  @Test
  public void settingsWithTheCheckboxKeepIt() {
    for (String saved : new String[]{"true", "false"}) {
      for (String credential : new String[]{"", "server.key"}) {
        final Map<String, String> settings = new HashMap<>(Map.of(KEY_USE_SERVER, saved, KEY_CREDENTIAL, credential));
        assertFalse(saved + ", \"" + credential + "\"", PredictionServerPanel.migrateWorkflow(settings));
        assertEquals(Map.of(KEY_USE_SERVER, saved, KEY_CREDENTIAL, credential), settings);
      }
      final Map<String, String> alone = new HashMap<>(Map.of(KEY_USE_SERVER, saved));
      assertFalse(saved, PredictionServerPanel.migrateWorkflow(alone));
      assertEquals(Map.of(KEY_USE_SERVER, saved), alone);
    }
  }
}
