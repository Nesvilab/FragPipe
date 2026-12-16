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

import java.awt.GraphicsEnvironment;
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
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.PropsFile;
import org.nesvilab.fragpipe.messages.NoteConfigIonQuant;
import org.nesvilab.fragpipe.tools.ionquant.QuantPanelLabelfree;
import org.nesvilab.fragpipe.tools.philosopher.ReportPanel;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * The DDA MS1 panel of the Quant tab no longer has FreeQuant, its two windows, or the IonQuant radio that picked
 * between the two: IonQuant is the only DDA MS1 quantification, run by "Run IonQuant". Their settings are dropped from
 * the UI cache, and no built-in workflow or example job carries them. A workflow that still has them loads as before:
 * no control takes the settings, so one that picked FreeQuant runs IonQuant.
 */
public class RemovedFreeQuantSettingsTest {

  private static final List<String> KEYS = List.of("freequant.run-freequant", "freequant.rt-tol", "freequant.mz-tol",
      "ionquant.run-ionquant");
  private static final String RUN = "quantitation.run-label-free-quant";

  @Test
  public void theUiCacheDropsThem() {
    final Properties cache = new Properties();
    for (String key : KEYS) {
      cache.setProperty(key, "true");
    }
    cache.setProperty(RUN, "true");
    cache.setProperty("ionquant.mbr", "1");

    Fragpipe.dropRemovedSettings(cache);

    assertEquals(KEYS, Fragpipe.OLD_FREEQUANT_KEYS);
    for (String key : KEYS) {
      assertFalse(key, cache.containsKey(key));
    }
    assertEquals("true", cache.getProperty(RUN));
    assertEquals("1", cache.getProperty("ionquant.mbr"));
  }

  @Test
  public void noBuiltInWorkflowOrExampleJobCarriesThem() throws Exception {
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

    for (Path file : files) {
      final PropsFile workflow = new PropsFile(file, "test");
      workflow.load();
      for (String key : KEYS) {
        assertFalse(file + ": " + key, workflow.containsKey(key));
      }
    }
  }

  /** A workflow that ran FreeQuant, with its windows set, turns on IonQuant, and the panel saves none of the keys. */
  @Test
  public void aWorkflowThatPickedFreeQuantRunsIonQuant() throws Exception {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
    // The run check box looks the Report panel up, an IonQuant the Config tab found not valid greys out the card, and
    // each panel posts itself: each is put back after the test.
    final List<Class<?>> stickies = List.of(NoteConfigIonQuant.class, ReportPanel.class, QuantPanelLabelfree.class);
    final Map<Class<?>, Object> previous = new HashMap<>();
    for (Class<?> c : stickies) {
      previous.put(c, Bus.removeStickyEvent(c));
    }
    final List<Object> built = new ArrayList<>();
    try {
      built.add(PanelTestSupport.build(ReportPanel::new));
      final QuantPanelLabelfree panel = PanelTestSupport.build(QuantPanelLabelfree::new);
      built.add(panel);

      final Map<String, String> workflow = new HashMap<>();
      workflow.put(RUN, "true");
      workflow.put("freequant.run-freequant", "true");
      workflow.put("freequant.rt-tol", "0.8");
      workflow.put("freequant.mz-tol", "20");
      workflow.put("ionquant.run-ionquant", "false");
      PanelTestSupport.settle(() -> SwingUtils.valuesSet(panel, workflow));

      assertTrue(panel.isRunIonQuant());
      final Map<String, String> saved = panel.toMap();
      assertEquals("true", saved.get(RUN));
      for (String key : KEYS) {
        assertFalse(key, saved.containsKey(key));
      }
    } finally {
      for (Object panel : built) {
        if (Bus.isRegistered(panel)) {
          Bus.unregister(panel);
        }
      }
      for (Class<?> c : stickies) {
        Bus.removeStickyEvent(c);
        if (previous.get(c) != null) {
          Bus.postSticky(previous.get(c));
        }
      }
    }
  }
}
