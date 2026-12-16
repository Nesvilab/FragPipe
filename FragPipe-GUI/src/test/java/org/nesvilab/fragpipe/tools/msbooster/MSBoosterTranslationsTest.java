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

package org.nesvilab.fragpipe.tools.msbooster;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertTrue;

import java.io.InputStream;
import java.io.Reader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.junit.Assume;
import org.junit.Test;
import org.nesvilab.fragpipe.WorkflowTranslator;
import org.nesvilab.fragpipe.api.FragpipeCacheUtils;

/**
 * The Koina box combos and the fragmentation type show one name and store another in workflow
 * files (ui.translations); FragCast, which each Koina box combo offers first, is stored as shown. A combo entry with no translation throws when a workflow is saved, and a
 * stored name with none loads as the combo's first entry, silently, so both directions are checked
 * against the panel's own lists. The built-in workflows must name only what the panel offers.
 */
public class MSBoosterTranslationsTest {

  private static final Map<String, Map<String, String>> COMBOS = new LinkedHashMap<>();

  static {
    COMBOS.put("msbooster.rt-model", MSBoosterPanel.RT_CHOICES);
    COMBOS.put("msbooster.spectra-model", MSBoosterPanel.SPECTRA_CHOICES);
    COMBOS.put("msbooster.im-model", MSBoosterPanel.IM_CHOICES);
    final Map<String, String> fragmentation = new LinkedHashMap<>();
    for (int i = 0; i < MSBoosterPanel.FRAGMENTATION_TYPES.size(); i++) {
      fragmentation.put(MSBoosterPanel.FRAGMENTATION_TYPES.get(i), String.valueOf(i));
    }
    COMBOS.put("msbooster.fragmentation-type", fragmentation);
  }

  @Test
  public void everyComboEntrySavesUnderTheNameMSBoosterKnows() {
    COMBOS.forEach((key, entries) -> entries.forEach((shown, stored) ->
        assertEquals(key + " " + shown, stored, FragpipeCacheUtils.translateValueFromUi(key, shown))));
  }

  @Test
  public void everyStoredNameLoadsAsItsComboEntry() {
    COMBOS.forEach((key, entries) -> entries.forEach((shown, stored) -> {
      final Map<String, String> loaded = new HashMap<>();
      loaded.put(key, stored);
      assertEquals(key + " " + stored, shown, FragpipeCacheUtils.translateValuesToUi(loaded).get(key));
    }));
  }

  @Test
  public void theTranslationsOfferNothingTheCombosDoNot() throws Exception {
    final Map<String, Map<String, String>> listed = new LinkedHashMap<>();
    try (InputStream is = WorkflowTranslator.class.getResourceAsStream("ui.translations")) {
      final String text = new String(is.readAllBytes(), StandardCharsets.UTF_8);
      for (String line : text.split("\\R")) {
        final String[] keyRest = line.trim().split("::", 2);
        if (keyRest.length == 2 && keyRest[0].startsWith("msbooster.")) {
          final String[] uiConf = keyRest[1].split("<=>", 2);
          listed.computeIfAbsent(keyRest[0].trim(), k -> new LinkedHashMap<>())
              .put(uiConf[0].trim(), uiConf[1].trim());
        }
      }
    }
    assertEquals(COMBOS, listed);
  }

  @Test
  public void builtInWorkflowsNameOnlyWhatThePanelOffers() throws Exception {
    final Path dir = Paths.get("..", "workflows");
    Assume.assumeTrue("no workflows folder next to the GUI project", Files.isDirectory(dir));
    final List<Path> workflows;
    try (Stream<Path> s = Files.list(dir)) {
      workflows = s.filter(p -> p.toString().endsWith(".workflow")).sorted().collect(Collectors.toList());
    }
    assertTrue(workflows.size() > 0);
    final List<String> problems = new ArrayList<>();
    for (Path wf : workflows) {
      final Properties props = new Properties();
      try (Reader r = Files.newBufferedReader(wf, StandardCharsets.UTF_8)) {
        props.load(r);
      }
      if (!MSBoosterPanel.MODELS.contains(props.getProperty("msbooster.model"))) {
        problems.add(wf.getFileName() + ": msbooster.model=" + props.getProperty("msbooster.model"));
      }
      COMBOS.forEach((key, entries) -> {
        if (!entries.containsValue(props.getProperty(key))) {
          problems.add(wf.getFileName() + ": " + key + "=" + props.getProperty(key));
        }
      });
      if (props.getProperty("msbooster.koina-url") == null) {
        problems.add(wf.getFileName() + ": no msbooster.koina-url");
      }
      SEARCHES.forEach((key, defaults) -> {
        final String findBest = "msbooster.find-best-" + key + "-model";
        if (!"false".equals(props.getProperty(findBest))) {
          problems.add(wf.getFileName() + ": " + findBest + "=" + props.getProperty(findBest));
        }
        final String candidates = "msbooster." + key + "-search-models";
        if (!String.join(",", defaults).equals(props.getProperty(candidates))) {
          problems.add(wf.getFileName() + ": " + candidates + "=" + props.getProperty(candidates));
        }
      });
    }
    assertEquals(String.join("\n", problems), 0, problems.size());
  }

  /**
   * Every built-in workflow leaves the searches for the best model off, with the candidates a fresh
   * panel ticks, by the stem of their saved names.
   */
  private static final Map<String, List<String>> SEARCHES = Map.of(
      "rt", MSBoosterPanel.DEFAULT_RT_CANDIDATES,
      "spectra", MSBoosterPanel.DEFAULT_SPECTRA_CANDIDATES,
      "im", MSBoosterPanel.DEFAULT_IM_CANDIDATES);
}
