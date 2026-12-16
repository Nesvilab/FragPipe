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

package org.nesvilab.fragpipe.tools.fragviz;

import static java.nio.charset.StandardCharsets.UTF_8;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertThrows;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.io.Reader;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.junit.Test;

/**
 * The settings become the options FragViz's {@code --annotate} takes, word for word: FragViz refuses
 * anything else (exit 2), and only once the run has reached the step. And they are saved under the
 * workflow keys, so a workflow, the UI cache and the dialog all read back what was set.
 */
public class FragVizAnnotateParamsTest {

  /** Every option, changed from FragViz's default. */
  static FragVizAnnotateParams custom() {
    final FragVizAnnotateParams p = new FragVizAnnotateParams();
    p.setOverride(true);
    p.setIonsFromSearch(false);
    p.setIons(List.of("z", "a", "c"));
    p.setToleranceFromSearch(false);
    p.setTolerance(0.02);
    p.setToleranceUnit("Da");
    p.setMaxCharge("2");
    p.setLosses(List.of("NH3", "H2O"));
    p.setModLosses(false);
    p.setOxonium(false);
    p.setYIons(false);
    p.setGlycoBackbone(List.of("intact", "hexnac"));
    p.setLabileDiagnostic(false);
    p.setLabilePepRemainders(false);
    p.setLabileFragRemainders(false);
    p.setPairedIons(List.of("c", "y", "z"));
    p.setSpectrumFilter(true);
    return p;
  }

  static final List<String> CUSTOM_ARGS = List.of("--ions", "a,c,z", "--tolerance", "0.02",
      "--tolerance-unit", "Da", "--max-charge", "2", "--losses", "H2O,NH3", "--mod-losses", "off",
      "--glyco-backbone", "hexnac,intact", "--oxonium", "off", "--y-ions", "off",
      "--labile-diagnostic", "off", "--labile-pep-remainders", "off", "--labile-frag-remainders", "off",
      "--paired-ions", "c,y,z", "--spectrum-filter", "msfragger");

  /** Overriding without changing anything: each option at FragViz's own default. */
  static final List<String> FRAGVIZ_DEFAULT_ARGS = List.of("--max-charge", "auto", "--losses", "none",
      "--mod-losses", "on", "--glyco-backbone", "bare", "--oxonium", "on", "--y-ions", "on",
      "--labile-diagnostic", "on", "--labile-pep-remainders", "on", "--labile-frag-remainders", "on",
      "--paired-ions", "c,z", "--spectrum-filter", "off");

  @Test
  public void fragVizsDefaultsPassNoOption() {
    final FragVizAnnotateParams p = new FragVizAnnotateParams();
    assertEquals(List.of(), p.toCliArgs());
    assertEquals(List.of(), p.check());
    assertEquals("FragViz's default annotation settings", p.describe());
  }

  /** What the Run tab saves until the dialog sets something else, and what every shipped workflow carries. */
  @Test
  public void theDefaultsAreSavedAsFragVizsOwn() {
    final Map<String, String> expected = new LinkedHashMap<>();
    expected.put("tab-run.annotate.override", "false");
    expected.put("tab-run.annotate.match_msfragger", "false");
    expected.put("tab-run.annotate.ions_from_search", "true");
    expected.put("tab-run.annotate.ions", "b,y");
    expected.put("tab-run.annotate.tolerance_from_search", "true");
    expected.put("tab-run.annotate.tolerance", "20");
    expected.put("tab-run.annotate.tolerance_unit", "ppm");
    expected.put("tab-run.annotate.max_charge", "auto");
    expected.put("tab-run.annotate.losses", "none");
    expected.put("tab-run.annotate.mod_losses", "true");
    expected.put("tab-run.annotate.oxonium", "true");
    expected.put("tab-run.annotate.y_ions", "true");
    expected.put("tab-run.annotate.glyco_backbone", "bare");
    expected.put("tab-run.annotate.labile_diagnostic", "true");
    expected.put("tab-run.annotate.labile_pep_remainders", "true");
    expected.put("tab-run.annotate.labile_frag_remainders", "true");
    expected.put("tab-run.annotate.paired_ions", "c,z");
    expected.put("tab-run.annotate.spectrum_filter", "false");
    assertEquals(expected, new FragVizAnnotateParams().toMap());
    assertEquals(new ArrayList<>(expected.keySet()), FragVizAnnotateParams.KEYS);
  }

  /** Overriding the defaults without changing one gives what the defaults give. */
  @Test
  public void anOverrideStartsAtFragVizsDefaults() {
    final FragVizAnnotateParams p = new FragVizAnnotateParams();
    p.setOverride(true);
    assertEquals(FRAGVIZ_DEFAULT_ARGS, p.toCliArgs());
  }

  @Test
  public void matchingMsfraggerPassesItsSettingsAlone() {
    final FragVizAnnotateParams p = custom();
    p.setMatchMsfragger(true);
    assertEquals(List.of("--settings", "msfragger"), p.toCliArgs());
    assertEquals("Match MSFragger's annotations (--settings msfragger)", p.describe());
  }

  /** The options of a run that does not override are kept, but not passed. */
  @Test
  public void withoutAnOverrideNothingIsPassed() {
    final FragVizAnnotateParams p = custom();
    p.setOverride(false);
    assertEquals(List.of(), p.toCliArgs());
    p.setMatchMsfragger(true);
    assertEquals(List.of(), p.toCliArgs());
  }

  @Test
  public void customSettingsPassEveryOption() {
    assertEquals(CUSTOM_ARGS, custom().toCliArgs());
  }

  /** Each of the two is the search's on its own; the search's custom ion series come only without --ions. */
  @Test
  public void theSearchsIonSeriesAndToleranceLeaveTheirOptionsOut() {
    final FragVizAnnotateParams ionsOnly = custom();
    ionsOnly.setToleranceFromSearch(true);
    assertEquals(CUSTOM_ARGS.subList(0, 2), ionsOnly.toCliArgs().subList(0, 2));
    assertEquals(CUSTOM_ARGS.subList(6, CUSTOM_ARGS.size()), ionsOnly.toCliArgs().subList(2, ionsOnly.toCliArgs().size()));

    final FragVizAnnotateParams toleranceOnly = custom();
    toleranceOnly.setIonsFromSearch(true);
    assertEquals(CUSTOM_ARGS.subList(2, CUSTOM_ARGS.size()), toleranceOnly.toCliArgs());
  }

  @Test
  public void tolerancesAreWrittenWithoutExponentOrTrailingZeros() {
    assertEquals("20", FragVizAnnotateParams.number(20));
    assertEquals("0.02", FragVizAnnotateParams.number(0.02));
    assertEquals("10.5", FragVizAnnotateParams.number(10.5));
    assertEquals("0.0001", FragVizAnnotateParams.number(0.0001));
    assertEquals("1000", FragVizAnnotateParams.number(1e3));
  }

  @Test
  public void savedSettingsReadBackUnchanged() {
    for (FragVizAnnotateParams p : Arrays.asList(new FragVizAnnotateParams(), custom())) {
      final List<String> unreadable = new ArrayList<>();
      assertEquals(p, FragVizAnnotateParams.fromMap(p.toMap(), unreadable));
      assertEquals(List.of(), unreadable);
    }
  }

  /** A workflow saved before a key existed, or without any of them, loads that setting's default. */
  @Test
  public void aMissingKeyKeepsItsDefault() {
    final List<String> unreadable = new ArrayList<>();
    assertEquals(new FragVizAnnotateParams(), FragVizAnnotateParams.fromMap(Map.of(), unreadable));

    final FragVizAnnotateParams p = FragVizAnnotateParams.fromMap(
        Map.of(FragVizAnnotateParams.KEY_OVERRIDE, "true", FragVizAnnotateParams.KEY_LOSSES, "H2O"), unreadable);
    final FragVizAnnotateParams expected = new FragVizAnnotateParams();
    expected.setOverride(true);
    expected.setLosses(List.of("H2O"));
    assertEquals(expected, p);
    assertEquals(List.of(), unreadable);
  }

  /** As a hand edit may write them; FragViz's own names (H2O, Da) are what is passed. */
  @Test
  public void valuesAreReadWhateverTheirCaseOrderAndSeparators() {
    final Map<String, String> values = new HashMap<>();
    values.put(FragVizAnnotateParams.KEY_OVERRIDE, "TRUE");
    values.put(FragVizAnnotateParams.KEY_IONS_FROM_SEARCH, " false ");
    values.put(FragVizAnnotateParams.KEY_IONS, "y, B");
    values.put(FragVizAnnotateParams.KEY_TOLERANCE_FROM_SEARCH, "False");
    values.put(FragVizAnnotateParams.KEY_TOLERANCE, "0.050");
    values.put(FragVizAnnotateParams.KEY_TOLERANCE_UNIT, "da");
    values.put(FragVizAnnotateParams.KEY_MAX_CHARGE, "AUTO");
    values.put(FragVizAnnotateParams.KEY_LOSSES, "nh3;h2o");
    values.put(FragVizAnnotateParams.KEY_GLYCO_BACKBONE, "Intact/BARE");
    values.put(FragVizAnnotateParams.KEY_PAIRED_IONS, "Z C");
    final List<String> unreadable = new ArrayList<>();
    final FragVizAnnotateParams p = FragVizAnnotateParams.fromMap(values, unreadable);
    assertEquals(List.of(), unreadable);
    assertEquals(List.of("--ions", "b,y", "--tolerance", "0.05", "--tolerance-unit", "Da", "--max-charge", "auto",
        "--losses", "H2O,NH3", "--mod-losses", "on", "--glyco-backbone", "bare,intact", "--oxonium", "on",
        "--y-ions", "on", "--labile-diagnostic", "on", "--labile-pep-remainders", "on",
        "--labile-frag-remainders", "on", "--paired-ions", "c,z", "--spectrum-filter", "off"), p.toCliArgs());
  }

  /** It keeps its default, and the run is told which key, so it can stop rather than annotate otherwise. */
  @Test
  public void anUnreadableValueKeepsItsDefaultAndIsReported() {
    final Map<String, String> values = new HashMap<>(custom().toMap());
    values.put(FragVizAnnotateParams.KEY_TOLERANCE, "-5");
    values.put(FragVizAnnotateParams.KEY_MAX_CHARGE, "7");
    values.put(FragVizAnnotateParams.KEY_LOSSES, "H2O,HPO3");
    values.put(FragVizAnnotateParams.KEY_OXONIUM, "on");
    values.put(FragVizAnnotateParams.KEY_TOLERANCE_UNIT, "mDa");
    final List<String> unreadable = new ArrayList<>();
    final FragVizAnnotateParams p = FragVizAnnotateParams.fromMap(values, unreadable);

    final FragVizAnnotateParams defaults = new FragVizAnnotateParams();
    assertEquals(defaults.getTolerance(), p.getTolerance(), 0);
    assertEquals(defaults.getMaxCharge(), p.getMaxCharge());
    assertEquals(defaults.getLosses(), p.getLosses());
    assertEquals(defaults.isOxonium(), p.isOxonium());
    assertEquals(defaults.getToleranceUnit(), p.getToleranceUnit());
    assertEquals(custom().getIons(), p.getIons());
    assertEquals(List.of(
        "tab-run.annotate.tolerance=-5 (expected a positive number)",
        "tab-run.annotate.tolerance_unit=mDa (expected one of ppm, Da)",
        "tab-run.annotate.max_charge=7 (expected one of auto, 1, 2, 3, 4, 5, 6)",
        "tab-run.annotate.losses=H2O,HPO3 (expected none or any of H2O, NH3, H3PO4, CO)",
        "tab-run.annotate.oxonium=on (expected true or false)"), unreadable);
  }

  /** "No losses" and "no backbone fragments" are saved in FragViz's words for them; an empty ion list as nothing. */
  @Test
  public void emptyListsAreSavedAndReadBack() {
    final FragVizAnnotateParams p = custom();
    p.setIonsFromSearch(true);
    p.setIons(List.of());
    p.setLosses(List.of());
    p.setGlycoBackbone(List.of());
    final Map<String, String> saved = p.toMap();
    assertEquals("", saved.get(FragVizAnnotateParams.KEY_IONS));
    assertEquals("none", saved.get(FragVizAnnotateParams.KEY_LOSSES));
    assertEquals("off", saved.get(FragVizAnnotateParams.KEY_GLYCO_BACKBONE));

    final List<String> unreadable = new ArrayList<>();
    assertEquals(p, FragVizAnnotateParams.fromMap(saved, unreadable));
    assertEquals(List.of(), unreadable);
    assertTrue(p.toCliArgs().containsAll(List.of("--losses", "none", "--glyco-backbone", "off")));
  }

  /** FragViz takes no empty --ions or --paired-ions; an empty list that is not passed is no problem. */
  @Test
  public void onlyAnEmptyListThatIsPassedIsAProblem() {
    final FragVizAnnotateParams p = custom();
    p.setIons(List.of());
    assertEquals(List.of("No ion series is selected: select at least one, or use the search's."), p.check());
    p.setIonsFromSearch(true);
    assertEquals(List.of(), p.check());

    p.setPairedIons(List.of());
    assertEquals(List.of("No ion series is selected for paired scans: select at least one."), p.check());
    p.setMatchMsfragger(true);
    assertEquals(List.of(), p.check());
    p.setMatchMsfragger(false);
    p.setOverride(false);
    assertEquals(List.of(), p.check());
  }

  @Test
  public void settersRefuseWhatFragVizWouldNot() {
    final FragVizAnnotateParams p = new FragVizAnnotateParams();
    assertThrows(IllegalArgumentException.class, () -> p.setIons(List.of("b", "q")));
    assertThrows(IllegalArgumentException.class, () -> p.setPairedIons(List.of("B")));
    assertThrows(IllegalArgumentException.class, () -> p.setLosses(List.of("h2o")));
    assertThrows(IllegalArgumentException.class, () -> p.setGlycoBackbone(List.of("full")));
    assertThrows(IllegalArgumentException.class, () -> p.setToleranceUnit("mDa"));
    assertThrows(IllegalArgumentException.class, () -> p.setMaxCharge("0"));
    assertThrows(IllegalArgumentException.class, () -> p.setTolerance(0));
    assertThrows(IllegalArgumentException.class, () -> p.setTolerance(Double.NaN));
    assertEquals(new FragVizAnnotateParams(), p);
  }

  @Test
  public void customSettingsAreDescribedByTheirOptions() {
    assertEquals("Custom annotation settings:\n"
            + "--ions a,c,z --tolerance 0.02 --tolerance-unit Da\n"
            + "--max-charge 2 --losses H2O,NH3 --mod-losses off\n"
            + "--glyco-backbone hexnac,intact --oxonium off --y-ions off\n"
            + "--labile-diagnostic off --labile-pep-remainders off --labile-frag-remainders off\n"
            + "--paired-ions c,y,z --spectrum-filter msfragger",
        custom().describe());
  }

  /**
   * Every workflow FragPipe ships carries every key at the value the Run tab saves by default, as it
   * does for every other control (CLAUDE.md, "Adding a panel's defaults to the shipped workflows").
   */
  @Test
  public void everyShippedWorkflowCarriesTheDefaults() throws IOException {
    // the repository's workflows/, beside FragPipe-GUI/, where the tests run
    final Path dir = Paths.get("..", "workflows").toAbsolutePath().normalize();
    final List<Path> workflows;
    try (Stream<Path> files = Files.list(dir)) {
      workflows = files.filter(f -> f.getFileName().toString().endsWith(".workflow")).sorted().collect(Collectors.toList());
    }
    assertTrue("no workflows in " + dir, workflows.size() > 50);
    final Map<String, String> defaults = new FragVizAnnotateParams().toMap();
    for (Path workflow : workflows) {
      final Properties props = new Properties();
      try (Reader in = Files.newBufferedReader(workflow, UTF_8)) {
        props.load(in);
      }
      final Map<String, String> saved = new LinkedHashMap<>();
      for (String key : FragVizAnnotateParams.KEYS) {
        saved.put(key, props.getProperty(key));
      }
      assertEquals(workflow.getFileName().toString(), defaults, saved);
    }
  }
}
