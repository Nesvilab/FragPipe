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

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import java.util.Set;
import java.util.stream.Collectors;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.PropsFile;
import org.nesvilab.fragpipe.tabs.TabWorkflow;
import org.nesvilab.utils.PropertiesUtils;

/**
 * A loaded workflow gets each setting it lacks at its default, keeps the settings it has, and never gets the settings no
 * workflow carries. The old workflow is lines of a workflow FragPipe 23.0 saved for label-free quantification with MBR,
 * before GlycoShepherd, GlycoReporter, the FragViz options and "MBR only within the same Experiment" were added.
 */
public class WorkflowDefaultsTest {

  /** The settings the old workflow lacks that turned GlycoShepherd, GlycoReporter and FragViz on. */
  private static final List<String> ADDED_SINCE = List.of("glycoshepherd.run-glycoshepherd",
      "glycoreporter.run-glycoreporter", "tab-run.save_fragviz_project", "ionquant.mbrwithingroup");

  /** The settings no workflow carries: the work directory, RAM, threads, the Config tab and the FASTA file. */
  private static final List<String> NOT_CARRIED = List.of("workdir", "workflow.ram", "workflow.threads",
      "fragpipe-config.tools-folder", "fragpipe-config.bin-python", "database.db-path");

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void anOldWorkflowGetsTheSettingsAddedSinceAtTheirDefaults() throws IOException {
    final Map<String, String> workflow = settings(oldWorkflow());
    final Map<String, String> defaults = defaults();
    for (String key : ADDED_SINCE) {
      assertFalse(key, workflow.containsKey(key));
    }

    WorkflowDefaults.fillMissing(workflow, defaults);

    for (String key : ADDED_SINCE) {
      assertEquals(key, defaults.get(key), workflow.get(key));
    }
    assertEquals("false", workflow.get("glycoshepherd.run-glycoshepherd"));
    assertEquals("false", workflow.get("glycoreporter.run-glycoreporter"));
    assertEquals("false", workflow.get("tab-run.save_fragviz_project"));
    assertEquals("0", workflow.get("ionquant.mbrwithingroup"));
  }

  @Test
  public void theSettingsAWorkflowHasKeepTheirValues() throws IOException {
    final Map<String, String> workflow = settings(oldWorkflow());
    workflow.put("glycoshepherd.run-glycoshepherd", "true");
    final Map<String, String> loaded = new HashMap<>(workflow);

    WorkflowDefaults.fillMissing(workflow, defaults());

    loaded.forEach((key, value) -> assertEquals(key, value, workflow.get(key)));
    assertEquals("20", workflow.get("ionquant.mbrtoprun"));
    assertEquals("true", workflow.get("glycoshepherd.run-glycoshepherd"));
  }

  @Test
  public void theSettingsNoWorkflowCarriesAreNeverAdded() throws IOException {
    final Map<String, String> defaults = defaults();
    for (String key : NOT_CARRIED) {
      assertTrue(key, defaults.containsKey(key));
      assertFalse(key, WorkflowDefaults.isCarried(key));
    }
    final Map<String, String> workflow = settings(oldWorkflow());

    WorkflowDefaults.fillMissing(workflow, defaults);

    for (String key : NOT_CARRIED) {
      assertFalse(key, workflow.containsKey(key));
    }
  }

  /**
   * A workflow saved from the defaults as the built-in ones are saved ({@link WorkflowExporter},
   * {@link TabWorkflow#saveWorkflow}) lacks exactly the settings that are never added: so loading it adds nothing, and
   * what a saved workflow leaves out stays as it is. The defaults here are a few settings, not the tabs';
   * {@link BuiltInWorkflowSettingsTest} checks the built-in workflows against the tabs.
   */
  @Test
  public void aWorkflowSavedFromTheDefaultsLacksOnlyTheSettingsNeverAdded() throws IOException {
    final Map<String, String> defaults = defaults();
    final Properties ui = PropertiesUtils.from(defaults);
    WorkflowExporter.USER_SPECIFIC_KEYS.forEach(ui::remove);
    final Path file = tmp.getRoot().toPath().resolve("saved.workflow");
    TabWorkflow.saveWorkflow(file, "", ui);
    final PropsFile saved = new PropsFile(file, "test");
    saved.load();
    final Map<String, String> workflow = settings(saved);
    final Map<String, String> loaded = new HashMap<>(workflow);

    WorkflowDefaults.fillMissing(workflow, defaults);

    assertEquals(loaded, workflow);
    for (String key : defaults.keySet()) {
      assertEquals(key, WorkflowDefaults.isCarried(key), saved.containsKey(key));
    }
    assertEquals(Set.copyOf(NOT_CARRIED), defaults.keySet().stream().filter(k -> !saved.containsKey(k)).collect(Collectors.toSet()));
  }

  /** The old workflow has settings of PTMProphet, so it loads with PTM site localization off whatever its default is. */
  @Test
  public void aWorkflowLoadsWithTheMigrationsAndTheDefaults() throws IOException {
    final Map<String, String> defaults = defaults();
    defaults.put("ptmprophet-rs.run-ptmprophet-rs", "true");

    final Map<String, String> settings = Fragpipe.settingsToLoad(oldWorkflow(), true, defaults);

    assertEquals("false", settings.get("ptmprophet-rs.run-ptmprophet-rs"));
    for (String key : ADDED_SINCE) {
      assertEquals(key, defaults.get(key), settings.get(key));
    }
    for (String key : NOT_CARRIED) {
      assertFalse(key, settings.containsKey(key));
    }
  }

  /** The UI cache holds what the user left set, so it loads as it is. */
  @Test
  public void theUiCacheLoadsAsItIs() {
    final Properties cache = new Properties();
    cache.setProperty("glycoshepherd.run-glycoshepherd", "true");
    cache.setProperty("tab-run.save_fragviz_project", "true");

    final Map<String, String> settings = Fragpipe.settingsToLoad(cache, false, defaults());

    assertEquals(Map.of("glycoshepherd.run-glycoshepherd", "true", "tab-run.save_fragviz_project", "true"), settings);
  }

  /**
   * A workflow saved before the FDR filter and report panel had its Method and FDR rows loads the method, picked protein
   * FDR and thresholds its Filter text sets, not their defaults: the text is read before the defaults fill in the keys.
   * The thresholds it does not set load at their defaults. The UI cache is read the same way.
   */
  @Test
  public void anOldWorkflowLoadsTheMethodPickedAndThresholdsOfItsFilterText() {
    final Map<String, String> defaults = new HashMap<>();
    defaults.put("phi-report.filter", "");
    defaults.put("phi-report.filter-method", "Sequential");
    defaults.put("phi-report.picked-fdr", "false");
    for (String level : List.of("psm", "ion", "pep", "prot")) {
      defaults.put("phi-report." + level + "-fdr", "0.01");
    }

    final Properties hla = new Properties();
    hla.setProperty("phi-report.filter", "--sequential --prot 1 --mapmods");
    final Map<String, String> hlaLoaded = Fragpipe.settingsToLoad(hla, true, defaults);
    assertEquals("--mapmods", hlaLoaded.get("phi-report.filter"));
    assertEquals("Sequential", hlaLoaded.get("phi-report.filter-method"));
    assertEquals("false", hlaLoaded.get("phi-report.picked-fdr"));
    assertEquals("1", hlaLoaded.get("phi-report.prot-fdr"));
    assertEquals("0.01", hlaLoaded.get("phi-report.psm-fdr"));

    final Properties dia = new Properties();
    dia.setProperty("phi-report.filter", "--picked --prot 0.01 --minPepLen 8");
    final Map<String, String> diaLoaded = Fragpipe.settingsToLoad(dia, true, defaults);
    assertEquals("--minPepLen 8", diaLoaded.get("phi-report.filter"));
    assertEquals("2D", diaLoaded.get("phi-report.filter-method"));
    assertEquals("true", diaLoaded.get("phi-report.picked-fdr"));
    assertEquals("0.01", diaLoaded.get("phi-report.prot-fdr"));

    assertEquals(Map.of("phi-report.filter", "--minPepLen 8", "phi-report.filter-method", "2D",
        "phi-report.picked-fdr", "true", "phi-report.prot-fdr", "0.01"), Fragpipe.settingsToLoad(dia, false, defaults));
  }

  /**
   * A workflow or UI cache whose FDR filter method is 2D loads at protein FDR 0.01, the old text's and the new keys'
   * alike, and the workflow is still noted; a Sequential one keeps its protein FDR.
   */
  @Test
  public void aTwoDWorkflowLoadsAtProteinFdr001AndIsNoted() {
    final Properties keys = new Properties();
    keys.setProperty("phi-report.filter-method", "2D");
    keys.setProperty("phi-report.prot-fdr", "0.05");
    final Properties text = new Properties();
    text.setProperty("phi-report.filter", "--picked --prot 0.05 --minPepLen 8");
    for (Properties workflow : List.of(keys, text)) {
      for (boolean isWorkflow : List.of(true, false)) {
        assertEquals(workflow.toString(), "0.01",
            Fragpipe.settingsToLoad(workflow, isWorkflow, new HashMap<>()).get("phi-report.prot-fdr"));
      }
      assertEquals(workflow.toString(), 1,
          org.nesvilab.fragpipe.tools.philosopher.PhilosopherFilterSettings.workflowNotes(workflow).size());
    }

    final Properties sequential = new Properties();
    sequential.setProperty("phi-report.filter-method", "Sequential");
    sequential.setProperty("phi-report.prot-fdr", "1");
    assertEquals("1", Fragpipe.settingsToLoad(sequential, true, new HashMap<>()).get("phi-report.prot-fdr"));
  }

  private PropsFile oldWorkflow() throws IOException {
    return oldWorkflow(tmp.getRoot().toPath());
  }

  /** Lines of the old workflow, written to {@code dir} and loaded as FragPipe loads a workflow file. */
  static PropsFile oldWorkflow(Path dir) throws IOException {
    final Path file = dir.resolve("old.workflow");
    Files.write(file, List.of(
        "ionquant.excludemods=",
        "ionquant.mbr=1",
        "ionquant.mbrimtol=0.05",
        "ionquant.mbrmincorr=0",
        "ionquant.mbrrttol=1",
        "ionquant.mbrtoprun=20",
        "ionquant.run-ionquant=true",
        "ptmprophet.cmdline=NOSTACK KEEPOLD STATIC FRAGPPMTOL\\=10 EM\\=1 NIONS\\=b M\\:15.9949,n\\:42.0106 MINPROB\\=0.5",
        "ptmprophet.override-defaults=false",
        "ptmprophet.run-ptmprophet=false",
        "ptmshepherd.annotation-glyco=false",
        "ptmshepherd.run-shepherd=false",
        "ptmshepherd.run_glyco_mode=false",
        "quantitation.run-label-free-quant=true",
        "tab-run.delete_temp_files=false",
        "tab-run.export_matched_fragments=false",
        "tab-run.sub_mzml_prob_threshold=0.5",
        "tab-run.write_sub_mzml=false",
        "workflow.input.data-type.im-ms=false",
        "workflow.input.data-type.regular-ms=true"), StandardCharsets.UTF_8);
    final PropsFile workflow = new PropsFile(file, "test");
    workflow.load();
    return workflow;
  }

  /** Defaults as the tabs give them, with the settings no workflow carries. */
  private static Map<String, String> defaults() {
    final Map<String, String> defaults = new HashMap<>();
    defaults.put("database.db-path", "");
    defaults.put("fragpipe-config.bin-python", "");
    defaults.put("fragpipe-config.tools-folder", "");
    defaults.put("glycoreporter.run-glycoreporter", "false");
    defaults.put("glycoshepherd.run-glycoshepherd", "false");
    defaults.put("ionquant.mbr", "0");
    defaults.put("ionquant.mbrtoprun", "10");
    defaults.put("ionquant.mbrwithingroup", "0");
    defaults.put("ptmprophet-rs.run-ptmprophet-rs", "false");
    defaults.put("tab-run.delete_temp_files", "false");
    defaults.put("tab-run.save_fragviz_project", "false");
    defaults.put("workdir", "");
    defaults.put("workflow.ram", "0");
    defaults.put("workflow.threads", "15");
    return defaults;
  }

  private static Map<String, String> settings(Properties workflow) {
    final Map<String, String> settings = new HashMap<>();
    workflow.stringPropertyNames().forEach(k -> settings.put(k, workflow.getProperty(k)));
    return settings;
  }
}
