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

package org.nesvilab.fragpipe.tools.fragdia;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.io.Reader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.Map;
import java.util.Properties;
import java.util.Set;
import java.util.TreeMap;
import org.junit.Assume;
import org.junit.Test;
import org.nesvilab.utils.PropertiesUtils;

/**
 * The built-in MultiplexedDIA-TL-PredLib workflow is MultiplexedDIA-EmpLib with Transfer Learning and the whole-FASTA
 * predicted library on, and the SILAC labels unchecked in the MSFragger variable modifications. The prediction takes
 * its modifications from the MSFragger tab, so its library is unlabelled, which FragDIA searches in every channel; with
 * the labels it would hold every combination of them, most of which mix channels and are dropped. FragDIA refuses the
 * predicted library's own decoys under multiplexed DIA, so neither "Keep decoys" nor "Use library decoys" is on.
 */
public class MultiplexedDiaTlPredLibWorkflowTest {

  /** The SILAC labels of MultiplexedDIA-EmpLib's variable modifications, as their table rows start. */
  private static final Set<String> LABELS = Set.of("4.025107,K,", "6.020129,R,", "8.014199,K,", "10.008269,R,");

  /** The settings in which MultiplexedDIA-TL-PredLib may differ from MultiplexedDIA-EmpLib. */
  private static final Set<String> OWN_KEYS = Set.of("workflow.description", "workflow.saved-with-ver",
      "transfer-learning.run-transfer-learning", "pred-spec-lib.run-pred-spec-lib", "msfragger.table.var-mods");

  /** The built-in workflow {@code name}, from the repository's workflows/ beside FragPipe-GUI/, where the tests run. */
  private static Map<String, String> load(String name) throws IOException {
    final Path file = Paths.get("..", "workflows", name + ".workflow");
    Assume.assumeTrue("no " + file + " next to the GUI project", Files.isRegularFile(file));
    final Properties props = new Properties();
    try (Reader r = Files.newBufferedReader(file, StandardCharsets.UTF_8)) {
      props.load(r);
    }
    return PropertiesUtils.toMap(props);
  }

  @Test
  public void isMultiplexedDiaEmpLibWithTransferLearningAndThePredictedLibrary() throws IOException {
    final Map<String, String> tl = load("MultiplexedDIA-TL-PredLib");
    final Map<String, String> emp = load("MultiplexedDIA-EmpLib");

    assertEquals("true", tl.get("transfer-learning.run-transfer-learning"));
    assertEquals("true", tl.get("pred-spec-lib.run-pred-spec-lib"));
    assertEquals("Whole FASTA file", tl.get("pred-spec-lib.peptides-to-predict"));
    assertEquals(emp.keySet(), tl.keySet());
    assertEquals(without(emp, OWN_KEYS), without(tl, OWN_KEYS));
  }

  @Test
  public void searchesWithTheSilacLabelsUnchecked() throws IOException {
    final String tl = load("MultiplexedDIA-TL-PredLib").get("msfragger.table.var-mods");
    final String emp = load("MultiplexedDIA-EmpLib").get("msfragger.table.var-mods");

    for (String label : LABELS) {
      assertTrue(emp, emp.contains(label + "true,"));
      assertTrue(tl, tl.contains(label + "false,"));
    }
    String checked = tl;
    for (String label : LABELS) {
      checked = checked.replace(label + "false,", label + "true,");
    }
    assertEquals("only the labels differ", emp, checked);
  }

  @Test
  public void usesNoLibraryDecoys() throws IOException {
    final Map<String, String> tl = load("MultiplexedDIA-TL-PredLib");

    assertEquals("true", tl.get("fragdia.run-plex"));
    assertEquals("false", tl.get("pred-spec-lib.keep-decoys"));
    assertEquals("false", tl.get("fragdia.lib-decoys"));
  }

  @Test
  public void itsDescriptionSaysTheLibraryIsUnlabelled() throws IOException {
    final String description = load("MultiplexedDIA-TL-PredLib").get("workflow.description");

    assertTrue(description, description.contains("with FragDIA"));
    assertTrue(description, description.contains("predicted unlabelled"));
    assertTrue(description, description.contains("in every channel"));
    assertFalse(description, description.contains("DIA-NN"));
  }

  /** The workflow's settings but {@code keys}. */
  private static Map<String, String> without(Map<String, String> workflow, Set<String> keys) {
    final Map<String, String> settings = new TreeMap<>(workflow);
    settings.keySet().removeAll(keys);
    return settings;
  }
}
