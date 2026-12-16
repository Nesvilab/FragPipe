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

package org.nesvilab.fragpipe.tabs;

import static org.junit.Assert.assertEquals;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import org.junit.Assume;
import org.junit.Test;
import org.nesvilab.fragpipe.api.PropsFile;

/**
 * The workflow dropdown lists the user's workflows, then the built-in ones in the order of
 * {@link TabWorkflow#orderBuiltInWorkflows}.
 */
public class TabWorkflowOrderTest {

  /**
   * The dropdown entries for the workflows of the repository's workflows/ beside FragPipe-GUI/, where the tests run, and
   * Custom, found as {@code loadWorkflowFiles} finds them.
   */
  private static List<String> repositoryDropdown() throws IOException {
    final Path dir = Paths.get("..", "workflows");
    Assume.assumeTrue("no " + dir + " next to the GUI project", Files.isDirectory(dir));
    final Map<String, PropsFile> files = TabWorkflow.findPropsFiles(dir);
    files.put("Custom", null);
    return TabWorkflow.createNamesForWorkflowsCombo(files);
  }

  /**
   * DIA-EmpLib_Ubiq sorts between DIA-EmpLib_Phospho and DIA-TL-PredLib_Phospho, and Labile_phospho between the last
   * DIA- workflow and the MultiplexedDIA- ones, so every move shows.
   */
  @Test
  public void pinnedFirstThenTheRestAlphabeticallyThenTheMoves() {
    assertEquals(List.of("Basic-Search", "Custom", "Open", "Mass-Offset-CommonPTMs", "LFQ-MBR",
            "DIA-PredLib", "DIA-EmpLib", "DIA-EmpLib_Phospho", "DIA-TL-PredLib_Phospho", "DIA-EmpLib_Ubiq",
            "MultiplexedDIA-EmpLib", "MultiplexedDIA-TL-PredLib", "Labile_phospho", "TMT10", "glyco-N-HCD"),
        TabWorkflow.orderBuiltInWorkflows(Set.of("glyco-N-HCD", "TMT10", "Labile_phospho", "MultiplexedDIA-EmpLib",
            "MultiplexedDIA-TL-PredLib", "DIA-PredLib", "DIA-TL-PredLib_Phospho", "DIA-EmpLib_Ubiq",
            "DIA-EmpLib_Phospho", "DIA-EmpLib", "LFQ-MBR", "Custom", "Basic-Search")));
  }

  /** Without DIA-PredLib, only MultiplexedDIA-EmpLib moves: DIA-EmpLib, always listed, is a DIA- workflow. */
  @Test
  public void withoutDiaPredLibOnlyMultiplexedDiaEmpLibMoves() {
    assertEquals(List.of("Basic-Search", "Custom", "Open", "Mass-Offset-CommonPTMs", "LFQ-MBR",
            "DIA-EmpLib", "DIA-EmpLib_Phospho", "MultiplexedDIA-EmpLib", "Labile_phospho", "TMT10"),
        TabWorkflow.orderBuiltInWorkflows(Set.of("TMT10", "MultiplexedDIA-EmpLib", "Labile_phospho",
            "DIA-EmpLib_Phospho", "DIA-EmpLib")));
  }

  @Test
  public void userWorkflowsComeFirstAlphabetically() {
    final Map<String, PropsFile> files = new HashMap<>();
    for (String name : List.of("zMine", "DIA-PredLib", "aMine", "DIA-EmpLib", "Custom")) {
      files.put(name, null);
    }
    assertEquals(List.of("aMine", "zMine", "Basic-Search", "Custom", "Open", "Mass-Offset-CommonPTMs", "LFQ-MBR",
        "DIA-PredLib", "DIA-EmpLib"), TabWorkflow.createNamesForWorkflowsCombo(files));
  }

  /** A workflow not in the built-in list is taken for the user's own, and listed above all the built-in ones. */
  @Test
  public void everyRepositoryWorkflowIsBuiltIn() throws IOException {
    final List<String> names = repositoryDropdown();
    assertEquals("workflows in workflows/ missing from the built-in list in TabWorkflow", List.of(),
        names.subList(0, names.indexOf("Basic-Search")));
  }

  @Test
  public void repositoryDiaPredLibComesJustBeforeDiaEmpLib() throws IOException {
    final List<String> names = repositoryDropdown();
    assertEquals(names.indexOf("DIA-EmpLib") - 1, names.indexOf("DIA-PredLib"));
  }

  @Test
  public void repositoryDiaTlPredLibPhosphoComesJustAfterDiaEmpLibPhospho() throws IOException {
    final List<String> names = repositoryDropdown();
    assertEquals(names.indexOf("DIA-EmpLib_Phospho") + 1, names.indexOf("DIA-TL-PredLib_Phospho"));
  }

  @Test
  public void repositoryMultiplexedDiaEmpLibComesJustAfterTheLastDiaWorkflow() throws IOException {
    final List<String> names = repositoryDropdown();
    int last = -1;
    for (int i = 0; i < names.size(); i++) {
      if (names.get(i).startsWith("DIA-")) {
        last = i;
      }
    }
    assertEquals(last + 1, names.indexOf("MultiplexedDIA-EmpLib"));
  }

  @Test
  public void repositoryMultiplexedDiaTlPredLibComesJustAfterMultiplexedDiaEmpLib() throws IOException {
    final List<String> names = repositoryDropdown();
    assertEquals(names.indexOf("MultiplexedDIA-EmpLib") + 1, names.indexOf("MultiplexedDIA-TL-PredLib"));
  }
}
