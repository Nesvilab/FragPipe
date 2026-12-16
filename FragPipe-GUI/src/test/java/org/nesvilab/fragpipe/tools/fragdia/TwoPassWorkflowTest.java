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

import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.List;
import java.util.Set;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.junit.Assume;
import org.junit.Test;
import org.nesvilab.fragpipe.api.PropsFile;

/**
 * Every built-in workflow and the example job check FragDIA's two-pass library refinement, including those that leave
 * DIA quantification off or quantify with DIA-NN: the box is then already checked when FragDIA is turned on after
 * loading one. The Predicted Library step does not set it, so the workflow is the only thing that does on a load, and a
 * workflow saved with the box cleared would load it cleared.
 * <p>
 * The glyco DIA workflows are the exception: they clear the box on purpose, and the test holds them to that.
 * <p>
 * None of them holds the "Protein inference" box the FragDIA panel had: a search always runs protein inference
 * ({@link org.nesvilab.fragpipe.cmd.CmdFragDia#PROTEIN_INFERENCE}), so the key would load into nothing.
 * <p>
 * Only the workflow files are read, so this runs without a display, unlike the tests that build the tabs.
 */
public class TwoPassWorkflowTest {

  private static final String TWO_PASS = "fragdia.two-pass";
  /** The built-in workflows that clear two-pass. */
  private static final Set<String> TWO_PASS_CLEARED = Set.of(
      "glyco-N-DIA.workflow", "glyco-O-DIA-HCD.workflow", "glyco-O-DIA-OPair.workflow");
  /** The key of the "Protein inference" box the FragDIA panel had. */
  private static final String REMOVED_PROTEIN_INFERENCE = "fragdia.protein-inference";

  @Test
  public void builtInWorkflowsAndTheExampleJobSetTwoPassAndLackProteinInference() throws Exception {
    final Path dir = Paths.get("..", "workflows");
    Assume.assumeTrue("no built-in workflows next to the GUI project", Files.isDirectory(dir));
    final List<Path> files;
    try (Stream<Path> s = Files.list(dir)) {
      files = s.filter(p -> p.toString().endsWith(".workflow")).sorted()
          .collect(Collectors.toCollection(ArrayList::new));
    }
    assertFalse(files.isEmpty());
    final Path exampleJob = Paths.get("..", "jobs", "example_job.workflow");
    if (Files.isRegularFile(exampleJob)) {
      files.add(exampleJob);
    }

    final List<String> wrong = new ArrayList<>();
    for (Path file : files) {
      final PropsFile workflow = new PropsFile(file, "test");
      workflow.load();
      final String twoPass = workflow.getProperty(TWO_PASS);
      final String expected = TWO_PASS_CLEARED.contains(file.getFileName().toString()) ? "false" : "true";
      if (!expected.equals(twoPass)) {
        wrong.add(file + ": " + TWO_PASS + "=" + twoPass);
      }
      if (workflow.containsKey(REMOVED_PROTEIN_INFERENCE)) {
        wrong.add(file + ": " + REMOVED_PROTEIN_INFERENCE + "=" + workflow.getProperty(REMOVED_PROTEIN_INFERENCE));
      }
    }
    assertEquals(List.of(), wrong);
  }
}
