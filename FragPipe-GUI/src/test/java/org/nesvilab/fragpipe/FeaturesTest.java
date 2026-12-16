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
import static org.junit.Assert.assertTrue;

import java.util.Collections;
import java.util.List;
import java.util.Properties;
import org.junit.Test;

public class FeaturesTest {

  @Test
  public void extendedAminoAcidsKeyIsTheWorkflowKey() {
    assertEquals("msfragger.extended_amino_acids", Features.EXTENDED_AMINO_ACIDS_KEY);
  }

  @Test
  public void aBuildWithoutExtendedAminoAcidsWarnsOfAWorkflowThatSetsThem() {
    final List<String> notes = Features.ignoredWorkflowSettings(false, "FragPipe",
        workflow(" (modA):71.03711, (modB):147.0354 "));

    assertEquals(1, notes.size());
    assertEquals("WARNING: This build of FragPipe has no non-natural amino acids. It ignores "
        + "msfragger.extended_amino_acids=(modA):71.03711, (modB):147.0354 in the workflow and searches without them.",
        notes.get(0));
  }

  @Test
  public void aBuildWithoutExtendedAminoAcidsIgnoresABlankOrMissingSetting() {
    assertTrue(Features.ignoredWorkflowSettings(false, "FragPipe", workflow("")).isEmpty());
    assertTrue(Features.ignoredWorkflowSettings(false, "FragPipe", workflow("   ")).isEmpty());
    assertTrue(Features.ignoredWorkflowSettings(false, "FragPipe", new Properties()).isEmpty());
  }

  @Test
  public void aBuildWithExtendedAminoAcidsIgnoresNothing() {
    assertTrue(Features.ignoredWorkflowSettings(true, "FragPipe", workflow("(modA):71.03711")).isEmpty());
  }

  @Test
  public void theWarningNamesTheEdition() {
    assertTrue(Features.ignoredWorkflowSettings(false, "FragPipePlus", workflow("(modA):71.03711")).get(0)
        .startsWith("WARNING: This build of FragPipePlus "));
  }

  @Test
  public void aRunPrintsTheToolsFolderNotesThenTheWorkflowNotes() {
    final List<String> toolsFolderNotes = Fragpipe.toolsFolderNotes;
    final List<String> workflowNotes = Fragpipe.workflowNotes;
    try {
      Fragpipe.toolsFolderNotes = Collections.singletonList("tools");
      Fragpipe.workflowNotes = Collections.singletonList("workflow");
      assertEquals(List.of("tools", "workflow"), Fragpipe.runNotes());
    } finally {
      Fragpipe.toolsFolderNotes = toolsFolderNotes;
      Fragpipe.workflowNotes = workflowNotes;
    }
  }

  private static Properties workflow(String extendedAminoAcids) {
    final Properties props = new Properties();
    props.setProperty("msfragger.extended_amino_acids", extendedAminoAcids);
    props.setProperty("msfragger.search_enzyme_name_1", "stricttrypsin");
    return props;
  }
}
