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

import java.util.Collections;
import java.util.List;
import java.util.Map;
import org.nesvilab.fragpipe.tabs.TabMsfragger;
import org.nesvilab.fragpipe.tools.fragger.MsfraggerParams;

/**
 * Features that only some builds of FragPipe have. Each is a constant: set it here before compiling. They are separate
 * from {@link Edition}, which selects FragPipe or FragPipePlus.
 */
public final class Features {

  /**
   * Whether this build has non-natural (extended) amino acids: MSFragger's {@code extended_amino_acids}, set in the
   * "Non-natural Amino Acids" panel of the MSFragger tab. A build without them:
   * <ul>
   *   <li>does not build the panel, so neither a workflow nor the UI cache can set them, and a saved workflow leaves out
   *   {@code msfragger.extended_amino_acids};</li>
   *   <li>writes {@code extended_amino_acids} blank to fragger.params;</li>
   *   <li>makes no FASTA with X for the tools after MSFragger, does not restore the names in the results, and passes
   *   IonQuant neither {@code --extended-aa} nor extended amino acid masses;</li>
   *   <li>takes a variable modification on a {@code (name)} site as invalid
   *   ({@link org.nesvilab.fragpipe.cmd.CmdMsfragger#validVariableModSites CmdMsfragger.validVariableModSites});</li>
   *   <li>warns in the run's console and log when the loaded workflow sets {@code msfragger.extended_amino_acids}, and runs
   *   without them ({@link #ignoredWorkflowSettings}).</li>
   * </ul>
   * The workflows that come with FragPipe keep their blank {@code msfragger.extended_amino_acids}, and the classes that
   * handle extended amino acids stay in the build.
   */
  public static final boolean EXTENDED_AMINO_ACIDS = false;

  /** The workflow key of MSFragger's {@code extended_amino_acids}. */
  public static final String EXTENDED_AMINO_ACIDS_KEY = TabMsfragger.TAB_PREFIX + MsfraggerParams.PROP_extended_aas;

  private Features() {
  }

  /**
   * The warnings for the settings of a loaded workflow that a build ignores: a non-blank
   * {@code msfragger.extended_amino_acids} in a build without extended amino acids. Empty when it ignores none.
   */
  public static List<String> ignoredWorkflowSettings(boolean extendedAminoAcids, String programTitle, Map<?, ?> workflow) {
    if (extendedAminoAcids) {
      return Collections.emptyList();
    }
    final Object value = workflow.get(EXTENDED_AMINO_ACIDS_KEY);
    if (value == null || value.toString().trim().isEmpty()) {
      return Collections.emptyList();
    }
    return Collections.singletonList("WARNING: This build of " + programTitle + " has no non-natural amino acids. It ignores "
        + EXTENDED_AMINO_ACIDS_KEY + "=" + value.toString().trim() + " in the workflow and searches without them.");
  }
}
