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

import java.util.Map;
import org.nesvilab.fragpipe.tabs.TabWorkflow;

/**
 * The settings a loaded workflow lacks. Loading sets only the controls whose keys the workflow has, so without this a
 * control the workflow does not mention keeps the value the UI cache or an earlier workflow gave it, and a workflow
 * saved before a tool was added could run that tool. A workflow therefore loads with each setting it lacks at its
 * default, the value its control has once the UI is built ({@link #fillMissing}).
 * <p>
 * The settings no workflow is meant to carry are left as they are: the ones a saved workflow leaves out
 * ({@link TabWorkflow#filterPropsForWorkflow}: the work directory, RAM, threads, the Config tab and the DIA-NN
 * executable) and the user's own paths the built-in workflows leave out ({@link WorkflowExporter#USER_SPECIFIC_KEYS}:
 * the FASTA file). So loading a workflow without the DIA-NN executable keeps the one set on this computer.
 */
public final class WorkflowDefaults {

  private WorkflowDefaults() {
  }

  /** Whether a saved workflow carries the setting {@code key}, so that a workflow without it loads its default. */
  public static boolean isCarried(String key) {
    return TabWorkflow.filterPropsForWorkflow(key) && !WorkflowExporter.USER_SPECIFIC_KEYS.contains(key);
  }

  /**
   * Puts in {@code workflow} the default of every setting of {@code defaults} it lacks and a saved workflow carries
   * ({@link #isCarried}). The settings it has keep their values.
   */
  public static void fillMissing(Map<String, String> workflow, Map<String, String> defaults) {
    defaults.forEach((key, value) -> {
      if (!workflow.containsKey(key) && isCarried(key)) {
        workflow.put(key, value);
      }
    });
  }
}
