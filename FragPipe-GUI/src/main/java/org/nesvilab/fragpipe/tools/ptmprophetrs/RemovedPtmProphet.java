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

package org.nesvilab.fragpipe.tools.ptmprophetrs;

import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;

/**
 * Workflows saved before PTMProphet was removed. PTMProphet-rs ({@link PtmProphetRsPanel}), a Rust port of PTMProphet,
 * is the only PTM site localization tool, and nothing translates PTMProphet's settings to it. A workflow with any
 * {@code ptmprophet.*} setting, loaded in the GUI or headless, loads with PTM site localization off
 * ({@link #turnOffLocalization}), and the run's console and log say so ({@link #workflowNotes}).
 */
public final class RemovedPtmProphet {

  /** What the keys of PTMProphet's settings start with. */
  public static final String KEY_PREFIX = "ptmprophet.";

  /** What the warning of {@link #workflowNotes} starts with. */
  private static final String NOTE_START = "WARNING: PTMProphet was removed from ";

  private RemovedPtmProphet() {
  }

  /** Whether the workflow has any setting of PTMProphet. */
  public static boolean isInWorkflow(Map<?, ?> workflow) {
    return workflow.keySet().stream().anyMatch(k -> k.toString().startsWith(KEY_PREFIX));
  }

  /** The warning for a workflow with settings of PTMProphet. Empty for a workflow without. */
  public static List<String> workflowNotes(String programTitle, Map<?, ?> workflow) {
    if (!isInWorkflow(workflow)) {
      return Collections.emptyList();
    }
    return Collections.singletonList(NOTE_START + programTitle
        + "; PTM site localization now uses PTMProphet-rs, a Rust port of PTMProphet. This workflow's " + KEY_PREFIX
        + "* settings are ignored, and PTM site localization is off. Turn on '" + PtmProphetRsPanel.TITLE
        + "' on the Validation tab to localize sites.");
  }

  /**
   * Turns PTM site localization off ({@link PtmProphetRsPanel#KEY_RUN}) in the settings loaded into the UI when they
   * have any setting of PTMProphet. Settings without one are left as they are.
   */
  public static void turnOffLocalization(Map<String, String> settings) {
    if (isInWorkflow(settings)) {
      settings.put(PtmProphetRsPanel.KEY_RUN, Boolean.toString(false));
    }
  }

  /**
   * The notes a run prints of the last workflow loaded. The warning of {@link #workflowNotes} says PTM site localization
   * is off, so it is left out once the user has turned it on again ({@code localizing}).
   */
  public static List<String> runNotes(List<String> workflowNotes, boolean localizing) {
    if (!localizing) {
      return workflowNotes;
    }
    return workflowNotes.stream().filter(note -> !note.startsWith(NOTE_START)).collect(Collectors.toList());
  }
}
