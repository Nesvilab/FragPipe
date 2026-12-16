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

import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import javax.swing.JDialog;
import javax.swing.JPanel;
import org.nesvilab.fragpipe.api.DataTypeDetector;

/**
 * The panels of the Workflow tab's dialogs, which its handlers build and show at once, for
 * {@code org.nesvilab.fragpipe.DialogShots}: the tab's package-private factories, from the same package.
 */
public final class TabDialogShots {

  private TabDialogShots() {
  }

  /** "Assign workflow description", with the name row when {@code askName}. */
  public static JPanel saveWorkflow(String curName, String curDesc, boolean askName) {
    return TabWorkflow.createSaveWorkflowForm(curName, curDesc, askName).panel();
  }

  /** "Cannot add these files", for files added together, or null when FragPipe adds them all. */
  public static JPanel badPaths(List<Path> paths) {
    return TabWorkflow.createBadPathsPanel(paths);
  }

  /** The title of "Assign workflow description". */
  public static final String SAVE_WORKFLOW_TITLE = TabWorkflow.SAVE_WORKFLOW_TITLE;
  /** The title of the message that the files a manifest lists do not exist. */
  public static final String MISSING_FILES_TITLE = TabWorkflow.MISSING_FILES_TITLE;
  /** The title of the message that diaTracer output files are not loaded. */
  public static final String DIATRACER_TITLE = TabWorkflow.DIATRACER_SKIPPED_TITLE;

  /** The message that the files a manifest lists do not exist. */
  public static JPanel missingFiles(List<Path> missing) {
    return TabWorkflow.createMissingFilesPanel(missing);
  }

  /** The message that diaTracer output files are not loaded. */
  public static JPanel skippedDiaTracerOutputs(List<Path> skipped) {
    return TabWorkflow.createSkippedDiaTracerOutputsPanel(skipped);
  }

  /** "Detecting data types", with {@code read} of the {@code files} read. */
  public static JDialog dataTypeProgress(List<Path> files, int read) {
    final List<Runnable> reads = new ArrayList<>();
    final DataTypeDetector.Batch batch = DataTypeDetector.start(files, reads::add); // reads only those run here
    reads.subList(0, read).forEach(Runnable::run);
    return DataTypeProgress.create(null, batch);
  }
}
