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

package org.nesvilab.fragpipe.cmd;

import java.nio.file.Path;
import java.util.Collection;
import javax.swing.JPanel;

/**
 * The dialog a run shows for old output files, which {@link CmdPeptideProphet#deleteFiles} builds and shows at once,
 * for {@code org.nesvilab.fragpipe.DialogShots}: its package-private factories, from the same package.
 */
public final class CmdDialogShots {

  private CmdDialogShots() {
  }

  /** The panel of "Delete the files?" for the old {@code tool} files. */
  public static JPanel deleteFiles(Collection<Path> files, String tool) {
    return CmdPeptideProphet.createDeleteFilesPanel(files, tool);
  }

  /** The buttons of "Delete the files?". */
  public static String[] deleteFilesOptions() {
    return CmdPeptideProphet.deleteFilesOptions();
  }
}
