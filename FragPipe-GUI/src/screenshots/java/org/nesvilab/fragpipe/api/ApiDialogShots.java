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

package org.nesvilab.fragpipe.api;

import javax.swing.JComponent;
import javax.swing.JDialog;
import javax.swing.JFrame;
import javax.swing.JProgressBar;

/**
 * The progress windows of downloads, which their code builds and shows at once, and the message of the error dialog
 * of a notification, for {@code org.nesvilab.fragpipe.DialogShots}: their package-private factories, from the same
 * package.
 */
public final class ApiDialogShots {

  private ApiDialogShots() {
  }

  /** The window of an update package download, as it starts, around {@code progress}. */
  public static JFrame downloadProgress(String downloadName, JProgressBar progress) {
    return DownloadProgress.createFrame(downloadName, progress, () -> {
    });
  }

  /** The message of the error dialog {@link Notifications#showException} shows for {@code e}. */
  public static JComponent exceptionMessage(Throwable e) {
    return Notifications.createExceptionMessage(e);
  }

  /** The window of a database download, packed. */
  public static JDialog databaseDownloadProgress() {
    return DownloadDbHelper.createProgressDialog(null, DownloadDbHelper.DOWNLOAD_TITLE,
        DownloadDbHelper.DOWNLOAD_STATUS);
  }
}
