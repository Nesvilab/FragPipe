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

import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import java.awt.GraphicsEnvironment;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * Closing the progress window of an update package download also stops its sampling of the
 * progress messages, whose timer would otherwise outlive the window.
 */
public class DownloadProgressTest {

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  @Test
  public void closingTheWindowStopsTheSampling() throws Exception {
    final DownloadProgress window = PanelTestSupport.build(() -> new DownloadProgress("workflows.zip", "workflows.zip"));
    assertFalse(window.sub.isDisposed());

    // off the EDT, as FileDownload closes it from the download's thread
    window.close();

    assertTrue(window.sub.isDisposed());
  }
}
