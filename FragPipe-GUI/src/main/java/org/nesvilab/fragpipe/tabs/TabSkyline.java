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

import org.nesvilab.fragpipe.tools.skyline.SkylinePanel;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.JPanelWithEnablement;

public class TabSkyline extends JPanelWithEnablement {
  public static final String TAB_PREFIX = "skyline.";
  private SkylinePanel panelSkyline;

  public TabSkyline() {
    init();
    initMore();
  }

  private void initMore() {
  }

  private void init() {
    // the page: the Skyline card, as wide as the page
    setLayout(FormLayouts.page());

    panelSkyline = new SkylinePanel();

    add(panelSkyline);
  }
}
