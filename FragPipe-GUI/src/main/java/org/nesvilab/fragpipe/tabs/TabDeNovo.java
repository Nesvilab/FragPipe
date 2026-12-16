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

import org.nesvilab.fragpipe.tools.denovo.DeNovoPanel;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.JPanelWithEnablement;

/** The De Novo tab: the page holds one card, the FragNovo panel's, titled by its run check box. */
public class TabDeNovo extends JPanelWithEnablement {
  private DeNovoPanel panelDeNovo;

  public TabDeNovo() {
    init();
    initMore();
  }

  private void initMore() {
  }

  private void init() {
    setLayout(FormLayouts.page());

    panelDeNovo = new DeNovoPanel();

    add(panelDeNovo);
  }
}
