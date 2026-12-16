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

import org.nesvilab.fragpipe.tools.diatracer.DiaTracerPanel;
import org.nesvilab.fragpipe.tools.umpire.UmpirePanel;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.JPanelWithEnablement;
import org.nesvilab.utils.swing.Note;

public class TabDiaPseudoMs2 extends JPanelWithEnablement {

  private UmpirePanel umpirePanel;
  private DiaTracerPanel diaTracerPanel;

  public TabDiaPseudoMs2() {
    init();
    initMore();
  }

  private void initMore() {

  }

  private void init() {
    this.setLayout(FormLayouts.page());

    umpirePanel = new UmpirePanel();
    diaTracerPanel = new DiaTracerPanel();

    // the Notes box, which held only this advice for both tools' Mass defect filter, as a note above their cards
    final Note notePtm = new Note("<b>PTM searches:</b> change Mass defect filter to OFF.",
        "PTM searches:\nChange Mass defect filter to OFF");

    add(notePtm);
    add(umpirePanel);
    add(diaTracerPanel);
  }
}
