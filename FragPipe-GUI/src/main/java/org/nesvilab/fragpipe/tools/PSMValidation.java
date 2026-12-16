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

package org.nesvilab.fragpipe.tools;

import org.nesvilab.fragpipe.messages.MessageSearchType;
import org.nesvilab.fragpipe.tools.pepproph.PepProphPanel;
import org.nesvilab.fragpipe.tools.percolator.PercolatorPanel;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Card;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.JPanelBase;
import org.nesvilab.utils.swing.UiCheck;
import java.awt.Component;
import java.awt.ItemSelectable;
import javax.swing.ButtonGroup;
import javax.swing.JPanel;
import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.ThreadMode;

public class PSMValidation extends JPanelBase {

  private UiCheck checkRun;
  private JPanel p2;
  // set in init(), which the superclass constructor calls: no initializers, which would run after it
  private PepProphPanel panelPepProph;
  private PercolatorPanel panelPercolator;

  @Override
  protected ItemSelectable getRunCheckbox() {
    return checkRun;
  }

  @Override
  protected Component getEnablementToggleComponent() {
    return p2;
  }

  @Override
  protected String getComponentNamePrefix() {
    return null;
  }

  public boolean isRun() {
    return SwingUtils.isEnabledAndChecked(checkRun);
  }

  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageSearchType m) {
    checkRun.setSelected(true);
  }

  public void setRunStatus(boolean status) {
    checkRun.setEnabled(status);
  }

  /** The PeptideProphet section, whose radio button picks PeptideProphet. */
  public PepProphPanel getPanelPepProph() {
    return panelPepProph;
  }

  /** The Percolator section, whose radio button picks Percolator. */
  public PercolatorPanel getPanelPercolator() {
    return panelPercolator;
  }

  /**
   * The PSM validation card: the run check box as its title, "PSM validation" (until now "Run PSM validation", which
   * its tooltip keeps), with step number 2, then the PeptideProphet and Percolator sections, 16 px apart, which it
   * enables ({@link #p2}). Each section is its tool's own panel, with its radio button as the section title; their
   * label columns, and the columns of their check boxes, line up.
   */
  @Override
  protected void init() {
    checkRun = new UiCheck("PSM validation", null, true);
    checkRun.setToolTipText("Run PSM validation");
    checkRun.setName("run-psm-validation");

    ButtonGroup radioGroup = new ButtonGroup();
    panelPercolator = new PercolatorPanel(radioGroup);
    panelPepProph = new PepProphPanel(radioGroup);
    FormGroup.alignColumns(panelPepProph.form(), panelPercolator.form());

    final Card card = new Card(checkRun, 2);
    p2 = FormLayouts.stack(panelPepProph, panelPercolator);
    card.add(p2);

    FormLayouts.fill(this, card);
  }
}
