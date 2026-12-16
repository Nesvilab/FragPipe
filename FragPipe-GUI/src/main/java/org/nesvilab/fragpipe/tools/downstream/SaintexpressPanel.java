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

package org.nesvilab.fragpipe.tools.downstream;

import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Card;
import org.nesvilab.utils.swing.FieldWidth;
import org.nesvilab.utils.swing.FormEntry;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.JPanelBase;
import org.nesvilab.utils.swing.Note;
import org.nesvilab.utils.swing.UiCheck;
import org.nesvilab.utils.swing.UiSpinnerInt;
import org.nesvilab.utils.swing.UiText;
import org.nesvilab.utils.swing.UiUtils;
import java.awt.Component;
import java.awt.ItemSelectable;
import javax.swing.JCheckBox;
import javax.swing.JPanel;


public class SaintexpressPanel extends JPanelBase {

  private static final String PREFIX = "saintexpress.";
  private static final String URL_CITATION = "https://doi.org/10.1016/j.jprot.2013.10.023";
  private static final String CITATION = "Teo, G., et al. SAINTexpress: improvements and additional features in "
      + "Significance Analysis of INTeractome software. J Proteomics, 100:37 (2014).";

  private JCheckBox checkRun;
  private JPanel pContent;
  private UiText uiTextCmdOpts;
  private UiSpinnerInt uiSpinnerMaxReplicates;
  private UiSpinnerInt uiSpinVirtualControls;

  @Override
  protected void initMore() {
    super.initMore();
  }

  @Override
  protected ItemSelectable getRunCheckbox() {
    return checkRun;
  }

  @Override
  protected Component getEnablementToggleComponent() {
    return pContent;
  }

  @Override
  protected String getComponentNamePrefix() {
    return PREFIX;
  }

  protected boolean isRun() {
    return SwingUtils.isEnabledAndChecked(checkRun);
  }

  /** The Run check box, the card's title, and the citation under it, which it does not enable. */
  private Note createPanelTop() {
    checkRun = new UiCheck("SAINTexpress", null, false);
    checkRun.setToolTipText("Run SAINTexpress"); // its text until it titled the card
    checkRun.setName("run-saint-express");

    // the citation, its link opening as the pane's did; the icon's tooltip holds the pane's text and the address
    return new Note("Please cite <a href=\"" + URL_CITATION + "\">\"" + CITATION + "\"</a>",
        "Please cite \"" + CITATION + "\"\n" + URL_CITATION).followLinks();
  }

  /** The options, which the Run check box enables: one label column, two pairs to a row; Cmd line opts fills. */
  private JPanel createPanelContent() {
    uiSpinnerMaxReplicates = UiUtils.spinnerInt(10, 0, 100, 1).setCols(5).create();
    FormEntry feMaxReplicates = mu.feb(uiSpinnerMaxReplicates).name("max-replicates").label("Max number of replicates (-R)").create();

    uiSpinVirtualControls = UiUtils.spinnerInt(100, 0, 1000, 1).setCols(5).create();
    FormEntry feVirtualControls = mu.feb(uiSpinVirtualControls).name("virtual-controls").label("Number of virtual controls (-L)").create();

    uiTextCmdOpts = FieldWidth.set(UiUtils.uiTextBuilder().cols(20).text("").create(), FieldWidth.FILL);
    FormEntry feCmdOpts = new FormEntry("cmd-opts", "Cmd line opts", uiTextCmdOpts, "These options will be passed on to SAINTexpress.\n"
        + "See output log (e.g. dry-run results) for the complete command.");

    final FormGroup p = new FormGroup(2);
    p.row(feMaxReplicates, feVirtualControls);
    p.row(feCmdOpts);

    updateEnabledStatus(p, true);

    return p;
  }

  @Override
  protected void init() {
    final Note citation = createPanelTop();
    pContent = createPanelContent();

    // the citation, then what the Run check box enables 6 px below it: the citation stays enabled, as it was beside
    // the check box
    final FormGroup block = new FormGroup(1);
    block.span(citation);
    block.span(pContent);
    final Card card = new Card(checkRun);
    card.add(block);
    FormLayouts.fill(this, card);
  }

  public boolean isRunSaintexpress() {
    return SwingUtils.isEnabledAndChecked(checkRun);
  }

  public int getMaxReplicates() {
    return uiSpinnerMaxReplicates.getActualValue();
  }

  public int getVirtualControls() {
    return uiSpinVirtualControls.getActualValue();
  }

  public String getCmdOpts() {
    return uiTextCmdOpts.getNonGhostText().trim();
  }
}