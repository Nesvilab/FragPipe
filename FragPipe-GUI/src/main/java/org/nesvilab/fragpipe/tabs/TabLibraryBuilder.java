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

import java.awt.BorderLayout;
import javax.swing.JCheckBox;
import javax.swing.JPanel;
import javax.swing.SwingUtilities;
import org.nesvilab.fragpipe.theme.Spacing;
import org.nesvilab.fragpipe.tools.fragspeclib.FragSpecLibPanel;
import org.nesvilab.fragpipe.tools.transferlearning.PredSpecLibPanel;
import org.nesvilab.fragpipe.tools.transferlearning.TransferLearningPanel;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.JPanelWithEnablement;

/**
 * The "Library Builder" tab: the empirical spectral library ({@link FragSpecLibPanel}), transfer
 * learning ({@link TransferLearningPanel}) and the predicted spectral library
 * ({@link PredSpecLibPanel}).
 *
 * <p>A bar of three checkboxes at the top, "Empirical Library", "Transfer Learning" and
 * "Predicted Library", picks the steps; each box's tooltip describes its
 * step. The bar is drawn like the Special Reports tab's sub-tabs ({@link StepBar}) and stays
 * in view while the panels beneath it scroll. The checkboxes are the panels' own run checkboxes,
 * moved out of the panels into the bar, so they keep their saved keys ({@code speclibgen.run-speclibgen},
 * {@code transfer-learning.run-transfer-learning}, {@code pred-spec-lib.run-pred-spec-lib}) and
 * a step runs exactly when its panel is shown. The page under the bar is laid out as a sub-tab page is
 * ({@link FormLayouts#page()}: the page insets, 12/16/16/16). The panels of the checked steps stack
 * from the top in that order, and an unchecked step's panel is hidden ({@link FormLayouts#setShown})
 * and takes no room, so whichever panels are shown start right under the bar, {@link #PANEL_GAP}
 * apart. Each panel is one card ({@link org.nesvilab.utils.swing.Card}) with a plain title, as the
 * check boxes that turn the steps on sit in the bar.
 *
 * <p>The Transfer Learning and Predicted Library panels both show the custom modifications field
 * (one text, see {@link PredSpecLibPanel#shareCustomMods}), the Predicted Library panel only while a
 * prediction server is selected, as FragCast predicting on this computer reads them from the model;
 * while both panels are shown, only the Transfer Learning panel's copy is.
 */
public class TabLibraryBuilder extends JPanelWithEnablement {
  public static final String TAB_NAME = "Library Builder";
  /**
   * Room between two shown panels, in logical pixels, which MigLayout scales for the screen: the gap
   * between cards ({@code para}), which {@link FormLayouts#page()} puts between the blocks of a page.
   */
  static final int PANEL_GAP = Spacing.PARA;

  private FragSpecLibPanel panelEmpLib;
  private TransferLearningPanel panelTransferLearning;
  private PredSpecLibPanel panelPredSpecLib;
  private StepBar barSteps;
  private JPanel pagePanels;

  public TabLibraryBuilder() {
    init();
  }

  private void init() {
    setLayout(new BorderLayout());

    panelEmpLib = new FragSpecLibPanel();
    panelTransferLearning = new TransferLearningPanel();
    panelPredSpecLib = new PredSpecLibPanel();
    panelPredSpecLib.shareCustomMods(panelTransferLearning.getCustomModsDocument());

    final JCheckBox checkEmpLib = panelEmpLib.getCheckRun();
    final JCheckBox checkTransferLearning = panelTransferLearning.getCheckRun();
    final JCheckBox checkPredSpecLib = panelPredSpecLib.getCheckRun();

    // Adding a checkbox to the bar takes it out of its panel; it keeps its name, its listeners, and
    // the enablement its panel and EngineGate give it.
    barSteps = new StepBar(checkEmpLib, checkTransferLearning, checkPredSpecLib);

    // A page as a sub-tab page is: its insets, and the panels stacked full width, 16 px apart. A hidden panel takes
    // no room, and its gap goes with it, so the shown ones float up.
    pagePanels = new JPanel(FormLayouts.page());
    pagePanels.add(panelEmpLib);
    pagePanels.add(panelTransferLearning);
    pagePanels.add(panelPredSpecLib);

    // The panels scroll beneath the bar, which stays in view.
    add(barSteps, BorderLayout.NORTH);
    add(SwingUtils.wrapInScrollFollowingWidth(pagePanels), BorderLayout.CENTER);

    final Runnable update = this::updatePanelVisibility;
    checkEmpLib.addItemListener(e -> onEdt(update));
    checkTransferLearning.addItemListener(e -> onEdt(update));
    checkPredSpecLib.addItemListener(e -> onEdt(update));
    updatePanelVisibility();
  }

  /**
   * Shows the panels of the checked steps, and lets Predicted Library show its shared copy only without Transfer
   * Learning's, through {@link FormLayouts#setShown}, so that the page is laid out anew even after a text edit.
   */
  private void updatePanelVisibility() {
    final boolean empLib = panelEmpLib.getCheckRun().isSelected();
    final boolean transferLearning = panelTransferLearning.getCheckRun().isSelected();
    final boolean predSpecLib = panelPredSpecLib.getCheckRun().isSelected();
    FormLayouts.setShown(panelEmpLib, empLib);
    FormLayouts.setShown(panelTransferLearning, transferLearning);
    FormLayouts.setShown(panelPredSpecLib, predSpecLib);
    panelPredSpecLib.setTransferLearningCopiesVisible(!transferLearning);
  }

  /** A workflow load can set the checkboxes off the event dispatch thread. */
  private static void onEdt(Runnable r) {
    if (SwingUtilities.isEventDispatchThread()) {
      r.run();
    } else {
      SwingUtilities.invokeLater(r);
    }
  }

  public FragSpecLibPanel getPanelEmpLib() {
    return panelEmpLib;
  }

  public TransferLearningPanel getPanelTransferLearning() {
    return panelTransferLearning;
  }

  public PredSpecLibPanel getPanelPredSpecLib() {
    return panelPredSpecLib;
  }

  /** The bar of steps at the top. */
  StepBar getBarSteps() {
    return barSteps;
  }

  /** The panel the step panels stack in, beneath the bar. */
  JPanel getPagePanels() {
    return pagePanels;
  }
}
