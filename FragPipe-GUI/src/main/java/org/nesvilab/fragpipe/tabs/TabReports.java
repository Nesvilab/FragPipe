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
import javax.swing.AbstractButton;
import javax.swing.JComponent;
import javax.swing.JTabbedPane;
import javax.swing.SwingUtilities;
import org.greenrobot.eventbus.Subscribe;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.messages.MessageUiRevalidate;
import org.nesvilab.fragpipe.tools.fpopreporter.FpopReporterPanel;
import org.nesvilab.fragpipe.tools.glycoreporter.GlycoReporterPanel;
import org.nesvilab.fragpipe.tools.ptmshepherd.PtmshepherdPanel;
import org.nesvilab.utils.swing.JPanelWithEnablement;

/**
 * Home for the analyses that summarize results the search and quant tools already wrote: GlycoReporter for
 * glyco data, FPOP-Reporter for FPOP data, and PTM-Shepherd for open and mass-offset searches. Each serves
 * its own kind of experiment and none depends on another, so each gets a sub-tab of its own, drawn as a box
 * ({@link SubTabStrip}) so that a user opening this tab sees at once that it holds three pages, not one.
 * Each page has its own run checkbox, and any number of them can be checked.
 *
 * <p>After a load, a workflow or the settings saved from the last session, the sub-tab of the first checked
 * step, in the order of the sub-tabs, is shown ({@link #on(MessageUiRevalidate)}); with none checked, the
 * shown sub-tab stays. Checking a box by hand never changes the shown sub-tab.
 */
public class TabReports extends JPanelWithEnablement {
  public static final String TAB_PREFIX = "reports.";

  private JTabbedPane subTabs;
  private GlycoReporterPanel panelGlycoReporter;
  private FpopReporterPanel panelFpopReporter;
  private PtmshepherdPanel panelPtmshepherd;

  public TabReports() {
    init();
    initMore();
  }

  private void init() {
    setLayout(new BorderLayout());

    panelGlycoReporter = new GlycoReporterPanel();
    panelFpopReporter = new FpopReporterPanel();
    panelPtmshepherd = new PtmshepherdPanel();

    subTabs = SubTabStrip.createTabs();
    addSubTab("Glyco", "GlycoReporter",
        "Glyco-specific quantitative reports (GlycoReporter)", panelGlycoReporter);
    addSubTab("FPOP", "FPOP-Reporter",
        "Extent of modification for FPOP data (FPOP-Reporter)", panelFpopReporter);
    addSubTab("Open Search", "PTM-Shepherd",
        "Mass-shift summaries and localization for open and mass-offset searches (PTM-Shepherd)", panelPtmshepherd);

    add(subTabs, BorderLayout.CENTER);
  }

  private void initMore() {
    Bus.registerQuietly(this);
    Bus.postSticky(this);
  }

  /** Adds a page whose tab shows the method's name, with the tool that runs it on a smaller second line. */
  private void addSubTab(String method, String tool, String tip, JComponent panel) {
    subTabs.addTab(SubTabStrip.title(subTabs, method, tool), null, SubTabStrip.page(panel), tip);
  }

  /**
   * Shows the sub-tab of the first checked step once a load has set every value: {@code MessageUiRevalidate} is
   * posted once at the end of each load, a workflow's or the last session's settings. A load can run off the event
   * dispatch thread, so the sub-tab is chosen on it, from the boxes as they are then.
   */
  @Subscribe
  public void on(MessageUiRevalidate m) {
    SwingUtilities.invokeLater(this::showFirstChecked);
  }

  /** Shows the sub-tab of the first checked step, in the order of the sub-tabs; with none checked, changes nothing. */
  private void showFirstChecked() {
    final AbstractButton[] boxes = runCheckboxes();
    for (int i = 0; i < boxes.length; i++) {
      if (boxes[i].isSelected()) {
        subTabs.setSelectedIndex(i);
        return;
      }
    }
  }

  /** The run checkboxes, in the order of the sub-tabs. */
  AbstractButton[] runCheckboxes() {
    return new AbstractButton[] {panelGlycoReporter.getCheckRun(), panelFpopReporter.getCheckRun(),
        panelPtmshepherd.getCheckRun()};
  }

  /** The sub-tabs: Glyco, FPOP and Open Search. */
  JTabbedPane getSubTabs() {
    return subTabs;
  }
}
