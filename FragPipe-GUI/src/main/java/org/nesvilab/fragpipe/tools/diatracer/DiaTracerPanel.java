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

package org.nesvilab.fragpipe.tools.diatracer;

import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.messages.MessageLcmsFilesList;
import org.nesvilab.fragpipe.messages.MessageType;
import org.nesvilab.fragpipe.messages.MessageUiRevalidate;
import org.nesvilab.fragpipe.messages.NoteConfigDiaTracer;
import org.nesvilab.fragpipe.messages.NoteConfigPeptideProphet;
import org.nesvilab.fragpipe.messages.NoteConfigPtmShepherd;
import org.nesvilab.fragpipe.messages.NoteConfigTmtI;
import org.nesvilab.fragpipe.tabs.TabWorkflow;
import org.nesvilab.utils.swing.Card;
import org.nesvilab.utils.swing.FormEntry;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.JPanelBase;
import org.nesvilab.utils.swing.UiCheck;
import org.nesvilab.utils.swing.UiSpinnerDouble;
import org.nesvilab.utils.swing.UiSpinnerInt;
import java.awt.Component;
import java.awt.ItemSelectable;
import java.awt.event.HierarchyEvent;
import java.text.DecimalFormat;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.SwingUtilities;
import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.ThreadMode;

public class DiaTracerPanel extends JPanelBase {

  public static final String PREFIX = "diatracer.";

  private JPanel p;
  private JLabel labelStatus;
  private UiCheck uiCheckWriteIntermediateFiles;
  private UiSpinnerDouble uiSpinnerApexIM;
  private UiSpinnerInt uiSpinnerApexRT;
  private UiCheck uiCheckMassDefectFilter;
  private UiSpinnerDouble uiSpinnerMassDefectOffset;
  private UiSpinnerDouble uiSpinnerMs1MS2Corr;
  private UiSpinnerInt uiSpinnerRFMax;

  // Set from bus messages, and the sticky diaTracer note arrives while the base class constructor
  // registers this panel. So these fields have no initializers, which would overwrite what it set.
  private volatile List<InputLcmsFile> inputs;
  private volatile boolean available;
  private volatile boolean refreshPending;

  public DiaTracerPanel() {
    Bus.postSticky(this);
  }

  /**
   * Whether some input is a .d typed DIA, GPF-DIA or DIA-Lib, which diaTracer converts for the steps
   * that read its output. The input files alone decide it, whatever the workflow says. diaTracer
   * itself runs only if MSFragger, MSBooster or Empirical Library is on
   * ({@code FragpipeRun.isDiaTracerOutputRead}), and only on the .d with no output from an earlier
   * run next to it.
   */
  @Override
  public boolean isRun() {
    return !DiaTracerOutput.converted(inputs()).isEmpty();
  }

  /** Whether diaTracer is configured and can run on this computer. */
  public boolean isAvailable() {
    return available;
  }

  @Subscribe(sticky = true, threadMode = ThreadMode.MAIN_ORDERED)
  public void on(NoteConfigDiaTracer m) {
    available = m.isValid();
    scheduleRefresh();
  }

  // Posted on every change to the input files: added, removed, cleared, loaded from a manifest or a
  // job, or given another data type.
  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageLcmsFilesList m) {
    if (m.type == MessageType.REQUEST) {
      return;
    }
    // The table as it is now decides, not the list in the message. A post made while another message
    // is handled is queued until that one is done, so after a loop that sets each row's data type, the
    // message of every row arrives once the whole table has changed.
    final TabWorkflow tabWorkflow = Bus.getStickyEvent(TabWorkflow.class);
    final List<InputLcmsFile> files = tabWorkflow != null ? tabWorkflow.getLcmsFiles() : m.files;
    if (files == null) {
      return;
    }
    final boolean wasRun = isRun();
    inputs = new ArrayList<>(files);
    if (isRun() != wasRun) {
      postDownstreamEnablement();
    }
    scheduleRefresh();
  }

  // Posted once a workflow is loaded. The workflow may have disabled the tools that process diaTracer
  // output, e.g. through DIA-Umpire's checkbox, so they are enabled again if diaTracer output is used.
  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageUiRevalidate m) {
    if (isRun()) {
      postDownstreamEnablement();
    }
    scheduleRefresh();
  }

  private List<InputLcmsFile> inputs() {
    return inputs == null ? Collections.emptyList() : inputs;
  }

  private boolean hasDataType(String dataType) {
    for (InputLcmsFile f : inputs()) {
      if (dataType.equals(f.getDataType())) {
        return true;
      }
    }
    return false;
  }

  /**
   * diaTracer output is searched as DDA, so the tools that process DDA results are enabled while it is
   * used. Once it is not, they are disabled again for DIA and DDA+ input.
   */
  private void postDownstreamEnablement() {
    if (isRun()) {
      Bus.post(new NoteConfigPeptideProphet(true));
      Bus.post(new NoteConfigPtmShepherd(true));
    } else if (hasDataType("DIA") || hasDataType("GPF-DIA") || hasDataType("DIA-Lib")) {
      Bus.post(new NoteConfigPeptideProphet(false));
      Bus.post(new NoteConfigPtmShepherd(false));
      Bus.post(new NoteConfigTmtI(false));
    } else if (hasDataType("DDA+")) {
      Bus.post(new NoteConfigPeptideProphet(false));
      Bus.post(new NoteConfigPtmShepherd(false));
      Bus.post(new NoteConfigTmtI(false));
    }
  }

  // Refreshes once on the Swing thread for a burst of messages, e.g. a loop over every row.
  private void scheduleRefresh() {
    if (refreshPending) {
      return;
    }
    refreshPending = true;
    SwingUtilities.invokeLater(() -> {
      refreshPending = false;
      refresh();
    });
  }

  /** Shows whether diaTracer runs, and lets its parameters be edited only when it does. */
  private void refresh() {
    final List<InputLcmsFile> converted = DiaTracerOutput.converted(inputs());
    // Output from an earlier run changes what the panel says only when diaTracer is not available, and
    // then only when every .d has it.
    boolean everyReused = !available && !converted.isEmpty();
    for (int i = 0; everyReused && i < converted.size(); i++) {
      everyReused = DiaTracerOutput.exists(converted.get(i));
    }
    final String status = statusText(converted.size(), everyReused ? converted.size() : 0, available,
        NoteConfigDiaTracer.isUnsupportedPlatform);
    if (!status.equals(labelStatus.getText())) {
      labelStatus.setText(status);
      FormLayouts.relayout(labelStatus); // a new text, of another width
    }
    updateEnabledStatus(p, parametersApply(converted.size(), available));
  }

  /**
   * What the panel says about diaTracer.
   *
   * @param converted the number of .d typed DIA, GPF-DIA or DIA-Lib
   * @param reused how many of them have output from an earlier run next to them
   */
  static String statusText(int converted, int reused, boolean available, boolean unsupportedPlatform) {
    if (converted == 0) {
      return "diaTracer does not run: no .d file is typed DIA, GPF-DIA or DIA-Lib.";
    }
    // The steps that read its output (FragpipeRun.isDiaTracerOutputRead)
    final String readers = "MSFragger, MSBooster or Empirical Library is on";
    if (available) {
      return "diaTracer runs on " + dotDFiles(converted) + " typed DIA, GPF-DIA or DIA-Lib if " + readers + ".";
    }
    if (reused == converted) {
      return "diaTracer output from an earlier run is reused for " + dotDFiles(converted) + ".";
    }
    final String needed = "diaTracer is needed for " + dotDFiles(converted) + " if " + readers + ", but it is ";
    return unsupportedPlatform
        ? needed + "available for Windows and Linux only."
        : needed + "not valid. Fix it in the Config tab.";
  }

  /** Whether diaTracer's parameters apply: it is available and some .d is typed DIA, GPF-DIA or DIA-Lib. */
  static boolean parametersApply(int converted, boolean available) {
    return converted > 0 && available;
  }

  private static String dotDFiles(int n) {
    return n + (n == 1 ? " .d file" : " .d files");
  }

  protected void init() {
    // Not named, so it is not saved to workflows: whether diaTracer runs is decided by the input files
    // and the steps that read its output.
    labelStatus = new JLabel(statusText(0, 0, false, false));
    // Output from an earlier run can be added or deleted at any time, so it is looked for again
    // whenever the panel is shown.
    addHierarchyListener(e -> {
      if ((e.getChangeFlags() & HierarchyEvent.SHOWING_CHANGED) != 0 && isShowing()) {
        scheduleRefresh();
      }
    });

    uiCheckWriteIntermediateFiles = new UiCheck("Write intermediate files", null, false);
    uiSpinnerApexIM = new UiSpinnerDouble(0.01, 0.01, 10, 0.01, new DecimalFormat("0.##"));
    uiSpinnerApexRT = new UiSpinnerInt(3, 1, 100, 1);
    uiCheckMassDefectFilter = new UiCheck("Mass defect filter", null, true);
    uiSpinnerMassDefectOffset = new UiSpinnerDouble(0.1, 0, 10, 0.1, new DecimalFormat("0.#"));
    uiSpinnerMassDefectOffset.setColumns(3);
    uiSpinnerMs1MS2Corr = new UiSpinnerDouble(0.3, 0.0, 1.0, 0.1, new DecimalFormat("0.#"));
    uiSpinnerMs1MS2Corr.setColumns(3);
    uiSpinnerRFMax = new UiSpinnerInt(500, 1, 9999, 1, 4);

    FormEntry feWriteIntermediateFiles = mu.feb("write-intermediate-files", uiCheckWriteIntermediateFiles)
        .label("Write intermediate files")
        .create();
    FormEntry feApexIm = mu.feb("delta-apex-im", uiSpinnerApexIM)
        .label("Delta apex IM")
        .create();
    FormEntry feApexRt = mu.feb("delta-apex-rt", uiSpinnerApexRT)
        .label("Delta apex RT")
        .create();
    FormEntry feMassDefectFilter = mu.feb("mass-defect-filter", uiCheckMassDefectFilter)
        .label("Mass defect filter")
        .create();
    FormEntry feMassDefectOffset = mu.feb("mass-defect-offset", uiSpinnerMassDefectOffset)
        .label("Mass defect offset")
        .create();
    FormEntry feMs1MS2Corr = mu.feb("corr-threshold", uiSpinnerMs1MS2Corr)
        .label("Corr threshold")
        .create();
    FormEntry feRFMax = mu.feb("rf-max", uiSpinnerRFMax)
        .label("RF max")
        .create();

    // p, which getEnablementToggleComponent returns and refresh enables: the same controls as before, in two rows of
    // left-aligned label columns; the two check boxes, which show their own text, are controls of the second pair,
    // 16 px after its spinner, so they start at one x and Mass defect offset follows its filter
    final FormGroup g = new FormGroup(2);
    final JLabel lblOffset = feMassDefectOffset.label();
    g.row(feApexIm, feApexRt, feWriteIntermediateFiles.comp);
    g.gapBefore(feWriteIntermediateFiles.comp, "para");
    g.row(feRFMax, feMs1MS2Corr, feMassDefectFilter.comp, lblOffset, feMassDefectOffset.comp);
    g.gapBefore(feMassDefectFilter.comp, "para");
    g.gapBefore(lblOffset, "para");
    p = g;
    updateEnabledStatus(p, false);

    // no Run control: the input files and the steps that read its output decide whether diaTracer
    // runs, so the card has a plain title
    final Card card = new Card("diaPASEF spectrum deconvolution");
    card.add(labelStatus);
    card.add(p);
    FormLayouts.fill(this, card);
  }

  public boolean writeIntermediateFiles() {
    return uiCheckWriteIntermediateFiles.isSelected();
  }

  public float imTolerance() {
    return (float) uiSpinnerApexIM.getActualValue();
  }

  public int apexScanDeltaRange() {
    return uiSpinnerApexRT.getActualValue();
  }

  public boolean massDefectFilter() {
    return uiCheckMassDefectFilter.isSelected();
  }

  public float massDefectOffset() {
    return (float) uiSpinnerMassDefectOffset.getActualValue();
  }

  public float ms1MS2Corr() {
    return (float) uiSpinnerMs1MS2Corr.getActualValue();
  }

  public int topNPeaks() {
    return uiSpinnerRFMax.getActualValue();
  }


  // No checkbox: whether diaTracer runs is decided by the input files and the steps that read its
  // output.
  @Override
  protected ItemSelectable getRunCheckbox() {
    return null;
  }

  @Override
  protected Component getEnablementToggleComponent() {
    return p;
  }

  @Override
  protected String getComponentNamePrefix() {
    return PREFIX;
  }
}
