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

package org.nesvilab.fragpipe.tools.fragviz;

import java.text.DecimalFormat;
import java.text.ParseException;
import java.util.ArrayList;
import java.util.Collection;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import javax.swing.ButtonGroup;
import javax.swing.JLabel;
import javax.swing.JPanel;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.Note;
import org.nesvilab.utils.swing.UiCheck;
import org.nesvilab.utils.swing.UiCombo;
import org.nesvilab.utils.swing.UiRadio;
import org.nesvilab.utils.swing.UiSpinnerDouble;
import org.nesvilab.utils.swing.UiUtils;

/**
 * The annotation settings dialog's controls ({@link FragVizAnnotateDialog}): FragViz's defaults or
 * an override, and within an override, matching MSFragger or setting each option. A control is
 * enabled only while the run would pass it. The controls are not named: the settings are saved
 * through {@link FragVizAnnotateStore}, not from this panel.
 *
 * <p>One form (GUI-LAYOUT.md, section 1, Dialogs): a note, the two choices, and under the override, 21 px in, Match
 * MSFragger and the five sections of options as groups in two columns: Fragment ions and Neutral losses at the left,
 * Glycopeptides, Labile modifications and Paired scans at the right, laid out as two rows of two columns so that
 * Neutral losses and Paired scans start on one line. Each section is a group, its title with it, which
 * {@link #updateEnabled} enables as a whole, as it did the titled box each one was.
 */
public class FragVizAnnotatePanel extends JPanel {

  final UiRadio radioDefaults = new UiRadio("Use FragViz's default annotation settings", null, true);
  final UiRadio radioOverride = new UiRadio("Override FragViz's defaults", null, false);
  final UiCheck checkMatchMsfragger = UiUtils.createUiCheck("Match MSFragger's annotations", false);

  final UiCheck checkIonsFromSearch = UiUtils.createUiCheck("the search's", true);
  final Map<String, UiCheck> checkIons = checks(FragVizAnnotateParams.ION_SERIES, FragVizAnnotateParams.ION_SERIES);
  final UiCheck checkToleranceFromSearch = UiUtils.createUiCheck("the search's", true);
  final UiSpinnerDouble spinnerTolerance = new UiSpinnerDouble(20, 0.0001, 100000, 1, new DecimalFormat("0.####"));
  final UiCombo comboToleranceUnit = UiUtils.createUiCombo(FragVizAnnotateParams.TOLERANCE_UNITS);
  final UiCombo comboMaxCharge = UiUtils.createUiCombo(FragVizAnnotateParams.MAX_CHARGES);
  final UiCheck checkSpectrumFilter = UiUtils.createUiCheck("Apply MSFragger's spectrum filters to DDA spectra", false);

  final Map<String, UiCheck> checkLosses = checks(FragVizAnnotateParams.LOSSES, FragVizAnnotateParams.LOSSES);
  final UiCheck checkModLosses = UiUtils.createUiCheck("Modification-specific losses (UniMod)", true);

  final UiCheck checkOxonium = UiUtils.createUiCheck("Oxonium ions", true);
  final UiCheck checkYIons = UiUtils.createUiCheck("Y ions", true);
  final Map<String, UiCheck> checkGlycoBackbones = checks(FragVizAnnotateParams.GLYCO_BACKBONES,
      List.of("bare", "+HexNAc", "intact glycan"));

  final UiCheck checkLabileDiagnostic = UiUtils.createUiCheck("Diagnostic ions", true);
  final UiCheck checkLabilePepRemainders = UiUtils.createUiCheck("Peptide remainder ions", true);
  final UiCheck checkLabileFragRemainders = UiUtils.createUiCheck("Fragment remainder ions", true);

  final Map<String, UiCheck> checkPairedIons = checks(FragVizAnnotateParams.ION_SERIES, FragVizAnnotateParams.ION_SERIES);

  /** The individual settings, by section, each a group with its title: enabled only while a run passes them. */
  private final List<JPanel> sections = new ArrayList<>();
  /** What the settings do, at the top. */
  private final Note intro = new Note("FragViz writes each PSM's matched fragment ions into psm.tsv. "
      + "These settings choose which ions it annotates, and how fragments are matched.");

  public FragVizAnnotatePanel(FragVizAnnotateParams params) {
    init();
    setParams(params);
  }

  /** The note at the top, which the dialog lays out again at the width it gets ({@code FragVizAnnotateDialog}). */
  Note intro() {
    return intro;
  }

  /** The settings the controls show. */
  public FragVizAnnotateParams getParams() {
    try {
      spinnerTolerance.commitEdit(); // a value still being typed when OK is pressed
    } catch (ParseException e) {
      // not a number: the spinner keeps its last value, which is what it shows once it loses focus
    }
    final FragVizAnnotateParams p = new FragVizAnnotateParams();
    p.setOverride(radioOverride.isSelected());
    p.setMatchMsfragger(checkMatchMsfragger.isSelected());
    p.setIonsFromSearch(checkIonsFromSearch.isSelected());
    p.setIons(selected(checkIons));
    p.setToleranceFromSearch(checkToleranceFromSearch.isSelected());
    p.setTolerance(spinnerTolerance.getActualValue());
    p.setToleranceUnit(comboToleranceUnit.asString());
    p.setMaxCharge(comboMaxCharge.asString());
    p.setLosses(selected(checkLosses));
    p.setModLosses(checkModLosses.isSelected());
    p.setOxonium(checkOxonium.isSelected());
    p.setYIons(checkYIons.isSelected());
    p.setGlycoBackbone(selected(checkGlycoBackbones));
    p.setLabileDiagnostic(checkLabileDiagnostic.isSelected());
    p.setLabilePepRemainders(checkLabilePepRemainders.isSelected());
    p.setLabileFragRemainders(checkLabileFragRemainders.isSelected());
    p.setPairedIons(selected(checkPairedIons));
    p.setSpectrumFilter(checkSpectrumFilter.isSelected());
    return p;
  }

  public void setParams(FragVizAnnotateParams p) {
    (p.isOverride() ? radioOverride : radioDefaults).setSelected(true);
    checkMatchMsfragger.setSelected(p.isMatchMsfragger());
    setIndividualSettings(p);
  }

  /** Sets every individual setting back to FragViz's default; FragViz's defaults or an override stays as chosen. */
  public void resetIndividualSettings() {
    setIndividualSettings(new FragVizAnnotateParams());
  }

  private void setIndividualSettings(FragVizAnnotateParams p) {
    checkIonsFromSearch.setSelected(p.isIonsFromSearch());
    select(checkIons, p.getIons());
    checkToleranceFromSearch.setSelected(p.isToleranceFromSearch());
    spinnerTolerance.setValue(p.getTolerance());
    comboToleranceUnit.setSelectedItem(p.getToleranceUnit());
    comboMaxCharge.setSelectedItem(p.getMaxCharge());
    select(checkLosses, p.getLosses());
    checkModLosses.setSelected(p.isModLosses());
    checkOxonium.setSelected(p.isOxonium());
    checkYIons.setSelected(p.isYIons());
    select(checkGlycoBackbones, p.getGlycoBackbone());
    checkLabileDiagnostic.setSelected(p.isLabileDiagnostic());
    checkLabilePepRemainders.setSelected(p.isLabilePepRemainders());
    checkLabileFragRemainders.setSelected(p.isLabileFragRemainders());
    select(checkPairedIons, p.getPairedIons());
    checkSpectrumFilter.setSelected(p.isSpectrumFilter());
    updateEnabled();
  }

  /** Enables what a run would pass: Match MSFragger in an override, the rest in an override that does not match MSFragger. */
  void updateEnabled() {
    final boolean override = radioOverride.isSelected();
    final boolean custom = override && !checkMatchMsfragger.isSelected();
    checkMatchMsfragger.setEnabled(override);
    for (JPanel section : sections) {
      SwingUtils.enableComponents(section, custom, true);
    }
    if (custom) {
      final boolean ownIons = !checkIonsFromSearch.isSelected();
      checkIons.values().forEach(c -> c.setEnabled(ownIons));
      final boolean ownTolerance = !checkToleranceFromSearch.isSelected();
      spinnerTolerance.setEnabled(ownTolerance);
      comboToleranceUnit.setEnabled(ownTolerance);
    }
  }

  private void init() {
    final ButtonGroup choice = new ButtonGroup();
    choice.add(radioDefaults);
    choice.add(radioOverride);
    radioDefaults.setToolTipText("<html>No options are passed: FragViz applies its own spectrum annotation settings to the<br>"
        + "search's ion series (custom ion series included) and fragment tolerance. That is fragment<br>"
        + "charges up to the precursor's, the neutral losses UniMod lists for each modification, a<br>"
        + "glycopeptide's oxonium and Y ions and its backbone fragments without the glycan, the labile<br>"
        + "modification ions the search declared, c and z ions in a paired scan, and every peak of the<br>"
        + "spectrum (no spectrum filters).");
    radioOverride.setToolTipText("<html>Match MSFragger's annotations, or set each option below.<br>"
        + "The options start at FragViz's defaults: changing nothing annotates as the defaults do.");
    checkMatchMsfragger.setToolTipText("<html>Annotate what MSFragger itself matched: the fragment tolerance and fragment<br>"
        + "charges it searched with, its spectrum filters on DDA spectra, and no neutral losses.<br>"
        + "The values are MSFragger's own record of the search, so they include any change its<br>"
        + "parameter optimization made. The options below are not used.");

    final FormGroup fragments = createPanelFragments();
    final FormGroup losses = createPanelLosses();
    final FormGroup glyco = createPanelGlyco();
    final FormGroup labile = createPanelLabile();
    final FormGroup paired = createPanelPaired();
    sections.addAll(List.of(fragments, losses, glyco, labile, paired));
    FormGroup.alignLabels(fragments, losses);
    FormGroup.alignLabels(glyco, labile, paired);

    final FormGroup form = new FormGroup(1);
    form.span(intro);
    form.unrel().row(radioDefaults);
    form.row(radioOverride);
    form.indent(checkMatchMsfragger);
    // two rows of two columns, so that the titles of Neutral losses and Paired scans, side by side, line up
    form.para().indent(FormLayouts.stack(FormLayouts.columns(fragments, FormLayouts.stack(glyco, labile)),
        FormLayouts.columns(losses, paired)));
    FormLayouts.fill(this, form);

    radioDefaults.addItemListener(e -> updateEnabled());
    radioOverride.addItemListener(e -> updateEnabled());
    checkMatchMsfragger.addItemListener(e -> updateEnabled());
    checkIonsFromSearch.addItemListener(e -> updateEnabled());
    checkToleranceFromSearch.addItemListener(e -> updateEnabled());
  }

  private FormGroup createPanelFragments() {
    final FormGroup p = new FormGroup("Fragment ions");

    final JLabel labelIons = new JLabel("Ion series");
    labelIons.setToolTipText("<html>The ion series annotated: a, b and c ions carry the N-terminus, x, y and z ions the C-terminus.");
    checkIonsFromSearch.setToolTipText("<html>Annotate the ion series MSFragger searched with, its custom ion series included.<br>"
        + "Untick to choose the ion series here; custom ion series are then not annotated.");
    p.row(items(FormGroup.label(labelIons), checkIonsFromSearch, checkIons.values()));

    final JLabel labelTolerance = new JLabel("Fragment tolerance");
    labelTolerance.setToolTipText("How far an observed peak may be from a fragment's m/z to match it.");
    checkToleranceFromSearch.setToolTipText("<html>Match within the fragment mass tolerance MSFragger searched with.<br>"
        + "Untick to set the tolerance here.");
    spinnerTolerance.setColumns(5);
    p.row(FormGroup.label(labelTolerance), checkToleranceFromSearch, spinnerTolerance, comboToleranceUnit);

    final JLabel labelMaxCharge = new JLabel("Max fragment charge");
    labelMaxCharge.setToolTipText("<html>The highest charge a fragment is annotated at.<br>auto: up to the precursor's charge.");
    comboMaxCharge.setToolTipText(labelMaxCharge.getToolTipText());
    p.row(FormGroup.label(labelMaxCharge), comboMaxCharge);

    checkSpectrumFilter.setToolTipText("<html>Match against the peaks MSFragger keeps after its spectrum filters (DDA spectra only).<br>"
        + "Untick to match against every peak of the spectrum.");
    p.row(checkSpectrumFilter);
    return p;
  }

  private FormGroup createPanelLosses() {
    final FormGroup p = new FormGroup("Neutral losses");
    final JLabel labelLosses = new JLabel("Global losses");
    labelLosses.setToolTipText("Neutral losses annotated from every fragment ion.");
    p.row(items(FormGroup.label(labelLosses), checkLosses.values()));
    checkModLosses.setToolTipText("<html>Annotate the neutral losses UniMod lists for each modification a fragment carries,<br>"
        + "such as H3PO4 from a phosphorylation.");
    p.row(checkModLosses);
    return p;
  }

  private FormGroup createPanelGlyco() {
    final FormGroup p = new FormGroup("Glycopeptides");
    checkOxonium.setToolTipText("Annotate the glycan's oxonium ions (diagnostic ions).");
    checkYIons.setToolTipText("Annotate Y ions: the intact peptide carrying part of the glycan.");
    p.row(checkOxonium, checkYIons);
    final JLabel labelBackbone = new JLabel("Backbone fragments");
    labelBackbone.setToolTipText("<html>The peptide backbone fragments that span the glycosite, by how much of the glycan<br>"
        + "they carry: none of it (bare), its core HexNAc, or all of it (intact glycan).");
    p.row(items(FormGroup.label(labelBackbone), checkGlycoBackbones.values()));
    return p;
  }

  private FormGroup createPanelLabile() {
    final FormGroup p = new FormGroup("Labile modifications");
    checkLabileDiagnostic.setToolTipText("Annotate the diagnostic ions of a labile modification.");
    checkLabilePepRemainders.setToolTipText("Annotate the intact peptide carrying a remainder of a labile modification.");
    checkLabileFragRemainders.setToolTipText("Annotate fragment ions carrying a remainder of a labile modification.");
    p.row(checkLabileDiagnostic, checkLabilePepRemainders, checkLabileFragRemainders);
    return p;
  }

  private FormGroup createPanelPaired() {
    final FormGroup p = new FormGroup("Paired scans");
    final JLabel labelPaired = new JLabel("Ion series");
    labelPaired.setToolTipText("<html>The ion series annotated in a PSM's paired scan (psm.tsv's Paired Scan Num),<br>"
        + "such as the ETD or ECD scan paired with an HCD scan.");
    p.row(items(FormGroup.label(labelPaired), checkPairedIons.values()));
    return p;
  }

  /** The items of a {@link FormGroup#row}, in order, each collection among them spread out into its elements. */
  private static Object[] items(Object... items) {
    final List<Object> all = new ArrayList<>();
    for (Object it : items) {
      if (it instanceof Collection) {
        all.addAll((Collection<?>) it);
      } else {
        all.add(it);
      }
    }
    return all.toArray();
  }

  /** A box per name, labelled by {@code labels} in the same order. */
  private static Map<String, UiCheck> checks(List<String> names, List<String> labels) {
    final Map<String, UiCheck> checks = new LinkedHashMap<>();
    for (int i = 0; i < names.size(); i++) {
      checks.put(names.get(i), UiUtils.createUiCheck(labels.get(i), false));
    }
    return checks;
  }

  private static List<String> selected(Map<String, UiCheck> checks) {
    final List<String> names = new ArrayList<>();
    checks.forEach((name, check) -> {
      if (check.isSelected()) {
        names.add(name);
      }
    });
    return names;
  }

  private static void select(Map<String, UiCheck> checks, Collection<String> names) {
    checks.forEach((name, check) -> check.setSelected(names.contains(name)));
  }
}
