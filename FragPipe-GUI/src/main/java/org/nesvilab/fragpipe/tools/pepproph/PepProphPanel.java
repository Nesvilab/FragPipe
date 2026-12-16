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

package org.nesvilab.fragpipe.tools.pepproph;

import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.SearchTypeProp;
import org.nesvilab.fragpipe.messages.MessageSearchType;
import org.nesvilab.fragpipe.messages.NoteConfigPeptideProphet;
import org.nesvilab.fragpipe.tools.PSMValidation;
import org.nesvilab.fragpipe.tools.msbooster.MSBoosterPanel;
import org.nesvilab.fragpipe.tools.percolator.PercolatorPanel;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.FieldWidth;
import org.nesvilab.utils.swing.FormEntry;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.GroupHeader;
import org.nesvilab.utils.swing.JPanelBase;
import org.nesvilab.utils.swing.MigUtils;
import org.nesvilab.utils.swing.UiCheck;
import org.nesvilab.utils.swing.UiCombo;
import org.nesvilab.utils.swing.UiRadio;
import org.nesvilab.utils.swing.UiText;
import org.nesvilab.utils.swing.UiUtils;
import java.awt.Component;
import java.awt.ItemSelectable;
import java.awt.event.ItemEvent;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.Objects;
import javax.swing.ButtonGroup;
import javax.swing.JComponent;
import javax.swing.SwingUtilities;
import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.ThreadMode;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class PepProphPanel extends JPanelBase {
  private static final Logger log = LoggerFactory.getLogger(PepProphPanel.class);
  private static MigUtils mu = MigUtils.get();
  private UiRadio checkRun;
  private UiText uiTextCmdOpts;
  private UiCheck uiCheckCombinePepxml;
  /**
   * Defaults for: the search types whose defaults it loads, by name. Set in {@link #init}, which the superclass
   * constructor calls, so these fields have no initializers (one would run after it).
   */
  private LinkedHashMap<String, SearchTypeProp> defaults;
  private UiCombo uiComboDefaults;
  /** Set while {@link #showDefaults} changes Defaults for, which then loads nothing. */
  private boolean isShowingDefaults;
  private FormGroup pContent;
  public static final String PREFIX = "peptide-prophet.";

  public PepProphPanel(ButtonGroup radioGroup) {
    radioGroup.add(checkRun);
  }

  public boolean isRun() {
    PSMValidation psmValidation = Fragpipe.getStickyStrict(PSMValidation.class);
    return psmValidation.isRun() && SwingUtils.isEnabledAndChecked(checkRun);
  }

  public boolean isSelected() {
    return checkRun.isSelected();
  }

  public String getCmdOpts() {
    return uiTextCmdOpts.getNonGhostText().trim();
  }

  /** Sets the command line options. */
  public void setCmdOpts(String opts) {
    uiTextCmdOpts.setText(opts);
  }

  /** Calls {@code onChange} on every change of the command line options. */
  public void addCmdOptsListener(Runnable onChange) {
    SwingUtils.addChangeListener(uiTextCmdOpts, e -> onChange.run());
  }

  public boolean isCombinePepxml() {
    return uiCheckCombinePepxml.isSelected();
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

  @Override
  protected void initMore() {
    updateEnabledStatus(this, true);
    super.initMore();
  }

  @Subscribe(sticky = true, threadMode = ThreadMode.MAIN_ORDERED)
  public void on(NoteConfigPeptideProphet m) {
    updateEnabledStatus(this, m.isValid());
    if (!m.isValid()) {
      PercolatorPanel percolatorPanel = Fragpipe.getStickyStrict(PercolatorPanel.class);
      percolatorPanel.checkRun.setSelected(true);
    }
  }

  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageSearchType m) {
    log.debug("Got MessageSearchType of type [{}], loading defaults for it", m.type.toString());
    switch (m.type) {
      case open:
      case offset:
      case glyco:
        checkRun.setSelected(true);
        break;
      case closed:
      case nonspecific:
        checkRun.setSelected(false);
        break;
      default:
        throw new IllegalStateException("Not covered enum option: " + m.type.name());
    }
    loadDefaults(m.type);
  }

  /**
   * The section: "Run PeptideProphet" as its title, with a rule, and under it, indented, the rows it turns on, all of
   * them in {@link #pContent}: the defaults to load, the combined pepXML, and the command line options. The radio
   * button stays outside what it enables.
   */
  @Override
  protected void init() {
    checkRun = new UiRadio("Run PeptideProphet", null, true);
    checkRun.setName("run-peptide-prophet");
    defaults = new LinkedHashMap<>();
    defaults.put("Closed Search", SearchTypeProp.closed);
    defaults.put("Open Search", SearchTypeProp.open);
    defaults.put("Non-Specific Search", SearchTypeProp.nonspecific);
    defaults.put("Offset Search", SearchTypeProp.offset);
    uiComboDefaults = UiUtils.createUiCombo(new ArrayList<>(defaults.keySet()));
    uiComboDefaults.addItemListener(e -> {
      if (!isShowingDefaults && e.getStateChange() == ItemEvent.SELECTED) {
        loadDefaults(defaults.get((String) e.getItem()));
      }
    });

    uiTextCmdOpts = FieldWidth.set(UiUtils.uiTextBuilder().cols(20).text(defaultCmdOpts()).create(), FieldWidth.FILL);
    FormEntry feCmdOpts = fe(uiTextCmdOpts, "cmd-opts")
        .label("Cmd line opts")
        .tooltip("These options will be passed on to PeptideProphet.\n"
            + "This set will be merged with some additional options\n"
            + "added as a requirement by other stages in the pipeline.\n"
            + "See output log (e.g. dry-run results) for the complete command.").create();
    // shortened from "Single combined pepxml file per experiment / group", which its tooltip keeps
    uiCheckCombinePepxml = UiUtils.createUiCheck("Combined pepXML per experiment / group", false);
    uiCheckCombinePepxml.setToolTipText("Single combined pepXML file per experiment / group");
    uiCheckCombinePepxml.setName("combine-pepxml");

    // Defaults for follows the options however they change: a loaded workflow, a type picked in it, or the user's
    // edits. Later, so that it sees the options once they have all been set.
    SwingUtils.addChangeListener(uiTextCmdOpts, e -> showDefaults());
    uiCheckCombinePepxml.addItemListener(e -> SwingUtilities.invokeLater(this::showDefaults));

    checkRun.addItemListener(e -> {
      if (checkRun.isSelected()) {
        MSBoosterPanel msBoosterPanel = Fragpipe.getStickyStrict(MSBoosterPanel.class);
        msBoosterPanel.setRunStatus(false);
      }
    });


    // the radio button as the section's title, then its rows 6 px below; the check box in a column of its own, in line
    // with Percolator's (PSMValidation aligns the columns of the two sections)
    pContent = new FormGroup(2);
    pContent.indent("Defaults for", uiComboDefaults, FormGroup.NEXT, uiCheckCombinePepxml);
    pContent.indent(feCmdOpts);

    FormLayouts.fill(this, new GroupHeader(checkRun), pContent);
  }

  /** The section's rows, which "Run PeptideProphet" enables. */
  public FormGroup form() {
    return pContent;
  }

  private void loadDefaults(SearchTypeProp type) {
    Fragpipe.getPropsFixAndSetVal("peptideprophet.cmd.line.opts." + type.name(), uiTextCmdOpts);
    Fragpipe.getPropsFixAndSetVal("peptideprophet.combine.pepxml." + type.name(), uiCheckCombinePepxml);
  }

  /**
   * Shows in Defaults for the search type whose defaults the options are, without loading them: the type shown, if
   * they still are its defaults (closed and non-specific searches have the same, as open and offset searches do),
   * else the first that has them, else none.
   */
  private void showDefaults() {
    final String shown = (String) uiComboDefaults.getSelectedItem();
    final String match = shown != null && isDefaultsOf(defaults.get(shown)) ? shown
        : defaults.keySet().stream().filter(name -> isDefaultsOf(defaults.get(name))).findFirst().orElse(null);
    if (Objects.equals(match, shown)) {
      return;
    }
    isShowingDefaults = true;
    try {
      if (match == null) {
        uiComboDefaults.setSelectedIndex(-1);
      } else {
        uiComboDefaults.setSelectedItem(match);
      }
    } finally {
      isShowingDefaults = false;
    }
  }

  /** Whether the command line options and the combined pepXML are the defaults for the search type. */
  private boolean isDefaultsOf(SearchTypeProp type) {
    final String opts = Fragpipe.getPropFix("peptideprophet.cmd.line.opts", type.name());
    final String combine = Fragpipe.getPropFix("peptideprophet.combine.pepxml", type.name());
    return opts != null && combine != null
        && normalizeSpaces(opts).equals(normalizeSpaces(getCmdOpts()))
        && Boolean.parseBoolean(combine.trim()) == uiCheckCombinePepxml.isSelected();
  }

  private static String normalizeSpaces(String s) {
    return s.trim().replaceAll("\\s+", " ");
  }

  private String defaultCmdOpts() {
    String v = Fragpipe.getPropFix("peptideprophet.cmd.line.opts", "closed");
    log.debug("PeptideProphet default value for Cmd Opts in ui fetched from properties: peptideprophet.cmd.line.opts.closed={}", v);
    return v;
  }

  private FormEntry.Builder fe(JComponent comp, String name) {
    return Fragpipe.fe(comp, name, PREFIX);
  }


}
