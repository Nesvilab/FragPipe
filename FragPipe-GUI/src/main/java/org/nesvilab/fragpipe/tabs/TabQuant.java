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
import java.awt.Component;
import java.awt.event.ItemEvent;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import java.util.stream.Collectors;
import javax.swing.Box;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JTabbedPane;
import javax.swing.SwingUtilities;
import org.greenrobot.eventbus.Subscribe;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.messages.MessageUiRevalidate;
import org.nesvilab.fragpipe.tools.DiaQuantification;
import org.nesvilab.fragpipe.tools.ionquant.QuantPanelLabelfree;
import org.nesvilab.fragpipe.tools.tmtintegrator.TmtiPanel;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.JPanelWithEnablement;
import org.nesvilab.utils.swing.UiCheck;

/**
 * The "Quant" tab: DDA MS1 quantification ({@link QuantPanelLabelfree}), DDA isobaric
 * quantification ({@link TmtiPanel}) and DIA quantification ({@link DiaQuantification}).
 *
 * <p>A strip of sub-tabs at the top, drawn like the Special Reports tab's ({@link SubTabStrip}), shows one step's
 * page at a time. Each sub-tab names its method over the tool that runs it: "DDA MS1" over "IonQuant", "DDA
 * Isobaric" over "TMT-Integrator", and "DIA" over the engine picked on its page, "FragDIA" or "DIA-NN"; its tooltip
 * describes the step. Each page scrolls on its own beneath the strip and starts with the step's run checkbox, "Run
 * IonQuant", "Run TMT-Integrator" or "Run DIA Analysis", in a slim bar above the
 * step's panel, as a tab's master toggle is ({@link FormLayouts#toggleBar}); the panel's settings grey out while the
 * box is unchecked.
 *
 * <p>The checkboxes are the panels' own run controls, moved out of the panels, so they keep their saved keys
 * ({@value #KEY_MS1}, {@value #KEY_ISOBARIC}, {@value #KEY_DIA}) and stay live when a panel greys out as a whole. At
 * most one step runs: checking one box unchecks the others, and with none checked no quantification runs. Picking a
 * sub-tab only shows its page. A step that cannot run here ({@link org.nesvilab.fragpipe.tools.EngineGate}) keeps its
 * sub-tab and greys out its page; its checkbox stays live while checked, so it can be unchecked, cannot be checked
 * otherwise, and says why in its tooltip.
 *
 * <p>After a load, a workflow or the settings saved from the last session, the sub-tab of the checked step is shown
 * ({@link #on(MessageUiRevalidate)}); with none checked, the shown sub-tab stays. Checking a box by hand never changes
 * the shown sub-tab.
 *
 * <p>A workflow that turns on more than one quantification step is not loaded
 * ({@link #refuseWorkflow}, {@link #headlessWorkflowRefusal}); the settings saved from the last session
 * keep the most specific step ({@link #keepMostSpecific}).
 */
public class TabQuant extends JPanelWithEnablement {
  public static final String TAB_NAME = "Quant";
  public static final String KEY_MS1 = "quantitation.run-label-free-quant";
  public static final String KEY_ISOBARIC = "tmtintegrator.run-tmtintegrator";
  public static final String KEY_DIA = "dia.run-dia-quant";
  /** The end of each run checkbox's tooltip, after what its step does. */
  public static final String ONE_STEP_ONLY = "Only one quantification step runs: checking this one unchecks the others.";

  /** The quantification steps' keys with the names messages call them by, the least specific first. */
  private static final Map<String, String> STEPS = new LinkedHashMap<>();

  static {
    STEPS.put(KEY_MS1, "DDA MS1 (IonQuant)");
    STEPS.put(KEY_ISOBARIC, "DDA Isobaric (TMT-Integrator)");
    STEPS.put(KEY_DIA, "DIA");
  }

  /** The indices of the steps' sub-tabs. */
  static final int MS1 = 0;
  static final int ISOBARIC = 1;
  static final int DIA = 2;
  /** The methods the sub-tabs name, in their order, on the first line of their titles. */
  static final String[] METHODS = {"DDA MS1", "DDA Isobaric", "DIA"};
  /** The tools that run DDA MS1 and DDA isobaric quantification, on the second line of their sub-tabs' titles. */
  static final String TOOL_MS1 = "IonQuant";
  static final String TOOL_ISOBARIC = "TMT-Integrator";
  /** The DIA engines, one of which the DIA sub-tab names on the second line of its title: the one picked on its page. */
  static final String ENGINE_FRAGDIA = "FragDIA";
  static final String ENGINE_DIANN = "DIA-NN";

  private QuantPanelLabelfree panelMs1;
  private TmtiPanel panelIsobaric;
  private DiaQuantification panelDia;
  /** The steps' run checkboxes, in the order of the sub-tabs. */
  private UiCheck[] checkboxes;
  private JTabbedPane tabsSteps;

  public TabQuant() {
    init();
    Bus.registerQuietly(this);
  }

  private void init() {
    setLayout(new BorderLayout());

    panelMs1 = new QuantPanelLabelfree();
    panelIsobaric = new TmtiPanel();
    panelDia = new DiaQuantification();
    final JPanel[] panels = {panelMs1, panelIsobaric, panelDia};
    final String[] descriptions = {QuantPanelLabelfree.DESCRIPTION, TmtiPanel.DESCRIPTION,
        DiaQuantification.DESCRIPTION};
    checkboxes = new UiCheck[] {panelMs1.getCheckRun(), panelIsobaric.getCheckRun(), panelDia.getCheckRun()};

    tabsSteps = SubTabStrip.createTabs();
    final String[] tools = {TOOL_MS1, TOOL_ISOBARIC, diaEngine()};
    for (int i = 0; i < panels.length; i++) {
      // Adding the checkbox to its bar takes it out of its panel; it keeps its name, its listeners, and the
      // enablement its panel's EngineGate gives it, which needs an enabled parent: the bar is outside the panel, so
      // the box stays live when the whole panel greys out. The bar is the slim one of a tab's master toggle, as on
      // the Validation tab, 16 px above the panel.
      // The DIA bar also holds the notice that no input is DIA data, beside its box: outside the panel, it stays
      // readable while the panel greys out for that reason. The glue at the end takes the bar's spare width, so the
      // notice sits right after the box rather than halfway across.
      final JPanel barRun = i == DIA
          ? FormLayouts.toggleBar(Box.createHorizontalGlue(), checkboxes[i], noDiaNotice())
          : FormLayouts.toggleBar(null, checkboxes[i]);
      tabsSteps.addTab(SubTabStrip.title(tabsSteps, METHODS[i], tools[i]), null, SubTabStrip.page(barRun, panels[i]),
          descriptions[i]);
    }

    // At most one step runs. Unchecking the others at once, not later on the event dispatch thread, leaves a load
    // that runs off it with its final values when it ends, which is when the shown sub-tab is chosen.
    for (UiCheck box : checkboxes) {
      box.addItemListener(e -> {
        if (e.getStateChange() == ItemEvent.SELECTED) {
          for (UiCheck other : checkboxes) {
            if (other != box && other.isSelected()) {
              other.setSelected(false);
            }
          }
        }
      });
    }

    // The DIA sub-tab names the engine picked on its page. The engine radios are a group, so the DIA-NN radio
    // changes whenever the engine does; the title is read when this runs, as a load can set the radios off the EDT.
    panelDia.getPanelDiann().getCheckRun().addItemListener(e -> onEdt(this::updateDiaTitle));

    add(tabsSteps, BorderLayout.CENTER);
  }

  /** The DIA panel's notice that no input is DIA data, with the icon of a warning on the Config tab. */
  private JLabel noDiaNotice() {
    final JLabel notice = panelDia.getNoDiaNotice();
    notice.setIcon(new StatusIcon(EngineState.Kind.REFUSED));
    return notice;
  }

  /** The DIA engine picked on the DIA page. */
  private String diaEngine() {
    return panelDia.getPanelDiann().getCheckRun().isSelected() ? ENGINE_DIANN : ENGINE_FRAGDIA;
  }

  private void updateDiaTitle() {
    tabsSteps.setTitleAt(DIA, SubTabStrip.title(tabsSteps, METHODS[DIA], diaEngine()));
  }

  /**
   * Shows the sub-tab of the checked step once a load has set every value: {@code MessageUiRevalidate} is posted once
   * at the end of each load, a workflow's or the last session's settings. A load can run off the event dispatch
   * thread, so the sub-tab is chosen on it, from the boxes as they are then.
   */
  @Subscribe
  public void on(MessageUiRevalidate m) {
    SwingUtilities.invokeLater(this::showChecked);
  }

  /** Shows the sub-tab of the checked step; with none checked, changes nothing. */
  private void showChecked() {
    for (int i = 0; i < checkboxes.length; i++) {
      if (checkboxes[i].isSelected()) {
        tabsSteps.setSelectedIndex(i);
        return;
      }
    }
  }

  /** A workflow load can set the engine radios off the event dispatch thread. */
  private static void onEdt(Runnable r) {
    if (SwingUtilities.isEventDispatchThread()) {
      r.run();
    } else {
      SwingUtilities.invokeLater(r);
    }
  }

  public QuantPanelLabelfree getPanelMs1() {
    return panelMs1;
  }

  public TmtiPanel getPanelIsobaric() {
    return panelIsobaric;
  }

  public DiaQuantification getPanelDia() {
    return panelDia;
  }

  /** The steps' run checkboxes, in the order of the sub-tabs: DDA MS1, DDA Isobaric and DIA. */
  UiCheck[] getCheckboxes() {
    return checkboxes.clone();
  }

  /** The sub-tabs: DDA MS1, DDA Isobaric and DIA. */
  JTabbedPane getTabsSteps() {
    return tabsSteps;
  }

  /** The keys of the quantification steps {@code settings} turn on, the least specific first. */
  static List<String> keysTurnedOn(Map<?, ?> settings) {
    return STEPS.keySet().stream()
        .filter(key -> settings.get(key) != null && Boolean.parseBoolean(settings.get(key).toString()))
        .collect(Collectors.toList());
  }

  /**
   * Shows why the workflow in {@code file} is not loaded and returns true when it turns on more than
   * one quantification step; returns false, showing nothing, otherwise.
   */
  public static boolean refuseWorkflow(Component parent, Map<?, ?> workflow, Path file) {
    final String why = workflowRefusal(workflow, file);
    if (why == null) {
      return false;
    }
    SwingUtils.showErrorDialog(parent, why, WORKFLOW_REFUSAL_TITLE);
    return true;
  }

  static final String WORKFLOW_REFUSAL_TITLE = "Workflow not loaded";

  /** Why the GUI does not load the workflow in {@code file}, in HTML, or null when it turns on one quantification step or none. */
  static String workflowRefusal(Map<?, ?> workflow, Path file) {
    final List<String> on = keysTurnedOn(workflow);
    if (on.size() < 2) {
      return null;
    }
    return "The workflow turns on " + count(on.size()) + " quantification steps, " + labels(on, "<b>", "</b>")
        + ", but the Quant tab runs only one, so the workflow was not loaded.\n"
        + "In " + escapeHtml(String.valueOf(file)) + ", set only one of " + String.join(", ", keys().subList(0, 2))
        + " and " + keys().get(2) + " to true.";
  }

  /** Why a headless run does not load the workflow in {@code file}, or null when it turns on one quantification step or none. */
  public static String headlessWorkflowRefusal(Map<?, ?> workflow, Path file) {
    final List<String> on = keysTurnedOn(workflow);
    if (on.size() < 2) {
      return null;
    }
    return "The workflow turns on " + (on.size() == 2 ? "both " : "") + labels(on, "", "")
        + ", but only one quantification step can run. Set only one of " + String.join(", ", keys().subList(0, 2))
        + " and " + keys().get(2) + " to true in the workflow file " + file + ".";
  }

  /**
   * Turns off in {@code cache}, the settings saved from the last session, every quantification step
   * but the most specific one it turns on, and returns a note saying so; returns null, changing
   * nothing, when it turns on one step or none. DIA is the most specific, then DDA isobaric, then DDA
   * MS1.
   */
  public static String keepMostSpecific(Properties cache) {
    final List<String> on = keysTurnedOn(cache);
    if (on.size() < 2) {
      return null;
    }
    final String kept = on.get(on.size() - 1);
    on.stream().filter(key -> !key.equals(kept)).forEach(key -> cache.setProperty(key, "false"));
    return "WARNING: The settings saved from the last session turn on " + (on.size() == 2 ? "both " : "")
        + labels(on, "", "") + ", but only one quantification step can run. The Quant tab keeps "
        + STEPS.get(kept) + ".";
  }

  private static List<String> keys() {
    return new ArrayList<>(STEPS.keySet());
  }

  private static String count(int n) {
    return n == 2 ? "two" : "three";
  }

  /** The step names of {@code keys}, each between {@code open} and {@code close}: "A and B", "A, B and C". */
  private static String labels(List<String> keys, String open, String close) {
    final List<String> labels = keys.stream().map(k -> open + STEPS.get(k) + close).collect(Collectors.toList());
    return String.join(", ", labels.subList(0, labels.size() - 1)) + " and " + labels.get(labels.size() - 1);
  }

  private static String escapeHtml(String s) {
    return s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;");
  }
}
