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

package org.nesvilab.fragpipe;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertTrue;

import java.awt.Component;
import java.awt.Container;
import java.awt.GraphicsEnvironment;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import javax.swing.JCheckBox;
import javax.swing.JComponent;
import javax.swing.JTabbedPane;
import javax.swing.LookAndFeel;
import javax.swing.UIManager;
import javax.swing.border.TitledBorder;
import org.junit.AfterClass;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.tabs.TabConfig;
import org.nesvilab.fragpipe.tabs.TabDatabase;
import org.nesvilab.fragpipe.tabs.TabDeNovo;
import org.nesvilab.fragpipe.tabs.TabDiaPseudoMs2;
import org.nesvilab.fragpipe.tabs.TabDownstream;
import org.nesvilab.fragpipe.tabs.TabGlyco;
import org.nesvilab.fragpipe.tabs.TabLibraryBuilder;
import org.nesvilab.fragpipe.tabs.TabMsfragger;
import org.nesvilab.fragpipe.tabs.TabQuant;
import org.nesvilab.fragpipe.tabs.TabReports;
import org.nesvilab.fragpipe.tabs.TabRun;
import org.nesvilab.fragpipe.tabs.TabSkyline;
import org.nesvilab.fragpipe.tabs.TabValidation;
import org.nesvilab.fragpipe.tabs.TabWorkflow;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.BoldTitledBorder;
import org.nesvilab.utils.swing.PanelTestSupport;
import org.nesvilab.utils.swing.TextConsole;

/**
 * Which titles are bold. The outermost titled box on each tab page, and on each sub-tab page, draws its title
 * in bold ({@link BoldTitledBorder}), and a box inside another titled box draws it plain. A box whose title is
 * empty does not count as a box around the ones inside it. The main window's tab titles are bold; so is the
 * method's line of each sub-tab title of the Quant and Special Reports tabs, whose tool's line, in the strip's
 * own font, is not; and so are the labels of the Library Builder tab's bar of steps, drawn like the sub-tabs.
 * The Config tab has no titled box: its sections draw their titles in a band of their own, not in a border.
 * The tabs are built as FragPipe builds them ({@link Fragpipe#createMainTabs}),
 * in its order, and every box is checked, shown or hidden, on every sub-tab.
 */
public class BoldPanelTitleTest {

  private static LookAndFeel previous;
  private static JTabbedPane tabs;
  private static TabLibraryBuilder libraryBuilder;

  /**
   * The tabs under FlatLaf with FragPipe's theme ({@link SwingUtils#setLaf}), as FragPipe runs: Swing's default
   * look and feel draws its labels in bold.
   */
  @BeforeClass
  public static void buildTheTabs() throws Exception {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
    previous = UIManager.getLookAndFeel();
    PanelTestSupport.settle(SwingUtils::setLaf);
    tabs = PanelTestSupport.build(() -> {
      final JTabbedPane tp = Fragpipe.createMainTabs();
      tp.addTab(TabConfig.TAB_NAME, new TabConfig(new TextConsole()));
      tp.addTab(Fragpipe.TAB_NAME_LCMS, workflowTab());
      tp.addTab("DIA Pseudo MS2", new TabDiaPseudoMs2());
      tp.addTab("Database", new TabDatabase());
      tp.addTab(Fragpipe.TAB_NAME_MSFRAGGER, new TabMsfragger());
      final TabValidation validation = new TabValidation();
      tp.addTab("Validation", validation);
      tp.addTab("Glyco", new TabGlyco());
      libraryBuilder = new TabLibraryBuilder();
      tp.addTab(TabLibraryBuilder.TAB_NAME, libraryBuilder);
      tp.addTab(TabQuant.TAB_NAME, new TabQuant());
      tp.addTab("De Novo", new TabDeNovo());
      tp.addTab("Skyline", new TabSkyline());
      tp.addTab("Special Reports", new TabReports());
      final TabDownstream downstream = new TabDownstream();
      tp.addTab("Run", new TabRun(new TextConsole(), downstream));
      tp.addTab("Downstream", downstream);
      return tp;
    });
  }

  /**
   * The Workflow tab, built as in a headless run. In the GUI it then loads the workflow selected in its list;
   * here no workflow file is found, and the error dialog that says so would wait for an answer.
   */
  private static TabWorkflow workflowTab() {
    final boolean wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    try {
      return new TabWorkflow();
    } finally {
      Fragpipe.headless = wasHeadless;
    }
  }

  /**
   * The tabs and their panels register on the bus and post themselves there; they are taken off again, and the
   * look and feel the other tests had is put back.
   */
  @AfterClass
  public static void cleanUp() throws Exception {
    PanelTestSupport.settle(() -> {
      if (tabs != null) {
        for (Component c : PanelTestSupport.descendants(tabs)) {
          if (Bus.isRegistered(c)) {
            Bus.unregister(c);
          }
          Bus.removeStickyEvent((Object) c);
        }
      }
      if (previous != null) {
        try {
          UIManager.setLookAndFeel(previous);
        } catch (Exception e) {
          throw new IllegalStateException(e);
        }
      }
    });
  }

  @Test
  public void onlyTheOutermostBoxOnAPageHasABoldTitle() throws Exception {
    final List<String> wrong = new ArrayList<>();
    final Map<String, Integer> bold = new LinkedHashMap<>();
    PanelTestSupport.settle(() -> {
      for (int i = 0; i < tabs.getTabCount(); i++) {
        final String tab = tabs.getTitleAt(i);
        bold.put(tab, 0);
        check(tabs.getComponentAt(i), tab, tab, false, wrong, bold);
      }
    });
    assertEquals("titles in the wrong weight", List.of(), wrong);
    for (Map.Entry<String, Integer> e : bold.entrySet()) {
      if (TabConfig.TAB_NAME.equals(e.getKey())) {
        assertEquals("boxes with a bold title on " + e.getKey(), 0, (int) e.getValue());
      } else {
        assertTrue(e.getKey() + " has a box with a bold title", e.getValue() > 0);
      }
    }
  }

  @Test
  public void theTabTitlesTheSubTabMethodsAndTheStepsAreBold() throws Exception {
    final List<String> wrong = new ArrayList<>();
    final int[] subTabStrips = new int[1];
    PanelTestSupport.settle(() -> {
      if (!tabs.getFont().isBold()) {
        wrong.add("the main window's tab titles are not bold: " + tabs.getFont());
      }
      for (int i = 0; i < tabs.getTabCount(); i++) {
        for (Component c : PanelTestSupport.descendants((Container) tabs.getComponentAt(i))) {
          // a component with no font of its own would take the tabs' bold one
          if (c.getFont() == tabs.getFont()) {
            wrong.add(tabs.getTitleAt(i) + ": " + c.getClass().getSimpleName() + " " + c.getName()
                + " takes the tabs' bold font");
          }
          if (c instanceof JTabbedPane) {
            subTabStrips[0]++;
            final JTabbedPane strip = (JTabbedPane) c;
            // the method's line is bold in each title's HTML, and the tool's line in the strip's font, which is not
            if (strip.getFont().isBold()) {
              wrong.add(tabs.getTitleAt(i) + ": the sub-tabs' font is bold, the tool's line with it");
            }
            for (int j = 0; j < strip.getTabCount(); j++) {
              if (!strip.getTitleAt(j).startsWith("<html><center><b>")) {
                wrong.add(tabs.getTitleAt(i) + ": the sub-tab's method is not bold: " + strip.getTitleAt(j));
              }
            }
          }
        }
      }
      for (JCheckBox step : new JCheckBox[] {libraryBuilder.getPanelEmpLib().getCheckRun(),
          libraryBuilder.getPanelTransferLearning().getCheckRun(),
          libraryBuilder.getPanelPredSpecLib().getCheckRun()}) {
        if (!step.getFont().isBold()) {
          wrong.add("the Library Builder step " + step.getText() + " is not bold");
        }
      }
    });
    assertEquals(List.of(), wrong);
    assertEquals("the sub-tabs of Quant and Special Reports", 2, subTabStrips[0]);
  }

  /**
   * Checks {@code c} and everything in it. {@code where} names the tab and the titled boxes around {@code c};
   * {@code inTitledBox} is whether one of them has a title.
   */
  private static void check(Component c, String tab, String where, boolean inTitledBox, List<String> wrong,
      Map<String, Integer> bold) {
    String inner = where;
    boolean innerInTitledBox = inTitledBox;
    if (c instanceof JComponent && ((JComponent) c).getBorder() instanceof TitledBorder) {
      final TitledBorder border = (TitledBorder) ((JComponent) c).getBorder();
      final String title = border.getTitle();
      if (title != null && !title.isBlank()) {
        inner = where + " > " + title;
        final boolean isBold = border instanceof BoldTitledBorder;
        if (isBold && inTitledBox) {
          wrong.add(inner + ": bold, inside another titled box");
        } else if (!isBold && !inTitledBox) {
          wrong.add(inner + ": plain, with no titled box around it");
        }
        if (isBold) {
          bold.merge(tab, 1, Integer::sum);
        }
        innerInTitledBox = true;
      }
    }
    if (c instanceof Container) {
      for (Component child : ((Container) c).getComponents()) {
        check(child, tab, inner, innerInTitledBox, wrong, bold);
      }
    }
  }
}
