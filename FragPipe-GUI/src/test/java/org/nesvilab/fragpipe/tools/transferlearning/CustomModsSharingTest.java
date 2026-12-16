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

package org.nesvilab.fragpipe.tools.transferlearning;

import java.awt.Component;
import java.awt.Container;
import java.awt.GraphicsEnvironment;
import java.util.Map;
import javax.swing.JButton;
import javax.swing.JTabbedPane;
import javax.swing.text.JTextComponent;
import org.junit.After;
import org.junit.Assert;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.FragpipeCacheUtils;
import org.nesvilab.fragpipe.tabs.TabLibraryBuilder;
import org.nesvilab.fragpipe.tabs.TabValidation;
import org.nesvilab.fragpipe.tools.msbooster.MSBoosterPanel;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * The custom modifications field is in both the Transfer Learning and the Predicted Library panel
 * of the Library Builder tab, where the two are one value: typing in either changes both, a workflow
 * load reaches both through the one saved key, and saving sees the key once rather than tripping
 * the duplicate-key check. MSBooster's panel of the Validation tab has no such field: a workflow that
 * still sets MSBooster's old key ({@code msbooster.custom-mods}) reaches no field, and saving writes no such key.
 */
public class CustomModsSharingTest {

  private static final String KEY = "transfer-learning.custom-mods";
  /** MSBooster's key, removed with its field. */
  private static final String OLD_KEY_MSBOOSTER = "msbooster.custom-mods";

  private Tabs built;

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  /** The tabs and their panels register on the bus and post themselves there; they are taken off again. */
  @After
  public void takeTheTabsOffTheBus() throws Exception {
    if (built == null) {
      return;
    }
    PanelTestSupport.settle(() -> {
      for (Component c : PanelTestSupport.descendants(built.pane)) {
        if (Bus.isRegistered(c)) {
          Bus.unregister(c);
        }
        Bus.removeStickyEvent((Object) c);
      }
    });
  }

  @Test
  public void typingInEitherCopyChangesBoth() throws Exception {
    final Tabs t = build();
    PanelTestSupport.settle(() -> PanelTestSupport.text(t.transferLearning, "custom-mods").setText("A@K,H(2),,2.0"));
    Assert.assertEquals("A@K,H(2),,2.0", t.predSpecLib.getCustomMods());
    Assert.assertEquals("A@K,H(2),,2.0", t.transferLearning.getCustomMods());

    PanelTestSupport.settle(() -> PanelTestSupport.text(t.predSpecLib, "custom-mods.do-not-cache").setText("B@R,O(1),,16.0"));
    Assert.assertEquals("B@R,O(1),,16.0", t.transferLearning.getCustomMods());
    Assert.assertEquals("B@R,O(1),,16.0", t.predSpecLib.getCustomMods());
  }

  /** Each panel's copy greys out with its own panel's run checkbox; the text stays one value throughout. */
  @Test
  public void eachCopyFollowsItsOwnPanelsRunCheckbox() throws Exception {
    final Tabs t = build();
    Assert.assertFalse(PanelTestSupport.isEnabled(t.transferLearning, "custom-mods"));
    Assert.assertFalse(PanelTestSupport.isEnabled(t.predSpecLib, "custom-mods.do-not-cache"));

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(t.libraryBuilder, "run-pred-spec-lib", true));
    Assert.assertFalse("Transfer Learning is still off",
        PanelTestSupport.isEnabled(t.transferLearning, "custom-mods"));
    Assert.assertTrue(PanelTestSupport.isEnabled(t.predSpecLib, "custom-mods.do-not-cache"));

    PanelTestSupport.settle(() -> PanelTestSupport.text(t.predSpecLib, "custom-mods.do-not-cache").setText("E@C,H(2),,2.0"));
    Assert.assertEquals("the greyed-out copy still carries the same text", "E@C,H(2),,2.0", t.transferLearning.getCustomMods());

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(t.libraryBuilder, "run-transfer-learning", true));
    Assert.assertTrue(PanelTestSupport.isEnabled(t.transferLearning, "custom-mods"));

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(t.libraryBuilder, "run-pred-spec-lib", false));
    Assert.assertFalse(PanelTestSupport.isEnabled(t.predSpecLib, "custom-mods.do-not-cache"));
    Assert.assertTrue("the other panel is unaffected", PanelTestSupport.isEnabled(t.transferLearning, "custom-mods"));
  }

  /**
   * Each copy has its Edit mods button beside it, which greys out with it, and which saves nothing. MSBooster's panel
   * has none.
   */
  @Test
  public void eachCopyHasAnEditButtonThatGreysOutWithIt() throws Exception {
    final Tabs t = build();
    final JButton tl = editButton(t.transferLearning);
    final JButton psl = editButton(t.predSpecLib);
    Assert.assertFalse(tl.isEnabled() || psl.isEnabled());
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(t.libraryBuilder, "run-transfer-learning", true));
    Assert.assertTrue(tl.isEnabled());
    Assert.assertFalse(psl.isEnabled());
    for (JButton b : new JButton[]{tl, psl}) {
      Assert.assertNull("the button is unnamed, so it saves nothing", b.getName());
    }
    Assert.assertTrue(PanelTestSupport.descendants(t.msbooster).stream()
        .noneMatch(c -> c instanceof JButton && CustomModsButton.TEXT.equals(((JButton) c).getText())));
  }

  private static JButton editButton(Container panel) {
    final java.util.List<JButton> buttons = PanelTestSupport.descendants(panel).stream()
        .filter(c -> c instanceof JButton && CustomModsButton.TEXT.equals(((JButton) c).getText()))
        .map(c -> (JButton) c).toList();
    Assert.assertEquals(1, buttons.size());
    return buttons.get(0);
  }

  /** The one key reaches both copies; MSBooster's old key, which a workflow may still set, reaches no field. */
  @Test
  public void aWorkflowLoadReachesBothCopiesThroughTheOneKeyAndMsBoostersOldKeyNothing() throws Exception {
    final Tabs t = build();
    PanelTestSupport.settle(() -> FragpipeCacheUtils.tabsLoad(
        Map.of(KEY, "C@S,H(1),,1.0", OLD_KEY_MSBOOSTER, "D@T,,,0.5"), t.pane));
    Assert.assertEquals("C@S,H(1),,1.0", t.transferLearning.getCustomMods());
    Assert.assertEquals("C@S,H(1),,1.0", t.predSpecLib.getCustomMods());
    for (Component c : PanelTestSupport.descendants(t.pane)) {
      if (c instanceof JTextComponent) {
        Assert.assertFalse(c.getName() + " took MSBooster's old key",
            ((JTextComponent) c).getText().contains("D@T,,,0.5"));
      }
    }
  }

  @Test
  public void savingSeesTheKeyOnceAndNoMirrorNorMsBoostersOldKey() throws Exception {
    final Tabs t = build();
    PanelTestSupport.settle(() -> FragpipeCacheUtils.tabsLoad(Map.of(OLD_KEY_MSBOOSTER, "D@T,,,0.5"), t.pane));
    PanelTestSupport.settle(() -> PanelTestSupport.text(t.predSpecLib, "custom-mods.do-not-cache").setText("B@R,O(1),,16.0"));
    final Map<String, String> saved = FragpipeCacheUtils.tabPaneToMap(t.pane, false);
    Assert.assertEquals("B@R,O(1),,16.0", saved.get(KEY));
    Assert.assertFalse(saved.containsKey(OLD_KEY_MSBOOSTER));
    Assert.assertTrue("no mirror may be saved under a key of its own: " + saved.keySet(),
        saved.keySet().stream().noneMatch(k -> k.contains("custom-mods") && !k.equals(KEY)));
  }

  /**
   * The tooltip's example is one FragCast reads: each mod has its four fields, and the list ends without the trailing
   * comma that FragCast refused. The texts say the prediction server reads the field and a model fine-tuned with
   * FragCast keeps it, and no longer that MSBooster has a field of its own.
   */
  @Test
  public void theTooltipsExampleHasNoTrailingCommaAndTheTextsNameTheServerAndTheModel() {
    final String tooltip = CustomModsBox.TOOLTIP;
    final int start = tooltip.indexOf("Example: <b>") + "Example: <b>".length();
    final String example = tooltip.substring(start, tooltip.indexOf("</b>", start));
    Assert.assertFalse(example, example.endsWith(","));
    for (String mod : example.split(";")) {
      Assert.assertEquals(mod, 4, mod.split(",", -1).length);
    }
    for (String text : new String[]{CustomModsBox.TOOLTIP, CustomModsBox.NOTE, CustomModsBox.NOTE_FULL}) {
      Assert.assertTrue(text, text.contains("prediction server") && text.contains("FragCast"));
      Assert.assertFalse(text, text.contains("MSBooster"));
    }
    for (String text : new String[]{CustomModsBox.TOOLTIP, CustomModsBox.NOTE_FULL}) {
      Assert.assertTrue(text, text.contains("Predicted Library") && text.contains("stores them"));
    }
  }

  /**
   * The Validation and Library Builder tabs as {@code Fragpipe.createTabs} builds them, with the three panels picked
   * back out. The Library Builder's run checkboxes sit in the tab's row of step checkboxes, so they are clicked
   * through the tab.
   */
  private static final class Tabs {
    JTabbedPane pane;
    TabLibraryBuilder libraryBuilder;
    TransferLearningPanel transferLearning;
    PredSpecLibPanel predSpecLib;
    MSBoosterPanel msbooster;
  }

  private Tabs build() throws Exception {
    built = PanelTestSupport.build(() -> {
      final Tabs t = new Tabs();
      final TabValidation validation = new TabValidation();
      t.libraryBuilder = new TabLibraryBuilder();
      t.pane = new JTabbedPane();
      t.pane.addTab("Validation", validation);
      t.pane.addTab(TabLibraryBuilder.TAB_NAME, t.libraryBuilder);
      t.transferLearning = t.libraryBuilder.getPanelTransferLearning();
      t.predSpecLib = t.libraryBuilder.getPanelPredSpecLib();
      t.msbooster = validation.getPanelMSBooster();
      return t;
    });
    return built;
  }
}
