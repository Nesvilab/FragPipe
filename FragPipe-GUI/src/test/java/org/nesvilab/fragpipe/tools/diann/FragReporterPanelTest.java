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

package org.nesvilab.fragpipe.tools.diann;

import java.awt.Component;
import java.awt.Container;
import java.awt.GraphicsEnvironment;
import java.util.LinkedHashMap;
import java.util.Map;
import javax.swing.AbstractButton;
import javax.swing.SwingUtilities;
import org.junit.Assert;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.api.FragpipeCacheUtils;
import org.nesvilab.utils.SwingUtils;

/**
 * The Reports panel, which only DIA-NN drives: live while DIA-NN will run FragReporter and greyed
 * out otherwise, FragDIA included, with nothing the user set rewritten either way.
 * <p>
 * And the normalized-intensity option that DIA-NN run with {@code --no-norm} makes meaningless:
 * its normalized columns then hold the raw values, so the option could only name raw reports
 * Norm.
 * <p>
 * Driven through {@code setWillRun}, {@code setDiannNormalizes} and the skip-quant box exactly
 * as {@link org.nesvilab.fragpipe.tools.DiaQuantification} (the first) and {@link DiannPanel}
 * (the other two) drive them. Enablement is applied on a later event-queue pass, so every
 * assertion is made after the queue has been drained.
 */
public class FragReporterPanelTest {

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  /**
   * FragDIA writes its own reports, so selecting it greys the panel out like no engine at all,
   * and the user's gene, recalculate and normalize choices stand untouched, ready for DIA-NN.
   */
  @Test
  public void leavesTheUsersValuesAloneWhileNotDriven() throws Exception {
    final FragReporterPanel panel = build();

    settle(() -> {
      panel.setWillRun(true);
      setSelected(panel, "gene-level-report", true);
      setSelected(panel, "recalculate-qvalues", true);
      setSelected(panel, "normalize-intensity", false);
    });

    settle(() -> panel.setWillRun(false));

    Assert.assertTrue(panel.isGeneLevelReport());
    Assert.assertTrue(panel.isRecalculateQvalue());
    Assert.assertFalse(panel.isNormalizeIntensity());
    Assert.assertFalse("the gene box must be greyed out", isEnabled(panel, "gene-level-report"));
    Assert.assertFalse("the normalize box must be greyed out",
        isEnabled(panel, "normalize-intensity"));

    settle(() -> panel.setWillRun(true));

    Assert.assertTrue(panel.isGeneLevelReport());
    Assert.assertTrue(panel.isRecalculateQvalue());
    Assert.assertFalse(panel.isNormalizeIntensity());
    Assert.assertTrue("the gene box must be live again", isEnabled(panel, "gene-level-report"));
    Assert.assertTrue("the recalculate box must be live again",
        isEnabled(panel, "recalculate-qvalues"));
    Assert.assertTrue("the normalize box must be live again",
        isEnabled(panel, "normalize-intensity"));
  }

  /** Nothing in the panel is reachable while no engine will drive FragReporter. */
  @Test
  public void greysEverythingOutWhenNoEngineWillDriveIt() throws Exception {
    final FragReporterPanel panel = build();

    settle(() -> panel.setWillRun(false));

    Assert.assertFalse(panel.isRun());
    Assert.assertFalse("the mod tag is unreachable with no engine selected",
        isEnabled(panel, "mod-tag"));
    Assert.assertFalse("skip-quant is unreachable with no engine selected",
        isEnabled(panel, "skip-quant"));
  }

  /** DIA-NN run with --no-norm: the box is held off, and the user's value comes back after. */
  @Test
  public void locksNormalizeOffWhileDiannDoesNotNormalize() throws Exception {
    final FragReporterPanel panel = build();

    settle(() -> {
      panel.setWillRun(true);
      panel.setDiannNormalizes(false);
    });

    Assert.assertFalse("DIA-NN's normalized columns hold raw values, so the box must be off",
        panel.isNormalizeIntensity());
    Assert.assertFalse("the normalize box must be greyed out, not merely cleared",
        isEnabled(panel, "normalize-intensity"));

    settle(() -> panel.setDiannNormalizes(true));

    Assert.assertTrue("the user's normalize choice must come back", panel.isNormalizeIntensity());
    Assert.assertTrue("the normalize box must be live again",
        isEnabled(panel, "normalize-intensity"));
  }

  /**
   * DIA-NN does not run with "Skip quantification", and the report being re-read may have been
   * normalized, so nothing holds the box then. A value the user picks while it is free is the
   * one that comes back after the next lock.
   */
  @Test
  public void skipQuantReleasesTheDiannLock() throws Exception {
    final FragReporterPanel panel = build();

    settle(() -> {
      panel.setWillRun(true);
      panel.setDiannNormalizes(false);
      setSelected(panel, "skip-quant", true);
    });

    Assert.assertTrue("skip-quant must hand the user's value back", panel.isNormalizeIntensity());
    Assert.assertTrue("skip-quant must leave the box live", isEnabled(panel, "normalize-intensity"));

    settle(() -> setSelected(panel, "normalize-intensity", false));
    settle(() -> setSelected(panel, "skip-quant", false));

    Assert.assertFalse(panel.isNormalizeIntensity());
    Assert.assertFalse("the lock must come back with quantification",
        isEnabled(panel, "normalize-intensity"));

    settle(() -> setSelected(panel, "skip-quant", true));

    Assert.assertFalse("the value picked while free must come back, not the one before it",
        panel.isNormalizeIntensity());
  }

  /**
   * Greying the panel out, as selecting FragDIA does, releases DIA-NN's lock and hands the user's
   * value back; going back to DIA-NN without normalization holds it again, and loses nothing.
   */
  @Test
  public void notDrivingThePanelReleasesTheLock() throws Exception {
    for (boolean user : new boolean[] {true, false}) {
      final FragReporterPanel panel = build();
      settle(() -> {
        setSelected(panel, "normalize-intensity", user);
        panel.setWillRun(true);
        panel.setDiannNormalizes(false);
      });
      Assert.assertFalse(panel.isNormalizeIntensity());

      settle(() -> panel.setWillRun(false));
      Assert.assertEquals("nothing drives the panel, so the user's value stands", user,
          panel.isNormalizeIntensity());

      settle(() -> panel.setWillRun(true));
      Assert.assertFalse("back on DIA-NN without normalization, the box must be off again",
          panel.isNormalizeIntensity());

      settle(() -> panel.setDiannNormalizes(true));
      Assert.assertEquals("the user's value must survive the round trip", user,
          panel.isNormalizeIntensity());
      Assert.assertTrue(isEnabled(panel, "normalize-intensity"));
    }
  }

  /**
   * A workflow can set the box before or after the settings that lock it. Set while it is held,
   * the value is the user's own, also when it equals the held value: the box stays held, and
   * the loaded value, not the one from before the load, is what comes back and what FragReporter
   * is given.
   */
  @Test
  public void aValueLoadedWhileHeldIsTheUsersOwn() throws Exception {
    for (boolean before : new boolean[] {true, false}) {
      for (boolean loaded : new boolean[] {true, false}) {
        final String c = "before=" + before + ", loaded=" + loaded;
        final FragReporterPanel panel = build();
        settle(() -> {
          setSelected(panel, "normalize-intensity", before);
          panel.setWillRun(true);
          panel.setDiannNormalizes(false);
        });

        settle(() -> load(panel, Map.of("normalize-intensity", String.valueOf(loaded))));

        Assert.assertFalse(c + ": the box must stay held off", panel.isNormalizeIntensity());
        Assert.assertFalse(c, isEnabled(panel, "normalize-intensity"));
        Assert.assertEquals(c + ": DIA-NN normalizing, FragReporter must get the loaded value",
            loaded, panel.effectiveNormalizeIntensity(true, true));

        settle(() -> panel.setDiannNormalizes(true));

        Assert.assertEquals(c + ": the loaded value must be the one that comes back", loaded,
            panel.isNormalizeIntensity());
        Assert.assertTrue(c, isEnabled(panel, "normalize-intensity"));
      }
    }
  }

  /**
   * One load can set the box and, in the same map, release or apply the hold, in either order.
   * The loaded value is what the box shows once nothing holds it. Skip-quant is the only one of
   * the hold's inputs that lives in this panel, so it stands in for the others here.
   */
  @Test
  public void aLoadThatAlsoChangesTheHoldKeepsTheLoadedValue() throws Exception {
    for (boolean valueFirst : new boolean[] {true, false}) {
      for (boolean skipBefore : new boolean[] {true, false}) {
        for (boolean before : new boolean[] {true, false}) {
          for (boolean loaded : new boolean[] {true, false}) {
            final String c = "valueFirst=" + valueFirst + ", skip " + skipBefore + " -> "
                + !skipBefore + ", before=" + before + ", loaded=" + loaded;
            final FragReporterPanel panel = build();
            settle(() -> {
              setSelected(panel, "normalize-intensity", before);
              setSelected(panel, "skip-quant", skipBefore);
              panel.setWillRun(true);
              panel.setDiannNormalizes(false);
            });
            final Map<String, String> workflow = new LinkedHashMap<>();
            if (valueFirst) {
              workflow.put("normalize-intensity", String.valueOf(loaded));
            }
            workflow.put("skip-quant", String.valueOf(!skipBefore));
            if (!valueFirst) {
              workflow.put("normalize-intensity", String.valueOf(loaded));
            }

            settle(() -> load(panel, workflow));

            // Skip-quant on releases DIA-NN's lock; off applies it.
            final boolean held = skipBefore;
            Assert.assertEquals(c, !held && loaded, panel.isNormalizeIntensity());
            Assert.assertEquals(c, !held, isEnabled(panel, "normalize-intensity"));

            settle(() -> panel.setDiannNormalizes(true));

            Assert.assertEquals(c + ": the loaded value must be the one that comes back", loaded,
                panel.isNormalizeIntensity());
          }
        }
      }
    }
  }

  /**
   * Saving a workflow, or the UI cache on exit, while the box is held writes the user's own value,
   * not the held one. Loaded again, as after a restart, before or after the hold is applied, it
   * is the value that comes back once nothing holds the box.
   */
  @Test
  public void aWorkflowSavedWhileHeldKeepsTheUsersValue() throws Exception {
    for (boolean user : new boolean[] {true, false}) {
      final String c = "user=" + user;
      final FragReporterPanel panel = build();
      settle(() -> {
        setSelected(panel, "normalize-intensity", user);
        panel.setWillRun(true);
        panel.setDiannNormalizes(false);
      });
      Assert.assertFalse(c + ": the box must be held off", panel.isNormalizeIntensity());

      final Map<String, String> saved = save(panel);
      Assert.assertEquals(c + ": the saved value must be the user's, not the held one",
          String.valueOf(user), saved.get("diann.normalize-intensity"));

      for (boolean loadFirst : new boolean[] {true, false}) {
        final String cc = c + ", loadFirst=" + loadFirst;
        final FragReporterPanel reloaded = build();
        settle(() -> {
          if (loadFirst) {
            SwingUtils.valuesSet(reloaded, saved);
          }
          reloaded.setWillRun(true);
          reloaded.setDiannNormalizes(false);
          if (!loadFirst) {
            SwingUtils.valuesSet(reloaded, saved);
          }
        });
        Assert.assertFalse(cc + ": the box must be held again", reloaded.isNormalizeIntensity());
        Assert.assertEquals(cc, String.valueOf(user),
            save(reloaded).get("diann.normalize-intensity"));

        settle(() -> reloaded.setDiannNormalizes(true));
        Assert.assertEquals(cc + ": the user's value must come back", user,
            reloaded.isNormalizeIntensity());
        Assert.assertEquals(cc + ": free, the box saves what it shows", String.valueOf(user),
            save(reloaded).get("diann.normalize-intensity"));
      }
    }
  }

  /**
   * Every order of the three inputs that decide the normalize box: whether DIA-NN drives the
   * panel, DIA-NN's own normalization and skip-quant. Each sequence of four toggles, for either
   * user value, must leave the box where the rule puts it after every step, hand the user's
   * value back whenever nothing holds it, and, while the panel will run, show exactly what
   * FragReporter is given.
   */
  @Test
  public void composesTheLockInAnyOrder() throws Exception {
    final String[] names = {"run", "diann-norm", "skip"};
    for (boolean user : new boolean[] {true, false}) {
      for (int seq = 0; seq < 3 * 3 * 3 * 3; seq++) {
        final FragReporterPanel panel = build();
        // DIA-NN drives the panel, DIA-NN normalizes, skip-quant.
        final boolean[] in = {true, true, false};
        settle(() -> {
          setSelected(panel, "normalize-intensity", user);
          panel.setWillRun(in[0]);
          panel.setDiannNormalizes(in[1]);
        });
        final StringBuilder path = new StringBuilder("user=" + user + ":");
        for (int step = 0, code = seq; step < 4; step++, code /= 3) {
          final int toggle = code % 3;
          in[toggle] = !in[toggle];
          path.append(' ').append(names[toggle]);
          settle(() -> {
            if (toggle == 1) {
              panel.setDiannNormalizes(in[1]);
            } else if (toggle == 2) {
              setSelected(panel, "skip-quant", in[2]);
            } else {
              panel.setWillRun(in[0]);
            }
          });

          final Boolean forced = in[0] && !in[2] && !in[1] ? Boolean.FALSE : null;
          Assert.assertEquals(path.toString(), forced != null ? forced : user,
              panel.isNormalizeIntensity());
          Assert.assertEquals(path.toString(), in[0] && forced == null,
              isEnabled(panel, "normalize-intensity"));
          if (in[0]) {
            // As FragpipeRun asks; DiannPanel reads its box as false while it is greyed out.
            final boolean diannReports = !in[2] && in[1];
            Assert.assertEquals(path.toString(), panel.isNormalizeIntensity(),
                panel.effectiveNormalizeIntensity(true, diannReports));
          }
        }
      }
    }
  }

  private static FragReporterPanel build() throws Exception {
    final FragReporterPanel[] holder = new FragReporterPanel[1];
    SwingUtilities.invokeAndWait(() -> holder[0] = new FragReporterPanel());
    return holder[0];
  }

  /** Runs the action on the EDT, then drains the passes {@code updateEnabledStatus} defers to. */
  private static void settle(Runnable action) throws Exception {
    SwingUtilities.invokeAndWait(action);
    SwingUtilities.invokeAndWait(() -> {});
    SwingUtilities.invokeAndWait(() -> {});
  }

  /**
   * Sets values the way loading a workflow does: by component name, through
   * {@link SwingUtils#valuesSet}, in the map's iteration order.
   */
  private static void load(FragReporterPanel panel, Map<String, String> values) {
    final Map<String, String> named = new LinkedHashMap<>();
    values.forEach((k, v) -> named.put("diann." + k, v));
    SwingUtils.valuesSet(panel, named);
  }

  /**
   * Reads the values the way saving a workflow or the UI cache does: through each named
   * component that {@link FragpipeCacheUtils#isCacheableName} admits.
   */
  private static Map<String, String> save(FragReporterPanel panel) throws Exception {
    final Map<String, String> values = new LinkedHashMap<>();
    SwingUtilities.invokeAndWait(() -> values.putAll(
        SwingUtils.valuesGet(panel, FragpipeCacheUtils::isCacheableName)));
    return values;
  }

  private static boolean isEnabled(Container root, String name) {
    return find(root, name).isEnabled();
  }

  private static boolean isSelected(Container root, String name) {
    return ((AbstractButton) find(root, name)).isSelected();
  }

  private static void setSelected(Container root, String name, boolean selected) {
    ((AbstractButton) find(root, name)).setSelected(selected);
  }

  private static Component find(Container root, String name) {
    final Component hit = findOrNull(root, name);
    if (hit == null) {
      throw new AssertionError("no component named " + name);
    }
    return hit;
  }

  /**
   * Components are renamed with the panel's {@code diann.} prefix at construction, so the search
   * is on the suffix rather than the name the control was built with.
   */
  private static Component findOrNull(Container root, String name) {
    for (Component c : root.getComponents()) {
      final String n = c.getName();
      if (n != null && (n.equals(name) || n.endsWith("." + name))) {
        return c;
      }
      if (c instanceof Container) {
        final Component hit = findOrNull((Container) c, name);
        if (hit != null) {
          return hit;
        }
      }
    }
    return null;
  }
}
