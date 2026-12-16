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

import java.awt.Component;
import java.awt.Container;
import java.awt.GraphicsEnvironment;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import javax.swing.SwingUtilities;
import org.junit.Assert;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.tabs.TabQuant;
import org.nesvilab.fragpipe.tools.diann.DiannPanel;
import org.nesvilab.fragpipe.tools.diann.FragReporterPanel;
import org.nesvilab.utils.SwingUtils;

/**
 * What a run gives FragReporter and GlycoReporter's DIA mode for "Use normalized intensities
 * across runs" ({@link FragpipeRun#resolveDiaNormalizeIntensity}), from the panels the run reads.
 * Each case loads a workflow into a fresh Quant tab, and the value must follow the rule and
 * match what the Reports panel's box shows: raw for DIA-NN told not to normalize unless only
 * FragReporter runs, and the user's value otherwise. FragDIA does not drive FragReporter, so it
 * holds nothing; GlycoReporter's DIA mode reads FragDIA's table with FragDIA's own settings
 * instead, its "Cross-run normalization" among them ({@code CmdGlycoReporter.DiaSettings.ofFragDia}).
 */
public class FragpipeRunDiaNormalizeTest {

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  @Test
  public void followsTheRuleTheReportsPanelLocksItsBoxBy() throws Exception {
    for (boolean fragDia : new boolean[] {false, true}) {
      for (boolean diannNormalizes : new boolean[] {true, false}) {
        for (boolean skipQuant : new boolean[] {false, true}) {
          for (boolean user : new boolean[] {true, false}) {
            final String c = (fragDia ? "FragDIA" : "DIA-NN") + ", DIA-NN normalizes="
                + diannNormalizes + ", skip-quant=" + skipQuant + ", user=" + user;
            final TabQuant tab = load("dia.run-dia-quant", "true",
                fragDia ? "fragdia.run-fragdia" : "diann.run-diann", "true",
                "diann.diann-normalize-intensity", String.valueOf(diannNormalizes),
                "diann.skip-quant", String.valueOf(skipQuant),
                "diann.normalize-intensity", String.valueOf(user));
            final FragReporterPanel reports = find(tab, FragReporterPanel.class);

            final boolean expected = !fragDia && !diannNormalizes && !skipQuant ? false : user;
            final boolean[] given = new boolean[1];
            SwingUtilities.invokeAndWait(() -> given[0] = FragpipeRun.resolveDiaNormalizeIntensity(
                reports, find(tab, DiannPanel.class)));
            Assert.assertEquals(c, expected, given[0]);
            Assert.assertEquals(c + ": the box must show what FragReporter is given", given[0],
                reports.isNormalizeIntensity());
          }
        }
      }
    }
  }

  /**
   * A fresh tab with the values set the way loading a workflow sets them, in the given order.
   * Built last, so it holds the {@code DiaQuantification} the engine panels' {@code isRun()}
   * look up on the bus.
   */
  private static TabQuant load(String... keyValues) throws Exception {
    final Map<String, String> values = new LinkedHashMap<>();
    for (int i = 0; i < keyValues.length; i += 2) {
      values.put(keyValues[i], keyValues[i + 1]);
    }
    final TabQuant[] holder = new TabQuant[1];
    SwingUtilities.invokeAndWait(() -> holder[0] = new TabQuant());
    drain();
    SwingUtilities.invokeAndWait(() -> SwingUtils.valuesSet(holder[0], values));
    drain();
    return holder[0];
  }

  /** The passes the tab's initial syncs and the panels' enablement are applied on. */
  private static void drain() throws Exception {
    for (int i = 0; i < 4; i++) {
      SwingUtilities.invokeAndWait(() -> {});
    }
  }

  private static <T> T find(Container root, Class<T> type) {
    final List<T> hits = new ArrayList<>();
    SwingUtils.traverse(root, true, (Component c) -> {
      if (type.isInstance(c)) {
        hits.add(type.cast(c));
      }
    });
    Assert.assertEquals(type.getSimpleName(), 1, hits.size());
    return hits.get(0);
  }
}
