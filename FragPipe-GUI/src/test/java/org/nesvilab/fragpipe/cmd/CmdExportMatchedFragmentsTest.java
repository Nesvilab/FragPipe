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

package org.nesvilab.fragpipe.cmd;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertTrue;

import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.List;
import org.junit.After;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.tabs.TabRun;
import org.nesvilab.fragpipe.tools.fragviz.FragVizAnnotateParams;

/**
 * The command line FragViz writes the matched fragments into psm.tsv with:
 * {@code --annotate <dir> --threads <n>}, then the options the Run tab's annotation settings set
 * ({@link FragVizAnnotateParams#toCliArgs()}).
 */
public class CmdExportMatchedFragmentsTest {

  private static final Path WD = Paths.get("results", "my_experiment").toAbsolutePath().normalize();

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private boolean wasHeadless;

  @Before
  public void setUp() {
    wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
  }

  @After
  public void restore() {
    Fragpipe.headless = wasHeadless;
  }

  @Test
  public void fragVizsDefaultsPassOnlyTheFolderAndThreads() {
    assertEquals(List.of("--annotate", WD.toString(), "--threads", "8"),
        CmdExportMatchedFragments.annotateArgs(WD, 8, new FragVizAnnotateParams()));
  }

  @Test
  public void matchingMsfraggerPassesItsSettings() {
    final FragVizAnnotateParams p = new FragVizAnnotateParams();
    p.setOverride(true);
    p.setMatchMsfragger(true);
    assertEquals(List.of("--annotate", WD.toString(), "--threads", "8", "--settings", "msfragger"),
        CmdExportMatchedFragments.annotateArgs(WD, 8, p));
  }

  @Test
  public void customSettingsPassEveryOption() {
    final FragVizAnnotateParams p = new FragVizAnnotateParams();
    p.setOverride(true);
    p.setIonsFromSearch(false);
    p.setIons(List.of("b", "c", "y", "z"));
    p.setToleranceFromSearch(false);
    p.setTolerance(10);
    p.setMaxCharge("3");
    p.setLosses(List.of("H2O", "NH3"));
    p.setGlycoBackbone(List.of("bare", "hexnac"));
    p.setLabilePepRemainders(false);
    p.setSpectrumFilter(true);
    assertEquals(List.of("--annotate", WD.toString(), "--threads", "16",
            "--ions", "b,c,y,z", "--tolerance", "10", "--tolerance-unit", "ppm", "--max-charge", "3",
            "--losses", "H2O,NH3", "--mod-losses", "on", "--glyco-backbone", "bare,hexnac", "--oxonium", "on",
            "--y-ions", "on", "--labile-diagnostic", "on", "--labile-pep-remainders", "off",
            "--labile-frag-remainders", "on", "--paired-ions", "c,z", "--spectrum-filter", "msfragger"),
        CmdExportMatchedFragments.annotateArgs(WD, 16, p));
  }

  /** A relative or unnormalized output dir names the same folder as its absolute form. */
  @Test
  public void theFolderIsAbsoluteAndNormalized() {
    assertEquals(WD.toString(), CmdExportMatchedFragments.annotateArgs(
        Paths.get("results", "other", "..", "my_experiment"), 1, new FragVizAnnotateParams()).get(1));
  }

  @Test
  public void theBundledFragVizRunsInTheResultFolder() {
    Path wd = tmp.getRoot().toPath().toAbsolutePath().normalize();
    CmdExportMatchedFragments cmd = new CmdExportMatchedFragments(true, wd);
    FragVizAnnotateParams params = new FragVizAnnotateParams();

    assertTrue(cmd.configure(null, wd, 4, params, new ArrayList<>()));

    ProcessBuilder pb = cmd.getBuilderDescriptor().pbis.get(0).pb;
    List<String> expected = new ArrayList<>();
    expected.add(FragpipeLocations.get().path(TabRun.FRAGVIZ.forThisPlatform()).toAbsolutePath().normalize().toString());
    expected.addAll(CmdExportMatchedFragments.annotateArgs(wd, 4, params));
    assertEquals(expected, pb.command());
    assertEquals(wd.toFile(), pb.directory());
  }
}
