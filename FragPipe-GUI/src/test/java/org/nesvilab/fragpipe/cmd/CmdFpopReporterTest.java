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
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import java.nio.file.Path;
import java.util.List;
import org.junit.After;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.tools.fpopreporter.FpopReporterParams;

public class CmdFpopReporterTest {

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

  /**
   * In DIA mode FPOP-Reporter reads FragDIA's combined_precursor.tsv, which FragDIA has already
   * filtered and quantified, with its modifications as masses: no option chooses a quantity, a
   * q-value or a UniMod table.
   */
  @Test
  public void diaModeReadsFragDiasPrecursorTableAlone() {
    Path wd = tmp.getRoot().toPath();
    FpopReporterParams params = new FpopReporterParams();
    params.setMode(FpopReporterParams.Mode.DIA);
    CmdFpopReporter cmd = new CmdFpopReporter(true, wd);
    Path table = CmdFpopReporter.diaInput(wd, true);
    assertEquals(wd.resolve(CmdFragDia.OUTPUT_DIR).resolve("combined_precursor.tsv"), table);

    assertTrue(cmd.configure(null, wd, 4, params, true, table, ""));

    List<String> command = cmd.getBuilderDescriptor().pbis.get(0).pb.command();
    int report = command.indexOf("--report");
    assertTrue("no --report in " + command, report >= 0);
    assertEquals(table.toAbsolutePath().normalize().toString(), command.get(report + 1));
    for (String option : new String[] {"--qvalue", "--quant", "--normalize", "--unimod"}) {
      assertFalse(option + " in " + command, command.contains(option));
    }
  }

  /**
   * Without FragDIA, DIA mode reads DIA-NN's report.tsv with FPOP-Reporter's own defaults for the
   * quantity, q-value and normalization, which the panel no longer offers. DIA-NN names
   * modifications by UniMod accession, so the report gets FragPipe's unimod.obo.
   */
  @Test
  public void diaModeReadsDiannsReportWithTheDefaults() {
    Path wd = tmp.getRoot().toPath();
    FpopReporterParams params = new FpopReporterParams();
    params.setMode(FpopReporterParams.Mode.DIA);
    CmdFpopReporter cmd = new CmdFpopReporter(true, wd);
    Path report = CmdFpopReporter.diaInput(wd, false);
    assertEquals(wd.resolve(CmdFragDia.OUTPUT_DIR).resolve("report.tsv"), report);

    assertTrue(cmd.configure(null, wd, 4, params, true, report, ""));

    List<String> command = cmd.getBuilderDescriptor().pbis.get(0).pb.command();
    assertEquals(report.toAbsolutePath().normalize().toString(), command.get(command.indexOf("--report") + 1));
    for (String option : new String[] {"--qvalue", "--quant", "--normalize"}) {
      assertFalse(option + " in " + command, command.contains(option));
    }
    int unimod = command.indexOf("--unimod");
    assertTrue("no --unimod in " + command, unimod >= 0);
    assertEquals(FragpipeLocations.get().getDirResources().resolve("unimod/unimod.obo").toString(),
        command.get(unimod + 1));
  }

  /**
   * A custom chemistry may be written in the custom modification syntax FragCast and MSBooster read, alone or among
   * FPOP-Reporter's own forms, and is handed on as typed; an entry outside the syntax stops the run before it starts.
   */
  @Test
  public void customModsInTheSharedSyntaxAreCheckedAndHandedOn() {
    Path wd = tmp.getRoot().toPath();
    String good = "OH=hydroxyl-radical;CF3@*,C(1)F(3),,67.98739";
    assertEquals(good, command(configuredCustom(wd, good), "--fpop-mods"));
    assertEquals("15.9949@MWYFHILV,-30.0106@DE",
        command(configuredCustom(wd, "15.9949@MWYFHILV,-30.0106@DE"), "--fpop-mods"));
    for (String bad : new String[] {"CF3@B,C(1)F(3),,67.98739", "tfm;CF3@*,C(1)F(3),,abc"}) {
      FpopReporterParams params = customParams(bad);
      assertFalse(bad, new CmdFpopReporter(true, wd).configure(null, wd, 4, params, true,
          CmdFpopReporter.diaInput(wd, true), ""));
    }
  }

  private static FpopReporterParams customParams(String customMods) {
    FpopReporterParams params = new FpopReporterParams();
    params.setMode(FpopReporterParams.Mode.DIA);
    params.setModsPreset(FpopReporterParams.MODS_CUSTOM);
    params.setCustomMods(customMods);
    return params;
  }

  private static List<String> configuredCustom(Path wd, String customMods) {
    CmdFpopReporter cmd = new CmdFpopReporter(true, wd);
    assertTrue(customMods, cmd.configure(null, wd, 4, customParams(customMods), true,
        CmdFpopReporter.diaInput(wd, true), ""));
    return cmd.getBuilderDescriptor().pbis.get(0).pb.command();
  }

  private static String command(List<String> command, String option) {
    return command.get(command.indexOf(option) + 1);
  }
}
