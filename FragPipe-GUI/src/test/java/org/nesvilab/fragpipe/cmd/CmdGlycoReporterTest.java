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
import java.util.Map;
import javax.swing.SwingUtilities;
import org.junit.After;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.tools.diann.FragReporterPanel;
import org.nesvilab.fragpipe.tools.glycoreporter.GlycoReporterParams;
import org.nesvilab.utils.SwingUtils;

/**
 * GlycoReporter's DIA mode: it is given the dia-quant-output folder, whichever DIA engine wrote it,
 * and mirrors that engine's settings.
 */
public class CmdGlycoReporterTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private boolean wasHeadless;
  private Path wd;

  @Before
  public void setUp() throws Exception {
    wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    wd = tmp.newFolder("wd").toPath();
  }

  @After
  public void restore() {
    Fragpipe.headless = wasHeadless;
  }

  /**
   * The folder rather than a file in it: GlycoReporter picks FragDIA's combined_precursor.tsv, or
   * DIA-NN's report.tsv, from what the folder holds.
   */
  @Test
  public void diaIsGivenTheQuantOutputFolder() {
    for (boolean fragDia : new boolean[] {true, false}) {
      final List<String> command = dia(GlycoReporterParams.DiaQuantChannel.MS1,
          new CmdGlycoReporter.DiaSettings(fragDia, true, true, 0.01, 0.05, 0.01, 0.01));
      assertEquals(wd.resolve(CmdFragDia.OUTPUT_DIR).toAbsolutePath().normalize().toString(),
          valueOf(command, "--report"));
    }
  }

  /** Over DIA-NN, the panel's MS1 or MS2 picks DIA-NN's quantity. */
  @Test
  public void diannIsGivenTheQuantityThePanelPicks() {
    for (GlycoReporterParams.DiaQuantChannel channel : GlycoReporterParams.DiaQuantChannel.values()) {
      final List<String> command = dia(channel,
          new CmdGlycoReporter.DiaSettings(false, true, true, 0.01, 0.05, 0.01, 0.01));
      assertEquals(channel.cliValue(), valueOf(command, "--quant"));
    }
  }

  /**
   * FragDIA's combined_precursor.tsv holds the one quantity FragDIA's intensity mode names, so
   * GlycoReporter is given no --quant, whatever the panel's MS1 or MS2.
   */
  @Test
  public void fragDiaIsGivenNoQuantity() {
    for (GlycoReporterParams.DiaQuantChannel channel : GlycoReporterParams.DiaQuantChannel.values()) {
      final List<String> command = dia(channel, CmdGlycoReporter.DiaSettings.ofFragDia(
          fragDiaSettings(true)));
      assertFalse(command.toString(), command.contains("--quant"));
    }
  }

  /**
   * Whether FragDIA's table is normalized is FragDIA's own "Cross-run normalization", whatever
   * DIA-NN's greyed-out Reports group holds; MaxLFQ and the q-values are those of FragDIA's own
   * Quantification and FDR filters groups.
   */
  @Test
  public void fragDiaSettingsComeFromFragDia() {
    for (boolean normalization : new boolean[] {true, false}) {
      final CmdGlycoReporter.DiaSettings settings = CmdGlycoReporter.DiaSettings.ofFragDia(
          fragDiaSettings(normalization));
      final List<String> command = dia(GlycoReporterParams.DiaQuantChannel.MS2, settings);
      assertEquals("false", valueOf(command, "--maxlfq"));
      assertEquals(String.valueOf(normalization), valueOf(command, "--normalize"));
      assertEquals("0.02", valueOf(command, "--qvalue"));
      assertEquals("0.06", valueOf(command, "--pg-qvalue"));
      assertEquals("0.03", valueOf(command, "--global-qvalue"));
      assertEquals("0.07", valueOf(command, "--global-pg-qvalue"));
    }
  }

  /** Over DIA-NN, the Reports panel's settings, with the normalization FragReporter is given. */
  @Test
  public void diannSettingsComeFromTheReportsPanel() throws Exception {
    final FragReporterPanel[] panel = new FragReporterPanel[1];
    SwingUtilities.invokeAndWait(() -> {
      panel[0] = new FragReporterPanel();
      SwingUtils.valuesSet(panel[0], Map.of(
          "diann.use-maxlfq", "false",
          "diann.run-specific-precursor-qvalue", "0.02",
          "diann.run-specific-protein-qvalue", "0.06",
          "diann.global-precursor-qvalue", "0.03",
          "diann.global-protein-qvalue", "0.07"));
    });
    final List<String> command = dia(GlycoReporterParams.DiaQuantChannel.MS2,
        CmdGlycoReporter.DiaSettings.ofFragReporter(panel[0], false));
    assertEquals("ms2", valueOf(command, "--quant"));
    assertEquals("false", valueOf(command, "--maxlfq"));
    assertEquals("false", valueOf(command, "--normalize"));
    assertEquals(0.02, Double.parseDouble(valueOf(command, "--qvalue")), 1e-6);
    assertEquals(0.06, Double.parseDouble(valueOf(command, "--pg-qvalue")), 1e-6);
    assertEquals(0.03, Double.parseDouble(valueOf(command, "--global-qvalue")), 1e-6);
    assertEquals(0.07, Double.parseDouble(valueOf(command, "--global-pg-qvalue")), 1e-6);
  }

  /** The default glycan types (null) are GlycoReporter's own: it is given none. */
  @Test
  public void defaultGlycanTypesAreNotGiven() {
    final List<String> command = dia(GlycoReporterParams.DiaQuantChannel.MS2,
        new CmdGlycoReporter.DiaSettings(false, true, true, 0.01, 0.05, 0.01, 0.01));
    assertFalse(command.toString(), command.contains("--glycan-types"));
  }

  /** Custom glycan types are given as one argument, whatever spaces their names have. */
  @Test
  public void customGlycanTypesAreGivenAsOneArgument() {
    final String types = "High mannose[N]HexNAc(2)Hex(5+)*(0);O-glycan[ST]";
    final List<String> command = dia(GlycoReporterParams.DiaQuantChannel.MS2,
        new CmdGlycoReporter.DiaSettings(false, true, true, 0.01, 0.05, 0.01, 0.01), types);
    assertEquals(types, valueOf(command, "--glycan-types"));
  }

  /** FragDIA's settings with MaxLFQ off and these q-values, in the MS2 intensity mode. */
  private static CmdFragDia.Settings fragDiaSettings(boolean normalization) {
    return new CmdFragDia.Settings(10.0, 20.0, false, true, false, normalization, "",
        "", 0.75, "hard", 0.02, 0.03, 0.04, 0.05, 0.06, 0.07, CmdFragDia.INTENSITY_MODE_MS2, false,
        false, true, false, "", "", "", CmdFragDia.CHANNEL_NORMALIZATION_CHANNEL, 0.01);
  }

  private List<String> dia(GlycoReporterParams.DiaQuantChannel channel,
      CmdGlycoReporter.DiaSettings settings) {
    return dia(channel, settings, null);
  }

  private List<String> dia(GlycoReporterParams.DiaQuantChannel channel,
      CmdGlycoReporter.DiaSettings settings, String glycanTypes) {
    final GlycoReporterParams params = new GlycoReporterParams();
    params.setMode(GlycoReporterParams.Mode.DIA);
    params.setDiaQuantChannel(channel);
    final CmdGlycoReporter cmd = new CmdGlycoReporter(true, wd);
    assertTrue(cmd.configure(null, wd, 4, params, true, null, null, settings,
        wd.resolve(CmdFragDia.OUTPUT_DIR), "", glycanTypes));
    return cmd.getBuilderDescriptor().pbis.get(0).pb.command();
  }

  private static String valueOf(List<String> command, String flag) {
    final int i = command.indexOf(flag);
    assertTrue("no " + flag + " in " + command, i >= 0 && i + 1 < command.size());
    return command.get(i + 1);
  }
}
