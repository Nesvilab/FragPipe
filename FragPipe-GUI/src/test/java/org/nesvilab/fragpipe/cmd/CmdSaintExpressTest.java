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

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.List;
import org.junit.AfterClass;
import org.junit.BeforeClass;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.tabs.TabDownstream.Mode;
import org.nesvilab.utils.OsUtils;

/**
 * The Downstream tab runs SAINTexpress on REPRINT's tables, once for spectral counts and once for
 * intensities. Both binaries ship in tools/third-party/saintexpress. They used to be looked up in
 * tools/saintexpress while the folder was tools/saintexpresss, so every run started a binary that did not
 * exist.
 */
public class CmdSaintExpressTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private static boolean wasHeadless;

  @BeforeClass
  public static void headless() {
    wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
  }

  @AfterClass
  public static void restore() {
    Fragpipe.headless = wasHeadless;
  }

  @Test
  public void eachModeRunsItsBinaryFromToolsThirdParty() throws IOException {
    Path wd = tmp.newFolder("results").toPath();
    reprint(wd.resolve("reprint.spc.tsv"), "SPC");
    reprint(wd.resolve("reprint.int.tsv"), "INT");
    String exe = OsUtils.isUnix() ? "" : ".exe";

    assertEquals(thirdParty("saintexpress/SAINTexpress-spc" + exe), binaryRun(wd, Mode.SPECTRAL_COUNT));
    assertEquals(thirdParty("saintexpress/SAINTexpress-int" + exe), binaryRun(wd, Mode.INTENSITY));
  }

  /** The first argument of the one command SAINTexpress is configured with, checked to be a file. */
  private static String binaryRun(Path wd, Mode mode) {
    CmdSaintExpress cmd = new CmdSaintExpress(true, wd);
    assertTrue(mode + " is not configured", cmd.configure(null, mode, 10, 0, ""));
    List<ProcessBuilderInfo> pbis = cmd.getBuilderDescriptor().pbis;
    assertEquals(1, pbis.size());
    String binary = pbis.get(0).pb.command().get(0);
    assertTrue(binary + " is not a file", Files.isRegularFile(Paths.get(binary)));
    return binary;
  }

  /** {@code file}'s path in tools/third-party. */
  private static String thirdParty(String file) {
    return FragpipeLocations.get().getDirTools().resolve("third-party").resolve(file).toString();
  }

  /** A REPRINT table with one bait, one control and one prey, quantified by SPC or INT. */
  private static void reprint(Path tsv, String quant) throws IOException {
    Files.write(tsv, List.of(
        "PROTID\tGENEID\tPROTLEN\tbait1_" + quant + "\tctrl1_" + quant,
        "na\tna\tna\tBAIT\tCONTROL",
        "P12345\tGENE1\t412\t7\t0"));
  }
}
