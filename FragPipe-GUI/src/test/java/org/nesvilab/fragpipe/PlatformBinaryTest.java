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

import java.util.function.Supplier;
import org.junit.Test;
import org.nesvilab.fragpipe.cmd.CmdSaintExpress;
import org.nesvilab.fragpipe.tabs.TabDownstream.Mode;

/** The tools ship binaries for Windows and Linux; every tool picks one for this computer the same way. */
public class PlatformBinaryTest {

  private static final PlatformBinary PERCOLATOR = new PlatformBinary(
      "tools/third-party/percolator/windows/percolator.exe", "tools/third-party/percolator/linux/percolator");

  @Test
  public void windowsRunsTheWindowsBinaryAndAnyOtherSystemTheLinuxOne() {
    assertEquals("tools/third-party/percolator/windows/percolator.exe", on("Windows 11", PERCOLATOR::forThisPlatform));
    assertEquals("tools/third-party/percolator/linux/percolator", on("Linux", PERCOLATOR::forThisPlatform));
    assertEquals("tools/third-party/percolator/linux/percolator", on("Mac OS X", PERCOLATOR::forThisPlatform));
  }

  /** SAINTexpress once gave macOS its .exe: it asked "not Unix?" where the other tools ask "Windows?". */
  @Test
  public void saintExpressOnMacOsIsTheLinuxBinaryAsForEveryOtherTool() {
    assertEquals("tools/third-party/saintexpress/SAINTexpress-int",
        on("Mac OS X", () -> CmdSaintExpress.bin(Mode.INTENSITY).forThisPlatform()));
    assertEquals("tools/third-party/saintexpress/SAINTexpress-spc.exe",
        on("Windows 11", () -> CmdSaintExpress.bin(Mode.SPECTRAL_COUNT).forThisPlatform()));
  }

  /** What {@code choice} gives while os.name is {@code osName}. */
  private static String on(String osName, Supplier<String> choice) {
    String was = System.getProperty("os.name");
    System.setProperty("os.name", osName);
    try {
      return choice.get();
    } finally {
      System.setProperty("os.name", was);
    }
  }
}
