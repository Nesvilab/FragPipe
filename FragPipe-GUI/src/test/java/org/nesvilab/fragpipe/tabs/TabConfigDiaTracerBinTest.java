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

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import org.junit.Assert;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.tabs.TabConfig.ToolBins;
import org.nesvilab.utils.OsUtils;
import org.nesvilab.utils.swing.UiText;

/**
 * The Config tab finds the native diaTracer in tools/engines/diatracer, and only there, as a file
 * named diaTracer-&lt;version&gt;[.exe] or diaTracer-Commercial-&lt;version&gt;[.exe]. The FragPipe-tools release
 * zips put license files in tools/engines/diatracer next to the binary: LICENSE-ACADEMIC.pdf for the academic
 * edition, and diaTracer-3RD-PARTY-LICENSES.txt in older releases. Those must never be taken for the
 * binary: the GUI would run the text file with -V and report diaTracer as invalid. On Linux, where the
 * binary has no .exe to tell it apart, the license text used to win whenever its name sorted above the
 * binary's version (the commercial edition, or any version below 3.1).
 */
public class TabConfigDiaTracerBinTest {

  private static final String THIRD_PARTY_LICENSES = "diaTracer-3RD-PARTY-LICENSES.txt";
  private static final String ACADEMIC_LICENSE = "LICENSE-ACADEMIC.pdf";

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void eachReleaseZipLayoutResolvesToItsBinary() throws IOException {
    // binary name, the other files of its zip, and whether it is the Windows build
    record Layout(String binary, List<String> others, boolean win) {
    }
    List<Layout> layouts = List.of(
        new Layout("diaTracer-3.1.0", List.of(ACADEMIC_LICENSE, THIRD_PARTY_LICENSES), false),
        new Layout("diaTracer-3.1.0.exe", List.of(ACADEMIC_LICENSE, THIRD_PARTY_LICENSES), true),
        new Layout("diaTracer-Commercial-3.1.0", List.of(THIRD_PARTY_LICENSES), false),
        new Layout("diaTracer-Commercial-3.1.0.exe", List.of(THIRD_PARTY_LICENSES), true),
        // a version that sorts below "3RD-PARTY-LICENSES.txt"
        new Layout("diaTracer-3.0.0", List.of(ACADEMIC_LICENSE, THIRD_PARTY_LICENSES), false),
        new Layout("diaTracer-3.0.0.exe", List.of(ACADEMIC_LICENSE, THIRD_PARTY_LICENSES), true),
        new Layout("diaTracer-3.2.0-rc1", List.of(ACADEMIC_LICENSE, THIRD_PARTY_LICENSES), false));
    int i = 0;
    for (Layout layout : layouts) {
      Path tools = tmp.newFolder("tools" + i++).toPath();
      Path folder = Files.createDirectories(tools.resolve("engines").resolve("diatracer"));
      Path binary = Files.createFile(folder.resolve(layout.binary()));
      for (String other : layout.others()) {
        Files.createFile(folder.resolve(other));
      }
      Assert.assertEquals(layout.binary() + " with " + layout.others() + (layout.win() ? " on Windows" : " on Linux"),
          norm(binary), TabConfig.getDiaTracerRustBin(tools.toString(), layout.win()));
    }
  }

  @Test
  public void licenseFilesAloneAreNoBinary() throws IOException {
    Path tools = tmp.newFolder("tools").toPath();
    Path folder = Files.createDirectories(tools.resolve("engines").resolve("diatracer"));
    for (String name : List.of(THIRD_PARTY_LICENSES, ACADEMIC_LICENSE, "diaTracer-3.1.0-linux.zip",
        "diaTracer-3.1.0.log", "diaTracer-2.2.1.jar")) {
      Files.createFile(folder.resolve(name));
    }
    Assert.assertEquals("on Linux", "", TabConfig.getDiaTracerRustBin(tools.toString(), false));
    Assert.assertEquals("on Windows", "", TabConfig.getDiaTracerRustBin(tools.toString(), true));
  }

  /**
   * A binary anywhere else is not diaTracer: not the flat tools folder of older FragPipe, and not a
   * folder below diaTracer's.
   */
  @Test
  public void binariesOutsideTheDiaTracerFolderAreNotFound() throws IOException {
    Path tools = tmp.newFolder("tools").toPath();
    for (String name : List.of("diaTracer-3.1.0", "diaTracer-3.1.0.exe", "engines/diaTracer-3.1.0",
        "engines/diaTracer-3.1.0.exe", "engines/diatracer/old/diaTracer-9.0.0", "engines/diatracer/old/diaTracer-9.0.0.exe",
        "engines/msfragger/diaTracer-3.1.0", "engines/msfragger/diaTracer-3.1.0.exe")) {
      Path file = tools.resolve(name);
      Files.createDirectories(file.getParent());
      Files.createFile(file);
    }
    Assert.assertEquals("on Linux", "", TabConfig.getDiaTracerRustBin(tools.toString(), false));
    Assert.assertEquals("on Windows", "", TabConfig.getDiaTracerRustBin(tools.toString(), true));
  }

  /** Of one version, the commercial build wins; a higher version wins over either. */
  @Test
  public void theHighestVersionWinsAndOfOneVersionTheCommercialBuild() throws IOException {
    for (boolean win : new boolean[]{true, false}) {
      String exe = win ? ".exe" : "";
      Path tools = tmp.newFolder().toPath();
      Path folder = Files.createDirectories(tools.resolve("engines").resolve("diatracer"));
      Files.createFile(folder.resolve("diaTracer-3.1.0" + exe));
      Path commercial = Files.createFile(folder.resolve("diaTracer-Commercial-3.1.0" + exe));
      Assert.assertEquals(norm(commercial), TabConfig.getDiaTracerRustBin(tools.toString(), win));

      Path higher = Files.createFile(folder.resolve("diaTracer-3.10.0" + exe));
      Assert.assertEquals(norm(higher), TabConfig.getDiaTracerRustBin(tools.toString(), win));
    }
  }

  /** The tools folder of an installed package, through the lookup the Config tab runs on this computer. */
  @Test
  public void packageToolsFolderResolvesTheBinaryForThisComputer() throws IOException {
    Path tools = tmp.newFolder("tools").toPath();
    Path folder = Files.createDirectories(tools.resolve("engines").resolve("diatracer"));
    Path exe = Files.createFile(folder.resolve("diaTracer-Commercial-3.1.0.exe"));
    Path elf = Files.createFile(folder.resolve("diaTracer-Commercial-3.1.0"));
    Files.createFile(folder.resolve(THIRD_PARTY_LICENSES));

    ToolBins bins = TabConfig.useToolsFolder(new UiText(), tools.toString());

    Assert.assertEquals(norm(OsUtils.isWindows() ? exe : elf), bins.diatracer);
  }

  private static String norm(Path p) {
    return p.toAbsolutePath().normalize().toString();
  }
}
