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

package org.nesvilab.fragpipe.build;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertThrows;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.nio.file.Files;
import java.util.List;
import org.junit.Test;

/**
 * A Windows build cannot keep execute bits, so the Linux zip sets mode 755 on the files that must run: every
 * {@code exec} path of a fetched tool, the third-party ones in tools/third-party among them, and the launcher.
 */
public class LinuxExecPathsTest {

  private static final String STORE = "\"schema\": 1, \"store\": \"https://github.com/Nesvilab/FragPipe-tools\"";

  private static final String PTMPROPHET_RS = "{\"name\": \"ptmprophet-rs\", \"category\": \"supporting\", \"version\": \"0.1.0\","
      + " \"license\": \"LGPL-3.0-or-later\", \"assets\": {"
      + " \"windows\": {\"name\": \"ptmprophet-rs-0.1.0-windows.zip\", \"sha256\": \"aa\"},"
      + " \"linux\": {\"name\": \"ptmprophet-rs-0.1.0-linux.zip\", \"sha256\": \"bb\"}},"
      + " \"exec\": [\"linux/ptmprophet-rs\"]}";

  private static final String MSFRAGGER = "{\"name\": \"msfragger\", \"category\": \"engines\", \"version\": \"4.5-rc19\","
      + " \"license\": \"LicenseRef-MSFragger-Academic\", \"editions\": {"
      + " \"academic\": {\"assets\": {"
      + "   \"windows\": {\"name\": \"msfragger-4.5-rc19-windows.zip\", \"sha256\": \"11\"},"
      + "   \"linux\": {\"name\": \"msfragger-4.5-rc19-linux.zip\", \"sha256\": \"22\"}}},"
      + " \"commercial\": {\"assets\": {"
      + "   \"windows\": {\"name\": \"msfragger-commercial-4.5-rc19-windows.zip\", \"sha256\": \"33\"},"
      + "   \"linux\": {\"name\": \"msfragger-commercial-4.5-rc19-linux.zip\", \"sha256\": \"44\"}}}},"
      + " \"exec\": [\"ext/thermo/BatmassIoThermoServer\"]}";

  private static final String SOMETOOL = "{\"name\": \"sometool\", \"category\": \"third-party\", \"version\": \"2.0\","
      + " \"license\": \"MIT\", \"assets\": {"
      + " \"windows\": {\"name\": \"sometool-2.0-windows.zip\", \"sha256\": \"p1\"},"
      + " \"linux\": {\"name\": \"sometool-2.0-linux.zip\", \"sha256\": \"p2\"}},"
      + " \"exec\": [\"SomeTool-2.0\"]}";

  private static Components components(String... entries) {
    return Components.parse("{" + STORE + ", \"components\": [" + String.join(",", entries) + "]}");
  }

  /** MSFragger's Thermo reader is one of them: the GUI used to set its bit after a download. */
  @Test
  public void execPathOfAFetchedToolIsUnderItsFolder() {
    LinuxExecPaths exec = LinuxExecPaths.of(components(PTMPROPHET_RS, MSFRAGGER), Edition.ACADEMIC, List.of());

    assertEquals(List.of("tools/engines/msfragger/ext/thermo/BatmassIoThermoServer", "tools/supporting/ptmprophet-rs/linux/ptmprophet-rs"),
        exec.paths());
  }

  /** A third-party tool's programs are exec paths in its folder, tools/third-party/&lt;name&gt;, as any other tool's. */
  @Test
  public void execPathOfAThirdPartyToolIsUnderToolsThirdParty() {
    LinuxExecPaths exec = LinuxExecPaths.of(components(PTMPROPHET_RS, SOMETOOL), Edition.ACADEMIC, List.of());

    assertEquals(List.of("tools/supporting/ptmprophet-rs/linux/ptmprophet-rs", "tools/third-party/sometool/SomeTool-2.0"),
        exec.paths());
  }

  /**
   * The Linux programs of the third-party tools, which git kept at mode 755 in third-party/ before they came from
   * FragPipe-tools releases: the repository's components.json names each one, in its folder in tools/third-party.
   */
  @Test
  public void repositorysComponentsJsonNamesEveryThirdPartyLinuxProgram() throws IOException {
    Components components = Components.parse(Files.readString(GitWorkTree.repository().resolve("components.json")));

    for (Edition edition : Edition.values()) {
      List<String> thirdParty =
          LinuxExecPaths.of(components, edition).paths().stream().filter(p -> p.startsWith("tools/third-party/")).toList();
      assertEquals(List.of("tools/third-party/percolator/linux/percolator", "tools/third-party/saintexpress/SAINTexpress-int",
          "tools/third-party/saintexpress/SAINTexpress-spc"), thirdParty);
    }
  }

  /**
   * The commercial zips of FragDIA, FragNovo and FragCast keep the paths of the academic ones, so the repository's
   * components.json names the same Linux programs of the engines for both editions.
   */
  @Test
  public void repositorysComponentsJsonNamesTheSameEngineLinuxProgramsForBothEditions() throws IOException {
    Components components = Components.parse(Files.readString(GitWorkTree.repository().resolve("components.json")));

    for (Edition edition : Edition.values()) {
      List<String> engines =
          LinuxExecPaths.of(components, edition).paths().stream().filter(p -> p.startsWith("tools/engines/")).toList();
      assertEquals(edition.id, List.of("tools/engines/fragcast/linux/fragcast", "tools/engines/fragdia/linux/fragdia",
          "tools/engines/fragnovo/linux/fragnovo", "tools/engines/msfragger/ext/thermo/BatmassIoThermoServer"), engines);
    }
  }

  /**
   * An exec path names one file. A third-party program's Windows build, with the Linux one's name plus .exe, is no
   * exec path, and neither is the Linux one at its place before tools/third-party.
   */
  @Test
  public void execPathMatchesItsOwnFileOnly() {
    LinuxExecPaths exec = LinuxExecPaths.of(components(PTMPROPHET_RS, SOMETOOL), Edition.ACADEMIC, List.of());

    assertTrue(exec.matches("tools/supporting/ptmprophet-rs/linux/ptmprophet-rs"));
    assertTrue(exec.matches("tools/third-party/sometool/SomeTool-2.0"));
    assertFalse(exec.matches("tools/third-party/sometool/SomeTool-2.0.exe"));
    assertFalse(exec.matches("tools/supporting/ptmprophet-rs/linux/ptmprophet-rs.sig"));
    assertFalse(exec.matches("tools/supporting/ptmprophet-rs/linux"));
    assertFalse(exec.matches("third-party/sometool/SomeTool-2.0"));
  }

  /** An exec path that names no file in the package is a mistake in components.json. */
  @Test
  public void unmatchedListsTheExecPathsThatNameNoPackagedFile() {
    LinuxExecPaths exec = LinuxExecPaths.of(components(PTMPROPHET_RS, MSFRAGGER, SOMETOOL), Edition.ACADEMIC, List.of());

    assertEquals(List.of("tools/engines/msfragger/ext/thermo/BatmassIoThermoServer"),
        exec.unmatched(List.of("tools/supporting/ptmprophet-rs/linux/ptmprophet-rs", "tools/third-party/sometool/SomeTool-2.0",
            "tools/engines/msfragger/MSFragger-4.5-rc19.jar")));
  }

  /** startScripts writes bin/fragpipe, the Linux launcher; it runs, so it is an exec path of every package. */
  @Test
  public void launcherIsAnExecPath() {
    LinuxExecPaths exec = LinuxExecPaths.of(components(PTMPROPHET_RS), Edition.ACADEMIC);

    assertEquals(List.of("bin/fragpipe", "tools/supporting/ptmprophet-rs/linux/ptmprophet-rs"), exec.paths());
    assertTrue(exec.matches("bin/fragpipe"));
    assertFalse(exec.matches("bin/fragpipe.bat"));
  }

  /** exec names files of the tool itself; a path out of its folder would mark another tool's file. */
  @Test
  public void execPathOutsideTheToolsFolderIsRefused() {
    String entry = PTMPROPHET_RS.replace("\"linux/ptmprophet-rs\"", "\"../fragspeclib/linux/fragspeclib\"");

    IllegalArgumentException e = assertThrows(IllegalArgumentException.class, () -> components(entry));
    assertEquals("components.json: ptmprophet-rs has exec path ../fragspeclib/linux/fragspeclib; it must name a file"
        + " inside its folder tools/supporting/ptmprophet-rs", e.getMessage());
  }
}
