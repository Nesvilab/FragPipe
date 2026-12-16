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

import static org.junit.Assert.assertEquals;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.tabs.TabConfig.ToolBins;
import org.nesvilab.utils.swing.UiText;

/**
 * Where the Config tab finds MSFragger and IonQuant in the tools folder: each in its own folder under
 * engines/, laid out as the FragPipe-tools release zip of each platform and edition unpacks
 * (build-msfragger.yml and build-ionquant.yml), and nowhere else. The highest version in the folder
 * wins, and of one version the commercial build. The native diaTracer is covered by
 * {@link TabConfigDiaTracerBinTest}.
 */
public class EngineLookupTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  /** The msfragger-[commercial-]&lt;version&gt;-{windows,linux}.zip of each platform and edition, unpacked. */
  @Test
  public void msfraggerIsFoundInEachReleaseZipLayout() throws IOException {
    for (boolean windows : new boolean[]{true, false}) {
      for (boolean commercial : new boolean[]{false, true}) {
        final Path tools = tmp.newFolder().toPath();
        final Path jar = msfraggerZip(tools, "4.4.1", windows, commercial);

        assertEquals((windows ? "Windows " : "Linux ") + (commercial ? "commercial" : "academic"),
            norm(jar), bins(tools).msfragger);
      }
    }
  }

  /** The ionquant-[commercial-]&lt;version&gt;.zip of each edition, unpacked. */
  @Test
  public void ionquantIsFoundInEachReleaseZipLayout() throws IOException {
    for (boolean commercial : new boolean[]{false, true}) {
      final Path tools = tmp.newFolder().toPath();
      final Path jar = ionquantZip(tools, "1.12.6", commercial);

      assertEquals(commercial ? "commercial" : "academic", norm(jar), bins(tools).ionquant);
    }
  }

  /**
   * A jar anywhere else is not MSFragger or IonQuant: not the flat tools folder of older FragPipe,
   * not the MSFragger-&lt;version&gt; folder its download made, and not a folder below the engine's.
   */
  @Test
  public void enginesOutsideTheirFolderAreNotFound() throws IOException {
    final Path tools = tmp.newFolder().toPath();
    for (String file : new String[]{"MSFragger-4.4.1.jar", "MSFragger-4.4.1/MSFragger-4.4.1.jar", "IonQuant-1.12.6.jar",
        "engines/MSFragger-4.4.1.jar", "engines/ionquant/old/IonQuant-9.9.jar", "engines/msfragger/old/MSFragger-9.9.jar",
        "engines/ionquant/MSFragger-4.4.1.jar", "engines/msfragger/IonQuant-1.12.6.jar"}) {
      touch(tools.resolve(file));
    }

    final ToolBins bins = bins(tools);

    assertEquals("", bins.msfragger);
    assertEquals("", bins.ionquant);
  }

  @Test
  public void theHighestVersionInTheFolderWins() throws IOException {
    final Path tools = tmp.newFolder().toPath();
    final Path msfragger = tools.resolve("engines/msfragger");
    touch(msfragger.resolve("MSFragger-4.9.jar"));
    final Path newest = touch(msfragger.resolve("MSFragger-4.10.jar"));
    touch(msfragger.resolve("MSFragger-Commercial-4.4.1.jar"));
    final Path ionquant = tools.resolve("engines/ionquant");
    touch(ionquant.resolve("IonQuant-Commercial-1.11.20.jar"));
    final Path newestIonQuant = touch(ionquant.resolve("IonQuant-1.12.6.jar"));

    final ToolBins bins = bins(tools);

    assertEquals(norm(newest), bins.msfragger);
    assertEquals(norm(newestIonQuant), bins.ionquant);
  }

  /** A package holds one edition; were both builds of one version there, the commercial one is used. */
  @Test
  public void ofOneVersionTheCommercialBuildWins() throws IOException {
    final Path tools = tmp.newFolder().toPath();
    touch(tools.resolve("engines/msfragger/MSFragger-4.4.1.jar"));
    final Path msfragger = touch(tools.resolve("engines/msfragger/MSFragger-Commercial-4.4.1.jar"));
    touch(tools.resolve("engines/ionquant/IonQuant-1.12.6.jar"));
    final Path ionquant = touch(tools.resolve("engines/ionquant/IonQuant-Commercial-1.12.6.jar"));

    final ToolBins bins = bins(tools);

    assertEquals(norm(msfragger), bins.msfragger);
    assertEquals(norm(ionquant), bins.ionquant);
  }

  /** Only a jar named for the engine and its version is the engine, matched ignoring case. */
  @Test
  public void onlyAJarWithAVersionIsTheEngine() throws IOException {
    final Path tools = tmp.newFolder().toPath();
    for (String file : new String[]{"MSFragger-3RD-PARTY-LICENSES.txt", "LICENSE-ACADEMIC.pdf", "MSFragger-4.4.1.jar.bak",
        "MSFragger-sources.jar", "MSFragger-.jar", "MSFraggerX-4.4.1.jar"}) {
      touch(tools.resolve("engines/msfragger").resolve(file));
    }
    Files.createDirectories(tools.resolve("engines/msfragger/MSFragger-9.0.jar"));
    assertEquals("", bins(tools).msfragger);

    final Path jar = touch(tools.resolve("engines/msfragger/msfragger-4.4.1.JAR"));
    assertEquals(norm(jar), bins(tools).msfragger);
  }

  @Test
  public void aToolsFolderWithoutEnginesHasNone() throws IOException {
    final Path tools = tmp.newFolder().toPath();
    final ToolBins bins = bins(tools);
    assertEquals("", bins.msfragger);
    assertEquals("", bins.ionquant);
    assertEquals("", bins.diatracer);

    final ToolBins missing = bins(tools.resolve("missing"));
    assertEquals("", missing.msfragger);
    assertEquals("", missing.ionquant);
    assertEquals("", missing.diatracer);
  }

  /** The Java diaTracer is no longer looked for: the release zips hold only the native binary. */
  @Test
  public void aDiaTracerJarIsNoDiaTracer() throws IOException {
    final Path tools = tmp.newFolder().toPath();
    touch(tools.resolve("engines/diatracer/diaTracer-2.2.1.jar"));

    assertEquals("", bins(tools).diatracer);
  }

  private static ToolBins bins(Path tools) {
    return TabConfig.useToolsFolder(new UiText(), tools.toString());
  }

  /**
   * The files of msfragger-[commercial-]&lt;version&gt;-{windows,linux}.zip in tools/engines/msfragger;
   * returns the jar.
   */
  public static Path msfraggerZip(Path tools, String version, boolean windows, boolean commercial) throws IOException {
    final Path dir = tools.resolve("engines").resolve("msfragger");
    final List<String> files = new ArrayList<>(List.of("MSFragger-3RD-PARTY-LICENSES.txt",
        "ext/bruker/timsdata.dll", "ext/bruker/libtimsdata.so", "ext/bruker/THIRD-PARTY-LICENSE-README.txt",
        "ext/thermo/LICENSE.TXT", "ext/thermo/License.doc", "ext/thermo/THIRD-PARTY-NOTICES.TXT",
        windows ? "ext/thermo/BatmassIoThermoServer.exe" : "ext/thermo/BatmassIoThermoServer"));
    if (!commercial) {
      files.add("LICENSE-ACADEMIC.pdf");
    }
    for (String file : files) {
      touch(dir.resolve(file));
    }
    return touch(dir.resolve(commercial ? "MSFragger-Commercial-" + version + ".jar" : "MSFragger-" + version + ".jar"));
  }

  /** The files of ionquant-[commercial-]&lt;version&gt;.zip in tools/engines/ionquant; returns the jar. */
  public static Path ionquantZip(Path tools, String version, boolean commercial) throws IOException {
    final Path dir = tools.resolve("engines").resolve("ionquant");
    touch(dir.resolve("IonQuant-3RD-PARTY-LICENSES.txt"));
    if (!commercial) {
      touch(dir.resolve("LICENSE-ACADEMIC.pdf"));
    }
    return touch(dir.resolve(commercial ? "IonQuant-Commercial-" + version + ".jar" : "IonQuant-" + version + ".jar"));
  }

  public static Path touch(Path file) throws IOException {
    Files.createDirectories(file.getParent());
    return Files.createFile(file);
  }

  private static String norm(Path p) {
    return p.toAbsolutePath().normalize().toString();
  }
}
