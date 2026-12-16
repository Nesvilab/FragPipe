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
import static org.junit.Assert.assertNull;

import java.io.IOException;
import java.nio.file.Path;
import java.util.Collections;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.tabs.EngineLookupTest;

/**
 * The Bruker and Thermo libraries that come with MSFragger, in tools/engines/msfragger/ext as each
 * platform's and edition's release zip unpacks. Every tool that reads Bruker or Thermo data takes
 * them from there: MSFragger, IonQuant, PTM-Shepherd and the other Java tools through
 * {@code -Dlibs.bruker.dir} and {@code -Dlibs.thermo.dir}, the native diaTracer and FragDIA
 * through the timsdata library file of the running platform, and FragDIA also through the
 * {@code ext/thermo} folder, whose {@code BatmassIoThermoServer} reads a {@code .raw}.
 */
public class CmdMsfraggerExtLibsTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void theBrukerLibrariesAreInMsfraggersExtFolderInEveryZip() throws IOException {
    for (boolean windows : new boolean[]{true, false}) {
      for (boolean commercial : new boolean[]{false, true}) {
        final Path jar = EngineLookupTest.msfraggerZip(tmp.newFolder().toPath(), "4.4.1", windows, commercial);
        final Path bruker = jar.getParent().resolve("ext").resolve("bruker");
        final String zip = (windows ? "Windows " : "Linux ") + (commercial ? "commercial" : "academic");

        assertEquals(zip, bruker, CmdMsfragger.searchExtLibsBruker(Collections.singletonList(jar.getParent())));
        assertEquals(zip, bruker, CmdMsfragger.searchExtLibsBruker(Collections.singletonList(jar)));
        // the zip of either platform holds both platforms' timsdata
        assertEquals(zip, bruker.resolve("timsdata.dll"), CmdMsfragger.findBrukerTimsdataLib(bruker, true));
        assertEquals(zip, bruker.resolve("libtimsdata.so"), CmdMsfragger.findBrukerTimsdataLib(bruker, false));
      }
    }
  }

  /** Each zip holds only its own platform's Thermo reader, which is what the folder is found by. */
  @Test
  public void theThermoReaderIsInMsfraggersExtFolderOfItsPlatformsZip() throws IOException {
    for (boolean windows : new boolean[]{true, false}) {
      for (boolean commercial : new boolean[]{false, true}) {
        final Path jar = EngineLookupTest.msfraggerZip(tmp.newFolder().toPath(), "4.4.1", windows, commercial);
        final Path thermo = jar.getParent().resolve("ext").resolve("thermo");
        final String zip = (windows ? "Windows " : "Linux ") + (commercial ? "commercial" : "academic");

        assertEquals(zip, thermo, CmdMsfragger.searchExtLibsThermo(Collections.singletonList(jar.getParent()), windows));
        assertNull(zip + " on the other platform", CmdMsfragger.searchExtLibsThermo(Collections.singletonList(jar.getParent()), !windows));
      }
    }
  }

  @Test
  public void anMsfraggerFolderWithoutExtHasNoLibraries() throws IOException {
    final Path msfragger = EngineLookupTest.touch(tmp.getRoot().toPath().resolve("engines/msfragger/MSFragger-4.4.1.jar")).getParent();

    assertNull(CmdMsfragger.searchExtLibsBruker(Collections.singletonList(msfragger)));
    assertNull(CmdMsfragger.searchExtLibsThermo(Collections.singletonList(msfragger), true));
    assertNull(CmdMsfragger.searchExtLibsThermo(Collections.singletonList(msfragger), false));
    assertNull(CmdMsfragger.findBrukerTimsdataLib(msfragger.resolve("ext/bruker"), true));
    assertNull(CmdMsfragger.findBrukerTimsdataLib(null, false));
  }
}
