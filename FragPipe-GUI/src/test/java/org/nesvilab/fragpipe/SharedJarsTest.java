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
import static org.junit.Assert.assertTrue;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashSet;
import java.util.List;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import org.junit.After;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.fragpipe.cmd.CmdBase;
import org.nesvilab.fragpipe.cmd.CmdCheckCentroid;
import org.nesvilab.fragpipe.cmd.CmdGlycoShepherd;
import org.nesvilab.fragpipe.cmd.CmdPtmshepherd;
import org.nesvilab.fragpipe.cmd.CmdWriteSubMzml;

/**
 * Tools share batmass-io, jfreechart, commons-math3 and hipparchus. They ship once, in {@code <install>/lib}
 * beside the FragPipe jar, and every tool's class path takes them from there by version pattern.
 */
public class SharedJarsTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private FragpipeLocations running;
  private boolean wasHeadless;
  private Path install;
  private Path wd;

  @Before
  public void installFragPipe() throws IOException {
    install = tmp.newFolder("fragpipe-25.0").toPath().toAbsolutePath().normalize();
    for (String f : Arrays.asList("lib/fragpipe-25.0.jar", "lib/batmass-io-1.38.0.jar", "lib/jfreechart-1.5.3.jar",
        "lib/commons-math3-3.6.1.jar", "lib/hipparchus-core-1.8.jar", "lib/hipparchus-stat-1.8.jar",
        "lib/guava-32.1.3-jre.jar", "tools/supporting/ptm-shepherd/ptmshepherd-3.1.1.jar",
        "tools/supporting/glyco-shepherd/glycoshepherd-0.2.3.jar")) {
      Path p = install.resolve(f);
      Files.createDirectories(p.getParent());
      Files.createFile(p);
    }
    wd = tmp.newFolder("wd").toPath().toAbsolutePath().normalize();

    running = FragpipeLocations.Holder.locations;
    FragpipeLocations.Holder.locations = FragpipeLocations.forJar(install.resolve("lib/fragpipe-25.0.jar"), false,
        Collections.emptyList());
    wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
  }

  @After
  public void restore() {
    FragpipeLocations.Holder.locations = running;
    Fragpipe.headless = wasHeadless;
  }

  /** batmass-io goes first, so PTM-Shepherd reads LCMS files with it even if its own jar bundles an older one. */
  @Test
  public void ptmShepherdTakesTheSharedJarsFromLib() {
    CmdPtmshepherd cmd = new CmdPtmshepherd(true, wd);

    assertTrue(cmd.configure(null, true, null, null, 4, wd.resolve("db.fas"), Collections.emptyMap(),
        Collections.emptyMap(), Collections.emptyList()));

    assertEquals(Arrays.asList(install.resolve("lib/batmass-io-1.38.0.jar"),
        install.resolve("tools/supporting/ptm-shepherd/ptmshepherd-3.1.1.jar"), install.resolve("lib/jfreechart-1.5.3.jar"),
        install.resolve("lib/commons-math3-3.6.1.jar"), install.resolve("lib/hipparchus-core-1.8.jar"),
        install.resolve("lib/hipparchus-stat-1.8.jar")), classpath(cmd));
  }

  /** GlycoShepherd quantifies glycans in MS1 with IonQuant, which goes last. */
  @Test
  public void glycoShepherdTakesTheSharedJarsFromLib() {
    CmdGlycoShepherd cmd = new CmdGlycoShepherd(true, wd);
    Path ionQuant = install.resolve("tools/engines/ionquant/IonQuant-1.12.6.jar");

    assertTrue(cmd.configure(null, true, null, null, 4, Collections.emptyMap(),
        Collections.singletonMap("glyco_skip_ms1", "false"), ionQuant, Collections.emptyList()));

    assertEquals(Arrays.asList(install.resolve("tools/supporting/glyco-shepherd/glycoshepherd-0.2.3.jar"),
        install.resolve("lib/batmass-io-1.38.0.jar"), install.resolve("lib/jfreechart-1.5.3.jar"),
        install.resolve("lib/commons-math3-3.6.1.jar"), install.resolve("lib/hipparchus-core-1.8.jar"),
        install.resolve("lib/hipparchus-stat-1.8.jar"), ionQuant), classpath(cmd));
  }

  /** FragPipe's own CheckCentroid runs from the FragPipe jar, with batmass-io beside it. */
  @Test
  public void checkCentroidTakesBatmassIoFromLib() {
    CmdCheckCentroid cmd = new CmdCheckCentroid(true, wd);
    Path fragpipeJar = install.resolve("lib/fragpipe-25.0.jar");

    assertTrue(cmd.configure(fragpipeJar, 4, 4,
        Collections.singletonList(new InputLcmsFile(wd.resolve("a.mzML"), "exp1", null, "DDA"))));

    assertEquals(Arrays.asList(fragpipeJar, install.resolve("lib/batmass-io-1.38.0.jar")), classpath(cmd));
  }

  /**
   * Children that run FragPipe's own classes get all of lib/ by a wildcard. batmass-io is in it, and the copy
   * named on its own is that same jar.
   */
  @Test
  public void writeSubMzmlTakesBatmassIoFromLib() {
    CmdWriteSubMzml cmd = new CmdWriteSubMzml(true, wd);
    LcmsFileGroup group = new LcmsFileGroup("exp1",
        Collections.singletonList(new InputLcmsFile(wd.resolve("a.mzML"), "exp1", null, "DDA")));

    assertTrue(cmd.configure(null, null, null, install.resolve("lib/fragpipe-25.0.jar"), 4, 4,
        Collections.singletonMap("exp1", group), 0.5f, true, false, false, false, false));

    assertEquals(new HashSet<>(Arrays.asList(install.resolve("lib/batmass-io-1.38.0.jar").toString(),
        install.resolve("lib") + "/*")), new HashSet<>(classpathEntries(cmd)));
  }

  /** The -cp argument of the command's first process, split into its entries. */
  private static List<Path> classpath(CmdBase cmd) {
    return classpathEntries(cmd).stream().map(Paths::get).collect(Collectors.toList());
  }

  private static List<String> classpathEntries(CmdBase cmd) {
    List<String> command = cmd.getBuilderDescriptor().pbis.get(0).pb.command();
    String cp = command.get(command.indexOf("-cp") + 1).replace("\"", "");
    return Arrays.asList(cp.split(Pattern.quote(File.pathSeparator)));
  }
}
