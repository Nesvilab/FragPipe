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
import org.junit.Assert;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.tabs.TabConfig.ToolBins;
import org.nesvilab.utils.OsUtils;
import org.nesvilab.utils.swing.UiText;

/**
 * Where the tools folder is not locked, the Config tab must show the folder the user picked, even
 * when the pick turns out to hold none of the tools: the "No MSFragger was found in ..." errors
 * name the folder searched. Leaving the previously configured folder in the text box in that case
 * made Browse look dead. MSFragger, IonQuant and diaTracer are found in their folders under
 * engines/ ({@link EngineLookupTest}).
 */
public class TabConfigToolsFolderTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void folderWithoutAnyToolsStillBecomesTheDisplayedFolder() throws IOException {
    Path configured = tmp.newFolder("old-install", "tools").toPath();
    Path picked = tmp.newFolder("new-install", "tools").toPath();

    UiText field = new UiText();
    field.setText(configured.toString());

    ToolBins bins = TabConfig.useToolsFolder(field, picked.toString());

    Assert.assertEquals("the folder the user picked has to be the one displayed",
        picked.toString(), field.getText());
    Assert.assertEquals("no MSFragger there", "", bins.msfragger);
    Assert.assertEquals("no IonQuant there", "", bins.ionquant);
    Assert.assertEquals("no diaTracer there", "", bins.diatracer);
  }

  /** A folder that does not exist at all is still what the user asked for. */
  @Test
  public void missingFolderStillBecomesTheDisplayedFolder() throws IOException {
    Path configured = tmp.newFolder("tools").toPath();
    Path gone = configured.resolveSibling("deleted-build").resolve("tools");

    UiText field = new UiText();
    field.setText(configured.toString());

    ToolBins bins = TabConfig.useToolsFolder(field, gone.toString());

    Assert.assertEquals(gone.toString(), field.getText());
    Assert.assertEquals("", bins.msfragger);
  }

  @Test
  public void folderWithToolsResolvesTheNewestOfEach() throws IOException {
    Path tools = tmp.newFolder("tools").toPath();
    Path engines = Files.createDirectories(tools.resolve("engines"));
    Files.createFile(Files.createDirectories(engines.resolve("msfragger")).resolve("MSFragger-4.3.jar"));
    Path msfragger = Files.createFile(engines.resolve("msfragger").resolve("MSFragger-4.4.1.jar"));
    Path ionquant = Files.createFile(Files.createDirectories(engines.resolve("ionquant")).resolve("IonQuant-1.11.20.jar"));
    Path diatracer = Files.createFile(Files.createDirectories(engines.resolve("diatracer"))
        .resolve(OsUtils.isWindows() ? "diaTracer-3.1.0.exe" : "diaTracer-3.1.0"));

    UiText field = new UiText();
    ToolBins bins = TabConfig.useToolsFolder(field, tools.toString());

    Assert.assertEquals(tools.toString(), field.getText());
    Assert.assertEquals("newest MSFragger wins", norm(msfragger), bins.msfragger);
    Assert.assertEquals(norm(ionquant), bins.ionquant);
    Assert.assertEquals(norm(diatracer), bins.diatracer);
  }

  private static String norm(Path p) {
    return p.toAbsolutePath().normalize().toString();
  }
}
