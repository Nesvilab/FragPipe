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
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertThrows;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import org.junit.Test;

/** bundled.json: what a package holds besides FragPipe, its components and its Java libraries. */
public class BundledTest {

  private static final String JSON = "{\"schema\": 1, \"items\": ["
      + "{\"name\": \"JRE\", \"group\": \"runtime\", \"platforms\": [\"windows\"], \"path\": \"jre/\","
      + " \"version\": \"17\","
      + " \"license\": \"GPL-2.0-only WITH Classpath-exception-2.0\", \"source\": \"https://example.org/jdk\","
      + " \"notes\": [\"jre/legal holds its notices.\"]},"
      + "{\"name\": \"Unimod\", \"group\": \"data\", \"path\": \"resources/unimod/\", \"license\": \"LicenseRef-DSL\","
      + " \"licenses\": \"unimod\", \"notes\": \"Tables made from Unimod.\"}]}";

  @Test
  public void itemsAreParsedAndFilteredByPlatform() {
    List<Bundled.Item> items = Bundled.parse(JSON);

    assertEquals(new Bundled.Item("JRE", "runtime", List.of("windows"), "jre/", "17",
        "GPL-2.0-only WITH Classpath-exception-2.0", "https://example.org/jdk", null,
        List.of("jre/legal holds its notices.")), items.get(0));
    assertEquals(List.of("Tables made from Unimod."), items.get(1).notes());
    assertEquals("unimod", items.get(1).licenses());
    assertEquals(List.of("JRE", "Unimod"),
        Bundled.on(items, Platform.WINDOWS).stream().map(Bundled.Item::name).toList());
    assertEquals(List.of("Unimod"), Bundled.on(items, Platform.LINUX).stream().map(Bundled.Item::name).toList());
  }

  @Test
  public void anItemWithoutALicenseOrWithAnUnknownGroupFails() {
    IllegalArgumentException e = assertThrows(IllegalArgumentException.class, () -> Bundled.parse(
        "{\"schema\": 1, \"items\": [{\"name\": \"x\", \"group\": \"data\", \"path\": \"x\"}]}"));
    assertEquals("bundled.json: x has no license; give NOASSERTION when none is known", e.getMessage());
    e = assertThrows(IllegalArgumentException.class, () -> Bundled.parse(
        "{\"schema\": 1, \"items\": [{\"name\": \"x\", \"group\": \"fonts\", \"path\": \"x\","
            + " \"license\": \"MIT\"}]}"));
    assertTrue(e.getMessage(), e.getMessage().startsWith("bundled.json: x has group fonts"));
  }

  /**
   * An item's license texts are in the folder its {@code licenses} names, in a licenses folder beside the item, in the
   * package and in the repository alike: launch4j's, for bin/fragpipe.exe, in bin/licenses/launch4j, and those of an
   * item deeper in the package in the licenses folder of its own folder. An item that names no such folder has none.
   */
  @Test
  public void itemsLicensesFolderIsInALicensesFolderBesideIt() {
    Bundled.Item launch4j = new Bundled.Item("Windows launcher (launch4j)", "runtime", List.of("windows"),
        "bin/fragpipe.exe", "3.50", "MIT", null, "launch4j", List.of());
    Bundled.Item deeper = new Bundled.Item("Unimod", "data", List.of("windows", "linux"), "resources/unimod/unimod.xml",
        null, "LicenseRef-DSL", null, "unimod", List.of());

    assertEquals("bin/licenses/launch4j", launch4j.licensesFolder());
    assertEquals("resources/unimod/licenses/unimod", deeper.licensesFolder());
    assertNull(Bundled.parse(JSON).get(0).licensesFolder());
  }

  /** The repository's bundled.json reads, and each item's licenses folder is one the repository keeps. */
  @Test
  public void repositoryBundledJsonReads() throws IOException {
    Path repository = GitWorkTree.repository();
    List<Bundled.Item> items = Bundled.parse(Files.readString(repository.resolve("bundled.json")));

    assertTrue(items.size() > 0);
    for (Bundled.Item item : items) {
      if (item.licenses() != null) {
        assertTrue(item.licensesFolder(), Files.isDirectory(repository.resolve(item.licensesFolder())));
      }
    }
  }
}
