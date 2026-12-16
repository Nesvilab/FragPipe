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

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Set;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;

/**
 * Before CI saves .tools-cache/, it deletes every file that components.json no longer names, so the
 * cache holds the pinned assets of every platform and edition and nothing else.
 */
public class ToolsCacheTest {

  private static final String MSFRAGGER_WINDOWS = "1".repeat(64);
  private static final String MSFRAGGER_LINUX = "2".repeat(64);
  private static final String MSBOOSTER = "3".repeat(64);
  private static final String OLD_MSBOOSTER = "4".repeat(64);

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private Path cache;

  @Before
  public void setUp() throws IOException {
    cache = tmp.newFolder(".tools-cache").toPath();
  }

  private static Components manifest(String... components) {
    return Components.parse("{\"schema\": 1, \"store\": \"https://github.com/Nesvilab/FragPipe-tools\","
        + " \"components\": [" + String.join(",", components) + "]}");
  }

  private static String asset(String name, String sha256) {
    return "{\"name\": \"" + name + "\", \"sha256\": \"" + sha256 + "\"}";
  }

  private void cached(String... names) throws IOException {
    for (String name : names) {
      Files.writeString(cache.resolve(name), name);
    }
  }

  private Set<String> left() throws IOException {
    try (Stream<Path> files = Files.list(cache)) {
      return files.map(p -> p.getFileName().toString()).collect(Collectors.toSet());
    }
  }

  @Test
  public void keepsTheAssetsOfEveryPlatformAndDeletesTheRest() throws IOException {
    Components components = manifest(
        "{\"name\": \"msfragger\", \"category\": \"engines\", \"version\": \"4.5\", \"license\": \"x\", \"assets\": {"
            + "\"windows\": " + asset("msfragger-4.5-windows.zip", MSFRAGGER_WINDOWS) + ","
            + "\"linux\": " + asset("msfragger-4.5-linux.zip", MSFRAGGER_LINUX) + "}}",
        "{\"name\": \"msbooster\", \"category\": \"supporting\", \"version\": \"1.7.1\", \"license\": \"x\", \"assets\": {"
            + "\"any\": " + asset("msbooster-1.7.1.zip", MSBOOSTER) + "}}");
    cached(MSFRAGGER_WINDOWS, MSFRAGGER_LINUX, MSBOOSTER, OLD_MSBOOSTER);

    List<String> deleted = ToolsCache.prune(cache, components);

    assertEquals(List.of(OLD_MSBOOSTER), deleted);
    assertEquals(Set.of(MSFRAGGER_WINDOWS, MSFRAGGER_LINUX, MSBOOSTER), left());
  }

  @Test
  public void keepsTheAssetsOfBothEditions() throws IOException {
    String commercialWindows = "5".repeat(64);
    String commercialLinux = "6".repeat(64);
    Components components = manifest(
        "{\"name\": \"msfragger\", \"category\": \"engines\", \"version\": \"4.5\", \"license\": \"x\", \"editions\": {"
            + "\"academic\": {\"assets\": {"
            + "\"windows\": " + asset("msfragger-4.5-windows.zip", MSFRAGGER_WINDOWS) + ","
            + "\"linux\": " + asset("msfragger-4.5-linux.zip", MSFRAGGER_LINUX) + "}},"
            + "\"commercial\": {\"assets\": {"
            + "\"windows\": " + asset("msfragger-commercial-4.5-windows.zip", commercialWindows) + ","
            + "\"linux\": " + asset("msfragger-commercial-4.5-linux.zip", commercialLinux) + "}}}}");
    cached(MSFRAGGER_WINDOWS, MSFRAGGER_LINUX, commercialWindows, commercialLinux, OLD_MSBOOSTER);

    List<String> deleted = ToolsCache.prune(cache, components);

    assertEquals(List.of(OLD_MSBOOSTER), deleted);
    assertEquals(Set.of(MSFRAGGER_WINDOWS, MSFRAGGER_LINUX, commercialWindows, commercialLinux), left());
  }

  /** fetchTools names a cached asset by its sha256 in lower case, whatever case components.json uses. */
  @Test
  public void keepsTheAssetOfASha256InUpperCase() throws IOException {
    String sha256 = "abcdef0123456789".repeat(4);
    Components components = manifest(
        "{\"name\": \"msbooster\", \"category\": \"supporting\", \"version\": \"1.7.1\", \"license\": \"x\", \"assets\": {"
            + "\"any\": " + asset("msbooster-1.7.1.zip", sha256.toUpperCase()) + "}}");
    cached(sha256);

    List<String> deleted = ToolsCache.prune(cache, components);

    assertEquals(List.of(), deleted);
    assertEquals(Set.of(sha256), left());
  }

  /** A checkout where fetchTools never ran has no .tools-cache/. */
  @Test
  public void missingCacheHasNothingToDelete() throws IOException {
    Path missing = tmp.getRoot().toPath().resolve("never-fetched");

    List<String> deleted = ToolsCache.prune(missing, manifest());

    assertEquals(List.of(), deleted);
    assertEquals(false, Files.exists(missing));
  }
}
