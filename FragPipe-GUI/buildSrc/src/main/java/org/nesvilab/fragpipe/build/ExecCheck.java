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

import java.io.IOException;
import java.io.InputStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.zip.ZipEntry;
import java.util.zip.ZipFile;
import org.nesvilab.fragpipe.build.Components.Asset;
import org.nesvilab.fragpipe.build.Components.ResolvedComponent;

/**
 * Checks, for updateTool, that a release holds the programs components.json lists under its tool's {@code exec}, as
 * the Linux package needs them: makeReleaseZipLinux fails on an exec path that no file of the package is, or that is
 * neither an ELF file nor a #! script ({@link LinuxModes}). For each edition, the tool's Linux assets ("any" and
 * "linux") are downloaded once each and their entries taken as fetchTools unpacks them into the tool's folder, a later
 * entry of the same name in place of an earlier one. A tool without exec paths downloads nothing, nor does an edition
 * not released yet, whose assets components.json pins no sha256 for.
 */
final class ExecCheck {

  private ExecCheck() {
  }

  /**
   * What is wrong with the exec paths of {@code tool} in {@code components}, which pins release {@code tag} of
   * {@code repo} (owner/name): one line per exec path and zip set, empty when every exec path is a program in the
   * release's Linux zips. Each downloaded zip must have the sha256 {@code components} pins for it.
   */
  static List<String> problems(GitHubReleases github, String repo, String tag, String tool, Components components,
      Path temp) throws IOException {
    Set<String> problems = new LinkedHashSet<>(); // editions that share their zips find the same problems
    Map<String, Path> zips = new HashMap<>();
    Files.createDirectories(temp);
    try {
      for (Edition edition : Edition.values()) {
        ResolvedComponent c = components.resolve(Platform.LINUX, edition).components().stream()
            .filter(r -> r.name().equals(tool)).findFirst().orElse(null);
        // An edition with an asset that has no sha256 pinned is not released yet (ToolBump): nothing to check.
        if (c == null || c.exec().isEmpty() || !c.assets().stream().allMatch(Asset::pinned)) {
          continue;
        }
        Set<String> wanted = new LinkedHashSet<>();
        for (String exec : c.exec()) {
          wanted.add(normalize(exec));
        }
        Map<String, Boolean> programs = new HashMap<>(); // each exec path's file: whether it is an ELF file or #! script
        List<String> names = new ArrayList<>();
        for (Asset asset : c.assets()) {
          names.add(asset.name());
          Path zip = zips.get(asset.name());
          if (zip == null) {
            zip = download(github, repo, tag, asset, temp);
            zips.put(asset.name(), zip);
          }
          programs.putAll(programs(zip, wanted));
        }
        String in = String.join(" or ", names);
        for (String exec : c.exec()) {
          Boolean program = programs.get(normalize(exec));
          if (program == null) {
            problems.add(exec + ": no file in " + in);
          } else if (!program) {
            problems.add(exec + ": neither an ELF file nor a #! script in " + in);
          }
        }
      }
    } finally {
      for (Path zip : zips.values()) {
        Files.deleteIfExists(zip);
      }
    }
    return List.copyOf(problems);
  }

  /** Downloads {@code asset} into {@code temp} and checks its sha256 against the pinned one. */
  private static Path download(GitHubReleases github, String repo, String tag, Asset asset, Path temp)
      throws IOException {
    Path zip = Files.createTempFile(temp, asset.name(), ".zip");
    try {
      github.download(repo, tag, asset.name(), zip);
      String actual = ToolFetcher.sha256(zip);
      if (!actual.equals(asset.sha256())) {
        throw new ToolBump.BumpException("Release " + tag + "'s " + asset.name() + " has sha256 " + actual
            + ", but its SHA256SUMS says " + asset.sha256());
      }
      return zip;
    } catch (IOException | RuntimeException e) {
      Files.deleteIfExists(zip);
      throw e;
    }
  }

  /**
   * The files of {@code zip} whose normalized paths are {@code wanted}: whether each is an ELF file or a #! script. Of
   * two entries with one path, the later one counts, as it is the one unpacked.
   */
  private static Map<String, Boolean> programs(Path zip, Set<String> wanted) throws IOException {
    Map<String, Boolean> programs = new HashMap<>();
    try (ZipFile zf = new ZipFile(zip.toFile())) {
      for (ZipEntry entry : Collections.list(zf.entries())) {
        String name = normalize(entry.getName());
        if (entry.isDirectory() || name == null || !wanted.contains(name)) {
          continue;
        }
        try (InputStream in = zf.getInputStream(entry)) {
          programs.put(name, LinuxModes.isElfOrScript(in.readNBytes(4)));
        }
      }
    }
    return programs;
  }

  /** {@code path} relative to the tool's folder, '/'-separated and normalized; null when it leads out of it. */
  private static String normalize(String path) {
    Path folder = Path.of("tool");
    Path target = FileTrees.entryTarget(folder, path);
    return target == null || target.equals(folder) ? null : folder.relativize(target).toString().replace('\\', '/');
  }
}
