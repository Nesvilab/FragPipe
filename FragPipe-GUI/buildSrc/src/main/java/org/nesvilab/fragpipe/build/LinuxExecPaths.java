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

import java.util.Collection;
import java.util.List;
import java.util.TreeSet;

/**
 * The files that must run on Linux, as paths relative to the installation: the {@code exec} paths of the
 * fetched tools (third-party ones included) and the launcher the build writes. The Linux package gives them mode
 * 755 (with every other ELF file or #! script, see {@link LinuxModes}), and fetchTools sets their bit in a Linux
 * checkout. Each names one file: components.json gives exact paths.
 */
public final class LinuxExecPaths {

  /** The programs the build writes: the launcher startScripts writes, which each package has in bin/. */
  public static final List<String> LAUNCHERS = List.of("bin/fragpipe");

  private final List<String> paths;

  private LinuxExecPaths(List<String> paths) {
    this.paths = paths;
  }

  /** The exec paths of the package: {@link #LAUNCHERS} and the fetched tools' exec paths. */
  public static LinuxExecPaths of(Components components, Edition edition) {
    return of(components, edition, LAUNCHERS);
  }

  /** The exec paths with {@code launchers}, relative to the installation, in place of {@link #LAUNCHERS}. */
  static LinuxExecPaths of(Components components, Edition edition, List<String> launchers) {
    TreeSet<String> paths = new TreeSet<>(launchers);
    for (Components.ResolvedComponent c : components.resolve(Platform.LINUX, edition).components()) {
      for (String exec : c.exec()) {
        paths.add(c.dest() + "/" + exec);
      }
    }
    return new LinuxExecPaths(List.copyOf(paths));
  }

  /** The exec paths, sorted. */
  public List<String> paths() {
    return paths;
  }

  /** Whether the file at {@code installPath} (relative to the installation, '/'-separated) is executable. */
  public boolean matches(String installPath) {
    return paths.contains(installPath);
  }

  /** The exec paths that are none of {@code installPaths}. */
  public List<String> unmatched(Collection<String> installPaths) {
    return paths.stream().filter(p -> !installPaths.contains(p)).toList();
  }
}
