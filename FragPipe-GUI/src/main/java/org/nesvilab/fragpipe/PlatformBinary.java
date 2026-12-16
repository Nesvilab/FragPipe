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

import org.nesvilab.utils.OsUtils;

/**
 * A tool's binaries for the two platforms FragPipe ships tools for, by their paths in the installation. Every
 * tool picks one the same way: the Windows binary on Windows, the Linux one on any other system. A tool that
 * runs on Windows and Linux only says so itself.
 */
public record PlatformBinary(String windows, String linux) {

  /** The binary for this computer. */
  public String forThisPlatform() {
    return OsUtils.isWindows() ? windows : linux;
  }
}
