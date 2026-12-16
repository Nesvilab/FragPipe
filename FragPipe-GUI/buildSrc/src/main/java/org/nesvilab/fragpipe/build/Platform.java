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

/** The platform a package is built for. Its id is the asset key in components.json. */
public enum Platform {
  WINDOWS("windows"),
  LINUX("linux");

  public final String id;

  Platform(String id) {
    this.id = id;
  }

  /** The value of {@code -Pplatform}. */
  public static Platform of(String id) {
    for (Platform v : values()) {
      if (v.id.equals(id)) {
        return v;
      }
    }
    throw new IllegalArgumentException("-Pplatform must be windows or linux, not " + id);
  }
}
