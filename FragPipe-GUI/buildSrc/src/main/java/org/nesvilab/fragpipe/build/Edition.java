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

/** The edition a package is built for. Its id is the key under "editions" in components.json. */
public enum Edition {
  ACADEMIC("academic"),
  COMMERCIAL("commercial");

  public final String id;

  Edition(String id) {
    this.id = id;
  }

  /** The value of {@code -Pedition}. */
  public static Edition of(String id) {
    for (Edition v : values()) {
      if (v.id.equals(id)) {
        return v;
      }
    }
    throw new IllegalArgumentException("-Pedition must be academic or commercial, not " + id);
  }
}
