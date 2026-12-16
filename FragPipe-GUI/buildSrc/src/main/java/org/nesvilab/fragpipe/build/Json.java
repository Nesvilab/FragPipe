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

import com.google.gson.JsonElement;
import java.util.ArrayList;
import java.util.List;

/** What components.json and bundled.json share in how they are read. */
final class Json {

  private Json() {
  }

  /** A string, or an array of strings, as a list. */
  static List<String> strings(JsonElement e) {
    if (e.isJsonArray()) {
      List<String> strings = new ArrayList<>();
      e.getAsJsonArray().forEach(s -> strings.add(s.getAsString()));
      return List.copyOf(strings);
    }
    return List.of(e.getAsString());
  }
}
