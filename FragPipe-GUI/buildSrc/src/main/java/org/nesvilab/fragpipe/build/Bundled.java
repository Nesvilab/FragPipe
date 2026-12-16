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
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import java.util.ArrayList;
import java.util.List;
import java.util.Set;

/**
 * bundled.json: what a package holds that is neither FragPipe's own nor a component of components.json nor a Java
 * library of lib/, such as the JRE, the launcher, and the third-party data in databases/ and resources/, with its
 * license. FRAGPIPE-GUI-THIRD-PARTY.md lists the items of the runtime in its Runtime table, with their
 * version, license and source. No list names the data, but the package's license-texts/ holds the texts of their
 * licenses, which the files that come with the data refer to. No list prints the items' notes.
 */
public final class Bundled {

  public static final int SCHEMA = 1;

  /** The groups the license lists sort the items into: the runtime, and the data. */
  public static final List<String> GROUPS = List.of("runtime", "data");

  private static final Set<String> PLATFORMS = Set.of("windows", "linux");

  private Bundled() {
  }

  /**
   * An item: {@code path} is where the package holds it; {@code version}, {@code source} and {@code licenses} (the name
   * of the folder that holds its license texts, in a licenses folder beside it: see {@link #licensesFolder}) are null
   * when none is given; {@code platforms} the platforms whose package holds it; {@code notes} what bundled.json says
   * of where the item comes from, for whoever keeps it (no list prints them).
   */
  public record Item(String name, String group, List<String> platforms, String path, String version, String license,
      String source, String licenses, List<String> notes) {

    public Item {
      platforms = List.copyOf(platforms);
      notes = List.copyOf(notes);
    }

    public boolean shippedOn(Platform platform) {
      return platforms.contains(platform.id);
    }

    /**
     * Where the item's license texts are, in the package and in the repository alike: the folder {@code licenses} of
     * the licenses folder beside {@code path}, such as bin/licenses/launch4j for bin/fragpipe.exe; null when the item
     * names none.
     */
    public String licensesFolder() {
      return licenses == null ? null
          : path.substring(0, path.lastIndexOf('/') + 1) + Licenses.LICENSES_FOLDER + "/" + licenses;
    }
  }

  /** The items of bundled.json, checked, in its order. */
  public static List<Item> parse(String json) {
    JsonObject root = JsonParser.parseString(json).getAsJsonObject();
    int schema = root.get("schema").getAsInt();
    if (schema != SCHEMA) {
      throw new IllegalArgumentException("bundled.json has schema " + schema + "; this build reads schema " + SCHEMA);
    }
    List<Item> items = new ArrayList<>();
    for (JsonElement e : root.getAsJsonArray("items")) {
      JsonObject o = e.getAsJsonObject();
      String name = o.get("name").getAsString();
      String group = o.get("group").getAsString();
      if (!GROUPS.contains(group)) {
        throw new IllegalArgumentException("bundled.json: " + name + " has group " + group + "; it must be one of "
            + GROUPS);
      }
      List<String> platforms = o.has("platforms") ? Json.strings(o.get("platforms")) : List.copyOf(PLATFORMS);
      for (String platform : platforms) {
        if (!PLATFORMS.contains(platform)) {
          throw new IllegalArgumentException("bundled.json: " + name + " has platform " + platform);
        }
      }
      if (!o.has("license")) {
        throw new IllegalArgumentException("bundled.json: " + name
            + " has no license; give NOASSERTION when none is known");
      }
      items.add(new Item(name, group, platforms, o.get("path").getAsString(), string(o, "version"),
          o.get("license").getAsString(), string(o, "source"), string(o, "licenses"),
          o.has("notes") ? Json.strings(o.get("notes")) : List.of()));
    }
    return items;
  }

  /** The items of {@code items} that the package of {@code platform} holds. */
  public static List<Item> on(List<Item> items, Platform platform) {
    return items.stream().filter(item -> item.shippedOn(platform)).toList();
  }

  private static String string(JsonObject o, String key) {
    return o.has(key) ? o.get(key).getAsString() : null;
  }
}
