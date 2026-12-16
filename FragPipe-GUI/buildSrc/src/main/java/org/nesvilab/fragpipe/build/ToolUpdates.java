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

import com.google.gson.GsonBuilder;
import com.google.gson.JsonArray;
import com.google.gson.JsonObject;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Comparator;
import java.util.List;
import java.util.Map;
import org.apache.maven.artifact.versioning.ComparableVersion;
import org.nesvilab.fragpipe.build.GitHubReleases.Release;

/**
 * The tools in components.json that have a newer release in the store (FragPipe-tools) than the version they pin.
 * A tool's releases are tagged {@code <name>-<version>}. A tag whose part after {@code <name>-} does not start with a
 * digit belongs to another tool: fragnovo-client-2.0.0 is fragnovo-client's, not fragnovo's.
 */
final class ToolUpdates {

  /** A newer release of a tool. */
  record Newer(String version, String tag, boolean prerelease) {
  }

  /** A tool whose pinned version has newer releases, newest first. */
  record Update(String name, String pinned, List<Newer> newer) {
  }

  private ToolUpdates() {
  }

  /** The tools of {@code pinned} (name to version) with a newer release in {@code releases}, in the order of pinned. */
  static List<Update> find(Map<String, String> pinned, Collection<Release> releases) {
    List<Update> updates = new ArrayList<>();
    for (Map.Entry<String, String> tool : pinned.entrySet()) {
      String prefix = tool.getKey() + "-";
      List<Newer> newer = new ArrayList<>();
      for (Release r : releases) {
        if (!r.tag().startsWith(prefix) || r.tag().length() == prefix.length()
            || !Character.isDigit(r.tag().charAt(prefix.length()))) {
          continue;
        }
        String version = r.tag().substring(prefix.length());
        if (compare(version, tool.getValue()) > 0) {
          newer.add(new Newer(version, r.tag(), r.prerelease()));
        }
      }
      if (!newer.isEmpty()) {
        newer.sort(Comparator.comparing(Newer::version, ToolUpdates::compare).reversed());
        updates.add(new Update(tool.getKey(), tool.getValue(), List.copyOf(newer)));
      }
    }
    return updates;
  }

  /**
   * Orders two versions as the GUI does (Maven's ordering, as in DefaultArtifactVersion), with "_" read as "-":
   * 1.8.2_beta_8 is 1.8.2-beta-8, before 1.8.2, and 4.5-rc19 comes before 4.5-rc20 and 4.5.
   */
  static int compare(String a, String b) {
    return new ComparableVersion(a.replace('_', '-')).compareTo(new ComparableVersion(b.replace('_', '-')));
  }

  /** The console report: one line per tool with a newer release. */
  static String text(List<Update> updates, int tools, String repo) {
    if (updates.isEmpty()) {
      return "All " + tools + " tools in components.json are at their newest release in " + repo + ".";
    }
    int width = updates.stream().mapToInt(u -> u.name().length()).max().orElse(0);
    StringBuilder sb = new StringBuilder();
    sb.append(updates.size()).append(" of ").append(tools).append(" tools in components.json have a newer release in ")
        .append(repo).append(":");
    for (Update u : updates) {
      sb.append("\n  ").append(String.format("%-" + width + "s", u.name())).append("  ").append(u.pinned()).append(" -> ");
      List<String> versions = new ArrayList<>();
      for (Newer n : u.newer()) {
        versions.add(n.version() + (n.prerelease() ? " (pre)" : ""));
      }
      sb.append(String.join(", ", versions));
    }
    return sb.toString();
  }

  /**
   * The newest release of each tool as a JSON array, for tool-updates.yml: name, pinned, and the release's version,
   * tag and prerelease.
   */
  static String json(List<Update> updates) {
    JsonArray array = new JsonArray();
    for (Update u : updates) {
      Newer newest = u.newer().get(0);
      JsonObject o = new JsonObject();
      o.addProperty("name", u.name());
      o.addProperty("pinned", u.pinned());
      o.addProperty("version", newest.version());
      o.addProperty("tag", newest.tag());
      o.addProperty("prerelease", newest.prerelease());
      array.add(o);
    }
    return new GsonBuilder().setPrettyPrinting().create().toJson(array) + "\n";
  }

  /** The Markdown report, for the release workflow's summary; {@code store} is https://github.com/owner/repo. */
  static String markdown(List<Update> updates, int tools, String store, String repo) {
    StringBuilder sb = new StringBuilder("### Tool updates\n\n");
    String releases = "[" + repo + "](" + store + "/releases)";
    if (updates.isEmpty()) {
      return sb.append("All ").append(tools).append(" tools in components.json are at their newest release in ")
          .append(releases).append(".\n").toString();
    }
    sb.append(updates.size()).append(" of ").append(tools).append(" tools in components.json have a newer release in ")
        .append(releases).append(". \"pre\" marks a prerelease.\n\n");
    sb.append("| Tool | In components.json | Newer releases |\n|---|---|---|\n");
    for (Update u : updates) {
      List<String> versions = new ArrayList<>();
      for (Newer n : u.newer()) {
        versions.add("[" + n.version() + "](" + store + "/releases/tag/" + n.tag() + ")" + (n.prerelease() ? " pre" : ""));
      }
      sb.append("| ").append(u.name()).append(" | ").append(u.pinned()).append(" | ").append(String.join(", ", versions))
          .append(" |\n");
    }
    return sb.toString();
  }
}
