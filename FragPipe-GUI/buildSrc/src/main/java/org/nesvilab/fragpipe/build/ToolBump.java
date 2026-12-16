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
import com.google.gson.JsonPrimitive;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.TreeSet;
import java.util.function.Function;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;

/**
 * Sets a FragPipe-tools release in components.json, for updateTool. Only the release's tool's entry changes: its
 * version, each asset's name and sha256, source.commit when the entry has one, and an exec path that carries the old
 * version. An asset with no sha256 pinned, such as the placeholder {@code <sha256>} of a commercial build
 * FragPipe-tools does not publish yet, that the release does not have either takes the new name and keeps its
 * placeholder. components.json is formatted by hand, so the values are replaced in its text and every other character
 * stays; the result is checked against the same change made to the parsed file.
 */
final class ToolBump {

  private static final String[] EDITIONS = {"", "-commercial"};
  private static final String[] PLATFORMS = {"", "-windows", "-linux"};

  /** A release that components.json cannot take as it is; the message says what is wrong. */
  static final class BumpException extends RuntimeException {

    BumpException(String message) {
      super(message);
    }
  }

  /** The release's build-info.json; sourceRepository and commit are null for a payload. */
  record BuildInfo(String tool, String version, String sourceRepository, String commit) {

    static BuildInfo parse(String json) {
      JsonObject o = JsonParser.parseString(json).getAsJsonObject();
      return new BuildInfo(string(o, "tool"), string(o, "version"), string(o, "source_repository"), string(o, "commit"));
    }

    private static String string(JsonObject o, String name) {
      JsonElement e = o.get(name);
      return e == null || e.isJsonNull() || e.getAsString().isEmpty() ? null : e.getAsString();
    }
  }

  /**
   * The outcome: {@code pinned} is the version components.json pinned, null when it does not list the tool;
   * {@code text} is the changed components.json, null when the release is not newer than the pinned version.
   */
  record Result(String text, String pinned, List<String> notes) {

    boolean listed() {
      return pinned != null;
    }

    boolean changed() {
      return text != null;
    }
  }

  private record Span(int start, int end, JsonObject entry) {
  }

  private ToolBump() {
  }

  /** SHA256SUMS: {@code <sha256>  <name>} per line, as sha256sum prints it; name to lowercase sha256. */
  static Map<String, String> sums(String text) {
    Map<String, String> sums = new LinkedHashMap<>();
    for (String line : text.split("\\R")) {
      if (!line.isBlank()) {
        int gap = line.indexOf("  ");
        if (gap < 0) {
          throw new BumpException("SHA256SUMS has a line that is not '<sha256>  <name>': " + line);
        }
        sums.put(line.substring(gap + 2).strip(), line.substring(0, gap).strip().toLowerCase(Locale.ROOT));
      }
    }
    return sums;
  }

  /** Sets the release that {@code info} and {@code sums} describe in the components.json {@code text}. */
  static Result bump(String text, BuildInfo info, Map<String, String> sums) {
    String tool = info.tool();
    String version = info.version();
    List<Span> spans = entries(text).stream().filter(s -> tool.equals(string(s.entry(), "name"))).toList();
    if (spans.isEmpty()) {
      return new Result(null, null, List.of());
    }
    Span span = spans.get(0);
    JsonObject entry = span.entry();
    String old = string(entry, "version");
    if (old == null) {
      throw new BumpException("components.json: " + tool + " has no version");
    }
    if (old.equals(version) || ToolUpdates.compare(version, old) <= 0) {
      return new Result(null, old, List.of());
    }

    JsonObject expected = JsonParser.parseString(text).getAsJsonObject();
    JsonObject target = null;
    for (JsonElement e : expected.getAsJsonArray("components")) {
      if (tool.equals(string(e.getAsJsonObject(), "name"))) {
        target = e.getAsJsonObject();
      }
    }
    target.addProperty("version", version);
    String part = text.substring(span.start(), span.end());
    part = replaceOnce(part, "(\"version\"\\s*:\\s*\")" + Pattern.quote(old) + "(\")",
        m -> m.group(1) + version + m.group(2), "\"version\": \"" + old + "\"");

    TreeSet<String> unused = new TreeSet<>(sums.keySet());
    List<String> unreleased = new ArrayList<>();
    for (Map.Entry<String, JsonObject> set : assetSets(entry).entrySet()) {
      JsonObject targetAssets = assetSets(target).get(set.getKey());
      for (Map.Entry<String, JsonElement> asset : set.getValue().entrySet()) {
        String oldName = string(asset.getValue().getAsJsonObject(), "name");
        String oldSha = string(asset.getValue().getAsJsonObject(), "sha256");
        String newName = renamed(oldName, tool, old, version);
        String released = sums.get(newName);
        if (released == null && new Components.Asset(oldName, oldSha).pinned()) {
          throw new BumpException("The release has no " + newName + " for " + set.getKey() + "." + asset.getKey() + " of "
              + tool + "; it has " + (sums.isEmpty() ? "nothing" : String.join(", ", new TreeSet<>(sums.keySet()))));
        }
        // An asset with no sha256 pinned that the release lacks is not released yet, such as a commercial build
        // FragPipe-tools does not publish yet: it takes the version's name and keeps what components.json has.
        String sha = released != null ? released : oldSha;
        if (released == null) {
          unreleased.add(newName);
        }
        unused.remove(newName);
        part = replaceOnce(part,
            "(\"name\"\\s*:\\s*\")" + Pattern.quote(oldName) + "(\"\\s*,\\s*\"sha256\"\\s*:\\s*\")[^\"]*(\")",
            m -> m.group(1) + newName + m.group(2) + sha + m.group(3),
            "asset \"" + oldName + "\" followed by its \"sha256\"");
        JsonObject t = targetAssets.getAsJsonObject(asset.getKey());
        t.addProperty("name", newName);
        t.addProperty("sha256", sha);
      }
    }

    List<String> notes = new ArrayList<>();
    if (!unreleased.isEmpty()) {
      notes.add("The release has no " + unreleased.stream().map(n -> "`" + n + "`").collect(Collectors.joining(", "))
          + ". `components.json` pinned no sha256 for them, as for a build FragPipe-tools does not publish yet, so they "
          + "take this version's names and keep their sha256 as it was. Verify components skips them, and a build "
          + "that needs them fails at fetchTools, until a release that has them is set.");
    }
    String commit = info.commit();
    if (entry.has("exec")) {
      for (int i = 0; i < entry.getAsJsonArray("exec").size(); i++) {
        String item = entry.getAsJsonArray("exec").get(i).getAsString();
        if (item.contains(old)) {
          // A program whose file name carries the version, such as philosopher-v5.1.3-RC16.
          String newItem = item.replace(old, version);
          part = replaceOnce(part, "\"" + Pattern.quote(item) + "\"", m -> "\"" + newItem + "\"",
              "exec path \"" + item + "\"");
          target.getAsJsonArray("exec").set(i, new JsonPrimitive(newItem));
          // updateTool then checks that the release has that file (ExecCheck), as it does every exec path.
          notes.add("The exec path `" + item + "` carried the old version, so it is now `" + newItem + "`.");
        }
      }
    }
    JsonObject source = entry.has("source") ? entry.getAsJsonObject("source") : new JsonObject();
    String oldCommit = string(source, "commit");
    if (oldCommit != null && commit != null) {
      part = replaceOnce(part, "(\"commit\"\\s*:\\s*\")" + Pattern.quote(oldCommit) + "(\")",
          m -> m.group(1) + commit + m.group(2), "\"commit\": \"" + oldCommit + "\"");
      target.getAsJsonObject("source").addProperty("commit", commit);
    } else if (commit != null) {
      notes.add("components.json gives no `source.commit` for " + tool + "; this release was built from `" + commit + "`.");
    } else if (oldCommit != null) {
      notes.add("This release names no source commit, so `source.commit` still says `" + oldCommit + "`.");
    }
    String builtFrom = info.sourceRepository();
    String sourceUrl = string(source, "url");
    if (builtFrom != null && sourceUrl != null && !sameRepository(builtFrom, sourceUrl)) {
      notes.add("This release was built from " + builtFrom + ", but components.json names " + sourceUrl + ".");
    }
    for (String extra : unused) {
      notes.add("The release also has `" + extra + "`, which components.json does not use. Add it by hand if FragPipe "
          + "should ship it.");
    }

    String newText = text.substring(0, span.start()) + part + text.substring(span.end());
    if (!JsonParser.parseString(newText).equals(expected)) {
      throw new BumpException("components.json: changing " + tool + "'s entry in the text changed more than its release");
    }
    return new Result(newText, old, List.copyOf(notes));
  }

  /**
   * The pull request's description. {@code from} is the version develop pins; the run and Verify components links
   * are left out when null.
   */
  static String body(BuildInfo info, String from, String releaseUrl, String runUrl, String verifyUrl, List<String> notes) {
    String tool = info.tool();
    String version = info.version();
    List<String> lines = new ArrayList<>();
    lines.add("Sets " + tool + " from " + from + " to " + version + " in `components.json`, as published in ["
        + tool + "-" + version + "](" + releaseUrl + ").");
    lines.add("");
    if (info.commit() != null && info.sourceRepository() != null) {
      lines.add("Built from " + info.sourceRepository().replaceAll("/+$", "") + "/commit/" + info.commit() + ".");
    } else {
      lines.add("A payload, uploaded by hand.");
    }
    lines.add("");
    lines.add("Before merging:");
    lines.add("");
    lines.add("- [ ] Change FragPipe's code if this version needs it: new options, a minimum version, or new file names "
        + "(then also the `exec` paths here).");
    String verify = verifyUrl == null ? "Verify components" : "[Verify components](" + verifyUrl + ")";
    lines.add("- [ ] " + verify + " passes on the last commit that changed `components.json` or a file of "
        + "`FragPipe-GUI/licenses/`, `lib/licenses/` or the list of `lib/`. GitHub starts no workflow for the pushes of Tool updates, so it "
        + "starts Verify components after each of its own; a push of yours that changes one of them starts it too.");
    if (!notes.isEmpty()) {
      lines.add("");
      lines.add("Notes:");
      lines.add("");
      for (String n : notes) {
        lines.add("- " + n);
      }
    }
    lines.add("");
    lines.add("Opened by " + (runUrl == null ? "Tool updates" : "[Tool updates](" + runUrl + ")")
        + ", which looks for new releases daily. A newer release of " + tool + " adds a commit to this pull request "
        + "while it is open, and replaces this description. Closing it without merging declines " + version
        + ": only a newer release opens another.");
    return String.join("\n", lines) + "\n";
  }

  /** Each element of the top-level "components" array, with its place in the text. */
  private static List<Span> entries(String text) {
    Matcher found = Pattern.compile("\"components\"\\s*:\\s*\\[").matcher(text);
    if (!found.find()) {
      throw new BumpException("components.json has no \"components\" array");
    }
    List<Span> spans = new ArrayList<>();
    int i = found.end();
    while (true) {
      while (i < text.length() && " \t\r\n,".indexOf(text.charAt(i)) >= 0) {
        i++;
      }
      if (i >= text.length()) {
        throw new BumpException("components.json ends inside the \"components\" array");
      }
      if (text.charAt(i) == ']') {
        break;
      }
      int end = endOfObject(text, i);
      spans.add(new Span(i, end, JsonParser.parseString(text.substring(i, end)).getAsJsonObject()));
      i = end;
    }
    if (spans.size() != JsonParser.parseString(text).getAsJsonObject().getAsJsonArray("components").size()) {
      throw new BumpException("the first \"components\" array in components.json is not the top-level one");
    }
    return spans;
  }

  /** The end of the object that starts at {@code start}: past its closing brace, skipping strings. */
  private static int endOfObject(String text, int start) {
    if (text.charAt(start) != '{') {
      throw new BumpException("components.json: an element of \"components\" is not an object");
    }
    int depth = 0;
    boolean inString = false;
    for (int i = start; i < text.length(); i++) {
      char c = text.charAt(i);
      if (inString) {
        if (c == '\\') {
          i++;
        } else if (c == '"') {
          inString = false;
        }
      } else if (c == '"') {
        inString = true;
      } else if (c == '{' || c == '[') {
        depth++;
      } else if ((c == '}' || c == ']') && --depth == 0) {
        return i + 1;
      }
    }
    throw new BumpException("components.json ends inside an entry of \"components\"");
  }

  /** The entry's assets and each edition's, by where they are: "assets", "editions.commercial.assets". */
  private static Map<String, JsonObject> assetSets(JsonObject entry) {
    Map<String, JsonObject> sets = new LinkedHashMap<>();
    if (entry.has("assets")) {
      sets.put("assets", entry.getAsJsonObject("assets"));
    }
    if (entry.has("editions")) {
      for (Map.Entry<String, JsonElement> e : entry.getAsJsonObject("editions").entrySet()) {
        JsonObject spec = e.getValue().getAsJsonObject();
        if (spec.has("assets")) {
          sets.put("editions." + e.getKey() + ".assets", spec.getAsJsonObject("assets"));
        }
      }
    }
    return sets;
  }

  /** The asset name for version {@code to}: {@code <tool>[-commercial]-<version>[-<platform>].zip}. */
  private static String renamed(String name, String tool, String from, String to) {
    for (String edition : EDITIONS) {
      for (String platform : PLATFORMS) {
        if (name.equals(tool + edition + "-" + from + platform + ".zip")) {
          return tool + edition + "-" + to + platform + ".zip";
        }
      }
    }
    throw new BumpException("components.json: " + tool + "'s asset " + name + " is not named <tool>[-commercial]-"
        + from + "[-<platform>].zip");
  }

  private static String replaceOnce(String text, String regex, Function<Matcher, String> replacement, String what) {
    Matcher m = Pattern.compile(regex).matcher(text);
    StringBuilder sb = new StringBuilder();
    int count = 0;
    while (m.find()) {
      count++;
      m.appendReplacement(sb, Matcher.quoteReplacement(replacement.apply(m)));
    }
    m.appendTail(sb);
    if (count != 1) {
      throw new BumpException("components.json: expected one " + what + " in the entry, found " + count);
    }
    return sb.toString();
  }

  private static boolean sameRepository(String a, String b) {
    Function<String, String> norm = url -> url.strip().replaceAll("(\\.git)?/*$", "").toLowerCase(Locale.ROOT);
    return norm.apply(a).equals(norm.apply(b));
  }

  private static String string(JsonObject o, String name) {
    JsonElement e = o.get(name);
    return e == null || e.isJsonNull() ? null : e.getAsString();
  }
}
