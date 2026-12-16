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
import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.regex.Pattern;
import java.util.stream.Collectors;

/** components.json: the version and asset checksums of every tool a package ships. */
public final class Components {

  public static final int SCHEMA = 1;

  private static final Set<String> CATEGORIES = Set.of("engines", "supporting", "library", "third-party");

  /** Where a library is installed: beside FragPipe's jars, where the tools' class paths take it from. */
  private static final String LIBRARY_DEST = "lib";

  /** Where fetchTools puts a library in the repository: the GUI compiles against it there. */
  private static final String LIBRARY_FETCH_FOLDER = "tools/lib";

  /** Folders that hold other tools' folders; emptying one would delete them all. */
  private static final Set<Path> NOT_A_TOOL_FOLDER = Set.of(Path.of("tools", "engines"), Path.of("tools", "supporting"),
      Path.of("tools", "third-party"));

  /**
   * The sections of the listing, in the order of FRAGPIPE-COMPONENTS-AND-LICENSES.md: the principal analysis engines,
   * the closed-source and the open-source supporting components, the external applications, and the data and reference
   * resources, which that file lists with the external applications, as it has no section for data.
   */
  public static final List<String> SECTIONS =
      List.of("engines", "supporting-closed", "supporting-open", "external", "data");

  private final String store;
  private final List<Entry> entries;
  private final List<Listed> listing;

  private Components(String store, List<Entry> entries, List<Listed> listing) {
    this.store = store;
    this.entries = List.copyOf(entries);
    this.listing = List.copyOf(listing);
  }

  public static Components parse(String json) {
    JsonObject root = JsonParser.parseString(json).getAsJsonObject();
    int schema = root.get("schema").getAsInt();
    if (schema != SCHEMA) {
      throw new IllegalArgumentException("components.json has schema " + schema + "; this build reads schema " + SCHEMA);
    }
    List<Entry> entries = new ArrayList<>();
    for (JsonElement e : root.getAsJsonArray("components")) {
      entries.add(Entry.parse(e.getAsJsonObject()));
    }
    List<Listed> listing = new ArrayList<>();
    if (root.has("listing")) {
      Set<String> names = entries.stream().map(Entry::name).collect(Collectors.toSet());
      Set<String> listed = new HashSet<>();
      for (JsonElement e : root.getAsJsonArray("listing")) {
        Listed row = Listed.parse(e.getAsJsonObject());
        for (String name : row.components()) {
          if (!names.contains(name)) {
            throw new IllegalArgumentException("components.json: the listing row " + row.name() + " names " + name
                + ", which is no component");
          }
          if (!listed.add(name)) {
            throw new IllegalArgumentException("components.json: the listing names " + name + " in two rows");
          }
        }
        listing.add(row);
      }
    }
    return new Components(root.get("store").getAsString(), entries, listing);
  }

  /**
   * A row of the "listing" of components.json, which FRAGPIPE-COMPONENTS-AND-LICENSES.md prints in its order but for
   * the rows of the data: {@code section} is one of {@link #SECTIONS}, {@code name} what the row calls the components
   * it stands for, the first of which gives its version and source, and {@code url} the project's page when the row
   * names another than that source's URL, else null. The file links no closed-source row, so a closed-source row's
   * {@code url} is not printed.
   */
  public record Listed(String section, String name, List<String> components, String url) {

    public Listed {
      components = List.copyOf(components);
    }

    static Listed parse(JsonObject row) {
      String name = row.get("name").getAsString();
      String section = row.get("section").getAsString();
      if (!SECTIONS.contains(section)) {
        throw new IllegalArgumentException("components.json: the listing row " + name + " has section " + section
            + "; the sections are " + String.join(", ", SECTIONS));
      }
      List<String> components = Json.strings(row.get("components"));
      if (components.isEmpty()) {
        throw new IllegalArgumentException("components.json: the listing row " + name + " names no components");
      }
      return new Listed(section, name, components, row.has("url") ? row.get("url").getAsString() : null);
    }
  }

  /** The rows of components.json's "listing", in its order (see {@link Listed}). */
  public List<Listed> listing() {
    return listing;
  }

  /** The name of every component, for any platform and edition. */
  public List<String> names() {
    return entries.stream().map(Entry::name).toList();
  }

  /**
   * The name of every component that is a Java library (see {@link ResolvedComponent#isLibrary}), for any platform
   * and edition.
   */
  public List<String> libraryNames() {
    return entries.stream().filter(e -> LIBRARY_DEST.equals(e.dest())).map(Entry::name).distinct().toList();
  }

  /** The GitHub repository whose releases hold the assets, as https://github.com/owner/repo. */
  public String store() {
    return store;
  }

  /** The version each component pins, by name, in manifest order; a component without a version is left out. */
  public Map<String, String> versions() {
    Map<String, String> versions = new LinkedHashMap<>();
    for (Entry e : entries) {
      if (e.version() != null) {
        versions.put(e.name(), e.version());
      }
    }
    return versions;
  }

  /** The source of every component, by name, in manifest order. */
  public Map<String, Source> sources() {
    Map<String, Source> sources = new LinkedHashMap<>();
    for (Entry e : entries) {
      sources.put(e.name(), e.source());
    }
    return sources;
  }

  /**
   * The folder in the repository of every component, for any platform and edition, where fetchTools puts it.
   * Packages take these folders from the fetched assets only, never from git.
   */
  public List<String> toolFolders() {
    return entries.stream().map(e -> Path.of(e.fetchFolder).normalize().toString().replace('\\', '/')).toList();
  }

  /** The sha256 of every asset components.json pins, for every platform and edition. */
  Set<String> sha256s() {
    Set<String> sha256s = new HashSet<>();
    for (Entry e : entries) {
      for (AssetSet assets : e.assetSets()) {
        for (Asset asset : assets.byKey().values()) {
          if (asset.sha256() != null) {
            sha256s.add(asset.sha256());
          }
        }
      }
    }
    return sha256s;
  }

  /**
   * The components and assets of a package for one platform and one edition. A component without an
   * asset for the platform is left out.
   */
  public Resolved resolve(Platform platform, Edition edition) {
    List<ResolvedComponent> fetched = new ArrayList<>();
    List<Shipped> shippedEntries = new ArrayList<>();
    JsonArray shipped = new JsonArray();
    for (Entry e : entries) {
      AssetSet assets = e.assets(edition);
      JsonObject selectedJson = new JsonObject();
      List<Asset> selected = new ArrayList<>();
      for (String key : List.of("any", platform.id)) {
        if (assets.byKey().containsKey(key)) {
          selectedJson.add(key, assets.json().get(key).deepCopy());
          selected.add(assets.byKey().get(key));
        }
      }
      if (selected.isEmpty()) {
        continue;
      }
      shipped.add(e.resolvedJson(selectedJson, edition));
      shippedEntries.add(e.shipped(edition, platform));
      fetched.add(new ResolvedComponent(e.name, e.version, e.dest, e.fetchFolder, selected, e.exec));
    }
    JsonObject resolved = new JsonObject();
    resolved.addProperty("schema", SCHEMA);
    resolved.addProperty("store", store);
    resolved.addProperty("platform", platform.id);
    resolved.addProperty("edition", edition.id);
    resolved.add("components", shipped);
    return new Resolved(store, platform, edition, fetched, shippedEntries, listing, resolved);
  }

  /**
   * One component as components.json gives it, checked. {@code dest} is its folder in the installation,
   * tools/&lt;category&gt;/&lt;name&gt; unless the entry names another, and {@code fetchFolder} where fetchTools puts
   * it, relative to the repository; the two differ only for a library. {@code editions} is null when the entry has
   * none; an edition may name a license and notes of its own, such as the commercial build of an engine. An entry
   * with "assets" may also have "editions" that name no assets: each edition then ships the entry's assets, under
   * its own license, and an edition it does not name ships them under the entry's license;
   * {@code platformNotes} holds the notes that are only for the package of one platform, by its id; {@code json} is
   * the entry as written, for the package's copy.
   */
  private record Entry(String name, String category, String version, String license, Source source, String dest,
      String fetchFolder, List<String> exec, AssetSet assets, Map<String, EditionEntry> editions, List<String> notes,
      Map<String, List<String>> platformNotes, JsonObject json) {

    static Entry parse(JsonObject c) {
      String name = c.get("name").getAsString();
      String category = c.get("category").getAsString();
      if (!CATEGORIES.contains(category)) {
        throw new IllegalArgumentException("components.json: " + name + " has category " + category
            + "; it must be engines, supporting, library or third-party");
      }
      String version = c.has("version") ? c.get("version").getAsString() : null;
      String license = c.has("license") ? c.get("license").getAsString() : null;
      List<String> notes = c.has("notes") ? Json.strings(c.get("notes")) : List.of();
      Map<String, List<String>> platformNotes = new LinkedHashMap<>();
      if (c.has("platformNotes")) {
        for (Map.Entry<String, JsonElement> p : c.getAsJsonObject("platformNotes").entrySet()) {
          if (Arrays.stream(Platform.values()).noneMatch(platform -> platform.id.equals(p.getKey()))) {
            throw new IllegalArgumentException("components.json: " + name + " has platformNotes for " + p.getKey()
                + "; the platforms are windows and linux");
          }
          platformNotes.put(p.getKey(), Json.strings(p.getValue()));
        }
      }
      if (!c.has("assets") && !c.has("editions")) {
        throw new IllegalArgumentException("components.json: " + name + " has neither assets nor editions");
      }
      String dest;
      String fetchFolder;
      if ("library".equals(category)) {
        dest = c.has("dest") ? c.get("dest").getAsString() : LIBRARY_DEST;
        if (!dest.equals(LIBRARY_DEST)) {
          throw new IllegalArgumentException("components.json: " + name + " has dest " + dest + "; a library is installed in "
              + LIBRARY_DEST + "/ (and fetched into " + LIBRARY_FETCH_FOLDER + "), so its dest must be " + LIBRARY_DEST
              + " or left out");
        }
        fetchFolder = LIBRARY_FETCH_FOLDER;
      } else {
        dest = c.has("dest") ? c.get("dest").getAsString() : "tools/" + category + "/" + name;
        checkDest(name, dest);
        fetchFolder = dest;
      }
      List<String> exec = new ArrayList<>();
      if (c.has("exec")) {
        for (JsonElement x : c.getAsJsonArray("exec")) {
          exec.add(x.getAsString());
        }
      }
      checkExec(name, dest, exec);
      Map<String, EditionEntry> editions = null;
      if (c.has("editions")) {
        editions = new LinkedHashMap<>();
        for (Map.Entry<String, JsonElement> edition : c.getAsJsonObject("editions").entrySet()) {
          JsonObject e = edition.getValue().getAsJsonObject();
          if (c.has("assets") == e.has("assets")) {
            throw new IllegalArgumentException("components.json: " + name + "'s " + edition.getKey() + " edition "
                + (e.has("assets") ? "names assets, and so does the entry" : "names no assets, nor does the entry")
                + "; an edition has assets of its own only when the entry has none");
          }
          editions.put(edition.getKey(), new EditionEntry(
              e.has("assets") ? AssetSet.parse(e.getAsJsonObject("assets")) : null,
              e.has("license") ? e.get("license").getAsString() : null,
              e.has("notes") ? Json.strings(e.get("notes")) : List.of()));
        }
      }
      return new Entry(name, category, version, license,
          Source.parse(name, c.has("source") ? c.getAsJsonObject("source") : new JsonObject()), dest, fetchFolder,
          List.copyOf(exec), c.has("assets") ? AssetSet.parse(c.getAsJsonObject("assets")) : null, editions, notes,
          Map.copyOf(platformNotes), c);
    }

    private static void checkDest(String name, String dest) {
      Path p = Path.of(dest).normalize();
      if (p.isAbsolute() || p.getNameCount() < 2 || !p.getName(0).toString().equals("tools") || NOT_A_TOOL_FOLDER.contains(p)) {
        throw new IllegalArgumentException("components.json: " + name + " has dest " + dest
            + "; it must be a tool's own folder inside tools/, such as tools/engines/<name>");
      }
    }

    private static void checkExec(String name, String dest, List<String> exec) {
      Path folder = Path.of(dest).normalize();
      for (String x : exec) {
        Path file = folder.resolve(x).normalize();
        if (Path.of(x).isAbsolute() || !file.startsWith(folder) || file.equals(folder)) {
          throw new IllegalArgumentException("components.json: " + name + " has exec path " + x
              + "; it must name a file inside its folder " + dest);
        }
      }
    }

    /** Every asset set of the entry: its assets, and each edition's. */
    List<AssetSet> assetSets() {
      List<AssetSet> sets = new ArrayList<>();
      if (assets != null) {
        sets.add(assets);
      }
      if (editions != null) {
        editions.values().stream().filter(e -> e.assets() != null).forEach(e -> sets.add(e.assets()));
      }
      return sets;
    }

    /** The entry's {@code edition}, or null when the entry has no editions, or not that one. */
    private EditionEntry edition(Edition edition) {
      return editions == null ? null : editions.get(edition.id);
    }

    /** The assets of {@code edition}; an entry with "editions" and no assets of its own must have that edition. */
    AssetSet assets(Edition edition) {
      if (assets != null) {
        return assets;
      }
      EditionEntry e = edition(edition);
      if (e == null) {
        throw new IllegalArgumentException("components.json: " + name + " has no " + edition.id + " edition");
      }
      return e.assets();
    }

    /** The license of {@code edition}: the edition's own when it names one, else the entry's. */
    String license(Edition edition) {
      EditionEntry e = edition(edition);
      return e == null || e.license() == null ? license : e.license();
    }

    /** The notes of {@code edition} on {@code platform}: the entry's, then the edition's own, then the platform's. */
    List<String> notes(Edition edition, Platform platform) {
      List<String> all = new ArrayList<>(notes);
      EditionEntry e = edition(edition);
      all.addAll(e == null ? List.of() : e.notes());
      all.addAll(platformNotes.getOrDefault(platform.id, List.of()));
      return all;
    }

    Shipped shipped(Edition edition, Platform platform) {
      return new Shipped(name, category, version, license(edition), source, notes(edition, platform));
    }

    /**
     * The entry in its original field order, with its install folder, only the selected assets and the
     * license of {@code edition}.
     */
    JsonObject resolvedJson(JsonObject selectedAssets, Edition edition) {
      JsonObject out = new JsonObject();
      for (Map.Entry<String, JsonElement> field : json.entrySet()) {
        switch (field.getKey()) {
          case "dest":
          case "notes":
          case "platformNotes":
            break;
          case "license":
            out.addProperty("license", license(edition));
            break;
          case "assets":
          case "editions":
            out.add("assets", selectedAssets);
            break;
          default:
            out.add(field.getKey(), field.getValue().deepCopy());
        }
        if ("category".equals(field.getKey())) {
          out.addProperty("dest", dest);
        }
      }
      if (!out.has("license") && license(edition) != null) {
        out.addProperty("license", license(edition));
      }
      return out;
    }
  }

  /**
   * An edition of an entry: its assets, null when it ships the entry's, and its license and notes, null and empty when
   * it names none of its own.
   */
  private record EditionEntry(AssetSet assets, String license, List<String> notes) {
  }

  /**
   * Where a component is built from: {@code url}, its repository; {@code commit}, the commit its pinned release was
   * built from; {@code branch}, the branch its releases come from, when that is not the repository's default branch
   * (FragDIA's KaiDev); and {@code paths}, globs relative to the repository (* within one folder, ** across folders)
   * that a commit must touch to change the component, when the repository holds more than it (fragnovo-models is
   * data/&#42;/** of FragNovo_Rust). url, commit and branch are null, and paths empty, when components.json gives
   * none; branch and paths need a commit. checkToolCommits lists the commits on the branch after the pinned one.
   * {@code isPublic} is false when the repository is one that only its owners can open ("public": false), which
   * FRAGPIPE-COMPONENTS-AND-LICENSES.md does not link to.
   */
  public record Source(String url, String commit, String branch, List<String> paths, boolean isPublic) {

    public Source {
      paths = List.copyOf(paths);
    }

    /** A source in a public repository. */
    public Source(String url, String commit, String branch, List<String> paths) {
      this(url, commit, branch, paths, true);
    }

    static Source parse(String name, JsonObject source) {
      String url = string(name, source, "url");
      String commit = string(name, source, "commit");
      String branch = string(name, source, "branch");
      List<String> paths = new ArrayList<>();
      if (source.has("paths")) {
        for (JsonElement p : source.getAsJsonArray("paths")) {
          String path = p.getAsString();
          if (path.isBlank() || path.startsWith("/")) {
            throw new IllegalArgumentException("components.json: " + name + " has source path \"" + path
                + "\"; it must be a glob relative to the repository, such as data/*/**");
          }
          paths.add(path);
        }
        if (paths.isEmpty()) {
          throw new IllegalArgumentException("components.json: " + name + " has an empty source.paths; leave it out"
              + " to count every path");
        }
      }
      if (commit == null && (branch != null || !paths.isEmpty())) {
        throw new IllegalArgumentException("components.json: " + name + " has source.branch or source.paths but no"
            + " source.commit; they say where to look for commits after that one");
      }
      return new Source(url, commit, branch, paths, !source.has("public") || source.get("public").getAsBoolean());
    }

    private static String string(String name, JsonObject source, String field) {
      if (!source.has(field)) {
        return null;
      }
      String value = source.get(field).getAsString();
      if (value.isBlank()) {
        throw new IllegalArgumentException("components.json: " + name + " has an empty source." + field
            + "; leave it out instead");
      }
      return value;
    }
  }

  /** The assets of an entry or of one edition, by key (any, windows, linux), and as written. */
  private record AssetSet(Map<String, Asset> byKey, JsonObject json) {

    static AssetSet parse(JsonObject json) {
      Map<String, Asset> byKey = new LinkedHashMap<>();
      for (Map.Entry<String, JsonElement> e : json.entrySet()) {
        JsonObject a = e.getValue().getAsJsonObject();
        byKey.put(e.getKey(), new Asset(a.get("name").getAsString(), a.has("sha256") ? a.get("sha256").getAsString() : null));
      }
      return new AssetSet(byKey, json);
    }
  }

  /** A release asset; {@code sha256} is null when components.json has none yet. */
  public record Asset(String name, String sha256) {

    private static final Pattern SHA256 = Pattern.compile("[0-9a-f]{64}");

    public Asset {
      sha256 = sha256 == null ? null : sha256.trim().toLowerCase(Locale.ROOT);
    }

    /** Whether components.json pins a sha256, and not a placeholder such as {@code <sha256>}. */
    public boolean pinned() {
      return sha256 != null && SHA256.matcher(sha256).matches();
    }
  }

  /**
   * A component to fetch. Its assets are unpacked into {@code fetchFolder}, relative to the repository
   * (or to a package's own fetch folder), and the installation holds them in {@code dest}: the same
   * folder, except for a library, which fetchTools puts in tools/lib and packages install in lib/.
   * {@code exec} lists the files under {@code dest} that the Linux package marks executable.
   */
  public record ResolvedComponent(String name, String version, String dest, String fetchFolder, List<Asset> assets,
      List<String> exec) {

    /** Whether it is a Java library, which packages install in lib/, beside FragPipe's jars, without its zip. */
    public boolean isLibrary() {
      return LIBRARY_DEST.equals(dest);
    }

    /** The tag of the component's release in the store. */
    public String tag() {
      return name + "-" + version;
    }

    /** One of its assets as messages name it: {@code ptmprophet-rs-0.1.0-linux.zip (ptmprophet-rs 0.1.0)}. */
    public String describe(Asset asset) {
      return asset.name() + " (" + name + " " + version + ")";
    }
  }

  /**
   * A component a package holds, as FRAGPIPE-COMPONENTS-AND-LICENSES.md names it. {@code license} is null when
   * components.json has none; {@code notes} are its notes, which the FRAGPIPE-NOTES.txt of an open-source supporting component
   * or an external application prints (the entry's "notes", then its edition's, then its "platformNotes" for the
   * package's platform).
   */
  public record Shipped(String name, String category, String version, String license, Source source,
      List<String> notes) {

    public Shipped {
      notes = List.copyOf(notes);
    }
  }

  /** A package's components: what to fetch, and the components.json the package carries. */
  public static final class Resolved {

    private final String store;
    private final Platform platform;
    private final Edition edition;
    private final List<ResolvedComponent> components;
    private final List<Shipped> shipped;
    private final List<Listed> listing;
    private final JsonObject json;

    private Resolved(String store, Platform platform, Edition edition, List<ResolvedComponent> components,
        List<Shipped> shipped, List<Listed> listing, JsonObject json) {
      this.store = store;
      this.platform = platform;
      this.edition = edition;
      this.components = List.copyOf(components);
      this.shipped = List.copyOf(shipped);
      this.listing = List.copyOf(listing);
      this.json = json;
    }

    /**
     * The rows of the listing, for every component of components.json (see {@link Listed}).
     */
    public List<Listed> listing() {
      return listing;
    }

    /** The GitHub repository whose releases hold the assets, as https://github.com/owner/repo. */
    public String store() {
      return store;
    }

    public Platform platform() {
      return platform;
    }

    public Edition edition() {
      return edition;
    }

    /** The components with assets to fetch, in manifest order. */
    public List<ResolvedComponent> components() {
      return components;
    }

    /** Every component the package holds, in manifest order. */
    public List<Shipped> shipped() {
      return shipped;
    }

    public String toJson() {
      return new GsonBuilder().setPrettyPrinting().disableHtmlEscaping().create().toJson(json) + "\n";
    }
  }
}
