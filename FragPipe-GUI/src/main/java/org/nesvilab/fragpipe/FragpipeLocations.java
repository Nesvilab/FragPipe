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

import static org.nesvilab.fragpipe.Version.PROGRAM_TITLE;

import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.InvalidPathException;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.Comparator;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.jooq.lambda.Seq;
import org.nesvilab.fragpipe.api.PropsFile;
import org.nesvilab.fragpipe.messages.MissingAssetsException;
import org.nesvilab.fragpipe.messages.NoteFragpipeCache;
import org.nesvilab.utils.*;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class FragpipeLocations {
  private static volatile FragpipeLocations INSTANCE = null;
  private static final Logger log = LoggerFactory.getLogger(FragpipeLocations.class);
  /** The first folder of a path in tools/, relative to the installation. */
  private static final String TOOLS = "tools";
  public static final String FN_CACHE_UI = "fragpipe-ui.cache";
  public static final String FN_CACHE_RUNTIME = "fragpipe-runtime.cache";
  public static final String FN_RUN_QUEUE = "fragpipe-run-queue.job";
  /** FragPipe's own data that moved from tools/ to resources/: the old name in tools/, the new path in resources/. */
  private static final Map<String, String> MOVED_TO_RESOURCES = Map.of(
      "glycan_databases", "glycan-databases",
      "unimod.obo", "unimod/unimod.obo",
      "UniModData.tsv", "unimod/UniModData.tsv",
      "unimod_20191002_RNAadducts.txt", "unimod/unimod_20191002_RNAadducts.txt",
      "mass_offsets_example.tsv", "mass_offsets_example.tsv");
  /** The start of a path from a root: {@code /}, {@code \\server}, {@code C:\} or {@code C:/}. */
  private static final Pattern ABSOLUTE_PATH = Pattern.compile("(?:[A-Za-z]:)?[\\\\/]");

  private final Path jarPath;
  private final Path cache;
  private final Path tools;
  private final Path resources;
  private final Path lib;
  private final Path workflows;
  private final Path databases;
  private final Path longTermStorage;
  private final Path jobs;
  private final List<Path> classpath;

  private FragpipeLocations(Path jarPath, Path cache, Path tools, Path resources, Path lib,
      Path workflows, Path databases, Path jobs, Path longTermStorage, List<Path> classpath) {
    this.jarPath = jarPath;
    this.cache = cache;
    this.tools = tools.toAbsolutePath().normalize();
    this.resources = resources.toAbsolutePath().normalize();
    this.lib = lib.toAbsolutePath().normalize();
    this.workflows = workflows;
    this.databases = databases.toAbsolutePath().normalize();
    this.longTermStorage = longTermStorage;
    this.jobs = jobs;
    this.classpath = classpath;
  }

  /**
   * The locations of an installation whose FragPipe jar is at jarPath. In an IDE or a Gradle test run
   * (inIde), jarPath is the classes folder {@code FragPipe-GUI/build/classes/java/main}, and the bundled files
   * are taken from the repository next to {@code FragPipe-GUI}. Nothing is created on disk.
   *
   * @param classpath the entries of {@code java.class.path}, where jars missing from lib/ are looked for
   */
  static FragpipeLocations forJar(Path jarPath, boolean inIde, List<Path> classpath) {
    jarPath = jarPath.toAbsolutePath();
    final Path dir = Files.isDirectory(jarPath) ? jarPath : jarPath.getParent();

    Path bundled = dir.resolve("..");
    if (inIde) {
      final String debugParentDirName = "FragPipe-GUI";
      Path debugDir = dir;
      while (!debugDir.getFileName().toString().equals(debugParentDirName) && debugDir.getParent() != null) {
        debugDir = debugDir.getParent();
      }
      if (!debugDir.getFileName().toString().equals(debugParentDirName)) {
        throw new IllegalStateException("Could not set up tools location for debug session");
      }
      bundled = debugDir.resolve("..");
    }

    return new FragpipeLocations(jarPath, dir.resolve("../cache"), bundled.resolve("tools"),
        bundled.resolve("resources"), dir,
        dir.resolve("../workflows"), dir.resolve("../databases"), dir.resolve("../jobs"), CacheUtils.getTempDir(),
        classpath);
  }

  public static class Holder {
    public static String fragpipeJar;
    public static FragpipeLocations locations;
    private static void printDebug(AtomicInteger a) {
      System.err.printf("============================ %03d\n", a.incrementAndGet());
    }
    static {
      //AtomicInteger a = new AtomicInteger(0);
      fragpipeJar = JarUtils.getCurrentJarPath();
      log.debug("Caching class determined fargpipe jar file is at: {}", Holder.fragpipeJar);
      if (StringUtils.isBlank(fragpipeJar)) {
        log.error("Could not figure fragpipe jar location at runtime");
        throw new IllegalStateException("Could not figure fragpipe jar location at runtime");
      }
      Path jarPath = Paths.get(fragpipeJar).toAbsolutePath();
      log.debug("Jar path: {}", jarPath);
      FragpipeLocations l = forJar(jarPath, JarUtils.isInIDE(), classpath());

      // create locations if they don't yet exist
      List<Path> paths = Arrays.asList(l.lib, l.cache, l.tools, l.workflows, l.databases, l.jobs, l.longTermStorage);
      log.debug("Fragpipe locations:\n\t{}",
          paths.stream().map(Path::toString).collect(Collectors.joining("\n\t")));
      for (Path path : paths) {
        try {
          if (Files.exists(path)) {
            continue;
          }
          PathUtils.createDirs(path);
        } catch (Exception e) {
          log.error("Error initializing fragpipe locations", e);
          //throw new IllegalStateException("Error initializing fragpipe locations", e);
        }
      }

      locations = l;
    }

    /** The entries of {@code java.class.path} that are valid paths. */
    private static List<Path> classpath() {
      List<Path> entries = new ArrayList<>();
      for (String entry : PathUtils.getClasspaths()) {
        try {
          if (!entry.isEmpty()) {
            entries.add(Paths.get(entry).toAbsolutePath());
          }
        } catch (InvalidPathException e) {
          log.debug("Not a path on the class path: {}", entry);
        }
      }
      return entries;
    }
  }

  public Path getDirCache() {
    return cache;
  }

  /**
   * {@code <install>/tools}: the bundled tools, each in its folder in engines/, supporting/ or third-party/ (the
   * tools built by others that FragPipe bundles as they are).
   */
  public Path getDirTools() {
    return tools;
  }

  /** {@code <install>/resources}: data files that belong to FragPipe, such as the glycan databases. */
  public Path getDirResources() {
    return resources;
  }

  /**
   * {@code <install>/resources/glycan-databases}: the glycan databases, and the glycan residue, modification and
   * oxonium ion definitions that every glyco tool reads and the Glyco tab edits.
   */
  public Path getDirGlycanDatabases() {
    return resources.resolve("glycan-databases");
  }

  /**
   * A path saved before FragPipe's own data moved from tools/ to resources/, such as
   * {@code C:\FragPipe\FragPipe-24.1\tools\glycan_databases\Human_O-glycans-12.glyc}, mapped to the same file in
   * this installation's resources/. Either separator is read. An old path that still exists (an older installation
   * kept on disk), and any value that is not an absolute path into an old tools/ folder, are returned as they are.
   *
   * @param value a saved setting, not null
   */
  public String mapOldResourcePath(String value) {
    if (!ABSOLUTE_PATH.matcher(value).lookingAt()) {
      return value;
    }
    String[] parts = value.split("[\\\\/]+");
    for (int i = parts.length - 2; i >= 0; i--) {
      String moved = parts[i].equals("tools") ? MOVED_TO_RESOURCES.get(parts[i + 1]) : null;
      if (moved != null) {
        if (exists(value)) {
          return value;
        }
        Path path = resources.resolve(moved);
        for (int j = i + 2; j < parts.length; j++) {
          path = path.resolve(parts[j]);
        }
        return path.toString();
      }
    }
    return value;
  }

  private static boolean exists(String path) {
    try {
      return Files.exists(Paths.get(path));
    } catch (InvalidPathException e) {
      return false;
    }
  }

  /** The folder of the FragPipe jar, {@code <install>/lib}, which also holds the jars tools share. */
  public Path getDirLib() {
    return lib;
  }

  public Path getDirJobs() {
      return jobs;
  }
  
  public Path getDirDatabases() {
    return databases;
  }

  public Path getDirFragpipeRoot() {
    return getJarPath().toAbsolutePath().getParent().getParent();
  }

  /** The folder {@code dir} in FragPipe's folder, made if missing; null when it cannot be made. */
  public Path getOrMakeDirInRoot(String dir) {
    Path path = getDirFragpipeRoot().resolve(dir);
    try {
      return PathUtils.createDirs(path);
    } catch (IOException e) {
      log.warn("Couldn't create sub directory {} inside " + PROGRAM_TITLE + " folder.", dir);
      return null;
    }
  }

  public Path getDirWorkflows() {
    return workflows;
  }

  public List<Path> getCachePaths() {
    List<Path> paths = new ArrayList<>();
    paths.add(getPathRuntimeCache(true));
    paths.add(getPathUiCache(true));
    paths.add(getWorkflowsCache(true));
    paths.add(getPathRunQueue());
    return paths;
  }

  /**
   * The runs of the Run tab's queue that had not finished when FragPipe last closed, kept beside the UI
   * cache for its next start, and cleared with it.
   */
  public Path getPathRunQueue() {
    return CacheUtils.getTempFile(FN_RUN_QUEUE);
  }

  public void delete(List<Path> paths) throws IOException {
    for (Path path : paths) {
      if (Files.isDirectory(path)) {
        try (Stream<Path> walk = Files.walk(path)) {
          for (Path p : walk.sorted(Comparator.reverseOrder()).collect(Collectors.toList())) {
            Files.deleteIfExists(p);
          }
        }
      } else {
        Files.deleteIfExists(path);
      }
    }
  }

  public static FragpipeLocations get() {
    return Holder.locations;
  }

  private String createCacheComment(String cacheType) {
    return Version.version(true) + cacheType + " cache";
  }

  public NoteFragpipeCache loadCache() {
    return loadCache(getPathUiCache(true), getPathRuntimeCache(true));
  }

  /**
   * Loads the UI state and runtime caches from these files. The runtime cache holds the file choosers' last
   * paths, so an old path to data now in resources/ is mapped there ({@link #mapOldResourcePath}); the UI state is
   * mapped when it is loaded into the UI.
   */
  NoteFragpipeCache loadCache(Path uiCache, Path runtimeCache) {
    PropsFile pfRuntime, pfUi;

    Path p = uiCache;
    if (Files.exists(p)) {
      pfUi = tryLoadSilently(p, createCacheComment("ui state"));
    } else {
      pfUi = new PropsFile(uiCache, createCacheComment("ui state"));
    }

    p = runtimeCache;
    if (Files.exists(p)) {
      pfRuntime = tryLoadSilently(p, createCacheComment("runtime"));
      pfRuntime.replaceAll((k, v) -> v instanceof String ? mapOldResourcePath((String) v) : v);
    } else {
      pfRuntime = new PropsFile(runtimeCache, createCacheComment("runtime"));
    }

    Objects.requireNonNull(pfRuntime, "Runtime props file");
    Objects.requireNonNull(pfUi, "Ui state props file");
    return new NoteFragpipeCache(pfRuntime, pfUi);
  }

  public PropsFile tryLoadSilently(Path path, String comments) {
    log.debug("Trying to load file: {}", path.toString());
    PropsFile pf = new PropsFile(path, comments);
    try {
      pf.load();
    } catch (IOException e) {
      log.error("Error while trying to load", e);
    }
    return pf;
  }

  public Path getFragpipeBin() {
    Path binDir = getDirFragpipeRoot().resolve("bin");
    Path p;
    if (OsUtils.isWindows()) {
      p = binDir.resolve("fragpipe.bat");
    } else {
      p = binDir.resolve("fragpipe");
    }
    Path exists = PathUtils.existing(p.toString());
    if (exists != null) {
      return exists;
    }
    return p;
  }

  public Path getJarPath() {
    return this.jarPath;
  }

  public Path getPathRuntimeCache(boolean isSystemCache) {
    return isSystemCache ? CacheUtils.getTempFile(FN_CACHE_RUNTIME) : get().cache.resolve(FN_CACHE_RUNTIME);
  }

  public Path getPathLongTermStorage() {
    return longTermStorage;
  }

  public Path getPathUiCache(boolean isSystemCache) {
    return isSystemCache ? CacheUtils.getTempFile(FN_CACHE_UI) : get().cache.resolve(FN_CACHE_UI);
  }

  public Path getWorkflowsCache(boolean isSystemCache) {
    return isSystemCache ? CacheUtils.getTempFile(FN_CACHE_UI).resolveSibling("workflows") : get().cache.resolve(FN_CACHE_UI).resolveSibling("workflows");
  }

  private static Path tryLocateAsset(Path path) {
    return PathUtils.existing(path);
  }

  /**
   * A bundled tool whose file name carries its version, as found by {@link #locateVersioned}.
   */
  public static class VersionedTool {
    public final Path path;
    public final String version;
    /** Lower versions of the same tool in the same folder, highest first. They are not used. */
    public final List<Path> unused;

    VersionedTool(Path path, String version, List<Path> unused) {
      this.path = path;
      this.version = version;
      this.unused = unused;
    }
  }

  /**
   * Finds a bundled tool by a pattern relative to tools/ with one '*' where the version goes, such as
   * {@code supporting/msbooster/MSBooster-*.jar} or {@code engines/fragnovo/FragNovo-client-*.jar}, so that
   * upgrading the tool takes only swapping its file. Only the pattern's own folder is searched, and names are
   * matched ignoring case.
   * What the '*' stands for is the version, and it has to start with a digit. If the folder holds
   * several versions, the highest is used.
   *
   * @return null if no file in the folder matches
   */
  public static VersionedTool locateVersioned(Path dirTools, String pattern) {
    final int slash = pattern.lastIndexOf('/');
    final Path dir = slash < 0 ? dirTools : dirTools.resolve(pattern.substring(0, slash));
    final String fn = pattern.substring(slash + 1);
    final int star = fn.indexOf('*');
    if (star < 0 || fn.indexOf('*', star + 1) >= 0) {
      throw new IllegalArgumentException("A version pattern needs exactly one '*' in its file name: " + pattern);
    }
    final String prefix = fn.substring(0, star);
    final String suffix = fn.substring(star + 1);
    if (!Files.isDirectory(dir)) {
      return null;
    }

    try (Stream<Path> files = Files.list(dir)) {
      return highestVersion(files.collect(Collectors.toList()), prefix, suffix);
    } catch (IOException e) {
      log.warn("Could not list " + dir, e);
      return null;
    }
  }

  /** The candidate files whose names fit prefix + version + suffix, highest version first; null if none do. */
  private static VersionedTool highestVersion(List<Path> candidates, String prefix, String suffix) {
    Map<Path, String> versions = new HashMap<>();
    for (Path f : candidates) {
      String version = f.getFileName() == null ? null : versionIn(f.getFileName().toString(), prefix, suffix);
      if (version != null && Files.isRegularFile(f)) {
        versions.put(f.normalize(), version);
      }
    }
    if (versions.isEmpty()) {
      return null;
    }

    final VersionComparator vc = new VersionComparator();
    List<Path> found = new ArrayList<>(versions.keySet());
    found.sort((a, b) -> {
      int c = vc.compare(versions.get(b), versions.get(a));
      return c != 0 ? c : a.getFileName().toString().compareTo(b.getFileName().toString());
    });
    return new VersionedTool(found.get(0), versions.get(found.get(0)), found.subList(1, found.size()));
  }

  /** What stands between prefix and suffix in a file name, or null if the name doesn't fit them or that text
   * doesn't start with a digit. */
  private static String versionIn(String fn, String prefix, String suffix) {
    if (fn.length() <= prefix.length() + suffix.length()
        || !fn.regionMatches(true, 0, prefix, 0, prefix.length())
        || !fn.regionMatches(true, fn.length() - suffix.length(), suffix, 0, suffix.length())) {
      return null;
    }
    String version = fn.substring(prefix.length(), fn.length() - suffix.length());
    return Character.isDigit(version.charAt(0)) ? version : null;
  }

  /**
   * Finds a jar that tools share, such as {@code batmass-io-*.jar}, in lib/ by a file-name pattern with the
   * rules of {@link #locateVersioned}. When lib/ has none, as in the IDE and in Gradle tests where lib/ is the
   * classes folder, the class path entries whose file names fit the pattern are used instead.
   *
   * @param classpath the entries of {@code java.class.path}
   * @return null if there is no such jar
   */
  public static VersionedTool locateLib(Path dirLib, List<Path> classpath, String pattern) {
    VersionedTool inLib = locateVersioned(dirLib, pattern);
    if (inLib != null) {
      return inLib;
    }
    final int star = pattern.indexOf('*');
    return highestVersion(classpath, pattern.substring(0, star), pattern.substring(star + 1));
  }

  /**
   * The version of the running FragPipe's bundled tool that a version pattern relative to the installation names
   * ({@link #versioned}), or "N/A" if there is no such file.
   */
  public static String versionOf(String pattern) {
    VersionedTool tool = get().versioned(pattern);
    return tool == null ? "N/A" : tool.version;
  }

  /**
   * One warning line for each pattern, relative to the installation and naming a file in tools/, that
   * {@code dirTools} holds more than one version of, naming the one used. Empty if there are none.
   */
  public static String severalVersionsWarning(Path dirTools, List<String> patterns) {
    List<String> lines = new ArrayList<>();
    for (String pattern : patterns) {
      VersionedTool tool = locateVersioned(dirTools, inTools(pattern));
      if (tool != null && !tool.unused.isEmpty()) {
        lines.add(String.format("WARNING: %s has more than one %s. Using %s, ignoring %s.",
            tool.path.getParent(), pattern.substring(pattern.lastIndexOf('/') + 1), tool.path.getFileName(),
            Seq.seq(tool.unused).map(p -> p.getFileName().toString()).toString(", ")));
      }
    }
    return String.join("\n", lines);
  }

  /**
   * {@code asset}, a path in the installation's tools/ such as {@code tools/engines/fragnovo/models}, relative
   * to tools/, for code that takes the tools folder as a parameter.
   */
  public static String inTools(String asset) {
    if (!asset.startsWith(TOOLS + "/")) {
      throw new IllegalArgumentException("Not a path in tools/: " + asset);
    }
    return asset.substring(TOOLS.length() + 1);
  }

  /**
   * Where {@code asset}, a path relative to the installation such as {@code tools/supporting/fragspeclib/data},
   * is, whether or not its file exists. Its first folder names the root, as in {@link #tryLocate}.
   */
  public Path path(String asset) {
    return root(asset).resolve(asset.substring(asset.indexOf('/') + 1)).normalize();
  }

  /**
   * The bundled tool that a version pattern relative to the installation names, such as
   * {@code tools/supporting/msbooster/MSBooster-*.jar}: found by {@link #locateVersioned} in its root, or for
   * lib/ by {@link #locateLib}. Null if there is no such file.
   */
  public VersionedTool versioned(String pattern) {
    final String rel = pattern.substring(pattern.indexOf('/') + 1);
    return pattern.startsWith("lib/") ? locateLib(lib, classpath, rel) : locateVersioned(root(pattern), rel);
  }

  /** The root folder that the first folder of {@code asset}, a path relative to the installation, names. */
  private Path root(String asset) {
    final int slash = asset.indexOf('/');
    switch (slash < 0 ? "" : asset.substring(0, slash)) {
      case "lib":
        return lib;
      case TOOLS:
        return tools;
      case "resources":
        return resources;
      default:
        throw new IllegalArgumentException("Not a path in the installation: " + asset);
    }
  }

  /**
   * Locates assets relative to the tools folder. An asset with a '*' is a version pattern for
   * {@link #locateVersioned}, matched in the pattern's own folder. Any other asset is found by its exact path
   * only.
   */
  static List<Path> tryLocateTools(Path dirTools, Stream<String> assets)
      throws MissingAssetsException {
    List<Path> found = new ArrayList<>();

    for (String asset : assets.collect(Collectors.toList())) {
      Path located;
      String lookedAt;
      if (asset.contains("*")) {
        VersionedTool tool = locateVersioned(dirTools, asset);
        located = tool == null ? null : tool.path;
        lookedAt = dirTools + File.separator + asset.replace('/', File.separatorChar);
      } else {
        Path path = dirTools.resolve(asset);
        located = tryLocateAsset(path);
        lookedAt = path.toString();
      }
      if (located == null) {
        throw new MissingAssetsException(Collections.singletonList(lookedAt));
      }
      found.add(located.normalize());
    }
    return found;
  }

  /**
   * Locates bundled files by their path relative to the installation root, such as
   * {@code lib/batmass-io-*.jar}, {@code tools/supporting/msbooster/MSBooster-*.jar},
   * {@code tools/third-party/percolator/windows/percolator.exe} or {@code resources/unimod/unimod.obo}. The first folder
   * names the root: lib/ ({@link #locateLib}, patterns only), tools/ (as {@link #tryLocateTools}) or resources/ (a
   * version pattern, or the exact path of a file or folder).
   *
   * @return the located paths, in the order of the assets
   */
  public List<Path> tryLocate(Stream<String> assets) throws MissingAssetsException {
    List<Path> found = new ArrayList<>();
    List<String> missing = new ArrayList<>();
    for (String asset : assets.collect(Collectors.toList())) {
      final int slash = asset.indexOf('/');
      final String root = slash < 0 ? "" : asset.substring(0, slash);
      final String rel = asset.substring(slash + 1);
      final Path dir;
      Path located;
      switch (root) {
        case "lib":
          dir = lib;
          VersionedTool jar = locateLib(lib, classpath, rel);
          located = jar == null ? null : jar.path;
          break;
        case "tools":
          try {
            found.addAll(tryLocateTools(tools, Stream.of(rel)));
          } catch (MissingAssetsException e) {
            missing.addAll(e.getNotExisting());
          }
          continue;
        case "resources":
          dir = resources;
          located = locateIn(resources, rel);
          break;
        default:
          throw new IllegalArgumentException("Not a path in the installation: " + asset);
      }
      if (located == null) {
        missing.add(dir + File.separator + rel.replace('/', File.separatorChar));
      } else {
        found.add(located);
      }
    }
    if (!missing.isEmpty()) {
      throw new MissingAssetsException(missing);
    }
    return found;
  }

  /** A version pattern or an exact path in the root, or null if there is no such file. */
  private static Path locateIn(Path root, String rel) {
    if (rel.contains("*")) {
      VersionedTool tool = locateVersioned(root, rel);
      return tool == null ? null : tool.path;
    }
    Path path = PathUtils.existing(root.resolve(rel));
    return path == null ? null : path.normalize();
  }

  /**
   * {@link #tryLocate} for the running FragPipe. If any asset is missing, shows the "Missing assets" error
   * dialog with the full path of each (only logs them when headless) and returns null.
   *
   * @param assets paths relative to the installation root, such as
   *     {@code tools/third-party/percolator/windows/percolator.exe}
   */
  public static List<Path> checkMissing(Stream<String> assets) {
    try {
      return get().tryLocate(assets);
    } catch (MissingAssetsException e) {
      showMissing(e);
    }
    return null;
  }

  /**
   * {@code file}, a path the user names rather than one in the installation, if it exists. Otherwise shows the
   * "Missing assets" error dialog with it, as {@link #checkMissing(Stream)} does, and returns null.
   */
  public static Path checkMissing(Path file) {
    Path existing = PathUtils.existing(file);
    if (existing == null) {
      showMissing(new MissingAssetsException(Collections.singletonList(file.toString())));
      return null;
    }
    return existing.normalize();
  }

  private static void showMissing(MissingAssetsException e) {
    String fileList = String.join("\n", e.getNotExisting());
    log.error("Missing assets: {}", fileList);
    SwingUtils.showErrorDialog(null, "Missing assets:\n"+ fileList, "Missing assets");
  }

  /**
   * The components.json of this installation, beside tools/: the one its package was built with, or in the
   * IDE and in Gradle tests the repository's. It names each component that comes from a FragPipe-tools
   * release, with its version.
   */
  public Path getPathComponents() {
    return tools.resolve("..").resolve("components.json").normalize();
  }

  /**
   * The version {@link #getPathComponents()} names for the component {@code name}, such as ptmprophet-rs or
   * percolator, whose files carry none; "N/A" if it names no such component or cannot be read.
   */
  public String componentVersion(String name) {
    return componentVersion(getPathComponents(), name);
  }

  /** The version the components.json at {@code componentsJson} names for {@code name}, else "N/A". */
  static String componentVersion(Path componentsJson, String name) {
    try {
      final JsonObject component = component(componentsJson, name);
      if (component != null && component.has("version")) {
        return component.get("version").getAsString();
      }
    } catch (IOException | RuntimeException e) {
      log.debug("Could not read the version of {} from {}", name, componentsJson, e);
    }
    return "N/A";
  }

  /** The entry of the components.json at {@code componentsJson} for the component {@code name}, else null. */
  private static JsonObject component(Path componentsJson, String name) throws IOException {
    final JsonObject json = JsonParser.parseString(Files.readString(componentsJson)).getAsJsonObject();
    for (JsonElement c : json.getAsJsonArray("components")) {
      final JsonObject component = c.getAsJsonObject();
      if (component.has("name") && name.equals(component.get("name").getAsString())) {
        return component;
      }
    }
    return null;
  }

  public static Path locateLicense() {
    Path license = null;
    try {
      Path[] dirs = {FragpipeLocations.get().tools.resolve("../"), FragpipeLocations.get().tools.resolve("../../")};
      for (Path dir : dirs) {
        license = Files.list(dir)
          .filter(Files::isRegularFile)
          .filter(p -> p.getFileName().toString().toLowerCase().startsWith("license") && p.getFileName().toString().toLowerCase().endsWith(".dat"))
          .findFirst()
          .orElse(null);
        if (license != null) {
          break;
        }
      }
    } catch (IOException e) {
      throw new RuntimeException("Error locating license", e);
    }
    return license;
  }
}
