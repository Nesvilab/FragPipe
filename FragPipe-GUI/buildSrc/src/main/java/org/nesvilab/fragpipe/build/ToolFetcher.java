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

import java.io.IOException;
import java.io.InputStream;
import java.net.URI;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.nio.file.attribute.BasicFileAttributes;
import java.nio.file.attribute.PosixFilePermission;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Comparator;
import java.util.Enumeration;
import java.util.HashMap;
import java.util.HashSet;
import java.util.HexFormat;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.function.Supplier;
import java.util.stream.Stream;
import java.util.zip.CRC32;
import java.util.zip.ZipEntry;
import java.util.zip.ZipFile;
import org.nesvilab.fragpipe.build.Components.Asset;
import org.nesvilab.fragpipe.build.Components.ResolvedComponent;

/** Fetches the assets of resolved components into a repository checkout. */
public final class ToolFetcher {

  private final GitHubReleases store;
  private final Path cacheDir;
  private final boolean skipUnreleased;
  private final List<String> unreleased = new ArrayList<>();

  /**
   * @param api the GitHub REST API, https://api.github.com
   * @param token the bearer token; asked for only when an asset must be downloaded
   * @param cacheDir where downloaded assets are kept, named by their sha256
   */
  public ToolFetcher(URI api, Supplier<String> token, Path cacheDir) {
    this(api, token, cacheDir, false);
  }

  /**
   * A fetcher that, given {@code skipUnreleased}, skips an asset not released yet instead of failing on it: one for
   * which components.json pins no sha256, such as the placeholder {@code <sha256>} of a commercial build FragPipe-tools
   * does not publish yet, and that its release does not have. {@link #unreleased()} names them. A pinned asset missing
   * from its release still fails the fetch, as does an unpinned one that the release has, whose sha256 is then printed.
   */
  public ToolFetcher(URI api, Supplier<String> token, Path cacheDir, boolean skipUnreleased) {
    this.store = new GitHubReleases(api, token);
    this.cacheDir = cacheDir;
    this.skipUnreleased = skipUnreleased;
  }

  /** The assets the last fetch skipped as not released yet, each as {@link ResolvedComponent#describe} names it. */
  public List<String> unreleased() {
    return List.copyOf(unreleased);
  }

  /**
   * Fetches every component's assets and unpacks them into the component's folder under {@code root}.
   * Every asset is downloaded and checked before anything is unpacked.
   *
   * <p>Only the folders of the fetched components are replaced; anything else in tools/ stays. A
   * folder is emptied once and then receives every component that lands in it, and a folder nested in
   * another one is filled after it. A folder that already holds exactly what its assets unpack to is left as it
   * is, so a repeated fetch, such as the one before each gradlew test, writes nothing. A folder that must be
   * replaced while a program holds a file in it open fails the fetch before anything in it is deleted.
   *
   * <p>On a POSIX file system (Linux, macOS) each unpacked file that is an ELF file, a #! script or one of the
   * component's {@code exec} paths gets the execute bit, as in the Linux package ({@link LinuxModes}). The zips keep
   * no modes, and the tools run from the checkout too: FragPipe started from the IDE uses its tools/.
   */
  public void fetch(Components.Resolved resolved, Path root) throws IOException {
    fetch(resolved, root, resolved.components(), false);
  }

  /**
   * Fetches every component as {@link #fetch(Components.Resolved, Path)} does into a folder that holds nothing else,
   * such as a package's build/fetched/&lt;platform&gt;: once every asset is checked, it also deletes everything under
   * {@code root} that is neither in a component's folder nor on the way to one, such as the folder of a component no
   * longer pinned. {@code root} then holds what it would hold had it been deleted first, but a folder that already
   * holds exactly its assets is not unpacked again.
   */
  public void fetchExactly(Components.Resolved resolved, Path root) throws IOException {
    fetch(resolved, root, resolved.components(), true);
  }

  /**
   * Fetches only the named components, plus every other component whose folder is the same as or inside
   * one of theirs, since that folder is emptied.
   */
  public void fetch(Components.Resolved resolved, Path root, Set<String> names) throws IOException {
    List<Path> folders = resolved.components().stream().filter(c -> names.contains(c.name()))
        .map(c -> root.resolve(c.fetchFolder()).normalize()).toList();
    fetch(resolved, root, resolved.components().stream()
        .filter(c -> folders.stream().anyMatch(root.resolve(c.fetchFolder()).normalize()::startsWith)).toList(), false);
  }

  private void fetch(Components.Resolved resolved, Path root, List<ResolvedComponent> components, boolean exactly)
      throws IOException {
    String repo = URI.create(resolved.store()).getPath().replaceAll("^/+|/+$", "");
    Files.createDirectories(cacheDir);
    Map<Path, List<Unpack>> byFolder = new TreeMap<>(Comparator.comparingInt(Path::getNameCount).thenComparing(p -> p));
    List<String> mismatches = new ArrayList<>();
    unreleased.clear();
    for (ResolvedComponent c : components) {
      for (Asset asset : c.assets()) {
        Path cached = !asset.pinned() ? null : cacheDir.resolve(asset.sha256());
        if (cached != null && Files.exists(cached) && !sha256(cached).equals(asset.sha256())) {
          Files.delete(cached);
        }
        if (cached == null || !Files.exists(cached)) {
          String actual;
          try {
            actual = download(repo, c, asset);
          } catch (GitHubReleases.NoSuchAssetException e) {
            if (!skipUnreleased || asset.pinned()) {
              throw e;
            }
            unreleased.add(c.describe(asset));
            continue;
          }
          if (!actual.equals(asset.sha256())) {
            mismatches.add(c.describe(asset) + ": sha256 is " + actual
                + ", components.json has " + (asset.sha256() == null ? "none" : asset.sha256()));
            continue;
          }
        }
        byFolder.computeIfAbsent(root.resolve(c.fetchFolder()).normalize(), k -> new ArrayList<>()).add(new Unpack(c, asset, cached));
      }
    }
    if (!mismatches.isEmpty()) {
      throw new ToolFetchException("components.json does not match the downloaded assets:\n  "
          + String.join("\n  ", mismatches));
    }
    for (Map.Entry<Path, List<Unpack>> e : byFolder.entrySet()) {
      for (Unpack u : e.getValue()) {
        checkEntriesStayIn(u, e.getKey());
      }
    }
    checkLicenseClashes(root.normalize(), byFolder);
    if (exactly) {
      deleteAllBut(root.normalize(), List.copyOf(byFolder.keySet()));
    }
    boolean posix = root.getFileSystem().supportedFileAttributeViews().contains("posix");
    for (Map.Entry<Path, List<Unpack>> e : byFolder.entrySet()) {
      Path folder = e.getKey();
      FileTrees.deleteRecursively(aside(folder)); // left by a fetch that stopped inside checkNotInUse
      Set<Path> execPaths = posix ? execPaths(folder, e.getValue()) : null;
      List<Path> nested = byFolder.keySet().stream().filter(f -> !f.equals(folder) && f.startsWith(folder)).toList();
      if (holdsExactly(folder, e.getValue(), nested, execPaths)) {
        continue;
      }
      checkNotInUse(folder, "replace");
      FileTrees.deleteRecursively(folder);
      for (Unpack u : e.getValue()) {
        unpack(u.zip(), folder, execPaths);
      }
    }
  }

  /**
   * Whether {@code folder} holds exactly what unpacking its zips gives, so that the fetch leaves it as it is and a
   * repeated fetch writes nothing: the same folders and files and nothing else, each file with the size and CRC-32
   * that its zip entry records, and, given {@code execPaths} (on a POSIX file system), each program executable. The
   * folders of {@code nested} components are left out; they are checked after this one.
   *
   * <p>Names are compared as the zips give them, case included, also where the file system ignores case (Windows): a
   * file or folder whose name differs only in case is another name, as it is on Linux, so the folder is replaced. The
   * Linux package, made on Windows from build/fetched/linux, then holds the names that the GUI looks for.
   */
  private static boolean holdsExactly(Path folder, List<Unpack> unpacks, List<Path> nested, Set<Path> execPaths)
      throws IOException {
    if (!Files.isDirectory(folder, LinkOption.NOFOLLOW_LINKS)) {
      return false;
    }
    List<String> nestedNames = nested.stream().map(n -> relative(folder, n)).toList();
    Set<String> toNested = new HashSet<>(); // the folders on the way to a nested component's folder
    for (String n : nestedNames) {
      for (String p = parent(n); p != null; p = parent(p)) {
        toNested.add(p);
      }
    }
    Map<String, ZipEntry> files = new HashMap<>(); // as unpack writes them: a later entry of the same name wins
    Set<String> folders = new HashSet<>();
    for (Unpack u : unpacks) {
      try (ZipFile zf = new ZipFile(u.zip().toFile())) {
        for (ZipEntry entry : Collections.list(zf.entries())) {
          String target = relative(folder, FileTrees.entryTarget(folder, entry.getName()));
          if (target.isEmpty() || isInAny(target, nestedNames)) {
            continue;
          }
          if (entry.isDirectory()) {
            folders.add(target);
          } else {
            files.put(target, entry);
          }
          for (String p = parent(target); p != null; p = parent(p)) {
            folders.add(p);
          }
        }
      }
    }
    List<Path> paths;
    try (Stream<Path> walk = Files.walk(folder)) {
      paths = walk.toList();
    }
    int seenFiles = 0;
    int seenFolders = 0;
    for (Path p : paths) {
      String name = relative(folder, p); // as the file system has it, case included
      if (name.isEmpty() || isInAny(name, nestedNames)) {
        continue;
      }
      BasicFileAttributes attributes = Files.readAttributes(p, BasicFileAttributes.class, LinkOption.NOFOLLOW_LINKS);
      if (attributes.isDirectory()) {
        if (folders.contains(name)) {
          seenFolders++;
        } else if (!toNested.contains(name)) {
          return false; // no zip makes it, and it does not lead to a nested component's folder
        }
      } else if (attributes.isRegularFile()) {
        ZipEntry entry = files.get(name);
        if (entry == null || entry.getSize() != attributes.size() || entry.getCrc() != crc32(p)) {
          return false;
        }
        if (execPaths != null && isProgram(p, execPaths)
            && !Files.getPosixFilePermissions(p).contains(PosixFilePermission.OWNER_EXECUTE)) {
          return false;
        }
        seenFiles++;
      } else {
        return false; // a link, or anything else unpack does not make
      }
    }
    return seenFiles == files.size() && seenFolders == folders.size();
  }

  /**
   * Deletes everything in {@code folder} but the folders {@code keep} and the folders on the way to them, their names
   * compared case included (see {@link #holdsExactly}): a folder named like one of them but for case is deleted. A
   * symbolic link is deleted, not followed. What a program holds open fails the fetch before it is deleted (see
   * {@link #checkNotInUse}), so each file or folder is either deleted or left whole.
   */
  private static void deleteAllBut(Path folder, List<Path> keep) throws IOException {
    if (!Files.isDirectory(folder, LinkOption.NOFOLLOW_LINKS)) {
      return;
    }
    List<Path> children;
    try (Stream<Path> list = Files.list(folder)) {
      children = list.toList();
    }
    for (Path child : children) {
      // child's last name is as the file system has it; k's are as components.json gives them
      String name = child.getFileName().toString();
      int last = child.getNameCount() - 1;
      if (keep.stream().anyMatch(k -> k.equals(child) && k.getFileName().toString().equals(name))) {
        continue;
      }
      if (Files.isDirectory(child, LinkOption.NOFOLLOW_LINKS) && keep.stream().anyMatch(
          k -> k.getNameCount() > child.getNameCount() && k.startsWith(child) && k.getName(last).toString().equals(name))) {
        deleteAllBut(child, keep);
      } else {
        FileTrees.deleteRecursively(aside(child)); // left by a fetch that stopped inside checkNotInUse
        checkNotInUse(child, "delete");
        FileTrees.deleteRecursively(child);
      }
    }
  }

  /** {@code path} relative to {@code folder}, '/'-separated; empty for the folder itself. */
  private static String relative(Path folder, Path path) {
    return folder.relativize(path).toString().replace('\\', '/');
  }

  /** The folder that holds {@code relative}, or null when it is at the top. */
  private static String parent(String relative) {
    int slash = relative.lastIndexOf('/');
    return slash < 0 ? null : relative.substring(0, slash);
  }

  /** Whether {@code relative} is one of {@code folders} or in one of them, names compared case included. */
  private static boolean isInAny(String relative, List<String> folders) {
    return folders.stream().anyMatch(f -> relative.equals(f) || relative.startsWith(f + "/"));
  }

  private static long crc32(Path file) throws IOException {
    CRC32 crc = new CRC32();
    try (InputStream in = Files.newInputStream(file)) {
      byte[] buffer = new byte[1 << 16];
      for (int n; (n = in.read(buffer)) > 0; ) {
        crc.update(buffer, 0, n);
      }
    }
    return crc.getValue();
  }

  /** Where {@link #checkNotInUse} moves {@code folder} for a moment: beside it, under its name plus a suffix. */
  private static Path aside(Path folder) {
    return folder.resolveSibling(folder.getFileName() + ".fetchTools-in-use-check");
  }

  /**
   * Fails, before anything in {@code folder} is deleted, when a program holds a file in it open, such as a tool
   * FragPipe runs from the checkout's tools/ while gradlew test fetches. Windows refuses to delete an open file, so the
   * deletion would stop halfway and leave the tool without some of its files. Windows refuses to rename a folder that
   * holds an open file too, so the folder is moved aside and straight back: refused, it is left whole. On Linux and
   * macOS an open file can be deleted, and the move works. {@code folder} can also be a file. {@code action} says, in
   * the message, what the fetch was to do with it: replace or delete.
   */
  private static void checkNotInUse(Path folder, String action) throws IOException {
    if (!Files.exists(folder, LinkOption.NOFOLLOW_LINKS)) {
      return;
    }
    try {
      Files.move(folder, aside(folder), StandardCopyOption.ATOMIC_MOVE);
    } catch (IOException e) {
      throw new ToolFetchException(folder + " is in use, so fetchTools cannot " + action + " it (" + e.getMessage()
          + "). Close the program that runs a tool from it, such as FragPipe started from this checkout, and run"
          + " fetchTools again.");
    }
    Files.move(aside(folder), folder, StandardCopyOption.ATOMIC_MOVE);
  }

  /**
   * The {@code exec} paths of the components that land in {@code folder}, as files in it. An exec path is relative
   * to the component's dest, which holds what its fetch folder holds.
   */
  private static Set<Path> execPaths(Path folder, List<Unpack> unpacks) {
    Set<Path> paths = new HashSet<>();
    for (Unpack u : unpacks) {
      for (String exec : u.component().exec()) {
        paths.add(folder.resolve(exec).normalize());
      }
    }
    return paths;
  }

  /** Whether Linux runs {@code file}: an ELF file or a #! script (as {@link LinuxModes} has it), or an exec path. */
  private static boolean isProgram(Path file, Set<Path> execPaths) throws IOException {
    if (execPaths.contains(file)) {
      return true;
    }
    try (InputStream in = Files.newInputStream(file)) {
      return LinuxModes.isElfOrScript(in.readNBytes(4));
    }
  }

  /** Adds the execute bit for the owner, and for the group and others where they may read the file. */
  private static void makeExecutable(Path file) throws IOException {
    Set<PosixFilePermission> permissions = new HashSet<>(Files.getPosixFilePermissions(file));
    permissions.add(PosixFilePermission.OWNER_EXECUTE);
    if (permissions.contains(PosixFilePermission.GROUP_READ)) {
      permissions.add(PosixFilePermission.GROUP_EXECUTE);
    }
    if (permissions.contains(PosixFilePermission.OTHERS_READ)) {
      permissions.add(PosixFilePermission.OTHERS_EXECUTE);
    }
    Files.setPosixFilePermissions(file, permissions);
  }

  /** A checked asset in the cache and the component it belongs to. */
  private record Unpack(ResolvedComponent component, Asset asset, Path zip) {
  }

  private static void checkEntriesStayIn(Unpack u, Path dest) throws IOException {
    try (ZipFile zf = new ZipFile(u.zip().toFile())) {
      Enumeration<? extends ZipEntry> entries = zf.entries();
      while (entries.hasMoreElements()) {
        String name = entries.nextElement().getName();
        if (FileTrees.entryTarget(dest, name) == null) {
          throw new ToolFetchException(u.component().describe(u.asset()) + " holds " + name + ", which is outside "
              + u.component().fetchFolder());
        }
      }
    }
  }

  /**
   * Fails, before anything is unpacked, naming them, when zips would unpack license texts of different content to one
   * path: two components that share a folder (fragnovo-client unpacks into fragnovo's), or two zips of one component
   * (fragcast's any and platform zips). The one unpacked later would replace the other, and the package, which carries
   * a component's license texts only where its zips unpack them, would lose one. A component's license texts are the
   * license files at the root of its zips, or in a folder named like one there ({@link Licenses#isRootLicenseEntry}).
   * Paths that differ only in case count as one, as they are on Windows, where both packages are built. The libraries
   * all unpack into tools/lib, which no package ships: lib/THIRD-PARTY-LICENSES.txt gives the texts of their zips.
   */
  private static void checkLicenseClashes(Path root, Map<Path, List<Unpack>> byFolder) throws IOException {
    Map<String, String> pathByKey = new TreeMap<>(); // the path as the first zip gives it, by its lower case
    Map<String, Map<String, String>> zipsByPath = new TreeMap<>(); // each zip with its entry's size and CRC-32
    for (Map.Entry<Path, List<Unpack>> e : byFolder.entrySet()) {
      for (Unpack u : e.getValue()) {
        if (u.component().isLibrary()) {
          continue;
        }
        try (ZipFile zf = new ZipFile(u.zip().toFile())) {
          for (ZipEntry entry : zf.stream().filter(Licenses::isRootLicenseEntry).toList()) {
            String path = relative(root, FileTrees.entryTarget(e.getKey(), entry.getName()));
            String key = path.toLowerCase(Locale.ROOT);
            pathByKey.putIfAbsent(key, path);
            zipsByPath.computeIfAbsent(key, k -> new TreeMap<>())
                .put(u.component().describe(u.asset()), entry.getSize() + ":" + entry.getCrc());
          }
        }
      }
    }
    List<String> clashes = zipsByPath.entrySet().stream()
        .filter(e -> e.getValue().size() > 1 && e.getValue().values().stream().distinct().count() > 1)
        .map(e -> pathByKey.get(e.getKey()) + ": " + String.join(", ", e.getValue().keySet())).toList();
    if (!clashes.isEmpty()) {
      throw new ToolFetchException("These zips would unpack different license texts to one path, so one would replace"
          + " the other's; give each text a name of its own in its zip:\n  " + String.join("\n  ", clashes));
    }
  }

  /**
   * Downloads an asset into the cache under its actual sha256, which it returns. A wrong pin keeps the
   * download, so the run after pasting the printed value needs no second download.
   */
  private String download(String repo, ResolvedComponent c, Asset asset) throws IOException {
    Path part = Files.createTempFile(cacheDir, asset.name(), ".part");
    try {
      store.download(repo, c.tag(), asset.name(), part);
      String actual = sha256(part);
      Files.move(part, cacheDir.resolve(actual), StandardCopyOption.REPLACE_EXISTING);
      return actual;
    } finally {
      Files.deleteIfExists(part);
    }
  }

  static String sha256(Path file) throws IOException {
    MessageDigest digest;
    try {
      digest = MessageDigest.getInstance("SHA-256");
    } catch (NoSuchAlgorithmException e) {
      throw new IllegalStateException(e);
    }
    try (InputStream in = Files.newInputStream(file)) {
      byte[] buffer = new byte[1 << 16];
      for (int n; (n = in.read(buffer)) > 0; ) {
        digest.update(buffer, 0, n);
      }
    }
    return HexFormat.of().formatHex(digest.digest());
  }

  /**
   * Unpacks {@code zip} into {@code dest}.
   *
   * @param execPaths the exec paths in {@code dest} on a POSIX file system, where the programs get the execute
   *     bit; null elsewhere
   */
  private static void unpack(Path zip, Path dest, Set<Path> execPaths) throws IOException {
    try (ZipFile zf = new ZipFile(zip.toFile())) {
      Enumeration<? extends ZipEntry> entries = zf.entries();
      while (entries.hasMoreElements()) {
        ZipEntry entry = entries.nextElement();
        Path target = FileTrees.entryTarget(dest, entry.getName());
        if (entry.isDirectory()) {
          Files.createDirectories(target);
          continue;
        }
        Files.createDirectories(target.getParent());
        try (InputStream in = zf.getInputStream(entry)) {
          Files.copy(in, target, StandardCopyOption.REPLACE_EXISTING);
        }
        if (execPaths != null && isProgram(target, execPaths)) {
          makeExecutable(target);
        }
      }
    }
  }
}
