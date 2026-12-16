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
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Comparator;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.SortedSet;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import java.util.zip.ZipEntry;
import java.util.zip.ZipFile;

/**
 * The license files of a package, each beside what it covers. FragPipe's own, LICENSE and COPYING (the GPL text), at
 * the top of the package, as at the root of the repository. Those of the Java libraries in lib/, one list,
 * {@link #LIBRARY_LIST}, that FragPipe-GUI/scripts/third-party-licenses.py makes from the jars, the zip of a library
 * that components.json pins (batmass-io), and the texts the repository keeps in lib/licenses/&lt;library&gt;/ for
 * jars that do not carry them, which no package holds; the license files the jars carry stay in them. The standard
 * texts of license-texts/ (see {@link LicenseTexts#copyOf}) are in the package once, at its top, and the lists name
 * them by id. A tool's license files are those of its release zips, which fetchTools unpacks into the tool's
 * folder, so they need no copy. What the package adds for a tool is in the tool's folder itself, with no folder of its
 * own: the texts the repository keeps in the tool's folder of FragPipe-GUI/licenses/ (such as the
 * THIRD-PARTY-LICENSES.txt that third-party-licenses.py makes, the list of what the tool bundles, which its release
 * zips do not carry, and which names in its first line the version of the tool it was made for), each by its own
 * name, or by &lt;tool&gt;-&lt;name&gt; where a file of a zip or a text of another tool in the folder has that name
 * (see {@link #placeKept}); but a NOTICE kept for a tool whose zip holds one goes into that file, after the zip's text,
 * which the package takes in place of the zip's (see {@link #mergedNotice}). The license texts that the jars of a tool's zip carry stay in the jars: the tool's list, or
 * a NOTICE the repository keeps for it, gives what they say (see {@link #jarTexts}). A section of a list whose text the
 * package's license files hold already, as the Rust standard library's in the list of every Rust tool, is a pointer to
 * it (see {@link #listOnce}). An item of bundled.json has its texts in licenses/&lt;its folder&gt;/ in the folder that
 * holds it, in the repository as in the package (launch4j's in bin/licenses/launch4j/, beside fragpipe.exe). The
 * repository cannot keep a tool's texts at their path in the package, as fetchTools replaces each tool's folder of
 * tools/, which git ignores.
 *
 * <p>A package fails, naming them, when the repository keeps no {@link #LIBRARY_LIST}, or one made for other jars than
 * lib/ holds (see {@link #LIBRARY_JARS}). So do jars of two modules that would share a folder of lib/licenses/; a file
 * at the root of lib/licenses/, FragPipe-GUI/licenses/ or the licenses/ of an item of bundled.json, or a folder there
 * that is not a library's, a tool's or that item's; a list of what a tool bundles that was made for another version of
 * it,
 * or a NOTICE kept for a component whose first line names another version than the pinned one; a text the package adds
 * that would take the path of another, or a path that a zip of the package unpacks to; a jar of a tool's zip that
 * carries a license text that is no copy of a standard text, for a tool the repository keeps neither a list nor a
 * NOTICE for; and a component that comes with no license text, unless it is listed as one that comes with none, as does
 * a listed one that comes with one or that components.json does not have. {@link #write} checks the libraries' list
 * and folders, the tools' lists, the NOTICEs and the paths; {@link
 * #checkRepositoryFolders} the repository's folders; {@link #checkComponentTexts} the components. This is the one full
 * list of these failures: the javadoc of WriteLicensesTask and the comments of FragPipe-GUI/build.gradle point here.
 * checkLicenseHeaders of FragPipe-GUI/build.gradle checks the lists and the NOTICEs alone, for every package, with no
 * download ({@link #staleHeaders(Path, Components)}).
 */
public final class Licenses {

  /**
   * Where the repository keeps, relative to its root, the license texts of the Java libraries of lib/ that their jars
   * do not carry, in a folder for each (see {@link #libraryFolder}): what FragPipe-GUI/scripts/third-party-licenses.py
   * makes {@link #LIBRARY_LIST} from, besides the jars. No package holds this folder.
   */
  public static final String LIBRARY_LICENSES = "lib/licenses";

  /**
   * Where the repository keeps the license texts that the tools' releases do not carry, relative to its root, in a
   * folder for each tool.
   */
  public static final String TOOL_LICENSES = "FragPipe-GUI/licenses";

  /**
   * The name of the folder in which a package adds license texts beside what they cover, in a folder named after
   * each: licenses/ in the folder of an item of bundled.json. A tool's texts have no such folder: they are in the
   * tool's folder itself; the Java libraries' are in {@link #LIBRARY_LIST}.
   */
  static final String LICENSES_FOLDER = "licenses";

  /**
   * FragPipe's own license files, at the root of the repository and of every package: LICENSE, which names the
   * components' licenses and where their texts are, and COPYING, the text of the GNU GPL version 3.
   */
  static final List<String> FRAGPIPE_FILES = List.of("LICENSE", "COPYING");

  /**
   * The file in which the repository keeps, for a component, the list of what it bundles with their licenses, which
   * FragPipe-GUI/scripts/third-party-licenses.py makes.
   */
  static final String THIRD_PARTY_LIST = "THIRD-PARTY-LICENSES.txt";

  /**
   * The file the package adds in the tool's folder for an open-source supporting component or an external application
   * that has notes in components.json or source code to point to: its license, where its source code is, and its
   * notes. FRAGPIPE- tells it from the tool's own files, as it tells the license lists at the top of the package.
   */
  static final String NOTES = "FRAGPIPE-NOTES.txt";

  /** The script that makes {@link #THIRD_PARTY_LIST}. */
  static final String THIRD_PARTY_SCRIPT = "FragPipe-GUI/scripts/third-party-licenses.py";

  /**
   * The list of the GUI's Java libraries, the jars of lib/, with what they bundle and their licenses, at this path in
   * the repository and in every package: a {@link #THIRD_PARTY_LIST} that {@link #THIRD_PARTY_SCRIPT} makes
   * ({@link #LIBRARY_LIST_NAME}; third_party_licenses/gui.py). The jars carry their own license files, which stay in
   * them.
   */
  public static final String LIBRARY_LIST = "lib/THIRD-PARTY-LICENSES.txt";

  /** The name by which {@link #THIRD_PARTY_SCRIPT} makes {@link #LIBRARY_LIST}. */
  static final String LIBRARY_LIST_NAME = "fragpipe-gui";

  /**
   * The file names of the jars of lib/ that {@link #LIBRARY_LIST} was made for, one per line, after lines that start
   * with #, which {@link #THIRD_PARTY_SCRIPT} writes with it (JARS of gui.py); no package holds it.
   */
  static final String LIBRARY_JARS = "lib/THIRD-PARTY-LICENSES-jars.txt";

  /**
   * The file in which the repository keeps, for a component, the notices and statements that no file of its zips
   * gives. Its first line may name the version it was checked against (see {@link #NOTICE_HEADER}).
   */
  static final String NOTICE = "NOTICE";

  /**
   * The script that checks a {@link #NOTICE} whose first line names another version than components.json pins against
   * the pinned release, and changes its first line to that version when the release changes nothing the NOTICE covers.
   */
  static final String NOTICE_SCRIPT = "FragPipe-GUI/scripts/notice-version.py";

  /** Files named like license files that are programs or libraries, not texts. */
  private static final Pattern BINARY = Pattern.compile("(?i).*\\.(class|dll|so(\\.\\d+)*|dylib|exe|jar)");

  /** META-INF, where a jar keeps its license texts, mostly. */
  private static final String META_INF = "META-INF/";

  /** License texts that {@link #isLicenseFile} misses: COPYRIGHT, and short names such as AL2.0 or LGPL2.1. */
  private static final Pattern OTHER_LICENSE_NAME =
      Pattern.compile("(?i)copyright.*|(a[sp]?l|l?gpl|epl|mpl|cddl)-?v?\\d[\\w.-]*");

  /**
   * The names of the license files a jar keeps deep in its packages, beside the code or data they cover, such as
   * okhttp's okhttp3/internal/publicsuffix/NOTICE: LICENSE, LICENCE, NOTICE or COPYING, as text, Markdown or HTML.
   */
  private static final Pattern NESTED_LICENSE_NAME =
      Pattern.compile("(?i)(licen[cs]e|notice|copying)(\\.(txt|md|html?))?");

  private Licenses() {
  }

  /**
   * A jar in the package's lib/: {@code name} is its folder in lib/licenses/ (see {@link #libraryFolder}),
   * {@code module} its Maven module (group:artifact, or null for a jar that is no Maven module), {@code licenses} the
   * licenses its POM declares, and {@code pomRead} whether the POMs that would declare them, its own and its parents',
   * could be read.
   */
  public record LibraryJar(String name, String module, Path jar, List<String> licenses, boolean pomRead) {

    public LibraryJar {
      licenses = List.copyOf(licenses);
    }

    /** The jar's file name, with its module when it is one. */
    String describe() {
      return jar.getFileName() + (module == null ? "" : " (" + module + ")");
    }

    /** The licenses its POM declares, or why no license of it is known. */
    String declared() {
      if (module == null) {
        return "no Maven module, so no POM names its license";
      }
      if (!pomRead) {
        return "its POM, or a parent POM, could not be read";
      }
      return licenses.isEmpty() ? "its POM declares no license" : String.join("; ", licenses);
    }
  }

  /** A text the package adds beside a tool or an item, at {@code path} in the package, and what it comes from. */
  private record AddedText(String path, String from) {
  }

  /** The size from which a text the package's license files would hold twice is held once (see LeftOut.sameAs). */
  private static final int SHARED_TEXT = 1024;

  /**
   * What the package's license files leave out, so that each text is there once: the copies of the standard texts of
   * {@code standards} (see {@link LicenseTexts#copyOf}), whose ids {@code ids} keeps by the folder or file of the
   * package they would have been in, and the later copies of a text they hold already, which {@code firstAt} tells
   * apart by where the first copy is (see {@link #sameAs}).
   */
  private record LeftOut(LicenseTexts standards, Map<String, Set<String>> ids, Map<String, String> firstAt) {

    LeftOut(LicenseTexts standards) {
      this(standards, new TreeMap<>(), new HashMap<>());
    }

    /**
     * Where the package's license files hold {@code content} already, when it is a text of at least
     * {@value Licenses#SHARED_TEXT} bytes that they hold elsewhere (four NetBeans jars carry one LICENSE, the jersey
     * jars one CDDL and GPL text): that place, which a copy at {@code where} is to point to (see {@link #pointer});
     * else null, recording {@code where} as the place of the text. Line ends and the blanks around it do not count, in
     * the size either, so that a checkout with CRLF line ends gives the package that one with LF gives.
     */
    String sameAs(byte[] content, String where) {
      String text = new String(content, StandardCharsets.UTF_8).replace("\r\n", "\n").strip();
      if (text.getBytes(StandardCharsets.UTF_8).length < SHARED_TEXT) {
        return null;
      }
      return firstAt.putIfAbsent(text, where);
    }

    /** What a license file holds in place of a text that is at {@code first} (see {@link #sameAs}) already. */
    static byte[] pointer(String first) {
      return ("Same as " + first + ".\n").getBytes(StandardCharsets.UTF_8);
    }

    /**
     * {@code content}, the text of the license file at {@code where}, or the {@link #pointer} to where the package's
     * license files hold it already. Jars of one folder (netty's native jars, one per platform) write their texts at
     * the same paths, so a text that is at {@code where} already comes again as it is.
     */
    byte[] once(byte[] content, String where) {
      String first = sameAs(content, where);
      return first == null || first.equals(where) ? content : pointer(first);
    }

    /** Whether {@code content}, a text for {@code where}, is a copy of a standard text, which it records if so. */
    boolean leftOut(byte[] content, String where) {
      return standard(content, where) != null;
    }

    /**
     * The id of the standard text that {@code content}, a text for {@code where}, is a copy of, which it records; null
     * when it is none.
     */
    String standard(byte[] content, String where) {
      String id = standards.copyOf(content);
      if (id != null) {
        ids.computeIfAbsent(where, w -> new TreeSet<>()).add(id);
      }
      return id;
    }

    /** The ids of every text left out. */
    SortedSet<String> all() {
      SortedSet<String> all = new TreeSet<>();
      ids.values().forEach(all::addAll);
      return all;
    }
  }

  /**
   * The folder in lib/licenses/ of {@code library}: its artifact id, or for a jar that is no Maven module, its name,
   * the jar's file name without its version.
   */
  public static String libraryFolder(MasterLicense.Library library) {
    String name = library.name();
    return library.maven() ? name.substring(name.indexOf(':') + 1) : name;
  }

  /**
   * Writes the license files of a package into {@code out}, at their paths in the package (see {@link Licenses}):
   * LICENSE and COPYING, {@link #LIBRARY_LIST}, the texts the package adds in the folders of its tools, and the
   * licenses/ folders of the items of bundled.json it holds. Of FragPipe-GUI/licenses/, the files of the package's
   * tools, in the tools' folders (see {@link #placeKept}); and the licenses/ folders of the items of bundled.json that
   * the package holds, each once. Everything {@code out} held before is deleted.
   *
   * @param resolved the package's components
   * @param cacheDir .tools-cache, which holds the fetched release zips by sha256
   * @param repo the repository root, which holds LICENSE, COPYING, {@link #LIBRARY_LIST}, FragPipe-GUI/licenses/ and
   *     the licenses/ folders of the items of bundled.json
   * @param libraries the jars of lib/
   * @param bundled the items of bundled.json, of every platform
   * @return the ids of the standard texts left out (see {@link LicenseTexts#copyOf}), which the package's
   *     license-texts/ is to hold, and the files of the tools' zips that the package leaves out (see {@link #zipTexts})
   * @throws IllegalStateException naming them, in the cases {@link Licenses} lists, but for those that
   *     {@link #checkRepositoryFolders} and {@link #checkComponentTexts} check
   */
  public static Written write(Path out, Components.Resolved resolved, Path cacheDir, Path repo,
      List<LibraryJar> libraries, List<Bundled.Item> bundled) throws IOException {
    LeftOut leftOut = new LeftOut(new LicenseTexts(repo.resolve(LicenseTexts.FOLDER)));
    checkLibraryFolders(libraries);
    checkThirdPartyLists(repo, resolved);
    FileTrees.deleteRecursively(out);
    Files.createDirectories(out);
    for (String file : FRAGPIPE_FILES) {
      if (Files.isRegularFile(repo.resolve(file))) {
        Files.copy(repo.resolve(file), out.resolve(file), StandardCopyOption.REPLACE_EXISTING);
      }
    }
    // first, so that the texts the tools' lists share with it are pointers to it
    libraryList(repo, out, libraries, leftOut);
    List<AddedText> added = new ArrayList<>();
    // items in one folder may share its licenses/ folder
    Set<String> itemFolders = new LinkedHashSet<>();
    for (Bundled.Item item : bundled) {
      if (item.licenses() != null && item.shippedOn(resolved.platform())) {
        itemFolders.add(item.licensesFolder());
      }
    }
    for (String folder : itemFolders) {
      added.addAll(copyKept(repo, folder, out, folder, leftOut));
    }
    // a tool's kept texts, and the notes of an open-source or external component, go into the tool's folder; the
    // component whose folder it is goes first, so its texts keep their names where another tool shares the folder
    Unpacked unpacked = unpacked(resolved, cacheDir);
    Map<String, String> sections = new HashMap<>();
    resolved.listing().forEach(row -> row.components().forEach(name -> sections.put(name, row.section())));
    Map<String, Components.Shipped> shipped = new HashMap<>();
    resolved.shipped().forEach(s -> shipped.put(s.name(), s));
    List<Components.ResolvedComponent> tools = resolved.components().stream().filter(c -> !c.isLibrary())
        .sorted(Comparator.comparing(c -> !ownsFolder(c))).toList();
    Set<String> merged = new HashSet<>();
    SortedSet<String> leftOutFiles = new TreeSet<>();
    for (Components.ResolvedComponent c : tools) {
      for (Map.Entry<String, Path> kept : keptFiles(repo, c.name(), false, resolved.platform(), resolved.edition())
          .entrySet()) {
        byte[] content = Files.readAllBytes(kept.getValue());
        Map.Entry<String, byte[]> own = kept.getKey().equals(NOTICE) ? ownNotice(cacheDir, c) : null;
        String path = own != null ? own.getKey() : placeKept(c, kept.getKey(), unpacked, added);
        Path target = out.resolve(path);
        Files.createDirectories(target.getParent());
        if (own != null) {
          Files.write(target, mergedNotice(own.getValue(), content));
          merged.add(pathKey(path));
        } else {
          Files.write(target, isList(kept.getKey()) ? listOnce(content, path, leftOut) : content);
        }
        added.add(new AddedText(path, slashes(repo.relativize(kept.getValue()))));
      }
      String section = sections.get(c.name());
      String notes = notes(shipped.get(c.name()));
      if (("supporting-open".equals(section) || "external".equals(section)) && notes != null) {
        String path = placeKept(c, NOTES, unpacked, added);
        Path target = out.resolve(path);
        Files.createDirectories(target.getParent());
        Files.writeString(target, notes, StandardCharsets.UTF_8);
        added.add(new AddedText(path, "components.json"));
      }
      boolean listed = keptFiles(repo, c.name(), false, resolved.platform(), resolved.edition())
          .containsKey(THIRD_PARTY_LIST);
      for (Components.Asset asset : c.assets()) {
        zipTexts(cachedZip(cacheDir, c, asset), c.fetchFolder(), listed, out, merged, leftOut, leftOutFiles);
      }
    }
    List<String> uncovered = new ArrayList<>();
    for (Components.ResolvedComponent c : tools) {
      Set<String> kept = keptFiles(repo, c.name(), false, resolved.platform(), resolved.edition()).keySet();
      for (Components.Asset asset : c.assets()) {
        List<String> texts = jarTexts(cachedZip(cacheDir, c, asset), c.dest(), leftOut);
        if (!kept.contains(THIRD_PARTY_LIST) && !kept.contains(NOTICE)) {
          texts.forEach(text -> uncovered.add(c.describe(asset) + ": " + text));
        }
      }
    }
    checkAddedPaths(added, unpacked, merged);
    if (!uncovered.isEmpty()) {
      throw new IllegalStateException("These jars of the tools' zips carry license texts that are no copies of the"
          + " standard texts of license-texts/, and the repository keeps for their tool neither a " + THIRD_PARTY_LIST
          + " nor a " + NOTICE + " in " + TOOL_LICENSES + "/<tool>/ to give what they say. Make the tool's list with "
          + THIRD_PARTY_SCRIPT + ", or keep a " + NOTICE + " for it:\n  "
          + String.join("\n  ", uncovered.stream().sorted().toList()));
    }
    return new Written(leftOut.all(), leftOutFiles);
  }

  /**
   * What {@link #write} gives besides the files it writes: {@code texts}, the ids of the standard texts left out (see
   * {@link LicenseTexts#copyOf}), which the package's license-texts/ is to hold, and {@code leftOutFiles}, the paths in
   * the package of the files of the tools' zips that the package leaves out (see {@link #zipTexts}).
   */
  public record Written(SortedSet<String> texts, SortedSet<String> leftOutFiles) {
  }

  /**
   * The name of a list of what a tool bundles that a release zip of it carries from before FragPipe kept one for it, as
   * O-Pair-3RD-PARTY-LICENSES.txt, and MSFragger's ext/thermo/BatmassIoThermoServer-3RD-PARTY-LICENSES.txt, the list
   * of the Thermo reader that batmass-io builds.
   */
  private static final Pattern ZIP_LIST = Pattern.compile("(?i).*3RD-PARTY-LICENSES.*");

  /**
   * Gives the license files of {@code zip}, a release zip of a tool, which fetchTools unpacks into {@code folder},
   * that the package holds otherwise: for a copy of a standard text of license-texts/ (see {@link LicenseTexts#copyOf}),
   * which {@code leftOut} records, {@code out} holds at its path "Same as license-texts/&lt;id&gt;.txt.", which the
   * package takes in place of the copy (platformFiles of FragPipe-GUI/build.gradle), so that what refers to the file
   * (ptmprophet-rs's NOTICE to its COPYING.LESSER) still finds the license; and when the repository keeps the tool's
   * {@link #THIRD_PARTY_LIST} ({@code listed}), a list of the zip's own of what the tool bundles ({@link #ZIP_LIST}),
   * which the kept list covers, goes into {@code leftOutFiles}, which the package leaves out. A NOTICE that {@code
   * merged} names (see {@link #mergedNotice}) is the package's already.
   */
  private static void zipTexts(Path zip, String folder, boolean listed, Path out, Set<String> merged, LeftOut leftOut,
      Set<String> leftOutFiles) throws IOException {
    try (ZipFile zf = new ZipFile(zip.toFile())) {
      for (ZipEntry entry : zf.stream().filter(e -> !e.isDirectory() && isZipLicenseText(e.getName())).toList()) {
        String path = folder + "/" + entry.getName();
        if (merged.contains(pathKey(path))) {
          continue;
        }
        if (listed && ZIP_LIST.matcher(entry.getName().substring(entry.getName().lastIndexOf('/') + 1)).matches()) {
          leftOutFiles.add(path);
          continue;
        }
        String id = leftOut.standard(bytes(zf, entry), path);
        if (id != null) {
          Path target = out.resolve(path);
          Files.createDirectories(target.getParent());
          Files.writeString(target, standardPointer(id), StandardCharsets.UTF_8);
        }
      }
    }
  }

  /** What a tool's folder holds in place of a copy of the standard text {@code id} (see {@link #zipTexts}). */
  static String standardPointer(String id) {
    return "Same as " + LicenseTexts.FOLDER + "/" + id + ".txt.\n";
  }

  /**
   * The file names of the jars that the repository's {@link #LIBRARY_LIST} was made for (see {@link #LIBRARY_JARS}), or
   * null when the repository keeps no list of them.
   */
  static SortedSet<String> listedJars(Path repo) throws IOException {
    Path jars = repo.resolve(LIBRARY_JARS);
    if (!Files.isRegularFile(jars) || !Files.isRegularFile(repo.resolve(LIBRARY_LIST))) {
      return null;
    }
    try (Stream<String> lines = Files.lines(jars, StandardCharsets.UTF_8)) {
      return lines.map(String::strip).filter(line -> !line.isEmpty() && !line.startsWith("#"))
          .collect(Collectors.toCollection(TreeSet::new));
    }
  }

  /** The command that makes {@link #LIBRARY_LIST} and {@link #LIBRARY_JARS}. */
  private static String makeLibraryList() {
    return "python " + THIRD_PARTY_SCRIPT + " " + LIBRARY_LIST_NAME;
  }

  /**
   * Copies the repository's {@link #LIBRARY_LIST} into {@code out}, at the same path, with the text of each of its
   * sections that the package's license files hold already as a line that names where (see {@link #listOnce}).
   *
   * @throws IllegalStateException when the repository keeps no such list while lib/ holds jars, or keeps one that was
   *     made for other jars than {@code libraries}: the file names of {@link #LIBRARY_JARS} must be theirs
   */
  private static void libraryList(Path repo, Path out, List<LibraryJar> libraries, LeftOut leftOut)
      throws IOException {
    SortedSet<String> listed = listedJars(repo);
    if (listed == null) {
      if (!libraries.isEmpty()) {
        throw new IllegalStateException("The repository keeps no " + LIBRARY_LIST + " or no " + LIBRARY_JARS
            + ", which list the jars of lib/ with their licenses; make them with " + makeLibraryList());
      }
      return;
    }
    SortedSet<String> held = libraries.stream().map(l -> l.jar().getFileName().toString())
        .collect(Collectors.toCollection(TreeSet::new));
    if (!held.equals(listed)) {
      List<String> lines = new ArrayList<>();
      held.stream().filter(jar -> !listed.contains(jar)).forEach(jar -> lines.add("in lib/, not listed: " + jar));
      listed.stream().filter(jar -> !held.contains(jar)).forEach(jar -> lines.add("listed, not in lib/: " + jar));
      throw new IllegalStateException(LIBRARY_LIST + " was made for other jars than lib/ holds (" + LIBRARY_JARS
          + " names them); make it again with " + makeLibraryList() + ":\n  " + String.join("\n  ", lines));
    }
    Path target = out.resolve(LIBRARY_LIST);
    Files.createDirectories(target.getParent());
    Files.write(target, listOnce(Files.readAllBytes(repo.resolve(LIBRARY_LIST)), LIBRARY_LIST, leftOut));
  }

  /**
   * Whether {@link #LIBRARY_LIST} was made for another version of {@code name}, a library of components.json whose jar
   * lib/ holds as &lt;name&gt;-&lt;version&gt;.jar (batmass-io), than {@code version}: {@link #LIBRARY_JARS} names
   * another jar of it, or none. False when the repository keeps no such list.
   */
  static boolean libraryListStale(Path repo, String name, String version) throws IOException {
    SortedSet<String> listed = listedJars(repo);
    return listed != null && !listed.contains(name + "-" + version + ".jar");
  }

  /** Whether the kept text at {@code relative} in a component's folder is its {@link #THIRD_PARTY_LIST}. */
  private static boolean isList(String relative) {
    return relative.equals(THIRD_PARTY_LIST) || relative.endsWith("/" + THIRD_PARTY_LIST);
  }

  /**
   * The head of a section of the other license texts of a {@link #THIRD_PARTY_LIST}, as render of
   * FragPipe-GUI/scripts/third_party_licenses/common.py writes it: a line of 100 '=', a line [n], the packages it covers
   * and their copyright lines, each line indented, and a line of 100 '-'. The section's text follows, up to the blank
   * line before the next section, or the end of the list.
   */
  private static final Pattern LIST_SECTION =
      Pattern.compile("^={100}\\r?\\n\\[(\\d+)]\\r?\\n(?: .*\\r?\\n)+-{100}\\r?\\n", Pattern.MULTILINE);

  /**
   * {@code content}, a {@link #THIRD_PARTY_LIST} at {@code path} in the package, with the text of each of its sections
   * (see {@link #LIST_SECTION}) that the package's license files hold already, and that is
   * {@value #SHARED_TEXT} bytes or more, as a line that names where: "Same as the text of [n] in &lt;path&gt;." (see
   * {@link LeftOut#sameAs}). The Rust standard library's texts, which the list of every Rust tool holds, so come in the
   * first list only. A list keeps its line ends; a list the package writes no section of comes as it is.
   */
  private static byte[] listOnce(byte[] content, String path, LeftOut leftOut) {
    String list = new String(content, StandardCharsets.UTF_8);
    Matcher head = LIST_SECTION.matcher(list);
    List<int[]> heads = new ArrayList<>();
    List<String> numbers = new ArrayList<>();
    while (head.find()) {
      heads.add(new int[] {head.start(), head.end()});
      numbers.add(head.group(1));
    }
    StringBuilder written = new StringBuilder();
    int copied = 0;
    boolean changed = false;
    for (int i = 0; i < heads.size(); i++) {
      int start = heads.get(i)[1];
      int end = i + 1 < heads.size() ? heads.get(i + 1)[0] : list.length();
      String text = list.substring(start, end).stripTrailing();
      String first = leftOut.sameAs(text.getBytes(StandardCharsets.UTF_8),
          "the text of [" + numbers.get(i) + "] in " + path);
      if (first != null) {
        written.append(list, copied, start).append("Same as ").append(first).append('.');
        copied = start + text.length();
        changed = true;
      }
    }
    if (!changed) {
      return content;
    }
    return written.append(list, copied, list.length()).toString().getBytes(StandardCharsets.UTF_8);
  }

  /**
   * Whether {@code c}'s folder is its own: tools/&lt;category&gt;/&lt;its name&gt;, where components.json gives it no
   * other. A component that components.json puts in another's folder (fragnovo-client in fragnovo's) is a guest there.
   */
  private static boolean ownsFolder(Components.ResolvedComponent c) {
    return c.dest().endsWith("/" + c.name());
  }

  /**
   * The path in the package of the text the package adds for the tool {@code c} at {@code relative} in its folder: that
   * path, or, when a file of a zip of the package, a folder it unpacks, or a text added before already takes it,
   * &lt;the tool's name&gt;-&lt;its file name&gt; in the same folder: fragnovo-client, in fragnovo's folder, has its
   * list as fragnovo-client-THIRD-PARTY-LICENSES.txt beside fragnovo's, and a tool's list as
   * &lt;tool&gt;-THIRD-PARTY-LICENSES.txt beside one its own zips hold. Where the new name is taken too, {@link
   * #checkAddedPaths} fails, naming it.
   */
  private static String placeKept(Components.ResolvedComponent c, String relative, Unpacked unpacked,
      List<AddedText> added) {
    String path = c.dest() + "/" + relative;
    String key = pathKey(path);
    if (unpacked.takenBy(key) == null && added.stream().noneMatch(a -> pathKey(a.path()).equals(key))) {
      return path;
    }
    int slash = path.lastIndexOf('/');
    return path.substring(0, slash + 1) + c.name() + "-" + path.substring(slash + 1);
  }

  /**
   * The NOTICE that a zip of the tool {@code c} holds at its root, which fetchTools unpacks to the top of the tool's
   * folder, as (its path in the package, its content); null when none does. A kept {@link #NOTICE} goes into that file
   * (see {@link #mergedNotice}), so the tool's folder holds one NOTICE.
   */
  private static Map.Entry<String, byte[]> ownNotice(Path cacheDir, Components.ResolvedComponent c)
      throws IOException {
    for (Components.Asset asset : c.assets()) {
      try (ZipFile zf = new ZipFile(cachedZip(cacheDir, c, asset).toFile())) {
        for (ZipEntry entry : zf.stream().toList()) {
          if (!entry.isDirectory() && entry.getName().equalsIgnoreCase(NOTICE)) {
            try (InputStream in = zf.getInputStream(entry)) {
              return Map.entry(c.fetchFolder() + "/" + entry.getName(), in.readAllBytes());
            }
          }
        }
      }
    }
    return null;
  }

  /**
   * The NOTICE of a tool whose zip holds one ({@code own}, see {@link #ownNotice}) and for which the repository keeps
   * one ({@code kept}): the zip's text, a blank line, and the kept one, all with the line ends of the zip's text. The
   * package takes this file in place of the zip's (platformFiles of FragPipe-GUI/build.gradle).
   */
  static byte[] mergedNotice(byte[] own, byte[] kept) {
    String ownText = new String(own, StandardCharsets.UTF_8);
    String end = ownText.contains("\r\n") ? "\r\n" : "\n";
    String keptText = new String(kept, StandardCharsets.UTF_8).replace("\r\n", "\n").strip().replace("\n", end);
    return (ownText.stripTrailing() + end + end + keptText + end).getBytes(StandardCharsets.UTF_8);
  }

  /**
   * Copies the files under {@code from}, a folder of the repository, to {@code to} in {@code out}, each at its path
   * below {@code from}, but for copies of standard texts, and returns them as texts the package adds. Copies nothing
   * when the repository has no {@code from}.
   */
  private static List<AddedText> copyKept(Path repo, String from, Path out, String to, LeftOut leftOut)
      throws IOException {
    Path folder = repo.resolve(from);
    List<AddedText> added = new ArrayList<>();
    if (!Files.isDirectory(folder)) {
      return added;
    }
    try (Stream<Path> files = Files.walk(folder)) {
      for (Path file : files.filter(Files::isRegularFile).sorted().toList()) {
        byte[] content = Files.readAllBytes(file);
        if (leftOut.leftOut(content, to)) {
          continue;
        }
        String relative = slashes(folder.relativize(file));
        Path target = out.resolve(to + "/" + relative);
        Files.createDirectories(target.getParent());
        Files.write(target, isList(relative) ? listOnce(content, to + "/" + relative, leftOut)
            : leftOut.once(content, to + "/" + relative));
        added.add(new AddedText(to + "/" + relative, from + "/" + relative));
      }
    }
    return added;
  }

  /**
   * The text of {@link #NOTES} for {@code c}, with LF line ends: its name, version and license, where the source code
   * of this version is when its license asks for it ({@link LicenseTexts#needsSourceOffer}), and its notes from
   * components.json; null when it has neither notes nor such a source.
   */
  static String notes(Components.Shipped c) {
    String source = c == null || c.license() == null || !LicenseTexts.needsSourceOffer(c.license()) ? ""
        : MasterLicense.sourceAt(c);
    if (c == null || (c.notes().isEmpty() && source.isEmpty())) {
      return null;
    }
    List<String> lines = new ArrayList<>();
    lines.add(c.name() + (c.version() == null ? "" : " " + c.version()) + ": license notes");
    lines.add("");
    lines.add("License: " + (c.license() == null ? LicenseTexts.NO_ASSERTION : c.license()) + " (texts in "
        + LicenseTexts.FOLDER + "/)");
    if (!source.isEmpty()) {
      lines.addAll(MasterLicense.hanging("Source code of this version: ", source));
    }
    if (!c.notes().isEmpty()) {
      lines.add("");
      c.notes().forEach(n -> lines.addAll(MasterLicense.hanging("- ", n)));
    }
    return lines.stream().map(String::stripTrailing).collect(Collectors.joining("\n")) + "\n";
  }

  /**
   * The folder in which the repository keeps the license texts of the component {@code name}: its folder of
   * lib/licenses/ for a {@code library} (see {@link Components.ResolvedComponent#isLibrary}), else of
   * FragPipe-GUI/licenses/.
   */
  static String keptFolder(String name, boolean library) {
    return (library ? LIBRARY_LICENSES : TOOL_LICENSES) + "/" + name;
  }

  /**
   * The folders of a component's kept folder that hold what some packages only take (see {@link #keptFiles}): one for
   * a platform, as windows/, or for a platform and an edition, as windows-academic/.
   */
  private static final Pattern PACKAGE_FOLDER = Pattern.compile("(windows|linux)(-[a-z]+)?");

  /**
   * The files the repository keeps for the component {@code name} that the package of {@code platform} and
   * {@code edition} takes, by their path below the folder that holds them in the package (a tool's own folder, where
   * {@link #placeKept} may put &lt;tool&gt;- before a name; a library's lib/licenses/&lt;name&gt;/): the files of its kept
   * folder (see {@link #keptFolder}) but for those of its package folders ({@link #PACKAGE_FOLDER}), and the files of
   * the package's own folder at their paths below it: &lt;platform&gt;-&lt;edition&gt;/ where the repository keeps
   * one, else &lt;platform&gt;/. FragPipe-GUI/scripts/third-party-licenses.py writes a component's
   * {@link #THIRD_PARTY_LIST} at the top of its folder when every package holds the same, else in such folders. Empty
   * when the repository keeps no folder for the component.
   *
   * @throws IllegalStateException when a file of the package's folder would take the path of a file at the top
   */
  static Map<String, Path> keptFiles(Path repo, String name, boolean library, Platform platform, Edition edition)
      throws IOException {
    Path folder = repo.resolve(keptFolder(name, library));
    Map<String, Path> files = new TreeMap<>();
    if (!Files.isDirectory(folder)) {
      return files;
    }
    try (Stream<Path> walk = Files.walk(folder)) {
      walk.filter(Files::isRegularFile).map(folder::relativize)
          .filter(f -> f.getNameCount() == 1 || !PACKAGE_FOLDER.matcher(f.getName(0).toString()).matches())
          .forEach(f -> files.put(slashes(f), folder.resolve(f)));
    }
    Path own = edition == null ? null : folder.resolve(platform.id + "-" + edition.id);
    if (own == null || !Files.isDirectory(own)) {
      own = folder.resolve(platform.id);
    }
    if (Files.isDirectory(own)) {
      Path base = own;
      try (Stream<Path> walk = Files.walk(own)) {
        for (Path f : walk.filter(Files::isRegularFile).sorted().toList()) {
          if (files.put(slashes(base.relativize(f)), f) != null) {
            throw new IllegalStateException(keptFolder(name, library) + "/" + slashes(folder.relativize(f))
                + " would take the path of " + keptFolder(name, library) + "/" + slashes(base.relativize(f))
                + " in the package; keep a file either at the top of the folder or in the folders of the packages");
          }
        }
      }
    }
    return files;
  }

  /**
   * Every {@link #THIRD_PARTY_LIST} the repository keeps for the component {@code name}: at the top of its kept folder
   * and in its package folders (see {@link #keptFiles}), and its {@link #standaloneList}.
   */
  static List<Path> keptLists(Path repo, String name, boolean library) throws IOException {
    Path folder = repo.resolve(keptFolder(name, library));
    List<Path> lists = new ArrayList<>();
    if (Files.isRegularFile(folder.resolve(THIRD_PARTY_LIST))) {
      lists.add(folder.resolve(THIRD_PARTY_LIST));
    }
    if (Files.isDirectory(folder)) {
      try (Stream<Path> entries = Files.list(folder)) {
        entries.filter(Files::isDirectory).filter(d -> PACKAGE_FOLDER.matcher(d.getFileName().toString()).matches())
            .map(d -> d.resolve(THIRD_PARTY_LIST)).filter(Files::isRegularFile).sorted().forEach(lists::add);
      }
    }
    Path standalone = standaloneList(repo, name);
    if (Files.isRegularFile(standalone)) {
      lists.add(standalone);
    }
    return lists;
  }

  /**
   * Where the repository keeps the {@link #THIRD_PARTY_LIST} of the downloads of a tool outside FragPipe (MSFragger,
   * IonQuant and diaTracer on their download sites), a folder for each tool, relative to its root. Not in {@link
   * #TOOL_LICENSES}, whose files go into the packages; FragPipe-GUI/scripts/third-party-licenses.py writes it, and
   * publish_release.py of FragPipe-upgrader puts it into the downloads.
   */
  static final String STANDALONE_LISTS = "FragPipe-GUI/licenses-standalone";

  /**
   * The {@link #THIRD_PARTY_LIST} of the downloads of the tool {@code name} outside FragPipe (see {@link
   * #STANDALONE_LISTS}).
   */
  static Path standaloneList(Path repo, String name) {
    return repo.resolve(STANDALONE_LISTS).resolve(name).resolve(THIRD_PARTY_LIST);
  }

  /**
   * Fails, naming them, when a component of the package comes with no license text, or when one that is listed as
   * coming with none does come with one. A component's license texts are the license files at the root of its release
   * zips, or in a folder named like one there (see {@link #isRootLicenseEntry}), which fetchTools unpacks into its
   * folder, and the texts the repository keeps for it, in its folder of FragPipe-GUI/licenses/ (of lib/licenses/ for a
   * library); one of its zips for the package must hold one, or the repository must keep one. Else the component must
   * be listed in {@code withoutText}, which must name no component that components.json does not have.
   *
   * @param resolved the package's components
   * @param cacheDir .tools-cache, which holds the fetched release zips by sha256
   * @param repo the repository root, which holds FragPipe-GUI/licenses/ and lib/licenses/
   * @param withoutText the components that come with no license text
   * @param componentNames the names of the components of components.json, for any platform or edition
   */
  public static void checkComponentTexts(Components.Resolved resolved, Path cacheDir, Path repo,
      Collection<String> withoutText, Collection<String> componentNames) throws IOException {
    List<String> unknown = withoutText.stream().filter(name -> !componentNames.contains(name)).sorted().toList();
    List<String> missing = new ArrayList<>();
    List<String> listed = new ArrayList<>();
    for (Components.ResolvedComponent c : resolved.components()) {
      List<String> texts = new ArrayList<>();
      for (Components.Asset asset : c.assets()) {
        try (ZipFile zf = new ZipFile(cachedZip(cacheDir, c, asset).toFile())) {
          zf.stream().filter(Licenses::isRootLicenseEntry).map(e -> asset.name() + ": " + e.getName())
              .forEach(texts::add);
        }
      }
      keptFiles(repo, c.name(), c.isLibrary(), resolved.platform(), resolved.edition()).values()
          .forEach(file -> texts.add(slashes(repo.relativize(file))));
      String zips = c.assets().stream().map(Components.Asset::name).collect(Collectors.joining(", "));
      if (texts.isEmpty() && !withoutText.contains(c.name())) {
        missing.add(c.name() + " " + c.version() + ": " + zips);
      } else if (!texts.isEmpty() && withoutText.contains(c.name())) {
        listed.add(c.name() + " " + c.version() + ": " + String.join(", ", texts));
      }
    }
    List<String> failures = new ArrayList<>();
    if (!missing.isEmpty()) {
      failures.add("These components would come with no license text: none of their zips holds a license file at its"
          + " root (a LICENSE, LICENCE, NOTICE, EULA or COPYING file, or a folder named like one), and the repository"
          + " keeps none for them in " + TOOL_LICENSES + "/<name>/ (" + LIBRARY_LICENSES + "/<name>/ for a library)."
          + " Put one in each one's release, or, for a component that has none, list it in"
          + " componentsWithoutLicenseText of FragPipe-GUI/build.gradle:\n  " + String.join("\n  ", missing));
    }
    if (!listed.isEmpty()) {
      failures.add("These components are listed in componentsWithoutLicenseText of FragPipe-GUI/build.gradle, but they"
          + " come with a license text; take each off the list:\n  " + String.join("\n  ", listed));
    }
    if (!unknown.isEmpty()) {
      failures.add("componentsWithoutLicenseText of FragPipe-GUI/build.gradle names components that components.json"
          + " does not have; take each off the list:\n  " + String.join("\n  ", unknown));
    }
    if (!failures.isEmpty()) {
      throw new IllegalStateException(String.join("\n", failures));
    }
  }

  /** The repository's folder that a package holds as it is, at the same path. */
  static final String RESOURCES = "resources";

  /**
   * Fails, naming them, when the repository keeps for a component of the package a {@link #THIRD_PARTY_LIST} or a
   * {@link #NOTICE} whose first line names another version than components.json pins (see {@link
   * #staleHeaders(Path, Components.Resolved)}).
   */
  private static void checkThirdPartyLists(Path repo, Components.Resolved resolved) throws IOException {
    List<String> stale = staleHeaders(repo, resolved);
    if (!stale.isEmpty()) {
      throw new IllegalStateException(staleHeadersMessage(stale));
    }
  }

  /**
   * The kept texts of the components of the package of {@code resolved} whose first line names another version than
   * components.json pins, each as {@code <path> says "<its first line>", but components.json pins <name> <version>:
   * <how to fix it>}, the path from the repository root. Such a text is the {@link #THIRD_PARTY_LIST} that the package
   * takes for a component (see {@link #keptList}), whose first line is not {@link #thirdPartyListHeader} of the pinned
   * version: it was made for another release of the component, and the fix is the command that makes it again. And it
   * is the {@link #NOTICE} at the top of the component's kept folder, whose first line starts with a name and a version
   * ({@link #NOTICE_HEADER}, as {@code GlycoShepherd 0.2.8: ...}) other than the pinned one: it was checked against
   * that release, and must be checked against the pinned one, which {@link #NOTICE_SCRIPT} does when the release
   * changes nothing the NOTICE covers. A NOTICE whose first line names no version is not checked.
   */
  static List<String> staleHeaders(Path repo, Components.Resolved resolved) throws IOException {
    List<String> stale = new ArrayList<>();
    for (Components.ResolvedComponent c : resolved.components()) {
      if (c.isLibrary() && libraryListStale(repo, c.name(), c.version())) {
        stale.add(LIBRARY_LIST + " was made for other jars than " + c.name() + "-" + c.version() + ".jar ("
            + LIBRARY_JARS + " names them), but components.json pins " + c.name() + " " + c.version() + ": python "
            + THIRD_PARTY_SCRIPT + " " + LIBRARY_LIST_NAME);
      }
      Path list = keptList(repo, c, resolved);
      if (list != null) {
        String first = firstLine(list);
        if (!first.equals(thirdPartyListHeader(c.name(), c.version()))) {
          stale.add(slashes(repo.relativize(list)) + " says \"" + first + "\", but components.json pins " + c.name()
              + " " + c.version() + ": python " + THIRD_PARTY_SCRIPT + " " + c.name());
        }
      }
      String keptNotice = keptNotice(c.name(), c.isLibrary());
      Path notice = repo.resolve(keptNotice);
      if (Files.isRegularFile(notice)) {
        String named = noticeVersion(notice);
        if (named != null && !named.equals(c.version())) {
          stale.add(keptNotice + " says \"" + firstLine(notice) + "\", but components.json pins " + c.name() + " "
              + c.version() + ": check the NOTICE against that version and change its first line; python "
              + NOTICE_SCRIPT + " " + c.name() + " does both when the release changes nothing the NOTICE covers");
        }
      }
    }
    return stale;
  }

  /**
   * {@link #staleHeaders(Path, Components.Resolved)} of the package of every platform and edition of {@code
   * components}, each text once, in the order of the platforms, the editions and the components, then each {@link
   * #standaloneList} whose first line names another version than components.json pins: what checkLicenseHeaders of
   * FragPipe-GUI/build.gradle checks, from the repository alone, with no download. The package build does not check the
   * standalone lists, which no package holds.
   *
   * @param repo the repository root, which holds FragPipe-GUI/licenses/ and lib/licenses/
   * @param components components.json
   * @throws IllegalStateException when a file of a package folder of a component's kept folder would take the path of
   *     a file at its top (see {@link #keptFiles})
   */
  public static List<String> staleHeaders(Path repo, Components components) throws IOException {
    Set<String> stale = new LinkedHashSet<>();
    Map<String, String> pinned = new LinkedHashMap<>();  // component -> the version components.json pins
    for (Platform platform : Platform.values()) {
      for (Edition edition : Edition.values()) {
        Components.Resolved resolved = components.resolve(platform, edition);
        stale.addAll(staleHeaders(repo, resolved));
        resolved.components().forEach(c -> pinned.putIfAbsent(c.name(), c.version()));
      }
    }
    for (Map.Entry<String, String> c : pinned.entrySet()) {
      Path list = standaloneList(repo, c.getKey());
      if (Files.isRegularFile(list) && !firstLine(list).equals(thirdPartyListHeader(c.getKey(), c.getValue()))) {
        stale.add(slashes(repo.relativize(list)) + " says \"" + firstLine(list) + "\", but components.json pins "
            + c.getKey() + " " + c.getValue() + ": python " + THIRD_PARTY_SCRIPT + " " + c.getKey());
      }
    }
    return List.copyOf(stale);
  }

  /** The failure that names {@code stale}, as {@link #staleHeaders(Path, Components.Resolved)} gives them. */
  public static String staleHeadersMessage(List<String> stale) {
    return "These lists of what a component bundles, and NOTICEs kept for one, name in their first line another version"
        + " than components.json pins: they were made or checked for another release of it, and the package build"
        + " fails while one does. Fix each as given:\n  " + String.join("\n  ", stale);
  }

  /**
   * The {@link #NOTICE} that the repository keeps for the component {@code name}, at the top of its kept folder (see
   * {@link #keptFolder}), relative to the repository root.
   */
  static String keptNotice(String name, boolean library) {
    return keptFolder(name, library) + "/" + NOTICE;
  }

  /**
   * The version that the first line of {@code notice}, a {@link #NOTICE} the repository keeps, names as the one it was
   * checked against (see {@link #NOTICE_HEADER}); null when the line names none.
   */
  static String noticeVersion(Path notice) throws IOException {
    Matcher header = NOTICE_HEADER.matcher(firstLine(notice));
    return header.lookingAt() ? header.group(1) : null;
  }

  /**
   * The {@link #THIRD_PARTY_LIST} of {@code c} that the package of {@code resolved} takes (see {@link #keptFiles}), or
   * null.
   */
  static Path keptList(Path repo, Components.ResolvedComponent c, Components.Resolved resolved) throws IOException {
    return keptFiles(repo, c.name(), c.isLibrary(), resolved.platform(), resolved.edition()).get(THIRD_PARTY_LIST);
  }

  /**
   * The start of a kept NOTICE's first line that names the version it was checked against: a name, the version.
   * {@link #NOTICE_SCRIPT} reads the first line by the same rule; a change here belongs there too.
   */
  static final Pattern NOTICE_HEADER = Pattern.compile("\\S+ (\\d[^\\s:]*):");

  /** The first line of a component's {@link #THIRD_PARTY_LIST}. */
  static String thirdPartyListHeader(String name, String version) {
    return "Third-party licenses of " + name + " " + version;
  }

  /**
   * The start of the line of a {@link #THIRD_PARTY_LIST} that names, by id, the standard license texts it gives by
   * reference, not in full: those of the repository's license-texts/, which the package holds at its top (see {@link
   * MasterLicense}). STANDARD_TEXTS of FragPipe-GUI/scripts/third_party_licenses/common.py writes it; a change here
   * belongs there too.
   */
  static final String STANDARD_TEXTS = "Standard license texts, in license-texts/ at the top of FragPipe: ";

  /**
   * For each component of {@code resolved} whose {@link #THIRD_PARTY_LIST} the repository keeps, and for
   * {@link #LIBRARY_LIST} by {@link #LIBRARY_LIST_NAME}, the ids of the standard license texts it gives by reference
   * (see {@link #STANDARD_TEXTS}), in its order; a list that gives none is left out.
   */
  public static Map<String, List<String>> standardTexts(Path repo, Components.Resolved resolved) throws IOException {
    Map<String, List<String>> byList = new TreeMap<>();
    if (Files.isRegularFile(repo.resolve(LIBRARY_LIST))) {
      standardTexts(repo.resolve(LIBRARY_LIST)).ifPresent(ids -> byList.put(LIBRARY_LIST_NAME, ids));
    }
    for (Components.ResolvedComponent c : resolved.components()) {
      Path list = keptList(repo, c, resolved);
      if (list != null) {
        standardTexts(list).ifPresent(ids -> byList.put(c.name(), ids));
      }
    }
    return byList;
  }

  /** The ids that the {@link #STANDARD_TEXTS} line of {@code list} names, if it has one. */
  private static java.util.Optional<List<String>> standardTexts(Path list) throws IOException {
    try (Stream<String> lines = Files.lines(list, StandardCharsets.UTF_8)) {
      return lines.filter(line -> line.startsWith(STANDARD_TEXTS)).findFirst()
          .map(line -> List.of(line.substring(STANDARD_TEXTS.length()).strip().split("\\s*,\\s*")));
    }
  }

  /**
   * The first line of {@code file}, a {@link #THIRD_PARTY_LIST} (see {@link #thirdPartyListHeader}) or a kept
   * {@link #NOTICE} (see {@link #NOTICE_HEADER}), stripped; empty when it has none.
   */
  static String firstLine(Path file) throws IOException {
    try (Stream<String> lines = Files.lines(file, StandardCharsets.UTF_8)) {
      return lines.findFirst().orElse("").strip();
    }
  }

  /**
   * What the zips of a package's tools unpack, by their paths in the package in lower case (see {@link #pathKey}), each
   * with the zip that unpacks it first: {@code files}, and {@code folders}, those the zips name and those their files
   * are in.
   */
  private record Unpacked(Map<String, String> files, Map<String, String> folders) {

    /**
     * Why the package cannot add a text at {@code key}, a path in lower case: a zip unpacks a file or a folder there,
     * or a file at a folder of that path; null when none does.
     */
    String takenBy(String key) {
      if (files.containsKey(key)) {
        return files.get(key) + ", which unpacks a file there";
      }
      if (folders.containsKey(key)) {
        return folders.get(key) + ", which unpacks a folder there";
      }
      for (int i = key.indexOf('/'); i >= 0; i = key.indexOf('/', i + 1)) {
        if (files.containsKey(key.substring(0, i))) {
          return files.get(key.substring(0, i)) + ", which unpacks the file " + key.substring(0, i);
        }
      }
      return null;
    }
  }

  /** What the zips of the tools of {@code resolved} unpack (see {@link Unpacked}). */
  private static Unpacked unpacked(Components.Resolved resolved, Path cacheDir) throws IOException {
    Map<String, String> zipFiles = new HashMap<>();
    Map<String, String> zipFolders = new HashMap<>();
    for (Components.ResolvedComponent c : resolved.components()) {
      if (c.isLibrary()) {
        continue;
      }
      for (Components.Asset asset : c.assets()) {
        try (ZipFile zf = new ZipFile(cachedZip(cacheDir, c, asset).toFile())) {
          for (ZipEntry entry : zf.stream().toList()) {
            String path = pathKey(c.fetchFolder() + "/" + entry.getName());
            if (entry.isDirectory()) {
              zipFolders.putIfAbsent(path.substring(0, path.length() - 1), c.describe(asset));
            } else {
              zipFiles.putIfAbsent(path, c.describe(asset));
            }
            for (int i = path.indexOf('/'); i >= 0 && i < path.length() - 1; i = path.indexOf('/', i + 1)) {
              zipFolders.putIfAbsent(path.substring(0, i), c.describe(asset));
            }
          }
        }
      }
    }
    return new Unpacked(zipFiles, zipFolders);
  }

  /**
   * Fails, naming them, when texts the package adds beside the tools would take one path, or a path that a zip of
   * the package unpacks a file or a folder to (see {@link Unpacked#takenBy}): one would replace the other. Paths that
   * differ only in case count as one, as they do on Windows. A {@code merged} NOTICE takes the path of the zip's NOTICE
   * it holds (see {@link #mergedNotice}).
   */
  private static void checkAddedPaths(List<AddedText> added, Unpacked unpacked, Set<String> merged) {
    Map<String, List<AddedText>> byPath = new TreeMap<>();
    added.forEach(a -> byPath.computeIfAbsent(pathKey(a.path()), p -> new ArrayList<>()).add(a));
    List<String> clashes = new ArrayList<>();
    for (Map.Entry<String, List<AddedText>> e : byPath.entrySet()) {
      AddedText first = e.getValue().get(0);
      List<String> others = new ArrayList<>(e.getValue().stream().skip(1).map(AddedText::from).toList());
      String zip = merged.contains(e.getKey()) ? null : unpacked.takenBy(e.getKey());
      if (zip != null) {
        others.add(zip);
      }
      if (!others.isEmpty()) {
        clashes.add(first.path() + ": " + first.from() + "; " + String.join("; ", others));
      }
    }
    if (!clashes.isEmpty()) {
      throw new IllegalStateException("These license texts that the package adds would take a path that another file"
          + " takes, and one would replace the other (paths that differ only in case are one on Windows); rename the"
          + " text the repository keeps, or the file in the zip:\n  " + String.join("\n  ", clashes));
    }
  }

  /**
   * Fails, naming them, when jars of different modules would share a folder in lib/licenses/, which names a library by
   * its artifact id alone: one jar's text would pass for the other's, and same-named texts would overwrite each other.
   * Names that differ only in case count as one folder, as they do on Windows, where both packages are built. The jars
   * of one module share its folder (netty's native jars, one per platform).
   */
  private static void checkLibraryFolders(List<LibraryJar> libraries) {
    Map<String, Set<String>> jarsByFolder = new TreeMap<>();
    Map<String, Set<String>> modulesByFolder = new TreeMap<>();
    for (LibraryJar library : libraries) {
      String folder = pathKey(library.name());
      jarsByFolder.computeIfAbsent(folder, f -> new TreeSet<>()).add(library.describe());
      modulesByFolder.computeIfAbsent(folder, f -> new TreeSet<>())
          .add(library.module() != null ? library.module() : library.name());
    }
    List<String> shared = modulesByFolder.entrySet().stream().filter(e -> e.getValue().size() > 1)
        .map(e -> LIBRARY_LICENSES + "/" + e.getKey() + ": " + String.join(", ", jarsByFolder.get(e.getKey())))
        .toList();
    if (!shared.isEmpty()) {
      throw new IllegalStateException("These jars of lib/ come from different modules but would share a folder in"
          + " lib/licenses/, as Licenses.libraryFolder names a folder after the artifact id alone; give each module a"
          + " folder of its own:\n  " + String.join("\n  ", shared));
    }
  }

  /**
   * {@link #checkRepositoryFolders(Path, Collection, Collection, List)} for the jars of lib/ and the components of
   * {@code components}: the folders of its libraries are in lib/licenses/, those of its other components in
   * FragPipe-GUI/licenses/.
   *
   * @param repo the repository root
   * @param jarFolders the folders of the jars of lib/ (see {@link #libraryFolder})
   * @param components components.json
   * @param bundled the items of bundled.json
   */
  public static void checkRepositoryFolders(Path repo, Collection<String> jarFolders, Components components,
      List<Bundled.Item> bundled) throws IOException {
    List<String> libraryFolders = new ArrayList<>(jarFolders);
    libraryFolders.addAll(components.libraryNames());
    List<String> toolNames = components.names().stream().filter(name -> !components.libraryNames().contains(name))
        .toList();
    checkRepositoryFolders(repo, libraryFolders, toolNames, bundled);
  }

  /**
   * Fails, naming them, when a folder in which the repository keeps license texts holds a file at its root, which no
   * package takes: a text there covers nothing, as the texts of each library, tool or item are in a folder of their
   * own. These folders are lib/licenses/, FragPipe-GUI/licenses/ and the licenses/ beside each item of bundled.json
   * that names one. Else fails, naming them, when one holds a folder that is not for what it keeps: in lib/licenses/,
   * the folder of a jar of lib/ or of a library of components.json; in FragPipe-GUI/licenses/, a tool of
   * components.json, for any platform or edition; in the licenses/ beside an item, that item's. Such a folder holds the
   * texts of a library or tool that FragPipe no longer has, or texts that belong in another of these folders, which no
   * package would take from there, or is named in another case than its library's, which the Windows package would take
   * as that library's and the Linux package would not.
   *
   * @param repo the repository root
   * @param libraryFolders the folders of the jars of lib/ (see {@link #libraryFolder}), and the names of the libraries
   *     of components.json
   * @param toolNames the names of the other components of components.json
   * @param bundled the items of bundled.json
   */
  static void checkRepositoryFolders(Path repo, Collection<String> libraryFolders, Collection<String> toolNames,
      List<Bundled.Item> bundled) throws IOException {
    // each folder of kept texts, with the folders it is for
    Map<String, Set<String>> keptFolders = new TreeMap<>();
    keptFolders.put(LIBRARY_LICENSES, new TreeSet<>(libraryFolders));
    keptFolders.put(TOOL_LICENSES, new TreeSet<>(toolNames));
    for (Bundled.Item item : bundled) {
      if (item.licenses() != null) {
        String folder = item.licensesFolder();
        keptFolders.computeIfAbsent(folder.substring(0, folder.lastIndexOf('/')), f -> new TreeSet<>())
            .add(item.licenses());
      }
    }
    // where the folder of each library, tool or item is, by its name in lower case
    Map<String, String> folderOf = new HashMap<>();
    keptFolders.forEach((kept, names) -> names.forEach(name -> folderOf.putIfAbsent(pathKey(name), kept + "/" + name)));
    List<String> files = new ArrayList<>();
    List<String> unknown = new ArrayList<>();
    for (Map.Entry<String, Set<String>> e : keptFolders.entrySet()) {
      Path kept = repo.resolve(e.getKey());
      if (!Files.isDirectory(kept)) {
        continue;
      }
      try (Stream<Path> entries = Files.list(kept)) {
        for (Path entry : entries.sorted().toList()) {
          String name = entry.getFileName().toString();
          String path = e.getKey() + "/" + name;
          if (!Files.isDirectory(entry)) {
            files.add(path);
          } else if (!e.getValue().contains(name)) {
            String folder = folderOf.get(pathKey(name));
            unknown.add(path + (folder == null ? "" : " (the folder is " + folder + ")"));
          }
        }
      }
    }
    if (!files.isEmpty()) {
      throw new IllegalStateException("The folders in which the repository keeps license texts hold folders only, one"
          + " for each library of lib/, tool or item of bundled.json whose texts they keep; put each of these files in"
          + " the folder of what it covers, or delete it:\n  " + String.join("\n  ", files));
    }
    if (!unknown.isEmpty()) {
      throw new IllegalStateException("These folders of license texts are not for what they keep: those of "
          + LIBRARY_LICENSES + "/ are for the jars of lib/ and the libraries of components.json, those of "
          + TOOL_LICENSES + "/ for the other components of components.json, and those of the licenses/ beside an item"
          + " of bundled.json for that item; move each to the folder named, or delete it:\n  "
          + String.join("\n  ", unknown));
    }
  }

  /** The zip that fetchTools checked and left in the cache for {@code asset}. */
  private static Path cachedZip(Path cacheDir, Components.ResolvedComponent c, Components.Asset asset) {
    if (!asset.pinned()) {
      throw new ToolFetchException("components.json has no sha256 for " + c.describe(asset)
          + ", so it was never fetched; run gradlew fetchTools, which prints the value to pin");
    }
    Path zip = cacheDir.resolve(asset.sha256());
    if (!Files.isRegularFile(zip)) {
      throw new ToolFetchException(c.describe(asset) + " is not in " + cacheDir + "; fetchTools puts it there");
    }
    return zip;
  }

  /** {@code path} with / between its names, as zips and packages name paths. */
  private static String slashes(Path path) {
    return path.toString().replace('\\', '/');
  }

  /** {@code path} as Windows compares paths, which ignores case: in lower case. */
  private static String pathKey(String path) {
    return path.toLowerCase(Locale.ROOT);
  }

  /**
   * Whether {@code fileName} is a license file: its name contains "license", "licence", "notice" or "eula", or
   * starts with "copying", in any case.
   */
  static boolean isLicenseFile(String fileName) {
    String name = fileName.toLowerCase(Locale.ROOT);
    return name.contains("license") || name.contains("licence") || name.contains("notice") || name.contains("eula")
        || name.startsWith("copying");
  }

  /**
   * Whether the entry of a component's release zip is one of its license texts: a license file at the zip's root, or
   * any file in a folder at its root named like one (FragSpecLib's licenses/).
   */
  static boolean isRootLicenseEntry(ZipEntry entry) {
    return !entry.isDirectory() && isLicenseFile(entry.getName().split("/", 2)[0]);
  }

  /**
   * Whether the zip entry {@code name} is a license text: a file named like one, or any file in a folder named like
   * one (licenses/), wherever it is in the zip; no program or library (a .dll named like a license file) is.
   */
  static boolean isZipLicenseText(String name) {
    String[] parts = name.split("/");
    if (BINARY.matcher(parts[parts.length - 1]).matches()) {
      return false;
    }
    for (String part : parts) {
      if (isLicenseFile(part)) {
        return true;
      }
    }
    return false;
  }

  /**
   * The license texts that the jars of a tool's release {@code zip} carry (see {@link #isJarLicenseText}) and that are
   * no copies of standard texts, each as "&lt;the jar's path in the zip&gt;: &lt;the text's path in the jar&gt;"; the
   * ids of the copies {@code leftOut} records for the jar's path in the package, below {@code toolFolder}, so that
   * license-texts/ holds them. The texts stay in the jars, and the package adds none of them: the tool's list of what
   * it bundles, or a NOTICE the repository keeps for it, gives what they say.
   */
  private static List<String> jarTexts(Path zip, String toolFolder, LeftOut leftOut) throws IOException {
    List<String> texts = new ArrayList<>();
    try (ZipFile zf = new ZipFile(zip.toFile())) {
      for (ZipEntry entry : zf.stream().toList()) {
        String name = entry.getName();
        if (entry.isDirectory() || !name.toLowerCase(Locale.ROOT).endsWith(".jar")) {
          continue;
        }
        Path jar = Files.createTempFile("fragpipe-license-", ".jar");
        try {
          try (InputStream in = zf.getInputStream(entry)) {
            Files.copy(in, jar, StandardCopyOption.REPLACE_EXISTING);
          }
          try (ZipFile jf = new ZipFile(jar.toFile())) {
            for (ZipEntry text : jf.stream().filter(e -> !e.isDirectory() && isJarLicenseText(e.getName())).toList()) {
              if (!leftOut.leftOut(bytes(jf, text), toolFolder + "/" + name)) {
                texts.add(name + ": " + text.getName());
              }
            }
          }
        } finally {
          Files.deleteIfExists(jar);
        }
      }
    }
    return texts;
  }

  /**
   * Whether the jar entry {@code name} is a license text: one named like one at the jar's root or in META-INF or a
   * folder of it; any file in a folder named like one at the root or in META-INF, as plexus-utils keeps the licenses of
   * the code it bundles in licenses/; and, anywhere else, a file named LICENSE, NOTICE or COPYING (see
   * {@link #NESTED_LICENSE_NAME}). Classes and META-INF/DEPENDENCIES are none.
   */
  private static boolean isJarLicenseText(String name) {
    String fileName = name.substring(name.lastIndexOf('/') + 1);
    if (fileName.endsWith(".class") || fileName.equals("DEPENDENCIES")) {
      return false;
    }
    String path = name.startsWith(META_INF) ? name.substring(META_INF.length()) : name;
    if (path.contains("/") && isLicenseFile(path.substring(0, path.indexOf('/')))) {
      return true;
    }
    if (!path.contains("/") || name.startsWith(META_INF)) {
      return isLicenseFile(fileName) || OTHER_LICENSE_NAME.matcher(fileName).matches();
    }
    return NESTED_LICENSE_NAME.matcher(fileName).matches();
  }

  /** What {@code entry} of {@code zf} holds. */
  private static byte[] bytes(ZipFile zf, ZipEntry entry) throws IOException {
    try (InputStream in = zf.getInputStream(entry)) {
      return in.readAllBytes();
    }
  }
}
