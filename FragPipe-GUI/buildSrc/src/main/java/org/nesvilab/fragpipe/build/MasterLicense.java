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

import java.time.LocalDate;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;

/**
 * The two license lists at the top of every package, in Markdown, and its license-texts/ folder. The lists name each
 * item and its license in tables, the version too where they list dependencies, and where the source code is of what
 * comes under a license that asks for it. The notices, and the statements a license asks to be passed on, are in files
 * beside what they cover, not in the lists; FragPipe's notes on the items (in components.json, bundled.json and
 * {@link LibraryLicenses}) are not printed. The texts of the licenses are in license-texts/.
 *
 * <ul>
 *   <li>FRAGPIPE-COMPONENTS-AND-LICENSES.md: FragPipe-GUI and the components of tools/, in the sections of
 *   components.json's "listing" (see {@link Components.Listed}): the principal analysis engines, the closed-source and
 *   the open-source supporting components, and the external applications, with which it lists the rows of the
 *   listing's section "data" (FragMeta's taxonomy), as it has no section for data; then where the lists of their
 *   third-party software are. A row whose components come under different licenses names the components of each. It
 *   does not list the data of bundled.json.
 *   <li>FRAGPIPE-GUI-THIRD-PARTY.md: tables of the runtime of bundled.json, the Java libraries of lib/ (see
 *   {@link LibraryLicenses}) and the works of others that FragPipe-GUI holds; then where the source code is of the
 *   runtime and the libraries whose licenses ask for it, and of the code of others under such licenses that a library
 *   holds (Source code).
 * </ul>
 *
 * <p>Each component lists its own third-party software in the files of its folder: the THIRD-PARTY-LICENSES.txt that
 * the repository keeps for it (third-party-licenses.py), or those of its release zips.
 *
 * <p>license-texts/ holds, as {@code <id>.txt}, the text of every license the lists name, of every standard text a
 * kept list gives by id, of the licenses of the data of bundled.json, which the lists do not name but the package
 * holds, so that the files that come with the data, such as resources/unimod/NOTICE, find their texts there, and of
 * the copies of standard texts that the license files beside the tools and the items leave out (see {@link Licenses}),
 * unless a text of another id it holds is the same. A text of several ids is there once, under the name of its file in
 * the repository's license-texts/ (see {@link LicenseTexts}), where it comes from; the file of each other id says
 * {@code same as <that name>}. The text of FragPipe's own license, which COPYING at the top of the package holds, is
 * a line that points to COPYING ({@link #OWN_LICENSE_POINTER}).
 */
public final class MasterLicense {

  /**
   * FragPipe's license, as its source headers state it ("either version 3 of the License, or (at your option) any
   * later version").
   */
  static final String FRAGPIPE_LICENSE = "GPL-3.0-or-later";

  /**
   * What license-texts/ holds as the text of {@link #FRAGPIPE_LICENSE} (GPL-3.0.txt), which COPYING at the top of the
   * package holds.
   */
  static final String OWN_LICENSE_POINTER = "Same as COPYING at the top of FragPipe.\n";

  public static final String COMPONENTS_FILE = "FRAGPIPE-COMPONENTS-AND-LICENSES.md";
  public static final String GUI_LIBRARIES_FILE = "FRAGPIPE-GUI-THIRD-PARTY.md";

  /** The academic license of the engines, which section 2 names in the academic package. */
  static final String SUITE_ACADEMIC = "LicenseRef-MSFragger-Suite-Academic";

  /** The license of the closed-source supporting components, which section 3.1 names. */
  static final String SUPPORTING_BINARY = "LicenseRef-FragPipe-Supporting-Tools-Binary";

  /** The width the files' own paragraphs are wrapped to. */
  static final int WIDTH = 100;

  /** The prefix of the ids of licenses that are no SPDX license: those written for one work. */
  private static final String OWN_LICENSE = "LicenseRef-";

  private static final Pattern JAR_NAME = Pattern.compile("(.+?)-(\\d.*)\\.jar");

  /** Maven Central, which keeps the sources jar of each Java library beside its jar. */
  private static final String MAVEN_CENTRAL = "https://repo1.maven.org/maven2/";

  private MasterLicense() {
  }

  /** FragPipe itself. */
  public record Application(String name, String version, String url) {
  }

  /**
   * A Java library in the package's lib/: {@code name} is group:artifact for a Maven module, else the jar's name
   * without its version; {@code licenses} the names its POM gives, empty when none is declared; {@code url} null when
   * unknown.
   */
  public record Library(String name, String version, List<String> licenses, String url) {

    public Library {
      licenses = List.copyOf(licenses);
    }

    /** A jar that is not a Maven module, named {@code <name>-<version>.jar}; nothing is known of its license. */
    public static Library ofJar(String fileName) {
      Matcher m = JAR_NAME.matcher(fileName);
      return m.matches() ? new Library(m.group(1), m.group(2), List.of(), null)
          : new Library(fileName.replaceFirst("\\.jar$", ""), "", List.of(), null);
    }

    /** Whether it is a Maven module. */
    boolean maven() {
      return name.contains(":");
    }

    /** Its folder in the repository's lib/licenses/ (see {@link Licenses#libraryFolder}). */
    String folder() {
      return Licenses.libraryFolder(this);
    }
  }

  /**
   * What the files are made from.
   *
   * @param date the day the package is made, which the files' Release lines name
   * @param resolved the package's components, with the listing
   * @param libraries the jars of lib/; a library that components.json pins is listed among the components only
   * @param bundled the items of bundled.json the package holds
   * @param fragpipeParts the works of others that FragPipe-GUI holds, each with its license
   * @param libraryLicenses the licenses of the Java libraries where their POMs name none or the wrong one, and of the
   *     code their jars bundle, with where the source code is of that code
   * @param listedTexts for each component, the ids of the standard license texts its THIRD-PARTY-LICENSES.txt gives
   *     by reference (see {@link Licenses#standardTexts}), which license-texts/ holds too
   * @param leftOutTexts the ids of the standard texts that the license files of the package leave out (see
   *     {@link Licenses#write}), which license-texts/ holds too
   */
  public record Input(Application app, LocalDate date, Components.Resolved resolved, List<Library> libraries,
      List<Bundled.Item> bundled, Map<String, String> fragpipeParts, LibraryLicenses libraryLicenses,
      Map<String, List<String>> listedTexts, List<String> leftOutTexts) {

    public Input {
      fragpipeParts = new LinkedHashMap<>(fragpipeParts);
      listedTexts = Map.copyOf(listedTexts);
      leftOutTexts = List.copyOf(leftOutTexts);
    }

    /** What the files are made from, with no standard text left out of the license files. */
    public Input(Application app, LocalDate date, Components.Resolved resolved, List<Library> libraries,
        List<Bundled.Item> bundled, Map<String, String> fragpipeParts, LibraryLicenses libraryLicenses,
        Map<String, List<String>> listedTexts) {
      this(app, date, resolved, libraries, bundled, fragpipeParts, libraryLicenses, listedTexts, List.of());
    }

    /** What the files are made from, with no list of what a component bundles. */
    public Input(Application app, LocalDate date, Components.Resolved resolved, List<Library> libraries,
        List<Bundled.Item> bundled, Map<String, String> fragpipeParts, LibraryLicenses libraryLicenses) {
      this(app, date, resolved, libraries, bundled, fragpipeParts, libraryLicenses, Map.of());
    }

    /** What the files are made from, with the Java libraries under the licenses their POMs name. */
    public Input(Application app, LocalDate date, Components.Resolved resolved, List<Library> libraries,
        List<Bundled.Item> bundled, Map<String, String> fragpipeParts) {
      this(app, date, resolved, libraries, bundled, fragpipeParts, LibraryLicenses.NONE);
    }
  }

  /**
   * What is written, with {@code \n} line ends: the texts of {@link #COMPONENTS_FILE} and {@link #GUI_LIBRARIES_FILE},
   * and license-texts/, the text of each license they name, by its id.
   */
  public record Result(String components, String guiLibraries, Map<String, String> texts) {
  }

  /** A row of the listing as the package holds it: the components it stands for that the package holds. */
  private record Row(Components.Listed listed, List<Components.Shipped> components) {

    Components.Shipped first() {
      return components.get(0);
    }

    /**
     * The project's page, for a row whose components' repositories are all public: the row's own, else the first
     * component's source; empty for a closed-source row, one whose repositories only their owners can open (see
     * {@link Components.Source}), even when it has a page of its own.
     */
    String url() {
      return !open() ? "" : listed.url() != null ? listed.url() : nullToEmpty(first().source().url());
    }

    boolean open() {
      return components.stream().allMatch(c -> c.source().isPublic());
    }
  }

  /**
   * The two files and license-texts/.
   *
   * @throws IllegalStateException naming every component that the listing of components.json has no row for, every
   *     license that the repository's license-texts/ holds no text of, every Java library whose license is not known,
   *     every Java library that bundles code under a license that asks for its source code while neither its own
   *     license nor its entry of LibraryLicenses has the list say where that is, and every entry of LibraryLicenses for
   *     a version of a library that lib/ does not hold; the comments of FragPipe-GUI/build.gradle point here
   */
  public static Result write(Input in, LicenseTexts texts) {
    List<String> errors = new ArrayList<>();
    Map<String, List<Row>> sections = rows(in, errors);
    Map<Library, String> licensed = libraries(in, errors);
    List<Bundled.Item> runtime = in.bundled().stream().filter(item -> item.group().equals("runtime")).toList();

    // the licenses named, each with what names it, and those of the data of bundled.json, which the lists do not name
    // but whose texts the files beside the data refer to
    Map<String, Set<String>> namedBy = new LinkedHashMap<>();
    LicenseTexts.ids(FRAGPIPE_LICENSE).forEach(id -> name(namedBy, id, in.app().name()));
    in.fragpipeParts().forEach((part, license) -> LicenseTexts.ids(license).forEach(id -> name(namedBy, id, part)));
    sections.values().forEach(rows -> rows.forEach(r -> r.components()
        .forEach(c -> LicenseTexts.ids(license(c)).forEach(id -> name(namedBy, id, c.name())))));
    in.bundled().forEach(item -> LicenseTexts.ids(item.license()).forEach(id -> name(namedBy, id, item.name())));
    licensed.forEach((l, license) -> LicenseTexts.ids(license).forEach(id -> name(namedBy, id, l.folder())));
    new TreeMap<>(in.listedTexts()).forEach((component, ids) -> ids
        .forEach(id -> name(namedBy, id, component + "'s " + Licenses.THIRD_PARTY_LIST)));
    namedBy.remove(LicenseTexts.NO_ASSERTION);
    // a text left out of the license files is not named by its id anywhere, so it comes under the id of the same text
    // where the package holds one (GPL-2.0-or-later for GPL-2.0)
    Set<String> held = new HashSet<>();
    namedBy.keySet().stream().filter(id -> texts.missing(id).isEmpty()).forEach(id -> held.add(texts.text(id).key()));
    in.leftOutTexts().stream().filter(id -> held.add(texts.text(id).key()))
        .forEach(id -> name(namedBy, id, "the license files beside the tools and the items"));
    List<String> missing = namedBy.entrySet().stream().filter(e -> !texts.missing(e.getKey()).isEmpty())
        .map(e -> e.getKey() + " (" + String.join(", ", e.getValue()) + ")").sorted().toList();
    if (!missing.isEmpty()) {
      errors.add(LicenseTexts.FOLDER + "/ holds no text of these licenses; put each there as <id>.txt:\n  "
          + String.join("\n  ", missing));
    }
    if (!errors.isEmpty()) {
      throw new IllegalStateException(String.join("\n", errors));
    }
    // a text of several ids (GPL-2.0, GPL-2.0-only, GPL-2.0-or-later) is there once, under the name of its file in the
    // repository's license-texts/; the file of each other id points to it, as the repository's aliases do
    // FragPipe's own license, whose text COPYING at the top of every package holds (Licenses.FRAGPIPE_FILES), is
    // there once: its file here points to COPYING
    String own = texts.text(FRAGPIPE_LICENSE).key();
    Map<String, String> files = new TreeMap<>();
    namedBy.keySet().forEach(id -> {
      LicenseTexts.Text text = texts.text(id);
      files.put(text.key(), text.key().equals(own) ? OWN_LICENSE_POINTER : text.content().strip() + "\n");
      if (!id.equals(text.key())) {
        files.put(id, "same as " + text.key() + "\n");
      }
    });

    return new Result(components(in, sections), guiLibraries(in, runtime, licensed), files);
  }

  private static void name(Map<String, Set<String>> namedBy, String id, String by) {
    namedBy.computeIfAbsent(id, k -> new LinkedHashSet<>()).add(by);
  }

  /** The Release line of each file: FragPipe's version and the day, then the package. */
  private static String release(Input in) {
    String platform = in.resolved().platform() == Platform.LINUX ? "Linux" : "Windows";
    return "Release: " + in.app().name() + " " + in.app().version() + ", " + in.date() + " (" + platform
        + " package, " + in.resolved().edition().id + " edition)";
  }

  private static String path(String id) {
    return LicenseTexts.FOLDER + "/" + id + ".txt";
  }

  // ---------------------------------------------------------------------------------------------------------------
  // FRAGPIPE-COMPONENTS-AND-LICENSES.md

  private static String components(Input in, Map<String, List<Row>> sections) {
    boolean commercial = in.resolved().edition() == Edition.COMMERCIAL;
    List<String> lines = new ArrayList<>();
    title(lines, "FragPipe Components, Licenses, and Notices", in);
    // the commercial edition holds no component under an academic-use license
    lines.addAll(wrap("Each component comes under the license named for it; the license texts are in `"
        + LicenseTexts.FOLDER + "/`."));
    lines.add("");
    // sections 2 and 3 hold the components made at UM; the data of section 3 (FragMeta's taxonomy) goes to section 4
    lines.addAll(wrap("FragPipe-GUI and the components in sections 2 and 3 are Copyright (C) The Regents of the"
        + " University of Michigan, apart from works of others that a component includes under their own notices."));

    heading(lines, "## 1. FragPipe-GUI");
    lines.addAll(table(List.of("Component", "Source status", "License", "Project / Source"),
        List.of(List.of("FragPipe-GUI", "Open source", FRAGPIPE_LICENSE, in.app().url()))));

    heading(lines, "## 2. Principal Analysis Engines");
    List<Row> engines = sections.get("engines");
    if (commercial) {
      lines.addAll(wrap("Users of the commercial edition may use these components under their commercial license"
          + " agreement with Fragmatics LLC."));
      List<String> commercialTexts = engines.stream().flatMap(r -> r.components().stream())
          .flatMap(c -> LicenseTexts.ids(license(c)).stream()).filter(MasterLicense::isCommercial).distinct()
          .map(id -> "`" + path(id) + "`").toList();
      if (!commercialTexts.isEmpty()) {
        lines.add("");
        // each of these texts says that the terms are in the licensee's agreement, not in the package
        lines.addAll(wrap((commercialTexts.size() == 1 ? "Their commercial license is described in "
            : "Their commercial licenses are described in ") + joinedWithAnd(commercialTexts) + "."));
      }
    } else {
      lines.addAll(wrap("Eligible academic users may use these components under the University of Michigan Academic"
          + " License Agreement (`" + path(SUITE_ACADEMIC) + "`), which defines eligibility. Commercial and other users"
          + " who are not eligible must obtain a license from Fragmatics LLC."));
    }
    lines.add("");
    lines.addAll(linkedTable(List.of("Component", "Source status", "License / Use", "Project / Information"),
        engines.stream().map(r -> List.of(r.listed().name(), r.open() ? "Open source" : "Closed source", use(r),
            r.url())).toList()));

    heading(lines, "## 3. Supporting Components");
    heading(lines, "### 3.1 Closed-source supporting components");
    lines.addAll(wrap("License: `" + path(SUPPORTING_BINARY) + "`. Licensor: The Regents of the University of"
        + " Michigan, unless noted."));
    lines.add("");
    lines.addAll(linkedTable(List.of("Component", "License", "Project / Information"),
        plain(sections.get("supporting-closed"))));
    heading(lines, "### 3.2 Open-source components developed or maintained as part of the FragPipe ecosystem");
    lines.addAll(linkedTable(List.of("Component", "License", "Project / Source"),
        plain(sections.get("supporting-open"))));

    heading(lines, "## 4. External Applications and Data");
    // with the rows of the data (FragMeta's taxonomy): the file has no section for data
    List<Row> external = new ArrayList<>(sections.get("external"));
    external.addAll(sections.get("data"));
    lines.addAll(linkedTable(List.of("Component", "License", "Project / Information"), plain(external)));

    heading(lines, "## 5. Supporting Libraries and Dependencies");
    lines.addAll(wrap("`" + GUI_LIBRARIES_FILE + "` lists those of FragPipe-GUI. Each component lists its own in the"
        + " license files of its folder in `tools/` (a library, in `" + Licenses.LIBRARY_LIST + "`)."));
    return joined(lines);
  }

  /**
   * A table of components whose last column is their projects' links ({@link Row#url}), left out when no row has one,
   * as in the tables of closed-source components, which link to nothing.
   */
  private static List<String> linkedTable(List<String> header, List<List<String>> rows) {
    if (rows.stream().anyMatch(row -> !row.get(row.size() - 1).isBlank())) {
      return table(header, rows);
    }
    return table(header.subList(0, header.size() - 1),
        rows.stream().map(row -> row.subList(0, row.size() - 1)).toList());
  }

  /** The rows of a section of three columns: the name, the license, the project. */
  private static List<List<String>> plain(List<Row> rows) {
    return rows.stream().map(r -> List.of(r.listed().name(), use(r), r.url())).toList();
  }

  /**
   * What the License column says of a row: the plain name of the license of the engines and of the closed-source
   * supporting components, the SPDX expression of the others; each distinct one of its components', joined with "and",
   * and when they differ, each followed by the names of the components that come under it, so that every component is
   * named with its license.
   */
  private static String use(Row r) {
    Map<String, List<String>> byLicense = new LinkedHashMap<>();
    r.components().forEach(c -> byLicense.computeIfAbsent(plainName(license(c)), k -> new ArrayList<>()).add(c.name()));
    if (byLicense.size() == 1) {
      return byLicense.keySet().iterator().next();
    }
    return byLicense.entrySet().stream().map(e -> e.getKey() + " (" + String.join(", ", e.getValue()) + ")")
        .collect(Collectors.joining(" and "));
  }

  /** The name the files give a license: plain for those written for FragPipe's components. */
  static String plainName(String license) {
    if (license.equals(SUITE_ACADEMIC)) {
      return "Academic License";
    }
    if (license.equals(SUPPORTING_BINARY)) {
      return "Supporting Tools Binary License";
    }
    if (isCommercial(license)) {
      return "Commercial License";
    }
    return license;
  }

  /** Whether {@code license} is one of the commercial licenses of FragPipe's components (LicenseRef-*-Commercial). */
  private static boolean isCommercial(String license) {
    return license.startsWith(OWN_LICENSE) && license.endsWith("-Commercial");
  }

  /** {@code items} joined with commas, the last with "and". */
  private static String joinedWithAnd(List<String> items) {
    return items.size() <= 1 ? String.join("", items)
        : String.join(", ", items.subList(0, items.size() - 1)) + " and " + items.get(items.size() - 1);
  }

  private static String license(Components.Shipped c) {
    return c.license() == null ? LicenseTexts.NO_ASSERTION : c.license();
  }

  /**
   * The listing's rows by section, in {@link Components#SECTIONS}' order, each with the components it stands for that
   * the package holds; a row for none of them is left out. Adds to {@code errors} the components the listing has no
   * row for.
   */
  private static Map<String, List<Row>> rows(Input in, List<String> errors) {
    Map<String, Components.Shipped> shipped = new LinkedHashMap<>();
    in.resolved().shipped().forEach(c -> shipped.put(c.name(), c));
    Map<String, List<Row>> sections = new LinkedHashMap<>();
    Components.SECTIONS.forEach(s -> sections.put(s, new ArrayList<>()));
    Set<String> listed = new LinkedHashSet<>();
    for (Components.Listed l : in.resolved().listing()) {
      List<Components.Shipped> held = l.components().stream().filter(shipped::containsKey).map(shipped::get).toList();
      listed.addAll(l.components());
      if (!held.isEmpty()) {
        sections.get(l.section()).add(new Row(l, held));
      }
    }
    List<String> unlisted = shipped.keySet().stream().filter(name -> !listed.contains(name)).toList();
    if (!unlisted.isEmpty()) {
      errors.add("The listing of components.json has no row for these components; add each to the row of its section:"
          + "\n  " + String.join("\n  ", unlisted));
    }
    return sections;
  }

  // ---------------------------------------------------------------------------------------------------------------
  // FRAGPIPE-GUI-THIRD-PARTY.md

  private static String guiLibraries(Input in, List<Bundled.Item> runtime, Map<Library, String> licensed) {
    List<String> lines = new ArrayList<>();
    title(lines, "FragPipe-GUI Libraries and Licenses", in);
    lines.addAll(wrap("The license texts are in `" + LicenseTexts.FOLDER + "/`; the copyright lines and notices of the"
        + " Java libraries, and of what their jars bundle, are in `" + Licenses.LIBRARY_LIST + "`."));

    if (!runtime.isEmpty()) {
      heading(lines, "## Runtime");
      lines.addAll(table(List.of("Name", "Version", "License", "Source"), runtime.stream()
          .map(item -> List.of(item.name(), nullToEmpty(item.version()), item.license(), nullToEmpty(item.source())))
          .toList()));
    }

    List<Library> byFolder = licensed.keySet().stream()
        .sorted(Comparator.comparing(Library::folder, String.CASE_INSENSITIVE_ORDER)).toList();
    if (!licensed.isEmpty()) {
      heading(lines, "## Java libraries in lib/");
      lines.addAll(table(List.of("Library", "Version", "License"),
          byFolder.stream().map(l -> List.of(l.folder(), l.version(), licensed.get(l))).toList()));
    }

    if (!in.fragpipeParts().isEmpty()) {
      heading(lines, "## Works of others in FragPipe-GUI");
      lines.addAll(table(List.of("Work", "License"), in.fragpipeParts().entrySet().stream()
          .map(e -> List.of(e.getKey(), e.getValue())).toList()));
    }

    // where the source code is of what comes only under copyleft licenses: the runtime, a library by its own license,
    // and the code of others under such licenses that a library holds
    List<String> offers = new ArrayList<>();
    runtime.stream().filter(item -> LicenseTexts.needsSourceOffer(item.license()))
        .forEach(item -> offers.addAll(offer(item.name(), item.version(), item.source())));
    for (Library l : byFolder) {
      if (LicenseTexts.needsSourceOffer(in.libraryLicenses().own(l))) {
        offers.addAll(offer(l.folder(), l.version(), sourcesJar(l)));
      }
      in.libraryLicenses().sources(l).forEach(s -> offers.addAll(note(l.folder() + " " + l.version() + ", ", s)));
    }
    if (!offers.isEmpty()) {
      heading(lines, "## Source code");
      lines.addAll(wrap("The source code of each, of the version in this package, is at the place named after it."));
      lines.add("");
      lines.addAll(offers);
    }
    return joined(lines);
  }

  /** The URL of {@code library}'s sources jar in Maven Central. */
  static String sourcesJar(Library library) {
    String[] groupAndArtifact = library.name().split(":", 2);
    return MAVEN_CENTRAL + groupAndArtifact[0].replace('.', '/') + "/" + groupAndArtifact[1] + "/" + library.version()
        + "/" + groupAndArtifact[1] + "-" + library.version() + "-sources.jar";
  }

  /** An item of the source code list: "name version: where the source code is". */
  private static List<String> offer(String name, String version, String url) {
    return hanging("- " + name + (version == null || version.isEmpty() ? "" : " " + version) + ": ", "  ",
        List.of(url == null || url.isEmpty() ? "not recorded" : url));
  }

  /**
   * A place of source code as an item of a Markdown list, after {@code label}, wrapped; its * and &lt; are escaped, so
   * that they stay text.
   */
  private static List<String> note(String label, String note) {
    return hanging("- " + label, "  ", words(note.replace("*", "\\*").replace("<", "\\<")));
  }

  // ---------------------------------------------------------------------------------------------------------------
  // helpers

  private static String joined(List<String> lines) {
    return lines.stream().map(String::stripTrailing).collect(Collectors.joining("\n")) + "\n";
  }

  /** The title of a file, as its first-level heading, and its Release line. */
  private static void title(List<String> lines, String title, Input in) {
    lines.addAll(List.of("# " + title, "", release(in), ""));
  }

  /** A Markdown heading ({@code ## ...}), with a blank line before and after it. */
  private static void heading(List<String> lines, String heading) {
    if (!lines.isEmpty() && !lines.get(lines.size() - 1).isEmpty()) {
      lines.add("");
    }
    lines.addAll(List.of(heading, ""));
  }

  /**
   * The Java libraries of lib/ that components.json does not pin, sorted by name, each with the SPDX expression of what
   * its jar holds (see {@link LibraryLicenses}); adds to {@code errors} those whose license is not known, those whose
   * entry of LibraryLicenses names code they bundle under a license that asks for its source code but not where it is
   * (when the list names no sources jar of theirs), and the entries of LibraryLicenses for no jar of lib/.
   */
  private static Map<Library, String> libraries(Input in, List<String> errors) {
    List<String> pinned = in.resolved().shipped().stream().filter(c -> "library".equals(c.category()))
        .map(Components.Shipped::name).toList();
    List<Library> libraries = in.libraries().stream().filter(l -> !pinned.contains(l.name()))
        .sorted(Comparator.comparing(Library::name)).toList();
    LibraryLicenses entries = in.libraryLicenses();
    Map<Library, String> licensed = new LinkedHashMap<>();
    List<String> unknown = new ArrayList<>();
    for (Library l : libraries) {
      if (!l.maven()) {
        unknown.add(l.name() + " " + l.version() + ": a jar that is no Maven module, so nothing names its license");
        continue;
      }
      try {
        licensed.put(l, entries.expression(l));
      } catch (IllegalArgumentException e) {
        unknown.add(e.getMessage());
      }
    }
    if (!unknown.isEmpty()) {
      errors.add("The licenses of these Java libraries of lib/ are not known; name their SPDX ids in PomLicenses:\n  "
          + String.join("\n  ", unknown));
    }
    List<String> unsourced = licensed.keySet().stream().filter(l -> entries.bundles(l) != null
        && LicenseTexts.needsSourceOffer(entries.bundles(l)) && !LicenseTexts.needsSourceOffer(entries.own(l))
        && entries.sources(l).isEmpty()).map(l -> l.name() + " " + l.version()).toList();
    if (!unsourced.isEmpty()) {
      errors.add("LibraryLicenses names code that these Java libraries of lib/ hold under licenses that ask for its"
          + " source code, but not where that is; give it in the entry's sources:\n  "
          + String.join("\n  ", unsourced));
    }
    List<String> stale = entries.stale(libraries);
    if (!stale.isEmpty()) {
      errors.add("LibraryLicenses has entries for these Java libraries, but lib/ holds another version of each, or"
          + " none; look at the jar that lib/ holds, then update or remove the entry:\n  "
          + String.join("\n  ", stale));
    }
    return licensed;
  }

  /**
   * The component's source, at its pinned commit when it is on GitHub and one is pinned; empty when only its owners
   * can open the repository, or none is recorded.
   */
  static String sourceAt(Components.Shipped c) {
    Components.Source source = c.source();
    if (source.url() == null || !source.isPublic()) {
      return "";
    }
    if (source.commit() != null && source.url().startsWith("https://github.com/")) {
      return source.url().replaceFirst("/+$", "") + "/tree/" + source.commit();
    }
    return source.url();
  }

  private static String nullToEmpty(String s) {
    return s == null ? "" : s;
  }

  /** The words of {@code text}. */
  private static List<String> words(String text) {
    return List.of(text.strip().split("\\s+"));
  }

  /**
   * {@code text} wrapped to {@link #WIDTH} after {@code prefix}, its other lines indented as far as the prefix; a word
   * longer than the room left (a URL) stays whole.
   */
  static List<String> hanging(String prefix, String text) {
    return hanging(prefix, " ".repeat(prefix.length()), words(text));
  }

  /**
   * {@code words} wrapped to {@link #WIDTH} after {@code prefix}, its other lines after {@code indent}, one space
   * between them; a word longer than the room left (a URL) stays whole.
   */
  static List<String> hanging(String prefix, String indent, List<String> words) {
    return fill(prefix, indent, words, WIDTH);
  }

  private static List<String> fill(String prefix, String indent, List<String> words, int width) {
    List<String> lines = new ArrayList<>();
    StringBuilder line = new StringBuilder(prefix);
    boolean empty = true;
    for (String word : words) {
      if (!empty && line.length() + 1 + word.length() > width) {
        lines.add(line.toString());
        line.setLength(0);
        line.append(indent);
        empty = true;
      }
      line.append(empty ? "" : " ").append(word);
      empty = false;
    }
    lines.add(line.toString());
    return lines;
  }

  /** {@code text}'s paragraphs (separated by blank lines), each wrapped to {@link #WIDTH}. */
  static List<String> wrap(String text) {
    List<String> lines = new ArrayList<>();
    String[] paragraphs = text.replace("\r\n", "\n").strip().split("\n\\s*\n");
    for (int p = 0; p < paragraphs.length; p++) {
      if (p > 0) {
        lines.add("");
      }
      lines.addAll(hanging("", "", words(paragraphs[p])));
    }
    return lines;
  }

  /**
   * A Markdown table: the header row, the delimiter row, then a row for each of {@code rows}. Each column but the last
   * is padded to its widest cell, so that the text lines up where it is read as it is; the last, a URL mostly, is not.
   * A cell's | and < are escaped, so that they stay text.
   */
  static List<String> table(List<String> header, List<List<String>> rows) {
    int columns = header.size();
    List<List<String>> all = new ArrayList<>();
    all.add(header.stream().map(MasterLicense::cell).toList());
    rows.forEach(row -> all.add(row.stream().map(MasterLicense::cell).toList()));
    int[] widths = new int[columns];
    for (List<String> row : all) {
      for (int i = 0; i < columns; i++) {
        widths[i] = Math.max(Math.max(widths[i], 3), row.get(i).length());
      }
    }
    List<String> lines = new ArrayList<>();
    lines.add(tableRow(all.get(0), widths));
    List<String> delimiter = new ArrayList<>();
    for (int i = 0; i < columns; i++) {
      delimiter.add("-".repeat(i < columns - 1 ? widths[i] : Math.max(3, all.get(0).get(i).length())));
    }
    lines.add(tableRow(delimiter, widths));
    all.subList(1, all.size()).forEach(row -> lines.add(tableRow(row, widths)));
    return lines;
  }

  private static String tableRow(List<String> cells, int[] widths) {
    StringBuilder line = new StringBuilder("|");
    for (int i = 0; i < cells.size(); i++) {
      String cell = cells.get(i);
      line.append(' ').append(i < cells.size() - 1 ? cell + " ".repeat(widths[i] - cell.length()) : cell)
          .append(" |");
    }
    return line.toString();
  }

  private static String cell(String text) {
    return text.strip().replace("|", "\\|").replace("<", "\\<");
  }
}
