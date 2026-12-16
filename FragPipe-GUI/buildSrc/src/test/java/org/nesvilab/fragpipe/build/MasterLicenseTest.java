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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertThrows;
import static org.junit.Assert.assertTrue;

import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.LocalDate;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.TreeSet;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;

/**
 * FRAGPIPE-COMPONENTS-AND-LICENSES.md lists FragPipe-GUI and the components in the sections of the listing of
 * components.json, the rows of the data with the external applications, but not the data of bundled.json;
 * FRAGPIPE-GUI-THIRD-PARTY.md the runtime, the Java libraries and the works of others in FragPipe-GUI, with
 * where the source code is of what asks for it. Neither prints FragPipe's notes or notices; license-texts/ holds the
 * text of every license they name, of those of the data, and of the standard texts left out of the license files.
 */
public class MasterLicenseTest {

  private static final String MANIFEST = "{\"schema\": 1, \"store\": \"https://github.com/Nesvilab/FragPipe-tools\","
      + " \"components\": ["
      + "{\"name\": \"msbooster\", \"category\": \"supporting\", \"version\": \"1.7.1\", \"license\": \"Apache-2.0\","
      + " \"source\": {\"url\": \"https://github.com/Nesvilab/MSBooster\", \"commit\": \"abc123\"},"
      + " \"assets\": {\"any\": {\"name\": \"msbooster-1.7.1.zip\", \"sha256\": \"cc\"}}},"
      + "{\"name\": \"msfragger\", \"category\": \"engines\", \"version\": \"4.5\","
      + " \"license\": \"LicenseRef-MSFragger-Suite-Academic\", \"notes\": \"Closed source.\","
      + " \"source\": {\"url\": \"https://github.com/Nesvilab/MSFragger-source\", \"commit\": \"fff\","
      + " \"public\": false},"
      + " \"editions\": {\"academic\": {\"assets\": {\"any\": {\"name\": \"m.zip\", \"sha256\": \"m1\"}}},"
      + " \"commercial\": {\"license\": \"LicenseRef-MSFragger-Commercial\","
      + " \"assets\": {\"any\": {\"name\": \"mc.zip\", \"sha256\": \"m2\"}}}}},"
      + "{\"name\": \"msfragger-models\", \"category\": \"engines\", \"version\": \"2026\","
      + " \"license\": \"LicenseRef-MSFragger-Suite-Academic\", \"dest\": \"tools/engines/msfragger/models\","
      + " \"source\": {\"url\": \"https://github.com/Nesvilab/MSFragger-source\", \"public\": false},"
      + " \"editions\": {\"commercial\": {\"license\": \"LicenseRef-Nesvilab\"}},"
      + " \"assets\": {\"any\": {\"name\": \"models.zip\", \"sha256\": \"mm\"}}},"
      + "{\"name\": \"fragviz\", \"category\": \"supporting\", \"version\": \"0.5\","
      + " \"license\": \"LicenseRef-FragPipe-Supporting-Tools-Binary\","
      + " \"source\": {\"url\": \"https://github.com/Nesvilab/FragViz\", \"public\": false},"
      + " \"assets\": {\"any\": {\"name\": \"fragviz.zip\", \"sha256\": \"fv\"}}},"
      + "{\"name\": \"philosopher\", \"category\": \"supporting\", \"version\": \"5.1\", \"license\": \"GPL-3.0-only\","
      + " \"source\": {\"url\": \"https://github.com/Nesvilab/philosopher\", \"commit\": \"def456\"},"
      + " \"assets\": {\"linux\": {\"name\": \"p.zip\", \"sha256\": \"p1\"}}},"
      + "{\"name\": \"percolator\", \"category\": \"third-party\", \"version\": \"3.7.1\","
      + " \"license\": \"Apache-2.0 AND MIT\", \"source\": {\"url\": \"https://github.com/percolator/percolator\"},"
      + " \"assets\": {\"linux\": {\"name\": \"perc.zip\", \"sha256\": \"q1\"}}},"
      + "{\"name\": \"taxonomy\", \"category\": \"supporting\", \"version\": \"2024\","
      + " \"license\": \"LicenseRef-Public-Domain\", \"notes\": \"From NCBI.\","
      + " \"source\": {\"url\": \"https://ftp.ncbi.nlm.nih.gov/\"},"
      + " \"assets\": {\"any\": {\"name\": \"t.zip\", \"sha256\": \"t1\"}}}],"
      + " \"listing\": ["
      + "{\"section\": \"engines\", \"name\": \"MSFragger (including Models)\","
      + " \"components\": [\"msfragger\", \"msfragger-models\"]},"
      + "{\"section\": \"supporting-closed\", \"name\": \"FragViz\", \"components\": [\"fragviz\"]},"
      + "{\"section\": \"supporting-open\", \"name\": \"Philosopher\", \"components\": [\"philosopher\"]},"
      + "{\"section\": \"supporting-open\", \"name\": \"MSBooster\", \"components\": [\"msbooster\"]},"
      + "{\"section\": \"external\", \"name\": \"Percolator\", \"components\": [\"percolator\"],"
      + " \"url\": \"https://percolator.ms/\"},"
      + "{\"section\": \"data\", \"name\": \"Taxonomy\", \"components\": [\"taxonomy\"]}]}";

  private static final MasterLicense.Application FRAGPIPE = new MasterLicense.Application("FragPipe", "25.0",
      "https://github.com/Nesvilab/FragPipe");

  private static final LocalDate DAY = LocalDate.of(2026, 11, 23);

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private LicenseTexts texts;

  @Before
  public void setUp() throws IOException {
    Path dir = tmp.newFolder("license-texts").toPath();
    for (String id : List.of("Apache-2.0", "MIT", "GPL-2.0", "GPL-3.0", "LGPL-2.1", "EPL-1.0", "CC-BY-4.0", "CDDL-1.0",
        "MPL-2.0", "BSD-2-Clause", "BSD-3-Clause", "GCC-exception-3.1", "LicenseRef-Data", "LicenseRef-Public-Domain",
        "LicenseRef-MSFragger-Suite-Academic", "LicenseRef-MSFragger-Commercial",
        "LicenseRef-FragPipe-Supporting-Tools-Binary", "LicenseRef-Nesvilab", "LicenseRef-Runtime")) {
      Files.writeString(dir.resolve(id + ".txt"), "Text of " + id + ".\n");
    }
    Files.writeString(dir.resolve("LicenseRef-Runtime-Alias.txt"), "same as LicenseRef-Runtime\n");
    texts = new LicenseTexts(dir);
  }

  private static Components.Resolved resolved(String manifest, Platform platform, Edition edition) {
    return Components.parse(manifest).resolve(platform, edition);
  }

  private static MasterLicense.Input input(Edition edition, List<MasterLicense.Library> libraries,
      List<Bundled.Item> bundled) {
    return input(edition, libraries, bundled, LibraryLicenses.NONE);
  }

  private static MasterLicense.Input input(Edition edition, List<MasterLicense.Library> libraries,
      List<Bundled.Item> bundled, LibraryLicenses libraryLicenses) {
    return new MasterLicense.Input(FRAGPIPE, DAY, resolved(MANIFEST, Platform.LINUX, edition), libraries, bundled,
        Map.of("Icons of an icon set", "CC-BY-4.0"), libraryLicenses);
  }

  private static final MasterLicense.Library GSON = new MasterLicense.Library("com.google.code.gson:gson", "2.13.1",
      List.of("Apache-2.0"), "https://github.com/google/gson");
  private static final MasterLicense.Library LOGBACK = new MasterLicense.Library("ch.qos.logback:logback-core",
      "1.5.32", List.of("Eclipse Public License - v 1.0", "GNU Lesser General Public License"),
      "http://logback.qos.ch");

  private static final Bundled.Item UNIPROT = new Bundled.Item("UniProtKB sequences", "data", List.of("linux"),
      "databases/db.fasta", null, "CC-BY-4.0", "https://www.uniprot.org/", null, List.of());
  private static final Bundled.Item NUORF = new Bundled.Item("nuORFdb sequences", "data", List.of("linux"),
      "databases/db.fasta", null, "NOASSERTION", null, null, List.of("No terms were found."));
  private static final Bundled.Item JRE = new Bundled.Item("OpenJDK runtime", "runtime", List.of("linux"), "jre/",
      "17.0.19", "GPL-2.0-only", "https://github.com/openjdk/jdk17u", null, List.of("Its texts are in jre/legal."));
  private static final Bundled.Item LAUNCHER = new Bundled.Item("Launcher", "runtime", List.of("linux"),
      "bin/fragpipe", null, "LicenseRef-Runtime-Alias", null, null, List.of());

  // FRAGPIPE-COMPONENTS-AND-LICENSES.md

  /**
   * The sections of the listing, the rows of the data with the external applications, then where the libraries are
   * listed; not the data of bundled.json, nor any notes.
   */
  @Test
  public void componentsFileListsTheSectionsOfTheListing() {
    String text = MasterLicense.write(input(Edition.ACADEMIC, List.of(GSON), List.of(UNIPROT, NUORF)), texts)
        .components();

    assertTrue(text, text.startsWith("# FragPipe Components, Licenses, and Notices\n\n"
        + "Release: FragPipe 25.0, 2026-11-23 (Linux package, academic edition)\n\n"
        + "Each component comes under the license named for it; the license texts are in `license-texts/`.\n\n"
        + "FragPipe-GUI and the components in sections 2 and 3 are Copyright (C) The Regents of the University\n"
        + "of Michigan, apart from works of others that a component includes under their own notices.\n\n"
        + "## 1. FragPipe-GUI\n"));
    List<String> headings = text.lines().filter(line -> line.matches("## \\d\\. .*")).toList();
    assertEquals(List.of("## 1. FragPipe-GUI", "## 2. Principal Analysis Engines", "## 3. Supporting Components",
        "## 4. External Applications and Data", "## 5. Supporting Libraries and Dependencies"), headings);
    assertEquals("| Component    | Source status | License          | Project / Source |\n"
        + "| ------------ | ------------- | ---------------- | ---------------- |\n"
        + "| FragPipe-GUI | Open source   | GPL-3.0-or-later | https://github.com/Nesvilab/FragPipe |\n",
        section(text, "## 1. FragPipe-GUI"));

    String engines = section(text, "## 2. Principal Analysis Engines");
    assertTrue(engines, engines.contains("(`license-texts/LicenseRef-MSFragger-Suite-Academic.txt`), which defines"));
    // closed-source rows link to nothing, so a table of them only has no column of links
    assertTrue(engines, hasRow(engines, "MSFragger (including Models)", "Closed source", "Academic License"));
    assertTrue(engines, hasRow(engines, "Component", "Source status", "License / Use"));

    String closed = section(text, "### 3.1 Closed-source supporting components");
    assertTrue(closed, closed.contains("`license-texts/LicenseRef-FragPipe-Supporting-Tools-Binary.txt`"));
    assertTrue(closed, hasRow(closed, "FragViz", "Supporting Tools Binary License"));
    assertTrue(closed, hasRow(closed, "Component", "License"));
    // the open-source rows in the listing's order, with their SPDX licenses
    String open = section(text, "### 3.2 Open-source components developed or maintained as part of the FragPipe"
        + " ecosystem");
    assertTrue(open, hasRow(open, "Philosopher", "GPL-3.0-only", "https://github.com/Nesvilab/philosopher")
        && hasRow(open, "MSBooster", "Apache-2.0", "https://github.com/Nesvilab/MSBooster")
        && open.indexOf("| Philosopher") < open.indexOf("| MSBooster"));

    String external = section(text, "## 4. External Applications and Data");
    assertTrue(external, hasRow(external, "Percolator", "Apache-2.0 AND MIT", "https://percolator.ms/"));
    // the listing's row of the data, after the external applications: the file has no section for data
    assertTrue(external, hasRow(external, "Taxonomy", "LicenseRef-Public-Domain", "https://ftp.ncbi.nlm.nih.gov/")
        && external.indexOf("| Percolator") < external.indexOf("| Taxonomy"));

    String libraries = section(text, "## 5. Supporting Libraries and Dependencies");
    // where the lists of the GUI's libraries and of each component's third-party software are
    assertTrue(libraries, libraries.contains(MasterLicense.GUI_LIBRARIES_FILE)
        && libraries.replace('\n', ' ').contains("its folder in `tools/`")
        && libraries.contains("`lib/THIRD-PARTY-LICENSES.txt`"));
    // the package adds no licenses/ folder in a tool's folder: what it adds is in the tool's folder itself
    assertFalse(libraries, libraries.contains("`licenses`"));
    // the libraries are in the other files; neither the data of bundled.json nor any notes are here
    assertFalse(text, text.contains("gson"));
    for (String absent : List.of("UniProtKB", "nuORFdb", "Data and Reference", "Notes", "Closed source.",
        "From NCBI.", "No terms were found.", "In this package")) {
      assertFalse(absent + "\n" + text, text.contains(absent));
    }
  }

  /**
   * The licenses of the data of bundled.json have their texts in license-texts/, as the files that come with the data
   * refer to them, though no list names them; that of the listing's row of the data is named with the external
   * applications.
   */
  @Test
  public void textsOfTheLicensesOfTheDataAreWrittenThoughNoListNamesThem() {
    Bundled.Item data = new Bundled.Item("Reference data", "data", List.of("linux"), "resources/data/", null,
        "LicenseRef-Data", null, null, List.of("From somewhere."));

    MasterLicense.Result result = MasterLicense.write(input(Edition.ACADEMIC, List.of(), List.of(data)), texts);

    assertEquals("Text of LicenseRef-Data.\n", result.texts().get("LicenseRef-Data"));
    assertEquals("Text of LicenseRef-Public-Domain.\n", result.texts().get("LicenseRef-Public-Domain"));
    for (String list : List.of(result.components(), result.guiLibraries())) {
      assertFalse(list, list.contains("LicenseRef-Data") || list.contains("Reference data"));
    }
    assertTrue(result.components(), result.components().contains("| Taxonomy"));
  }

  /** A closed-source row links to nothing, even with a page of its own; an open-source row's own page is its link. */
  @Test
  public void onlyOpenSourceRowsHaveLinks() {
    String manifest = MANIFEST.replace("\"name\": \"FragViz\", \"components\": [\"fragviz\"]}",
            "\"name\": \"FragViz\", \"components\": [\"fragviz\"], \"url\": \"https://fragviz.example.org/\"}")
        .replace("\"components\": [\"msfragger\", \"msfragger-models\"]}",
            "\"components\": [\"msfragger\", \"msfragger-models\"], \"url\": \"https://msfragger.example.org/\"}");
    MasterLicense.Input in = new MasterLicense.Input(FRAGPIPE, DAY, resolved(manifest, Platform.LINUX,
        Edition.ACADEMIC), List.of(), List.of(), Map.of());

    String text = MasterLicense.write(in, texts).components();

    assertTrue(text, hasRow(section(text, "## 2. Principal Analysis Engines"), "MSFragger (including Models)",
        "Closed source", "Academic License"));
    assertTrue(text, hasRow(section(text, "### 3.1 Closed-source supporting components"), "FragViz",
        "Supporting Tools Binary License"));
    assertFalse(text, text.contains("example.org"));
    assertTrue(text, hasRow(section(text, "## 4. External Applications and Data"), "Percolator", "Apache-2.0 AND MIT",
        "https://percolator.ms/"));
  }

  /** A table with an open-source row keeps its column of links; its closed-source rows' cells there are empty. */
  @Test
  public void tableWithAnOpenSourceRowKeepsItsLinks() {
    String manifest = MANIFEST.replace("\"commit\": \"fff\", \"public\": false}", "\"commit\": \"fff\"}")
        .replace("{\"url\": \"https://github.com/Nesvilab/MSFragger-source\", \"public\": false}",
            "{\"url\": \"https://github.com/Nesvilab/MSFragger-source\"}");
    MasterLicense.Input in = new MasterLicense.Input(FRAGPIPE, DAY, resolved(manifest, Platform.LINUX,
        Edition.ACADEMIC), List.of(), List.of(), Map.of());

    String engines = section(MasterLicense.write(in, texts).components(), "## 2. Principal Analysis Engines");

    assertTrue(engines, hasRow(engines, "Component", "Source status", "License / Use", "Project / Information"));
    assertTrue(engines, hasRow(engines, "MSFragger (including Models)", "Open source", "Academic License",
        "https://github.com/Nesvilab/MSFragger-source"));
  }

  /**
   * The commercial package names the commercial licenses; a row whose components come under different ones names each
   * with its components.
   */
  @Test
  public void commercialEditionNamesItsLicenses() {
    MasterLicense.Result result = MasterLicense.write(input(Edition.COMMERCIAL, List.of(), List.of()), texts);

    String engines = section(result.components(), "## 2. Principal Analysis Engines");
    assertTrue(engines, engines.startsWith("Users of the commercial edition may use these components under their"
        + " commercial license agreement\nwith Fragmatics LLC.\n\n"));
    assertTrue(engines, hasRow(engines, "MSFragger (including Models)", "Closed source",
        "Commercial License (msfragger) and LicenseRef-Nesvilab (msfragger-models)"));
    // the texts of the commercial licenses, which the rows name in words
    assertTrue(engines, engines.replaceAll("\\s+", " ").contains("Their commercial license is described in"
        + " `license-texts/LicenseRef-MSFragger-Commercial.txt`."));
    // no component of the commercial edition is under an academic-use license
    assertFalse(result.components(), result.components().contains("Academic-use restrictions"));
    assertTrue(result.texts().containsKey("LicenseRef-MSFragger-Commercial"));
    assertFalse(result.texts().containsKey("LicenseRef-MSFragger-Suite-Academic"));
  }

  @Test
  public void componentWithoutARowFails() {
    String manifest = MANIFEST.replace("{\"section\": \"external\", \"name\": \"Percolator\", \"components\":"
        + " [\"percolator\"], \"url\": \"https://percolator.ms/\"},", "");
    MasterLicense.Input in = new MasterLicense.Input(FRAGPIPE, DAY, resolved(manifest, Platform.LINUX,
        Edition.ACADEMIC), List.of(), List.of(), Map.of());

    IllegalStateException e = assertThrows(IllegalStateException.class, () -> MasterLicense.write(in, texts));

    assertEquals("The listing of components.json has no row for these components; add each to the row of its"
        + " section:\n  percolator", e.getMessage());
  }

  /**
   * Every license named has its file in license-texts/ by its id; GPL-3.0-only and -or-later take GPL-3.0's text, which
   * is there once, as GPL-3.0.txt, and their files point to it. That text, FragPipe's own license, which COPYING at the
   * top of the package holds, is a line that points to COPYING.
   */
  @Test
  public void everyLicenseNamedHasItsText() {
    MasterLicense.Result result = MasterLicense.write(input(Edition.ACADEMIC, List.of(GSON), List.of()), texts);

    assertEquals(List.of("Apache-2.0", "CC-BY-4.0", "GPL-3.0", "GPL-3.0-only", "GPL-3.0-or-later",
        "LicenseRef-FragPipe-Supporting-Tools-Binary", "LicenseRef-MSFragger-Suite-Academic",
        "LicenseRef-Public-Domain", "MIT"),
        List.copyOf(result.texts().keySet()));
    assertEquals("Same as COPYING at the top of FragPipe.\n", result.texts().get("GPL-3.0"));
    assertEquals("Text of MIT.\n", result.texts().get("MIT"));
    assertEquals("same as GPL-3.0\n", result.texts().get("GPL-3.0-or-later"));
  }

  @Test
  public void plainNamesOfTheComponentsLicenses() {
    assertEquals("Academic License", MasterLicense.plainName("LicenseRef-MSFragger-Suite-Academic"));
    assertEquals("Commercial License", MasterLicense.plainName("LicenseRef-FragDIA-Commercial"));
    assertEquals("Supporting Tools Binary License",
        MasterLicense.plainName("LicenseRef-FragPipe-Supporting-Tools-Binary"));
    assertEquals("Apache-2.0 AND MIT", MasterLicense.plainName("Apache-2.0 AND MIT"));
  }

  /** A library that components.json pins (batmass-io) is a component, not one of FragPipe-GUI's libraries. */
  @Test
  public void pinnedLibraryIsAComponent() {
    String manifest = MANIFEST.replaceFirst("\"components\": \\[", "\"components\": [{\"name\": \"batmass-io\","
        + " \"category\": \"library\", \"version\": \"1.38.0\","
        + " \"license\": \"LicenseRef-FragPipe-Supporting-Tools-Binary\","
        + " \"assets\": {\"any\": {\"name\": \"batmass-io-1.38.0.zip\", \"sha256\": \"dd\"}}},")
        .replace("\"listing\": [", "\"listing\": [{\"section\": \"supporting-closed\", \"name\": \"Batmass-IO\","
            + " \"components\": [\"batmass-io\"]},");
    MasterLicense.Input in = new MasterLicense.Input(FRAGPIPE, DAY, resolved(manifest, Platform.LINUX,
        Edition.ACADEMIC), List.of(GSON, MasterLicense.Library.ofJar("batmass-io-1.38.0.jar")), List.of(), Map.of(),
        LibraryLicenses.NONE);

    MasterLicense.Result result = MasterLicense.write(in, texts);

    assertTrue(result.components(), result.components().contains("\n| Batmass-IO | Supporting Tools Binary License"
        + " |"));
    assertFalse(result.guiLibraries(), result.guiLibraries().contains("batmass"));
  }

  // FRAGPIPE-GUI-THIRD-PARTY.md

  @Test
  public void guiLibrariesListTheRuntimeAndTheJavaLibraries() {
    MasterLicense.Result result = MasterLicense.write(input(Edition.ACADEMIC, List.of(GSON, LOGBACK),
        List.of(JRE, LAUNCHER, UNIPROT)), texts);
    String text = result.guiLibraries();

    assertTrue(text, text.startsWith("# FragPipe-GUI Libraries and Licenses\n\n"
        + "Release: FragPipe 25.0, 2026-11-23 (Linux package, academic edition)\n\n"
        + "The license texts are in `license-texts/`; the copyright lines and notices of the Java libraries,\n"
        + "and of what their jars bundle, are in `lib/THIRD-PARTY-LICENSES.txt`.\n\n## Runtime\n"));
    assertEquals("| Name            | Version | License                  | Source |\n"
        + "| --------------- | ------- | ------------------------ | ------ |\n"
        + "| OpenJDK runtime | 17.0.19 | GPL-2.0-only             | https://github.com/openjdk/jdk17u |\n"
        + "| Launcher        |         | LicenseRef-Runtime-Alias |  |\n", section(text, "## Runtime"));
    assertEquals("| Library      | Version | License |\n"
        + "| ------------ | ------- | ------- |\n"
        + "| gson         | 2.13.1  | Apache-2.0 |\n"
        + "| logback-core | 1.5.32  | EPL-1.0 OR LGPL-2.1-only |\n", section(text, "## Java libraries in lib/"));
    assertEquals("| Work                 | License |\n"
        + "| -------------------- | ------- |\n"
        + "| Icons of an icon set | CC-BY-4.0 |\n", section(text, "## Works of others in FragPipe-GUI"));
    // the runtime's notes are not printed, nor where in the package it is
    assertFalse(text, text.contains("## Notes") || text.contains("jre/legal") || text.contains("In this package")
        || text.contains("## Notices"));
    // where the source code is of what comes under a copyleft license: the runtime's, and a library's sources jar;
    // not of gson (Apache-2.0)
    assertEquals("The source code of each, of the version in this package, is at the place named after it.\n\n"
        + "- OpenJDK runtime 17.0.19: https://github.com/openjdk/jdk17u\n"
        + "- logback-core 1.5.32: https://repo1.maven.org/maven2/ch/qos/logback/logback-core/1.5.32/"
        + "logback-core-1.5.32-sources.jar\n", section(text, "## Source code"));
    String source = section(text, "## Source code");
    assertFalse(source, source.contains("gson"));
    assertFalse(text, text.contains("Text of"));
    assertFalse(text, text.contains("UniProtKB"));
    assertFalse(text, text.contains("msfragger"));
    assertEquals("Text of LicenseRef-Runtime.\n", result.texts().get("LicenseRef-Runtime"));
    assertEquals("same as LicenseRef-Runtime\n", result.texts().get("LicenseRef-Runtime-Alias"));
    assertEquals("Text of LGPL-2.1.\n", result.texts().get("LGPL-2.1"));
    assertEquals("same as LGPL-2.1\n", result.texts().get("LGPL-2.1-only"));
  }

  /** Every Java library has a row, sorted by name. */
  @Test
  public void everyLibraryHasARowSortedByName() {
    List<MasterLicense.Library> libraries = new ArrayList<>();
    for (int i = 39; i >= 10; i--) {
      libraries.add(new MasterLicense.Library("com.example:lib-" + i, "1.0." + i, List.of("Apache-2.0"), null));
    }

    List<String> rows = section(guiLibraries(input(Edition.ACADEMIC, libraries, List.of())),
        "## Java libraries in lib/").lines().toList();

    assertEquals(32, rows.size());
    for (int i = 10; i < 40; i++) {
      assertEquals("| lib-" + i + "  | 1.0." + i + "  | Apache-2.0 |", rows.get(i - 8));
    }
  }

  /**
   * LibraryLicenses gives a library the license its POM should name in place of the POM's, and joins with AND onto it
   * the licenses of the code its jar bundles, and where the source code is of the code it bundles is printed under
   * Source code; its notes are not printed, and the notices of that code are in lib/THIRD-PARTY-LICENSES.txt, not here.
   * Whether a library's own source code is named is decided by its own license.
   */
  @Test
  public void libraryLicensesCorrectThePomAndAddWhatTheJarBundles() {
    LibraryLicenses entries = new LibraryLicenses(List.of(
        new LibraryLicenses.Entry("com.google.code.gson:gson", "2.13.1", null, "MIT AND MPL-2.0",
            List.of("It holds MIT and MPL code; Some of it is Copyright <c> 2001 Someone."),
            List.of("the MPL code it holds: https://example.org/mpl")),
        new LibraryLicenses.Entry("ch.qos.logback:logback-core", "1.5.32", "EPL-1.0", "CC-BY-4.0 AND MIT",
            List.of("Its POM names the wrong license."))));

    MasterLicense.Result result = MasterLicense.write(input(Edition.ACADEMIC, List.of(LOGBACK, GSON), List.of(),
        entries), texts);

    String java = section(result.guiLibraries(), "## Java libraries in lib/");
    assertTrue(java, hasRow(java, "gson", "2.13.1", "Apache-2.0 AND MIT AND MPL-2.0")
        && hasRow(java, "logback-core", "1.5.32", "EPL-1.0 AND CC-BY-4.0 AND MIT"));
    assertTrue(result.texts().containsKey("CC-BY-4.0") && result.texts().containsKey("EPL-1.0")
        && result.texts().containsKey("MPL-2.0"));
    assertFalse(result.guiLibraries(), result.guiLibraries().contains("It holds")
        || result.guiLibraries().contains("Its POM names") || result.guiLibraries().contains("Copyright")
        || result.guiLibraries().contains("## Notices"));
    // gson's own license is Apache-2.0, though the code it bundles is not; logback-core's own is EPL-1.0
    String source = section(result.guiLibraries(), "## Source code");
    assertTrue(source, source.contains("\n- gson 2.13.1, the MPL code it holds: https://example.org/mpl\n"));
    assertTrue(source, source.contains("\n- logback-core 1.5.32: https://repo1.maven.org/maven2/ch/qos/logback/"));
    assertFalse(source, source.contains(MasterLicense.sourcesJar(GSON)));
  }

  /**
   * The source code section names a library under the CDDL by its sources jar in Maven Central, and none under a choice
   * of which one asks for no source code (Apache-2.0 OR EPL-1.0).
   */
  @Test
  public void sourceCodeIsNamedOnlyWhereEveryChoiceAsksForIt() {
    MasterLicense.Library jsr311 = new MasterLicense.Library("javax.ws.rs:jsr311-api", "1.1.1",
        List.of("CDDL License"), null);
    MasterLicense.Library jetty = new MasterLicense.Library("org.eclipse.jetty:jetty-util", "9.4.57.v20241219",
        List.of("Apache Software License - Version 2.0", "Eclipse Public License - Version 1.0"), null);
    LibraryLicenses cddl = new LibraryLicenses(List.of(
        new LibraryLicenses.Entry("javax.ws.rs:jsr311-api", "1.1.1", "CDDL-1.0", null, List.of())));

    String text = guiLibraries(input(Edition.ACADEMIC, List.of(jsr311, jetty), List.of(), cddl));

    assertEquals("https://repo1.maven.org/maven2/javax/ws/rs/jsr311-api/1.1.1/jsr311-api-1.1.1-sources.jar",
        MasterLicense.sourcesJar(jsr311));
    String source = section(text, "## Source code");
    assertTrue(source, source.contains("\n- jsr311-api 1.1.1: " + MasterLicense.sourcesJar(jsr311) + "\n"));
    assertFalse(source, source.contains("jetty"));
  }

  /**
   * A library that bundles code under a license that asks for its source code fails unless its entry says where that
   * is, or its own license has the list name its sources jar; a choice of a license that asks for none, or the GCC
   * linking exception, asks for none.
   */
  @Test
  public void bundledCodeThatAsksForItsSourceNeedsWhereItIs() {
    MasterLicense.Library other = new MasterLicense.Library("org.example:other", "1.0", List.of("Apache-2.0"), null);
    MasterLicense.Library choice = new MasterLicense.Library("org.example:choice", "1.0", List.of("Apache-2.0"), null);
    LibraryLicenses entries = new LibraryLicenses(List.of(
        new LibraryLicenses.Entry("com.google.code.gson:gson", "2.13.1", null, "MPL-2.0", List.of()),
        new LibraryLicenses.Entry("ch.qos.logback:logback-core", "1.5.32", null, "MPL-2.0", List.of()),
        new LibraryLicenses.Entry("org.example:other", "1.0", null, "MPL-2.0", List.of(),
            List.of("the MPL code: https://example.org/mpl")),
        new LibraryLicenses.Entry("org.example:choice", "1.0", null,
            "(BSD-3-Clause OR GPL-2.0-only) AND GPL-3.0-or-later WITH GCC-exception-3.1", List.of())));

    IllegalStateException e = assertThrows(IllegalStateException.class,
        () -> guiLibraries(input(Edition.ACADEMIC, List.of(GSON, LOGBACK, other, choice), List.of(), entries)));

    // logback-core's own license has the list name its sources jar
    assertEquals("LibraryLicenses names code that these Java libraries of lib/ hold under licenses that ask for its"
        + " source code, but not where that is; give it in the entry's sources:\n  com.google.code.gson:gson 2.13.1",
        e.getMessage());
  }

  /** An entry of LibraryLicenses for another version than lib/ holds, or for a module it holds no jar of, fails. */
  @Test
  public void libraryLicensesOfAnotherVersionOrOfNoJarFail() {
    LibraryLicenses entries = new LibraryLicenses(List.of(
        new LibraryLicenses.Entry("com.google.code.gson:gson", "2.12.0", null, "MIT", List.of()),
        new LibraryLicenses.Entry("org.example:gone", "1.0", null, "MIT", List.of())));

    IllegalStateException e = assertThrows(IllegalStateException.class,
        () -> guiLibraries(input(Edition.ACADEMIC, List.of(GSON), List.of(), entries)));

    assertEquals("LibraryLicenses has entries for these Java libraries, but lib/ holds another version of each, or"
        + " none; look at the jar that lib/ holds, then update or remove the entry:\n"
        + "  com.google.code.gson:gson 2.12.0: lib/ holds 2.13.1\n"
        + "  org.example:gone 1.0: lib/ holds no jar of it", e.getMessage());
  }

  /** NOASSERTION needs no text. */
  @Test
  public void dataWithoutAKnownLicenseHasNoText() {
    MasterLicense.Result result = MasterLicense.write(input(Edition.ACADEMIC, List.of(), List.of(NUORF)), texts);

    assertFalse(result.texts().toString(), result.texts().containsKey("NOASSERTION"));
  }

  /** The texts license-texts/ lacks, and the Java libraries whose license is not known, fail, all named. */
  @Test
  public void missingTextsAndUnknownLibraryLicensesFailNamingThem() {
    MasterLicense.Library odd = new MasterLicense.Library("org.example:odd", "1.0", List.of("Odd License"), null);
    MasterLicense.Library plain = MasterLicense.Library.ofJar("plain-1.0.jar");
    Bundled.Item unimod = new Bundled.Item("Unimod", "data", List.of("linux"), "resources/unimod/", null,
        "LicenseRef-Design-Science-License", null, null, List.of());

    IllegalStateException e = assertThrows(IllegalStateException.class,
        () -> guiLibraries(input(Edition.ACADEMIC, List.of(odd, plain), List.of(unimod))));

    assertEquals("The licenses of these Java libraries of lib/ are not known; name their SPDX ids in PomLicenses:\n"
        + "  org.example:odd: its POM names the license \"Odd License\"\n"
        + "  plain 1.0: a jar that is no Maven module, so nothing names its license\n"
        + "license-texts/ holds no text of these licenses; put each there as <id>.txt:\n"
        + "  LicenseRef-Design-Science-License (Unimod)", e.getMessage());
  }

  /**
   * The standard texts that a component's THIRD-PARTY-LICENSES.txt gives by reference are in license-texts/ too, though
   * no row names them; one that the repository's license-texts/ lacks fails, naming the list.
   */
  @Test
  public void textsTheListsReferToAreWrittenAndMissingOnesFail() {
    Components.Resolved resolved = resolved(MANIFEST, Platform.LINUX, Edition.ACADEMIC);
    MasterLicense.Input in = new MasterLicense.Input(FRAGPIPE, DAY, resolved, List.of(), List.of(), Map.of(),
        LibraryLicenses.NONE, Map.of("percolator", List.of("LGPL-2.1", "EPL-1.0")));

    MasterLicense.Result result = MasterLicense.write(in, texts);

    assertEquals("Text of LGPL-2.1.\n", result.texts().get("LGPL-2.1"));
    assertEquals("Text of EPL-1.0.\n", result.texts().get("EPL-1.0"));

    MasterLicense.Input missing = new MasterLicense.Input(FRAGPIPE, DAY, resolved, List.of(), List.of(), Map.of(),
        LibraryLicenses.NONE, Map.of("percolator", List.of("Zlib")));
    IllegalStateException e = assertThrows(IllegalStateException.class, () -> MasterLicense.write(missing, texts));
    assertEquals("license-texts/ holds no text of these licenses; put each there as <id>.txt:\n"
        + "  Zlib (percolator's THIRD-PARTY-LICENSES.txt)", e.getMessage());
  }

  /**
   * The standard texts that the license files leave out are in license-texts/ too, but not twice: one whose text an id
   * the lists name holds already (GPL-2.0 for the runtime's GPL-2.0-only) is there once, as GPL-2.0.txt, to which
   * GPL-2.0-only.txt points.
   */
  @Test
  public void textsLeftOutOfTheLicenseFilesAreWrittenOnce() {
    Components.Resolved resolved = resolved(MANIFEST, Platform.LINUX, Edition.ACADEMIC);
    MasterLicense.Input in = new MasterLicense.Input(FRAGPIPE, DAY, resolved, List.of(), List.of(JRE), Map.of(),
        LibraryLicenses.NONE, Map.of(), List.of("CDDL-1.0", "GPL-2.0", "MIT"));

    MasterLicense.Result result = MasterLicense.write(in, texts);

    assertEquals("Text of CDDL-1.0.\n", result.texts().get("CDDL-1.0"));
    assertEquals("Text of GPL-2.0.\n", result.texts().get("GPL-2.0"));
    assertEquals("same as GPL-2.0\n", result.texts().get("GPL-2.0-only"));
    assertTrue(result.texts().containsKey("MIT"));
  }

  // layout

  /** A long value is wrapped under itself; a word longer than the room left stays whole. */
  @Test
  public void longValuesHangUnderTheirLabel() {
    List<String> lines = MasterLicense.hanging("Named by: ",
        "1. FragPipe, ".repeat(12).strip() + " https://example.org/" + "x".repeat(100));

    assertTrue(lines.get(0), lines.get(0).startsWith("Named by: 1. FragPipe,"));
    assertTrue(lines.toString(), lines.subList(1, lines.size()).stream().allMatch(line -> line.startsWith("          ")
        && !line.startsWith("           ")));
    assertTrue(lines.toString(), lines.stream().filter(line -> !line.contains("https://"))
        .allMatch(line -> line.length() <= MasterLicense.WIDTH));
    assertTrue(lines.get(lines.size() - 1), lines.get(lines.size() - 1).endsWith("x".repeat(100)));
  }

  /**
   * A Markdown table: the header, the delimiter row, then the rows, each column but the last padded to its widest cell;
   * a cell's | and < are escaped.
   */
  @Test
  public void tablesArePaddedAndEscaped() {
    List<String> lines = MasterLicense.table(List.of("Name", "License", "URL"), List.of(
        List.of("A long name", "MIT", "https://x"),
        List.of("S|t<x", "Apache-2.0", "")));

    assertEquals(List.of(
        "| Name        | License    | URL |",
        "| ----------- | ---------- | --- |",
        "| A long name | MIT        | https://x |",
        "| S\\|t\\<x     | Apache-2.0 |  |"), lines);
  }

  @Test
  public void paragraphsAreWrappedToTheWidth() {
    String paragraph = "word ".repeat(60).strip();

    List<String> lines = MasterLicense.wrap(paragraph + "\n\n" + paragraph);

    assertTrue(lines.toString(), lines.stream().allMatch(line -> line.length() <= MasterLicense.WIDTH));
    assertEquals(1, lines.stream().filter(String::isEmpty).count());
    assertEquals(120, String.join(" ", lines).strip().split("\\s+").length);
  }

  // the repository

  /**
   * Every license that components.json (any edition) and bundled.json name has its text in the repository's
   * license-texts/, and none of those texts is blank, so that the packages' license lists can be written.
   */
  @Test
  public void repositoryHoldsTheTextOfEveryLicenseItsPackagesName() throws IOException {
    Path repository = GitWorkTree.repository();
    LicenseTexts repoTexts = new LicenseTexts(repository.resolve(LicenseTexts.FOLDER));
    List<String> named = new ArrayList<>(List.of(MasterLicense.FRAGPIPE_LICENSE, MasterLicense.SUITE_ACADEMIC,
        MasterLicense.SUPPORTING_BINARY));
    JsonObject manifest =
        JsonParser.parseString(Files.readString(repository.resolve("components.json"))).getAsJsonObject();
    for (JsonElement e : manifest.getAsJsonArray("components")) {
      JsonObject c = e.getAsJsonObject();
      named.add(c.get("license").getAsString());
      if (c.has("editions")) {
        for (var edition : c.getAsJsonObject("editions").entrySet()) {
          JsonObject o = edition.getValue().getAsJsonObject();
          if (o.has("license")) {
            named.add(o.get("license").getAsString());
          }
        }
      }
    }
    for (Bundled.Item item : Bundled.parse(Files.readString(repository.resolve("bundled.json")))) {
      named.add(item.license());
    }

    List<String> missing =
        named.stream().flatMap(expression -> repoTexts.missing(expression).stream()).distinct().toList();
    assertEquals(List.of(), missing);
    for (String expression : named) {
      for (String id : LicenseTexts.ids(expression)) {
        if (!id.equals(LicenseTexts.NO_ASSERTION)) {
          assertFalse(id, repoTexts.text(id).content().isBlank());
        }
      }
    }
  }

  /**
   * Every standard text that the repository's THIRD-PARTY-LICENSES.txt lists give by reference is in its
   * license-texts/, in every package, so that writeMasterLicense does not stop.
   */
  @Test
  public void repositoryHoldsEveryStandardTextItsListsName() throws IOException {
    Path repository = GitWorkTree.repository();
    LicenseTexts repoTexts = new LicenseTexts(repository.resolve(LicenseTexts.FOLDER));
    Components components = Components.parse(Files.readString(repository.resolve("components.json")));
    List<String> missing = new ArrayList<>();
    int lists = 0;
    for (Platform platform : Platform.values()) {
      for (Edition edition : Edition.values()) {
        for (var list : Licenses.standardTexts(repository, components.resolve(platform, edition)).entrySet()) {
          lists++;
          list.getValue().stream().filter(id -> !repoTexts.missing(id).isEmpty())
              .forEach(id -> missing.add(id + " (" + list.getKey() + ")"));
        }
      }
    }
    assertTrue(lists > 0);
    assertEquals(List.of(), missing.stream().distinct().toList());
  }

  /**
   * The listing of components.json has a row for every component, so that every package's components file can be
   * written.
   */
  @Test
  public void repositoryListingHasARowForEveryComponent() throws IOException {
    Components components = Components.parse(Files.readString(GitWorkTree.repository().resolve("components.json")));

    List<String> listed = components.listing().stream().flatMap(row -> row.components().stream()).toList();

    assertEquals(new TreeSet<>(components.names()), new TreeSet<>(listed));
  }

  /**
   * The SPDX ids PomLicenses gives every library, and those the entries of LibraryLicenses give the libraries and the
   * code they bundle, have their texts in the repository's license-texts/.
   */
  @Test
  public void repositoryHoldsTheTextOfEveryLicenseTheLibrariesAreGiven() {
    LicenseTexts repoTexts = new LicenseTexts(GitWorkTree.repository().resolve(LicenseTexts.FOLDER));
    List<String> expressions = new ArrayList<>(PomLicenses.expressions());
    for (LibraryLicenses.Entry e : LibraryLicenses.repository().entries()) {
      for (String expression : new String[] {e.license(), e.bundles()}) {
        if (expression != null) {
          expressions.add(expression);
        }
      }
    }
    TreeSet<String> missing = new TreeSet<>();
    for (String expression : expressions) {
      missing.addAll(repoTexts.missing(expression));
    }
    assertEquals(new TreeSet<>(), missing);
  }

  private String guiLibraries(MasterLicense.Input in) {
    return MasterLicense.write(in, texts).guiLibraries();
  }

  /** The part of the text under the Markdown heading line {@code heading}, up to the next heading. */
  private static String section(String text, String heading) {
    String line = "\n" + heading + "\n\n";
    int start = text.indexOf(line);
    assertTrue(heading + "\n" + text, start >= 0);
    int from = start + line.length();
    Matcher next = Pattern.compile("(?m)^#").matcher(text);
    int end = next.find(from) ? next.start() : text.length();
    return text.substring(from, end).stripTrailing() + "\n";
  }

  /** Whether {@code text} has a table row of these cells, however they are padded. */
  private static boolean hasRow(String text, String... cells) {
    String row = "(?m)^\\|" + Arrays.stream(cells).map(c -> " " + Pattern.quote(c) + " *\\|")
        .collect(Collectors.joining()) + "$";
    return Pattern.compile(row).matcher(text).find();
  }
}
