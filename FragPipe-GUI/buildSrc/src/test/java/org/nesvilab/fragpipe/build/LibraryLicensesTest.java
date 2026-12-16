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

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import org.junit.Test;

/**
 * What FRAGPIPE-GUI-THIRD-PARTY.md says of a Java library beyond the license its POM names: the license
 * that replaces the POM's, the licenses of the code its jar bundles, joined with AND, and where its source code is;
 * each entry for one version of its module, with notes that no list prints, which name the files of lib/licenses/
 * that give the notices of that code.
 */
public class LibraryLicensesTest {

  private static final MasterLicense.Library JETTY = new MasterLicense.Library("org.eclipse.jetty:jetty-util",
      "9.4.57.v20241219", List.of("Apache Software License - Version 2.0", "Eclipse Public License - Version 1.0"),
      null);
  private static final MasterLicense.Library CHARDET = new MasterLicense.Library(
      "com.github.albfernandez:juniversalchardet", "2.5.0", List.of("Mozilla Public License Version 1.1",
          "GENERAL PUBLIC LICENSE, version 3 (GPL-3.0)", "GNU LESSER GENERAL PUBLIC LICENSE, version 3 (LGPL-3.0)"),
      null);
  private static final MasterLicense.Library GSON = new MasterLicense.Library("com.google.code.gson:gson", "2.13.1",
      List.of("Apache-2.0"), null);

  private static final LibraryLicenses ENTRIES = new LibraryLicenses(List.of(
      new LibraryLicenses.Entry("org.eclipse.jetty:jetty-util", "9.4.57.v20241219", null, "MIT",
          List.of("Holds MIT code."), List.of("the MIT code: https://example.org/jetty")),
      new LibraryLicenses.Entry("com.github.albfernandez:juniversalchardet", "2.5.0",
          "MPL-1.1 OR GPL-2.0-or-later OR LGPL-2.1-or-later", "WTFPL", List.of("Its POM is wrong."))));

  /** A library without an entry has the license its POM names, and no sources. */
  @Test
  public void libraryWithoutAnEntryHasThePomsLicense() {
    assertEquals("Apache-2.0", ENTRIES.own(GSON));
    assertEquals("Apache-2.0", ENTRIES.expression(GSON));
    assertEquals(List.of(), ENTRIES.sources(GSON));
    assertEquals("Apache-2.0 OR EPL-1.0", LibraryLicenses.NONE.expression(JETTY));
  }

  /**
   * The licenses of what a jar bundles are joined with AND onto its own, which is put in parentheses when it is a
   * choice; an entry's license replaces the POM's.
   */
  @Test
  public void bundledLicensesAreJoinedWithAndOntoTheLibrarysOwn() {
    assertEquals("Apache-2.0 OR EPL-1.0", ENTRIES.own(JETTY));
    assertEquals("(Apache-2.0 OR EPL-1.0) AND MIT", ENTRIES.expression(JETTY));
    assertEquals("MPL-1.1 OR GPL-2.0-or-later OR LGPL-2.1-or-later", ENTRIES.own(CHARDET));
    assertEquals("(MPL-1.1 OR GPL-2.0-or-later OR LGPL-2.1-or-later) AND WTFPL", ENTRIES.expression(CHARDET));
  }

  /** A POM whose license is not known still fails when an entry only adds what the jar bundles. */
  @Test
  public void unknownPomLicenseFailsUnlessTheEntryReplacesIt() {
    MasterLicense.Library odd = new MasterLicense.Library("org.example:odd", "1.0", List.of("Odd License"), null);
    LibraryLicenses bundles = new LibraryLicenses(List.of(
        new LibraryLicenses.Entry("org.example:odd", "1.0", null, "MIT", List.of())));
    LibraryLicenses replaces = new LibraryLicenses(List.of(
        new LibraryLicenses.Entry("org.example:odd", "1.0", "BSD-3-Clause", null, List.of())));

    IllegalArgumentException e = assertThrows(IllegalArgumentException.class, () -> bundles.expression(odd));

    assertEquals("org.example:odd: its POM names the license \"Odd License\"", e.getMessage());
    assertEquals("BSD-3-Clause", replaces.expression(odd));
  }

  /** Each term once; a term that is a choice in parentheses; the terms of an AND each on their own. */
  @Test
  public void andJoinsTermsOnce() {
    assertEquals("Apache-2.0 AND MIT", LibraryLicenses.and("Apache-2.0", "MIT"));
    assertEquals("Apache-2.0 AND MIT", LibraryLicenses.and("Apache-2.0", "Apache-2.0 AND MIT"));
    assertEquals("BSD-2-Clause AND (BSD-3-Clause OR GPL-2.0-only) AND MIT",
        LibraryLicenses.and("BSD-2-Clause", "(BSD-3-Clause OR GPL-2.0-only) AND MIT"));
    assertEquals("(Apache-2.0 OR EPL-1.0) AND MIT", LibraryLicenses.and("Apache-2.0 OR EPL-1.0", "MIT"));
    assertEquals("(EPL-2.0 OR BSD-3-Clause) AND MIT", LibraryLicenses.and("(EPL-2.0 OR BSD-3-Clause)", "MIT"));
    assertEquals("Apache-2.0 AND Apache-2.0 WITH LLVM-exception",
        LibraryLicenses.and("Apache-2.0", "Apache-2.0 WITH LLVM-exception"));
    assertEquals("MIT", LibraryLicenses.and("MIT", "MIT"));
  }

  /** Entries for another version than lib/ holds, or for a module lib/ holds no jar of, are named. */
  @Test
  public void entriesForNoJarOfLibAreStale() {
    MasterLicense.Library newer = new MasterLicense.Library("org.eclipse.jetty:jetty-util", "9.4.58.v20250814",
        List.of("Apache-2.0"), null);

    assertEquals(List.of(), ENTRIES.stale(List.of(GSON, JETTY, CHARDET)));
    assertEquals(List.of("org.eclipse.jetty:jetty-util 9.4.57.v20241219: lib/ holds 9.4.58.v20250814",
        "com.github.albfernandez:juniversalchardet 2.5.0: lib/ holds no jar of it"), ENTRIES.stale(List.of(newer)));
  }

  /**
   * An entry is for its version only: a jar of another version of the module comes under its POM's license, without
   * the entry's bundles or sources, and the entry is not stale while lib/ also holds a jar of its version.
   */
  @Test
  public void anotherVersionOfAModuleComesUnderItsPom() {
    MasterLicense.Library newer = new MasterLicense.Library("org.eclipse.jetty:jetty-util", "9.4.58.v20250814",
        List.of("Apache Software License - Version 2.0"), null);
    MasterLicense.Library newerChardet = new MasterLicense.Library("com.github.albfernandez:juniversalchardet",
        "2.5.1", List.of("Mozilla Public License Version 1.1"), null);

    assertEquals("Apache-2.0", ENTRIES.own(newer));
    assertEquals("Apache-2.0", ENTRIES.expression(newer));
    assertEquals(List.of(), ENTRIES.sources(newer));
    assertEquals("MPL-1.1", ENTRIES.own(newerChardet));
    assertEquals("MPL-1.1", ENTRIES.expression(newerChardet));
    assertEquals("(Apache-2.0 OR EPL-1.0) AND MIT", ENTRIES.expression(JETTY));
    assertEquals(List.of("the MIT code: https://example.org/jetty"), ENTRIES.sources(JETTY));
    assertEquals(List.of(), ENTRIES.stale(List.of(JETTY, newer, CHARDET, newerChardet)));
  }

  /** Two versions of one module can each have an entry; two entries for one version fail. */
  @Test
  public void twoEntriesForOneVersionOfAModuleFail() {
    LibraryLicenses.Entry entry = new LibraryLicenses.Entry("org.example:a", "1.0", null, "MIT", List.of());
    LibraryLicenses.Entry other = new LibraryLicenses.Entry("org.example:a", "2.0", null, "ISC", List.of(),
        List.of("2.0"));
    MasterLicense.Library second = new MasterLicense.Library("org.example:a", "2.0", List.of("Apache-2.0"), null);

    IllegalArgumentException e = assertThrows(IllegalArgumentException.class,
        () -> new LibraryLicenses(List.of(entry, entry)));

    assertEquals("LibraryLicenses has two entries for org.example:a 1.0", e.getMessage());
    LibraryLicenses both = new LibraryLicenses(List.of(entry, other));
    assertEquals("Apache-2.0 AND ISC", both.expression(second));
    assertEquals(List.of("2.0"), both.sources(second));
  }

  /** An entry's bundles and sources are those of the jar of its version only. */
  @Test
  public void bundlesAndSourcesAreThoseOfTheEntrysVersion() {
    LibraryLicenses entries = new LibraryLicenses(List.of(new LibraryLicenses.Entry("org.example:a", "1.0", null,
        "MIT AND MPL-2.0", List.of(), List.of("the MPL code: https://example.org/a"))));
    MasterLicense.Library a = new MasterLicense.Library("org.example:a", "1.0", List.of("Apache-2.0"), null);
    MasterLicense.Library newer = new MasterLicense.Library("org.example:a", "1.1", List.of("Apache-2.0"), null);

    assertEquals("MIT AND MPL-2.0", entries.bundles(a));
    assertEquals(List.of("the MPL code: https://example.org/a"), entries.sources(a));
    assertEquals(null, entries.bundles(newer));
    assertEquals(List.of(), entries.sources(newer));
  }

  /** The texts the jars carry, which LibraryLicenses' notes name but the repository does not keep. */
  private static final Set<String> JAR_TEXTS = Set.of(
      "lib/licenses/okhttp/okhttp3/internal/publicsuffix/NOTICE",
      "lib/licenses/hadoop-shaded-protobuf_3_25/licenses-binary/LICENSE.protobuf.txt",
      "lib/licenses/hipparchus-core/LICENSE.txt",
      "lib/licenses/jetty-util/NOTICE.txt");

  private static final Pattern KEPT_PATH = Pattern.compile("lib/licenses/[A-Za-z0-9._/+-]*[A-Za-z0-9_/+-]");

  /**
   * The repository's entries are for Maven modules, at a version, and say something; each says what it adds in its
   * notes. Every path of lib/licenses/ its notes name is a file or a folder that the repository keeps, or one of the
   * texts the jar carries (as these tests do not resolve the jars, those are listed here).
   */
  @Test
  public void repositoryEntriesNameTextsThatExist() {
    Path repository = GitWorkTree.repository();
    List<String> missing = new ArrayList<>();
    List<LibraryLicenses.Entry> entries = LibraryLicenses.repository().entries();
    assertFalse(entries.isEmpty());
    for (LibraryLicenses.Entry e : entries) {
      assertTrue(e.module(), e.module().matches("[^:\\s]+:[^:\\s]+") && !e.version().isBlank());
      assertFalse(e.module(), e.notes().isEmpty());
      String folder = e.module().substring(e.module().indexOf(':') + 1);
      for (String note : e.notes()) {
        assertTrue(e.module() + ": " + note, note.startsWith(folder + "'s ") || note.startsWith(folder + " "));
        Matcher m = KEPT_PATH.matcher(note);
        while (m.find()) {
          String path = m.group();
          if (!JAR_TEXTS.contains(path) && !Files.exists(repository.resolve(path))) {
            missing.add(e.module() + ": " + path);
          }
        }
      }
    }
    assertEquals(List.of(), missing);
  }
}
