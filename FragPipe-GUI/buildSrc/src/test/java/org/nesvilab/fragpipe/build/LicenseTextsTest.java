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
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertThrows;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;

/** license-texts/: a text per license id, found by its id, by its id without -only or -or-later, or by an alias. */
public class LicenseTextsTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private Path dir;
  private LicenseTexts texts;

  @Before
  public void setUp() throws IOException {
    dir = tmp.newFolder("license-texts").toPath();
    Files.writeString(dir.resolve("GPL-2.0.txt"), "GNU GENERAL PUBLIC LICENSE\r\nVersion 2\r\n");
    Files.writeString(dir.resolve("Classpath-exception-2.0.txt"), "Classpath exception");
    Files.writeString(dir.resolve("LicenseRef-A.txt"), "A's terms");
    Files.writeString(dir.resolve("LicenseRef-B.txt"), "same as LicenseRef-A\n");
    Files.writeString(dir.resolve("LicenseRef-C.txt"), "same as LicenseRef-B\n");
    Files.writeString(dir.resolve("LicenseRef-Draft.txt"), "DRAFT - not approved\n\nTerms.");
    texts = new LicenseTexts(dir);
  }

  /** A standard text with terms, END OF TERMS AND CONDITIONS, and an appendix on applying it. */
  private static final String LGPL = "GNU LESSER GENERAL PUBLIC LICENSE\nVersion 2.1, February 1999\n\n"
      + "Copyright (C) 1991, 1999 Free Software Foundation, Inc.\n"
      + "51 Franklin Street, Fifth Floor, Boston, MA 02110-1301 USA\n\n"
      + "  a) You must keep intact all the notices.\n"
      + "  b) You may charge a fee for the physical act of transferring a copy.\n\n"
      + "END OF TERMS AND CONDITIONS\n\nHow to Apply These Terms to Your New Libraries\n\n"
      + "If you develop a new library, and you want it to be of the greatest possible use to the public, we\n"
      + "recommend making it free software. That's all there is to it!\n";

  /**
   * A copy of a standard text has its words: it may differ in case, punctuation and line breaks, in the letters of its
   * list items and the FSF's address, and give the appendix after END OF TERMS AND CONDITIONS in another wording or
   * not at all. One that adds an exception after the appendix, or changes a word of the terms, is none.
   */
  @Test
  public void aCopyHasTheWordsOfTheTerms() throws IOException {
    Files.writeString(dir.resolve("LGPL-2.1.txt"), LGPL);
    String copy = LGPL.replace("GNU LESSER GENERAL PUBLIC LICENSE", "GNU Lesser General Public License")
        .replace("51 Franklin Street, Fifth Floor, Boston, MA 02110-1301", "59 Temple Place, Suite 330, Boston, MA"
            + " 02111-1307")
        .replace("  a)", "(A)").replace("  b)", "(B)").replace("all the notices", "all the “notices”")
        .replace("a new library", "a brand new library").replace("\n", "\r\n");

    assertEquals("LGPL-2.1", texts.copyOf(copy.getBytes(StandardCharsets.UTF_8)));
    String terms = LGPL.substring(0, LGPL.indexOf("\n\nHow to"));
    assertEquals("LGPL-2.1", texts.copyOf(terms.getBytes(StandardCharsets.UTF_8)));
    assertNull(texts.copyOf((LGPL + "\nAs a special exception, the copyright holders give you permission to link this"
        + " library with independent modules to produce an executable.\n").getBytes(StandardCharsets.UTF_8)));
    assertNull(texts.copyOf(LGPL.replace("You may charge", "You may not charge").getBytes(StandardCharsets.UTF_8)));
  }

  @Test
  public void idsAreTheLicensesAndExceptionsOfAnExpression() {
    assertEquals(List.of("CDDL-1.1", "GPL-2.0-only", "Classpath-exception-2.0"),
        LicenseTexts.ids("CDDL-1.1 OR (GPL-2.0-only WITH Classpath-exception-2.0)"));
    assertEquals(List.of("Apache-2.0", "MIT"), LicenseTexts.ids("Apache-2.0 AND MIT AND Apache-2.0"));
    assertEquals(List.of("NOASSERTION"), LicenseTexts.ids("NOASSERTION"));
  }

  /** -only and -or-later take the text of the version; line ends are LF. */
  @Test
  public void anIdTakesTheTextOfItsVersion() {
    assertEquals(new LicenseTexts.Text("GPL-2.0", "GNU GENERAL PUBLIC LICENSE\nVersion 2\n"),
        texts.text("GPL-2.0-only"));
    assertEquals("GPL-2.0", texts.text("GPL-2.0-or-later").key());
    assertEquals("GPL-2.0", texts.text("GPL-2.0").key());
  }

  @Test
  public void anAliasGivesTheTextOfItsTarget() {
    assertEquals(new LicenseTexts.Text("LicenseRef-A", "A's terms"), texts.text("LicenseRef-B"));
    IllegalStateException e = assertThrows(IllegalStateException.class, () -> texts.text("LicenseRef-C"));
    assertTrue(e.getMessage(), e.getMessage().contains("points to LicenseRef-B"));
  }

  @Test
  public void missingNamesTheIdsWithoutAText() {
    assertEquals(List.of("MIT"), texts.missing("GPL-2.0-only WITH Classpath-exception-2.0 OR MIT"));
    assertEquals(List.of(), texts.missing("NOASSERTION"));
    assertEquals(List.of("gpl-2.0"), texts.missing("gpl-2.0")); // ids are matched in their case, as on Linux
    IllegalStateException e = assertThrows(IllegalStateException.class, () -> texts.text("MIT"));
    assertEquals("license-texts/ holds no text of MIT; put it there as MIT.txt", e.getMessage());
  }

  @Test
  public void aTextStartingWithDraftIsADraft() throws IOException {
    assertTrue(LicenseTexts.isDraft(texts.text("LicenseRef-Draft").content()));
    assertFalse(LicenseTexts.isDraft(texts.text("LicenseRef-A").content()));
    assertEquals(List.of("LicenseRef-Draft.txt"), LicenseTexts.drafts(dir));
    assertEquals(List.of(), LicenseTexts.drafts(dir.resolve("none")));
  }

  /**
   * Whoever distributes a binary must offer its source when every choice the expression gives includes a CDDL, EPL,
   * GPL, LGPL or MPL license; a term in parentheses counts only when every choice it gives does, and a term WITH a GCC
   * linking exception does not count.
   */
  @Test
  public void sourceIsOfferedWhenEveryChoiceIsCopyleft() {
    for (String expression : List.of("GPL-3.0-only", "EPL-1.0 OR LGPL-2.1-only", "LicenseRef-Nesvilab AND GPL-2.0-only",
        "CDDL-1.1 OR GPL-2.0-only WITH Classpath-exception-2.0", "(MIT AND LGPL-2.1-only) OR MPL-2.0",
        "MIT AND (LGPL-2.1-or-later OR MPL-2.0)", "(MIT OR Apache-2.0) AND (GPL-3.0-only OR (MIT AND LGPL-2.1-only))",
        "GPL-3.0-or-later WITH GCC-exception-3.1 AND LGPL-2.1-only")) {
      assertTrue(expression, LicenseTexts.needsSourceOffer(expression));
    }
    for (String expression : List.of("Apache-2.0", "Apache-2.0 OR EPL-1.0", "MIT AND BSD-3-Clause",
        "LicenseRef-Nesvilab", "EPL-2.0 OR BSD-3-Clause", "(MIT AND LGPL-2.1-only) OR Apache-2.0",
        "BSD-2-Clause AND (BSD-3-Clause OR GPL-2.0-only) AND MIT", "(Apache-2.0 OR EPL-1.0) AND MIT",
        "MIT AND GPL-3.0-or-later WITH GCC-exception-3.1", "LGPL-2.1-or-later WITH GCC-exception-2.0-note")) {
      assertFalse(expression, LicenseTexts.needsSourceOffer(expression));
    }
  }

  /** The repository's texts are all approved: a release fails while one is a draft. */
  @Test
  public void repositoryHoldsNoDrafts() throws IOException {
    List<String> drafts = LicenseTexts.drafts(GitWorkTree.repository().resolve(LicenseTexts.FOLDER));

    assertTrue(drafts.toString(), drafts.isEmpty());
  }
}
