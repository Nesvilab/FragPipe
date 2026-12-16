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

package org.nesvilab.fragpipe.tools.transferlearning;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.HexFormat;
import java.util.stream.Collectors;
import org.junit.Test;

/**
 * The custom modification syntax the custom modifications fields take, checked against the conformance table: a
 * byte-identical copy of FragCast's {@code src/testdata/custom_mods_conformance.tsv}, which every reader of the
 * syntax runs.
 */
public class CustomModSyntaxTest {

  /**
   * The table's SHA-256 with CRLF read as LF, the hash FragCast, MSBooster, FPOP-Reporter and the prediction server
   * check too: a table changed in one repo fails there until the change reaches the other four.
   */
  private static final String CONFORMANCE_SHA256 = "f04a5e83144c0ef38820d2f9d086504113a6a468db7496a59861b2290e2ced96";

  private static String conformance() throws IOException {
    try (InputStream in = CustomModSyntaxTest.class.getResourceAsStream("/custom_mods_conformance.tsv")) {
      assertNotNull("custom_mods_conformance.tsv is missing from the test resources", in);
      return new String(in.readAllBytes(), StandardCharsets.UTF_8).replace("\r\n", "\n");
    }
  }

  // FragPipe leaves compositions to the tools, so it runs the rows every reader shares and leaves the composition
  // ones to FragCast, FPOP-Reporter and the prediction server.
  @Test
  public void customModsFollowTheConformanceTable() throws IOException {
    int rows = 0;
    boolean header = true;
    for (String line : conformance().split("\n")) {
      if (line.startsWith("#")) {
        continue;
      }
      if (header) {
        header = false;
        continue;
      }
      final String[] f = line.split("\t", -1);
      assertEquals("not a row of scope, input and expected: " + line, 3, f.length);
      assertTrue("unknown scope: " + line, f[0].equals("all") || f[0].equals("composition"));
      if (!f[0].equals("all")) {
        continue;
      }
      String got;
      try {
        got = CustomModSyntax.expand(f[1]).stream().map(CustomModSyntax.Entry::toString)
            .collect(Collectors.joining(";"));
      } catch (IllegalArgumentException e) {
        got = "error: " + e.getMessage();
      }
      assertEquals("input: " + f[1], f[2], got);
      rows++;
    }
    assertTrue("only " + rows + " rows read", rows >= 40);
  }

  @Test
  public void theConformanceTableIsTheOneEveryReaderCopies() throws IOException, NoSuchAlgorithmException {
    final byte[] digest = MessageDigest.getInstance("SHA-256").digest(conformance().getBytes(StandardCharsets.UTF_8));
    assertEquals("custom_mods_conformance.tsv changed: it is a copy of FragCast's; change FragCast's, copy it to "
            + "MSBooster, FPOP-Reporter, FragPipe_transfer_learn and FragPipe, and update the hash in all five repos",
        CONFORMANCE_SHA256, HexFormat.of().formatHex(digest));
  }

  /**
   * The examples the fields' tooltips and notes show are ones the check takes, and each text gives the format with
   * the sites, which the check refuses an entry without.
   */
  @Test
  public void theExamplesTheFieldsShowFollowTheSyntax() {
    final String tooltip = CustomModsBox.TOOLTIP;
    final int start = tooltip.indexOf("Example: <b>") + "Example: <b>".length();
    final String example = tooltip.substring(start, tooltip.indexOf("</b>", start));
    assertEquals(example, 3, CustomModSyntax.expand(example).size());
    final String multiSite = "SEE-CITE@STY,C(20)H(32)N(6)O(3)S(1),,436.22565";
    assertTrue(tooltip, tooltip.contains("mod_name@sites,") && tooltip.contains("<b>SEE-CITE@STY</b>"));
    final String note = CustomModsBox.NOTE_FULL;
    assertTrue(note, note.contains("mod_name@sites,") && note.contains(multiSite));
    assertTrue(CustomModsBox.NOTE, CustomModsBox.NOTE.contains("mod_name@sites,"));
    assertEquals(3, CustomModSyntax.expand(multiSite).size());
  }

  @Test
  public void aFieldThatFollowsTheSyntaxOrIsBlankHasNoProblem() {
    for (String mods : new String[]{null, "", "  ", ";;", "SEE-CITE@*,C(20)H(32)N(6)O(3)S(1),,436.22565",
        "BiotinTagH@C,C(21)H(27)2H(6)N(7)O(3)S(1),,469.27423;X@nK,C(1),,12.0,", "A=B@K,H(2),,2.0",
        "X@K,HexNAc,,203.0794"}) {
      assertNull(mods, CustomModSyntax.problem(mods, CustomModSyntax.FIELD_LIBRARY_BUILDER));
    }
  }

  /**
   * A field the tools would refuse is refused with FragCast's reason and the field named. The error dialog's label
   * never wraps, so no line is wider than the dialog can be (GUI-LAYOUT R5), and what was typed is escaped.
   */
  @Test
  public void aFieldOutsideTheSyntaxIsRefusedNamingTheField() {
    final String[][] cases = {
        {"X@B,H(2),,2.0", "custom mod 'X@B': site 'B' may hold only the residue letters"},
        {"X@K,H(2),,abc", "custom mod 'X@K': bad mass 'abc'."},
        {"X@STY,C(1),,1.0;X@S,C(1),,2.0", "custom mod 'X@S' is defined twice with different values"},
        {"Glycan@N,C(88)H(146)N(2)O(70),2026.68700", "custom mod 'Glycan@N,C(88)H(146)N(2)O(70),2026.68700' must have"
            + " 4 comma-separated fields"},
        {"Glycan,C(1),,1.0", "custom mod 'Glycan' has no '@' between its name and its site"},
    };
    for (String field : new String[]{CustomModSyntax.FIELD_LIBRARY_BUILDER, CustomModSyntax.FIELD_FPOP_REPORTER}) {
      for (String[] c : cases) {
        final String problem = CustomModSyntax.problem(c[0], field);
        assertNotNull(c[0], problem);
        assertTrue(problem, problem.replace("\n", " ").startsWith(field + " does not follow"));
        assertTrue(problem, problem.replace("\n", " ").contains(c[1]));
        for (String line : problem.split("\n")) {
          assertTrue("a line that makes the error dialog too wide: " + line,
              CustomModSyntax.visibleLength(line) <= CustomModSyntax.MESSAGE_WIDTH);
          assertFalse("a line that starts with a space: " + line, line.startsWith(" "));
        }
      }
    }
    assertTrue(CustomModSyntax.problem("X<i>@B,,,1", CustomModSyntax.FIELD_LIBRARY_BUILDER)
        .contains("custom mod 'X&lt;i&gt;@B'"));
  }

  /**
   * In FPOP-Reporter's field only the chunks shaped like an entry are checked: the forms of its own, a mass list, a
   * bundled chemistry or a file, are FPOP-Reporter's to read. Its limits on top of the syntax are its own too.
   */
  @Test
  public void fpopReportersFieldIsCheckedOnlyWhereItHoldsEntries() {
    for (String mods : new String[]{"15.9949@MWYFHILV,-30.0106@DE", "hydroxyl-radical;tfm",
        "OH=hydroxyl-radical;CF3=67.98739@*", "15.9949@M,,,16.0", "15.9949@M,16.0@W,1.0@C,2.0@D",
        "C:\\data\\fpop,mods.txt", "CF3@*,C(1)F(3),,67.98739", "OH=hydroxyl-radical;CF3@*,C(1)F(3),,67.98739",
        "OH@MW,O(1),,15.9949;tfm;OH@MW,O(1),,15.9949", "X@nK,C(1),,12.0", "A=B@K,H(2),,2.0"}) {
      assertNull(mods, CustomModSyntax.fpopProblem(mods));
    }
    assertNull(CustomModSyntax.fpopProblem(null));
    for (String mods : new String[]{"X@B,H(2),,2.0", "tfm;X@K,H(2),,abc", "OH@M,O(1),,15.9949;tfm;OH@M,O(2),,31.9898"}) {
      final String problem = CustomModSyntax.fpopProblem(mods);
      assertNotNull(mods, problem);
      assertTrue(problem, problem.startsWith("<b>Custom modifications</b> in FPOP-Reporter's card"));
    }
  }
}
