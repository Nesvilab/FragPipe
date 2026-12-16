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

package org.nesvilab.fragpipe.tools.fragger;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import java.util.Arrays;
import java.util.List;
import java.util.TreeMap;
import java.util.stream.Collectors;
import org.junit.Test;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetsCheck.Context;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetsCheck.Issue;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.Severity;
import org.nesvilab.fragpipe.util.MassOffsetUtils;

/** Checks of the mass offset editor's rows */
public class MassOffsetsCheckTest {

  private static MassOffsetRow row(Double mass, String sites, String d, String p, String f) {
    return new MassOffsetRow(mass, sites, d, p, f);
  }

  private static List<String> issues(MassOffsetsCheck c, Severity s) {
    return c.getIssues().stream().filter(i -> i.severity == s).map(i -> (i.row + 1) + ":" + i.column).collect(Collectors.toList());
  }

  @Test
  public void validRowsAreSearched() {
    MassOffsetsCheck c = MassOffsetsCheck.run(Arrays.asList(row(0.0, "", "", "", ""), row(79.96633, "STY", "", "", "-18.01056, 79.96633"),
        new MassOffsetRow()), true, Context.none());
    assertFalse(c.hasErrors());
    assertEquals(2, c.getOffsets().size());
    assertEquals(MassOffsetSearch.LabileMode.LABILE, c.getSearch().getLabileMode());
  }

  @Test
  public void reportsCellsThatCannotBeSearched() {
    MassOffsetsCheck c = MassOffsetsCheck.run(Arrays.asList(
        row(0.0, "", "", "", ""),
        row(null, "ST", "", "", ""),             // no mass
        row(203.07937, "{N[^P][ST]", "", "", ""), // unbalanced sequon
        row(203.07937, "ST", "204.08, abc", "", ""),
        row(203.07937, "ST", "-1", "", ""),       // diagnostic ions are m/z
        row(203.07937, "ST", "", "0, x", "")), true, Context.none());
    assertEquals(Arrays.asList("2:mass", "3:sites", "4:diagnostic", "5:diagnostic", "6:peptide"), issues(c, Severity.ERROR));
    assertEquals(1, c.getOffsets().size());
  }

  @Test
  public void warnsAboutWhatWillNotBeSearchedAsIntended() {
    Context ctx = new Context();
    ctx.localizeDeltaMass = false;
    MassOffsetsCheck c = MassOffsetsCheck.run(Arrays.asList(
        row(0.0, "", "", "", ""),
        row(79.96633, "STY", "", "", "-18.01056"),
        row(79.96633, "STY", "", "", ""),
        row(203.07937, "ST", "", "0", "0")), true, ctx);
    List<String> warnings = issues(c, Severity.WARNING);
    assertTrue(warnings.contains("2:fragment"));   // needs LOS
    assertTrue(warnings.contains("3:mass"));       // same mass and sites as row 2
    assertFalse(warnings.contains("4:fragment"));  // a lone 0 needs no LOS
    // MSFragger searches the peptide remainders as Y ions without Y in the ion series
    assertFalse(warnings.contains("0:peptide"));
  }

  @Test
  public void anOpenSearchTakesOnlyTheZeroOffset() {
    Context ctx = new Context();
    ctx.openSearch = true;
    MassOffsetsCheck c = MassOffsetsCheck.run(Arrays.asList(row(0.0, "", "", "", ""), row(203.07937, "ST", "204.08665", "", "0"),
        row(365.13219, "ST", "204.08665", "", "0")), true, ctx);
    assertEquals(Arrays.asList("0:mass"), issues(c, Severity.ERROR));
    String message = c.getIssues(-1).stream().filter(i -> i.severity == Severity.ERROR).findFirst().get().message;
    assertTrue(message, message.contains("203.07937, 365.13219"));
    assertTrue(message, message.contains("closed precursor window"));

    // rules on the zero offset are how an open search is written
    MassOffsetsCheck zero = MassOffsetsCheck.run(Arrays.asList(row(0.0, "{N[^P][ST]}", "204.08665", "0, 203.07937", "203.07937")), true, ctx);
    assertFalse(zero.hasErrors());
    assertTrue(zero.getIssues(0).isEmpty());
    assertEquals(MassOffsetSearch.LabileMode.LABILE, zero.getSearch().getLabileMode());

    // closed: non-zero offsets are fine
    assertFalse(MassOffsetsCheck.run(Arrays.asList(row(0.0, "", "", "", ""), row(203.07937, "ST", "204.08665", "", "0")), true,
        Context.none()).hasErrors());
    assertTrue(MassOffsetsCheck.openSearchOffsetsError(true, MassOffsetUtils.parseList("0;1;2;3;4;5;6")).contains("1, 2, 3, 4, 5 and 1 more"));
    assertEquals(null, MassOffsetsCheck.openSearchOffsetsError(false, MassOffsetUtils.parseList("0;1")));
    assertEquals(null, MassOffsetsCheck.openSearchOffsetsError(true, MassOffsetUtils.parseList("0(aa=STY)")));
  }

  @Test
  public void notesThatTheZeroOffsetsRulesNeedAnOpenSearch() {
    for (MassOffsetRow zero : Arrays.asList(row(0.0, "STY", "", "", ""), row(0.0, "", "204.08665", "", ""))) {
      MassOffsetsCheck c = MassOffsetsCheck.run(Arrays.asList(zero, row(79.96633, "STY", "", "", "")), true, Context.none());
      assertEquals(1, c.getIssues(0).size());
      assertEquals(Severity.INFO, c.getIssues(0).get(0).severity);
      assertEquals(MassOffsetSearch.LabileMode.OFF, c.getSearch().getLabileMode());
    }
    assertTrue(MassOffsetsCheck.run(Arrays.asList(row(0.0, "", "", "", ""), row(79.96633, "STY", "", "", "")), true, Context.none())
        .getIssues(0).isEmpty());
  }

  @Test
  public void notesHowOffsetsAreAdjusted() {
    Context ctx = new Context();
    ctx.fixedMods = new TreeMap<>();
    ctx.fixedMods.put('C', 57.02146);
    MassOffsetsCheck c = MassOffsetsCheck.run(Arrays.asList(row(0.0, "", "", "", ""), row(100.0, "AC", "", "", "")), true, ctx);
    List<Issue> notes = c.getIssues(1);
    assertEquals(1, notes.size());
    assertEquals(MassOffsetsCheck.COL_SEARCHED, notes.get(0).column);
    assertTrue(notes.get(0).message.contains("42.97854"));
    assertTrue(c.getSearchedRow(1).isAdjusted());
    assertEquals("100 on A; 42.97854 on C", c.getSearchedRow(1).describeSearched());
    assertFalse(c.getSearchedRow(0).isAdjusted());
    // not adjusted: no notes
    assertTrue(MassOffsetsCheck.run(Arrays.asList(row(0.0, "", "", "", ""), row(100.0, "AC", "", "", "")), false, ctx).getIssues(1).isEmpty());
  }

  @Test
  public void notesAMissingZeroOffset() {
    MassOffsetsCheck c = MassOffsetsCheck.run(Arrays.asList(row(79.96633, "STY", "", "", "")), true, Context.none());
    assertEquals(1, c.getIssues(-1).size());
    assertEquals(Severity.INFO, c.getIssues(-1).get(0).severity);
    // it is searched anyway
    assertTrue(c.getSearch().getSearched().get(0).isZero());
  }
}
