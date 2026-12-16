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
import java.util.Collections;
import java.util.List;
import java.util.Set;
import java.util.TreeSet;
import java.util.stream.Collectors;
import org.junit.Test;
import org.nesvilab.fragpipe.tools.fragger.OffsetSites.Problem;
import org.nesvilab.fragpipe.tools.fragger.OffsetSites.TokenType;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.Severity;

/** Mass offset sites, read and checked as MSFragger reads them */
public class OffsetSitesTest {

  private static List<String> tokens(String spec) {
    return OffsetSites.tokenize(spec).stream().map(t -> t.type + ":" + t.text).collect(Collectors.toList());
  }

  private static List<Severity> severities(String spec) {
    return OffsetSites.check(spec, null).stream().map(p -> p.severity).collect(Collectors.toList());
  }

  private static Set<Character> set(String residues) {
    Set<Character> s = new TreeSet<>();
    for (char c : residues.toCharArray()) {
      s.add(c);
    }
    return s;
  }

  @Test
  public void tokenizesResiduesTerminiSequonsAndMarkers() {
    assertEquals(Arrays.asList("RESIDUE:S", "RESIDUE:T", "SEQUON:{N[^P][ST]}", "UNLOCALIZED:-"), tokens("ST{N[^P][ST]}-"));
    assertEquals(Arrays.asList("TERMINAL:n^", "TERMINAL:[M", "TERMINAL:cK", "TERMINAL:]^", "ANY_RESIDUE:*"), tokens("n^[McK]^*"));
    assertEquals(Arrays.asList("EXTENDED_AA:(t1)", "RESIDUE:S"), tokens("(t1)S"));
    // quantifier braces stay in the sequon
    assertEquals(Collections.singletonList("SEQUON:{C[^C]{0,2}C}"), tokens("{C[^C]{0,2}C}"));
    // whitespace is ignored
    assertEquals(Arrays.asList("RESIDUE:S", "RESIDUE:T"), tokens(" S T "));
    assertTrue(OffsetSites.tokenize("").isEmpty());
  }

  @Test
  public void validSitesHaveNoProblems() {
    for (String spec : new String[]{"", "STY", "*", "n^", "[^", "nQ", "]K", "{N[^P][ST]}", "{[A-Z](T)P[A-Z]P}", "ST{N[^P][ST]}",
        "ST-", "{C[^C]{0,2}C}", "{(K)(?!P)}", "{n[^p][st]}"}) {
      assertTrue(spec + ": " + OffsetSites.check(spec, null), OffsetSites.check(spec, null).isEmpty());
    }
  }

  @Test
  public void reportsWhatMsfraggerCannotRead() {
    assertEquals(Collections.singletonList(Severity.ERROR), severities("{N[^P][ST]"));   // unbalanced
    assertEquals(Collections.singletonList(Severity.ERROR), severities("{}"));
    assertEquals(Collections.singletonList(Severity.ERROR), severities("{^N}"));         // anchor
    assertEquals(Collections.singletonList(Severity.ERROR), severities("{N$}"));
    assertEquals(Collections.singletonList(Severity.ERROR), severities("{N[ST}"));       // not a regex
    assertEquals(Collections.singletonList(Severity.ERROR), severities("sT"));           // lowercase s
    assertTrue(severities("S;T").contains(Severity.ERROR));
    assertEquals(Collections.singletonList(Severity.ERROR), severities("S_T"));
    assertEquals(Collections.singletonList(Severity.ERROR), severities("n"));            // nothing after the terminus
    assertEquals(Collections.singletonList(Severity.ERROR), severities("^"));
    assertEquals(Collections.singletonList(Severity.ERROR), severities("{" + String.join("", Collections.nCopies(65, "A")) + "}"));
    // look-behinds compile but never match
    assertEquals(Collections.singletonList(Severity.WARNING), severities("{(?<=[ST].)N}"));
  }

  @Test
  public void extendedAminoAcidsMustBeDefined() {
    Set<String> defined = Collections.singleton("t1");
    assertTrue(OffsetSites.check("(t1)S", defined).isEmpty());
    List<Problem> problems = OffsetSites.check("(t2)S", defined);
    assertEquals(1, problems.size());
    assertEquals(Severity.ERROR, problems.get(0).severity);
    // not checked without the definitions
    assertTrue(OffsetSites.check("(t2)S", null).isEmpty());
  }

  @Test
  public void anchorsInsideClassesAndEscapesAreFine() {
    assertFalse(OffsetSites.containsAnchor("N[^P][ST]"));
    assertFalse(OffsetSites.containsAnchor("N\\$"));
    assertTrue(OffsetSites.containsAnchor("^N"));
    assertTrue(OffsetSites.containsAnchor("N[ST]$"));
  }

  @Test
  public void sequonsMarkTheirFirstResidueOrCaptureGroup() {
    assertEquals(set("N"), OffsetSites.sequonMarkedResidues("N[^P][ST]"));
    assertEquals(set("T"), OffsetSites.sequonMarkedResidues("[A-Z](T)P[A-Z]P"));
    assertEquals(set("N"), OffsetSites.sequonMarkedResidues("[ST].(N)"));
    assertEquals(set("NQ"), OffsetSites.sequonMarkedResidues("(N|Q)[^P]"));
    assertEquals(set("ST"), OffsetSites.sequonMarkedResidues("[ST]P"));
    assertEquals(set("K"), OffsetSites.sequonMarkedResidues("(K)(?!P)"));
    assertEquals(19, OffsetSites.sequonMarkedResidues("[^P]K").size());
    assertEquals(20, OffsetSites.sequonMarkedResidues(".K").size());
    assertEquals(set("N"), OffsetSites.sequonMarkedResidues("n[^p][st]"));
  }

  @Test
  public void residuesForToolsWithoutSequons() {
    assertEquals("*", OffsetSites.residuesAndTermini(""));
    assertEquals("*", OffsetSites.residuesAndTermini("*"));
    assertEquals("ST", OffsetSites.residuesAndTermini("ST-"));
    assertEquals("N", OffsetSites.residuesAndTermini("{N[^P][ST]}"));
    assertEquals("STN", OffsetSites.residuesAndTermini("ST{N[^P][ST]}"));
    assertEquals("Kn^", OffsetSites.residuesAndTermini("Kn^"));
    assertEquals(OffsetSites.ALL_RESIDUES, OffsetSites.residues(""));
    assertEquals("K", OffsetSites.residues("Kn^"));
    assertEquals("QK", OffsetSites.residues("nQ]K"));
    assertEquals(Collections.singletonList("N[^P][ST]"), OffsetSites.sequons("S{N[^P][ST]}"));
  }

  @Test
  public void describesSitesInPlainLanguage() {
    assertTrue(OffsetSites.describe("").startsWith("anywhere"));
    assertEquals("S, T, Y", OffsetSites.describe("STY"));
    assertEquals("S, T; also unlocalized", OffsetSites.describe("ST-"));
    assertEquals("N in sequon N[^P][ST]", OffsetSites.describe("{N[^P][ST]}"));
    assertEquals("any peptide N-terminus", OffsetSites.describe("n^"));
    assertEquals("K at a protein C-terminus", OffsetSites.describe("]K"));
    assertEquals(TokenType.SEQUON, OffsetSites.tokenize("{N}").get(0).type);
  }
}
