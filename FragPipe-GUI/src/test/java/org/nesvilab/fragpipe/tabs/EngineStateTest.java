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

package org.nesvilab.fragpipe.tabs;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.fragpipe.Edition.ACADEMIC_LICENSE;
import static org.nesvilab.fragpipe.Edition.COMMERCIAL_LICENSE;
import static org.nesvilab.fragpipe.Edition.NO_LICENSE;

import java.util.ArrayList;
import java.util.List;
import java.util.function.UnaryOperator;
import org.junit.Test;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.messages.ToolVersionInfo;
import org.nesvilab.fragpipe.tabs.EngineState.Kind;

/**
 * What an engine's tile on the Config tab shows in each state, and what the title row of the Engines section sums up
 * over the six: the icon's kind, the words beside the name, the line of a commercial license, the tooltip, the count
 * of usable engines and their license.
 */
public class EngineStateTest {

  private static final String PATH = "/tools/engines/msfragger/MSFragger-4.5.jar";
  private static final String NA = NO_LICENSE;
  private static final UnaryOperator<String> ADVICE = m -> m + " Reinstall.";

  @Test
  public void aWorkingAcademicEngineShowsItsVersionAndOnlyItsPathInTheTooltip() {
    final EngineState s = of(Edition.FRAGPIPE, null, false, academic("4.5-rc27"));
    assertEquals(Kind.OK, s.kind);
    assertEquals("4.5-rc27", s.status);
    assertNull(s.licenseLine);
    assertEquals(PATH, s.tooltip);
    assertTrue(s.usable());
  }

  @Test
  public void aMissingBinaryIsNotFound() {
    final EngineState s = EngineState.of(Edition.FRAGPIPE, "MSFragger", "", EngineProblem.notFound("No MSFragger was found in /x."),
        false, null, unknown(), ADVICE);
    assertEquals(Kind.ERROR, s.kind);
    assertEquals("Not found", s.status);
    assertEquals("the full message with the advice, as the balloon has it", "No MSFragger was found in /x. Reinstall.",
        s.tooltip);
  }

  @Test
  public void eachProblemHasItsOwnShortStatus() {
    assertEquals("Not a valid MSFragger jar", error(EngineProblem.notAJar("MSFragger", "Not a MSFragger jar.")).status);
    assertEquals("Path contains spaces", error(EngineProblem.pathHasSpaces("/my tools/x.jar")).status);
    assertEquals("Unknown version", error(EngineProblem.unknownVersion()).status);
    assertEquals("Could not run", error(new EngineProblem(EngineProblem.COULD_NOT_RUN, "Could not run X: boom")).status);
    for (EngineState s : List.of(error(EngineProblem.pathHasSpaces("/my tools/x.jar")), error(EngineProblem.unknownVersion()))) {
      assertEquals(Kind.ERROR, s.kind);
      assertFalse(s.usable());
    }
  }

  /** An error that is not one the tab names, such as a probe that threw, could not run; it is shown without advice. */
  @Test
  public void anyOtherErrorCouldNotRun() {
    final EngineState s = error(new IllegalStateException("boom"));
    assertEquals("Could not run", s.status);
    assertEquals(PATH + "\nboom", s.tooltip);
  }

  @Test
  public void aTooOldEngineNamesTheVersionItNeeds() {
    final EngineState s = EngineState.of(Edition.FRAGPIPE, "MSFragger", PATH, null, true, "4.5-rc22", academic("4.4"), ADVICE);
    assertEquals(Kind.ERROR, s.kind);
    assertEquals("4.4 — too old, needs 4.5-rc22 or later", s.status);
    assertEquals(PATH + "\nMSFragger 4.5-rc22 is required. Reinstall.", s.tooltip);
  }

  @Test
  public void aCommercialLicenseAddsALineAndItsTermsToTheTooltip() {
    for (Edition edition : Edition.values()) {
      final EngineState s = of(edition, null, false, commercial(true));
      assertEquals(edition.toString(), Kind.OK, s.kind);
      assertEquals("1.16.5", s.status);
      assertEquals("Licensed to Acme · expires 2027-01-01", s.licenseLine);
      assertEquals(PATH + "\nLicense: Commercial, to Acme. Mode: full. Expires on 2027-01-01.", s.tooltip);
    }
  }

  @Test
  public void anInvalidLicenseIsAnError() {
    final EngineState s = of(Edition.FRAGPIPE, null, false, commercial(false));
    assertEquals(Kind.ERROR, s.kind);
    assertEquals("1.16.5 — license invalid", s.status);
    assertEquals("Licensed to Acme · expires 2027-01-01", s.licenseLine);
    assertTrue(s.tooltip, s.tooltip.endsWith("\nThe MSFragger license is not valid."));
  }

  @Test
  public void plusRefusesAnAcademicOrUnlicensedEngineWithAWarning() {
    for (String license : List.of(ACADEMIC_LICENSE, NA)) {
      final EngineState s = of(Edition.FRAGPIPEPLUS, null, false,
          new ToolVersionInfo("MSFragger", "4.5", license, NA, NA, NA, true));
      assertEquals(license, Kind.REFUSED, s.kind);
      assertEquals(license, "4.5 — needs a commercial license", s.status);
      assertEquals(license, PATH + "\n" + Edition.FRAGPIPEPLUS.licenseRejection("MSFragger", license) + " Reinstall.",
          s.tooltip);
      assertFalse(s.usable());
    }
    assertEquals(Kind.OK, of(Edition.FRAGPIPE, null, false, academic("4.5")).kind);
    assertEquals(Kind.OK, of(Edition.FRAGPIPE, null, false, new ToolVersionInfo("MSFragger", "4.5", NA, NA, NA, NA, true)).kind);
  }

  @Test
  public void anEngineWithoutABuildForThisOsIsNeitherAnErrorNorCounted() {
    final EngineState s = EngineState.unsupported("FragNovo");
    assertEquals(Kind.UNSUPPORTED, s.kind);
    assertEquals("Windows and Linux only", s.status);
    assertFalse(s.counted());
  }

  @Test
  public void theSummaryCountsTheUsableEnginesAndNamesTheirLicense() {
    assertEquals("6 detected · Academic license", EngineState.summary(engines(6, 0, 0, ACADEMIC_LICENSE)));
    assertEquals("6 detected · Commercial license", EngineState.summary(engines(6, 0, 0, COMMERCIAL_LICENSE)));
    assertEquals("4 of 6 detected · Academic license", EngineState.summary(engines(4, 2, 0, ACADEMIC_LICENSE)));
    assertEquals("0 of 6 detected", EngineState.summary(engines(0, 6, 0, ACADEMIC_LICENSE)));
  }

  /** On macOS diaTracer, FragDIA, FragNovo and FragCast have no build: the count leaves them out. */
  @Test
  public void theSummaryLeavesOutEnginesWithoutABuildForThisOs() {
    assertEquals("2 detected · Academic license", EngineState.summary(engines(2, 0, 4, ACADEMIC_LICENSE)));
    assertEquals("1 of 2 detected · Academic license", EngineState.summary(engines(1, 1, 4, ACADEMIC_LICENSE)));
  }

  @Test
  public void differentLicensesAreMixed() {
    final List<EngineState> engines = new ArrayList<>(engines(3, 0, 0, ACADEMIC_LICENSE));
    engines.addAll(engines(3, 0, 0, COMMERCIAL_LICENSE));
    assertEquals("6 detected · Mixed licenses", EngineState.summary(engines));
  }

  /** The license is summed up over the usable engines only: a refused academic one does not make it mixed. */
  @Test
  public void theLicenseIsSummedUpOverTheUsableEnginesOnly() {
    final List<EngineState> engines = new ArrayList<>(engines(5, 0, 0, COMMERCIAL_LICENSE));
    engines.add(of(Edition.FRAGPIPEPLUS, null, false, academic("0.8.0")));
    assertEquals("5 of 6 detected · Commercial license", EngineState.summary(engines));
  }

  @Test
  public void engineNotCheckedYetAreCountedAsNotUsable() {
    final List<EngineState> engines = new ArrayList<>();
    for (ConfigEngine e : ConfigEngine.values()) {
      engines.add(EngineState.checking(e.displayName));
    }
    assertEquals("0 of 6 detected", EngineState.summary(engines));
    assertEquals("Checking…", engines.get(0).status);
  }

  /** The link to the academic license shows while an engine reports it, usable or refused. */
  @Test
  public void anAcademicEngineShowsTheAcademicLicenseLink() {
    assertTrue(EngineState.anyAcademic(engines(1, 0, 0, ACADEMIC_LICENSE)));
    assertTrue(EngineState.anyAcademic(List.of(of(Edition.FRAGPIPEPLUS, null, false, academic("4.5")))));
    assertFalse(EngineState.anyAcademic(engines(6, 0, 0, COMMERCIAL_LICENSE)));
    assertFalse(EngineState.anyAcademic(engines(0, 6, 4, ACADEMIC_LICENSE)));
  }

  /** The tiles, three a row: MSFragger, diaTracer, FragCast, then IonQuant, FragDIA, FragNovo. */
  @Test
  public void theTilesAndWhatTheySay() {
    assertEquals(List.of("MSFragger", "diaTracer", "FragCast", "IonQuant", "FragDIA", "FragNovo"),
        List.of(ConfigEngine.values()).stream().map(e -> e.displayName).collect(java.util.stream.Collectors.toList()));
    assertEquals("Database search.", ConfigEngine.MSFRAGGER.description);
    assertEquals("DIA pseudo-MS/MS generation.", ConfigEngine.DIATRACER.description);
    assertEquals("Prediction of RT, ion mobility and MS2 spectra.", ConfigEngine.FRAGCAST.description);
    assertEquals("DDA MS1-based and isobaric quantification.", ConfigEngine.IONQUANT.description);
    assertEquals("Peptide-centric DIA analysis.", ConfigEngine.FRAGDIA.description);
    assertEquals("De novo peptide sequencing.", ConfigEngine.FRAGNOVO.description);
    assertEquals("https://msfragger.nesvilab.org/", ConfigEngine.MSFRAGGER.url);
    assertEquals("https://ionquant.nesvilab.org/", ConfigEngine.IONQUANT.url);
    assertEquals("https://diatracer.nesvilab.org/", ConfigEngine.DIATRACER.url);
    for (ConfigEngine e : List.of(ConfigEngine.FRAGDIA, ConfigEngine.FRAGNOVO, ConfigEngine.FRAGCAST)) {
      assertEquals(e.toString(), "https://fragpipe.nesvilab.org/", e.url);
    }
  }

  private static EngineState of(Edition edition, Throwable ex, boolean tooOld, ToolVersionInfo tool) {
    return EngineState.of(edition, "MSFragger", PATH, ex, tooOld, null, tool, ADVICE);
  }

  private static EngineState error(Throwable ex) {
    return of(Edition.FRAGPIPE, ex, false, unknown());
  }

  private static ToolVersionInfo academic(String version) {
    return new ToolVersionInfo("MSFragger", version, ACADEMIC_LICENSE, NA, NA, NA, true);
  }

  private static ToolVersionInfo commercial(boolean valid) {
    return new ToolVersionInfo("MSFragger", "1.16.5", COMMERCIAL_LICENSE, "Acme", "full", "2027-01-01", valid);
  }

  private static ToolVersionInfo unknown() {
    return new ToolVersionInfo("MSFragger", NA, NA, NA, NA, NA, false);
  }

  /** {@code usable} engines with {@code license}, {@code broken} ones not found, {@code unsupported} without a build. */
  private static List<EngineState> engines(int usable, int broken, int unsupported, String license) {
    final List<EngineState> list = new ArrayList<>();
    for (int i = 0; i < usable; i++) {
      list.add(of(Edition.FRAGPIPE, null, false, new ToolVersionInfo("MSFragger", "1.0", license, "Acme", "full",
          "2027-01-01", true)));
    }
    for (int i = 0; i < broken; i++) {
      list.add(error(EngineProblem.notFound("No MSFragger was found.")));
    }
    for (int i = 0; i < unsupported; i++) {
      list.add(EngineState.unsupported("FragNovo"));
    }
    return list;
  }
}
