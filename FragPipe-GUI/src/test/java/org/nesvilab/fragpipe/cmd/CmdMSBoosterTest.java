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

package org.nesvilab.fragpipe.cmd;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNotEquals;
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.tools.fragcast.FragCast;
import org.nesvilab.fragpipe.tools.msbooster.MSBoosterPanel;
import org.nesvilab.fragpipe.tools.msbooster.MSBoosterSettings;
import org.nesvilab.fragpipe.tools.msbooster.MSBoosterSettings.ModelSearch;

/**
 * The decisions the panel's settings hand to the run: which names MSBooster is told to predict with,
 * whether the run will start FragCast and hand it the license file, and which settings must stop the run before
 * it starts. None starts a process, and a mistake in any of them only surfaces after MSFragger and Percolator prep
 * have already finished. The run hands FragCast no custom modifications: a model fine-tuned with FragCast carries
 * its own.
 */
public class CmdMSBoosterTest {

  @Test
  public void theBundledModelNameReachesMSBoosterUnchanged() {
    assertEquals(MSBoosterPanel.MODEL_FRAGCAST,
        CmdMSBooster.engineModel(MSBoosterPanel.MODEL_FRAGCAST));
  }

  @Test
  public void customIsServedByFragCast() {
    // "Custom" is a FragPipe label, not a model MSBooster knows. The archive is passed separately.
    assertEquals(FragCast.MODEL_NAME, CmdMSBooster.engineModel(MSBoosterPanel.MODEL_CUSTOM));
  }

  // ── where MSBooster writes, which FragPipe never tells it ────────────

  private static final Path WD = Paths.get("C:", "runs", "job1").toAbsolutePath();

  @Test
  public void oneNamedExperimentPutsTheOutputUnderThatExperiment() {
    // MSFragger writes <wd>/<experiment>/<run>.pepXML; MSBooster takes the pin files' shared folder
    assertEquals(WD.resolve("exp1").resolve("MSBooster"),
        CmdMSBooster.outputDir(WD, Arrays.asList(
            WD.resolve("exp1").resolve("a.pepXML"), WD.resolve("exp1").resolve("b.pepXML"))));
  }

  @Test
  public void aSinglePinFileWorksTheSameWay() {
    assertEquals(WD.resolve("exp1").resolve("MSBooster"),
        CmdMSBooster.outputDir(WD, Collections.singletonList(WD.resolve("exp1").resolve("a.pepXML"))));
  }

  @Test
  public void noExperimentNameMeansTheWorkDirItself() {
    assertEquals(WD.resolve("MSBooster"),
        CmdMSBooster.outputDir(WD, Arrays.asList(WD.resolve("a.pepXML"), WD.resolve("b.pepXML"))));
  }

  @Test
  public void severalExperimentsShareTheWorkDir() {
    assertEquals(WD.resolve("MSBooster"),
        CmdMSBooster.outputDir(WD, Arrays.asList(
            WD.resolve("exp1").resolve("a.pepXML"), WD.resolve("exp2").resolve("b.pepXML"))));
    assertEquals(WD.resolve("MSBooster"),
        CmdMSBooster.outputDir(WD, Arrays.asList(
            WD.resolve("exp_1").resolve("a.pepXML"), WD.resolve("exp_2").resolve("b.pepXML"))));
  }

  @Test
  public void relativePepxmlPathsResolveAgainstTheWorkDir() {
    // MSBooster is launched in the work dir and given wd-relative pin paths
    assertEquals(WD.resolve("exp1").resolve("MSBooster"),
        CmdMSBooster.outputDir(WD, Arrays.asList(Paths.get("exp1", "a.pepXML"), Paths.get("exp1", "b_rank2.pepXML"))));
  }

  @Test
  public void nestedFoldersStopAtTheDeepestSharedOne() {
    assertEquals(WD.resolve("exp1").resolve("MSBooster"),
        CmdMSBooster.outputDir(WD, Arrays.asList(
            WD.resolve("exp1").resolve("a.pepXML"), WD.resolve("exp1").resolve("sub").resolve("b.pepXML"))));
  }

  // ── which calibration file FragNovo should read ──────────────────────

  @Test
  public void aPlainSearchWritesOneCalibrationFile() {
    assertEquals(WD.resolve("MSBooster").resolve("_RTcalibration.txt"),
        CmdMSBooster.rtCalibrationFile(WD.resolve("MSBooster"), false));
  }

  @Test
  public void aMassOffsetSearchPutsUnmodifiedPsmsInTheOthersGroup() {
    assertEquals(WD.resolve("MSBooster").resolve("others_RTcalibration.txt"),
        CmdMSBooster.rtCalibrationFile(WD.resolve("MSBooster"), true));
  }

  @Test
  public void perOffsetCalibrationNeedsMassDiffToVariableModAndANonZeroOffset() {
    // MSBooster (MainClass + ParameterUtils): mass_diff_to_variable_mod != 0 and an offset other
    // than 0 in mass_offsets_detailed; zero offsets are dropped
    assertFalse(CmdMSBooster.calibratesPerMassOffset(0, "0(aa=);79.9663(aa=STY)"));
    assertFalse(CmdMSBooster.calibratesPerMassOffset(1, "0.00000(aa=)"));
    assertFalse(CmdMSBooster.calibratesPerMassOffset(1, ""));
    assertFalse(CmdMSBooster.calibratesPerMassOffset(1, null));
    assertFalse(CmdMSBooster.calibratesPerMassOffset(2, "0(STY)"));
    assertTrue(CmdMSBooster.calibratesPerMassOffset(1, "79.9663(STY)"));
    assertTrue(CmdMSBooster.calibratesPerMassOffset(2, "0(aa=);79.9663(aa=STY)"));
    assertTrue(CmdMSBooster.calibratesPerMassOffset(1, "0(STY);15.9949(M)_1.0"));
  }

  @Test
  public void everyDropdownEntryIsRoutedSomewhere() {
    // a new entry added to the dropdown without a routing decision would silently reach MSBooster
    // as a model name it does not know: only the bundled engine's name may be written as a model
    for (String entry : MSBoosterPanel.MODELS) {
      for (String line : CmdMSBooster.predictionParams(settings(entry), true)) {
        final String[] kv = line.split(" = ", 2);
        if (kv[0].endsWith("Model")) {
          assertTrue(entry + " wrote a model MSBooster does not know: " + line,
              FragCast.isFragCastModel(kv[1])
                  || MSBoosterPanel.SPECTRA_MODELS.containsValue(kv[1])
                  || MSBoosterPanel.RT_MODELS.containsValue(kv[1]) || MSBoosterPanel.IM_MODELS.containsValue(kv[1]));
        }
      }
    }
  }

  // ── Koina and the checks run before anything starts ──

  private static final String URL = MSBoosterPanel.PUBLIC_KOINA_URL;

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private static final ModelSearch OFF = ModelSearch.OFF;

  /** What a freshly opened panel hands the run under this dropdown entry. */
  private static MSBoosterSettings settings(String model) {
    return new MSBoosterSettings(model, "", "", "Prosit_2019_irt", "Prosit_2020_intensity_HCD", "IM2Deep",
        OFF, OFF, OFF, "auto");
  }

  private static MSBoosterSettings koina(String url, String rt, String spectra, String im) {
    return new MSBoosterSettings(MSBoosterPanel.MODEL_KOINA, "", url, rt, spectra, im, OFF, OFF, OFF, "auto");
  }

  private static MSBoosterSettings koina(String url, ModelSearch rt, ModelSearch spectra, ModelSearch im) {
    return new MSBoosterSettings(MSBoosterPanel.MODEL_KOINA, "", url, "Prosit_2019_irt", "Prosit_2020_intensity_HCD",
        "IM2Deep", rt, spectra, im, "auto");
  }

  private static MSBoosterSettings custom(String path) {
    return new MSBoosterSettings(MSBoosterPanel.MODEL_CUSTOM, path, "", "Prosit_2019_irt",
        "Prosit_2020_intensity_HCD", "IM2Deep", OFF, OFF, OFF, "auto");
  }

  private static ModelSearch search(String... candidates) {
    return new ModelSearch(true, Arrays.asList(candidates));
  }

  /** Why these settings cannot run on data with ion mobility, where every search runs. */
  private static String settingsProblem(MSBoosterSettings s) {
    return CmdMSBooster.settingsProblem(s, true);
  }

  /** Whether these settings start FragCast on data with ion mobility, where every search runs. */
  private static boolean usesFragCast(MSBoosterSettings s) {
    return CmdMSBooster.usesFragCast(s, true);
  }

  @Test
  public void koinaNamesTheThreeChosenModelsAndTheServer() {
    assertEquals(Arrays.asList(
            "rtModel = Prosit_2019_irt",
            "spectraModel = Prosit_2020_intensity_HCD",
            "imModel = IM2Deep",
            "KoinaURL = " + URL,
            "FragmentationType = auto"),
        CmdMSBooster.predictionParams(koina(URL, "Prosit_2019_irt", "Prosit_2020_intensity_HCD", "IM2Deep"), true));
  }

  @Test
  public void koinaLeavesIonMobilityUnnamedForDataWithoutIt() {
    // an unused Koina IM model must not be asked for
    assertEquals(Arrays.asList(
            "rtModel = Prosit_2019_irt",
            "spectraModel = Prosit_2020_intensity_HCD",
            "KoinaURL = " + URL,
            "FragmentationType = auto"),
        CmdMSBooster.predictionParams(koina(URL, "Prosit_2019_irt", "Prosit_2020_intensity_HCD", "IM2Deep"), false));
  }

  @Test
  public void fragCastAndCustomNameOneEngineForAllThree() {
    assertEquals(Arrays.asList(
            "rtModel = FragCast",
            "spectraModel = FragCast",
            "imModel = FragCast",
            "FragmentationType = auto"),
        CmdMSBooster.predictionParams(settings(MSBoosterPanel.MODEL_FRAGCAST), false));
    assertEquals(Arrays.asList(
            "rtModel = FragCast",
            "spectraModel = FragCast",
            "imModel = FragCast"),
        CmdMSBooster.predictionParams(custom("model.zip"), false).subList(0, 3));
    assertTrue(CmdMSBooster.predictionParams(custom("model.zip"), false).stream()
        .anyMatch(l -> l.startsWith("FragCastModelZip = ")));
  }

  @Test
  public void theFragmentationTypeReachesMSBoosterWhateverTheModel() {
    for (String entry : MSBoosterPanel.MODELS) {
      MSBoosterSettings s = settings(entry);
      s = new MSBoosterSettings(s.model(), s.customModelPath(), s.koinaUrl(), s.koinaRtModel(),
          s.koinaSpectraModel(), s.koinaImModel(), s.rtSearch(), s.spectraSearch(), s.imSearch(), "ETD");
      assertTrue(entry, CmdMSBooster.predictionParams(s, false).contains("FragmentationType = ETD"));
    }
  }

  @Test
  public void koinaNeedsAServerUrl() {
    assertNotNull(settingsProblem(koina("", "Prosit_2019_irt", "UniSpec", "IM2Deep")));
  }

  @Test
  public void koinaNeedsAnHttpUrl() {
    for (String bad : new String[]{"koina.wilhelmlab.org", "ftp://koina.wilhelmlab.org/", "https://", "http:// x"}) {
      assertNotNull(bad, settingsProblem(koina(bad, "Prosit_2019_irt", "UniSpec", "IM2Deep")));
    }
    assertNull(settingsProblem(koina(URL, "Prosit_2019_irt", "UniSpec", "IM2Deep")));
    assertNull(settingsProblem(koina("http://localhost:8500/v2/models", "Prosit_2019_irt", "UniSpec", "IM2Deep")));
  }

  @Test
  public void anUppercaseSchemeIsRefusedBecauseMSBoosterWouldOpenHttpAsHttps() {
    // KoinaTask chooses plain HTTP by a case-sensitive startsWith("http:"); "HTTP://" lands in the
    // HTTPS branch and its connection cast throws
    assertNotNull(settingsProblem(koina("HTTP://localhost:8501/v2/models/", "Prosit_2019_irt", "UniSpec", "IM2Deep")));
    assertNotNull(settingsProblem(koina("Https://koina.wilhelmlab.org/v2/models/", "Prosit_2019_irt", "UniSpec", "IM2Deep")));
  }

  @Test
  public void aHostNameWithAnUnderscoreIsAccepted() {
    // Docker Compose service names; MSBooster opens the URL with java.net.URL, which takes them
    assertNull(settingsProblem(koina("http://koina_triton:8501/v2/models/", "Prosit_2019_irt", "UniSpec", "IM2Deep")));
    assertNull(settingsProblem(koina("http://koina_triton/v2/models/", "Prosit_2019_irt", "UniSpec", "IM2Deep")));
    assertNotNull("a port alone is no server",
        settingsProblem(koina("http://:8501/v2/models/", "Prosit_2019_irt", "UniSpec", "IM2Deep")));
  }

  @Test
  public void aCustomModelMustBeGivenAndExist() throws Exception {
    assertNotNull(settingsProblem(custom("")));
    assertNotNull(settingsProblem(custom(tmp.getRoot().toPath().resolve("missing.zip").toString())));
    assertNull(settingsProblem(custom(tmp.newFile("model.zip").toString())));
  }

  @Test
  public void fragCastNeedsNothingElse() {
    assertNull(settingsProblem(settings(MSBoosterPanel.MODEL_FRAGCAST)));
  }

  @Test
  public void fragCastIsCheckedForOnlyWhenItWillRun() {
    assertTrue(usesFragCast(settings(MSBoosterPanel.MODEL_FRAGCAST)));
    assertTrue(usesFragCast(custom("model.zip")));
    assertFalse(usesFragCast(koina(URL, "Prosit_2019_irt", "UniSpec", "IM2Deep")));
  }

  // ── FragPipe's license file, for the FragCast MSBooster starts ────────

  @Test
  public void fragCastIsHandedTheLicenseFileOnlyWhenItRunsAndThereIsOne() {
    final Path license = Paths.get("FragPipe", "tools", "..", "license.dat");
    assertEquals(Collections.singletonList("FragCastLicense = " + license.toAbsolutePath().normalize()),
        CmdMSBooster.fragCastLicenseParams(true, license));
    assertEquals(Collections.emptyList(), CmdMSBooster.fragCastLicenseParams(true, null));
    assertEquals(Collections.emptyList(), CmdMSBooster.fragCastLicenseParams(false, license));
  }

  /**
   * msbooster_params.txt names the license file when FragCast predicts, with the bundled model or a
   * custom one, and not under Koina, whose run never starts FragCast, nor without a license file.
   * Configured with the installed MSBooster and FragCast, as fetchTools puts them in place.
   */
  @Test
  public void aConfiguredRunNamesTheLicenseFileOnlyWhereFragCastRuns() throws Exception {
    final Path license = tmp.getRoot().toPath().resolve("fragpipe").resolve("license.dat");
    final List<String> line = Collections.singletonList("FragCastLicense = " + license.toAbsolutePath().normalize());
    assertEquals(line, licenseLines(settings(MSBoosterPanel.MODEL_FRAGCAST), license));
    assertEquals(line, licenseLines(custom(tmp.newFile("model.zip").toString()), license));
    assertEquals(Collections.emptyList(), licenseLines(koina(URL, "Prosit_2019_irt", "UniSpec", "IM2Deep"), license));
    assertEquals(Collections.emptyList(), licenseLines(settings(MSBoosterPanel.MODEL_FRAGCAST), null));
  }

  /** The FragCastLicense lines of the msbooster_params.txt a run of one DDA file writes. */
  private List<String> licenseLines(MSBoosterSettings s, Path license) throws Exception {
    return paramsLines(s, license).stream().filter(l -> l.startsWith("FragCastLicense")).collect(Collectors.toList());
  }

  /** The lines of the msbooster_params.txt a run of one DDA file writes. */
  private List<String> paramsLines(MSBoosterSettings s, Path license) throws Exception {
    final boolean wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    try {
      final Path wd = tmp.newFolder().toPath();
      final InputLcmsFile mzml = new InputLcmsFile(wd.resolve("a.mzML"), "", null, "DDA");
      assertTrue(new CmdMSBooster(true, wd).configure(null, 4, 1,
          Map.of(mzml, List.of(wd.resolve("a.pepXML"))), true, false, false, false, false, false, false,
          false, s, license));
      return Files.readAllLines(wd.resolve("msbooster_params.txt"));
    } finally {
      Fragpipe.headless = wasHeadless;
    }
  }

  // ── no custom modifications: a model fine-tuned with FragCast carries its own ────────

  /**
   * msbooster_params.txt names no custom modifications under any entry, a search or a dropdown naming FragCast
   * included, though each starts FragCast: a Custom model fine-tuned with FragCast carries the ones it was trained
   * with, which FragCast reads from it, and the bundled model predicts a mass shift outside UniMod as if unmodified.
   * Configured with the installed MSBooster and FragCast, as fetchTools puts them in place.
   */
  @Test
  public void aConfiguredRunNamesNoCustomMods() throws Exception {
    final List<MSBoosterSettings> fragCastRuns = List.of(settings(MSBoosterPanel.MODEL_FRAGCAST),
        custom(tmp.newFile("model.zip").toString()), koina(URL, search("FragCast"), OFF, OFF),
        koina(URL, "FragCast", "UniSpec", "IM2Deep"));
    for (MSBoosterSettings s : fragCastRuns) {
      assertTrue(s.model(), usesFragCast(s));
      final List<String> lines = paramsLines(s, null);
      assertFalse(s.model() + ": " + lines, lines.stream().anyMatch(l -> l.toLowerCase().contains("custommods")));
    }
  }

  // ── FragCast in the Koina box's dropdowns ──

  @Test
  public void aKoinaDropdownMayNameFragCastBesideKoinaModels() {
    assertEquals(Arrays.asList(
            "rtModel = FragCast",
            "spectraModel = Prosit_2020_intensity_HCD",
            "imModel = FragCast",
            "KoinaURL = " + URL,
            "FragmentationType = auto"),
        CmdMSBooster.predictionParams(koina(URL, "FragCast", "Prosit_2020_intensity_HCD", "FragCast"), true));
  }

  /** The server is needed, checked and named only while a Koina model is used; FragCast runs here. */
  @Test
  public void fragCastAloneNeedsNoKoinaServer() {
    final MSBoosterSettings fragCast = koina("", "FragCast", "FragCast", "FragCast");
    assertNull(settingsProblem(fragCast));
    assertNull("an unused URL is not checked", settingsProblem(koina("not a url", "FragCast", "FragCast", "FragCast")));
    assertEquals(Arrays.asList(
            "rtModel = FragCast",
            "spectraModel = FragCast",
            "imModel = FragCast",
            "FragmentationType = auto"),
        CmdMSBooster.predictionParams(fragCast, true));

    final MSBoosterSettings koinaIm = koina("", "FragCast", "FragCast", "IM2Deep");
    assertTrue(settingsProblem(koinaIm).startsWith("A Koina server URL is required"));
    assertNull("the Koina IM model is used only for data with ion mobility",
        CmdMSBooster.settingsProblem(koinaIm, false));
    assertFalse(CmdMSBooster.predictionParams(koinaIm, false).stream().anyMatch(l -> l.startsWith("KoinaURL")));
    assertTrue(settingsProblem(koina("", "FragCast", "UniSpec", "FragCast")).startsWith("A Koina server URL"));
  }

  /** A search replaces its dropdown's model, so what it tries decides whether the server is needed. */
  @Test
  public void aSearchDecidesWhetherItsPropertyNeedsTheKoinaServer() {
    assertNull("searches that try only FragCast, in place of Koina models",
        settingsProblem(koina("", search("FragCast"), search("FragCast"), search("FragCast"))));
    final MSBoosterSettings replaced = new MSBoosterSettings(MSBoosterPanel.MODEL_KOINA, "", "", "FragCast",
        "FragCast", "FragCast", search("FragCast", "Prosit_2019_irt"), OFF, OFF, "auto");
    assertTrue(settingsProblem(replaced).startsWith("A Koina server URL is required"));
  }

  @Test
  public void aDropdownNamingFragCastStartsFragCast() {
    assertTrue(usesFragCast(koina(URL, "FragCast", "UniSpec", "IM2Deep")));
    assertTrue(usesFragCast(koina(URL, "Prosit_2019_irt", "FragCast", "IM2Deep")));
    final MSBoosterSettings im = koina(URL, "Prosit_2019_irt", "UniSpec", "FragCast");
    assertTrue(CmdMSBooster.usesFragCast(im, true));
    assertFalse("the IM model is used only for data with ion mobility", CmdMSBooster.usesFragCast(im, false));
    final MSBoosterSettings replaced = new MSBoosterSettings(MSBoosterPanel.MODEL_KOINA, "", URL, "FragCast",
        "FragCast", "FragCast", search("Prosit_2019_irt"), search("UniSpec"), search("IM2Deep"), "auto");
    assertFalse("a search replaces the dropdown's FragCast", usesFragCast(replaced));
  }

  @Test
  public void aConfiguredRunWithAFragCastDropdownHandsFragCastTheLicense() throws Exception {
    final Path license = tmp.getRoot().toPath().resolve("fragpipe").resolve("license.dat");
    assertEquals(Collections.singletonList("FragCastLicense = " + license.toAbsolutePath().normalize()),
        licenseLines(koina(URL, "Prosit_2019_irt", "FragCast", "IM2Deep"), license));
    assertEquals("the IM model is not used for data without ion mobility", List.of(),
        licenseLines(koina(URL, "Prosit_2019_irt", "UniSpec", "FragCast"), license));
  }

  // ── the search for the best model, under Koina ──

  @Test
  public void aSearchNamesItsCandidatesInPlaceOfTheChosenModel() {
    // MSBooster splits the candidates on commas alone and drops the model a search replaces
    assertEquals(Arrays.asList(
            "findBestRtModel = true",
            "rtSearchModelsString = FragCast,Prosit_2019_irt",
            "findBestSpectraModel = true",
            "ms2SearchModelsString = FragCast,ms2pip_2021_hcd,Prosit_2020_intensity_HCD",
            "findBestImModel = true",
            "imSearchModelsString = IM2Deep",
            "KoinaURL = " + URL,
            "FragmentationType = auto"),
        CmdMSBooster.predictionParams(koina(URL, search("FragCast", "Prosit_2019_irt"),
            search("FragCast", "ms2pip_2021_hcd", "Prosit_2020_intensity_HCD"), search("IM2Deep")), true));
  }

  @Test
  public void eachPropertySearchesOnItsOwn() {
    assertEquals(Arrays.asList(
            "rtModel = Prosit_2019_irt",
            "findBestSpectraModel = true",
            "ms2SearchModelsString = UniSpec",
            "imModel = IM2Deep",
            "KoinaURL = " + URL,
            "FragmentationType = auto"),
        CmdMSBooster.predictionParams(koina(URL, OFF, search("UniSpec"), OFF), true));
  }

  @Test
  public void aSearchForTheBestImModelIsLeftOutForDataWithoutIonMobility() {
    assertEquals(Arrays.asList(
            "rtModel = Prosit_2019_irt",
            "spectraModel = Prosit_2020_intensity_HCD",
            "KoinaURL = " + URL,
            "FragmentationType = auto"),
        CmdMSBooster.predictionParams(koina(URL, OFF, OFF, search("FragCast", "IM2Deep")), false));
  }

  @Test
  public void aSearchIsIgnoredOutsideKoina() {
    // the searches belong to the Koina box; FragCast and Custom predict all three with one engine
    for (String entry : new String[]{MSBoosterPanel.MODEL_FRAGCAST, MSBoosterPanel.MODEL_CUSTOM}) {
      final MSBoosterSettings s = new MSBoosterSettings(entry, "model.zip", URL, "Prosit_2019_irt",
          "Prosit_2020_intensity_HCD", "IM2Deep", search(), search("UniSpec"), search("IM2Deep"), "auto");
      for (String line : CmdMSBooster.predictionParams(s, true)) {
        assertFalse(entry + ": " + line, line.startsWith("findBest") || line.contains("SearchModelsString"));
      }
      final String problem = settingsProblem(s);
      assertTrue(entry + ": " + problem, problem == null || !problem.contains("Find best"));
    }
  }

  @Test
  public void aSearchWithNothingTickedToTryIsRefused() {
    final String rt = settingsProblem(koina(URL, search(), OFF, OFF));
    assertNotNull(rt);
    assertTrue(rt, rt.contains("<b>Find best RT model</b> is checked"));
    final String ms2AndIm = settingsProblem(koina(URL, OFF, search(), search())); // data with ion mobility
    assertTrue(ms2AndIm, ms2AndIm.contains("<b>Find best MS2 model</b>") && ms2AndIm.contains("<b>Find best IM model</b>"));
    assertNull(settingsProblem(koina(URL, search("FragCast"), OFF, OFF)));
    assertNull("an unchecked search needs no candidate",
        settingsProblem(koina(URL, new ModelSearch(false, List.of()), OFF, OFF)));
  }

  @Test
  public void theServerUrlIsCheckedBeforeTheCandidates() {
    final String problem = settingsProblem(koina("", search(), OFF, OFF));
    assertTrue(problem, problem.startsWith("A Koina server URL is required"));
  }

  @Test
  public void fragCastAmongTheCandidatesOfASearchStartsFragCast() {
    assertTrue(usesFragCast(koina(URL, search("FragCast", "Prosit_2019_irt"), OFF, OFF)));
    assertTrue(usesFragCast(koina(URL, OFF, search("FragCast"), OFF)));
    assertTrue(usesFragCast(koina(URL, OFF, OFF, search("FragCast"))));
    assertFalse(usesFragCast(koina(URL, search("Prosit_2019_irt"), search("UniSpec"), search("IM2Deep"))));
    assertFalse("a search that does not run starts nothing", usesFragCast(koina(URL,
        new ModelSearch(false, List.of("FragCast")), new ModelSearch(false, List.of("FragCast")), OFF)));
  }

  /** The search for the best IM model runs only for data with ion mobility, as predictionParams writes it. */
  @Test
  public void theImSearchCountsOnlyForDataWithIonMobility() {
    final MSBoosterSettings im = koina(URL, OFF, OFF, search("FragCast"));
    assertTrue(CmdMSBooster.usesFragCast(im, true));
    assertFalse("FragCast is never started for an IM search MSBooster is not told of",
        CmdMSBooster.usesFragCast(im, false));
    assertTrue(CmdMSBooster.usesFragCast(koina(URL, search("FragCast"), OFF, OFF), false));

    final MSBoosterSettings nothingTicked = koina(URL, OFF, OFF, search());
    assertNotNull(CmdMSBooster.settingsProblem(nothingTicked, true));
    assertNull("a search that is never written cannot stop the run",
        CmdMSBooster.settingsProblem(nothingTicked, false));
    assertNotNull(CmdMSBooster.settingsProblem(koina(URL, search(), OFF, search()), false));
  }

  @Test
  public void ionMobilityComesFromBrukerFilesOrDiaTracersOutput() {
    assertTrue(CmdMSBooster.hasIonMobility(List.of(Paths.get("a.mzML"), Paths.get("run", "b.D"))));
    assertTrue(CmdMSBooster.hasIonMobility(List.of(Paths.get("run_diatracer.mzML"))));
    assertFalse(CmdMSBooster.hasIonMobility(List.of(Paths.get("a.mzML"), Paths.get("b.raw"), Paths.get("c.d.mzML"))));
    assertFalse(CmdMSBooster.hasIonMobility(List.of()));
  }

  /** On data without ion mobility, an IM search with FragCast names no license file: FragCast never runs. */
  @Test
  public void aConfiguredImSearchWithoutIonMobilityNamesNoLicenseFile() throws Exception {
    final Path license = tmp.getRoot().toPath().resolve("fragpipe").resolve("license.dat");
    assertEquals(Collections.emptyList(), licenseLines(koina(URL, OFF, OFF, search("FragCast")), license));
  }

  @Test
  public void anUnusableFragCastNamesWhatToChange() {
    for (MSBoosterSettings s : List.of(koina(URL, search("FragCast"), OFF, OFF),
        koina(URL, "FragCast", "UniSpec", "IM2Deep"))) {
      final String alternative = CmdMSBooster.fragCastAlternative(s);
      assertTrue(alternative, alternative.startsWith("Please choose a Koina model in place of FragCast in the RT, "
          + "MS2, and IM dropdowns") && alternative.contains("untick FragCast among the <b>Find best</b> candidates"));
    }
    assertTrue(CmdMSBooster.fragCastAlternative(settings(MSBoosterPanel.MODEL_FRAGCAST))
        .startsWith("Please choose <b>Koina</b>"));
  }

  @Test
  public void aConfiguredSearchWithFragCastNamesTheLicenseFile() throws Exception {
    final Path license = tmp.getRoot().toPath().resolve("fragpipe").resolve("license.dat");
    assertEquals(Collections.singletonList("FragCastLicense = " + license.toAbsolutePath().normalize()),
        licenseLines(koina(URL, OFF, search("FragCast", "UniSpec"), OFF), license));
  }

  @Test
  public void theChoicesAreFragCastThenTheKoinaModels() {
    final List<Map<String, String>> candidates = Arrays.asList(
        MSBoosterPanel.RT_CHOICES, MSBoosterPanel.SPECTRA_CHOICES, MSBoosterPanel.IM_CHOICES);
    final List<Map<String, String>> models = Arrays.asList(
        MSBoosterPanel.RT_MODELS, MSBoosterPanel.SPECTRA_MODELS, MSBoosterPanel.IM_MODELS);
    for (int i = 0; i < candidates.size(); i++) {
      final List<String> names = List.copyOf(candidates.get(i).values());
      assertEquals(MSBoosterPanel.MODEL_FRAGCAST, names.get(0));
      assertEquals(List.copyOf(models.get(i).values()), names.subList(1, names.size()));
      for (String name : names) {
        assertFalse(name, name.equalsIgnoreCase(MSBoosterPanel.REMOVED_MODEL_DIANN));
        assertFalse(name, name.equalsIgnoreCase(MSBoosterPanel.MODEL_CUSTOM));
      }
    }
  }

  @Test
  public void theDefaultCandidatesAreMSBoostersGeneralCollectionsWithoutDiann() {
    // MSBooster's ModelCollections: generalRTmodels, generalMS2models and generalIMmodels
    assertEquals(Arrays.asList("FragCast", "Deeplc_hela_hf", "AlphaPept_rt_generic", "Prosit_2019_irt"),
        MSBoosterPanel.DEFAULT_RT_CANDIDATES);
    assertEquals(Arrays.asList("FragCast", "ms2pip_2021_hcd", "ms2pip_ttof5600", "AlphaPept_ms2_generic",
        "Prosit_2020_intensity_CID", "Prosit_2020_intensity_HCD"), MSBoosterPanel.DEFAULT_SPECTRA_CANDIDATES);
    assertEquals(Arrays.asList("FragCast", "AlphaPept_ccs_generic", "IM2Deep"), MSBoosterPanel.DEFAULT_IM_CANDIDATES);
    // each is a candidate, listed in the order the list shows them
    assertInListOrder(MSBoosterPanel.DEFAULT_RT_CANDIDATES, MSBoosterPanel.RT_CHOICES);
    assertInListOrder(MSBoosterPanel.DEFAULT_SPECTRA_CANDIDATES, MSBoosterPanel.SPECTRA_CHOICES);
    assertInListOrder(MSBoosterPanel.DEFAULT_IM_CANDIDATES, MSBoosterPanel.IM_CHOICES);
  }

  private static void assertInListOrder(List<String> ticked, Map<String, String> candidates) {
    final List<String> names = List.copyOf(candidates.values());
    int last = -1;
    for (String name : ticked) {
      final int at = names.indexOf(name);
      assertTrue(name + " is not a candidate", at >= 0);
      assertTrue(name + " is out of list order", at > last);
      last = at;
    }
  }

  @Test
  public void theKoinaModelsAreOnlyModelsKoinaServes() {
    // the bundled engine comes before them in the choices (RT_CHOICES), not among them
    for (Map<String, String> models : Arrays.asList(
        MSBoosterPanel.RT_MODELS, MSBoosterPanel.SPECTRA_MODELS, MSBoosterPanel.IM_MODELS)) {
      for (String model : models.values()) {
        assertFalse(model, FragCast.isFragCastModel(model));
      }
    }
  }

  // ── the DIA-NN model, removed when FragPipe stopped bundling DIA-NN ──

  @Test
  public void theDropdownNoLongerOffersDiann() {
    assertFalse(MSBoosterPanel.MODELS.contains("DIA-NN"));
    assertFalse(MSBoosterPanel.MODELS.contains(MSBoosterPanel.REMOVED_MODEL_DIANN));
  }

  @Test
  public void aRequestForTheRemovedDiannModelStopsTheRun() {
    // the panel shows FragCast for it, so running would predict with a model the workflow did not
    // ask for
    assertEquals("MSBooster's DIA-NN model was removed. This workflow sets msbooster.model=DIA-NN. "
            + "Choose a model in MSBooster's Model box.",
        settingsProblem(settings(MSBoosterPanel.REMOVED_MODEL_DIANN)));
    assertEquals(CmdMSBooster.REMOVED_DIANN_MODEL_PROBLEM,
        settingsProblem(settings(MSBoosterPanel.REMOVED_MODEL_DIANN)));
  }

  @Test
  public void noOfferedEntryIsRefusedAsTheRemovedDiannModel() {
    for (String entry : MSBoosterPanel.MODELS) {
      assertNotEquals(entry, CmdMSBooster.REMOVED_DIANN_MODEL_PROBLEM,
          settingsProblem(settings(entry)));
    }
  }
}
