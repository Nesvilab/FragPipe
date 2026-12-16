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

package org.nesvilab.fragpipe;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.fragpipe.Edition.COMMERCIAL_LICENSE;

import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.List;
import java.util.function.Supplier;
import org.junit.Rule;
import org.junit.Test;
import org.nesvilab.fragpipe.cmd.CmdDeNovo;
import org.nesvilab.fragpipe.cmd.CmdDeNovo.Source;
import org.nesvilab.fragpipe.messages.NoteConfigFragCast;
import org.nesvilab.fragpipe.messages.NoteConfigFragDia;
import org.nesvilab.fragpipe.messages.NoteConfigFragNovo;
import org.nesvilab.fragpipe.messages.NoteConfigStatics;

/**
 * A run that would start FragDIA, FragNovo or FragCast while it cannot be used here is refused before
 * it starts, in the GUI and headless alike, and only such a run: their controls are greyed out, but a
 * workflow or the UI cache can still turn on a step that runs one. Each refusal names the step, why
 * the engine cannot be used, and what to change. A run that starts one hands it the license file only
 * when it is a commercial build.
 */
public class FragpipeRunEngineRefusalTest {

  private static final String PATH = "/tools/engine";
  private static final String NA = "N/A";
  private static final List<String> DIA = List.of("DDA", "DIA");
  private static final String NO_LICENSE = "No license file found.";

  @Rule
  public final NoteConfigStatics statics = new NoteConfigStatics();

  @Test
  public void refusesFragDiaWhenItCannotBeUsed() {
    final NoteConfigFragDia unusable = new NoteConfigFragDia(PATH, "0.2.0", COMMERCIAL_LICENSE, NA, NA, NA, false,
        NO_LICENSE, null);
    final String refusal = "FragDIA is selected in the Quant tab, but it cannot be used: The FragDIA license is "
        + "not valid: " + NO_LICENSE + "\nSelect DIA-NN in the Quant tab instead, or uncheck \"Run DIA Analysis\""
        + " there.";
    assertEquals(refusal, FragpipeRun.fragDiaRefusal(true, DIA, unusable, false));
    assertEquals(refusal + "\nIn a headless run, set it in the workflow file instead: diann.run-diann=true, or "
        + "dia.run-dia-quant=false", FragpipeRun.fragDiaRefusal(true, List.of("DIA-Quant"), unusable, true));
  }

  /** Only a run that would start FragDIA: it is the engine, and a file is typed DIA or DIA-Quant. */
  @Test
  public void allowsARunThatDoesNotStartFragDia() {
    final NoteConfigFragDia unusable = NoteConfigFragDia.unsupportedPlatform();
    assertNull(FragpipeRun.fragDiaRefusal(false, DIA, unusable, false));
    assertNull(FragpipeRun.fragDiaRefusal(true, List.of("DDA"), unusable, false));
    assertNull(FragpipeRun.fragDiaRefusal(true, DIA,
        new NoteConfigFragDia(PATH, "0.2.0", COMMERCIAL_LICENSE, NA, NA, NA, true, null, null), false));
  }

  /** A note never posted means the Config tab never checked the engine, which is not taken as usable. */
  @Test
  public void anEngineNeverCheckedIsNotUsable() {
    assertEquals("FragDIA is selected in the Quant tab, but it cannot be used: FragDIA was not checked on "
            + "the Config tab.\nSelect DIA-NN in the Quant tab instead, or uncheck \"Run DIA Analysis\""
            + " there.",
        FragpipeRun.fragDiaRefusal(true, DIA, null, false));
    assertTrue(FragpipeRun.fragNovoRefusal(true, true, List.of(), null, false)
        .contains("FragNovo was not checked on the Config tab."));
    assertTrue(FragpipeRun.fragCastRefusal("FragCast", false, false, true, null, Edition.FRAGPIPE, false)
        .contains("FragCast was not checked on the Config tab."));
  }

  @Test
  public void refusesLocalDeNovoSequencingWhenFragNovoCannotBeUsed() {
    final NoteConfigFragNovo unusable = NoteConfigFragNovo.unsupportedPlatform();
    final String refusal = "De novo sequencing is checked in the De Novo tab, but FragNovo cannot be used: FragNovo is "
        + "available for Windows and Linux only.\nUncheck \"De novo sequencing (FragNovo)\" in the De Novo tab.";
    assertEquals(refusal, FragpipeRun.fragNovoRefusal(true, true, List.of(), unusable, false));
    assertEquals(refusal + "\nIn a headless run, set it in the workflow file instead: fragnovo.run-fragnovo=false",
        FragpipeRun.fragNovoRefusal(true, true, List.of(), unusable, true));
    assertNull(FragpipeRun.fragNovoRefusal(false, true, List.of(), unusable, true));
    assertNull(FragpipeRun.fragNovoRefusal(true, true, List.of(),
        new NoteConfigFragNovo(PATH, "0.3.0", COMMERCIAL_LICENSE, NA, NA, NA, true, null, null), true));
  }

  /**
   * On the server, FragNovo-client predicts with the built-in model or LoRA weights without FragNovo here: only
   * fine-tuning, adding the predictions to the FASTA and merging them into psm.tsv run FragNovo on this computer.
   */
  @Test
  public void refusesDeNovoSequencingOnTheServerOnlyForWhatRunsFragNovoHere() {
    final NoteConfigFragNovo unusable = NoteConfigFragNovo.unsupportedPlatform();
    assertEquals(List.of(), CmdDeNovo.serverRunLocalSteps(Source.BUILT_IN, false, false));
    assertEquals(List.of(), CmdDeNovo.serverRunLocalSteps(Source.LORA_WEIGHTS, false, false));
    assertEquals(List.of("choose the runs to fine-tune on"),
        CmdDeNovo.serverRunLocalSteps(Source.FINE_TUNE_ONLY, true, false));
    assertEquals(List.of("add the predictions to the FASTA"),
        CmdDeNovo.serverRunLocalSteps(Source.BUILT_IN, true, false));
    // a run that merges adds to the FASTA, after the merge, only the predictions that differ from the search
    final List<String> all = CmdDeNovo.serverRunLocalSteps(Source.FINE_TUNE_AND_PREDICT, true, true);
    assertEquals(List.of("choose the runs to fine-tune on", "merge the predictions into psm.tsv",
        "add the de novo peptides that differ from the database search to the FASTA"), all);

    assertNull(FragpipeRun.fragNovoRefusal(true, false, List.of(), unusable, false));
    assertEquals("De novo sequencing on the remote server is checked in the De Novo tab, and FragNovo runs on this "
            + "computer to choose the runs to fine-tune on, merge the predictions into psm.tsv and add the de novo "
            + "peptides that differ from the database search to the FASTA, but it cannot be used here: FragNovo is "
            + "available for Windows and Linux only.\nUncheck \"De novo sequencing (FragNovo)\" in the De Novo tab.",
        FragpipeRun.fragNovoRefusal(true, false, all, unusable, false));
    final String merge = FragpipeRun.fragNovoRefusal(true, false,
        CmdDeNovo.serverRunLocalSteps(Source.BUILT_IN, false, true), unusable, true);
    assertTrue(merge, merge.startsWith("De novo sequencing on the remote server is checked in the De Novo tab, and "
        + "FragNovo runs on this computer to merge the predictions into psm.tsv, but it cannot be used here: "));
    assertTrue(merge, merge.endsWith("\nIn a headless run, set it in the workflow file instead: "
        + "fragnovo.run-fragnovo=false"));
  }

  /**
   * Only a commercial build checks a license, so only it is handed one: an academic FragDIA 0.2.0 or FragNovo 0.3.0
   * stops on --license, and MSBooster 1.8.0 on FragCastLicense. The license file is not even looked for then.
   */
  @Test
  public void onlyACommercialEngineIsHandedTheLicenseFile() {
    final Path license = Paths.get("/opt/fragpipe/license.dat");
    assertEquals(license, FragpipeRun.engineLicense(COMMERCIAL_LICENSE, () -> license));
    assertNull("none found", FragpipeRun.engineLicense(COMMERCIAL_LICENSE, () -> null));
    final Supplier<Path> unasked = () -> {
      throw new AssertionError("an academic build is not handed a license file");
    };
    assertNull(FragpipeRun.engineLicense(Edition.ACADEMIC_LICENSE, unasked));
    assertNull("not checked on the Config tab", FragpipeRun.engineLicense(null, unasked));
    assertNull(FragpipeRun.engineLicense(NA, unasked));
  }

  @Test
  public void refusesMsBoosterPredictingWithFragCastWhenFragCastCannotBeUsed() {
    final NoteConfigFragCast unusable = unusableFragCast();
    final String refusal = "MSBooster in the Validation tab predicts with Custom, which FragCast runs, but FragCast "
        + "cannot be used: The FragCast license is not valid: " + NO_LICENSE
        + "\nChoose Koina as MSBooster's model, or uncheck \"Rescoring (MSBooster)\".";
    assertEquals(refusal, FragpipeRun.fragCastRefusal("Custom", false, false, true, unusable, Edition.FRAGPIPE, false));
    assertEquals(refusal + "\nIn a headless run, set it in the workflow file instead: msbooster.model=Koina, or "
        + "msbooster.run-msbooster=false",
        FragpipeRun.fragCastRefusal("Custom", false, false, true, unusable, Edition.FRAGPIPE, true));
    assertNull("MSBooster is off or predicts with Koina",
        FragpipeRun.fragCastRefusal(null, false, false, true, unusable, Edition.FRAGPIPE, false));
  }

  /**
   * Under Koina, FragCast runs as a dropdown's model or as a candidate of a search for the best model, which are
   * what to change.
   */
  @Test
  public void refusesTheKoinaBoxUsingFragCastWhenFragCastCannotBeUsed() {
    final NoteConfigFragCast unusable = unusableFragCast();
    final String refusal = "MSBooster in the Validation tab uses FragCast in its Koina box, but FragCast cannot be "
        + "used: The FragCast license is not valid: " + NO_LICENSE
        + "\nChoose a Koina model in place of FragCast in the RT, MS2, and IM dropdowns of MSBooster's Koina box, "
        + "and untick FragCast among the \"Find best\" candidates, or uncheck \"Rescoring (MSBooster)\".";
    assertEquals(refusal, FragpipeRun.fragCastRefusal("Koina", false, false, true, unusable, Edition.FRAGPIPE, false));
    assertEquals(refusal + "\nIn a headless run, set it in the workflow file instead: msbooster.rt-model, "
            + "msbooster.spectra-model and msbooster.im-model to Koina models, and msbooster.rt-search-models, "
            + "msbooster.spectra-search-models and msbooster.im-search-models without FragCast, or "
            + "msbooster.run-msbooster=false",
        FragpipeRun.fragCastRefusal("Koina", false, false, true, unusable, Edition.FRAGPIPE, true));
  }

  /** Transfer learning and library prediction run FragCast unless the Config tab's checkbox selects a prediction server. */
  @Test
  public void refusesLocalTransferLearningAndPredictionWhenFragCastCannotBeUsed() {
    final NoteConfigFragCast unusable = unusableFragCast();
    final String because = " on this computer, but FragCast cannot be used: "
        + "The FragCast license is not valid: " + NO_LICENSE;
    assertEquals("\"Transfer Learning\" is checked in the Library Builder tab, and FragCast runs it"
            + because + "\nUncheck it, or check \"Use an AlphaPeptDeep prediction server\" in the Config tab.",
        FragpipeRun.fragCastRefusal(null, true, false, true, unusable, Edition.FRAGPIPE, false));
    assertEquals("\"Transfer Learning\" and \"Predicted Library\" are checked in the Library "
            + "Builder tab, and FragCast runs them" + because + "\nUncheck them.\n"
            + "In a headless run, set it in the workflow file instead: transfer-learning.run-transfer-learning=false "
            + "and pred-spec-lib.run-pred-spec-lib=false",
        FragpipeRun.fragCastRefusal(null, true, true, true, unusable, Edition.FRAGPIPEPLUS, true));
    assertEquals("\"Predicted Library\" is checked in the Library Builder tab, and FragCast runs it"
            + because + "\nUncheck it.",
        FragpipeRun.fragCastRefusal(null, false, true, true, unusable, Edition.FRAGPIPEPLUS, false));
    assertNull("a prediction server runs them",
        FragpipeRun.fragCastRefusal(null, true, true, false, unusable, Edition.FRAGPIPE, false));
  }

  @Test
  public void eachStepThatWouldStartAnUnusableEngineIsNamed() {
    final String both = FragpipeRun.fragCastRefusal("FragCast", false, true, true, unusableFragCast(),
        Edition.FRAGPIPE, false);
    assertTrue(both, both.startsWith("MSBooster in the Validation tab predicts with FragCast,"));
    assertTrue(both, both.contains("\n\n\"Predicted Library\" is checked in the Library Builder tab,"));

    assertNull(FragpipeRun.engineRefusal(null, null, null));
    assertEquals("a\n\nb", FragpipeRun.engineRefusal("a", null, "b"));
    assertNull(FragpipeRun.msBoosterFragCastModel(null, false));
  }

  @Test
  public void allowsAUsableFragCast() {
    final NoteConfigFragCast usable = new NoteConfigFragCast(PATH, "0.2.0", COMMERCIAL_LICENSE, NA, NA, NA, true, null,
        null);
    assertNull(FragpipeRun.fragCastRefusal("FragCast", true, true, true, usable, Edition.FRAGPIPEPLUS, true));
  }

  private static NoteConfigFragCast unusableFragCast() {
    return new NoteConfigFragCast(PATH, "0.2.0", COMMERCIAL_LICENSE, NA, NA, NA, false, NO_LICENSE, null);
  }
}
