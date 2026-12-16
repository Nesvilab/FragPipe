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
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.junit.Assume;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.fragpipe.api.PropsFile;
import org.nesvilab.fragpipe.cmd.CmdPhilosopherFilter.Flags;
import org.nesvilab.fragpipe.cmd.CmdPhilosopherFilter.Method;
import org.nesvilab.fragpipe.cmd.CmdPhilosopherFilter.Thresholds;
import org.nesvilab.fragpipe.tools.philosopher.GroupFdr;
import org.nesvilab.utils.StringUtils;
import org.nesvilab.utils.UsageTrigger;

/**
 * The flags philosopher filter gets from the FDR filter and report panel: the Filter field's flags without the four
 * FDR thresholds, the method flags and --picked, then the flag of the Method row and its picked protein FDR, then the
 * thresholds of the FDR row, always passed; and the built-in workflows, which set the method, the picked protein FDR
 * and the thresholds in their own keys only.
 */
public class CmdPhilosopherFilterTest {

  private static final Thresholds DEFAULTS = new Thresholds(0.01, 0.01, 0.01, 0.01);
  private static final List<String> KEYS = List.of("phi-report.psm-fdr", "phi-report.ion-fdr",
      "phi-report.pep-fdr", "phi-report.prot-fdr");
  private static final String METHOD_KEY = "phi-report.filter-method";
  private static final String PICKED_KEY = "phi-report.picked-fdr";

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void theMethodPickedAndThresholdsFollowTheFilterFieldsFlags() {
    final Flags flags = CmdPhilosopherFilter.flags("--mapmods", Method.SEQUENTIAL, true,
        new Thresholds(0.01, 0.02, 0.05, 1), false);
    assertEquals(List.of("--mapmods", "--sequential", "--picked", "--psm", "0.01", "--ion", "0.02", "--pep", "0.05",
        "--prot", "1"), flags.args());
    assertEquals(List.of(), flags.ignored());
  }

  @Test
  public void anEmptyFilterFieldStillPassesTheMethodAndThresholds() {
    for (String text : new String[] {null, "", "   "}) {
      assertEquals(String.valueOf(text), List.of("--sequential", "--psm", "0.01", "--ion", "0.01", "--pep", "0.01",
          "--prot", "0.01"), CmdPhilosopherFilter.flags(text, Method.SEQUENTIAL, false, DEFAULTS, false).args());
    }
  }

  /** 2D passes --2d and filters at protein FDR 0.01, whatever the FDR row's protein FDR; --picked follows it. */
  @Test
  public void twoDFiltersAtProteinFdr001() {
    final Flags flags = CmdPhilosopherFilter.flags("--mapmods", Method.TWO_D, false,
        new Thresholds(0.02, 0.03, 0.04, 1), false);
    assertEquals(List.of("--mapmods", "--2d", "--psm", "0.02", "--ion", "0.03", "--pep", "0.04", "--prot", "0.01"),
        flags.args());
    assertEquals(List.of(), flags.ignored());
    assertEquals(List.of("--2d", "--picked", "--psm", "0.01", "--ion", "0.01", "--pep", "0.01", "--prot", "0.01"),
        CmdPhilosopherFilter.flags("", Method.TWO_D, true, DEFAULTS, false).args());
  }

  @Test
  public void theFilterFieldsThresholdsAreIgnored() {
    final Flags flags = CmdPhilosopherFilter.flags(
        "--prot 0.05 --psm=0.05 --group --ion 0.02 --pep 0.03 --mapmods", Method.SEQUENTIAL, false, DEFAULTS, false);
    assertEquals(List.of("--group", "--mapmods", "--sequential", "--psm", "0.01", "--ion", "0.01", "--pep", "0.01",
        "--prot", "0.01"), flags.args());
    assertEquals(List.of("--prot 0.05", "--psm=0.05", "--ion 0.02", "--pep 0.03"), flags.ignored());
  }

  /** The Method row sets the method: --sequential and --2d typed in the Filter field are left out, and named. */
  @Test
  public void theFilterFieldsMethodFlagsAreIgnored() {
    final Flags flags = CmdPhilosopherFilter.flags("--sequential --group --2d --sequential=false", Method.TWO_D,
        false, DEFAULTS, false);
    assertEquals(List.of("--group", "--2d", "--psm", "0.01", "--ion", "0.01", "--pep", "0.01", "--prot", "0.01"),
        flags.args());
    assertEquals(List.of("--sequential", "--2d", "--sequential=false"), flags.ignored());
  }

  /** The Picked protein FDR check box sets --picked: --picked typed in the Filter field is left out, and named. */
  @Test
  public void theFilterFieldsPickedIsIgnored() {
    final Flags unchecked = CmdPhilosopherFilter.flags("--picked --mapmods --picked=true", Method.SEQUENTIAL, false,
        DEFAULTS, false);
    assertEquals(List.of("--mapmods", "--sequential", "--psm", "0.01", "--ion", "0.01", "--pep", "0.01", "--prot",
        "0.01"), unchecked.args());
    assertEquals(List.of("--picked", "--picked=true"), unchecked.ignored());
    final Flags checked = CmdPhilosopherFilter.flags("--picked", Method.SEQUENTIAL, true, DEFAULTS, false);
    assertEquals(List.of("--sequential", "--picked", "--psm", "0.01", "--ion", "0.01", "--pep", "0.01", "--prot",
        "0.01"), checked.args());
    assertEquals(List.of("--picked"), checked.ignored());
  }

  /** --pepProb and --protProb are other flags, which the Filter field keeps. */
  @Test
  public void probabilityThresholdsAreKept() {
    final Flags flags = CmdPhilosopherFilter.flags("--pepProb 0.5 --protProb 0.9 --minPepLen 8", Method.SEQUENTIAL,
        false, DEFAULTS, false);
    assertEquals(List.of("--pepProb", "0.5", "--protProb", "0.9", "--minPepLen", "8", "--sequential", "--psm",
        "0.01", "--ion", "0.01", "--pep", "0.01", "--prot", "0.01"), flags.args());
    assertEquals(List.of(), flags.ignored());
  }

  /** A threshold flag without a value drops only itself, not the flag that follows. */
  @Test
  public void aThresholdFlagWithoutAValueDropsOnlyItself() {
    final Flags flags = CmdPhilosopherFilter.flags("--prot --group --psm", Method.SEQUENTIAL, false, DEFAULTS, false);
    assertEquals(List.of("--group", "--sequential", "--psm", "0.01", "--ion", "0.01", "--pep", "0.01", "--prot",
        "0.01"), flags.args());
    assertEquals(List.of("--prot", "--psm"), flags.ignored());
  }

  /**
   * Without the prot.xml, the filter has no protein list: no --prot, no method, whichever is chosen, and no --picked.
   */
  @Test
  public void withoutTheProtXmlThereIsNoProteinFdrMethodOrPicked() {
    for (Method method : Method.values()) {
      final Flags flags = CmdPhilosopherFilter.flags("--sequential --picked --mapmods --prot 0.05", method, true,
          new Thresholds(0.01, 0.01, 0.01, 0.05), true);
      assertEquals(method.label, List.of("--mapmods", "--psm", "0.01", "--ion", "0.01", "--pep", "0.01"),
          flags.args());
      assertEquals(method.label, List.of("--sequential", "--picked", "--prot 0.05"), flags.ignored());
    }
  }

  /** --razor is left out of the text: the command adds it with the prot.xml. */
  @Test
  public void razorIsLeftOutOfTheText() {
    assertEquals(List.of("--mapmods", "--sequential", "--psm", "0.01", "--ion", "0.01", "--pep", "0.01", "--prot",
        "0.01"), CmdPhilosopherFilter.flags("--razor --mapmods", Method.SEQUENTIAL, false, DEFAULTS, false).args());
  }

  @Test
  public void otherFlagsKeepTheirValues() {
    assertEquals(List.of("--mods", "M:15.9949,n:42.0106", "--sequential", "--psm", "0.01", "--ion", "0.01", "--pep",
        "0.01", "--prot", "0.01"), CmdPhilosopherFilter.flags("--mods M:15.9949,n:42.0106 --prot 1",
        Method.SEQUENTIAL, false, DEFAULTS, false).args());
  }

  @Test
  public void eachMethodIsFoundByItsLabelInAnyCase() {
    assertEquals(Method.SEQUENTIAL, Method.ofLabel("Sequential"));
    assertEquals(Method.SEQUENTIAL, Method.ofLabel(" sequential "));
    assertEquals(Method.TWO_D, Method.ofLabel("2D"));
    assertEquals(Method.TWO_D, Method.ofLabel("2d"));
    assertNull(Method.ofLabel("--2d"));
    assertNull(Method.ofLabel(""));
    assertNull(Method.ofLabel(null));
  }

  /** The Group FDR row's flags follow the Filter field's, the method's and --picked, before the thresholds. */
  @Test
  public void theGroupFdrFlagsFollowTheFilterFieldsFlags() {
    final Flags flags = CmdPhilosopherFilter.flags("--mapmods", Method.SEQUENTIAL, true, DEFAULTS, false,
        new GroupFdr.Setting(GroupFdr.Mode.MODIFICATIONS, "M:15.9949,n:42.0106"));
    assertEquals(List.of("--mapmods", "--sequential", "--picked", "--group", "mods", "--mods", "M:15.9949,n:42.0106", "--psm",
        "0.01", "--ion", "0.01", "--pep", "0.01", "--prot", "0.01"), flags.args());
    assertEquals(List.of(), flags.replaced());
    assertEquals(List.of("--sequential", "--group", "pe", "--psm", "0.01", "--ion", "0.01", "--pep", "0.01", "--prot",
            "0.01"),
        CmdPhilosopherFilter.flags("", Method.SEQUENTIAL, false, DEFAULTS, false,
            new GroupFdr.Setting(GroupFdr.Mode.PROTEIN_EVIDENCE, "")).args());
  }

  /**
   * The group FDR filters with the Sequential method only: while the row is not None, 2D gives --sequential and the FDR
   * row's protein FDR, not the 2D method's 0.01. At None, 2D stays 2D.
   */
  @Test
  public void aGroupFdrFiltersSequentiallyWhateverTheMethod() {
    final Thresholds thresholds = new Thresholds(0.01, 0.02, 0.03, 0.05);
    for (GroupFdr.Mode mode : List.of(GroupFdr.Mode.ENZYMATIC_TERMINI, GroupFdr.Mode.PROTEIN_EVIDENCE,
        GroupFdr.Mode.MODIFICATIONS)) {
      final Flags flags = CmdPhilosopherFilter.flags("--2d --mapmods", Method.TWO_D, true, thresholds, false,
          new GroupFdr.Setting(mode, ""));
      assertEquals(mode.label, List.of("--mapmods", "--sequential", "--picked", "--group", mode.value, "--psm", "0.01",
          "--ion", "0.02", "--pep", "0.03", "--prot", "0.05"), flags.args());
      assertEquals(mode.label, List.of("--2d"), flags.ignored());
      // without the prot.xml, neither method's flag nor the protein FDR is passed, as at None
      assertEquals(mode.label, List.of("--group", mode.value, "--psm", "0.01", "--ion", "0.02", "--pep", "0.03"),
          CmdPhilosopherFilter.flags("", Method.TWO_D, true, thresholds, true, new GroupFdr.Setting(mode, "")).args());
    }
    assertEquals(List.of("--2d", "--psm", "0.01", "--ion", "0.02", "--pep", "0.03", "--prot", "0.01"),
        CmdPhilosopherFilter.flags("", Method.TWO_D, false, thresholds, false, GroupFdr.Setting.NONE).args());
  }

  /** While the row is not None, the Filter field's --group and --mods give way to it, with their values. */
  @Test
  public void theRowReplacesTheFilterFieldsGroupFlags() {
    final Flags flags = CmdPhilosopherFilter.flags("--group --mods S:79.9663 --mapmods --mods=K:114.0429",
        Method.SEQUENTIAL, false, DEFAULTS, false, new GroupFdr.Setting(GroupFdr.Mode.ENZYMATIC_TERMINI, "M:15.9949"));
    assertEquals(List.of("--mapmods", "--sequential", "--group", "ntt", "--psm", "0.01", "--ion", "0.01", "--pep",
        "0.01", "--prot", "0.01"), flags.args());
    assertEquals(List.of("--group", "--mods S:79.9663", "--mods=K:114.0429"), flags.replaced());
    assertEquals(List.of(), flags.ignored());
    final String warning = CmdPhilosopherFilter.replacedWarning(flags.replaced());
    assertTrue(warning, warning.startsWith("WARNING: "));
    assertTrue(warning, warning.contains("sets --group, --mods S:79.9663, --mods=K:114.0429, which are ignored"));
    assertTrue(warning, warning.contains("Group FDR row"));
    assertNull(CmdPhilosopherFilter.replacedWarning(List.of()));
  }

  /** With the row at None, the Filter field's group flags pass as typed. */
  @Test
  public void withTheRowAtNoneTheFilterFieldsGroupFlagsPass() {
    final Flags flags = CmdPhilosopherFilter.flags("--mods M:15.9949", Method.SEQUENTIAL, false, DEFAULTS, false,
        GroupFdr.Setting.NONE);
    assertEquals(List.of("--mods", "M:15.9949", "--sequential", "--psm", "0.01", "--ion", "0.01", "--pep", "0.01",
        "--prot", "0.01"), flags.args());
    assertEquals(List.of(), flags.replaced());
  }

  /**
   * One philosopher filter per experiment: the flags, then the decoy tag and the experiment's folder, and with the
   * prot.xml, the prot.xml and --razor; an experiment after the first reads the first one's database and protein bins.
   */
  @Test
  public void eachExperimentGetsTheFlagsThenItsFiles() throws Exception {
    final Path wd = tmp.getRoot().toPath();
    final Path protxml = wd.resolve("combined.prot.xml");
    final Map<LcmsFileGroup, Path> groups = new LinkedHashMap<>();
    groups.put(new LcmsFileGroup("A", List.of(lcms(wd, "A"))), protxml);
    groups.put(new LcmsFileGroup("B", List.of(lcms(wd, "B"))), protxml);
    final List<String> flags = CmdPhilosopherFilter.flags("--mapmods --prot 0.05", Method.SEQUENTIAL, true,
        DEFAULTS, false).args();

    final CmdPhilosopherFilter cmd = new CmdPhilosopherFilter(true, wd);
    assertTrue(cmd.configure(null, 4, 2, new UsageTrigger("philosopher", "Philosopher"), "rev_", flags, false,
        groups, lcms(wd, "A")));
    final List<List<String>> commands = commands(cmd);
    assertEquals(List.of(List.of("philosopher", "filter", "--mapmods", "--sequential", "--picked", "--psm", "0.01",
            "--ion", "0.01", "--pep", "0.01", "--prot", "0.01", "--tag", "rev_", "--pepxml", wd.resolve("A").toString(),
            "--protxml", protxml.toString(), "--razor"),
        List.of("philosopher", "filter", "--mapmods", "--sequential", "--picked", "--psm", "0.01", "--ion", "0.01",
            "--pep", "0.01", "--prot", "0.01", "--tag", "rev_", "--pepxml", wd.resolve("B").toString(), "--dbbin",
            wd.resolve("A").toString(), "--protxml", protxml.toString(), "--probin", wd.resolve("A").toString(),
            "--razor")), commands);
  }

  @Test
  public void withoutTheProtXmlTheCommandHasNoProteinList() throws Exception {
    final Path wd = tmp.getRoot().toPath();
    final Map<LcmsFileGroup, Path> groups = Map.of(new LcmsFileGroup("A", List.of(lcms(wd, "A"))),
        wd.resolve("combined.prot.xml"));
    final List<String> flags = CmdPhilosopherFilter.flags("--mapmods", Method.SEQUENTIAL, true, DEFAULTS, true)
        .args();

    final CmdPhilosopherFilter cmd = new CmdPhilosopherFilter(true, wd);
    assertTrue(cmd.configure(null, 4, 2, new UsageTrigger("philosopher", "Philosopher"), "rev_", flags, true,
        groups, lcms(wd, "A")));
    assertEquals(List.of(List.of("philosopher", "filter", "--mapmods", "--psm", "0.01", "--ion", "0.01", "--pep",
        "0.01", "--tag", "rev_", "--pepxml", wd.resolve("A").toString())), commands(cmd));
  }

  /**
   * An LC-MS file of experiment {@code group}. Its group is named outright: {@code InputLcmsFile.getGroup} reads the
   * DIA-NN, FragSpecLib and FragDIA panels from the bus, which this test does not build.
   */
  private static InputLcmsFile lcms(Path wd, String group) {
    return new InputLcmsFile(wd.resolve(group + ".mzML"), group, null, "DDA") {
      @Override
      public String getGroup() {
        return group;
      }
    };
  }

  private static List<List<String>> commands(CmdPhilosopherFilter cmd) {
    return cmd.getBuilderDescriptor().pbis.stream().map(pbi -> pbi.pb.command()).collect(Collectors.toList());
  }

  @Test
  public void theWarningNamesTheIgnoredFlags() {
    assertNull(CmdPhilosopherFilter.ignoredWarning(List.of()));
    final String one = CmdPhilosopherFilter.ignoredWarning(List.of("--prot 0.01"));
    assertTrue(one, one.startsWith("WARNING: "));
    assertTrue(one, one.contains("sets --prot 0.01, which is ignored"));
    assertTrue(one, one.contains("The Method and FDR rows"));
    final String two = CmdPhilosopherFilter.ignoredWarning(List.of("--sequential", "--psm=0.05"));
    assertTrue(two, two.contains("sets --sequential, --psm=0.05, which are ignored"));
    final String picked = CmdPhilosopherFilter.ignoredWarning(List.of("--picked"));
    assertTrue(picked, picked.contains("the picked protein FDR"));
  }

  /**
   * Every built-in workflow, and the example job, sets its method in its key, Sequential or 2D, the picked protein FDR
   * in its key, true or false, and the four thresholds in theirs, each from 0.001 to 1 as the spinners allow, the
   * protein FDR of a 2D workflow 0.01, which sets no group FDR, and none of them in its Filter field, where it would be
   * ignored.
   */
  @Test
  public void builtInWorkflowsSetTheMethodPickedAndThresholdsInTheirKeysOnly() throws Exception {
    final Path dir = Paths.get("..", "workflows");
    Assume.assumeTrue("no built-in workflows next to the GUI project", Files.isDirectory(dir));
    final List<Path> workflows = new ArrayList<>();
    try (Stream<Path> s = Files.list(dir)) {
      workflows.addAll(s.filter(p -> p.toString().endsWith(".workflow")).sorted().collect(Collectors.toList()));
    }
    final Path exampleJob = Paths.get("..", "jobs", "example_job.workflow");
    if (Files.exists(exampleJob)) {
      workflows.add(exampleJob);
    }
    assertFalse(workflows.isEmpty());
    for (Path wf : workflows) {
      final PropsFile workflow = new PropsFile(wf, "test");
      workflow.load();
      final String methodLabel = workflow.getProperty(METHOD_KEY);
      final Method method = Method.ofLabel(methodLabel);
      assertTrue(wf + ": " + METHOD_KEY + "=" + methodLabel, method != null && method.label.equals(methodLabel));
      final String picked = workflow.getProperty(PICKED_KEY);
      assertTrue(wf + ": " + PICKED_KEY + "=" + picked, "true".equals(picked) || "false".equals(picked));
      for (String key : KEYS) {
        final String value = workflow.getProperty(key);
        assertTrue(wf + " lacks " + key, value != null);
        final double d = Double.parseDouble(value);
        assertTrue(wf + ": " + key + "=" + value, d >= 0.001 && d <= 1);
      }
      if (method == Method.TWO_D) {
        assertEquals(wf.toString(), CmdPhilosopherFilter.TWO_D_PROT_FDR,
            Double.parseDouble(workflow.getProperty("phi-report.prot-fdr")), 0);
        // the group FDR filters with the Sequential method only
        assertEquals(wf.toString(), GroupFdr.Mode.NONE, GroupFdr.Mode.ofSaved(workflow.getProperty(GroupFdr.KEY)));
      }
      final String filter = workflow.getProperty("phi-report.filter", "");
      final List<String> tokens = StringUtils.isNullOrWhitespace(filter) ? List.of()
          : StringUtils.splitCommandLine(filter);
      for (String flag : Stream.of(CmdPhilosopherFilter.THRESHOLD_FLAGS, CmdPhilosopherFilter.METHOD_FLAGS,
          List.of(CmdPhilosopherFilter.PICKED_FLAG)).flatMap(List::stream).collect(Collectors.toList())) {
        assertTrue(wf + ": phi-report.filter=" + filter,
            tokens.stream().noneMatch(t -> t.equals(flag) || t.startsWith(flag + "=")));
      }
    }
  }
}
