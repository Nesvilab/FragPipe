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

package org.nesvilab.fragpipe.tools.ptmprophetrs;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.PropsFile;

/**
 * A workflow file with settings of the removed PTMProphet loads with a warning and with PTM site localization off; one
 * without loads as it is. The settings are what FragPipe loads into the UI from the file.
 */
public class RemovedPtmProphetTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void aWorkflowWithPtmProphetSettingsWarnsAndLoadsWithLocalizationOff() throws IOException {
    final PropsFile workflow = load("old.workflow",
        "ptmprophet-rs.cmdline=--no-stack --static --frag-ppm-tol 10 --em 1 --n-ions b --mods STY\\:79.966331,M\\:15.9949 --min-prob 0.5",
        "ptmprophet-rs.override-defaults=false",
        "peptide-prophet.combine-pepxml=false",
        "ptmprophet.cmdline=NOSTACK KEEPOLD STATIC FRAGPPMTOL\\=10 EM\\=1 NIONS\\=b STY\\:79.966331,M\\:15.9949 MINPROB\\=0.5",
        "ptmprophet.engine-ptmprophet=false",
        "ptmprophet.override-defaults=false",
        "ptmprophet.run-ptmprophet=true");

    assertEquals(List.of("WARNING: PTMProphet was removed from FragPipe; PTM site localization now uses"
            + " PTMProphet-rs, a Rust port of PTMProphet. This workflow's ptmprophet.* settings are ignored, and PTM"
            + " site localization is off. Turn on 'PTM site localization' on the Validation tab to"
            + " localize sites."),
        RemovedPtmProphet.workflowNotes("FragPipe", workflow));
    final Map<String, String> settings = settings(workflow);
    RemovedPtmProphet.turnOffLocalization(settings);
    assertEquals("false", settings.get("ptmprophet-rs.run-ptmprophet-rs"));
  }

  @Test
  public void aWorkflowWithoutPtmProphetSettingsLoadsAsItIs() throws IOException {
    final PropsFile workflow = load("new.workflow",
        "ptmprophet-rs.cmdline=--no-stack --static --frag-ppm-tol 10 --em 1 --n-ions b --mods STY\\:79.966331,M\\:15.9949 --min-prob 0.5",
        "ptmprophet-rs.override-defaults=false",
        "ptmprophet-rs.run-ptmprophet-rs=true",
        "peptide-prophet.combine-pepxml=false");

    assertTrue(RemovedPtmProphet.workflowNotes("FragPipe", workflow).isEmpty());
    final Map<String, String> settings = settings(workflow);
    final Map<String, String> loaded = new HashMap<>(settings);
    RemovedPtmProphet.turnOffLocalization(settings);
    assertEquals(loaded, settings);
    assertEquals("true", settings.get("ptmprophet-rs.run-ptmprophet-rs"));
  }

  @Test
  public void aRunLeavesOutTheWarningOnceLocalizationIsOnAgain() {
    final List<String> notes = List.of("WARNING: another setting is ignored.",
        RemovedPtmProphet.workflowNotes("FragPipe", Map.of("ptmprophet.run-ptmprophet", "true")).get(0));

    assertEquals(notes, RemovedPtmProphet.runNotes(notes, false));
    assertEquals(List.of("WARNING: another setting is ignored."), RemovedPtmProphet.runNotes(notes, true));
  }

  /** Loads a workflow file of these lines as FragPipe loads one. */
  private PropsFile load(String name, String... lines) throws IOException {
    final Path file = tmp.getRoot().toPath().resolve(name);
    Files.write(file, List.of(lines), StandardCharsets.UTF_8);
    final PropsFile workflow = new PropsFile(file, "test");
    workflow.load();
    return workflow;
  }

  private static Map<String, String> settings(Properties workflow) {
    final Map<String, String> settings = new HashMap<>();
    workflow.stringPropertyNames().forEach(k -> settings.put(k, workflow.getProperty(k)));
    return settings;
  }
}
