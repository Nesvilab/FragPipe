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
import static org.junit.Assert.assertTrue;

import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.utils.UsageTrigger;

/**
 * The flags of the multi-experiment report, philosopher abacus: --picked from the Picked protein FDR check box, as
 * philosopher filter gets it, and --uniqueonly from the Filter field's text, then --razor and --reprint.
 */
public class CmdPhilosopherAbacusTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void thePickedCheckBoxGivesPicked() throws Exception {
    assertEquals(List.of("--picked", "--razor", "--reprint"), flags("", true, false));
    assertEquals(List.of("--razor", "--reprint"), flags("", false, false));
  }

  /** --picked typed in the Filter field no longer reaches abacus; --uniqueonly still does. */
  @Test
  public void theFilterFieldGivesUniqueOnlyAlone() throws Exception {
    assertEquals(List.of("--razor", "--reprint"), flags("--picked --mapmods", false, false));
    assertEquals(List.of("--picked", "--uniqueonly", "--razor", "--reprint"),
        flags("--uniqueonly --picked --mapmods", true, false));
  }

  /** Without the prot.xml there is no protein list, and no --picked. */
  @Test
  public void withoutTheProtXmlThereIsNoPicked() throws Exception {
    assertEquals(List.of("--razor", "--reprint"), flags("", true, true));
  }

  /**
   * The flags abacus gets before --tag, for two experiments of one prot.xml, with the Filter field's text {@code text},
   * the picked protein FDR {@code picked} and "Do not use ProteinProphet file" {@code noProtxml}.
   */
  private List<String> flags(String text, boolean picked, boolean noProtxml) throws Exception {
    final Path wd = tmp.getRoot().toPath();
    final Path protxml = wd.resolve("combined.prot.xml");
    final Map<LcmsFileGroup, Path> groups = new LinkedHashMap<>();
    groups.put(new LcmsFileGroup("A", List.of(lcms(wd, "A"))), protxml);
    groups.put(new LcmsFileGroup("B", List.of(lcms(wd, "B"))), protxml);

    final CmdPhilosopherAbacus cmd = new CmdPhilosopherAbacus(true, wd);
    assertTrue(cmd.configure(null, new UsageTrigger("philosopher", "Philosopher"), text, picked, true, false,
        noProtxml, "rev_", 0, groups));
    final List<List<String>> commands = cmd.getBuilderDescriptor().pbis.stream().map(pbi -> pbi.pb.command())
        .collect(Collectors.toList());
    assertEquals(1, commands.size());
    final List<String> command = commands.get(0);
    assertEquals(List.of("philosopher", "abacus"), command.subList(0, 2));
    return command.subList(2, command.indexOf("--tag"));
  }

  /** An LC-MS file of experiment {@code group}, its group named outright, as in {@link CmdPhilosopherFilterTest}. */
  private static InputLcmsFile lcms(Path wd, String group) {
    return new InputLcmsFile(wd.resolve(group + ".mzML"), group, null, "DDA") {
      @Override
      public String getGroup() {
        return group;
      }
    };
  }
}
