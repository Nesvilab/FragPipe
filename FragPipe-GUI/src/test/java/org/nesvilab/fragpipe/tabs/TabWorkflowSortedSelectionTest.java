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

import java.awt.Component;
import java.util.ArrayList;
import java.util.List;
import java.util.Set;
import java.util.TreeSet;
import java.util.stream.Collectors;
import org.junit.AfterClass;
import org.junit.Before;
import org.junit.BeforeClass;
import org.junit.ClassRule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.LcmsInputFileTable;
import org.nesvilab.fragpipe.api.UniqueLcmsFilesTableModel;
import org.nesvilab.fragpipe.messages.MessageLcmsGroupAction;
import org.nesvilab.fragpipe.messages.MessageLcmsRemoveSelected;
import org.nesvilab.fragpipe.params.ThisAppProps;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * The table of LC-MS files on the Workflow tab, sorted as a click on a column header sorts it, shows its rows in
 * another order than the list of files holds them. A button that changes the selected files changes the files
 * selected on screen. The files are added in the order c, a, e, b, d, so that sorting them by path moves every row.
 * Setting the data type takes the same rows as setting the experiment or the replicate, which ask for the value in
 * a dialog first; Remove selected files takes its rows on its own.
 */
public class TabWorkflowSortedSelectionTest {

  private static final String[] ADDED = {"c.raw", "a.raw", "e.raw", "b.raw", "d.raw"};
  private static final int COL_PATH = 0;

  @ClassRule
  public static final TemporaryFolder tmp = new TemporaryFolder();

  private static boolean remembered;
  private static String lcmsFolder;
  private static TabWorkflow tab;
  private static LcmsInputFileTable table;
  private static UniqueLcmsFilesTableModel model;

  /**
   * The tab as a headless run builds it, which loads no workflow. A change to the files saves the first one's path
   * as the folder FragPipe opens next, in the FragPipe cache under the system's temporary folder; the value it had
   * is put back after the tests.
   */
  @BeforeClass
  public static void buildTheTab() throws Exception {
    lcmsFolder = ThisAppProps.load(ThisAppProps.PROP_LCMS_FILES_IN);
    remembered = true;
    tab = PanelTestSupport.build(() -> {
      final boolean wasHeadless = Fragpipe.headless;
      Fragpipe.headless = true;
      try {
        return new TabWorkflow();
      } finally {
        Fragpipe.headless = wasHeadless;
      }
    });
    final List<LcmsInputFileTable> tables = PanelTestSupport.descendants(tab).stream()
        .filter(c -> c instanceof LcmsInputFileTable)
        .map(c -> (LcmsInputFileTable) c)
        .collect(Collectors.toList());
    assertEquals("tables of LC-MS files on the tab", 1, tables.size());
    table = tables.get(0);
    model = (UniqueLcmsFilesTableModel) table.getModel();
  }

  /** The tab and its panels register on the bus and post themselves there; they are taken off again. */
  @AfterClass
  public static void cleanUp() throws Exception {
    try {
      PanelTestSupport.settle(() -> {
        if (tab != null) {
          final List<Component> all = new ArrayList<>();
          all.add(tab);
          all.addAll(PanelTestSupport.descendants(tab));
          for (Component c : all) {
            if (Bus.isRegistered(c)) {
              Bus.unregister(c);
            }
            Bus.removeStickyEvent((Object) c);
          }
        }
      });
    } finally {
      if (remembered) {
        ThisAppProps.save(ThisAppProps.PROP_LCMS_FILES_IN, lcmsFolder);
      }
    }
  }

  @Before
  public void addTheFiles() throws Exception {
    PanelTestSupport.settle(() -> {
      table.clearSelection();
      model.dataClear();
      final List<InputLcmsFile> files = new ArrayList<>();
      for (String name : ADDED) {
        files.add(new InputLcmsFile(tmp.getRoot().toPath().resolve(name), "exp", null, "DDA"));
      }
      model.dataAddAll(files);
    });
  }

  @Test
  public void setDataTypeChangesTheFilesSelectedInATableSortedByPath() throws Exception {
    final Set<String> selected = new TreeSet<>();
    final Set<String> dia = new TreeSet<>();
    PanelTestSupport.settle(() -> {
      table.setColumnSorted(COL_PATH, true, 1); // a.raw to e.raw
      table.getSelectionModel().setSelectionInterval(0, 1);
      selected.addAll(selectedFiles());
      tab.on(new MessageLcmsGroupAction(MessageLcmsGroupAction.Type.SET_DIA));
      dia.addAll(filesOfType("DIA"));
    });
    assertEquals("the files selected on screen", Set.of("a.raw", "b.raw"), selected);
    assertEquals("the files set to DIA", Set.of("a.raw", "b.raw"), dia);
  }

  @Test
  public void setDataTypeChangesTheFileSelectedInATableSortedByPathDescending() throws Exception {
    final Set<String> selected = new TreeSet<>();
    final Set<String> dia = new TreeSet<>();
    PanelTestSupport.settle(() -> {
      table.setColumnSorted(COL_PATH, false, 1); // e.raw to a.raw
      table.getSelectionModel().setSelectionInterval(0, 0);
      selected.addAll(selectedFiles());
      tab.on(new MessageLcmsGroupAction(MessageLcmsGroupAction.Type.SET_DIA));
      dia.addAll(filesOfType("DIA"));
    });
    assertEquals("the file selected on screen", Set.of("e.raw"), selected);
    assertEquals("the files set to DIA", Set.of("e.raw"), dia);
  }

  @Test
  public void removeSelectedRemovesTheFilesSelectedInATableSortedByPath() throws Exception {
    final Set<String> selected = new TreeSet<>();
    final Set<String> left = new TreeSet<>();
    PanelTestSupport.settle(() -> {
      table.setColumnSorted(COL_PATH, true, 1); // a.raw to e.raw
      table.getSelectionModel().setSelectionInterval(0, 1);
      selected.addAll(selectedFiles());
      tab.on(new MessageLcmsRemoveSelected());
      left.addAll(filesOfType(null));
    });
    assertEquals("the files selected on screen", Set.of("a.raw", "b.raw"), selected);
    assertEquals("the files left", Set.of("c.raw", "d.raw", "e.raw"), left);
  }

  /** The names of the files on the rows selected on screen. */
  private static Set<String> selectedFiles() {
    final Set<String> names = new TreeSet<>();
    for (int row : table.getSelectedRows()) {
      names.add(model.dataGet(table.convertRowIndexToModel(row)).getPath().getFileName().toString());
    }
    return names;
  }

  /** The names of the files of the data type, or of all files for null. */
  private static Set<String> filesOfType(String dataType) {
    final Set<String> names = new TreeSet<>();
    for (int i = 0; i < model.dataSize(); i++) {
      final InputLcmsFile f = model.dataGet(i);
      if (dataType == null || dataType.equals(f.getDataType())) {
        names.add(f.getPath().getFileName().toString());
      }
    }
    return names;
  }
}
