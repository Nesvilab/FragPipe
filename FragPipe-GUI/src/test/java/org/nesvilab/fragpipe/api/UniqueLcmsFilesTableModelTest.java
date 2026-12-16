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

package org.nesvilab.fragpipe.api;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.List;
import javax.swing.event.TableModelEvent;
import org.junit.Test;
import org.nesvilab.fragpipe.tabs.TabWorkflow;

/**
 * A data type typed into the file table is told apart from other changes, so the tools can follow it
 * as they follow the Set buttons.
 */
public class UniqueLcmsFilesTableModelTest {

  private static List<TableModelEvent> eventsOfEditing(String dataType, int column, Object value) {
    UniqueLcmsFilesTableModel m = TabWorkflow.createTableModelRawFiles();
    m.dataAdd(new InputLcmsFile(Paths.get("run1.d"), null, null, dataType));
    List<TableModelEvent> events = new ArrayList<>();
    m.addTableModelListener(events::add);
    m.setValueAt(value, 0, column);
    return events;
  }

  private static boolean editsDataType(List<TableModelEvent> events) {
    return events.stream().anyMatch(e -> e.getType() == TableModelEvent.UPDATE && e.getColumn() == UniqueLcmsFilesTableModel.COL_DATA_TYPE);
  }

  @Test
  public void typingADataTypeIsToldApart() {
    List<TableModelEvent> events = eventsOfEditing("DIA", UniqueLcmsFilesTableModel.COL_DATA_TYPE, "DDA");
    assertTrue(editsDataType(events));
  }

  @Test
  public void typingTheSameDataTypeChangesNothing() {
    assertEquals(0, eventsOfEditing("DIA", UniqueLcmsFilesTableModel.COL_DATA_TYPE, "DIA").size());
  }

  @Test
  public void typingAnExperimentIsNotADataTypeEdit() {
    assertTrue(!editsDataType(eventsOfEditing("DIA", 1, "exp1")));
  }

  private static UniqueLcmsFilesTableModel withDetectedRow() {
    UniqueLcmsFilesTableModel m = TabWorkflow.createTableModelRawFiles();
    m.dataAdd(new InputLcmsFile(Paths.get("run1.d"), null, null, null)
        .withDetected(new DataTypeDetector.Result("DIA", "diaPASEF frames (MsMsType 9)")));
    return m;
  }

  @Test
  public void typingAnExperimentKeepsHowTheDataTypeWasChosen() {
    UniqueLcmsFilesTableModel m = withDetectedRow();
    m.setValueAt("exp1", 0, 1);
    assertEquals("exp1", m.dataGet(0).getExperiment());
    assertEquals("Detected: diaPASEF frames (MsMsType 9)", m.dataGet(0).getDataTypeSource());
  }

  @Test
  public void typingADataTypeMakesItGiven() {
    UniqueLcmsFilesTableModel m = withDetectedRow();
    m.setValueAt("DDA", 0, UniqueLcmsFilesTableModel.COL_DATA_TYPE);
    assertEquals("DDA", m.dataGet(0).getDataType());
    assertNull(m.dataGet(0).getDataTypeSource());
  }
}
