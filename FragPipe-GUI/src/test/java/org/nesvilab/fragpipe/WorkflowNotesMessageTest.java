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

import java.util.Arrays;
import java.util.Collections;
import javax.swing.JLabel;
import org.junit.Test;

/**
 * The settings of a workflow loaded in the GUI that this build ignores are shown in a dialog, not on the console, which
 * shows the output of the run going on, if any, and goes into that run's log.
 */
public class WorkflowNotesMessageTest {

  @Test
  public void noDialogForAWorkflowWithoutNotes() {
    assertNull(Fragpipe.workflowNotesMessage(Collections.emptyList()));
  }

  @Test
  public void eachNoteIsAParagraphWithoutItsWarningAndEscaped() {
    final JLabel message = (JLabel) Fragpipe.workflowNotesMessage(Arrays.asList(
        "WARNING: MSFragger no longer limits peptides by mass. Range 200-5000 Da is ignored.",
        "WARNING: Set A<B & C>D."));
    assertEquals("<html>MSFragger no longer limits peptides by mass. Range 200-5000 Da is ignored.<br><br>"
        + "Set A&lt;B &amp; C&gt;D.", message.getText());
  }
}
