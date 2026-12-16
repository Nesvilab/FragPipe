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

package org.nesvilab.utils;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNotNull;

import java.awt.Component;
import java.awt.Container;
import java.io.IOException;
import java.util.concurrent.atomic.AtomicReference;
import javax.swing.JPanel;
import javax.swing.JTextArea;
import javax.swing.SwingUtilities;
import org.junit.Test;

/**
 * The details of the error dialogs ({@link SwingUtils#createErrorPanel}, {@link SwingUtils#createUserErrorPanel}): a
 * row for each line, within bounds, and the first line in view as the dialog opens.
 */
public class ErrorPanelTest {

  @Test
  public void theDetailsTakeARowForEachLineFromThreeToEighteen() throws Exception {
    final Exception oneLine = new IOException("Could not write C:\\results\\fragpipe.workflow");
    assertEquals("a message: the fewest rows", SwingUtils.DETAILS_MIN_ROWS,
        details(SwingUtils.createErrorPanel(oneLine, null, false)).getRows());
    final String trace = "java.io.IOException: Access is denied\n\tat a.B.c(B.java:1)\n\tat a.B.d(B.java:2)\n"
        + "\tat a.B.e(B.java:3)\n\tat a.B.f(B.java:4)\n";
    assertEquals("a stack trace: its 5 lines and the empty one after its last line break", 6,
        details(SwingUtils.createUserErrorPanel(trace)).getRows());
    final StringBuilder longTrace = new StringBuilder("java.lang.NullPointerException\n");
    for (int i = 0; i < 40; i++) {
      longTrace.append("\tat a.B.m").append(i).append("(B.java:").append(i).append(")\n");
    }
    assertEquals("a long stack trace: the most rows, then it scrolls", SwingUtils.DETAILS_ROWS,
        details(SwingUtils.createUserErrorPanel(longTrace.toString())).getRows());
    assertEquals("an exception without a message", SwingUtils.DETAILS_MIN_ROWS,
        details(SwingUtils.createErrorPanel(new NullPointerException(), null, false)).getRows());
  }

  @Test
  public void theDetailsOpenAtTheirFirstLine() throws Exception {
    final StringBuilder longTrace = new StringBuilder("java.lang.NullPointerException\n");
    for (int i = 0; i < 40; i++) {
      longTrace.append("\tat a.B.m").append(i).append("(B.java:").append(i).append(")\n");
    }
    final AtomicReference<JPanel> panel = new AtomicReference<>();
    SwingUtilities.invokeAndWait(() -> panel.set(SwingUtils.createUserErrorPanel(longTrace.toString())));
    assertEquals("the caret at the start, where its scroll pane opens", 0, details(panel.get()).getCaretPosition());
  }

  private static JTextArea details(Container c) {
    final JTextArea found = find(c);
    assertNotNull("the details' text area", found);
    return found;
  }

  private static JTextArea find(Container c) {
    for (Component child : c.getComponents()) {
      if (child instanceof JTextArea) {
        return (JTextArea) child;
      }
      if (child instanceof Container) {
        final JTextArea found = find((Container) child);
        if (found != null) {
          return found;
        }
      }
    }
    return null;
  }
}
