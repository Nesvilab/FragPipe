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

package org.nesvilab.fragpipe.messages;

import org.nesvilab.fragpipe.process.RunToken;
import org.nesvilab.utils.swing.TextConsole;

/**
 * The run printing on {@code console} ran every task, its finalizer last: posted as the finalizer's
 * last step, after its log is saved. The run ends once the finalizer returns ({@link RunToken#isCancelled()}).
 */
public class MessageRunSucceeded {
  public final RunToken run;
  public final TextConsole console;

  public MessageRunSucceeded(RunToken run, TextConsole console) {
    this.run = run;
    this.console = console;
  }
}
