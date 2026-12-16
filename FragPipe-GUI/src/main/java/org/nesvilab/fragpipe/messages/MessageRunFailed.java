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
 * A tool or task of {@code run}, which prints on {@code console}, failed, and the run was stopped;
 * posted once the stop is done. A run whose parallel tasks fail together posts it once for each.
 */
public class MessageRunFailed {
    public final TextConsole console;
    public final RunToken run;

    public MessageRunFailed(TextConsole console, RunToken run) {
        this.console = console;
        this.run = run;
    }
}
