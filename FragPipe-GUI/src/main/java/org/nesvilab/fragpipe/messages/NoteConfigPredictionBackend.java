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

/**
 * Which backend transfer learning and spectral library prediction would use: FragCast on this
 * computer, or a prediction server when the Config tab's "Use an AlphaPeptDeep prediction server"
 * checkbox is checked. The Config tab's prediction server panel posts it sticky whenever that
 * changes, so that the Transfer Learning and Predicted Library panels can grey out when FragCast
 * cannot be used and would be the one to run, and grey out their Cmd line opts while a prediction
 * server is selected, since only FragCast on this computer is handed them; and so that the Predicted
 * Library panel shows its copy of the custom modifications only while a prediction server is
 * selected, the one backend library prediction hands them to.
 */
public class NoteConfigPredictionBackend {

  public final boolean isLocal;

  public NoteConfigPredictionBackend(boolean isLocal) {
    this.isLocal = isLocal;
  }

  @Override
  public String toString() {
    return NoteConfigPredictionBackend.class.getSimpleName() + "[isLocal=" + isLocal + "]";
  }
}
