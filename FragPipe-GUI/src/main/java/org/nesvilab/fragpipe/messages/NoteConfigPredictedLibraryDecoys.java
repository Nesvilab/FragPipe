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
 * Sticky state of whether the Predicted Library step writes a library with decoy rows:
 * the step is on and its "Keep decoys" is checked. Posted by
 * {@link org.nesvilab.fragpipe.tools.transferlearning.PredSpecLibPanel} whenever either changes,
 * and again when the user picks the Screened PredLib; the FragDIA panel follows it with its "Use
 * library decoys" box.
 * <p>
 * Kept apart from {@link NoteConfigTransferLearning} so that toggling "Keep decoys" does not post
 * that note again, which would reset the MBR and "Redo protein inference" boxes the DIA-NN panel
 * sets from it.
 */
public class NoteConfigPredictedLibraryDecoys {

  public final boolean hasDecoys;

  public NoteConfigPredictedLibraryDecoys(boolean hasDecoys) {
    this.hasDecoys = hasDecoys;
  }
}
