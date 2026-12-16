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
 * Sticky state of the Predicted Library step, posted by
 * {@link org.nesvilab.fragpipe.tools.transferlearning.PredSpecLibPanel} whenever its run checkbox
 * or peptide source changes. The DIA-NN panel follows it to pre-select MBR and "Redo protein
 * inference", since the predicted library is what DIA-NN is fed whenever that step is on, and to
 * withdraw "Generate MSstats input", offered only for DIA-NN before 2.0, while it is on. The
 * FragDIA panel does not follow it: its two-pass library refinement stays as the workflow or the
 * user set it, and FragDIA always runs protein inference.
 */
public class NoteConfigTransferLearning {

  public final boolean isRunPrediction;
  public final int peptidesToPredict;

  public NoteConfigTransferLearning(boolean isRunPrediction, int peptidesToPredict) {
    this.isRunPrediction = isRunPrediction;
    this.peptidesToPredict = peptidesToPredict;
  }

  public boolean isRunPrediction() {
    return isRunPrediction;
  }
}
