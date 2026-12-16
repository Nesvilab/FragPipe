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
 * Whether any input LC-MS file has data type DIA or DIA-Quant, the only types DIA-NN and FragDIA
 * read. The Workflow tab posts it each time it adjusts the tools to the input files: files added,
 * removed or cleared, a data type set, a manifest or a previous job loaded. The
 * DIA panel of the Quant tab, both engines included, greys out on a false one.
 * Nothing posts it at startup, so the panel is live until the first adjustment.
 * <p>
 * Kept apart from {@link NoteConfigDiann}, which says only whether the DIA-NN binary is usable:
 * FragDIA does not need that binary, and the data types concern both engines.
 */
public class NoteConfigDiaQuant implements INoteConfig {

  private final boolean isValid;

  public NoteConfigDiaQuant(boolean isValid) {
    this.isValid = isValid;
  }

  @Override
  public boolean isValid() {
    return isValid;
  }

  @Override
  public String toString() {
    return NoteConfigDiaQuant.class.getSimpleName() + "[isValid=" + isValid + "]";
  }
}
