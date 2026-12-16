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

import java.util.StringJoiner;

/**
 * Asks for the DIA-NN executable {@link #path} to be checked: the Quant tab posts it when its DIA-NN executable
 * field changes or is loaded, and posts the result as the sticky {@link NoteConfigDiann}
 * ({@link org.nesvilab.fragpipe.tools.diann.DiannPanel#on(MessageDiannNewBin)}). A blank path is DIA-NN not set.
 */
public class MessageDiannNewBin {

  public final String path;

  public MessageDiannNewBin(String path) {
    this.path = path;
  }

  @Override
  public String toString() {
    return new StringJoiner(", ", MessageDiannNewBin.class.getSimpleName() + "[", "]")
        .add("path='" + path + "'")
        .toString();
  }
}
