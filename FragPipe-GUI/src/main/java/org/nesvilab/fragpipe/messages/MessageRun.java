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
 * This message is sent when the Run button is clicked.
 */
public class MessageRun {
  public final boolean isDryRun;
  /**
   * Whether the run resumes the run before it in its output folder: it skips the steps that run
   * finished ({@link org.nesvilab.fragpipe.process.RunProgress}).
   */
  public final boolean resume;

  public MessageRun(boolean isDryRun) {
    this(isDryRun, false);
  }

  public MessageRun(boolean isDryRun, boolean resume) {
    this.isDryRun = isDryRun;
    this.resume = resume;
  }
}
