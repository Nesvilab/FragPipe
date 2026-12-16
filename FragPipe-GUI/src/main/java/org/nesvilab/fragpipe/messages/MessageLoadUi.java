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

import java.util.Objects;
import java.util.Properties;

public class MessageLoadUi {

  public final Properties props;
  public final boolean validateFasta;
  public final boolean updateBins;
  /** Whether this loads the --workflow file of a headless run, which waits for it ({@code Fragpipe.loadWorkflowStep}). */
  public final boolean isHeadlessWorkflow;

  public MessageLoadUi(Properties props, boolean validateFasta, boolean updateBins) {
    this(props, validateFasta, updateBins, false);
  }

  private MessageLoadUi(Properties props, boolean validateFasta, boolean updateBins, boolean isHeadlessWorkflow) {
    Objects.requireNonNull(props);
    this.props = props;
    this.validateFasta = validateFasta;
    this.updateBins = updateBins;
    this.isHeadlessWorkflow = isHeadlessWorkflow;
  }

  /** Loads the --workflow file of a headless run, validating its FASTA and updating the tools. */
  public static MessageLoadUi headlessWorkflow(Properties props) {
    return new MessageLoadUi(props, true, true, true);
  }
}
