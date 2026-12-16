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
 * Whether Philosopher's report runs, so this run writes psm.tsv: "FDR filter and report" is checked and
 * the Validation tab is on ({@code ReportPanel.isRun()}). The report panel posts it sticky whenever
 * that changes, so a panel built before or after it gets the current state.
 */
public class MessageReportEnablement {
  public final boolean isReportEnabled;

  public MessageReportEnablement(boolean isReportEnabled) {
    this.isReportEnabled = isReportEnabled;
  }
}
