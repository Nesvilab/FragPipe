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

package org.nesvilab.fragpipe.tabs;

import java.util.function.UnaryOperator;
import javax.swing.JComponent;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.Notifications;
import org.nesvilab.fragpipe.messages.MessageBalloon;
import org.nesvilab.fragpipe.messages.ToolVersionInfo;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * What the Config tab says about the license of MSFragger, IonQuant, diaTracer, FragDIA, FragNovo or FragCast once the
 * binary was found and, for the first three, is recent enough: nothing when the edition accepts it, and otherwise why
 * not ({@link Edition#licenseRejection}), where the other configuration errors show. The engine's tile says it too
 * ({@link EngineState}).
 */
final class LicenseCheck {

  private static final Logger log = LoggerFactory.getLogger(LicenseCheck.class);

  private LicenseCheck() {
  }

  /**
   * Closes the tool's balloon when the edition accepts its license, and otherwise says why it does not: a balloon on
   * {@code toolsFolder}, and the log in a headless run. The tool's own tab is greyed out and a run goes without it
   * either way ({@code NoteConfig*.isValid()}); this is what tells the user so. Like the other errors, the message ends
   * with what the edition says to do about it: {@code withAdvice} adds that to the rejection (the Config tab's, from
   * {@link ToolsFolder#withReinstallAdvice}). A headless run stops on the refusal, as on the other configuration errors
   * of MSFragger, IonQuant and diaTracer.
   */
  static void report(Edition edition, ToolVersionInfo tool, String tip, JComponent toolsFolder,
      UnaryOperator<String> withAdvice) {
    report(edition, tool, tip, toolsFolder, withAdvice, true);
  }

  /**
   * {@link #report(Edition, ToolVersionInfo, String, JComponent, UnaryOperator)}, which stops a headless run on the
   * refusal only if {@code exitHeadless}. FragDIA, FragNovo and FragCast do not: a run needs them only when it uses
   * them, and one that does is refused when it starts. A refusal that does not stop the run is logged as a warning.
   */
  static void report(Edition edition, ToolVersionInfo tool, String tip, JComponent toolsFolder,
      UnaryOperator<String> withAdvice, boolean exitHeadless) {
    final String rejection = edition.licenseRejection(tool.toolName, tool.license);
    if (rejection.isEmpty()) {
      Notifications.tryClose(tip);
      return;
    }
    final String message = withAdvice.apply(rejection);
    if (Fragpipe.headless) {
      if (exitHeadless) {
        log.error("{} was not configured. {}", tool.toolName, message);
      } else {
        log.warn("{} was not configured. {}", tool.toolName, message);
      }
    }
    Bus.post(new MessageBalloon(tip, toolsFolder, message, exitHeadless));
  }
}
