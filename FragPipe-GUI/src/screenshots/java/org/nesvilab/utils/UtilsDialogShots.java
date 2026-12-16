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

package org.nesvilab.utils;

import javax.swing.JComponent;
import javax.swing.JPanel;

/**
 * The error panels of {@link SwingUtils}, whose show methods build and show them at once, for
 * {@code org.nesvilab.fragpipe.DialogShots}: its package-private factories, from the same package.
 */
public final class UtilsDialogShots {

  /** The title of the error dialogs. */
  public static final String ERROR_TITLE = SwingUtils.ERROR_TITLE;

  private UtilsDialogShots() {
  }

  /** What {@link SwingUtils#showErrorDialogWithStacktrace(Throwable, java.awt.Component, JComponent, boolean)} shows. */
  public static JPanel errorPanel(Throwable e, JComponent content, boolean doShowStacktrace) {
    return SwingUtils.createErrorPanel(e, content, doShowStacktrace);
  }

  /** What {@link SwingUtils#userShowError} shows. */
  public static JPanel userErrorPanel(String stacktrace) {
    return SwingUtils.createUserErrorPanel(stacktrace);
  }
}
