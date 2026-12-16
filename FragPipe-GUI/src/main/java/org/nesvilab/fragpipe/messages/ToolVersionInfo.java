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
 * What MSFragger, IonQuant, diaTracer, FragDIA, FragNovo or FragCast reported about itself: its
 * version and its license terms, under the tool's display name. Its config note hands it to the
 * Config tab for the version line.
 */
public final class ToolVersionInfo {

  public final String toolName;
  public final String version;
  public final String license;
  public final String customer;
  public final String mode;
  public final String expiryDate;
  public final boolean isLicenseValid;

  public ToolVersionInfo(String toolName, String version, String license, String customer, String mode,
      String expiryDate, boolean isLicenseValid) {
    this.toolName = toolName;
    this.version = version;
    this.license = license;
    this.customer = customer;
    this.mode = mode;
    this.expiryDate = expiryDate;
    this.isLicenseValid = isLicenseValid;
  }
}
