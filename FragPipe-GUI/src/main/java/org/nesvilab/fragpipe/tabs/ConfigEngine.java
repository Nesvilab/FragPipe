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

/**
 * The six engines the Config tab shows a tile for, in the order of the tiles: three a row, row by row. Each has its
 * display name, the key its tile's components are named by ({@code fragpipe-config.<key>.version-info}), the line that
 * says what it does, and its docs page.
 */
enum ConfigEngine {

  MSFRAGGER("MSFragger", "msfragger", "Database search.", "https://msfragger.nesvilab.org/"),
  DIATRACER("diaTracer", "diatracer", "DIA pseudo-MS/MS generation.", "https://diatracer.nesvilab.org/"),
  FRAGCAST("FragCast", "fragcast", "Prediction of RT, ion mobility and MS2 spectra.", ConfigEngine.URL_FRAGPIPE),
  IONQUANT("IonQuant", "ionquant", "DDA MS1-based and isobaric quantification.", "https://ionquant.nesvilab.org/"),
  FRAGDIA("FragDIA", "fragdia", "Peptide-centric DIA analysis.", ConfigEngine.URL_FRAGPIPE),
  FRAGNOVO("FragNovo", "fragnovo", "De novo peptide sequencing.", ConfigEngine.URL_FRAGPIPE);

  /**
   * Where FragDIA, FragNovo and FragCast link to: FragPipe's home page, a placeholder until each has a docs page of its
   * own.
   */
  static final String URL_FRAGPIPE = "https://fragpipe.nesvilab.org/"; // TODO: FragDIA's, FragNovo's and FragCast's docs pages

  final String displayName;
  final String key;
  final String description;
  final String url;

  ConfigEngine(String displayName, String key, String description, String url) {
    this.displayName = displayName;
    this.key = key;
    this.description = description;
    this.url = url;
  }

  /** The name of the label that shows the engine's version or what is wrong with it, before the no-cache suffix. */
  String versionInfoName() {
    return TabConfig.TAB_PREFIX + key + ".version-info";
  }
}
