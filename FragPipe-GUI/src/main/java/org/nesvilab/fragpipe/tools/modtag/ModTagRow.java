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

package org.nesvilab.fragpipe.tools.modtag;

/**
 * One row of the mod tag editor: a modification of the MSFragger tab (a variable modification, a mass offset, or
 * both merged, as PTMProphet-rs is given them), or a tag the field held that matches none of them. Whether it is in
 * the tag ({@link #included}) and the sites it puts there ({@link #sites}) are what the user edits.
 */
public final class ModTagRow {

  /** Where a row comes from. */
  public enum Kind {
    VARIABLE("Variable mod"),
    OFFSET("Mass offset"),
    VARIABLE_AND_OFFSET("Variable mod + offset"),
    /** A tag the field held that matches no modification of the MSFragger tab, kept as written. */
    FIELD("Mod tag field");

    public final String label;

    Kind(String label) {
      this.label = label;
    }
  }

  public final Kind kind;
  /** The mass, as MSFragger's table holds it; for a field row, the mass written, or null if none could be read. */
  public final Double mass;
  /** The mass as the tag writes it: as a float is written, or for a field row as written. */
  public final String massText;
  /** The sites on the MSFragger tab, as it writes them; for a field row, the residues the tag names. */
  public final String msfraggerSites;
  /** The sites PTMProphet-rs is given for this modification by default: residues, {@code n} and {@code c}. */
  public final String ptmSites;
  /** The modification's likely name (Unimod), or empty. */
  public final String name;
  /** The sites the tag gets unless the user changes them. */
  final String defaultSites;
  /** For {@link ModTagTool.Syntax#FRAGREPORTER}: the tag this row writes, a PTMProphet-rs column name. */
  final String fixedTag;
  /** For a field row: the tag as written, which the row writes back unchanged. */
  final String text;

  String sites;
  boolean included;

  ModTagRow(Kind kind, Double mass, String massText, String msfraggerSites, String ptmSites, String name,
      String defaultSites, String fixedTag, String text) {
    this.kind = kind;
    this.mass = mass;
    this.massText = massText;
    this.msfraggerSites = msfraggerSites;
    this.ptmSites = ptmSites;
    this.name = name == null ? "" : name;
    this.defaultSites = defaultSites;
    this.fixedTag = fixedTag;
    this.text = text;
    this.sites = defaultSites;
  }

  /** Whether the row comes from the MSFragger tab, not from what the field held. */
  public boolean isFromMsfragger() {
    return kind != Kind.FIELD;
  }

  public boolean isIncluded() {
    return included;
  }

  /** The sites the row puts in the tag. */
  public String getSites() {
    return sites;
  }

  /** The sites the row starts with, before the user changes them. */
  public String getDefaultSites() {
    return defaultSites;
  }

  /** Whether the user changed the sites from the default. */
  public boolean sitesChanged() {
    return isFromMsfragger() && !sites.equals(defaultSites);
  }

  @Override
  public String toString() {
    return kind + " " + massText + " " + sites + (included ? " (included)" : "");
  }
}
