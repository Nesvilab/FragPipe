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
 * A field that holds a mod tag, the list of modifications a tool localizes or reports sites for, and the syntax that
 * tool reads it in. {@link ModTagModel} writes and reads each syntax; the mod tag editor
 * ({@link org.nesvilab.fragpipe.dialogs.ModTagEditorDialog}) is opened for one of these.
 */
public enum ModTagTool {

  /** The {@code --mods} option of PTMProphet-rs's command line, on the Validation tab. */
  PTMPROPHET_RS("PTMProphet-rs", "PTM site localization (PTMProphet-rs)", Syntax.PTMPROPHET,
      "the modifications PTMProphet-rs localizes: the <code>--mods</code> option of its command line",
      "STY:79.96633,M:15.9949,n:42.0106"),
  /** FragDIA's {@code --mod-tag}, on Quant › DIA. */
  FRAGDIA("FragDIA", "FragDIA (Quant › DIA)", Syntax.RESIDUES,
      "the modifications FragDIA writes site reports for (combined_site.tsv and combined_multi_site.tsv)",
      "STY:79.96633,K:114.04293"),
  /** FragReporter's {@code --mod-tag} for Skyline's report, on the Skyline tab. */
  FRAGREPORTER_SKYLINE("FragReporter", "FragReporter (Skyline)", Syntax.FRAGREPORTER,
      "the modifications FragReporter writes site reports for, from Skyline's report",
      "STY:79.96633,K:114.04293"),
  /** FragReporter's {@code --mod-tag} for DIA-NN's report, on Quant › DIA. */
  FRAGREPORTER_DIANN("FragReporter", "FragReporter (DIA-NN)", Syntax.FRAGREPORTER,
      "the modifications FragReporter writes site reports for, from DIA-NN's report",
      "STY:79.96633,K:114.04293"),
  /** TMT-Integrator's {@code mod_tag}, on Quant › DDA Isobaric. */
  TMT_INTEGRATOR("TMT-Integrator", "TMT-Integrator (Quant › DDA Isobaric)", Syntax.TMT,
      "the modifications TMT-Integrator writes site-level (single-site and multi-site) reports for",
      "S(79.9663),T(79.9663),Y(79.9663)"),
  /**
   * The Common modifications of philosopher filter's modification group FDR, on the Validation tab's FDR filter and
   * report: edited in {@link org.nesvilab.fragpipe.dialogs.GroupFdrModsDialog}, every other modification Rare.
   */
  PHILOSOPHER_GROUP_FDR("Philosopher", "Group FDR (FDR filter and report)", Syntax.PHILOSOPHER,
      "the Common modifications of the modification group FDR of philosopher filter",
      "M:15.9949,n:42.0106");

  /** How a tool writes a mod tag. */
  public enum Syntax {
    /**
     * {@code <sites>:<mass>,...}: residues in upper case, {@code n} and {@code c} for the peptide termini, the mass
     * as MSFragger's table holds it. PTMProphet-rs names its localization columns after these entries.
     */
    PTMPROPHET,
    /**
     * {@code <residues>:<mass>,...}: residues in upper case, never a terminus; each entry is matched to a
     * modification within 0.01 Da (FragDIA).
     */
    RESIDUES,
    /**
     * {@code <residues>:<mass>,...} as {@link #RESIDUES}, but FragReporter finds a tag's localization column in
     * psm.tsv by the tag's residues and the start of its mass, so a tag is the name of a PTMProphet-rs localization
     * column: its residues are not chosen.
     */
    FRAGREPORTER,
    /**
     * {@code <residue>(<mass>),...}: one entry per residue, the mass with 4 decimals and, on a residue with a fixed
     * modification, the whole mass psm.tsv reports for it; {@code none} for no tag.
     */
    TMT,
    /**
     * {@code <site>:<mass>,...}: one entry per site, a residue in upper case or {@code n} and {@code c} for the
     * peptide termini, the mass with 4 decimals, as philosopher filter matches a PSM's variable modifications against
     * its list ({@code --mods}). A modification is in the list on all of its sites or on none.
     */
    PHILOSOPHER
  }

  /** The tool's name, as the dialog's title and texts say it. */
  public final String toolName;
  /** Where the field is, for the dialog's title: the tool and the tab. */
  public final String place;
  public final Syntax syntax;
  /** What the mod tag is for, in HTML, to follow "The mod tag lists ...". */
  public final String purposeHtml;
  /** An example of the syntax. */
  public final String example;

  ModTagTool(String toolName, String place, Syntax syntax, String purposeHtml, String example) {
    this.toolName = toolName;
    this.place = place;
    this.syntax = syntax;
    this.purposeHtml = purposeHtml;
    this.example = example;
  }

  /** Whether the tag's sites can be the peptide termini, {@code n} and {@code c}. */
  public boolean allowsTermini() {
    return syntax == Syntax.PTMPROPHET || syntax == Syntax.PHILOSOPHER;
  }

  /** Whether the editor lets the user change the sites a row puts in the tag. */
  public boolean sitesEditable() {
    return syntax != Syntax.FRAGREPORTER && syntax != Syntax.PHILOSOPHER;
  }

  /** What the dialog's sentences call the field: {@code --mods} for PTMProphet-rs, else "mod tag". */
  public String fieldName() {
    return this == PTMPROPHET_RS ? "--mods" : "mod tag";
  }

  /** The value of an empty tag: {@code none} for TMT-Integrator, else empty. */
  public String emptyValue() {
    return syntax == Syntax.TMT ? "none" : "";
  }
}
