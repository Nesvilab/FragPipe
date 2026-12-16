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

package org.nesvilab.fragpipe.cmd;

import java.util.ArrayList;
import java.util.List;
import org.nesvilab.fragpipe.tools.fragger.MsfraggerParams;

/**
 * The enzymes of the MSFragger tab's digestion rule as MSFragger searches them, for the tools told
 * that rule: FragNovo's merge ({@link CmdDeNovoMerge#digestionArgs}) and the spectral library
 * builders ({@link LibraryMeta}). Each maps them to what its own tool takes.
 *
 * <p>Enzyme 1, and enzyme 2 when its cut is not blank (the test PeptideProphet uses). With both cuts
 * blank MSFragger searches strict trypsin, so enzyme 1 is then strict trypsin. A blank cut or no-cut
 * is passed as MSFragger's '@', which matches no residue. Every other value is the parameter as
 * written, trimmed, case included; an absent sense is MSFragger's {@code C}, while a sense present
 * but blank stays blank.
 */
final class SearchEnzymes {

  /** The name of the enzyme MSFragger searches when both cuts are blank. */
  static final String STRICT_TRYPSIN = "stricttrypsin";

  private SearchEnzymes() {
  }

  /** One enzyme: its {@code search_enzyme_name_*}, residues it cuts after or before, and sense. */
  record Enzyme(String name, String cut, String noCut, String sense) {
  }

  /** Enzyme 1, then enzyme 2 when it is searched. */
  static List<Enzyme> of(MsfraggerParams params) {
    final List<Enzyme> enzymes = new ArrayList<>(2);
    final boolean enzyme2 = !prop(params, MsfraggerParams.PROP_search_enzyme_cut_2, "").isEmpty();
    if (!enzyme2 && prop(params, MsfraggerParams.PROP_search_enzyme_cut_1, "").isEmpty()) {
      enzymes.add(new Enzyme(STRICT_TRYPSIN, "KR", "@", "C"));
    } else {
      enzymes.add(enzyme(params, MsfraggerParams.PROP_search_enzyme_name_1,
          MsfraggerParams.PROP_search_enzyme_cut_1, MsfraggerParams.PROP_search_enzyme_nocut_1,
          MsfraggerParams.PROP_search_enzyme_sense_1));
    }
    if (enzyme2) {
      enzymes.add(enzyme(params, MsfraggerParams.PROP_search_enzyme_name_2,
          MsfraggerParams.PROP_search_enzyme_cut_2, MsfraggerParams.PROP_search_enzyme_nocut_2,
          MsfraggerParams.PROP_search_enzyme_sense_2));
    }
    return enzymes;
  }

  private static Enzyme enzyme(MsfraggerParams params, String nameKey, String cutKey,
      String noCutKey, String senseKey) {
    return new Enzyme(prop(params, nameKey, ""), residues(prop(params, cutKey, "")),
        residues(prop(params, noCutKey, "")), prop(params, senseKey, "C"));
  }

  /** A blank residue list is MSFragger's '@', which matches no residue. */
  private static String residues(String residues) {
    return residues.isEmpty() ? "@" : residues;
  }

  /** A raw parameter, read as MsfraggerParams' own getters do, and trimmed. */
  private static String prop(MsfraggerParams params, String key, String defaultValue) {
    return params.getProps().getProp(key, defaultValue).value.trim();
  }
}
