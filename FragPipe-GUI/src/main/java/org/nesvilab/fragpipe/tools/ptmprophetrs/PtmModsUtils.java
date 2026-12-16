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

package org.nesvilab.fragpipe.tools.ptmprophetrs;

import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.tabs.TabMsfragger;
import org.nesvilab.fragpipe.tools.fragger.Mod;
import java.util.ArrayList;
import java.util.List;
import java.util.regex.Pattern;
import java.util.stream.Collectors;

/**
 * Fills the MSFragger variable modifications into the PTM site localization command line
 * ({@link PtmProphetRsPanel}) via {@link #injectMods(String)}.
 */
public final class PtmModsUtils {

  private static final Pattern MOD_TOKEN = Pattern.compile("[^:]+:[\\d+.-]+");

  private PtmModsUtils() {}

  /**
   * Replace the modification token in {@code cmdText} with the current MSFragger variable
   * modifications (appended if no token is present).
   */
  public static String injectMods(String cmdText) {
    String[] splits = cmdText.split(" ");
    int modIndex = -1;
    for (int i = 0; i < splits.length; i++) {
      if (MOD_TOKEN.matcher(splits[i]).find()) {
        modIndex = i;
        break;
      }
    }

    String newMods = getMSFraggerMods();
    if (modIndex == -1) {
      // no previous mod argument, append to the array
      return cmdText + " " + newMods;
    }
    splits[modIndex] = newMods;
    return String.join(" ", splits);
  }

  /**
   * Get the MSFragger mods as a {@code sites:mass,...} string. Considers all variable and offset mods
   * on the MSFragger tab.
   */
  private static String getMSFraggerMods() {
    TabMsfragger tabMsfragger = Fragpipe.getStickyStrict(TabMsfragger.class);
    return modsOption(tabMsfragger.getVarModsTable(), tabMsfragger.getOffsetsAsMods());
  }

  /**
   * The {@code sites:mass,...} string of these variable modifications and mass offsets, as the PTM
   * site localization command line is given them: the enabled ones with a mass other than 0, an
   * offset within 0.0001 of a variable modification merged into it (into the one with its sites, where
   * several have its mass).
   */
  public static String modsOption(List<Mod> varMods, List<Mod> offsets) {
    return entries(varMods, offsets).stream().map(Entry::option).collect(Collectors.joining(","));
  }

  /**
   * One {@code sites:mass} entry of {@link #modsOption}, with the MSFragger sites it was made from.
   *
   * @param mass the mass as MSFragger's table holds it, written as a float is
   * @param sites the sites as PTMProphet-rs takes them: residues, {@code n} and {@code c} for the
   *     termini
   * @param variableSites the sites of the variable modification, as MSFragger's table has them;
   *     null for a mass offset that no variable modification has the mass of
   * @param offsetSites the residues of the mass offsets merged into this entry, or of the mass
   *     offset itself; null for a variable modification that no mass offset has the mass of
   */
  public record Entry(float mass, String sites, String variableSites, String offsetSites) {

    /** The entry as {@code --mods} lists it: {@code sites:mass}. */
    public String option() {
      return sites + ":" + mass;
    }
  }

  /**
   * The entries of {@link #modsOption}, in its order: the enabled variable modifications with a mass
   * other than 0, each mass offset within 0.0001 of one merged into it (which then moves to the end;
   * of several of its mass, the one with all its sites, else one with some, else the first), then the
   * other mass offsets, each merged into an earlier offset of its mass.
   */
  public static List<Entry> entries(List<Mod> varMods, List<Mod> offsets) {
    final List<Source> mods = new ArrayList<>();
    for (Mod varMod : varMods) {
      mods.add(new Source(varMod, varMod.sites, null));
    }

    // merge mass offsets with var mods if the mass is equal to avoid duplicate entries
    for (Mod offsetMod : offsets) {
      if (offsetMod.isEnabled && offsetMod.massDelta != 0) {
        // Of the mods of its mass, the offset joins the one with its sites, else one sharing a site, else the
        // first: two modifications can share a mass (citrullination on R, deamidation on NQ), and an offset
        // on R joining NQ would make one NQR, with R listed again by the R one.
        Source target = null;
        int targetOverlap = -1;
        for (Source source : mods) {
          final Mod varMod = source.mod;
          if (varMod.isEnabled && Math.abs(varMod.massDelta - offsetMod.massDelta) < 0.0001) {
            final int overlap = siteOverlap(varMod.sites, offsetMod.sites);
            if (overlap > targetOverlap) {
              target = source;
              targetOverlap = overlap;
            }
          }
        }
        if (target != null) {
          final Mod varMod = target.mod;
          // merge sites and replace the varmod with a new merged offset+var mod
          StringBuilder finalSites = new StringBuilder(varMod.sites);
          for (int i = 0; i < offsetMod.sites.length(); i++) {
            if (!varMod.sites.contains(String.valueOf(offsetMod.sites.charAt(i)))) {
              finalSites.append(offsetMod.sites.charAt(i));
            }
          }
          Mod newMod = new Mod(varMod.massDelta, finalSites.toString(), true, varMod.maxOccurrences);
          mods.remove(target);
          mods.add(new Source(newMod, target.variableSites,
              target.offsetSites == null ? offsetMod.sites : target.offsetSites + "," + offsetMod.sites));
        } else {
          // add offset as normal
          mods.add(new Source(offsetMod, null, offsetMod.sites));
        }
      }
    }

    final List<Entry> entries = new ArrayList<>();
    for (Source source : mods) {
      final Mod mod = source.mod;
      if (mod.isEnabled && mod.massDelta != 0) {
        String sites = mod.sites;
        if (sites.contentEquals("")) {
          sites = "ACDEFGHIKLMNPQRSTVWY";
        }
        if (sites.contains("*")) {
          sites = sites.replace("*", "ACDEFGHIKLMNPQRSTVWY");
        }
        // handle terminal characters
        if (sites.contains("n^") || sites.contains("[^")) {
          sites = sites.replace("n^", "n");
          sites = sites.replace("[^", "n");
        } else {
          sites = sites.replace("n", "");
          sites = sites.replace("[", "");
        }
        if (sites.contains("c^") || sites.contains("]^")) {
          sites = sites.replace("c^", "c");
          sites = sites.replace("]^", "c");
        } else {
          sites = sites.replace("c", "");
          sites = sites.replace("]", "");
        }
        sites = sites.replace("^", "");
        entries.add(new Entry(mod.massDelta, sites, source.variableSites, source.offsetSites));
      }
    }
    return entries;
  }

  /**
   * How much of an offset's sites a modification has, as {@link #entries} ranks the modifications of the offset's
   * mass: 2 all of them, 1 some, 0 none (or an offset allowed on any residue, which has no sites).
   */
  private static int siteOverlap(String sites, String offsetSites) {
    int shared = 0;
    for (int i = 0; i < offsetSites.length(); i++) {
      if (sites.indexOf(offsetSites.charAt(i)) >= 0) {
        shared++;
      }
    }
    return shared == 0 ? 0 : shared == offsetSites.length() ? 2 : 1;
  }

  /** A modification on its way to an {@link Entry}, with the MSFragger sites it came from. */
  private record Source(Mod mod, String variableSites, String offsetSites) {
  }
}
