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

package org.nesvilab.fragpipe.tools.transferlearning;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.regex.Pattern;

/**
 * The custom modification syntax the custom modifications fields take: {@code ;}-separated entries, each
 * {@code name@sites,composition,loss_composition,mass}. Every tool FragPipe hands the fields to reads it the same
 * way: FragCast, whose {@code featurize::parse_custom_mods} is the reference, MSBooster, the prediction server and
 * FPOP-Reporter. {@code custom_mods_conformance.tsv} in the test resources, a copy of FragCast's, holds the cases
 * they all must agree on. The rules:
 * <ul>
 *   <li>An entry has 4 comma-separated fields; a trailing comma is ignored, a fifth field with something in it is
 *   not.</li>
 *   <li>The sites are what follows the last {@code @}: residue letters, {@code n} and {@code c} for the peptide
 *   termini, and {@code *} for the 20 residues of {@link #WILDCARD_SITES}. Each character is a site, and one listed
 *   twice counts once. The name before the {@code @} must not be empty.</li>
 *   <li>The mass is a decimal number, optionally signed and with an exponent.</li>
 *   <li>A {@code name@site} defined twice must be defined the same way: composition, loss and mass the same text
 *   once trimmed. A mod written twice counts once.</li>
 * </ul>
 * FragPipe checks all but the compositions, which it leaves to the tools that read them, so that a field the tools
 * would refuse is refused before the run starts ({@link #problem}). The reasons are FragCast's, word for word.
 */
public final class CustomModSyntax {

  /** The residues a site of {@code *} stands for, in the order a wildcard expands to. */
  public static final String WILDCARD_SITES = "ACDEFGHIKLMNPQRSTVWY";

  /** The custom modifications field of the Library Builder tab, as an error message names it. */
  public static final String FIELD_LIBRARY_BUILDER = "<b>Custom modifications</b> in <b>Transfer Learning</b> and "
      + "<b>Predicted Library</b> in the <b>Library Builder</b> tab";
  /** FPOP-Reporter's custom modifications field, as an error message names it. */
  public static final String FIELD_FPOP_REPORTER = "<b>Custom modifications</b> in FPOP-Reporter's card in the "
      + "<b>Special Reports</b> tab";

  /** How many characters a line of an error message may take: the dialog's label never wraps (GUI-LAYOUT R5). */
  static final int MESSAGE_WIDTH = 110;

  /** A mass as every reader of the syntax takes it: no {@code NaN}, {@code Infinity}, hex or suffix. */
  private static final Pattern MASS = Pattern.compile("[+-]?([0-9]+\\.?[0-9]*|\\.[0-9]+)([eE][+-]?[0-9]+)?");

  private CustomModSyntax() {
  }

  /**
   * One modification on one site, as an entry with several sites stands for one per site.
   *
   * @param name        the name, without the {@code @}
   * @param site        a residue letter, or {@code n} or {@code c} for a peptide terminus
   * @param composition the composition as written, trimmed
   * @param loss        the loss composition as written, trimmed, empty when there is none
   * @param mass        the mass as written, trimmed
   */
  public record Entry(String name, char site, String composition, String loss, String mass) {

    /** The entry as the syntax writes it, {@code name@site,composition,loss,mass}. */
    @Override
    public String toString() {
      return name + "@" + site + "," + composition + "," + loss + "," + mass;
    }
  }

  /**
   * The modifications {@code mods} stands for, one per {@code name@site}, in the order written; a {@code name@site}
   * defined twice the same way is given once. The compositions are not read.
   *
   * @throws IllegalArgumentException with FragCast's reason, naming the entry, when an entry breaks a rule
   */
  public static List<Entry> expand(String mods) {
    final List<Entry> out = new ArrayList<>();
    if (mods == null) {
      return out;
    }
    final Map<String, String[]> defined = new HashMap<>(); // name@site -> {values, the entry that defined it}
    for (String raw : mods.split(";", -1)) {
      final String entry = raw.strip();
      if (entry.isEmpty()) {
        continue;
      }
      final String[] f = entry.split(",", -1);
      boolean extra = false;
      for (int i = 4; i < f.length; i++) {
        extra |= !f[i].strip().isEmpty();
      }
      if (f.length < 4 || extra) {
        throw new IllegalArgumentException("custom mod '" + entry + "' must have 4 comma-separated fields, "
            + "name@site,composition,loss_composition,mass (the loss composition may be blank, and a trailing "
            + "comma is ignored)");
      }
      final String label = f[0].strip();
      final int at = label.lastIndexOf('@');
      if (at < 0) {
        throw new IllegalArgumentException("custom mod '" + label
            + "' has no '@' between its name and its site, as in MyMod@STY");
      }
      final String name = label.substring(0, at).strip();
      if (name.isEmpty()) {
        throw new IllegalArgumentException("custom mod '" + label + "' has no name before its '@'");
      }
      final String site = label.substring(at + 1).strip();
      if (site.isEmpty()) {
        throw new IllegalArgumentException("custom mod '" + label + "' has no site after its '@'");
      }
      final String sites = sites(site);
      if (sites == null) {
        throw new IllegalArgumentException("custom mod '" + label + "': site '" + site
            + "' may hold only the residue letters " + WILDCARD_SITES + ", n for the peptide N-terminus, "
            + "c for the C-terminus and * for all 20 residues");
      }
      final String composition = f[1].strip();
      final String loss = f[2].strip();
      final String mass = f[3].strip();
      if (!isMass(mass)) {
        throw new IllegalArgumentException("custom mod '" + label + "': bad mass '" + mass + "'");
      }
      final String values = composition + "," + loss + "," + mass; // no field holds a comma
      for (char s : sites.toCharArray()) {
        final String key = name + "@" + s;
        final String[] before = defined.get(key);
        if (before == null) {
          defined.put(key, new String[]{values, entry});
          out.add(new Entry(name, s, composition, loss, mass));
        } else if (!before[0].equals(values)) {
          throw new IllegalArgumentException("custom mod '" + key + "' is defined twice with different values: '"
              + before[1] + "' and '" + entry + "'");
        }
      }
    }
    return out;
  }

  /**
   * Why {@code mods}, the text of the custom modifications field {@code field} names, does not follow the syntax,
   * as the message of an error dialog; null when it does or is blank. The compositions are not read.
   *
   * @param field the field, as {@link #FIELD_LIBRARY_BUILDER} or {@link #FIELD_FPOP_REPORTER} name it
   */
  public static String problem(String mods, String field) {
    try {
      expand(mods);
      return null;
    } catch (IllegalArgumentException e) {
      return message(field, e.getMessage());
    }
  }

  /**
   * Why the custom modification entries in {@code fpopMods}, the value FragPipe hands FPOP-Reporter as
   * {@code --fpop-mods}, do not follow the syntax, as {@link #problem} gives it; null when they do. FPOP-Reporter
   * reads a {@code ;}-separated chunk as an entry when it has an entry's shape, compositions included, and as one of
   * its own forms otherwise ({@code 15.9949@MWYF}, a bundled chemistry, a file). FragPipe does not read
   * compositions, so it takes the chunks of the looser shape {@link #looksLikeEntry} gives for entries: FPOP-Reporter
   * refuses such a chunk that is not an entry with the entry's own reason too, unless it reads as one of its own
   * forms, which a chunk of that shape does only when contrived ({@code OH=15.9949@M,,,}). FPOP-Reporter's limits on
   * top of the syntax, no {@code n} or {@code c} site and a name that can label a report column, are its own to
   * check.
   */
  public static String fpopProblem(String fpopMods) {
    if (fpopMods == null) {
      return null;
    }
    final List<String> entries = new ArrayList<>();
    for (String chunk : fpopMods.split(";", -1)) {
      if (looksLikeEntry(chunk)) {
        entries.add(chunk);
      }
    }
    return problem(String.join(";", entries), FIELD_FPOP_REPORTER);
  }

  /**
   * Whether {@code chunk} of an {@code --fpop-mods} value looks like a custom modification entry rather than one of
   * FPOP-Reporter's own forms: 4 comma-separated fields (a trailing comma ignored), an {@code @} in the first and in
   * no other, and a name before the last {@code @} that is not a number, as each of FPOP-Reporter's own
   * specifications starts with its mass. FPOP-Reporter's {@code CustomModSyntax.looksLikeEntry}, word for word.
   */
  static boolean looksLikeEntry(String chunk) {
    final String[] f = chunk.strip().split(",", -1);
    if (f.length < 4) {
      return false;
    }
    for (int i = 4; i < f.length; i++) {
      if (!f[i].strip().isEmpty()) {
        return false;
      }
    }
    for (int i = 1; i < f.length; i++) {
      if (f[i].indexOf('@') >= 0) {
        return false;
      }
    }
    final int at = f[0].lastIndexOf('@');
    return at >= 0 && !isMass(f[0].substring(0, at).strip());
  }

  /**
   * The sites {@code site} stands for, one character each, {@code *} expanded to {@link #WILDCARD_SITES} and a site
   * listed twice once, in the order written; null when a character is none of these.
   */
  static String sites(String site) {
    final StringBuilder sites = new StringBuilder();
    for (char c : site.toCharArray()) {
      final String these;
      if (c == '*') {
        these = WILDCARD_SITES;
      } else if (c == 'n' || c == 'c' || WILDCARD_SITES.indexOf(c) >= 0) {
        these = String.valueOf(c);
      } else {
        return null;
      }
      for (char s : these.toCharArray()) {
        if (sites.indexOf(String.valueOf(s)) < 0) {
          sites.append(s);
        }
      }
    }
    return sites.toString();
  }

  /** Whether {@code text} is a mass every reader takes: a finite decimal number. */
  static boolean isMass(String text) {
    return MASS.matcher(text).matches() && Double.isFinite(Double.parseDouble(text));
  }

  /**
   * The error dialog's message: the field, FragCast's reason, and the syntax. The dialog shows it in a label that
   * never wraps, so its lines are broken by hand, each at most {@link #MESSAGE_WIDTH} characters, as wide as the
   * dialog can be with room left; the reason quotes what was typed, which is escaped, as the label reads HTML.
   */
  static String message(String field, String reason) {
    return wrap(field + " does not follow the custom modification syntax:") + "\n"
        + wrap(escapeHtml(reason) + ".") + "\n"
        + wrap("Write each modification as <b>name@sites,composition,loss_composition,mass</b>, separated by "
        + "semicolons, e.g. <b>Glycan@N,C(76)H(126)N(2)O(60),,2026.68698</b>. The sites are residue letters, n or c "
        + "for a peptide terminus, or * for all 20 residues.");
  }

  /** {@code text} broken at spaces into lines of at most {@link #MESSAGE_WIDTH} characters, tags not counted. */
  static String wrap(String text) {
    final StringBuilder out = new StringBuilder();
    int lineLength = -1; // none yet
    for (String word : text.split(" ", -1)) {
      final int length = visibleLength(word);
      if (lineLength >= 0 && lineLength + 1 + length > MESSAGE_WIDTH) {
        out.append('\n');
        lineLength = 0;
      } else if (lineLength >= 0) {
        out.append(' ');
        lineLength++;
      } else {
        lineLength = 0;
      }
      out.append(word);
      lineLength += length;
    }
    return out.toString();
  }

  /** How many characters {@code html} shows: its tags take none and an entity one. */
  static int visibleLength(String html) {
    return html.replaceAll("<[^>]*>", "").replaceAll("&[a-zA-Z]+;", "x").length();
  }

  private static String escapeHtml(String text) {
    return text.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;");
  }
}
