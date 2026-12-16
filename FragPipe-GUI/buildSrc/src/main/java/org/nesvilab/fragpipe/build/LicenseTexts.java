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

package org.nesvilab.fragpipe.build;

import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import java.util.stream.Stream;

/**
 * The repository's license-texts/: one {@code <id>.txt} per license that a package names, by its SPDX id (Apache-2.0,
 * GPL-3.0) or LicenseRef (LicenseRef-Public-Domain), and per license exception (Classpath-exception-2.0). The SPDX
 * texts are those of SPDX license-list-data, but where SPDX's text gives a sample copyright line, the text holds the
 * template's placeholder instead (X11-swapped), so that no holder of another work stands in it; an id ending in -only
 * or -or-later takes the text of the id without it (GPL-3.0-or-later the text of GPL-3.0). A file whose only line is {@code same as <id>} gives the text of that id,
 * for licenses with one text and several ids, as the academic licenses of MSFragger, IonQuant and diaTracer. A text
 * whose first line starts with DRAFT is not approved yet; the release tasks fail while one is there.
 */
public final class LicenseTexts {

  /** The folder in the repository. */
  public static final String FOLDER = "license-texts";

  /** What a package entry names when no license is known (the SPDX term). */
  public static final String NO_ASSERTION = "NOASSERTION";

  /** The first word of a text that is not approved yet. */
  static final String DRAFT = "DRAFT";

  private static final Pattern ALIAS = Pattern.compile("same as (\\S+)");

  /** The words of an SPDX expression that are no license: the operators and the parentheses. */
  private static final Set<String> OPERATORS = Set.of("AND", "OR", "WITH");

  /**
   * The licenses that let whoever distributes a binary of the work do so only when they make its source code
   * available and say where, or give it: the CDDL, the EPL, the GPL, the LGPL and the MPL, by SPDX id. COPYLEFT of
   * FragPipe-GUI/scripts/third_party_licenses/common.py names the same licenses, by id and also by the words that POMs
   * and other metadata give them, as its lists name a license as a package's metadata does, which this build does not
   * need: the licenses it reads are SPDX expressions. A change here belongs there too.
   */
  private static final Pattern SOURCE_LICENSE = Pattern.compile("(CDDL|EPL|GPL|LGPL|MPL)-.*");

  /**
   * The exceptions that let a program linked with the compiled library be distributed without restriction coming from
   * the library: the GCC Runtime Library Exception, and the older exception of glibc's and libgcc's files. A license
   * WITH one of them asks for no source code. LINKING_EXCEPTION of common.py (see {@link #SOURCE_LICENSE}) names the
   * same exceptions.
   */
  private static final Pattern LINKING_EXCEPTION = Pattern.compile("GCC-exception-(2\\.0|2\\.0-note|3\\.1)");

  /**
   * Where a license's terms end, in the texts that have more after them (an appendix, or advice on applying it), as
   * {@link #fold} gives it.
   */
  private static final Pattern END_OF_TERMS = Pattern.compile("\\bend of terms and conditions\\b");

  /**
   * What copies of a license word differently and that sets no terms, as {@link #fold} gives it: the FSF's address,
   * which the GNU licenses give in three versions, and the Lesser or Library of the LGPL's name, which the GPL-2.0
   * gives in either. _NOISE of common.py (FragPipe-GUI/scripts/third_party_licenses) holds these too.
   */
  private static final Pattern NOISE = Pattern.compile(
      "\\b(675 mass ave(nue)? cambridge ma 02139|59 temple place( suite 330)? boston ma 02111 1307"
          + "|51 franklin st(reet)? fifth floor boston ma 02110 13(01|35))( usa)?\\b"
          + "|\\b(lesser|library) (?=general public license\\b)");

  /** The letters of a list's items ("a.", "(b)", "iv)"), which copies give in different forms or leave out. */
  private static final Pattern ITEM_LETTER = Pattern.compile("[a-z]|i{1,3}|iv|vi{0,3}|ix");

  /**
   * How many words longer than the appendix of a standard text a copy's may be, and how many of its last words a copy's
   * must end with (see {@link #isAppendix}).
   */
  private static final int APPENDIX_SLACK = 10;
  private static final int APPENDIX_END = 12;

  private final Path dir;

  /** The texts of {@link #dir}, folded (see {@link #fold}), with their ids; made on the first {@link #copyOf}. */
  private Map<String, String> folded;

  /**
   * The terms of the texts of {@link #dir} that end them with END OF TERMS AND CONDITIONS, folded and up to it, with
   * their ids and what follows them; made on the first {@link #copyOf}.
   */
  private Map<String, Terms> terms;

  /** The text {@code id}, whose words after END OF TERMS AND CONDITIONS are {@code appendix}. */
  private record Terms(String id, String appendix) {
  }

  public LicenseTexts(Path dir) {
    this.dir = dir;
  }

  /**
   * The id of the text of license-texts/ that {@code content} is a copy of, or null when it is none, so that a package
   * need not hold it twice. A copy has the text's words; it may differ from the text in case, punctuation, spaces and
   * line breaks, in http:// for https://, in the letters of its list items, in what sets no terms (see
   * {@link #NOISE}), and after END OF TERMS AND CONDITIONS, where it may end, or give the appendix of the Apache
   * License 2.0 or the GPL's advice on applying it in another wording (see {@link #isAppendix}). A copy that names a
   * holder in its terms (as a copy of the MIT or a BSD license does), or adds or changes a word of them, is none. A
   * file that points to another ("same as ...") or is not approved is not compared.
   */
  public String copyOf(byte[] content) {
    if (folded == null) {
      folded = new HashMap<>();
      terms = new HashMap<>();
      if (Files.isDirectory(dir)) {
        try (Stream<Path> files = Files.list(dir)) {
          for (Path file : files.filter(f -> f.getFileName().toString().endsWith(".txt")).sorted().toList()) {
            String text = read(file);
            if (ALIAS.matcher(text.strip()).matches() || isDraft(text)) {
              continue;
            }
            String whole = fold(text);
            folded.putIfAbsent(whole, name(file));
            Matcher end = END_OF_TERMS.matcher(whole);
            if (end.find()) {
              terms.putIfAbsent(whole.substring(0, end.end()),
                  new Terms(name(file), whole.substring(end.end()).strip()));
            }
          }
        } catch (IOException e) {
          throw new UncheckedIOException(e);
        }
      }
    }
    String words = fold(new String(content, StandardCharsets.UTF_8));
    String id = folded.get(words);
    Matcher end = END_OF_TERMS.matcher(words);
    if (id != null || !end.find()) {
      return id;
    }
    Terms standard = terms.get(words.substring(0, end.end()));
    boolean copy = standard != null && isAppendix(words.substring(end.end()).strip(), standard.appendix());
    return copy ? standard.id() : null;
  }

  /**
   * Whether {@code rest}, what a copy holds after END OF TERMS AND CONDITIONS, is nothing, or the standard text's
   * {@code appendix} in another wording: it ends with the appendix's last {@value #APPENDIX_END} words, and has at most
   * {@value #APPENDIX_SLACK} words more, so that it adds no exception or other terms.
   */
  private static boolean isAppendix(String rest, String appendix) {
    if (rest.isEmpty()) {
      return true;
    }
    if (appendix.isEmpty()) {
      return false;
    }
    List<String> ours = List.of(appendix.split(" "));
    List<String> theirs = List.of(rest.split(" "));
    List<String> last = ours.subList(Math.max(0, ours.size() - APPENDIX_END), ours.size());
    return theirs.size() <= ours.size() + APPENDIX_SLACK && theirs.size() >= last.size()
        && theirs.subList(theirs.size() - last.size(), theirs.size()).equals(last);
  }

  /**
   * {@code text} as {@link #copyOf} compares it: its words in lower case, joined by a blank, with http:// for https://,
   * without the letters of list items and what {@link #NOISE} matches.
   */
  private static String fold(String text) {
    String words = text.toLowerCase(Locale.ROOT).replace("https://", "http://")
        .replace("gnu.org/philosophy/why-not", "gnu.org/licenses/why-not").replaceAll("[^a-z0-9]+", " ");
    words = NOISE.matcher(words).replaceAll(" ");
    return Stream.of(words.split(" ")).filter(w -> !w.isEmpty() && !ITEM_LETTER.matcher(w).matches())
        .collect(Collectors.joining(" "));
  }

  /** A license text: {@code key} names the file it comes from, so that ids that share a text share a key. */
  public record Text(String key, String content) {
  }

  /** The text of {@code id}. */
  public Text text(String id) {
    Path file = file(id);
    if (file == null) {
      throw new IllegalStateException(FOLDER + "/ holds no text of " + id + "; put it there as " + id + ".txt");
    }
    String content = read(file);
    Matcher alias = ALIAS.matcher(content.strip());
    if (alias.matches()) {
      Path target = file(alias.group(1));
      if (target == null || ALIAS.matcher(read(target).strip()).matches()) {
        throw new IllegalStateException(FOLDER + "/" + file.getFileName() + " points to " + alias.group(1)
            + ", whose text " + FOLDER + "/ does not hold");
      }
      return new Text(name(target), read(target));
    }
    return new Text(name(file), content);
  }

  /** The ids of {@code expression} that {@code license-texts/} holds no text of; NOASSERTION needs none. */
  public List<String> missing(String expression) {
    return ids(expression).stream().filter(id -> !id.equals(NO_ASSERTION) && file(id) == null).toList();
  }

  private Path file(String id) {
    for (String name : List.of(id, id.replaceFirst("-(only|or-later)$", ""))) {
      Path file = dir.resolve(name + ".txt");
      // The name is matched in its case on every platform, so that a build on Windows fails where one on Linux would.
      if (Files.isRegularFile(file) && realName(file).equals(name + ".txt")) {
        return file;
      }
    }
    return null;
  }

  private static String realName(Path file) {
    try {
      return file.toRealPath().getFileName().toString();
    } catch (IOException e) {
      throw new UncheckedIOException(e);
    }
  }

  private static String name(Path file) {
    return file.getFileName().toString().replaceFirst("\\.txt$", "");
  }

  private static String read(Path file) {
    try {
      return Files.readString(file, StandardCharsets.UTF_8).replace("\r\n", "\n");
    } catch (IOException e) {
      throw new UncheckedIOException(e);
    }
  }

  static boolean isDraft(String content) {
    return content.stripLeading().startsWith(DRAFT);
  }

  /** The texts of {@code dir} that are not approved yet, by file name. */
  public static List<String> drafts(Path dir) throws IOException {
    if (!Files.isDirectory(dir)) {
      return List.of();
    }
    try (Stream<Path> files = Files.list(dir)) {
      return files.filter(f -> f.getFileName().toString().endsWith(".txt")).filter(f -> isDraft(read(f)))
          .map(f -> f.getFileName().toString()).sorted().toList();
    }
  }

  /** The licenses and exceptions {@code expression} names, in order, each once. */
  public static List<String> ids(String expression) {
    Set<String> ids = new LinkedHashSet<>();
    for (String word : expression.replace("(", " ").replace(")", " ").trim().split("\\s+")) {
      if (!word.isEmpty() && !OPERATORS.contains(word.toUpperCase(Locale.ROOT))) {
        ids.add(word);
      }
    }
    return List.copyOf(ids);
  }

  /**
   * Whether whoever distributes a binary under {@code expression} must make its source code available: every choice
   * the expression gives (the terms its top-level ORs join) includes a CDDL, EPL, GPL, LGPL or MPL license. A term in
   * parentheses counts only when every choice it gives does; a term WITH a GCC linking exception does not count.
   * needs_source of FragPipe-GUI/scripts/third_party_licenses/common.py decides the same for the lists of what a tool
   * bundles; a change to one belongs in the other. It differs in that it matches license names as well as ids, in any
   * case (see {@link #SOURCE_LICENSE}), takes AND and OR in capitals only, and takes the exception only after WITH at
   * the end of a term, where SPDX puts it.
   */
  public static boolean needsSourceOffer(String expression) {
    for (String choice : topLevel(expression, "OR")) {
      if (topLevel(choice, "AND").stream().noneMatch(LicenseTexts::termNeedsSourceOffer)) {
        return false;
      }
    }
    return true;
  }

  private static boolean termNeedsSourceOffer(String term) {
    String t = term.trim();
    if (t.startsWith("(") && t.endsWith(")")) {
      return needsSourceOffer(t.substring(1, t.length() - 1));
    }
    List<String> ids = ids(t);
    return ids.stream().anyMatch(id -> SOURCE_LICENSE.matcher(id).matches())
        && ids.stream().noneMatch(id -> LINKING_EXCEPTION.matcher(id).matches());
  }

  /** The terms that {@code operator} (OR or AND) joins outside parentheses in {@code expression}. */
  private static List<String> topLevel(String expression, String operator) {
    List<String> terms = new ArrayList<>();
    int depth = 0;
    String[] words = expression.replace("(", " ( ").replace(")", " ) ").trim().split("\\s+");
    StringBuilder current = new StringBuilder();
    for (String word : words) {
      if (word.equals("(")) {
        depth++;
      } else if (word.equals(")")) {
        depth--;
      } else if (depth == 0 && word.equalsIgnoreCase(operator)) {
        terms.add(current.toString());
        current.setLength(0);
        continue;
      }
      current.append(' ').append(word);
    }
    terms.add(current.toString());
    return terms;
  }
}
