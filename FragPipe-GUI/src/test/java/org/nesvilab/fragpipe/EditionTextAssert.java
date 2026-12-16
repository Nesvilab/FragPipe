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

package org.nesvilab.fragpipe;

import static org.junit.Assert.assertFalse;

import java.util.Locale;

/**
 * Checks on user-facing text in an edition without remote services, which must not send anyone
 * looking for a server (a prediction server, or FragNovo's remote execution) or a credential file
 * to reach one.
 */
public final class EditionTextAssert {

  private static final String[] SERVER_WORDS = {"server", "remote", "credential", "alphapeptdeep"};

  private EditionTextAssert() {
  }

  public static void assertMentionsNoServer(String text) {
    assertMentionsNone(text, SERVER_WORDS);
  }

  private static void assertMentionsNone(String text, String[] words) {
    final String lower = text.toLowerCase(Locale.ROOT);
    for (String word : words) {
      assertFalse("mentions \"" + word + "\": " + text, lower.contains(word));
    }
  }
}
