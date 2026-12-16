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

package org.nesvilab.fragpipe.api;

import static java.nio.charset.StandardCharsets.UTF_8;
import static org.junit.Assert.assertTrue;

import java.awt.Component;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.Arrays;
import java.util.concurrent.TimeUnit;
import javax.swing.JOptionPane;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;

/**
 * The database download without a save location hint, {@link DownloadDbHelper#downloadDb(Component, String)}, opens
 * the "Download options" question as the download with a hint does. The question is modal, so the call runs in a
 * headless JVM of its own: there the question throws {@link java.awt.HeadlessException} before any window exists, and
 * the call goes no further (no file chooser, no philosopher, no saved setting). The child JVM's java.io.tmpdir is a
 * folder of this test, away from FragPipe's cache and settings.
 */
public class DownloadDbHelperTest {

  private static final long CHILD_EXIT_TIMEOUT_SECONDS = 60;

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void theDownloadWithoutAHintOpensTheDownloadOptions() throws Exception {
    final String out = runHeadless(TwoArgumentDownload.class);

    assertTrue("the download without a hint must reach the Download options question, which throws headless;"
        + " the child JVM printed:\n" + out, out.contains("THREW java.awt.HeadlessException"));
    assertTrue("the question must come from JOptionPane; the child JVM printed:\n" + out,
        out.contains("JOPTIONPANE true"));
  }

  /** Runs {@code main} in a headless JVM of its own, with the tests' classpath, and returns what it printed. */
  private String runHeadless(Class<?> main) throws Exception {
    final Path tmpdir = tmp.newFolder("tmpdir").toPath();
    final Path output = tmp.getRoot().toPath().resolve("child.log");
    // The classpath goes in an argument file, as it can be longer than a Windows command line. Forward slashes: in an
    // argument file a backslash within quotes is an escape character.
    final Path argFile = Files.write(tmp.getRoot().toPath().resolve("java.args"),
        Arrays.asList("-cp", "\"" + System.getProperty("java.class.path").replace('\\', '/') + "\""), UTF_8);
    final boolean windows = System.getProperty("os.name").toLowerCase().startsWith("windows");
    final String java = Paths.get(System.getProperty("java.home"), "bin", windows ? "java.exe" : "java").toString();
    final Process child = new ProcessBuilder(java, "-Xmx256m", "-Xss512k", "-Djava.awt.headless=true",
        "-Djava.io.tmpdir=" + tmpdir, "@" + argFile, main.getName())
        .redirectErrorStream(true).redirectOutput(output.toFile()).start();
    try {
      final boolean exited = child.waitFor(CHILD_EXIT_TIMEOUT_SECONDS, TimeUnit.SECONDS);
      final String printed = new String(Files.readAllBytes(output), UTF_8);
      assertTrue("the child JVM did not exit; it printed:\n" + printed, exited);
      return printed;
    } finally {
      child.destroyForcibly();
    }
  }

  /**
   * Calls the download without a hint and prints the class of what it throws, whether a frame of the throw is in
   * {@link JOptionPane}, and the top frames.
   */
  public static final class TwoArgumentDownload {
    public static void main(String[] args) {
      try {
        DownloadDbHelper.downloadDb((Component) null, "philosopher");
        System.out.println("THREW none");
      } catch (Throwable t) {
        System.out.println("THREW " + t.getClass().getName());
        final StackTraceElement[] frames = t.getStackTrace();
        System.out.println("JOPTIONPANE " + Arrays.stream(frames)
            .anyMatch(f -> f.getClassName().equals(JOptionPane.class.getName())));
        for (int i = 0; i < Math.min(frames.length, 12); i++) {
          System.out.println("  at " + frames[i]);
        }
      }
      System.out.flush();
      System.exit(0); // nothing the call started may keep this JVM alive
    }
  }
}
