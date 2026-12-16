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

package org.nesvilab.utils.swing;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import javax.swing.JFileChooser;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;

/**
 * {@link FileChooserUtils#setPath(JFileChooser, String, Path)}, which the custom model and spectral library boxes call
 * with the text in the box and the user's home folder ({@link FileChooserUtils#userHome()}): Browse opens at the file
 * in the box, else in that folder when it is one, else where Java opens it, and makes nothing. The chooser needs no
 * display.
 */
public class FileChooserUtilsTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  /** The home folder is Java's user.home, as it names it. */
  @Test
  public void userHomeIsJavasUserHome() {
    assertEquals(Paths.get(System.getProperty("user.home")), FileChooserUtils.userHome());
  }

  @Test
  public void opensAtTheFileInTheBox() throws IOException {
    final Path home = tmp.newFolder("home").toPath();
    final Path model = Files.createFile(tmp.newFolder("elsewhere").toPath().resolve("hela.zip"));
    final JFileChooser fc = new JFileChooser();
    FileChooserUtils.setPath(fc, model.toString(), home);
    assertEquals(model.toFile(), fc.getSelectedFile());
    assertEquals(model.getParent().toFile().getCanonicalFile(), fc.getCurrentDirectory().getCanonicalFile());
  }

  @Test
  public void opensInTheHomeFolderWhenTheBoxIsBlankOrItsFileIsGone() throws IOException {
    final Path home = tmp.newFolder("home").toPath();
    final String gone = tmp.getRoot().toPath().resolve("FragPipe-24.0").resolve("models").resolve("hela.zip")
        .toString();
    for (String text : new String[]{null, "", "  ", gone}) {
      final String which = "box [" + text + "]";
      final JFileChooser fc = new JFileChooser();
      FileChooserUtils.setPath(fc, text, home);
      assertEquals(which, home.toFile().getCanonicalFile(), fc.getCurrentDirectory().getCanonicalFile());
      assertNull(which, fc.getSelectedFile());
    }
  }

  /** A home folder that is missing, a file of its name, or none at all leaves the dialog where Java opens it. */
  @Test
  public void opensWhereJavaDoesWithoutTheFolder() throws IOException {
    final Path missing = tmp.getRoot().toPath().resolve("home");
    final Path file = Files.createFile(tmp.newFolder("users").toPath().resolve("someone"));
    for (Path fallback : new Path[]{missing, file, null}) {
      final String which = "folder [" + fallback + "]";
      final JFileChooser fc = new JFileChooser();
      final File javaDefault = fc.getCurrentDirectory();
      FileChooserUtils.setPath(fc, "", fallback);
      assertEquals(which, javaDefault, fc.getCurrentDirectory());
      assertNull(which, fc.getSelectedFile());
    }
    assertFalse("the home folder was made", Files.exists(missing));
  }
}
