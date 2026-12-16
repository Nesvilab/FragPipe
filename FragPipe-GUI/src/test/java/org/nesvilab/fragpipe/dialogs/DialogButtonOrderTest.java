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

package org.nesvilab.fragpipe.dialogs;

import static org.junit.Assert.assertEquals;
import static org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.GLYCAN_MODS_NAME;
import static org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.GLYCAN_RESIDUES_NAME;
import static org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.OXONIUM_IONS_NAME;

import java.awt.Component;
import java.awt.Container;
import java.awt.GraphicsEnvironment;
import java.awt.Point;
import java.awt.Rectangle;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.concurrent.Callable;
import javax.swing.JButton;
import javax.swing.JDialog;
import javax.swing.LookAndFeel;
import javax.swing.SwingUtilities;
import javax.swing.UIManager;
import net.miginfocom.layout.PlatformDefaults;
import org.junit.After;
import org.junit.AfterClass;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.tabs.TabGlyco;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetsCheck.Context;
import org.nesvilab.fragpipe.tools.glyco.GlycanDatabaseFile;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinition;
import org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader;
import org.nesvilab.fragpipe.tools.glyco.OxoniumIonDefinition;
import org.nesvilab.fragpipe.util.MassOffsetUtils.MassOffset;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Dialogs;
import org.nesvilab.utils.swing.WorkArea;
import umich.ms.glyco.Glycan;
import umich.ms.glyco.GlycanParser;
import umich.ms.glyco.GlycanResidue;

/**
 * The converted {@code JDialog}s whose old layout gave each of their buttons a cell of its own keep their buttons'
 * order on every platform (GUI-LAYOUT.md, R1 and R3). MigLayout puts buttons tagged "ok" and "cancel" in the platform's
 * order only within one cell, so these buttons were never reordered: the mass offsets editor's OK and Cancel and the
 * glycan definitions editor's Save and Cancel (tagged, in cells of their own), and the buttons of Undefined glycan
 * residues and Save glycan database (untagged, a cell each). Each dialog is built under macOS's and Linux's (GNOME's)
 * button orders, under which {@link Dialogs#okCancel} puts Cancel first, and its buttons are read from the left. The
 * dialogs whose old buttons shared one cell keep the platform's order through {@link Dialogs#okCancel}
 * ({@code DialogHelpersTest}). Every window is packed offscreen, never shown, and no button is pressed.
 */
public class DialogButtonOrderTest {

  /** A 1280x720 screen less a 48 px taskbar */
  private static final Rectangle SMALL = new Rectangle(0, 0, 1280, 672);
  /** MigLayout's button orders on macOS and on Linux, as {@link PlatformDefaults#setPlatform} sets them */
  private static final String MAC_BUTTON_ORDER = "L_HE+U+NYBXCOA_I_R";
  private static final String GNOME_BUTTON_ORDER = "L_HE+UNYACBXO_I_R";
  private static final List<String> ORDERS = Arrays.asList(MAC_BUTTON_ORDER, GNOME_BUTTON_ORDER);
  private static final Path SHIPPED = FragpipeLocations.get().getDirGlycanDatabases().resolve(TabGlyco.backupFilesFolder);
  private static final String GLYCAN_DATABASE = "Human_N-glycans-Reference-144.glyc";
  private static LookAndFeel previous;

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @BeforeClass
  public static void useTheTheme() throws Exception {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
    previous = UIManager.getLookAndFeel();
    SwingUtilities.invokeAndWait(SwingUtils::setLaf);
  }

  @AfterClass
  public static void restoreLookAndFeel() throws Exception {
    if (previous != null) {
      SwingUtilities.invokeAndWait(() -> {
        try {
          UIManager.setLookAndFeel(previous);
        } catch (Exception e) {
          throw new IllegalStateException(e);
        }
      });
    }
  }

  @After
  public void useTheScreensAgain() {
    WorkArea.simulate(null);
  }

  /** The orders this test uses do put Cancel first where buttons go through {@link Dialogs#okCancel}. */
  @Test
  public void underTheseOrdersOkCancelPutsCancelFirst() throws Exception {
    for (String order : ORDERS) {
      final List<String> got = new ArrayList<>();
      underOrder(order, () -> {
        for (Component c : Dialogs.okCancel(new JButton("OK"), new JButton("Cancel"))) {
          got.add(((JButton) c).getText());
        }
        return null;
      });
      assertEquals(order, Arrays.asList("Cancel", "OK"), got);
    }
  }

  @Test
  public void theMassOffsetsEditorKeepsOkBeforeCancel() throws Exception {
    final List<MassOffset> offsets = new ArrayList<>();
    offsets.add(new MassOffset(0));
    offsets.add(new MassOffset(79.96633, "STY", new double[0], new double[0], new double[0]));
    assertOrder(() -> new MassOffsetsEditorDialog(null, offsets, false, Context.none()), "OK", "Cancel");
  }

  @Test
  public void theGlycanDefinitionsEditorKeepsOpenFolderSaveCancel() throws Exception {
    final Path dir = tmp.newFolder().toPath();
    for (String name : Arrays.asList(GLYCAN_RESIDUES_NAME, GLYCAN_MODS_NAME, OXONIUM_IONS_NAME)) {
      Files.copy(SHIPPED.resolve("backup_" + name), dir.resolve(name));
    }
    final List<GlycanDefinition> residues = GlycanDefinition.readResidues(dir.resolve(GLYCAN_RESIDUES_NAME));
    final List<GlycanDefinition> mods = GlycanDefinition.readMods(dir.resolve(GLYCAN_MODS_NAME));
    final List<OxoniumIonDefinition> ions = OxoniumIonDefinition.read(dir.resolve(OXONIUM_IONS_NAME));
    assertOrder(() -> new GlycanDefinitionsEditorDialog(null, dir, residues, mods, ions), "Open folder", "Save",
        "Cancel");
  }

  @Test
  public void undefinedGlycanResiduesKeepsItsButtonsInOrder() throws Exception {
    final Path file = tmp.newFile("my-glycans.glyc").toPath();
    Files.write(file, List.of("HexNAc(2)Hex(5)", "HexNAc(2)Man(5)", "HexNAc(2)Hex(3)Kdo(1)", "HexNAc(1)Foo(1)"),
        StandardCharsets.UTF_8);
    final GlycoMassLoader loader = new GlycoMassLoader(false);
    final GlycanDatabaseFile.UndefinedElements undefined = GlycanDatabaseFile.read(file)
        .findUndefinedElements(loader.glycanResidues);
    assertOrder(() -> new UndefinedGlycanElementsDialog(null, "my-glycans.glyc", undefined, loader.glycanResidues),
        "Add and load", "Load without them", "Cancel");
  }

  @Test
  public void saveGlycanDatabaseKeepsSaveBeforeCancel() throws Exception {
    final HashMap<String, GlycanResidue> residues = GlycanParser.parseGlycanResiduesAndMods(
        SHIPPED.resolve("backup_" + GLYCAN_RESIDUES_NAME).toString(),
        SHIPPED.resolve("backup_" + GLYCAN_MODS_NAME).toString());
    final GlycanDatabaseFile db = GlycanDatabaseFile.read(FragpipeLocations.get().getDirGlycanDatabases()
        .resolve(GLYCAN_DATABASE));
    final List<Glycan> glycans = db.parse(residues);
    assertOrder(() -> new GlycanDatabaseSaveDialog(null, glycans, glycans, db.getGlyTouCanIds(residues)), "Save...",
        "Cancel");
  }

  /**
   * Builds the dialog under each order, on a 1280x720 screen, and checks that the buttons with {@code texts} sit on
   * one row in that order from the left.
   */
  private void assertOrder(Callable<JDialog> build, String... texts) throws Exception {
    WorkArea.simulate(SMALL);
    for (String order : ORDERS) {
      final List<String> got = underOrder(order, () -> {
        final JDialog d = build.call();
        try {
          d.validate();
          final List<JButton> buttons = new ArrayList<>();
          for (JButton b : descendants(d.getContentPane(), JButton.class)) {
            if (Arrays.asList(texts).contains(b.getText())) {
              buttons.add(b);
            }
          }
          buttons.sort((a, b) -> Integer.compare(at(a, d).x, at(b, d).x));
          final List<String> row = new ArrayList<>();
          for (JButton b : buttons) {
            row.add(b.getText() + (at(b, d).y == at(buttons.get(0), d).y ? "" : " (on another row)"));
          }
          return row;
        } finally {
          d.dispose();
        }
      });
      assertEquals("left to right, under the button order " + order, Arrays.asList(texts), got);
    }
  }

  /** {@code c} run on the EDT with MigLayout's button order set to {@code order}, then set back. */
  private static <T> T underOrder(String order, Callable<T> c) throws Exception {
    final Object[] got = new Object[1];
    final Exception[] thrown = new Exception[1];
    SwingUtilities.invokeAndWait(() -> {
      final String before = PlatformDefaults.getButtonOrder();
      try {
        PlatformDefaults.setButtonOrder(order);
        got[0] = c.call();
      } catch (Exception e) {
        thrown[0] = e;
      } finally {
        PlatformDefaults.setButtonOrder(before);
      }
    });
    if (thrown[0] != null) {
      throw thrown[0];
    }
    @SuppressWarnings("unchecked") final T t = (T) got[0];
    return t;
  }

  /** Where {@code b} sits in {@code d}. */
  private static Point at(JButton b, JDialog d) {
    return SwingUtilities.convertPoint(b.getParent(), b.getLocation(), d);
  }

  /** The components of {@code type} under {@code root}, at any depth. */
  private static <T extends Component> List<T> descendants(Container root, Class<T> type) {
    final List<T> all = new ArrayList<>();
    for (Component c : root.getComponents()) {
      if (type.isInstance(c)) {
        all.add(type.cast(c));
      }
      if (c instanceof Container) {
        all.addAll(descendants((Container) c, type));
      }
    }
    return all;
  }
}
