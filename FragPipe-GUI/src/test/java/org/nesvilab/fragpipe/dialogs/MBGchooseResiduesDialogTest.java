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
import static org.junit.Assert.assertFalse;

import java.awt.GraphicsEnvironment;
import java.io.InputStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import javax.swing.AbstractButton;
import javax.swing.SwingUtilities;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.api.GlycoModsTable;
import org.nesvilab.fragpipe.api.GlycoModsTableModel;
import org.nesvilab.fragpipe.tabs.TabGlyco;
import org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader;

/**
 * Pick residues of the MBG card (Choose MBG residues) checks the residues and mods the Residues to add field lists,
 * whether as bare names or as Name(1), the form the dialog writes and the built-in workflows store, so that OK without
 * changes gives the field back as it was; an empty field checks HexNAc, Hex and Fuc. Rows ticked by clicks on their
 * boxes go into the field when OK is clicked. Each dialog is built on the EDT, read and disposed, never shown.
 */
public class MBGchooseResiduesDialogTest {

  private static final String KEY = "mbg.residues_to_add";

  private static GlycoMassLoader loader;

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
    loader = new GlycoMassLoader(false);
  }

  /** What the dialog opened on a field shows: the names of the checked rows, and what OK writes back. */
  private static final class Opened {
    final Set<String> checked = new TreeSet<>();
    String output;
  }

  private static Opened open(String residues) throws Exception {
    final Opened opened = new Opened();
    final Exception[] failure = new Exception[1];
    SwingUtilities.invokeAndWait(() -> {
      MBGchooseResiduesDialog dialog = null;
      try {
        dialog = new MBGchooseResiduesDialog(null, loader, residues);
        final GlycoModsTableModel model = dialog.tableGlycoMods.model;
        for (int row = 0; row < model.getRowCount(); row++) {
          if (Boolean.TRUE.equals(model.getValueAt(row, 0))) {
            opened.checked.add((String) model.getValueAt(row, 1));
          }
        }
        opened.output = model.getMBGresidues();
      } catch (Exception e) {
        failure[0] = e;
      } finally {
        if (dialog != null) {
          dialog.dispose();
        }
      }
    });
    if (failure[0] != null) {
      throw failure[0];
    }
    return opened;
  }

  /** What clicks on the unchecked rows' boxes, then OK, do. */
  private static final class Ticked {
    /** The rows clicked. */
    final Set<String> clicked = new TreeSet<>();
    /** The rows after whose click the table was still editing. */
    final Set<String> leftEditing = new TreeSet<>();
    /** What the clicks and OK threw, which FragPipe shows in its error window, one for each. */
    final List<String> errors = new ArrayList<>();
    /** Residues to add after OK: the checked rows, or the field as it was if OK threw before setting it. */
    String field;
  }

  /**
   * The dialog opened on a field, the box of each unchecked row clicked, top to bottom, then OK, as MBGPanel takes it:
   * stop the table's editing (TabGlyco.stopJTableEditing), then set the field to getMBGresidues. Each click and OK is
   * its own event on the EDT, so what one throws does not stop the next.
   */
  private static Ticked tickUncheckedRows(String residues) throws Exception {
    final Ticked ticked = new Ticked();
    final Exception[] failure = new Exception[1];
    SwingUtilities.invokeAndWait(() -> {
      MBGchooseResiduesDialog dialog = null;
      try {
        dialog = new MBGchooseResiduesDialog(null, loader, residues);
        final GlycoModsTable table = dialog.tableGlycoMods;
        final GlycoModsTableModel model = table.model;
        for (int row = 0; row < model.getRowCount(); row++) {
          if (Boolean.TRUE.equals(model.getValueAt(row, 0))) {
            continue;
          }
          final String name = (String) model.getValueAt(row, 1);
          ticked.clicked.add(name);
          // a click on a box: the table stops the editor open on another cell and opens its check box editor on this
          // one; the box, ticked, stops the editor, which sets the value in the model and closes the editor
          try {
            if (table.editCellAt(row, 0)) {
              ((AbstractButton) table.getEditorComponent()).doClick(0);
            } else {
              ticked.errors.add(name + ": the box opened no editor");
            }
          } catch (RuntimeException e) {
            ticked.errors.add(name + ": " + e);
          }
          if (table.isEditing()) {
            ticked.leftEditing.add(name);
          }
        }
        ticked.field = residues;
        try {
          TabGlyco.stopJTableEditing(table);
          ticked.field = model.getMBGresidues();
        } catch (RuntimeException e) {
          ticked.errors.add("OK: " + e);
        }
      } catch (Exception e) {
        failure[0] = e;
      } finally {
        if (dialog != null) {
          dialog.dispose();
        }
      }
    });
    if (failure[0] != null) {
      throw failure[0];
    }
    return ticked;
  }

  private static Set<String> names(String... names) {
    return new TreeSet<>(Arrays.asList(names));
  }

  /** The comma-separated entries of a field. */
  private static Set<String> entries(String field) {
    return Arrays.stream(field.split(",")).map(String::trim).filter(s -> !s.isEmpty())
        .collect(Collectors.toCollection(TreeSet::new));
  }

  @Test
  public void builtInWorkflowResiduesArePreChecked() throws Exception {
    final Path dir = Paths.get("..", "workflows");
    Assume.assumeTrue("no built-in workflows next to the GUI project", Files.isDirectory(dir));
    final List<Path> workflows;
    try (Stream<Path> s = Files.list(dir)) {
      workflows = s.filter(p -> p.toString().endsWith(".workflow")).sorted().collect(Collectors.toList());
    }
    // the workflows that set the field, by its value: most share one
    final Map<String, List<String>> byValue = new TreeMap<>();
    for (Path wf : workflows) {
      final Properties props = new Properties();
      try (InputStream in = Files.newInputStream(wf)) {
        props.load(in);
      }
      final String value = props.getProperty(KEY, "").trim();
      if (!value.isEmpty()) {
        byValue.computeIfAbsent(value, v -> new ArrayList<>()).add(wf.getFileName().toString());
      }
    }
    assertFalse("a built-in workflow sets " + KEY, byValue.isEmpty());

    for (Map.Entry<String, List<String>> e : byValue.entrySet()) {
      final String value = e.getKey();
      final String which = e.getValue().get(0) + " and " + (e.getValue().size() - 1) + " more: " + value;
      final Set<String> expected = entries(value).stream()
          .map(r -> r.endsWith("(1)") ? r.substring(0, r.length() - 3) : r)
          .collect(Collectors.toCollection(TreeSet::new));
      final Opened opened = open(value);
      assertEquals(which, expected, opened.checked);
      assertEquals("OK without changes keeps the field, " + which, entries(value), entries(opened.output));
    }
  }

  @Test
  public void ownOutputRoundTrips() throws Exception {
    assertEquals(names("HexNAc", "Fuc", "Na"), open("HexNAc(1),Fuc(1),Na(1)").checked);
    final Opened defaults = open("");
    final Opened reopened = open(defaults.output);
    assertEquals("reopened on what OK wrote, " + defaults.output, defaults.checked, reopened.checked);
    assertEquals(entries(defaults.output), entries(reopened.output));
  }

  @Test
  public void emptyFieldChecksDefaults() throws Exception {
    assertEquals(names("HexNAc", "Hex", "Fuc"), open("").checked);
  }

  @Test
  public void bareNamesStillMatch() throws Exception {
    assertEquals(names("HexNAc", "Hex", "Fuc"), open("HexNAc Hex;Fuc").checked);
  }

  @Test
  public void tickedRowsGoIntoTheField() throws Exception {
    // a click on every unchecked box, residues and mods, then OK; HexNAc, Hex and Fuc are already checked
    final Ticked ticked = tickUncheckedRows("");
    assertFalse("rows besides the defaults", ticked.clicked.isEmpty());
    final Set<String> all = names("HexNAc", "Hex", "Fuc");
    all.addAll(ticked.clicked);
    assertEquals("Residues to add after OK",
        all.stream().map(n -> n + "(1)").collect(Collectors.toCollection(TreeSet::new)), entries(ticked.field));
    assertEquals("error windows", Collections.emptyList(), ticked.errors);
    assertEquals("rows whose click left the table editing", names(), ticked.leftEditing);
    assertEquals("Pick residues reopened on the field", all, open(ticked.field).checked);
  }

  @Test
  public void multiResidueDifferencesMatchNoRow() throws Exception {
    // no row stands for several residues, or for a count other than 1
    assertEquals(names(), open("HexNAc(1)Hex(1)NeuAc(1),Fuc(2)").checked);
  }
}
