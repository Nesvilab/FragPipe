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

package org.nesvilab.fragpipe.tools.fragdia;

import java.awt.GraphicsEnvironment;
import java.awt.event.FocusEvent;
import java.awt.event.FocusListener;
import java.util.Map;
import javax.swing.AbstractButton;
import javax.swing.ButtonGroup;
import javax.swing.text.JTextComponent;
import org.junit.Assert;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.messages.NoteConfigPredictedLibraryDecoys;
import org.nesvilab.fragpipe.tools.transferlearning.PredSpecLibPanel;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.ContentChangedFocusAdapter;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * "Use library decoys" follows whether the Predicted Library step writes a library with
 * decoys, unless "Spectral library (optional)" names a library; the value a workflow file gives it
 * wins over that, and it reaches the command line's settings.
 */
public class FragDiaPanelLibDecoysTest {

  private static final String LIBRARY = "C:\\libs\\lib.parquet";

  private static JTextComponent libraryField(FragDiaPanel panel) {
    return (JTextComponent) PanelTestSupport.find(panel, "library");
  }

  /**
   * Edits "Spectral library (optional)" by hand: the field gains the focus, its text is set, and it
   * loses the focus, as the field's focus-lost listener sees it.
   */
  private static void editLibraryByHand(FragDiaPanel panel, String path) throws Exception {
    PanelTestSupport.settle(() -> {
      final JTextComponent field = libraryField(panel);
      for (FocusListener l : field.getFocusListeners()) {
        if (l instanceof ContentChangedFocusAdapter) {
          l.focusGained(new FocusEvent(field, FocusEvent.FOCUS_GAINED));
        }
      }
      field.setText(path);
      for (FocusListener l : field.getFocusListeners()) {
        if (l instanceof ContentChangedFocusAdapter) {
          l.focusLost(new FocusEvent(field, FocusEvent.FOCUS_LOST));
        }
      }
    });
  }

  /**
   * While a library is named, FragDIA searches it and not the predicted one, so the Predicted Library
   * step leaves the box as it is: turning the step off, as a run naming a library must, does not clear
   * the box for a library with decoys of its own.
   */
  @Test
  public void aNamedLibraryKeepsTheBoxAsItIs() throws Exception {
    final FragDiaPanel panel = PanelTestSupport.build(() -> new FragDiaPanel(new ButtonGroup()));
    PanelTestSupport.settle(() -> Bus.postSticky(new NoteConfigPredictedLibraryDecoys(true)));
    Assert.assertTrue(isChecked(panel));

    PanelTestSupport.settle(() -> libraryField(panel).setText(LIBRARY));
    PanelTestSupport.settle(() -> Bus.postSticky(new NoteConfigPredictedLibraryDecoys(false)));
    Assert.assertTrue(isChecked(panel));
    Assert.assertTrue(panel.getSettings().libDecoys());

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "lib-decoys", false));
    PanelTestSupport.settle(() -> Bus.postSticky(new NoteConfigPredictedLibraryDecoys(true)));
    Assert.assertFalse(isChecked(panel));
  }

  /** Clearing the library by hand sets the box from the Predicted Library step again. */
  @Test
  public void clearingTheLibraryByHandFollowsThePredictedLibraryAgain() throws Exception {
    final FragDiaPanel panel = PanelTestSupport.build(() -> new FragDiaPanel(new ButtonGroup()));
    PanelTestSupport.settle(() -> Bus.postSticky(new NoteConfigPredictedLibraryDecoys(false)));
    editLibraryByHand(panel, LIBRARY);
    PanelTestSupport.settle(() -> Bus.postSticky(new NoteConfigPredictedLibraryDecoys(true)));
    Assert.assertFalse(isChecked(panel));

    editLibraryByHand(panel, "");
    Assert.assertTrue(isChecked(panel));
    Assert.assertTrue(panel.getSettings().libDecoys());
  }

  /**
   * A workflow load that clears the library leaves the box at the file's value, whichever of the two
   * it sets first.
   */
  @Test
  public void aWorkflowLoadClearingTheLibraryKeepsTheFilesValue() throws Exception {
    for (boolean libraryFirst : new boolean[] {true, false}) {
      final FragDiaPanel panel = PanelTestSupport.build(() -> new FragDiaPanel(new ButtonGroup()));
      PanelTestSupport.settle(() -> libraryField(panel).setText(LIBRARY));
      PanelTestSupport.settle(() -> Bus.postSticky(new NoteConfigPredictedLibraryDecoys(true)));
      if (libraryFirst) {
        PanelTestSupport.settle(() -> SwingUtils.valuesSet(panel, Map.of("fragdia.library", "")));
        PanelTestSupport.settle(() -> SwingUtils.valuesSet(panel, Map.of("fragdia.lib-decoys", "false")));
      } else {
        PanelTestSupport.settle(() -> SwingUtils.valuesSet(panel, Map.of("fragdia.lib-decoys", "false")));
        PanelTestSupport.settle(() -> SwingUtils.valuesSet(panel, Map.of("fragdia.library", "")));
      }
      Assert.assertEquals("", panel.getLibraryPath());
      Assert.assertFalse("library first: " + libraryFirst, isChecked(panel));
    }
  }

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  private static boolean isChecked(FragDiaPanel panel) {
    return ((AbstractButton) PanelTestSupport.find(panel, "lib-decoys")).isSelected();
  }

  @Test
  public void followsThePredictedLibrarysDecoys() throws Exception {
    final FragDiaPanel panel = PanelTestSupport.build(() -> new FragDiaPanel(new ButtonGroup()));
    PanelTestSupport.settle(() -> Bus.postSticky(new NoteConfigPredictedLibraryDecoys(true)));
    Assert.assertTrue(isChecked(panel));
    Assert.assertTrue(panel.getSettings().libDecoys());

    PanelTestSupport.settle(() -> Bus.postSticky(new NoteConfigPredictedLibraryDecoys(false)));
    Assert.assertFalse(isChecked(panel));
    Assert.assertFalse(panel.getSettings().libDecoys());
  }

  @Test
  public void aWorkflowValueWins() throws Exception {
    final FragDiaPanel panel = PanelTestSupport.build(() -> new FragDiaPanel(new ButtonGroup()));
    PanelTestSupport.settle(() -> Bus.postSticky(new NoteConfigPredictedLibraryDecoys(true)));
    PanelTestSupport.settle(() -> SwingUtils.valuesSet(panel, Map.of("fragdia.lib-decoys", "false")));
    Assert.assertFalse(isChecked(panel));

    PanelTestSupport.settle(() -> SwingUtils.valuesSet(panel, Map.of("fragdia.lib-decoys", "true")));
    Assert.assertTrue(isChecked(panel));
  }

  /** Picking the Screened PredLib checks the box, even one cleared by hand while "Keep decoys" was on. */
  @Test
  public void pickingTheScreenedPredLibChecksIt() throws Exception {
    final FragDiaPanel fragDia = PanelTestSupport.build(() -> new FragDiaPanel(new ButtonGroup()));
    final PredSpecLibPanel predSpecLib = PanelTestSupport.build(PredSpecLibPanel::new);
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(predSpecLib, "run-pred-spec-lib", true));
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(predSpecLib, "keep-decoys", true));
    Assert.assertTrue(isChecked(fragDia));

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(fragDia, "lib-decoys", false));
    PanelTestSupport.settle(() -> ((AbstractButton) PanelTestSupport.find(predSpecLib,
        "peptides-from-search.do-not-cache")).doClick());
    Assert.assertTrue(isChecked(fragDia));
    Assert.assertTrue(fragDia.getSettings().libDecoys());
  }
}
