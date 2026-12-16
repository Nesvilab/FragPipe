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

import java.awt.GraphicsEnvironment;
import java.util.Map;
import javax.swing.AbstractButton;
import javax.swing.JTabbedPane;
import org.junit.Assert;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.FragpipeCacheUtils;
import org.nesvilab.fragpipe.messages.NoteConfigPredictedLibraryDecoys;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * Picking the Screened PredLib checks "Keep decoys", and going back to the PredLib puts it back,
 * unless it was changed in between; the box stays editable throughout. A workflow load moves the
 * radios without any of this, leaving "Keep decoys" as the file has it.
 */
public class PredSpecLibPanelKeepDecoysTest {

  private static final String FROM_SEARCH = "peptides-from-search.do-not-cache";
  private static final String FROM_FASTA = "peptides-from-fasta.do-not-cache";
  private static final String PEPTIDES_TO_PREDICT = "pred-spec-lib.peptides-to-predict";
  private static final String KEEP_DECOYS = "pred-spec-lib.keep-decoys";

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  /** A panel with its run checkbox on, so its radios can be clicked. */
  private static PredSpecLibPanel running() throws Exception {
    final PredSpecLibPanel panel = PanelTestSupport.build(PredSpecLibPanel::new);
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "run-pred-spec-lib", true));
    return panel;
  }

  private static void click(PredSpecLibPanel panel, String radio) throws Exception {
    PanelTestSupport.settle(() -> ((AbstractButton) PanelTestSupport.find(panel, radio)).doClick());
  }

  private static void setKeepDecoys(PredSpecLibPanel panel, boolean keep) throws Exception {
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "keep-decoys", keep));
  }

  private static NoteConfigPredictedLibraryDecoys decoysNote() {
    return Bus.getStickyEvent(NoteConfigPredictedLibraryDecoys.class);
  }

  @Test
  public void pickingTheScreenedPredLibChecksKeepDecoys() throws Exception {
    final PredSpecLibPanel panel = running();
    Assert.assertFalse(panel.isKeepDecoys());

    click(panel, FROM_SEARCH);
    Assert.assertEquals(PredSpecLibPanel.PEPTIDES_FROM_SEARCH, panel.getPeptidesToPredict());
    Assert.assertTrue(panel.isKeepDecoys());
    Assert.assertTrue("FragDIA's box follows this note", decoysNote().hasDecoys);
    Assert.assertTrue("the box stays editable", PanelTestSupport.isEnabled(panel, "keep-decoys"));
  }

  /** With "Keep decoys" already on there is no change to post it, so the pick posts it itself. */
  @Test
  public void pickingTheScreenedPredLibPostsTheDecoysAgainWhenAlreadyKept() throws Exception {
    final PredSpecLibPanel panel = running();
    setKeepDecoys(panel, true);
    final NoteConfigPredictedLibraryDecoys before = decoysNote();

    click(panel, FROM_SEARCH);
    Assert.assertNotSame(before, decoysNote());
    Assert.assertTrue(decoysNote().hasDecoys);
  }

  @Test
  public void goingBackToThePredLibRestoresKeepDecoys() throws Exception {
    final PredSpecLibPanel panel = running();
    click(panel, FROM_SEARCH);
    Assert.assertTrue(panel.isKeepDecoys());
    click(panel, FROM_FASTA);
    Assert.assertFalse("unchecked before the Screened PredLib checked it", panel.isKeepDecoys());
    Assert.assertFalse(decoysNote().hasDecoys);

    setKeepDecoys(panel, true);
    click(panel, FROM_SEARCH);
    click(panel, FROM_FASTA);
    Assert.assertTrue("checked by hand before, so checked again", panel.isKeepDecoys());
  }

  @Test
  public void aChangeMadeWhileScreenedStands() throws Exception {
    final PredSpecLibPanel panel = running();
    click(panel, FROM_SEARCH);
    setKeepDecoys(panel, false);
    click(panel, FROM_FASTA);
    Assert.assertFalse(panel.isKeepDecoys());

    click(panel, FROM_SEARCH);
    setKeepDecoys(panel, false);
    setKeepDecoys(panel, true);
    click(panel, FROM_FASTA);
    Assert.assertTrue("the latest hand-set value stands, not the one from before the pick",
        panel.isKeepDecoys());
  }

  @Test
  public void aWorkflowLoadLeavesKeepDecoysAsTheFileHasIt() throws Exception {
    final PredSpecLibPanel panel = running();
    final JTabbedPane pane = PanelTestSupport.build(() -> paneWith(panel));

    PanelTestSupport.settle(() -> FragpipeCacheUtils.tabsLoad(
        Map.of(PEPTIDES_TO_PREDICT, "MSFragger search results", KEEP_DECOYS, "false"), pane));
    Assert.assertEquals(PredSpecLibPanel.PEPTIDES_FROM_SEARCH, panel.getPeptidesToPredict());
    Assert.assertFalse(panel.isKeepDecoys());

    PanelTestSupport.settle(() -> FragpipeCacheUtils.tabsLoad(Map.of(PEPTIDES_TO_PREDICT, "Whole FASTA file"), pane));
    PanelTestSupport.settle(() -> FragpipeCacheUtils.tabsLoad(Map.of(PEPTIDES_TO_PREDICT, "MSFragger search results"), pane));
    Assert.assertFalse("a load is not a pick", panel.isKeepDecoys());
  }

  /** Once a load has moved the radios, going back to the PredLib has nothing to restore. */
  @Test
  public void aWorkflowLoadForgetsWhatToRestore() throws Exception {
    final PredSpecLibPanel panel = running();
    final JTabbedPane pane = PanelTestSupport.build(() -> paneWith(panel));
    click(panel, FROM_SEARCH);
    Assert.assertTrue(panel.isKeepDecoys());

    PanelTestSupport.settle(() -> FragpipeCacheUtils.tabsLoad(Map.of(PEPTIDES_TO_PREDICT, "Whole FASTA file"), pane));
    Assert.assertEquals(PredSpecLibPanel.PEPTIDES_FROM_FASTA, panel.getPeptidesToPredict());
    Assert.assertTrue(panel.isKeepDecoys());

    PanelTestSupport.settle(() -> FragpipeCacheUtils.tabsLoad(Map.of(PEPTIDES_TO_PREDICT, "MSFragger search results"), pane));
    click(panel, FROM_FASTA);
    Assert.assertTrue(panel.isKeepDecoys());
  }

  /**
   * A load that changes nothing fires no item event, yet the file still decides from then on:
   * reloading the Screened PredLib with "Keep decoys" on, then going back to the PredLib, keeps it.
   */
  @Test
  public void aLoadThatChangesNothingStillForgetsWhatToRestore() throws Exception {
    final PredSpecLibPanel panel = running();
    final JTabbedPane pane = PanelTestSupport.build(() -> paneWith(panel));
    click(panel, FROM_SEARCH);

    PanelTestSupport.settle(() -> FragpipeCacheUtils.tabsLoad(
        Map.of(PEPTIDES_TO_PREDICT, "MSFragger search results", KEEP_DECOYS, "true"), pane));
    click(panel, FROM_FASTA);
    Assert.assertTrue(panel.isKeepDecoys());
    Assert.assertTrue(decoysNote().hasDecoys);
  }

  /** The same for a file that names "Keep decoys" but not the peptide source. */
  @Test
  public void aLoadOfKeepDecoysAloneForgetsWhatToRestore() throws Exception {
    final PredSpecLibPanel panel = running();
    final JTabbedPane pane = PanelTestSupport.build(() -> paneWith(panel));
    click(panel, FROM_SEARCH);

    PanelTestSupport.settle(() -> FragpipeCacheUtils.tabsLoad(Map.of(KEEP_DECOYS, "true"), pane));
    click(panel, FROM_FASTA);
    Assert.assertTrue(panel.isKeepDecoys());
  }

  /** A load moving the radios to the Screened PredLib must not post the note FragDIA's box follows. */
  @Test
  public void aWorkflowLoadDoesNotPostTheDecoysNote() throws Exception {
    final PredSpecLibPanel panel = running();
    final JTabbedPane pane = PanelTestSupport.build(() -> paneWith(panel));
    setKeepDecoys(panel, true);
    final NoteConfigPredictedLibraryDecoys before = decoysNote();

    PanelTestSupport.settle(() -> FragpipeCacheUtils.tabsLoad(Map.of(PEPTIDES_TO_PREDICT, "MSFragger search results"), pane));
    Assert.assertEquals(PredSpecLibPanel.PEPTIDES_FROM_SEARCH, panel.getPeptidesToPredict());
    Assert.assertSame(before, decoysNote());
  }

  private static JTabbedPane paneWith(PredSpecLibPanel panel) {
    final JTabbedPane pane = new JTabbedPane();
    pane.addTab("Predicted Library", panel);
    return pane;
  }
}
