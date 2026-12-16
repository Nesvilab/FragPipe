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

import java.awt.Component;
import java.awt.GraphicsEnvironment;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import javax.swing.AbstractButton;
import javax.swing.JComponent;
import javax.swing.JLabel;
import javax.swing.SwingUtilities;
import org.jsoup.Jsoup;
import org.junit.Assert;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.messages.NoteConfigPredictionBackend;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Note;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * The Config tab's prediction server panel: a checkbox, with the server's settings indented under it.
 * The checkbox is the whole of the backend decision. Unchecked, as the panel is built, FragCast runs on
 * this computer and the settings are hidden, so the panel is only the checkbox; they keep their values
 * and no run reads them. Checked, the settings show and runs go to the server their
 * credential file names. Instrument and NCE are never greyed out: they show only with the settings,
 * which says the server is in use.
 *
 * <p>In an edition without remote services the backend is FragCast whatever the checkbox says, and
 * only a checked box with a credential file is a request for the server, which a run refuses. Each
 * test checks both editions, whichever one {@link Edition#CURRENT} selects.
 */
public class PredictionServerPanelTest {

  private static final String KEY_USE_SERVER = PredictionServerPanel.PREFIX + PredictionServerPanel.KEY_USE_SERVER;
  private static final String KEY_CREDENTIAL = PredictionServerPanel.PREFIX + PredictionServerPanel.KEY_CREDENTIAL;
  private static final String KEY_INSTRUMENT = PredictionServerPanel.PREFIX + PredictionServerPanel.KEY_INSTRUMENT;
  private static final String KEY_NCE = PredictionServerPanel.PREFIX + PredictionServerPanel.KEY_NCE;

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  @Test
  public void theCheckboxStartsUncheckedWithTheSettingsHiddenUnderIt() throws Exception {
    for (Edition edition : Edition.values()) {
      final PredictionServerPanel panel = PanelTestSupport.build(() -> new PredictionServerPanel(edition));
      final AbstractButton checkbox = checkbox(panel);
      Assert.assertEquals("Use an AlphaPeptDeep prediction server", checkbox.getText());
      Assert.assertEquals("Unchecked, Transfer Learning and Predicted Library in the Library Builder tab run FragCast "
              + "on this computer. Checked, they run on an AlphaPeptDeep prediction server, which needs a credential file.",
          Jsoup.parse(checkbox.getToolTipText()).text());
      Assert.assertFalse(edition.toString(), checkbox.isSelected());
      Assert.assertSame("the panel holds the checkbox", panel, checkbox.getParent());
      Assert.assertNull("the panel is no box of its own", panel.getBorder());

      final JComponent box = box(panel);
      Assert.assertFalse("the settings do not hold the checkbox", SwingUtilities.isDescendingFrom(checkbox, box));
      PanelTestSupport.settle(() -> {
        checkbox.setSelected(true);
        panel.setSize(panel.getPreferredSize());
        panel.doLayout();
      });
      Assert.assertTrue("the settings are indented under the checkbox",
          box.getX() > checkbox.getX() && box.getY() >= checkbox.getY() + checkbox.getHeight());
      PanelTestSupport.settle(() -> checkbox.setSelected(false));
      Assert.assertFalse(edition.toString(), box.isVisible());
      Assert.assertTrue(edition.toString(), panel.isLocalBackend());
      Assert.assertEquals(edition.toString(), "", panel.getCredentialPath());
      Assert.assertEquals(edition.toString(), Collections.emptyList(), panel.remoteRequests());
    }
  }

  /**
   * What the settings say, top to bottom, and no more: a note on what the server does, and no "(optional)" and no
   * note on who may use the server.
   */
  @Test
  public void theSettingsHoldTheDescriptionTheCredentialFileInstrumentAndNce() throws Exception {
    final PredictionServerPanel panel = PanelTestSupport.build(() -> new PredictionServerPanel(Edition.FRAGPIPE));
    final List<String> notes = Arrays.stream(box(panel).getComponents())
        .filter(c -> c instanceof Note)
        .map(c -> ((Note) c).fullText())
        .collect(Collectors.toList());
    Assert.assertEquals(List.of(
        "Transfer Learning and Predicted Library in the Library Builder tab run on the AlphaPeptDeep prediction "
            + "server that the credential file names, instead of FragCast on this computer."), notes);
    final List<String> labels = Arrays.stream(box(panel).getComponents())
        .filter(c -> c instanceof JLabel)
        .map(c -> Jsoup.parse(((JLabel) c).getText()).text())
        .collect(Collectors.toList());
    Assert.assertEquals(List.of("Credential file", "Instrument", "NCE"), labels);
    Assert.assertEquals("The AlphaPeptDeep prediction server's credential file: the server URL on the first line and "
            + "the API key on the second.",
        tooltip(panel, PredictionServerPanel.KEY_CREDENTIAL));
    Assert.assertEquals("Instrument type when predicting a spectral library on the prediction server.",
        tooltip(panel, PredictionServerPanel.KEY_INSTRUMENT));
    Assert.assertEquals("NCE when predicting a spectral library on the prediction server.",
        tooltip(panel, PredictionServerPanel.KEY_NCE));
  }

  @Test
  public void checkingTheBoxShowsItAndSelectsTheServer() throws Exception {
    for (Edition edition : Edition.values()) {
      final boolean server = edition.allowsRemoteServices();
      final PredictionServerPanel panel = PanelTestSupport.build(() -> new PredictionServerPanel(edition));

      PanelTestSupport.settle(() -> checkbox(panel).setSelected(true));
      Assert.assertTrue(edition.toString(), box(panel).isVisible());
      Assert.assertEquals(edition.toString(), !server, panel.isLocalBackend());

      PanelTestSupport.settle(() -> checkbox(panel).setSelected(false));
      Assert.assertFalse(edition.toString(), box(panel).isVisible());
      Assert.assertTrue(edition.toString(), panel.isLocalBackend());
    }
  }

  /**
   * A credential file left in the hidden settings sends no run to the server, and a checked box without
   * one still selects the server: a run is then refused rather than sent to FragCast
   * (CmdTransferLearningTest).
   */
  @Test
  public void theCheckboxDecidesTheBackendWhateverTheCredentialFile() throws Exception {
    for (Edition edition : Edition.values()) {
      final boolean server = edition.allowsRemoteServices();
      final PredictionServerPanel panel = PanelTestSupport.build(() -> new PredictionServerPanel(edition));

      PanelTestSupport.settle(() -> PanelTestSupport.text(panel, PredictionServerPanel.KEY_CREDENTIAL).setText("server.key"));
      Assert.assertTrue(edition.toString(), panel.isLocalBackend());
      Assert.assertEquals(edition.toString(), "", panel.getCredentialPath());
      Assert.assertFalse(edition.toString(), box(panel).isVisible());

      PanelTestSupport.settle(() -> checkbox(panel).setSelected(true));
      Assert.assertEquals(edition.toString(), !server, panel.isLocalBackend());
      Assert.assertEquals(edition.toString(), server ? "server.key" : "", panel.getCredentialPath());

      PanelTestSupport.settle(() -> PanelTestSupport.text(panel, PredictionServerPanel.KEY_CREDENTIAL).setText(""));
      Assert.assertEquals(edition.toString(), !server, panel.isLocalBackend());
      Assert.assertEquals(edition.toString(), "", panel.getCredentialPath());
      Assert.assertTrue(edition.toString(), box(panel).isVisible());
    }
  }

  @Test
  public void instrumentAndNceAreNeverGreyedOut() throws Exception {
    for (Edition edition : Edition.values()) {
      final PredictionServerPanel panel = PanelTestSupport.build(() -> new PredictionServerPanel(edition));
      for (boolean checked : new boolean[]{false, true}) {
        for (String credential : new String[]{"", "server.key"}) {
          PanelTestSupport.settle(() -> {
            checkbox(panel).setSelected(checked);
            PanelTestSupport.text(panel, PredictionServerPanel.KEY_CREDENTIAL).setText(credential);
          });
          final String state = edition + (checked ? ", checked" : ", unchecked") + ", credential \"" + credential + "\"";
          Assert.assertTrue(state, PanelTestSupport.isEnabled(panel, PredictionServerPanel.KEY_INSTRUMENT));
          Assert.assertTrue(state, PanelTestSupport.isEnabled(panel, PredictionServerPanel.KEY_NCE));
          Assert.assertTrue(state, PanelTestSupport.isEnabled(panel, PredictionServerPanel.KEY_CREDENTIAL));
        }
      }
    }
  }

  /**
   * The settings, driven the way the UI cache (or a hand-edited headless workflow file) drives them:
   * by their Config-tab names, through valuesSet. Unchecking hides them without clearing them, and a
   * save carries them out again, so checking the box brings the credential file back.
   */
  @Test
  public void uncheckingKeepsTheHiddenSettingsAndASaveCarriesThemOut() throws Exception {
    for (Edition edition : Edition.values()) {
      final boolean server = edition.allowsRemoteServices();
      final PredictionServerPanel panel = PanelTestSupport.build(() -> new PredictionServerPanel(edition));
      PanelTestSupport.settle(() -> SwingUtils.valuesSet(panel, Map.of(
          KEY_USE_SERVER, "true",
          KEY_CREDENTIAL, "server.key",
          KEY_INSTRUMENT, "Lumos",
          KEY_NCE, "28")));
      Assert.assertTrue(edition.toString(), checkbox(panel).isSelected());
      Assert.assertTrue(edition.toString(), box(panel).isVisible());
      Assert.assertEquals(edition.toString(), server ? "server.key" : "", panel.getCredentialPath());
      Assert.assertEquals("LUMOS", panel.getInstrument());
      Assert.assertEquals(28, panel.getNce());
      Assert.assertEquals("true", SwingUtils.valuesGet(panel, null).get(KEY_USE_SERVER));

      PanelTestSupport.settle(() -> checkbox(panel).setSelected(false));
      Assert.assertEquals(edition.toString(), "", panel.getCredentialPath());
      final Map<String, String> saved = SwingUtils.valuesGet(panel, null);
      Assert.assertEquals("false", saved.get(KEY_USE_SERVER));
      Assert.assertEquals("server.key", saved.get(KEY_CREDENTIAL));
      Assert.assertEquals("LUMOS", panel.getInstrument());
      Assert.assertEquals(28, panel.getNce());

      PanelTestSupport.settle(() -> checkbox(panel).setSelected(true));
      Assert.assertEquals(edition.toString(), server ? "server.key" : "", panel.getCredentialPath());
    }
  }

  /**
   * Only an edition without remote services has a request to refuse, and there only a checked box
   * with a credential file is one, named by the credential file's key. A checked box without one
   * must not stop a run: the edition shows no checkbox to uncheck.
   */
  @Test
  public void onlyACheckedBoxWithACredentialFileAsksForAServer() throws Exception {
    for (Edition edition : Edition.values()) {
      final boolean server = edition.allowsRemoteServices();
      final PredictionServerPanel panel = PanelTestSupport.build(() -> new PredictionServerPanel(edition));

      PanelTestSupport.settle(() -> PanelTestSupport.text(panel, PredictionServerPanel.KEY_CREDENTIAL).setText("server.key"));
      Assert.assertEquals(edition + ", unchecked", Collections.emptyList(), panel.remoteRequests());

      PanelTestSupport.settle(() -> checkbox(panel).setSelected(true));
      final List<String> requests = panel.remoteRequests();
      Assert.assertEquals(edition + " " + requests, server ? 0 : 1, requests.size());
      if (!server) {
        Assert.assertTrue(requests.get(0), requests.get(0).contains(KEY_CREDENTIAL));
      }

      PanelTestSupport.settle(() -> PanelTestSupport.text(panel, PredictionServerPanel.KEY_CREDENTIAL).setText(""));
      Assert.assertEquals(edition + ", no credential file", Collections.emptyList(), panel.remoteRequests());
    }
  }

  /** The Transfer Learning and Predicted Library panels follow the note: they grey out when FragCast would run and cannot. */
  @Test
  public void thePanelPostsTheBackendItsCheckboxSelects() throws Exception {
    for (Edition edition : Edition.values()) {
      final boolean server = edition.allowsRemoteServices();
      final PredictionServerPanel panel = PanelTestSupport.build(() -> new PredictionServerPanel(edition));
      Assert.assertTrue(edition.toString(), Bus.getStickyEvent(NoteConfigPredictionBackend.class).isLocal);

      PanelTestSupport.settle(() -> checkbox(panel).setSelected(true));
      Assert.assertEquals(edition.toString(), !server, Bus.getStickyEvent(NoteConfigPredictionBackend.class).isLocal);

      PanelTestSupport.settle(() -> checkbox(panel).setSelected(false));
      Assert.assertTrue(edition.toString(), Bus.getStickyEvent(NoteConfigPredictionBackend.class).isLocal);
    }
  }

  /** A workflow load can set the checkbox off the event thread; the box is then shown on it. */
  @Test
  public void aCheckboxSetOffTheEventThreadStillShowsTheBox() throws Exception {
    final PredictionServerPanel panel = PanelTestSupport.build(() -> new PredictionServerPanel(Edition.FRAGPIPE));
    checkbox(panel).setSelected(true);
    Assert.assertFalse(panel.isLocalBackend());
    PanelTestSupport.settle(() -> {});
    Assert.assertTrue(box(panel).isVisible());
  }

  /** A panel built without naming an edition is the one {@link Edition#CURRENT} selects. */
  @Test
  public void thePanelFollowsTheCurrentEditionWhenNoneIsNamed() throws Exception {
    final boolean server = Edition.CURRENT.allowsRemoteServices();
    final PredictionServerPanel panel = PanelTestSupport.build(PredictionServerPanel::new);
    PanelTestSupport.settle(() -> {
      checkbox(panel).setSelected(true);
      PanelTestSupport.text(panel, PredictionServerPanel.KEY_CREDENTIAL).setText("server.key");
    });
    Assert.assertEquals(!server, panel.isLocalBackend());
    Assert.assertEquals(server ? "server.key" : "", panel.getCredentialPath());
    Assert.assertEquals(server ? 0 : 1, panel.remoteRequests().size());
  }

  /**
   * Runs find the panel on the bus, so a panel for no edition is refused before it gets there: posted
   * first, it would stand in for the Config tab's panel until something read its missing edition.
   */
  @Test
  public void aPanelForNoEditionIsRefusedBeforeItReachesTheBus() {
    final PredictionServerPanel onTheBus = Bus.getStickyEvent(PredictionServerPanel.class);
    final NullPointerException e = Assert.assertThrows(NullPointerException.class, () -> new PredictionServerPanel(null));
    Assert.assertEquals("edition must not be null", e.getMessage());
    Assert.assertSame(onTheBus, Bus.getStickyEvent(PredictionServerPanel.class));
  }

  private static AbstractButton checkbox(PredictionServerPanel panel) {
    return (AbstractButton) PanelTestSupport.find(panel, PredictionServerPanel.KEY_USE_SERVER);
  }

  /** The settings the checkbox shows and hides: the panel's block that holds the credential file. */
  private static JComponent box(PredictionServerPanel panel) {
    for (Component c = PanelTestSupport.find(panel, PredictionServerPanel.KEY_CREDENTIAL); c != null; c = c.getParent()) {
      if (c.getParent() == panel) {
        return (JComponent) c;
      }
    }
    throw new AssertionError("the credential file is not inside the panel");
  }

  /** The tooltip of the setting {@code name}, as text. */
  private static String tooltip(PredictionServerPanel panel, String name) {
    return Jsoup.parse(((JComponent) PanelTestSupport.find(panel, name)).getToolTipText()).text();
  }
}
