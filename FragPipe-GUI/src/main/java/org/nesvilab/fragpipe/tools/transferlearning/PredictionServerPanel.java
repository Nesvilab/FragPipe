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
import java.awt.ItemSelectable;
import java.nio.file.Path;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.TreeMap;
import java.util.stream.Stream;
import javax.swing.JButton;
import javax.swing.JFileChooser;
import javax.swing.JPanel;
import javax.swing.SwingUtilities;
import javax.swing.filechooser.FileNameExtensionFilter;
import net.miginfocom.layout.AC;
import net.miginfocom.layout.CC;
import net.miginfocom.layout.LC;
import net.miginfocom.swing.MigLayout;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.cmd.CmdBase;
import org.nesvilab.fragpipe.messages.NoteConfigPredictionBackend;
import org.nesvilab.fragpipe.tabs.TabConfig;
import org.nesvilab.utils.swing.FieldWidth;
import org.nesvilab.utils.swing.FileChooserUtils;
import org.nesvilab.utils.swing.FileChooserUtils.FcMode;
import org.nesvilab.utils.swing.FormEntry;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.JPanelBase;
import org.nesvilab.utils.swing.Note;
import org.nesvilab.utils.swing.UiCheck;
import org.nesvilab.utils.swing.UiCombo;
import org.nesvilab.utils.swing.UiSpinnerInt;
import org.nesvilab.utils.swing.UiText;
import org.nesvilab.utils.swing.UiUtils;

/**
 * The AlphaPeptDeep prediction server on the <b>Config</b> tab: the checkbox
 * "{@value #NAME_USE_SERVER}", and indented under it, in line with its text, everything a
 * transfer-learning or prediction run needs only when it goes to the server. The default backend is
 * FragCast on this machine, which needs none of it, so the checkbox starts unchecked, and the
 * settings are hidden until it is checked: the panel is then only the checkbox. It lives with the
 * other tool configuration rather than in the Library Builder tab, which runs the steps.
 *
 * <p>The checkbox is the whole of the backend decision ({@link #isLocalBackend()}). While it is
 * unchecked the hidden settings keep their values and are saved with them, but no run reads them, so
 * checking it again brings the credential file back.
 *
 * <p>Instrument and NCE belong here too: FragCast's MS2 model reads only the precursor charge, so
 * collision energy selects nothing locally and neither value is passed on.
 *
 * <p>Its keys carry the Config tab's {@code fragpipe-config.} prefix, so like the tool paths they
 * live in this machine's UI cache and are left out of saved workflow files
 * ({@code TabWorkflow.filterPropsForWorkflow}). Loading does not filter them, so a headless run can
 * still name a server by putting the keys in its workflow file. Settings saved before there was a
 * checkbox name only the credential file, and load with the checkbox as that file says
 * ({@link #migrateWorkflow}).
 *
 * <p>An edition without remote services (FragPipePlus, {@link Edition#allowsRemoteServices()}) uses
 * no server: the Config tab builds and holds this panel, since runs look it up on the bus and a load
 * reaches only what the tab holds, but does not show it. A checked box with a credential file that
 * reaches it anyway, from a headless workflow file or this computer's UI cache, is an explicit
 * request for the server ({@link #remoteRequests}); the backend there is FragCast whatever the
 * checkbox says, and {@link #getCredentialPath()} names no file.
 */
public class PredictionServerPanel extends JPanelBase {

  public static final String PREFIX = TabConfig.TAB_PREFIX;
  public static final String KEY_USE_SERVER = "use-prediction-server";
  public static final String KEY_CREDENTIAL = "prediction-server-credential";
  public static final String KEY_INSTRUMENT = "prediction-server-instrument";
  public static final String KEY_NCE = "prediction-server-nce";
  /** The checkbox's text, by which the messages that send a user to it name it. */
  public static final String NAME_USE_SERVER = "Use an AlphaPeptDeep prediction server";
  private static final Map<String, String> instrumentMap = new TreeMap<>();

  static {
    instrumentMap.put("QExactive", "QE");
    instrumentMap.put("Lumos", "LUMOS");
    instrumentMap.put("timsTOF", "TIMSTOF");
    instrumentMap.put("SCIEX TOF", "SCIEXTOF");
    instrumentMap.put("Astral", "THERMOTOF");
  }

  private UiCheck checkUseServer;
  private JPanel boxServer;
  private UiText uiTextCredential;
  private UiCombo uiComboInstrument;
  private UiSpinnerInt uiSpinnerNce;
  /** The edition the panel is built for: {@link Edition#CURRENT}, unless the caller names another. */
  private final Edition edition;

  public PredictionServerPanel() {
    this(Edition.CURRENT);
  }

  /**
   * The panel as {@code edition} runs it. JPanelBase's constructor calls {@link #init()} and
   * {@link #initMore()} before this one has set the edition, so both return at once from there and
   * run here instead: a null edition is refused before the panel is built or posted to the bus.
   */
  public PredictionServerPanel(Edition edition) {
    this.edition = Objects.requireNonNull(edition, "edition must not be null");
    init();
    initMore();
  }

  @Override
  protected void initMore() {
    if (edition == null) {
      return; // called by JPanelBase's constructor; see PredictionServerPanel(Edition)
    }
    super.initMore();

    showBoxWithCheckbox();
    postBackend();
    checkUseServer.addItemListener(e -> {
      postBackend();
      if (SwingUtilities.isEventDispatchThread()) {
        showBoxWithCheckbox();
      } else {
        SwingUtilities.invokeLater(this::showBoxWithCheckbox); // a workflow load can set it off the EDT
      }
    });
  }

  /**
   * Shows the server's settings while the checkbox is checked, and only the checkbox otherwise:
   * FragCast is the backend users are pointed to. The hidden settings keep their values, which are
   * saved as before.
   */
  private void showBoxWithCheckbox() {
    FormLayouts.setShown(boxServer, checkUseServer.isSelected());
  }

  /**
   * Tells the Transfer Learning and Predicted Library panels which backend the checkbox selects
   * ({@link NoteConfigPredictionBackend}): they grey out when it is FragCast and FragCast cannot be
   * used, and grey out their Cmd line opts while it is a prediction server, since only FragCast on
   * this computer is handed them; the Predicted Library panel shows its copy of the custom
   * modifications only while it is a prediction server.
   */
  private void postBackend() {
    final boolean isLocal = isLocalBackend();
    final NoteConfigPredictionBackend posted = Bus.getStickyEvent(NoteConfigPredictionBackend.class);
    if (posted == null || posted.isLocal != isLocal) {
      Bus.postSticky(new NoteConfigPredictionBackend(isLocal));
    }
  }

  /**
   * Which backend a run would use. The checkbox is the whole of the decision: checked, the
   * prediction server the credential file names, and a run stops if the file is not given
   * ({@code CmdTransferLearning.configure}); unchecked, FragCast on this computer, whatever the hidden
   * settings hold. An edition without remote services has only FragCast.
   */
  public boolean isLocalBackend() {
    return edition.forcedWithoutRemoteServices(!checkUseServer.isSelected());
  }

  /**
   * No run checkbox: nothing runs from here, the Transfer Learning and Predicted Library
   * checkboxes in the Library Builder tab decide.
   */
  @Override
  protected ItemSelectable getRunCheckbox() {
    return null;
  }

  @Override
  protected Component getEnablementToggleComponent() {
    return null;
  }

  @Override
  protected String getComponentNamePrefix() {
    return PREFIX;
  }

  /** Configuration only; see {@link #isLocalBackend()} for what it decides. */
  @Override
  public boolean isRun() {
    return false;
  }

  @Override
  protected void init() {
    if (edition == null) {
      return; // called by JPanelBase's constructor; see PredictionServerPanel(Edition)
    }
    checkUseServer = new UiCheck(NAME_USE_SERVER, null, false);
    // built for the name and tooltip it sets on the check box, whose text is its label
    mu.feb(KEY_USE_SERVER, checkUseServer)
        .tooltip("Unchecked, Transfer Learning and Predicted Library in the Library Builder tab run FragCast on this computer.\n"
            + "Checked, they run on an AlphaPeptDeep prediction server, which needs a credential file.")
        .create();
    boxServer = createBoxServer();

    // The server's settings under the checkbox, which it shows and hides, do not hold it, and start in line with its
    // text; with them hidden, the panel is only the checkbox.
    setLayout(new MigLayout(new LC().insets("0").fillX().hideMode(3).wrapAfter(1).gridGapY("rel"), new AC().grow()));
    add(checkUseServer, new CC().alignX("left"));
    add(boxServer, new CC().growX().gapLeft("ind"));
  }

  /** The settings the checkbox shows: what a run on the prediction server needs. */
  private JPanel createBoxServer() {
    final Note description = new Note("<b>Transfer Learning</b> and <b>Predicted Library</b> in the "
        + "<b>Library Builder</b> tab run on the AlphaPeptDeep prediction server that the credential file names, "
        + "instead of FragCast on this computer.");

    uiTextCredential = FieldWidth.set(new UiText("", ""), FieldWidth.FILL);
    uiTextCredential.setColumns(20);
    FormEntry feCredential = mu.feb(KEY_CREDENTIAL, uiTextCredential)
        .label("Credential file")
        .tooltip("The AlphaPeptDeep prediction server's credential file:\n"
            + "the server URL on the first line and the API key on the second.")
        .create();

    JButton jButtonCredential = feCredential.browseButton("Browse", "Select credential file", () -> {
      final FileNameExtensionFilter fileNameExtensionFilter = new FileNameExtensionFilter("Key files", "key");
      JFileChooser fc = FileChooserUtils.create("Credential file", "Select", false, FcMode.FILES_ONLY, true, fileNameExtensionFilter);
      fc.setFileFilter(fileNameExtensionFilter);
      FileChooserUtils.setPath(fc, Stream.of(uiTextCredential.getNonGhostText()));
      return fc;
    }, paths -> {
      Path path = paths.get(0);
      uiTextCredential.setText(path.toString());
    });

    uiComboInstrument = UiUtils.createUiCombo(instrumentMap.keySet().toArray(new String[0]));
    FormEntry feInstrument = mu.feb(KEY_INSTRUMENT, uiComboInstrument)
        .label("Instrument")
        .tooltip("Instrument type when predicting a spectral library on the prediction server.")
        .create();

    uiSpinnerNce = new UiSpinnerInt(30, 1, 100, 1);
    FormEntry feNce = mu.feb(KEY_NCE, uiSpinnerNce)
        .label("NCE")
        .tooltip("NCE when predicting a spectral library on the prediction server.")
        .create();

    // the note, then one label column: the credential file (a path: it fills) with Browse, the instrument, the NCE
    final FormGroup g = new FormGroup(1);
    g.span(description);
    g.row(feCredential, jButtonCredential);
    g.row(feInstrument);
    g.row(feNce);
    return g;
  }

  /**
   * Gives settings saved before there was a checkbox the checkbox they ran with. Such settings,
   * this computer's UI cache or a workflow file, have the credential file's key and not the
   * checkbox's, and the credential file was the whole of the backend decision: one that is named
   * checks the box, so that they keep reaching the server, and a blank one unchecks it, so that
   * they keep running FragCast. Settings without the credential file's key say nothing about the
   * backend, and leave the checkbox as it is.
   *
   * @return whether the checkbox's key was added to {@code settings}
   */
  public static boolean migrateWorkflow(Map<String, String> settings) {
    final String keyUseServer = PREFIX + KEY_USE_SERVER;
    final String keyCredential = PREFIX + KEY_CREDENTIAL;
    if (settings.containsKey(keyUseServer) || !settings.containsKey(keyCredential)) {
      return false;
    }
    final String credential = settings.get(keyCredential);
    settings.put(keyUseServer, Boolean.toString(credential != null && !credential.trim().isEmpty()));
    return true;
  }

  /**
   * The setting that explicitly asks for a prediction server, given whether the checkbox is checked
   * ({@code useServer}) and the credential file the box names: one entry, naming the credential file
   * by its workflow key, or none. Only an edition without remote services has anything to report:
   * there a checked box with a credential file, set in a headless workflow file or left in this
   * computer's UI cache, is a request the run cannot honour, so a run that would use the server stops
   * on it ({@code CmdTransferLearning.configure}) rather than quietly running FragCast. A checked box
   * without a credential file is no request: the edition shows no checkbox to uncheck, and the run
   * goes to FragCast without a word.
   */
  public static List<String> remoteRequests(Edition edition, boolean useServer, String credentialPath) {
    if (edition.allowsRemoteServices() || !useServer) {
      return Collections.emptyList();
    }
    return CmdBase.credentialRequest("Prediction server", PREFIX + KEY_CREDENTIAL, credentialPath);
  }

  /** The explicit request for a prediction server this edition refuses, if the panel makes one. */
  public List<String> remoteRequests() {
    return remoteRequests(edition, checkUseServer.isSelected(), uiTextCredential.getNonGhostText());
  }

  /**
   * The credential file a run acts on: the one the box names while the backend is the prediction
   * server, blank if none is given, and none while it is FragCast ({@link #isLocalBackend()}).
   * Everything that reaches a prediction server reads it here: the run, and the job tracking that
   * cancels a server job.
   */
  public String getCredentialPath() {
    return isLocalBackend() ? "" : uiTextCredential.getNonGhostText();
  }

  public String getInstrument() {
    return instrumentMap.get(uiComboInstrument.getSelectedItem().toString());
  }

  public int getNce() {
    return uiSpinnerNce.getActualValue();
  }
}
