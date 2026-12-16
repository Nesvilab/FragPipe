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

package org.nesvilab.fragpipe.tools.ptmprophetrs;

import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.tabs.TabMsfragger;
import org.nesvilab.fragpipe.tools.modtag.ModTagButton;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Card;
import org.nesvilab.utils.swing.FieldWidth;
import org.nesvilab.utils.swing.FormEntry;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.JPanelBase;
import org.nesvilab.utils.swing.MigUtils;
import org.nesvilab.utils.swing.Note;
import org.nesvilab.utils.swing.UiCheck;
import org.nesvilab.utils.swing.UiCombo;
import org.nesvilab.utils.swing.UiText;
import org.nesvilab.utils.swing.UiUtils;
import java.awt.Component;
import java.awt.ItemSelectable;
import java.util.Arrays;
import javax.swing.DefaultComboBoxModel;
import javax.swing.DefaultListCellRenderer;
import javax.swing.JButton;
import javax.swing.JLabel;
import javax.swing.JList;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * "PTM site localization" panel on the Validation tab. PTMProphet-rs is the PTM site
 * localization tool: it localizes the MSFragger variable mods (and mass offsets) in the
 * {@code pep.xml} files after PSM validation. The run checkbox ({@link #KEY_RUN}) enables the
 * options; by default the command line is {@code ptmprophet-rs.cmdline.default} with the MSFragger mods
 * filled in ({@link PtmModsUtils#injectMods(String)}), and "Override defaults" lets the user type it, its
 * {@code --mods} chosen in the mod tag editor ({@link ModTagButton#forPtmProphetRs}) if they like. The
 * {@code --cleavage-block} mode has its own combo ({@link #KEY_CLEAVAGE_BLOCK}), which applies with or without
 * the override ({@link org.nesvilab.fragpipe.cmd.CmdPtmProphetRs#configure}).
 */
public class PtmProphetRsPanel extends JPanelBase {
  private static final Logger log = LoggerFactory.getLogger(PtmProphetRsPanel.class);
  public static final String PREFIX = "ptmprophet-rs.";
  /** The title of the panel. */
  public static final String TITLE = "PTM site localization";
  /** The name of the run checkbox; {@link #PREFIX} makes it the workflow key {@link #KEY_RUN}. */
  private static final String NAME_RUN = "run-ptmprophet-rs";
  /** The workflow key of the run checkbox. */
  public static final String KEY_RUN = PREFIX + NAME_RUN;
  /** The name of the cleavage-block combo; {@link #PREFIX} makes it the workflow key {@link #KEY_CLEAVAGE_BLOCK}. */
  private static final String NAME_CLEAVAGE_BLOCK = "cleavage-block";
  /** The workflow key of the cleavage-block combo, which holds the {@code --cleavage-block} mode. */
  public static final String KEY_CLEAVAGE_BLOCK = PREFIX + NAME_CLEAVAGE_BLOCK;
  /**
   * The {@code --cleavage-block} modes, as the combo holds and the workflow saves them, strictest first: how
   * PTMProphet-rs places a modification that blocks the enzyme on the residue the enzyme cut at.
   */
  public static final String[] CLEAVAGE_BLOCK_MODES = {"hard", "soft", "off"};
  /**
   * The mode the combo starts at, and loads for a value that is none of {@link #CLEAVAGE_BLOCK_MODES}. FragDIA's
   * own default too, while PTMProphet-rs's is {@code off}; FragPipe passes the mode on every run.
   */
  public static final String DEFAULT_CLEAVAGE_BLOCK = "soft";
  /** The label of the cleavage-block combo, here and in the FragDIA panel. */
  public static final String CLEAVAGE_BLOCK_LABEL = "Mods affecting cleavage";
  /** What the combo shows for each of {@link #CLEAVAGE_BLOCK_MODES}. */
  private static final String[] CLEAVAGE_BLOCK_LABELS = {"Block cleavage (hard)", "Block unless confident (soft)",
      "Allow cleavage (off)"};
  /**
   * The defaults note's line on what PTMProphet-rs does at the residue the enzyme cut at. Its line break shows in the
   * icon's tooltip only, where the text would be too wide without it.
   */
  private static final String CLEAVAGE_BLOCK_NOTE = "Unless " + CLEAVAGE_BLOCK_LABEL + " is off, b1/y1 at an enzymatic "
      + "end are left out, and mods are kept off the residue the enzyme cut at (soft: unless confident),\nexcept "
      + "labels such as TMT, iTRAQ, mTRAQ, SILAC and monomethyl-R.";
  private static final MigUtils mu = MigUtils.get();

  /**
   * Default PTMProphet-rs command-line options. The {@code --mods} value is a placeholder that
   * {@link PtmModsUtils#injectMods(String)} replaces with the actual MSFragger variable mods.
   */
  private static final String DEFAULT_CMDLINE =
      "--no-stack --static --frag-ppm-tol 10 --em 1 --n-ions b --mods STY:79.966331,M:15.9949 --min-prob 0.5";
  private FormGroup pContent;
  private UiCheck checkRun;
  private UiText uiTextCmd;
  private JLabel uiJLabelCmd;
  /** Opens the mod tag editor on the command line's {@code --mods}; shown with the command line. */
  private JButton btnChooseMods;
  private UiCheck checkOverrideDefaults;
  /** The {@code --cleavage-block} mode, one of {@link #CLEAVAGE_BLOCK_MODES}; passed whether or not the defaults are overridden. */
  private UiCombo uiComboCleavageBlock;

  @Override
  protected ItemSelectable getRunCheckbox() {
    return checkRun;
  }

  @Override
  protected Component getEnablementToggleComponent() {
    return pContent;
  }

  @Override
  protected String getComponentNamePrefix() {
    return PREFIX;
  }

  /**
   * The card: the run checkbox as its title, shown as {@link #TITLE} with step number 3, then what it enables
   * ({@link #pContent}): a note on the defaults, the cleavage-block mode, Override defaults, and the command line
   * it shows.
   */
  @Override
  protected void init() {
    createRunCheck();
    pContent = createPanelContent();

    final Card card = new Card(checkRun, 3);
    card.add(pContent);
    FormLayouts.fill(this, card);
  }

  private void createRunCheck() {
    checkRun = new UiCheck(TITLE, null, false);
    checkRun.setToolTipText("Run PTM site localization");
    checkRun.setName(NAME_RUN);
    checkRun.addActionListener(e -> {
      if (isRun()) {
        TabMsfragger tabMsfragger = Fragpipe.getStickyStrict(TabMsfragger.class);
        tabMsfragger.setWriteCalMzml(true); // If mass calibration is enabled, let MSFragger write calibrated mzML.
      }
    });
  }

  private FormGroup createPanelContent() {
    final FormGroup p = new FormGroup(1);

    checkOverrideDefaults = new UiCheck("Override defaults", null, false);
    checkOverrideDefaults.setName("override-defaults");
    checkOverrideDefaults.addItemListener(e -> {
      final boolean shown = SwingUtils.isEnabledAndChecked(checkOverrideDefaults);
      FormLayouts.setShown(uiJLabelCmd, shown);
      FormLayouts.setShown(uiTextCmd, shown);
      FormLayouts.setShown(btnChooseMods, shown);
    });

    // Fixed lines, so that a break never splits the default command line, and "Defaults:" (was "Default cmds:");
    // the icon's tooltip holds today's text.
    final Note info = new Note("Defaults: --no-stack --static --frag-ppm-tol 10 --em 1 --n-ions b --mods &lt;mods&gt; "
        + "--min-prob 0.5<br>Not for open searches. Mods format example: STY:79.966331,M:15.9949<br>"
        + CLEAVAGE_BLOCK_NOTE,
        "Not for open searches. Default cmds: --no-stack --static --frag-ppm-tol 10 --em 1 --n-ions b "
            + "--mods &lt;mods&gt; --min-prob 0.5. Mods format example: STY:79.966331,M:15.9949.\n"
            + CLEAVAGE_BLOCK_NOTE);

    uiComboCleavageBlock = createCleavageBlockCombo();
    final FormEntry feCleavageBlock = mu.feb(NAME_CLEAVAGE_BLOCK, uiComboCleavageBlock)
        .label(CLEAVAGE_BLOCK_LABEL)
        .tooltip("Controls how PTMProphet-rs handles modifications that may inhibit enzymatic cleavage, such as\n"
            + "ubiquitination of lysine in tryptic digests. Hard mode keeps such a modification off the residue the\n"
            + "enzyme cut at. Soft mode places it there only on strong evidence. Off mode imposes no such restriction.\n"
            + "The residue the enzyme cut at is the last residue of a peptide the enzyme cut after (K or R under\n"
            + "trypsin), or the first of one it cut before (D under Asp-N). The enzyme is MSFragger's, from each\n"
            + "pepXML; a nonspecific digestion has no such residue.\n"
            + "A modification blocks the enzyme there unless it is a label the enzyme still cuts after: SILAC, mTRAQ,\n"
            + "iTRAQ, TMT and TMTpro on K, and SILAC and monomethylation on R.\n"
            + "Block cleavage (hard): a modification that blocks the enzyme is not placed there; the other sites share\n"
            + "its probability.\n"
            + "Block unless confident (soft): it is placed there only at a probability of 0.9 or more, and never when\n"
            + "the residue next to it can carry it.\n"
            + "Allow cleavage (off): the spectrum alone decides.\n"
            + "Whatever the choice, a modification with no other place stays there.\n"
            + "Both Block choices leave b1/y1 at an enzymatic end out of the matching; Allow cleavage (off) matches\n"
            + "every fragment ion.\n"
            + "Passed to PTMProphet-rs as --cleavage-block, also when Override defaults is checked.")
        .create();

    // fills the card's width, its text scrolling, rather than widening the page to the width of its text
    uiTextCmd = FieldWidth.set(UiUtils.uiTextBuilder().text(getDefaults()).create(), FieldWidth.FILL);
    uiJLabelCmd = new JLabel("Cmd line opts");
    FormEntry feCmdLineOpts = mu.feb("cmdline", uiTextCmd)
        .tooltip("Command line options for PTMProphet-rs (its own Unix-style flags).").create();

    // opens the mod tag editor on the command line's --mods, which it rewrites, leaving the other options as they are
    btnChooseMods = ModTagButton.forPtmProphetRs(uiTextCmd);

    uiTextCmd.setVisible(false);
    uiJLabelCmd.setVisible(false);
    btnChooseMods.setVisible(false);

    p.span(info);
    p.row(feCleavageBlock.label(), feCleavageBlock.comp);
    p.row(checkOverrideDefaults);
    // shown while Override defaults is on; its label lines up with the labels of the cards under this one
    p.row(FormGroup.label(uiJLabelCmd), feCmdLineOpts.comp, btnChooseMods);
    return p;
  }

  /** What the run checkbox enables: a note, the cleavage-block mode, Override defaults and the command line. */
  public FormGroup form() {
    return pContent;
  }

  /**
   * The cleavage-block combo, this panel's and the FragDIA panel's: {@link #CLEAVAGE_BLOCK_MODES}, each shown as its
   * {@link #CLEAVAGE_BLOCK_LABELS} entry, at {@link #DEFAULT_CLEAVAGE_BLOCK}. A workflow value that is no mode, as a
   * hand-edited one can be, loads as {@link #DEFAULT_CLEAVAGE_BLOCK} too, not as the first mode a plain
   * {@link UiCombo} would select.
   */
  public static UiCombo createCleavageBlockCombo() {
    final UiCombo combo = new UiCombo() {
      @Override
      public void fromString(String s) {
        super.fromString(Arrays.asList(CLEAVAGE_BLOCK_MODES).contains(s) ? s : DEFAULT_CLEAVAGE_BLOCK);
      }
    };
    combo.setModel(new DefaultComboBoxModel<>(CLEAVAGE_BLOCK_MODES));
    combo.setSelectedItem(DEFAULT_CLEAVAGE_BLOCK);
    showCleavageBlockLabels(combo);
    return combo;
  }

  /** Shows each of {@link #CLEAVAGE_BLOCK_MODES} in {@code combo} as its {@link #CLEAVAGE_BLOCK_LABELS} entry. */
  private static void showCleavageBlockLabels(UiCombo combo) {
    combo.setRenderer(new DefaultListCellRenderer() {
      @Override
      public Component getListCellRendererComponent(JList<?> list, Object value, int index, boolean isSelected,
          boolean cellHasFocus) {
        return super.getListCellRendererComponent(list, cleavageBlockLabel(value), index, isSelected, cellHasFocus);
      }
    });
  }

  /** The label the combo shows for the mode {@code value}; the value itself if it is no mode. */
  static Object cleavageBlockLabel(Object value) {
    for (int i = 0; i < CLEAVAGE_BLOCK_MODES.length; i++) {
      if (CLEAVAGE_BLOCK_MODES[i].equals(value)) {
        return CLEAVAGE_BLOCK_LABELS[i];
      }
    }
    return value;
  }

  /** The {@code --cleavage-block} mode PTMProphet-rs is given: one of {@link #CLEAVAGE_BLOCK_MODES}. */
  public String getCleavageBlock() {
    return uiComboCleavageBlock.asString();
  }

  private String getDefaults() {
    final String prop = "ptmprophet-rs.cmdline.default";
    String val = Fragpipe.getPropFix(prop);
    if (val == null) {
      val = DEFAULT_CMDLINE;
      log.warn("Property [{}] not found in Bundle.properties, default to hardcoded value: {}", prop, val);
    }
    return val;
  }

  public boolean isRun() {
    return SwingUtils.isEnabledAndChecked(checkRun);
  }

  public String getCmdLineOpts() {
    if (checkOverrideDefaults.isSelected()) {
      return uiTextCmd.getNonGhostText();
    } else {
      return PtmModsUtils.injectMods(getDefaults());
    }
  }

  @Override
  public void initMore() {
    updateEnabledStatus(this, true);
    super.initMore();
  }
}
