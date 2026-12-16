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

package org.nesvilab.fragpipe.tabs;

import static org.nesvilab.fragpipe.FragpipeRun.createVersionsString;
import static org.nesvilab.fragpipe.FragpipeRun.printProcessDescription;
import static org.nesvilab.fragpipe.messages.MessagePrintToConsole.toConsole;

import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeRun;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.cmd.CmdSaintExpress;
import org.nesvilab.fragpipe.cmd.PbiBuilder;
import org.nesvilab.fragpipe.cmd.ProcessBuilderInfo;
import org.nesvilab.fragpipe.cmd.ProcessBuildersDescriptor;
import org.nesvilab.fragpipe.messages.MessageRunButtonEnabled;
import org.nesvilab.fragpipe.messages.MessageRunDownstream;
import org.nesvilab.fragpipe.messages.MessageStartProcesses;
import org.nesvilab.fragpipe.process.ProcessDescription;
import org.nesvilab.fragpipe.process.ProcessDescription.Builder;
import org.nesvilab.fragpipe.process.ProcessManager;
import org.nesvilab.fragpipe.process.RunToken;
import org.nesvilab.fragpipe.process.RunnableDescription;
import org.nesvilab.fragpipe.tools.downstream.SaintexpressPanel;
import org.nesvilab.utils.OsUtils;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.BoldTitledBorder;
import org.nesvilab.utils.swing.Card;
import org.nesvilab.utils.swing.FieldWidth;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.JPanelWithEnablement;
import org.nesvilab.utils.swing.MigUtils;
import org.nesvilab.utils.swing.TextConsole;
import org.nesvilab.utils.swing.UiCheck;
import org.nesvilab.utils.swing.UiUtils;
import java.awt.Color;
import java.awt.Dimension;
import java.awt.Font;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.stream.Collectors;
import javax.swing.ImageIcon;
import javax.swing.JButton;
import javax.swing.JLabel;
import javax.swing.JOptionPane;
import javax.swing.JPanel;
import javax.swing.JScrollPane;
import javax.swing.UIManager;
import net.miginfocom.layout.AC;
import net.miginfocom.layout.CC;
import net.miginfocom.layout.LC;
import net.miginfocom.swing.MigLayout;
import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.ThreadMode;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class TabDownstream extends JPanelWithEnablement {

  private static final Logger log = LoggerFactory.getLogger(TabDownstream.class);

  public enum Mode {
    SPECTRAL_COUNT("spc"),
    INTENSITY("int");
    private final String name;

    Mode(String name) {
      this.name = name;
    }

    @Override
    public String toString() {
      return name;
    }
  }

  public static final MigUtils mu = MigUtils.get();
  public static final String TAB_PREFIX = "tab-downstream.";
  private static final String FRAGPIPE_ANALYST_URL = Fragpipe.propsFix().getProperty("fragpipe-analyst-url", "http://fragpipe-analyst.nesvilab.org/");
  final TextConsole console;
  Color defTextColor;
  private UiCheck uiCheckDryRun;
  public JButton btnRun;
  /** Opens the Run tab's output folder in FragViz; the Run tab greys it out while a run is live or the viewer it opened is open. */
  public JButton btnOpenFragViz;
  private SaintexpressPanel pSaintExpress;
  private JPanel pBottom;
  private JPanel pConsole;
  private UiCheck uiCheckWordWrap;


  public TabDownstream() {
    this.console = createConsole();
    init();
    initMore();
  }

  private void initMore() {
    Bus.registerQuietly(this);
    Bus.postSticky(this);
  }

  private void clearConsole() {
    console.setText("");
  }

  private int runSaintExpress(MessageRunDownstream m) {
    boolean runConfigurationDone = false;
    final RunToken runToken = ProcessManager.get().tryBeginRun(console);
    if (runToken == null) {
      return 1; // another run is live; said so on the console
    }
    try {
      Bus.post(new MessageRunButtonEnabled(false));

      if (!m.runSaintExpress) {
        return 0;
      }

      final TabRun tabRun = Bus.getStickyEvent(TabRun.class);
      if (tabRun.getWorkdirText().isEmpty()) {
        final String noOutput = "No output directory is set in the Run tab: SAINTexpress runs on the results there.";
        if (Fragpipe.headless) {
          log.error(noOutput);
        } else {
          JOptionPane.showMessageDialog(this, noOutput, "SAINTexpress error", JOptionPane.ERROR_MESSAGE);
        }
        return 1;
      }

      Path wd = Paths.get(tabRun.getWorkdirText());

      // prepare the processes
      List<ProcessBuildersDescriptor> pbDescsBuilderDescs = new ArrayList<>(1);
      for (Mode mode : Mode.values()) {
        CmdSaintExpress cmdSaintExpress = new CmdSaintExpress(true, wd);
        if (cmdSaintExpress.configure(this, mode, m.maxReplicates, m.virtualControls, m.cmdOpts)) {
          ProcessBuildersDescriptor processBuildersDescriptor = cmdSaintExpress.getBuilderDescriptor();
          processBuildersDescriptor.setParallelGroup(mode.toString());
          pbDescsBuilderDescs.add(processBuildersDescriptor);
        }
      }

      toConsole(OsUtils.OsInfo() + "\n" + OsUtils.JavaInfo() + "\n" + Fragpipe.processorInfo() + "\n" + OsUtils.NetCoreInfo() + "\n", console);
      toConsole("", console);
      toConsole("Version info:\n" + createVersionsString(), console);
      toConsole("", console);

      final List<ProcessBuilderInfo> pbis = pbDescsBuilderDescs.stream()
          .flatMap(pbd -> pbd.pbis.stream().map(pbi -> PbiBuilder.withDescriptorDefaults(pbi, pbd)))
          .collect(Collectors.toList());

      toConsole(String.format(Locale.ROOT, "%d commands to execute:", pbis.size()), console);
      for (final ProcessBuilderInfo pbi : pbis) {
        printProcessDescription(pbi, console);
      }
      toConsole("~~~~~~~~~~~~~~~~~~~~~~", console);
      toConsole("", console);

      if (m.isDryRun) {
        toConsole(Fragpipe.COLOR_RED_DARKEST, "\nIt's a dry-run, not running the commands.\n", true, console);
        printReference();
        return 0;
      }

      // run everything
      long startTime = System.nanoTime();
      final List<RunnableDescription> toRun = new ArrayList<>();
      for (final ProcessBuilderInfo pbi : pbis) {
        Runnable runnable = ProcessBuilderInfo.toRunnable(pbi, wd, FragpipeRun::printProcessDescription, console, true, runToken);
        ProcessDescription.Builder b = new ProcessDescription.Builder().setName(pbi.name);
        if (pbi.pb.directory() != null) {
          b.setWorkDir(pbi.pb.directory().toString());
        }
        if (pbi.pb.command() != null && !pbi.pb.command().isEmpty()) {
          b.setCommand(String.join(" ", pbi.pb.command()));
        }
        toRun.add(new RunnableDescription(b.create(), runnable, pbi.parallelGroup, pbi));
      }

      // add finalizer process
      final Runnable finalizerRun = () -> {
        String totalTime = String.format("%.1f", (System.nanoTime() - startTime) * 1e-9 / 60);
        toConsole(Fragpipe.COLOR_RED_DARKEST, "\n=============================================================ALL JOBS DONE IN " + totalTime + " MINUTES=============================================================", true, console);

        Bus.post(new MessageRunButtonEnabled(true));
      };
      toRun.add(new RunnableDescription(new Builder().setName("Finalizer Task").create(), finalizerRun));

      runToken.setWorkDir(wd);
      Bus.post(new MessageStartProcesses(runToken, toRun));

      runConfigurationDone = true;
    } catch (Exception ex) {
      toConsole(Fragpipe.COLOR_RED_DARKEST, ex.getMessage(), true, console);
      return 1;
    } finally {
      if (!runConfigurationDone) {
        if (ProcessManager.get().endRun(runToken)) {
          Bus.post(new MessageRunButtonEnabled(true));
        }
      }
    }

    return 0;
  }

  private void printReference() {
    toConsole(Fragpipe.COLOR_RED_DARKEST, "\nPlease cite:", true, console);
    toConsole(Fragpipe.COLOR_BLACK, "Teo, G., et al. SAINTexpress: improvements and additional features in Significance Analysis of INTeractome software. J Proteomics, 100:37 (2014)", true, console);
  }

  /**
   * FragPipe-Analyst and FragViz, which look at the results once they are written: a card with a row for each, its
   * logo in the label column, then its button, then what it does. The two buttons are as wide as the wider, so the two
   * descriptions start at one edge.
   */
  private JPanel createPanelViewers() {
    final JButton btnOpenAnalyst = UiUtils.createButton("Open FragPipe-Analyst", e -> SwingUtils.openBrowserOrThrow(FRAGPIPE_ANALYST_URL));
    btnOpenAnalyst.setToolTipText("Open " + FRAGPIPE_ANALYST_URL + " in the web browser.");
    btnOpenFragViz = UiUtils.createButton("Open FragViz", e -> Fragpipe.getStickyStrict(TabRun.class).openFragVizViewer());
    btnOpenFragViz.setToolTipText("<html>Open the output folder set on the Run tab in FragViz.<br/>"
        + "It is greyed out while a run is running, and while the viewer it opened is open.");
    final int buttonWidth = Math.max(btnOpenAnalyst.getPreferredSize().width, btnOpenFragViz.getPreferredSize().width);
    FieldWidth.setPx(btnOpenAnalyst, buttonWidth);
    FieldWidth.setPx(btnOpenFragViz, buttonWidth);

    final JLabel aboutAnalyst = new JLabel("<html>Statistical analysis and visualization of the quantification results in a web browser: "
        + "differential expression, imputation, PCA, clustering and enrichment.<br/>"
        + "Upload a quantification table from the output folder, such as <i>combined_protein.tsv</i>, with <i>experiment_annotation.tsv</i>.");
    final JLabel aboutFragViz = new JLabel("<html>View the results in the Run tab's output folder: the proteins, peptides and PSMs, "
        + "their annotated spectra and chromatograms, and the quantification.<br/>"
        + "A run in the run queue on the Run tab opens in FragViz from its FragViz logo, once it has ended.");

    final FormGroup g = new FormGroup(1);
    g.row(FormGroup.label(logo("/org/nesvilab/fragpipe/icons/fragpipe-analyst.jpg")), btnOpenAnalyst, aboutAnalyst);
    g.gapBefore(aboutAnalyst, "para");
    g.unrel().row(FormGroup.label(logo("/org/nesvilab/fragpipe/icons/fragviz-24.png")), btnOpenFragViz, aboutFragViz);
    g.gapBefore(aboutFragViz, "para");

    final Card card = new Card("Analysis and visualization");
    card.add(g);
    return card;
  }

  /** The logo at {@code resource}, or an empty label if it cannot be read. */
  private static JLabel logo(String resource) {
    final java.net.URL url = TabDownstream.class.getResource(resource);
    if (url == null) {
      log.warn("No logo at {}", resource);
      return new JLabel();
    }
    return new JLabel(new ImageIcon(url));
  }

  /**
   * The bar of actions over the console, as on the Run tab: Run and Dry run at the left; Clear console and Word wrap at
   * the right.
   */
  private JPanel createPanelBottom(TextConsole console) {
    uiCheckDryRun = UiUtils.createUiCheck("Dry run", false);
    btnRun = UiUtils.createButton("Run", e -> {
      btnRun.setEnabled(false); // a double click must not start two runs
      Bus.post(new MessageRunDownstream(isDryRun(), pSaintExpress.isRunSaintexpress(), pSaintExpress.getMaxReplicates(), pSaintExpress.getVirtualControls(), pSaintExpress.getCmdOpts()));
    });

    JButton btnClearConsole = UiUtils.createButton("Clear console", e -> clearConsole());
    uiCheckWordWrap = UiUtils.createUiCheck("Word wrap", true, e -> {
      console.setScrollableTracksViewportWidth(uiCheckWordWrap.isSelected());
      console.setVisible(false);
      console.setVisible(true);
    });

    console.setScrollableTracksViewportWidth(true);

    final JPanel p = new JPanel(new MigLayout(new LC().insets("0").fillX().hideMode(3).gridGap("rel", "0"),
        new AC(), new AC().align("center")));
    p.setOpaque(false);
    p.add(btnRun);
    p.add(uiCheckDryRun);
    p.add(btnClearConsole, new CC().pushX().alignX("right"));
    p.add(uiCheckWordWrap, new CC().gapLeft("para"));

    return p;
  }

  @Subscribe(threadMode = ThreadMode.ASYNC)
  public void on(MessageRunDownstream m) {
    int returnCode =  runSaintExpress(m);
    if (Fragpipe.headless && returnCode != 0) {
      System.exit(returnCode);
    }
  }

  public boolean isDryRun() {
    return SwingUtils.isEnabledAndChecked(uiCheckDryRun);
  }


  protected void init() {
    defTextColor = UIManager.getColor("TextField.foreground");
    if (defTextColor == null) {
      defTextColor = Color.BLACK;
    }

    pSaintExpress = new SaintexpressPanel();
    pBottom = createPanelBottom(console);
    initConsole(console);
    pConsole = createPanelConsole(console);

    // the page, as the Run tab's: the viewers card, the SAINTexpress card, the bar of actions, then the console, which
    // takes the height left
    setLayout(FormLayouts.page());
    add(createPanelViewers());
    add(pSaintExpress);
    add(pBottom);
    add(pConsole, new CC().grow().push());
  }


  private TextConsole createConsole() {
    TextConsole c = new TextConsole(false);
    final Font currentFont = c.getFont();
    c.setFont(new Font(Font.MONOSPACED, currentFont.getStyle(), currentFont.getSize()));
    c.setContentType("text/plain; charset=UTF-8");
    return c;
  }


  private JPanel createPanelConsole(TextConsole tc) {
    // a card that holds its room itself (BoldTitledBorder.padded), as the Run tab's console: the console 12 px inside it
    final JPanel p = new JPanel(new MigLayout(new LC().insets("0").fill()));
    p.setBorder(BoldTitledBorder.padded("Console"));

    JScrollPane scroll = SwingUtils.wrapInScroll(tc);
    scroll.setMinimumSize(new Dimension(400, 50));
    // the editor does not originally occupy the whole width of the viewport
    // so we mask it off with the same color as the console
    scroll.getViewport().setBackground(tc.getBackground());

    p.add(scroll, new CC().grow().push());
    return p;
  }

  private void initConsole(TextConsole console) {
    final Font currentFont = console.getFont();

    console.setFont(new Font(Font.MONOSPACED, currentFont.getStyle(), currentFont.getSize()));
    console.setContentType("text/plain; charset=UTF-8");
  }
}
