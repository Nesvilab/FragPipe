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

package org.nesvilab.fragpipe.runqueue;

import java.awt.Color;
import java.awt.Component;
import java.awt.Cursor;
import java.awt.Desktop;
import java.awt.Dimension;
import java.awt.Font;
import java.awt.Graphics2D;
import java.awt.GraphicsEnvironment;
import java.awt.RenderingHints;
import java.awt.datatransfer.DataFlavor;
import java.awt.datatransfer.StringSelection;
import java.awt.datatransfer.Transferable;
import java.awt.event.ActionEvent;
import java.awt.event.InputEvent;
import java.awt.event.KeyEvent;
import java.awt.event.MouseAdapter;
import java.awt.event.MouseEvent;
import java.awt.event.MouseMotionAdapter;
import java.awt.image.BaseMultiResolutionImage;
import java.awt.image.BufferedImage;
import java.io.BufferedWriter;
import java.io.File;
import java.io.IOException;
import java.io.InputStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.text.SimpleDateFormat;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.Date;
import java.util.List;
import java.util.Optional;
import java.util.function.BiFunction;
import java.util.function.Consumer;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import javax.imageio.ImageIO;
import javax.swing.AbstractAction;
import javax.swing.DropMode;
import javax.swing.Icon;
import javax.swing.ImageIcon;
import javax.swing.JButton;
import javax.swing.JComponent;
import javax.swing.JFileChooser;
import javax.swing.JLabel;
import javax.swing.JMenuItem;
import javax.swing.JPanel;
import javax.swing.JPopupMenu;
import javax.swing.JScrollPane;
import javax.swing.JTable;
import javax.swing.KeyStroke;
import javax.swing.ListSelectionModel;
import javax.swing.SwingConstants;
import javax.swing.Timer;
import javax.swing.TransferHandler;
import javax.swing.filechooser.FileFilter;
import javax.swing.filechooser.FileNameExtensionFilter;
import javax.swing.table.DefaultTableCellRenderer;
import javax.swing.table.TableColumn;
import net.miginfocom.layout.LC;
import net.miginfocom.swing.MigLayout;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.cmd.CmdBatch;
import org.nesvilab.fragpipe.process.RunProgress;
import org.nesvilab.fragpipe.runqueue.QueueEntry.Status;
import org.nesvilab.fragpipe.runqueue.RunQueueModel.Move;
import org.nesvilab.fragpipe.util.BatchRun;
import org.nesvilab.fragpipe.util.JobFiles;
import org.nesvilab.utils.OsUtils;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.FileChooserUtils;
import org.nesvilab.utils.swing.FileChooserUtils.FcMode;
import org.nesvilab.utils.swing.BoldTitledBorder;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * The Run tab's queue: the runs that ran, the one running and those waiting, each shown by its output
 * folder and colored by how it is doing. Waiting runs can be dragged into another order, moved with the
 * buttons or Alt+Up/Down, and any run but the running one removed with Delete; Ctrl+Z puts removed
 * runs back. The queue can be saved as a job list and job lists loaded into it.
 */
public final class RunQueuePanel extends JPanel {

  private static final Logger log = LoggerFactory.getLogger(RunQueuePanel.class);
  /** The folder job files were last loaded from or saved in; the Batch tab's, which the queue replaced. */
  static final String PROP_LAST_PATH = "batch.filechooser.path";
  /** The job a run in this window saves in its output folder. */
  static final String RUN_JOB_FILE = "fragpipe.job";

  private static final Color RUNNING_BG = new Color(0xD5F0D9);
  private static final Color RUNNING_FG = new Color(0x15602A);
  private static final Color FAILED_BG = new Color(0xFBEACB);
  private static final Color FAILED_FG = new Color(0x7A4A00);
  private static final Color STOPPED_BG = new Color(0xEBEBEB);
  private static final Color DONE_FG = new Color(0x8F8F8F);
  /**
   * Runs the queue shows before it scrolls, and before the divider above the console is dragged down: 3, so that at
   * 1280x720 the console under the queue keeps about 9 lines.
   */
  private static final int VISIBLE_ROWS = 3;
  /** The FragViz logo, as big as it is drawn in the View results column, and at its full size for scaled displays. */
  private static final Icon FRAGVIZ_ICON = fragVizIcon(18);

  private final RunQueue queue;
  private final RunQueueModel model;
  private final Consumer<BatchRun> loadSettings;
  private final Consumer<Path> openInFragViz;
  private final JTable table;
  private final JLabel summary = new JLabel();
  private final JButton btnStart;
  private final JButton btnUp;
  private final JButton btnDown;
  private final JButton btnRemove;
  private final JButton btnUndo;
  private final JButton btnClearFinished;
  private final JButton btnSave;
  private final Timer ticker;
  private QueueEntry shownRunning;

  /**
   * @param loadSettings loads a job's settings into the GUI, as Load previous job does
   * @param openInFragViz opens a result folder in FragViz, as the FragViz button does
   */
  public RunQueuePanel(RunQueue queue, Consumer<BatchRun> loadSettings, Consumer<Path> openInFragViz) {
    super(new MigLayout(new LC().fill().insets("0")));
    this.queue = queue;
    this.model = queue.model();
    this.loadSettings = loadSettings;
    this.openInFragViz = openInFragViz;
    setBorder(BoldTitledBorder.padded("Run queue")); // a card that holds its room itself: the content 12 px inside

    table = createTable();
    final JScrollPane scroll = new JScrollPane(table, JScrollPane.VERTICAL_SCROLLBAR_AS_NEEDED, JScrollPane.HORIZONTAL_SCROLLBAR_AS_NEEDED);
    scroll.setMinimumSize(new Dimension(200, table.getRowHeight() * 2 + 30));

    btnStart = button("Start queue", "<html>Start the waiting runs, the first first. They run one at a time, as they come.<br/>"
        + "Run starts the queue too; Stop stops the running run and the queue.", e -> queue.start());
    btnUp = button("Move up", "Run the selected waiting runs earlier (Alt+Up). Waiting runs can also be dragged.", e -> move(Move.UP));
    btnDown = button("Move down", "Run the selected waiting runs later (Alt+Down). Waiting runs can also be dragged.", e -> move(Move.DOWN));
    btnRemove = button("Remove", "Take the selected runs out of the queue (Delete); Undo puts them back. The running run is kept: Stop stops it.", e -> removeSelected());
    btnUndo = button("Undo remove", null, e -> undoRemove());
    btnClearFinished = button("Clear finished", "Take the runs that have ended out of the queue; Undo puts them back.", e -> {
      if (model.removeFinished() > 0) {
        updateControls();
      }
    });
    final JButton btnLoad = button("Load jobs...", "<html>Add the runs of job files to the end of the queue: files saved with Save queue or Save as job.<br/>"
        + "They wait for the queue to run: press Start queue, or Run.", e -> loadJobs());
    btnSave = button("Save queue...", "<html>Save the runs of the queue, in order, as a job list to load later with Load jobs,<br/>"
        + "or as a script that runs them one after another in headless FragPipe.<br/>"
        + "Clear finished first to save only the runs still to run.", e -> saveQueue());

    // the buttons, 16 px between their groups; the summary on a line of its own, so that the queue gets no wider than
    // its buttons
    add(btnStart, "split 8");
    add(btnUp, "gapleft para");
    add(btnDown);
    add(btnRemove, "gapleft para");
    add(btnUndo);
    add(btnClearFinished);
    add(btnLoad, "gapleft para");
    add(btnSave, "wrap");
    add(summary, "growx, wrap");
    add(scroll, "grow, push, height 60:" + (table.getRowHeight() * VISIBLE_ROWS + 30) + ":n, wrap"); // dragging the divider down shows more runs

    ticker = new Timer(1000, e -> model.tick());
    ticker.setRepeats(true);

    model.addTableModelListener(e -> updateControls());
    table.getSelectionModel().addListSelectionListener(e -> updateControls());
    queue.addListener(this::queueChanged);
    updateControls();
  }

  // ---- table ----

  private JTable createTable() {
    final JTable t = new JTable(model) {
      @Override
      public String getToolTipText(MouseEvent e) {
        final int row = rowAtPoint(e.getPoint());
        if (row < 0) {
          return null;
        }
        if (columnAtPoint(e.getPoint()) == RunQueueModel.COL_VIEW) {
          return model.get(row).status().isFinished() ? "Open the results of this run in FragViz" : "Once the run has ended, click here to open its results in FragViz";
        }
        return tooltip(model.get(row));
      }
    };
    t.setSelectionMode(ListSelectionModel.MULTIPLE_INTERVAL_SELECTION);
    t.setFillsViewportHeight(true);
    t.setShowVerticalLines(false);
    t.setRowHeight(Math.max(t.getRowHeight(), 22));
    t.getTableHeader().setReorderingAllowed(false);
    t.setPreferredScrollableViewportSize(new Dimension(800, t.getRowHeight() * VISIBLE_ROWS));
    // the output folder takes the width the others do not need
    width(t, RunQueueModel.COL_POSITION, 30, 40, 50);
    width(t, RunQueueModel.COL_STATUS, 70, 90, 110);
    width(t, RunQueueModel.COL_OUTPUT, 200, 900, Integer.MAX_VALUE);
    width(t, RunQueueModel.COL_TIME, 70, 80, 100);
    width(t, RunQueueModel.COL_VIEW, 80, 90, 110);
    final StatusRenderer renderer = new StatusRenderer();
    for (int c = 0; c < model.getColumnCount(); c++) {
      t.getColumnModel().getColumn(c).setCellRenderer(renderer);
    }

    // drag waiting runs into another order
    t.setTransferHandler(new RowMover());
    t.setDropMode(DropMode.INSERT_ROWS);
    if (!GraphicsEnvironment.isHeadless()) { // throws in headless FragPipe, which builds the tab without showing it
      t.setDragEnabled(true);
    }

    key(t, KeyStroke.getKeyStroke(KeyEvent.VK_DELETE, 0), "queue-remove", this::removeSelected);
    key(t, KeyStroke.getKeyStroke(KeyEvent.VK_Z, InputEvent.CTRL_DOWN_MASK), "queue-undo", this::undoRemove);
    key(t, KeyStroke.getKeyStroke(KeyEvent.VK_UP, InputEvent.ALT_DOWN_MASK), "queue-up", () -> move(Move.UP));
    key(t, KeyStroke.getKeyStroke(KeyEvent.VK_DOWN, InputEvent.ALT_DOWN_MASK), "queue-down", () -> move(Move.DOWN));

    t.addMouseListener(new MouseAdapter() {
      @Override
      public void mousePressed(MouseEvent e) {
        popup(e);
      }

      @Override
      public void mouseReleased(MouseEvent e) {
        popup(e);
      }

      @Override
      public void mouseClicked(MouseEvent e) {
        final int row = t.rowAtPoint(e.getPoint());
        if (row < 0 || e.getButton() != MouseEvent.BUTTON1) {
          return;
        }
        if (t.columnAtPoint(e.getPoint()) == RunQueueModel.COL_VIEW) { // the FragViz logo, clicked once
          if (e.getClickCount() == 1 && model.get(row).status().isFinished()) {
            openInFragViz(model.get(row));
          }
          return;
        }
        if (e.getClickCount() == 2) {
          openFolder(model.get(row).outputDir());
        }
      }

      @Override
      public void mouseExited(MouseEvent e) {
        t.setCursor(Cursor.getDefaultCursor());
      }
    });
    t.addMouseMotionListener(new MouseMotionAdapter() {
      @Override
      public void mouseMoved(MouseEvent e) {
        final int row = t.rowAtPoint(e.getPoint());
        final boolean onLogo = row >= 0 && t.columnAtPoint(e.getPoint()) == RunQueueModel.COL_VIEW && model.get(row).status().isFinished();
        t.setCursor(onLogo ? Cursor.getPredefinedCursor(Cursor.HAND_CURSOR) : Cursor.getDefaultCursor());
      }
    });
    return t;
  }

  private static void width(JTable t, int column, int min, int preferred, int max) {
    final TableColumn c = t.getColumnModel().getColumn(column);
    c.setMinWidth(min);
    c.setMaxWidth(max);
    c.setPreferredWidth(preferred);
  }

  private static void key(JComponent c, KeyStroke key, String name, Runnable action) {
    c.getInputMap(JComponent.WHEN_FOCUSED).put(key, name);
    c.getActionMap().put(name, new AbstractAction() {
      @Override
      public void actionPerformed(ActionEvent e) {
        action.run();
      }
    });
  }

  private static JButton button(String text, String tooltip, java.awt.event.ActionListener action) {
    final JButton b = new JButton(text);
    b.addActionListener(action);
    if (tooltip != null) {
      b.setToolTipText(tooltip);
    }
    return b;
  }

  /** The FragViz logo, drawn {@code size} pixels wide, or null if it cannot be read. */
  private static Icon fragVizIcon(int size) {
    try (InputStream in = RunQueuePanel.class.getResourceAsStream("/org/nesvilab/fragpipe/icons/fragviz-24.png")) {
      if (in == null) {
        return null;
      }
      final BufferedImage full = ImageIO.read(in);
      final BufferedImage small = new BufferedImage(size, size, BufferedImage.TYPE_INT_ARGB);
      final Graphics2D g = small.createGraphics();
      g.setRenderingHint(RenderingHints.KEY_INTERPOLATION, RenderingHints.VALUE_INTERPOLATION_BICUBIC);
      g.setRenderingHint(RenderingHints.KEY_RENDERING, RenderingHints.VALUE_RENDER_QUALITY);
      g.drawImage(full, 0, 0, size, size, null);
      g.dispose();
      return new ImageIcon(new BaseMultiResolutionImage(small, full)); // the full logo on a scaled display
    } catch (IOException | RuntimeException e) {
      log.warn("Could not read the FragViz logo", e);
      return null;
    }
  }

  /** Colors a row by its run's status: green running, amber failed, a grey background stopped, grey text done. */
  private final class StatusRenderer extends DefaultTableCellRenderer {
    @Override
    public Component getTableCellRendererComponent(JTable t, Object value, boolean isSelected, boolean hasFocus, int row, int column) {
      super.getTableCellRendererComponent(t, value, isSelected, hasFocus, row, column);
      final QueueEntry e = model.get(row);
      setIcon(null);
      if (column == RunQueueModel.COL_VIEW) { // the FragViz logo, to click, once the run has ended
        final boolean viewable = Boolean.TRUE.equals(value);
        setIcon(viewable ? FRAGVIZ_ICON : null);
        setText(viewable && FRAGVIZ_ICON == null ? "FragViz" : "");
      }
      setHorizontalAlignment(column == RunQueueModel.COL_VIEW ? SwingConstants.CENTER
          : column == RunQueueModel.COL_POSITION || column == RunQueueModel.COL_TIME ? SwingConstants.RIGHT : SwingConstants.LEFT);
      setFont(t.getFont().deriveFont(e.status() == Status.RUNNING && column == RunQueueModel.COL_STATUS ? Font.BOLD : Font.PLAIN));
      if (!isSelected) {
        setBackground(background(e.status(), t.getBackground()));
        setForeground(foreground(e.status(), t.getForeground()));
      }
      return this;
    }
  }

  private static Color background(Status s, Color normal) {
    switch (s) {
      case RUNNING:
        return RUNNING_BG;
      case FAILED:
        return FAILED_BG;
      case STOPPED:
        return STOPPED_BG;
      default:
        return normal;
    }
  }

  private static Color foreground(Status s, Color normal) {
    switch (s) {
      case RUNNING:
        return RUNNING_FG;
      case FAILED:
        return FAILED_FG;
      case DONE:
        return DONE_FG;
      default:
        return normal;
    }
  }

  private String tooltip(QueueEntry e) {
    final StringBuilder sb = new StringBuilder("<html><b>").append(html(e.outputDir().toString())).append("</b><br/>");
    sb.append(e.status().label);
    final SimpleDateFormat time = new SimpleDateFormat("HH:mm:ss");
    if (e.startedMillis() > 0) {
      sb.append(", started ").append(time.format(new Date(e.startedMillis())));
    }
    if (e.endedMillis() > 0) {
      sb.append(", ended ").append(time.format(new Date(e.endedMillis())));
    }
    if (e.note() != null) {
      sb.append("<br/><i>").append(html(e.note())).append("</i>");
    } else if (e.status() == Status.FAILED) {
      sb.append("<br/><i>Its log says why: right-click, Open log.</i>");
    }
    if (e.runsInWindow()) {
      sb.append("<br/>Runs in this window, with the settings FragPipe had when Run was pressed.");
    } else {
      final BatchRun job = e.job();
      if (e.resumes()) {
        sb.append("<br/>Resumes the run before it in this folder: skips the steps that run finished.");
      }
      sb.append("<br/>Runs as a headless FragPipe, with the settings saved when it was added:")
          .append("<br/>&nbsp;&nbsp;Workflow: ").append(html(job.workflow))
          .append("<br/>&nbsp;&nbsp;Manifest: ").append(html(job.manifest));
      if (job.fastaStr != null && !job.fastaStr.isEmpty()) {
        sb.append("<br/>&nbsp;&nbsp;FASTA: ").append(html(job.fastaStr));
      }
      sb.append("<br/>&nbsp;&nbsp;RAM: ").append(job.ram == 0 ? "default" : job.ram + " GB")
          .append(", threads: ").append(job.threads == 0 ? "default" : job.threads);
    }
    sb.append(e.status().isFinished()
        ? "<br/><br/>Double-click to open the output folder, or click the FragViz logo to view the results;<br/>right-click to resume or restart the run, open its log, and more."
        : "<br/><br/>Double-click to open the output folder; right-click for more.");
    return sb.toString();
  }

  private static String html(String s) {
    return s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;");
  }

  // ---- reacting ----

  private void queueChanged() {
    final QueueEntry running = queue.current();
    if (running != null) {
      if (!ticker.isRunning()) {
        ticker.start();
      }
      if (running != shownRunning) {
        final int row = model.indexOf(running);
        if (row >= 0) {
          table.scrollRectToVisible(table.getCellRect(row, 0, true));
        }
      }
    } else {
      ticker.stop();
    }
    shownRunning = running;
    updateControls();
  }

  private void updateControls() {
    final List<QueueEntry> selected = selectedEntries();
    final boolean anyQueuedSelected = selected.stream().anyMatch(e -> e.status() == Status.QUEUED);
    btnStart.setEnabled(!queue.isBusy() && model.hasQueued());
    btnUp.setEnabled(anyQueuedSelected);
    btnDown.setEnabled(anyQueuedSelected);
    btnRemove.setEnabled(selected.stream().anyMatch(e -> e.status() != Status.RUNNING));
    btnUndo.setEnabled(model.canUndoRemove());
    btnUndo.setToolTipText(model.canUndoRemove()
        ? "Put back the " + plural(model.undoRemoveSize(), "run") + " removed last (Ctrl+Z)"
        : "Put back runs removed by mistake (Ctrl+Z)");
    btnClearFinished.setEnabled(model.entries().stream().anyMatch(e -> e.status().isFinished()));
    btnSave.setEnabled(model.getRowCount() > 0);
    summary.setText(summaryText());
  }

  private String summaryText() {
    if (model.getRowCount() == 0) {
      return "Empty: Run adds the run here. A run added while another runs starts once it ends.";
    }
    final List<String> parts = new ArrayList<>();
    for (Status s : Status.values()) {
      final int n = model.count(s);
      if (n > 0) {
        parts.add(n + " " + s.label.toLowerCase());
      }
    }
    String text = String.join(", ", parts);
    if (!queue.isBusy() && model.hasQueued()) {
      text += queue.isStopped() ? "; the queue is stopped: Start queue runs the waiting runs" : "; Start queue runs the waiting runs";
    }
    return text;
  }

  private static String plural(int n, String word) {
    return n + " " + word + (n == 1 ? "" : "s");
  }

  // ---- actions ----

  private List<QueueEntry> selectedEntries() {
    return Arrays.stream(table.getSelectedRows()).filter(r -> r < model.getRowCount()).mapToObj(model::get).collect(Collectors.toList());
  }

  private void select(int[] rows) {
    table.clearSelection();
    for (int row : rows) {
      table.addRowSelectionInterval(row, row);
    }
    if (rows.length > 0) {
      table.scrollRectToVisible(table.getCellRect(rows[0], 0, true));
    }
  }

  /** Selects {@code entry}'s row and shows it, as a run is added. */
  public void reveal(QueueEntry entry) {
    final int row = model.indexOf(entry);
    if (row >= 0) {
      select(new int[]{row});
    }
  }

  private void move(Move how) {
    final int[] rows = model.move(table.getSelectedRows(), how);
    if (rows.length > 0) {
      select(rows);
    }
  }

  private void removeSelected() {
    model.remove(table.getSelectedRows());
  }

  private void undoRemove() {
    final int[] rows = model.undoRemove();
    if (rows.length > 0) {
      select(rows);
    }
  }

  private void popup(MouseEvent e) {
    if (!e.isPopupTrigger()) {
      return;
    }
    final int row = table.rowAtPoint(e.getPoint());
    if (row >= 0 && !table.isRowSelected(row)) {
      table.setRowSelectionInterval(row, row);
    }
    menuForSelection().show(e.getComponent(), e.getX(), e.getY());
  }

  /** The right-click menu for the selected runs. */
  JPopupMenu menuForSelection() {
    final List<QueueEntry> selected = selectedEntries();
    final boolean anyQueued = selected.stream().anyMatch(x -> x.status() == Status.QUEUED);
    final List<QueueEntry> finished = selected.stream().filter(x -> x.status().isFinished()).collect(Collectors.toList());
    final List<QueueEntry> resumable = selected.stream().filter(x -> x.status() == Status.FAILED || x.status() == Status.STOPPED).collect(Collectors.toList());
    final List<QueueEntry> started = selected.stream().filter(x -> x.status() != Status.QUEUED).collect(Collectors.toList());
    final QueueEntry single = selected.size() == 1 ? selected.get(0) : null;

    final JPopupMenu menu = new JPopupMenu();
    item(menu, "Move to top", anyQueued, () -> move(Move.TOP));
    item(menu, "Move up", anyQueued, () -> move(Move.UP));
    item(menu, "Move down", anyQueued, () -> move(Move.DOWN));
    item(menu, "Move to bottom", anyQueued, () -> move(Move.BOTTOM));
    menu.addSeparator();
    item(menu, resumable.size() == 1 ? "Resume" + ResumePoint.of(resumable.get(0).outputDir()).menuDetail() : resumable.size() > 1 ? "Resume these runs" : "Resume",
        !resumable.isEmpty(), () -> resume(resumable)).setToolTipText("<html>Run a failed or stopped run again from its first step that did not finish,<br/>"
        + "skipping the steps that finished. It runs next, as a headless FragPipe with the settings it ran with.");
    item(menu, started.size() > 1 ? "Restart these runs" : "Restart", !started.isEmpty(), () -> restart(started))
        .setToolTipText("<html>Run the run again from the beginning. It runs next, as a headless FragPipe with the settings it ran with;<br/>"
            + "a running run is stopped first.");
    item(menu, finished.size() > 1 ? "Queue these runs again" : "Queue this run again", !finished.isEmpty(), () -> queueAgain(finished))
        .setToolTipText("Add the run again to the end of the queue, to run from the beginning once the runs before it have run.");
    menu.addSeparator();
    item(menu, "Remove", selected.stream().anyMatch(x -> x.status() != Status.RUNNING), this::removeSelected);
    item(menu, "Undo remove", model.canUndoRemove(), this::undoRemove);
    menu.addSeparator();
    item(menu, "Open in FragViz", single != null && single.status().isFinished(), () -> openInFragViz(single));
    item(menu, "Open output folder", single != null, () -> openFolder(single.outputDir()));
    item(menu, "Open log", single != null && single.startedMillis() > 0, () -> openLog(single));
    item(menu, "Load its settings into FragPipe", single != null, () -> loadSettingsOf(single));
    return menu;
  }

  /** Opens the results of the run that ended {@code e} in FragViz, the result viewer. */
  private void openInFragViz(QueueEntry e) {
    if (!Files.isDirectory(e.outputDir())) {
      SwingUtils.showInfoDialog(this, "The output folder does not exist:\n" + e.outputDir(), "No folder");
      return;
    }
    openInFragViz.accept(e.outputDir());
  }

  private static JMenuItem item(JPopupMenu menu, String text, boolean enabled, Runnable action) {
    final JMenuItem item = new JMenuItem(text);
    item.setEnabled(enabled);
    item.addActionListener(e -> action.run());
    menu.add(item);
    return item;
  }

  /** Where a run that ended resumes: after the steps it finished, as it recorded them in its output folder. */
  static final class ResumePoint {
    /** The steps the run recorded; empty if it recorded none, or they could not be read. */
    final List<RunProgress.Step> steps;
    /** The index of the first step that did not finish: where the run resumes. */
    final int first;
    final boolean unreadable;

    private ResumePoint(List<RunProgress.Step> steps, boolean unreadable) {
      this.steps = steps;
      this.first = RunProgress.firstUnfinished(steps);
      this.unreadable = unreadable;
    }

    static ResumePoint of(Path outputDir) {
      try {
        return new ResumePoint(RunProgress.read(outputDir), false);
      } catch (IOException | RuntimeException e) {
        log.warn("Could not read which steps of the run in {} finished", outputDir, e);
        return new ResumePoint(java.util.Collections.emptyList(), true);
      }
    }

    /** Whether resuming skips a step: else it is a run from the beginning. */
    boolean skipsSteps() {
      return first > 0;
    }

    /** What the Resume menu item adds to say where the run resumes. */
    String menuDetail() {
      if (unreadable) {
        return " (its finished steps cannot be read: runs it all again)";
      }
      if (!skipsSteps()) {
        return " (no step finished: runs it all again)";
      }
      if (first == steps.size()) {
        return " (every step finished: ends the run again)";
      }
      return " from " + steps.get(first).name + " (step " + (first + 1) + " of " + steps.size() + ")";
    }
  }

  /**
   * Resume: the failed or stopped runs {@code runs} run again next, each skipping the steps it finished;
   * a run that finished no step runs from the beginning.
   */
  private void resume(List<QueueEntry> runs) {
    runAgain(runs, (e, job) -> ResumePoint.of(e.outputDir()).skipsSteps() ? QueueEntry.resuming(job) : QueueEntry.headless(job));
  }

  /** Restart: the runs {@code runs} run again next, from the beginning; a running run is stopped first, once the user agrees. */
  private void restart(List<QueueEntry> runs) {
    final QueueEntry running = runs.stream().filter(e -> e.status() == Status.RUNNING).findFirst().orElse(null);
    if (running != null && !SwingUtils.showConfirmDialogShort(this, "Stop the running run and start it again from the beginning?\n\n" + running.outputDir())) {
      return;
    }
    runAgain(runs, (e, job) -> QueueEntry.headless(job));
  }

  /**
   * Puts the runs {@code again} makes for {@code runs} in their place, to run next, and starts the queue;
   * a run that saved no settings to run again is left as it is, and a dialog says so.
   */
  private void runAgain(List<QueueEntry> runs, BiFunction<QueueEntry, BatchRun, QueueEntry> again) {
    final List<QueueEntry> replaced = new ArrayList<>();
    final List<QueueEntry> replacements = new ArrayList<>();
    final List<String> without = new ArrayList<>();
    for (QueueEntry e : runs) {
      final BatchRun job = jobOf(e);
      if (job == null) {
        without.add(e.outputDir().toString());
      } else {
        replaced.add(e);
        replacements.add(again.apply(e, job));
      }
    }
    if (!replaced.isEmpty()) {
      queue.runAgain(replaced, replacements);
      select(replacements.stream().mapToInt(model::indexOf).filter(row -> row >= 0).toArray());
    }
    if (!without.isEmpty()) {
      SwingUtils.showWarningDialog(this, "These runs saved no settings to run again (" + RUN_JOB_FILE + " in their output folder):\n"
          + String.join("\n", without), "Not run again");
    }
  }

  /** Adds the runs that ended to the end of the queue again, as headless runs of their jobs. */
  private void queueAgain(List<QueueEntry> finished) {
    final List<QueueEntry> again = new ArrayList<>();
    final List<String> without = new ArrayList<>();
    for (QueueEntry e : finished) {
      final BatchRun job = jobOf(e);
      if (job == null) {
        without.add(e.outputDir().toString());
      } else {
        again.add(QueueEntry.headless(job));
      }
    }
    if (!again.isEmpty()) {
      queue.addAndRun(again);
      select(again.stream().mapToInt(model::indexOf).filter(row -> row >= 0).toArray());
    }
    if (!without.isEmpty()) {
      SwingUtils.showWarningDialog(this, "These runs saved no settings to run again (" + RUN_JOB_FILE + " in their output folder):\n"
          + String.join("\n", without), "Not queued again");
    }
  }

  private void loadSettingsOf(QueueEntry e) {
    final BatchRun job = jobOf(e);
    if (job == null) {
      SwingUtils.showWarningDialog(this, "The run saved no settings to load (" + RUN_JOB_FILE + " in " + e.outputDir() + ").", "No settings");
      return;
    }
    loadSettings.accept(job);
  }

  /**
   * The job that runs {@code e} again: a headless run's own, or the job a run in this window saved
   * in its output folder; null if it saved none (it was stopped before it did). A job saved there
   * before the run started is an earlier run's.
   */
  private BatchRun jobOf(QueueEntry e) {
    if (!e.runsInWindow()) {
      return e.job();
    }
    final Path file = e.outputDir().resolve(RUN_JOB_FILE);
    if (!Files.isRegularFile(file) || file.toFile().lastModified() < e.startedMillis() - 2000) {
      return null;
    }
    final List<BatchRun> jobs = JobFiles.parseJobFile(this, file.toString());
    return jobs.isEmpty() ? null : jobs.get(0);
  }

  private void openFolder(Path dir) {
    if (!Files.isDirectory(dir)) {
      SwingUtils.showInfoDialog(this, "The output folder does not exist (yet):\n" + dir, "No folder");
      return;
    }
    try {
      Desktop.getDesktop().open(dir.toFile());
    } catch (IOException | RuntimeException ex) {
      SwingUtils.showErrorDialog(this, "Could not open " + dir + " in the file manager: " + ex.getMessage(), "Error");
    }
  }

  /** Opens the newest log in the run's output folder. */
  private void openLog(QueueEntry e) {
    final Optional<Path> newest;
    try (Stream<Path> files = Files.isDirectory(e.outputDir()) ? Files.list(e.outputDir()) : Stream.empty()) {
      newest = files.filter(p -> {
        final String name = p.getFileName().toString();
        return name.startsWith("log_") && name.endsWith(".txt") && Files.isRegularFile(p);
      }).max(Comparator.comparingLong(p -> p.toFile().lastModified()));
    } catch (IOException ex) {
      SwingUtils.showErrorDialog(this, "Could not look for the log in " + e.outputDir() + ": " + ex.getMessage(), "Error");
      return;
    }
    if (!newest.isPresent()) {
      SwingUtils.showInfoDialog(this, "There is no log in " + e.outputDir() + " yet: a run saves it as it ends, a headless run as it goes.", "No log");
      return;
    }
    try {
      Desktop.getDesktop().open(newest.get().toFile());
    } catch (IOException | RuntimeException ex) {
      SwingUtils.showErrorDialog(this, "Could not open " + newest.get() + ": " + ex.getMessage(), "Error");
    }
  }

  // ---- loading and saving ----

  private String lastFolder() {
    final String last = Fragpipe.propsVarGet(PROP_LAST_PATH);
    return last != null && !last.isEmpty() ? last : FragpipeLocations.get().getDirJobs().toString();
  }

  private void loadJobs() {
    final List<FileFilter> filters = new ArrayList<>();
    filters.add(new FileNameExtensionFilter("Job files (.job, .tsv)", "job", "tsv"));
    final JFileChooser fc = FileChooserUtils.builder("Load jobs into the run queue")
        .approveButton("Load").mode(FcMode.FILES_ONLY).acceptAll(false).multi(true).filters(filters)
        .paths(Stream.of(lastFolder(), FragpipeLocations.get().getDirJobs().toString())).create();
    if (fc.showOpenDialog(SwingUtils.findParentFrameForDialog(this)) != JFileChooser.APPROVE_OPTION) {
      return;
    }
    final List<QueueEntry> added = new ArrayList<>();
    for (File file : fc.getSelectedFiles()) {
      Fragpipe.propsVarSet(PROP_LAST_PATH, file.getParent());
      for (BatchRun job : JobFiles.parseJobFile(this, file.toString())) { // says which jobs it skips, and why
        added.add(QueueEntry.headless(job));
      }
    }
    queue.add(added);
    if (!added.isEmpty()) {
      select(added.stream().mapToInt(model::indexOf).toArray());
    }
  }

  private void saveQueue() {
    final List<BatchRun> jobs = new ArrayList<>();
    final List<String> without = new ArrayList<>();
    for (QueueEntry e : model.entries()) {
      final BatchRun job = jobOf(e);
      if (job == null) {
        without.add(e.outputDir().toString());
      } else {
        jobs.add(job);
      }
    }
    if (jobs.isEmpty()) {
      SwingUtils.showWarningDialog(this, "No run in the queue has settings to save.", "Nothing to save");
      return;
    }
    final String scriptExt = OsUtils.isWindows() ? "bat" : "sh";
    final FileNameExtensionFilter jobList = new FileNameExtensionFilter("Job list (.job)", "job");
    final FileNameExtensionFilter script = new FileNameExtensionFilter("Script running the jobs in headless FragPipe (." + scriptExt + ")", scriptExt);
    final JFileChooser fc = FileChooserUtils.builder("Save the run queue")
        .approveButton("Save").mode(FcMode.FILES_ONLY).acceptAll(false).multi(false).filters(Arrays.asList(jobList, script))
        .paths(Stream.of(lastFolder())).create();
    fc.setFileFilter(jobList);
    fc.setSelectedFile(new File(lastFolder(), "queue_" + new SimpleDateFormat("yyyy-MM-dd_HH-mm-ss").format(new Date()) + ".job"));
    fc.addPropertyChangeListener(JFileChooser.FILE_FILTER_CHANGED_PROPERTY, ev -> {
      final File f = fc.getSelectedFile();
      if (f != null) { // keep the name, with the extension of the chosen type
        final String name = f.getName().replaceFirst("\\.(job|bat|sh)$", "");
        fc.setSelectedFile(new File(f.getParentFile(), name + "." + (fc.getFileFilter() == script ? scriptExt : "job")));
      }
    });
    if (fc.showSaveDialog(SwingUtils.findParentFrameForDialog(this)) != JFileChooser.APPROVE_OPTION) {
      return;
    }
    final boolean asScript = fc.getFileFilter() == script;
    final String ext = asScript ? "." + scriptExt : ".job";
    Path path = fc.getSelectedFile().toPath();
    if (!path.getFileName().toString().toLowerCase().endsWith(ext)) {
      path = path.resolveSibling(path.getFileName() + ext);
    }
    if (Files.exists(path) && !SwingUtils.showConfirmDialogShort(this, "File exists, overwrite?\n\n" + path)) {
      return;
    }
    Fragpipe.propsVarSet(PROP_LAST_PATH, path.getParent().toString());
    try {
      if (asScript) {
        writeScript(jobs, path);
      } else {
        JobFiles.saveJobsToFile(jobs, path);
      }
    } catch (IOException ex) {
      log.error("Could not save the run queue to {}", path, ex);
      SwingUtils.showErrorDialogWithStacktrace(ex, this);
      return;
    }
    if (!without.isEmpty()) {
      SwingUtils.showWarningDialog(this, "Saved " + plural(jobs.size(), "run") + " to " + path + ".\n\nLeft out, as they saved no settings ("
          + RUN_JOB_FILE + " in their output folder):\n" + String.join("\n", without), "Run queue saved");
    }
  }

  /** A script that runs {@code jobs} one after another in headless FragPipe. */
  private void writeScript(List<BatchRun> jobs, Path path) throws IOException {
    // The script's jobs read the UI cache from disk, as the queue's own do: save it as the GUI has it now.
    Fragpipe.saveCacheNow();
    final List<String> commands = new ArrayList<>();
    final CmdBatch cmd = new CmdBatch(false, null);
    for (BatchRun job : jobs) {
      if (!cmd.configure(this, job)) { // a dialog said why
        continue;
      }
      final String line = cmd.getBuilderDescriptor().pbis.get(0).pb.command().stream()
          .map(a -> a.contains(" ") ? "\"" + a + "\"" : a).collect(Collectors.joining(" "));
      commands.add(OsUtils.isWindows() ? "call " + line : line); // without call, a .bat ends with the first FragPipe
    }
    try (BufferedWriter w = Files.newBufferedWriter(path)) {
      if (!OsUtils.isWindows()) {
        w.write("#!/bin/bash\nset -x\n\n");
      } else {
        // the bundled JRE, which a queued job runs on (CmdBatch.configure): a computer may have no other Java
        for (String line : CmdBatch.windowsScriptJava(CmdBatch.bundledJavaHome())) {
          w.write(line);
          w.newLine();
        }
      }
      for (String c : commands) {
        w.write(c);
        w.newLine();
      }
    }
    if (!OsUtils.isWindows()) {
      path.toFile().setExecutable(true);
    }
  }

  // ---- dragging ----

  /** Moves the dragged waiting runs to where they are dropped. */
  private final class RowMover extends TransferHandler {
    private int[] dragged;

    @Override
    public int getSourceActions(JComponent c) {
      return MOVE;
    }

    @Override
    protected Transferable createTransferable(JComponent c) {
      dragged = table.getSelectedRows();
      return new StringSelection("");
    }

    @Override
    public boolean canImport(TransferSupport support) {
      return support.isDrop() && dragged != null && support.getComponent() == table
          && support.isDataFlavorSupported(DataFlavor.stringFlavor);
    }

    @Override
    public boolean importData(TransferSupport support) {
      if (!canImport(support)) {
        return false;
      }
      final int drop = ((JTable.DropLocation) support.getDropLocation()).getRow();
      final int[] rows = model.moveTo(dragged, drop);
      if (rows.length > 0) {
        select(rows);
      }
      return true;
    }

    @Override
    protected void exportDone(JComponent source, Transferable data, int action) {
      dragged = null;
    }
  }
}
