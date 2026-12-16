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

import java.awt.Component;
import java.awt.Dialog.ModalityType;
import java.awt.GraphicsEnvironment;
import java.awt.Window;
import java.awt.event.KeyEvent;
import java.awt.event.WindowAdapter;
import java.awt.event.WindowEvent;
import java.nio.file.Path;
import java.util.Collection;
import java.util.Map;
import javax.swing.JButton;
import javax.swing.JComponent;
import javax.swing.JDialog;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JProgressBar;
import javax.swing.KeyStroke;
import javax.swing.SwingUtilities;
import javax.swing.Timer;
import net.miginfocom.layout.AC;
import net.miginfocom.layout.CC;
import net.miginfocom.layout.LC;
import net.miginfocom.swing.MigLayout;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.DataTypeDetector;
import org.nesvilab.fragpipe.api.DataTypeDetector.Batch;
import org.nesvilab.fragpipe.api.DataTypeDetector.Result;
import org.nesvilab.utils.swing.Dialogs;
import org.nesvilab.utils.swing.UiUtils;

/**
 * Reads the data types of the files added in the GUI from their contents ({@link DataTypeDetector}), however long it
 * takes. Adding waits up to {@value #QUIET_MS} ms; reading that takes longer shows a modal window with a bar of the files
 * read and a Stop button. Stop gives the files not read yet the data type their file name says, and adds every file.
 */
final class DataTypeProgress {

  /** How long adding files waits before it shows the window, in ms: a quicker add shows none. */
  static final long QUIET_MS = 200;
  /** How often the window looks at the reading, in ms. */
  static final int TICK_MS = 50;
  static final String TITLE = "Detecting data types";
  static final String MESSAGE = "Reading the files added, to choose DDA, DDA+ or DIA for each from its contents."
      + " Stop adds the files now: those not read yet get the data type their file name says.";

  private DataTypeProgress() {
  }

  /**
   * What the contents of the files say, in their order, read {@code threads} at a time but no more than 4
   * ({@link DataTypeDetector#start(Collection, int)}); a file not read when Stop was pressed says
   * {@link DataTypeDetector#STOPPED}. Call on the event thread: it waits there, while the window shows, until every file
   * is read or Stop is pressed.
   */
  static Map<Path, Result> read(Component parent, Collection<Path> paths, int threads) {
    return await(parent, DataTypeDetector.start(paths, threads));
  }

  /** What {@code batch} reads ({@link #read}), waiting for it on the event thread. */
  static Map<Path, Result> await(Component parent, Batch batch) {
    try {
      if (!batch.await(QUIET_MS)) {
        if (GraphicsEnvironment.isHeadless()) {
          batch.await(Long.MAX_VALUE); // no window to show, as in a test
        } else {
          create(parent, batch).setVisible(true); // modal: returns when the window closes
        }
      }
    } catch (InterruptedException e) {
      batch.stop();
      Thread.currentThread().interrupt();
    }
    return batch.results();
  }

  /** What the bar says: how many of the files are read. */
  static String progressText(int done, int total) {
    return done + " of " + total + (total == 1 ? " file" : " files") + " read";
  }

  /**
   * The modal window over {@code parent}, packed, placed and not shown: inside the page insets, {@link #MESSAGE} over a
   * bar of the files read, as wide as a message ({@link Dialogs#MESSAGE_CHARS}), and the Stop button under them. It
   * closes itself once every file is read. Stop, the window's close button and Escape stop the reading and close it.
   */
  static JDialog create(Component parent, Batch batch) {
    final Window owner = parent == null ? null
        : parent instanceof Window ? (Window) parent : SwingUtilities.getWindowAncestor(parent);
    final JDialog dlg = new JDialog(owner, TITLE, ModalityType.APPLICATION_MODAL);
    Fragpipe.decorateFrame(dlg);
    dlg.setDefaultCloseOperation(JDialog.DO_NOTHING_ON_CLOSE);

    final JProgressBar bar = new JProgressBar(0, batch.size());
    bar.setStringPainted(true);
    final Timer timer = new Timer(TICK_MS, null);
    final Runnable show = () -> {
      if (batch.isDone()) {
        timer.stop();
        dlg.dispose();
      } else {
        bar.setValue(batch.done());
        bar.setString(progressText(batch.done(), batch.size()));
      }
    };
    timer.addActionListener(e -> show.run());
    show.run();
    final Runnable stop = () -> {
      batch.stop();
      timer.stop();
      dlg.dispose();
    };
    final JButton btnStop = UiUtils.createButton("Stop", e -> stop.run());

    final JLabel message = Dialogs.message(MESSAGE);
    final JPanel body = new JPanel(new MigLayout(new LC().insets("0").fillX().wrapAfter(1), new AC().grow().fill()));
    body.setOpaque(false);
    body.add(message);
    body.add(bar, new CC().growX().width(Dialogs.width(message, Dialogs.MESSAGE_CHARS) + "px"));
    final JPanel content = Dialogs.content(body, btnStop);
    content.registerKeyboardAction(e -> stop.run(), KeyStroke.getKeyStroke(KeyEvent.VK_ESCAPE, 0),
        JComponent.WHEN_IN_FOCUSED_WINDOW);
    dlg.setContentPane(content);
    dlg.addWindowListener(new WindowAdapter() {
      @Override
      public void windowClosing(WindowEvent e) {
        stop.run();
      }

      @Override
      public void windowClosed(WindowEvent e) {
        timer.stop();
      }
    });
    dlg.setResizable(false); // a small window: it packs
    dlg.pack();
    dlg.setLocationRelativeTo(owner);
    timer.start(); // its first tick runs on the event thread once the window shows
    return dlg;
  }
}
