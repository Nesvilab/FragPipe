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

package org.nesvilab.fragpipe.api;

import io.reactivex.rxjava3.core.Observable;
import io.reactivex.rxjava3.disposables.Disposable;
import java.util.concurrent.TimeUnit;
import javax.swing.JFrame;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JProgressBar;
import javax.swing.SwingUtilities;
import net.miginfocom.layout.AC;
import net.miginfocom.layout.CC;
import net.miginfocom.layout.LC;
import net.miginfocom.swing.MigLayout;
import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.ThreadMode;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.messages.MessageDlProgress;
import org.nesvilab.fragpipe.tools.FileDownload;
import org.nesvilab.utils.FileUtils;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Dialogs;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/** The progress window of an update package download, showing the progress posted on its bus topic. */
public class DownloadProgress implements FileDownload.Window {
  private static final Logger log = LoggerFactory.getLogger(DownloadProgress.class);
  private final JProgressBar progress;
  private final JFrame frame;
  private boolean isCancel = false;
  /** Nulled by close() on the download's thread while other threads may be posting here. */
  private volatile On<MessageDlProgress> onEvent;
  private Observable<MessageDlProgress> obs;
  /** The sampling of the progress messages. Package-private so a test can see close() stop it. */
  Disposable sub;
  private final String busTopic;

  public DownloadProgress(String downloadName, String busTopic) {
    this.busTopic = busTopic;
    init();
    progress = new JProgressBar();
    frame = createFrame(downloadName, progress, () -> setCancel(true));
    SwingUtils.centerFrame(frame);
    frame.setVisible(true);
  }

  /**
   * The window, packed, not resizable and not shown: inside the page insets, a label over {@code progress}, which is as
   * wide as a message ({@link Dialogs#MESSAGE_CHARS}) and which it sets up as a download starts (busy, "?"). Closing
   * the window runs {@code onClosing}.
   */
  static JFrame createFrame(String downloadName, JProgressBar progress, Runnable onClosing) {
    JFrame frame = new JFrame();
    Fragpipe.decorateFrame(frame);
    frame.setTitle("Downloading " + downloadName);
    frame.setDefaultCloseOperation(JFrame.DO_NOTHING_ON_CLOSE);
    frame.addWindowListener(new java.awt.event.WindowAdapter() {
      @Override
      public void windowClosing(java.awt.event.WindowEvent windowEvent) {
        onClosing.run();
      }
    });

    JPanel content = new JPanel(new MigLayout(new LC().insets("0").fillX().wrapAfter(1), new AC().grow().fill()));
    content.setOpaque(false);

    JLabel label = new JLabel("Download progress");
    progress.setIndeterminate(true);
    progress.setStringPainted(true);
    progress.setString("?");

    content.add(label);
    content.add(progress, new CC().growX().width(Dialogs.width(label, Dialogs.MESSAGE_CHARS) + "px"));

    frame.setContentPane(Dialogs.content(content));
    frame.setResizable(false); // a small window: it packs
    frame.pack();
    return frame;
  }

  @Override
  public void close() {
    sub.dispose(); // stops the sampling timer, which otherwise outlives the window
    if (frame != null) {
      frame.setVisible(false);
      frame.dispose();
    }
  }

  @Override
  public synchronized boolean isCancel() {
    return isCancel;
  }

  public synchronized void setCancel(boolean cancel) {
    isCancel = cancel;
  }


  interface On<T> {
    void on(T m);
  }

  private void init() {
    obs = Observable.create(emitter -> {
      onEvent = emitter::onNext;
      emitter.setCancellable(() -> onEvent = null);
    });

    sub = obs.sample(100, TimeUnit.MILLISECONDS).subscribe(m -> {
      log.debug("Finally got message: {}", m);
      SwingUtilities.invokeLater(() -> {
        if (m.totalSize > 0) {
          String progeressText = String
              .format("%s / %s", FileUtils.fileSize(m.downloaded), FileUtils.fileSize(m.totalSize));
          progress.setString(progeressText);
          if (progress.isIndeterminate()) {
            progress.setIndeterminate(false);
          }
          progress.setMinimum(0);
          progress.setMaximum((int) m.totalSize);
          progress.setValue((int) m.downloaded);
        } else {
          progress.setString(String.format("%s / ?", FileUtils.fileSize(m.downloaded)));
          if (!progress.isIndeterminate()) {
            progress.setIndeterminate(true);
          }
        }
      });
    });
  }

  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageDlProgress m) {
    final On<MessageDlProgress> on = onEvent; // read once: close() may null it in between
    if (on != null && busTopic.equals(m.busTopic)) {
      on.on(m);
    }
  }
}
