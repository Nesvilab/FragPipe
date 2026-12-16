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

package org.nesvilab.fragpipe;

import static org.nesvilab.fragpipe.Version.PROGRAM_TITLE;

import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.DownloadProgress;
import org.nesvilab.fragpipe.api.UpdatePackage;
import org.nesvilab.fragpipe.messages.MessageDlProgress;
import org.nesvilab.fragpipe.messages.MessageUpdatePackagesDownload;
import org.nesvilab.fragpipe.messages.MessageUpdateWorkflows;
import org.nesvilab.fragpipe.tools.FileDownload;
import org.nesvilab.fragpipe.tools.UpdateServer;
import org.nesvilab.utils.PathUtils;
import org.nesvilab.utils.StringUtils;
import org.nesvilab.utils.VersionComparator;
import org.nesvilab.utils.ZipUtils;
import org.nesvilab.utils.swing.Dialogs;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.UiCheck;
import org.nesvilab.utils.swing.UiUtils;
import org.nesvilab.utils.swing.WorkArea;
import java.awt.Component;
import java.awt.Insets;
import java.io.IOException;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.Map.Entry;
import java.util.Optional;
import java.util.Properties;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import javax.swing.JLabel;
import javax.swing.JOptionPane;
import javax.swing.JPanel;
import javax.swing.JScrollPane;
import javax.swing.UIManager;
import javax.swing.border.EmptyBorder;
import net.miginfocom.layout.AC;
import net.miginfocom.layout.CC;
import net.miginfocom.layout.LC;
import net.miginfocom.swing.MigLayout;
import okio.Okio;
import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.ThreadMode;
import org.jooq.lambda.Seq;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class FragpipeUpdater {
  private static final Logger log = LoggerFactory.getLogger(FragpipeUpdater.class);
  private static final String PROP_IGNORE_UPDATES = "ignore-updates";

  @Subscribe(threadMode = ThreadMode.ASYNC)
  public void on(MessageUpdatePackagesDownload m) {
    try {
      for (UpdatePackage update : m.updates) {
        try {
          log.debug("Trying to download: {}", update.downloadUrl);
          Path download = downloadToUpdatesDir(update.downloadUrl);
          if (download == null) {
            log.warn("Download did not complete: {}", update.downloadUrl);
            return;
          }
          log.debug("Download complete to: {}", download);

          if (download.getFileName().toString().toLowerCase().endsWith(".zip")) {
            log.debug("Update is zipped, unpacking: {}", download);
            unzipToRootDir(download);
          }

        } catch (IOException e) {
          log.warn("Something happened with download: {}", update.downloadUrl);
        }
      }
    } finally {
      Bus.post(new MessageUpdateWorkflows()); // in case any workflows were overwritten or new ones created
    }
  }

  public static void unzipToRootDir(Path zip) throws IOException {
    Path unzipTo = FragpipeLocations.get().getDirFragpipeRoot();
    ZipUtils.unzipWithSubfolders(zip, unzipTo);
  }

  /**
   * @return Path of the downloaded file
   */
  private static Path downloadToUpdatesDir(String link) throws IOException {
    Path dlDir = FragpipeLocations.get().getOrMakeDirInRoot("updates");
    if (dlDir == null) {
      log.warn("Could not get or make updates dir");
      return null;
    }
    String fn = Seq.of(link.split("/")).findLast().orElseThrow(
        () -> new IllegalStateException("Could not get the last part of download URL"));
    Path dlLocation = dlDir.resolve(fn);
    log.debug("Downloading to file: {}", dlLocation);
    if (!download(link, dlLocation)) {
      log.warn("Download didn't finish: {}", link);
      return null;
    }
    return dlLocation;
  }

  /**
   * @return true when the whole file was written; false when the user cancelled. Without remote
   * services nothing is sent and it throws, naming the edition ({@link UpdateServer#require}). Once
   * {@code dlLocation} is open, a cancelled or failed download deletes it. One that ends before that
   * (nothing sent, an unsuccessful status, a file that cannot be opened) deletes nothing, and a file
   * already at {@code dlLocation} stays as it was.
   */
  public static boolean download(String link, Path dlLocation) throws IOException {
    return download(Network.get(link), link, dlLocation);
  }

  /**
   * {@link #download(String, Path)} given what {@link Network} answered, so the handling of an empty
   * answer is testable in either edition.
   */
  static boolean download(Optional<Network.Reply> answer, String link, Path dlLocation) throws IOException {
    try (Network.Reply response = UpdateServer.require(answer)) {
      final String fn = Seq.of(link.split("/")).findLast().orElseThrow(
          () -> new IllegalStateException("Could not get the last part of download URL"));
      if (!response.isSuccessful()) {
        throw new IllegalStateException("Request unsuccessful: " + link);
      }
      final long totalDlSize = response.contentLength();
      log.debug("Got response, code: {}", response.code());
      log.debug("Start writing to file: {}", dlLocation);
      final boolean isDlSuccess = FileDownload.save(response.body(), Okio.sink(dlLocation), dlLocation,
          () -> new DownloadProgress(link, fn),
          received -> Bus.post(new MessageDlProgress(received, totalDlSize, fn)));
      log.debug(isDlSuccess ? "Download process finished" : "Download cancelled");
      return isDlSuccess;
    }
  }

  public static List<UpdatePackage> checkNewUpdatePackages(Properties props) {
    Map<String, String> updates = Seq.seq(props.stringPropertyNames())
        .filter(prop -> prop.startsWith("update-package."))
        .filter(prop -> !prop.contains(".desc"))
        .toMap(s -> s, s -> props.getProperty(s));

    List<UpdatePackage> toDownload = new ArrayList<>();
    for (Entry<String, String> kv : updates.entrySet()) {
      String propName = kv.getKey();
      String url = kv.getValue();
      String[] split = url.split("/");
      if (split.length < 2) {
        log.warn("Likely error in remote updates file: " + propName);
        continue;
      }
      String fn = split[split.length - 1];
      Path dest = FragpipeLocations.get().getOrMakeDirInRoot("updates");
      if (dest == null) {
        continue;
      }
      Optional<Path> ours = PathUtils
          .findFilesQuietly(dest, path -> path.getFileName().toString().equals(fn)).findAny();
      if (ours.isPresent()) {
        log.debug("We already have file from remote: {}", dest.relativize(ours.get()));
      } else {
        String desc = props.getProperty(propName + ".desc", "");
        Pattern re = Pattern.compile("\\.ver\\[([^],]+?),([^]]*?)]");
        String minVer = "";
        String maxVer = "";
        Matcher m = re.matcher(propName);
        boolean isWithinRange = true;
        final String curVer = Version.version();
        if (m.find()) {
          minVer = m.group(1);
          maxVer = m.group(2);
          // check if current version is within range
          VersionComparator vc = new VersionComparator();
          if (isWithinRange && !StringUtils.isBlank(minVer)) {
            isWithinRange = vc.compare(curVer, minVer) >= 0;
          }
          if (isWithinRange && !StringUtils.isBlank(maxVer)) {
            isWithinRange = vc.compare(curVer, maxVer) <= 0;
          }
        }
        if (isWithinRange) {
          toDownload.add(new UpdatePackage(kv.getValue(), propName, desc, minVer, maxVer));
        } else {
          log.debug("Update package '{}' is out of version range, cur ver '{}'", propName, curVer);
        }
      }
    }
    if (toDownload.isEmpty()) {
      log.debug("No update packages to download");
    } else {
      log.debug("Need to download update packages:\n\t{}", Seq.seq(toDownload).sorted(u -> u.propertyName).toString("\n\t"));
    }
    return toDownload;
  }

  public static void askToDownloadUpdates(Component parent, List<UpdatePackage> updates) {
    if (updates == null || updates.isEmpty()) {
      return;
    }

    updates = filterPreviouslyIgnoredUpdates(updates);
    if (updates.isEmpty()) {
      return;
    }

    final UpdatesForm form = createUpdatesForm(updates);

    int confirmation = JOptionPane.showConfirmDialog(parent, Dialogs.asMessage(form.panel(), true),
        "Updates available", JOptionPane.OK_CANCEL_OPTION);
    if (form.dontShowAgain().isSelected()) {
      addIgnoredUpdates(updates);
    }

    if (JOptionPane.OK_OPTION == confirmation) {
      Bus.post(new MessageUpdatePackagesDownload(updates));
    }
  }

  /** The panel "Updates available" shows, and its check box that ignores these updates from then on. */
  record UpdatesForm(JPanel panel, UiCheck dontShowAgain) {
  }

  /**
   * The form of "Updates available", for a resizable option pane: the question, wrapped at a message's width; under
   * "Updates", a "-" and a line for each of {@code updates} (its description, or its name; a longer one wraps in line
   * after the "-"), in their own scroll pane, capped to the screen's work area, which takes the room the window gains;
   * then the check box.
   */
  static UpdatesForm createUpdatesForm(List<UpdatePackage> updates) {
    final UiCheck check = UiUtils.createUiCheck("Don't show these updates again", false);
    // a "-" and the update's lines after it, both from the top of the row
    final JPanel list = new JPanel(new MigLayout(new LC().insets("0").wrapAfter(2).gridGap("rel", "rel")));
    for (UpdatePackage update : updates) {
      list.add(new JLabel("-"), new CC().alignY("top"));
      list.add(Dialogs.message(update.getDescriptionOrName().replace("\n", "<br>")), new CC().alignY("top"));
    }
    final Insets margin = UIManager.getInsets("TextArea.margin"); // its text placed as a text area's in its scroll pane
    list.setBorder(new EmptyBorder(margin != null ? margin : new Insets(2, 6, 2, 6)));
    list.setOpaque(false);
    final FormGroup g = new FormGroup(1);
    g.span(Dialogs.message(PROGRAM_TITLE + " update packages available, do you want to download and install?<br>"
        + "A restart of " + PROGRAM_TITLE + " might be required for all changes to take effect."), false);
    g.unrel().span(new JLabel("Updates"), false);
    g.spanToBottom(WorkArea.capScroll(new JScrollPane(list)));
    // the check box under the list, which a FormGroup cannot add after the row that takes the height left
    final JPanel p = new JPanel(new MigLayout(new LC().insets("0").fill().wrapAfter(1).hideMode(3), new AC().grow(),
        new AC().grow().gap("unrel")));
    p.setOpaque(false);
    p.add(g, new CC().grow().push());
    p.add(check);
    return new UpdatesForm(p, check);
  }



  private static List<UpdatePackage> filterPreviouslyIgnoredUpdates(List<UpdatePackage> updates) {
    String[] ignored = Fragpipe.propsVar().getProperty(PROP_IGNORE_UPDATES, "").split(";;");
    return Seq.seq(updates)
        .filter(update -> Arrays.stream(ignored).noneMatch(update.propertyName::equals))
        .toList();
  }

  private static void addIgnoredUpdates(List<UpdatePackage> updates) {
    String s = Seq.of(Fragpipe.propsVar().getProperty(PROP_IGNORE_UPDATES, "").split(";;"))
        .append(updates.stream().map(u -> u.propertyName))
        .filter(StringUtils::isNotBlank)
        .distinct().toString(";;");
    Fragpipe.propsVarSet(PROP_IGNORE_UPDATES, s);
  }
}
