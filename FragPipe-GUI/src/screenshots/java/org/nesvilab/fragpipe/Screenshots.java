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

import java.awt.Component;
import java.awt.Container;
import java.awt.Dialog;
import java.awt.Dimension;
import java.awt.GraphicsConfiguration;
import java.awt.Window;
import java.awt.image.BufferedImage;
import java.io.IOException;
import java.io.PrintWriter;
import java.io.UncheckedIOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.time.LocalTime;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.Iterator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.Callable;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.Predicate;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import javax.imageio.ImageIO;
import javax.imageio.ImageReader;
import javax.imageio.stream.ImageInputStream;
import javax.swing.AbstractButton;
import javax.swing.ButtonGroup;
import javax.swing.ButtonModel;
import javax.swing.DefaultButtonModel;
import javax.swing.JComboBox;
import javax.swing.JFrame;
import javax.swing.JLabel;
import javax.swing.JOptionPane;
import javax.swing.JTabbedPane;
import javax.swing.SwingUtilities;
import javax.swing.Timer;
import javax.swing.text.JTextComponent;
import org.nesvilab.fragpipe.ScreenshotWindow.Screen;
import org.nesvilab.fragpipe.ScreenshotWindow.Shot;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.utils.CacheUtils;

/**
 * Renders every main tab and sub-tab of FragPipe's GUI to PNG files, and then its dialogs ({@link DialogShots}), for
 * comparing layouts before and after a change. {@code gradlew screenshots} runs it, and build.gradle lists its options.
 * It is a developer tool, which no package holds.
 *
 * <p>It starts FragPipe as a user does ({@link FragPipeMain#main}), with no UI cache, so the window opens on the
 * startup workflow, Basic-Search. It selects each main tab, each sub-tab of the Quant and Special Reports tabs, and
 * each of the {@link #VARIANTS}, which it puts back after their pictures. For each screen it lays out the window off
 * screen as a window maximized on that screen ({@link ScreenshotWindow}), so a screen larger than this computer's
 * renders as well. The pictures go in a folder per screen, {@code <W>x<H>}:
 * <ul>
 *   <li>{@code NN-<tab>[-<sub-tab>].png}: the window as the user sees it, title bar and tab headers included;</li>
 *   <li>{@code NN-<tab>[-<sub-tab>]-full.png}: the whole page of the tab, at the width it has in that window;</li>
 *   <li>{@code NN-<tab>[-<sub-tab>]-variant-<variant>.png} and its {@code -full.png}: a variant;</li>
 *   <li>{@code metrics.tsv}: for each picture of the window, the sizes of its page, how far the page overflows the
 *   window, the widths {@link MainWindowWidth} works out, and the page's controls
 *   ({@link ScreenshotWindow#COLUMNS});</li>
 *   <li>{@code dialogs/NN-<id>[-<state>].png} and {@code dialogs-metrics.tsv}: each dialog, built but never shown,
 *   and its sizes against the screen and its labels and controls ({@link DialogShots#COLUMNS}).</li>
 * </ul>
 * {@code events.log}, beside the folders, lists what was done, and the dialogs FragPipe opened, which are closed as
 * they open.
 *
 * <p>The user's FragPipe is left alone. FragPipe keeps its UI cache, run queue and stored workflows in a folder under
 * {@code java.io.tmpdir} ({@code XDG_CONFIG_HOME} on Linux), which the build points into the output folder, as it
 * points the tools' {@code TEMP}; this refuses to run when that folder is elsewhere. FragPipe's own JVM makes no
 * network calls ({@link NetworkFlags}). The tools FragPipe asks for their versions at every start run as they always
 * do: on Windows, {@code SkylineDailyRunner --version} starts the installed Skyline-daily. This ends with
 * {@link Runtime#halt}, so that FragPipe does not save its cache on exit. It deletes only in an output folder that
 * holds {@value #MARKER}, which the build writes there once it has checked that the folder was new, empty or made by
 * an earlier run. It exits with 1 when a picture is missing, blank or not as large as it should be, a variant or a
 * dialog cannot be built, or the startup workflow is not Basic-Search, and with 2 when it cannot run.
 *
 * <p>System properties, which build.gradle sets: {@code screenshots.dir}, the output folder;
 * {@code screenshots.sizes}, the screens ({@code 1280x720,1920x1080}); {@code screenshots.taskbar}, the pixels the
 * taskbar takes from each screen's height.
 */
public final class Screenshots {

  /**
   * Views that show what the tabs as loaded do not: the controls to turn on, by name (their keys in workflows and in
   * the UI cache), and the end of the file name. The view is the tab and sub-tab that hold the first control.
   */
  private static final List<Variant> VARIANTS = List.of(
      new Variant("prediction-server", List.of("fragpipe-config.use-prediction-server")),
      new Variant("all-steps", List.of("speclibgen.run-speclibgen", "transfer-learning.run-transfer-learning",
          "pred-spec-lib.run-pred-spec-lib")),
      new Variant("diann", List.of("diann.run-diann")));
  /** How long the window has to show before its startup checks, run as processes, are waited for. */
  private static final long START_MS = 3000;
  /** How long a selection gets for what it sets off before the processes it started are waited for. */
  private static final long SETTLE_MS = 500;
  private static final Pattern SIZE = Pattern.compile("(\\d+)x(\\d+)");
  /** The file in the output folder that says the build checked it may be emptied. */
  static final String MARKER = ".fragpipe-screenshots";
  /** The workflow FragPipe loads at startup with no UI cache, which every picture shows. */
  private static final String WORKFLOW = "Basic-Search";

  /** Controls to turn on, by name, for the view {@code NN-...-variant-<suffix>}. */
  private record Variant(String suffix, List<String> names) {
  }

  /** A view: its file name, without {@code .png}, and the titles of its tab and sub-tab ("" for none). */
  private record View(String file, String tab, String subTab) {
  }

  private final Path out;
  private final List<Screen> screens;
  private final PrintWriter events;
  private final Map<Screen, List<String>> metrics = new LinkedHashMap<>();
  private final List<String> problems = new ArrayList<>();
  private final AtomicInteger dialogs = new AtomicInteger();
  /** The processes this JVM had before FragPipe started. */
  private final Set<Long> ownProcesses = ProcessHandle.current().children().map(ProcessHandle::pid)
      .collect(Collectors.toSet());
  private int views;
  private int images;
  private JFrame frame;
  private JTabbedPane tabs;
  private ScreenshotWindow window;

  public static void main(String[] args) {
    int code = 2;
    try {
      code = new Screenshots().run();
    } catch (Throwable t) {
      System.err.println("[screenshots] failed:");
      t.printStackTrace();
    } finally {
      System.out.flush();
      System.err.flush();
      Runtime.getRuntime().halt(code); // no window listener runs, so FragPipe saves no cache
    }
  }

  private Screenshots() throws IOException {
    final String dir = System.getProperty("screenshots.dir", "");
    if (dir.isBlank()) {
      throw new IllegalArgumentException("Set screenshots.dir, or run gradlew screenshots");
    }
    out = Paths.get(dir).toAbsolutePath().normalize();
    final int taskbar = Integer.parseInt(System.getProperty("screenshots.taskbar", "48").trim());
    screens = new ArrayList<>();
    for (String size : System.getProperty("screenshots.sizes", "1280x720,1920x1080").split(",")) {
      final Matcher m = SIZE.matcher(size.trim().toLowerCase(Locale.ROOT));
      if (!m.matches()) {
        throw new IllegalArgumentException("Not a screen size <width>x<height>: '" + size + "'");
      }
      screens.add(new Screen(Integer.parseInt(m.group(1)), Integer.parseInt(m.group(2)), taskbar));
    }
    if (!Files.isRegularFile(out.resolve(MARKER))) {
      throw new IllegalStateException("No " + MARKER + " in " + out + ": run gradlew screenshots, which checks that "
          + "the folder holds no files of its own before this deletes its <W>x<H> folders");
    }
    for (Screen screen : screens) {
      final Path folder = out.resolve(screen.folder());
      deleteTree(folder); // no picture of an earlier run is left
      Files.createDirectories(folder);
      metrics.put(screen, new ArrayList<>());
    }
    events = new PrintWriter(Files.newBufferedWriter(out.resolve("events.log"), StandardCharsets.UTF_8), true);
  }

  private int run() throws Exception {
    final long start = System.currentTimeMillis();
    event("screens: " + screens.stream().map(s -> s.folder() + " (taskbar " + s.taskbar() + " px)")
        .collect(Collectors.joining(", ")) + "; output: " + out);
    checkIsolated();
    NetworkFlags.ENABLE_NETWORK = false; // no remote properties, no update checks
    SwingUtilities.invokeAndWait(() -> new Timer(150, e -> closeDialogs()).start());

    FragPipeMain.main(new String[0]); // returns once the loader has handed over to the EDT
    final Fragpipe fp = waitForMainWindow();
    frame = fp.toJFrame();
    tabs = fp.tabs;
    window = new ScreenshotWindow(frame, tabs);
    event("main window showing after " + (System.currentTimeMillis() - start) + " ms");
    Thread.sleep(START_MS);
    waitForProcesses(1500, 60_000);
    drain();
    final String workflow = edt(() -> {
      final GraphicsConfiguration gc = frame.getGraphicsConfiguration();
      final String w = selectedWorkflow();
      event("this computer's screen: " + gc.getBounds().width + "x" + gc.getBounds().height + " at scale "
          + gc.getDefaultTransform().getScaleX() + "; FragPipe's window: " + frame.getWidth() + "x" + frame.getHeight()
          + "; workflow: " + w);
      return w;
    });
    if (!WORKFLOW.equals(workflow)) {
      problem("FragPipe started with the workflow " + workflow + ", not " + WORKFLOW);
    }

    final int count = edt(tabs::getTabCount);
    for (int i = 0; i < count; i++) {
      final int index = i;
      final String title = edt(() -> plain(tabs.getTitleAt(index)));
      edt(() -> {
        tabs.setSelectedIndex(index);
        return null;
      });
      settle();
      final List<JTabbedPane> strips = edt(() -> subTabs(tabs.getComponentAt(index)));
      if (strips.isEmpty()) {
        capture(fileName(index, title, null), title, "", "");
      }
      for (JTabbedPane strip : strips) {
        final int selected = edt(strip::getSelectedIndex);
        final int subCount = edt(strip::getTabCount);
        for (int j = 0; j < subCount; j++) {
          final int sub = j;
          final String subTitle = edt(() -> {
            strip.setSelectedIndex(sub);
            return plain(strip.getTitleAt(sub));
          });
          settle();
          capture(fileName(index, title, subTitle), title, subTitle, "");
        }
        edt(() -> {
          strip.setSelectedIndex(selected);
          return null;
        });
        settle();
      }
    }
    for (Variant variant : VARIANTS) {
      captureVariant(variant);
    }

    final List<String> header = new ArrayList<>(List.of("file", "tab", "sub_tab", "variant"));
    header.addAll(ScreenshotWindow.COLUMNS);
    for (Map.Entry<Screen, List<String>> e : metrics.entrySet()) {
      final List<String> lines = new ArrayList<>();
      lines.add(String.join("\t", header));
      lines.addAll(e.getValue());
      Files.write(out.resolve(e.getKey().folder()).resolve("metrics.tsv"), lines, StandardCharsets.UTF_8);
    }
    new DialogShots(out, screens, WORKFLOW, this::event, this::problem, this::write).run();
    event(views + " views, " + images + " pictures in " + out + " in "
        + (System.currentTimeMillis() - start) / 1000 + " s; " + dialogs.get() + " dialogs closed"
        + (dialogs.get() > 0 ? " (events.log has what they said)" : ""));
    for (String problem : problems) {
      event("PROBLEM " + problem);
    }
    return problems.isEmpty() ? 0 : 1;
  }

  /**
   * Fails unless FragPipe keeps its UI cache, run queue and stored workflows ({@link CacheUtils#getSystemTempDir()})
   * and finds its built-in workflows in folders the build set up for this run.
   */
  private void checkIsolated() {
    final Path temp = CacheUtils.getSystemTempDir().toAbsolutePath().normalize();
    if (!temp.startsWith(out)) {
      throw new IllegalStateException("FragPipe would keep its UI cache in " + temp + ", outside " + out
          + ". gradlew screenshots points java.io.tmpdir (XDG_CONFIG_HOME on Linux) into the output folder.");
    }
    final Path workflows = FragpipeLocations.get().getDirWorkflows().toAbsolutePath().normalize();
    if (!Files.isRegularFile(workflows.resolve("Basic-Search.workflow"))) {
      throw new IllegalStateException("No built-in workflows in " + workflows
          + ". gradlew screenshots puts them there (screenshotsWorkflows).");
    }
    event("UI cache in " + temp + "; workflows from " + workflows + "; tools from "
        + FragpipeLocations.get().getDirTools());
  }

  private static Fragpipe waitForMainWindow() throws Exception {
    final long end = System.currentTimeMillis() + 180_000;
    while (System.currentTimeMillis() < end) {
      final Fragpipe fp = Bus.getStickyEvent(Fragpipe.class);
      if (fp != null && fp.toJFrame() != null && fp.toJFrame().isShowing()) {
        edt(() -> null); // what showed the window has finished: its size is set
        return fp;
      }
      Thread.sleep(250);
    }
    throw new IllegalStateException("FragPipe's main window did not show within 3 minutes");
  }

  /**
   * Takes the pictures of the variant: selects the tab and sub-tab of its first control, turns its controls on, and
   * then back to what they were.
   */
  private void captureVariant(Variant variant) throws Exception {
    final List<AbstractButton> buttons = new ArrayList<>();
    for (String name : variant.names()) {
      final AbstractButton b = edt(() -> findButton(tabs, name));
      if (b == null) {
        problem("variant " + variant.suffix() + ": no control named " + name);
        return;
      }
      buttons.add(b);
    }
    final View view = edt(() -> select(buttons.get(0)));
    settle();
    final List<Runnable> undo = edt(() -> {
      final List<Runnable> u = new ArrayList<>();
      for (AbstractButton b : buttons) {
        u.add(turnOn(b));
      }
      return u;
    });
    settle();
    capture(view.file() + "-variant-" + variant.suffix(), view.tab(), view.subTab(), variant.suffix());
    edt(() -> {
      for (int i = undo.size() - 1; i >= 0; i--) {
        undo.get(i).run();
      }
      return null;
    });
    settle();
  }

  /** Selects the tab, and the sub-tab, that hold {@code c}, and returns that view. */
  private View select(Component c) {
    JTabbedPane strip = null;
    for (Component child = c; child.getParent() != null; child = child.getParent()) {
      if (child.getParent() instanceof JTabbedPane) {
        final JTabbedPane pane = (JTabbedPane) child.getParent();
        pane.setSelectedComponent(child);
        if (pane != tabs && strip == null) {
          strip = pane;
        }
      }
    }
    final int index = tabs.getSelectedIndex();
    final String title = plain(tabs.getTitleAt(index));
    final String subTitle = strip == null ? null : plain(strip.getTitleAt(strip.getSelectedIndex()));
    return new View(fileName(index, title, subTitle), title, subTitle == null ? "" : subTitle);
  }

  /** Turns {@code b} on, and returns what turns it back: for a radio button, what its group had selected before. */
  private Runnable turnOn(AbstractButton b) {
    final ButtonModel model = b.getModel();
    final ButtonGroup group = model instanceof DefaultButtonModel ? ((DefaultButtonModel) model).getGroup() : null;
    final Runnable undo;
    if (group != null) {
      final ButtonModel before = group.getSelection();
      undo = () -> {
        if (before != null) {
          group.setSelected(before, true);
        } else {
          group.clearSelection();
        }
      };
    } else {
      final boolean before = b.isSelected();
      undo = () -> b.setSelected(before);
    }
    event("variant: turning on " + b.getName() + (b.isEnabled() ? "" : " (disabled)") + ", which was "
        + (b.isSelected() ? "on" : "off"));
    b.setSelected(true);
    return undo;
  }

  private void capture(String name, String tab, String subTab, String variant) throws Exception {
    final List<String> hidden = new ArrayList<>();
    final List<Shot> shots = edt(() -> window.capture(screens, hidden));
    if (!hidden.isEmpty()) {
      event(name + ": hid while painting: " + String.join("; ", hidden));
    }
    final List<String> sizes = new ArrayList<>();
    for (Shot shot : shots) {
      final Path folder = out.resolve(shot.screen().folder());
      final String where = shot.screen().folder() + "/" + name;
      write(shot.window(), folder.resolve(name + ".png"), shot.windowSize(), where);
      write(shot.page(), folder.resolve(name + "-full.png"),
          new Dimension(shot.page().getWidth(), shot.page().getHeight()), where + "-full");
      metrics.get(shot.screen()).add(String.join("\t", name, tab, subTab, variant) + "\t"
          + String.join("\t", shot.metrics()));
      for (String problem : shot.problems()) {
        problem(where + ": " + problem);
      }
      sizes.add(shot.screen().folder() + " page " + shot.page().getWidth() + "x" + shot.page().getHeight());
    }
    views++;
    event(name + ": " + String.join(", ", sizes));
  }

  /** Writes {@code image} as a PNG file, and checks that the file is {@code expected} large. */
  private void write(BufferedImage image, Path file, Dimension expected, String what) throws IOException {
    if (!ImageIO.write(image, "png", file.toFile())) {
      throw new IOException("No PNG writer");
    }
    final Dimension written;
    try (ImageInputStream in = ImageIO.createImageInputStream(file.toFile())) {
      final Iterator<ImageReader> readers = ImageIO.getImageReaders(in);
      if (!readers.hasNext()) {
        throw new IOException("Not a readable PNG file: " + file);
      }
      final ImageReader reader = readers.next();
      try {
        reader.setInput(in);
        written = new Dimension(reader.getWidth(0), reader.getHeight(0));
      } finally {
        reader.dispose();
      }
    }
    if (!written.equals(expected)) {
      problem(what + ".png is " + written.width + "x" + written.height + ", not " + expected.width + "x"
          + expected.height);
    }
    images++;
  }

  /**
   * Waits for what a selection set off: the passes FragPipe defers to the EDT, and the processes it starts to check
   * something, such as a tool's version.
   */
  private void settle() throws Exception {
    Thread.sleep(SETTLE_MS);
    drain();
    waitForProcesses(300, 5000);
    drain();
  }

  /** Runs what is queued on the EDT, and what that queues, then lays out the window. */
  private void drain() throws Exception {
    for (int i = 0; i < 4; i++) {
      edt(() -> null);
    }
    edt(() -> {
      frame.validate();
      return null;
    });
  }

  /**
   * Waits until no process FragPipe started has run for {@code quietMs}, for {@code maxMs} at most. The processes this
   * JVM had before FragPipe started, such as the console host Windows gives it, are not FragPipe's.
   */
  private void waitForProcesses(long quietMs, long maxMs) throws InterruptedException {
    final long startMs = System.currentTimeMillis();
    long quietSince = startMs;
    while (System.currentTimeMillis() - startMs < maxMs) {
      final long now = System.currentTimeMillis();
      if (fragpipeProcesses().findAny().isPresent()) {
        quietSince = now;
      } else if (now - quietSince >= quietMs) {
        return;
      }
      Thread.sleep(100);
    }
    event("still running after " + maxMs + " ms: " + fragpipeProcesses()
        .map(p -> p.info().command().orElse(String.valueOf(p.pid()))).collect(Collectors.joining(", ")));
  }

  private Stream<ProcessHandle> fragpipeProcesses() {
    return ProcessHandle.current().children().filter(p -> p.isAlive() && !ownProcesses.contains(p.pid()));
  }

  /** Closes the dialogs FragPipe opens, as their close button does, and logs what they say. Runs on the EDT. */
  private void closeDialogs() {
    for (Window w : Window.getWindows()) {
      if (w instanceof Dialog && w.isShowing()) {
        final Dialog d = (Dialog) w;
        dialogs.incrementAndGet();
        event("closed a dialog, '" + d.getTitle() + "': " + abbreviate(texts(d), 2000));
        final JOptionPane pane = find(d, JOptionPane.class, p -> true);
        if (pane != null) {
          pane.setValue(JOptionPane.CLOSED_OPTION);
        }
        d.setVisible(false);
        d.dispose();
      }
    }
  }

  /** The visible tabbed panes in {@code c}, the outermost only: the strips of sub-tabs. */
  private static List<JTabbedPane> subTabs(Component c) {
    final List<JTabbedPane> found = new ArrayList<>();
    if (c.isVisible() && c instanceof JTabbedPane) {
      found.add((JTabbedPane) c);
    } else if (c.isVisible() && c instanceof Container) {
      for (Component child : ((Container) c).getComponents()) {
        found.addAll(subTabs(child));
      }
    }
    return found;
  }

  private static AbstractButton findButton(Component c, String name) {
    return find(c, AbstractButton.class, b -> name.equals(b.getName()));
  }

  /** The first {@code type} in {@code c}, {@code c} included, that {@code test} accepts, or null. */
  private static <T> T find(Component c, Class<T> type, Predicate<T> test) {
    if (type.isInstance(c) && test.test(type.cast(c))) {
      return type.cast(c);
    }
    if (c instanceof Container) {
      for (Component child : ((Container) c).getComponents()) {
        final T found = find(child, type, test);
        if (found != null) {
          return found;
        }
      }
    }
    return null;
  }

  /** The workflow the Workflow tab's list shows, found by its name as the variants' controls are. Call on the EDT. */
  private String selectedWorkflow() {
    final JComboBox<?> combo = find(tabs, JComboBox.class,
        c -> c.getName() != null && c.getName().contains("workflow-option"));
    return combo == null ? "unknown (no list named workflow-option)" : String.valueOf(combo.getSelectedItem());
  }

  /** {@code NN-<tab>[-<sub-tab>]}: the main tab's number, from 01, and the titles in lower case, words joined by -. */
  private static String fileName(int index, String title, String subTitle) {
    return String.format(Locale.ROOT, "%02d-%s", index + 1, slug(title))
        + (subTitle == null ? "" : "-" + slug(subTitle));
  }

  /** The text of {@code c} and what it holds: labels, text and buttons, for the log. */
  static String texts(Component c) {
    final StringBuilder sb = new StringBuilder();
    collectTexts(c, sb);
    return plain(sb.toString());
  }

  private static void collectTexts(Component c, StringBuilder sb) {
    if (c instanceof JLabel) {
      sb.append(((JLabel) c).getText()).append(" | ");
    } else if (c instanceof JTextComponent) {
      sb.append(((JTextComponent) c).getText()).append(" | ");
    } else if (c instanceof AbstractButton) {
      sb.append('[').append(((AbstractButton) c).getText()).append("] ");
    }
    if (c instanceof Container) {
      for (Component child : ((Container) c).getComponents()) {
        collectTexts(child, sb);
      }
    }
  }

  /** {@code html} as plain text on one line. */
  static String plain(String html) {
    return html == null ? "" : html.replaceAll("(?i)<br\\s*/?>", " ").replaceAll("<[^>]*>", " ")
        .replace("&nbsp;", " ").replaceAll("\\s+", " ").trim();
  }

  private static String slug(String s) {
    return plain(s).toLowerCase(Locale.ROOT).replaceAll("[^a-z0-9]+", "-").replaceAll("^-|-$", "");
  }

  static String abbreviate(String s, int max) {
    return s.length() <= max ? s : s.substring(0, max) + "...";
  }

  private void problem(String s) {
    synchronized (problems) {
      problems.add(s);
    }
  }

  private synchronized void event(String s) {
    final String line = LocalTime.now().withNano(0) + " " + s;
    System.out.println("[screenshots] " + line);
    events.println(line);
  }

  private static void deleteTree(Path dir) throws IOException {
    if (!Files.exists(dir)) {
      return;
    }
    try (Stream<Path> walk = Files.walk(dir)) {
      for (Path p : walk.sorted(Comparator.reverseOrder()).collect(Collectors.toList())) {
        Files.delete(p);
      }
    } catch (UncheckedIOException e) {
      throw e.getCause();
    }
  }

  /** Runs {@code c} on the EDT and returns what it returns. */
  static <T> T edt(Callable<T> c) throws Exception {
    final AtomicReference<T> result = new AtomicReference<>();
    final AtomicReference<Exception> thrown = new AtomicReference<>();
    SwingUtilities.invokeAndWait(() -> {
      try {
        result.set(c.call());
      } catch (Exception e) {
        thrown.set(e);
      }
    });
    if (thrown.get() != null) {
      throw thrown.get();
    }
    return result.get();
  }
}
