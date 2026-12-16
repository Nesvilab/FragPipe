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

import static org.nesvilab.fragpipe.Fragpipe.fe;
import static org.nesvilab.fragpipe.Fragpipe.headless;
import static org.nesvilab.fragpipe.Version.version;
import static org.nesvilab.utils.OsUtils.isWindows;

import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.PlatformBinary;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.Notifications;
import org.nesvilab.fragpipe.exceptions.ValidationException;
import org.nesvilab.fragpipe.messages.MessageBalloon;
import org.nesvilab.fragpipe.messages.MessageClearCache;
import org.nesvilab.fragpipe.messages.MessageDiaTracerNewBin;
import org.nesvilab.fragpipe.messages.MessageFragCastNewBin;
import org.nesvilab.fragpipe.messages.MessageFragDiaNewBin;
import org.nesvilab.fragpipe.messages.MessageFragNovoNewBin;
import org.nesvilab.fragpipe.messages.MessageIonQuantNewBin;
import org.nesvilab.fragpipe.messages.MessageMsfraggerNewBin;
import org.nesvilab.fragpipe.messages.MessageShowAboutDialog;
import org.nesvilab.fragpipe.messages.MessageUiRevalidate;
import org.nesvilab.fragpipe.messages.NoteConfigDiaTracer;
import org.nesvilab.fragpipe.messages.NoteConfigFragCast;
import org.nesvilab.fragpipe.messages.NoteConfigFragDia;
import org.nesvilab.fragpipe.messages.NoteConfigFragNovo;
import org.nesvilab.fragpipe.messages.NoteConfigIonQuant;
import org.nesvilab.fragpipe.messages.NoteConfigMsfragger;
import org.nesvilab.fragpipe.messages.NoteFragpipeUpdate;
import org.nesvilab.fragpipe.messages.ToolVersionInfo;
import org.nesvilab.fragpipe.params.ThisAppProps;
import org.nesvilab.fragpipe.theme.FragPipeTheme;
import org.nesvilab.fragpipe.tools.denovo.FragNovoLocal;
import org.nesvilab.fragpipe.tools.diatracer.DiaTracer;
import org.nesvilab.fragpipe.tools.fragcast.FragCast;
import org.nesvilab.fragpipe.tools.fragdia.FragDia;
import org.nesvilab.fragpipe.tools.fragger.Msfragger;
import org.nesvilab.fragpipe.tools.fragger.Msfragger.Version;
import org.nesvilab.fragpipe.tools.ionquant.IonQuant;
import org.nesvilab.fragpipe.tools.transferlearning.PredictionServerPanel;
import org.nesvilab.utils.OsUtils;
import org.nesvilab.utils.PathUtils;
import org.nesvilab.utils.StringUtils;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.FieldWidth;
import org.nesvilab.utils.swing.FileChooserUtils;
import org.nesvilab.utils.swing.FileChooserUtils.FcMode;
import org.nesvilab.utils.swing.FormEntry;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.HtmlStyledJEditorPane;
import org.nesvilab.utils.swing.JPanelWithEnablement;
import org.nesvilab.utils.swing.MigUtils;
import org.nesvilab.utils.swing.TextConsole;
import org.nesvilab.utils.swing.UiText;
import org.nesvilab.utils.swing.UiUtils;
import org.nesvilab.utils.swing.WrapLayout;
import org.nesvilab.utils.swing.WrappingLabel;
import java.awt.Color;
import java.awt.Component;
import java.awt.Container;
import java.awt.Desktop;
import java.awt.Font;
import java.awt.Insets;
import java.awt.event.ComponentAdapter;
import java.awt.event.ComponentEvent;
import java.awt.image.BufferedImage;
import java.io.IOException;
import java.nio.file.FileSystem;
import java.nio.file.FileSystems;
import java.nio.file.FileVisitResult;
import java.nio.file.Files;
import java.nio.file.InvalidPathException;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.nio.file.SimpleFileVisitor;
import java.nio.file.attribute.BasicFileAttributes;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.Comparator;
import java.util.EnumMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Properties;
import java.util.function.Predicate;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Stream;
import javax.imageio.ImageIO;
import javax.swing.ImageIcon;
import javax.swing.JButton;
import javax.swing.JFileChooser;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JSeparator;
import javax.swing.JTextField;
import javax.swing.SwingUtilities;
import net.miginfocom.layout.AC;
import net.miginfocom.layout.CC;
import net.miginfocom.layout.LC;
import net.miginfocom.swing.MigLayout;
import org.apache.commons.lang3.exception.ExceptionUtils;
import org.apache.maven.artifact.versioning.DefaultArtifactVersion;
import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.ThreadMode;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class TabConfig extends JPanelWithEnablement {

  private static final Logger log = LoggerFactory.getLogger(TabConfig.class);
  // 4.5-rc22: mass offsets only as mass_offsets_detailed, which is all FragPipe writes
  static final DefaultArtifactVersion msfraggerMinVersion = new DefaultArtifactVersion("4.5");
  static final DefaultArtifactVersion ionquantMinVersion = new DefaultArtifactVersion("1.17.3");
  static final DefaultArtifactVersion diatracerMinVersion = new DefaultArtifactVersion("3.1.5");

  private static final MigUtils mu = MigUtils.get();

  public static final String TAB_NAME = "Config";

  public UiText uiTextToolsFolder;
  /** The engines' tiles, in the order of {@link ConfigEngine}. */
  private final Map<ConfigEngine, EngineTile> tiles = new EnumMap<>(ConfigEngine.class);
  /** At the right of the Engines section's title: how many engines are usable, and their license. */
  private JLabel enginesSummary;
  private PredictionServerPanel panelPredictionServer;
  /** Under the version in the header: the FragPipe update, with its download link. Hidden without one. */
  private JPanel panelUpdate;
  private JLabel labelUpdate;
  private LinkLabel linkDownload;
  /** Under the update: the announcement that came with the FragPipe properties. Hidden without one. */
  private HtmlStyledJEditorPane epAnnouncement;
  /** The "Academic license" link of the About section, shown while an engine reports the academic license. */
  private LinkLabel linkAcademicLicense;

  /** The setup tutorial, unless the FragPipe properties name another page. */
  static final String URL_SETUP_TUTORIAL = "https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html";
  static final String URL_ALL_DOCS = "https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html";
  static final String URL_COMMUNITY_SUPPORT = "https://github.com/Nesvilab/FragPipe/issues";
  /** The academic license of MSFragger, IonQuant, diaTracer and the other engines, in the installation's folder. */
  static final String ACADEMIC_LICENSE_FILE = "license-texts/LicenseRef-MSFragger-Suite-Academic.txt";

  /**
   * The other tools FragPipe runs, in the Supporting tools section in this order, each with the address of its docs, or
   * null for one with no public page, which the section names without a link.
   */
  static final Map<String, String> SUPPORTING_TOOLS = supportingTools();

  public static final String TIP_MSFRAGGER_BIN = "tip.msfragger.bin";
  public static final String TIP_IONQUANT_BIN = "tip.ionquant.bin";
  public static final String TIP_DIATRACER_BIN = "tip.diatracer.bin";
  public static final String TIP_FRAGDIA_BIN = "tip.fragdia.bin";
  public static final String TIP_FRAGNOVO_BIN = "tip.fragnovo.bin";
  public static final String TIP_FRAGCAST_BIN = "tip.fragcast.bin";
  private static final String TIP_FRAGPIPE_UPDATE = "tip.fragpipe.update";
  public static final String TAB_PREFIX = "fragpipe-config.";

  private static final Pattern msfraggerRegex = Pattern.compile("msfragger-(.*)\\.jar", Pattern.CASE_INSENSITIVE);
  private static final Pattern ionquantRegex = Pattern.compile("ionquant-(.*)\\.jar", Pattern.CASE_INSENSITIVE);
  private static final Pattern diatracerRegex = Pattern.compile("diatracer-(.*)\\.jar", Pattern.CASE_INSENSITIVE);
  /**
   * MSFragger's jar in its folder ({@link #engineFolder}): MSFragger-[Commercial-]&lt;version&gt;.jar, the
   * version starting with numbers. Group 1 is "Commercial-" for the commercial build, group 2 the version.
   */
  static final Pattern MSFRAGGER_JAR =
      Pattern.compile("MSFragger-(Commercial-)?(\\d+(?:\\.\\d+)+[\\w.-]*)\\.jar", Pattern.CASE_INSENSITIVE);
  /** IonQuant's jar in its folder: IonQuant-[Commercial-]&lt;version&gt;.jar, grouped as {@link #MSFRAGGER_JAR}. */
  static final Pattern IONQUANT_JAR =
      Pattern.compile("IonQuant-(Commercial-)?(\\d+(?:\\.\\d+)+[\\w.-]*)\\.jar", Pattern.CASE_INSENSITIVE);
  /**
   * The native diaTracer in its folder: diaTracer-[Commercial-]&lt;version&gt;[.exe], the version starting
   * with numbers (3.1.0, 3.2.0-rc1), grouped as {@link #MSFRAGGER_JAR}. The release zips put license files next to
   * the binary (LICENSE-ACADEMIC.pdf, and diaTracer-3RD-PARTY-LICENSES.txt in older releases), which this must not
   * match.
   */
  static final Pattern DIATRACER_BIN =
      Pattern.compile("diaTracer-(Commercial-)?(\\d+(?:\\.\\d+)+[\\w-]*)(?:\\.exe)?", Pattern.CASE_INSENSITIVE);

  private final TextConsole console;
  /** The edition the tab is built for: {@link Edition#CURRENT}, unless a test names another. */
  private final Edition edition;
  /**
   * {@link ToolsFolder#installation()}: the default tools folder, and the only one an edition that
   * locks it shows in the GUI.
   */
  private final String installationToolsFolder;

  public TabConfig(TextConsole console) {
    this(console, Edition.CURRENT);
  }

  TabConfig(TextConsole console, Edition edition) {
    this.console = console;
    this.edition = Objects.requireNonNull(edition, "edition must not be null");
    this.installationToolsFolder = ToolsFolder.installation();
    init();
    initMore();
  }

  /**
   * The folder of the engine {@code name} (msfragger, ionquant or diatracer) in the tools folder
   * {@code tools}: {@code engines/<name>}, where its FragPipe-tools release zip is unpacked.
   */
  static Path engineFolder(String tools, String name) {
    return Paths.get(tools.trim(), "engines", name).toAbsolutePath().normalize();
  }

  /** MSFragger in {@code tools}, by {@link #findEngine}; "" when there is none. */
  static String getMsfraggerJar(String tools) {
    return findEngine(tools, "msfragger", MSFRAGGER_JAR, name -> true);
  }

  /** IonQuant in {@code tools}, by {@link #findEngine}; "" when there is none. */
  static String getIonQuantJar(String tools) {
    return findEngine(tools, "ionquant", IONQUANT_JAR, name -> true);
  }

  /** The native diaTracer in {@code tools} for this computer, by {@link #getDiaTracerRustBin(String, boolean)}. */
  private static String getDiaTracerRustBin(String tools) {
    return getDiaTracerRustBin(tools, OsUtils.isWindows());
  }

  /**
   * The native diaTracer in {@code tools} for Windows ({@code win}: the .exe) or Linux (the name
   * without it), by {@link #findEngine}; "" when there is none. The authoritative version is still
   * read from {@code -V} later (see {@link org.nesvilab.fragpipe.tools.diatracer.DiaTracer#getRustVersion}).
   */
  static String getDiaTracerRustBin(String tools, boolean win) {
    return findEngine(tools, "diatracer", DIATRACER_BIN, name -> win == name.toLowerCase(Locale.ROOT).endsWith(".exe"));
  }

  /**
   * The file of the engine {@code name} in its folder ({@link #engineFolder}), whose name matches
   * {@code pattern} (grouped as {@link #MSFRAGGER_JAR}) and passes {@code accept}, or "" when the
   * folder holds none. Only the engine's own folder is searched, not the folders below it. The highest
   * version wins; of one version, the commercial build. A pure lookup on purpose: it must not touch
   * {@link #uiTextToolsFolder}.
   */
  private static String findEngine(String tools, String name, Pattern pattern, Predicate<String> accept) {
    if (tools == null || tools.trim().isEmpty()) {
      return "";
    }
    final Path dir;
    try {
      dir = engineFolder(tools, name);
    } catch (InvalidPathException e) {
      return "";
    }
    if (!Files.isDirectory(dir)) {
      return "";
    }
    final Comparator<Matcher> byVersion = Comparator
        .comparing((Matcher m) -> new DefaultArtifactVersion(m.group(2)))
        .thenComparing(m -> m.group(1) != null);
    Path best = null;
    Matcher bestMatch = null;
    try (Stream<Path> files = Files.list(dir)) {
      for (Path p : (Iterable<Path>) files::iterator) {
        final String fn = p.getFileName().toString();
        final Matcher m = pattern.matcher(fn);
        if (m.matches() && accept.test(fn) && Files.isRegularFile(p)
            && (bestMatch == null || byVersion.compare(m, bestMatch) > 0)) {
          best = p;
          bestMatch = m;
        }
      }
    } catch (IOException e) {
      // Logged at ERROR because the console shows nothing below it, and an unreadable folder here
      // otherwise surfaces only as "no MSFragger was found".
      log.error("Error listing {}", dir, e);
      return "";
    }
    return best == null ? "" : best.toAbsolutePath().normalize().toString();
  }

  private void initMore() {
    Bus.register(this);
    Bus.postSticky(this);
  }

  /**
   * The page, top to bottom: the header (the logo, the title and the version, Credits at the right); the Engines
   * section; the Supporting tools section; the prediction server's checkbox, where there is a server; the System
   * information and cache section; the links to the setup help and to all the docs; and About FragPipe.
   */
  private void init() {
    setLayout(FormLayouts.page());
    add(createPanelHeader());
    add(createPanelTools());
    add(createPanelSupportingTools());
    // hidden without a server, it takes no room, and no gap
    add(createPanelPredictionServer());
    add(createPanelSystem());
    add(createPanelHelpLinks());
    add(createPanelAbout());
    updateEnginesSummary();
    addComponentListener(new ComponentAdapter() {
      private int width = -1;

      @Override
      public void componentResized(ComponentEvent e) {
        if (getWidth() != width) {
          width = getWidth();
          SwingUtilities.invokeLater(TabConfig.this::relayoutWrappedText);
        }
      }
    });
  }

  /**
   * Lays the page out again, every container in it measuring its components anew, after the layout that gave the page
   * a new width. The text that wraps, in the tiles and in About, is as tall as it is at its width, which that layout set
   * only after measuring it at its old one; the request each label makes on its resize does not reach the containers
   * above it while they are laid out ({@link FormLayouts#setShown} has the trap), and a row of tiles kept the height
   * of its text wrapped at the width it had before.
   */
  private void relayoutWrappedText() {
    invalidateTree(this);
    revalidate();
    repaint();
  }

  private static void invalidateTree(Container c) {
    c.invalidate();
    for (Component child : c.getComponents()) {
      if (child instanceof Container) {
        invalidateTree((Container) child);
      }
    }
  }

  /**
   * The header: the logo, a thin line, and the page's title over the edition's name and version, with Credits at the
   * right edge. Under the version, a FragPipe update and the announcement that came with it, while there is one
   * ({@link #on(NoteFragpipeUpdate)}).
   */
  private JPanel createPanelHeader() {
    JLabel imageLabel = new JLabel();
    try {
      BufferedImage image = ImageIO.read(Objects.requireNonNull(getClass().getResource("/org/nesvilab/fragpipe/icons/fragpipe-128.png")));
      imageLabel = new JLabel(new ImageIcon(image));
    } catch (Exception ex) {
      log.warn("Could not read the FragPipe logo", ex);
    }

    final JLabel title = new JLabel("Configuration");
    final Font f = title.getFont();
    title.setFont(f.deriveFont(Font.BOLD, f.getSize2D() + 9));
    final JLabel ver = new JLabel(versionLine(edition));
    ver.setFont(f.deriveFont(f.getSize2D() + 2));
    ver.setForeground(FragPipeTheme.secondaryForeground(Color.GRAY));

    labelUpdate = new JLabel();
    labelUpdate.setFont(labelUpdate.getFont().deriveFont(Font.BOLD));
    linkDownload = new LinkLabel("Download", null, () -> {
      final String url = (String) linkDownload.getClientProperty(URL_PROPERTY);
      if (StringUtils.isNotBlank(url)) {
        SwingUtils.openBrowserOrThrow(url);
      }
    });
    panelUpdate = new JPanel(new MigLayout(new LC().insets("0").hideMode(3).gridGap("rel", "0")));
    panelUpdate.setOpaque(false);
    panelUpdate.add(labelUpdate);
    panelUpdate.add(new JLabel(EngineState.DOT.strip()));
    panelUpdate.add(linkDownload);
    panelUpdate.setVisible(false);
    epAnnouncement = SwingUtils.createClickableHtml(true, "");
    epAnnouncement.setOpaque(false);
    epAnnouncement.setMargin(new Insets(0, 0, 0, 0));
    epAnnouncement.setVisible(false);

    final JPanel titles = new JPanel(new MigLayout(new LC().insets("0").fillX().hideMode(3).wrapAfter(1)
        .gridGapY("2"), new AC().grow().fill()));
    titles.setOpaque(false);
    titles.add(title);
    titles.add(ver);
    titles.add(panelUpdate, new CC().gapTop("4"));
    titles.add(epAnnouncement, new CC().growX().width("0:pref:"));

    final JButton btnCredits = UiUtils.createButton("Credits", e -> Bus.post(new MessageShowAboutDialog()));
    btnCredits.setToolTipText("The people behind " + edition.programTitle() + " and the tools it runs");

    // the logo, the line, the titles (they take the room left), Credits: a column of its own, or MigLayout would give it
    // the titles' constraints, as it does every column past the last one named
    final JPanel p = new JPanel(new MigLayout(new LC().insets("0 4 0 0").fillX().hideMode(3).gridGap("para", "0"),
        new AC().gap("para").gap("para").grow().fill().gap("para").align("right"), new AC().align("center")));
    p.setOpaque(false);
    p.add(imageLabel);
    p.add(new JSeparator(JSeparator.VERTICAL), new CC().growY().height("48:48:"));
    p.add(titles, new CC().growX().width("0:pref:"));
    p.add(btnCredits, new CC().alignY("top"));
    return p;
  }

  /** The client property of the Download link that holds the address of the update. */
  private static final String URL_PROPERTY = "fragpipe.url";

  /** Under the page's title: the edition's name and its version, as "FragPipe v25.0". */
  static String versionLine(Edition edition) {
    return edition.programTitle() + " v" + version(false);
  }

  /**
   * The Supporting tools section: each of the other tools, a link to its docs where it has a page of its own and its
   * name where it has none, on as many lines as the section's width takes.
   */
  private JPanel createPanelSupportingTools() {
    final ConfigSection section = new ConfigSection("Supporting tools", "10 14 12 14");
    section.body().add(wrappedLine(SUPPORTING_TOOLS.entrySet().stream()
        .map(e -> e.getValue() == null ? new JLabel(e.getKey()) : new LinkLabel(e.getKey(), e.getValue()))
        .toArray(Component[]::new), EngineState.DOT.strip()));
    return section;
  }

  /**
   * {@link #SUPPORTING_TOOLS}: the tools with a page of their own first, TMT-Integrator, MSBooster and Philosopher
   * leading, then those with none. The Credits dialog keeps its own order.
   */
  private static Map<String, String> supportingTools() {
    final Map<String, String> m = new LinkedHashMap<>();
    m.put("TMT-Integrator", "https://tmt-integrator.nesvilab.org/");
    m.put("MSBooster", "https://github.com/Nesvilab/MSBooster");
    m.put("Philosopher", "https://philosopher.nesvilab.org/");
    m.put("PTMProphet-rs", "https://github.com/Nesvilab/PTMProphet-rs");
    m.put("DIA-Umpire", "https://diaumpire.nesvilab.org/");
    m.put("PTM-Shepherd", "https://github.com/Nesvilab/PTM-Shepherd");
    m.put("MBG", "https://github.com/Nesvilab/MBG");
    m.put("Skyline", "https://skyline.ms/project/home/software/Skyline/begin.view");
    m.put("SAINT", "https://saint-apms.sourceforge.net/Main.html");
    m.put("O-Pair", "https://github.com/lonelu/PTMLocalization");
    m.put("Percolator", "http://percolator.ms/");
    m.put("FragSpecLib", null);
    m.put("FragViz", null);
    m.put("FragReporter", null);
    m.put("FragDbSplitter", null);
    m.put("FragMeta", null);
    m.put("Glyco-Shepherd", null);
    m.put("FPOP-Reporter", null);
    m.put("GlycoReporter", null);
    return Collections.unmodifiableMap(m);
  }

  /** {@code links} on one line, {@code separator} between each two. */
  private static JPanel linkLine(Component[] links, String separator) {
    final JPanel p = new JPanel(new MigLayout(new LC().insets("0").hideMode(3).gridGap("8", "0")));
    p.setOpaque(false);
    for (int i = 0; i < links.length; i++) {
      if (i > 0 && separator != null) {
        p.add(separatorLabel(separator));
      }
      p.add(links[i]);
    }
    return p;
  }

  /**
   * {@code items} left to right, {@code separator} after each but the last, a new line starting where the next item
   * would pass the right edge ({@link WrapLayout}). An item and the separator after it stay on one line, so that no
   * line starts with a separator.
   */
  private static JPanel wrappedLine(Component[] items, String separator) {
    final JPanel p = new JPanel(new WrapLayout(8, 4, WrappingLabel.NOTE_WIDTH));
    p.setOpaque(false);
    for (int i = 0; i < items.length; i++) {
      if (i == items.length - 1) {
        p.add(items[i]);
      } else {
        final JPanel item = new JPanel(new MigLayout(new LC().insets("0").gridGap("8", "0")));
        item.setOpaque(false);
        item.add(items[i]);
        item.add(separatorLabel(separator));
        p.add(item);
      }
    }
    WrapLayout.revalidateOnResize(p);
    return p;
  }

  private static JLabel separatorLabel(String separator) {
    final JLabel sep = new JLabel(separator);
    sep.setForeground(FragPipeTheme.secondaryForeground(Color.GRAY));
    return sep;
  }

  /**
   * The System information and cache section, always open: the operating system, Java, the processor, .NET and the
   * version of FragPipe, and the buttons that open and clear FragPipe's cache.
   */
  private JPanel createPanelSystem() {
    JButton btnOpenCacheInExplorer = SwingUtils
        .createButtonOpenInFileManager(this, "Open cache location",
            () -> FragpipeLocations.get().getPathLongTermStorage());
    JButton btnClearCache = UiUtils.createButton("Clear cache and close", e -> Bus.post(new MessageClearCache(true)));

    JLabel sysInfo = new JLabel(SwingUtils.makeHtml(
        OsUtils.OsInfo() + "\n"
            + OsUtils.JavaInfo() + "\n"
            + Fragpipe.processorInfo() + "\n"
            + OsUtils.NetCoreInfo() + "\n"
            + edition.programTitle() + ": v" + version(false)));

    final JPanel buttons = new JPanel(new MigLayout(new LC().insets("0").gridGap("rel", "0")));
    buttons.setOpaque(false);
    buttons.add(btnOpenCacheInExplorer);
    buttons.add(btnClearCache);

    final ConfigSection section = new ConfigSection("System information and cache", "12 14 14 14");
    section.body().add(sysInfo);
    section.body().add(buttons);
    return section;
  }

  /** The links to the setup help and to the docs of all the tools, side by side. */
  private JPanel createPanelHelpLinks() {
    final Properties props = ThisAppProps.getRemotePropertiesWithLocalDefaults();
    final String setupUrl = props.getProperty(ThisAppProps.PROP_SETUP_TUTORIAL_URL, URL_SETUP_TUTORIAL);
    return linkLine(new Component[] {new LinkLabel("Configuration help", setupUrl),
        new LinkLabel("All tool documentation", URL_ALL_DOCS)}, "|");
  }

  /**
   * About FragPipe, under a line across the page: what it is and who made it, then the links to community support and,
   * while an engine reports it, to the academic license.
   */
  private JPanel createPanelAbout() {
    final String name = edition.programTitle();
    final JLabel heading = new JLabel("About " + name);
    final Font f = heading.getFont();
    heading.setFont(f.deriveFont(Font.BOLD, f.getSize2D() + 5));
    final WrappingLabel text = new WrappingLabel(SwingUtils.makeHtml(aboutText(edition)), WrappingLabel.NOTE_WIDTH);

    linkAcademicLicense = new LinkLabel("Academic license", "The academic license of the engines",
        () -> openAcademicLicense(this));
    linkAcademicLicense.setVisible(false);
    final JPanel links = new JPanel(new MigLayout(new LC().insets("0").hideMode(3).gridGap("24", "0")));
    links.setOpaque(false);
    links.add(new LinkLabel("Community support", URL_COMMUNITY_SUPPORT));
    links.add(linkAcademicLicense);

    final JPanel p = new JPanel(new MigLayout(new LC().insets("0").fillX().hideMode(3).wrapAfter(1).gridGapY("rel"),
        new AC().grow().fill()));
    p.setOpaque(false);
    p.add(new JSeparator(), new CC().gapBottom("para"));
    p.add(heading);
    p.add(text, new CC().growX().width("0:pref:"));
    p.add(links, new CC().growX(0).alignX("left").gapTop("rel"));
    return p;
  }

  /** What About FragPipe says: what it is, who made it, and what it does, one sentence a line. */
  static String aboutText(Edition edition) {
    return edition.programTitle() + " is a platform for mass spectrometry–based proteomics developed by the "
        + "Nesvizhskii lab at the University of Michigan.\n"
        + "It brings peptide identification, quantification, and visualization together in workflows for DDA and DIA "
        + "data.";
  }

  /** The academic license's text in this installation. */
  static Path academicLicenseFile() {
    return FragpipeLocations.get().getDirFragpipeRoot().resolve(ACADEMIC_LICENSE_FILE).toAbsolutePath().normalize();
  }

  /** Opens the academic license's text in the program the system opens text files with. */
  private static void openAcademicLicense(Component parent) {
    final Path file = academicLicenseFile();
    try {
      Desktop.getDesktop().open(file.toFile());
    } catch (Exception e) {
      log.warn("Could not open {}", file, e);
      SwingUtils.showErrorDialog(parent, "Could not open " + file + ".", "Academic license");
    }
  }

  /** Where MSFragger, IonQuant and diaTracer were found in one tools folder; "" for a tool not there. */
  static final class ToolBins {

    final String msfragger;
    final String ionquant;
    final String diatracer;

    ToolBins(String msfragger, String ionquant, String diatracer) {
      this.msfragger = msfragger;
      this.ionquant = ionquant;
      this.diatracer = diatracer;
    }
  }

  /**
   * Show {@code folder} in {@code field} and resolve the three tools in it ({@link #findBins}).
   * <p>
   * The field is updated first and unconditionally. A folder holding none of the tools is still the
   * folder the user picked, and it is the one the "No MSFragger was found in ..." errors name, so it
   * has to be displayed either way.
   */
  static ToolBins useToolsFolder(JTextField field, String folder) {
    field.setText(folder);
    return findBins(folder);
  }

  /** MSFragger, IonQuant and the native diaTracer for this computer, each in its folder under {@code tools}/engines. */
  static ToolBins findBins(String tools) {
    return new ToolBins(getMsfraggerJar(tools), getIonQuantJar(tools), getDiaTracerRustBin(tools));
  }

  /** Point the config at {@code folder} and re-validate the tools in it. */
  private void configureToolsFolder(String folder) {
    ToolBins bins = useToolsFolder(uiTextToolsFolder, folder);
    Bus.post(new MessageMsfraggerNewBin(bins.msfragger));
    Bus.post(new MessageIonQuantNewBin(bins.ionquant));
    Bus.post(new MessageDiaTracerNewBin(bins.diatracer));
  }

  /**
   * The tools folder field. It starts with the folder {@link ToolsFolder#choose} picks when nothing
   * is loaded, the installation's. A workflow or the UI cache loads a folder into it through
   * {@link UiText#fromString}, which {@link ToolsFolder#choose} decides on too: an edition that locks
   * the folder, as every edition does, keeps its own. Where the folder is not locked, typing and
   * Browse set the text directly.
   */
  private UiText createToolsFolderField() {
    final UiText field = new UiText() {
      @Override
      public void fromString(String s) {
        setText(ToolsFolder.choose(edition, headless, Fragpipe.toolsFolderPath, s, installationToolsFolder).folder);
      }
    };
    field.setText(ToolsFolder.choose(edition, headless, Fragpipe.toolsFolderPath, null, installationToolsFolder).folder);
    field.setEditable(!edition.locksToolsFolder());
    return field;
  }

  /**
   * The Engines section: at the right of its title, how many engines are usable and their license; then the tools
   * folder (a path: it fills), with Browse where the edition lets the folder change; then the engines' tiles, three a
   * row in a grid of thin lines.
   */
  private JPanel createPanelTools() {
    final boolean browse = !edition.locksToolsFolder();
    final String toolsFolderTip = browse ? "Select path to the folder containing the tools"
        : edition.programTitle() + " always uses the tools folder in its installation.";
    uiTextToolsFolder = FieldWidth.set(createToolsFolderField(), FieldWidth.FILL);
    uiTextToolsFolder.addActionListener(e -> configureToolsFolder(uiTextToolsFolder.getNonGhostText()));
    FormEntry feBinMsfragger = fe(uiTextToolsFolder, ToolsFolder.FIELD_NAME, TAB_PREFIX).tooltip(toolsFolderTip).create();

    final FormGroup g = new FormGroup(1);
    if (browse) {
      JButton btnBrowse = feBinMsfragger.browseButton("Browse", toolsFolderTip, this::createToolsFolderChooser, paths ->
          paths.stream().findFirst().ifPresent(pp -> configureToolsFolder(pp.toAbsolutePath().normalize().toString())));
      g.row(FormGroup.label(feBinMsfragger, "Tools folder"), feBinMsfragger.comp, btnBrowse);
    } else {
      g.row(FormGroup.label(feBinMsfragger, "Tools folder"), feBinMsfragger.comp);
    }

    // FragDIA, FragNovo and FragCast come with the installation as well, but are not looked up in the tools folder.
    for (ConfigEngine e : ConfigEngine.values()) {
      tiles.put(e, new EngineTile(e));
    }

    enginesSummary = new JLabel();
    enginesSummary.setFont(enginesSummary.getFont().deriveFont(enginesSummary.getFont().getSize2D() + 1));
    updateEnginesSummary();

    final ConfigSection section = new ConfigSection("Engines", "12 14 14 14");
    section.setAside(enginesSummary);
    section.body().add(g);
    section.body().add(createEngineGrid());
    return section;
  }

  /**
   * The engines' tiles, three a row, each column as wide as the others, the tiles of a row as tall as the tallest: the
   * grid's background, in the color of the section's lines, shows through the pixel between them and around them.
   */
  private JPanel createEngineGrid() {
    final int columns = 3;
    final AC cols = new AC();
    for (int i = 0; i < columns; i++) {
      cols.grow().fill().sizeGroup("tile");
      if (i < columns - 1) {
        cols.gap("1");
      }
    }
    final JPanel grid = new JPanel(new MigLayout(new LC().insets("1").fillX().wrapAfter(columns).gridGap("1", "1"),
        cols, new AC().fill()));
    grid.setOpaque(true);
    grid.setBackground(new Color(FragPipeTheme.borderColor(Color.LIGHT_GRAY).getRGB()));
    for (EngineTile tile : tiles.values()) {
      grid.add(tile, new CC().growX().width("0:pref:"));
    }
    return grid;
  }

  /** The engines' tiles, in the order of {@link ConfigEngine}. */
  Collection<EngineTile> tiles() {
    return Collections.unmodifiableCollection(tiles.values());
  }

  /** The tile of {@code engine}. */
  EngineTile tile(ConfigEngine engine) {
    return tiles.get(engine);
  }

  /** The text at the right of the Engines section's title. */
  String enginesSummaryText() {
    return enginesSummary.getText();
  }

  /** Whether the About section shows the link to the academic license. */
  boolean showsAcademicLicenseLink() {
    return linkAcademicLicense.isVisible();
  }

  /**
   * Shows {@code state} on the tile of {@code engine}, and sums the engines up again: the count and license at the right
   * of the Engines section's title, and the link to the academic license.
   */
  private void showTile(ConfigEngine engine, EngineState state) {
    tiles.get(engine).show(state);
    updateEnginesSummary();
  }

  /**
   * The tile of {@code engine} as its note reports it ({@link EngineState#of}), the problem's message ending with what
   * the edition says to do about it, as the balloon does ({@link #withAdvice}).
   */
  private void showTile(ConfigEngine engine, String path, Throwable ex, boolean tooOld, Object minVersion,
      ToolVersionInfo info) {
    showTile(engine, EngineState.of(edition, engine.displayName, path, ex, tooOld,
        minVersion == null ? null : minVersion.toString(), info, this::withAdvice));
  }

  private void updateEnginesSummary() {
    final List<EngineState> states = new ArrayList<>();
    for (EngineTile tile : tiles.values()) {
      states.add(tile.state());
    }
    final String summary = EngineState.summary(states);
    if (!summary.equals(enginesSummary.getText())) {
      enginesSummary.setText(summary);
    }
    if (linkAcademicLicense != null) {
      final boolean shown = EngineState.anyAcademic(states) && Files.isRegularFile(academicLicenseFile());
      FormLayouts.setShown(linkAcademicLicense, shown);
    }
  }

  /**
   * A FragPipe update, or the announcement that came with the FragPipe properties: under the version in the header,
   * "Update available: v25.1 · Download", and the announcement under it. A headless run logs them instead.
   */
  @Subscribe(sticky = true, threadMode = ThreadMode.MAIN_ORDERED)
  public void on(NoteFragpipeUpdate m) {
    log.debug("Got NoteFragpipeUpdate: {}", m.toString());
    final boolean update = StringUtils.isNotBlank(m.releaseVer);
    final boolean announcement = StringUtils.isNotBlank(m.announcement);
    if (!update && !announcement) {
      log.warn("Received NoteFragpipeUpdate message, but did not compose any user notification out of it.");
      return;
    }
    if (headless) {
      final StringBuilder sb = new StringBuilder();
      if (update) {
        sb.append(String.format("%s update available, new version %s", edition.programTitle(), m.releaseVer));
      }
      if (announcement) {
        sb.append(sb.length() == 0 ? "" : "\n").append(SwingUtils.createClickableHtml(true, m.announcement)
            .getTextLessHtml());
      }
      log.warn(sb.toString());
      return;
    }
    labelUpdate.setText(update ? "Update available: v" + m.releaseVer : "");
    linkDownload.putClientProperty(URL_PROPERTY, m.downloadUrl);
    linkDownload.setToolTipText(StringUtils.isNotBlank(m.downloadUrl) ? m.downloadUrl : null);
    final boolean download = update && StringUtils.isNotBlank(m.downloadUrl);
    for (int i = 1; i < panelUpdate.getComponentCount(); i++) {
      panelUpdate.getComponent(i).setVisible(download); // the dot and the link
    }
    FormLayouts.setShown(panelUpdate, update);
    epAnnouncement.setText(SwingUtils.wrapInStyledHtml(announcement ? SwingUtils.makeHtml(m.announcement) : ""));
    FormLayouts.setShown(epAnnouncement, announcement);
    FormLayouts.relayout(epAnnouncement);
  }

  private JFileChooser createToolsFolderChooser() {
    JFileChooser fc = FileChooserUtils.create("Select tools folder", "Select", false, FcMode.DIRS_ONLY, true);
    FileChooserUtils.setPath(fc, Stream.of(uiTextToolsFolder.getNonGhostText(), Fragpipe.propsVarGet(ThisAppProps.PROP_BINARIES_IN), FragpipeLocations.get().getDirFragpipeRoot().toString()));
    return fc;
  }

  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageMsfraggerNewBin m) {
    if (StringUtils.isBlank(m.binPath)) {
      Bus.postSticky(new NoteConfigMsfragger(m.binPath, "N/A", "N/A", "N/A", "N/A", "N/A", false, false, EngineProblem.notFound(
          "No MSFragger was found in " + engineFolder(uiTextToolsFolder.getNonGhostText(), "msfragger")
              + ". Expected MSFragger-<version>.jar or MSFragger-Commercial-<version>.jar there.")));
      return;
    }

    if (!Files.exists(Paths.get(m.binPath))) {
      Bus.postSticky(new NoteConfigMsfragger(m.binPath, "N/A", "N/A", "N/A", "N/A", "N/A", false, false, EngineProblem.notFound("MSFragger path " + m.binPath + " does not exist.")));
      return;
    }

    if (!validateJarContents(Paths.get(m.binPath), "MSFragger.class", msfraggerRegex)) {
      Bus.postSticky(new NoteConfigMsfragger(m.binPath, "N/A", "N/A", "N/A", "N/A", "N/A", false, false, EngineProblem.notAJar("MSFragger", "Not a MSFragger jar.")));
      return;
    }

    if (m.binPath.contains(" ")) {
      Bus.postSticky(new NoteConfigMsfragger(m.binPath, "N/A", "N/A", "N/A", "N/A", "N/A", false, false, EngineProblem.pathHasSpaces(m.binPath)));
      return;
    }

    Version v;
    try {
      v = Msfragger.getVersion(Paths.get(m.binPath));
      Bus.postSticky(new NoteConfigMsfragger(m.binPath, v.version.toString(), v.license, v.customer, v.mode, v.expiryDate, v.isValid, v.version.compareTo(msfraggerMinVersion) < 0, v.isVersionParsed ? null : EngineProblem.unknownVersion()));
    } catch (Exception e) {
      Bus.postSticky(new NoteConfigMsfragger(m.binPath, "N/A", "N/A", "N/A", "N/A", "N/A", false, false, e));
    }
  }

  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageIonQuantNewBin m) {
    if (StringUtils.isBlank(m.binPath)) {
      Bus.postSticky(new NoteConfigIonQuant(m.binPath, "N/A", "N/A", "N/A", "N/A", "N/A", false, false, EngineProblem.notFound(
          "No IonQuant was found in " + engineFolder(uiTextToolsFolder.getNonGhostText(), "ionquant")
              + ". Expected IonQuant-<version>.jar or IonQuant-Commercial-<version>.jar there.")));
      return;
    }

    if (!Files.exists(Paths.get(m.binPath))) {
      Bus.postSticky(new NoteConfigIonQuant(m.binPath, "N/A", "N/A", "N/A", "N/A", "N/A", false, false, EngineProblem.notFound("IonQuant path " + m.binPath + " does not exist.")));
      return;
    }

    if (!validateJarContents(Paths.get(m.binPath), "IonQuant.class", ionquantRegex)) {
      Bus.postSticky(new NoteConfigIonQuant(m.binPath, "N/A", "N/A", "N/A", "N/A", "N/A", false, false, EngineProblem.notAJar("IonQuant", "Not an IonQuant jar.")));
      return;
    }

    if (m.binPath.contains(" ")) {
      Bus.postSticky(new NoteConfigIonQuant(m.binPath, "N/A", "N/A", "N/A", "N/A", "N/A", false, false, EngineProblem.pathHasSpaces(m.binPath)));
      return;
    }

    Version v;
    try {
      v = IonQuant.getVersion(Paths.get(m.binPath));
      if (v.isVersionParsed) {
        Bus.postSticky(new NoteConfigIonQuant(m.binPath, v.version.toString(), v.license, v.customer, v.mode, v.expiryDate, v.isValid, v.version.compareTo(ionquantMinVersion) < 0, null));
      } else {
        Bus.postSticky(new NoteConfigIonQuant(m.binPath, "N/A", "N/A", "N/A", "N/A", "N/A", false, false, EngineProblem.unknownVersion()));
      }
    } catch (Exception e) {
      Bus.postSticky(new NoteConfigIonQuant(m.binPath, "N/A", "N/A", "N/A", "N/A", "N/A", false, false, e));
    }
  }

  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageDiaTracerNewBin m) {
    if (StringUtils.isBlank(m.binPath)) {
      if (!DiaTracer.isPlatformSupported()) {
        // No build exists for this OS, so this is not a configuration failure: report it as
        // unavailable and let the rest of FragPipe run.
        Bus.postSticky(NoteConfigDiaTracer.unsupportedPlatform());
        return;
      }
      // Nothing matched, which is a different problem from a binary that is present but unusable.
      // Name the folder that was searched and what a match looks like on this OS.
      final String exe = isWindows() ? ".exe" : "";
      Bus.postSticky(new NoteConfigDiaTracer(m.binPath, "N/A", "N/A", "N/A", "N/A", "N/A", false, false, EngineProblem.notFound(
          "No diaTracer was found in " + engineFolder(uiTextToolsFolder.getNonGhostText(), "diatracer")
              + ". Expected diaTracer-<version>" + exe + " or diaTracer-Commercial-<version>" + exe + " there.")));
      return;
    }

    if (!Files.exists(Paths.get(m.binPath))) {
      Bus.postSticky(new NoteConfigDiaTracer(m.binPath, "N/A", "N/A", "N/A", "N/A", "N/A", false, false, EngineProblem.notFound("diaTracer path " + m.binPath + " does not exist.")));
      return;
    }

    final boolean isRust = !m.binPath.toLowerCase().endsWith(".jar");

    if (!isRust && !validateJarContents(Paths.get(m.binPath), "diaTracerMainClass.class", diatracerRegex)) {
      Bus.postSticky(new NoteConfigDiaTracer(m.binPath, "N/A", "N/A", "N/A", "N/A", "N/A", false, false, EngineProblem.notAJar("diaTracer", "Not a diaTracer jar.")));
      return;
    }

    if (m.binPath.contains(" ")) {
      Bus.postSticky(new NoteConfigDiaTracer(m.binPath, "N/A", "N/A", "N/A", "N/A", "N/A", false, false, EngineProblem.pathHasSpaces(m.binPath)));
      return;
    }

    Version v;
    try {
      v = isRust ? DiaTracer.getRustVersion(Paths.get(m.binPath)) : DiaTracer.getVersion(Paths.get(m.binPath));
      if (v.isVersionParsed) {
        Bus.postSticky(new NoteConfigDiaTracer(m.binPath, v.version.toString(), v.license, v.customer, v.mode, v.expiryDate, v.isValid, v.version.compareTo(diatracerMinVersion) < 0, null));
      } else {
        Bus.postSticky(new NoteConfigDiaTracer(m.binPath, "N/A", "N/A", "N/A", "N/A", "N/A", false, false, EngineProblem.unknownVersion()));
      }
    } catch (Exception e) {
      Bus.postSticky(new NoteConfigDiaTracer(m.binPath, "N/A", "N/A", "N/A", "N/A", "N/A", false, false, e));
    }
  }

  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageFragDiaNewBin m) {
    if (StringUtils.isBlank(m.binPath) && !FragDia.isPlatformSupported()) {
      Bus.postSticky(NoteConfigFragDia.unsupportedPlatform());
      return;
    }
    try {
      Bus.postSticky(new NoteConfigFragDia(m.binPath, probeEngine(FragDia.NAME, m.binPath, FragDia.BIN, FragDia::getVersion)));
    } catch (ValidationException e) {
      Bus.postSticky(new NoteConfigFragDia(m.binPath, e));
    }
  }

  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageFragNovoNewBin m) {
    if (StringUtils.isBlank(m.binPath) && !FragNovoLocal.isPlatformSupported()) {
      Bus.postSticky(NoteConfigFragNovo.unsupportedPlatform());
      return;
    }
    try {
      Bus.postSticky(new NoteConfigFragNovo(m.binPath,
          probeEngine(FragNovoLocal.NAME, m.binPath, FragNovoLocal.BIN, FragNovoLocal::getVersion)));
    } catch (ValidationException e) {
      Bus.postSticky(new NoteConfigFragNovo(m.binPath, e));
    }
  }

  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageFragCastNewBin m) {
    if (StringUtils.isBlank(m.binPath) && !FragCast.isSupportedOs()) {
      Bus.postSticky(NoteConfigFragCast.unsupportedPlatform());
      return;
    }
    try {
      Bus.postSticky(new NoteConfigFragCast(m.binPath, probeEngine(FragCast.NAME, m.binPath, FragCast.BIN, FragCast::getVersion)));
    } catch (ValidationException e) {
      Bus.postSticky(new NoteConfigFragCast(m.binPath, e));
    }
  }

  /** Runs a binary to learn its version and license. */
  @FunctionalInterface
  interface EngineProbe {
    Version probe(Path bin) throws Exception;
  }

  /**
   * The version and license of FragDIA, FragNovo or FragCast at {@code bin}
   * ({@link org.nesvilab.fragpipe.tools.probe.RustProbe RustProbe}). Every failure is a validation
   * failure, shown as a balloon rather than a stack trace: a blank {@code bin} names where
   * {@code binary} was looked for in the installation, and an unexpected exception is given with its
   * message.
   */
  static Version probeEngine(String name, String bin, PlatformBinary binary, EngineProbe probe) throws ValidationException {
    if (StringUtils.isBlank(bin)) {
      throw EngineProblem.notFound("No " + name + " was found at "
          + FragpipeLocations.get().path(binary.forThisPlatform()).toAbsolutePath().normalize() + ".");
    }
    try {
      return probe.probe(Paths.get(bin));
    } catch (ValidationException e) {
      throw e;
    } catch (Exception e) {
      if (e instanceof InterruptedException) {
        Thread.currentThread().interrupt();
      }
      throw new EngineProblem(EngineProblem.COULD_NOT_RUN, "Could not run " + name + " at " + bin + ": " + e, e);
    }
  }

  /**
   * The FragDIA, FragNovo and FragCast binaries for this computer in the installation, each empty
   * when it is missing. They are not looked up in the tools folder field: they come with the
   * installation, and only with it.
   */
  private static void postEngineBins() {
    Bus.post(new MessageFragDiaNewBin(Objects.toString(FragDia.getBinPath(), "")));
    final Path fragNovo = FragNovoLocal.isPlatformSupported() ? FragNovoLocal.binPath(FragNovoLocal.getDirTools()) : null;
    Bus.post(new MessageFragNovoNewBin(fragNovo != null && Files.isRegularFile(fragNovo) ? fragNovo.toString() : ""));
    Bus.post(new MessageFragCastNewBin(FragCast.isSupportedOs() && FragCast.exists() ? FragCast.getFragCastPath().toString() : ""));
  }

  private static boolean validateJarContents(Path p, String mainClass, Pattern pattern) {
    final boolean[] found = {false};
    try (FileSystem fs = FileSystems.newFileSystem(p, ClassLoader.getSystemClassLoader())) {
      for (Path root : fs.getRootDirectories()) {
        Files.walkFileTree(root, new SimpleFileVisitor<>() {
          @Override
          public FileVisitResult visitFile(Path file, BasicFileAttributes attrs) {
            String fileName = file.getFileName().toString();
            if (mainClass.equalsIgnoreCase(fileName)) {
              found[0] = true;
              return FileVisitResult.TERMINATE;
            } else if (pattern.matcher(fileName).find()) {
              found[0] = true;
              return FileVisitResult.TERMINATE;
            }
            return FileVisitResult.CONTINUE;
          }
        });
      }
    } catch (IOException ex) {
      log.warn("Error while checking " + p.toAbsolutePath() + " contents", ex);
    }
    return found[0];
  }

  @Subscribe(sticky = true, threadMode = ThreadMode.MAIN_ORDERED)
  public void on(NoteConfigMsfragger m) {
    Path existing = PathUtils.existing(m.path);
    if (existing != null) {
      Fragpipe.propsVarSet(ThisAppProps.PROP_BINARIES_IN, existing.toString());
      if (existing.toString().contains(" ")) {
        SwingUtils.showErrorDialog(this, "Space is not allowed in MSFragger path.", "Spaces in path");
      }
    }

    if (m.ex != null) {
      showTile(ConfigEngine.MSFRAGGER, m.path, m.ex, false, null, m.versionInfo());
      if (Fragpipe.headless) {
        log.error("MSFragger was not configured. Tools folder: {}. Selected jar: {}.", uiTextToolsFolder.getNonGhostText().trim(), StringUtils.isBlank(m.path) ? "none" : m.path);
      }
      showToolConfigError(m.ex, TIP_MSFRAGGER_BIN);
    } else if (m.isTooOld) {
      showTile(ConfigEngine.MSFRAGGER, m.path, null, true, msfraggerMinVersion, m.versionInfo());
      Bus.post(new MessageBalloon(TIP_MSFRAGGER_BIN, uiTextToolsFolder, withAdvice("MSFragger " + msfraggerMinVersion + " is required."), true));
    } else {
      showTile(ConfigEngine.MSFRAGGER, m.path, null, false, null, m.versionInfo());
      LicenseCheck.report(edition, m.versionInfo(), TIP_MSFRAGGER_BIN, uiTextToolsFolder, this::withAdvice);
    }
  }

  @Subscribe(sticky = true, threadMode = ThreadMode.MAIN_ORDERED)
  public void on(NoteConfigIonQuant m) {
    Path existing = PathUtils.existing(m.path);
    if (existing != null) {
      Fragpipe.propsVarSet(ThisAppProps.PROP_BINARIES_IN, existing.toString());
      if (existing.toString().contains(" ")) {
        SwingUtils.showErrorDialog(this, "Space is not allowed in IonQuant path.", "Spaces in path");
      }
    }

    if (m.ex != null) {
      showTile(ConfigEngine.IONQUANT, m.path, m.ex, false, null, m.versionInfo());
      if (Fragpipe.headless) {
        log.error("IonQuant was not configured. Tools folder: {}. Selected jar: {}.", uiTextToolsFolder.getNonGhostText().trim(), StringUtils.isBlank(m.path) ? "none" : m.path);
      }
      showToolConfigError(m.ex, TIP_IONQUANT_BIN);
    } else if (m.isTooOld) {
      showTile(ConfigEngine.IONQUANT, m.path, null, true, ionquantMinVersion, m.versionInfo());
      Bus.post(new MessageBalloon(TIP_IONQUANT_BIN, uiTextToolsFolder, withAdvice("IonQuant " + ionquantMinVersion + " is required."), true));
    } else {
      showTile(ConfigEngine.IONQUANT, m.path, null, false, null, m.versionInfo());
      LicenseCheck.report(edition, m.versionInfo(), TIP_IONQUANT_BIN, uiTextToolsFolder, this::withAdvice);
    }
  }

  @Subscribe(sticky = true, threadMode = ThreadMode.MAIN_ORDERED)
  public void on(NoteConfigDiaTracer m) {
    Path existing = PathUtils.existing(m.path);
    if (existing != null) {
      Fragpipe.propsVarSet(ThisAppProps.PROP_BINARIES_IN, existing.toString());
      if (existing.toString().contains(" ")) {
        SwingUtils.showErrorDialog(this, "Space is not allowed in diaTracer path.", "Spaces in path");
      }
    }

    if (NoteConfigDiaTracer.isUnsupportedPlatform) {
      showTile(ConfigEngine.DIATRACER, EngineState.unsupported(ConfigEngine.DIATRACER.displayName));
      Notifications.tryClose(TIP_DIATRACER_BIN);
      return;
    }

    if (m.ex != null) {
      showTile(ConfigEngine.DIATRACER, m.path, m.ex, false, null, m.versionInfo());
      if (Fragpipe.headless) {
        log.error("diaTracer was not configured. Tools folder: {}. Selected binary: {}.", uiTextToolsFolder.getNonGhostText().trim(), StringUtils.isBlank(m.path) ? "none" : m.path);
      }
      showToolConfigError(m.ex, TIP_DIATRACER_BIN);
    } else if (m.isTooOld) {
      showTile(ConfigEngine.DIATRACER, m.path, null, true, diatracerMinVersion, m.versionInfo());
      Bus.post(new MessageBalloon(TIP_DIATRACER_BIN, uiTextToolsFolder, withAdvice("diaTracer " + diatracerMinVersion + " is required."), true));
    } else {
      showTile(ConfigEngine.DIATRACER, m.path, null, false, null, m.versionInfo());
      LicenseCheck.report(edition, m.versionInfo(), TIP_DIATRACER_BIN, uiTextToolsFolder, this::withAdvice);
    }
  }

  @Subscribe(sticky = true, threadMode = ThreadMode.MAIN_ORDERED)
  public void on(NoteConfigFragDia m) {
    showEngine(ConfigEngine.FRAGDIA, m.path, NoteConfigFragDia.isUnsupportedPlatform, NoteConfigFragDia.ex,
        m.versionInfo(), TIP_FRAGDIA_BIN);
  }

  @Subscribe(sticky = true, threadMode = ThreadMode.MAIN_ORDERED)
  public void on(NoteConfigFragNovo m) {
    showEngine(ConfigEngine.FRAGNOVO, m.path, NoteConfigFragNovo.isUnsupportedPlatform, NoteConfigFragNovo.ex,
        m.versionInfo(), TIP_FRAGNOVO_BIN);
  }

  @Subscribe(sticky = true, threadMode = ThreadMode.MAIN_ORDERED)
  public void on(NoteConfigFragCast m) {
    showEngine(ConfigEngine.FRAGCAST, m.path, NoteConfigFragCast.isUnsupportedPlatform, NoteConfigFragCast.ex,
        m.versionInfo(), TIP_FRAGCAST_BIN);
  }

  /**
   * Shows the tile of FragDIA, FragNovo or FragCast, and what is wrong with it where the other tools'
   * errors show: a balloon on the tools folder, and the log in a headless run. Unlike MSFragger,
   * IonQuant and diaTracer, a run needs them only when it uses them, so a headless run does not stop
   * here: one that uses an unusable engine is refused when it starts.
   */
  private void showEngine(ConfigEngine engine, String path, boolean unsupportedPlatform, Throwable ex,
      ToolVersionInfo info, String tip) {
    if (unsupportedPlatform) {
      showTile(engine, EngineState.unsupported(engine.displayName));
      Notifications.tryClose(tip);
      return;
    }
    showTile(engine, path, ex, false, null, info);
    if (ex != null) {
      showToolConfigError(ex, tip, false);
      return;
    }
    LicenseCheck.report(edition, info, tip, uiTextToolsFolder, this::withAdvice, false);
  }

  @Subscribe
  public void on(MessageUiRevalidate m) {
    log.debug("Got MessageUiRevalidate");
    if (m.updateBins) {
      final ToolBins bins = findBins(uiTextToolsFolder.getNonGhostText());
      Bus.post(new MessageMsfraggerNewBin(bins.msfragger));
      Bus.post(new MessageIonQuantNewBin(bins.ionquant));
      Bus.post(new MessageDiaTracerNewBin(bins.diatracer));
      postEngineBins();
    }
  }

  /**
   * {@code message} about a missing, invalid, too old or refused MSFragger, IonQuant, diaTracer,
   * FragDIA, FragNovo or FragCast, followed by what the edition says to do about it: to reinstall
   * ({@link ToolsFolder#withReinstallAdvice}).
   */
  private String withAdvice(String message) {
    return ToolsFolder.withReinstallAdvice(edition, message, installationToolsFolder);
  }

  /**
   * Shows a configuration error of MSFragger, IonQuant or diaTracer on the tools folder, which stops
   * a headless run ({@link #showToolConfigError(Throwable, String, boolean)}).
   */
  private void showToolConfigError(Throwable e, String balloonTopic) {
    showToolConfigError(e, balloonTopic, true);
  }

  /**
   * Shows a configuration error of MSFragger, IonQuant, diaTracer, FragDIA, FragNovo or FragCast on
   * the tools folder. A validation failure ends with what the edition says to do about it
   * ({@link #withAdvice}); any other exception is shown as it is, with its stack trace. A headless
   * run stops on it if {@code exitHeadless}.
   */
  private void showToolConfigError(Throwable e, String balloonTopic, boolean exitHeadless) {
    final Throwable shown = e instanceof ValidationException ? new ValidationException(withAdvice(e.getMessage()), e) : e;
    showConfigError(shown, balloonTopic, exitHeadless);
  }

  /**
   * Shows a configuration error: a validation failure as a balloon on the tools folder, any other exception in an
   * error dialog with its stack trace. Headless, it is logged instead, and FragPipe exits if {@code exitHeadless}.
   */
  private void showConfigError(Throwable e, String balloonTopic, boolean exitHeadless) {
    if (Fragpipe.headless) {
      // Only a fatal problem is worth an ERROR line: the console is configured at ERROR level
      // (logback.xml), so a non-fatal notice logged here would be indistinguishable from the failure
      // that ends the run. For the fatal one print the whole diagnosis - exception type, message,
      // and the stack trace when it is not a plain validation failure - since it is the last thing
      // the user sees. Going through the balloon would print the message alone, and an unexpected
      // exception used to be reported without exiting, letting the run continue with a tool that is
      // not configured.
      if (exitHeadless) {
        log.error("{}: {}", e.getClass().getSimpleName(), e.getMessage());
        if (!(e instanceof ValidationException)) {
          log.error(ExceptionUtils.getStackTrace(e));
        }
        System.exit(1);
      } else {
        log.warn("{}: {}", e.getClass().getSimpleName(), e.getMessage());
      }
      return;
    }

    if (e instanceof ValidationException) {
      Bus.post(new MessageBalloon(balloonTopic, uiTextToolsFolder, e.getMessage(), exitHeadless));
    } else {
      SwingUtils.showErrorDialogWithStacktrace(e, this);
    }
  }

  /**
   * The optional AlphaPeptDeep server the Transfer Learning and Predicted Library
   * steps can be pointed at: the checkbox that selects it, with its settings indented under it,
   * shown while the checkbox is checked. Machine-level setup like the tool paths above it, which
   * is why it lives here and not on the Library Builder tab that runs the steps.
   *
   * <p>Built in every edition, since runs look it up on the bus and a load reaches its settings
   * only through the tab's component tree; shown only with {@link Edition#allowsRemoteServices()}.
   */
  private JPanel createPanelPredictionServer() {
    panelPredictionServer = new PredictionServerPanel(edition);
    panelPredictionServer.setVisible(edition.allowsRemoteServices());
    return panelPredictionServer;
  }
}
