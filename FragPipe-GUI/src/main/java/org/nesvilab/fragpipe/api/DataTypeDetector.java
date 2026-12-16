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

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.nio.channels.ClosedByInterruptException;
import java.nio.channels.FileChannel;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.sql.Connection;
import java.sql.DriverManager;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.sql.Statement;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.Collections;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Properties;
import java.util.Queue;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.Executor;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.BooleanSupplier;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * Tells DDA, DDA+ and DIA apart from what an LC-MS file holds, reading little enough of it to run while the files are
 * added in the GUI:
 * <ul>
 *   <li>Bruker .d: the frame types in analysis.tdf (8 ddaPASEF, 9 diaPASEF), and for ddaPASEF the isolation widths.</li>
 *   <li>Thermo .raw: the wording of the instrument method, which the file carries near its start as a compound file.</li>
 *   <li>mzML and mzXML: up to {@value #MAX_MS2} MS2 spectra: their Thermo scan filters (" d " for data-dependent),
 *   whether their isolation windows tile a range, and whether their precursors have charges. A diaTracer output is DDA.</li>
 *   <li>MGF: DDA.</li>
 * </ul>
 * DDA becomes DDA+ when its isolation windows are wider than {@value #WIDE_WINDOW} Th. A file whose contents do not decide
 * gets a result without a data type, and keeps the file-name rule of {@link InputLcmsFile}. The detector never decides
 * GPF-DIA, DIA-Quant or DIA-Lib.
 */
public final class DataTypeDetector {

  private static final Logger log = LoggerFactory.getLogger(DataTypeDetector.class);

  public static final String DDA = "DDA", DDA_PLUS = "DDA+", DIA = "DIA";
  /** Isolation windows wider than this, in Th, make DDA data DDA+. */
  static final double WIDE_WINDOW = 4.0;
  /**
   * The most files read at once; fewer when Parallelism on the Workflow tab is lower ({@link #start(Collection, int)}).
   * More threads made a spinning disk slower.
   */
  static final int THREADS = 4;

  static final int BRUKER_FRAMES = 2000, BRUKER_WIDTHS = 1000;
  static final long METHOD_SEARCH = 4L << 20;
  static final int METHOD_CHUNK = 256 << 10, MAX_TEXT_STREAM = 2 << 20;
  static final int HEADER = 64 << 10, SPECTRA_CAP = 8 << 20, SPECTRA_CHUNK = 1 << 20, MAX_MS2 = 40;
  /** Windows this close, in Th, are adjacent: SCIEX SWATH windows overlap by 1 Th. */
  static final double ADJACENT = 1.0 + 1e-3;
  /** How close the start of the next window must be to a whole number of window widths, as a fraction of a width. */
  static final double ON_GRID = 0.02;

  /** The evidence of a file whose reading was stopped ({@link Batch#stop}) before its contents decided. */
  public static final String STOPPED = "detection stopped";

  private DataTypeDetector() {
  }

  /** What a file's contents say about its data type. */
  public static final class Result {

    /** DDA, DDA+ or DIA; null when the contents do not decide. */
    public final String dataType;
    /** Why, in a few words. */
    public final String evidence;

    public Result(String dataType, String evidence) {
      this.dataType = dataType;
      this.evidence = evidence;
    }

    public boolean isDecided() {
      return dataType != null;
    }

    /** What the Data type cell says about how its value was set. */
    public String source() {
      return (isDecided() ? "Detected: " : InputLcmsFile.FROM_FILE_NAME + ": ") + evidence;
    }

    @Override
    public String toString() {
      return (dataType == null ? "-" : dataType) + " (" + evidence + ")";
    }
  }

  // ------------------------------------------------------------------------------------------------ files

  /** The contents of the files, read {@value #THREADS} at a time, however long they take. */
  public static Map<Path, Result> detectAll(Collection<Path> paths) {
    final Batch batch = start(paths);
    try {
      batch.await(Long.MAX_VALUE);
    } catch (InterruptedException e) {
      batch.stop();
      Thread.currentThread().interrupt();
    }
    return batch.results();
  }

  /** Starts reading the contents of the files, {@value #THREADS} at a time, and returns at once. */
  public static Batch start(Collection<Path> paths) {
    return start(paths, Pool.EXECUTOR);
  }

  /**
   * Starts reading the contents of the files, {@code threads} at a time but no more than {@value #THREADS}, and at least
   * one, and returns at once.
   */
  public static Batch start(Collection<Path> paths, int threads) {
    return start(paths, limited(Pool.EXECUTOR, Math.max(1, Math.min(THREADS, threads))));
  }

  /** Starts reading the contents of the files on {@code executor}, and returns at once. */
  public static Batch start(Collection<Path> paths, Executor executor) {
    final Batch batch = new Batch(paths);
    for (Path p : batch.paths) {
      executor.execute(() -> batch.read(p));
    }
    return batch;
  }

  /**
   * Files being read ({@link #start}): how many are read, waiting for them, and stopping. Stopping never interrupts a
   * read, since closing a file that a read is waiting on can wait for the read on Windows: a file not started is not
   * read, and one being read stops at its next read, or ends in the background if that read hangs.
   */
  public static final class Batch {

    /** The files, each once, in the order given. */
    private final List<Path> paths;
    /** What the files read say. */
    private final Map<Path, Result> found = new ConcurrentHashMap<>();
    private final CountDownLatch left;
    private final AtomicBoolean stopped = new AtomicBoolean();

    private Batch(Collection<Path> paths) {
      this.paths = List.copyOf(new LinkedHashSet<>(paths));
      this.left = new CountDownLatch(this.paths.size());
    }

    private void read(Path p) {
      Result r;
      try {
        r = stopped.get() ? new Result(null, STOPPED) : detect(p, stopped::get);
      } catch (Throwable e) { // an Error too, such as a native library that does not load: the file must still count as read
        log.debug("Could not read the data type of {}", p, e);
        r = new Result(null, "could not be read: " + e.getClass().getSimpleName());
      }
      found.put(p, r);
      left.countDown();
    }

    /** How many files, each counted once. */
    public int size() {
      return paths.size();
    }

    /** How many files are read, or were stopped. */
    public int done() {
      return paths.size() - (int) left.getCount();
    }

    public boolean isDone() {
      return left.getCount() == 0;
    }

    /** Waits up to {@code ms} for every file to be read; whether they are. */
    public boolean await(long ms) throws InterruptedException {
      return left.await(ms, TimeUnit.MILLISECONDS);
    }

    /** Stops reading: the files not read yet get a result without a data type ({@link DataTypeDetector#STOPPED}). */
    public void stop() {
      stopped.set(true);
    }

    /** What the contents say, in the order given; a file not read yet says {@link DataTypeDetector#STOPPED}. */
    public Map<Path, Result> results() {
      final Map<Path, Result> out = new LinkedHashMap<>();
      for (Path p : paths) {
        out.put(p, found.getOrDefault(p, new Result(null, STOPPED)));
      }
      return out;
    }
  }

  /** What the contents of one file say, without a time limit. */
  public static Result detect(Path p) {
    return detect(p, () -> false);
  }

  /** What the contents of one file say; stops at the next read once {@code stop} says so. */
  static Result detect(Path p, BooleanSupplier stop) {
    final long t0 = System.nanoTime();
    Result r;
    try {
      r = detectOrThrow(p, stop);
    } catch (Stopped | ClosedByInterruptException e) {
      r = new Result(null, STOPPED);
    } catch (Exception e) {
      log.debug("Could not read the data type of {}", p, e);
      r = new Result(null, "could not be read: " + e.getClass().getSimpleName()
          + (e.getMessage() == null ? "" : " " + e.getMessage()));
    }
    if (log.isDebugEnabled()) {
      log.debug("Data type of {}: {} in {} ms", p, r, String.format(Locale.ROOT, "%.1f", (System.nanoTime() - t0) / 1e6));
    }
    return r;
  }

  private static Result detectOrThrow(Path p, BooleanSupplier stop) throws Exception {
    final Path fileName = p.getFileName();
    if (fileName == null) {
      return new Result(null, "not a file");
    }
    final String n = fileName.toString().toLowerCase(Locale.ROOT);
    if (n.endsWith(".d")) {
      return bruker(p);
    }
    if (n.endsWith(".mgf")) {
      return new Result(DDA, "MGF peak lists hold DDA spectra");
    }
    final boolean raw = n.endsWith(".raw"), mzml = n.endsWith(".mzml"), mzxml = n.endsWith(".mzxml");
    if (!raw && !mzml && !mzxml) {
      return new Result(null, "this file type is not read");
    }
    if (Files.isDirectory(p)) {
      return new Result(null, "a folder, not a Thermo .raw file");
    }
    try (FileChannel ch = FileChannel.open(p, StandardOpenOption.READ)) {
      Bytes src = bytes(ch, stop);
      return raw ? thermo(src) : spectra(src, mzxml);
    }
  }

  // ------------------------------------------------------------------------------------------------ Bruker .d

  static Result bruker(Path d) throws SQLException {
    final Path tdf = d.resolve("analysis.tdf");
    if (!Files.isRegularFile(tdf)) {
      return new Result(null, "no analysis.tdf in the folder");
    }
    loadSqlite();
    // Read only, and immutable: SQLite then neither writes to the folder nor merges a leftover analysis.tdf-wal.
    final Properties props = new Properties();
    props.setProperty("open_mode", String.valueOf(0x01 | 0x40)); // SQLITE_OPEN_READONLY | SQLITE_OPEN_URI
    try (Connection conn = DriverManager.getConnection("jdbc:sqlite:" + tdf.toUri() + "?immutable=1", props)) {
      return bruker(conn);
    }
  }

  static Result bruker(Connection conn) throws SQLException {
    try (Statement st = conn.createStatement()) {
      final TreeMap<Integer, Integer> types = new TreeMap<>();
      int frames = 0;
      try (ResultSet rs = st.executeQuery("SELECT MsMsType FROM Frames LIMIT " + BRUKER_FRAMES)) {
        while (rs.next()) {
          types.merge(rs.getInt(1), 1, Integer::sum);
          frames++;
        }
      }
      final Set<Integer> ms2 = new TreeSet<>(types.keySet());
      ms2.remove(0);
      if (ms2.isEmpty()) {
        return new Result(null, "no MS2 frames in the first " + frames + " frames");
      }
      if (ms2.contains(10)) {
        return new Result(null, "prm-PASEF frames (MsMsType 10)");
      }
      if (ms2.contains(8) && ms2.contains(9)) {
        return new Result(null, "both ddaPASEF and diaPASEF frames (MsMsType 8 and 9)");
      }
      if (ms2.equals(Set.of(9))) {
        return new Result(DIA, "diaPASEF frames (MsMsType 9)");
      }
      if (ms2.equals(Set.of(8)) || ms2.equals(Set.of(3, 8))) {
        final List<Double> widths = new ArrayList<>();
        try (ResultSet rs = st.executeQuery("SELECT IsolationWidth FROM PasefFrameMsMsInfo LIMIT " + BRUKER_WIDTHS)) {
          while (rs.next()) {
            widths.add(rs.getDouble(1));
          }
        } catch (SQLException e) {
          log.debug("No PASEF isolation widths", e);
        }
        final double median = median(widths);
        final boolean wide = median > WIDE_WINDOW;
        return new Result(wide ? DDA_PLUS : DDA, "ddaPASEF frames (MsMsType 8)" + widthText(median, wide));
      }
      return new Result(null, "frame types " + ms2 + " are not known");
    }
  }

  private static volatile boolean sqliteLoaded;

  private static void loadSqlite() throws SQLException {
    if (!sqliteLoaded) {
      try {
        Class.forName("org.sqlite.JDBC"); // in the batmass-io jar
      } catch (ClassNotFoundException e) {
        throw new SQLException("no SQLite driver", e);
      }
      sqliteLoaded = true;
    }
  }

  // ------------------------------------------------------------------------------------------------ Thermo .raw

  private static final byte[] OLE_MAGIC = {(byte) 0xD0, (byte) 0xCF, 0x11, (byte) 0xE0, (byte) 0xA1, (byte) 0xB1, 0x1A, (byte) 0xE1};
  /** The magic and the header up to its byte order mark: a chunk repeats this much of the one before. */
  private static final int OLE_PROBE = 30;

  static Result thermo(Bytes src) throws IOException {
    final long base = findMethod(src);
    if (base < 0) {
      return new Result(null, "no instrument method in the first 4 MB");
    }
    final CompoundFile method = new CompoundFile(src, base);
    final StringBuilder text = new StringBuilder();
    for (CompoundFile.Entry e : method.streams()) {
      if (e.path.endsWith("/Text") && e.size <= MAX_TEXT_STREAM) {
        final String t = utf16Text(method.read(e));
        if (t != null) {
          text.append('\n').append(t);
        }
      }
    }
    return classifyMethod(text.toString());
  }

  /** Where the instrument method's compound file starts, or -1. */
  static long findMethod(Bytes src) throws IOException {
    final long limit = Math.min(src.size(), METHOD_SEARCH);
    for (long off = 0; off < limit; off += METHOD_CHUNK) {
      final long start = Math.max(0, off - (OLE_PROBE - 1));
      final byte[] b = readAt(src, start, (int) Math.min(METHOD_CHUNK + (off - start), limit - start));
      for (int from = 0; ; ) {
        final int i = indexOf(b, from, b.length, OLE_MAGIC);
        if (i < 0) {
          break;
        }
        if (i + OLE_PROBE <= b.length && (ByteBuffer.wrap(b).order(ByteOrder.LITTLE_ENDIAN).getShort(i + 28) & 0xffff) == 0xFFFE) {
          return start + i;
        }
        from = i + 1;
      }
    }
    return -1;
  }

  /** The text of a stream that holds UTF-16LE text, or null. */
  static String utf16Text(byte[] d) {
    if (d.length < 100) {
      return null;
    }
    final String s = new String(d, 0, d.length & ~1, StandardCharsets.UTF_16LE);
    int printable = 0;
    for (int i = 0; i < s.length(); i++) {
      final char ch = s.charAt(i);
      if ((ch >= 0x20 && ch < 0x7f) || ch == '\n' || ch == '\r' || ch == '\t') {
        printable++;
      }
    }
    return printable >= 0.9 * s.length() ? s : null;
  }

  private static final Pattern DD_WORDING = Pattern.compile("data dependent|\\bdd-?ms|ddmsn|\\bdd ms", Pattern.CASE_INSENSITIVE);
  private static final Pattern DIA_WORDING = Pattern.compile("\\bdia\\b|data independent", Pattern.CASE_INSENSITIVE);
  private static final Pattern TMS_WORDING = Pattern.compile("\\btmsn\\b|\\btms2\\b", Pattern.CASE_INSENSITIVE);
  private static final Pattern ISOLATION_WINDOW = Pattern.compile("isolation window[^=\\n]*=\\s*([0-9.]+)", Pattern.CASE_INSENSITIVE);

  /** The data type the text of an instrument method names. */
  static Result classifyMethod(String t) {
    if (t.isEmpty()) {
      return new Result(null, "no text in the instrument method");
    }
    final Matcher dd = DD_WORDING.matcher(t), dia = DIA_WORDING.matcher(t), tms = TMS_WORDING.matcher(t);
    final boolean hasDd = dd.find(), hasDia = dia.find(), hasTms = tms.find();
    if (hasDd && !hasDia && !hasTms) {
      final List<Double> windows = new ArrayList<>();
      final Matcher m = ISOLATION_WINDOW.matcher(t);
      while (m.find()) {
        final double w = parse(m.group(1));
        if (!Double.isNaN(w)) {
          windows.add(w);
        }
      }
      final boolean wide = !windows.isEmpty() && windows.stream().allMatch(w -> w > WIDE_WINDOW);
      final String widths = windows.isEmpty() ? "" : ", isolation window " + new TreeSet<>(windows).stream()
          .map(w -> String.format(Locale.ROOT, "%.1f", w)).collect(Collectors.joining(", ")) + " Th"
          + (wide ? ", wider than 4 Th" : "");
      return new Result(wide ? DDA_PLUS : DDA, "instrument method says '" + dd.group() + "'" + widths);
    }
    if (hasDia && !hasDd) {
      return new Result(DIA, "instrument method says '" + dia.group() + "'");
    }
    if (hasTms && !hasDd) {
      return classifyMassList(t);
    }
    if (hasDd) {
      return new Result(null, "instrument method says both '" + dd.group() + "' and '" + (hasDia ? dia.group() : tms.group()) + "'");
    }
    return new Result(null, "instrument method names neither DDA nor DIA");
  }

  /** DIA run as targeted MS2 (tMSn) lists its windows in a mass list. DIA windows tile a range; PRM targets do not. */
  static Result classifyMassList(String t) {
    final String[] lines = t.split("\\r?\\n");
    final List<double[]> windows = new ArrayList<>();
    String lastScan = "";
    double defaultWidth = Double.NaN;
    for (int i = 0; i < lines.length; i++) {
      final String s = lines[i].trim();
      if (s.startsWith("Experiment Name") || (s.startsWith("Scan ") && !s.contains("="))) {
        lastScan = s;
      }
      final Matcher iw = ISOLATION_WINDOW.matcher(s);
      if (iw.find()) {
        defaultWidth = parse(iw.group(1));
      }
      if (!s.contains("Mass List Table") || s.contains("End Mass List") || !TMS_WORDING.matcher(lastScan).find()) {
        continue;
      }
      if (i + 1 >= lines.length) {
        break;
      }
      final String[] head = lines[i + 1].split("\\|");
      int mzCol = -1, widthCol = -1;
      for (int k = 0; k < head.length; k++) {
        final String h = head[k].trim();
        if (h.equals("m/z")) {
          mzCol = k;
        }
        if (h.equalsIgnoreCase("Isolation Window (m/z)") || h.equalsIgnoreCase("Q1 Resolution (m/z)")) {
          widthCol = k;
        }
      }
      if (mzCol < 0) {
        continue;
      }
      for (int j = i + 2; j < lines.length && !lines[j].contains("Mass List Table"); j++) {
        final String[] cells = lines[j].split("\\|");
        if (cells.length <= mzCol) {
          continue;
        }
        final double mz = parse(cells[mzCol].trim());
        final double w = widthCol >= 0 && cells.length > widthCol ? parse(cells[widthCol].trim()) : defaultWidth;
        if (!Double.isNaN(mz) && !Double.isNaN(w) && w > 0) {
          windows.add(new double[]{mz - w / 2, mz + w / 2});
        }
      }
    }
    if (windows.size() < 5) {
      return new Result(null, "targeted MS2 (tMSn) in the instrument method, with " + windows.size() + " windows listed");
    }
    windows.sort(Comparator.comparingDouble(x -> x[0]));
    int adjacent = 0;
    for (int i = 1; i < windows.size(); i++) {
      if (Math.abs(windows.get(i)[0] - windows.get(i - 1)[1]) <= ADJACENT) {
        adjacent++;
      }
    }
    final boolean tiles = adjacent >= 0.9 * (windows.size() - 1);
    final String range = String.format(Locale.ROOT, "%d targeted MS2 (tMSn) windows in the instrument method %s %.1f-%.1f m/z",
        windows.size(), tiles ? "tile" : "do not tile", windows.get(0)[0], windows.get(windows.size() - 1)[1]);
    return new Result(tiles ? DIA : null, range);
  }

  // ------------------------------------------------------------------------------------------------ mzML, mzXML

  private static final byte[] SPECTRUM = latin1("<spectrum "), SPECTRUM_END = latin1("</spectrum>"),
      BINARY_LIST = latin1("<binaryDataArrayList"), SCAN = latin1("<scan "), PEAKS = latin1("<peaks");
  private static final Pattern MS_LEVEL = Pattern.compile("\\bmsLevel=\"(\\d+)\""), FILTER_LINE = Pattern.compile("\\bfilterLine=\"([^\"]*)\"");
  private static final Pattern PRECURSOR_MZ = Pattern.compile("<precursorMz\\b([^>]*)>\\s*([0-9.eE+-]+)\\s*</precursorMz>");
  private static final Pattern WINDOW_WIDENESS = Pattern.compile("\\bwindowWideness=\"([^\"]*)\""), PRECURSOR_CHARGE = Pattern.compile("\\bprecursorCharge=\"(\\d+)\"");
  private static final Pattern THERMO_MS2 = Pattern.compile("\\bms2\\b");

  /** What an MS2 spectrum's header says. */
  static final class Ms2 {
    double lo = Double.NaN, hi = Double.NaN;
    String filter;
    int precursors;
    boolean charge;
  }

  static Result spectra(Bytes src, boolean mzxml) throws IOException {
    final long size = src.size();
    final byte[] head = readAt(src, 0, (int) Math.min(HEADER, size));
    final byte[] open = mzxml ? SCAN : SPECTRUM, headerEnd = mzxml ? PEAKS : BINARY_LIST, close = mzxml ? SCAN : SPECTRUM_END;
    final int firstSpectrum = indexOf(head, 0, head.length, open);
    final String header = new String(head, 0, firstSpectrum < 0 ? head.length : firstSpectrum, StandardCharsets.ISO_8859_1);
    if (header.contains("<software id=\"diaTracer\"") || header.contains("defaultDataProcessingRef=\"diaTracer\"")) {
      return new Result(DDA, "diaTracer pseudo-MS2 spectra");
    }

    // From the start in a small file, else from a third into it: a DDA run can start with MS1 scans only.
    final long start = size <= SPECTRA_CAP ? 0 : size / 3;
    final int total = (int) Math.min(SPECTRA_CAP, size - start);
    byte[] buf;
    int len;
    if (start == 0) {
      buf = Arrays.copyOf(head, Math.min(total, Math.max(head.length, SPECTRA_CHUNK)));
      len = head.length;
    } else {
      buf = new byte[Math.min(total, SPECTRA_CHUNK)];
      len = 0;
    }
    final List<Ms2> ms2 = new ArrayList<>();
    int pos = 0;
    while (ms2.size() < MAX_MS2) {
      final int s = indexOf(buf, pos, len, open);
      int end = -1, after = -1;
      if (s >= 0) {
        final int peaks = indexOf(buf, s + open.length, len, headerEnd);
        if (peaks >= 0) {
          end = peaks;
          // A spectrum without peaks ends before the next one's peak list.
          if (!mzxml) {
            final int closed = indexOf(buf, s + open.length, peaks, SPECTRUM_END);
            if (closed >= 0) {
              end = closed;
            }
          }
          after = mzxml ? end : indexOf(buf, end, len, close); // past the peak data at once
        } else {
          end = indexOf(buf, s + open.length, len, close);
          after = end;
        }
        if (after < 0 && len < total) {
          end = -1; // the rest of the spectrum is not read yet
        }
      }
      if (s < 0 || end < 0) {
        if (len >= total) {
          break;
        }
        if (s < 0) {
          pos = Math.max(pos, len - open.length);
        }
        final int want = Math.min(SPECTRA_CHUNK, total - len);
        if (len + want > buf.length) {
          buf = Arrays.copyOf(buf, Math.min(total, Math.max(2 * buf.length, len + want)));
        }
        final int got = readInto(src, start + len, buf, len, want);
        if (got <= 0) {
          break;
        }
        len += got;
        continue;
      }
      final String h = new String(buf, s, end - s, StandardCharsets.ISO_8859_1);
      final Ms2 m = mzxml ? parseMzxml(h) : parseMzml(h);
      if (m != null) {
        ms2.add(m);
      }
      pos = after >= 0 ? after : end;
    }
    return classifySpectra(ms2);
  }

  /** The data type that the headers of MS2 spectra, in acquisition order, say. */
  static Result classifySpectra(List<Ms2> ms2) {
    final int n = ms2.size();
    if (n == 0) {
      return new Result(null, "no MS2 spectra in the part read");
    }
    int thermo = 0, dependent = 0, charged = 0, multi = 0;
    for (Ms2 m : ms2) {
      if (m.filter != null && THERMO_MS2.matcher(m.filter).find()) {
        thermo++;
        if (isDependent(m.filter)) {
          dependent++;
        }
      }
      if (m.charge) {
        charged++;
      }
      if (m.precursors > 1) {
        multi++;
      }
    }
    final List<Ms2> w = new ArrayList<>();
    final List<Double> widths = new ArrayList<>();
    for (Ms2 m : ms2) {
      if (!Double.isNaN(m.lo) && !Double.isNaN(m.hi) && m.hi > m.lo) {
        w.add(m);
        widths.add(m.hi - m.lo);
      }
    }
    final double median = median(widths);
    final boolean wide = median > WIDE_WINDOW;
    final boolean allThermo = thermo == n;
    final String of = " of the " + n + " MS2 spectra read";

    if (allThermo && dependent == n) {
      return new Result(wide ? DDA_PLUS : DDA, "data-dependent scan filter (d) on all" + of + widthText(median, wide));
    }
    if (allThermo && dependent > 0) {
      return new Result(null, "data-dependent scan filter (d) on " + dependent + of + " only");
    }
    if (multi > 0) {
      return new Result(null, "several precursors in " + multi + of);
    }

    // Do the windows step through a range? A drop starts the next cycle. Astral DIA has gaps where empty spectra were
    // left out, so a step of a whole number of widths counts too.
    int nonDrop = 0, consecutive = 0, repeats = 0;
    for (int i = 1; i < w.size(); i++) {
      final Ms2 p = w.get(i - 1), q = w.get(i);
      if (q.lo < p.lo - 1e-6) {
        continue;
      }
      nonDrop++;
      final double width = p.hi - p.lo, step = (q.lo - p.lo) / width, k = Math.rint(step);
      if (Math.abs(q.lo - p.hi) <= ADJACENT || (k >= 1 && Math.abs(step - k) <= ON_GRID)) {
        consecutive++;
      }
    }
    for (int i = 0; i < w.size(); i++) {
      for (int j = 0; j < i; j++) {
        if (Math.abs(w.get(i).lo - w.get(j).lo) < 1e-3 && Math.abs(w.get(i).hi - w.get(j).hi) < 1e-3) {
          repeats++;
          break;
        }
      }
    }
    final double consecutiveFraction = nonDrop == 0 ? 0 : (double) consecutive / nonDrop;
    final double repeatFraction = w.isEmpty() ? 0 : (double) repeats / w.size();
    if (nonDrop >= 20 && consecutiveFraction >= 0.9) {
      return new Result(DIA, String.format(Locale.ROOT, "isolation windows%s step through a range (%d of %d steps)%s",
          of, consecutive, nonDrop, widthText(median, false)));
    }
    if (allThermo) {
      return new Result(null, "no data-dependent scan filter (d)" + of + ", and their isolation windows do not step through a range");
    }
    // DDA needs evidence of its own: precursor charges, or windows that jump around.
    if (charged >= 0.5 * n && repeatFraction <= 0.5) {
      return new Result(wide ? DDA_PLUS : DDA, "precursor charge on " + charged + of + ", windows not stepping through a range"
          + widthText(median, wide));
    }
    if (w.size() >= 20 && repeatFraction <= 0.1 && consecutiveFraction < 0.3) {
      return new Result(wide ? DDA_PLUS : DDA, "isolation windows" + of + " jump around" + widthText(median, wide));
    }
    return new Result(null, "the " + n + " MS2 spectra read do not decide");
  }

  /** Whether a Thermo scan filter marks a data-dependent scan: a "d" token before the scan type. */
  static boolean isDependent(String filter) {
    for (String tok : filter.trim().split("\\s+")) {
      if (tok.equals("d")) {
        return true;
      }
      if (tok.equalsIgnoreCase("Full") || tok.contains("@") || tok.startsWith("ms")) {
        break;
      }
    }
    return false;
  }

  /**
   * An mzML spectrum's header, up to its peak list; null when it is not MS2. Looks up only the terms it needs, by plain
   * search: msconvert writes headers of several KB, and parsing every term of every spectrum took most of the time.
   */
  static Ms2 parseMzml(String h) {
    if (parseInt(cvValue(h, MS_LEVEL_TERM, 0)) != 2) {
      return null;
    }
    final Ms2 m = new Ms2();
    final String filter = cvValue(h, FILTER_TERM, 0); // MSFragger writes it empty
    m.filter = filter == null || filter.isBlank() ? null : filter;
    // the first precursor's isolation window
    final double target = parse(cvValue(h, TARGET_TERM, 0)), lower = parse(cvValue(h, LOWER_TERM, 0)), upper = parse(cvValue(h, UPPER_TERM, 0));
    if (!Double.isNaN(target) && !Double.isNaN(lower) && !Double.isNaN(upper)) {
      m.lo = target - lower;
      m.hi = target + upper;
    }
    for (int at = h.indexOf(CHARGE_TERM); at >= 0 && !m.charge; at = h.indexOf(CHARGE_TERM, at + 1)) {
      final String z = valueAt(h, at);
      m.charge = z != null && !z.isBlank() && !z.equals("0");
    }
    for (int at = h.indexOf("<precursor"); at >= 0; at = h.indexOf("<precursor", at + 1)) {
      final int after = at + "<precursor".length();
      if (after < h.length() && (h.charAt(after) == '>' || Character.isWhitespace(h.charAt(after)))) {
        m.precursors++;
      }
    }
    return m;
  }

  private static final String MS_LEVEL_TERM = term("MS:1000511"), FILTER_TERM = term("MS:1000512"),
      TARGET_TERM = term("MS:1000827"), LOWER_TERM = term("MS:1000828"), UPPER_TERM = term("MS:1000829"),
      CHARGE_TERM = term("MS:1000041");

  private static String term(String accession) {
    return "accession=\"" + accession + "\"";
  }

  /** The value of the first element from {@code from} that has the term, or null. */
  private static String cvValue(String h, String term, int from) {
    final int at = h.indexOf(term, from);
    return at < 0 ? null : valueAt(h, at);
  }

  /** The value attribute of the element around {@code at}, or null. */
  private static String valueAt(String h, int at) {
    final int start = h.lastIndexOf('<', at), end = h.indexOf('>', at);
    if (start < 0 || end < 0) {
      return null;
    }
    for (int v = h.indexOf("value=\"", start); v >= 0 && v < end; v = h.indexOf("value=\"", v + 1)) {
      if (Character.isWhitespace(h.charAt(v - 1))) {
        final int q = v + "value=\"".length(), close = h.indexOf('"', q);
        return close < 0 || close > end ? null : h.substring(q, close);
      }
    }
    return null;
  }

  private static int parseInt(String s) {
    if (s == null) {
      return -1;
    }
    try {
      return Integer.parseInt(s.trim());
    } catch (NumberFormatException e) {
      return -1;
    }
  }

  /** An mzXML scan's header, up to its peaks; null when it is not MS2. */
  static Ms2 parseMzxml(String h) {
    final Matcher level = MS_LEVEL.matcher(h);
    if (!level.find() || !level.group(1).equals("2")) {
      return null;
    }
    final Ms2 m = new Ms2();
    final Matcher f = FILTER_LINE.matcher(h);
    if (f.find() && !f.group(1).isBlank()) {
      m.filter = f.group(1);
    }
    final Matcher p = PRECURSOR_MZ.matcher(h);
    while (p.find()) {
      m.precursors++;
      if (m.precursors == 1) {
        final double mz = parse(p.group(2));
        final Matcher wd = WINDOW_WIDENESS.matcher(p.group(1));
        if (wd.find()) {
          final double w = parse(wd.group(1));
          if (w > 0) {
            m.lo = mz - w / 2;
            m.hi = mz + w / 2;
          }
        }
        final Matcher z = PRECURSOR_CHARGE.matcher(p.group(1));
        if (z.find() && !z.group(1).equals("0")) {
          m.charge = true;
        }
      }
    }
    return m;
  }

  // ------------------------------------------------------------------------------------------------ warm-up

  /**
   * Loads the SQLite driver and runs the readers on made-up data in a background thread, so that the first files added
   * are read at once: the driver's first load takes about a second, and the readers are slow until compiled.
   */
  public static void warmUpInBackground() {
    final Thread t = new Thread(() -> {
      final long t0 = System.nanoTime();
      try {
        warmUp();
        log.debug("Data type detection warmed up in {} ms", (System.nanoTime() - t0) / 1_000_000);
      } catch (Throwable e) {
        log.debug("Data type detection warm-up failed", e);
      }
    }, "data-type-detection-warm-up");
    t.setDaemon(true);
    t.setPriority(Thread.MIN_PRIORITY);
    t.start();
  }

  static void warmUp() throws Exception {
    try {
      loadSqlite();
      try (Connection c = DriverManager.getConnection("jdbc:sqlite::memory:")) {
        try (Statement st = c.createStatement()) {
          st.execute("CREATE TABLE Frames (Id INTEGER, MsMsType INTEGER)");
          st.execute("INSERT INTO Frames VALUES (1, 0), (2, 8)");
          st.execute("CREATE TABLE PasefFrameMsMsInfo (Frame INTEGER, IsolationWidth REAL)");
          st.execute("INSERT INTO PasefFrameMsMsInfo VALUES (2, 2.0)");
        }
        for (int i = 0; i < 3; i++) {
          bruker(c);
        }
      }
    } catch (SQLException e) {
      log.debug("SQLite warm-up failed", e);
    }
    final byte[] mzml = syntheticMzml(400, 16000);
    for (int i = 0; i < 30; i++) {
      spectra(bytes(mzml), false);
    }
    final byte[] noMethod = new byte[1 << 20];
    final String method = "Scan Event 1\nData Dependent Settings\nIsolation Window = 1.6\n";
    for (int i = 0; i < 5; i++) {
      thermo(bytes(noMethod));
      classifyMethod(method);
    }
  }

  /** An mzML of {@code n} spectra, every 51st MS1, whose MS2 windows step through 400-800 m/z, with peak data of {@code peakChars}. */
  static byte[] syntheticMzml(int n, int peakChars) {
    final ByteArrayOutputStream o = new ByteArrayOutputStream(n * (peakChars + 1000));
    final StringBuilder sb = new StringBuilder("<mzML><run><spectrumList count=\"").append(n).append("\">");
    final String peaks = "Q".repeat(peakChars);
    for (int i = 0; i < n; i++) {
      final double target = 404 + (i % 50) * 8;
      sb.append("<spectrum index=\"").append(i).append("\">")
          .append("<cvParam cvRef=\"MS\" accession=\"MS:1000511\" name=\"ms level\" value=\"").append(i % 51 == 0 ? 1 : 2).append("\"/>")
          .append("<cvParam cvRef=\"MS\" accession=\"MS:1000512\" name=\"filter string\" value=\"FTMS + p NSI Full ms2 ")
          .append(target).append("@hcd30.00 [100-2000]\"/>")
          .append("<precursorList count=\"1\"><precursor><isolationWindow>")
          .append("<cvParam accession=\"MS:1000827\" value=\"").append(target).append("\"/>")
          .append("<cvParam accession=\"MS:1000828\" value=\"4\"/><cvParam accession=\"MS:1000829\" value=\"4\"/>")
          .append("</isolationWindow></precursor></precursorList>")
          .append("<binaryDataArrayList count=\"1\"><binaryDataArray><binary>").append(peaks)
          .append("</binary></binaryDataArray></binaryDataArrayList></spectrum>");
      o.writeBytes(sb.toString().getBytes(StandardCharsets.ISO_8859_1));
      sb.setLength(0);
    }
    o.writeBytes("</spectrumList></run></mzML>".getBytes(StandardCharsets.ISO_8859_1));
    return o.toByteArray();
  }

  // ------------------------------------------------------------------------------------------------ reading

  /** Positional reads, from a file or, to warm up and test, from memory. */
  interface Bytes {

    long size() throws IOException;

    /** Reads into {@code dst} from {@code pos}; -1 at the end. */
    int read(ByteBuffer dst, long pos) throws IOException;
  }

  static Bytes bytes(FileChannel ch, BooleanSupplier stop) {
    return new Bytes() {
      @Override
      public long size() throws IOException {
        return ch.size();
      }

      @Override
      public int read(ByteBuffer dst, long pos) throws IOException {
        if (stop.getAsBoolean()) {
          throw new Stopped();
        }
        return ch.read(dst, pos);
      }
    };
  }

  /** Reading stopped ({@link Batch#stop}). */
  private static final class Stopped extends IOException {

    Stopped() {
      super(STOPPED, null);
    }
  }

  static Bytes bytes(byte[] a) {
    return new Bytes() {
      @Override
      public long size() {
        return a.length;
      }

      @Override
      public int read(ByteBuffer dst, long pos) {
        if (pos >= a.length) {
          return -1;
        }
        final int k = (int) Math.min(dst.remaining(), a.length - pos);
        dst.put(a, (int) pos, k);
        return k;
      }
    };
  }

  /** Up to {@code len} bytes from {@code pos}; fewer at the end of the file. */
  static byte[] readAt(Bytes src, long pos, int len) throws IOException {
    final long size = src.size();
    if (pos >= size || len <= 0) {
      return new byte[0];
    }
    final byte[] b = new byte[(int) Math.min(len, size - pos)];
    final int got = readInto(src, pos, b, 0, b.length);
    return got == b.length ? b : Arrays.copyOf(b, Math.max(0, got));
  }

  /** Reads up to {@code len} bytes from {@code pos} into {@code dst} at {@code off}; returns how many. */
  static int readInto(Bytes src, long pos, byte[] dst, int off, int len) throws IOException {
    final ByteBuffer bb = ByteBuffer.wrap(dst, off, len);
    while (bb.hasRemaining()) {
      if (src.read(bb, pos + (bb.position() - off)) < 0) {
        break;
      }
    }
    return bb.position() - off;
  }

  static int indexOf(byte[] h, int from, int to, byte[] n) {
    final byte n0 = n[0];
    outer:
    for (int i = Math.max(from, 0), last = to - n.length; i <= last; i++) {
      if (h[i] != n0) {
        continue;
      }
      for (int j = 1; j < n.length; j++) {
        if (h[i + j] != n[j]) {
          continue outer;
        }
      }
      return i;
    }
    return -1;
  }

  static double median(List<Double> v) {
    if (v.isEmpty()) {
      return Double.NaN;
    }
    final List<Double> s = new ArrayList<>(v);
    Collections.sort(s);
    final int m = s.size() / 2;
    return s.size() % 2 == 1 ? s.get(m) : (s.get(m - 1) + s.get(m)) / 2;
  }

  private static String widthText(double median, boolean wide) {
    return Double.isNaN(median) ? "" : String.format(Locale.ROOT, ", median isolation window %.1f Th%s", median, wide ? ", wider than 4 Th" : "");
  }

  private static double parse(String s) {
    if (s == null) {
      return Double.NaN;
    }
    try {
      return Double.parseDouble(s);
    } catch (NumberFormatException e) {
      return Double.NaN;
    }
  }

  private static byte[] latin1(String s) {
    return s.getBytes(StandardCharsets.ISO_8859_1);
  }

  /** Runs the tasks given on {@code executor}, at most {@code n} of them at a time, in the order given. */
  static Executor limited(Executor executor, int n) {
    final Queue<Runnable> waiting = new ArrayDeque<>();
    final int[] running = {0};
    return new Executor() {
      @Override
      public void execute(Runnable task) {
        synchronized (waiting) {
          waiting.add(task);
        }
        next();
      }

      private void next() {
        final Runnable task;
        synchronized (waiting) {
          if (running[0] >= n || waiting.isEmpty()) {
            return;
          }
          task = waiting.poll();
          running[0]++;
        }
        executor.execute(() -> {
          try {
            task.run();
          } finally {
            synchronized (waiting) {
              running[0]--;
            }
            next();
          }
        });
      }
    };
  }

  /** Daemon threads, so that they never keep FragPipe running. */
  private static final class Pool {

    private static final AtomicInteger COUNT = new AtomicInteger();
    static final ExecutorService EXECUTOR = Executors.newFixedThreadPool(THREADS, r -> {
      final Thread t = new Thread(r, "data-type-detection-" + COUNT.incrementAndGet());
      t.setDaemon(true);
      return t;
    });
  }
}
