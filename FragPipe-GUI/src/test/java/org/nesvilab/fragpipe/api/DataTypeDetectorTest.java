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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.sql.Connection;
import java.sql.DriverManager;
import java.sql.Statement;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.Executor;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.IntFunction;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.DataTypeDetector.Result;

/**
 * DDA, DDA+ and DIA told apart from made-up files shaped as the instruments and converters write them: Bruker
 * analysis.tdf frame types, the instrument method inside a Thermo .raw file, and the MS2 spectra of mzML and mzXML.
 */
public class DataTypeDetectorTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  // ------------------------------------------------------------------------------------------------ mzML

  /** What an mzML spectrum says; null fields are left out. */
  private static final class Spec {
    int msLevel = 2;
    String filter;
    double target = Double.NaN, lower = Double.NaN, upper = Double.NaN;
    Integer charge;
    int precursors = 1;

    static Spec ms1() {
      Spec s = new Spec();
      s.msLevel = 1;
      s.precursors = 0;
      return s;
    }

    static Spec ms2(String filter, double target, double halfWidth, Integer charge) {
      return ms2(filter, target, halfWidth, halfWidth, charge);
    }

    static Spec ms2(String filter, double target, double lower, double upper, Integer charge) {
      Spec s = new Spec();
      s.filter = filter;
      s.target = target;
      s.lower = lower;
      s.upper = upper;
      s.charge = charge;
      return s;
    }
  }

  private static final String DDA_FILTER = "FTMS + c NSI d Full ms2 %.4f@hcd28.00 [110.0000-2000.0000]";
  private static final String DIA_FILTER = "FTMS + p NSI Full ms2 %.4f@hcd27.00 [145.0000-1450.0000]";
  private static final String MS1_FILTER = "FTMS + p NSI Full ms [350.0000-1650.0000]";

  private static String f(String format, double v) {
    return String.format(java.util.Locale.ROOT, format, v);
  }

  private static String mzml(String header, List<Spec> spectra, int peakChars) {
    StringBuilder sb = new StringBuilder("<?xml version=\"1.0\" encoding=\"utf-8\"?>\n<indexedmzML><mzML version=\"1.1.0\">\n");
    sb.append(header);
    sb.append("<run id=\"run\"><spectrumList count=\"").append(spectra.size()).append("\" defaultDataProcessingRef=\"pwiz\">\n");
    String peaks = "A".repeat(peakChars);
    for (int i = 0; i < spectra.size(); i++) {
      Spec s = spectra.get(i);
      sb.append("<spectrum index=\"").append(i).append("\" id=\"scan=").append(i + 1).append("\" defaultArrayLength=\"10\">\n");
      sb.append("<cvParam cvRef=\"MS\" accession=\"MS:1000511\" name=\"ms level\" value=\"").append(s.msLevel).append("\"/>\n");
      sb.append("<scanList count=\"1\"><scan>");
      String filter = s.filter;
      if (filter != null) {
        sb.append("<cvParam cvRef=\"MS\" accession=\"MS:1000512\" name=\"filter string\" value=\"").append(filter).append("\"/>");
      }
      sb.append("</scan></scanList>\n");
      if (s.precursors > 0) {
        sb.append("<precursorList count=\"").append(s.precursors).append("\">");
        for (int k = 0; k < s.precursors; k++) {
          sb.append("<precursor spectrumRef=\"scan=1\"><isolationWindow>");
          if (!Double.isNaN(s.target)) {
            sb.append("<cvParam cvRef=\"MS\" accession=\"MS:1000827\" name=\"isolation window target m/z\" value=\"").append(s.target + 10 * k).append("\"/>");
            sb.append("<cvParam cvRef=\"MS\" accession=\"MS:1000828\" name=\"isolation window lower offset\" value=\"").append(s.lower).append("\"/>");
            sb.append("<cvParam cvRef=\"MS\" accession=\"MS:1000829\" name=\"isolation window upper offset\" value=\"").append(s.upper).append("\"/>");
          }
          sb.append("</isolationWindow><selectedIonList count=\"1\"><selectedIon>");
          if (s.charge != null) {
            sb.append("<cvParam cvRef=\"MS\" accession=\"MS:1000041\" name=\"charge state\" value=\"").append(s.charge).append("\"/>");
          }
          sb.append("</selectedIon></selectedIonList></precursor>");
        }
        sb.append("</precursorList>\n");
      }
      sb.append("<binaryDataArrayList count=\"2\"><binaryDataArray encodedLength=\"").append(peakChars).append("\"><binary>")
          .append(peaks).append("</binary></binaryDataArray></binaryDataArrayList>\n</spectrum>\n");
    }
    sb.append("</spectrumList></run></mzML></indexedmzML>\n");
    return sb.toString();
  }

  private Path write(String name, String content) throws IOException {
    Path p = tmp.getRoot().toPath().resolve(name);
    Files.write(p, content.getBytes(StandardCharsets.ISO_8859_1));
    return p;
  }

  private Result mzmlResult(List<Spec> spectra) throws IOException {
    return DataTypeDetector.detect(write("run.mzML", mzml("", spectra, 300)));
  }

  /** {@code n} MS2 spectra made by {@code ms2}, with an MS1 spectrum before every tenth. */
  private static List<Spec> cycle(int n, IntFunction<Spec> ms2) {
    List<Spec> out = new ArrayList<>();
    for (int i = 0; i < n; i++) {
      if (i % 10 == 0) {
        Spec ms1 = Spec.ms1();
        ms1.filter = MS1_FILTER;
        out.add(ms1);
      }
      out.add(ms2.apply(i));
    }
    return out;
  }

  /** Precursor m/z that jump around, as data-dependent picks do. */
  private static double picked(int i) {
    return 400 + ((i * 7919L) % 600) + (i % 3) * 0.37;
  }

  @Test
  public void thermoDataDependentFiltersAreDda() throws IOException {
    Result r = mzmlResult(cycle(60, i -> Spec.ms2(f(DDA_FILTER, picked(i)), picked(i), 0.8, 2)));
    assertEquals(r.toString(), "DDA", r.dataType);
  }

  @Test
  public void thermoDataDependentWithWideWindowsIsDdaPlus() throws IOException {
    Result r = mzmlResult(cycle(60, i -> Spec.ms2(f(DDA_FILTER, picked(i)), picked(i), 4.5, 2)));
    assertEquals(r.toString(), "DDA+", r.dataType);
  }

  @Test
  public void windowsOfExactly4ThAreNotWide() throws IOException {
    Result r = mzmlResult(cycle(60, i -> Spec.ms2(f(DDA_FILTER, picked(i)), picked(i), 2.0, 2)));
    assertEquals(r.toString(), "DDA", r.dataType);
  }

  @Test
  public void thermoWindowsSteppingThroughARangeAreDia() throws IOException {
    Result r = mzmlResult(cycle(60, i -> Spec.ms2(f(DIA_FILTER, 404 + (i % 50) * 8), 404 + (i % 50) * 8, 4, null)));
    assertEquals(r.toString(), "DIA", r.dataType);
  }

  @Test
  public void windowsWithGapsOfWholeWidthsAreDia() throws IOException {
    // msconvert leaves out empty spectra, so Astral DIA skips windows
    List<Integer> kept = new ArrayList<>();
    for (int k = 0; kept.size() < 60; k++) {
      if (k % 7 != 3) {
        kept.add(k % 150);
      }
    }
    Result r = mzmlResult(cycle(60, i -> {
      double target = 381 + kept.get(i) * 2;
      return Spec.ms2(f("ASTMS + p NSI Full ms2 %.4f@hcd25.00 [150.0000-2000.0000]", target), target, 1, null);
    }));
    assertEquals(r.toString(), "DIA", r.dataType);
  }

  @Test
  public void swathWindowsOverlappingBy1ThAreDia() throws IOException {
    // SCIEX: no filter string, windows of 26 Th that start 25 Th apart
    Result r = mzmlResult(cycle(60, i -> Spec.ms2(null, 412.95 + (i % 24) * 25.0, 12.95, 13.05, null)));
    assertEquals(r.toString(), "DIA", r.dataType);
  }

  @Test
  public void thermoWithoutDependentFilterNorSteppingWindowsIsUndecided() throws IOException {
    // PRM: a few targets, visited in turn
    double[] targets = {512.3, 733.9, 455.1, 621.7, 802.4};
    Result r = mzmlResult(cycle(60, i -> Spec.ms2(f(DIA_FILTER, targets[i % 5]), targets[i % 5], 0.7, null)));
    assertNull(r.toString(), r.dataType);
  }

  @Test
  public void filterOnSomeSpectraOnlyIsUndecided() throws IOException {
    Result r = mzmlResult(cycle(60, i -> Spec.ms2(f(i % 2 == 0 ? DDA_FILTER : DIA_FILTER, picked(i)), picked(i), 0.8, 2)));
    assertNull(r.toString(), r.dataType);
  }

  @Test
  public void chargedPrecursorsWithoutFiltersAreDda() throws IOException {
    Result r = mzmlResult(cycle(60, i -> Spec.ms2(null, picked(i), 1.0, 2 + i % 3)));
    assertEquals(r.toString(), "DDA", r.dataType);
  }

  @Test
  public void precursorsPickedTwiceAreStillDda() throws IOException {
    // ddaPASEF picks a precursor again in a later frame
    Result r = mzmlResult(cycle(60, i -> Spec.ms2(null, picked(i / 2), 1.0, 2)));
    assertEquals(r.toString(), "DDA", r.dataType);
  }

  @Test
  public void windowsJumpingAroundWithoutChargesAreDda() throws IOException {
    Result r = mzmlResult(cycle(60, i -> Spec.ms2(null, picked(i), 1.0, null)));
    assertEquals(r.toString(), "DDA", r.dataType);
  }

  @Test
  public void severalPrecursorsPerSpectrumAreUndecided() throws IOException {
    Result r = mzmlResult(cycle(60, i -> {
      Spec s = Spec.ms2(null, 404 + (i % 50) * 8, 4, null);
      s.precursors = 2;
      return s;
    }));
    assertNull(r.toString(), r.dataType);
  }

  @Test
  public void noMs2IsUndecided() throws IOException {
    List<Spec> spectra = new ArrayList<>();
    for (int i = 0; i < 30; i++) {
      spectra.add(Spec.ms1());
    }
    Result r = mzmlResult(spectra);
    assertNull(r.toString(), r.dataType);
    assertTrue(r.evidence, r.evidence.contains("no MS2"));
  }

  @Test
  public void spectraWithoutWindowsAreUndecided() throws IOException {
    // old Waters mzML: no isolation window, no charge
    Result r = mzmlResult(cycle(60, i -> Spec.ms2(null, Double.NaN, Double.NaN, null)));
    assertNull(r.toString(), r.dataType);
  }

  @Test
  public void emptyFilterStringsCountAsNone() throws IOException {
    // MSFragger writes calibrated mzML with empty filter strings
    Result r = mzmlResult(cycle(60, i -> Spec.ms2("", 404 + (i % 50) * 8, 4, null)));
    assertEquals(r.toString(), "DIA", r.dataType);
  }

  @Test
  public void diaTracerOutputIsDda() throws IOException {
    String header = "<softwareList count=\"1\"><software id=\"diaTracer\" version=\"2.2.1\"/></softwareList>\n";
    Result r = DataTypeDetector.detect(write("run_diatracer.mzML",
        mzml(header, cycle(60, i -> Spec.ms2(null, 404 + (i % 50) * 8, 4, null)), 300)));
    assertEquals(r.toString(), "DDA", r.dataType);
  }

  @Test
  public void aLargeFileIsReadFromAThird() throws IOException {
    // MS1 only for the first 8.5 MB, as a DDA run's start can be: reading from the start would find no MS2
    List<Spec> spectra = new ArrayList<>();
    final int peakChars = 16_000;
    for (int i = 0; i < 530; i++) {
      spectra.add(Spec.ms1());
    }
    spectra.addAll(cycle(300, i -> Spec.ms2(f(DDA_FILTER, picked(i)), picked(i), 0.8, 2)));
    Path p = write("large.mzML", mzml("", spectra, peakChars));
    assertTrue(Files.size(p) > 12_000_000);
    Result r = DataTypeDetector.detect(p);
    assertEquals(r.toString(), "DDA", r.dataType);
  }

  @Test
  public void mzxmlDataDependentFiltersAreDda() throws IOException {
    StringBuilder sb = new StringBuilder("<?xml version=\"1.0\"?>\n<mzXML><msRun scanCount=\"66\">\n");
    for (int i = 0; i < 66; i++) {
      if (i % 11 == 0) {
        sb.append("<scan num=\"").append(i + 1).append("\" msLevel=\"1\" filterLine=\"").append(MS1_FILTER)
            .append("\"><peaks precision=\"32\">AAAA</peaks></scan>\n");
      } else {
        double mz = picked(i);
        sb.append("<scan num=\"").append(i + 1).append("\" msLevel=\"2\" filterLine=\"").append(f(DDA_FILTER, mz))
            .append("\"><precursorMz precursorCharge=\"2\" activationMethod=\"HCD\" windowWideness=\"1.6\">").append(mz)
            .append("</precursorMz><peaks precision=\"32\">AAAA</peaks></scan>\n");
      }
    }
    sb.append("</msRun></mzXML>\n");
    Result r = DataTypeDetector.detect(write("run.mzXML", sb.toString()));
    assertEquals(r.toString(), "DDA", r.dataType);
  }

  @Test
  public void mzxmlSteppingWindowsAreDia() throws IOException {
    StringBuilder sb = new StringBuilder("<?xml version=\"1.0\"?>\n<mzXML><msRun scanCount=\"60\">\n");
    for (int i = 0; i < 60; i++) {
      sb.append("<scan num=\"").append(i + 1).append("\" msLevel=\"2\"><precursorMz windowWideness=\"25\">")
          .append(412.5 + (i % 24) * 25).append("</precursorMz><peaks precision=\"32\">AAAA</peaks></scan>\n");
    }
    sb.append("</msRun></mzXML>\n");
    Result r = DataTypeDetector.detect(write("run.mzXML", sb.toString()));
    assertEquals(r.toString(), "DIA", r.dataType);
  }

  @Test
  public void thermoScanFilterDependentToken() {
    assertTrue(DataTypeDetector.isDependent("FTMS + c NSI d Full ms2 500.00@hcd28.00 [110.00-2000.00]"));
    assertTrue(DataTypeDetector.isDependent("ITMS + c NSI r d Full ms2 500.00@cid35.00 [110.00-2000.00]"));
    assertFalse(DataTypeDetector.isDependent("FTMS + p NSI Full ms2 500.00@hcd28.00 [110.00-2000.00]"));
    assertFalse(DataTypeDetector.isDependent("FTMS + p NSI Full ms2 d@hcd28.00 [110.00-2000.00]"));
  }

  // ------------------------------------------------------------------------------------------------ Bruker .d

  private Path brukerRun(String name, int[] msMsTypes, double[] widths) throws Exception {
    Path d = tmp.newFolder(name).toPath();
    try (Connection c = DriverManager.getConnection("jdbc:sqlite:" + d.resolve("analysis.tdf"));
        Statement st = c.createStatement()) {
      c.setAutoCommit(false); // one write, not one per row
      st.execute("CREATE TABLE Frames (Id INTEGER PRIMARY KEY, Time REAL, MsMsType INTEGER)");
      for (int i = 0; i < msMsTypes.length; i++) {
        st.execute("INSERT INTO Frames VALUES (" + (i + 1) + ", " + i * 0.1 + ", " + msMsTypes[i] + ")");
      }
      if (widths != null) {
        st.execute("CREATE TABLE PasefFrameMsMsInfo (Frame INTEGER, ScanNumBegin INTEGER, ScanNumEnd INTEGER, "
            + "IsolationMz REAL, IsolationWidth REAL, CollisionEnergy REAL, Precursor INTEGER)");
        for (int i = 0; i < widths.length; i++) {
          st.execute("INSERT INTO PasefFrameMsMsInfo VALUES (2, 100, 200, 600.0, " + widths[i] + ", 30.0, " + (i + 1) + ")");
        }
      }
      c.commit();
    }
    return d;
  }

  private static int[] frames(int... cycle) {
    int[] out = new int[cycle.length * 20];
    for (int i = 0; i < out.length; i++) {
      out[i] = cycle[i % cycle.length];
    }
    return out;
  }

  @Test
  public void diaPasefIsDia() throws Exception {
    Result r = DataTypeDetector.detect(brukerRun("dia.d", frames(0, 9, 9, 9), null));
    assertEquals(r.toString(), "DIA", r.dataType);
  }

  @Test
  public void ddaPasefIsDda() throws Exception {
    Result r = DataTypeDetector.detect(brukerRun("dda.d", frames(0, 8, 8, 8), new double[]{2, 2, 3}));
    assertEquals(r.toString(), "DDA", r.dataType);
  }

  @Test
  public void ddaPasefWithWideWindowsIsDdaPlus() throws Exception {
    Result r = DataTypeDetector.detect(brukerRun("wide.d", frames(0, 8, 8), new double[]{6, 6, 3}));
    assertEquals(r.toString(), "DDA+", r.dataType);
  }

  @Test
  public void ddaPasefWithWindowsOfExactly4ThIsDda() throws Exception {
    Result r = DataTypeDetector.detect(brukerRun("four.d", frames(0, 8, 8), new double[]{4, 4, 4}));
    assertEquals(r.toString(), "DDA", r.dataType);
  }

  @Test
  public void ddaPasefWithMsnFramesIsDda() throws Exception {
    Result r = DataTypeDetector.detect(brukerRun("msn.d", frames(0, 8, 3), new double[]{2}));
    assertEquals(r.toString(), "DDA", r.dataType);
  }

  @Test
  public void ddaPasefWithoutWidthsIsDda() throws Exception {
    Result r = DataTypeDetector.detect(brukerRun("nowidths.d", frames(0, 8, 8), null));
    assertEquals(r.toString(), "DDA", r.dataType);
  }

  @Test
  public void prmPasefIsUndecided() throws Exception {
    assertNull(DataTypeDetector.detect(brukerRun("prm.d", frames(0, 10), null)).dataType);
  }

  @Test
  public void ddaAndDiaPasefTogetherAreUndecided() throws Exception {
    assertNull(DataTypeDetector.detect(brukerRun("both.d", frames(0, 8, 9), new double[]{2})).dataType);
  }

  @Test
  public void ms1OnlyIsUndecided() throws Exception {
    assertNull(DataTypeDetector.detect(brukerRun("ms1.d", frames(0), null)).dataType);
  }

  @Test
  public void aFolderWithoutAnalysisTdfIsUndecided() throws IOException {
    Result r = DataTypeDetector.detect(tmp.newFolder("agilent.d").toPath());
    assertNull(r.dataType);
    assertTrue(r.evidence, r.evidence.contains("analysis.tdf"));
  }

  @Test
  public void readingABrukerRunWritesNothing() throws Exception {
    Path d = brukerRun("untouched.d", frames(0, 9), null);
    Path tdf = d.resolve("analysis.tdf");
    long modified = Files.getLastModifiedTime(tdf).toMillis(), size = Files.size(tdf);
    assertEquals("DIA", DataTypeDetector.detect(d).dataType);
    try (Stream<Path> files = Files.list(d)) {
      assertEquals(List.of("analysis.tdf"), files.map(p -> p.getFileName().toString()).collect(Collectors.toList()));
    }
    assertEquals(modified, Files.getLastModifiedTime(tdf).toMillis());
    assertEquals(size, Files.size(tdf));
  }

  // ------------------------------------------------------------------------------------------------ Thermo .raw

  private static final String DDA_METHOD = String.join("\n",
      "Method of Instrument",
      "Global Settings",
      "\tAdvanced Peak Determination = True",
      "Experiment 1",
      "\tScan MasterScan",
      "\t\tOrbitrap Resolution = 120000",
      "\tFilters",
      "\t\tCharge State",
      "\tData Dependent",
      "\t\tData Dependent Mode = Cycle Time",
      "\tScan ddMSnScan",
      "\t\tMSn Level = 2",
      "\t\tIsolation Mode = Quadrupole",
      "\t\tIsolation Window (m/z) = 1.6",
      "");

  private static String ddaMethod(String... windows) {
    StringBuilder sb = new StringBuilder("Method of Instrument\nExperiment 1\n\tScan MasterScan\n\tData Dependent\n");
    for (String w : windows) {
      sb.append("\tScan ddMSnScan\n\t\tIsolation Window (m/z) = ").append(w).append('\n');
    }
    return sb.toString();
  }

  private static String tmsnMethod(double[] centers, double width) {
    StringBuilder sb = new StringBuilder("Method of Instrument\nExperiment 1\n\tScan MasterScan\n\tScan tMSn\n")
        .append("\t\tIsolation Window = ").append(width).append('\n')
        .append("\t\tScan Range Mode = Define m/z Range\n") // not the scan the mass list belongs to
        .append(">>>>>>>>>>>>> Mass List Table <<<<<<<<<<<<<<\n")
        .append("   CompoundName|        Formula| AdductPositive|            m/z|              z|  t start (min)|   t stop (min)|\n");
    for (double c : centers) {
      sb.append("               |               |             +H|").append(String.format(java.util.Locale.ROOT, "%15.2f", c))
          .append("|              2|              0|            120|\n");
    }
    return sb.append(">>>>>>>>>>>>> End Mass List Table <<<<<<<<<<<<<<\n").toString();
  }

  @Test
  public void dataDependentMethodIsDda() {
    Result r = DataTypeDetector.classifyMethod(DDA_METHOD);
    assertEquals(r.toString(), "DDA", r.dataType);
  }

  @Test
  public void dataDependentMethodWithEveryWindowWideIsDdaPlus() {
    Result r = DataTypeDetector.classifyMethod(ddaMethod("8", "12"));
    assertEquals(r.toString(), "DDA+", r.dataType);
  }

  @Test
  public void dataDependentMethodWithOneNarrowWindowIsDda() {
    assertEquals("DDA", DataTypeDetector.classifyMethod(ddaMethod("8", "1.6")).dataType);
    assertEquals("DDA", DataTypeDetector.classifyMethod(ddaMethod("4")).dataType);
  }

  @Test
  public void diaMethodIsDia() {
    Result r = DataTypeDetector.classifyMethod("Method\nExperiment Name = DIA\n\tScan DIA\n\t\tIsolation Window (m/z) = 8\n");
    assertEquals(r.toString(), "DIA", r.dataType);
  }

  @Test
  public void targetedWindowsTilingARangeAreDia() {
    double[] centers = new double[24];
    for (int i = 0; i < centers.length; i++) {
      centers[i] = 412.5 + 25 * i;
    }
    Result r = DataTypeDetector.classifyMethod(tmsnMethod(centers, 25));
    assertEquals(r.toString(), "DIA", r.dataType);
  }

  @Test
  public void targetedWindowsNotTilingAreUndecided() {
    Result r = DataTypeDetector.classifyMethod(tmsnMethod(new double[]{512.3, 733.9, 455.1, 621.7, 802.4, 690.2}, 1.6));
    assertNull(r.toString(), r.dataType);
  }

  @Test
  public void methodWithBothWordingsIsUndecided() {
    assertNull(DataTypeDetector.classifyMethod(DDA_METHOD + "Experiment 2\n\tScan DIA\n").dataType);
  }

  @Test
  public void methodWithNeitherWordingIsUndecided() {
    assertNull(DataTypeDetector.classifyMethod("Method\nExperiment 1\n\tScan Full MS\n").dataType);
    assertNull(DataTypeDetector.classifyMethod("").dataType);
  }

  /** A .raw file: a made-up file header, the method at {@code offset}, and more bytes after it. */
  private Path raw(String name, int offset, byte[] method) throws IOException {
    byte[] b = new byte[offset + method.length + 20_000];
    for (int i = 0; i < offset; i++) {
      b[i] = (byte) (i * 31 + 7);
    }
    System.arraycopy(method, 0, b, offset, method.length);
    Path p = tmp.getRoot().toPath().resolve(name);
    Files.write(p, b);
    return p;
  }

  private static byte[] method(String instrumentText) {
    return CompoundFileWriter.write(Arrays.asList(
        CompoundFileWriter.text("Instrument", instrumentText),
        new CompoundFileWriter.Stream("Instrument2", "Data", ("Scan DIA " + "x".repeat(5000)).getBytes(StandardCharsets.UTF_16LE)),
        CompoundFileWriter.text("LC", "Pump settings, Flow = 300 nl/min, Gradient of 60 min, Column oven 50 C")));
  }

  private static String padded(String text) {
    // over 4096 bytes in UTF-16, so the stream is in sectors of its own rather than in the mini stream
    return text + "\n" + "\tComment = ".concat("-".repeat(3000)) + "\n";
  }

  @Test
  public void rawFileWithDataDependentMethodIsDda() throws IOException {
    Result r = DataTypeDetector.detect(raw("dda.raw", 6000, method(padded(DDA_METHOD))));
    assertEquals(r.toString(), "DDA", r.dataType);
  }

  @Test
  public void rawFileWithMethodInTheMiniStreamIsRead() throws IOException {
    Result r = DataTypeDetector.detect(raw("small.raw", 6000, method("Experiment Name = DIA\n\tScan DIA\n\tIsolation Window (m/z) = 8\n")));
    assertEquals(r.toString(), "DIA", r.dataType);
  }

  @Test
  public void methodAcrossAChunkBoundaryIsFound() throws IOException {
    for (int offset : new int[]{DataTypeDetector.METHOD_CHUNK - 3, DataTypeDetector.METHOD_CHUNK - 20, DataTypeDetector.METHOD_CHUNK + 5}) {
      Result r = DataTypeDetector.detect(raw("edge" + offset + ".raw", offset, method(padded(DDA_METHOD))));
      assertEquals(offset + ": " + r, "DDA", r.dataType);
    }
  }

  @Test
  public void magicWithoutByteOrderMarkIsSkipped() throws IOException {
    byte[] m = method(padded(DDA_METHOD));
    byte[] decoy = Arrays.copyOf(m, 64);
    decoy[28] = 0;
    byte[] both = new byte[1000 + m.length];
    System.arraycopy(decoy, 0, both, 0, decoy.length);
    System.arraycopy(m, 0, both, 1000, m.length);
    Result r = DataTypeDetector.detect(raw("decoy.raw", 3000, both));
    assertEquals(r.toString(), "DDA", r.dataType);
  }

  @Test
  public void rawFileWithoutMethodIsUndecided() throws IOException {
    Result r = DataTypeDetector.detect(raw("nomethod.raw", 100_000, new byte[0]));
    assertNull(r.dataType);
    assertTrue(r.evidence, r.evidence.contains("no instrument method"));
  }

  @Test
  public void compoundFileReadsEachStream() throws IOException {
    byte[] m = method(padded(DDA_METHOD));
    CompoundFile cf = new CompoundFile(DataTypeDetector.bytes(m), 0);
    List<String> paths = new ArrayList<>();
    for (CompoundFile.Entry e : cf.streams()) {
      paths.add(e.path);
    }
    assertEquals(Arrays.asList("/Instrument/Text", "/Instrument2/Data", "/LC/Text"), paths.stream().sorted().collect(Collectors.toList()));
    for (CompoundFile.Entry e : cf.streams()) {
      String text = new String(cf.read(e), StandardCharsets.UTF_16LE);
      if (e.path.equals("/LC/Text")) {
        assertTrue(text.startsWith("Pump settings"));
      } else if (e.path.equals("/Instrument/Text")) {
        assertEquals(padded(DDA_METHOD), text);
      }
    }
  }

  // ------------------------------------------------------------------------------------------------ others

  @Test
  public void mgfIsDda() throws IOException {
    assertEquals("DDA", DataTypeDetector.detect(write("DIA_run.mgf", "BEGIN IONS\nEND IONS\n")).dataType);
  }

  @Test
  public void otherFileTypesAreUndecided() throws IOException {
    assertNull(DataTypeDetector.detect(write("run.wiff", "x")).dataType);
    assertNull(DataTypeDetector.detect(tmp.getRoot().toPath().resolve("missing.mzML")).dataType);
  }

  @Test
  public void stoppingLeavesTheFilesNotReadYetUndecided() throws IOException {
    List<Path> paths = Arrays.asList(write("a.mgf", "x"), write("b.mgf", "x"), write("a.mgf", "x"));
    List<Runnable> queued = new ArrayList<>();
    DataTypeDetector.Batch batch = DataTypeDetector.start(paths, queued::add); // runs nothing until told
    assertEquals("each file once", 2, batch.size());
    assertEquals(0, batch.done());
    assertFalse(batch.isDone());
    batch.stop();
    Map<Path, Result> r = batch.results();
    assertEquals(paths.subList(0, 2), new ArrayList<>(r.keySet()));
    for (Result x : r.values()) {
      assertNull(x.dataType);
      assertEquals(DataTypeDetector.STOPPED, x.evidence);
    }
    queued.forEach(Runnable::run); // the reads the executor starts after Stop read nothing
    assertTrue(batch.isDone());
    assertEquals(2, batch.done());
    assertEquals(DataTypeDetector.STOPPED, batch.results().get(paths.get(0)).evidence);
  }

  @Test
  public void aFileReadBeforeStopKeepsItsDataType() throws IOException {
    List<Path> paths = Arrays.asList(write("a.mgf", "x"), write("b.mgf", "x"));
    List<Runnable> queued = new ArrayList<>();
    DataTypeDetector.Batch batch = DataTypeDetector.start(paths, queued::add);
    queued.get(0).run();
    assertEquals(1, batch.done());
    batch.stop();
    assertEquals("DDA", batch.results().get(paths.get(0)).dataType);
    assertEquals(DataTypeDetector.STOPPED, batch.results().get(paths.get(1)).evidence);
  }

  @Test
  public void aReadInProgressStopsAtItsNextRead() throws IOException {
    Path p = write("run.mzML", "<mzML><run><spectrumList count=\"0\"></spectrumList></run></mzML>");
    Result r = DataTypeDetector.detect(p, () -> true);
    assertNull(r.dataType);
    assertEquals(DataTypeDetector.STOPPED, r.evidence);
  }

  @Test
  public void everyFileIsReadHoweverLongItTakes() throws Exception {
    List<Path> paths = Arrays.asList(write("a.mgf", "x"), write("b.wiff", "x"), write("a.mgf", "x"));
    DataTypeDetector.Batch batch = DataTypeDetector.start(paths);
    assertTrue(batch.await(10_000));
    assertEquals(2, batch.done());
    Map<Path, Result> r = batch.results();
    assertEquals(2, r.size());
    assertEquals("DDA", r.get(paths.get(0)).dataType);
    assertNull(r.get(paths.get(1)).dataType);
    assertEquals(r.toString(), DataTypeDetector.detectAll(paths).toString());
  }

  @Test
  public void aLimitedExecutorRunsAtMostThatManyTasksAtOnce() throws Exception {
    final ExecutorService pool = Executors.newFixedThreadPool(DataTypeDetector.THREADS);
    try {
      for (int n = 1; n <= DataTypeDetector.THREADS; n++) {
        final Executor limited = DataTypeDetector.limited(pool, n);
        final AtomicInteger running = new AtomicInteger(), most = new AtomicInteger();
        final CountDownLatch done = new CountDownLatch(12);
        for (int i = 0; i < 12; i++) {
          limited.execute(() -> {
            most.accumulateAndGet(running.incrementAndGet(), Math::max);
            try {
              Thread.sleep(20);
            } catch (InterruptedException e) {
              Thread.currentThread().interrupt();
            }
            running.decrementAndGet();
            done.countDown();
          });
        }
        assertTrue("every task ran", done.await(10, TimeUnit.SECONDS));
        assertTrue("at most " + n + " at once, was " + most.get(), most.get() <= n);
      }
    } finally {
      pool.shutdownNow();
    }
  }

  @Test
  public void parallelismFromZeroToManyReadsEveryFile() throws Exception {
    List<Path> paths = Arrays.asList(write("a.mgf", "x"), write("b.mgf", "x"), write("c.mgf", "x"));
    for (int threads : new int[] {0, 1, 2, 4, 64}) {
      DataTypeDetector.Batch batch = DataTypeDetector.start(paths, threads);
      assertTrue("threads " + threads, batch.await(10_000));
      for (Result r : batch.results().values()) {
        assertEquals("DDA", r.dataType);
      }
    }
  }

  @Test
  public void warmUpRuns() throws Exception {
    DataTypeDetector.warmUp();
    assertEquals("DIA", DataTypeDetector.spectra(DataTypeDetector.bytes(DataTypeDetector.syntheticMzml(200, 100)), false).dataType);
  }

  @Test
  public void sourceSaysHowTheTypeWasChosen() {
    assertEquals("Detected: diaPASEF frames (MsMsType 9)", new Result("DIA", "diaPASEF frames (MsMsType 9)").source());
    assertEquals("From file name: detection stopped", new Result(null, DataTypeDetector.STOPPED).source());
  }
}
