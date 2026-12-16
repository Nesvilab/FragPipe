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

package org.nesvilab.fragpipe.cmd;

import static org.nesvilab.fragpipe.cmd.CmdPeptideProphet.deleteFiles;
import static org.nesvilab.utils.OsUtils.getOsName;
import static org.nesvilab.utils.OsUtils.isUnix;
import static org.nesvilab.utils.OsUtils.isWindows;

import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.PlatformBinary;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.utils.StringUtils;
import org.nesvilab.utils.SwingUtils;
import java.awt.Component;
import java.io.BufferedWriter;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Map.Entry;
import java.util.Set;
import java.util.TreeSet;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import org.jooq.lambda.Seq;
import org.jooq.lambda.tuple.Tuple2;

/**
 * Runs PTMProphet-rs (a standalone Rust port of PTMProphet for PTM site localization). It reads the {@code pep.xml}
 * files that PSM validation writes and writes a localized {@code interact-*.mod.pep.xml} next to
 * each, before ProteinProphet runs.
 *
 * <p>PTMProphet-rs's input is a <b>file-list</b>: {@code ptmprophet-rs --mods <MODS> [OPTIONS] --filelist
 * <file>}. Each non-blank line pairs one {@code interact-*.pep.xml} with the single mzML run its
 * spectra are read from, tab-separated ({@code <pepxml>\t<mzml>}). PTMProphet-rs no longer derives the
 * mzML path from the pepXML's {@code base_name}, so this command supplies it explicitly — the
 * calibrated/uncalibrated mzML written upstream, matching what PeptideProphet/Percolator reference
 * (see {@link #resolveSpectrumFile(InputLcmsFile, boolean)}). PTMProphet-rs localizes every named file in
 * a single run (each gets its own EM intensity model trained on that file's evidence), writing each
 * result to a sibling {@code interact-*.mod.pep.xml}. So this command writes one file-list and
 * launches a single PTMProphet-rs process.
 *
 * <p>Because each line carries exactly one mzML, PTMProphet-rs needs per-run pepXML: a combined
 * {@code interact.pep.xml} shared by several runs cannot be represented and is rejected in
 * {@link #configure}.
 *
 * <p>The PTMProphet-rs panel exposes options in PTMProphet-rs's own Unix-style flags (e.g. {@code --no-stack
 * --frag-ppm-tol 10 --em 1 --n-ions b --mods STY:79.966331,M:15.9949 --min-prob 0.5}), so
 * {@link #parsePtmProphetRsOpts(String)} simply splits them into command-line arguments (supplying
 * {@code --threads}/{@code --filelist} itself). The panel's "Mods affecting cleavage" combo gives
 * {@code --cleavage-block}, which {@link #configure} adds after the options, typed or default.
 */
public class CmdPtmProphetRs extends CmdBase {

  private static final Pattern pattern2 = Pattern.compile("interact-.+\\.mod\\.pep\\.xml.*");

  public static String NAME = "PTMProphet-rs";
  public static final PlatformBinary BIN = new PlatformBinary(
      "tools/supporting/ptmprophet-rs/windows/ptmprophet-rs.exe", "tools/supporting/ptmprophet-rs/linux/ptmprophet-rs");
  /**
   * The name components.json gives PTMProphet-rs, under which it names the version the log shows:
   * its files carry none.
   */
  public static final String COMPONENT = "ptmprophet-rs";
  private static final String FILELIST_NAME = "filelist_ptmprophet-rs.txt";

  public CmdPtmProphetRs(boolean isRun, Path workDir) {
    super(isRun, workDir);
  }

  @Override
  public String getCmdName() {
    return NAME;
  }

  /**
   * @param cmdLineOpts the options as the PTM site localization panel gives them
   * @param cleavageBlock the {@code --cleavage-block} mode ({@code hard}, {@code soft} or {@code off}); a copy
   *     typed in {@code cmdLineOpts} is dropped. Empty or null: none is given, and PTMProphet-rs uses its
   *     default ({@code off}).
   */
  public boolean configure(Component comp, String cmdLineOpts, String cleavageBlock, List<Tuple2<InputLcmsFile, Path>> lcmsToPepxml, int threads, boolean hasCalibratedMzml, boolean isDryRun) {
    initPreConfig();

    if (!isWindows() && !isUnix()) {
      SwingUtils.showErrorDialog(comp, "PTMProphet-rs does not support " + getOsName() + ". It only supports Windows and Linux.", NAME + " error");
      return false;
    }
    final List<Path> binPath = FragpipeLocations.checkMissing(Seq.of(BIN.forThisPlatform()));
    if (binPath == null || binPath.size() != 1) {
      System.err.println("Could not find PTMProphet-rs's executable file " + BIN.forThisPlatform());
      return false;
    }

    Map<Path, List<Tuple2<InputLcmsFile, Path>>> groupByPepxml = Seq.seq(lcmsToPepxml)
        .groupBy(Tuple2::v2);

    // Pair each input pepXML with the single mzML its spectra are read from — PTMProphet-rs no longer reads
    // the mzML path from inside the pepXML, so we supply it — and delete any pre-existing mod.pep.xml
    // outputs.
    final List<Tuple2<Path, Path>> pepxmlToMzml = new ArrayList<>();
    try {
      final Set<Path> forDeletion = new TreeSet<>();
      for (Entry<Path, List<Tuple2<InputLcmsFile, Path>>> kv : groupByPepxml.entrySet()) {
        Path workDir = kv.getValue().get(0).v1.outputDir(wd);
        // The pepxml lives in its experiment's output dir; build its absolute path for the file-list.
        Path pepxml = workDir.resolve(kv.getKey().getFileName().toString()).normalize();

        // PTMProphet-rs takes exactly one mzML per pepXML, so a combined interact.pep.xml shared by several
        // runs has no valid representation; reject it instead of emitting a broken file-list.
        List<Path> mzmls = Seq.seq(kv.getValue())
            .map(t -> resolveSpectrumFile(t.v1, hasCalibratedMzml))
            .distinct()
            .toList();
        if (mzmls.size() != 1) {
          SwingUtils.showErrorDialog(comp, "PTMProphet-rs needs exactly one spectrum file per pepXML, but " + pepxml
              + " is shared by " + mzmls.size() + " runs (combined pepXML).\n"
              + "Uncheck \"Combined pepXML per experiment / group\" under PeptideProphet in the"
              + " Validation tab so each run gets its own pepXML file, or turn off PTM site localization.", NAME + " error");
          return false;
        }
        pepxmlToMzml.add(new Tuple2<>(pepxml, mzmls.get(0)));

        if (Files.exists(workDir)) { // Dry-run does not create the folders.
          forDeletion.addAll(Files.list(workDir).filter(p -> pattern2.matcher(p.getFileName().toString()).matches()).collect(Collectors.toList()));
        }
      }
      if (!deleteFiles(comp, forDeletion, "mod.pep.xml")) {
        return false;
      }
    } catch (IOException e) {
      e.printStackTrace();
      SwingUtils.showErrorDialog(comp, "Could not prepare the PTMProphet-rs input files: " + e.getMessage(), NAME + " error");
      return false;
    }

    // Order the rows by the first column (the pepXML path) so the file-list is deterministic
    // regardless of the grouping order above.
    pepxmlToMzml.sort(Comparator.comparing((Tuple2<Path, Path> t) -> t.v1.toString()));

    // Write the file-list: one "<pepxml>\t<mzml>" line per input. PTMProphet-rs reads each pepXML's spectra
    // from the paired mzML and writes a sibling interact-*.mod.pep.xml.
    // Skipped on a dry run to keep it side-effect-free (the output dir usually already exists).
    final Path filelist = wd.resolve(FILELIST_NAME);
    if (!isDryRun && Files.exists(filelist.toAbsolutePath().getParent())) {
      try (BufferedWriter w = Files.newBufferedWriter(filelist)) {
        for (Tuple2<Path, Path> e : pepxmlToMzml) {
          w.write(e.v1.toString());
          w.write("\t");
          w.write(e.v2.toString());
          w.write("\n");
        }
      } catch (IOException e) {
        e.printStackTrace();
        SwingUtils.showErrorDialog(comp, "Could not write the PTMProphet-rs file list " + filelist + ": " + e.getMessage(), NAME + " error");
        return false;
      }
    }

    final List<String> cmd = new ArrayList<>();
    cmd.add(binPath.get(0).toAbsolutePath().normalize().toString());
    cmd.addAll(parsePtmProphetRsOpts(cmdLineOpts));
    if (cleavageBlock != null && !cleavageBlock.isBlank()) {
      cmd.add("--cleavage-block");
      cmd.add(cleavageBlock.trim());
    }
    if (threads > 0) {
      cmd.add("--threads");
      cmd.add(String.valueOf(threads));
    }
    cmd.add("--filelist");
    cmd.add(filelist.toAbsolutePath().normalize().toString());

    final ProcessBuilder pb = new ProcessBuilder(cmd);
    pb.directory(wd.toFile());
    pbis.add(new PbiBuilder().setPb(pb).setParallelGroup(ProcessBuilderInfo.GROUP_SEQUENTIAL).create());

    isConfigured = true;
    return true;
  }

  @Override
  public boolean usesPhi() {
    // PTMProphet-rs is a standalone executable; it does not need a Philosopher workspace.
    return false;
  }

  /**
   * Resolve the mzML a pepXML's spectra are read from, mirroring what PeptideProphet/Percolator
   * reference: the {@code _calibrated.mzML} when MSFragger wrote calibrated spectra, the
   * {@code _uncalibrated.mzML} for {@code .raw}/{@code .d} inputs otherwise, and the original file
   * when it is already an mzML/mzXML/MGF. PTMProphet-rs reads spectra from this file directly (it no longer
   * derives the path from the pepXML's {@code base_name}). The path is decided before MSFragger runs, and
   * MSFragger writes no {@code _calibrated.mzML} for a run with too few PSMs to calibrate; PTMProphet-rs
   * 0.1.3 and later then read {@code <base>.mzML}, or else {@code <base>_uncalibrated.mzML}, as
   * {@code RewritePepxml} and {@code PercolatorOutputToPepXML} do.
   */
  private static Path resolveSpectrumFile(InputLcmsFile lcms, boolean hasCalibratedMzml) {
    final String p = lcms.getPath().toAbsolutePath().normalize().toString();
    if (hasCalibratedMzml) {
      return Paths.get(StringUtils.upToLastDot(p) + "_calibrated.mzML");
    }
    final String lower = p.toLowerCase();
    if (lower.endsWith(".raw") || lower.endsWith(".d")) {
      return Paths.get(StringUtils.upToLastDot(p) + "_uncalibrated.mzML");
    }
    return Paths.get(p);
  }

  /**
   * Split a PTMProphet-rs options string (the panel already provides PTMProphet-rs's own Unix-style flags, e.g.
   * {@code --no-stack --frag-ppm-tol 10 --em 1 --n-ions b --mods STY:79.966331,M:15.9949
   * --min-prob 0.5}) into command-line arguments.
   *
   * <p>Drops {@code --threads}/{@code -j}/{@code --filelist} and {@code --cleavage-block} (with their values,
   * and {@code --cleavage-block=<mode>}) because {@link #configure} supplies those itself, and keeps an
   * explicit (possibly empty) value after
   * {@code --mods} so that, if MSFragger contributed no modifications, the following flag is not
   * swallowed as the modifications list.
   */
  public static List<String> parsePtmProphetRsOpts(String cmdLineOpts) {
    final List<String> out = new ArrayList<>();
    if (cmdLineOpts == null) {
      return out;
    }
    final String[] tokens = cmdLineOpts.trim().split("\\s+");
    for (int i = 0; i < tokens.length; i++) {
      final String tok = tokens[i];
      if (tok.isEmpty()) {
        continue;
      }
      // These are supplied by configure(); drop any user-typed copies (and their value).
      if (tok.equals("--threads") || tok.equals("-j") || tok.equals("--filelist") || tok.equals("--cleavage-block")) {
        i++;
        continue;
      }
      if (tok.startsWith("--cleavage-block=")) {
        continue;
      }
      out.add(tok);
      if (tok.equals("--mods")) {
        // --mods requires a value; if it collapsed away (no mods), keep an explicit empty value so
        // the next flag is not consumed as the modifications list.
        final String next = (i + 1 < tokens.length) ? tokens[i + 1] : "";
        if (next.isEmpty() || next.startsWith("-")) {
          out.add("");
        }
      }
    }
    return out;
  }

  /**
   * The localization columns psm.tsv can have when PTMProphet-rs runs with these options, headed as
   * Philosopher heads them: the label PTMProphet-rs gives each modification of its {@code --mods},
   * {@code <residues>:<mass>} as written there, but a label with {@code STY:79.966331} in it, which
   * Philosopher heads {@code STY:79.9663} (lib/rep/psm.go). Entries whose masses are written alike
   * are one modification, as PTMProphet-rs reads them, with the residues of the later ones first:
   * {@code n:42.0106,K:42.0106} is {@code Kn:42.0106}. Philosopher writes a column only for a
   * modification a PSM carries, which this cannot tell. Empty without {@code --mods}, or with an
   * empty one, as when the MSFragger tab has no variable modification.
   *
   * @param cmdLineOpts the options as the PTM site localization panel gives them
   *     ({@code PtmProphetRsPanel.getCmdLineOpts})
   */
  public static List<String> localizationColumns(String cmdLineOpts) {
    final List<String> args = parsePtmProphetRsOpts(cmdLineOpts);
    String mods = "";
    for (int i = 0; i < args.size(); i++) {
      if (args.get(i).equals("--mods") && i + 1 < args.size()) {
        mods = args.get(i + 1);
        break;
      }
      if (args.get(i).startsWith("--mods=")) {
        mods = args.get(i).substring("--mods=".length());
        break;
      }
    }
    // Residues by the mass as written, in the order PTMProphet-rs lists them. An entry that is not
    // <residues>:<mass> has no label: PTMProphet-rs refuses it.
    final Map<String, String> residues = new LinkedHashMap<>();
    for (String entry : mods.split(",")) {
      final String[] parts = entry.split(":", -1);
      if (parts.length == 2) {
        residues.merge(parts[1], parts[0], (earlier, later) -> later + earlier);
      }
    }
    return residues.entrySet().stream().map(e -> e.getValue() + ":" + e.getKey())
        .map(label -> label.contains("STY:79.966331") ? "STY:79.9663" : label)
        .collect(Collectors.toList());
  }
}
