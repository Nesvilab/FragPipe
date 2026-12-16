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

import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.fragpipe.tools.philosopher.GroupFdr;
import org.nesvilab.fragpipe.tools.philosopher.PhilosopherProps;
import org.nesvilab.utils.StringUtils;
import org.nesvilab.utils.UsageTrigger;
import java.awt.Component;
import java.io.IOException;
import java.math.BigDecimal;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Map.Entry;
import java.util.regex.Pattern;
import java.util.stream.Collectors;

public class CmdPhilosopherFilter extends CmdBase {

  private static final Pattern pattern = Pattern.compile("interact-.+\\.pep\\.xml\\.tmp\\..+");

  public static final String NAME = "PhilosopherFilter";
  public static final String FN_CAPTURE_STDOUT = "filter.log";
  public static final String FN_CAPTURE_STDERR = "filter.log";

  /**
   * The flags of the FDR thresholds, in the order they are passed. The FDR row of the FDR filter and report panel sets
   * them, so the Filter field's copies are ignored ({@link #flags}).
   */
  public static final List<String> THRESHOLD_FLAGS = List.of("--psm", "--ion", "--pep", "--prot");

  /** The protein FDR the 2D method filters at, whatever the FDR row's protein FDR ({@link #flags}). */
  public static final double TWO_D_PROT_FDR = 0.01;

  /**
   * How philosopher filter applies the protein FDR to PSMs, peptide ions and peptides, from the Method row of the FDR
   * filter and report panel, which shows each by its {@link #label}. Philosopher has these two: given a prot.xml and
   * neither flag, it filters in 2D.
   */
  public enum Method {
    /** The PSMs that pass the PSM FDR and match a protein that passes the protein FDR are filtered again. */
    SEQUENTIAL("Sequential", "--sequential"),
    /** The PSMs of the proteins that pass the protein FDR, and of their decoys, are filtered. */
    TWO_D("2D", "--2d");

    /** What the Method row shows, and a workflow saves. */
    public final String label;
    /** Philosopher's flag. */
    public final String flag;

    Method(String label, String flag) {
      this.label = label;
      this.flag = flag;
    }

    /** The method shown as {@code label}, in any case and with blanks around it; null for none. */
    public static Method ofLabel(String label) {
      if (label == null) {
        return null;
      }
      for (Method m : values()) {
        if (m.label.equalsIgnoreCase(label.trim())) {
          return m;
        }
      }
      return null;
    }
  }

  /**
   * The flags of the methods, which the Method row sets, so the Filter field's copies are ignored ({@link #flags}).
   */
  public static final List<String> METHOD_FLAGS = List.of(Method.SEQUENTIAL.flag, Method.TWO_D.flag);

  /**
   * Philosopher's picked protein FDR: of each target protein and its decoy, only the one with the higher top peptide
   * probability is kept before the protein FDR. The Picked protein FDR check box of the Method row sets it, so the
   * Filter field's copy is ignored ({@link #flags}); philosopher abacus gets it too ({@link CmdPhilosopherAbacus}).
   */
  public static final String PICKED_FLAG = "--picked";

  /**
   * Philosopher's PSM, peptide ion, peptide and protein FDR thresholds ({@code --psm}, {@code --ion}, {@code --pep},
   * {@code --prot}), from the FDR row of the FDR filter and report panel. 1 turns a level's filter off.
   */
  public record Thresholds(double psm, double ion, double pep, double prot) {
  }

  /**
   * The flags {@code philosopher filter} gets from the panel, before {@code --tag}, {@code --pepxml} and the prot.xml
   * flags ({@link #args}), the threshold, method and picked flags the Filter field's text sets, which are left out
   * ({@link #ignored}), and its group FDR flags, left out for those of the Group FDR row ({@link #replaced}), each with
   * its value as the text gives it.
   */
  public record Flags(List<String> args, List<String> ignored, List<String> replaced) {
  }

  public CmdPhilosopherFilter(boolean isRun, Path workDir) {
    super(isRun, NAME, workDir, FN_CAPTURE_STDOUT, FN_CAPTURE_STDERR);
  }

  @Override
  public String getCmdName() {
    return NAME;
  }

  /** {@link #flags(String, Method, boolean, Thresholds, boolean, GroupFdr.Setting)} without a group FDR row. */
  public static Flags flags(String filterText, Method method, boolean picked, Thresholds thresholds,
      boolean dontUseProtxml) {
    return flags(filterText, method, picked, thresholds, dontUseProtxml, GroupFdr.Setting.NONE);
  }

  /**
   * The flags of the Filter field's text {@code filterText}, without {@link #THRESHOLD_FLAGS} and their values,
   * {@link #METHOD_FLAGS} or {@link #PICKED_FLAG}, then the flag of {@code method}, then {@link #PICKED_FLAG} if
   * {@code picked}, then the group FDR flags of {@code groupFdr} ({@link GroupFdr#filterArgs}), then the four thresholds
   * of {@code thresholds}, each always passed. The 2D method gets {@link #TWO_D_PROT_FDR} as its protein FDR, whatever
   * {@code thresholds} says. While the group FDR is not None, the method is Sequential, whatever {@code method} says, as
   * the group FDR filters with the Sequential method only (the panel sets it so too), and the text's group FDR flags
   * ({@link GroupFdr#FLAGS}) and their values are left out for the row's. Without the prot.xml ({@code dontUseProtxml}) there is no protein list,
   * and the method's flag, {@link #PICKED_FLAG} and {@code --prot} are left out. {@code --razor} is left out of the
   * text too, as {@link #configure} adds it with the prot.xml.
   */
  public static Flags flags(String filterText, Method method, boolean picked, Thresholds thresholds,
      boolean dontUseProtxml, GroupFdr.Setting groupFdr) {
    String text = filterText == null ? "" : filterText;
    text = text.replaceAll("--razor", "");
    final boolean rowSetsGroup = groupFdr.mode() != GroupFdr.Mode.NONE;
    final List<String> tokens = StringUtils.isNullOrWhitespace(text)
        ? Collections.emptyList() : new ArrayList<>(StringUtils.splitCommandLine(text));
    final List<String> args = new ArrayList<>();
    final List<String> ignored = new ArrayList<>();
    final List<String> replaced = new ArrayList<>();
    for (int i = 0; i < tokens.size(); i++) {
      final String token = tokens.get(i);
      if (rowSetsGroup && GroupFdr.FLAGS.contains(token)) {
        if (i + 1 < tokens.size() && !tokens.get(i + 1).startsWith("--")) {
          replaced.add(token + " " + tokens.get(++i));
        } else {
          replaced.add(token);
        }
      } else if (rowSetsGroup && GroupFdr.FLAGS.stream().anyMatch(f -> token.startsWith(f + "="))) {
        replaced.add(token);
      } else if (THRESHOLD_FLAGS.contains(token)) {
        // the value that follows, unless the flag has none and another flag follows
        if (i + 1 < tokens.size() && !tokens.get(i + 1).startsWith("--")) {
          ignored.add(token + " " + tokens.get(++i));
        } else {
          ignored.add(token);
        }
      } else if (isFlag(THRESHOLD_FLAGS, token) || isFlag(METHOD_FLAGS, token) || isFlag(List.of(PICKED_FLAG), token)) {
        ignored.add(token);
      } else {
        args.add(token);
      }
    }
    final Method used = rowSetsGroup ? Method.SEQUENTIAL : method;
    if (!dontUseProtxml) {
      args.add(used.flag);
      if (picked) {
        args.add(PICKED_FLAG);
      }
    }
    args.addAll(GroupFdr.filterArgs(groupFdr));
    final double prot = used == Method.TWO_D ? TWO_D_PROT_FDR : thresholds.prot();
    final double[] values = {thresholds.psm(), thresholds.ion(), thresholds.pep(), prot};
    for (int i = 0; i < THRESHOLD_FLAGS.size(); i++) {
      if (dontUseProtxml && "--prot".equals(THRESHOLD_FLAGS.get(i))) {
        continue;
      }
      args.add(THRESHOLD_FLAGS.get(i));
      args.add(format(values[i]));
    }
    return new Flags(Collections.unmodifiableList(args), Collections.unmodifiableList(ignored),
        Collections.unmodifiableList(replaced));
  }

  /**
   * The warning for the group FDR flags of the Filter field's text that the Group FDR row replaces, {@code replaced}
   * ({@link Flags#replaced}); null for none.
   */
  public static String replacedWarning(List<String> replaced) {
    if (replaced.isEmpty()) {
      return null;
    }
    return "WARNING: Cmd line opts of 'FDR filter and report' (Validation tab) sets " + String.join(", ", replaced)
        + ", which " + (replaced.size() == 1 ? "is" : "are") + " ignored: the Group FDR row above it sets the group "
        + "FDR.";
  }

  /** Whether {@code token} is one of {@code flags}, alone or as {@code flag=value}. */
  private static boolean isFlag(List<String> flags, String token) {
    return flags.stream().anyMatch(f -> token.equals(f) || token.startsWith(f + "="));
  }

  /**
   * The warning for the threshold, method and picked flags the Filter field's text sets, {@code ignored}
   * ({@link Flags#ignored}); null for none.
   */
  public static String ignoredWarning(List<String> ignored) {
    if (ignored.isEmpty()) {
      return null;
    }
    return "WARNING: Cmd line opts of 'FDR filter and report' (Validation tab) sets " + String.join(", ", ignored)
        + ", which " + (ignored.size() == 1 ? "is" : "are") + " ignored. The Method and FDR rows above Cmd line "
        + "opts set the method, the picked protein FDR, and the PSM, ion, peptide and protein FDR.";
  }

  /** {@code value} as a command line argument: 0.01 as "0.01", 1 as "1", in any locale. IonQuant's --globalpepfdr too. */
  static String format(double value) {
    return BigDecimal.valueOf(value).stripTrailingZeros().toPlainString();
  }

  /**
   * One {@code philosopher filter} per experiment: {@code filterFlags} ({@link #flags}, built with
   * {@code dontUseFilterProtxml}), then the decoy tag, the experiment's pepXML files and, unless
   * {@code dontUseFilterProtxml}, its prot.xml with {@code --razor}.
   */
  public boolean configure(Component comp, int ramGb, int threads, UsageTrigger usePhilosopher,
                           String decoyTag, List<String> filterFlags, boolean dontUseFilterProtxml,
                           Map<LcmsFileGroup, Path> mapGroupsToProtxml, InputLcmsFile firstInputLcmsFile) {

    initPreConfig();

    for (Entry<LcmsFileGroup, Path> e : mapGroupsToProtxml.entrySet()) {
      final LcmsFileGroup group = e.getKey();
      final Path protxml = e.getValue();
      if (group.lcmsFiles.isEmpty())
        throw new IllegalStateException("CmdReportFilter - LCMS file group is empty. "
            + "This is a bug, report to developers.");
      Path groupWd = group.outputDir(wd);

      if (Files.exists(groupWd) && Files.isDirectory(groupWd)) {
        try {
          for (Path p : Files.list(groupWd).filter(Files::isRegularFile).filter(p -> pattern.matcher(p.getFileName().toString()).matches()).collect(Collectors.toList())) {
            Files.deleteIfExists(p);
          }
        } catch (IOException ex) {
          ex.printStackTrace();
        }
      }

      List<String> cmd = new ArrayList<>();
      cmd.add(usePhilosopher.useBin(wd));
      cmd.add(PhilosopherProps.CMD_FILTER);

      cmd.addAll(filterFlags);
      cmd.add("--tag");
      cmd.add(decoyTag);
      cmd.add("--pepxml");
      cmd.add(groupWd.toString());
      if (!group.name.contentEquals(firstInputLcmsFile.getGroup())) {
        cmd.add("--dbbin");
        cmd.add(wd.resolve(firstInputLcmsFile.getGroup()).toAbsolutePath().normalize().toString());
      }
      if (!dontUseFilterProtxml) {
        cmd.add("--protxml");
        cmd.add(protxml.toAbsolutePath().normalize().toString());
        if (!group.name.contentEquals(firstInputLcmsFile.getGroup())) {
          cmd.add("--probin");
          cmd.add(wd.resolve(firstInputLcmsFile.getGroup()).toAbsolutePath().normalize().toString());
        }
        cmd.add("--razor");
      }

      ProcessBuilder pb = new ProcessBuilder(cmd);
      pb.environment().put("GOMEMLIMIT", ramGb + "GiB");
      pb.environment().put("GOGC", "200");
      pb.environment().put("GOMAXPROCS", String.valueOf(threads));
      pb.directory(groupWd.toFile());
      pbis.add(PbiBuilder.from(pb));
    }

    isConfigured = true;
    return true;
  }

  @Override
  public boolean usesPhi() {
    return true;
  }
}
