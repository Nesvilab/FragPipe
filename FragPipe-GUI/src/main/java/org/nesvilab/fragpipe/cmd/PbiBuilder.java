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

import java.util.List;
import java.util.stream.Collectors;

public class PbiBuilder {

  private ProcessBuilder pb;
  private String name;
  private String fnStdOut;
  private String fnStdErr;
  private String parallelGroup;
  private boolean ignoreNonZeroExit;

  public PbiBuilder setPb(ProcessBuilder pb) {
    this.pb = pb;
    return this;
  }

  public PbiBuilder setName(String name) {
    this.name = name;
    return this;
  }

  public PbiBuilder setFnStdOut(String fnStdOut) {
    this.fnStdOut = fnStdOut;
    return this;
  }

  public PbiBuilder setFnStdErr(String fnStdErr) {
    this.fnStdErr = fnStdErr;
    return this;
  }

  public PbiBuilder setParallelGroup(String parallelGroup) {
    this.parallelGroup = parallelGroup;
    return this;
  }

  public PbiBuilder setIgnoreNonZeroExit(boolean ignoreNonZeroExit) {
    this.ignoreNonZeroExit = ignoreNonZeroExit;
    return this;
  }

  public ProcessBuilderInfo create() {
    return new ProcessBuilderInfo(pb, name, fnStdOut, fnStdErr, parallelGroup, ignoreNonZeroExit);
  }

  public static List<ProcessBuilderInfo> from(List<ProcessBuilder> pbs) {
    return from(pbs, null);
  }

  public static List<ProcessBuilderInfo> from (List<ProcessBuilder> pbs, String processDisplayName) {
    return pbs.stream().map(pb -> {
      PbiBuilder b = new PbiBuilder().setPb(pb);
      if (processDisplayName != null) {
        b.setName(processDisplayName);
      }
      return b.create();
    }).collect(Collectors.toList());
  }

  public static ProcessBuilderInfo from (ProcessBuilder pb) {
    return new PbiBuilder().setPb(pb).create();
  }

  /**
   * Returns a copy of {@code pbi} with name/stdout/stderr/parallel-group filled in from the owning
   * descriptor wherever the step itself left them unset. Every field the step already carries is
   * kept as is, including {@link ProcessBuilderInfo#ignoreNonZeroExit} - dropping that flag here is
   * what used to turn non-fatal steps (e.g. the DIA-NN plotter) into run-aborting ones. Use this
   * instead of hand-copying fields when flattening descriptors before a run.
   */
  public static ProcessBuilderInfo withDescriptorDefaults(ProcessBuilderInfo pbi, ProcessBuildersDescriptor pbd) {
    return new PbiBuilder()
        .setPb(pbi.pb)
        .setName(pbi.name != null ? pbi.name : pbd.name)
        .setFnStdOut(pbi.fnStdout != null ? pbi.fnStdout : pbd.fnStdout)
        .setFnStdErr(pbi.fnStderr != null ? pbi.fnStderr : pbd.fnStderr)
        .setParallelGroup(pbi.parallelGroup != null ? pbi.parallelGroup : pbd.getParallelGroup())
        .setIgnoreNonZeroExit(pbi.ignoreNonZeroExit)
        .create();
  }
}
