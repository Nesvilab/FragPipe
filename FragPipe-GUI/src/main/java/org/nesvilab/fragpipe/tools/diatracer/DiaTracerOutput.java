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

package org.nesvilab.fragpipe.tools.diatracer;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collection;
import java.util.List;
import java.util.Locale;
import org.nesvilab.fragpipe.api.InputLcmsFile;

/**
 * The pseudo-MS/MS file diaTracer writes for a diaPASEF .d folder. It sits next to the .d and is
 * named after it: run1.d gives run1_diatracer.mzML. A run reuses output from an earlier run instead
 * of converting the .d again, and FragPipe never loads diaTracer output as an input.
 */
public final class DiaTracerOutput {

  public static final String SUFFIX = "_diatracer.mzML";
  private static final String DOT_D = ".d";

  private DiaTracerOutput() {}

  /** Whether diaTracer converts a .d of this data type: DIA, GPF-DIA or DIA-Lib. */
  public static boolean isConvertedDataType(String dataType) {
    return dataType != null && (dataType.contentEquals("DIA") || dataType.contentEquals("GPF-DIA") || dataType.contentEquals("DIA-Lib"));
  }

  /**
   * Whether diaTracer converts the input: a Bruker .d typed DIA, GPF-DIA or DIA-Lib. It converts
   * such a .d whatever the workflow says, when a step that reads its output is on
   * ({@code FragpipeRun.isDiaTracerOutputRead}). The .d must be in lower case,
   * because diaTracer names its output by replacing ".d" in the path.
   */
  public static boolean isConverted(InputLcmsFile f) {
    return isConvertedDataType(f.getDataType()) && f.getPath().getFileName().toString().endsWith(DOT_D);
  }

  /**
   * Whether the input is typed DIA, GPF-DIA or DIA-Lib and named like a timsTOF folder, but with an
   * upper-case .D, which diaTracer cannot convert.
   */
  public static boolean isUpperCaseDotD(InputLcmsFile f) {
    final String name = f.getPath().getFileName().toString();
    return isConvertedDataType(f.getDataType()) && !name.endsWith(DOT_D) && name.toLowerCase(Locale.ROOT).endsWith(DOT_D);
  }

  /** The inputs diaTracer converts, in their order. */
  public static List<InputLcmsFile> converted(Collection<InputLcmsFile> inputs) {
    final List<InputLcmsFile> out = new ArrayList<>();
    for (InputLcmsFile f : inputs) {
      if (isConverted(f)) {
        out.add(f);
      }
    }
    return out;
  }

  /** Where diaTracer writes the output of a .d: next to it, with _diatracer.mzML in place of .d. */
  public static Path of(Path dotD) {
    final String name = dotD.getFileName().toString();
    if (!name.endsWith(DOT_D)) {
      throw new IllegalArgumentException("Not a .d folder: " + dotD);
    }
    return dotD.resolveSibling(name.substring(0, name.length() - DOT_D.length()) + SUFFIX);
  }

  /** Whether the file is diaTracer output, told by its name. */
  public static boolean isOutput(Path p) {
    final Path name = p.getFileName();
    return name != null && name.toString().toLowerCase(Locale.ROOT).endsWith(SUFFIX.toLowerCase(Locale.ROOT));
  }

  /**
   * Whether output from an earlier run is there to be reused for an input diaTracer converts: a
   * non-empty _diatracer.mzML next to the .d. One whose size cannot be read is taken as missing, so
   * diaTracer writes it again.
   */
  public static boolean exists(InputLcmsFile f) {
    if (!isConverted(f)) {
      return false;
    }
    final Path output = of(f.getPath().toAbsolutePath().normalize());
    try {
      return Files.isRegularFile(output) && Files.size(output) > 0;
    } catch (IOException e) {
      return false;
    }
  }
}
