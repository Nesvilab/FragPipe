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

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import org.nesvilab.fragpipe.api.DataTypeDetector.Result;

/**
 * Reads LC-MS files as adding them in the GUI does, and says which got a wrong data type and how long they took. Run by
 * hand, not in the tests, on files of your own:
 * <pre>
 *   gradlew dataTypeBenchmark --args="[--threads N] list.tsv"
 * </pre>
 * Each line of the list is a path, a tab, and the data type expected: DDA, DDA+ or DIA; "-" when the contents should not
 * decide, so the file-name rule should; "?" when not known. Lines starting with # are skipped.
 * <p>
 * First it warms up as the GUI does at startup. Then it reads all files at once, as one add action does; a file read for
 * the first time since the computer started is read from the disk, so this shows how long adding them would take, and
 * whether the GUI would show its progress window ({@code DataTypeProgress}, after 200 ms). Then it reads each file
 * alone, for its data type and time.
 */
public final class DataTypeBenchmark {

  public static void main(String[] args) throws Exception {
    int threads = DataTypeDetector.THREADS;
    final Map<Path, String> expected = new LinkedHashMap<>();
    for (int i = 0; i < args.length; i++) {
      switch (args[i]) {
        case "--threads":
          threads = Integer.parseInt(args[++i]);
          break;
        default:
          for (String line : Files.readAllLines(Paths.get(args[i]), StandardCharsets.UTF_8)) {
            line = line.trim();
            if (line.isEmpty() || line.startsWith("#")) {
              continue;
            }
            final String[] parts = line.split("\t");
            expected.put(Paths.get(parts[0]), parts.length > 1 ? parts[1].trim() : "?");
          }
      }
    }
    if (expected.isEmpty()) {
      System.err.println("Usage: DataTypeBenchmark [--threads N] list.tsv (path<TAB>DDA|DDA+|DIA|-|?)");
      System.exit(2);
    }

    long t0 = System.nanoTime();
    DataTypeDetector.warmUp();
    System.out.printf(Locale.ROOT, "warm-up: %.0f ms%n", ms(t0));

    final List<Path> paths = new ArrayList<>(expected.keySet());
    final ExecutorService pool = Executors.newFixedThreadPool(threads, r -> {
      final Thread t = new Thread(r);
      t.setDaemon(true);
      return t;
    });
    t0 = System.nanoTime();
    final DataTypeDetector.Batch add = DataTypeDetector.start(paths, pool);
    add.await(Long.MAX_VALUE);
    final double wall = ms(t0);
    final Map<Path, Result> batch = add.results();
    System.out.printf(Locale.ROOT, "one add action of %d files, %d threads: %.0f ms%n%n", paths.size(), threads, wall);
    pool.shutdownNow();

    System.out.printf("%-4s %-5s %-5s %-5s %-5s %8s  %s%n", "ok", "exp", "cont", "final", "added", "ms", "file | evidence");
    int right = 0, wrong = 0, unknown = 0, byContent = 0, contentWrong = 0;
    for (Path p : paths) {
      t0 = System.nanoTime();
      final Result r = DataTypeDetector.detect(p);
      final double took = ms(t0);
      final String exp = expected.get(p);
      final String byName = new InputLcmsFile(p, null, null, null).getDataType();
      final String fin = r.isDecided() ? r.dataType : byName;
      final String expFinal = exp.equals("-") ? byName : exp;
      final String ok = exp.equals("?") ? "?" : expFinal.equals(fin) ? "ok" : "BAD";
      if (ok.equals("ok")) {
        right++;
      } else if (ok.equals("BAD")) {
        wrong++;
      } else {
        unknown++;
      }
      if (r.isDecided()) {
        byContent++;
        if (exp.equals("-") || (!exp.equals("?") && !exp.equals(r.dataType))) {
          contentWrong++;
        }
      }
      final Result added = batch.get(p);
      final String addedType = added.isDecided() ? added.dataType : "name";
      System.out.printf(Locale.ROOT, "%-4s %-5s %-5s %-5s %-5s %8.1f  %s%n%38s| %s%n", ok, exp, r.isDecided() ? r.dataType : "-",
          fin, addedType, took, p, "", r.evidence);
    }
    System.out.printf("%nfinal type right %d, wrong %d, no expectation %d; decided by contents %d of %d, %d of them wrong%n",
        right, wrong, unknown, byContent, paths.size(), contentWrong);
  }

  private static double ms(long t0) {
    return (System.nanoTime() - t0) / 1e6;
  }
}
