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

package org.nesvilab.fragpipe.process;

import java.io.IOException;
import java.io.UncheckedIOException;
import java.net.URISyntaxException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.time.Duration;
import java.time.Instant;
import java.util.Arrays;
import java.util.List;
import java.util.function.BooleanSupplier;
import java.util.stream.Collectors;
import java.util.stream.Stream;

/**
 * A stand-in for an external tool that starts a tool of its own, as FragPipe's tools do (e.g. the
 * TPP programs Philosopher runs). Run as {@code SleeperTree <marker dir> <depth>}: it writes
 * {@code <pid>.pid} into the marker dir, starts one copy of itself with {@code depth - 1} when
 * {@code depth > 0}, and then sleeps. The marker files tell a test which processes were launched.
 */
public final class SleeperTree {

  private static final Duration LIFETIME = Duration.ofSeconds(90); // if nothing kills it
  private static final Duration POLL = Duration.ofMillis(50);
  private static final Duration START_TIME_SLACK = Duration.ofSeconds(1);
  private static final String PID_SUFFIX = ".pid";
  private static final boolean WINDOWS = System.getProperty("os.name").toLowerCase().contains("win");

  private SleeperTree() {
  }

  public static void main(String[] args) throws Exception {
    final Path markerDir = Paths.get(args[0]);
    final int depth = Integer.parseInt(args[1]);
    Files.createFile(markerDir.resolve(ProcessHandle.current().pid() + PID_SUFFIX));
    if (depth > 0) {
      new ProcessBuilder(command(markerDir, depth - 1, System.getProperty("java.class.path")))
          .redirectOutput(ProcessBuilder.Redirect.DISCARD)
          .redirectError(ProcessBuilder.Redirect.DISCARD)
          .start();
    }
    Thread.sleep(LIFETIME.toMillis());
  }

  /** The command that starts a sleeper tree {@code depth} levels below its root. */
  static List<String> command(Path markerDir, int depth) {
    try {
      return command(markerDir, depth, Paths.get(SleeperTree.class.getProtectionDomain().getCodeSource().getLocation().toURI()).toString());
    } catch (URISyntaxException e) {
      throw new IllegalStateException("Cannot locate the test classes", e);
    }
  }

  private static List<String> command(Path markerDir, int depth, String classpath) {
    return Arrays.asList(java(), "-Xmx32m", "-XX:TieredStopAtLevel=1",
        "-cp", classpath, SleeperTree.class.getName(), markerDir.toString(), Integer.toString(depth));
  }

  static String java() {
    return Paths.get(System.getProperty("java.home"), "bin", WINDOWS ? "java.exe" : "java").toString();
  }

  /** The command that runs {@code script} in the OS shell. */
  static List<String> shell(String script) {
    return WINDOWS ? Arrays.asList("cmd", "/c", script) : Arrays.asList("sh", "-c", script);
  }

  /** PIDs of the sleepers that have started so far. */
  static List<Long> pids(Path markerDir) {
    try (Stream<Path> files = Files.list(markerDir)) {
      return files.map(p -> p.getFileName().toString())
          .filter(name -> name.endsWith(PID_SUFFIX))
          .map(name -> Long.parseLong(name.substring(0, name.length() - PID_SUFFIX.length())))
          .collect(Collectors.toList());
    } catch (IOException e) {
      throw new UncheckedIOException(e);
    }
  }

  /** Waits until {@code count} sleepers have started; returns their PIDs, or fewer on timeout. */
  static List<Long> awaitPids(Path markerDir, int count, Duration timeout) throws InterruptedException {
    eventually(() -> pids(markerDir).size() >= count, timeout);
    return pids(markerDir);
  }

  /** The PIDs among {@code pids} still alive after waiting up to {@code timeout} for them to die. */
  static List<Long> aliveAfter(List<Long> pids, Duration timeout) throws InterruptedException {
    eventually(() -> alive(pids).isEmpty(), timeout);
    return alive(pids);
  }

  /** Whether {@code condition} holds within {@code timeout}. */
  static boolean eventually(BooleanSupplier condition, Duration timeout) throws InterruptedException {
    final long deadline = System.nanoTime() + timeout.toNanos();
    while (!condition.getAsBoolean()) {
      if (System.nanoTime() > deadline) {
        return false;
      }
      Thread.sleep(POLL.toMillis());
    }
    return true;
  }

  private static List<Long> alive(List<Long> pids) {
    return pids.stream()
        .filter(pid -> ProcessHandle.of(pid).map(ProcessHandle::isAlive).orElse(false))
        .collect(Collectors.toList());
  }

  /**
   * Kills every sleeper that wrote a marker into {@code markerDir} and still runs; for test cleanup.
   * The OS may have given a dead sleeper's PID to another process (Windows reuses PIDs quickly): a
   * process is killed only if it is a JVM that started before its marker was written.
   */
  static void killAll(Path markerDir) throws IOException {
    for (long pid : pids(markerDir)) {
      final Instant written = Files.getLastModifiedTime(markerDir.resolve(pid + PID_SUFFIX)).toInstant();
      ProcessHandle.of(pid).filter(p -> isSleeper(p, written)).ifPresent(ProcessHandle::destroyForcibly);
    }
  }

  private static boolean isSleeper(ProcessHandle p, Instant markerWritten) {
    final ProcessHandle.Info info = p.info();
    // Linux computes a start time from the boot time, which it knows to the second only
    final boolean startedBefore = info.startInstant()
        .map(start -> !start.isAfter(markerWritten.plus(START_TIME_SLACK))).orElse(false);
    final boolean isJava = info.command().map(c -> c.toLowerCase().contains("java")).orElse(false);
    return startedBefore && isJava;
  }
}
