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

package org.nesvilab.fragpipe.tools.probe;

import java.io.BufferedReader;
import java.io.IOException;
import java.io.InputStreamReader;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.concurrent.TimeUnit;

/**
 * What a tool printed when FragPipe ran it to learn its version or its license, stdout and stderr
 * together. The output is read while the tool runs, so a tool that prints more than the pipe holds,
 * such as a long help text, does not stall until the timeout; a tool still running at the timeout
 * is killed rather than left behind.
 */
public final class ProbeOutput {

  /** How long a probe waits for the tool to exit. */
  public static final long TIMEOUT_SECONDS = 20;
  /** How long the output is still read once the tool has exited or was killed. */
  private static final long DRAIN_MILLIS = 5000;

  /** The command that was run. */
  public final List<String> command;
  /** The lines it printed, in order. */
  public final List<String> lines;
  /** Whether it exited within the timeout; it was killed otherwise. */
  public final boolean exited;
  /** Its exit code, or -1 when it did not exit in time. */
  public final int exitCode;
  private final long timeoutSeconds;

  private ProbeOutput(List<String> command, List<String> lines, boolean exited, int exitCode, long timeoutSeconds) {
    this.command = Collections.unmodifiableList(new ArrayList<>(command));
    this.lines = Collections.unmodifiableList(lines);
    this.exited = exited;
    this.exitCode = exitCode;
    this.timeoutSeconds = timeoutSeconds;
  }

  /** Runs {@code command} with {@code env} added to FragPipe's environment, for at most {@link #TIMEOUT_SECONDS}. */
  public static ProbeOutput run(List<String> command, Map<String, String> env) throws IOException, InterruptedException {
    return run(command, env, TIMEOUT_SECONDS);
  }

  /** Runs {@code command} with {@code env} added to FragPipe's environment, for at most {@code timeoutSeconds}. */
  public static ProbeOutput run(List<String> command, Map<String, String> env, long timeoutSeconds)
      throws IOException, InterruptedException {
    final ProcessBuilder pb = new ProcessBuilder(command);
    pb.redirectErrorStream(true);
    pb.environment().putAll(env);
    final Process process = pb.start();
    final List<String> printed = Collections.synchronizedList(new ArrayList<>());
    final Thread reader = new Thread(() -> {
      try (BufferedReader in = new BufferedReader(new InputStreamReader(process.getInputStream()))) {
        String line;
        while ((line = in.readLine()) != null) {
          printed.add(line);
        }
      } catch (IOException e) {
        // The pipe closes under the reader when the tool is killed; what was read is kept.
      }
    }, "probe " + command.get(0));
    reader.setDaemon(true);
    reader.start();

    final boolean exited;
    try {
      exited = process.waitFor(timeoutSeconds, TimeUnit.SECONDS);
    } catch (InterruptedException e) {
      process.destroyForcibly();
      throw e;
    }
    if (!exited) {
      process.destroyForcibly();
      process.waitFor(DRAIN_MILLIS, TimeUnit.MILLISECONDS);
    }
    // A process the tool started can hold the pipe open after the tool is gone, so the reader is
    // not waited for without end.
    reader.join(DRAIN_MILLIS);
    final List<String> lines;
    synchronized (printed) {
      lines = new ArrayList<>(printed);
    }
    return new ProbeOutput(command, lines, exited, exited ? process.exitValue() : -1, timeoutSeconds);
  }

  /**
   * How the run ended and what it printed, for a message about output FragPipe could not read:
   * " (exit code 1). It printed: a | b", or " (timed out after 20 seconds). It did not print
   * anything.", with at most five lines.
   */
  public String describe() {
    return (exited ? " (exit code " + exitCode + ")" : " (timed out after " + timeoutSeconds + " seconds)") + ". "
        + (lines.isEmpty() ? "It did not print anything."
            : "It printed: " + String.join(" | ", lines.subList(0, Math.min(lines.size(), 5))));
  }
}
