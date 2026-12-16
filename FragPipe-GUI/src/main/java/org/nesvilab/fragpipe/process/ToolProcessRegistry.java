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
import java.time.Duration;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.locks.ReadWriteLock;
import java.util.concurrent.locks.ReentrantReadWriteLock;
import java.util.stream.Collectors;

/** The tools that runs have started, for Stop, a failed tool and the JVM's exit to kill at once. */
public final class ToolProcessRegistry {

  private static final ToolProcessRegistry instance = new ToolProcessRegistry();

  private final Set<Process> live = new HashSet<>(); // guarded by itself
  private final ReadWriteLock starts = new ReentrantReadWriteLock(); // read-held while a tool starts

  ToolProcessRegistry() {
  }

  public static ToolProcessRegistry get() {
    return instance;
  }

  @FunctionalInterface
  public interface ToolStart {
    Process start() throws IOException;
  }

  /** Starts and tracks a tool of {@code run}, unless the run has been stopped: then returns null. */
  public Process start(RunToken run, ToolStart start) throws IOException {
    starts.readLock().lock();
    try {
      if (run.isCancelled()) {
        return null;
      }
      final Process tool = start.start();
      synchronized (live) {
        live.add(tool);
      }
      // A stop cancels before it kills: of the stop and this check, whichever comes second sees the other.
      if (run.isCancelled()) {
        killTree(tool);
      }
      return tool;
    } finally {
      starts.readLock().unlock();
    }
  }

  /** Waits, for at most {@code timeout}, until no tool is being started; returns whether none is. */
  public boolean awaitStarts(Duration timeout) throws InterruptedException {
    if (!starts.writeLock().tryLock(timeout.toMillis(), TimeUnit.MILLISECONDS)) {
      return false;
    }
    starts.writeLock().unlock();
    return true;
  }

  public void unregister(Process tool) {
    synchronized (live) {
      live.remove(tool);
    }
  }

  /** Kills every tracked tool and its descendants, without waiting for them to exit. */
  public void killAll() {
    final List<Process> tools;
    synchronized (live) {
      tools = new ArrayList<>(live);
    }
    tools.forEach(ToolProcessRegistry::killTree);
  }

  /** Kills a tool and the processes it started, without waiting. */
  public static void killTree(Process tool) {
    final List<ProcessHandle> descendants = descendants(tool); // once the tool is gone they are no longer listed
    tool.destroyForcibly();
    descendants.forEach(ProcessHandle::destroyForcibly);
  }

  private static List<ProcessHandle> descendants(Process tool) {
    // Only a running tool's children are checked against its start time: for one that has exited,
    // Windows' stale parent PIDs and PID reuse would list unrelated processes too.
    if (!tool.isAlive()) {
      return Collections.emptyList();
    }
    final List<ProcessHandle> descendants = tool.descendants().collect(Collectors.toList());
    return tool.isAlive() ? descendants : Collections.emptyList();
  }
}
