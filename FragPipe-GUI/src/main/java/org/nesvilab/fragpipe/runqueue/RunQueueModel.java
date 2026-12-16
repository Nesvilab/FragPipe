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

package org.nesvilab.fragpipe.runqueue;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.Collections;
import java.util.Deque;
import java.util.HashSet;
import java.util.List;
import java.util.Locale;
import java.util.Set;
import java.util.function.LongSupplier;
import java.util.function.Predicate;
import javax.swing.table.AbstractTableModel;
import org.nesvilab.fragpipe.runqueue.QueueEntry.Status;

/**
 * The runs of the Run tab's queue, in the order they run: the runs that have ended stay where they
 * were, above the run that is running and the runs that wait. Only waiting runs can be moved, and
 * only among the waiting runs; any run but the running one can be removed, and the removals can be
 * undone, the last first. Used on the Swing event thread.
 */
public final class RunQueueModel extends AbstractTableModel {

  static final int COL_POSITION = 0;
  static final int COL_STATUS = 1;
  static final int COL_OUTPUT = 2;
  static final int COL_TIME = 3;
  /** Whether the run's results can be viewed: true once it has ended. */
  static final int COL_VIEW = 4;
  private static final String[] COLUMNS = {"#", "Status", "Output folder", "Time", "View results"};
  /** How many removals can be undone. */
  static final int UNDO_LIMIT = 20;

  public enum Move { TOP, UP, DOWN, BOTTOM }

  private final List<QueueEntry> entries = new ArrayList<>();
  private final Deque<List<Removed>> removals = new ArrayDeque<>();
  private final LongSupplier clock;

  /** An entry removed from row {@code row}. */
  private static final class Removed {
    final QueueEntry entry;
    final int row;

    Removed(QueueEntry entry, int row) {
      this.entry = entry;
      this.row = row;
    }
  }

  /** @param clock the time now, in ms since the epoch, for the running time of a run */
  public RunQueueModel(LongSupplier clock) {
    this.clock = clock;
  }

  // ---- TableModel ----

  @Override
  public int getRowCount() {
    return entries.size();
  }

  @Override
  public int getColumnCount() {
    return COLUMNS.length;
  }

  @Override
  public String getColumnName(int column) {
    return COLUMNS[column];
  }

  @Override
  public Class<?> getColumnClass(int columnIndex) {
    switch (columnIndex) {
      case COL_POSITION:
        return Integer.class;
      case COL_VIEW:
        return Boolean.class;
      default:
        return String.class;
    }
  }

  @Override
  public Object getValueAt(int row, int column) {
    final QueueEntry e = entries.get(row);
    switch (column) {
      case COL_POSITION:
        return row + 1;
      case COL_STATUS:
        return e.status().label;
      case COL_OUTPUT:
        return e.outputDir().toString();
      case COL_TIME:
        return e.startedMillis() == 0 ? "" : formatElapsed(e.elapsedMillis(clock.getAsLong()));
      case COL_VIEW:
        return e.status().isFinished();
      default:
        throw new IndexOutOfBoundsException("No column " + column);
    }
  }

  /** {@code millis} as h:mm:ss. */
  static String formatElapsed(long millis) {
    final long s = millis / 1000;
    return String.format(Locale.ROOT, "%d:%02d:%02d", s / 3600, (s / 60) % 60, s % 60);
  }

  // ---- reading ----

  public QueueEntry get(int row) {
    return entries.get(row);
  }

  /** The entries, in order. */
  public List<QueueEntry> entries() {
    return Collections.unmodifiableList(new ArrayList<>(entries));
  }

  public int indexOf(QueueEntry entry) {
    return entries.indexOf(entry);
  }

  /** The first waiting run, the next to run; null if none waits. */
  public QueueEntry firstQueued() {
    return entries.stream().filter(e -> e.status() == Status.QUEUED).findFirst().orElse(null);
  }

  public boolean hasQueued() {
    return firstQueued() != null;
  }

  /** How many runs have each status. */
  public int count(Status status) {
    return (int) entries.stream().filter(e -> e.status() == status).count();
  }

  // ---- changing ----

  public void add(QueueEntry entry) {
    addAll(Collections.singletonList(entry));
  }

  public void addAll(Collection<QueueEntry> added) {
    if (added.isEmpty()) {
      return;
    }
    final int first = entries.size();
    entries.addAll(added);
    fireTableRowsInserted(first, entries.size() - 1);
  }

  /** Shows {@code entry}'s new status or times. */
  public void changed(QueueEntry entry) {
    final int row = entries.indexOf(entry);
    if (row >= 0) {
      fireTableRowsUpdated(row, row);
    }
  }

  /** Shows the running time of the running runs, which grows. */
  public void tick() {
    for (int row = 0; row < entries.size(); row++) {
      if (entries.get(row).status() == Status.RUNNING) {
        fireTableCellUpdated(row, COL_TIME);
      }
    }
  }

  /**
   * Puts {@code again}, the runs that run the runs that ended {@code ended} again, in their place: they
   * leave the runs that ended, and {@code again} wait, in order, before the runs that waited already.
   * It cannot be undone. Returns the rows of {@code again}.
   */
  public int[] replaceToRunNext(List<QueueEntry> ended, List<QueueEntry> again) {
    for (QueueEntry e : ended) {
      if (!e.status().isFinished()) {
        throw new IllegalArgumentException("Not a run that ended: " + e);
      }
    }
    for (QueueEntry e : again) {
      if (e.status() != Status.QUEUED) {
        throw new IllegalArgumentException("Not a waiting run: " + e);
      }
    }
    entries.removeAll(ended);
    int at = 0;
    while (at < entries.size() && entries.get(at).status() != Status.QUEUED) {
      at++;
    }
    entries.addAll(at, again);
    fireTableDataChanged();
    return again.stream().mapToInt(entries::indexOf).toArray();
  }

  /** Takes out a run that never ran, such as a run in this window that was not started after all; it cannot be undone. */
  public void discard(QueueEntry entry) {
    final int row = entries.indexOf(entry);
    if (row >= 0) {
      entries.remove(row);
      fireTableRowsDeleted(row, row);
    }
  }

  /**
   * Moves the waiting runs at {@code rows} among the waiting runs, keeping their order; the other
   * runs stay where they are. Returns the rows the waiting runs that were at {@code rows} are at now.
   */
  public int[] move(int[] rows, Move how) {
    final List<Integer> slots = queuedRows();
    final List<QueueEntry> queued = entriesAt(slots);
    final Set<QueueEntry> selected = queuedAt(rows);
    if (selected.isEmpty()) {
      return new int[0];
    }
    final List<QueueEntry> moved = new ArrayList<>(queued);
    switch (how) {
      case UP:
        for (int i = 1; i < moved.size(); i++) {
          if (selected.contains(moved.get(i)) && !selected.contains(moved.get(i - 1))) {
            Collections.swap(moved, i, i - 1);
          }
        }
        break;
      case DOWN:
        for (int i = moved.size() - 2; i >= 0; i--) {
          if (selected.contains(moved.get(i)) && !selected.contains(moved.get(i + 1))) {
            Collections.swap(moved, i, i + 1);
          }
        }
        break;
      case TOP:
        moved.sort((a, b) -> Boolean.compare(!selected.contains(a), !selected.contains(b)));
        break;
      case BOTTOM:
        moved.sort((a, b) -> Boolean.compare(selected.contains(a), selected.contains(b)));
        break;
      default:
        throw new IllegalArgumentException(String.valueOf(how));
    }
    return putBack(slots, moved, selected);
  }

  /**
   * Moves the waiting runs at {@code rows} to where they were dropped: before the row {@code dropRow},
   * or last for the row count. They stay among the waiting runs, and keep their order. Returns the
   * rows they are at now.
   */
  public int[] moveTo(int[] rows, int dropRow) {
    final List<Integer> slots = queuedRows();
    final Set<QueueEntry> selected = queuedAt(rows);
    if (selected.isEmpty()) {
      return new int[0];
    }
    final List<QueueEntry> others = new ArrayList<>();
    final List<QueueEntry> inOrder = new ArrayList<>();
    int before = 0; // waiting runs not moved, above the drop
    for (int slot : slots) {
      final QueueEntry e = entries.get(slot);
      if (selected.contains(e)) {
        inOrder.add(e);
      } else {
        others.add(e);
        if (slot < dropRow) {
          before++;
        }
      }
    }
    final List<QueueEntry> moved = new ArrayList<>(others.subList(0, before));
    moved.addAll(inOrder);
    moved.addAll(others.subList(before, others.size()));
    return putBack(slots, moved, selected);
  }

  /**
   * Removes the runs at {@code rows} but the running one; undoable. Returns how many were removed.
   */
  public int remove(int[] rows) {
    final Set<Integer> chosen = new HashSet<>();
    for (int row : rows) {
      if (row >= 0 && row < entries.size() && entries.get(row).status() != Status.RUNNING) {
        chosen.add(row);
      }
    }
    return removeWhere(row -> chosen.contains(row));
  }

  /** Removes the runs that have ended; undoable. Returns how many were removed. */
  public int removeFinished() {
    return removeWhere(row -> entries.get(row).status().isFinished());
  }

  public boolean canUndoRemove() {
    return !removals.isEmpty();
  }

  /** How many runs the next undo puts back. */
  public int undoRemoveSize() {
    return removals.isEmpty() ? 0 : removals.peek().size();
  }

  /**
   * Puts back the runs removed last, at the rows they were removed from (or last, for rows past the
   * end now). Returns the rows they are at now.
   */
  public int[] undoRemove() {
    final List<Removed> last = removals.poll();
    if (last == null) {
      return new int[0];
    }
    for (Removed r : last) { // in the order of the rows they were at
      entries.add(Math.min(r.row, entries.size()), r.entry);
    }
    fireTableDataChanged();
    return last.stream().mapToInt(r -> entries.indexOf(r.entry)).sorted().toArray();
  }

  // ---- helpers ----

  private int removeWhere(Predicate<Integer> atRow) {
    final List<Removed> removed = new ArrayList<>();
    for (int row = 0; row < entries.size(); row++) {
      if (atRow.test(row)) {
        removed.add(new Removed(entries.get(row), row));
      }
    }
    if (removed.isEmpty()) {
      return 0;
    }
    for (int i = removed.size() - 1; i >= 0; i--) {
      entries.remove(removed.get(i).row);
    }
    removals.push(removed);
    while (removals.size() > UNDO_LIMIT) {
      removals.removeLast();
    }
    fireTableDataChanged();
    return removed.size();
  }

  private List<Integer> queuedRows() {
    final List<Integer> rows = new ArrayList<>();
    for (int row = 0; row < entries.size(); row++) {
      if (entries.get(row).status() == Status.QUEUED) {
        rows.add(row);
      }
    }
    return rows;
  }

  private List<QueueEntry> entriesAt(List<Integer> rows) {
    final List<QueueEntry> list = new ArrayList<>();
    for (int row : rows) {
      list.add(entries.get(row));
    }
    return list;
  }

  private Set<QueueEntry> queuedAt(int[] rows) {
    final Set<QueueEntry> set = new HashSet<>();
    for (int row : rows) {
      if (row >= 0 && row < entries.size() && entries.get(row).status() == Status.QUEUED) {
        set.add(entries.get(row));
      }
    }
    return set;
  }

  /** Puts the waiting runs back into their rows in their new order; returns the rows of {@code selected}. */
  private int[] putBack(List<Integer> slots, List<QueueEntry> moved, Set<QueueEntry> selected) {
    for (int i = 0; i < slots.size(); i++) {
      entries.set(slots.get(i), moved.get(i));
    }
    if (!slots.isEmpty()) {
      fireTableRowsUpdated(slots.get(0), slots.get(slots.size() - 1));
    }
    final int[] rows = slots.stream().filter(slot -> selected.contains(entries.get(slot))).mapToInt(Integer::intValue).toArray();
    Arrays.sort(rows);
    return rows;
  }
}
