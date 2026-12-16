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

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.function.BiConsumer;
import java.util.function.BiFunction;
import java.util.function.Predicate;
import java.util.function.UnaryOperator;
import javax.swing.table.AbstractTableModel;

/**
 * Table model over a list of row objects (glycan residue, mod, or oxonium ion definitions), with columns described
 * by {@link Column}s: title, type, tooltip, and how to read and write the row's field. Read-only columns can show
 * values computed elsewhere (e.g. from a check of all the tables).
 */
public class GlycanDefinitionsTableModel<T> extends AbstractTableModel {

    private static final long serialVersionUID = 1L;

    public static final class Column<T> {
        public final String key;
        public final String title;
        public final Class<?> type;
        public final String tooltip;
        public final int preferredWidth;
        private final BiFunction<Integer, T, Object> getter;
        private final BiConsumer<T, Object> setter;
        /** If set, the column is only editable in rows matching it */
        private Predicate<T> editableIf;

        /**
         * @param key identifies the column, e.g. in check issues
         * @param getter value of the column for a row index and row
         * @param setter null for a read-only column
         */
        public Column(String key, String title, Class<?> type, int preferredWidth, String tooltip,
                      BiFunction<Integer, T, Object> getter, BiConsumer<T, Object> setter) {
            this.key = key;
            this.title = title;
            this.type = type;
            this.preferredWidth = preferredWidth;
            this.tooltip = tooltip;
            this.getter = getter;
            this.setter = setter;
        }

        public boolean isEditable() {
            return setter != null;
        }

        /** Make the column editable only in rows matching {@code editable} */
        public Column<T> editableIf(Predicate<T> editable) {
            this.editableIf = editable;
            return this;
        }

        public boolean isEditable(T row) {
            return setter != null && (editableIf == null || editableIf.test(row));
        }
    }

    /** Called after the user changes a cell, with its previous value */
    public interface EditListener<T> {
        void cellEdited(int row, Column<T> column, Object oldValue, Object newValue);
    }

    private final List<Column<T>> columns;
    private final List<T> rows = new ArrayList<>();
    private final UnaryOperator<T> copier;
    private final List<EditListener<T>> editListeners = new ArrayList<>();

    @SafeVarargs
    public GlycanDefinitionsTableModel(UnaryOperator<T> copier, Column<T>... columns) {
        this.copier = copier;
        this.columns = Arrays.asList(columns);
    }

    public void addEditListener(EditListener<T> listener) {
        editListeners.add(listener);
    }

    public List<Column<T>> getColumns() {
        return columns;
    }

    public Column<T> getColumn(int index) {
        return columns.get(index);
    }

    /** Index of the column with this key, or -1 */
    public int indexOf(String key) {
        for (int i = 0; i < columns.size(); i++) {
            if (columns.get(i).key.equals(key)) {
                return i;
            }
        }
        return -1;
    }

    /** The rows themselves (not copies): edit them only through the model so the table is notified */
    public List<T> getRows() {
        return rows;
    }

    /** Copies of the rows */
    public List<T> copyRows() {
        List<T> copy = new ArrayList<>();
        rows.forEach(r -> copy.add(copier.apply(r)));
        return copy;
    }

    public T getRow(int row) {
        return rows.get(row);
    }

    public void setRows(List<T> newRows) {
        rows.clear();
        newRows.forEach(r -> rows.add(copier.apply(r)));
        fireTableDataChanged();
    }

    public void insertRow(int index, T row) {
        rows.add(index, row);
        fireTableRowsInserted(index, index);
    }

    /** Remove rows by index (any order) */
    public void removeRows(int[] indices) {
        int[] sorted = indices.clone();
        Arrays.sort(sorted);
        for (int i = sorted.length - 1; i >= 0; i--) {
            rows.remove(sorted[i]);
            fireTableRowsDeleted(sorted[i], sorted[i]);
        }
    }

    /**
     * Move the contiguous rows {@code first..last} up (negative {@code by}) or down by {@code by} rows.
     * @return false if they cannot move that far
     */
    public boolean moveRows(int first, int last, int by) {
        if (first + by < 0 || last + by >= rows.size()) {
            return false;
        }
        List<T> block = new ArrayList<>(rows.subList(first, last + 1));
        rows.subList(first, last + 1).clear();
        rows.addAll(first + by, block);
        fireTableRowsUpdated(Math.min(first, first + by), Math.max(last, last + by));
        return true;
    }

    /** Set a value without notifying {@link EditListener}s, e.g. when updating references to a renamed row */
    public void setValueQuietly(int row, String key, Object value) {
        int col = indexOf(key);
        columns.get(col).setter.accept(rows.get(row), value);
        fireTableCellUpdated(row, col);
    }

    @Override
    public int getRowCount() {
        return rows.size();
    }

    @Override
    public int getColumnCount() {
        return columns.size();
    }

    @Override
    public String getColumnName(int column) {
        return columns.get(column).title;
    }

    @Override
    public Class<?> getColumnClass(int column) {
        return columns.get(column).type;
    }

    @Override
    public boolean isCellEditable(int row, int column) {
        return columns.get(column).isEditable(rows.get(row));
    }

    @Override
    public Object getValueAt(int row, int column) {
        return columns.get(column).getter.apply(row, rows.get(row));
    }

    @Override
    public void setValueAt(Object value, int row, int column) {
        Column<T> c = columns.get(column);
        if (c.setter == null) {
            return;
        }
        Object old = c.getter.apply(row, rows.get(row));
        c.setter.accept(rows.get(row), value);
        Object now = c.getter.apply(row, rows.get(row));
        fireTableCellUpdated(row, column);
        if (old == null ? now != null : !old.equals(now)) {
            for (EditListener<T> l : editListeners) {
                l.cellEdited(row, c, old, now);
            }
        }
    }
}
