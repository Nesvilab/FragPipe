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

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.nio.charset.StandardCharsets;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Deque;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * Reads the streams of an OLE2 compound file (Microsoft CFB) that starts at {@code base} inside a larger file, as the
 * instrument method sits inside a Thermo .raw file. Reads only the sectors that the directory and the streams asked for
 * need: the FAT is loaded one sector at a time, as the chains reach it, since a method's Data streams can take tens of
 * MB that the Text streams do not need.
 */
final class CompoundFile {

  private static final ByteOrder LE = ByteOrder.LITTLE_ENDIAN;
  /** Read at once from the start of the container: the header, and in a Thermo method the directory and the Text streams. */
  private static final int FIRST_READ = 64 << 10;
  /** A directory, mini FAT or mini stream larger than this is not a method's. */
  private static final long MAX_META = 8L << 20;
  private static final int TYPE_STORAGE = 1, TYPE_STREAM = 2;

  static final class Entry {
    String name;
    /** "/Storage/Stream", or null when the directory tree does not reach the entry. */
    String path;
    int type, left, right, child, start;
    long size;
  }

  private final DataTypeDetector.Bytes src;
  private final long base;
  private final byte[] first;
  private final int sectorSize, miniSectorSize, miniCutoff;
  private final List<Integer> fatSectors = new ArrayList<>();
  private final Map<Integer, int[]> fatCache = new HashMap<>();
  private int[] miniFat = new int[0];
  private byte[] miniStream = new byte[0];
  private final List<Entry> entries = new ArrayList<>();

  CompoundFile(DataTypeDetector.Bytes src, long base) throws IOException {
    this.src = src;
    this.base = base;
    first = DataTypeDetector.readAt(src, base, FIRST_READ);
    if (first.length < 512) {
      throw new IOException("compound file header cut short");
    }
    ByteBuffer h = ByteBuffer.wrap(first, 0, 512).order(LE);
    final int major = h.getShort(26) & 0xffff;
    final int sectorShift = h.getShort(30) & 0xffff, miniShift = h.getShort(32) & 0xffff;
    if (sectorShift < 7 || sectorShift > 16 || miniShift < 4 || miniShift > sectorShift) {
      throw new IOException("compound file header has sector shifts " + sectorShift + " and " + miniShift);
    }
    sectorSize = 1 << sectorShift;
    miniSectorSize = 1 << miniShift;
    final int nFat = h.getInt(44), dirStart = h.getInt(48);
    miniCutoff = h.getInt(56);
    int miniFatStart = h.getInt(60), difat = h.getInt(68);
    if (nFat < 0 || nFat > 1 << 20) {
      throw new IOException("compound file header lists " + nFat + " FAT sectors");
    }
    for (int i = 0; i < 109 && fatSectors.size() < nFat; i++) {
      fatSectors.add(h.getInt(76 + 4 * i));
    }
    for (int guard = 0; fatSectors.size() < nFat && difat >= 0 && guard < 1000; guard++) {
      ByteBuffer d = ByteBuffer.wrap(sector(difat)).order(LE);
      for (int j = 0; j < sectorSize / 4 - 1 && fatSectors.size() < nFat; j++) {
        fatSectors.add(d.getInt(4 * j));
      }
      difat = d.getInt(sectorSize - 4);
    }

    byte[] dir = chain(dirStart, MAX_META);
    ByteBuffer db = ByteBuffer.wrap(dir).order(LE);
    for (int i = 0; i + 128 <= dir.length; i += 128) {
      Entry e = new Entry();
      int nameBytes = Math.max(0, Math.min(64, db.getShort(i + 64) & 0xffff) - 2);
      e.name = new String(dir, i, nameBytes, StandardCharsets.UTF_16LE);
      e.type = dir[i + 66];
      e.left = db.getInt(i + 68);
      e.right = db.getInt(i + 72);
      e.child = db.getInt(i + 76);
      e.start = db.getInt(i + 116);
      e.size = major == 3 ? (db.getInt(i + 120) & 0xffffffffL) : db.getLong(i + 120);
      entries.add(e);
    }
    if (entries.isEmpty()) {
      return;
    }
    Entry root = entries.get(0);
    root.path = "";
    walk(root.child);
    if (miniFatStart >= 0 && root.start >= 0 && root.size <= MAX_META) {
      byte[] mf = chain(miniFatStart, MAX_META);
      ByteBuffer mb = ByteBuffer.wrap(mf).order(LE);
      miniFat = new int[mf.length / 4];
      for (int j = 0; j < miniFat.length; j++) {
        miniFat[j] = mb.getInt(4 * j);
      }
      miniStream = chain(root.start, root.size);
    }
  }

  /** The streams the directory tree reaches. */
  List<Entry> streams() {
    List<Entry> r = new ArrayList<>();
    for (Entry e : entries) {
      if (e.type == TYPE_STREAM && e.path != null) {
        r.add(e);
      }
    }
    return r;
  }

  byte[] read(Entry e) throws IOException {
    if (e.size >= miniCutoff) {
      return chain(e.start, e.size);
    }
    ByteArrayOutputStream o = new ByteArrayOutputStream();
    int sid = e.start;
    for (int guard = 0; sid >= 0 && sid < miniFat.length && o.size() < e.size && guard <= miniFat.length; guard++) {
      int off = sid * miniSectorSize;
      if (off < 0 || off + miniSectorSize > miniStream.length) {
        break;
      }
      o.write(miniStream, off, miniSectorSize);
      sid = miniFat[sid];
    }
    byte[] r = o.toByteArray();
    return r.length > e.size ? Arrays.copyOf(r, (int) e.size) : r;
  }

  /** Names every entry the tree reaches by its path; each entry once, so a damaged tree cannot loop. */
  private void walk(int rootChild) {
    Deque<Integer> ids = new ArrayDeque<>();
    Deque<String> prefixes = new ArrayDeque<>();
    ids.push(rootChild);
    prefixes.push("");
    while (!ids.isEmpty()) {
      int id = ids.pop();
      String prefix = prefixes.pop();
      if (id < 0 || id >= entries.size()) {
        continue;
      }
      Entry e = entries.get(id);
      if (e.path != null) {
        continue;
      }
      e.path = prefix + "/" + e.name;
      ids.push(e.left);
      prefixes.push(prefix);
      ids.push(e.right);
      prefixes.push(prefix);
      if (e.type == TYPE_STORAGE) {
        ids.push(e.child);
        prefixes.push(e.path);
      }
    }
  }

  /** The sector after {@code sid} in its chain; negative at the end of the chain. */
  private int next(int sid) throws IOException {
    final int perSector = sectorSize / 4, k = sid / perSector;
    if (k >= fatSectors.size()) {
      return -2;
    }
    int[] fat = fatCache.get(k);
    if (fat == null) {
      ByteBuffer d = ByteBuffer.wrap(sector(fatSectors.get(k))).order(LE);
      fat = new int[perSector];
      for (int j = 0; j < perSector; j++) {
        fat[j] = d.getInt(4 * j);
      }
      fatCache.put(k, fat);
    }
    return fat[sid % perSector];
  }

  private byte[] sector(int sid) throws IOException {
    if (sid < 0) {
      throw new IOException("compound file chain names sector " + sid);
    }
    long rel = (long) (sid + 1) * sectorSize;
    if (rel + sectorSize <= first.length) {
      return Arrays.copyOfRange(first, (int) rel, (int) rel + sectorSize);
    }
    return DataTypeDetector.readAt(src, base + rel, sectorSize);
  }

  private byte[] chain(int sid, long max) throws IOException {
    ByteArrayOutputStream o = new ByteArrayOutputStream();
    final long maxSectors = max / sectorSize + 2;
    for (long guard = 0; sid >= 0 && o.size() < max && guard < maxSectors; guard++) {
      byte[] s = sector(sid);
      o.write(s, 0, s.length);
      if (s.length < sectorSize) {
        break; // past the end of the file
      }
      sid = next(sid);
    }
    byte[] r = o.toByteArray();
    return r.length > max ? Arrays.copyOf(r, (int) max) : r;
  }
}
