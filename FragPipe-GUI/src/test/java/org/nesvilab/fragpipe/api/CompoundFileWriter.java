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
import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;

/**
 * Writes a small compound file (CFB version 3, 512-byte sectors), as a Thermo .raw file carries its instrument method:
 * storages that each hold one stream. A stream under 4096 bytes goes to the mini stream, a larger one to sectors of its
 * own.
 */
final class CompoundFileWriter {

  static final class Stream {
    final String storage, name;
    final byte[] data;

    Stream(String storage, String name, byte[] data) {
      this.storage = storage;
      this.name = name;
      this.data = data;
    }
  }

  private static final int SECTOR = 512, MINI = 64, CUTOFF = 4096;
  private static final int END = -2, FREE = -1, FATSECT = -3;

  private CompoundFileWriter() {
  }

  /** A storage named {@code storage} holding a stream named Text of {@code text} in UTF-16LE. */
  static Stream text(String storage, String text) {
    return new Stream(storage, "Text", text.getBytes(StandardCharsets.UTF_16LE));
  }

  static byte[] write(List<Stream> streams) {
    final int n = streams.size();
    final int entries = 1 + 2 * n;
    final int dirSectors = (entries * 128 + SECTOR - 1) / SECTOR;

    final ByteArrayOutputStream mini = new ByteArrayOutputStream();
    final List<Integer> miniFat = new ArrayList<>();
    final int[] start = new int[n];
    for (int i = 0; i < n; i++) {
      final byte[] d = streams.get(i).data;
      if (d.length >= CUTOFF) {
        continue;
      }
      final int sectors = Math.max(1, (d.length + MINI - 1) / MINI);
      start[i] = miniFat.size();
      for (int k = 0; k < sectors; k++) {
        miniFat.add(k == sectors - 1 ? END : miniFat.size() + 1);
      }
      mini.write(d, 0, d.length);
      mini.write(new byte[sectors * MINI - d.length], 0, sectors * MINI - d.length);
    }
    final byte[] miniBytes = mini.toByteArray();
    final int miniFatSectors = (miniFat.size() * 4 + SECTOR - 1) / SECTOR;
    final int miniStreamSectors = (miniBytes.length + SECTOR - 1) / SECTOR;

    final List<Integer> fat = new ArrayList<>();
    fat.add(FATSECT);
    final int dirStart = chain(fat, dirSectors);
    final int miniFatStart = miniFatSectors == 0 ? END : chain(fat, miniFatSectors);
    final int miniStreamStart = miniStreamSectors == 0 ? END : chain(fat, miniStreamSectors);
    for (int i = 0; i < n; i++) {
      final byte[] d = streams.get(i).data;
      if (d.length >= CUTOFF) {
        start[i] = chain(fat, (d.length + SECTOR - 1) / SECTOR);
      }
    }
    if (fat.size() > SECTOR / 4) {
      throw new IllegalArgumentException("too large for one FAT sector");
    }

    final ByteBuffer out = ByteBuffer.allocate(SECTOR * (1 + fat.size())).order(ByteOrder.LITTLE_ENDIAN);
    // header
    out.put(new byte[]{(byte) 0xD0, (byte) 0xCF, 0x11, (byte) 0xE0, (byte) 0xA1, (byte) 0xB1, 0x1A, (byte) 0xE1});
    out.putShort(24, (short) 0x3E).putShort(26, (short) 3).putShort(28, (short) 0xFFFE).putShort(30, (short) 9)
        .putShort(32, (short) 6).putInt(44, 1).putInt(48, dirStart).putInt(56, CUTOFF).putInt(60, miniFatStart)
        .putInt(64, miniFatSectors).putInt(68, END).putInt(72, 0);
    for (int i = 0; i < 109; i++) {
      out.putInt(76 + 4 * i, i == 0 ? 0 : FREE);
    }
    // FAT, in sector 0
    for (int i = 0; i < SECTOR / 4; i++) {
      out.putInt(SECTOR + 4 * i, i < fat.size() ? fat.get(i) : FREE);
    }
    // directory: the root, then each storage followed by its stream; the storages are right siblings of each other
    final ByteBuffer dir = ByteBuffer.allocate(dirSectors * SECTOR).order(ByteOrder.LITTLE_ENDIAN);
    entry(dir, 0, "Root Entry", 5, FREE, FREE, n == 0 ? FREE : 1, miniStreamStart, miniBytes.length);
    for (int i = 0; i < n; i++) {
      final Stream s = streams.get(i);
      entry(dir, 1 + 2 * i, s.storage, 1, FREE, i + 1 < n ? 1 + 2 * (i + 1) : FREE, 2 + 2 * i, 0, 0);
      entry(dir, 2 + 2 * i, s.name, 2, FREE, FREE, FREE, start[i], s.data.length);
    }
    for (int i = entries; i < dirSectors * 4; i++) {
      entry(dir, i, "", 0, FREE, FREE, FREE, 0, 0);
    }
    put(out, dirStart, dir.array());
    if (miniFatSectors > 0) {
      final ByteBuffer mf = ByteBuffer.allocate(miniFatSectors * SECTOR).order(ByteOrder.LITTLE_ENDIAN);
      for (int i = 0; i < miniFatSectors * SECTOR / 4; i++) {
        mf.putInt(4 * i, i < miniFat.size() ? miniFat.get(i) : FREE);
      }
      put(out, miniFatStart, mf.array());
    }
    if (miniStreamSectors > 0) {
      put(out, miniStreamStart, miniBytes);
    }
    for (int i = 0; i < n; i++) {
      if (streams.get(i).data.length >= CUTOFF) {
        put(out, start[i], streams.get(i).data);
      }
    }
    return out.array();
  }

  /** Appends a chain of {@code sectors} sectors to the FAT; returns its first sector. */
  private static int chain(List<Integer> fat, int sectors) {
    final int first = fat.size();
    for (int k = 0; k < sectors; k++) {
      fat.add(k == sectors - 1 ? END : fat.size() + 1);
    }
    return first;
  }

  private static void put(ByteBuffer out, int firstSector, byte[] data) {
    out.position(SECTOR * (firstSector + 1));
    out.put(data);
  }

  private static void entry(ByteBuffer dir, int index, String name, int type, int left, int right, int child, int start, long size) {
    final int base = index * 128;
    final byte[] nm = name.getBytes(StandardCharsets.UTF_16LE);
    dir.position(base);
    dir.put(nm);
    dir.putShort(base + 64, (short) (name.isEmpty() ? 0 : nm.length + 2));
    dir.put(base + 66, (byte) type);
    dir.put(base + 67, (byte) 1);
    dir.putInt(base + 68, left).putInt(base + 72, right).putInt(base + 76, child);
    dir.putInt(base + 116, start).putInt(base + 120, (int) size);
  }
}
