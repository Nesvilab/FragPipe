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

package org.nesvilab.fragpipe.util;

import java.io.*;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.HashSet;
import java.util.Locale;
import java.util.Set;

public class AppendToFile {

    public AppendToFile() {

    }

    public static void main(String[] args) {
        Locale.setDefault(Locale.US);
        try {
            /* Args:
             * - file to append to
             * - file to append from
             */
            appendMassesFileContents(args[0].trim(), args[1].trim());
        } catch (Exception e) {
            e.printStackTrace();
            System.exit(1);
        }
    }

    /**
     * Append the contents of "fileAppendFrom" to the end of "fileAppendTo", removing duplicate masses if present.
     * Masses are compared at 0.001 Da, the resolution IonQuant matches modification masses with.
     * @param fileAppendTo destination file
     * @param fileAppendFrom source file
     */
    private static void appendMassesFileContents(String fileAppendTo, String fileAppendFrom) throws IOException {
        Set<Long> masses = new HashSet<>();

        // read all masses in the file to append to so we can avoid duplicates while appending
        try (BufferedReader appendToReader = new BufferedReader(new FileReader(fileAppendTo))) {
            String readline;
            while ((readline = appendToReader.readLine()) != null) {
                if (!readline.trim().isEmpty()) {
                    masses.add(massKey(readline));
                }
            }
        }

        // a destination file with no trailing newline would have its last mass concatenated with the first mass
        // appended below, corrupting one entry and losing the other
        if (!endsWithNewline(fileAppendTo)) {
            try (BufferedWriter newlineWriter = new BufferedWriter(new FileWriter(fileAppendTo, true))) {
                newlineWriter.write("\n");
            }
        }

        // read new masses and append, checking for duplicates
        try (BufferedReader appendFromReader = new BufferedReader(new FileReader(fileAppendFrom));
             BufferedWriter writer = new BufferedWriter(new FileWriter(fileAppendTo, true))) {
            String readline;
            while ((readline = appendFromReader.readLine()) != null) {
                if (readline.trim().isEmpty()) {
                    continue;
                }
                // add() reports whether the mass is new, so masses repeated within the source file are
                // appended once rather than once per occurrence
                if (masses.add(massKey(readline))) {
                    writer.write(readline.trim() + "\n");
                }
            }
        }
    }

    /** Parse a mass line to the 0.001 Da key used for duplicate detection */
    private static long massKey(String line) {
        return Math.round(Double.parseDouble(line.trim()) * 1000);
    }

    /** True if the file is empty or its last byte is a line terminator, i.e. safe to append a new line to */
    private static boolean endsWithNewline(String filePath) throws IOException {
        Path path = Paths.get(filePath);
        long size = Files.size(path);
        if (size == 0) {
            return true;
        }
        try (RandomAccessFile raf = new RandomAccessFile(path.toFile(), "r")) {
            raf.seek(size - 1);
            int lastByte = raf.read();
            return lastByte == '\n' || lastByte == '\r';
        }
    }

}
