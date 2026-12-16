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

package org.nesvilab.fragpipe.cmd;

import java.awt.Component;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.Version;
import org.nesvilab.fragpipe.util.ExtendedAAResultsEdit;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * Command that runs {@link ExtendedAAResultsEdit} as the very last step of the run, restoring the
 * extended (non-canonical) amino acid "X" placeholders in all result files back to their original
 * parenthesized names. This is the inverse of {@link org.nesvilab.fragpipe.util.ExtendedAAFastaEdit}
 * (run by {@link CmdExtendedAAFastaEdit} at the start of the run) and is only active when the
 * "Extended amino acids definition" field in the MSFragger tab is non-blank.
 */
public class CmdExtendedAAResultsEdit extends CmdBase {

    public static final String NAME = "ExtendedAAResultsEdit";
    private static final Logger log = LoggerFactory.getLogger(CmdExtendedAAResultsEdit.class);

    public CmdExtendedAAResultsEdit(boolean isRun, Path workDir) {
        super(isRun, workDir);
    }

    @Override
    public String getCmdName() {
        return NAME;
    }

    /**
     * Configures the command to run {@link ExtendedAAResultsEdit} over the run output directory.
     *
     * @param component    parent UI component (for error dialogs)
     * @param jarFragpipe  path to the FragPipe JAR / install root
     * @param ramGb        JVM max heap size in GB
     * @param originalFasta parenthesized FASTA (the user's extended-AA database)
     * @param editedFasta   the "_toX" FASTA (order vs originalFasta does not matter; the tool detects
     *                      the parenthesized one automatically)
     * @param resultsDir    the run output root (walked recursively for result files)
     * @return true if configuration succeeded
     */
    public boolean configure(Component component, Path jarFragpipe, int ramGb,
                             String originalFasta, String editedFasta, String resultsDir) {
        initPreConfig();

        List<String> cmd = new ArrayList<>();
        cmd.addAll(Fragpipe.getJavaCmd());
        cmd.add("-Xmx" + ramGb + "G");
        cmd.add("-cp");
        Path root = FragpipeLocations.get().getDirFragpipeRoot();
        String libsDir = root.resolve("lib").toAbsolutePath().normalize() + "/*";
        if (Files.isDirectory(jarFragpipe)) {                 // dev / IDE run
            libsDir = jarFragpipe.toAbsolutePath().getParent().getParent().getParent().getParent()
                .resolve("build/install/fragpipe-" + Version.version() + "/lib")
                .toAbsolutePath().normalize() + "/*";
        }
        cmd.add(libsDir);
        cmd.add(ExtendedAAResultsEdit.class.getCanonicalName());
        cmd.add(originalFasta);
        cmd.add(editedFasta);
        cmd.add(resultsDir);

        ProcessBuilder pb = new ProcessBuilder(cmd);
        pbis.add(PbiBuilder.from(pb.directory(wd.toFile())));

        isConfigured = true;
        return true;
    }
}
