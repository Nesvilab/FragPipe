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

import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.api.PropsFile;
import org.nesvilab.fragpipe.tabs.TabQuant;
import org.nesvilab.fragpipe.util.BatchRun;
import org.nesvilab.fragpipe.util.JobFiles;
import java.awt.Component;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import org.nesvilab.utils.OsUtils;
import org.nesvilab.utils.SwingUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class CmdBatch extends CmdBase {

    private static final Logger log = LoggerFactory.getLogger(CmdBatch.class);
    /** The name of a queued run's step: the headless FragPipe that runs the job. */
    public static final String NAME = "Queued run";


    public CmdBatch(boolean isRun, Path workDir) {
        super(isRun, workDir);
    }

    @Override
    public String getCmdName() {
        return NAME;
    }

    public boolean configure(Component comp, BatchRun run) {
        return configure(comp, run, false);
    }

    /** With {@code resume}, the headless run resumes the run before it in the job's output folder ({@code --resume}). */
    public boolean configure(Component comp, BatchRun run, boolean resume) {
        initPreConfig();
        if (!JobFiles.checkPaths(comp, run, true)) {
            return false;
        }
        // Checked here, on the job's own workflow: the headless run would refuse it too, but could name only the copy
        // made below for a new FASTA, which is made again from the job's workflow on every start.
        final PropsFile jobWorkflow = FragpipeLocations.get().tryLoadSilently(run.workflowPath, "user");
        if (jobWorkflow != null && TabQuant.refuseWorkflow(comp, jobWorkflow, run.workflowPath)) {
            return false;
        }

        Path workflow = run.workflowPath;
        if (run.fastaPath != null) {
            try {
                workflow = JobFiles.editWorkflowFasta(run.workflowPath, run.fastaPath, run.outputPath);
            } catch (IOException e) {
                SwingUtils.showErrorDialog(comp, String.format("Could not edit workflow file %s with the new fasta path %s:\n%s\n This job will be skipped.", run.workflowPath, run.fastaPath, e.getMessage()), "Workflow file editing failed");
                return false;
            }
        }

        ProcessBuilder pb = new ProcessBuilder(command(FragpipeLocations.get().getFragpipeBin(), workflow, run, resume));
        // use bundled Java if on Windows
        final Path bundledJava = bundledJavaHome();
        if (bundledJava != null) {
            String javaHome = bundledJava.toString();
            pb.environment().put("JAVA_HOME", javaHome);
            // update the PATH to have the bundled Java first
            pb.environment().compute("Path", (k, path) -> javaHome + "\\bin;" + path);
        }
        pb.directory(run.outputPath.toFile());
        pbis.add(PbiBuilder.from(pb));

        isConfigured = true;
        return true;
    }

    /**
     * The JRE a job runs on, on Windows: the one the package bundles in jre/. Null elsewhere, and where jre/ holds no
     * bin/java.exe (as in a build from the repository), so that the job runs on the Java of JAVA_HOME or the PATH.
     */
    public static Path bundledJavaHome() {
        if (!OsUtils.isWindows()) {
            return null;
        }
        final Path jre = FragpipeLocations.get().getDirFragpipeRoot().resolve("jre").toAbsolutePath().normalize();
        return Files.isRegularFile(jre.resolve("bin").resolve("java.exe")) ? jre : null;
    }

    /**
     * The lines a Windows script of jobs starts with, to run them on the JRE at {@code javaHome} as {@link #configure}
     * runs a job: JAVA_HOME set to it, and its bin folder first on the PATH. None for a null one.
     */
    public static List<String> windowsScriptJava(Path javaHome) {
        if (javaHome == null) {
            return List.of();
        }
        return List.of("set \"JAVA_HOME=" + javaHome + "\"", "set \"Path=" + javaHome + "\\bin;%Path%\"");
    }

    /**
     * The headless run of the job {@code run} with the launcher {@code fragpipeBin} and the
     * {@code workflow} file it runs. It is not given --config-tools-folder: every edition runs a job
     * with the tools folder in its installation, and ignores the flag.
     */
    public static List<String> command(Path fragpipeBin, Path workflow, BatchRun run) {
        return command(fragpipeBin, workflow, run, false);
    }

    /** As {@link #command(Path, Path, BatchRun)}, with {@code --resume} for a run that resumes the run before it in its output folder. */
    public static List<String> command(Path fragpipeBin, Path workflow, BatchRun run, boolean resume) {
        List<String> cmd = new ArrayList<>();
        cmd.add(fragpipeBin.toAbsolutePath().normalize().toString());
        cmd.add("--headless");
        cmd.add("--workflow");
        cmd.add(String.valueOf(workflow.toAbsolutePath().normalize()));
        cmd.add("--manifest");
        cmd.add(String.valueOf(run.manifestPath.toAbsolutePath().normalize()));
        cmd.add("--workdir");
        cmd.add(String.valueOf(run.outputPath.toAbsolutePath().normalize()));
        cmd.add("--ram");
        cmd.add(String.valueOf(run.ram));
        cmd.add("--threads");
        cmd.add(String.valueOf(run.threads));
        if (resume) {
            cmd.add("--resume");
        }
        return cmd;
    }
}
