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

import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.tabs.ToolsFolder;
import org.nesvilab.fragpipe.tools.opair.OPairParams;
import org.nesvilab.fragpipe.util.PairScans;
import org.nesvilab.utils.SwingUtils;
import java.awt.Component;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import org.jooq.lambda.Seq;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class CmdPairScans extends CmdBase {

    private static final Logger log = LoggerFactory.getLogger(CmdPairScans.class);
    public static final String NAME = "PairScans";
    public static final String JAR_MSFTBX_NAME = ToolingUtils.BATMASS_IO_JAR;
    private static String[] JAR_DEPS = {JAR_MSFTBX_NAME};
    private static final List<String> SUPPORTED_FORMATS = Arrays.asList("mzML", "mzXML");

    public CmdPairScans(boolean isRun, Path workDir) {
        super(isRun, workDir);
    }

    @Override
    public String getCmdName() {
        return NAME;
    }

    public boolean configure(Component component,
        Path extLibsThermo,
        Path extLibsBruker,
        Path jarFragpipe,
        int ramGb,
        int nThreads,
        List<InputLcmsFile> lcmsFiles,
        OPairParams params) {
        initPreConfig();

        final List<Path> deps = FragpipeLocations.checkMissing(Seq.of(JAR_DEPS));
        if (deps == null || deps.isEmpty()) {
            SwingUtils.showErrorDialog(component, "Could not find " + String.join(", ", JAR_DEPS) + " for scan pairing.", "Error");
            return false;
        }
        final List<Path> classpathJars = Seq.of(jarFragpipe.toAbsolutePath().normalize()).concat(deps).toList();

        List<String> sup = new ArrayList<>(SUPPORTED_FORMATS);
        if (extLibsBruker != null) {
            sup.add("d");
        }
        if (extLibsThermo != null) {
            sup.add("raw");
        }
        if (!checkCompatibleFormats(component, lcmsFiles, sup)) {
            return false;
        }

        String brukerLib = "";
        String thermoLib = "";

        if (extLibsBruker != null) {
            brukerLib = createJavaDParamString("libs.bruker.dir", extLibsBruker.toString());
        } else {
            if (lcmsFiles.stream().anyMatch(f -> f.getPath().getFileName().toString().toLowerCase().endsWith(".d"))) {
                if (Fragpipe.headless) {
                    log.error("When processing .d files PairScans requires native Bruker libraries, which come with MSFragger in its ext/bruker folder. " + ToolsFolder.reinstallAdvice());
                } else {
                    SwingUtils.showErrorDialog(component, "When processing .d files PairScans requires native Bruker libraries, which come with MSFragger in its ext/bruker folder. " + ToolsFolder.reinstallAdvice(), NAME + " error");
                }
                return false;
            }
        }

        if (extLibsThermo != null) {
            thermoLib = createJavaDParamString("libs.thermo.dir", extLibsThermo.toString());
        } else {
            if (lcmsFiles.stream().anyMatch(f -> f.getPath().getFileName().toString().toLowerCase().endsWith(".raw"))) {
                if (Fragpipe.headless) {
                    log.error("When processing .RAW files PairScans requires native Thermo libraries, which come with MSFragger in its ext/thermo folder. " + ToolsFolder.reinstallAdvice());
                } else {
                    SwingUtils.showErrorDialog(component, "When processing .RAW files PairScans requires native Thermo libraries, which come with MSFragger in its ext/thermo folder. " + ToolsFolder.reinstallAdvice(), NAME + " error");
                }
                return false;
            }
        }

        for (InputLcmsFile lcms : lcmsFiles) {
            List<String> cmd = new ArrayList<>();
            cmd.addAll(Fragpipe.getJavaCmd());
            cmd.add("-Xmx" + ramGb + "G");
            if (!brukerLib.isEmpty()) {
                cmd.add(brukerLib);
            }
            if (!thermoLib.isEmpty()) {
                cmd.add(thermoLib);
            }
            cmd.add("-cp");
            cmd.add(constructClasspathString(classpathJars));
            cmd.add(PairScans.class.getCanonicalName());
            cmd.add(lcms.getPath().toAbsolutePath().normalize().toString());
            cmd.add(nThreads + "");
            cmd.add(params.getActivation1());
            cmd.add(params.getActivation2());
            cmd.add(String.valueOf(params.isSingleScanType()));
            ProcessBuilder pb = new ProcessBuilder(cmd);
            pbis.add(PbiBuilder.from(pb));
        }

        isConfigured = true;
        return true;
    }

    public static boolean checkCompatibleFormats(Component comp, List<InputLcmsFile> inputLcmsFiles, List<String> supportedFormats) {
        List<String> notSupportedExts = getNotSupportedExts(inputLcmsFiles, supportedFormats);
        if (!notSupportedExts.isEmpty()) {
            if (Fragpipe.headless) {
                log.error(".{} files need the \"ext\" folder from MSFragger.", String.join(", ", notSupportedExts));
            } else {
                SwingUtils.showErrorDialog(comp, String.format(".%s files need the \"ext\" folder from MSFragger.", String.join(", ", notSupportedExts)), NAME + " error");
            }
            return false;
        }
        return true;
    }
}
