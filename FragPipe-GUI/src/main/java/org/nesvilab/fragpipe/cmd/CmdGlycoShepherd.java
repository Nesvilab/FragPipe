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
import java.io.BufferedWriter;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import javax.swing.JOptionPane;
import org.jooq.lambda.Seq;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.fragpipe.tabs.ToolsFolder;
import org.nesvilab.fragpipe.tools.glycoshepherd.GlycoShepherdParams;
import org.nesvilab.utils.SwingUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import static org.nesvilab.fragpipe.cmd.CmdPairScans.checkCompatibleFormats;


public class CmdGlycoShepherd extends CmdBase {
    private static final Logger log = LoggerFactory.getLogger(CmdGlycoShepherd.class);
    public static final String NAME = "GlycoShepherd";
    public static final String CONFIG_FN = "glycoshepherd.config";
    public static final String JAR_GLYCOSHEPHERD_NAME = "tools/supporting/glyco-shepherd/glycoshepherd-*.jar";
    /** Fully qualified name, such as one you'd use for `java -cp my.jar com.example.MyClass`. */
    public static final String JAR_GLYCOSHEPHERD_MAIN_CLASS = "glycoshepherd.GlycoShepherd";
    public static final String[] JAR_DEPS = {ToolingUtils.BATMASS_IO_JAR, ToolingUtils.JFREECHART_JAR, ToolingUtils.COMMONS_MATH3_JAR, ToolingUtils.HIPPARCHUS_CORE_JAR, ToolingUtils.HIPPARCHUS_STAT_JAR};
    public static final List<String> SUPPORTED_FORMATS = Arrays.asList("mzML", "mzXML");
    private static final String THERMO_RAW_EXT = "RAW";
    private static final String BRUKER_RAW_EXT = "d";

    public CmdGlycoShepherd(boolean isRun, Path workDir) {
        super(isRun, workDir);
    }

    @Override
    public String getCmdName() {
        return NAME;
    }

    public boolean configure(Component comp,
                             boolean isDryRun,
                             Path extLibsThermo,
                             Path extLibsBruker,
                             int ramGb,
                             Map<LcmsFileGroup, Path> mapGroupsToProtxml,
                             Map<String, String> props,
                             Path binIonQuant,
                             List<InputLcmsFile> lcmsFiles
    ) {

        initPreConfig();

        // check vendor format input files vs provided reader libraries
        ArrayList<String> sup = new ArrayList<>(SUPPORTED_FORMATS);
        if (extLibsThermo != null) {
            sup.add(THERMO_RAW_EXT);
        }
        if (extLibsBruker != null) {
            sup.add(BRUKER_RAW_EXT);
        }
        if (!checkCompatibleFormats(comp, lcmsFiles, sup)) {
            return false;
        }
        String thermoLib = "";
        if (extLibsThermo != null) {
            thermoLib = createJavaDParamString("libs.thermo.dir", extLibsThermo.toString());
        } else {
            if (lcmsFiles.stream().anyMatch(f -> f.getPath().getFileName().toString().toLowerCase().endsWith(".raw"))) {
                if (Fragpipe.headless) {
                    log.error("When processing .RAW files, GlycoShepherd requires native Thermo libraries, which come with MSFragger in its ext/thermo folder. " + ToolsFolder.reinstallAdvice());
                } else {
                    SwingUtils.showErrorDialog(comp, "When processing .RAW files, GlycoShepherd requires native Thermo libraries, which come with MSFragger in its ext/thermo folder. " + ToolsFolder.reinstallAdvice(), NAME + " error");
                }
                return false;
            }
        }
        String brukerLib = "";
        if (extLibsBruker != null) {
            brukerLib = createJavaDParamString("libs.bruker.dir", extLibsBruker.toString());
        } else {
            if (lcmsFiles.stream().anyMatch(f -> f.getPath().getFileName().toString().toLowerCase().endsWith(".d"))) {
                if (Fragpipe.headless) {
                    log.error("When processing .d files, GlycoShepherd requires native Bruker libraries, which come with MSFragger in its ext/bruker folder. " + ToolsFolder.reinstallAdvice());
                } else {
                    SwingUtils.showErrorDialog(comp, "When processing .d files, GlycoShepherd requires native Bruker libraries, which come with MSFragger in its ext/bruker folder. " + ToolsFolder.reinstallAdvice(), NAME + " error");
                }
                return false;
            }
        }

        final List<Path> classpathJars = FragpipeLocations.checkMissing(Seq.of(JAR_GLYCOSHEPHERD_NAME).concat(JAR_DEPS));
        if (classpathJars == null) {
            return false;
        }

        GlycoShepherdParams params = new GlycoShepherdParams(wd, mapGroupsToProtxml, props);

        String config;
        try {
            config = params.createConfig();
        } catch (Exception e) {
            if (Fragpipe.headless) {
                log.error("Could not configure GlycoShepherd. Error message: {}", e.getMessage());
            } else {
                String msg = "Could not configure GlycoShepherd.\n<br/><br/>Error message:" + e.getMessage();
                SwingUtils.showDialog(comp, SwingUtils.createClickableHtml(msg), NAME + " configuration error", JOptionPane.WARNING_MESSAGE);
            }
            return false;
        }

        // write config file
        Path pathConfig = wd.resolve(CONFIG_FN);

        if (!isDryRun) {
            log.debug("Writing {} config to file: {}", NAME, pathConfig);
            try {
                Files.deleteIfExists(pathConfig);
            } catch (IOException e) {
                if (Fragpipe.headless) {
                    log.error("Could not delete existing config file: " + pathConfig);
                } else {
                    SwingUtils.showDialog(comp, SwingUtils.createClickableHtml("Could not delete existing config file:<br/>\n" + pathConfig), NAME + " configuration error", JOptionPane.WARNING_MESSAGE);
                }
                return false;
            }
            try (BufferedWriter bw = Files.newBufferedWriter(pathConfig, StandardCharsets.UTF_8, StandardOpenOption.CREATE_NEW)) {
                bw.write(config);
                bw.flush();
            } catch (IOException e) {
                if (Fragpipe.headless) {
                    log.error("Error writing GlycoShepherd config to file. Error message: {}", e.getMessage());
                } else {
                    String msg = "Error writing GlycoShepherd config to file.\n<br/><br/>Error message: " + e.getMessage();
                    SwingUtils.showDialog(comp, SwingUtils.createClickableHtml(msg), NAME + " configuration error", JOptionPane.WARNING_MESSAGE);
                }
                return false;
            }
        }

        // builders
        List<String> cmd = new ArrayList<>();
        cmd.addAll(Fragpipe.getJavaCmd());
        cmd.add("-Xmx" + ramGb + "G");
        if (extLibsThermo != null) {
            cmd.add(thermoLib);
        }
        if (extLibsBruker != null) {
            cmd.add(brukerLib);
        }
        cmd.add("-cp");
        if (params.needsIonQuant()) {
            cmd.add(constructClasspathString(classpathJars, binIonQuant));
        } else {
            cmd.add(constructClasspathString(classpathJars));
        }
        cmd.add(JAR_GLYCOSHEPHERD_MAIN_CLASS);
        cmd.add("\"" + pathConfig.toAbsolutePath() + "\"");
        ProcessBuilder pb = new ProcessBuilder(cmd);
        pb.directory(wd.toFile());
        pbis.add(PbiBuilder.from(pb));

        isConfigured = true;
        return true;
    }
}
