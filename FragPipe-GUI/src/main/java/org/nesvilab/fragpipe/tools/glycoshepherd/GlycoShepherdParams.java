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

package org.nesvilab.fragpipe.tools.glycoshepherd;

import org.jooq.lambda.Seq;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.utils.StringUtils;
import java.nio.file.Path;
import java.util.*;
import java.util.Map.Entry;
import java.util.stream.Collectors;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.utils.PropertiesUtils;

public class GlycoShepherdParams {
    private static final Logger log = LoggerFactory.getLogger(GlycoShepherdParams.class);
    /**
     * Dataset string format is `dataset = (set-name) (path-to-psm.tsv) (path-to-mzml-folder)`
     */
    public static final String PROP_DATASET = "dataset";
    public static final String DEFAULT_DATASET_NAME = "dataset01";

    private final Path workDir;
    private final Map<LcmsFileGroup, Path> groups;
    private Map<String, String> props;

    public GlycoShepherdParams(Path workDir, Map<LcmsFileGroup, Path> groups) {
        this.workDir = workDir;
        this.groups = groups;
    }

    public GlycoShepherdParams(Path workDir, Map<LcmsFileGroup, Path> groups, Map<String, String> props) {
        this(workDir, groups);
        this.props = new HashMap<>(props);
    }

    public String createConfig() {
        StringBuilder sb = new StringBuilder();
        Set<Path> lcmsDirsUnique = new HashSet<>();
        for (Entry<LcmsFileGroup, Path> entry : groups.entrySet()) {
            LcmsFileGroup fileGroup = entry.getKey();
            Path psmTsv = fileGroup.outputDir(workDir).resolve("psm.tsv");
            final String datasetName = StringUtils.isNullOrWhitespace(fileGroup.name) ? DEFAULT_DATASET_NAME : fileGroup.name;
            sb.append(PROP_DATASET).append(" = ")
                    .append(datasetName).append(" ")
                    .append(psmTsv).append("\n");
            for (InputLcmsFile file : entry.getKey().lcmsFiles) {
                lcmsDirsUnique.add(file.getPath().toAbsolutePath().getParent());
            }
        }
        // write unique lcms file directories to config
        for (Path path : lcmsDirsUnique) {
            sb.append("lcms_dir").append(" = ").append(path).append("\n");
        }

        if (props != null && !props.isEmpty()) {
            sb.append("\n");
            props.entrySet().stream()
                    .filter(e -> !e.getKey().startsWith("ui."))
                    .sorted(Entry.comparingByKey())
                    .forEach(e -> sb.append(e.getKey()).append(" = ").append(e.getValue()).append("\n"));
        }

        return sb.toString();
    }

    public String getProp(String key) {
        if (props == null) {
            return null;
        }
        return props.getOrDefault(key, "");
    }

    public boolean needsIonQuant() {
        if (props == null) {
            return false;
        }
        return getProp("glyco_skip_ms1").equalsIgnoreCase("false");
    }
}
