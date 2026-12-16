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

import org.jetbrains.annotations.NotNull;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.params.ThisAppProps;
import org.nesvilab.fragpipe.tools.diann.DiannPanel;
import org.nesvilab.fragpipe.tools.fragdia.FragDiaPanel;
import org.nesvilab.fragpipe.tools.fragspeclib.FragSpecLibPanel;
import org.nesvilab.utils.StringUtils;

import java.nio.file.Path;
import java.util.Collection;
import java.util.Comparator;
import java.util.HashSet;
import java.util.Set;
import java.util.regex.Pattern;

public class InputLcmsFile implements Comparable<InputLcmsFile> {
    private final Path path;
    private final String experiment;
    private final Integer replicate;
    private final String dataType;
    /** How FragPipe chose the data type, as the Data type cell's tooltip says; null when the data type was given. */
    private final String dataTypeSource;

    /** The source of a data type that the file-name rule ({@link #guessDataType}) chose. */
    public static final String FROM_FILE_NAME = "From file name";
    public static final String REASON_MULTIPLE_DOTS = "has multiple dots";
    public static final String disallowedChars = "[^A-Za-z0-9_.\\[\\]()+\\-]";
    public static final Pattern disallowedExperimentPattern = Pattern.compile("[^A-Za-z0-9_]");
    public static final String REASON_DISALLOWED_CHARS = "has disallowed characters";
    public static final String dirDisallowedChars = "[^A-Za-z0-9_.\\[\\]()+\\-/\\\\:]";

    /** @param dataType null to choose it by the file name */
    public InputLcmsFile(Path path, String experiment, Integer replicate, String dataType) {
        this(path, experiment, replicate, dataType, null);
    }

    /**
     * @param dataType null to choose it by the file name
     * @param dataTypeSource how FragPipe chose the data type, or null when it was given; with a null data type, says
     *     why the file name chose it, and is {@link #FROM_FILE_NAME} when null
     */
    public InputLcmsFile(Path path, String experiment, Integer replicate, String dataType, String dataTypeSource) {
        this.path = path;
        experiment = experiment != null ? experiment.trim() : ThisAppProps.DEFAULT_LCMS_EXP_NAME;
        this.experiment = disallowedExperimentPattern.matcher(experiment).replaceAll("_");
        this.replicate = replicate;

        if (dataType == null) {
            this.dataType = guessDataType(path);
            this.dataTypeSource = dataTypeSource != null ? dataTypeSource : FROM_FILE_NAME;
        } else {
            this.dataTypeSource = dataTypeSource;
            switch (dataType.trim().toLowerCase()) {
                case "dia":
                    this.dataType = "DIA";
                    break;
                case "gpf-dia":
                    this.dataType = "GPF-DIA";
                    break;
                case "dia-quant":
                    this.dataType = "DIA-Quant";
                    break;
                case "dia-lib":
                    this.dataType = "DIA-Lib";
                    break;
                case "dda+":
                    this.dataType = "DDA+";
                    break;
                default:
                    this.dataType = "DDA";
            }
        }
    }

    public InputLcmsFile(InputLcmsFile other) {
        this.path = other.path;
        this.experiment = other.experiment;
        this.replicate = other.replicate;
        this.dataType = other.dataType;
        this.dataTypeSource = other.dataTypeSource;
    }

    /** This file in another experiment or replicate, keeping its data type and how it was chosen. */
    public InputLcmsFile withGroup(String experiment, Integer replicate) {
        return new InputLcmsFile(path, experiment, replicate, dataType, dataTypeSource);
    }

    /** This file with the data type its contents decided, or by its file name when they did not decide. */
    public InputLcmsFile withDetected(DataTypeDetector.Result detected) {
        return new InputLcmsFile(path, experiment, replicate, detected.dataType, detected.source());
    }

    private static String guessDataType(Path filePath) {
        String fileName = filePath.toAbsolutePath().normalize().toString();
        if (fileName.toLowerCase().contains("dda")
            || fileName.contains("_Q1.")
            || fileName.contains("_Q2.")
            || fileName.contains("_Q3.")
            || fileName.contains("_diatracer.")) { // DDA has higher priority.
            return "DDA";
        } else if (fileName.contains("DIA")) { // DIA has to be upper case.
            return "DIA";
        } else if (fileName.contains("WWA")) {
            return "DDA+";
        } else if (filePath.getFileName() != null && filePath.getFileName().toString().endsWith(".d")) { // timsTOF .d is taken as diaPASEF unless its path says otherwise.
            return "DIA";
        } else {
            return "DDA";
        }
    }

    public Path outputDir(Path workDir) {
        return workDir.resolve(getGroup());
    }

    @Override
    public boolean equals(Object o) {
        if (o instanceof InputLcmsFile) {
            return compareTo((InputLcmsFile) o) == 0;
        } else {
            return false;
        }
    }

    public int compareTo(@NotNull InputLcmsFile other) { // the sorting here must be consistent with the one in LcmsFileGroup
        Comparator<InputLcmsFile> comparator = Comparator.comparing(InputLcmsFile::getGroup2).thenComparing(InputLcmsFile::getDataType).thenComparing(p -> p.path.toAbsolutePath().normalize().toString());
        return comparator.compare(this, other);
    }

    @Override
    public int hashCode() {
        return (getPath().toAbsolutePath() + "-" + getGroup2() + "-" + getDataType()).hashCode();
    }

    @Override
    public String toString() {
        return String.format("InputLcmsFile{group: '%s', dataType: '%s', path: '%s'}", getGroup2(), getDataType(), getPath());
    }

    public String getGroup() {
        final DiannPanel diannPanel = Fragpipe.getStickyStrict(DiannPanel.class);
        final FragSpecLibPanel fragSpecLibPanel = Fragpipe.getStickyStrict(FragSpecLibPanel.class);
        final FragDiaPanel fragDiaPanel = Fragpipe.getStickyStrict(FragDiaPanel.class);
        // FragSpecLib builds a single empirical spectral library from all input files,
        // and DIA-NN and FragDIA search a single library across all of them, so collapse every
        // experiment/group into one (empty name -> root output dir) instead of writing
        // per-experiment subfolders.
        if (diannPanel.isRun() || fragSpecLibPanel.isRun() || fragDiaPanel.isRun()) {
            return "";
        }
        if (getReplicate() != null) {
            if (StringUtils.isNullOrWhitespace(experiment)) {
                return "exp_" + getReplicate();
            } else {
                return experiment + "_" + getReplicate();
            }
        }
        return experiment;
    }

    public String getGroup2() {
        if (getReplicate() != null) {
            if (StringUtils.isNullOrWhitespace(experiment)) {
                return "exp_" + getReplicate();
            } else {
                return experiment + "_" + getReplicate();
            }
        }
        return experiment;
    }

    public String getExperiment() {
        return experiment;
    }

    public Integer getReplicate() {
        return replicate;
    }

    public String getDataType() {
        return dataType;
    }

    /** How FragPipe chose the data type, such as "Detected: diaPASEF frames (MsMsType 9)"; null when it was given. */
    public String getDataTypeSource() {
        return dataTypeSource;
    }

    /** Whether FragPipe chose the data type, as it does when none is given. */
    public boolean isDataTypeChosen() {
        return dataTypeSource != null;
    }

    public Path getPath() {
        return path;
    }

    private static<T> void addNonNull(Collection<? super T> collection, T value) {
        if (value != null) {
            collection.add(value);
        }
    }

    public static Set<String> validatePath(String dir) {
        Set<String> reasons = new HashSet<>();
        addNonNull(reasons, testDirHasNonAllowedChars(dir));
        return reasons;
    }

    public static Set<String> validateFilename(String fn) {
        Set<String> reasons = new HashSet<>();
        addNonNull(reasons, testHasMoreThanOneDot(fn));
        addNonNull(reasons, testHasNonAllowedChars(fn));
        return reasons;
    }

    private static String testHasMoreThanOneDot(String s) {
        return (s != null && s.chars().filter(c -> c == '.').count() > 1) ? REASON_MULTIPLE_DOTS : null;
    }

    private static String testHasNonAllowedChars(String s) {
        if (s == null) {
            return null;
        }
        return Pattern.compile(disallowedChars).matcher(s).find() ? REASON_DISALLOWED_CHARS : null;
    }

    private static String testDirHasNonAllowedChars(String s) {
        if (s == null) {
            return null;
        }
        return Pattern.compile(dirDisallowedChars).matcher(s).find() ? REASON_DISALLOWED_CHARS : null;
    }

}
