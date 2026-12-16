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

package org.nesvilab.fragpipe.tools.glyco;

import static javax.swing.JOptionPane.OK_CANCEL_OPTION;

import java.awt.Component;
import java.io.File;
import java.io.IOException;
import java.math.BigDecimal;
import java.math.RoundingMode;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.*;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import javax.swing.JFileChooser;
import javax.swing.JOptionPane;
import javax.swing.filechooser.FileFilter;
import javax.swing.filechooser.FileNameExtensionFilter;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.dialogs.GlycanLoaderFollowupPanel;
import org.nesvilab.fragpipe.dialogs.UndefinedGlycanElementsDialog;
import org.nesvilab.fragpipe.tabs.TabGlyco;
import org.nesvilab.fragpipe.tools.glyco.GlycanDatabaseFile.UndefinedElements;
import org.nesvilab.fragpipe.util.AAMasses;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Dialogs;
import org.nesvilab.utils.swing.FileChooserUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import umich.ms.glyco.*;

public class GlycoMassLoader {
    public List<Glycan> glycanDB;
    public List<Glycan> glycanDBnoCombos;
    public GlycanLoaderFollowupPanel optionsPanel;
    public HashMap<String, GlycanResidue> glycanResidues;
    public ArrayList<GlycanResidue> glycanResidueDefinitions;
    public HashMap<String, GlycanMod> glycanMods;
    public List<GlycanMod> glycanModDefinitions;
    /** GlyTouCan IDs of the loaded database's glycans, by glycan name, if its file had them (see {@link GlycanDatabaseFile}) */
    public Map<String, String> glyTouCanIds = new HashMap<>();

    private static final Logger log = LoggerFactory.getLogger(GlycoMassLoader.class);
    public static final String GLYCAN_RESIDUES_NAME = "glycan_residues.txt";
    public static final String GLYCAN_MODS_NAME = "glycan_mods.txt";
    public static final String OXONIUM_IONS_NAME = "oxonium_ion_list.txt";
    public static final String PROP_FILECHOOSER_LAST_PATH = "glycoloader.filechooser.path";
    public static final double PROTON_MASS = 1.00727647;

    /**
     * Y ions (peptide plus this glycan remainder) ordered by how many N-glycan compositions' Y lists contain them, most
     * common first (the same ranking in human and yeast N-glycan databases). In detailed offset mode, a glycan's Y ions
     * are by default the first {@link #DEFAULT_NUM_COMMON_Y_IONS_NGLYCAN} of these that it can produce, plus Y0.
     */
    public static final List<String> COMMON_Y_IONS_NGLYCAN = Collections.unmodifiableList(Arrays.asList(
            "HexNAc(1)",
            "HexNAc(2)",
            "HexNAc(2)Hex(1)",
            "HexNAc(2)Hex(2)",
            "HexNAc(2)Hex(3)",
            "HexNAc(3)",
            "HexNAc(3)Hex(1)",
            "HexNAc(4)",
            "HexNAc(1)Fuc(1)",
            "HexNAc(2)Fuc(1)"));
    public static final int DEFAULT_NUM_COMMON_Y_IONS_NGLYCAN = 5;

    /**
     * Common Y ions when not in N-glycan mode (e.g. O-glycans): the N-glycan ranking with HexNAc(1)Hex(1), common for
     * O-glycans, second. A glycan's Y ions are by default the first {@link #DEFAULT_NUM_COMMON_Y_IONS_OGLYCAN} of these
     * that it can produce, plus Y0.
     */
    public static final List<String> COMMON_Y_IONS_OGLYCAN = Collections.unmodifiableList(Arrays.asList(
            "HexNAc(1)",
            "HexNAc(1)Hex(1)",
            "HexNAc(2)",
            "HexNAc(2)Hex(1)",
            "HexNAc(2)Hex(2)",
            "HexNAc(2)Hex(3)",
            "HexNAc(3)",
            "HexNAc(3)Hex(1)",
            "HexNAc(4)",
            "HexNAc(1)Fuc(1)",
            "HexNAc(2)Fuc(1)"));
    public static final int DEFAULT_NUM_COMMON_Y_IONS_OGLYCAN = 3;

    public static List<String> getCommonYIons(boolean nGlycan) {
        return nGlycan ? COMMON_Y_IONS_NGLYCAN : COMMON_Y_IONS_OGLYCAN;
    }

    public static int getDefaultNumCommonYIons(boolean nGlycan) {
        return nGlycan ? DEFAULT_NUM_COMMON_Y_IONS_NGLYCAN : DEFAULT_NUM_COMMON_Y_IONS_OGLYCAN;
    }

    /** Most diagnostic ions written for one detailed offset: more are rarely helpful and make the offsets string very long. */
    public static final int MAX_DIAGNOSTIC_IONS = 10;

    public GlycoMassLoader(boolean msfraggerOnly) {
        glycanDB = new ArrayList<>();
        glycanDBnoCombos = new ArrayList<>();
        reloadGlycanDefinitions();
    }

    /**
     * (Re)read the glycan residue and modification definitions from the internal definition files.
     */
    public void reloadGlycanDefinitions() {
        glycanResidues = GlycanParser.parseGlycoResiduesDB(FragpipeLocations.get().getDirGlycanDatabases().resolve(GLYCAN_RESIDUES_NAME).toString());
        glycanResidueDefinitions = new ArrayList<>(glycanResidues.values());
        glycanResidueDefinitions.sort(GlycanResidue::compareTo);
        glycanMods = GlycanParser.parseGlycoModsDB(FragpipeLocations.get().getDirGlycanDatabases().resolve(GLYCAN_MODS_NAME).toString(), glycanResidues.size(), glycanResidues);
        glycanModDefinitions = new ArrayList<>(glycanMods.values());
        glycanModDefinitions.sort(GlycanMod::compareTo);
        glycanResidues.putAll(glycanMods);
    }




    /**
     * Read a glycan database file into {@link #glycanDB} (and its GlyTouCan IDs, if it has them, into
     * {@link #glyTouCanIds}). If it uses residue names missing from the definitions, first asks the user whether to add
     * them (see {@link UndefinedGlycanElementsDialog}).
     * @return false if nothing was loaded: the user canceled, or the file could not be read
     */
    private boolean loadGlycansFromFile(Component parent, Path selectedPath) {
        glycanDB = new ArrayList<>();
        glyTouCanIds = new HashMap<>();
        try {
            GlycanDatabaseFile db = GlycanDatabaseFile.read(selectedPath);
            UndefinedElements undefined = db.findUndefinedElements(glycanResidues);
            if (!undefined.isEmpty()) {
                log.info("Glycan database {} uses {} undefined residue names: {}", selectedPath, undefined.elements.size(),
                        undefined.elements.values().stream().map(e -> e.name).collect(Collectors.joining(", ")));
                UndefinedGlycanElementsDialog dialog = new UndefinedGlycanElementsDialog(SwingUtils.findParentFrame(parent),
                        selectedPath.getFileName().toString(), undefined, glycanResidues);
                dialog.setVisible(true);
                if (dialog.getResult() == UndefinedGlycanElementsDialog.Result.CANCEL) {
                    return false;
                }
                if (dialog.getResult() == UndefinedGlycanElementsDialog.Result.ADD) {
                    addGlycanDefinitions(FragpipeLocations.get().getDirGlycanDatabases(), dialog.getNewResidues(), dialog.getNewMods(),
                            dialog.getNewAlternateNames(), dialog.getNewOxoniumIons());
                    reloadGlycanDefinitions();
                }
            }
            glycanDB = db.parse(glycanResidues);
            glyTouCanIds = db.getGlyTouCanIds(glycanResidues);
            return true;
        } catch (IOException | RuntimeException ex) {
            log.error("Error loading glycan database {}", selectedPath, ex);
            SwingUtils.showErrorDialog(parent, "Could not load the glycan database " + selectedPath + ":\n" + ex.getMessage(), "Error loading glycan database");
            glycanDB = new ArrayList<>();
            return false;
        }
    }

    /**
     * Add definitions to the definition tables in {@code dir}: new residues and mods at the end of their tables, alternate
     * names to existing residues or mods, and oxonium ions at the end of the oxonium ion table.
     * @param newAlternateNames alternate names to add, by the name of the residue or mod to add them to
     */
    static void addGlycanDefinitions(Path dir, List<GlycanDefinition> newResidues, List<GlycanDefinition> newMods,
                                     Map<String, List<String>> newAlternateNames, List<OxoniumIonDefinition> newOxoniumIons) throws IOException {
        Path residuesFile = dir.resolve(GLYCAN_RESIDUES_NAME);
        Path modsFile = dir.resolve(GLYCAN_MODS_NAME);
        List<GlycanDefinition> residues = GlycanDefinition.readResidues(residuesFile);
        List<GlycanDefinition> mods = GlycanDefinition.readMods(modsFile);
        for (Map.Entry<String, List<String>> e : newAlternateNames.entrySet()) {
            GlycanDefinition target = Stream.concat(residues.stream(), mods.stream()).filter(d -> d.name.equalsIgnoreCase(e.getKey()))
                    .findFirst().orElseThrow(() -> new IOException("No glycan residue or modification named " + e.getKey()));
            List<String> names = new ArrayList<>(target.alternateNameList());
            names.addAll(e.getValue());
            target.alternateNames = String.join(",", names);
        }
        residues.addAll(newResidues);
        mods.addAll(newMods);
        GlycanDefinition.writeTables(residuesFile, modsFile, residues, mods);
        if (!newOxoniumIons.isEmpty()) {
            Path oxoniumFile = dir.resolve(OXONIUM_IONS_NAME);
            List<OxoniumIonDefinition> ions = OxoniumIonDefinition.read(oxoniumFile);
            ions.addAll(newOxoniumIons);
            OxoniumIonDefinition.write(oxoniumFile, ions);
        }
    }

    /**
     * Save glycans of the loaded database (from {@link #glycanDB} or {@link #glycanDBnoCombos}) to a file, with
     * {@link #glyTouCanIds}.
     */
    public void saveGlycanDBtoFile(Path outputPath, List<Glycan> glycans, GlycanDatabaseWriter.Options options, Component parent) {
        try {
            GlycanDatabaseWriter.write(outputPath, glycans, glyTouCanIds, options);
            log.info("Saved {} glycans to {}", glycans.size(), outputPath);
        } catch (IOException e) {
            SwingUtils.showErrorDialog(parent, "Error saving glycan database to file: " + outputPath + "\n" + e.getMessage(), "Error saving glycan database");
            log.error("Error saving glycan database to file: {}", outputPath, e);
        }
    }

    public void loadCustomGlycans(Component parent) {
        List<javax.swing.filechooser.FileFilter> glycFilters = new ArrayList<>();
        FileFilter filter = new FileNameExtensionFilter("Glycan or Mod Database (.txt, .csv, .tsv, .glyc, .gdb)", "txt", "csv", "tsv", "glyc", "gdb");
        glycFilters.add(filter);
        String loc = Fragpipe.propsVarGet(PROP_FILECHOOSER_LAST_PATH);
        JFileChooser fc = FileChooserUtils.builder("Select the Glycan or other Mod List file")
                .approveButton("Select").mode(FileChooserUtils.FcMode.FILES_ONLY)
                .acceptAll(false).multi(false).filters(glycFilters)
                .paths(Stream.of(loc)).create();

        int userSelection = fc.showOpenDialog(SwingUtils.findParentFrameForDialog(parent));
        if (JFileChooser.APPROVE_OPTION == userSelection) {
            Path selectedPath = fc.getSelectedFile().toPath();
            Fragpipe.propsVarSet(PROP_FILECHOOSER_LAST_PATH, selectedPath.toString());
            if (loadGlycansFromFile(parent, selectedPath)) {
                loadGlycansHelper(parent);
            }
        }
    }

    public void loadGlycansFromDatabase(Component parent, File glycoFile) {
        if (loadGlycansFromFile(parent, glycoFile.toPath())) {
            loadGlycansHelper(parent);
        }
    }

    public void loadGlycansHelper(Component parent) {
        if (!glycanDB.isEmpty()) {
            // glycan mods, combinations and filtering
            optionsPanel = new GlycanLoaderFollowupPanel(this);

            // the option pane's window, resizable: the table of glycan modifications takes the room it gains
            final int confirmation = JOptionPane.showConfirmDialog(parent, Dialogs.asMessage(optionsPanel, true),
                    GlycanLoaderFollowupPanel.TITLE, OK_CANCEL_OPTION);
            if (JOptionPane.OK_OPTION == confirmation) {
                TabGlyco.stopJTableEditing(optionsPanel.tableGlycoMods);
                optionsPanel.saveSettings();
                // combine glycan masses if requested (e.g. O-glycans)
                glycanDBnoCombos = new ArrayList<>(glycanDB);       // hold a copy of glycans without combination for O-Pair
                if (optionsPanel.getMaxCombos() > 1) {
                    glycanDB = generateGlycanCombos(glycanDB, optionsPanel.getMaxCombos(), optionsPanel.useMassFilter(), optionsPanel.getMaxMass(), optionsPanel.getMinMass());
                }
                if (optionsPanel.isGlycanModsChanged()) {
                    // user has specified glycan mods: update glycan database
                    addModsToGlycanDB(optionsPanel.getMaxModCombos());
                }
                if (optionsPanel.useMassFilter()) {
                    glycanDB = filterMasses(glycanDB, optionsPanel.getMinMass(), optionsPanel.getMaxMass());
                }
            } else {
                // reset the loaded glyans if user cancels at this point
                glycanDB = new ArrayList<>();
                glyTouCanIds = new HashMap<>();
            }
        }
    }

    /**
     * Update the loaded glycan DB with the user-specified glycan mods.
     * Call before generating glycan combinations or mass filtering.
     */
    private void addModsToGlycanDB(int maxCombos) {
        List<GlycanMod> enabledMods = optionsPanel.tableGlycoMods.model.getModifications(this).stream().filter(GlycanMod::isEnabled).collect(Collectors.toList());
        HashSet<String> glycansInDB = new HashSet<>();
        for (Glycan glycan: glycanDB) {
            glycansInDB.add(glycan.name);
        }
        glycanDB = addModsRecurse(glycanDB, enabledMods, glycansInDB, maxCombos);
    }

    /**
     * Recursive helper for adding modifications, used to generate all combinations of modifications by
     * adding all modified glycans for one mod to the glycan database, then recursing.
     * @param glycans
     * @param mods
     * @return
     */
    private List<Glycan> addModsRecurse(List<Glycan> glycans, List<GlycanMod> mods, HashSet<String> glycansInDB, int maxCombos) {
        if (mods.isEmpty()) {
            // reached the end
            return glycans;
        } else {
            GlycanMod thisMod = mods.remove(0);
            // add this mod to the glycans list
            List<Glycan> glycansWithMod = new ArrayList<>();
            for (Glycan glycan: glycans) {
                if (thisMod.isVariable) {
                    // varible mod - include both modified and unmodified glycans
                    glycansWithMod.add(glycan);
                    if (glycan.numModTypes >= maxCombos) {
                        continue;
                    }
                    int maxAllowed = thisMod.maxAllowed;
                    if (!thisMod.requiredRes.isEmpty()) {
                        int numAllowedSites = glycan.getNumAllowedSites(thisMod);
                        maxAllowed = Math.min(maxAllowed, numAllowedSites);
                    }
                    for (int i = 0; i < maxAllowed; i++) {
                        glycansWithMod.add(glycan.addMod(thisMod, i + 1));
                    }
                } else {
                    // fixed mod - do NOT include unmodified glycan. Ignore max allowed.
                    int maxAllowed = glycan.getNumResidues();
                    if (!thisMod.requiredRes.isEmpty()) {
                        maxAllowed = glycan.getNumAllowedSites(thisMod);
                    }
                    for (int i = 0; i < maxAllowed; i++) {
                        glycansWithMod.add(glycan.addMod(thisMod, i + 1));
                    }
                }
            }
            for (Glycan glycan: glycansWithMod) {
                if (!glycansInDB.contains(glycan.name)) {
                    glycans.add(glycan);
                    glycansInDB.add(glycan.name);
                }
            }
            return addModsRecurse(glycans, mods, glycansInDB, maxCombos);
        }
    }

    // Method for filtering if NOT using mass combinations
    private static List<Glycan> filterMasses(List<Glycan> inputGlycans, double minMass, double maxMass) {
        List<Glycan> filteredGlycans = new ArrayList<>();
        for (Glycan glycan : inputGlycans) {
            if (glycan.mass <= maxMass && glycan.mass >= minMass) {
                filteredGlycans.add(glycan);
            }
        }
        return filteredGlycans;
    }

    /**
     * Generate all combinations of provided masses up to the specified max number. Remove duplicates (at 4 decimal places)
     * Uses combinations with repetition since same glycan can occur multiple times on a peptide.
     * @return
     */
    private List<Glycan> generateGlycanCombos(List<Glycan> glycans, int maxCombos, boolean massFilter, double maxMass, double minMass) {
        Set<String> existingGlycans = new HashSet<>();
        List<Glycan> allGlycans = new ArrayList<>();
        for (int count = 1; count <= maxCombos; count++) {
            // iterate combinations
            List<int[]> combos = GlycoMassLoader.combinationsWithRepetition(glycans.size(), count);
            for (int[] combo : combos) {
                Glycan comboGlycan = new Glycan(new TreeMap<>());
                // calculate mass as the sum of the glycans at selected indices
                for (int i : combo) {
                    comboGlycan.addGlycan(glycans.get(i));
                }
                // check for duplicates and add if unique
                String glycKey = comboGlycan.name;
                if (!existingGlycans.contains(glycKey)) {
                    if (!massFilter) {
                        allGlycans.add(comboGlycan);
                        existingGlycans.add(glycKey);
                    } else {
                        // filtering requested
                        if (comboGlycan.mass <= maxMass && comboGlycan.mass >= minMass) {
                            allGlycans.add(comboGlycan);
                            existingGlycans.add(glycKey);
                        }
                    }
                }
            }
        }
        return allGlycans;
    }

    /**
     * Format a string representation of the current glyco database for saving to parameter files.
     * @return
     */
    public String getGlycanDBString() {
        StringBuilder builder = new StringBuilder();
        for (int i=0; i < glycanDB.size(); i++) {
            builder.append(glycanDB.get(i).name);
            if (i < glycanDB.size() - 1) {
                builder.append(",");
            }
        }
        return builder.toString();
    }

    /**
     * Format a string representation of the current glyco database without considering glycan combinations, for O-Pair.
     * @return
     */
    public String getGlycanDBStringOPair() {
        // if combinations aren't requested, use the base database
        List<Glycan> glycans = glycanDBnoCombos.isEmpty() ? glycanDB : glycanDBnoCombos;

        StringBuilder builder = new StringBuilder();
        for (int i=0; i < glycans.size(); i++) {
            builder.append(glycans.get(i).name);
            if (i < glycans.size() - 1) {
                builder.append(",");
            }
        }
        return builder.toString();
    }

    // recursive combination generator (with repetition)
    public static List<int[]> combinationsWithRepetition(int numItems, int numChoices) {
        List<int[]> combinations = new ArrayList<>();
        combinationsHelper(combinations, new int[numChoices], 0, numItems-1, 0);
        return combinations;
    }

    // helper method for recursive combination generator
    private static void combinationsHelper(List<int[]> combinations, int[] data, int start, int end, int index) {
        if (index == data.length) {
            int[] combination = data.clone();
            combinations.add(combination);
        } else if (start <= end) {
            data[index] = start;
            combinationsHelper(combinations, data, start, end, index + 1);  // include start to allow repetition
            combinationsHelper(combinations, data, start + 1, end, index);
        }
    }

    // clean up masses before returning final strings (round off floating point errors at and remove duplicates)
    public List<String> getGlycanMassOffsets() {
        List<String> massStrings = new ArrayList<>();
        Set<Long> previousMasses = new HashSet<>();
        for (Glycan glycan : glycanDB) {
            long massKey = Math.round(glycan.mass * 10000);
            if (!previousMasses.contains(massKey)) {
                previousMasses.add(massKey);
                BigDecimal decimal = new BigDecimal(glycan.mass).setScale(10, RoundingMode.HALF_EVEN).stripTrailingZeros();
                massStrings.add(decimal.toPlainString());
            }
        }
        // make sure 0 is included in the mass offsets list
        massStrings.add(0, "0");
        return massStrings;
    }

    /**
     * Generate detailed glycan offset strings including diagnostic ions, fragment remainder ions, and peptide remainder ions,
     * using the options chosen in {@link #optionsPanel}. See {@link #getGlycanDetailedOffsets(List, HashMap, OxoniumTable, String, boolean, boolean, List, double, String)}.
     * @return detailed offset string to put to the MSFragger tab
     */
    public String getGlycanDetailedOffsets() {
        // load oxo DB
        OxoniumTable oxoniumTable = OxoniumTable.load(FragpipeLocations.get().getDirGlycanDatabases().resolve(OXONIUM_IONS_NAME), glycanResidues);

        boolean nGlycan = optionsPanel.isNglycanMode();
        String sites = nGlycan && optionsPanel.getUiTextAllowedSites().isEmpty() ? "N" : optionsPanel.getUiTextAllowedSites();
        boolean yIons = optionsPanel.searchYIons();
        List<String> commonYHashes = yIons && optionsPanel.useCommonYIons() ? getCommonYIonHashes(nGlycan, optionsPanel.getNumCommonYIons(), glycanResidues) : null;
        return getGlycanDetailedOffsets(glycanDB, glycanResidues, oxoniumTable, sites, nGlycan, yIons, commonYHashes,
                optionsPanel.getMaxYmass(), optionsPanel.getFragmentMassesFromChecks());
    }

    /**
     * Generate detailed glycan offset strings, one per unique glycan mass (the first glycan with that mass), plus the zero offset.
     * Uses oxonium ion list to generate diagnostic ions, setting the default ones if none are specified for a given glycan,
     * and keeping at most {@link #MAX_DIAGNOSTIC_IONS} per glycan.
     * Peptide remainder (Y) ions are Y0 plus either the requested common Y ions ({@link #getCommonYIons}) that the glycan
     * can produce, or all the Y ions it can produce below the max Y mass. MSFragger searches Y ions for every offset with
     * peptide remainders (from 4.5-rc22 on; earlier versions only with Y in the fragment ion series), so without
     * {@code yIons} the offsets get none.
     * @param sites allowed sites (the aa= field)
     * @param yIons whether to give the offsets peptide remainders (Y ions)
     * @param commonYHashes common Y ions to use, from {@link #getCommonYIonHashes}, or null to use all Y ions below {@code maxYMass}
     * @param fragMasses comma-separated fragment remainder masses (the f= field), or empty for none
     */
    static String getGlycanDetailedOffsets(List<Glycan> glycans, HashMap<String, GlycanResidue> glycanResidues,
                                           OxoniumTable oxoniumTable, String sites,
                                           boolean nGlycan, boolean yIons, List<String> commonYHashes, double maxYMass, String fragMasses) {
        List<String> defaultOxoniums = getDefaultOxoniumIons(oxoniumTable);

        List<String> offsetStrings = new ArrayList<>();
        offsetStrings.add("0.0000(aa=)");       // include zero offset
        Set<Long> previousMasses = new HashSet<>();
        for (Glycan glycan : glycans) {
            long massKey = Math.round(glycan.mass * 10000);
            if (!previousMasses.contains(massKey)) {
                // mass
                previousMasses.add(massKey);
                BigDecimal decimal = new BigDecimal(glycan.mass).setScale(10, RoundingMode.HALF_EVEN).stripTrailingZeros();
                StringBuilder offsetStr = new StringBuilder();
                offsetStr.append(decimal.toPlainString());

                // sites
                offsetStr.append("(aa=");
                offsetStr.append(sites);

                // diagnostic ions
                offsetStr.append("_d=");
                offsetStr.append(String.join(",", getDiagnosticIons(glycan, oxoniumTable, defaultOxoniums)));

                // peptide remainder ions
                List<Double> pepRemainders = !yIons ? new ArrayList<>()
                        : commonYHashes != null
                        ? getCommonYIonMasses(glycan, glycanResidues, nGlycan, commonYHashes)
                        : getYIonMassesBelow(glycan, glycanResidues, nGlycan, maxYMass);
                if (yIons && (commonYHashes != null || !pepRemainders.isEmpty())) {
                    List<String> pepRemStrs = new ArrayList<>();
                    pepRemStrs.add("0.0");       // include zero remainder (peptide peak, commonly observed)
                    for (Double remMass : pepRemainders) {
                        BigDecimal pepDecimal = new BigDecimal(remMass).setScale(10, RoundingMode.HALF_EVEN).stripTrailingZeros();
                        pepRemStrs.add(pepDecimal.toPlainString());
                    }
                    offsetStr.append(String.format("_p=%s", String.join(",", pepRemStrs)));
                }

                // fragment remainder ions
                if (!fragMasses.isEmpty()) {
                    offsetStr.append(String.format("_f=%s", fragMasses));
                }
                offsetStr.append(")");

                offsetStrings.add(offsetStr.toString());
            }
        }
        return String.join(";", offsetStrings);
    }

    /**
     * Oxonium ions (1+ m/z) for glycans with no residue-specific diagnostic ions: the first {@link #MAX_DIAGNOSTIC_IONS}
     * non-diagnostic ions in the oxonium table, i.e. those common to most glycans rather than specific to a certain residue.
     */
    static List<String> getDefaultOxoniumIons(OxoniumTable oxoniumTable) {
        List<GlycanFragment> oxoniums = new ArrayList<>();
        for (ArrayList<GlycanFragment> residueOxoniums : oxoniumTable.ionsByResidue.values()) {
            for (GlycanFragment oxonium : residueOxoniums) {
                if (!oxonium.isDiagnostic) {
                    oxoniums.add(oxonium);
                }
            }
        }
        List<String> defaultOxoniums = new ArrayList<>();
        for (GlycanFragment oxonium : oxoniumTable.firstInTable(oxoniums, MAX_DIAGNOSTIC_IONS)) {
            defaultOxoniums.add(String.format(Locale.ROOT, "%.5f", oxonium.neutralMass + PROTON_MASS));
        }
        return defaultOxoniums;
    }

    /**
     * Diagnostic ions (1+ m/z) for a glycan's detailed offset: the first {@link #MAX_DIAGNOSTIC_IONS} in the oxonium table
     * of the diagnostic ions of its residues, or the default oxonium ions if none of its residues have any.
     */
    static List<String> getDiagnosticIons(Glycan glycan, OxoniumTable oxoniumTable, List<String> defaultOxoniums) {
        List<GlycanFragment> diagnosticIons = new ArrayList<>();
        for (Map.Entry<GlycanResidue, ArrayList<GlycanFragment>> entry : oxoniumTable.ionsByResidue.entrySet()) {
            if (glycan.composition.containsKey(entry.getKey())) {
                for (GlycanFragment fragment : entry.getValue()) {
                    if (fragment.isDiagnostic) {
                        diagnosticIons.add(fragment);
                    }
                }
            }
        }
        if (diagnosticIons.isEmpty()) {
            return defaultOxoniums;
        }
        List<String> diagIonStrs = new ArrayList<>();
        for (GlycanFragment fragment : oxoniumTable.firstInTable(diagnosticIons, MAX_DIAGNOSTIC_IONS)) {
            BigDecimal diagDecimal = new BigDecimal(fragment.neutralMass + PROTON_MASS).setScale(10, RoundingMode.HALF_EVEN).stripTrailingZeros();
            diagIonStrs.add(diagDecimal.toPlainString());
        }
        return diagIonStrs;
    }

    /**
     * Oxonium ions from an oxonium ion table, grouped by required residue, plus the order the table lists them in. The
     * table order is the priority order when an offset's diagnostic ions are capped at {@link #MAX_DIAGNOSTIC_IONS}.
     */
    static class OxoniumTable {
        final HashMap<GlycanResidue, ArrayList<GlycanFragment>> ionsByResidue;
        private final List<Double> neutralMassesInTableOrder;

        OxoniumTable(HashMap<GlycanResidue, ArrayList<GlycanFragment>> ionsByResidue, List<Double> neutralMassesInTableOrder) {
            this.ionsByResidue = ionsByResidue;
            this.neutralMassesInTableOrder = neutralMassesInTableOrder;
        }

        static OxoniumTable load(Path oxoniumTablePath, HashMap<String, GlycanResidue> glycanResidues) {
            HashMap<GlycanResidue, ArrayList<GlycanFragment>> ionsByResidue = GlycanParser.parseOxoDB(oxoniumTablePath.toString(), glycanResidues, new Random());
            // the parser groups ions by residue, losing their order across residues: read it from the composition and mass adjustment columns
            List<Double> neutralMasses = new ArrayList<>();
            try {
                for (String line : Files.readAllLines(oxoniumTablePath)) {
                    String[] splits = line.split("\t");
                    if (line.startsWith("#") || splits.length < 3) {
                        continue;
                    }
                    Glycan ionComposition = GlycanParser.parseGlycanString(splits[1], glycanResidues);
                    if (ionComposition != null) {
                        neutralMasses.add(Glycan.computeCompositionMass(ionComposition.composition) + Double.parseDouble(splits[2].trim()));
                    }
                }
            } catch (IOException | NumberFormatException e) {
                log.warn("Could not read the order of the oxonium ion table {}, diagnostic ions will be kept in an arbitrary order", oxoniumTablePath, e);
            }
            return new OxoniumTable(ionsByResidue, neutralMasses);
        }

        /**
         * The first {@code maxIons} of these ions in table order, without repeating a mass.
         */
        List<GlycanFragment> firstInTable(List<GlycanFragment> ions, int maxIons) {
            List<GlycanFragment> sorted = new ArrayList<>(ions);
            sorted.sort(Comparator.comparingInt(this::tableIndex));
            List<GlycanFragment> first = new ArrayList<>();
            Set<Long> masses = new HashSet<>();
            for (GlycanFragment ion : sorted) {
                if (first.size() >= maxIons) {
                    break;
                }
                if (masses.add(Math.round(ion.neutralMass * 10000))) {
                    first.add(ion);
                }
            }
            return first;
        }

        private int tableIndex(GlycanFragment ion) {
            for (int i = 0; i < neutralMassesInTableOrder.size(); i++) {
                if (Math.abs(neutralMassesInTableOrder.get(i) - ion.neutralMass) < 0.0001) {
                    return i;
                }
            }
            return neutralMassesInTableOrder.size();
        }
    }

    /**
     * Fragment hashes of the first {@code numCommonYs} common Y ions for N-glycan mode or not ({@link #getCommonYIons}),
     * most common first. Skips any that use a residue missing from the current residue definitions.
     */
    static List<String> getCommonYIonHashes(boolean nGlycan, int numCommonYs, HashMap<String, GlycanResidue> glycanResidues) {
        List<String> commonYIons = getCommonYIons(nGlycan);
        List<String> hashes = new ArrayList<>();
        for (String yIon : commonYIons.subList(0, Math.max(0, Math.min(numCommonYs, commonYIons.size())))) {
            Glycan yComposition = GlycanParser.parseGlycanString(yIon, glycanResidues);
            if (yComposition != null) {
                hashes.add(GlycanFragment.toFragmentHash(yComposition.composition, false, ""));
            }
        }
        return hashes;
    }

    /**
     * Masses of the common Y ions (from {@link #getCommonYIonHashes}) that this glycan can produce, in the given order.
     * Y0 is not included.
     */
    static List<Double> getCommonYIonMasses(Glycan glycan, HashMap<String, GlycanResidue> glycanResidues, boolean nGlycan, List<String> commonYHashes) {
        TreeMap<String, GlycanFragment> yFragments = GlycanCandidate.initializeYFragments(glycan.composition, false, glycanResidues, nGlycan, new Random(0));
        List<Double> masses = new ArrayList<>();
        for (String hash : commonYHashes) {
            GlycanFragment yIon = yFragments.get(hash);
            if (yIon != null) {
                masses.add(yIon.neutralMass);
            }
        }
        return masses;
    }

    /**
     * Masses of all Y ions this glycan can produce that are lighter than {@code maxYMass}. Y0 is not included.
     */
    static List<Double> getYIonMassesBelow(Glycan glycan, HashMap<String, GlycanResidue> glycanResidues, boolean nGlycan, double maxYMass) {
        TreeMap<String, GlycanFragment> yFragments = GlycanCandidate.initializeYFragments(glycan.composition, false, glycanResidues, nGlycan, new Random(0));
        List<Double> masses = new ArrayList<>();
        for (GlycanFragment yIon : yFragments.values()) {
            if (yIon.neutralMass < maxYMass) {
                masses.add(yIon.neutralMass);
            }
        }
        return masses;
    }
}
