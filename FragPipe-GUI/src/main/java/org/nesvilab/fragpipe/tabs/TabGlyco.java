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

package org.nesvilab.fragpipe.tabs;

import static org.nesvilab.fragpipe.Version.PROGRAM_TITLE;
import static org.nesvilab.fragpipe.tabs.TabWorkflow.getSaveFilePath;
import static org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.PROP_FILECHOOSER_LAST_PATH;

import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.dialogs.GlycanDatabaseSaveDialog;
import org.nesvilab.fragpipe.dialogs.GlycanDefinitionsEditorDialog;
import org.nesvilab.fragpipe.dialogs.GlycanEditorUi;
import org.nesvilab.fragpipe.dialogs.GlycanTypesEditorDialog;
import org.nesvilab.fragpipe.tools.glyco.GlycanTypesField;
import org.nesvilab.fragpipe.util.MassOffsetUtils;
import org.nesvilab.fragpipe.tools.glyco.AddedGlycanDefinitions;
import org.nesvilab.fragpipe.tools.glyco.GlycanDatabaseWriter;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck;
import org.nesvilab.fragpipe.tools.glycoreporter.GlycoReporterPanel;
import org.nesvilab.fragpipe.tools.mbg.MBGPanel;
import org.nesvilab.utils.swing.*;
import org.nesvilab.fragpipe.tools.opair.OPairPanel;
import org.nesvilab.fragpipe.tools.glycoshepherd.GlycoShepherdPanel;
import org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader;
import org.nesvilab.utils.StringUtils;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.fragpipe.api.Bus;
import org.jooq.lambda.Unchecked;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import javax.swing.*;
import javax.swing.table.TableCellEditor;
import java.awt.event.ActionEvent;
import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.util.*;
import java.util.List;
import java.util.function.Predicate;
import java.util.stream.Collectors;
import umich.ms.glyco.GlycanParser;
import umich.ms.glyco.GlycanResidue;


public class TabGlyco extends JPanelWithEnablement {
    private OPairPanel panelOPair;
    private GlycoShepherdPanel panelGlycanAssign;
    private JPanel panelLoadGlycans;
    private MBGPanel panelMBG;
    private static final Logger log = LoggerFactory.getLogger(TabGlyco.class);
    private UiText textLoadGlycans;
    private UiCombo uiComboLoadBuiltinGlycans;
    /** The glycan types, saved in workflows as {@value GlycanTypesField#NAME} */
    private GlycanTypesField glycanTypesField;
    private LinkedHashMap<String, File> glycanDBs;
    public static final String backupFilesFolder = "default_file_backups";
    public static final String GLYCAN_RESIDUE_HEADER = "#Name\tMass\tLabile\tAlternate Names\tElemental Composition";
    public static final String GLYCAN_MOD_HEADER = "#Name\tMass\tLabile\tAlternate Names\tElemental Composition\tRequired Residue(s)\tIntrinsic Charge";
    public static final String OXONIUM_ION_HEADER = "# Residue requirement\tIon Composition\tMass adjustment\tComment\tDiagnostic?";
    /** The title of the window the help button of Glycan database options opens. */
    public static final String HELP_TITLE = "Glycan database options help";
    public GlycoMassLoader glycanDBloader;
    private Path glycoDBpath;

    public TabGlyco() {
        init();
        initMore();
    }

    /**
     * The page: four cards, 16 px apart, each as wide as the page. The glycan database options, then the three tools,
     * each a card titled by its own Run check box that its panel builds and holds, so that every control stays under
     * the panel that names it.
     */
    private void init() {
        setLayout(FormLayouts.page());

        glycoDBpath = FragpipeLocations.get().getDirGlycanDatabases();

        glycanDBloader = new GlycoMassLoader(false);

        panelLoadGlycans = createPanelLoadGlycans();
        panelGlycanAssign = new GlycoShepherdPanel();
        panelOPair = new OPairPanel();
        panelMBG = new MBGPanel(glycanDBloader);

        add(panelLoadGlycans);
        add(panelGlycanAssign);
        add(panelOPair);
        add(panelMBG);
    }

    private void initMore() {
        Bus.registerQuietly(this);
        Bus.postSticky(this);
    }

    /**
     * The Glycan database options card, with a plain title (no Run check box): one label column. The database to load,
     * the line that says what is loaded, Save and Clear, which act on the loaded glycans, and the help; then the glycan
     * definitions, followed in their row by the glycan types: the button that edits them, then what is set.
     * Selecting a database loads it, so the combo box opens a file chooser for Custom.
     */
    private JPanel createPanelLoadGlycans() {
        try {
            glycanDBs = getGlycanDBs();
        } catch (IOException ex) {
            glycanDBs = new LinkedHashMap<>();
            log.error("Failed to load internal glycan databases list on Glyco tab\n" + Arrays.toString(ex.getStackTrace()));
        }
        List<String> glycanDBnames = new ArrayList<>(glycanDBs.keySet());
        glycanDBnames.add(0, "Custom");     // for custom DB loading
        uiComboLoadBuiltinGlycans = UiUtils.createUiCombo(glycanDBnames);
        uiComboLoadBuiltinGlycans.addActionListener(this::actionBtnLoadGlycans);
        uiComboLoadBuiltinGlycans.setToolTipText(SwingUtils.makeHtml("Choose a built-in glycan database to load it, or Custom to load your own file\n" +
                "(glycan compositions such as HexNAc(2)Hex(5), one per line or in a table with a Composition column)."));
        // a status line, not a path: room for its longest text, "Loaded 10000 unique glycan masses from file"
        textLoadGlycans = FieldWidth.setChars(new UiText(), 42);
        textLoadGlycans.setEditable(false);

        JButton btnSaveGlycanDB = new JButton("Save Glycan Database...");
        btnSaveGlycanDB.addActionListener(this::actionBtnSaveGlycanDB);
        btnSaveGlycanDB.setToolTipText(SwingUtils.makeHtml("Save the loaded glycan database to a file: choose the format (table, composition list, or Byonic)\n" +
                "and whether to include masses, elemental compositions, and GlyTouCan IDs"));

        JButton btnEditGlycanDefinitions = new JButton("Edit Glycan Definitions...");
        btnEditGlycanDefinitions.addActionListener(this::actionBtnEditGlycanDefinitions);
        btnEditGlycanDefinitions.setToolTipText(SwingUtils.makeHtml("Edit the glycan residues, modifications, and oxonium ions used by " + PROGRAM_TITLE + " and all glyco tools"));

        JButton btnOpenInExplorer = SwingUtils.createButtonOpenInFileManager(this, "Open in file manager", () -> glycoDBpath);
        btnOpenInExplorer.setToolTipText(SwingUtils.makeHtml("Open the folder with the built-in glycan databases and the glycan definition files\n" +
                "(glycan_residues.txt, glycan_mods.txt, and oxonium_ion_list.txt)"));

        JButton btnClearLoadedGlycans = new JButton("Clear Loaded Glycans");
        btnClearLoadedGlycans.addActionListener(this::actionBtnClearLoadedGlycans);
        btnClearLoadedGlycans.setToolTipText("Clear all loaded glycan data from MSFragger mass offsets, GlycoShepherd glycan assignment, and O-Pair");

        JButton btnRestoreDefaultResidues = new JButton("Restore Default Glycan Definitions");
        btnRestoreDefaultResidues.addActionListener(this::actionBtnRestoreDefaultGlycanDefinitions);
        btnRestoreDefaultResidues.setToolTipText("Replace the glycan residue, modification, and oxonium ion definitions with the built-in defaults");

        JButton btnHelp = GlycanEditorUi.helpButton("About glycan databases, definitions, and types", HELP_TITLE, HELP_GLYCAN_DATABASE);

        glycanTypesField = new GlycanTypesField();
        JButton btnEditGlycanTypes = new JButton("Edit Glycan Types...");
        btnEditGlycanTypes.addActionListener(this::actionBtnEditGlycanTypes);
        btnEditGlycanTypes.setToolTipText(SwingUtils.makeHtml("Edit the glycan types GlycoReporter sorts glycans into (e.g. Sialylated, "
                + "O-glycan), and FragViz shows:\nthe residues each type's glycans are attached to and the compositions it allows"));

        final FormGroup g = new FormGroup(1);
        g.row("Glycan database to load", uiComboLoadBuiltinGlycans, textLoadGlycans, btnSaveGlycanDB,
                btnClearLoadedGlycans, btnHelp);
        // the label last, so that its text, which changes with the types, never moves a button
        g.unrel().row("Glycan definitions", btnEditGlycanDefinitions, btnRestoreDefaultResidues, btnOpenInExplorer,
                btnEditGlycanTypes, glycanTypesField);
        final Card card = new Card("Glycan database options");
        card.add(g);
        return card;
    }

    private static final String HELP_GLYCAN_DATABASE = "<h2>Glycan database options</h2>"
            + "<h3>Loading a glycan database</h3>"
            + "<p>Choose a built-in database, or <b>Custom</b> to load your own file. A database is a list of glycan compositions, "
            + "e.g. <code>HexNAc(4)Hex(5)Fuc(1)NeuAc(2)</code>, one per line, or a table (.tsv or .csv) with a <code>Composition</code> "
            + "column and optionally a <code>GlyTouCan ID</code> column. pGlyco, MetaMorpheus, and Byonic glycan databases are also read.</p>"
            + "<p>After choosing the file, the database options let you add glycan modifications, generate combinations of glycans "
            + "(e.g. for multiple O-glycans per peptide), filter by mass, and load the glycans as detailed MSFragger mass offsets. The "
            + "loaded glycans are then set as MSFragger mass offsets and as the glycan databases of GlycoShepherd and O-Pair.</p>"
            + "<p>If the database uses residue names that are not in the glycan definitions, you are asked how to add them: glycans "
            + "with undefined names cannot be loaded.</p>"
            + "<h3>Saving a glycan database</h3>"
            + "<p><b>Save Glycan Database</b> writes the loaded glycans to a file, as a table (with masses, elemental compositions, "
            + "and GlyTouCan IDs if you choose), a composition list, or a Byonic database.</p>"
            + "<h3>Glycan definitions</h3>"
            + "<p>The glycan definitions say what the names in compositions mean: residues (monosaccharides) with their masses, "
            + "glycan modifications, and the oxonium ions each residue produces. They are shared by all glyco tools. "
            + "<b>Edit Glycan Definitions</b> opens an editor for all three tables, with checks and explanations. "
            + "<b>Restore Default Glycan Definitions</b> replaces them with the built-in defaults.</p>"
            + "<h3>Glycan types</h3>"
            + "<p>GlycoReporter sorts glycans into types, such as Sialylated, Oligomannose, or O-glycan, and FragViz shows them. "
            + "<b>Edit Glycan Types</b> opens a table of the types: the residues each type's glycans are attached to, and the "
            + "counts of residues and modifications its compositions must have. The text beside the button says whether the "
            + "default types or custom ones are set. Custom types are saved in the workflow.</p>";

    /**
     * Load a glycan database from the internal list or custom file, then trigger the follow-up method
     * to save the database to various places.
     * @param actionEvent
     */
    private void actionBtnLoadGlycans(ActionEvent actionEvent) {
        if (uiComboLoadBuiltinGlycans.getSelectedItem().toString().equals("Custom")) {
            // load a custom (user-defined) glycan database
            glycanDBloader.loadCustomGlycans(this);
        } else {
            // load the built-in glycan database specified by the UiCombo
            String name = (String) uiComboLoadBuiltinGlycans.getSelectedItem();
            File selectedDB = glycanDBs.get(name);
            if (selectedDB != null) {
                glycanDBloader.loadGlycansFromDatabase(this, selectedDB);
            } else {
                log.info("No database selected, canceling load glycan masses");
                return;
            }
        }
        loadGlycansFollowup();
    }

    /**
     * Choose the format and contents, then the file, and save the loaded glycan database
     */
    private void actionBtnSaveGlycanDB(ActionEvent actionEvent) {
        if (glycanDBloader.glycanDB.isEmpty()) {
            SwingUtils.showInfoDialog(this, "No glycan database is loaded. Load one first, using the glycan database list above.", "Save Glycan Database");
            return;
        }
        GlycanDatabaseSaveDialog optionsDialog = new GlycanDatabaseSaveDialog(SwingUtils.findParentFrame(this), glycanDBloader.glycanDB,
                glycanDBloader.glycanDBnoCombos, glycanDBloader.glyTouCanIds);
        optionsDialog.setVisible(true);
        if (!optionsDialog.isAccepted()) {
            return;
        }
        GlycanDatabaseWriter.Options options = optionsDialog.getOptions();
        FileNameEndingFilter filter = new FileNameEndingFilter(options.format.label, options.format.extension);
        Path savePath = getSaveFilePath(null, PROP_FILECHOOSER_LAST_PATH, filter, "." + options.format.extension, false, this);
        if (savePath == null) {
            return;     // user canceled action
        }
        glycanDBloader.saveGlycanDBtoFile(savePath, optionsDialog.getGlycans(), options, this);
    }

    /**
     * Open the editor for the glycan residue, modification, and oxonium ion definitions, and reload them if they were saved
     */
    private void actionBtnEditGlycanDefinitions(ActionEvent actionEvent) {
        if (!GlycanDefinitionsEditorDialog.edit(this, glycoDBpath, GlycanDefinitionsCheck.Table.RESIDUES)) {
            return;
        }
        glycanDBloader.reloadGlycanDefinitions();
        log.info("Glycan definitions saved to {}", glycoDBpath);
        if (!glycanDBloader.glycanDB.isEmpty()) {
            SwingUtils.showInfoDialog(this, "Glycan definitions saved.\n\nThe glycan database that is currently loaded was built with the "
                    + "previous definitions:\nload it again to apply the changes to it.", "Glycan definitions saved");
        }
    }

    /**
     * Open the editor for the glycan types, with the residues and modifications of the glycan definitions for its checks
     * and tips, and keep the types it gives back
     */
    private void actionBtnEditGlycanTypes(ActionEvent actionEvent) {
        final HashMap<String, GlycanResidue> defined = glycanDBloader.glycanResidues;
        final Predicate<String> isDefined = defined == null ? null : name -> GlycanParser.findResidueName(name, defined) != null;
        final List<String> residues = glycanDBloader.glycanResidueDefinitions == null ? Collections.emptyList()
                : glycanDBloader.glycanResidueDefinitions.stream().map(r -> r.name).collect(Collectors.toList());
        final List<String> mods = glycanDBloader.glycanModDefinitions == null ? Collections.emptyList()
                : glycanDBloader.glycanModDefinitions.stream().map(r -> r.name).collect(Collectors.toList());
        final String value = GlycanTypesEditorDialog.edit(this, glycanTypesField.getValue(), isDefined, residues, mods);
        if (value != null) {
            glycanTypesField.setValue(value);
            log.info("Glycan types set to {}", value.isEmpty() ? "the defaults" : value);
        }
    }

    /**
     * The glycan types GlycoReporter and FragViz are given ({@code --glycan-types}): null while they are the defaults.
     *
     * @throws IllegalArgumentException the glycan types have errors, said in the message
     */
    public String getGlycanTypesArgument() {
        return glycanTypesField.toArgument();
    }

    private void actionBtnClearLoadedGlycans(ActionEvent actionEvent) {
        glycanDBloader.glycanDB = new ArrayList<>();
        glycanDBloader.glycanDBnoCombos = new ArrayList<>();
        glycanDBloader.glyTouCanIds = new HashMap<>();

        TabMsfragger fraggerTab = Fragpipe.getStickyStrict(TabMsfragger.class);
        fraggerTab.clearMassOffsets();

        panelGlycanAssign.setGlycanDatabase("");
        panelOPair.setGlycanDatabase("");

        textLoadGlycans.setText("clear successful: no glycans loaded");
    }

    private void actionBtnRestoreDefaultGlycanDefinitions(ActionEvent actionEvent) {
        int choice = JOptionPane.showConfirmDialog(this, SwingUtils.makeHtml("Replace the glycan residue, modification, and oxonium ion "
                        + "definitions with the built-in defaults?\nAny residues, modifications, or oxonium ions you added or changed will be lost."),
                "Restore Default Glycan Definitions", JOptionPane.OK_CANCEL_OPTION, JOptionPane.WARNING_MESSAGE);
        if (choice != JOptionPane.OK_OPTION) {
            return;
        }
        Path backupDir = glycoDBpath.resolve(backupFilesFolder);
        for (String name : Arrays.asList(GlycoMassLoader.GLYCAN_RESIDUES_NAME, GlycoMassLoader.GLYCAN_MODS_NAME, GlycoMassLoader.OXONIUM_IONS_NAME)) {
            if (!Files.exists(backupDir.resolve("backup_" + name))) {
                SwingUtils.showErrorDialog(this, "Backup file not found: " + backupDir.resolve("backup_" + name), "Restore Failed");
                return;
            }
        }
        try {
            for (String name : Arrays.asList(GlycoMassLoader.GLYCAN_RESIDUES_NAME, GlycoMassLoader.GLYCAN_MODS_NAME, GlycoMassLoader.OXONIUM_IONS_NAME)) {
                Files.copy(backupDir.resolve("backup_" + name), glycoDBpath.resolve(name), StandardCopyOption.REPLACE_EXISTING);
            }
        } catch (IOException ex) {
            SwingUtils.showErrorDialogWithStacktrace(ex, this);
            return;
        }
        glycanDBloader.reloadGlycanDefinitions();

        SwingUtils.showInfoDialog(this, "Glycan residue, modification, and oxonium ion definitions restored to defaults.", "Restore Complete");
    }

    /**
     * Workflow properties recording the glycan residue, mod, and oxonium ion definitions that are not
     * among the built-in defaults, so a saved workflow carries the definitions its glyco tools use.
     * Empty if no glyco tool is run or every definition table matches its default.
     */
    public Map<String, String> getAddedGlycanDefinitionProps() {
        GlycoReporterPanel glycoReporterPanel = Bus.getStickyEvent(GlycoReporterPanel.class);
        boolean glycoToolRun = panelGlycanAssign.isRun() || panelOPair.isRun() || panelMBG.isRun()
                || (glycoReporterPanel != null && glycoReporterPanel.isRun());
        if (!glycoToolRun) {
            return Collections.emptyMap();
        }
        return AddedGlycanDefinitions.find(glycoDBpath);
    }

    /**
     * Add the glycan definitions a loaded workflow carries (see {@link #getAddedGlycanDefinitionProps()})
     * to the internal definition files, replacing any existing definition of the same name.
     */
    public void importAddedGlycanDefinitions(Map<String, String> workflowProps) {
        List<String> changes;
        try {
            changes = AddedGlycanDefinitions.importInto(workflowProps, glycoDBpath);
        } catch (IOException | RuntimeException ex) {
            log.error("Could not add the glycan definitions from the loaded workflow", ex);
            SwingUtils.showErrorDialog(this, "Could not add the glycan residue, modification, or oxonium ion definitions "
                    + "from the loaded workflow to the internal definitions in " + glycoDBpath + ":\n" + ex.getMessage(), "Error loading glycan definitions");
            return;
        }
        if (changes.isEmpty()) {
            return;
        }
        glycanDBloader.reloadGlycanDefinitions();
        log.info("Glycan definitions updated from the loaded workflow:\n{}", String.join("\n", changes));
        SwingUtils.showInfoDialog(this, "The loaded workflow uses glycan definitions that were not in the internal definition tables. "
                + "The tables have been updated:\n" + String.join("\n", changes), "Glycan definitions updated");
    }

    /**
     * Save the loaded glycans to all tools and locations as requested
     */
    private void loadGlycansFollowup() {
        if (!glycanDBloader.glycanDB.isEmpty()) {
            TabMsfragger fraggerTab = Fragpipe.getStickyStrict(TabMsfragger.class);
            List<MassOffsetUtils.MassOffset> offsets = new ArrayList<>();
            if (glycanDBloader.optionsPanel.useDetailedOffests()) {
                // offsets with the glycans' sites and ions
                offsets.addAll(MassOffsetUtils.parseList(glycanDBloader.getGlycanDetailedOffsets()));
            } else {
                // plain mass offsets, allowed anywhere, without ions
                for (String mass : glycanDBloader.getGlycanMassOffsets()) {
                    offsets.add(new MassOffsetUtils.MassOffset(Double.parseDouble(mass)));
                }
            }
            fraggerTab.setMassOffsetList(offsets);
            int numGlycans = (int) offsets.stream().filter(o -> !o.isZero()).count();
            textLoadGlycans.setText(String.format("Loaded %d unique glycan masses from file", numGlycans));
            log.info(String.format("[Glyco Tab load glycans button] Loaded %d unique mass offsets from file", numGlycans));

            panelGlycanAssign.setGlycanDatabase(glycanDBloader.getGlycanDBString());

            panelOPair.setGlycanDatabase(glycanDBloader.getGlycanDBStringOPair());
            panelOPair.setMaxGlycans(glycanDBloader.optionsPanel.getMaxCombos());   // also sync O-Pair setting for max combos

        } else {
            textLoadGlycans.setText("No glycans loaded");
            log.info("[Glyco Tab load glycans button] no glycans loaded");
        }
    }

    // Find all ".glyc" files in the glycan databases internal folder and return them as a map of name -> File
    private LinkedHashMap<String, File> getGlycanDBs() throws IOException {
        LinkedHashMap<String, File> glycoDBs = new LinkedHashMap<>();

        final Predicate<Path> filter = p -> "glyc".equalsIgnoreCase(StringUtils.afterLastDot(p.getFileName().toString()));
        Files.walk(glycoDBpath).filter(Files::isRegularFile)
                .filter(filter)
                .forEach(Unchecked.consumer(path -> {
                    File f = new File(String.valueOf(path));
                    String s = path.getFileName().toString();
                    String name = StringUtils.upToLastDot(s);
                    glycoDBs.put(StringUtils.isBlank(name) ? s : name, f);
                }));

        return glycoDBs;
    }

    public static boolean stopJTableEditing(JTable t) {
        TableCellEditor editor = t.getCellEditor();
        if (editor == null) {
            return true;
        }
        return editor.stopCellEditing();
    }

}

