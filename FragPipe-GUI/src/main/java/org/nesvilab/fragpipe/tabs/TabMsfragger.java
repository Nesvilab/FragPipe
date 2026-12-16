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

import static org.nesvilab.fragpipe.tools.fragger.MsfraggerParams.*;

import com.formdev.flatlaf.FlatClientProperties;
import com.formdev.flatlaf.util.UIScale;
import java.awt.Color;
import java.awt.Component;
import java.awt.Dimension;
import java.awt.ItemSelectable;
import java.awt.event.ActionEvent;
import java.awt.event.FocusAdapter;
import java.awt.event.FocusEvent;
import java.awt.event.HierarchyEvent;
import java.awt.event.HierarchyListener;
import java.awt.event.ItemEvent;
import java.awt.image.BufferedImage;
import java.io.BufferedReader;
import java.io.FileReader;
import java.io.IOException;
import java.io.PrintWriter;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.text.DecimalFormat;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.Comparator;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Map.Entry;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.TreeSet;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.function.Consumer;
import java.util.function.Function;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import javax.imageio.ImageIO;
import javax.swing.DefaultCellEditor;
import javax.swing.DefaultComboBoxModel;
import javax.swing.ImageIcon;
import javax.swing.JButton;
import javax.swing.JComboBox;
import javax.swing.JComponent;
import javax.swing.JFileChooser;
import javax.swing.JLabel;
import javax.swing.JOptionPane;
import javax.swing.JPanel;
import javax.swing.JScrollPane;
import javax.swing.JTable;
import javax.swing.SwingUtilities;
import javax.swing.border.LineBorder;
import javax.swing.filechooser.FileFilter;
import javax.swing.filechooser.FileNameExtensionFilter;
import javax.swing.table.TableCellEditor;
import org.apache.commons.lang3.ArrayUtils;
import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.ThreadMode;
import org.jooq.lambda.Seq;
import org.nesvilab.fragpipe.Features;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.FragpipeCacheUtils;
import org.nesvilab.fragpipe.api.ModsTable;
import org.nesvilab.fragpipe.api.ModsTableModel;
import org.nesvilab.fragpipe.api.SearchTypeProp;
import org.nesvilab.fragpipe.dialogs.GlycanEditorUi;
import org.nesvilab.fragpipe.dialogs.MassOffsetsEditorDialog;
import org.nesvilab.fragpipe.messages.MessageMsfraggerParamsUpdate;
import org.nesvilab.fragpipe.messages.MessagePrecursorSelectionMode;
import org.nesvilab.fragpipe.messages.MessageSearchType;
import org.nesvilab.fragpipe.messages.MessageValidityMassCalibration;
import org.nesvilab.fragpipe.messages.NoteConfigMsfragger;
import org.nesvilab.fragpipe.params.Props.Prop;
import org.nesvilab.fragpipe.params.ThisAppProps;
import org.nesvilab.fragpipe.theme.FragPipeTheme;
import org.nesvilab.fragpipe.theme.Spacing;
import org.nesvilab.fragpipe.tools.enums.CleavageType;
import org.nesvilab.fragpipe.tools.enums.FraggerOutputType;
import org.nesvilab.fragpipe.tools.enums.FraggerPrecursorMassMode;
import org.nesvilab.fragpipe.tools.enums.IntensityTransform;
import org.nesvilab.fragpipe.tools.enums.MassTolUnits;
import org.nesvilab.fragpipe.tools.enums.PrecursorMassTolUnits;
import org.nesvilab.fragpipe.tools.enums.RemovePrecursorPeak;
import org.nesvilab.fragpipe.tools.fragger.CommonMods;
import org.nesvilab.fragpipe.tools.fragger.CommonModsCombo;
import org.nesvilab.fragpipe.tools.fragger.EnzymeProvider;
import org.nesvilab.fragpipe.tools.fragger.LegacyMassOffsets;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetRow;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetSearch;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetsCheck;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetsField;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetsFile;
import org.nesvilab.fragpipe.tools.fragger.Mod;
import org.nesvilab.fragpipe.tools.fragger.MsfraggerEnzyme;
import org.nesvilab.fragpipe.tools.fragger.MsfraggerParams;
import org.nesvilab.fragpipe.tools.fragger.OffsetSites;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck;
import org.nesvilab.fragpipe.util.MassOffsetUtils;
import org.nesvilab.fragpipe.util.SDRFtable;
import org.nesvilab.utils.MapUtils;
import org.nesvilab.utils.StringUtils;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Card;
import org.nesvilab.utils.swing.DocumentFilters;
import org.nesvilab.utils.swing.FieldWidth;
import org.nesvilab.utils.swing.FileChooserUtils;
import org.nesvilab.utils.swing.FileNameEndingFilter;
import org.nesvilab.utils.swing.FormEntry;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.GroupHeader;
import org.nesvilab.utils.swing.HeaderGrid;
import org.nesvilab.utils.swing.JPanelBase;
import org.nesvilab.utils.swing.MigUtils;
import org.nesvilab.utils.swing.Note;
import org.nesvilab.utils.swing.UiCheck;
import org.nesvilab.utils.swing.UiCombo;
import org.nesvilab.utils.swing.UiSpinnerDouble;
import org.nesvilab.utils.swing.UiSpinnerInt;
import org.nesvilab.utils.swing.UiText;
import org.nesvilab.utils.swing.UiUtils;
import org.nesvilab.utils.swing.renderers.TableCellDoubleRenderer;
import org.nesvilab.utils.swing.renderers.TableCellIntRenderer;
import org.nesvilab.utils.swing.renderers.TableCellIntSpinnerEditor;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class TabMsfragger extends JPanelBase {

  private static final Logger log = LoggerFactory.getLogger(TabMsfragger.class);
  private static final Pattern pattern = Pattern.compile("(.+): Scans .+ Instrument = ([^;\\n\\r]+)");
  private final static MigUtils mu = MigUtils.get();
  private AtomicBoolean hasBeenShown = new AtomicBoolean(false);
  public static final String PROP_FILECHOOSER_LAST_PATH = "msfragger.filechooser.path";
  public static final String CACHE_FORM = "msfragger-form" + ThisAppProps.TEMP_FILE_EXT;
  public static final String CACHE_PROPS = "msfragger-props" + ThisAppProps.TEMP_FILE_EXT;
  public static final LinkedHashMap<String, SearchTypeProp> SEARCH_TYPE_NAME_MAPPING;
  private static final String[] TABLE_VAR_MODS_COL_NAMES = {"Enabled", "Site (editable)",
      "Mass delta (editable)", "Max occurrences (editable)"};
  private static final String[] TABLE_FIX_MODS_COL_NAMES = {"Enabled", "Site",
      "Mass delta (editable)"};
  private static final String PROP_misc_adjust_precurosr_mass = "misc.adjust-precursor-mass";
  private static final String PROP_misc_slice_db = "misc.slice-db";
  private static final String PROP_misc_ram = "misc.ram";
  private static final String PROP_misc_fragger_remove_precursor_range_lo = "misc.fragger.remove-precursor-range-lo";
  private static final String PROP_misc_fragger_remove_precursor_range_hi = "misc.fragger.remove-precursor-range-hi";
  private static final String PROP_misc_fragger_precursor_mz_lo = "misc.fragger.precursor-mz-lo";
  private static final String PROP_misc_fragger_precursor_mz_hi = "misc.fragger.precursor-mz-hi";
  private static final String PROP_misc_fragger_clear_mz_lo = "misc.fragger.clear-mz-lo";
  private static final String PROP_misc_fragger_clear_mz_hi = "misc.fragger.clear-mz-hi";
  private static final String PROP_misc_fragger_precursor_charge_lo = "misc.fragger.precursor-charge-lo";
  private static final String PROP_misc_fragger_precursor_charge_hi = "misc.fragger.precursor-charge-hi";
  public static final String PROP_misc_fragger_enzyme_dropdown_1 = "misc.fragger.enzyme-dropdown-1";
  public static final String PROP_misc_fragger_enzyme_dropdown_2 = "misc.fragger.enzyme-dropdown-2";
  public static final String TAB_PREFIX = "msfragger.";
  private static final Set<String> PROPS_MISC_NAMES;
  private static final Map<String, Function<String, String>> CONVERT_TO_FILE;
  private static final Map<String, Function<String, String>> CONVERT_TO_GUI;
  private static final String[] CALIBRATE_LABELS = {"None", "Mass calibration", "Mass calibration, parameter optimization"};
  private static final String[] MASS_DIFF_TO_VAR_MOD = {"No", "Yes, keep delta mass", "Yes, remove delta mass"};
  private static final String[] DEISOTOPE = {"No", "Yes", "Yes, use charge 1 and 2 for undeisotoped peaks"};
  private static final int[] MASS_DIFF_TO_VAR_MOD_MAP = {0, 2, 1};
  private static final List<String> ACTIVATION_TYPES_UI = Arrays
          .asList(ACTIVATION_TYPE_ALL, ACTIVATION_TYPE_HCD, ACTIVATION_TYPE_ETD, ACTIVATION_TYPE_CID, ACTIVATION_TYPE_ECD);
  private static final List<String> ANALYZER_TYPES_UI = Arrays.asList(ANALYZER_TYPE_ALL, ANALYZER_TYPE_FTMS, ANALYZER_TYPE_ITMS, ANALYZER_TYPE_ASTMS);
  private static final HashMap<String, String> ACTIVATION_MAP;  // to handle input of "" or "all" for activation param
  private static final Map<String, String> ANALYZER_MAP = new HashMap<>();

  static {
    ACTIVATION_MAP = new HashMap<>();
    ACTIVATION_MAP.put("ALL", ACTIVATION_TYPE_ALL);
    ACTIVATION_MAP.put("", ACTIVATION_TYPE_ALL);
    ACTIVATION_MAP.put("HCD", ACTIVATION_TYPE_HCD);
    ACTIVATION_MAP.put("ETD", ACTIVATION_TYPE_ETD);
    ACTIVATION_MAP.put("CID", ACTIVATION_TYPE_CID);
    ACTIVATION_MAP.put("ECD", ACTIVATION_TYPE_ECD);

    ANALYZER_MAP.put("", ANALYZER_TYPE_ALL);
    ANALYZER_MAP.put("ALL", ANALYZER_TYPE_ALL);
    ANALYZER_MAP.put("FTMS", ANALYZER_TYPE_FTMS);
    ANALYZER_MAP.put("ITMS", ANALYZER_TYPE_ITMS);
    ANALYZER_MAP.put("ASTMS", ANALYZER_TYPE_ASTMS);
  }

  public static final List<MsfraggerEnzyme> ENZYMES = new EnzymeProvider().get();
  // Enzymes that should automatically switch the digestion to non-specific cleavage when selected from the dropdown.
  private static final Set<String> ENZYMES_FORCING_NONSPECIFIC = new HashSet<>(Arrays.asList("nonspecific", "HTA"));
  private static String[] PROPS_MISC = {
      PROP_misc_adjust_precurosr_mass,
      PROP_misc_slice_db,
      PROP_misc_ram,
      PROP_misc_fragger_precursor_mz_lo,
      PROP_misc_fragger_precursor_mz_hi,
      PROP_misc_fragger_remove_precursor_range_lo,
      PROP_misc_fragger_remove_precursor_range_hi,
      PROP_misc_fragger_clear_mz_lo,
      PROP_misc_fragger_clear_mz_hi,
      PROP_misc_fragger_precursor_charge_lo,
      PROP_misc_fragger_precursor_charge_hi,
  };

  UiCombo uiComboMassDiffToVariableMod;

  /** Width of every number field on this tab, in digits: room for the values the built-in workflows set ("5,000"). */
  private static final int DIGITS = 6;
  private static final String LOAD_RULES_TOOLTIP = "<html>Load one of default definitions of enzyme cleavage rules.\n"
      + "You can still edit the name and rules manually after loading.\n"
      + "<b>Note about custom enzymes:</b> To use an enzyme not listed in\n"
      + "the digestion rules drop-down menu, enter the custom cleavage rules\n"
      + "but be sure to set the enzyme's 'Name' field to 'nonspecific'.\n"
      + "Select 'ENZYMATIC' from the 'Cleavage' drop-down menu.";

  private static String itos(int i) {
    return Integer.toString(i);
  }

  static {
    PROPS_MISC_NAMES = new HashSet<>(Arrays.asList(PROPS_MISC));
    CONVERT_TO_FILE = new HashMap<>();
    CONVERT_TO_GUI = new HashMap<>();

    CONVERT_TO_FILE.put(MsfraggerParams.PROP_write_calibrated_mzml, s -> itos(Boolean.parseBoolean(s) ? 1 : 0));
    CONVERT_TO_FILE.put(MsfraggerParams.PROP_write_uncalibrated_mzml, s -> itos(1));
    CONVERT_TO_FILE.put(MsfraggerParams.PROP_write_mzbin_all, s -> itos(Boolean.parseBoolean(s) ? 1 : 0));
    CONVERT_TO_FILE.put(MsfraggerParams.PROP_mass_diff_to_variable_mod, s -> itos(
        MASS_DIFF_TO_VAR_MOD_MAP[ArrayUtils.indexOf(MASS_DIFF_TO_VAR_MOD, s)]));
    CONVERT_TO_FILE.put(MsfraggerParams.PROP_deisotope, s -> {
      for (int i = 0; i < DEISOTOPE.length; ++i) {
        if (s.equalsIgnoreCase(DEISOTOPE[i])) {
          return itos(i);
        }
      }
      return "1";
    });
    CONVERT_TO_FILE.put(MsfraggerParams.PROP_precursor_mass_units, s -> itos(PrecursorMassTolUnits.valueOf(s).valueInParamsFile()));
    CONVERT_TO_FILE.put(MsfraggerParams.PROP_fragment_mass_units, s -> itos(MassTolUnits.valueOf(s).valueInParamsFile()));
    CONVERT_TO_FILE.put(MsfraggerParams.PROP_precursor_true_units, s -> itos(
        MassTolUnits.valueOf(s).valueInParamsFile()));
    CONVERT_TO_FILE.put(MsfraggerParams.PROP_calibrate_mass, s -> {
      if (s.contentEquals(CALIBRATE_LABELS[0])) {
        return "0";
      } else if (s.contentEquals(CALIBRATE_LABELS[1])) {
        return "1";
      } else if (s.contentEquals(CALIBRATE_LABELS[2])) {
        return "2";
      } else {
        return "0";
      }
    });
    CONVERT_TO_FILE.put(MsfraggerParams.PROP_use_all_mods_in_first_search, s -> itos(Boolean.parseBoolean(s) ? 1 : 0));
    CONVERT_TO_FILE.put(MsfraggerParams.PROP_num_enzyme_termini, s -> itos(
        CleavageType.valueOf(s).valueInParamsFile()));
    CONVERT_TO_FILE.put(MsfraggerParams.PROP_remove_precursor_peak, s -> itos(
        RemovePrecursorPeak.get(s)));
    CONVERT_TO_FILE.put(MsfraggerParams.PROP_intensity_transform, s -> itos(
        IntensityTransform.get(s)));
    CONVERT_TO_FILE.put(MsfraggerParams.PROP_check_spectral_files, s -> itos(Boolean.parseBoolean(s) ? 1 : 0));
    CONVERT_TO_FILE.put(MsfraggerParams.PROP_combine_ms3, s -> itos(Boolean.parseBoolean(s) ? 1 : 0));
    CONVERT_TO_FILE.put(MsfraggerParams.PROP_reuse_dia_fragment_peaks, s -> itos(Boolean.parseBoolean(s) ? 1 : 0));
    CONVERT_TO_FILE.put(MsfraggerParams.PROP_require_precursor, s -> itos(Boolean.parseBoolean(s) ? 1 : 0));
    CONVERT_TO_FILE.put(MsfraggerParams.PROP_activation_filter, s -> ACTIVATION_TYPES.get(ACTIVATION_TYPES_UI.indexOf(ACTIVATION_MAP.get(s.toUpperCase()))));
    CONVERT_TO_FILE.put(MsfraggerParams.PROP_analyzer_types, s -> ANALYZER_TYPES.get(ANALYZER_TYPES_UI.indexOf(ANALYZER_MAP.get(s.toUpperCase()))));
    CONVERT_TO_FILE.put(MsfraggerParams.PROP_localize_delta_mass, s -> itos(Boolean.parseBoolean(s) ? 1 : 0));
    CONVERT_TO_FILE.put(MsfraggerParams.PROP_clip_nTerm_M, s -> itos(Boolean.parseBoolean(s) ? 1 : 0));
    CONVERT_TO_FILE.put(MsfraggerParams.PROP_override_charge, s -> itos(Boolean.parseBoolean(s) ? 1 : 0));
    CONVERT_TO_FILE.put(MsfraggerParams.PROP_output_format, s -> FraggerOutputType.valueOf(s).valueInParamsFile());
    CONVERT_TO_FILE.put(MsfraggerParams.PROP_report_alternative_proteins, s -> itos(Boolean.parseBoolean(s) ? 1 : 0));
    CONVERT_TO_FILE.put(MsfraggerParams.PROP_fragment_ion_series, ionStr -> ionStr.trim().replaceAll("[\\s,;]+",","));
    CONVERT_TO_FILE.put(MsfraggerParams.PROP_labile_fragment_ion_series, ionStr -> ionStr.trim().replaceAll("[\\s,;]+",","));

    CONVERT_TO_FILE.put(MsfraggerParams.PROP_extended_aas, s -> {
      if (s == null || s.trim().isEmpty()) {
        return "";
      } else {
        return s;
      }
    });
    CONVERT_TO_FILE.put(MsfraggerParams.PROP_deneutralloss, s -> s.toLowerCase().contentEquals("yes") ? "1" : "0");

    CONVERT_TO_GUI.put(MsfraggerParams.PROP_write_calibrated_mzml, s -> Boolean.toString(Integer.parseInt(s) > 0));
    CONVERT_TO_GUI.put(MsfraggerParams.PROP_write_uncalibrated_mzml, s -> Boolean.toString(true));
    CONVERT_TO_GUI.put(MsfraggerParams.PROP_write_mzbin_all, s -> Boolean.toString(Integer.parseInt(s) > 0));
    CONVERT_TO_GUI.put(MsfraggerParams.PROP_mass_diff_to_variable_mod, s-> MASS_DIFF_TO_VAR_MOD[MASS_DIFF_TO_VAR_MOD_MAP[Integer.parseInt(s)]]);
    CONVERT_TO_GUI.put(MsfraggerParams.PROP_deisotope, s-> DEISOTOPE[Integer.parseInt(s)]);
    CONVERT_TO_GUI.put(MsfraggerParams.PROP_precursor_mass_units, s -> PrecursorMassTolUnits.fromParamsFileRepresentation(s).name());
    CONVERT_TO_GUI.put(MsfraggerParams.PROP_fragment_mass_units, s -> MassTolUnits.fromFileToUi(s).name());
    CONVERT_TO_GUI.put(MsfraggerParams.PROP_precursor_true_units, s -> MassTolUnits.fromFileToUi(s).name());
    CONVERT_TO_GUI.put(MsfraggerParams.PROP_calibrate_mass, s -> {
      if (s.contentEquals("0")) {
        return CALIBRATE_LABELS[0];
      } else if (s.contentEquals("1")) {
        return CALIBRATE_LABELS[1];
      } else if (s.contentEquals("2")) {
        return CALIBRATE_LABELS[2];
      } else {
        return CALIBRATE_LABELS[0];
      }
    });
    CONVERT_TO_GUI.put(MsfraggerParams.PROP_use_all_mods_in_first_search, s -> Boolean.toString(Integer.parseInt(s) == 1));
    CONVERT_TO_GUI.put(MsfraggerParams.PROP_num_enzyme_termini, s -> CleavageType.fromValueInParamsFile(s).name());
    CONVERT_TO_GUI.put(MsfraggerParams.PROP_remove_precursor_peak, s -> RemovePrecursorPeak.get(Integer.parseInt(s)));
    CONVERT_TO_GUI.put(MsfraggerParams.PROP_intensity_transform, s -> IntensityTransform.get(Integer.parseInt(s)));
    CONVERT_TO_GUI.put(MsfraggerParams.PROP_check_spectral_files, s -> Boolean.toString(Integer.parseInt(s) > 0));
    CONVERT_TO_GUI.put(MsfraggerParams.PROP_combine_ms3, s -> Boolean.toString(Integer.parseInt(s) > 0));
    CONVERT_TO_GUI.put(MsfraggerParams.PROP_reuse_dia_fragment_peaks, s -> Boolean.toString(Integer.parseInt(s) > 0));
    CONVERT_TO_GUI.put(MsfraggerParams.PROP_require_precursor, s -> Boolean.toString(Integer.parseInt(s) > 0));
    CONVERT_TO_GUI.put(MsfraggerParams.PROP_activation_filter, s -> ACTIVATION_TYPES_UI.get(ACTIVATION_TYPES.indexOf(ACTIVATION_MAP.get(s.toUpperCase()))));
    CONVERT_TO_GUI.put(MsfraggerParams.PROP_analyzer_types, s -> ANALYZER_TYPES_UI.get(ANALYZER_TYPES.indexOf(ANALYZER_MAP.get(s.toUpperCase()))));
    CONVERT_TO_GUI.put(MsfraggerParams.PROP_localize_delta_mass, s -> Boolean.toString(Integer.parseInt(s) > 0));
    CONVERT_TO_GUI.put(MsfraggerParams.PROP_clip_nTerm_M, s -> Boolean.toString(Integer.parseInt(s) > 0));
    CONVERT_TO_GUI.put(MsfraggerParams.PROP_override_charge, s -> Boolean.toString(Integer.parseInt(s) > 0));
    CONVERT_TO_GUI.put(MsfraggerParams.PROP_output_format, s -> FraggerOutputType.fromValueInParamsFile(s).name());
    CONVERT_TO_GUI.put(MsfraggerParams.PROP_report_alternative_proteins, s -> Boolean.toString(Integer.parseInt(s) > 0));

    CONVERT_TO_GUI.put(MsfraggerParams.PROP_extended_aas, text -> {
      if (text == null || text.trim().isEmpty()) {
        return "";
      } else {
        return text;
      }
    });
    CONVERT_TO_GUI.put(MsfraggerParams.PROP_labile_fragment_ion_series, text -> {
      if (text == null || text.trim().isEmpty()) {
        return "b,y";
      }
      return text;
    });
    CONVERT_TO_GUI.put(MsfraggerParams.PROP_deneutralloss, s -> Integer.parseInt(s) == 1 ? "Yes" : "No");

    SEARCH_TYPE_NAME_MAPPING = new LinkedHashMap<>();
    SEARCH_TYPE_NAME_MAPPING.put("Closed search default config", SearchTypeProp.closed);
    SEARCH_TYPE_NAME_MAPPING.put("Open search default config", SearchTypeProp.open);
    SEARCH_TYPE_NAME_MAPPING.put("Non-specific search default config", SearchTypeProp.nonspecific);
    SEARCH_TYPE_NAME_MAPPING.put("Mass offset search default config", SearchTypeProp.offset);
  }

  private UiCheck checkRun;
  private UiCheck checkDigestOnly;
  private JPanel pContent;
  private ModsTable tableVarMods;
  private ModsTable tableFixMods;
  public UiCombo uiComboMassCalibrate;
  public UiCombo uiComboOutputType;
  private UiCombo uiComboMassMode;
  private UiCombo uiComboFragTolUnits;
  private UiSpinnerInt uiSpinnerDbsplit;
  private UiCheck uiCheckLocalizeDeltaMass;
  private UiText uiTextLabileIonSeries;
  private UiText uiTextCustomIonSeries;
  private JLabel labelCustomIonSeries;

  private UiCombo uiComboEnzymes;
  private UiText uiTextCuts;
  private UiText uiTextNocuts;
  private UiText uiTextEnzymeName;
  private UiCombo uiComboSense;
  private UiCombo uiComboCleavage;

  private UiCombo uiComboEnzymes2;
  private UiText uiTextCuts2;
  private UiText uiTextNocuts2;
  private UiCombo uiComboSense2;
  private UiText uiTextEnzymeName2;

  /** The mass offsets as entered (saved in workflows as {@code msfragger.mass_offsets_detailed}) */
  private MassOffsetsField massOffsetsField;
  private UiCheck uiCheckAdjustOffsets;
  private JLabel labelOffsetsWarnings;
  /** The labile modification settings, enabled only when the offsets make a labile search */
  private JPanel pLabileParams;
  private UiText uiTextFragmentIonSeries;
  private UiSpinnerDouble uiSpinnerPrecTolLo;
  private UiSpinnerDouble uiSpinnerPrecTolHi;
  private UiSpinnerDouble uiSpinnerFragTol;
  private UiCombo uiComboPrecursorTolUnits;
  private final Map<String, String> cache = new HashMap<>();
  private UiText uiTextIsoErr;
  private UiText epExtendedAAs;
  private JPanel pTop;
  private JPanel pBasic;
  private JPanel pMods;
  private JPanel pAdvanced;
  private UiCheck uiCheckWriteCalibratedMzml;
  private UiSpinnerInt uiSpinnerOutputReportTopNDda;
  private UiSpinnerInt uiSpinnerOutputReportTopNDia1;
  private UiSpinnerInt uiSpinnerOutputReportTopNDdaPlus;
  /** The width of a number field {@link #DIGITS} digits wide, in pixels, measured once in {@link #init()} */
  private int numberWidth;

  @Override
  protected ItemSelectable getRunCheckbox() {
    return checkRun;
  }

  @Override
  protected Component getEnablementToggleComponent() {
    return pContent;
  }

  @Override
  protected String getComponentNamePrefix() {
    return TAB_PREFIX;
  }

  public UiText getUiTextIsoErr() {
    return uiTextIsoErr;
  }

  /** True if any mass offset other than zero is searched */
  public boolean isMassOffsetSearch() {
    return getMassOffsetSearch().isMassOffsetSearch();
  }

  public boolean isOpenSearch() {
    Object selected = uiComboPrecursorTolUnits.getSelectedItem();
    if (selected == null || StringUtils.isNullOrWhitespace((String) selected)) {
      return false;
    }

    return PrecursorMassTolUnits.valueOf((String) selected).valueInParamsFile() == 0 && uiSpinnerPrecTolLo.getActualValue() < -3 && uiSpinnerPrecTolHi.getActualValue() > 3;
  }

  public int getMassDiffToVariableMod() {
    return MASS_DIFF_TO_VAR_MOD_MAP[uiComboMassDiffToVariableMod.getSelectedIndex()];
  }

  public boolean isLocalizeDeltaMass() {
    return SwingUtils.isEnabledAndChecked(uiCheckLocalizeDeltaMass);
  }

  /**
   * Whether MSFragger searches extended amino acids: never in a build without them ({@link Features#EXTENDED_AMINO_ACIDS}),
   * which has no field for them.
   */
  public boolean isUseExtendedAAs() {
    return epExtendedAAs != null && !epExtendedAAs.getNonGhostText().trim().isEmpty();
  }

  private static void actionChangeMassMode(ItemEvent e) {
    if (e.getStateChange() == ItemEvent.SELECTED) {

      final Object item = e.getItem();
      if (!(item instanceof String)) {
        return;
      }
      try {
        FraggerPrecursorMassMode mode = FraggerPrecursorMassMode.valueOf((String) item);
        Bus.post(new MessagePrecursorSelectionMode(mode));

      } catch (IllegalArgumentException ex) {
        log.debug("Value [{}] not in FraggerPrecursorMassMode enum", item);
      }
    }
  }

  @Override
  protected void initMore() {
    updateEnabledStatus(this, false); // will get enabled once we receive NoteConfigMsfragger

    updateEnabledStatus(uiTextCustomIonSeries, true);
    updateEnabledStatus(labelCustomIonSeries, true);

    super.initMore();

    // init fields with default values, called after initMore() which causes field renaming to happen
    log.debug("Calling TabMsfragger loadDefaults(SearchTypeProp.closed, false) in initMore()");
    loadDefaults(SearchTypeProp.closed, false);

    // try scrolling up
    addHierarchyListener(new HierarchyListener() {
      @Override
      public void hierarchyChanged(HierarchyEvent e) {

        final Component c = e.getComponent();
        final long f = e.getChangeFlags();
//        log.debug("tab msfragger hierarchy changed: {}", e.paramString());
//        if ((f & HierarchyEvent.DISPLAYABILITY_CHANGED) != 0) {
//          if (c.isDisplayable()) {
//            log.debug("tab fragger is now displayable={}, scrolling up", c.isDisplayable());
//            SwingUtils.scrollTo((JComponent) c, SwingUtils.LEFT, SwingUtils.TOP);
//          }
//        }
        if ((f & HierarchyEvent.SHOWING_CHANGED) != 0) {
          if (!hasBeenShown.get() && c.isShowing()) {
            hasBeenShown.set(true);
            log.debug("tab fragger showing for the first time, scrolling");
            SwingUtils.scrollTo((JComponent) c, SwingUtils.LEFT, SwingUtils.TOP);

          }
        }
      }
    });

    // the mass offsets summary depends on the offsets and on the settings they are searched with
    massOffsetsField.addChangeListener(e -> refreshMassOffsetsSummary());
    uiCheckAdjustOffsets.addItemListener(e -> refreshMassOffsetsSummary());
    tableFixMods.model.addTableModelListener(e -> refreshMassOffsetsSummary());
    uiCheckLocalizeDeltaMass.addItemListener(e -> refreshMassOffsetsSummary());
    if (epExtendedAAs != null) { // not built without Features.EXTENDED_AMINO_ACIDS
      SwingUtils.addChangeListener(epExtendedAAs, e -> refreshMassOffsetsSummary());
    }
    uiComboPrecursorTolUnits.addItemListener(e -> refreshMassOffsetsSummary());
    uiSpinnerPrecTolLo.addChangeListener(e -> refreshMassOffsetsSummary());
    uiSpinnerPrecTolHi.addChangeListener(e -> refreshMassOffsetsSummary());
    refreshMassOffsetsSummary();
  }

  @Override
  protected void init() {
    setLayout(FormLayouts.page());
    numberWidth = FieldWidth.px(new UiSpinnerInt(0, 0, 1, 1), DIGITS);

    pTop = createPanelTop();
    pBasic = createPanelBasicOptions();
    pMods = createPanelMods();
    pAdvanced = createPanelAdvancedOptions();
    // the three cards, which Run MSFragger enables; the bar with Run MSFragger stays above them
    pContent = FormLayouts.stack(pBasic, pMods, pAdvanced);

    add(pTop);
    add(pContent);
  }

  /** A text field as wide as the number fields: a short text in a column of number spinners. */
  private <T extends JComponent> T numberWide(T c) {
    return FieldWidth.setPx(c, numberWidth);
  }

  /** A number field {@link #DIGITS} digits wide. */
  private static <T extends JComponent> T num(T c) {
    return FieldWidth.setChars(c, DIGITS);
  }

  /** The number field of {@code fe}, {@link #DIGITS} digits wide. */
  private static FormEntry num(FormEntry fe) {
    num(fe.comp);
    return fe;
  }

  /** The "-" between the two ends of a range. */
  private static JLabel dash() {
    return new JLabel("-");
  }

  /** The tab's bar: Run MSFragger and Digestion only, and the MSFragger logo at the right. */
  private JPanel createPanelTop() {
    checkRun = new UiCheck("Run MSFragger", null, true);
    checkRun.setName("run-msfragger");
    checkRun.addActionListener(e -> {
      final boolean isSelected = checkRun.isSelected();
      updateEnabledStatus(pContent, isSelected);
      updateEnabledStatus(checkDigestOnly, isSelected);
    });

    checkDigestOnly = new UiCheck("Digestion only", null, false);
    checkDigestOnly.setName("digest-only");
    checkDigestOnly.setToolTipText("Digest the proteins into peptides without running database search. Mostly for the full FASTA-based predicted library.");

    JLabel imageLabel = new JLabel();
    try {
      BufferedImage image = ImageIO.read(Objects.requireNonNull(getClass().getResource("/org/nesvilab/fragpipe/icons/msfragger-128.png")));
      imageLabel = new JLabel(new ImageIcon(image));
    } catch (Exception ex) {
      ex.printStackTrace();
    }

    return FormLayouts.toggleBar(imageLabel, checkRun, checkDigestOnly);
  }

  private FormGroup createPanelBasicPeakMatch() {
    // precursor mass tolerance
    List<String> units = Seq.of(PrecursorMassTolUnits.values()).map(PrecursorMassTolUnits::name).toList();
    uiComboPrecursorTolUnits = UiUtils.createUiCombo(units);
    FormEntry fePrecTolUnits = mu.feb(MsfraggerParams.PROP_precursor_mass_units, uiComboPrecursorTolUnits).label("Precursor mass tolerance").create();
    uiSpinnerPrecTolLo = new UiSpinnerDouble(-20, -10000, 10000, 1,
        new DecimalFormat("0.###"));
    uiSpinnerPrecTolLo.setColumns(4);
    FormEntry fePrecTolLo = mu.feb(MsfraggerParams.PROP_precursor_mass_lower, uiSpinnerPrecTolLo).create();
    uiSpinnerPrecTolHi = new UiSpinnerDouble(+20, -10000, 10000, 1,
        new DecimalFormat("0.###"));
    uiSpinnerPrecTolHi.setColumns(4);
    FormEntry fePrecTolHi = mu.feb(MsfraggerParams.PROP_precursor_mass_upper, uiSpinnerPrecTolHi).create();

    uiComboPrecursorTolUnits.addItemListener(e -> {
      Object selected = uiComboPrecursorTolUnits.getSelectedItem();
      if (selected == null || StringUtils.isNullOrWhitespace((String)selected))
        return;
      final boolean isDisabled = PrecursorMassTolUnits.valueOf((String)selected).valueInParamsFile() > 1;
      uiSpinnerPrecTolLo.setEnabled(!isDisabled);
      uiSpinnerPrecTolHi.setEnabled(!isDisabled);

      // treat calibrate masses dropdown
      boolean wasEnabled = uiComboMassCalibrate.isEnabled();
      if (wasEnabled && isDisabled) { //  switching from enabled to disabled
        String oldVal = (String)uiComboMassCalibrate.getSelectedItem();
        if (oldVal != null) {
          cache.put(MsfraggerParams.PROP_calibrate_mass, oldVal);
        }
        uiComboMassCalibrate.setSelectedItem("None");
        uiComboMassCalibrate.setEnabled(false);
      } else if (!wasEnabled && !isDisabled) { // switching from disabled to enabled
        String cachedVal = cache.get(MsfraggerParams.PROP_calibrate_mass);
        if (cachedVal != null) {
          uiComboMassCalibrate.setSelectedItem(cachedVal);
        }
        uiComboMassCalibrate.setEnabled(true);
      }
    });

    // fragment mass tolerance
    uiComboFragTolUnits = UiUtils.createUiCombo(MassTolUnits.values());
    FormEntry feFragTolUnits = mu.feb(MsfraggerParams.PROP_fragment_mass_units, uiComboFragTolUnits)
        .label("Fragment mass tolerance").create();
    uiSpinnerFragTol = new UiSpinnerDouble(10, 0, 10000, 1,
        new DecimalFormat("0.###"));
    uiSpinnerFragTol.setColumns(4);
    FormEntry feFragTol = mu.feb(MsfraggerParams.PROP_fragment_mass_tolerance, uiSpinnerFragTol).create();


    // mass calibrate
    uiComboMassCalibrate = UiUtils.createUiCombo(CALIBRATE_LABELS);
    FormEntry feCalibrate = mu.feb(MsfraggerParams.PROP_calibrate_mass, uiComboMassCalibrate)
        .label("Calibration and optimization").create();

    uiTextIsoErr = numberWide(UiUtils.uiTextBuilder().cols(10).filter("[^\\d/-]+").text("-1/0/1/2").create());
    FormEntry feIsotopeError = mu.feb(MsfraggerParams.PROP_isotope_error, uiTextIsoErr)
        .label("Isotope error")
        .tooltip("<html>String of the form 0/1/2/3 indicating which isotopic\n"
            + "peak selection errors MSFragger will try to correct.")
        .create();

    final FormGroup g = new FormGroup("Peak matching");
    g.row(fePrecTolUnits, num(fePrecTolLo), dash(), num(fePrecTolHi));
    g.row(feFragTolUnits, num(feFragTol));
    g.row(feCalibrate);
    g.row(feIsotopeError);
    return g;
  }

  private FormGroup createPanelDigest() {
    uiComboEnzymes = UiUtils.createUiCombo(ENZYMES.stream().map(msfe -> msfe.name).collect(Collectors.toList()));
    Optional<MsfraggerEnzyme> trypsin = ENZYMES.stream().filter(e -> e.name.toLowerCase().startsWith("trypsin")).min(Comparator.comparing(o -> o.name));
    trypsin.ifPresent(msfraggerEnzyme -> uiComboEnzymes.setSelectedItem(msfraggerEnzyme.name));
    mu.feb(PROP_misc_fragger_enzyme_dropdown_1, uiComboEnzymes).tooltip(LOAD_RULES_TOOLTIP).create();
    uiComboEnzymes.addItemListener(event -> {
      if (event.getStateChange() == ItemEvent.SELECTED) {
        Object item = event.getItem();
        log.debug("User selected enzyme: {}, of class {}", item, item.getClass());
        if (!(item instanceof String)) {
          throw new IllegalStateException("Ui Combo Boxes should just contain strings");
        }
        String name = (String) item;
        MsfraggerEnzyme enzyme = ENZYMES.stream()
            .filter(msfe -> msfe.name.equals(name)).findFirst()
            .orElseThrow(() -> new IllegalStateException(
                "Enzymes list should have contained the name from dropdown"));
        uiTextEnzymeName.setText(enzyme.name.equalsIgnoreCase("custom") ? "nonspecific" : enzyme.name);
        uiTextCuts.setText(enzyme.cut);
        uiTextNocuts.setText(enzyme.nocuts);
        uiComboSense.setSelectedItem(enzyme.sense);
        if (ENZYMES_FORCING_NONSPECIFIC.contains(item)) {
          uiComboCleavage.setSelectedItem(CleavageType.NONSPECIFIC.name());
        } else if (uiComboCleavage.getSelectedItem() != null) {
          uiComboCleavage.setSelectedItem(uiComboCleavage.getSelectedItem().toString());
        }
      }
    });

    uiComboEnzymes2 = UiUtils.createUiCombo(ENZYMES.stream().map(msfe -> msfe.name).collect(Collectors.toList()));
    trypsin.ifPresent(msfraggerEnzyme -> uiComboEnzymes2.setSelectedItem(msfraggerEnzyme.name));
    mu.feb(PROP_misc_fragger_enzyme_dropdown_2, uiComboEnzymes2).tooltip(LOAD_RULES_TOOLTIP).create();
    uiComboEnzymes2.addItemListener(event -> {
      if (event.getStateChange() == ItemEvent.SELECTED) {
        Object item = event.getItem();
        log.debug("User selected enzyme: {}, of class {}", item, item.getClass());
        if (!(item instanceof String)) {
          throw new IllegalStateException("Ui Combo Boxes should just contain strings");
        }
        String name = (String) item;
        MsfraggerEnzyme enzyme = ENZYMES.stream()
            .filter(msfe -> msfe.name.equals(name)).findFirst()
            .orElseThrow(() -> new IllegalStateException(
                "Enzymes list should have contained the name from dropdown"));
        uiTextEnzymeName2.setText(enzyme.name.equalsIgnoreCase("custom") ? "nonspecific" : enzyme.name);
        uiTextCuts2.setText(enzyme.cut);
        uiTextNocuts2.setText(enzyme.nocuts);
        uiComboSense2.setSelectedItem(enzyme.sense);
        if (ENZYMES_FORCING_NONSPECIFIC.contains(item)) {
          uiComboCleavage.setSelectedItem(CleavageType.NONSPECIFIC.name());
        } else if (uiComboCleavage.getSelectedItem() != null) {
          uiComboCleavage.setSelectedItem(uiComboCleavage.getSelectedItem().toString());
        }
      }
    });


    FocusAdapter enzymeSpecFocusListener = new FocusAdapter() {
      @Override
      public void focusLost(FocusEvent evt) {
        super.focusLost(evt);
        if (StringUtils.isBlank(uiTextCuts.getNonGhostText())) {
          uiTextCuts.setText("@");
        }
        final String cuts = StringUtils.sortedChars(uiTextCuts.getNonGhostText());
        final String nocuts = StringUtils.sortedChars(uiTextNocuts.getNonGhostText());
        final String sense = StringUtils.sortedChars(uiComboSense.asString());
        List<MsfraggerEnzyme> enzymes = ENZYMES.stream()
            .map(e -> new MsfraggerEnzyme(e.name, StringUtils.sortedChars(e.cut),
                StringUtils.sortedChars(e.nocuts), e.sense))
            .collect(Collectors.toList());
        List<String> matching = enzymes.stream()
            .filter(e -> e.cut.equals(cuts) && e.nocuts.equals(nocuts) && e.sense.equals(sense))
            .map(e -> e.name).collect(Collectors.toList());
        log.warn("Found matching enzymes: {}", matching);
        if (matching.contains("nonspecific")) {
          trySelectEnzymeDropdown("nonspecific");
        } else if (!matching.isEmpty()) {
          trySelectEnzymeDropdown(matching.get(0));
        } else {
          trySelectEnzymeDropdown("custom");
        }
      }
    };
    // listener for second enzyme properties
    FocusAdapter enzymeSpecFocusListener2 = new FocusAdapter() {
      @Override
      public void focusLost(FocusEvent evt) {
        super.focusLost(evt);
        final String cuts = StringUtils.sortedChars(uiTextCuts2.getNonGhostText());
        final String nocuts = StringUtils.sortedChars(uiTextNocuts2.getNonGhostText());
        final String sense = StringUtils.sortedChars(uiComboSense2.asString());
        List<MsfraggerEnzyme> enzymes = ENZYMES.stream()
                .map(e -> new MsfraggerEnzyme(e.name, StringUtils.sortedChars(e.cut),
                        StringUtils.sortedChars(e.nocuts), e.sense))
                .collect(Collectors.toList());
        List<String> matching = enzymes.stream()
                .filter(e -> e.cut.equals(cuts) && e.nocuts.equals(nocuts) && e.sense.equals(sense))
                .map(e -> e.name).collect(Collectors.toList());
        log.warn("Found matching enzymes: {}", matching);
        if (matching.contains("nonspecific")) {
          trySelectEnzymeDropdown2("nonspecific");
        } else if (!matching.isEmpty()) {
          trySelectEnzymeDropdown2(matching.get(0));
        } else {
          trySelectEnzymeDropdown2("custom");
        }
      }
    };

    // the enzymes' fields are in a grid under one row of headers, each with its full label in its tooltip
    uiTextEnzymeName = new UiText();
    mu.feb(MsfraggerParams.PROP_search_enzyme_name_1, uiTextEnzymeName).tooltip("Enzyme name 1").create();
    uiTextCuts = UiUtils.uiTextBuilder().cols(6).filter("[^A-Z@]", "@").text("KR").create();
    uiTextCuts.addFocusListener(enzymeSpecFocusListener);
    mu.feb(MsfraggerParams.PROP_search_enzyme_cut_1, uiTextCuts)
        .tooltip("Cuts 1: enter capital letters for amino acids where the enzyme cuts, or ‘@’ if none.").create();
    uiTextNocuts = UiUtils.uiTextBuilder().cols(3).filter("[^A-Z@]", "@").text("P").create();
    uiTextNocuts.addFocusListener(enzymeSpecFocusListener);
    mu.feb(MsfraggerParams.PROP_search_enzyme_nocut_1, uiTextNocuts)
        .tooltip("No cuts 1: amino acids before which the enzyme won’t cut, or ‘@’ if none.").create();

    List<String> cleavageTypeNames = Arrays.stream(CleavageType.values()).map(Enum::name)
        .collect(Collectors.toList());
    uiComboCleavage = UiUtils.createUiCombo(cleavageTypeNames);
    FormEntry feCleavageType = mu.feb(MsfraggerParams.PROP_num_enzyme_termini, uiComboCleavage).label("Cleavage").create();
    UiSpinnerInt uiSpinnerMissedCleavages = new UiSpinnerInt(2, 0, 1000, 1);
    uiSpinnerMissedCleavages.setColumns(2);
    mu.feb(MsfraggerParams.PROP_allowed_missed_cleavage_1, uiSpinnerMissedCleavages).tooltip("Missed cleavages 1").create();
    uiComboSense = UiUtils.createUiCombo(new String[]{"N","C"});
    mu.feb(MsfraggerParams.PROP_search_enzyme_sense_1, uiComboSense).tooltip("Sense 1").create();

    uiTextEnzymeName2 = new UiText();
    mu.feb(MsfraggerParams.PROP_search_enzyme_name_2, uiTextEnzymeName2).tooltip("Enzyme name 2").create();
    uiTextCuts2 = UiUtils.uiTextBuilder().cols(6).filter("[^A-Z@]", "@").text("KR").create();
    uiTextCuts2.addFocusListener(enzymeSpecFocusListener2);
    mu.feb(MsfraggerParams.PROP_search_enzyme_cut_2, uiTextCuts2)
        .tooltip("Cuts 2: enter capital letters for amino acids where the enzyme cuts, or ‘@’ if none. Leave empty to not use this enzyme.").create();
    uiTextNocuts2 = UiUtils.uiTextBuilder().cols(3).filter("[^A-Z@]", "@").text("P").create();
    uiTextNocuts2.addFocusListener(enzymeSpecFocusListener2);
    mu.feb(MsfraggerParams.PROP_search_enzyme_nocut_2, uiTextNocuts2)
        .tooltip("No cuts 2: amino acids before which the enzyme won’t cut, or ‘@’ if none. Leave empty to not use this enzyme.").create();


    UiSpinnerInt uiSpinnerMissedCleavages2 = new UiSpinnerInt(2, 0, 1000, 1);
    uiSpinnerMissedCleavages2.setColumns(2);
    mu.feb(MsfraggerParams.PROP_allowed_missed_cleavage_2, uiSpinnerMissedCleavages2).tooltip("Missed cleavages 2").create();
    uiComboSense2 = UiUtils.createUiCombo(new String[]{"N","C"});
    mu.feb(MsfraggerParams.PROP_search_enzyme_sense_2, uiComboSense2).tooltip("Sense 2").create();

    FormEntry feClipM = mu.feb(MsfraggerParams.PROP_clip_nTerm_M, new UiCheck("Clip N-term M", null))
        .tooltip("Trim protein N-terminal Methionine as a variable modification").create();



    // MSFragger refuses a minimum length below 1, so the spinner does not offer one
    FormEntry fePepLenMin = mu.feb(MsfraggerParams.PROP_digest_min_length, new UiSpinnerInt(7, 1, 1000, 1, 3))
        .label("Peptide length").create();
    FormEntry fePepLenMax = mu.feb(MsfraggerParams.PROP_digest_max_length, new UiSpinnerInt(50, 1, 1000, 1, 3))
        .create();

    uiSpinnerDbsplit = new UiSpinnerInt(1, 1, 9999, 1, 2);
    FormEntry feDbsplit = mu.feb(PROP_misc_slice_db, uiSpinnerDbsplit).label("Split database")
        .tooltip("<html>Split database into smaller chunks.\n"
            + "Only use for very large databases (200MB+) or<br/>non-specific digestion.").create();


    final FormGroup g = new FormGroup("Protein digestion", 2);
    g.row(feCleavageType, feClipM.comp);
    g.gapBefore(feClipM.comp, "para");

    // Cuts holds the longest built-in rules, "ALIVFM" (thermolysin) and "FYWLKR" (trypsin/chymotrypsin); the one-letter
    // Sense combos are as narrow as their items; the name is as wide as the lower end of a range and its dash, plus one
    // gap: with the grid's own 6 px between columns, Load rules then starts over the upper end of the Length range
    // below
    final int nameWidth = FieldWidth.px(uiSpinnerMissedCleavages, DIGITS) + UIScale.scale(Spacing.REL)
        + dash().getPreferredSize().width;
    for (UiText name : new UiText[] {uiTextEnzymeName, uiTextEnzymeName2}) {
      FieldWidth.setPx(name, nameWidth);
    }
    for (UiText cuts : new UiText[] {uiTextCuts, uiTextCuts2}) {
      FieldWidth.setChars(cuts, 8);
    }
    for (UiText nocuts : new UiText[] {uiTextNocuts, uiTextNocuts2}) {
      FieldWidth.setChars(nocuts, 6);
    }
    for (UiCombo sense : new UiCombo[] {uiComboSense, uiComboSense2}) {
      sense.putClientProperty(FlatClientProperties.MINIMUM_WIDTH, 0);
    }
    final JLabel enzyme1 = new JLabel("Enzyme 1");
    enzyme1.setToolTipText("Enzyme 1: name, cleavage rules, missed cleavages and sense");
    final JLabel enzyme2 = new JLabel("Enzyme 2");
    enzyme2.setToolTipText("Enzyme 2: name, cleavage rules, missed cleavages and sense");
    final HeaderGrid enzymes = new HeaderGrid(new String[] {"", "Name", "Load rules", "Cuts", "No cuts", "Missed", "Sense"},
        new Object[] {enzyme1, uiTextEnzymeName, uiComboEnzymes, uiTextCuts, uiTextNocuts,
            num(uiSpinnerMissedCleavages), uiComboSense},
        new Object[] {enzyme2, uiTextEnzymeName2, uiComboEnzymes2, uiTextCuts2, uiTextNocuts2,
            num(uiSpinnerMissedCleavages2), uiComboSense2});
    enzymes.header(5).setToolTipText("Missed cleavages");
    g.span(enzymes, false);

    g.row(FormGroup.label(fePepLenMin, "Length"), num(fePepLenMin.comp), dash(), num(fePepLenMax.comp),
        num(feDbsplit));
    return g;
  }

  /** The Common options card: peak matching and protein digestion side by side. */
  private JPanel createPanelBasicOptions() {
    final Card card = new Card("Common options");
    final FormGroup peak = createPanelBasicPeakMatch();
    final FormGroup digest = createPanelDigest();
    card.add(FormLayouts.columns(peak, digest));
    return card;
  }

  private static Object[][] convertModsToVarModsData(List<Mod> mods) {
    Object[][] data = new Object[MsfraggerParams.VAR_MOD_COUNT_MAX][TABLE_VAR_MODS_COL_NAMES.length];
    for (int i = 0; i < data.length; i++) {
      data[i][0] = false;
      data[i][1] = null;
      data[i][2] = null;
      data[i][3] = null;
    }
    if (mods.size() > data.length) {
      throw new IllegalStateException("loaded mods list length is longer than msfragger supports");
    }
    for (int i = 0; i < mods.size(); i++) {
      Mod m = mods.get(i);
      data[i][0] = m.isEnabled;
      data[i][1] = m.sites;
      data[i][2] = m.massDelta;
      data[i][3] = m.maxOccurrences;
    }
    return data;
  }

  private ModsTable createTableVarMods() {
    Object[][] data = convertModsToVarModsData(Collections.emptyList());
    ModsTableModel m = new ModsTableModel(
        TABLE_VAR_MODS_COL_NAMES,
        new Class<?>[]{Boolean.class, String.class, Float.class, Integer.class},
        new boolean[]{true, true, true, true},
        new int[]{0, 1, 2, 3},
        data);
    final ModsTable t = new ModsTable(m, TABLE_VAR_MODS_COL_NAMES, TabMsfragger::convertModsToVarModsData);
    Fragpipe.rename(t, "table.var-mods", TAB_PREFIX);

    t.setToolTipText(
        "<html>Variable Modifications.<br/>\n" +
            "Site values:<br/>\n" +
            "<ul>\n" +
            "<li>A-Z amino acid codes</li>\n" +
            "<li>* is used to represent any amino acid</li>\n" +
            "<li>^ is used to represent a terminus</li>\n" +
            "<li>[ is a modifier for protein N-terminal</li>\n" +
            "<li>] is a modifier for protein C-terminal</li>\n" +
            "<li>n is a modifier for peptide N-terminal</li>\n" +
            "<li>c is a modifier for peptide C-terminal</li>\n" +
            "<li>{regex} specifies a sequon motif, e.g. {N[^P][ST]}</li>\n" +
            "<li>Residues and sequons may be combined, e.g. ST{N[^P][ST]}</li>\n" +
            "<li>In a sequon, capture group 1 (if present) marks the modified residue</li>\n" +
            "</ul>\n" +
            "Syntax Examples:\n" +
            "<ul>\n" +
            "<li>15.9949 M 3(for oxidation on methionine)</li>\n" +
            "<li>79.96633 STY 1(for phosphorylation)</li>\n" +
            "<li>-17.0265 nQnC 1(for pyro-Glu or loss of ammonia at peptide N-terminal)</li>\n" +
            "<li>42.0106 [^ 1 (acetylation at any protein N-terminal)</li>\n" +
            "<li>229.16293 n^ 1 (TMT10/11 at any peptide N-terminal)</li>\n" +
            "<li>100 cK 1 (100 Da modification at peptide C-terminal K)</li>\n" +
            "<li>50 ]K 1 (50 Da modification at protein C-terminal K)</li>\n" +
            "<li>60 ]^ 1 (60 Da modification at any protein C-terminal)</li>\n" +
            "<li>70 c^ 1 (70 Da modification at any peptide C-terminal)</li>\n" +
            "</ul>\n" +
            "Example (M oxidation and N-terminal acetylation):\n" +
            "<ul>\n" +
            "<li>variable_mod_01 = 15.9949 M 3</li>\n" +
            "<li>variable_mod_02 = 42.0106 [^ 1</li>\n" +
            "</ul>");
    t.setDefaultRenderer(Float.class, new TableCellDoubleRenderer());
    t.setDefaultRenderer(Integer.class, new TableCellIntRenderer());

    // set cell editor for max occurs for var mods
    DefaultCellEditor cellEditorMaxOccurs = new TableCellIntSpinnerEditor(1, 5, 1);
    t.setDefaultEditor(Integer.class, cellEditorMaxOccurs);
    t.setFillsViewportHeight(true);

    return t;
  }

  private static Object[][] convertModsToFixTableData(List<Mod> mods) {
    Object[][] data = new Object[MsfraggerParams.ADDONS_HUMAN_READABLE.length][TABLE_FIX_MODS_COL_NAMES.length];
    for (int i = 0; i < data.length; i++) {
      data[i][0] = false;
      data[i][1] = MsfraggerParams.ADDONS_HUMAN_READABLE[i];
      data[i][2] = 0.0;
    }
    if (mods.size() > data.length) {
      throw new IllegalStateException("mod list length larger than fix mods used by fragger");
    }
    for (int i = 0; i < mods.size(); i++) {
      Mod m = mods.get(i);
      data[i][0] = m.isEnabled;
      data[i][1] = m.sites;
      data[i][2] = m.massDelta;
    }
    return data;
  }

  private ModsTable createTableFixMods() {
    Object[][] data = convertModsToFixTableData(Collections.emptyList());

    ModsTableModel m = new ModsTableModel(
        TABLE_FIX_MODS_COL_NAMES,
        new Class<?>[]{Boolean.class, String.class, Double.class},
        new boolean[]{true, false, true},
        new int[]{0, 1, 2},
        data);

    ModsTable t = new ModsTable(m, TABLE_FIX_MODS_COL_NAMES, TabMsfragger::convertModsToFixTableData);
    Fragpipe.rename(t, "table.fix-mods", TAB_PREFIX);

    t.setToolTipText(
        "<html>Fixed Modifications.<br/>Act as if the mass of aminoacids/termini was permanently changed.");
    t.setDefaultRenderer(Double.class, new TableCellDoubleRenderer());
    t.setFillsViewportHeight(true);

    return t;
  }

  /** The Modifications card: the variable and the fixed modifications side by side, their tables ending level. */
  private JPanel createPanelMods() {
    final Card card = new Card("Modifications");

    FormEntry feMaxVarmodsPerMod = mu.feb(MsfraggerParams.PROP_max_variable_mods_per_peptide, new UiSpinnerInt(3, 0, 5, 1, 4))
        .label("Max variable mods on a peptide")
        .tooltip("<html>The maximum number of variable modifications allowed per\n" +
            "peptide sequence. This number does not include fixed modifications.").create();
    FormEntry feMaxCombos = mu.feb(MsfraggerParams.PROP_max_variable_mods_combinations, new UiSpinnerInt(5000, 0, 10000000, 500, 4))
        .label("Max combinations").create();

    FormEntry feUseAllModsInFirstSearch = mu.feb(MsfraggerParams.PROP_use_all_mods_in_first_search, new UiCheck("Use all mods in first search", null)).create();

    tableVarMods = createTableVarMods();
    SwingUtilities.invokeLater(() -> {
      setJTableColSize(tableVarMods, 0, 20, 150, 50);
    });
    JScrollPane varModsScroll = new JScrollPane(tableVarMods,
        JScrollPane.VERTICAL_SCROLLBAR_AS_NEEDED, JScrollPane.HORIZONTAL_SCROLLBAR_AS_NEEDED);
    // six rows high, and no wider than its column
    tableVarMods.setPreferredScrollableViewportSize(new Dimension(UIScale.scale(300), 6 * tableVarMods.getRowHeight()));

    final FormGroup var = new FormGroup("Variable modifications", 3);
    var.row(FormGroup.label(feMaxVarmodsPerMod, "Max variable mods"), num(feMaxVarmodsPerMod.comp), num(feMaxCombos),
        FormGroup.NEXT, feUseAllModsInFirstSearch.comp);
    var.row(
        createCommonModsCombo(CommonMods.VARIABLE, "<html>Add a common variable modification to the table, with its usual sites and max occurrences.<br/>\n"
            + "It goes in the first empty row (or overwrites a disabled mod if no row is empty). If the table already<br/>\n"
            + "has the mod (same mass on any of its sites), that row is enabled instead.", CommonMods.VarMod::definition,
            this::addCommonVarMod),
        createResetModsButton("<html>Reset the variable modifications to the defaults:<br/>\n"
            + defaultsHtml(CommonMods.DEFAULT_VARIABLE.stream().map(m -> m.name + ": " + m.definition()))
            + "and, disabled:<br/>\n"
            + defaultsHtml(CommonMods.DEFAULT_VARIABLE_DISABLED.stream().map(m -> m.name + ": " + m.definition()))
            + "All other variable modifications are removed.", e -> resetVarMods()));
    var.span(varModsScroll);

    tableFixMods = createTableFixMods();
    SwingUtilities.invokeLater(() -> {
      setJTableColSize(tableFixMods, 0, 20, 150, 50);
    });
    JScrollPane tableScrollFixMods = new JScrollPane(tableFixMods,
        JScrollPane.VERTICAL_SCROLLBAR_AS_NEEDED, JScrollPane.HORIZONTAL_SCROLLBAR_AS_NEEDED);
    // one row high, and as tall as the column leaves it: it ends level with the variable modifications table
    tableFixMods.setPreferredScrollableViewportSize(new Dimension(UIScale.scale(300), tableFixMods.getRowHeight()));

    final FormGroup fix = new FormGroup("Fixed modifications");
    fix.row(
        createCommonModsCombo(CommonMods.FIXED, "<html>Set a common fixed modification on its sites.<br/>\n"
            + "Nothing is changed if one of those sites already has a different fixed modification.", CommonMods.FixedMod::definition,
            this::addCommonFixedMod),
        createResetModsButton("<html>Reset the fixed modifications to the defaults:<br/>\n"
            + defaultsHtml(CommonMods.DEFAULT_FIXED.stream().map(m -> m.name + ": " + m.definition()))
            + "All other sites are set to 0.", e -> resetFixedMods()));
    fix.spanToBottom(tableScrollFixMods);

    card.add(FormLayouts.columns(var, fix, true));
    return card;
  }

  private static <T> JComboBox<Object> createCommonModsCombo(List<T> mods, String tooltip, Function<T, String> definition,
      Consumer<T> onPick) {
    return CommonModsCombo.create("Add common mod...", mods, tooltip, definition, onPick);
  }

  private static JButton createResetModsButton(String tooltip, java.awt.event.ActionListener action) {
    JButton btn = new JButton("Reset to defaults");
    btn.setToolTipText(tooltip);
    btn.addActionListener(action);
    return btn;
  }

  private static String defaultsHtml(Stream<String> defaults) {
    return defaults.map(d -> "&nbsp;&nbsp;" + d + "<br/>\n").collect(Collectors.joining());
  }

  private void addCommonVarMod(CommonMods.VarMod mod) {
    stopJTableEditing(tableVarMods);
    final String title = "Add variable modification";
    final Component parent = SwingUtils.findParentFrameForDialog(this);
    CommonMods.VarPlan plan = CommonMods.planVariable(tableVarMods.model, mod);
    switch (plan.action) {
      case ALREADY_ENABLED:
        JOptionPane.showMessageDialog(parent, String.format("%s is already enabled in row %d of the variable modifications table (%s).",
            mod.name, plan.row + 1, CommonMods.describe(plan.current)), title, JOptionPane.INFORMATION_MESSAGE);
        selectModsRow(tableVarMods, plan.row);
        return;
      case REPLACE_ENABLED:
        selectModsRow(tableVarMods, plan.row);
        if (JOptionPane.showConfirmDialog(parent, String.format("Row %d of the variable modifications table already has %s enabled as:\n"
                + "    %s\nReplace it with the default definition?\n    %s",
            plan.row + 1, mod.name, CommonMods.describe(plan.current), mod.definition()), title, JOptionPane.YES_NO_OPTION) != JOptionPane.YES_OPTION) {
          return;
        }
        break;
      case TABLE_FULL:
        JOptionPane.showMessageDialog(parent, String.format("Cannot add %s: all %d variable modification rows hold enabled mods,\n"
                + "and %d is the most MSFragger allows. Disable or delete one, then add %s again.",
            mod.name, tableVarMods.model.getRowCount(), MsfraggerParams.VAR_MOD_COUNT_MAX, mod.name), title, JOptionPane.WARNING_MESSAGE);
        return;
      case OVERWRITE_DISABLED:
        log.info("No empty variable mods row for {}: overwriting disabled mod {} in row {}", mod.name, CommonMods.describe(plan.current), plan.row + 1);
        break;
      default:
        break;
    }
    CommonMods.applyVariable(tableVarMods.model, plan, mod);
    selectModsRow(tableVarMods, plan.row);
  }

  private void addCommonFixedMod(CommonMods.FixedMod mod) {
    stopJTableEditing(tableFixMods);
    final String title = "Add fixed modification";
    final Component parent = SwingUtils.findParentFrameForDialog(this);
    CommonMods.FixedPlan plan = CommonMods.planFixed(tableFixMods.model, mod);
    switch (plan.action) {
      case CONFLICT:
        JOptionPane.showMessageDialog(parent, String.format("Cannot add %s: these sites already have a fixed modification:\n%s\n"
                + "Set them to 0 or disable them first, then add %s again.", mod.name,
            plan.conflicts.stream().map(m -> "    " + m.sites + ": " + CommonMods.formatMass(m.massDelta)).collect(Collectors.joining("\n")),
            mod.name), title, JOptionPane.WARNING_MESSAGE);
        return;
      case ALREADY_SET:
        JOptionPane.showMessageDialog(parent, String.format("%s is already set (%s).", mod.name, mod.definition()), title,
            JOptionPane.INFORMATION_MESSAGE);
        return;
      default:
        CommonMods.setFixed(tableFixMods.model, mod);
    }
  }

  private void resetVarMods() {
    stopJTableEditing(tableVarMods);
    List<Mod> lost = CommonMods.variableModsLostOnReset(tableVarMods.model);
    List<Mod> disabled = CommonMods.variableModsDisabledOnReset(tableVarMods.model);
    if (!lost.isEmpty() || !disabled.isEmpty()) {
      StringBuilder msg = new StringBuilder("Reset the variable modifications to the defaults?");
      if (!lost.isEmpty()) {
        msg.append("\nThis removes:\n").append(lost.stream().map(m -> "    " + CommonMods.describe(m)).collect(Collectors.joining("\n")));
      }
      if (!disabled.isEmpty()) {
        msg.append("\nThis disables:\n").append(disabled.stream().map(m -> "    " + CommonMods.describe(m)).collect(Collectors.joining("\n")));
      }
      if (JOptionPane.showConfirmDialog(SwingUtils.findParentFrameForDialog(this), msg.toString(), "Reset variable modifications",
          JOptionPane.OK_CANCEL_OPTION) != JOptionPane.OK_OPTION) {
        return;
      }
    }
    CommonMods.resetVariable(tableVarMods.model);
  }

  private void resetFixedMods() {
    stopJTableEditing(tableFixMods);
    List<Mod> lost = CommonMods.fixedModsLostOnReset(tableFixMods.model);
    if (!lost.isEmpty() && JOptionPane.showConfirmDialog(SwingUtils.findParentFrameForDialog(this),
        "Reset the fixed modifications to the defaults? This removes:\n"
            + lost.stream().map(m -> "    " + m.sites + ": " + CommonMods.formatMass(m.massDelta)).collect(Collectors.joining("\n")),
        "Reset fixed modifications", JOptionPane.OK_CANCEL_OPTION) != JOptionPane.OK_OPTION) {
      return;
    }
    CommonMods.resetFixed(tableFixMods.model);
  }

  /** Select a row of a mods table and scroll it into view, to show what was added */
  private static void selectModsRow(JTable table, int row) {
    if (row < 0 || row >= table.getRowCount()) {
      return;
    }
    table.setRowSelectionInterval(row, row);
    table.scrollRectToVisible(table.getCellRect(row, 0, true));
  }

  /**
   * The Advanced options card, in two columns: spectral processing and peak matching (advanced) in one grid at the
   * left; mass offsets and labile modifications, open search and output in one grid at the right.
   */
  private JPanel createPanelAdvancedOptions() {
    final Card card = new Card("Advanced options");

    final FormGroup right = new FormGroup("Mass offsets and labile modifications", 2);
    addMassOffsets(right);
    final FormGroup left = new FormGroup("Spectral processing", 2);
    addSpectralProcessing(left);
    right.para().span(new GroupHeader("Open search"));
    addOpenSearch(right);
    right.para().span(new GroupHeader("Output"));
    addOutput(right);
    left.para().span(new GroupHeader("Peak matching (advanced)"));
    addPeakMatchAdvanced(left);
    card.add(FormLayouts.columns(left, right));
    if (Features.EXTENDED_AMINO_ACIDS) {
      // Not built at all without them: a hidden field would still load msfragger.extended_amino_acids from a workflow.
      card.add(createPanelExtendedAAs());
    }

    return card;
  }

  private void addMassOffsets(FormGroup g) {
    massOffsetsField = new MassOffsetsField();
    FormEntry feOffsets = mu.feb(MsfraggerParams.PROP_mass_offsets_detailed, massOffsetsField).create();

    JButton btnEdit = new JButton("Edit mass offsets...");
    btnEdit.setToolTipText(SwingUtils.makeHtml("Open the mass offset table: add (including common offsets), paste, or remove offsets,\n"
        + "and set their sites and ions."));
    btnEdit.addActionListener(this::actionBtnEditDetailedOffsets);
    JButton btnLoad = new JButton("Load...");
    btnLoad.setToolTipText(SwingUtils.makeHtml("Load mass offsets from a file (.tsv or .csv table, or a .txt list of masses)\n"
        + "and review them in the mass offset table."));
    btnLoad.addActionListener(this::actionBtnLoadDetailedOffsets);
    JButton btnSave = new JButton("Save...");
    btnSave.setToolTipText(SwingUtils.makeHtml("Save the mass offsets to a .tsv or .csv file, e.g. to edit them in a spreadsheet\n"
        + "or use them in other workflows."));
    btnSave.addActionListener(this::actionBtnSaveDetailedOffsets);
    JButton btnClear = new JButton("Clear");
    btnClear.setToolTipText("Remove all mass offsets (only unmodified peptides, or any delta mass in an open search, are searched)");
    btnClear.addActionListener(this::actionBtnClearOffsets);
    JButton btnHelp = GlycanEditorUi.helpButton("How mass offsets work, with examples of sites and sequons",
        MassOffsetsEditorDialog.HELP_TITLE, MassOffsetsEditorDialog.HELP);

    uiCheckAdjustOffsets = UiUtils.createUiCheck("Adjust offset masses for fixed modifications", true);
    FormEntry feAdjust = mu.feb(LegacyMassOffsets.PROP_ADJUST, uiCheckAdjustOffsets)
        .tooltip(MassOffsetsEditorDialog.TOOLTIP_ADJUST).create();

    final UiSpinnerDouble uiSpinnerMinInt = num(UiSpinnerDouble.builder(0, 0, 1, 0.1).setFormat("#.##")
        .setCols(5).create());
    FormEntry feOxoniumIonMinimumIntensity = mu.feb(uiSpinnerMinInt)
        .name(MsfraggerParams.PROP_diagnostic_intensity_filter)
        .label("Diagnostic ion minimum intensity")
        .tooltip("For offsets with diagnostic ions: a spectrum is only searched for such an offset if the summed\n"
            + "intensity of the offset's diagnostic ions is at least this fraction of the base peak (e.g. 0.1 = 10%).\n"
            + "The diagnostic ions are then also removed from the spectrum before matching.\n"
            + "0: diagnostic ions are not used, and every spectrum is searched for every offset.\n"
            + "Offsets without diagnostic ions are always searched.")
        .create();

    final UiSpinnerInt uiSpinnerMinSeqMatches = num(new UiSpinnerInt(2, 0, 1000, 1, 4));
    FormEntry feMinSeqMatches = mu.feb(MsfraggerParams.PROP_min_sequence_matches, uiSpinnerMinSeqMatches)
        .label("Min sequence-specific ions")
        .tooltip("For offsets with peptide remainders (Y ions): the minimum number of fragment ions other than Y ions\n"
            + "(e.g. b and y ions) a match needs, so that Y ions alone cannot make a match. Default: 2.")
        .create();

    uiTextLabileIonSeries = numberWide(new UiText(10));
    uiTextLabileIonSeries.setText("b,y");
    FormEntry feLabileIonSeries = mu.feb(MsfraggerParams.PROP_labile_fragment_ion_series, uiTextLabileIonSeries)
        .label("Labile fragment ion series")
        .tooltip("For labile offsets (with diagnostic or remainder ions): the fragment ion types that lose the modification.\n"
            + "For these, fragments containing the site are matched with the offset's fragment remainders (or, with no\n"
            + "remainders other than 0, without the modification) instead of with the full offset mass. Other ion types\n"
            + "in the 'Fragment ion series' keep the full modification.\n"
            + "<b>Use spaces, commas or semicolons as delimiters</b>, e.g. \"b,y\". MSFragger supports \"a,b,c,x,y,z\".\n"
            + "Typically \"b,y\" for HCD/CID. With ETD/ECD, where c and z ions keep labile modifications, leave c and z out;\n"
            + "add them only for very high supplemental activation (e.g. EThcD). Other types for UVPD, EID, etc.")
        .create();

    labelOffsetsWarnings = GlycanEditorUi.hint("");

    g.span(new Note("Mass shifts searched besides unmodified peptides (glycans, mods too large or labile for variable "
        + "mods), with optional sites and diagnostic and remainder ions. Glyco&nbsp;tab glycans appear here.",
        "Precursor mass shifts searched in addition to unmodified peptides, e.g. glycans or other "
        + "modifications too large, varied, or labile for variable modifications. Each offset can be limited to sites (residues, "
        + "termini, or {regex} sequons such as {N[^P][ST]}), and labile modifications can be given their diagnostic ions and "
        + "the parts of the modification left on the peptide and on fragments. Glycan databases loaded on the Glyco tab are "
        + "put here."));
    g.row(btnEdit, btnLoad, btnSave, btnClear, btnHelp);
    g.span(feOffsets.comp);
    g.row(feAdjust.comp);

    JLabel labileHeading = new JLabel("Labile search settings (enabled when an offset has diagnostic or remainder ions)");
    labileHeading.setToolTipText(SwingUtils.makeHtml("MSFragger's labile search mode is set automatically: off if no offset has "
        + "diagnostic or remainder ions,\nlabile if every offset has them, and partial labile if only some do.\n"
        + "These settings are only used, and only enabled, when it is not off."));
    g.unrel().span(labileHeading, false);
    // in a group of their own, so they can be enabled together with the labile search mode; its columns line up with
    // the columns of the group around it
    final FormGroup labile = new FormGroup(2);
    labile.row(feOxoniumIonMinimumIntensity, feMinSeqMatches);
    labile.row(feLabileIonSeries);
    FormGroup.alignLabels(g, labile);
    pLabileParams = labile;
    g.span(pLabileParams);
    g.span(labelOffsetsWarnings);
  }

  /** The search for the mass offsets as entered, with the current fixed modifications and precursor window */
  public MassOffsetSearch getMassOffsetSearch() {
    return MassOffsetSearch.of(massOffsetsField.getOffsets(), uiCheckAdjustOffsets.isSelected(),
        MassOffsetSearch.residueFixedMods(getFixedModsTable()), isOpenSearchForOffsets());
  }

  /**
   * True if the precursor window is an open search as MSFragger defines it for mass offsets (wider than 3 Da or
   * 3000 ppm on either side): the zero offset then carries the delta mass, and non-zero offsets are not allowed.
   */
  public boolean isOpenSearchForOffsets() {
    Object units = uiComboPrecursorTolUnits.getSelectedItem();
    return units != null && LegacyMassOffsets.isOpenSearch(units.toString(),
        Double.toString(uiSpinnerPrecTolLo.getActualValue()), Double.toString(uiSpinnerPrecTolHi.getActualValue()));
  }

  /** The other settings the mass offsets are checked against */
  private MassOffsetsCheck.Context offsetsContext() {
    MassOffsetsCheck.Context c = new MassOffsetsCheck.Context();
    c.fixedMods = MassOffsetSearch.residueFixedMods(getFixedModsTable());
    c.localizeDeltaMass = uiCheckLocalizeDeltaMass.isSelected();
    c.openSearch = isOpenSearchForOffsets();
    Set<String> extended = new HashSet<>();
    if (isUseExtendedAAs()) {
      for (String entry : epExtendedAAs.getNonGhostText().split(",")) {
        String[] parts = entry.split(":");
        if (parts.length >= 2 && !parts[0].trim().isEmpty()) {
          extended.add(parts[0].trim());
        }
      }
    }
    c.extendedAas = extended;
    return c;
  }

  /** Update the summary of the mass offsets, and the notes on how they will be searched */
  private void refreshMassOffsetsSummary() {
    if (massOffsetsField == null || uiCheckAdjustOffsets == null || tableFixMods == null
        || uiCheckLocalizeDeltaMass == null) {
      return;
    }
    List<MassOffsetUtils.MassOffset> offsets = massOffsetsField.getOffsets();
    MassOffsetsCheck.Context ctx = offsetsContext();
    MassOffsetsCheck check = MassOffsetsCheck.run(offsets.stream().map(MassOffsetRow::of).collect(Collectors.toList()),
        uiCheckAdjustOffsets.isSelected(), ctx);
    MassOffsetSearch search = getMassOffsetSearch();
    List<MassOffsetUtils.MassOffset> nonZero = offsets.stream().filter(o -> !o.isZero()).collect(Collectors.toList());
    if (pLabileParams != null) {
      updateEnabledStatus(pLabileParams, search.getLabileMode() != MassOffsetSearch.LabileMode.OFF);
    }

    StringBuilder sb = new StringBuilder();
    if (nonZero.isEmpty()) {
      boolean zeroHasMore = offsets.stream().anyMatch(o -> o.isZero() && (o.hasLabileIons() || !o.allowedResidues.isEmpty()));
      sb.append("<b>No mass offsets</b>: only unmodified peptides are searched (or every delta mass, in an open search).");
      if (zeroHasMore) {
        sb.append(" The zero offset has sites or ions, which apply to delta masses in open searches.");
      }
    } else {
      sb.append("<b>").append(nonZero.size()).append(nonZero.size() == 1 ? " mass offset" : " mass offsets").append("</b>");
      Set<String> sites = nonZero.stream().map(o -> o.allowedResidues).collect(Collectors.toCollection(java.util.LinkedHashSet::new));
      if (sites.size() == 1) {
        String s = sites.iterator().next();
        sb.append(" on ").append(s.isEmpty() ? "any site" : escapeHtml(s));
      } else {
        sb.append(" on ").append(sites.size()).append(" different sites");
      }
      long labile = search.countLabile();
      sb.append(" &middot; labile search: <b>").append(search.getLabileMode().label).append("</b>");
      if (labile > 0 && labile < nonZero.size()) {
        sb.append(" (").append(labile).append(" labile)");
      }
      long adjusted = search.countAdjusted();
      if (adjusted > 0) {
        sb.append(" &middot; ").append(adjusted).append(adjusted == 1 ? " offset" : " offsets").append(" adjusted for fixed modifications");
      }
      StringBuilder preview = new StringBuilder();
      int shown = 0;
      for (MassOffsetUtils.MassOffset o : nonZero) {
        if (shown == 6) {
          break;
        }
        if (preview.length() > 0) {
          preview.append(", ");
        }
        preview.append(MassOffsetUtils.formatMass(o.mass));
        if (sites.size() > 1 && !o.allowedResidues.isEmpty()) {
          preview.append(" (").append(escapeHtml(o.allowedResidues)).append(")");
        }
        shown++;
      }
      if (nonZero.size() > shown) {
        preview.append(", ... and ").append(nonZero.size() - shown).append(" more");
      }
      sb.append("<br/><span style='color:").append(FragPipeTheme.css(FragPipeTheme.secondaryForeground(new Color(0x6B6B6B))))
          .append("'>").append(preview).append("</span>");
    }
    massOffsetsField.setSummary("<html>" + sb + "</html>");

    List<String> notes = new ArrayList<>();
    // an open window with non-zero offsets is fixed outside the offsets editor, so it is described here
    String openSearchError = MassOffsetsCheck.openSearchOffsetsError(ctx.openSearch, offsets);
    if (openSearchError != null) {
      notes.add(warn(openSearchError));
    }
    long errors = check.count(GlycanDefinitionsCheck.Severity.ERROR) - (openSearchError != null ? 1 : 0);
    if (errors > 0) {
      notes.add(warn(errors + (errors == 1 ? " problem" : " problems")
          + " with the offsets (MSFragger may not run): open 'Edit mass offsets' to see and fix " + (errors == 1 ? "it." : "them.")));
    }
    if (search.hasSearchedFragmentRemainders() && !ctx.localizeDeltaMass) {
      notes.add(warn("Fragment remainders other than 0 need 'Localize mass shift (LOS)' (Open search)."));
    }
    if (search.hasUnusedZeroOffsetRules()) {
      notes.add("The zero offset's sites and ions are only used in open searches.");
    }
    final String warnings = notes.isEmpty() ? "" : "<html>" + String.join("<br/>", notes) + "</html>";
    if (!warnings.equals(labelOffsetsWarnings.getText())) {
      labelOffsetsWarnings.setText(warnings);
      FormLayouts.relayout(labelOffsetsWarnings); // the shown warnings can gain or lose a line
    }
    FormLayouts.setShown(labelOffsetsWarnings, !notes.isEmpty());
  }

  private static String warn(String text) {
    return "<span style='color:#C62828'>" + escapeHtml(text) + "</span>";
  }

  private static String escapeHtml(String s) {
    return s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;");
  }

  private JPanel createPanelExtendedAAs() {
    final FormGroup g = new FormGroup("Non-natural Amino Acids");

    // fixed column count so the preferred width doesn't grow with the text and widen the whole panel
    epExtendedAAs = FieldWidth.set(new UiText(20), FieldWidth.FILL);
    epExtendedAAs.setBorder(new LineBorder(FragPipeTheme.inputBorderColor(Color.LIGHT_GRAY), 1));

    String epExtendedAAsToolip = "<html>Define extended (non-canonical) amino acids in the format name:mass, name2:mass2, etc.<br>"
        + "Names must match the FASTA file and may contain only letters, digits, and underscores (no commas or colons).<br>"
        + "Leave blank to disable. When non-blank, extended AA definitions are passed to MSFragger and an edited<br>"
        + "FASTA file (with extended AA names replaced by X) is generated for downstream tools.";
    FormEntry feExtendedAAs = mu.feb(MsfraggerParams.PROP_extended_aas, epExtendedAAs)
            .label("Extended amino acids definition")
            .tooltip(epExtendedAAsToolip).create();

    JButton btnLoadExtAAsFile = new JButton("Load AA Definitions");
    btnLoadExtAAsFile.addActionListener(this::actionBtnLoadExtendedAAFile);
    JButton btnSaveExtAAsFile = new JButton("Save AA Definitions");
    btnSaveExtAAsFile.addActionListener(this::actionButtonSaveExtendedAAs);

    g.row(feExtendedAAs);
    g.row(btnLoadExtAAsFile, btnSaveExtAAsFile);

    return g;
  }

  private void addSpectralProcessing(FormGroup g) {
    FormEntry feMinPeaks = mu.feb(MsfraggerParams.PROP_minimum_peaks, new UiSpinnerInt(15, 0, 1000, 1, 4))
        .label("Min peaks").create();
    FormEntry feUseTopN = mu.feb(MsfraggerParams.PROP_use_topN_peaks, new UiSpinnerInt(150, 0, 1000000, 10, 4)).label("Use top N peaks").create();
    UiSpinnerDouble spinnerMinRatio = new UiSpinnerDouble(0.01, 0, 1, 0.01, 2, new DecimalFormat("0.00"));
    spinnerMinRatio.setColumns(4);
    FormEntry feMinRatio = mu.feb(MsfraggerParams.PROP_minimum_ratio, spinnerMinRatio).label("Min ratio").create();
    UiSpinnerDouble spinnerMinIntensity = new UiSpinnerDouble(0.0, 0, Double.MAX_VALUE, 100.0, 1, new DecimalFormat("0.#"));
    spinnerMinIntensity.setColumns(4);
    FormEntry feMinIntensity = mu.feb(MsfraggerParams.PROP_minimum_absolute_intensity, spinnerMinIntensity)
        .label("Min intensity")
        .tooltip("Filters out all peaks in experimental spectrum with absolute intensity less than this value. 0 disables this filter.")
        .create();
    UiSpinnerDouble uiSpinnerClearRangeMzLo = UiUtils.spinnerDouble(0, 0, 100000, 10)
        .setCols(5).setFormat("#.###").create();
    FormEntry feClearRangeMzLo = mu.feb(PROP_misc_fragger_clear_mz_lo, uiSpinnerClearRangeMzLo)
        .label("Clear m/z range").create();
    UiSpinnerDouble uiSpinnerClearRangeMzHi = UiUtils.spinnerDouble(0, 0, 100000, 10)
        .setCols(5).setFormat("#.###").create();
    FormEntry feClearRangeMzHi = mu.feb(PROP_misc_fragger_clear_mz_hi, uiSpinnerClearRangeMzHi)
        .create();

    uiComboMassMode = new UiCombo(); // UiUtils.createUiCombo(FraggerPrecursorMassMode.values());
    uiComboMassMode.setModel(new DefaultComboBoxModel<>(new String[] {
        FraggerPrecursorMassMode.selected.name(),
        FraggerPrecursorMassMode.isolated.name(),
        FraggerPrecursorMassMode.corrected.name(),
    }));
    uiComboMassMode.addItemListener(TabMsfragger::actionChangeMassMode);
    FormEntry fePrecursorMassMode = mu.feb(MsfraggerParams.PROP_precursor_mass_mode, uiComboMassMode).label("Precursor mass mode")
        .tooltip("<html>Determines which entry from mzML files will be\n"
            + "used as the precursor's mass - 'Selected' or 'Isolated' ion.\n"
            + "'Corrected' performs mono-isotopic mass correction").create();

    FormEntry feRemovePrecPeak = mu.feb(MsfraggerParams.PROP_remove_precursor_peak, UiUtils.createUiCombo(RemovePrecursorPeak.getNames())).
            label("Remove precursor peak")
            .tooltip("Remove with all charge states is for ETD/ECD data and removes M+e peaks in addition to precursor peak")
            .create();
    DecimalFormat df1 = new DecimalFormat("0.#");
    FormEntry fePrecRemoveRangeLo = mu.feb(PROP_misc_fragger_remove_precursor_range_lo,
        UiSpinnerDouble.builder(-1.5, -1000.0, 1000.0, 0.1).setCols(5).setFormat(df1).create())
        .label("removal m/z range").create();
    FormEntry fePrecRemoveRangeHi = mu.feb(PROP_misc_fragger_remove_precursor_range_hi,
        UiSpinnerDouble.builder(+1.5, -1000.0, 1000.0, 0.1).setCols(5).setFormat(df1).create())
        .create();
    FormEntry feIntensityTransform = mu.feb(MsfraggerParams.PROP_intensity_transform, UiUtils.createUiCombo(IntensityTransform.getNames())).label("Intensity transform").create();
    FormEntry feCheckReuseDiaFragmentPeaks = mu.feb(MsfraggerParams.PROP_reuse_dia_fragment_peaks, UiUtils.createUiCheck("Reuse DIA fragment peaks", false)).tooltip("Allow the same peak matches to multiple peptides. For DIA data type only.").create();
    FormEntry feCheckSpectralFiles = mu.feb(MsfraggerParams.PROP_check_spectral_files, UiUtils.createUiCheck("Check spectral files", true)).tooltip("Checking spectral files before searching.").create();
    FormEntry feActivationFilter = mu.feb(MsfraggerParams.PROP_activation_filter, UiUtils.createUiCombo(ACTIVATION_TYPES_UI)).label("Activation type filter")
            .tooltip("Filter to include only scans matching the corresponding activation type.\n" +
                    "NOTE: not all instruments and activation types are supported. Use ETD for EThcd\n" +
                    "or other hybrid data.").create();
    FormEntry feAnalyzerTypes = mu.feb(MsfraggerParams.PROP_analyzer_types, UiUtils.createUiCombo(ANALYZER_TYPES_UI)).label("Analyzer filter")
        .tooltip("Filter to include only scans matching the corresponding analyzer type.\nNOTE: only support mzML and raw format files.").create();
    FormEntry feCheckRequirePrecursor = mu.feb(MsfraggerParams.PROP_require_precursor, UiUtils.createUiCheck("Require precursor", true))
        .tooltip("If required, PSMs with no precursor peaks will be discarded. For DIA data type only.").create();
    FormEntry feCheckCombineMs3 = mu.feb(MsfraggerParams.PROP_combine_ms3, UiUtils.createUiCheck("Combine MS3", false))
        .tooltip("Combine MS2 and MS3 spectra from the same precursor prior to searching.").create();

    g.row(feActivationFilter, feAnalyzerTypes);
    g.row(fePrecursorMassMode, feIntensityTransform);
    g.row(num(feMinPeaks), num(feUseTopN));
    g.row(num(feMinRatio), num(feMinIntensity));
    g.row(num(feClearRangeMzLo), dash(), num(feClearRangeMzHi), FormGroup.NEXT, feCheckReuseDiaFragmentPeaks.comp);
    // the removal combo on a row of its own, so its width sets no column; its range under it
    g.row(feRemovePrecPeak);
    g.row(FormGroup.label(fePrecRemoveRangeLo, "Removal m/z range"), num(fePrecRemoveRangeLo.comp), dash(),
        num(fePrecRemoveRangeHi), FormGroup.NEXT, feCheckCombineMs3.comp);
    g.row(FormGroup.label(feCheckSpectralFiles.comp), feCheckRequirePrecursor.comp);
  }


  /** Peak matching (advanced), in the Spectral processing grid. */
  private void addPeakMatchAdvanced(FormGroup g) {
    FormEntry feMinFragsModeling = mu.feb(MsfraggerParams.PROP_min_fragments_modelling, new UiSpinnerInt(2, 0, 1000, 1, 4)).label("Min frags modeling").create();
    FormEntry feMinMatchedFrags = mu.feb(MsfraggerParams.PROP_min_matched_fragments, new UiSpinnerInt(4, 0, 1000, 1, 4)).label("Min matched frags").create();

    uiTextFragmentIonSeries = numberWide(new UiText(10));
    FormEntry feIonSeries = mu.feb(MsfraggerParams.PROP_fragment_ion_series, uiTextFragmentIonSeries)
        .label("Fragment ion series").tooltip(
            "Which peptide ion series to check against.\n"
                + "<b>Use spaces, commas or semicolons as delimiters</b>, e.g. \"b,y\"\n"
                + "This mostly depends on fragmentation method.\n"
                + "Typically \"b,y\" are used for CID and \"c,z\" for ECD.\n"
                + "MSFragger supports \"a,b,c,x,y,z,b-18,y-18\" ion series.\n"
                + "Y ions (intact peptide + a peptide remainder) are searched for the mass offsets with peptide remainders,\n"
                + "whether or not Y is listed here.\n"
                + "b~ and y~ (b and y ions with a 203.07937 remainder) are not used: give the offsets that fragment remainder instead.\n"
                + "<b>you can define your own in 'Define custom ion series' field</b>.\n"
                + "If you define custom series, you do not need to include the name here.").create();
    uiTextCustomIonSeries = FieldWidth.set(new UiText(10), FieldWidth.FILL);
    String tooltipCustomIonSeriesOriginal = "Custom ion series allow specification of arbitrary mass gains/losses\n"
        + "for N- and C-terminal ions. Separate multiple definitions by commas or semicolons.\n"
        + "<b>Format:</b> name terminus mass-delta\n"
        + "Example definition string:\n"
        + "b* N -17.026548;b0 N -18.010565\n"
        + "This would define two new ion types named <i>b*</i> and <i>b0</i>,\n"
        + "you can name them whatever you fancy. <i>b*</i> is the equivalent of an\n"
        + "N terminal b-ion with ammonia loss, <i>b0</i> is the same with water loss.\n"
        + "After defining the new type, you do not need to put them to the 'Fragment ion series' box.\n";
    FormEntry feCustomSeries = mu.feb(MsfraggerParams.PROP_ion_series_definitions, uiTextCustomIonSeries)
        .label("Add custom ion series").tooltip(tooltipCustomIonSeriesOriginal).create();
    labelCustomIonSeries = feCustomSeries.label();

    FormEntry feTrueTolUnits = mu.feb(MsfraggerParams.PROP_precursor_true_units, UiUtils.createUiCombo(
        MassTolUnits.values())).label("Precursor true tolerance").create();
    UiSpinnerDouble uiSpinnerTrueTol = new UiSpinnerDouble(10, 0, 100000, 5,
        new DecimalFormat("0.###"));
    uiSpinnerTrueTol.setColumns(4);
    FormEntry feTrueTol = mu.feb(MsfraggerParams.PROP_precursor_true_tolerance, uiSpinnerTrueTol)
        .tooltip("True precursor mass tolerance should be set to your instrument's\n"
            + "precursor mass accuracy(window is +/- this value).  This value is used\n"
            + "for tie breaking of results and boosting of unmodified peptides in open\n"
            + "search.").create();

    String tooltipPrecursorCHarge =
        "Assume range of potential precursor charge states.\n" +
            "Only relevant when override_charge is set to 1 or \n" +
            "there is no charge information in scans.";
    FormEntry fePrecursorChargeLo = mu.feb(PROP_misc_fragger_precursor_charge_lo, new UiSpinnerInt(1, 0, 30, 1, 2))
        .tooltip(tooltipPrecursorCHarge).create();
    FormEntry fePrecursorChargeHi = mu.feb(PROP_misc_fragger_precursor_charge_hi, new UiSpinnerInt(4, 0, 30, 1, 2))
        .tooltip(tooltipPrecursorCHarge).create();
    FormEntry feOverrideCharge = mu.feb(MsfraggerParams.PROP_override_charge, new UiCheck("Override charge", null))
        .tooltip("Override charge with precursor charge:\n" +
            "Ignores precursor charge and uses charge state\n" +
            "specified in precursor_charge range.").create();

    final String tooltipPrecursorMz = "Observed precursor m/z range to search (precursor_mz_range).\n"
        + "DDA: spectra whose precursor m/z is outside it are not searched.\n"
        + "DIA and DDA+: isolation windows are narrowed to it.\n"
        + "The low end must be below the high end.";
    FormEntry fePrecursorMzLo = mu.feb(PROP_misc_fragger_precursor_mz_lo,
            new UiSpinnerDouble(300, 0, 10000, 100, new DecimalFormat("0.#")))
        .label("Precursor m/z (Th)").tooltip(tooltipPrecursorMz).create();
    FormEntry fePrecursorMzHi = mu.feb(PROP_misc_fragger_precursor_mz_hi,
            new UiSpinnerDouble(1800, 0, 10000, 100, new DecimalFormat("0.#")))
        .tooltip(tooltipPrecursorMz).create();

    UiCombo uiComboDeisotope = UiUtils.createUiCombo(DEISOTOPE);
    FormEntry feDeisotope = mu.feb(MsfraggerParams.PROP_deisotope, uiComboDeisotope)
        .label("Deisotope").tooltip("Deisotope the MS/MS spectrum before matching. Won't affect the MS spectrum.").create();

    UiCombo uiComboDeneutralloss = UiUtils.createUiCombo(new String[]{"Yes", "No"});
    FormEntry feComboDeneutralloss = mu.feb(MsfraggerParams.PROP_deneutralloss, uiComboDeneutralloss)
        .label("Deneutralloss").tooltip("Deneutralloss the MS/MS spectrum before matching. Won't affect the MS spectrum.").create();

    UiSpinnerInt uiSpinnerMaxFragCharge = new UiSpinnerInt(2, 1, 20, 1, 2);
    FormEntry feMaxFragCharge = mu.feb(MsfraggerParams.PROP_max_fragment_charge, uiSpinnerMaxFragCharge)
        .label("Max fragment charge").tooltip("Enabled only when Deisotope = 0.").create();

    uiComboDeisotope.addItemListener(e -> {
      if (uiComboDeisotope.getSelectedIndex() > 0) {
        uiComboDeneutralloss.setSelectedIndex(0);
        updateEnabledStatus(uiComboDeneutralloss, true);
      } else {
        uiComboDeneutralloss.setSelectedIndex(1);
        updateEnabledStatus(uiComboDeneutralloss, false);
      }
    });

    g.row(num(feMinFragsModeling), num(feMinMatchedFrags));
    g.row(num(feMaxFragCharge), feComboDeneutralloss);
    g.row(feTrueTolUnits, num(feTrueTol), feIonSeries);
    // the Deisotope combo on a row of its own, so its long items set no column
    g.row(feDeisotope);
    g.row(FormGroup.label(labelCustomIonSeries), feCustomSeries.comp);
    // the check box shortened to fit the label column, so its range lines up with the m/z ranges above
    g.row(FormGroup.label(feOverrideCharge.comp), num(fePrecursorChargeLo), dash(), num(fePrecursorChargeHi));
    g.row(num(fePrecursorMzLo), dash(), num(fePrecursorMzHi));
  }

  /** Output, in the mass offsets grid. */
  private void addOutput(FormGroup g) {
    uiSpinnerOutputReportTopNDda = new UiSpinnerInt(1, 1, 10000, 1, 4);
    uiSpinnerOutputReportTopNDia1 = new UiSpinnerInt(5, 1, 10000, 1, 4);
    uiSpinnerOutputReportTopNDdaPlus = new UiSpinnerInt(5, 1, 7, 1, 4);

    FormEntry feReportTopNDda = mu.feb(MsfraggerParams.PROP_output_report_topN, uiSpinnerOutputReportTopNDda)
        .label("Report top N for DDA")
        .tooltip("Report top N PSMs per input spectrum for DDA data.").create();

    FormEntry feReportTopNDia1 = mu.feb(MsfraggerParams.PROP_output_report_topN_dia1, uiSpinnerOutputReportTopNDia1)
        .label("Report top N for DIA")
        .tooltip("Report top N PSMs per input spectrum for DIA, DIA-Lib, and GPF-DIA data type.").create();

    FormEntry feReportTopNDdaPlus = mu.feb(MsfraggerParams.PROP_output_report_topN_dda_plus, uiSpinnerOutputReportTopNDdaPlus)
        .label("Report top N for DDA+")
        .tooltip("Report top N PSMs per input spectrum for DDA+ data type.").create();

    UiSpinnerDouble uiSpinnerOutputMaxExpect = new UiSpinnerDouble(50, 0, Double.MAX_VALUE, 1,
        new DecimalFormat("0.#"));
    uiSpinnerOutputMaxExpect.setColumns(4);
    FormEntry feOutputMaxExpect = mu.feb(MsfraggerParams.PROP_output_max_expect, uiSpinnerOutputMaxExpect).label("Output max expect")
        .tooltip("Suppresses reporting of PSM if top hit has<br> expectation greater than this threshold").create();


    uiComboOutputType = UiUtils.createUiCombo(FraggerOutputType.values());
    FormEntry feOutputType = mu.feb(MsfraggerParams.PROP_output_format, uiComboOutputType).label("Output format")
        .tooltip("How the search results are to be reported.\n" +
            "Downstream tools only support pepXML format.\n\n" +
            "Use PIN if you want to process the result results with Percolator by yourself.\n" +
            "Use TSV (tab delimited file) if you want to process \n" +
            "search results yourself for easier import into other software.").create();

    FormEntry feReportAltProts = mu.feb(MsfraggerParams.PROP_report_alternative_proteins, new UiCheck("Report alternative proteins", null, false)).create();

    uiCheckWriteCalibratedMzml = UiUtils.createUiCheck("Write calibrated mzML", false);
    FormEntry feCheckWriteCalibratedMzml = mu.feb(MsfraggerParams.PROP_write_calibrated_mzml, uiCheckWriteCalibratedMzml).create();

    g.row(num(feReportTopNDda), feOutputType);
    g.row(num(feReportTopNDdaPlus), num(feOutputMaxExpect));
    g.row(num(feReportTopNDia1));
    g.row(feReportAltProts.comp, FormGroup.NEXT, feCheckWriteCalibratedMzml.comp);
  }

  /** Open search, in the mass offsets grid. */
  private void addOpenSearch(FormGroup g) {
    FormEntry feTrackZeroTopN = mu.feb(MsfraggerParams.PROP_track_zero_topN,
        new UiSpinnerInt(0, 0, 1000, 5, 5)).label("Track zero top N").create();
    UiSpinnerDouble spinnerZeroBinAcceptExpect = new UiSpinnerDouble(0, 0, Double.MAX_VALUE, 0.1, 5,
        new DecimalFormat("0.##########"));
    spinnerZeroBinAcceptExpect.setColumns(5);
    FormEntry feZeroBinAcceptExpect = mu.feb(MsfraggerParams.PROP_zero_bin_accept_expect, spinnerZeroBinAcceptExpect)
        .label("Zero bin accept expect").create();
    UiSpinnerDouble spinnerZeroBinMultExpect = new UiSpinnerDouble(1, 0, 1, 0.05, 5,
        new DecimalFormat("0.##########"));
    spinnerZeroBinMultExpect.setColumns(5);
    FormEntry feZeroBinMultExpect = mu.feb(MsfraggerParams.PROP_zero_bin_mult_expect, spinnerZeroBinMultExpect)
        .label("Zero bin multiply expect").create();
    uiComboMassDiffToVariableMod = UiUtils.createUiCombo(MASS_DIFF_TO_VAR_MOD);
    FormEntry feComboMassDiffToVariableMod = mu.feb(MsfraggerParams.PROP_mass_diff_to_variable_mod, uiComboMassDiffToVariableMod)
        .label("Report mass shift as a variable mod")
            .tooltip("Places/replaces delta mass with an assigned (variable) mod.\n" +
                    "*No*: off (default)\n" +
                    "*Yes, keep delta mass*: Adds a variable modification, but does NOT change the delta mass\n" +
                    "Allows differential modeling of delta masses in PeptideProphet (extended mass model)\n" +
                    "MSFragger param value 2\n" +
                    "*Yes, remove delta mass*: Adds variable mod and changes delta mass to near 0\n" +
                    "PeptideProphet accmass modeling only (no modeling by delta mass)\n" +
                    "MSFragger param value 1\n" +
                    "With either Yes, IonQuant can quantify the mass shift as a modification,\n" +
                    "and PTM-Shepherd needs Localize mass shift (LOS) checked")
            .create();

    // room for "(-0.00001,0.00001)", which built-in workflows set
    UiText uiTextShiftedIonsExclusion = FieldWidth.setChars(new UiText(), 16);
    uiTextShiftedIonsExclusion.setDocument(DocumentFilters.getFilter("[A-Za-z]"));
    uiTextShiftedIonsExclusion.setText("(-1.5,3.5)");
    FormEntry feShiftedIonsExclusion = mu.feb(MsfraggerParams.PROP_delta_mass_exclude_ranges,
        uiTextShiftedIonsExclusion).label("Delta mass exclude range")
        .tooltip("<html>Range expressed like: (-1.5,3.5)").create();

    uiCheckLocalizeDeltaMass = new UiCheck("Localize mass shift (LOS)", null, false);
    FormEntry feLocalizeDeltaMass = mu.feb(MsfraggerParams.PROP_localize_delta_mass,
        uiCheckLocalizeDeltaMass)
        .tooltip("<html>Use additional shifted ion series when matching fragments.\n"
            + "Shifted ion series are the same as regular b/y ions,\n"
            + "but with the addition of the mass shift of the precursor.\n"
            + "Regular ion series will still be used.\n"
            + "This option is <b>incompatible</b> with database splitting.").create();

    // the combo and LOS share one cell, so the combo widens no column
    g.row(feComboMassDiffToVariableMod, feLocalizeDeltaMass.comp);
    g.gapBefore(feLocalizeDeltaMass.comp, "para");
    g.row(num(feTrackZeroTopN), feShiftedIonsExclusion);
    g.row(num(feZeroBinAcceptExpect), num(feZeroBinMultExpect));
  }

  public static void setJTableColSize(JTable table, int colIndex, int minW, int maxW, int prefW) {
    table.getColumnModel().getColumn(colIndex).setMinWidth(minW);
    table.getColumnModel().getColumn(colIndex).setMaxWidth(maxW);
    table.getColumnModel().getColumn(colIndex).setPreferredWidth(prefW);
  }

  private void updateRowHeights(JTable table) {
    for (int row = 0; row < table.getRowCount(); row++) {
      int rowHeight = table.getRowHeight();

      for (int column = 0; column < table.getColumnCount(); column++) {
        Component comp = table.prepareRenderer(table.getCellRenderer(row, column), row, column);
        rowHeight = Math.max(rowHeight, comp.getPreferredSize().height);
      }

      table.setRowHeight(row, rowHeight);
    }
  }

  private void formFrom(MsfraggerParams params) {
    Map<String, String> map = confToUiMap(params);
    // the params' mass offset settings, as the detailed offsets MSFragger searches with them
    LegacyMassOffsets.Result offsets = LegacyMassOffsets.fromParams(params);
    map.put(MsfraggerParams.PROP_mass_offsets_detailed, MassOffsetUtils.toListString(offsets.offsets));
    map.put(LegacyMassOffsets.PROP_ADJUST, Boolean.toString(
        !MassOffsetSearch.anyAdjusted(offsets.offsets, MassOffsetSearch.residueFixedMods(params.getFixedMods()))));
    Map<String, String> prependedMap = MapUtils.remapKeys(map, k -> StringUtils.prependOnce(k, TAB_PREFIX));
    Map<String, String> translatedMap = FragpipeCacheUtils.translateValuesToUi(prependedMap);
    formFrom(translatedMap);
    tableVarMods.setData(params.getVariableMods());
    tableFixMods.setData(params.getFixedMods());
    updateRowHeights(tableVarMods);
    setJTableColSize(tableVarMods, 0, 20, 150, 50);
    updateRowHeights(tableFixMods);
    setJTableColSize(tableFixMods, 0, 20, 150, 50);
  }

  private MsfraggerParams formCollect() {
    Map<String, String> map = formToMap();

    // ram and threads parameters have been moved to Workflow tab, need to re-inject them when saving fragger params
    TabWorkflow tabWorkflow = Fragpipe.getStickyStrict(TabWorkflow.class);
    map.put(MsfraggerParams.PROP_num_threads, itos(tabWorkflow.getThreads()));

    MsfraggerParams params = paramsFromMap(map);

    // before collecting mods, make sure that no table cell editor is open
    stopJTableEditing(tableFixMods);
    stopJTableEditing(tableVarMods);

    List<Mod> modsVar = formToMap(tableVarMods.model);
    params.setVariableMods(modsVar);
    List<Mod> modsFix = formToMap(tableFixMods.model);
    params.setFixedMods(modsFix);

    // the offsets as MSFragger searches them (adjusted for fixed mods)
    MassOffsetSearch.of(massOffsetsField.getOffsets(), uiCheckAdjustOffsets.isSelected(), MassOffsetSearch.residueFixedMods(modsFix),
        isOpenSearchForOffsets()).applyTo(params);

    return params;
  }

  private boolean stopJTableEditing(JTable t) {
    TableCellEditor editor = t.getCellEditor();
    if (editor == null) {
      log.debug("cell editor was null");
      return true;
    }
    log.debug("cell editor existed, trying to close");
    return editor.stopCellEditing();
  }

  private List<Mod> formToMap(ModsTableModel model) {
    return model.getModifications();
  }

  private void formFrom(Map<String, String> map) {
    log.debug("SwingUtils.valuesSet(this, map) is being called from formFrom(Map<String, String> map)");
    SwingUtils.valuesSet(this, map);
  }

  private Map<String, String> formToMap() {
    Map<String, String> map = SwingUtils.valuesGet(this, null);
    HashMap<String, String> m = new HashMap<>();
    map.forEach((k, v) -> m.put(StringUtils.stripLeading(k, TAB_PREFIX), v));
    return m;
  }

  public MsfraggerParams getParams() {
    return formCollect();
  }

  public Set<Float> getVarModMassSet() {
    List<Mod> modsVar = formToMap(tableVarMods.model);
    Set<Float> modMassSet = new TreeSet<>();
    for (Mod mod : modsVar) {
      if (mod != null && mod.isEnabled && mod.sites != null && !mod.sites.trim().isEmpty() && Math.abs(mod.massDelta) > 0.01) {
        modMassSet.add(mod.massDelta);
      }
    }
    return modMassSet;
  }

  /** The masses of the non-zero mass offsets, as searched (adjusted for fixed modifications) */
  public Set<Float> getMassOffsetSet() {
    return getMassOffsetSearch().nonZeroMasses();
  }

  /** The masses of the extended amino acids MSFragger searches: none without them ({@link #isUseExtendedAAs()}). */
  public Set<Float> getExtendedAAMassSet() {
    Set<Float> outputSet = new TreeSet<>();
    if (!isUseExtendedAAs()) {
      return outputSet;
    }
    String extAAstr = epExtendedAAs.getNonGhostText().trim();
    if (extAAstr.isEmpty()) {
      return outputSet;
    }
    String[] entries = extAAstr.split(",\\s*");
    for (String entry : entries) {
      String[] parts = entry.split(":");
      if (parts.length >= 2) {
        try {
          float mass = Float.parseFloat(parts[1].trim());
          if (Math.abs(mass) > 0.01f) {
            outputSet.add(mass);
          }
        } catch (NumberFormatException e) {
          // skip invalid entries
        }
      }
    }
    return outputSet;
  }

  /** The mass offsets as entered (copies; always with a zero offset) */
  public List<MassOffsetUtils.MassOffset> getMassOffsetList() {
    return massOffsetsField.getOffsets();
  }

  /** Replace the mass offsets (a zero offset is added if there is none) */
  public void setMassOffsetList(List<MassOffsetUtils.MassOffset> offsets) {
    massOffsetsField.setOffsets(offsets);
  }

  /** Remove all mass offsets but zero */
  public void clearMassOffsets() {
    massOffsetsField.setOffsets(new ArrayList<>());
  }


  /**
   * Converts textual representations of all fields in the form to stadard {@link MsfraggerParams}.
   */
  private MsfraggerParams paramsFromMap(Map<String, String> map) {
    MsfraggerParams p = new MsfraggerParams();
    final double[] precursorRemoveRange = new double[2];
    final double[] clearMzRange = new double[2];
    // MSFragger's own default, kept for a map without the keys
    final double[] precursorMzRange = {300, 1800};
    final int[] precursorChargeRange = new int[2];

    for (Entry<String, String> e : map.entrySet()) {
      final String k = e.getKey();
      final String v = e.getValue();
      if (MsfraggerParams.PROP_NAMES_SET.contains(k)) {
        // known property
        Function<String, String> converter = CONVERT_TO_FILE.getOrDefault(k, s -> s);
        String converted = converter.apply(v);

        if (MsfraggerParams.PROP_fragment_ion_series.equals(k) && StringUtils.isNullOrWhitespace(converted)) {
          // don't set ion series to be used in the fragger config file if the string is emtpty
          continue;
        }
        if (MsfraggerParams.PROP_labile_fragment_ion_series.equals(k) && StringUtils.isNullOrWhitespace(converted)) {
            // don't set ion series to be used in the fragger config file if the string is emtpty
            continue;
        }
        p.getProps().setProp(k, converted);

      } else {
        // unknown prop, it better should be from the "misc" category we added in this panel
        if (PROPS_MISC_NAMES.contains(k) || k.startsWith("misc.")) {
          log.trace("Found misc option: {}={}", k, v);

          switch (k) {
            case PROP_misc_fragger_remove_precursor_range_lo:
              precursorRemoveRange[0] = Double.parseDouble(v);
              break;
            case PROP_misc_fragger_remove_precursor_range_hi:
              precursorRemoveRange[1] = Double.parseDouble(v);
              break;
            case PROP_misc_fragger_clear_mz_lo:
              clearMzRange[0] = Double.parseDouble(v);
              break;
            case PROP_misc_fragger_clear_mz_hi:
              clearMzRange[1] = Double.parseDouble(v);
              break;
            case PROP_misc_fragger_precursor_mz_lo:
              precursorMzRange[0] = Double.parseDouble(v);
              break;
            case PROP_misc_fragger_precursor_mz_hi:
              precursorMzRange[1] = Double.parseDouble(v);
              break;
            case PROP_misc_fragger_precursor_charge_lo:
              precursorChargeRange[0] = Integer.parseInt(v);
              break;
            case PROP_misc_fragger_precursor_charge_hi:
              precursorChargeRange[1] = Integer.parseInt(v);
              break;
          }

        } else {
          // we don't know what this option is, someone probably forgot to add it to the list of
          // known ones
          log.debug("Unknown prop name in fragger panel: [{}] with value [{}]", k, v);
        }
      }
    }
    p.setClearMzRange(clearMzRange);
    p.setPrecursorMzRange(precursorMzRange);
    p.setPrecursorCharge(precursorChargeRange);
    p.setRemovePrecursorRange(precursorRemoveRange);

    FraggerOutputType outType = p.getOutputFormat();
    if (outType == null) {
      throw new IllegalStateException("FraggerOutputType was not set by the point where we needed to provide the output extension.");
    }

    return p;
  }

  private Map<String, String> confToUiMap(MsfraggerParams params) {
    HashMap<String, String> map = new HashMap<>();
    for (Entry<String, Prop> e : params.getProps().getMap().entrySet()) {
      if (e.getValue().isEnabled) {
        final Function<String, String> converter = CONVERT_TO_GUI.getOrDefault(e.getKey(), Function.identity());
        try {
          String converted = converter.apply(e.getValue().value);
          map.put(e.getKey(), converted);
        } catch (Exception ex) {
          //throw new IllegalStateException(ex);
          log.error("Error converting parameter [{}={}]", e.getKey(), e.getValue().value);
        }
      }
    }

    // special treatment of some fields
    double[] precursorRemoveRange = params.getRemovePrecursorRange();
    double[] clearMzRange = params.getClearMzRange();
    double[] precursorMzRange = params.getPrecursorMzRange();
    int[] precursorCharge = params.getPrecursorCharge();
    DecimalFormat fmt = new DecimalFormat("0.#");
    DecimalFormat fmt2 = new DecimalFormat("0.##");
    map.put(PROP_misc_fragger_clear_mz_lo, fmt.format(clearMzRange[0]));
    map.put(PROP_misc_fragger_clear_mz_hi, fmt.format(clearMzRange[1]));
    map.put(PROP_misc_fragger_precursor_mz_lo, fmt.format(precursorMzRange[0]));
    map.put(PROP_misc_fragger_precursor_mz_hi, fmt.format(precursorMzRange[1]));
    map.put(PROP_misc_fragger_precursor_charge_lo, fmt.format(precursorCharge[0]));
    map.put(PROP_misc_fragger_precursor_charge_hi, fmt.format(precursorCharge[1]));
    map.put(PROP_misc_fragger_remove_precursor_range_lo, fmt2.format(precursorRemoveRange[0]));
    map.put(PROP_misc_fragger_remove_precursor_range_hi, fmt2.format(precursorRemoveRange[1]));

    return map;
  }

  @Subscribe(sticky = true, threadMode = ThreadMode.MAIN_ORDERED)
  public void on(NoteConfigMsfragger m) {
    updateEnabledStatus(this, m.isValid());
  }

  @Subscribe
  public void on(MessageValidityMassCalibration msg) {
    log.debug("Got message 'MessageValidityMassCalibration' reading isValid = {} ", msg.isValid);
    updateEnabledStatus(uiComboMassCalibrate, msg.isValid);
  }

  @Subscribe
  public void on(MessagePrecursorSelectionMode m) {
    log.debug("Received MessagePrecursorSelectionMode [{}]. Doing nothing.", m.mode.name());
  }

  @Subscribe
  public void on(MessageMsfraggerParamsUpdate m) {
    log.debug("Got MessageMsfraggerParamsUpdate, updating TabMsfragger via formFrom(m.params)");
    formFrom(m.params);
  }

  @Subscribe
  public void on(MessageSearchType m) {
    loadDefaults(m.type);
  }

  public boolean isRun() {
    return SwingUtils.isEnabledAndChecked(checkRun) && !isDigestOnly();
  }

  public boolean isChecked() {
    return checkRun.isSelected();
  }

  public boolean isDigestOnly() {
    return checkDigestOnly.isSelected();
  }

  public int getMassCalibration() {
    if (uiComboMassCalibrate.getSelectedIndex() == 0) {
      return 0;
    } else if (uiComboMassCalibrate.getSelectedIndex() == 1) {
      return 1;
    } else if (uiComboMassCalibrate.getSelectedIndex() == 2) {
      return 2;
    } else {
      return 0;
    }
  }

  public boolean isWriteCalMzml() {
    return uiCheckWriteCalibratedMzml.isSelected();
  }

  public void setWriteCalMzml(boolean selected) {
    uiCheckWriteCalibratedMzml.setSelected(selected);
  }

  public int getNumDbSlices() {
    return uiSpinnerDbsplit.getActualValue();
  }

  public void setNumDbSlices(int v) {
    uiSpinnerDbsplit.setValue(v);
  }

  /** The searched mass offsets (including 0) separated by '/', e.g. for PTM-Shepherd */
  public String getMassOffsets() {
    return getMassOffsetSearch().massOffsetsList();
  }

  public String getOutputFileExt() {
    return getOutputType().getExtension();
  }

  public FraggerOutputType getOutputType() {
    String val = uiComboOutputType.getItemAt(uiComboOutputType.getSelectedIndex());
    return FraggerOutputType.valueOf(val);
  }

  public int getOutputReportTopNDda() {
    return uiSpinnerOutputReportTopNDda.getActualValue();
  }

  public int getOutputReportTopNDia1() {
    return uiSpinnerOutputReportTopNDia1.getActualValue();
  }


  public int getOutputReportTopNDdaPlus() {
    return uiSpinnerOutputReportTopNDdaPlus.getActualValue();
  }

  public List<Mod> getVarModsTable() { return formToMap(tableVarMods.model); }

  /**
   * The variable mods table's model, an edit of a cell stopped first, for another panel to add mods to
   * ({@link CommonMods#addVariables}). Must be called on the EDT.
   */
  public ModsTableModel getVarModsModel() {
    stopJTableEditing(tableVarMods);
    return tableVarMods.model;
  }

  public List<Mod> getFixedModsTable() { return formToMap(tableFixMods.model); }

  /**
   * Sets an enabled fixed mod of the given mass on each of the given sites, named as in the fixed mods table
   * (e.g. "K (lysine)"), replacing what those sites had. Must be called on the EDT.
   */
  public void setFixedMod(float massDelta, String... sites) {
    stopJTableEditing(tableFixMods);
    Set<String> sitesToSet = new HashSet<>(Arrays.asList(sites));
    for (int row = 0; row < tableFixMods.model.getRowCount(); row++) {
      if (sitesToSet.contains(tableFixMods.model.getValueAt(row, 1))) {
        tableFixMods.model.setValueAt(true, row, 0);
        tableFixMods.model.setValueAt(massDelta, row, 2);
      }
    }
  }

  /** Disables the variable mods whose mass is within the tolerance of the given mass. Must be called on the EDT. */
  public void disableVarMods(float massDelta, float tolerance) {
    stopJTableEditing(tableVarMods);
    for (int row = 0; row < tableVarMods.model.getRowCount(); row++) {
      Object mass = tableVarMods.model.getValueAt(row, 2);
      if (mass instanceof Number && Math.abs(((Number) mass).floatValue() - massDelta) <= tolerance) {
        tableVarMods.model.setValueAt(false, row, 0);
      }
    }
  }

  /** Load offsets from a file and open them in the editor to review (replacing or adding to the current ones) */
  private void actionBtnLoadDetailedOffsets(ActionEvent event) {
    List<FileFilter> filters = new ArrayList<>();
    filters.add(new FileNameExtensionFilter("Mass offset tables and lists (.tsv, .csv, .txt)", "tsv", "csv", "txt"));
    String loc = Fragpipe.propsVarGet(MassOffsetsEditorDialog.PROP_FILECHOOSER_LAST_PATH);
    if (loc == null) {
      loc = Fragpipe.propsVarGet(PROP_FILECHOOSER_LAST_PATH);
    }
    JFileChooser fc = FileChooserUtils.builder("Load mass offsets")
        .approveButton("Load").mode(FileChooserUtils.FcMode.FILES_ONLY)
        .acceptAll(true).multi(false).filters(filters)
        .paths(Stream.of(loc)).create();
    if (fc.showOpenDialog(SwingUtils.findParentFrameForDialog(this)) != JFileChooser.APPROVE_OPTION) {
      return;
    }
    Path path = fc.getSelectedFile().toPath();
    Fragpipe.propsVarSet(MassOffsetsEditorDialog.PROP_FILECHOOSER_LAST_PATH, path.toString());
    MassOffsetsFile.ReadResult read;
    try {
      read = MassOffsetsFile.read(path);
    } catch (IOException ex) {
      log.error("Could not load mass offsets from file {}", path, ex);
      SwingUtils.showErrorDialog(this, "Could not read " + path + ":\n" + ex.getMessage(), "Load mass offsets");
      return;
    }
    MassOffsetsEditorDialog.Result r = MassOffsetsEditorDialog.editLoaded(this, massOffsetsField.getOffsets(),
        uiCheckAdjustOffsets.isSelected(), offsetsContext(), read, path.getFileName().toString());
    applyEditorResult(r);
  }

  private void actionBtnSaveDetailedOffsets(ActionEvent event) {
    FileNameEndingFilter filter = new FileNameEndingFilter("Mass offset table (.tsv, .csv)", "tsv", "csv");
    Path savePath = TabWorkflow.getSaveFilePath(null, MassOffsetsEditorDialog.PROP_FILECHOOSER_LAST_PATH, filter, ".tsv", false, this);
    if (savePath == null) {
      return;
    }
    try {
      MassOffsetsFile.write(savePath, massOffsetsField.getOffsets());
    } catch (IOException ex) {
      log.error("Could not save mass offsets to file {}", savePath, ex);
      SwingUtils.showErrorDialogWithStacktrace(ex, this);
    }
  }

  private void actionBtnClearOffsets(ActionEvent event) {
    long n = massOffsetsField.getOffsets().stream().filter(o -> !o.isZero()).count();
    if (n > 0 && JOptionPane.showConfirmDialog(SwingUtils.findParentFrameForDialog(this),
        "Remove all " + n + " mass offsets?", "Clear mass offsets", JOptionPane.OK_CANCEL_OPTION) != JOptionPane.OK_OPTION) {
      return;
    }
    clearMassOffsets();
  }

  /** Open the mass offset editor */
  private void actionBtnEditDetailedOffsets(ActionEvent actionEvent) {
    stopJTableEditing(tableFixMods);
    applyEditorResult(MassOffsetsEditorDialog.edit(this, massOffsetsField.getOffsets(), uiCheckAdjustOffsets.isSelected(), offsetsContext()));
  }

  private void applyEditorResult(MassOffsetsEditorDialog.Result r) {
    if (r == null) {
      return;
    }
    uiCheckAdjustOffsets.setSelected(r.adjustForFixedMods);
    massOffsetsField.setOffsets(r.offsets);
  }

    private void loadDefaults(SearchTypeProp type) {
    log.debug("TabMsfragger loadDefaults() called for SearchTypeProp type={}", type.name());
    MsfraggerParams params = new MsfraggerParams();
    params.loadDefaults(type);
    formFrom(params);

    // reset some fields that are not part of Fragger config file
    uiSpinnerDbsplit.setValue(1);
  }

  private void actionBtnLoadExtendedAAFile(ActionEvent event) {
    List<FileFilter> tsvFilters = new ArrayList<>();
    FileFilter filter = new FileNameExtensionFilter("Text files (.tsv or .txt)", "tsv", "txt");
    tsvFilters.add(filter);

    String loc = Fragpipe.propsVarGet(PROP_FILECHOOSER_LAST_PATH);
    JFileChooser fc = FileChooserUtils.builder("Select the Extended AA definitions file to load")
            .approveButton("Select")
            .mode(FileChooserUtils.FcMode.FILES_ONLY)
            .acceptAll(false)
            .multi(false)
            .filters(tsvFilters)
            .paths(Stream.of(loc))
            .create();

    int userSelection = fc.showOpenDialog(SwingUtils.findParentFrameForDialog(this));
    if (JFileChooser.APPROVE_OPTION == userSelection) {
      String selectedPath = fc.getSelectedFile().toString();
      try {
        Fragpipe.propsVarSet(PROP_FILECHOOSER_LAST_PATH, selectedPath);
        String extAAstr = parseExtendedAAsFile(selectedPath);
        epExtendedAAs.setText(extAAstr);
      } catch (IOException ex) {
        log.error("Failed to load AA definitions from file {}", selectedPath);
        SwingUtils.showErrorDialogWithStacktrace(ex, this);
      }
    }
  }

  /**
   * Parse extended AAs from file. File format:
   * # comments
   * name1\tmass1\n
   * name2\tmass2\n
   * ...
   */
  private static String parseExtendedAAsFile(String filePath) throws IOException {
    ArrayList<String> inputs = new ArrayList<>();
    try (BufferedReader in = new BufferedReader(new FileReader(filePath))) {
      String line;
      int lineNumber = 0;
      while ((line = in.readLine()) != null) {
        lineNumber++;
        if (line.isEmpty() || line.startsWith("#")) {
          continue;
        }
        String[] parts = line.split("\t");
        if (parts.length < 2) {
          throw new IOException("Invalid extended AA definition at line " + lineNumber
              + ": expected at least 2 tab-separated columns");
        }
        String name = parts[0].trim();
        String mass = parts[1].trim();
        if (name.isEmpty() || mass.isEmpty()) {
          throw new IOException("Invalid extended AA definition at line " + lineNumber
              + ": name and mass must be non-empty");
        }
        inputs.add(name + ":" + mass);
      }
    }
    return String.join(", ", inputs);
  }

  private void actionButtonSaveExtendedAAs(ActionEvent event) {
    // get file path to save
    FileNameEndingFilter filter = new FileNameEndingFilter("Text files (.tsv)", "tsv");
    Path savePath = TabWorkflow.getSaveFilePath(null, PROP_FILECHOOSER_LAST_PATH, filter, ".tsv", false, this);

    if (savePath == null) {
      // user cancelled action
      return;
    }

    // parse extended AAs string
    String extAAstr = epExtendedAAs.getNonGhostText();
    String[] entries = extAAstr.split(",\\s*");

    // save to file
    try (PrintWriter out = new PrintWriter(savePath.toFile())) {
      out.print("# Name\tMass\n");
      for (String entry : entries) {
        String[] parts = entry.split(":");
        if (parts.length >= 2) {
          out.print(parts[0].trim() + "\t" + parts[1].trim() + "\n");
        }
      }
      if (out.checkError()) {
        throw new IOException("PrintWriter reported a write error for " + savePath);
      }
    } catch (IOException ex) {
      log.error("Could not save extended AAs to file {}", savePath);
      SwingUtils.showErrorDialogWithStacktrace(ex, this);
    }
  }

  /**
   * @return False if user's confirmation was required, but they cancelled the operation. True
   *         otherwise.
   */
  private boolean loadDefaults(final SearchTypeProp type, boolean askConfirmation) {
    if (askConfirmation) {
      int confirmation = JOptionPane.showConfirmDialog(SwingUtils.findParentFrameForDialog(this), "Load " + type + " search default configuration?");
      if (JOptionPane.YES_OPTION != confirmation) {
        return false;
      }
    }
    loadDefaults(type);
    return true;
  }

  private boolean trySelectEnzymeDropdown(String name) {
    try {
      String saveCuts = uiTextCuts.getNonGhostText();
      String saveNouts = uiTextNocuts.getNonGhostText();
      uiComboEnzymes.setSelectedItem(name);
      if (true || "custom".equals(name)) { // remove 'true' to reset specificities to their definitions in our file
        uiTextCuts.setText(saveCuts);
        uiTextNocuts.setText(saveNouts);
      }
      return true;
    } catch (Exception ignored) {
    }
    return false;
  }

  private boolean trySelectEnzymeDropdown2(String name) {
    try {
      String saveCuts = uiTextCuts2.getNonGhostText();
      String saveNouts = uiTextNocuts2.getNonGhostText();
      uiComboEnzymes2.setSelectedItem(name);
      if (true || "custom".equals(name)) { // remove 'true' to reset specificities to their definitions in our file
        uiTextCuts2.setText(saveCuts);
        uiTextNocuts2.setText(saveNouts);
      }
      return true;
    } catch (Exception ignored) {
    }
    return false;
  }

  public String getEnzymeName() {
    return uiTextEnzymeName.getNonGhostText();
  }
  public String getEnzymeCut2() {
    return uiTextCuts2.getNonGhostText();
  }

  /**
   * Format for each enzyme is "NT=[name];CS=[regex]", where regex is the regular expression of the enzyme
   * cleavage rules. Format for regex: (?<=[cut])(?![no cut])
   * @return
   */
  public ArrayList<String> getSDRFenzymes() {
    ArrayList<String> enzymes = new ArrayList<>();
    if (!uiTextCuts.getNonGhostText().isEmpty()) {
      String regex = String.format("(?%s[%s])", uiComboSense.getSelectedItem() == "C" ? "<=" : "=", uiTextCuts.getNonGhostText());
      if (!uiTextNocuts.getNonGhostText().isEmpty()){
        regex += String.format("(?![%s])", uiTextNocuts.getNonGhostText());
      }
      enzymes.add(String.format("NT=%s;CS=%s", SDRFtable.mapEnzymeToSDRF(uiTextEnzymeName.getNonGhostText()), regex));
    }
    if (!uiTextCuts2.getNonGhostText().isEmpty()) {
      String regex = String.format("(?%s[%s])", uiComboSense2.getSelectedItem() == "C" ? "<=" : "=", uiTextCuts2.getNonGhostText());
      if (!uiTextNocuts2.getNonGhostText().isEmpty()){
        regex += String.format("(?![%s])", uiTextNocuts2.getNonGhostText());
      }
      enzymes.add(String.format("NT=%s;CS=%s", SDRFtable.mapEnzymeToSDRF(uiTextEnzymeName2.getNonGhostText()), regex));
    }
    return enzymes;
  }

  /**
   * Get SDRF formatted strings for each modification searched.
   * Format for mods is "NT=[name];MT=[Fixed/Variable];PP=[term];TA=[S,T,Y];MM=[mass]",
   * where name can be anything and term is one of "Anywhere, Protein N-term, Protein C-term, Any N-term, Any C-term"
   * @return
   */
  public ArrayList<String> getSDRFmods() {
    ArrayList<String> mods = new ArrayList<>();
    List<Mod> modsVariable = formToMap(tableVarMods.model);
    List<Mod> modsFixed = formToMap(tableFixMods.model);

    Pattern aaPattern = Pattern.compile("([A-Z])");
    for (Mod mod : modsVariable) {
      if (mod.isEnabled) {
        // find all amino acid sites
        ArrayList<String> sites = new ArrayList<>();
        Matcher aaMatcher = aaPattern.matcher(mod.sites);
        while (aaMatcher.find()) {
          sites.add(aaMatcher.group());
        }
        String terminal = getSDRFvarmodTerm(mod.sites);
        ArrayList<String> sitesWithTermini = updateSitesTerm(terminal, sites);
        String sitesTemp = String.join("", sites);

        String unimodName = SDRFtable.matchUnimod(mod.massDelta, sitesWithTermini);
        String name = getModName(mod.massDelta, mod.sites, unimodName);
        String siteStr = sitesTemp.isEmpty() ? "" : String.format(";TA=%s", sitesTemp);
        String modStr = String.format("NT=%s;MT=Variable;PP=%s%s;MM=%.5f", name, terminal, siteStr, mod.massDelta);
        mods.add(modStr);
      }
    }
    for (Mod mod : modsFixed) {
      if (mod.isEnabled && mod.massDelta != 0.0) {
        // get terminal
        String terminal = getSDRFfixedmodTerm(mod.sites);
        // get amino acid if not terminal
        String sitesStr;
        ArrayList<String> sites = new ArrayList<>();
        if (terminal.matches("Anywhere")) {
          Matcher aaMatcher = aaPattern.matcher(mod.sites);
          while (aaMatcher.find()) {
            sites.add(aaMatcher.group());
          }
          sitesStr = String.format(";TA=%s", String.join("", sites));
        } else {
          sitesStr = "";
        }
        ArrayList<String> sitesWithTermini = updateSitesTerm(terminal, sites);
        String unimodName = SDRFtable.matchUnimod(mod.massDelta, sitesWithTermini);
        String name = getModName(mod.massDelta, mod.sites, unimodName);
        String modStr = String.format("NT=%s;MT=Fixed;PP=%s%s;MM=%.5f", name, terminal, sitesStr, mod.massDelta);
        mods.add(modStr);
      }
    }
    for (MassOffsetUtils.MassOffset offset : getMassOffsetSearch().getSearched()) {
      if (!offset.isZero()) {
        String offsetResidues = OffsetSites.residues(offset.allowedResidues);
        ArrayList<String> sites = Arrays.stream(offsetResidues.split("")).collect(Collectors.toCollection(ArrayList::new));
        String unimodName = SDRFtable.matchUnimod(offset.mass, sites);
        String name = unimodName != null ? unimodName : String.format("offset:%.5f", offset.mass);
        List<String> sequons = OffsetSites.sequons(offset.allowedResidues);
        String glycoSite = sequons.isEmpty() ? "" : "TS=" + sequons.get(0) + ";";
        String modStr = String.format("NT=%s;MT=Variable;PP=%s;TA=%s;%sMM=%.5f", name, "Anywhere", offsetResidues, glycoSite, offset.mass);
        mods.add(modStr);
      }
    }
    return mods;
  }

  /**
   * The mass offsets as searched (adjusted for fixed modifications), as Mod objects with the residues they can be on
   * (every residue for offsets allowed anywhere; for sequons, the residues they can mark).
   */
  public List<Mod> getOffsetsAsMods(){
    ArrayList<Mod> offsetMods = new ArrayList<>();
    for (MassOffsetUtils.MassOffset offset : getMassOffsetSearch().getSearched()) {
      offsetMods.add(new Mod((float) offset.mass, OffsetSites.residues(offset.allowedResidues), true, 1));
    }
    return offsetMods;
  }

  private String getModName(double mass, String sites, String unimodName) {
    if (unimodName == null) {
      // Unimod either not matched or ambiguous: use our generic format
      return String.format("%s:%.0f", sites, mass);
    } else {
      return unimodName;
    }
  }

  private String getSDRFvarmodTerm(String modSites) {
    if (modSites.contains("[")) {
      return "Protein N-term";
    } else if (modSites.contains("]")) {
      return "Protein C-term";
    } else if (modSites.contains("n")) {
      return "Any N-term";
    } else if (modSites.contains("c")) {
      return "Any C-term";
    } else {
      return "Anywhere";
    }
  }

  /**
   * Add terminal site indicators to the sites list for Unimod matching
   * @return
   */
  private ArrayList<String> updateSitesTerm(String terminal, ArrayList<String> sites) {
    ArrayList<String> sitesWithTerm = new ArrayList<>(sites);
    switch (terminal) {
      case "Anywhere":
        return sitesWithTerm;
      case "Protein N-term":
      case "Any N-term":
        sitesWithTerm.add("N-term");
        return sitesWithTerm;
      case "Protein C-term":
      case "Any C-term":
        sitesWithTerm.add("C-term");
        return sitesWithTerm;
    }
    return sitesWithTerm;
  }

  private String getSDRFfixedmodTerm(String modSites) {
    if (modSites.toLowerCase().contains("n-term")) {
      if (modSites.toLowerCase().contains("protein")) {
        return  "Protein N-term";
      } else {
        return "Any N-term";
      }
    } else if (modSites.toLowerCase().contains("c-term")) {
      if (modSites.toLowerCase().contains("protein")) {
        return "Protein C-term";
      } else {
        return "Any C-term";
      }
    } else {
      return "Anywhere";
    }
  }

  public String getPrecTolString(){
    Object unit = uiComboPrecursorTolUnits.getSelectedItem();
    if (unit == null || StringUtils.isNullOrWhitespace((String) unit)) {
      return "";
    }

    double tolerance = uiSpinnerPrecTolHi.getActualValue() - uiSpinnerPrecTolLo.getActualValue();
    if (unit.equals("PPM")) {
      return String.format("%.1f %s", tolerance, unit.toString().toLowerCase());
    } else {
      return String.format("%.2f %s", tolerance, unit);
    }
  }

  /** The search settings an SDRF file records, as the GUI has them now. */
  public SdrfSearch getSdrfSearch() {
    final Object calibration = uiComboMassCalibrate.getSelectedItem();
    return new SdrfSearch(getSDRFenzymes(), getSDRFmods(), getPrecTolString(),
        calibration != null && calibration.equals("Mass calibration, parameter optimization"),
        (String) uiComboFragTolUnits.getSelectedItem(), uiSpinnerFragTol.getActualValue());
  }

  /** The search settings an SDRF file records, read when a run is configured, for the end of the run to write. */
  public static final class SdrfSearch {
    public final ArrayList<String> enzymes;
    public final ArrayList<String> mods;
    public final String precTol;
    private final boolean optimizesParameters;
    private final String fragTolUnit;
    private final double fragTol;

    SdrfSearch(ArrayList<String> enzymes, ArrayList<String> mods, String precTol, boolean optimizesParameters, String fragTolUnit, double fragTol) {
      this.enzymes = enzymes;
      this.mods = mods;
      this.precTol = precTol;
      this.optimizesParameters = optimizesParameters;
      this.fragTolUnit = fragTolUnit;
      this.fragTol = fragTol;
    }

    /** The fragment tolerance: the one MSFragger's parameter optimization found, from the run's log {@code logText}, else the one set. */
    public String prodTolString(String logText) {
      String unit = "";
      double tolerance = -1;
      boolean useTolFromLog = false;

      // if param optimization was enabled, read the optimized fragment tolerance from log
      if (optimizesParameters) {
        Pattern newFragTolPattern = Pattern.compile("New fragment_mass_tolerance = ([0-9\\.]+) ([\\w]+)");
        Matcher matcher = newFragTolPattern.matcher(logText);
        if (matcher.find()) {
          tolerance = Double.parseDouble(matcher.group(1));
          unit = matcher.group(2);
          useTolFromLog = true;
        }
      }

      if (!useTolFromLog) {
        // read original tolerance from MSFragger params
        unit = fragTolUnit;
        if (unit == null || StringUtils.isNullOrWhitespace(unit)) {
          return "";
        }
        tolerance = fragTol;
      }

      if (unit.equals("PPM")) {
        return String.format("%s %s", tolerance, unit.toLowerCase());
      } else {
        return String.format("%.2f %s", tolerance, unit);
      }
    }
  }

  public static Map<String, String> getInstrumentMap(String logText) {
    Map<String, String> out = new HashMap<>();
    // Process line-by-line with a cheap substring pre-filter instead of running the regex against
    // the whole log. The pattern requires " Instrument = ", so a line lacking that substring can
    // never match and is skipped in O(len). This avoids feeding the regex the very long single
    // lines produced by large parameter values (e.g. a big glycan database yields a 680 KB
    // mass_offsets_detailed line); "(.+): Scans .+ ..." backtracks catastrophically (O(len^2)) on
    // such non-matching lines and could take hours. See the CLAUDE.md note on regex-over-log-text.
    for (String line : logText.split("\r?\n", -1)) {
      if (line.indexOf(" Instrument = ") < 0) {
        continue;
      }
      Matcher matcher = pattern.matcher(line);
      if (matcher.find()) {
        out.put(Paths.get(matcher.group(1)).getFileName().toString().trim(), matcher.group(2).trim());
      }
    }
    return out;
  }
}
