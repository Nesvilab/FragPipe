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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.utils.swing.PanelTestSupport.build;
import static org.nesvilab.utils.swing.PanelTestSupport.combo;
import static org.nesvilab.utils.swing.PanelTestSupport.find;
import static org.nesvilab.utils.swing.PanelTestSupport.setSelected;
import static org.nesvilab.utils.swing.PanelTestSupport.settle;

import java.awt.Component;
import java.awt.GraphicsEnvironment;
import java.io.File;
import java.util.Arrays;
import java.util.Map;
import javax.swing.JButton;
import javax.swing.JComponent;
import javax.swing.JFileChooser;
import javax.swing.JLabel;
import javax.swing.filechooser.FileFilter;
import org.jsoup.Jsoup;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * The FragMeta panel's taxonomy file row is greyed unless the database type is one that reads its
 * taxonomy from a table, MGnify or Custom, and stays greyed for UniProt when the card's check box,
 * "Metaproteomics database preparation (FragMeta, beta)", is ticked.
 * The settings the panel no longer offers are gone from what it saves, and the new ones are saved.
 * The tooltips say where an MGnify catalogue's table is, and the Browse button shows tables named .tsv,
 * .txt or .xls.
 */
public class TabDatabaseFragMetaTest {

  private static final String DB_TYPE = "fragmeta.db-type";
  private static final String TAXONOMY_FILE = "fragmeta.custom-taxonomy-file";
  private static final String RUN = "fragmeta.run-fragmeta";
  private static final String DOMINANCE_RATIO = "fragmeta.min-dominance-ratio";

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  @Test
  public void theTaxonomyFileRowFollowsTheDatabaseType() throws Exception {
    TabDatabase tab = build(TabDatabase::new);
    settle(() -> setSelected(tab, RUN, true));

    assertEquals("UniProt", combo(tab, DB_TYPE).getSelectedItem());
    assertRowEnabled(tab, false);

    for (String dbType : Arrays.asList("MGnify", "Custom")) {
      settle(() -> combo(tab, DB_TYPE).setSelectedItem(dbType));
      assertRowEnabled(tab, true);
    }

    settle(() -> combo(tab, DB_TYPE).setSelectedItem("UniProt"));
    assertRowEnabled(tab, false);
  }

  @Test
  public void theRunBoxGreysTheRowAndDoesNotUngreyItForUniProt() throws Exception {
    TabDatabase tab = build(TabDatabase::new);
    settle(() -> combo(tab, DB_TYPE).setSelectedItem("Custom"));
    assertRowEnabled(tab, false); // the FragMeta check box is off by default

    settle(() -> setSelected(tab, RUN, true));
    assertRowEnabled(tab, true);

    settle(() -> combo(tab, DB_TYPE).setSelectedItem("UniProt"));
    settle(() -> setSelected(tab, RUN, false));
    settle(() -> setSelected(tab, RUN, true));
    assertRowEnabled(tab, false);
  }

  @Test
  public void aWorkflowSetsTheDatabaseTypeAndTheFile() throws Exception {
    TabDatabase tab = build(TabDatabase::new);

    settle(() -> SwingUtils.valuesSet(tab, Map.of(RUN, "true", DB_TYPE, "MGnify",
        TAXONOMY_FILE, "/data/genomes-all_metadata.tsv")));

    assertRowEnabled(tab, true);
    assertEquals(1, tab.getFragMetaDbType());
    assertEquals("/data/genomes-all_metadata.tsv", tab.getFragMetaTaxonomyFile());
  }

  @Test
  public void savesTheNewSettingsAndNotTheRemovedOnes() throws Exception {
    TabDatabase tab = build(TabDatabase::new);

    Map<String, String> saved = tab.toMap();

    assertEquals("UniProt", saved.get(DB_TYPE));
    assertEquals("", saved.get(TAXONOMY_FILE));
    assertEquals(0.1, Double.parseDouble(saved.get("fragmeta.min-dominance-ratio")), 0);
    assertEquals(0.1, tab.getFragMetaMinDominanceRatio(), 0);
    for (String removed : Arrays.asList("fragmeta.qvalue", "fragmeta.delta-hyperscore",
        "fragmeta.min-pept-cnt-per-prot", "fragmeta.min-uniq-pept-cnt-per-prot")) {
      assertFalse(removed, saved.containsKey(removed));
    }
  }

  /** A typed ratio finer than the spinner's step reaches FragMeta as the value saved for the run. */
  @Test
  public void passesTheDominanceRatioTheWorkflowSaves() throws Exception {
    TabDatabase tab = build(TabDatabase::new);

    for (String typed : Arrays.asList("0.005", "0.015", "0.025", "0.15", "0.123")) {
      settle(() -> SwingUtils.valuesSet(tab, Map.of(DOMINANCE_RATIO, typed)));

      String saved = tab.toMap().get(DOMINANCE_RATIO);
      assertEquals(typed, Double.parseDouble(saved), tab.getFragMetaMinDominanceRatio(), 0);
    }
  }

  /**
   * Both tooltips give the address of an MGnify catalogue's genomes-all_metadata.tsv. A tooltip is HTML, so
   * its placeholders are entities: written as {@code <environment>}, they would vanish from what is shown.
   */
  @Test
  public void theTooltipsGiveTheMgnifyAddressWithItsPlaceholders() throws Exception {
    TabDatabase tab = build(TabDatabase::new);

    for (String name : Arrays.asList(TAXONOMY_FILE, DB_TYPE)) {
      String tooltip = ((JComponent) find(tab, name)).getToolTipText();
      assertTrue(name + ": " + tooltip, tooltip.contains("https://ftp.ebi.ac.uk/pub/databases/metagenomics/mgnify_genomes/"
          + "&lt;environment&gt;/&lt;version&gt;/genomes-all_metadata.tsv"));
      assertFalse(name + ": " + tooltip, tooltip.contains("<environment>"));
      assertTrue(name + ": " + tooltip, Jsoup.parse(tooltip).text()
          .contains("mgnify_genomes/<environment>/<version>/genomes-all_metadata.tsv"));
      assertTrue(name + ": " + tooltip, tooltip.contains(".tsv, .txt or .xls"));
    }
  }

  /**
   * The chooser the Browse button opens, one for MGnify and Custom, selects a filter that shows a
   * tab-separated taxonomy table named .tsv, .txt or .xls.
   */
  @Test
  public void theBrowseButtonShowsTablesNamedTsvTxtOrXls() {
    JFileChooser fc = TabDatabase.taxonomyFileChooser("");
    FileFilter filter = fc.getFileFilter();
    assertEquals("Taxonomy table (tsv, txt, xls)", filter.getDescription());
    assertTrue(Arrays.asList(fc.getChoosableFileFilters()).contains(filter));

    for (String name : Arrays.asList("a.tsv", "a.txt", "a.xls", "A.XLS", "genomes-all_metadata.tsv")) {
      assertTrue(name, filter.accept(new File(name)));
    }
    for (String name : Arrays.asList("a.csv", "a.xlsx")) {
      assertFalse(name, filter.accept(new File(name)));
    }
  }

  /** The field, its label, and the FragMeta panel's only Browse button, which is the field's. */
  private static void assertRowEnabled(TabDatabase tab, boolean enabled) {
    Component field = find(tab, TAXONOMY_FILE);
    assertEquals("taxonomy file field", enabled, field.isEnabled());
    boolean sawButton = false;
    boolean sawLabel = false;
    for (Component c : PanelTestSupport.descendants(field.getParent())) {
      if (c instanceof JButton && "Browse".equals(((JButton) c).getText())) {
        assertEquals("Browse", enabled, c.isEnabled());
        sawButton = true;
      } else if (c instanceof JLabel && ((JLabel) c).getLabelFor() == field) {
        assertEquals("label", enabled, c.isEnabled());
        sawLabel = true;
      }
    }
    assertTrue("label found", sawLabel);
    assertTrue("Browse button found", sawButton);
  }
}
