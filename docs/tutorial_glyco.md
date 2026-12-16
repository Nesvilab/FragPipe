# Glycoproteomics with FragPipe

FragPipe has several workflows for analyzing LC-MS/MS data of intact glycopeptides: N- and O-glycans,
collisional (CID/HCD), hybrid (EThcD, AI-ETD, etc.), and paired-scan activation, and label-free, TMT, or DIA quantification.
A glyco analysis uses the following tools, each set up on its own tab of FragPipe:

| Step | Tool | FragPipe tab |
|---|---|---|
| Glycan database | Built-in or custom glycan lists, loaded once for all glyco tools | Glyco |
| Search | **MSFragger-Glyco**: identifies each PSM as a peptide sequence plus a glycan mass | MSFragger |
| Validation | **PeptideProphet**, **ProteinProphet**, and **Philosopher**: PSM/protein FDR, filters to confident peptide sequence identifications | Validation |
| Glycan assignment | **GlycoShepherd**: assigns a glycan composition to each glycan mass, with glycan FDR control (not needed if using O-Pair) | Glyco |
| O-glycan localization | **O-Pair**: deconvolutes and localizes O-glycans from electron-based activation MS2 scans | Glyco |
| Glycoform inference | **MBG** (optional): finds additional glycoforms of the identified glycopeptides at the MS1 level | Glyco |
| Quantification | **IonQuant** (label-free), **TMT-Integrator** (TMT), or **FragDIA** (DIA) | Quant |
| Glyco reports | **GlycoReporter**: glycoform, glycosite, glycopeptide, glycoprotein, gene, glycan, and glycan type tables | Special Reports |
| Visualization | **FragViz**: interactive viewer for the results, annotated glycopeptide spectra, and glyco reports | Run, Downstream |

There are several template glyco workflows (described in the [workflows](https://fragpipe.nesvilab.org/docs/tutorial_glyco.html#load-a-glyco-workflow)
section) for a variety of search types and instrument activation methods. This tutorial covers each step of the process starting
from loading raw data to validation, quantitation, and visualization of the results.

Glycoproteomics results can be viewed in **FragViz**, in Skyline, or directly in the result tables (see [Examine the results](https://fragpipe.nesvilab.org/docs/tutorial_glyco.html#examine-the-results) for details).
If glycan composition assignment or O-Pair search have been performed, there will be glyco-specific columns in the psm.tsv, including the
Total Glycan Composition assigned. If only MSFragger search has been done, glycans will only appear as masses
in the Delta Mass column. Make sure you are looking in the right place for the glycans depending on the type of search performed!

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **GlycoShepherd** replaces PTM-Shepherd for glycan composition assignment and FDR. PSMs that fail the glycan FDR are now **removed** from psm.tsv (and kept in a separate unfiltered table), so the results no longer need to be filtered by Glycan q-value. The Glycan Score is now between 0 and 1. See [GlycoShepherd](https://fragpipe.nesvilab.org/docs/tutorial_glyco.html#glycan-composition-assignment-and-fdr-with-glycoshepherd).
> * **Glyco tab**: the glycan residues, modifications, and oxonium ions are now edited in one Glycan Definitions editor, and the new Glycan Types editor sets the categories (Sialylated, Oligomannose, etc.) used in the reports. See [Load Protein and Glycan Databases](https://fragpipe.nesvilab.org/docs/tutorial_glyco.html#load-protein-and-glycan-databases).
> * **MSFragger mass offsets**: each glycan mass offset now carries its own allowed sites, diagnostic (oxonium) ions, Y ions, and fragment remainders. These are set automatically when a glycan database is loaded and can be edited in the new mass offsets editor, and the labile search mode is chosen automatically. They replace the `restrict_deltamass_to`, `Y_type_masses`, `diagnostic_fragments`, `remainder_fragment_masses`, and `labile_search_mode` settings. See [Customize the search settings](https://fragpipe.nesvilab.org/docs/tutorial_glyco.html#customize-the-search-settings).
> * **GlycoReporter** writes glyco-specific quantitative reports for LFQ, TMT, and DIA analyses. See [Glyco reports with GlycoReporter](https://fragpipe.nesvilab.org/docs/tutorial_glyco.html#glyco-reports-with-glycoreporter).
> * **FragViz** replaces the FragPipe-PDV viewer, with a dedicated Glyco tab for browsing the glyco reports. See [Visualizing results in FragViz](https://fragpipe.nesvilab.org/docs/tutorial_glyco.html#visualizing-results-in-fragviz).
> * **Workflows**: all glyco workflows now run GlycoReporter. glyco-N-LFQ has been removed (use glyco-N-HCD, which includes label-free quantification), as has glyco-O-open-Hybrid.

## Example Glycoproteomics Analysis
**For new users, we recommend working through this [example](https://fragpipe.nesvilab.org/docs/tutorial_glyco_example.html), which walks through the complete glyco pipeline for an example dataset.** The rest of this tutorial page describes the parameters and options for glyco workflows in general, and can be referenced while working through the example.

## Open FragPipe
When you launch FragPipe, check on the Config tab that the tools are set up. See [this page](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html) for more help.
Python is not needed for the DDA glycoproteomics workflows. O-Pair requires .NET (see [O-Pair](https://fragpipe.nesvilab.org/docs/tutorial_glyco.html#o-glycan-localization-with-o-pair)).

## Load the data
On the **Workflow** tab, load the data files to analyze (drag and drop or browse).
Assign each file to an experiment (and bioreplicate) so that its results are reported for that sample: quantitative workflows
use these names as the sample names in the quant tables, the glyco reports, and FragViz.
See [this page](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#select-workflow-and-add-spectral-files) for additional
details on how to load and categorize experiment files. For the DIA workflows, set the Data Type of each file as described in the workflow's description.

## Load a Glyco workflow
Select the appropriate glyco workflow from the dropdown menu at the top of the **Workflow** tab. Loading a workflow sets the parameters
of every tab to good base settings for that type of analysis, but individual parameters may need to be
updated for your analysis (described in [this section](https://fragpipe.nesvilab.org/docs/tutorial_glyco.html#customize-the-search-settings)).
**Please note: workflows come with a default set of human glycans. Don't forget to load a glycan database that is appropriate for your analysis!**

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/glyco-workflow-tab.png)

Glyco workflows:

| Workflow | Use for | Glycan assignment / localization | Quant |
|---|---|---|---|
| *glyco-N-HCD* | N-glycopeptides, CID/HCD fragmentation | GlycoShepherd | Label-free (IonQuant) |
| *glyco-N-Hybrid* | N-glycopeptides, hybrid fragmentation (EThcD, AI-ETD, etc.) | GlycoShepherd | Label-free (IonQuant) |
| *glyco-N-TMT* | TMT-labeled N-glycopeptides, CID/HCD fragmentation. Settings are for TMT-11 with a bridge channel, named `pool` in the annotation files. For TMT-10, change **Label type** on the Quant tab; adjust the TMT-Integrator settings for other designs | GlycoShepherd | TMT (TMT-Integrator) |
| *glyco-N-DIA* | N-glycopeptide DIA, using a library from DDA data or direct DIA search | GlycoShepherd | DIA |
| *glyco-N-open-HCD* | Open search (allowing unknown glycan masses) of N-glycopeptides, CID/HCD | GlycoShepherd, **without** FDR filtering, plus MBG | Label-free (IonQuant) |
| *glyco-N-open-Hybrid* | Open search of N-glycopeptides, hybrid fragmentation | GlycoShepherd, **without** FDR filtering, plus MBG | Label-free (IonQuant) |
| *glyco-O-HCD* | O-glycopeptides, CID/HCD fragmentation. Glycans are not localized: a single combined composition is placed on the first allowed site | GlycoShepherd, **without** FDR filtering | Label-free (IonQuant) |
| *glyco-O-Pair* | O-glycopeptides with paired scans (e.g. HCD-pd-EThcD). **Requires paired scan data** | O-Pair | Label-free (IonQuant) |
| *glyco-O-Hybrid* | O-glycopeptides with single hybrid (EThcD) scans | O-Pair (single scan type) | Label-free (IonQuant) |
| *glyco-O-open-HCD* | Open search of O-glycopeptides, CID/HCD. Not localized | GlycoShepherd, **without** FDR filtering, plus MBG | Label-free (IonQuant) |
| *glyco-O-DIA-HCD* | O-glycopeptide DIA with a library from CID/HCD data. Glycans are placed on the first allowed site | GlycoShepherd, **without** FDR filtering | DIA |
| *glyco-O-DIA-OPair* | O-glycopeptide DIA with a site-localized library from paired-scan DDA data | O-Pair | DIA |

Tips for choosing a workflow:

* **Activation type**: use the HCD workflows for CID/HCD data, the Hybrid workflows for EThcD, AI-ETD, and similar, and glyco-O-Pair for paired HCD and ETD/EThcD scans of the same precursor.
* **Mass offset vs. open search**: the standard workflows search the glycans in the glycan database as mass offsets. Use them when the glycans in your sample are known. The open workflows allow any glycan mass and are intended for discovering unexpected glycans. They assign compositions without glycan FDR filtering, so the reported glycans should be verified, for example by a follow-up mass offset search with a glycan database that includes them.
* **Quantification**: all DDA workflows except glyco-N-TMT include label-free quantification. For TMT quantification with other fragmentation types, start from glyco-N-TMT and change the fragmentation settings accordingly.

## Load Protein and Glycan Databases
**Protein Sequence Database**  
The protein sequence database is specified on the **Database** tab. Use the Download or Browse options to choose the appropriate
database for your analysis.
See the [Specifying a protein sequence database](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#specify-a-protein-sequence-database) tutorial for more details.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/glyco-database-tab.png)

**Glycan Database**  
Glycans to search are loaded on the **Glyco** tab, in the **Glycan database options** card at the top. The glycans are loaded to the appropriate parameter locations for MSFragger search (as mass offsets),
GlycoShepherd composition assignment, and O-Pair localization automatically.
**NOTE: glycans vary considerably between organisms and, even in well studied organisms, not all glycans are known. Use the default glycan lists with caution and use your own glycan database if you know the specific glycans you are looking for!**

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/glyco-glyco-tab.png)

**Glycan database to load**: choose a built-in database from the dropdown menu to load it, or choose **Custom** to load your own file. The built-in databases are:

| Database | Glycans |
|---|---|
| Human_N-glycans-Reference-144 | 144 common human N-glycans |
| Human_N-glycans_medium-253 | 253 human N-glycans |
| Human_N-glycans_large-708 | 708 human N-glycans |
| Human_O-glycans-12 | 12 common human O-glycans |
| Human_O-glycans-32 | 32 human O-glycans |
| Mouse_N-glycans-182 | 182 mouse N-glycans |
| Mouse_N-glycans-1670-pGlyco | 1670 mouse N-glycans (from pGlyco) |
| Nglyc309_Byonic | 309 N-glycans (Byonic database) |
| Oglyc78_Byonic | 78 O-glycans (Byonic database) |

A custom glycan database is a list of glycan compositions, one per line, or a table (.tsv or .csv) with a `Composition` column and optionally a `GlyTouCan ID` column.
Byonic, pGlyco, and MetaMorpheus glycan databases are also read, from .txt, .csv, .tsv, .pdb, or .glyc files. If you have a different glycan database format that you would like to be supported, please contact us!  
Composition example: HexNAc(4)Hex(5)NeuAc(2)Fuc(1)  
Byonic example: HexNAc(4)Hex(5)NeuAc(2)Fuc(1) % 2352.8131  
pGlyco example: (N(N(H(A))))  
An example glycan database file is provided [here](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/example_glycan_database.txt) as a template.

Glycans in the database must be made of the residues (monosaccharides) and modifications in the [glycan definitions](https://fragpipe.nesvilab.org/docs/tutorial_glyco.html#glycan-definitions).
If the database uses names that are not defined, FragPipe asks how to add them; glycans with undefined names cannot be loaded.

**Glycan database options**: after choosing a database, the following window is shown to set how the glycans are searched. All settings are optional, and the defaults are appropriate for most analyses.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/glyco-glycan-database-options.png)

1. **Define glycan modifications**: the modifications listed are those in the Modifications table of the glycan definitions, such as phospho, sulfo, and metal or ammonium adducts. To enable one, check the box at left. Modifications can be fixed or variable, and if variable, a maximum number per glycan can be specified. Note that if multiple types of modifications are enabled, combinations of them will be generated.
2. **Glycan combinations and filtering**
   - *Max combinations of glycans*: generates combinations of the loaded glycans, for peptides that may carry more than one glycan (e.g., O-glycopeptides). NOT recommended for N-glycans. Note that the glycans must be labile (have their own ions, below) for peptides with more than one glycan to be found.
   - *Max combinations of glycan mods*: allows up to this many modifications to be combined on a glycan (if modifications are enabled).
   - *Filter glycans by mass*: keeps only glycans (and combinations) within the min and max mass, e.g., to exclude large glycans that are unlikely to be acquired by the mass spectrometer.
3. **Give each glycan offset its sites and ions**: when checked (default), each glycan's MSFragger mass offset is limited to the allowed sites and gets the glycan's diagnostic (oxonium) ions, Y ions, and fragment remainders, for a labile glycan search. When unchecked, the glycans are added as plain mass offsets, allowed anywhere and without ions. Either way, they can be edited afterwards in the [mass offsets editor](https://fragpipe.nesvilab.org/docs/tutorial_glyco.html#customize-the-search-settings) on the MSFragger tab.
   - *N-glycan*: check for N-glycans. Sets the allowed sites to the N-X-S/T sequon, the Y ions to the most common N-glycan Y ions, and the fragment remainder to 203.07937 (one HexNAc). Uncheck for O-glycans and other glycans: the defaults are then sites S and T, no Y ions, and fragment remainder 0 (the glycan is lost completely from b/y ions).
   - *Allowed sites*: residues where the glycans can be attached, e.g. `ST`, or a sequon pattern in braces, such as `{N[^P][ST]}` for N-X-S/T.
   - *Y ions*: Y ions (peptide + part of the glycan) to search in MSFragger. **Most common** uses this many of the most common Y ions, keeping only those each glycan can produce; **All below mass** uses all Y ions each glycan can produce that are lighter than the given mass (large values will generally reduce search speed and sensitivity); **None** searches no Y ions (default for O-glycans). The intact peptide (Y0) is always included when Y ions are used. All Y ions are considered during glycan composition assignment in GlycoShepherd, regardless of this setting.
   - *Fragment remainder mass*: the part of the glycan that remains on b/y fragment ions: 0 (none) and/or 203.07937 (one HexNAc, common for N-glycans).

When the glycans are loaded, the text box next to the dropdown menu reports how many glycans were loaded.
Use **Save Glycan Database...** to save the loaded glycans to a file (as a table, with masses, elemental compositions, and GlyTouCan IDs if you choose, or as a composition list or Byonic database),
and **Clear Loaded Glycans** to clear the glycans from MSFragger, GlycoShepherd, and O-Pair. Click the **?** button for help.

#### Glycan definitions
The glycan definitions specify what the names in glycan compositions mean: residues (monosaccharides) with their masses, glycan modifications, and the oxonium ions each residue produces.
They are shared by MSFragger glyco searches, GlycoShepherd, O-Pair, MBG, GlycoReporter, and Skyline export. Click **Edit Glycan Definitions...** to open the editor, which has a tab for each table.
The editor checks the tables as you edit and lists any problems below the table; hover over a column header for what goes in it.
**Restore Default Glycan Definitions** replaces all three tables with the built-in defaults, and **Open in file manager** opens the folder that holds them (glycan_residues.txt, glycan_mods.txt, and oxonium_ion_list.txt) along with the built-in glycan databases.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/glyco-glycan-definitions.png)

**Residues**: 

1. **Name**: the name of the monosaccharide (whatever it will be called in the glycan database when it is loaded).
2. **Mass (Da)**: the monoisotopic mass of the monosaccharide.
3. **Labile**: check this box if the monosaccharide is expected to dissociate completely from the glycan during collisional activation, and should not be observed on glycan Y ions (e.g., sialic acids).
4. **Alternate names**: other names for the same residue, to allow parsing a variety of glycan database formats. The default residues are supplied with alternate names.
5. **Elemental composition**: the elemental (atomic) composition of the monosaccharide. Used for exporting glycan databases and Skyline documents.
6. **Oxonium ions**: how many oxonium ions are defined for the residue in the Oxonium ions table. Click **Add oxonium ion** to define one for the selected residue.

**Modifications**: glycan modifications (such as phospho, sulfo, acetyl, or adducts like NH4 and Na) are specified in the same way as residues, with the addition of the residue(s) the modification can be placed on (e.g., Phospho on Hex).
These are the modifications shown in the Glycan database options window when a glycan database is loaded.

**Oxonium ions**: small glycan fragment ions (e.g., HexNAc at m/z 204.087) seen in glycopeptide spectra. Each belongs to a residue or modification and is only expected for glycans containing it.
Ions marked **Diagnostic** show that their residue is present and are used as diagnostic ions in MSFragger glyco searches and in GlycoShepherd scoring.

#### Glycan types
GlycoReporter sorts glycans into types, such as Sialylated, Oligomannose, or O-glycan, and FragViz shows them. Click **Edit Glycan Types...** to change the types.
Each glycan takes the **first** type, from the top, whose attachment residues and composition requirements it matches, so more specific types should be listed first.
Composition requirements are written as counts of residues: `Fuc(1+)` is 1 or more Fuc, `Hex(0-3)` is at most 3 Hex, `HexNAc(2)` is exactly 2, `NeuAc+NeuGc(1+)` counts both residues together, and `*(0)` allows nothing else. Leave the requirements empty to allow any composition.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/glyco-glycan-types.png)

## Customize the search settings
Glycoproteomics searches can require changes to parameters depending on the glycans being analyzed and
fragmentation method used, in addition to the typical enzyme digestion/sample prep and instrument parameters
that a standard proteomics search has. The key parameter changes for glyco searches are listed below, but for
a full list/explanation of all parameters, see these pages: [MSFragger](https://github.com/Nesvilab/MSFragger/wiki/Setting-the-Parameters), [Philosopher](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#validation).

**Basic Parameters - MSFragger**  
Set the mass tolerances, enzyme digestion, and variable and fixed modifications to appropriate values for your sample prep/acquisition. See the MSFragger parameter page [here](https://github.com/Nesvilab/MSFragger/wiki/Setting-the-Parameters) for details.

**Key Glyco Parameters - MSFragger**  
The glyco-specific settings are in the **Advanced options** card of the MSFragger tab:

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/glyco-msfragger-advanced-options.png)

1. **Mass offsets (the glycan masses to search)**: all glycan masses to consider in a search are mass offsets, set automatically when a glycan database is loaded on the Glyco tab.
The summary under **Mass offsets and labile modifications** shows how many offsets are searched, on which sites, and the labile search mode. An arbitrary number of mass offsets can be searched, but search speed decreases with the
number of masses used. If more than a few thousand masses are being considered, consider using an open search instead. For open searches, do NOT set any mass offsets.
Click **Edit mass offsets...** to see and edit the offsets in a table, where each row is a glycan mass with its own sites and ions:

   ![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/glyco-mass-offsets-editor.png)

   - *Mass (Da)*: the glycan mass (required). The zero offset (unmodified peptides) is always searched.
   - *Sites*: residues the offset is allowed on, e.g. `ST`, termini, or a sequon pattern such as `{N[^P][ST]}` (N-X-S/T). Add `-` to also allow unlocalized matches. Blank allows the offset anywhere.
   - *Diagnostic ions (m/z)*: oxonium ions of the glycan. With a **Diagnostic ion minimum intensity** above 0, a spectrum is only searched for the offset if the summed intensity of its diagnostic ions reaches that fraction of the base peak.
   - *Peptide remainders (Da)*: the parts of the glycan that can stay on the intact peptide, matched as Y ions (peptide + remainder). Include 0 for the bare peptide (Y0). Y ions are only matched if `Y` is in the **Fragment ion series**.
   - *Fragment remainders (Da)*: the parts of the glycan that stay on fragment ions containing the site, for the ion types in the **Labile fragment ion series** (e.g., 203.07937 for b/y ions that keep one HexNAc). 0 alone means the glycan is lost from fragments entirely.
   
   Use **Add common offset(s)**, **Paste masses...**, and **Set sites and ions...** to add or change many offsets at once, and **Load...**/**Save...** to reuse a set of offsets. The editor checks the table as you edit and explains any problems below it.
   Click the **?** button for a complete description. **Adjust offset masses for fixed modifications**: if a fixed modification is set on a residue an offset can be placed on, the offset masses are the full modification of the unmodified residue and are searched relative to the fixed modification (see the *Searched as* column).
2. **Labile search mode**: set automatically from the offsets: off if no offset has diagnostic or remainder ions, labile if every offset has them, and partial labile if only some do. The labile search settings are only used (and enabled) when it is not off:
   - *Diagnostic ion minimum intensity*: minimum summed intensity of an offset's diagnostic ions, relative to the base peak, for a spectrum to be searched for that offset (e.g., 0.1 = 10%). The diagnostic ions are then also removed from the spectrum before matching. Set to 0 to search every spectrum for every offset.
   - *Min sequence-specific ions*: for offsets with peptide remainders (Y ions), the minimum number of fragment ions other than Y ions (e.g., b and y ions) a match needs, so that Y ions alone cannot make a match. Default: 2.
   - *Labile fragment ion series*: the fragment ion types that lose the glycan (matched with the offset's fragment remainders instead of the full glycan mass). Typically `b,y` for HCD/CID. With ETD/ECD, where c and z ions keep the glycan, leave c and z out; add them only for very high supplemental activation.
3. **Fragment ion series** (under *Peak matching (advanced)*): fragment types of interest should be specified here depending on the activation method and data. Recommendations:  
   *CID/HCD/IRMPD*: b, y, Y (N-glycans) or b, y (O-glycans)  
   *Hybrid (EThcD/etc)*: b, y, c, z, Y  
   *ETD/ECD*: c, z
4. **Localize mass shift (LOS)**: searches for shifted ions (i.e., peptide fragments containing the intact or partial glycan) to localize the glycan. Required for most glyco searches.
5. **Deisotope**: glycopeptides tend to be larger than tryptic peptides, making deisotoping very helpful. Recommended setting 'Yes' for glyco data.

**Validation Parameters - Philosopher**  
The parameters for validation and FDR filtering in Philosopher are generally the same as open/offset searches. NOTE: Percolator can be used for glyco searches but is not recommended. No modeling of probabilities for different glycans is currently done in scoring, potentially resulting in poor FDR control for less common glycans. Use with caution.

Key parameters that may change for Prophets/Philosopher are below (all are set in the glyco workflows):

 - PeptideProphet: the --masswidth parameter must be larger than the largest glycan mass being searched (e.g., --masswidth 4000 is a common setting)
 - PeptideProphet: specify "--glyc" flag for N-glycan searches to use N-X-S/T sequon in modeling
 - ProteinProphet: set --maxppmdiff to a large value (e.g., 2000000) to prevent excluding proteins carrying glycans

## Glycan composition assignment and FDR with GlycoShepherd
MSFragger and Philosopher together report glycopeptides as a peptide sequence and a mass shift, and ensure that
all such peptide-mass shift combinations reported pass the specified FDR levels. However, converting a mass shift
to a specific glycan composition is not always straightforward. **GlycoShepherd** identifies the specific glycan composition
in each glycopeptide-spectrum match and controls the FDR of the identified glycans. It replaces the glycan assignment of PTM-Shepherd used in earlier versions of FragPipe.
GlycoShepherd is set up in the **Glycan composition assignment and FDR (GlycoShepherd)** card of the **Glyco** tab:

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/glyco-glycoshepherd-card.png)

Search tolerances and spectrum processing are taken from the MSFragger settings, and the MS1 feature detection settings from the IonQuant (DDA MS1) panel of the Quant tab.
Precursor isotope errors are chosen automatically from the PSMs of each analysis, so they no longer need to be set.

Parameters:

- **Glycan composition assignment and FDR (GlycoShepherd)**: check the box to run GlycoShepherd.
- **Glycan FDR**: the target FDR for glycan composition assignments (default 0.01, i.e. 1%). Assignments that do not pass are removed from the output tables.
- **Skip FDR Filtering**: report every PSM instead of only the glycan assignments that pass the glycan FDR. This is a reporting choice only: the q-values are the same as in a filtered run, and the Glycan q-value column still shows which assignments would have been kept. Intended for exploratory and open searches (it is checked in the open search, glyco-O-HCD, and glyco-O-DIA-HCD workflows). **Not** intended for quantitative searches, since unfiltered assignments are carried into the quant tables. Leave the Glycan FDR at a filtering value (e.g., 0.01) when using this.
- **N-Glycan mode**: check for N-glycans. Restricts glycan localization to the N-X-S/T sequon. If unchecked, localization is unrestricted.
- **Glycan database**: the glycans to assign, set automatically when a glycan database is loaded at the top of the Glyco tab. If empty, an internal default list is used (N-glycans in N-glycan mode, otherwise a combined N- and O-glycan list).

Advanced parameters (check **Edit advanced parameters** to change them):

- **Reduce glycan database 2nd pass**: GlycoShepherd assigns glycans in two passes. PSMs passing the glycan FDR in the first pass build a library of glycan fragment ion intensities, which rescores all PSMs in the second pass. Checked (default), the second pass searches only the glycans admitted to that library; uncheck to search the full glycan database in the second pass.
- **Skip MS1 scoring**: skip the MS1 (precursor isotope) part of the glycan score, which uses IonQuant to extract precursor features. Faster, but less information is used in scoring.
- **Pre-build MS1 indices**: build the IonQuant MS1 indices for all raw files before glycan assignment begins, instead of when each file is first needed.
- **Print decoy glycans**: by default, if a PSM matches a decoy glycan, the best target glycan is reported in the PSM table with a q-value of 1. Check this box to report the decoy glycan instead (named 'Decoy_[glycan name]'), for diagnostics.
- **Generate debug plots**: write score distribution plots for troubleshooting glycan assignment.
- **Advanced Options**: additional GlycoShepherd parameters, as `param_name=value; param_name2=value2`. Values set here override the settings above and those taken from MSFragger or IonQuant.

**Results**: the assigned glycan is written to the PSM table in the Total Glycan Composition column, with its score in the Glycan Score column (from 0 to 1, higher is better) and q-value in the Glycan q-value column.
For PSMs passing the glycan FDR, the glycan mass is also written to the Assigned Modifications and Modified Peptide columns (at the localized site) and removed from the Delta Mass, so that IonQuant and the other quant tools can quantify each glycopeptide.
**PSMs that do not pass the glycan FDR are removed from psm.tsv.** The complete table, including those PSMs, is saved as `glyco-shepherd-output/<experiment>_unfiltered_psm.tsv` in the output folder (FragViz can show these PSMs, marked, alongside the filtered ones).

## O-Glycan Localization with O-Pair
O-Pair search can deconvolute and localize multiple O-glycans on a peptide using an electron-based activation MS2 scan.
The glyco-O-Pair workflow uses MSFragger to identify the peptide from a collisional activation scan and
O-Pair to localize the glycan(s) using the paired electron-based activation scan of the same precursor. The glyco-O-Hybrid workflow uses the same EThcD (or EAD) scan for both.
O-Pair is set up in the **O-glycan localization (O-Pair)** card of the **Glyco** tab.

Note: O-Pair requires .NET Core 6.0 to be installed on your computer. You can download it from [here](https://dotnet.microsoft.com/en-us/download).

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/glyco-o-pair-card.png)

Parameters:

- Check the box to enable O-Pair search.
- *First activation type (parent scan)*: first scan of the precursor. Usually this is the collisional activation scan, but it does not have to be.
- *Second activation type (child scan)*: second scan of the precursor. Usually this is the electron-based activation scan, but it does not have to be.
- *Single scan type*: check this box if using EThcD data without paired scans. MSFragger search settings need to be adjusted to search EThcD data (as in the glyco-O-Hybrid workflow), and the same scan will be used as its own "pair" for O-Pair localization.
- *Max Glycans*: (**key parameter**) the maximum number of glycans to attempt to localize on a single peptide.
- *Allowed sites*: residues glycans can be localized to. Default: ST.
- *Precursor mass tolerance (PPM)* and *Fragment mass tolerance (PPM)*: MS1 and MS2 tolerances in PPM.
- *Min isotope error* and *Max isotope error*: the range of precursor monoisotopic peak assignment errors allowed.
- *O-Pair database*: the list of glycans to be used for localization. Set automatically when a glycan database is loaded at the top of the Glyco tab.
- *Oxonium filter*: considers only glycans whose residue-specific oxonium ions are found in the spectrum (e.g., glycans containing NeuAc require NeuAc oxonium ions), with *Oxonium min. relative abundance* the minimum intensity of those oxonium ions relative to the base peak.
- *Custom oxonium filtering rules*: (optional) a .tsv file of custom oxonium filtering rules. The default rules are used if none is provided.

## MS1 glycoform inference with MBG
Glycopeptides with the same peptide backbone elute at nearly the same retention time, regardless of their glycan.
**MBG** uses this to find additional glycoforms of the identified glycopeptides at the MS1 level, including glycoforms with no MS2 spectrum or a low-quality one, with FDR control.
The inferred glycoforms are added to psm.tsv (marked as MBG identifications), so they are quantified and included in the glyco reports.
MBG is set up in the **MS1 glycoform inference (MBG)** card of the **Glyco** tab, and is enabled in the open search workflows.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/glyco-mbg-card.png)

Parameters:

- *Max Glycan q-value*: the maximum glycan q-value (from GlycoShepherd) for a glycoPSM to be used as a starting point for glycoform inference.
- *MBG FDR*: the FDR for the inferred glycoforms.
- *Min PSMs* and *Min Glycans*: the minimum number of glycoPSMs, and of glycans, observed at a glycosite to perform glycoform inference at that site.
- *Max inference step*: maximum rounds of inference. If an inferred glycoform is found, inference can continue to further glycoforms from that peak up to this many times.
- *Max inference skips*: the number of missing glycoforms to allow when expanding. For example, 1 allows one round of continued inference past a missed peak.
- *Allow inferring chimeric spectra*: allow chimeric spectra when looking for supporting MS2 spectra of an inferred glycoform.
- *Residues to add*: the glycan residues, modifications, or compositions by which an inferred glycoform can differ from an identified one (e.g., one Hex or one Fuc). Use **Pick residues** to choose them from the glycan definitions.

## Quantification
Quantification is set up on the **Quant** tab, as for other FragPipe workflows:

- **Label-free (IonQuant)**: reads the glycans assigned by GlycoShepherd or O-Pair from the Assigned Modifications and quantifies each glycopeptide (peptide + glycan). Match-between-runs (MBR) can be enabled on the Quant tab to reduce the number of missing values. See the [LFQ tutorial](https://fragpipe.nesvilab.org/docs/tutorial_lfq.html) for details.
- **TMT (TMT-Integrator)**: see the [TMT tutorial](https://fragpipe.nesvilab.org/docs/tutorial_tmt.html) for the TMT-Integrator settings and annotation files.
- **DIA**: the DIA workflows build a spectral library from the glycopeptides identified in the DDA data (or by direct DIA search), then quantify the DIA data with it. Unlike the other DIA workflows, they search the DIA data once, with **Two-pass library refinement** off. See the [DIA tutorial](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html) for details.

The glyco-specific summaries of the quantification are written by GlycoReporter, described next.

## Glyco reports with GlycoReporter
**GlycoReporter** rolls the glycoPSMs and their quantification up into glyco-specific reports: glycoform, glycosite, glycopeptide, glycoprotein, gene, glycan, and glycan type tables, for LFQ, TMT, and DIA analyses.
It follows the processing and filtering settings of the quant tool it summarizes, which must also run (or have been run previously in the same output folder).
GlycoReporter is set up in the **Glyco report generation (GlycoReporter)** card of the **Special Reports** tab, and is enabled in all glyco workflows.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/glyco-glycoreporter-card.png)

Parameters:

- **Mode**: the quantification to report. **Auto** (default) detects it from the quant tool that is enabled: TMT-Integrator for TMT, FragDIA for DIA, otherwise IonQuant for LFQ.
- **DIA Quant Channel**: for DIA mode with DIA-NN, whether to report fragment-level (MS2, default) or precursor-level (MS1) quantities.
- **Additional glycan q-value filter**: an additional glycan q-value filter for the reports (default 0.01). GlycoShepherd already filters by glycan q-value, so this only matters if a stricter filter is desired or if glycan FDR filtering was skipped.
- **MBG Confidence Filter**: keeps only MBG-inferred glycoforms at least as confident as the chosen level, or **Exclude All** to drop every MBG-inferred glycoform. **None** applies no MBG filtering.
- **Localization Confidence Filter (O-Pair searches only)**: keeps only glycoPSMs localized at least to the chosen O-Pair confidence level (Level 1 is the most confident). Choose **None** for workflows without O-Pair (otherwise glycoPSMs without a confidence level are removed).
- **Max 138/144 Oxonium Ion Ratio**: keeps only glycoPSMs with a 138/144 oxonium ion ratio at most this value. A high ratio is characteristic of N-glycans (GlcNAc), so a low threshold keeps O-glycan (GalNAc) identifications. -1 disables the filter.
- **Min Localization Delta Score** and **Min Composition Delta Score**: keep only glycoPSMs whose best glycan site or composition is at least this much better than the next best. 0 disables the filter.
- **Exclude N-glycan sequon sites**: excludes glycosites at N-X-S/T sequons from the reports, e.g., to remove ambiguous N-glycan sites from O-glycan data.
- **Advanced Options**: additional GlycoReporter command-line options, which override the settings above.

The 138/144 ratio, delta score, and sequon filters apply to the LFQ and TMT modes. The reports are written to the `glycoreporter-output` folder, described in [Glyco reports and quant tables](https://fragpipe.nesvilab.org/docs/tutorial_glyco.html#glyco-reports-and-quant-tables).

## Set the output location and run
On the **Run** tab, choose a folder for the output files (e.g., 'glyco_results'). To view the results in FragViz on another computer or to share them, check **Save FragViz project** (and **Include raw data** to embed the spectra). Every run also writes a PDF summary of the run, `fragpipe-report.pdf`, to the output folder (see [FragViz](https://fragpipe.nesvilab.org/docs/tutorial_glyco.html#visualizing-results-in-fragviz)).
Then click **RUN** and wait for the analysis to finish. When the run is finished, 'ALL JOBS DONE' will be printed at the end of the text in the console.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/glyco-run-tab-fragviz.png)

## Examine the results
In the output location, you will see several output files: a folder for each experiment containing its psm.tsv table, which contains all PSMs
found in that experiment, quantification tables (for quantitative workflows), and the glyco reports in the `glycoreporter-output` folder.
For searches without quantitation, the PSM table is the best place to look for glycopeptide information.

### Visualizing results in FragViz
**FragViz** is an interactive viewer for FragPipe results that replaces the FragPipe-PDV viewer of earlier versions. To open the results of the current run, click **Open FragViz** on the **Downstream** tab
(this opens the output folder set on the Run tab), or click the FragViz logo of a finished run in the run queue on the Run tab. To view results from an earlier analysis, set the output folder on the Run tab to that folder first, or use **File ▸ Open Result Folder…** in FragViz (or **Open Project (.fragviz)…** for a saved FragViz project).
For an overview of FragViz, see [Viewing results with FragViz](https://fragpipe.nesvilab.org/docs/tutorial_fragviz.html), and for a complete guide, **Help ▸ Tutorial & guide** in FragViz.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/glyco-downstream-fragviz.png)

**The Glyco tab**: shown for every glyco search (if GlycoReporter was not run, the tab says so). Each of GlycoReporter's levels (glycoprotein, glycosite, glycopeptide, glycoform, glycan, and glycan type) is a table with its own figures.
Clicking a row narrows the tables below it to that row, and highlights the rows above it that it belongs to: for example, clicking a glycoprotein lists its glycosites, glycopeptides, and glycoforms. The figures include a glycosite coverage map of the glycoprotein,
intensity bars per sample, glycan type pie charts, glycosite occupancy, and, for a glycoform, its MS1 chromatogram over its annotated MS2 spectrum.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/glyco-fragviz-glyco-tab.png)

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/glyco-fragviz-glycoform-spectrum.png)

**Glycopeptide spectra**: on the **Results** tab, the protein, peptide, and PSM tables of each experiment show the assigned glycans and their scores, and the selected PSM's spectrum is annotated with glycopeptide-specific fragment ions:
Y ions (peptide + part of the glycan) drawn with their glycan symbols, oxonium ions, and peptide b/y ions that have lost all or part of the glycan.
GlycoPSMs that did not pass the glycan FDR are recovered from the unfiltered table and listed in grey italics, so they can be compared to the reported ones.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/glyco-fragviz-psm.png)

**Summary**: the **Summary** tab gives an overview of the run, with a **Glyco results** section: glyco PSM, glycopeptide, glycosite, and glycoprotein counts, distributions of glycan types, masses, and scores, and counts per run.
The same summary is written to `fragpipe-report.pdf` in the output folder at the end of every run.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/glyco-fragviz-summary.png)

**Differential analysis**: the **Analyst** tab performs statistical analysis (volcano plots, PCA, heatmaps, etc.) of any of the Glyco tab's tables. For glycoforms, use **Normalize to** a glycosite or glycoprotein to separate changes in the glycoform from changes in the abundance of its protein. See the [example](https://fragpipe.nesvilab.org/docs/tutorial_glyco_example.html) for a walkthrough.

### Skyline
DDA and DIA glycoproteomics results can be automatically visualized in Skyline by checking the **Skyline** box on the **Skyline** tab. Set *Special modifications mode* to N-glyco or O-glyco depending on the analysis. See the [Skyline tutorial](https://fragpipe.nesvilab.org/docs/tutorial_skyline.html) for details.

### The PSM table
Key columns for glycoPSM information:

*If NOT using glycan assignment in GlycoShepherd or O-Pair localization:*

- Delta Mass: contains the glycan mass observed. Since no composition assignment is performed, this is the place to look for glycoPSMs.
- NOTE: glycans will NOT (generally) be written to the Assigned Modifications column in this case.
- MSFragger Localization: the same as if using glycan assignment in GlycoShepherd (below).

*If using glycan assignment in GlycoShepherd:*

- Total Glycan Composition: the assigned glycan composition and its mass, e.g. `HexNAc(4)Hex(5)Fuc(1)NeuAc(1) % 2059.7349`.
- Glycan Score: the score of the glycan composition, from 0 to 1 (higher is better).
- Glycan q-value: the q-value (FDR) of the glycan assignment. PSMs with a glycan q-value above the glycan FDR are not in psm.tsv unless **Skip FDR Filtering** was checked; in that case, use this column to filter glycoPSMs to the desired FDR level (e.g., q < 0.01 for 1% FDR).
- Assigned Modifications and Modified Peptide: the glycan mass at its site, e.g. `4N(2059.7349)`, written by GlycoShepherd for PSMs that pass the glycan FDR, to enable processing by the quant tools. The glycan mass is then removed from the Delta Mass.
- MSFragger Localization: contains the localized site of the glycan if Localize mass shift (LOS) was enabled in MSFragger. Peptide sequence is printed in capital letters with the determined location
as a lower case letter. If multiple locations are possible (ambiguous localization), multiple residues may be lower
case. NOTE: in cases of ambiguous localization, when writing glycans to assigned modifications for quantitation, the
first allowed site will be used as the site for site-level quantitation.

*If using O-Pair localization:*

- Assigned Modifications: the mass and location of glycans found by O-Pair will be written to Assigned Modifications to allow for quantitation of glycopeptides. **NOTE: unlocalized glycans will be placed on the first available site**. Use the Confidence Level column (or the GlycoReporter Localization Confidence Filter) to filter confidently localized glycans.
- O-Pair Score: localization score from O-Pair.
- Number of Glycans: number of glycans on the peptide determined by O-Pair localization.
- Total Glycan Composition: summed composition of all glycans present at all sites.
- Glycan Site Composition(s): the compositions of individual glycans determined by O-Pair (H=Hex, N=HexNAc, A=NeuAc, etc.).
- Confidence Level: confidence in the localization for this PSM. Level 1 means all glycans localized, Level 1b means all glycans localized by process of elimination (rather than direct fragment ion evidence), Level 2 means some glycans localized but not all, Level 3 means no glycans localized.
- Site Probabilities: each localized glycan is shown here in the format (position, composition, probability). Position refers to position in the peptide, composition is the monosaccharide makeup, and probability is the O-Pair localization probability for that glycan.
- 138/144 Ratio: ratio of 138 to 144 oxonium ions, can be useful for distinguishing types of glycans.
- Paired Scan Num: the PSM table shows the information (scan number, RT, etc.) of the collisional activation scan. The Paired Scan Num column shows the scan number used for localization by O-Pair.

### Glyco reports and quant tables
**GlycoReporter**: the glyco reports are written to the `glycoreporter-output` folder. Each level has its own table, with the quantity (intensity, MaxLFQ intensity, or TMT ratio/abundance) and spectral count of every sample:

| Level | LFQ table | Each row is |
|---|---|---|
| Glycoform | combined_glycoform.tsv | a peptide + glycan composition |
| Glycosite | combined_glycosite.tsv | a glycosylation site (protein + residue), summed over all its glycoforms |
| Glycosite (unlocalized) | combined_glycosite_unlocalized.tsv | an unlocalized O-glycan, reported on the range of residues it may be on (only written when there are unlocalized glycans) |
| Glycopeptide | combined_glycopeptide.tsv | a peptide sequence, over all its glycoforms |
| Glycoprotein | combined_glycoprotein.tsv | a protein |
| Gene | combined_glycogene.tsv | a gene |
| Glycan | combined_glycan.tsv | a glycan composition, over all proteins and sites |
| Glycan type | combined_glycan-type.tsv | a glycan type (as set in the Glycan Types editor) |

The glycoform, glycosite, and glycopeptide tables include the glycan type of each glycan. The glycosite, glycopeptide, glycoprotein, and gene tables also report, for each sample, the fraction of intensity and spectral count of each glycan type, and the glycosite occupancy (from the intensity of the unoccupied site) where it was measured. The tables also include the GlyTouCan IDs of the glycan compositions when they are known.
TMT analyses write `ratio_<level>_MD.tsv` and `abundance_<level>_MD.tsv` tables at the same levels, and DIA analyses write `abundance_<level>_*.tsv` tables.
The glyco reports can be explored in the FragViz Glyco tab, or loaded into other downstream analysis tools.

*IonQuant:* if enabled, IonQuant reads the assigned glycans and uses them for LFQ analysis. Glycan information is saved
to the peptide/ion/protein summary tables for each experiment and in the combined tables (e.g., combined_modified_peptide.tsv), as in other FragPipe workflows.

*TMT-Integrator:* if performing TMT analysis, reports summarizing the TMT results can be found in the "tmt-report" folder. These are as in typical searches
(see [this page](https://fragpipe.nesvilab.org/docs/tutorial_tmt.html) for details); the glyco-level TMT reports are written by GlycoReporter. TMT reports
can be loaded directly into many downstream analysis tools (such as Perseus) for further analysis.
