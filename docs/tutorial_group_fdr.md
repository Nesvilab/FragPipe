# Group FDR estimation

By default, FragPipe estimates the false discovery rate (FDR) of all identifications together. When some identifications are much less likely to be correct than the rest, such as peptides of novel or variant proteins, nonspecific cleavage products, or rare modifications, a single FDR estimate can hide a much higher FDR among them.
Group FDR estimates the FDR separately for each group of peptide-spectrum matches (PSMs), so that each group is filtered to the FDR threshold on its own. It is set with **Group FDR** in **FDR filter and report** on the **Validation** tab, which can group PSMs in three ways:

| **Group FDR** | Groups | Used for |
|---|---|---|
| **Number of enzymatic termini** | PSMs of peptides with 0, 1, or 2 termini that the enzyme cuts | Semi-enzymatic and nonspecific searches |
| **Protein evidence from FASTA file** | One group for each protein evidence level (the `PE=` tag of the FASTA headers) | Novel, variant, or noncanonical sequences added to a database |
| **Modifications** | Unmodified PSMs, PSMs with only common modifications, and PSMs with any rare modification | Searches for rare modifications |

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **Group FDR has its own row** on the Validation tab. It replaces the *Group variable* setting of the MSFragger tab and the `--group` and `--mods` options of the *Filter* field. Workflows saved with earlier versions are converted when they are loaded.
> * **Choose mods...** splits the modifications of the search between common and rare, in place of a list typed by hand.
> * **Grouping by modifications applies to ions and peptides too.** It used to apply to PSMs only.
> * **FDR thresholds have their own row**, and the *Filter* field is now named **Cmd line opts**. Thresholds typed there (`--psm`, `--ion`, `--pep`, and `--prot`) are ignored, with a warning in the console.

## Group by enzymatic termini or protein evidence
Group FDR can be added to most workflows. After loading the workflow on the **Workflow** tab:

1. On the **Validation** tab, set **Group FDR**, in **FDR filter and report**:
   * **Number of enzymatic termini** groups PSMs by how many termini of the peptide match the cleavage rule of the enzyme (0, 1, or 2).
   * **Protein evidence from FASTA file** groups PSMs by the protein evidence level of their proteins (see [below](https://fragpipe.nesvilab.org/docs/tutorial_group_fdr.html#protein-evidence-levels-in-the-fasta-file)). Keep **Report alternative proteins** checked on the **MSFragger** tab (in the **Output** section of **Advanced options**), so that all the proteins of a peptide are considered.

   ![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/groupfdr-validation-tab.png)

2. Set up and run the rest of the analysis as usual.

Group FDR works with the Sequential filter only, so **Method** is set to Sequential and greyed out. The thresholds of the **FDR** row apply to every group.

### Protein evidence levels in the FASTA file
To group by protein evidence, each protein header of the FASTA file must contain `PE=` followed by a number, as UniProt headers do (in UniProt, it is the protein existence level, from 1 to 5). Each number is a group. A custom database can, for example, mark the proteins of the reference proteome `PE=1` and novel or non-canonical sequences `PE=2`, as the database of the [Nonspecific-HLA-customDB-groupFDR](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html#nonspecific-hla-customdb-groupfdr) workflow does.

* A peptide that maps to several proteins is put in the group of the lowest `PE=` number among them. Decoy proteins count only if the peptide maps to no target protein.
* A peptide whose proteins have no `PE=` tag is put in a group of its own.
* The [CircRNA_MS_ref_fasta](https://github.com/bassanilab/CircRNA_MS_ref_fasta) repository has a script that builds databases of circRNA-derived sequences, whose `-addFDRgroup` option sets the `PE=` tags of the headers.

## Group by modifications
1. On the **MSFragger** tab, set the variable modifications and mass offsets of the search, if the workflow does not have them.
2. On the **Validation** tab, set **Group FDR**, in **FDR filter and report**, to **Modifications**:

   <img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/groupfdr-fdr-filter-mods.png" width="608">

3. Click **Choose mods...**. It lists the variable modifications and mass offsets of the MSFragger tab, each as **Common** or **Rare**. Select the modifications to move, and drag them to the other list or click the arrow between the lists. A modification that is common on some residues and rare on others, such as oxidation of M and of W, can be split with **Split sites**.

   <img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/groupfdr-choose-mods.png" width="832">

4. Click **OK**. The field next to the button shows the common modifications, each as `residue:mass`, where `n` is the peptide N-terminus: `M:15.9949,n:42.0106` is oxidation of methionine and acetylation of the N-terminus. If it is empty, every modification is rare.

Philosopher then filters three groups separately:
* unmodified PSMs, including PSMs with only fixed modifications;
* PSMs with only common modifications;
* PSMs with any rare modification, with or without common ones.

In the example above, from the **Nonspecific-HLA-phospho** workflow, PSMs with methionine oxidation or N-terminal acetylation are filtered together, and PSMs with phosphorylation are filtered on their own. A mass offset that the search left as a delta mass, such as a glycan, also counts as a modification: a PSM with a delta mass below -1.5 Da or above 3.5 Da is in the rare group, unless one of the common modifications has the same mass.

## How the groups are filtered
* The FDR of PSMs, ions, and peptides is estimated in each group separately. The protein FDR is estimated for all proteins together.
* The peptide FDR considers each peptide sequence once, in the group of its best PSM. With **Modifications**, a sequence whose best PSM is unmodified is therefore filtered with the unmodified peptides. Its modified forms are still filtered with their own group at the PSM and ion levels, so a modified form is reported only if it passes the FDR of its own group there.
* The FDR of a small group cannot be estimated well. Philosopher writes a warning in the log for a group without any decoy, whose FDR cannot be estimated at all, and for a group with too few targets for its threshold (fewer than 100 at 1% FDR). Make the groups larger in that case, for example by moving modifications between common and rare.

## Built-in workflows with group FDR
The following built-in workflows use group FDR (see the [list of built-in workflows](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html)):

| Workflow | **Group FDR** | Groups |
|---|---|---|
| [Nonspecific-HLA-customDB-groupFDR](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html#nonspecific-hla-customdb-groupfdr) | Protein evidence | Annotated protein-coding sequences (`PE=1`) and novel ORFs (`PE=2`) of its custom database |
| [Nonspecific-HLA-phospho](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html#nonspecific-hla-phospho) | Modifications | Common: `M:15.9949,n:42.0106`. Phosphorylation is rare |
| [Nonspecific-HLA-glyco](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html#nonspecific-hla-glyco) | Modifications | Common: `M:15.9949,n:42.0106`. The glycans are rare |
| [FPOP](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html#fpop) | Modifications | Common: `M:15.9949,n:42.0106`. The FPOP modifications are rare |
| [HiP-Frag](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html#hip-frag) | Modifications | Common: oxidation, the common histone modifications, and the derivatization labels. The other modifications searched as mass offsets are rare |
| [citrullination](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html#citrullination) | Modifications | Common: `M:15.9949,n:42.0106,N:0.9840,Q:0.9840`. Deamidation of N and Q is common, and citrullination of R is rare |

## Results
The reports list the identifications that passed the FDR threshold of their group. With group FDR, [psm.tsv](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#psmtsv) has a **Class** column with the group of each PSM. In analyses without IonQuant, ion.tsv and peptide.tsv have it too.

| **Group FDR** | **Class** |
|---|---|
| Number of enzymatic termini | `NTT=0`, `NTT=1`, or `NTT=2` |
| Protein evidence from FASTA file | `PE=` and the level, such as `PE=1`, or `PE=NA` without a `PE=` tag |
| Modifications | `Mods=unmodified`, `Mods=common`, or `Mods=rare` |

psm.tsv also has a **Protein Evidence Class** column, with or without group FDR: the lowest `PE=` number of the proteins of the peptide, or `NA`.

Another way to look for novel or variant peptides is the [two-pass search](https://fragpipe.nesvilab.org/docs/tutorial_two_pass_search.html), which searches the spectra left unidentified by a first search again.

## Key reference
Ferreira, H.J., Stevenson, B.J., Pak, H., Yu, F., Oliveira, J.A., Huber, F., Taillandier-Coindard, M., Michaux, J., Ricart-Altimiras, E., Kraemer, A.I., Kandalaft, L.E., Speiser, D.E., Nesvizhskii, A.I., Müller, M., Bassani-Sternberg, M. [Immunopeptidomics-based identification of naturally presented non-canonical circRNA-derived peptides](https://doi.org/10.1038/s41467-024-46408-3). Nature Communications 15:2357 (2024).
