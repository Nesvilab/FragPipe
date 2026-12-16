# FragCast

**FragCast** predicts the properties of peptides that a mass spectrometer measures: their **retention time** (RT), their **ion mobility** (IM, for timsTOF data), and the intensities of their **fragment ions** in MS2 spectra. It comes with FragPipe, starting with FragPipe 25.0, for Windows and Linux, and runs on your own computer, so the peptides are not sent anywhere and no GPU is needed.

FragPipe uses FragCast in three places:

| Use | What FragCast does | FragPipe tab |
|---|---|---|
| [Rescoring with MSBooster](https://fragpipe.nesvilab.org/docs/tutorial_fragcast.html#rescoring-with-msbooster) | Predicts the spectrum and retention time (and ion mobility) of each PSM's peptide, so that MSBooster can add how well they match the data as features for Percolator | Validation |
| [Predicted spectral libraries](https://fragpipe.nesvilab.org/docs/tutorial_fragcast.html#predicted-spectral-libraries) | Predicts a spectral library for DIA analysis, for the whole protein database or for the candidates of an MSFragger search | Library Builder |
| [Transfer learning](https://fragpipe.nesvilab.org/docs/tutorial_fragcast.html#transfer-learning) | Fine-tunes its models on the peptides identified in your data | Library Builder |

This page gives an overview of each. For DIA analysis with predicted libraries, see the [DIA tutorial](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html).

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **FragCast is MSBooster's default model**. A workflow saved with MSBooster's earlier default model stops with the message *MSBooster's DIA-NN model was removed*: choose a model in the **Model** list of the Validation tab, and save the workflow again.
> * **Predicted spectral libraries** and **transfer learning** run on your computer with FragCast, or on an AlphaPeptDeep prediction server: see [Using an AlphaPeptDeep prediction server](https://fragpipe.nesvilab.org/docs/tutorial_fragcast.html#using-an-alphapeptdeep-prediction-server).

## FragCast in FragPipe
FragCast is installed in `tools/engines/fragcast` of the FragPipe folder, with its pretrained models for retention time, ion mobility, and MS2 spectra. The **Engines** card of the **Config** tab shows its version; nothing has to be set up.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dia-config-engines.png)

MSBooster runs FragCast for FragPipe: it prepares the peptides to predict, starts FragCast, and reads its predictions. The log of each run shows the FragCast commands.

## Rescoring with MSBooster
**MSBooster**, on the **Validation** tab, compares each PSM with the predictions of its peptide: how similar the predicted and observed spectra are, how close the observed retention time (and ion mobility) is to the predicted one, and more. It adds these as features for Percolator, which then separates correct from incorrect PSMs better, particularly for DIA, immunopeptidomics, and other searches of large search spaces.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dia-validation-tab.png)

The **Model** list of the *Rescoring (MSBooster)* card chooses what supplies the predictions:
* **FragCast** (the default): FragCast's pretrained models.
* **Custom**: a model fine-tuned with transfer learning, given as its .zip file (see [Transfer learning](https://fragpipe.nesvilab.org/docs/tutorial_fragcast.html#transfer-learning)). The .zip records the models it was fine-tuned from and the custom modifications it was trained with, so nothing else has to be set.
* **Koina**: a model for each property (RT, MS2, and IM), chosen separately: FragCast, or one of the models of a [Koina](https://koina.wilhelmlab.org/) server, which receives the peptide sequences. **Find best** has MSBooster try several models and use the one that fits the PSMs of the run best. See [Use peptide prediction models from Koina](https://fragpipe.nesvilab.org/docs/tutorial_koina.html).

**Fragmentation type** is the fragmentation of the MS2 spectra, which decides the fragment ions that are matched. *auto* reads it from the first spectrum of each file, and uses HCD when it cannot.
MSBooster uses ion mobility features only when the data has ion mobility.

## Predicted spectral libraries
The **Predicted Library** step of the **Library Builder** tab predicts a spectral library for FragDIA to search, written as `fragpipe-predicted-speclib.parquet` in the output folder. It predicts the fragment spectrum, retention time, and ion mobility of each precursor of either:
* **All FASTA-derived peptides**: every peptide of the protein database, digested with the settings of the MSFragger tab (used even when MSFragger is not run), at the precursor charges and m/z range set in the step. This is the library of the **DIA-PredLib** workflow, which needs no search of the data, and of the workflows with **TL-PredLib** in their names, which fine-tune FragCast first.
* **MSFragger-screened peptides**: only the candidates of a permissive MSFragger search of the data (the top 5 peptides for each spectrum, targets and decoys, without FDR filtering). This is the library of the **Nonspecific-HLA_DIA** workflow, for search spaces too large to predict whole, such as nonspecific searches for HLA peptides.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dia-predlib-library-builder.png)

The library is predicted with FragCast's pretrained models, with the models fine-tuned in the same run when **Transfer Learning** is checked, or with the models of a .zip file given in **Custom model**. **Cmd line opts** passes other options to FragCast; for example, `--top-n` sets the number of fragments kept for each precursor (20 by default).
**Save library as (optional)** writes the library to a file of your choice instead, for example to search it again in later analyses.
For how to set up and run them, see [Predicted library: DIA-PredLib](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html#predicted-library-dia-predlib) and [Screened predicted library](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html#screened-predicted-library) in the DIA tutorial.

## Transfer learning
FragCast's pretrained models predict most tryptic peptides well, but their predictions can be improved for an experiment by fine-tuning them on peptides identified in the same data: this adapts them to the instrument, the chromatography (the gradient and the column), and the modifications of the experiment.
The **Transfer Learning** step of the **Library Builder** tab fine-tunes FragCast on an empirical spectral library, by default the one built in the same run, and saves the fine-tuned models as `fragpipe-transfer-learning-model.zip`. The fine-tuned models are used by the Predicted Library step of the same run, and can be used again in other analyses, for rescoring with MSBooster or for predicting libraries.
See [Transfer learning](https://fragpipe.nesvilab.org/docs/tutorial_transfer_learning.html) for its settings and an example.

## Modifications
FragCast predicts peptides with the modifications of the search. For each modification it needs two things: its **elemental composition**, which its models take as features, and its exact **mass**, from which the m/z of the precursor and fragments is computed. It takes both from the UniMod database, matching each mass shift of a peptide to the closest UniMod modification within 0.003 Da. Common modifications, such as carbamidomethylation, oxidation, acetylation, phosphorylation, the GG remnant of ubiquitin, and TMT and SILAC labels, therefore need no setup.

A modification that is not in UniMod, such as a glycan, or a label or probe of your own, is one the pretrained models were never trained on. They predict a residue that carries it as if it were unmodified, and only its mass counts, in the m/z of the precursor and fragments. FragCast can learn such a modification with [transfer learning](https://fragpipe.nesvilab.org/docs/tutorial_transfer_learning.html), which needs its composition: give it as a **custom modification**, in the **Custom modifications** field of the Transfer learning card on the **Library Builder** tab. Without its composition, transfer learning leaves out the peptides that carry it.

A fine-tuned model keeps the custom modifications it was trained with. They do not have to be given again when the model predicts a library or rescores search results, in the same run or a later one.

FragCast predicts only the peptides that the search finds or the digestion makes, so every modification to predict must also be set on the **MSFragger** tab, usually as a variable modification.

### Custom modifications
Each custom modification is written as `name@sites,composition,loss_composition,mass`, and modifications are separated by semicolons:

| Part | Description | Example |
|---|---|---|
| name | Any name, used in FragCast's messages. One name can be used on several entries for other sites, with the same composition and mass | `Man5` |
| sites | The residues it is on (one-letter codes), `n` and `c` for the peptide N- and C-terminus, or `*` for all 20 residues | `N`, `STY`, `nK` |
| composition | The elemental composition of the mass shift: each element with its count in parentheses. Isotopes are written as in UniMod, with the mass number before the element | `C(46)H(76)N(2)O(35)`, `H(-1)N(-1)O(1)`, `C(21)H(27)2H(6)N(7)O(3)S(1)` |
| loss_composition | Optional: the composition of a neutral loss from the modification. FragCast reads it, but does not yet predict neutral-loss ions | (blank) |
| mass | The monoisotopic mass shift in Da | `1216.42286` |

For example, `Man5@N,C(46)H(76)N(2)O(35),,1216.42286` defines the Man5 N-glycan (HexNAc(2)Hex(5)) on asparagine.

FragCast finds a custom modification by its mass: a mass shift within 0.01 Da of it is that modification, even when a UniMod modification is close too. The sites are only checked, and do not change what FragCast predicts. Its models see the counts of C, H, N, O, S, and P, and count each isotope as its element: the light and heavy forms of a label share their features and differ only in their masses. Other elements count toward the mass only.

**Edit mods...**, next to the field, opens the custom modifications in a table and writes the field for you:

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragcast-custom-mods-editor.png)

* Each row is one modification, and the **Entry** column shows how it is written in the field. Typing a composition fills in the mass. A red cell is one FragCast would refuse, which has to be fixed before **OK** writes the field; a yellow cell is one FragCast would take, but probably not as intended, such as a mass that does not match the composition. Hover over a cell to see why.
* **OK** writes only the rows with a check in the **Active** column, shown in green. The other rows stay in the table, on this computer, for the next time the window opens.
* **Add from MSFragger tab** lists the variable modifications and mass offsets of the MSFragger tab, starting with those that match no UniMod modification. Picking one adds a row with its sites and mass; then type its composition.
* **Add chemoproteomics mod** lists the chemoproteomics probes that come with FragPipe, with their sites, compositions, and masses.
* **Add to MSFragger tab...** works the other way: it adds the rows (the selected ones, or all active ones) to the variable modifications of the MSFragger tab, so that the search finds the peptides FragCast is to learn. It shows where each one goes, and asks for their maximum occurrences per peptide. The MSFragger tab changes at once: **Cancel** in the editor does not undo it.
* **Save...** writes the rows to a text file, one modification per line, and **Load...** reads such a file: check the modifications to add to the rows, or to replace them with. Loading a file, then adding its rows to the MSFragger tab, sets up both the search and FragCast in another workflow.
* **?** describes each part of the format and how FragCast uses it.

## Using an AlphaPeptDeep prediction server
Instead of FragCast, the Transfer Learning and Predicted Library steps can run on an AlphaPeptDeep prediction server. Check **Use an AlphaPeptDeep prediction server** on the **Config** tab, and give:
* **Credential file**: a file with the URL of the server on its first line and the API key on its second;
* **Instrument** and **NCE**: the instrument type and collision energy to predict a library for.

The peptides are then sent to the server. The server needs the custom modifications both to fine-tune its models and to predict a library, so the Spectral library prediction card shows the **Custom modifications** field too when Transfer Learning is not checked. MSBooster's rescoring still uses the model chosen on the Validation tab. For the quality control figures of transfer learning with AlphaPeptDeep, see [this page](https://fragpipe.nesvilab.org/docs/transfer_learning_QCfigures.html).

## Key references
A manuscript describing FragCast is in preparation. Until it is published, please cite [FragPipe 25.0](https://fragpipe.nesvilab.org/).

Yang KL, Yu F, Teo GC, Li K, Demichev V, Ralser M, Nesvizhskii AI. [MSBooster: improving peptide identification rates using deep learning-based features](https://doi.org/10.1038/s41467-023-40129-9). Nature Communications 14:4539 (2023).
