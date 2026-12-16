# Transfer learning with FragCast

[FragCast](https://fragpipe.nesvilab.org/docs/tutorial_fragcast.html), FragPipe's prediction engine, comes with models pretrained to predict the retention time, ion mobility, and MS2 spectrum of peptides. **Transfer learning** fine-tunes these models on peptides identified in your own data, so that their predictions match the instrument, the chromatography (gradient and column), and the modifications of your experiment.
A fine-tuned model predicts a better spectral library for DIA analysis, and can also be used to rescore search results with MSBooster.

In FragPipe, transfer learning is one of the three steps of the **Library Builder** tab, run in this order:

| Step | What it does | Output |
|---|---|---|
| Empirical Library | FragSpecLib builds a spectral library from the peptides identified by MSFragger in the data | `library.parquet` |
| Transfer Learning | FragCast fine-tunes its models on that library | `fragpipe-transfer-learning-model.zip` |
| Predicted Library | FragCast predicts a spectral library with the fine-tuned models | `fragpipe-predicted-speclib.parquet` |

## When to use transfer learning
* **DIA analysis with a predicted library of the whole database**: transfer learning needs an MSFragger search of the data, which makes the analysis longer, and helps most when the data differ from those the pretrained models know, for example in their fragmentation, chromatography, or modifications. The **DIA-PredLib** workflow runs without it, and it [can be added](https://fragpipe.nesvilab.org/docs/tutorial_transfer_learning.html#adding-transfer-learning-to-dia-predlib). The workflows with **TL-PredLib** in their names have it turned on: DIA-TL-PredLib_Phospho for phosphorylation, MultiplexedDIA-TL-PredLib for multiplexed DIA, and chemprot-ABPP-IADTB_DIA-TL-PredLib and chemprot-ABPP-isoDTB_DIA-TL-PredLib for chemoproteomics.
* **DIA analysis with a screened predicted library** (the Nonspecific-HLA_DIA workflow): transfer learning is part of the workflow, and turned on when it is loaded.
* **Later analyses of data from the same instrument and method**: a fine-tuned model can be used again, without training it again, to predict libraries or to rescore search results. See [Using a fine-tuned model again](https://fragpipe.nesvilab.org/docs/tutorial_transfer_learning.html#using-a-fine-tuned-model-again).

## Adding transfer learning to DIA-PredLib
The DIA-PredLib workflow predicts its library with FragCast's pretrained models, without searching the data. To fine-tune the models first, load **DIA-PredLib** on the Workflow tab, then:

1. On the **MSFragger** tab, check **Run MSFragger**, to search the data.
2. On the **Validation** tab, check **Run validation tools**, to validate the search results.
3. On the **Library Builder** tab, check **Empirical Library** and **Transfer Learning**, and keep **Predicted Library** checked.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dia-predlib-tl-library-builder.png)

The analysis then searches and validates the data as the DIA-EmpLib workflow does, builds the empirical library, fine-tunes FragCast on it, predicts the library of the whole database with the fine-tuned models, and searches and quantifies the DIA runs with FragDIA.
Files of the DIA type are searched with MSFragger to build the training library, and quantified; DIA-Quant files are only quantified; DIA-Lib files are searched with MSFragger and used in the first pass of FragDIA's two-pass library refinement, but not quantified or reported.
For running DIA-PredLib, see [Predicted library: DIA-PredLib](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html#predicted-library-dia-predlib) in the DIA tutorial.

## Settings
The **Transfer learning** card of the Library Builder tab has these settings:

* **Training library**: a library to train on, in .parquet or .tsv format, such as the `library.parquet` of an earlier FragPipe run. If blank, the step trains on the empirical library built in the same run, so **Empirical Library** has to be checked.
* **Save model as (optional)**: where to save a copy of the fine-tuned models. They are always written to the output folder as well.
* **Custom modifications**: the compositions and masses of modifications that are not in UniMod, for FragCast. **Edit mods...** opens them in a table.
* **Min site localization probability**: leave out of training the precursors with a modification site localized below this probability (0.9 by default). Only the sites localized by PTMProphet-rs (*PTM site localization* on the Validation tab) are tested; without it, every precursor is kept. Set it to 0 to keep all precursors.
* **Cmd line opts**: other options for FragCast's fine-tuning, given to each of the retention time, ion mobility, and MS2 models, such as `--epochs`. Hover over the field for the common ones.

**Modifications.** FragCast fine-tunes on the modified peptides of the training library just as on unmodified ones, which adapts its models to the modifications of the experiment, such as a label or a chemical probe. It has to know the composition of each modification: it finds the modifications of UniMod by their masses, and the others have to be given in **Custom modifications**. A precursor with a modification FragCast does not know is left out of training, and the log reports how many were. The fine-tuned models keep the custom modifications they were trained with, so they do not have to be given again to predict a library or to rescore search results. For the format, and the editor that **Edit mods...** opens, see [Modifications](https://fragpipe.nesvilab.org/docs/tutorial_fragcast.html#modifications) on the FragCast page.

The **Spectral library prediction** card below it belongs to the Predicted Library step: with **Custom model** blank, it predicts with the models fine-tuned in the same run.

## What the step does
The Transfer Learning step:
1. Reads the training library, leaving out its decoys, its in-source fragments, and the precursors that *Min site localization probability* leaves out. At least 2 precursors have to be left to train on.
2. Fine-tunes FragCast's retention time, ion mobility, and MS2 models on them, one after another, and reports its progress in the log. The ion mobility model is fine-tuned only when the library has ion mobilities (timsTOF data). FragCast trains in several rounds (epochs), and tests each model after every round on precursors held out from training. It keeps the version that predicts them best, which can be the pretrained model when training does not improve on it.
3. Saves the fine-tuned models together in `fragpipe-transfer-learning-model.zip` in the output folder.

The Predicted Library step then predicts the library with them, and FragDIA searches it.

## Using a fine-tuned model again
`fragpipe-transfer-learning-model.zip` holds the fine-tuned models, with the custom modifications they were trained with, and records which pretrained models they were fine-tuned from, so it can be used again on its own, in later analyses of data from the same instrument and method:

* **To predict a spectral library**: on the Library Builder tab, clear **Transfer Learning** (and **Empirical Library**, if no empirical library is needed), keep **Predicted Library** checked, and give the .zip in its **Custom model** field. With the DIA-PredLib workflow, this skips the search and the training.
* **To rescore search results**: on the Validation tab, choose **Custom** in the **Model** list of the MSBooster card, and give the .zip in its **Model file** field. MSBooster then rescores the PSMs with the fine-tuned predictions, in any workflow.

## Example
The [DIA tutorial](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html) runs the DIA-PredLib workflow on ten DIA runs of clear cell renal cell carcinoma samples, with and without transfer learning. The training library held 8,167 precursors: the 8,179 precursors of the empirical library built from the MSFragger-DIA search of the ten runs, less 12 in-source fragments. Fine-tuning took about 1 minute with 14 threads. This Orbitrap data has no ion mobility, so the ion mobility model was not fine-tuned. FragDIA's results with the two libraries:

| Library | Precursors | Peptides | Protein groups | Time |
|---|---|---|---|---|
| Predicted, pretrained models (DIA-PredLib) | 10,215 | 9,881 | 4,565 | 21 min |
| Predicted, fine-tuned models (DIA-PredLib with transfer learning) | 10,531 | 10,284 | 4,723 | 27 min |

With the fine-tuned models, FragDIA identified 316 more precursors (3%), 403 more peptides (4%), and 158 more protein groups (3%); the search, validation, and training made the analysis about 7 minutes longer. FragCast's pretrained models already predict this tryptic Orbitrap data well, so the gain is small here. Transfer learning can help more where the pretrained models fit the data less well, for example for modifications they were not trained on.

###### **NOTE**: These results were produced using FragPipe 25.0 (build 21) with MSFragger 4.5-rc30, MSBooster 1.18.0, FragCast 0.11.1, FragSpecLib 0.8.1, and FragDIA 0.13.0. Results with other versions may differ slightly.

## Using an AlphaPeptDeep prediction server
The Transfer Learning and Predicted Library steps can run on an AlphaPeptDeep prediction server instead of FragCast: check **Use an AlphaPeptDeep prediction server** on the Config tab, and give the server's credential file. The peptides of the training library are then sent to the server, and the pretrained models are AlphaPeptDeep's. See [Using an AlphaPeptDeep prediction server](https://fragpipe.nesvilab.org/docs/tutorial_fragcast.html#using-an-alphapeptdeep-prediction-server), and, for the quality control figures of transfer learning with AlphaPeptDeep, [this page](https://fragpipe.nesvilab.org/docs/transfer_learning_QCfigures.html).

## Key references
A manuscript describing transfer learning with FragCast in FragPipe is in preparation. Until it is published, please cite [FragPipe 25.0](https://fragpipe.nesvilab.org/).
