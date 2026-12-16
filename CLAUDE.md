# Source code of the tools FragPipe runs

Each tool FragPipe runs is built from its own repository, cloned beside this one. Paths are relative to
this repo's root (`G:\Dropbox\code\FragPipe`); from inside `FragPipe-GUI/`, add one more `../`.

To trace a FragPipe step into a tool, start on the GUI side:
`FragPipe-GUI/src/main/java/org/nesvilab/fragpipe/cmd/Cmd<Tool>.java` builds the tool's command line, and
`FragPipe-GUI/src/main/java/org/nesvilab/fragpipe/tools/<tool>/` holds its panel. Then open the tool's repo
below. A repo marked ★ has its own `CLAUDE.md`: read it before working in that repo.

## Bundled tools

`components.json` pins each tool's source commit, version and release asset, and `gradlew fetchTools`
unpacks the builds into `tools/<category>/<name>/` (binaries, not source). A local checkout can sit on
another branch or commit than the pinned one, so compare with `git -C <repo> log -1 <pinned commit>`
before taking the code you read as the code FragPipe ships.

| Tool (`components.json`) | Repo | Language | Where the code is | What it does |
|---|---|---|---|---|
| msfragger | `../msfragger` (GitHub: MSFragger-source) | Java, Maven | `src/edu/umich/andykong/msfragger/` | Database search: closed, open, mass-offset, glyco, DIA. Crystal-C artifact removal is `OpenSearchArtifactRemoval.java` |
| ionquant | `../ionquant` (GitHub: IonQuant-source) | Java, Maven | `src/main/java/ionquant/` | MS1 label-free quantification with MBR, isobaric (TMT/iTRAQ) and MS1-label quantification |
| diatracer | `../diaTracer` ★ (GitHub: diaTracer-source) | Rust | `crates/diatracer/`; Bruker SDK bindings in `crates/timsdata-sys/` | diaPASEF feature extraction from Bruker `.d` into pseudo-MS2 mzML |
| fragdia | `../FragDIA` ★ | Rust | `crates/fd-core/` (library), `crates/fd-cli/` (binary), `FragProtInfer/` | DIA spectral-library search, calibration, FDR, two-pass search, protein inference, quantification |
| fragcast | `../FragCast_Rust` ★ | Rust | `src/` | CPU prediction and fine-tuning of RT, ion mobility and MS2 intensities |
| fragnovo, fragnovo-models | `../FragNovo_Rust` ★ | Rust | `src/`; model weights are Git LFS objects | De novo sequencing engine and its models |
| fragnovo-client | `../FragNovo-client` | Java, Maven | `src/main/java/fragnovo/client/` | Client FragPipe calls to run FragNovo locally or on the remote server |
| philosopher | `../philosopher` | Go | `cmd/`; one package per step in `lib/` | PeptideProphet, iProphet, ProteinProphet, FDR filter, reports, workspace |
| ptmprophet-rs | `../PTMProphet-rs` ★ | Rust | `src/` | PTM site localization on PSMs from pepXML + mzML; a Rust port of TPP's PTMProphet |
| fragspeclib | `../FragSpecLib` ★ | Rust | `src/` | Empirical spectral library from `psm.tsv`, `peptide.tsv` and mzML |
| fragviz | `../FragViz` ★ (GitHub: FragVis) | Rust + Tauri, vanilla JS | `src-tauri/src/`, `ui/` | Result viewer; headless `--annotate` writes matched fragments into `psm.tsv`, `--summary` writes the run report |
| tmt-integrator | `../TMT-Integrator` | Java, Maven | `src/main/java/` | TMT/iTRAQ reports from PSM tables |
| dia-umpire | `../dia-umpire` | Java | `DIA_Umpire_SE/` (the module FragPipe runs); core in `DIA-Umpire/` | DIA signal extraction into pseudo-MS/MS |
| msbooster | `../MSBooster` | Java, Maven | `src/main/java/` | Rescoring features from predicted RT, ion mobility and spectra; drives library prediction and transfer learning |
| fragreporter | `../FragReporter` (GitHub: LFQ-SiteReporter) | Java, Maven | `src/main/java/` | DIA reports at gene, protein, peptide, precursor and PTM-site level from FragDIA, DIA-NN or Skyline output |
| fragdbsplitter | `../FragDbSplitter` | Java, Maven | `src/main/java/` | Split-database MSFragger search: partition the FASTA, search each part, merge pepXML and pin |
| fragmeta | `../FragMeta` | Rust | `src/`; `DbOptimizer`, the step FragPipe runs, in `src/pipeline/`; taxonomy roll-up in `src/taxonomy/` | Two-pass metaproteomics workflow; its taxonomy dump comes from NCBI |
| fpop-reporter | `../FPOP-Reporter` ★ | Java, Gradle | `src/main/java/` | FPOP extent of modification at peptide and site level |
| ptm-shepherd | `../PTM-Shepherd` ★ | Java, Gradle | `src/edu/umich/andykong/ptmshepherd/` | Mass-shift summaries, localization and diagnostic-ion mining for open and mass-offset searches |
| batmass-io | `../batmass-io` | Java, C# | `batmass-io-java/`; Thermo reader server in `batmass-io-csharp/` | Spectrum file readers (mzML, mzXML, Thermo `.raw`, Bruker `.d`); the GUI compiles against its jar in `tools/lib/` |
| skyline | `../pwiz` (Nesvilab fork of ProteoWizard) | C# | `pwiz_tools/Skyline/` | Skyline, which FragPipe runs to quantify in Skyline documents |

Not cloned here; read their source on GitHub (URLs in `components.json`), or clone them beside this repo:
glyco-reporter (Nesvilab/GlycoReporter), glyco-shepherd (Nesvilab/GlycoShepherd), mbg (Nesvilab/MBG),
opair (Nesvilab/OPair_FragPipe), percolator (percolator/percolator), saintexpress (SourceForge).

## Related repos

| Repo | Language | What it is |
|---|---|---|
| `../FragPipe-tools` | GitHub Actions | Builds each bundled tool from its repo and publishes the release assets `components.json` pins; one workflow per tool in `.github/workflows/build-<tool>.yml` |
| `../FragPipe-GPU-server` | Python | Remote FragNovo server; `engine/` is a submodule of FragNovo_Rust |
| `../FragPipe_transfer_learn` | Python | Remote prediction and transfer-learning server (AlphaPeptDeep) behind the Prediction server panel and `CmdTransferLearning` |
| `../FragPipe-upgrader` | Python (Flask) | Download and registration site (`fragpipe.info`; the old address `msfragger-upgrader.nesvilab.org` still answers FragPipe 15–24 and the released jars); commercial MSFragger checks its license here |
| `../DiaNN-1.7.17` | C++ | DIA-NN 1.7.17 (Fragmatics fork). FragPipe bundles no DIA-NN; it runs the executable set in the DIA panel of the Quant tab |
| `../FragPipe-Analyst` | R (Shiny) | Downstream analysis web app opened from the Run tab |
| `../FragSkill` | Markdown, scripts | The fragskills plugin that runs FragPipe headless |

## Name traps

- `../ionquant_github`, `../diaTracer_github` and `../msfragger_github` hold public docs and changelogs;
  the source is in `../ionquant`, `../diaTracer` and `../msfragger`.
- FragDIA builds its own copy of protein inference at `../FragDIA/FragProtInfer/`; `../FragProtInfer` is the
  standalone repo. Check both when changing protein inference.
- Superseded repos still on disk, with the place their code lives now: `../Crystal-C` → MSFragger;
  `../FragAnnotator` → `fragviz --annotate`; `../FragSummarizer` → `fragviz --summary`; `../FP-PDV` and
  `../PDV_For_FragerGUI` → FragViz; `../FragNovo` (Python server) → `../FragNovo_Rust` + `../FragPipe-GPU-server`.

## Changelog

Leave the `CHANGELOG` in `FragPipe-GUI/src/main/java/org/nesvilab/fragpipe/Version.java` as it is until Fengchao
asks for a changelog. Its newest block holds the release notes of a version already shipped, and the next
version's notes are written at its release.
