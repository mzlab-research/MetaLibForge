# metaLibForge

**An evidence-centered R Shiny workflow for constructing method-specific, auditable in-house LC–MS/MS metabolomics spectral libraries.**

![metaLibForge workflow](docs/images/workflow.png)

## Why metaLibForge?

Constructing in-house reference spectral libraries from authentic chemical standards requires both **data governance** and **mass spectral curation**. `metaLibForge` integrates both in a single interactive application backed by per-project SQLite databases:

- **Project isolation & LC–MS method locking**: Each project pairs one analytical method (`column`, `gradient`, `acquisition modes`, `MS settings`, and configured **Adducts**) with its own `project.sqlite` database. Once the first compound is committed, critical method fields are permanently locked by database triggers to prevent cross-method contamination.
- **Multi-source compound curation & deduplication**: Upload 24-column standard lists (`.xlsx`, `.csv`, `.tsv`; only `name` required), enrich missing chemical identities via **PubChem**, **CIR**, and **ClassyFire** with per-field provenance, and prevent duplicate compounds by full `InChIKey`, `PubChem CID`, `SMILES`, `CAS`, and normalized name.
- **Raw data ingestion & per-file peak detection**: Ingest `mzML`/`mzXML` files with SHA-256 deduplication (`mzR`), run single-file `xcms` `centWave` peak detection without cross-sample RT alignment, match peaks to theoretical ion targets (`MetaboCoreUtils`), and link MS2 scans within each peak window.
- **Upstream MS2 explainability-guided EIC selection**: Annotate fragment formulas for every candidate's primary source MS2 via `RMassBank` and compute a weighted recommendation score (`45%` MS2 intensity explainability, `35%` chromatographic peak quality, `20%` normalized S/N) alongside strict eligibility thresholds while preserving manual per-peak authority.
- **Batch-level RT Processing & auditable MS2 refinement**: Calibrate retention times per experimental batch anchored on detected internal standards in **RT Processing** (`shift`, `linear`, or `piecewise_linear`, or `identity` skip mode), then apply optional electronic-noise removal, dynamic background filtering, constrained fragment mass recalibration, and cosine-similarity consensus or representative spectrum merging.
- **Reproducible exports**: Export curated libraries as a four-file ZIP bundle (`compound_coverage.csv`, `library_entries.csv`, `library.msp`, and `library.mgf`) with full provenance and audit logs retained in `project.sqlite`.

---

## Installation & Quick Launch

### Requirements
- **R >= 4.4.0**
- Internet access during enrichment (for PubChem, NCI/CADD CIR, and ClassyFire queries; API responses are cached locally per project)

### 1. Clone the repository
```bash
git clone https://github.com/mzlab-research/MetaLibForge.git
cd metaLibForge
```

### 2. Restore R package dependencies
```r
renv::restore()
```
> Exact package versions used for all manuscript results are recorded in `renv.lock`.

### 3. Launch the Shiny application
```bash
Rscript -e 'shiny::runApp(".")'
```
Open the URL printed in the R console (typically `http://127.0.0.1:<port>`) in your browser.

### Alternative: Run with Docker

Build the image (locks R 4.4.1, Bioconductor 3.19, JDK for `rJava`/`rcdk`, and `renv.lock` dependencies):

```bash
docker build -t metalibforge:0.1.0 .
```

Run the container with `app_data` mounted for project persistence:

```bash
# Linux / macOS
docker run -d --name metalibforge -p 3838:3838 -v "$(pwd)/app_data:/app/app_data" metalibforge:0.1.0

# Windows PowerShell
docker run -d --name metalibforge -p 3838:3838 -v "${PWD}\app_data:/app/app_data" metalibforge:0.1.0
```

Then open `http://127.0.0.1:3838/` in your browser. The container binds to `0.0.0.0:3838` by default (override with `SHINY_HOST` / `APP_PORT`).

---

## Quick Start: 5-Minute Demo (10 Metabolites)

We provide a lightweight **10-metabolite end-to-end tutorial pack** in [`demo/mix_c_10/`](demo/mix_c_10/) (from the public `metID` `Mix_C` mixture, covering 0.89–10.25 min across positive and negative modes at NCE 25 and 50):

1. Download `demo_mix_c_10_mzxml.zip` from the [GitHub Release v0.1.0 Assets](https://github.com/mzlab-research/MetaLibForge/releases/tag/v0.1.0) (containing the four centroided `Mix_C` `.mzXML` files: `POS/NEG × NCE 25/50`; alternatively obtain `Mix_C` `.mzXML` files from [jaspershen/demoData](https://github.com/jaspershen/demoData)).
2. Follow the illustrated step-by-step walkthrough in **[docs/USER_GUIDE.md](docs/USER_GUIDE.md)**.
3. Compare your exported four-file ZIP bundle against the pre-generated reference outputs in [`demo/mix_c_10/expected_output/`](demo/mix_c_10/expected_output/) (9 curated compounds spanning 17 entries and 33 spectra, plus 1 unaccepted metabolite visible in `compound_coverage.csv`).

---

## Reproducing the Manuscript Case Study (167 Compounds / 24 mzXML Files)

All input tables and pre-exported reference outputs for the full benchmark in the manuscript (`167` unique compounds, `24` centroided Q Exactive `.mzXML` files across `Mix A–F` in POS/NEG at NCE 25 and 50) are included under [`demo/round2_mix_af/`](demo/round2_mix_af/):

- Standard list: `demo/round2_mix_af/round2_mix_af_compounds.csv` (`.xlsx`)
- Sample–compound mapping: `demo/round2_mix_af/round2_mix_af_raw_mapping.csv` (`.xlsx`)
- Surrogate RT anchors (`0.72–10.25 min`): `demo/round2_mix_af/round2_mix_af_rt_anchors.csv` (`.xlsx`)
- Reference exported bundle: [`demo/round2_mix_af/expected_output/`](demo/round2_mix_af/expected_output/)
- Raw `.mzXML` files: publicly available from [jaspershen/demoData](https://github.com/jaspershen/demoData).

---

## Running the Automated Test Suite

`metaLibForge` ships with **17 `testthat` test suites** covering project isolation, SQLite schema migrations, database-level method-lock enforcement, compound import/enrichment/deduplication/commit, raw `mzXML` metadata parsing, EIC candidate review & RMassBank recommendation scoring, RT calibration models, MS2 denoising/recalibration/merging, 4-file export, and UI integrity:

```bash
Rscript tests/testthat.R
```

---

## Exported Library Bundle Format

Clicking **Export library ZIP** produces four files:

| File | Description |
|---|---|
| `compound_coverage.csv` | Complete inventory of every committed compound, including coverage status (`in_library` as well as compounds without accepted spectra). |
| `library_entries.csv` | Entry- and spectrum-level metadata (`library_entry_id`, `compound_id`, `ion_mode`, `adduct`, `theoretical_mz`, `unified_rt_min`, `collision_energy`, `spectrum_type`, `mass_correction_ppm`, `retained_tic_proportion`, `qc_status`). |
| `library.msp` | NIST MSP spectral library containing all curated consensus and representative spectra across collision energies. |
| `library.mgf` | Mascot Generic Format (MGF) spectral library ready for downstream annotation tools. |

---

## Project Directory Layout

```text
<project-directory>/
├── project.yml
├── project.sqlite
├── raw/{positive,negative}/
├── spectra/
├── cache/{pubchem,cir,classyfire,eic,rmassbank}/
├── imports/standards/<batch_id>/original/
├── exports/
└── logs/
```

All file paths inside `project.sqlite` are relative to the project directory, so projects are self-contained and portable across machines.

---

## Citation & License

Released under the **MIT License** ([LICENSE](LICENSE)). Citation metadata is provided in [CITATION.cff](CITATION.cff).

- **Corresponding authors**: Zhanlong Mei (`meizhanlong@genomics.cn`), Jin Zi (`zij@genomics.cn`), BGI, Shenzhen 518083, China.
