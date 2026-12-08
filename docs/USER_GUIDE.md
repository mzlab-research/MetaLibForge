# metaLibForge User Guide: 5-Minute Walkthrough with the 10-Metabolite Demo

This step-by-step manual walks through the complete end-to-end library construction workflow using the included **10-metabolite Quick Demo** (`demo/mix_c_10/`, extracted from the public `metID` `Mix_C` dataset).

---

## Before You Start

1. Launch `metaLibForge` from the repository root:
   ```bash
   Rscript -e 'shiny::runApp(".")'
   ```
2. Download and unzip `demo_mix_c_10_mzxml.zip` from the [GitHub Release v0.1.0 Assets](https://github.com/mzlab-research/MetaLibForge/releases/tag/v0.1.0), giving four centroided `.mzXML` files:
   - `POS/Mix_C_NCE25.mzXML`, `POS/Mix_C_NCE50.mzXML`
   - `NEG/Mix_C_NCE25.mzXML`, `NEG/Mix_C_NCE50.mzXML`
3. Have these input tables ready in `demo/mix_c_10/`:
   - Standards list: `mix_c_10_compounds.xlsx` (or `.csv`)
   - Raw file–compound mapping: `mix_c_10_raw_mapping.xlsx` (or `.csv`)
   - RT anchor table (for Step 5): `mix_c_10_rt_anchors.csv`

---

## Step 1: Create a Project & Configure the LC–MS Method

1. In the **Project** page, click **New Project**, enter a name (e.g., `demo_mix_c_10`), and create the project.
2. In **Method Configuration**, enter your LC and MS settings before committing any compounds:
   - **LC method**: Reversed-phase C18 column, `0.30 mL/min` flow rate, `0–12 min` gradient (shared LC between positive and negative modes).
   - **Ion modes & adducts**: Enable both **Positive** (`[M+H]+`, `[M+Na]+`, `[M+NH4]+`, `[M+K]+`, `[M+H-H2O]+`) and **Negative** (`[M-H]-`) modes.
   - **MS1 parameters**: Orbitrap / Q Exactive, MS1 mass error tolerance `10 ppm`.
3. Click **Save Method**.
   > **Note**: Critical method fields remain editable until the first compound batch is committed, after which they are permanently locked at the SQLite layer to protect library consistency.

---

## Step 2: Import, Enrich, Deduplicate & Commit Compounds (`Compounds`)

1. Open **Compounds → 1 Import** and upload `demo/mix_c_10/mix_c_10_compounds.xlsx`.
   - The preview confirms the 24-column schema (`10` rows; only `name` is mandatory; `molecular_formula` and `exact_mass` are pre-filled; `reference_rt_min` is left blank).
2. Advance to **2 Validate**: verify zero blocking errors (`0` duplicate names within the file or project).
3. Advance to **3 Enrich**: click **Start enrichment**.
   - `metaLibForge` queries **PubChem** (primary), **CIR** (fallback), and **ClassyFire** in the background while retaining all candidates and recording per-field provenance.
4. Advance to **4 Review & Deduplicate**:
   - Inspect resolved names, `InChIKey`s, `PubChem CID`s, and ClassyFire taxonomy, or click **Batch-accept high-confidence unique** for clear single-candidate matches.

   ![Compounds Review & Deduplicate interface](images/fig_s1_compounds.png)

5. Advance to **5 Commit**: check the explicit **permanent method lock** confirmation box and click **Commit batch**. All 10 compounds are persisted to `project.sqlite`.

---

## Step 3: Upload Raw Files, Run `centWave` & Map Compounds (`Raw Files`)

1. Open **Raw Files** and upload the four `Mix_C` `.mzXML` files (`POS/Mix_C_NCE25.mzXML`, `POS/Mix_C_NCE50.mzXML`, `NEG/Mix_C_NCE25.mzXML`, `NEG/Mix_C_NCE50.mzXML`).
   - Polarity is assigned automatically from scan metadata (`mzR`), and files are deduplicated via SHA-256 checksums.
   - `xcms::centWave` automatically runs single-file peak detection (`peakwidth = 5–25 s`, `ppm = 15`, `snthresh = 10`) without cross-sample alignment, matches theoretical `m/z` (`±10 ppm`) against all 60 theoretical ion targets, and links MS2 scans inside each peak window (`±20 ppm`, `±0.1 min`).
2. In **Sample–Compound Mapping**, upload `demo/mix_c_10/mix_c_10_raw_mapping.xlsx` (`40` rows = 4 raw files × 10 compounds) and apply the mapping.

---

## Step 4: Curate EIC & MS2 Evidence (`MS1 EIC & MS2 Review`)

1. Open **MS1 EIC & MS2 Review** and iterate through compounds across Positive and Negative modes.
2. For each candidate EIC peak, inspect:
   - Extracted ion chromatogram, peak boundaries, apex RT, peak shape score, and S/N;
   - Primary source MS2 stick plot annotated by `RMassBank` fragment-formula explanation (`peak-count` and `intensity` explanation rates);
   - Weighted **Recommendation score** (`0.45 × MS2 intensity explainability + 0.35 × peak quality + 0.20 × normalized S/N`) and eligibility badge (`Recommended` when peak quality ≥ 0.75, S/N ≥ 10, linked MS2 ≥ 1, peak coverage ≥ 20%, intensity coverage ≥ 50%).

   ![MS1 EIC & MS2 Review interface](images/fig_s2_eic_review.png)

3. Assign **Accept RT&MS2** (or **Accept MS2-only** / **Reject** with a structured reason) per candidate peak.
   - In the 10-metabolite demo, 9 compounds yield accepted EIC/MS2 candidates across NCE 25 and 50, whereas **Flavone** (`CMP000092`) does not pass acceptance—demonstrating transparent tracking of uncurated metabolites.

---

## Step 5: Calibrate Retention Times (`RT Processing`)

1. Open **RT Processing** for the Mix C raw-file batch.
2. Designate the **5 internal standard anchors** from `demo/mix_c_10/mix_c_10_rt_anchors.csv` directly in the UI internal-standard table and enter their `reference_rt_min` values:
   - `Gabapentin`: `0.89 min`
   - `Iberin (3-Methylsulfinylpropyl isothiocyanate)`: `2.64 min`
   - `Indole-2-carboxylic acid`: `4.49 min`
   - `Glycitein (7,4'-Dihydroxy-6-methoxyisoflavone)`: `6.62 min`
   - `Eicosapentanoic acid`: `10.25 min`
3. Select the **`linear`** calibration model (or test `shift` / `piecewise_linear`, which requires ≥ 3 anchors, or `identity` to skip calibration) and click **Run RT Calibration**.
4. Inspect the anchor regression fit and analyte RT repeatability boxplot (`unified_retention_times` are written per compound × polarity).

   ![RT Processing calibration interface](images/fig_s3_rt_processing.png)

---

## Step 6: Denoise, Recalibrate & Merge Spectra (`MS2 Processing`)

1. Open **MS2 Processing** (`Positive` and `Negative` modes).
2. Keep the recommended defaults (or toggle any optional electronic-noise rules from the 7-item list; none enabled by default):
   - **Dynamic background filter (DNF)**: ratio threshold `2`, protected top peaks `3`, minimum retained peaks `3` (warning `< 5`)
   - **Constrained mass recalibration**: enabled (`RMassBank` pre-annotated fragment error weighted mean; skipped if `< 2` explained fragments)
   - **Spectrum merging**: `0.01 Da` fragment clustering, cosine similarity threshold `≥ 0.8` within matching collision energy, consensus cluster support `≥ 50%` (otherwise representative selection)
3. Click **Run MS2 Processing**, review the `Square-root (√%)` mirror spectra (raw top vs. denoised bottom), and click **Approve** on each processed unit.

   ![MS2 Processing mirror plot interface](images/fig_s4_ms2_processing.png)

---

## Step 7: Review Coverage & Export the Library (`Library`)

1. Open **Library** to review pending approved entries and click **Commit to Library**.
2. Inspect the complete **Compound Coverage** table (all 10 committed compounds remain visible, including `Flavone` without spectra) and browse committed entries.
3. Click **Export library ZIP** to download the four-file bundle (`compound_coverage.csv`, `library_entries.csv`, `library.msp`, `library.mgf`).
4. Compare your outputs against `demo/mix_c_10/expected_output/` (`10` coverage rows, `17` library entries across `9` compounds, and `33` curated `.msp`/`.mgf` spectra).
