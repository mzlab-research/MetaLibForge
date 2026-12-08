# Demo Datasets & Upload Templates

This folder contains lightweight demonstration packs and reference exported outputs for **metaLibForge**.

## 1. Quick 10-Metabolite Walkthrough (`mix_c_10/`)
Recommended starting pack (~5 minutes end-to-end):
- 10 authentic chemical standards from the public `metID` `Mix_C` mixture (`0.89–10.25 min`, positive and negative modes, NCE 25 & 50).
- Includes 5 internal-standard RT anchors, raw sample–compound mapping (`40` rows), and expected 4-file library outputs under `demo/mix_c_10/expected_output/`.
- Pair with `demo_mix_c_10_mzxml.zip` from the **GitHub Release `v0.1.0` Assets**.
- Step-by-step instructions: see [`docs/USER_GUIDE.md`](../docs/USER_GUIDE.md).

## 2. Full Manuscript Benchmark (`round2_mix_af/`)
Complete reproduction pack for the manuscript case study (`Mix A–F`):
- `round2_mix_af_compounds.csv` / `.xlsx`: 168 uploaded rows consolidating into 167 unique committed compounds (`137` structure-resolved + `30` formula-retained).
- `round2_mix_af_raw_mapping.csv` / `.xlsx`: sample–compound mapping across all 24 centroided Q Exactive `.mzXML` files (`jaspershen/demoData`).
- `round2_mix_af_rt_anchors.csv` / `.xlsx`: 8 surrogate internal-standard anchors (`0.72–10.25 min`).
- `expected_output/`: pre-exported four-file library bundle (`compound_coverage.csv`, `library_entries.csv`, `library.msp`, `library.mgf`).

## 3. Standalone Schema Test (`standards_upload_demo.csv` / `.xlsx`)
- A 23-row sample upload conforming to the fixed 24-column standard template (`inst/templates/standards_upload_template.csv` / `.xlsx`) for testing the 5-step **Compounds** wizard.

## 24-Column Upload Template Specification

Only `name` is required; all other columns are optional:

- **Identity & RT**: `name`, `metabolite_type` (`standards` or `reference standards`), `molecular_formula`, `exact_mass`, `reference_rt_min`, `cas_id`, `pubchem_cid`, `inchikey`, `smiles`, `hmdb_id`, `kegg_id`, `chebi_id`, `lipidmaps_id`
- **Procurement & Solution Metadata**: `supplier`, `purity_value`, `purity_unit`, `standard_storage_condition`, `solution_name`, `concentration_value`, `concentration_unit`, `solvent`, `preparation_date`, `solution_storage_condition`, `notes`
