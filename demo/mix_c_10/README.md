# Quick Demo Pack: 10 Metabolites (`Mix_C`)

A compact 10-compound end-to-end demonstration dataset derived from `Mix_C` of the public `metID` dataset (`jaspershen/demoData`).

## Files

| File | Purpose |
|---|---|
| `mix_c_10_compounds.csv` / `.xlsx` | 10-row 24-column standard upload (`only name required`; `molecular_formula` & `exact_mass` pre-filled; `reference_rt_min` blank). |
| `mix_c_10_raw_mapping.csv` / `.xlsx` | Sample–compound mapping for the 4 `Mix_C` `.mzXML` files (`40` rows = 4 files × 10 compounds). |
| `mix_c_10_rt_anchors.csv` / `.xlsx` | Reference RT values (`0.89–10.25 min`) for the 5 compounds used as surrogate internal-standard anchors in **RT Processing**. |
| `mix_c_10_compound_index.csv` | Reference metadata summary (compound names, formulas, exact masses, source RT, and anchor flags). |
| `expected_output/` | Expected 4-file export bundle (`compound_coverage.csv`, `library_entries.csv`, `library.msp`, `library.mgf`) covering all 10 compounds (`9` curated compounds / `17` entries / `33` spectra + `1` unaccepted compound `Flavone`). |

## Raw `.mzXML` Files

Download `demo_mix_c_10_mzxml.zip` from the [GitHub Release v0.1.0 Assets](https://github.com/mzlab-research/MetaLibForge/releases/tag/v0.1.0), which bundles the 4 centroided `.mzXML` files (`POS/Mix_C_NCE25.mzXML`, `POS/Mix_C_NCE50.mzXML`, `NEG/Mix_C_NCE25.mzXML`, `NEG/Mix_C_NCE50.mzXML`), or obtain them directly from [jaspershen/demoData](https://github.com/jaspershen/demoData).

See [`docs/USER_GUIDE.md`](../../docs/USER_GUIDE.md) for full step-by-step instructions.
