# Manuscript Benchmark Pack: Mix A–F (167 Compounds / 24 mzXML Files)

Complete input tables and pre-exported reference outputs for reproducing the benchmark case study reported in Section 3 of the manuscript.

## Files

| File | Purpose |
|---|---|
| `round2_mix_af_compounds.csv` / `.xlsx` | 168-row standard upload table (consolidates into 167 unique committed compounds after enrichment and structure-level deduplication). |
| `round2_mix_af_raw_mapping.csv` / `.xlsx` | Sample–compound mapping table across all 24 centroided Q Exactive `.mzXML` files (`Mix A–F`, `POS/NEG × NCE 25/50`). |
| `round2_mix_af_rt_anchors.csv` / `.xlsx` | Eight surrogate internal-standard anchors spanning `0.72–10.25 min` for batch-level RT alignment in **RT Processing**. |
| `round2_mix_af_compound_index.csv` | Reference compound index with original `Mix A–F` IDs and anchor flags. |
| `expected_output/` | Pre-exported four-file ZIP contents (`compound_coverage.csv`, `library_entries.csv`, `library.msp`, `library.mgf`) generated directly from the reference project database (`167` compounds; `376` raw exported spectral records across active entries, from which the manuscript benchmark tables exclude 2 superseded post-review rejections to report `195` EIC-accepted active entries / `365` curated spectra). |

## Raw `.mzXML` Files

All 24 centroided Q Exactive `.mzXML` files (`Mix A–F`, positive/negative modes, NCE 25 & 50) originate from the public `metID` demonstration repository: [jaspershen/demoData](https://github.com/jaspershen/demoData) (Shen et al., *Bioinformatics* 2022, doi:10.1093/bioinformatics/btab583).
