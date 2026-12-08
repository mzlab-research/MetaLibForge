INSERT OR IGNORE INTO id_sequences(entity_type, prefix, next_value, width) VALUES
('LIBRARY_ENTRY', 'LBE', 1, 8),
('LIBRARY_SPECTRUM', 'LSP', 1, 8);
-- statement-break

ALTER TABLE ms2_processing_runs ADD COLUMN review_status TEXT NOT NULL DEFAULT 'pending'
CHECK (review_status IN ('pending', 'approved', 'excluded'));
-- statement-break

ALTER TABLE ms2_processing_runs ADD COLUMN review_note TEXT;
-- statement-break

ALTER TABLE ms2_processing_runs ADD COLUMN reviewed_by TEXT;
-- statement-break

ALTER TABLE ms2_processing_runs ADD COLUMN reviewed_at TEXT;
-- statement-break

CREATE TABLE library_entries (
  id INTEGER PRIMARY KEY,
  library_entry_id TEXT NOT NULL UNIQUE,
  project_fk INTEGER NOT NULL REFERENCES projects(id),
  compound_fk INTEGER NOT NULL REFERENCES compounds(id),
  ion_target_fk INTEGER NOT NULL REFERENCES ion_targets(id),
  candidate_match_fk INTEGER NOT NULL REFERENCES ion_peak_candidate_matches(id),
  processing_run_fk INTEGER NOT NULL REFERENCES ms2_processing_runs(id),
  ion_mode TEXT NOT NULL CHECK (ion_mode IN ('positive', 'negative')),
  adduct TEXT NOT NULL,
  charge INTEGER NOT NULL CHECK (charge != 0),
  theoretical_mz REAL NOT NULL CHECK (theoretical_mz > 0),
  observed_precursor_mz REAL NOT NULL CHECK (observed_precursor_mz > 0),
  reference_rt_min REAL CHECK (reference_rt_min IS NULL OR reference_rt_min >= 0),
  observed_rt_min REAL CHECK (observed_rt_min IS NULL OR observed_rt_min >= 0),
  status TEXT NOT NULL DEFAULT 'active' CHECK (status IN ('active', 'superseded', 'excluded')),
  committed_by TEXT NOT NULL,
  committed_at TEXT NOT NULL,
  commit_note TEXT,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  deleted_at TEXT
);
-- statement-break

CREATE UNIQUE INDEX idx_library_entry_active_candidate
ON library_entries(candidate_match_fk)
WHERE status = 'active' AND deleted_at IS NULL;
-- statement-break

CREATE INDEX idx_library_entry_compound
ON library_entries(compound_fk, ion_mode, adduct, status);
-- statement-break

CREATE TABLE library_spectra (
  id INTEGER PRIMARY KEY,
  library_spectrum_id TEXT NOT NULL UNIQUE,
  library_entry_fk INTEGER NOT NULL REFERENCES library_entries(id) ON DELETE CASCADE,
  processed_spectrum_fk INTEGER NOT NULL REFERENCES processed_ms2_spectra(id),
  spectrum_type TEXT NOT NULL CHECK (spectrum_type IN ('representative', 'consensus')),
  precursor_mz REAL NOT NULL CHECK (precursor_mz > 0),
  collision_energy REAL,
  retention_time_min REAL CHECK (retention_time_min IS NULL OR retention_time_min >= 0),
  peak_count INTEGER NOT NULL CHECK (peak_count >= 0),
  retained_tic_proportion REAL CHECK (retained_tic_proportion IS NULL OR retained_tic_proportion BETWEEN 0 AND 1),
  mean_similarity REAL,
  mass_correction_ppm REAL,
  qc_status TEXT NOT NULL CHECK (qc_status IN ('pass', 'warning')),
  parameter_json TEXT NOT NULL,
  source_spectrum_count INTEGER NOT NULL DEFAULT 0 CHECK (source_spectrum_count >= 0),
  created_at TEXT NOT NULL,
  UNIQUE(library_entry_fk)
);
-- statement-break

CREATE TABLE library_spectrum_peaks (
  id INTEGER PRIMARY KEY,
  library_spectrum_fk INTEGER NOT NULL REFERENCES library_spectra(id) ON DELETE CASCADE,
  peak_index INTEGER NOT NULL,
  mz REAL NOT NULL CHECK (mz > 0),
  intensity REAL NOT NULL CHECK (intensity >= 0),
  relative_intensity REAL NOT NULL CHECK (relative_intensity BETWEEN 0 AND 100),
  fragment_formula TEXT,
  formula_error_ppm REAL,
  created_at TEXT NOT NULL,
  UNIQUE(library_spectrum_fk, peak_index)
);
-- statement-break

CREATE INDEX idx_library_spectrum_peaks_mz
ON library_spectrum_peaks(library_spectrum_fk, mz);
