INSERT OR IGNORE INTO id_sequences(entity_type, prefix, next_value, width) VALUES
('MS2_PROCESSING_RUN', 'MPR', 1, 6),
('PROCESSED_MS2', 'PMS', 1, 8),
('ELECTRONIC_NOISE_RULE', 'ENR', 1, 6);
-- statement-break

CREATE TABLE ms2_electronic_noise_rules (
  id INTEGER PRIMARY KEY,
  noise_rule_id TEXT NOT NULL UNIQUE,
  project_fk INTEGER NOT NULL REFERENCES projects(id),
  ion_mode TEXT NOT NULL CHECK (ion_mode IN ('positive', 'negative')),
  rule_name TEXT NOT NULL,
  noise_mz REAL NOT NULL CHECK (noise_mz > 0),
  tolerance_da REAL NOT NULL DEFAULT 0.005 CHECK (tolerance_da > 0),
  source_note TEXT,
  rule_version TEXT NOT NULL DEFAULT 'v1',
  enabled INTEGER NOT NULL DEFAULT 1 CHECK (enabled IN (0, 1)),
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  deleted_at TEXT
);
-- statement-break

CREATE UNIQUE INDEX idx_ms2_noise_rule_active
ON ms2_electronic_noise_rules(project_fk, ion_mode, noise_mz)
WHERE deleted_at IS NULL;
-- statement-break

CREATE TABLE ms2_processing_runs (
  id INTEGER PRIMARY KEY,
  ms2_processing_run_id TEXT NOT NULL UNIQUE,
  candidate_match_fk INTEGER NOT NULL REFERENCES ion_peak_candidate_matches(id) ON DELETE CASCADE,
  status TEXT NOT NULL CHECK (status IN ('queued', 'running', 'completed', 'failed')),
  is_current INTEGER NOT NULL DEFAULT 1 CHECK (is_current IN (0, 1)),
  parameter_json TEXT NOT NULL,
  source_spectrum_count INTEGER NOT NULL DEFAULT 0 CHECK (source_spectrum_count >= 0),
  qualified_spectrum_count INTEGER NOT NULL DEFAULT 0 CHECK (qualified_spectrum_count >= 0),
  excluded_spectrum_count INTEGER NOT NULL DEFAULT 0 CHECK (excluded_spectrum_count >= 0),
  output_type TEXT CHECK (output_type IS NULL OR output_type IN ('representative', 'consensus')),
  selected_processed_spectrum_fk INTEGER REFERENCES processed_ms2_spectra(id),
  progress_message TEXT,
  error_message TEXT,
  started_at TEXT,
  completed_at TEXT,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL
);
-- statement-break

CREATE UNIQUE INDEX idx_ms2_processing_current
ON ms2_processing_runs(candidate_match_fk)
WHERE is_current = 1;
-- statement-break

CREATE TABLE processed_ms2_spectra (
  id INTEGER PRIMARY KEY,
  processed_spectrum_id TEXT NOT NULL UNIQUE,
  processing_run_fk INTEGER NOT NULL REFERENCES ms2_processing_runs(id) ON DELETE CASCADE,
  source_ms2_fk INTEGER REFERENCES source_ms2_spectra(id),
  spectrum_type TEXT NOT NULL CHECK (spectrum_type IN ('cleaned_source', 'representative', 'consensus')),
  precursor_mz REAL NOT NULL CHECK (precursor_mz > 0),
  collision_energy REAL,
  retention_time_min REAL CHECK (retention_time_min IS NULL OR retention_time_min >= 0),
  raw_peak_count INTEGER NOT NULL CHECK (raw_peak_count >= 0),
  electronic_noise_removed_count INTEGER NOT NULL DEFAULT 0 CHECK (electronic_noise_removed_count >= 0),
  dynamic_noise_removed_count INTEGER NOT NULL DEFAULT 0 CHECK (dynamic_noise_removed_count >= 0),
  retained_peak_count INTEGER NOT NULL CHECK (retained_peak_count >= 0),
  estimated_noise_level REAL,
  mass_correction_ppm REAL,
  retained_tic_proportion REAL CHECK (retained_tic_proportion IS NULL OR retained_tic_proportion BETWEEN 0 AND 1),
  mean_similarity REAL,
  cluster_label TEXT,
  is_selected INTEGER NOT NULL DEFAULT 0 CHECK (is_selected IN (0, 1)),
  qc_status TEXT NOT NULL CHECK (qc_status IN ('pass', 'warning', 'excluded')),
  qc_message TEXT,
  created_at TEXT NOT NULL
);
-- statement-break

CREATE INDEX idx_processed_ms2_run
ON processed_ms2_spectra(processing_run_fk, spectrum_type, qc_status);
-- statement-break

CREATE TABLE processed_ms2_peaks (
  id INTEGER PRIMARY KEY,
  processed_spectrum_fk INTEGER NOT NULL REFERENCES processed_ms2_spectra(id) ON DELETE CASCADE,
  peak_index INTEGER NOT NULL,
  raw_mz REAL NOT NULL CHECK (raw_mz > 0),
  raw_intensity REAL NOT NULL CHECK (raw_intensity >= 0),
  processed_mz REAL NOT NULL CHECK (processed_mz > 0),
  processed_intensity REAL NOT NULL CHECK (processed_intensity >= 0),
  kept INTEGER NOT NULL CHECK (kept IN (0, 1)),
  removal_reason TEXT CHECK (removal_reason IS NULL OR removal_reason IN ('electronic_noise', 'dynamic_noise')),
  matched_noise_rule_fk INTEGER REFERENCES ms2_electronic_noise_rules(id),
  fragment_formula TEXT,
  formula_error_ppm REAL,
  created_at TEXT NOT NULL,
  UNIQUE(processed_spectrum_fk, peak_index)
);
-- statement-break

CREATE INDEX idx_processed_ms2_peaks_kept
ON processed_ms2_peaks(processed_spectrum_fk, kept, processed_mz);
