INSERT OR IGNORE INTO id_sequences(entity_type, prefix, next_value, width) VALUES
('RT_PROCESSING_RUN', 'RTR', 1, 8),
('UNIFIED_RT', 'URT', 1, 8);
-- statement-break

CREATE TABLE rt_internal_standards (
  id INTEGER PRIMARY KEY,
  compound_fk INTEGER NOT NULL REFERENCES compounds(id),
  ion_mode TEXT NOT NULL CHECK (ion_mode IN ('positive', 'negative')),
  enabled INTEGER NOT NULL DEFAULT 1 CHECK (enabled IN (0, 1)),
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  deleted_at TEXT,
  UNIQUE(compound_fk, ion_mode)
);
-- statement-break

CREATE TABLE rt_processing_runs (
  id INTEGER PRIMARY KEY,
  rt_processing_run_id TEXT NOT NULL UNIQUE,
  project_fk INTEGER NOT NULL REFERENCES projects(id),
  ion_mode TEXT NOT NULL CHECK (ion_mode IN ('positive', 'negative')),
  status TEXT NOT NULL CHECK (status IN ('completed', 'failed')),
  is_current INTEGER NOT NULL DEFAULT 1 CHECK (is_current IN (0, 1)),
  calibration_type TEXT CHECK (calibration_type IN ('shift', 'linear', 'piecewise_linear')),
  is_count INTEGER NOT NULL DEFAULT 0 CHECK (is_count >= 0),
  analyte_count INTEGER NOT NULL DEFAULT 0 CHECK (analyte_count >= 0),
  parameter_json TEXT NOT NULL,
  error_message TEXT,
  created_by TEXT NOT NULL,
  created_at TEXT NOT NULL,
  completed_at TEXT,
  updated_at TEXT NOT NULL
);
-- statement-break

CREATE INDEX idx_rt_processing_run_current
ON rt_processing_runs(ion_mode, is_current, created_at);
-- statement-break

CREATE TABLE rt_calibration_points (
  id INTEGER PRIMARY KEY,
  processing_run_fk INTEGER NOT NULL REFERENCES rt_processing_runs(id) ON DELETE CASCADE,
  compound_fk INTEGER NOT NULL REFERENCES compounds(id),
  reference_rt_min REAL NOT NULL CHECK (reference_rt_min >= 0),
  observed_rt_min REAL NOT NULL CHECK (observed_rt_min >= 0),
  residual_min REAL,
  created_at TEXT NOT NULL
);
-- statement-break

CREATE TABLE unified_retention_times (
  id INTEGER PRIMARY KEY,
  unified_rt_id TEXT NOT NULL UNIQUE,
  processing_run_fk INTEGER NOT NULL REFERENCES rt_processing_runs(id) ON DELETE CASCADE,
  compound_fk INTEGER NOT NULL REFERENCES compounds(id),
  ion_mode TEXT NOT NULL CHECK (ion_mode IN ('positive', 'negative')),
  reference_rt_min REAL CHECK (reference_rt_min IS NULL OR reference_rt_min >= 0),
  observed_rt_mean_min REAL CHECK (observed_rt_mean_min IS NULL OR observed_rt_mean_min >= 0),
  unified_rt_min REAL NOT NULL CHECK (unified_rt_min >= 0),
  observation_count INTEGER NOT NULL CHECK (observation_count >= 0),
  rt_sd_min REAL,
  is_internal_standard INTEGER NOT NULL DEFAULT 0 CHECK (is_internal_standard IN (0, 1)),
  created_at TEXT NOT NULL,
  UNIQUE(processing_run_fk, compound_fk, ion_mode)
);
-- statement-break

CREATE INDEX idx_unified_rt_compound
ON unified_retention_times(compound_fk, ion_mode);
-- statement-break

ALTER TABLE library_entries ADD COLUMN unified_rt_min REAL CHECK (unified_rt_min IS NULL OR unified_rt_min >= 0);
-- statement-break

CREATE TABLE library_entry_sources (
  id INTEGER PRIMARY KEY,
  library_entry_fk INTEGER NOT NULL REFERENCES library_entries(id) ON DELETE CASCADE,
  processing_run_fk INTEGER NOT NULL REFERENCES ms2_processing_runs(id),
  candidate_match_fk INTEGER NOT NULL REFERENCES ion_peak_candidate_matches(id),
  collision_energy REAL,
  created_at TEXT NOT NULL,
  UNIQUE(library_entry_fk, processing_run_fk)
);
-- statement-break

ALTER TABLE library_spectra RENAME TO library_spectra_old;
-- statement-break

ALTER TABLE library_spectrum_peaks RENAME TO library_spectrum_peaks_old;
-- statement-break

CREATE TABLE library_spectra (
  id INTEGER PRIMARY KEY,
  library_spectrum_id TEXT NOT NULL UNIQUE,
  library_entry_fk INTEGER NOT NULL REFERENCES library_entries(id) ON DELETE CASCADE,
  processed_spectrum_fk INTEGER REFERENCES processed_ms2_spectra(id),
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
  created_at TEXT NOT NULL
);
-- statement-break

INSERT INTO library_spectra(
  id, library_spectrum_id, library_entry_fk, processed_spectrum_fk, spectrum_type, precursor_mz,
  collision_energy, retention_time_min, peak_count, retained_tic_proportion, mean_similarity,
  mass_correction_ppm, qc_status, parameter_json, source_spectrum_count, created_at
)
SELECT
  id, library_spectrum_id, library_entry_fk, processed_spectrum_fk, spectrum_type, precursor_mz,
  collision_energy, retention_time_min, peak_count, retained_tic_proportion, mean_similarity,
  mass_correction_ppm, qc_status, parameter_json, source_spectrum_count, created_at
FROM library_spectra_old;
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

INSERT INTO library_spectrum_peaks(
  id, library_spectrum_fk, peak_index, mz, intensity, relative_intensity, fragment_formula, formula_error_ppm, created_at
)
SELECT id, library_spectrum_fk, peak_index, mz, intensity, relative_intensity, fragment_formula, formula_error_ppm, created_at
FROM library_spectrum_peaks_old;
-- statement-break

DROP TABLE library_spectrum_peaks_old;
-- statement-break

DROP TABLE library_spectra_old;
-- statement-break

CREATE UNIQUE INDEX idx_library_spectrum_entry_energy
ON library_spectra(library_entry_fk, ifnull(collision_energy, -1));
-- statement-break

CREATE INDEX idx_library_spectrum_peaks_mz
ON library_spectrum_peaks(library_spectrum_fk, mz);
