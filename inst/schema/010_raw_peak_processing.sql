INSERT OR IGNORE INTO id_sequences(entity_type, prefix, next_value, width) VALUES
('RAW_PROCESSING_RUN', 'RPR', 1, 6),
('DETECTED_PEAK', 'PK', 1, 8),
('PEAK_CANDIDATE', 'PCM', 1, 8),
('SOURCE_MS2', 'SMS', 1, 8);
-- statement-break

CREATE TABLE raw_file_compound_mappings (
  id INTEGER PRIMARY KEY,
  raw_file_fk INTEGER NOT NULL REFERENCES raw_files(id),
  compound_fk INTEGER NOT NULL REFERENCES compounds(id),
  mapping_source TEXT NOT NULL CHECK (mapping_source IN ('manual', 'upload', 'system')),
  created_by TEXT NOT NULL DEFAULT 'user',
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  deleted_at TEXT
);
-- statement-break

CREATE UNIQUE INDEX idx_raw_file_compound_mapping_active
ON raw_file_compound_mappings(raw_file_fk, compound_fk)
WHERE deleted_at IS NULL;
-- statement-break

CREATE INDEX idx_raw_mapping_compound
ON raw_file_compound_mappings(compound_fk)
WHERE deleted_at IS NULL;
-- statement-break

CREATE TABLE raw_processing_runs (
  id INTEGER PRIMARY KEY,
  processing_run_id TEXT NOT NULL UNIQUE,
  raw_file_fk INTEGER NOT NULL REFERENCES raw_files(id),
  status TEXT NOT NULL CHECK (status IN ('queued', 'running', 'completed', 'failed')),
  is_current INTEGER NOT NULL DEFAULT 1 CHECK (is_current IN (0, 1)),
  parameter_json TEXT NOT NULL,
  xcms_version TEXT,
  r_version TEXT,
  detected_peak_count INTEGER NOT NULL DEFAULT 0 CHECK (detected_peak_count >= 0),
  qualified_peak_count INTEGER NOT NULL DEFAULT 0 CHECK (qualified_peak_count >= 0),
  candidate_match_count INTEGER NOT NULL DEFAULT 0 CHECK (candidate_match_count >= 0),
  candidate_with_ms2_count INTEGER NOT NULL DEFAULT 0 CHECK (candidate_with_ms2_count >= 0),
  progress_message TEXT,
  error_message TEXT,
  started_at TEXT,
  completed_at TEXT,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL
);
-- statement-break

CREATE UNIQUE INDEX idx_raw_processing_current
ON raw_processing_runs(raw_file_fk)
WHERE is_current = 1;
-- statement-break

CREATE INDEX idx_raw_processing_status
ON raw_processing_runs(status, updated_at);
-- statement-break

CREATE TABLE detected_chrom_peaks (
  id INTEGER PRIMARY KEY,
  detected_peak_id TEXT NOT NULL UNIQUE,
  processing_run_fk INTEGER NOT NULL REFERENCES raw_processing_runs(id) ON DELETE CASCADE,
  raw_file_fk INTEGER NOT NULL REFERENCES raw_files(id),
  xcms_peak_index INTEGER NOT NULL,
  mz REAL NOT NULL CHECK (mz > 0),
  mz_min REAL NOT NULL CHECK (mz_min > 0),
  mz_max REAL NOT NULL CHECK (mz_max > 0),
  apex_rt_min REAL NOT NULL CHECK (apex_rt_min >= 0),
  rt_min REAL NOT NULL CHECK (rt_min >= 0),
  rt_max REAL NOT NULL CHECK (rt_max >= 0),
  peak_area REAL,
  baseline_corrected_area REAL,
  apex_intensity REAL,
  signal_to_noise REAL,
  peak_width_sec REAL,
  gaussian_fit REAL,
  quality_score REAL CHECK (quality_score IS NULL OR quality_score BETWEEN 0 AND 1),
  quality_status TEXT NOT NULL CHECK (quality_status IN ('qualified', 'warning', 'rejected_by_qc')),
  created_at TEXT NOT NULL,
  UNIQUE(processing_run_fk, xcms_peak_index)
);
-- statement-break

CREATE INDEX idx_detected_peaks_lookup
ON detected_chrom_peaks(raw_file_fk, mz, apex_rt_min);
-- statement-break

CREATE TABLE ion_peak_candidate_matches (
  id INTEGER PRIMARY KEY,
  candidate_match_id TEXT NOT NULL UNIQUE,
  processing_run_fk INTEGER NOT NULL REFERENCES raw_processing_runs(id) ON DELETE CASCADE,
  mapping_fk INTEGER NOT NULL REFERENCES raw_file_compound_mappings(id),
  detected_peak_fk INTEGER NOT NULL REFERENCES detected_chrom_peaks(id) ON DELETE CASCADE,
  ion_target_fk INTEGER NOT NULL REFERENCES ion_targets(id),
  reference_rt_min REAL,
  mass_error_ppm REAL NOT NULL,
  rt_error_min REAL,
  match_strategy TEXT NOT NULL CHECK (match_strategy IN ('mz_only', 'mz_and_rt')),
  candidate_rank INTEGER NOT NULL CHECK (candidate_rank > 0),
  match_score REAL CHECK (match_score IS NULL OR match_score BETWEEN 0 AND 1),
  created_at TEXT NOT NULL,
  UNIQUE(processing_run_fk, detected_peak_fk, ion_target_fk)
);
-- statement-break

CREATE INDEX idx_candidate_target
ON ion_peak_candidate_matches(ion_target_fk, processing_run_fk, candidate_rank);
-- statement-break

CREATE TABLE source_ms2_spectra (
  id INTEGER PRIMARY KEY,
  source_spectrum_id TEXT NOT NULL UNIQUE,
  processing_run_fk INTEGER NOT NULL REFERENCES raw_processing_runs(id) ON DELETE CASCADE,
  raw_file_fk INTEGER NOT NULL REFERENCES raw_files(id),
  scan_index INTEGER NOT NULL,
  native_spectrum_id TEXT,
  precursor_mz REAL NOT NULL CHECK (precursor_mz > 0),
  precursor_charge INTEGER,
  precursor_intensity REAL,
  retention_time_min REAL NOT NULL CHECK (retention_time_min >= 0),
  collision_energy REAL,
  total_ion_current REAL,
  base_peak_intensity REAL,
  created_at TEXT NOT NULL,
  UNIQUE(processing_run_fk, scan_index)
);
-- statement-break

CREATE TABLE peak_ms2_associations (
  id INTEGER PRIMARY KEY,
  candidate_match_fk INTEGER NOT NULL REFERENCES ion_peak_candidate_matches(id) ON DELETE CASCADE,
  source_ms2_fk INTEGER NOT NULL REFERENCES source_ms2_spectra(id) ON DELETE CASCADE,
  precursor_error_ppm REAL NOT NULL,
  rt_distance_min REAL NOT NULL,
  association_score REAL CHECK (association_score IS NULL OR association_score BETWEEN 0 AND 1),
  is_primary INTEGER NOT NULL DEFAULT 0 CHECK (is_primary IN (0, 1)),
  created_at TEXT NOT NULL,
  UNIQUE(candidate_match_fk, source_ms2_fk)
);
-- statement-break

CREATE UNIQUE INDEX idx_peak_ms2_primary
ON peak_ms2_associations(candidate_match_fk)
WHERE is_primary = 1;
