CREATE TABLE rt_calibration_points_backup AS SELECT * FROM rt_calibration_points;
-- statement-break

CREATE TABLE unified_retention_times_backup AS SELECT * FROM unified_retention_times;
-- statement-break

CREATE TABLE rt_processing_runs_new (
  id INTEGER PRIMARY KEY,
  rt_processing_run_id TEXT NOT NULL UNIQUE,
  project_fk INTEGER NOT NULL REFERENCES projects(id),
  import_batch_fk INTEGER REFERENCES import_batches(id),
  ion_mode TEXT NOT NULL CHECK (ion_mode IN ('positive', 'negative', 'both')),
  status TEXT NOT NULL CHECK (status IN ('completed', 'failed')),
  is_current INTEGER NOT NULL DEFAULT 1 CHECK (is_current IN (0, 1)),
  calibration_type TEXT CHECK (calibration_type IN ('shift', 'linear', 'piecewise_linear', 'identity')),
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

INSERT INTO rt_processing_runs_new(
  id, rt_processing_run_id, project_fk, import_batch_fk, ion_mode, status, is_current,
  calibration_type, is_count, analyte_count, parameter_json, error_message,
  created_by, created_at, completed_at, updated_at
)
SELECT
  id, rt_processing_run_id, project_fk, import_batch_fk, ion_mode, status, is_current,
  calibration_type, is_count, analyte_count, parameter_json, error_message,
  created_by, created_at, completed_at, updated_at
FROM rt_processing_runs;
-- statement-break

DROP TABLE rt_calibration_points;
-- statement-break

DROP TABLE unified_retention_times;
-- statement-break

DROP TABLE rt_processing_runs;
-- statement-break

ALTER TABLE rt_processing_runs_new RENAME TO rt_processing_runs;
-- statement-break

CREATE INDEX idx_rt_processing_run_current ON rt_processing_runs(import_batch_fk, ion_mode, is_current, created_at);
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

INSERT INTO rt_calibration_points(
  id, processing_run_fk, compound_fk, reference_rt_min, observed_rt_min, residual_min, created_at
)
SELECT id, processing_run_fk, compound_fk, reference_rt_min, observed_rt_min, residual_min, created_at
FROM rt_calibration_points_backup;
-- statement-break

DROP TABLE rt_calibration_points_backup;
-- statement-break

CREATE TABLE unified_retention_times (
  id INTEGER PRIMARY KEY,
  unified_rt_id TEXT NOT NULL UNIQUE,
  processing_run_fk INTEGER NOT NULL REFERENCES rt_processing_runs(id) ON DELETE CASCADE,
  compound_fk INTEGER NOT NULL REFERENCES compounds(id),
  ion_mode TEXT NOT NULL CHECK (ion_mode IN ('positive', 'negative', 'both')),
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

INSERT INTO unified_retention_times(
  id, unified_rt_id, processing_run_fk, compound_fk, ion_mode, reference_rt_min,
  observed_rt_mean_min, unified_rt_min, observation_count, rt_sd_min, is_internal_standard, created_at
)
SELECT
  id, unified_rt_id, processing_run_fk, compound_fk, ion_mode, reference_rt_min,
  observed_rt_mean_min, unified_rt_min, observation_count, rt_sd_min, is_internal_standard, created_at
FROM unified_retention_times_backup;
-- statement-break

DROP TABLE unified_retention_times_backup;
-- statement-break

CREATE INDEX idx_unified_rt_compound ON unified_retention_times(compound_fk, ion_mode);
