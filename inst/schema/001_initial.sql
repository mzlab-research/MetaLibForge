CREATE TABLE schema_migrations (
  version INTEGER PRIMARY KEY,
  name TEXT NOT NULL,
  applied_at TEXT NOT NULL
);
-- statement-break

CREATE TABLE projects (
  id INTEGER PRIMARY KEY CHECK (id = 1),
  project_id TEXT NOT NULL UNIQUE,
  project_code TEXT UNIQUE,
  name TEXT NOT NULL,
  description TEXT,
  timezone TEXT NOT NULL DEFAULT 'Asia/Shanghai',
  method_locked INTEGER NOT NULL DEFAULT 0 CHECK (method_locked IN (0, 1)),
  method_locked_at TEXT,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  deleted_at TEXT
);
-- statement-break

CREATE TABLE method_configs (
  id INTEGER PRIMARY KEY,
  project_fk INTEGER NOT NULL REFERENCES projects(id),
  version_number INTEGER NOT NULL DEFAULT 1 CHECK (version_number > 0),
  status TEXT NOT NULL DEFAULT 'active' CHECK (status IN ('active', 'superseded', 'archived')),
  column_manufacturer TEXT,
  column_name TEXT,
  column_chemistry TEXT,
  column_length_mm REAL CHECK (column_length_mm IS NULL OR column_length_mm > 0),
  column_internal_diameter_mm REAL CHECK (column_internal_diameter_mm IS NULL OR column_internal_diameter_mm > 0),
  particle_size_um REAL CHECK (particle_size_um IS NULL OR particle_size_um > 0),
  column_temperature_c REAL,
  mobile_phase_a TEXT,
  mobile_phase_b TEXT,
  flow_rate_ml_min REAL CHECK (flow_rate_ml_min IS NULL OR flow_rate_ml_min > 0),
  injection_volume_ul REAL CHECK (injection_volume_ul IS NULL OR injection_volume_ul >= 0),
  runtime_min REAL CHECK (runtime_min IS NULL OR runtime_min > 0),
  notes TEXT,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  UNIQUE(project_fk, version_number)
);
-- statement-break

CREATE UNIQUE INDEX idx_method_one_active
ON method_configs(project_fk) WHERE status = 'active';
-- statement-break

CREATE TABLE acquisition_modes (
  id INTEGER PRIMARY KEY,
  method_config_fk INTEGER NOT NULL REFERENCES method_configs(id) ON DELETE CASCADE,
  ion_mode TEXT NOT NULL CHECK (ion_mode IN ('positive', 'negative')),
  created_at TEXT NOT NULL,
  UNIQUE(method_config_fk, ion_mode)
);
-- statement-break

CREATE TABLE lc_gradient_steps (
  id INTEGER PRIMARY KEY,
  method_config_fk INTEGER NOT NULL REFERENCES method_configs(id) ON DELETE CASCADE,
  step_order INTEGER NOT NULL CHECK (step_order > 0),
  time_min REAL NOT NULL CHECK (time_min >= 0),
  mobile_phase_a_percent REAL NOT NULL CHECK (mobile_phase_a_percent BETWEEN 0 AND 100),
  mobile_phase_b_percent REAL NOT NULL CHECK (mobile_phase_b_percent BETWEEN 0 AND 100),
  flow_rate_ml_min REAL CHECK (flow_rate_ml_min IS NULL OR flow_rate_ml_min > 0),
  created_at TEXT NOT NULL,
  UNIQUE(method_config_fk, step_order),
  CHECK (ABS((mobile_phase_a_percent + mobile_phase_b_percent) - 100.0) < 0.001)
);
-- statement-break

CREATE TABLE ms_methods (
  id INTEGER PRIMARY KEY,
  method_config_fk INTEGER NOT NULL REFERENCES method_configs(id) ON DELETE CASCADE,
  ion_mode TEXT NOT NULL CHECK (ion_mode IN ('positive', 'negative')),
  instrument_manufacturer TEXT,
  instrument_model TEXT,
  acquisition_type TEXT,
  ms1_min_mz REAL CHECK (ms1_min_mz IS NULL OR ms1_min_mz >= 0),
  ms1_max_mz REAL CHECK (ms1_max_mz IS NULL OR ms1_max_mz > 0),
  ms2_min_mz REAL CHECK (ms2_min_mz IS NULL OR ms2_min_mz >= 0),
  ms2_max_mz REAL CHECK (ms2_max_mz IS NULL OR ms2_max_mz > 0),
  ms1_resolution REAL CHECK (ms1_resolution IS NULL OR ms1_resolution > 0),
  ms2_resolution REAL CHECK (ms2_resolution IS NULL OR ms2_resolution > 0),
  collision_energy TEXT,
  isolation_window_mz REAL CHECK (isolation_window_mz IS NULL OR isolation_window_mz > 0),
  source_parameters_json TEXT,
  method_file_name TEXT,
  method_file_checksum TEXT,
  notes TEXT,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  UNIQUE(method_config_fk, ion_mode),
  CHECK (ms1_min_mz IS NULL OR ms1_max_mz IS NULL OR ms1_min_mz < ms1_max_mz),
  CHECK (ms2_min_mz IS NULL OR ms2_max_mz IS NULL OR ms2_min_mz < ms2_max_mz)
);
-- statement-break

CREATE TABLE import_batches (
  id INTEGER PRIMARY KEY,
  batch_id TEXT NOT NULL UNIQUE,
  project_fk INTEGER NOT NULL REFERENCES projects(id),
  batch_type TEXT NOT NULL CHECK (batch_type IN ('standards', 'raw_files')),
  name TEXT NOT NULL,
  status TEXT NOT NULL CHECK (status IN ('staged', 'validating', 'enriching', 'review', 'committed', 'failed', 'cancelled')),
  source_file_name TEXT,
  source_relative_path TEXT,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  committed_at TEXT,
  deleted_at TEXT
);
-- statement-break

CREATE TABLE compounds (
  id INTEGER PRIMARY KEY,
  compound_id TEXT NOT NULL UNIQUE,
  project_fk INTEGER NOT NULL REFERENCES projects(id),
  preferred_name TEXT NOT NULL,
  synonym TEXT,
  cas_id TEXT,
  pubchem_cid TEXT,
  inchikey TEXT,
  canonical_smiles TEXT,
  isomeric_smiles TEXT,
  inchi TEXT,
  molecular_formula TEXT,
  monoisotopic_mass REAL,
  molecular_weight REAL,
  hmdb_id TEXT,
  kegg_id TEXT,
  chebi_id TEXT,
  lipidmaps_id TEXT,
  kingdom TEXT,
  superclass TEXT,
  class TEXT,
  subclass TEXT,
  direct_parent TEXT,
  identity_confidence REAL CHECK (identity_confidence IS NULL OR identity_confidence BETWEEN 0 AND 1),
  review_status TEXT NOT NULL DEFAULT 'approved' CHECK (review_status IN ('approved', 'needs_review', 'rejected')),
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  deleted_at TEXT
);
-- statement-break

CREATE UNIQUE INDEX idx_compound_inchikey_active
ON compounds(project_fk, inchikey) WHERE inchikey IS NOT NULL AND deleted_at IS NULL;
-- statement-break

CREATE TABLE standards (
  id INTEGER PRIMARY KEY,
  standard_id TEXT NOT NULL UNIQUE,
  compound_fk INTEGER NOT NULL REFERENCES compounds(id),
  import_batch_fk INTEGER REFERENCES import_batches(id),
  purchase_name TEXT NOT NULL,
  supplier TEXT,
  catalog_number TEXT,
  lot_number TEXT,
  purity_value REAL CHECK (purity_value IS NULL OR purity_value BETWEEN 0 AND 100),
  purity_unit TEXT DEFAULT '%',
  storage_condition TEXT,
  expiration_date TEXT,
  notes TEXT,
  committed_at TEXT NOT NULL,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  deleted_at TEXT
);
-- statement-break

CREATE INDEX idx_standards_compound ON standards(compound_fk);
-- statement-break

CREATE TABLE standard_solutions (
  id INTEGER PRIMARY KEY,
  solution_id TEXT NOT NULL UNIQUE,
  standard_fk INTEGER NOT NULL REFERENCES standards(id),
  solution_name TEXT,
  concentration_value REAL CHECK (concentration_value IS NULL OR concentration_value >= 0),
  concentration_unit TEXT,
  solvent TEXT,
  preparation_date TEXT,
  storage_condition TEXT,
  notes TEXT,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  deleted_at TEXT
);
-- statement-break

CREATE TABLE reference_retention_times (
  id INTEGER PRIMARY KEY,
  reference_rt_id TEXT NOT NULL UNIQUE,
  compound_fk INTEGER NOT NULL REFERENCES compounds(id),
  standard_solution_fk INTEGER REFERENCES standard_solutions(id),
  method_config_fk INTEGER NOT NULL REFERENCES method_configs(id),
  ion_mode TEXT CHECK (ion_mode IS NULL OR ion_mode IN ('positive', 'negative')),
  reference_rt_min REAL NOT NULL CHECK (reference_rt_min >= 0),
  source_type TEXT NOT NULL DEFAULT 'input' CHECK (source_type IN ('input', 'measured', 'imported', 'manual')),
  review_status TEXT NOT NULL DEFAULT 'approved' CHECK (review_status IN ('approved', 'needs_review', 'rejected')),
  notes TEXT,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  deleted_at TEXT
);
-- statement-break

CREATE INDEX idx_reference_rt_compound_method
ON reference_retention_times(compound_fk, method_config_fk, ion_mode);
-- statement-break

CREATE TABLE ion_targets (
  id INTEGER PRIMARY KEY,
  ion_target_id TEXT NOT NULL UNIQUE,
  compound_fk INTEGER NOT NULL REFERENCES compounds(id),
  method_config_fk INTEGER NOT NULL REFERENCES method_configs(id),
  ion_mode TEXT NOT NULL CHECK (ion_mode IN ('positive', 'negative')),
  adduct TEXT NOT NULL,
  charge INTEGER NOT NULL CHECK (charge != 0),
  multimer INTEGER NOT NULL DEFAULT 1 CHECK (multimer > 0),
  neutral_formula TEXT NOT NULL,
  ion_formula TEXT,
  neutral_monoisotopic_mass REAL NOT NULL CHECK (neutral_monoisotopic_mass > 0),
  mass_shift REAL NOT NULL,
  theoretical_mz REAL NOT NULL CHECK (theoretical_mz > 0),
  calculation_engine TEXT NOT NULL,
  calculation_version TEXT,
  rule_version TEXT,
  status TEXT NOT NULL DEFAULT 'active' CHECK (status IN ('active', 'needs_review', 'excluded')),
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  deleted_at TEXT,
  UNIQUE(compound_fk, method_config_fk, ion_mode, adduct, charge, multimer)
);
-- statement-break

CREATE TABLE raw_files (
  id INTEGER PRIMARY KEY,
  raw_file_id TEXT NOT NULL UNIQUE,
  project_fk INTEGER NOT NULL REFERENCES projects(id),
  import_batch_fk INTEGER REFERENCES import_batches(id),
  original_file_name TEXT NOT NULL,
  stored_relative_path TEXT NOT NULL UNIQUE,
  file_size_bytes INTEGER NOT NULL CHECK (file_size_bytes >= 0),
  checksum_sha256 TEXT NOT NULL,
  ion_mode TEXT NOT NULL CHECK (ion_mode IN ('positive', 'negative')),
  sample_name TEXT,
  imported_at TEXT NOT NULL,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  deleted_at TEXT,
  CHECK (stored_relative_path NOT LIKE '/%' AND stored_relative_path NOT LIKE '%:\\%')
);
-- statement-break

CREATE UNIQUE INDEX idx_raw_checksum_active
ON raw_files(project_fk, checksum_sha256) WHERE deleted_at IS NULL;
-- statement-break

CREATE TABLE eic_results (
  id INTEGER PRIMARY KEY,
  eic_id TEXT NOT NULL UNIQUE,
  ion_target_fk INTEGER NOT NULL REFERENCES ion_targets(id),
  raw_file_fk INTEGER NOT NULL REFERENCES raw_files(id),
  reference_rt_min REAL,
  detected_rt_min REAL,
  peak_area REAL,
  peak_height REAL,
  mass_error_ppm REAL,
  corrected_mz REAL,
  result_relative_path TEXT,
  review_status TEXT NOT NULL DEFAULT 'needs_review' CHECK (review_status IN ('approved', 'needs_review', 'rejected')),
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  deleted_at TEXT,
  UNIQUE(ion_target_fk, raw_file_fk)
);
-- statement-break

CREATE TABLE ms2_spectra (
  id INTEGER PRIMARY KEY,
  spectrum_id TEXT NOT NULL UNIQUE,
  compound_fk INTEGER NOT NULL REFERENCES compounds(id),
  ion_target_fk INTEGER REFERENCES ion_targets(id),
  raw_file_fk INTEGER REFERENCES raw_files(id),
  spectrum_type TEXT NOT NULL CHECK (spectrum_type IN ('raw', 'processed', 'consensus')),
  precursor_mz REAL NOT NULL CHECK (precursor_mz > 0),
  collision_energy TEXT,
  retention_time_min REAL,
  spectrum_relative_path TEXT NOT NULL,
  peak_count INTEGER CHECK (peak_count IS NULL OR peak_count >= 0),
  quality_score REAL,
  review_status TEXT NOT NULL DEFAULT 'needs_review' CHECK (review_status IN ('approved', 'needs_review', 'rejected')),
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  deleted_at TEXT
);
-- statement-break

CREATE TABLE library_versions (
  id INTEGER PRIMARY KEY,
  library_version_id TEXT NOT NULL UNIQUE,
  project_fk INTEGER NOT NULL REFERENCES projects(id),
  version_label TEXT NOT NULL,
  status TEXT NOT NULL CHECK (status IN ('draft', 'needs_repair', 'released', 'archived')),
  description TEXT,
  created_at TEXT NOT NULL,
  released_at TEXT,
  deleted_at TEXT,
  UNIQUE(project_fk, version_label)
);
-- statement-break

CREATE TABLE audit_events (
  id INTEGER PRIMARY KEY,
  project_fk INTEGER NOT NULL REFERENCES projects(id),
  event_type TEXT NOT NULL,
  entity_type TEXT NOT NULL,
  entity_public_id TEXT,
  actor TEXT NOT NULL DEFAULT 'system',
  details_json TEXT,
  created_at TEXT NOT NULL
);
-- statement-break

CREATE TABLE id_sequences (
  entity_type TEXT PRIMARY KEY,
  prefix TEXT NOT NULL UNIQUE,
  next_value INTEGER NOT NULL DEFAULT 1 CHECK (next_value > 0),
  width INTEGER NOT NULL DEFAULT 6 CHECK (width > 0)
);
-- statement-break

INSERT INTO id_sequences(entity_type, prefix, next_value, width) VALUES
('BATCH', 'BAT', 1, 6),
('COMPOUND', 'CMP', 1, 6),
('STANDARD', 'STD', 1, 6),
('SOLUTION', 'SOL', 1, 6),
('REFERENCE_RT', 'RRT', 1, 6),
('ION_TARGET', 'ION', 1, 6),
('RAW_FILE', 'RAW', 1, 6),
('EIC', 'EIC', 1, 6),
('SPECTRUM', 'SPC', 1, 6),
('LIBRARY_VERSION', 'LIB', 1, 6);
-- statement-break

CREATE TRIGGER trg_projects_prevent_method_unlock
BEFORE UPDATE OF method_locked ON projects
WHEN OLD.method_locked = 1 AND NEW.method_locked = 0
BEGIN
  SELECT RAISE(ABORT, 'Method lock cannot be removed');
END;
-- statement-break

CREATE TRIGGER trg_method_configs_insert_locked
BEFORE INSERT ON method_configs
WHEN EXISTS (SELECT 1 FROM projects WHERE method_locked = 1 AND deleted_at IS NULL)
BEGIN
  SELECT RAISE(ABORT, 'Method configuration is locked');
END;
-- statement-break

CREATE TRIGGER trg_method_configs_update_locked
BEFORE UPDATE ON method_configs
WHEN EXISTS (SELECT 1 FROM projects WHERE method_locked = 1 AND deleted_at IS NULL)
BEGIN
  SELECT RAISE(ABORT, 'Method configuration is locked');
END;
-- statement-break

CREATE TRIGGER trg_method_configs_delete_locked
BEFORE DELETE ON method_configs
WHEN EXISTS (SELECT 1 FROM projects WHERE method_locked = 1 AND deleted_at IS NULL)
BEGIN
  SELECT RAISE(ABORT, 'Method configuration is locked');
END;
-- statement-break

CREATE TRIGGER trg_acquisition_modes_insert_locked
BEFORE INSERT ON acquisition_modes
WHEN EXISTS (SELECT 1 FROM projects WHERE method_locked = 1 AND deleted_at IS NULL)
BEGIN
  SELECT RAISE(ABORT, 'Method configuration is locked');
END;
-- statement-break

CREATE TRIGGER trg_acquisition_modes_update_locked
BEFORE UPDATE ON acquisition_modes
WHEN EXISTS (SELECT 1 FROM projects WHERE method_locked = 1 AND deleted_at IS NULL)
BEGIN
  SELECT RAISE(ABORT, 'Method configuration is locked');
END;
-- statement-break

CREATE TRIGGER trg_acquisition_modes_delete_locked
BEFORE DELETE ON acquisition_modes
WHEN EXISTS (SELECT 1 FROM projects WHERE method_locked = 1 AND deleted_at IS NULL)
BEGIN
  SELECT RAISE(ABORT, 'Method configuration is locked');
END;
-- statement-break

CREATE TRIGGER trg_gradient_insert_locked
BEFORE INSERT ON lc_gradient_steps
WHEN EXISTS (SELECT 1 FROM projects WHERE method_locked = 1 AND deleted_at IS NULL)
BEGIN
  SELECT RAISE(ABORT, 'Method configuration is locked');
END;
-- statement-break

CREATE TRIGGER trg_gradient_update_locked
BEFORE UPDATE ON lc_gradient_steps
WHEN EXISTS (SELECT 1 FROM projects WHERE method_locked = 1 AND deleted_at IS NULL)
BEGIN
  SELECT RAISE(ABORT, 'Method configuration is locked');
END;
-- statement-break

CREATE TRIGGER trg_gradient_delete_locked
BEFORE DELETE ON lc_gradient_steps
WHEN EXISTS (SELECT 1 FROM projects WHERE method_locked = 1 AND deleted_at IS NULL)
BEGIN
  SELECT RAISE(ABORT, 'Method configuration is locked');
END;
-- statement-break

CREATE TRIGGER trg_ms_methods_insert_locked
BEFORE INSERT ON ms_methods
WHEN EXISTS (SELECT 1 FROM projects WHERE method_locked = 1 AND deleted_at IS NULL)
BEGIN
  SELECT RAISE(ABORT, 'Method configuration is locked');
END;
-- statement-break

CREATE TRIGGER trg_ms_methods_update_locked
BEFORE UPDATE ON ms_methods
WHEN EXISTS (SELECT 1 FROM projects WHERE method_locked = 1 AND deleted_at IS NULL)
BEGIN
  SELECT RAISE(ABORT, 'Method configuration is locked');
END;
-- statement-break

CREATE TRIGGER trg_ms_methods_delete_locked
BEFORE DELETE ON ms_methods
WHEN EXISTS (SELECT 1 FROM projects WHERE method_locked = 1 AND deleted_at IS NULL)
BEGIN
  SELECT RAISE(ABORT, 'Method configuration is locked');
END;
-- statement-break

CREATE TRIGGER trg_standard_commit_locks_method
AFTER INSERT ON standards
WHEN NEW.deleted_at IS NULL
  AND EXISTS (SELECT 1 FROM projects WHERE id = 1 AND method_locked = 0)
BEGIN
  UPDATE projects
  SET method_locked = 1,
      method_locked_at = COALESCE(method_locked_at, NEW.committed_at),
      updated_at = NEW.committed_at
  WHERE id = 1;

  INSERT INTO audit_events(
    project_fk, event_type, entity_type, entity_public_id, actor, details_json, created_at
  ) VALUES (
    1, 'method_locked', 'standard', NEW.standard_id, 'system',
    '{"reason":"first_standard_committed"}', NEW.committed_at
  );
END;
