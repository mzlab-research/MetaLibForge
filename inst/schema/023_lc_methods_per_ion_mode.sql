CREATE TABLE lc_methods (
  id INTEGER PRIMARY KEY,
  method_config_fk INTEGER NOT NULL REFERENCES method_configs(id) ON DELETE CASCADE,
  ion_mode TEXT NOT NULL CHECK (ion_mode IN ('positive', 'negative')),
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
  UNIQUE(method_config_fk, ion_mode)
);
-- statement-break

INSERT INTO lc_methods (
  method_config_fk, ion_mode, column_manufacturer, column_name, column_chemistry,
  column_length_mm, column_internal_diameter_mm, particle_size_um, column_temperature_c,
  mobile_phase_a, mobile_phase_b, flow_rate_ml_min, injection_volume_ul, runtime_min,
  notes, created_at, updated_at
)
SELECT
  m.id, a.ion_mode, m.column_manufacturer, m.column_name, m.column_chemistry,
  m.column_length_mm, m.column_internal_diameter_mm, m.particle_size_um, m.column_temperature_c,
  m.mobile_phase_a, m.mobile_phase_b, m.flow_rate_ml_min, m.injection_volume_ul, m.runtime_min,
  m.notes, m.created_at, m.updated_at
FROM method_configs m
JOIN acquisition_modes a ON a.method_config_fk = m.id;
-- statement-break

CREATE TABLE lc_gradient_steps_v023 (
  id INTEGER PRIMARY KEY,
  method_config_fk INTEGER NOT NULL REFERENCES method_configs(id) ON DELETE CASCADE,
  ion_mode TEXT NOT NULL CHECK (ion_mode IN ('positive', 'negative')),
  step_order INTEGER NOT NULL CHECK (step_order > 0),
  time_min REAL NOT NULL CHECK (time_min >= 0),
  mobile_phase_a_percent REAL NOT NULL CHECK (mobile_phase_a_percent BETWEEN 0 AND 100),
  mobile_phase_b_percent REAL NOT NULL CHECK (mobile_phase_b_percent BETWEEN 0 AND 100),
  flow_rate_ml_min REAL CHECK (flow_rate_ml_min IS NULL OR flow_rate_ml_min > 0),
  created_at TEXT NOT NULL,
  UNIQUE(method_config_fk, ion_mode, step_order),
  CHECK (ABS((mobile_phase_a_percent + mobile_phase_b_percent) - 100.0) < 0.001)
);
-- statement-break

INSERT INTO lc_gradient_steps_v023 (
  method_config_fk, ion_mode, step_order, time_min, mobile_phase_a_percent,
  mobile_phase_b_percent, flow_rate_ml_min, created_at
)
SELECT
  g.method_config_fk, a.ion_mode, g.step_order, g.time_min, g.mobile_phase_a_percent,
  g.mobile_phase_b_percent, g.flow_rate_ml_min, g.created_at
FROM lc_gradient_steps g
JOIN acquisition_modes a ON a.method_config_fk = g.method_config_fk;
-- statement-break

DROP TABLE lc_gradient_steps;
-- statement-break

ALTER TABLE lc_gradient_steps_v023 RENAME TO lc_gradient_steps;
-- statement-break

CREATE TRIGGER trg_lc_methods_insert_locked
BEFORE INSERT ON lc_methods
WHEN EXISTS (SELECT 1 FROM projects WHERE method_locked = 1 AND deleted_at IS NULL)
BEGIN
  SELECT RAISE(ABORT, 'Method configuration is locked');
END;
-- statement-break

CREATE TRIGGER trg_lc_methods_update_locked
BEFORE UPDATE ON lc_methods
WHEN EXISTS (SELECT 1 FROM projects WHERE method_locked = 1 AND deleted_at IS NULL)
BEGIN
  SELECT RAISE(ABORT, 'Method configuration is locked');
END;
-- statement-break

CREATE TRIGGER trg_lc_methods_delete_locked
BEFORE DELETE ON lc_methods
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
