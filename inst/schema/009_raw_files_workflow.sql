ALTER TABLE raw_files ADD COLUMN file_format TEXT
CHECK (file_format IS NULL OR file_format IN ('mzML', 'mzXML'));
-- statement-break

ALTER TABLE raw_files ADD COLUMN validation_status TEXT NOT NULL DEFAULT 'uploaded'
CHECK (validation_status IN ('uploaded', 'valid', 'warning', 'invalid'));
-- statement-break

ALTER TABLE raw_files ADD COLUMN validation_message TEXT;
-- statement-break

ALTER TABLE raw_files ADD COLUMN processing_status TEXT NOT NULL DEFAULT 'not_started'
CHECK (processing_status IN ('not_started', 'queued', 'processing', 'ready_for_mapping', 'failed'));
-- statement-break

ALTER TABLE raw_files ADD COLUMN acquisition_label TEXT;
-- statement-break

ALTER TABLE raw_files ADD COLUMN sample_group TEXT;
-- statement-break

ALTER TABLE raw_files ADD COLUMN scan_count INTEGER
CHECK (scan_count IS NULL OR scan_count >= 0);
-- statement-break

ALTER TABLE raw_files ADD COLUMN ms1_scan_count INTEGER
CHECK (ms1_scan_count IS NULL OR ms1_scan_count >= 0);
-- statement-break

ALTER TABLE raw_files ADD COLUMN ms2_scan_count INTEGER
CHECK (ms2_scan_count IS NULL OR ms2_scan_count >= 0);
-- statement-break

ALTER TABLE raw_files ADD COLUMN start_rt_min REAL
CHECK (start_rt_min IS NULL OR start_rt_min >= 0);
-- statement-break

ALTER TABLE raw_files ADD COLUMN end_rt_min REAL
CHECK (end_rt_min IS NULL OR end_rt_min >= 0);
-- statement-break

ALTER TABLE raw_files ADD COLUMN centroided INTEGER
CHECK (centroided IS NULL OR centroided IN (0, 1));
-- statement-break

ALTER TABLE raw_files ADD COLUMN instrument_manufacturer TEXT;
-- statement-break

ALTER TABLE raw_files ADD COLUMN instrument_model TEXT;
-- statement-break

ALTER TABLE raw_files ADD COLUMN acquisition_software TEXT;
-- statement-break

ALTER TABLE raw_files ADD COLUMN collision_energies_json TEXT;
-- statement-break

ALTER TABLE raw_files ADD COLUMN precursor_mz_completeness REAL
CHECK (precursor_mz_completeness IS NULL OR precursor_mz_completeness BETWEEN 0 AND 1);
-- statement-break

ALTER TABLE raw_files ADD COLUMN precursor_charge_completeness REAL
CHECK (precursor_charge_completeness IS NULL OR precursor_charge_completeness BETWEEN 0 AND 1);
-- statement-break

ALTER TABLE raw_files ADD COLUMN isolation_window_mz REAL
CHECK (isolation_window_mz IS NULL OR isolation_window_mz > 0);
-- statement-break

ALTER TABLE raw_files ADD COLUMN metadata_json TEXT;
-- statement-break

ALTER TABLE raw_files ADD COLUMN validated_at TEXT;
-- statement-break

CREATE INDEX idx_raw_files_mode_status
ON raw_files(project_fk, ion_mode, validation_status, processing_status)
WHERE deleted_at IS NULL;
