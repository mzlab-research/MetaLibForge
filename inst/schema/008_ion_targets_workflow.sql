CREATE UNIQUE INDEX idx_reference_rt_one_active_mode
ON reference_retention_times(compound_fk, method_config_fk, ion_mode)
WHERE deleted_at IS NULL AND ion_mode IS NOT NULL;
