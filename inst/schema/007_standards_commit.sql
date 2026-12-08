ALTER TABLE import_batches ADD COLUMN commit_started_at TEXT;
-- statement-break

ALTER TABLE import_batches ADD COLUMN committed_by TEXT;
-- statement-break

ALTER TABLE import_batches ADD COLUMN commit_summary_json TEXT;
-- statement-break

ALTER TABLE standard_import_rows ADD COLUMN committed_compound_fk INTEGER REFERENCES compounds(id);
-- statement-break

ALTER TABLE standard_import_rows ADD COLUMN committed_standard_fk INTEGER REFERENCES standards(id);
-- statement-break

ALTER TABLE standard_import_rows ADD COLUMN committed_solution_fk INTEGER REFERENCES standard_solutions(id);
-- statement-break

ALTER TABLE standard_import_rows ADD COLUMN committed_at TEXT;
-- statement-break

CREATE INDEX idx_standard_import_rows_committed_entities
ON standard_import_rows(import_batch_fk, committed_compound_fk, committed_standard_fk, committed_solution_fk)
WHERE deleted_at IS NULL;
-- statement-break

CREATE INDEX idx_import_batches_commit
ON import_batches(project_fk, batch_type, status, committed_at)
WHERE deleted_at IS NULL;
