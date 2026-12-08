ALTER TABLE import_batches ADD COLUMN enrichment_progress_status TEXT NOT NULL DEFAULT 'idle'
  CHECK (enrichment_progress_status IN ('idle', 'running', 'complete', 'failed'));
-- statement-break

ALTER TABLE import_batches ADD COLUMN enrichment_task_type TEXT
  CHECK (enrichment_task_type IS NULL OR enrichment_task_type IN ('identity', 'classyfire'));
-- statement-break

ALTER TABLE import_batches ADD COLUMN enrichment_total_rows INTEGER NOT NULL DEFAULT 0
  CHECK (enrichment_total_rows >= 0);
-- statement-break

ALTER TABLE import_batches ADD COLUMN enrichment_completed_rows INTEGER NOT NULL DEFAULT 0
  CHECK (enrichment_completed_rows >= 0 AND enrichment_completed_rows <= enrichment_total_rows);
-- statement-break

ALTER TABLE import_batches ADD COLUMN enrichment_current_import_row_id TEXT;
-- statement-break

ALTER TABLE import_batches ADD COLUMN enrichment_current_name TEXT;
-- statement-break

ALTER TABLE import_batches ADD COLUMN enrichment_progress_message TEXT;
-- statement-break

ALTER TABLE import_batches ADD COLUMN enrichment_heartbeat_at TEXT;
-- statement-break

CREATE INDEX idx_import_batches_enrichment_progress
ON import_batches(project_fk, batch_type, enrichment_progress_status, enrichment_heartbeat_at)
WHERE deleted_at IS NULL;
