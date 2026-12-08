ALTER TABLE import_batches ADD COLUMN enrichment_started_at TEXT;
-- statement-break

ALTER TABLE import_batches ADD COLUMN enriched_at TEXT;
-- statement-break

ALTER TABLE standard_import_rows ADD COLUMN enrichment_query_type TEXT;
-- statement-break

ALTER TABLE standard_import_rows ADD COLUMN enrichment_query_value TEXT;
-- statement-break

ALTER TABLE standard_import_rows ADD COLUMN enrichment_provider TEXT;
-- statement-break

ALTER TABLE standard_import_rows ADD COLUMN enrichment_message TEXT;
-- statement-break

ALTER TABLE standard_import_rows ADD COLUMN classification_status TEXT NOT NULL DEFAULT 'pending'
  CHECK (classification_status IN ('pending', 'complete', 'failed', 'not_available', 'not_required'));
-- statement-break

ALTER TABLE standard_import_rows ADD COLUMN enriched_at TEXT;
-- statement-break

ALTER TABLE compound_candidates ADD COLUMN synonyms_json TEXT;
-- statement-break

ALTER TABLE compound_candidates ADD COLUMN alternative_parents_json TEXT;
-- statement-break

ALTER TABLE compound_candidates ADD COLUMN classification_status TEXT NOT NULL DEFAULT 'pending'
  CHECK (classification_status IN ('pending', 'complete', 'failed', 'not_available'));
-- statement-break

ALTER TABLE compound_candidates ADD COLUMN classification_error TEXT;
-- statement-break

ALTER TABLE compound_candidates ADD COLUMN classyfire_cache_entry_fk INTEGER REFERENCES api_cache_entries(id);
-- statement-break

ALTER TABLE api_cache_entries ADD COLUMN response_content_type TEXT;
-- statement-break

ALTER TABLE api_cache_entries ADD COLUMN last_accessed_at TEXT;
-- statement-break

CREATE INDEX idx_standard_import_rows_enrichment
ON standard_import_rows(import_batch_fk, validation_disposition, enrichment_status, resolution_status, row_number)
WHERE deleted_at IS NULL;
-- statement-break

CREATE UNIQUE INDEX idx_compound_candidates_one_selected
ON compound_candidates(import_row_fk)
WHERE selected = 1;
-- statement-break

UPDATE standard_import_rows
SET classification_status = CASE
  WHEN validation_disposition = 'excluded' THEN 'not_required'
  ELSE classification_status
END;
