ALTER TABLE import_batches ADD COLUMN review_started_at TEXT;
-- statement-break

ALTER TABLE import_batches ADD COLUMN reviewed_at TEXT;
-- statement-break

ALTER TABLE standard_import_rows ADD COLUMN review_note TEXT;
-- statement-break

ALTER TABLE standard_import_rows ADD COLUMN reviewed_by TEXT;
-- statement-break

ALTER TABLE standard_import_rows ADD COLUMN reviewed_at TEXT;
-- statement-break

ALTER TABLE compound_candidates ADD COLUMN selected_by TEXT;
-- statement-break

ALTER TABLE compound_candidates ADD COLUMN selected_at TEXT;
-- statement-break

ALTER TABLE compound_candidates ADD COLUMN selection_note TEXT;
-- statement-break

ALTER TABLE duplicate_matches ADD COLUMN decision_note TEXT;
-- statement-break

ALTER TABLE duplicate_matches ADD COLUMN decided_by TEXT;
-- statement-break

ALTER TABLE duplicate_matches ADD COLUMN decided_at TEXT;
-- statement-break

CREATE TABLE review_field_values (
  id INTEGER PRIMARY KEY,
  import_row_fk INTEGER NOT NULL REFERENCES standard_import_rows(id) ON DELETE CASCADE,
  field_name TEXT NOT NULL,
  final_value TEXT,
  source TEXT NOT NULL CHECK (source IN ('input', 'project', 'pubchem', 'cir', 'classyfire', 'manual', 'system')),
  source_identifier TEXT,
  provenance_fk INTEGER REFERENCES field_provenance(id),
  reviewed_by TEXT NOT NULL,
  reviewed_at TEXT NOT NULL,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  UNIQUE(import_row_fk, field_name)
);
-- statement-break

CREATE INDEX idx_review_field_values_row
ON review_field_values(import_row_fk, field_name);
-- statement-break

CREATE INDEX idx_standard_import_rows_review
ON standard_import_rows(import_batch_fk, validation_disposition, review_status, final_action, row_number)
WHERE deleted_at IS NULL;
-- statement-break

CREATE INDEX idx_duplicate_matches_decision
ON duplicate_matches(import_row_fk, matched_entity_type, decision, score DESC);
