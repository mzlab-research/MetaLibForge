ALTER TABLE import_batches ADD COLUMN import_mode TEXT NOT NULL DEFAULT 'mixed'
  CHECK (import_mode IN ('new', 'update', 'mixed'));
-- statement-break

ALTER TABLE import_batches ADD COLUMN source_sheet_name TEXT;
-- statement-break

ALTER TABLE import_batches ADD COLUMN source_checksum_sha256 TEXT;
-- statement-break

ALTER TABLE import_batches ADD COLUMN source_file_size_bytes INTEGER
  CHECK (source_file_size_bytes IS NULL OR source_file_size_bytes >= 0);
-- statement-break

ALTER TABLE import_batches ADD COLUMN source_row_count INTEGER
  CHECK (source_row_count IS NULL OR source_row_count >= 0);
-- statement-break

ALTER TABLE import_batches ADD COLUMN source_column_count INTEGER
  CHECK (source_column_count IS NULL OR source_column_count >= 0);
-- statement-break

ALTER TABLE import_batches ADD COLUMN detected_columns_json TEXT;
-- statement-break

ALTER TABLE import_batches ADD COLUMN unknown_columns_json TEXT;
-- statement-break

ALTER TABLE import_batches ADD COLUMN missing_columns_json TEXT;
-- statement-break

ALTER TABLE import_batches ADD COLUMN validated_at TEXT;
-- statement-break

CREATE INDEX idx_import_batches_standard_status
ON import_batches(batch_type, status, created_at);
-- statement-break

CREATE INDEX idx_import_batches_source_checksum
ON import_batches(project_fk, batch_type, source_checksum_sha256)
WHERE source_checksum_sha256 IS NOT NULL AND deleted_at IS NULL;
-- statement-break

CREATE TABLE standard_import_rows (
  id INTEGER PRIMARY KEY,
  import_row_id TEXT NOT NULL UNIQUE,
  import_batch_fk INTEGER NOT NULL REFERENCES import_batches(id) ON DELETE CASCADE,
  row_number INTEGER NOT NULL CHECK (row_number > 0),
  source_record_id TEXT,
  existing_compound_id TEXT,
  existing_standard_id TEXT,
  name TEXT,
  synonym TEXT,
  cas_id TEXT,
  pubchem_cid TEXT,
  inchikey TEXT,
  smiles TEXT,
  molecular_formula TEXT,
  hmdb_id TEXT,
  kegg_id TEXT,
  chebi_id TEXT,
  lipidmaps_id TEXT,
  class TEXT,
  supplier TEXT,
  catalog_number TEXT,
  lot_number TEXT,
  purity_value TEXT,
  purity_unit TEXT,
  standard_storage_condition TEXT,
  expiration_date TEXT,
  solution_name TEXT,
  concentration_value TEXT,
  concentration_unit TEXT,
  solvent TEXT,
  preparation_date TEXT,
  solution_storage_condition TEXT,
  notes TEXT,
  raw_values_json TEXT NOT NULL,
  normalized_values_json TEXT,
  validation_status TEXT NOT NULL DEFAULT 'pending'
    CHECK (validation_status IN ('pending', 'valid', 'warning', 'error')),
  enrichment_status TEXT NOT NULL DEFAULT 'pending'
    CHECK (enrichment_status IN ('pending', 'running', 'complete', 'failed', 'not_required')),
  resolution_status TEXT NOT NULL DEFAULT 'pending'
    CHECK (resolution_status IN ('pending', 'resolved', 'ambiguous', 'conflict', 'not_found')),
  review_status TEXT NOT NULL DEFAULT 'pending'
    CHECK (review_status IN ('pending', 'needs_review', 'approved', 'rejected')),
  final_action TEXT
    CHECK (final_action IS NULL OR final_action IN ('add_new', 'link_new_standard', 'update_existing_standard', 'skip', 'reject')),
  selected_candidate_fk INTEGER REFERENCES compound_candidates(id),
  matched_compound_fk INTEGER REFERENCES compounds(id),
  matched_standard_fk INTEGER REFERENCES standards(id),
  identity_confidence REAL CHECK (identity_confidence IS NULL OR identity_confidence BETWEEN 0 AND 1),
  metadata_completeness REAL CHECK (metadata_completeness IS NULL OR metadata_completeness BETWEEN 0 AND 1),
  duplicate_confidence REAL CHECK (duplicate_confidence IS NULL OR duplicate_confidence BETWEEN 0 AND 1),
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  deleted_at TEXT,
  UNIQUE(import_batch_fk, row_number)
);
-- statement-break

CREATE INDEX idx_standard_import_rows_batch
ON standard_import_rows(import_batch_fk, validation_status, row_number)
WHERE deleted_at IS NULL;
-- statement-break

CREATE TABLE validation_issues (
  id INTEGER PRIMARY KEY,
  import_batch_fk INTEGER NOT NULL REFERENCES import_batches(id) ON DELETE CASCADE,
  import_row_fk INTEGER REFERENCES standard_import_rows(id) ON DELETE CASCADE,
  issue_code TEXT NOT NULL,
  field_name TEXT,
  field_value TEXT,
  severity TEXT NOT NULL CHECK (severity IN ('error', 'warning', 'info')),
  message TEXT NOT NULL,
  created_at TEXT NOT NULL,
  resolved_at TEXT
);
-- statement-break

CREATE INDEX idx_validation_issues_batch
ON validation_issues(import_batch_fk, severity, import_row_fk);
-- statement-break

CREATE TABLE compound_candidates (
  id INTEGER PRIMARY KEY,
  candidate_id TEXT NOT NULL UNIQUE,
  import_row_fk INTEGER NOT NULL REFERENCES standard_import_rows(id) ON DELETE CASCADE,
  provider TEXT NOT NULL CHECK (provider IN ('project', 'pubchem', 'cir', 'manual')),
  source_identifier TEXT,
  preferred_name TEXT,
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
  match_evidence_json TEXT,
  confidence REAL CHECK (confidence IS NULL OR confidence BETWEEN 0 AND 1),
  selected INTEGER NOT NULL DEFAULT 0 CHECK (selected IN (0, 1)),
  cache_entry_fk INTEGER REFERENCES api_cache_entries(id),
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL
);
-- statement-break

CREATE INDEX idx_compound_candidates_row
ON compound_candidates(import_row_fk, confidence DESC);
-- statement-break

CREATE TABLE field_provenance (
  id INTEGER PRIMARY KEY,
  import_batch_fk INTEGER NOT NULL REFERENCES import_batches(id) ON DELETE CASCADE,
  import_row_fk INTEGER REFERENCES standard_import_rows(id) ON DELETE CASCADE,
  entity_type TEXT NOT NULL CHECK (entity_type IN ('import_row', 'compound', 'standard', 'solution')),
  entity_public_id TEXT,
  field_name TEXT NOT NULL,
  input_value TEXT,
  suggested_value TEXT,
  existing_value TEXT,
  final_value TEXT,
  source TEXT NOT NULL CHECK (source IN ('input', 'project', 'pubchem', 'cir', 'classyfire', 'manual', 'system')),
  source_identifier TEXT,
  retrieved_at TEXT,
  confidence REAL CHECK (confidence IS NULL OR confidence BETWEEN 0 AND 1),
  selected_by TEXT,
  selected_at TEXT,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  UNIQUE(import_row_fk, entity_type, field_name, source, source_identifier)
);
-- statement-break

CREATE INDEX idx_field_provenance_row
ON field_provenance(import_row_fk, entity_type, field_name);
-- statement-break

CREATE TABLE duplicate_matches (
  id INTEGER PRIMARY KEY,
  import_row_fk INTEGER NOT NULL REFERENCES standard_import_rows(id) ON DELETE CASCADE,
  matched_entity_type TEXT NOT NULL CHECK (matched_entity_type IN ('compound', 'standard')),
  matched_entity_public_id TEXT NOT NULL,
  match_type TEXT NOT NULL,
  score REAL CHECK (score IS NULL OR score BETWEEN 0 AND 1),
  evidence_json TEXT,
  decision TEXT CHECK (decision IS NULL OR decision IN ('link', 'update', 'ignore', 'reject')),
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  UNIQUE(import_row_fk, matched_entity_type, matched_entity_public_id, match_type)
);
-- statement-break

CREATE INDEX idx_duplicate_matches_row
ON duplicate_matches(import_row_fk, matched_entity_type, score DESC);
-- statement-break

CREATE TABLE api_cache_entries (
  id INTEGER PRIMARY KEY,
  provider TEXT NOT NULL CHECK (provider IN ('pubchem', 'cir', 'classyfire')),
  query_type TEXT NOT NULL,
  normalized_query TEXT NOT NULL,
  request_url TEXT,
  status_code INTEGER,
  response_relative_path TEXT,
  response_checksum_sha256 TEXT,
  retrieved_at TEXT NOT NULL,
  expires_at TEXT,
  error_message TEXT,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  UNIQUE(provider, query_type, normalized_query),
  CHECK (response_relative_path IS NULL OR (response_relative_path NOT LIKE '/%' AND response_relative_path NOT LIKE '%:\\%'))
);
-- statement-break

INSERT INTO id_sequences(entity_type, prefix, next_value, width) VALUES
('IMPORT_ROW', 'IMP', 1, 6),
('CANDIDATE', 'CAN', 1, 6);
