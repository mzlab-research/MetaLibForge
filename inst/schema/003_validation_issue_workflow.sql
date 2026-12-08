ALTER TABLE validation_issues ADD COLUMN issue_type TEXT;
-- statement-break

ALTER TABLE validation_issues ADD COLUMN duplicate_group_id TEXT;
-- statement-break

ALTER TABLE validation_issues ADD COLUMN routed_to TEXT NOT NULL DEFAULT 'validate'
  CHECK (routed_to IN ('validate', 'enrich', 'review'));
-- statement-break

ALTER TABLE validation_issues ADD COLUMN action_status TEXT NOT NULL DEFAULT 'pending'
  CHECK (action_status IN ('pending', 'routed', 'resolved', 'ignored'));
-- statement-break

ALTER TABLE validation_issues ADD COLUMN resolution_note TEXT;
-- statement-break

ALTER TABLE validation_issues ADD COLUMN resolved_by TEXT;
-- statement-break

ALTER TABLE standard_import_rows ADD COLUMN validation_disposition TEXT NOT NULL DEFAULT 'included'
  CHECK (validation_disposition IN ('included', 'excluded'));
-- statement-break

ALTER TABLE standard_import_rows ADD COLUMN disposition_note TEXT;
-- statement-break

ALTER TABLE standard_import_rows ADD COLUMN disposition_at TEXT;
-- statement-break

UPDATE validation_issues SET
  issue_type = CASE issue_code
    WHEN 'required_name' THEN 'Missing required name'
    WHEN 'placeholder_value' THEN 'Non-standard missing value'
    WHEN 'invalid_compound_id_format' THEN 'Invalid Compound ID format'
    WHEN 'invalid_standard_id_format' THEN 'Invalid Standard ID format'
    WHEN 'compound_id_not_found' THEN 'Compound ID not found'
    WHEN 'standard_id_not_found' THEN 'Standard ID not found'
    WHEN 'existing_id_conflict' THEN 'Existing ID conflict'
    WHEN 'update_id_required' THEN 'Missing Existing ID'
    WHEN 'invalid_inchikey' THEN 'Invalid InChIKey format'
    WHEN 'invalid_cas' THEN 'Invalid CAS'
    WHEN 'invalid_pubchem_cid' THEN 'Invalid PubChem CID'
    WHEN 'invalid_purity' THEN 'Invalid purity format'
    WHEN 'invalid_concentration' THEN 'Invalid concentration format'
    WHEN 'missing_concentration_unit' THEN 'Missing concentration unit'
    WHEN 'missing_concentration_value' THEN 'Missing concentration value'
    WHEN 'invalid_date' THEN 'Invalid date format'
    WHEN 'name_only' THEN 'Name only'
    WHEN 'salt_or_solvate_name' THEN 'Salt or solvate'
    WHEN 'multicomponent_smiles' THEN 'Multicomponent structure'
    WHEN 'duplicate_source_record_id' THEN 'Duplicate Source ID'
    WHEN 'within_file_compound_duplicate' THEN 'Duplicate Compound within file'
    WHEN 'within_file_standard_duplicate' THEN 'Duplicate Standard within file'
    WHEN 'missing_required_column' THEN 'Missing required column'
    WHEN 'unknown_columns' THEN 'Unrecognized columns present'
    ELSE issue_code
  END,
  routed_to = CASE
    WHEN severity = 'error' THEN 'validate'
    WHEN issue_code = 'name_only' THEN 'enrich'
    WHEN issue_code IN ('salt_or_solvate_name', 'multicomponent_smiles', 'within_file_compound_duplicate', 'within_file_standard_duplicate') THEN 'review'
    ELSE 'validate'
  END,
  action_status = CASE
    WHEN severity = 'warning' AND issue_code IN ('name_only', 'salt_or_solvate_name', 'multicomponent_smiles', 'within_file_compound_duplicate', 'within_file_standard_duplicate') THEN 'routed'
    ELSE 'pending'
  END;
-- statement-break

CREATE INDEX idx_validation_issues_workflow
ON validation_issues(import_batch_fk, severity, issue_code, duplicate_group_id, routed_to, action_status);
-- statement-break

CREATE INDEX idx_standard_import_rows_disposition
ON standard_import_rows(import_batch_fk, validation_disposition, validation_status, row_number)
WHERE deleted_at IS NULL;
