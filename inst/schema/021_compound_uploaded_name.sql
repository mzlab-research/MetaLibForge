ALTER TABLE compounds ADD COLUMN uploaded_name TEXT;
-- statement-break

UPDATE compounds
SET uploaded_name = (
  SELECT sir.name
  FROM standard_import_rows sir
  WHERE sir.committed_compound_fk = compounds.id
    AND sir.deleted_at IS NULL
    AND sir.name IS NOT NULL
    AND TRIM(sir.name) != ''
  ORDER BY sir.id
  LIMIT 1
)
WHERE uploaded_name IS NULL;
-- statement-break

UPDATE compounds
SET uploaded_name = preferred_name
WHERE uploaded_name IS NULL OR TRIM(uploaded_name) = '';
