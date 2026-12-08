ALTER TABLE standard_import_rows ADD COLUMN metabolite_type TEXT;
-- statement-break

ALTER TABLE standard_import_rows ADD COLUMN exact_mass TEXT;
-- statement-break

ALTER TABLE standard_import_rows ADD COLUMN reference_rt_min TEXT;
-- statement-break

ALTER TABLE compounds ADD COLUMN metabolite_type TEXT
  CHECK (metabolite_type IS NULL OR metabolite_type IN ('standards', 'reference standards'));
-- statement-break

UPDATE compounds
SET metabolite_type = COALESCE(metabolite_type, 'standards')
WHERE deleted_at IS NULL;
