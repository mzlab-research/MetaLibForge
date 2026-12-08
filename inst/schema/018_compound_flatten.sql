ALTER TABLE compounds ADD COLUMN supplier TEXT;
-- statement-break

ALTER TABLE compounds ADD COLUMN purity_value REAL
  CHECK (purity_value IS NULL OR (purity_value >= 0 AND purity_value <= 100));
-- statement-break

ALTER TABLE compounds ADD COLUMN purity_unit TEXT;
-- statement-break

ALTER TABLE compounds ADD COLUMN standard_storage_condition TEXT;
-- statement-break

ALTER TABLE compounds ADD COLUMN solution_name TEXT;
-- statement-break

ALTER TABLE compounds ADD COLUMN concentration_value REAL
  CHECK (concentration_value IS NULL OR concentration_value >= 0);
-- statement-break

ALTER TABLE compounds ADD COLUMN concentration_unit TEXT;
-- statement-break

ALTER TABLE compounds ADD COLUMN solvent TEXT;
-- statement-break

ALTER TABLE compounds ADD COLUMN preparation_date TEXT;
-- statement-break

ALTER TABLE compounds ADD COLUMN solution_storage_condition TEXT;
-- statement-break

ALTER TABLE compounds ADD COLUMN notes TEXT;
-- statement-break

UPDATE compounds
SET
  supplier = COALESCE(supplier, (
    SELECT s.supplier FROM standards s
    WHERE s.compound_fk = compounds.id AND s.deleted_at IS NULL
    ORDER BY s.id LIMIT 1
  )),
  purity_value = COALESCE(purity_value, (
    SELECT s.purity_value FROM standards s
    WHERE s.compound_fk = compounds.id AND s.deleted_at IS NULL
    ORDER BY s.id LIMIT 1
  )),
  purity_unit = COALESCE(purity_unit, (
    SELECT s.purity_unit FROM standards s
    WHERE s.compound_fk = compounds.id AND s.deleted_at IS NULL
    ORDER BY s.id LIMIT 1
  )),
  standard_storage_condition = COALESCE(standard_storage_condition, (
    SELECT s.storage_condition FROM standards s
    WHERE s.compound_fk = compounds.id AND s.deleted_at IS NULL
    ORDER BY s.id LIMIT 1
  )),
  notes = COALESCE(notes, (
    SELECT s.notes FROM standards s
    WHERE s.compound_fk = compounds.id AND s.deleted_at IS NULL
    ORDER BY s.id LIMIT 1
  ))
WHERE deleted_at IS NULL;
-- statement-break

UPDATE compounds
SET
  solution_name = COALESCE(solution_name, (
    SELECT sol.solution_name FROM standards s
    JOIN standard_solutions sol ON sol.standard_fk = s.id AND sol.deleted_at IS NULL
    WHERE s.compound_fk = compounds.id AND s.deleted_at IS NULL
    ORDER BY s.id, sol.id LIMIT 1
  )),
  concentration_value = COALESCE(concentration_value, (
    SELECT sol.concentration_value FROM standards s
    JOIN standard_solutions sol ON sol.standard_fk = s.id AND sol.deleted_at IS NULL
    WHERE s.compound_fk = compounds.id AND s.deleted_at IS NULL
    ORDER BY s.id, sol.id LIMIT 1
  )),
  concentration_unit = COALESCE(concentration_unit, (
    SELECT sol.concentration_unit FROM standards s
    JOIN standard_solutions sol ON sol.standard_fk = s.id AND sol.deleted_at IS NULL
    WHERE s.compound_fk = compounds.id AND s.deleted_at IS NULL
    ORDER BY s.id, sol.id LIMIT 1
  )),
  solvent = COALESCE(solvent, (
    SELECT sol.solvent FROM standards s
    JOIN standard_solutions sol ON sol.standard_fk = s.id AND sol.deleted_at IS NULL
    WHERE s.compound_fk = compounds.id AND s.deleted_at IS NULL
    ORDER BY s.id, sol.id LIMIT 1
  )),
  preparation_date = COALESCE(preparation_date, (
    SELECT sol.preparation_date FROM standards s
    JOIN standard_solutions sol ON sol.standard_fk = s.id AND sol.deleted_at IS NULL
    WHERE s.compound_fk = compounds.id AND s.deleted_at IS NULL
    ORDER BY s.id, sol.id LIMIT 1
  )),
  solution_storage_condition = COALESCE(solution_storage_condition, (
    SELECT sol.storage_condition FROM standards s
    JOIN standard_solutions sol ON sol.standard_fk = s.id AND sol.deleted_at IS NULL
    WHERE s.compound_fk = compounds.id AND s.deleted_at IS NULL
    ORDER BY s.id, sol.id LIMIT 1
  ))
WHERE deleted_at IS NULL;
-- statement-break

UPDATE standards SET deleted_at = datetime('now') WHERE deleted_at IS NULL;
-- statement-break

UPDATE standard_solutions SET deleted_at = datetime('now') WHERE deleted_at IS NULL;
-- statement-break

DROP TRIGGER IF EXISTS trg_standard_commit_locks_method;
-- statement-break

CREATE TRIGGER trg_compound_commit_locks_method
AFTER INSERT ON compounds
WHEN NEW.deleted_at IS NULL
  AND EXISTS (SELECT 1 FROM projects WHERE id = 1 AND method_locked = 0)
BEGIN
  UPDATE projects
  SET method_locked = 1,
      method_locked_at = COALESCE(method_locked_at, NEW.created_at),
      updated_at = NEW.created_at
  WHERE id = 1;

  INSERT INTO audit_events(
    project_fk, event_type, entity_type, entity_public_id, actor, details_json, created_at
  ) VALUES (
    1, 'method_locked', 'compound', NEW.compound_id, 'system',
    '{"reason":"first_compound_committed"}', NEW.created_at
  );
END;
-- statement-break

CREATE UNIQUE INDEX idx_compound_name_active
ON compounds(project_fk, preferred_name) WHERE deleted_at IS NULL;
