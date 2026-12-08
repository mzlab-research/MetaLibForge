INSERT OR IGNORE INTO id_sequences(entity_type, prefix, next_value, width) VALUES
('EIC_CANDIDATE_REVIEW', 'ECR', 1, 8),
('ION_TARGET_REVIEW', 'ITR', 1, 6);
-- statement-break

CREATE TABLE eic_candidate_reviews (
  id INTEGER PRIMARY KEY,
  eic_review_id TEXT NOT NULL UNIQUE,
  candidate_match_fk INTEGER NOT NULL UNIQUE REFERENCES ion_peak_candidate_matches(id) ON DELETE CASCADE,
  decision TEXT NOT NULL CHECK (decision IN ('undecided', 'accepted', 'rejected')),
  rejection_reason TEXT CHECK (
    rejection_reason IS NULL OR rejection_reason IN (
      'wrong_rt', 'poor_peak_shape', 'intensity_too_low', 'mass_error_too_high',
      'likely_interference', 'duplicate_detection', 'wrong_mapping', 'other'
    )
  ),
  review_note TEXT,
  observed_rt_min REAL CHECK (observed_rt_min IS NULL OR observed_rt_min >= 0),
  observed_peak_rt_min REAL CHECK (observed_peak_rt_min IS NULL OR observed_peak_rt_min >= 0),
  observed_peak_rt_max REAL CHECK (observed_peak_rt_max IS NULL OR observed_peak_rt_max >= 0),
  observed_mz REAL CHECK (observed_mz IS NULL OR observed_mz > 0),
  reference_rt_at_review REAL CHECK (reference_rt_at_review IS NULL OR reference_rt_at_review >= 0),
  reviewed_by TEXT,
  reviewed_at TEXT,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL
);
-- statement-break

CREATE INDEX idx_eic_candidate_review_decision
ON eic_candidate_reviews(decision, updated_at);
-- statement-break

CREATE TABLE ion_target_reviews (
  id INTEGER PRIMARY KEY,
  ion_target_review_id TEXT NOT NULL UNIQUE,
  ion_target_fk INTEGER NOT NULL UNIQUE REFERENCES ion_targets(id),
  status TEXT NOT NULL CHECK (
    status IN ('not_started', 'needs_review', 'accepted', 'not_detected', 'not_measured', 'blocked')
  ),
  review_note TEXT,
  reviewed_by TEXT,
  reviewed_at TEXT,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL
);
-- statement-break

CREATE INDEX idx_ion_target_review_status
ON ion_target_reviews(status, updated_at);
