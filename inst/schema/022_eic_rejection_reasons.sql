CREATE TABLE eic_candidate_reviews_v022 (
  id INTEGER PRIMARY KEY,
  eic_review_id TEXT NOT NULL UNIQUE,
  candidate_match_fk INTEGER NOT NULL UNIQUE REFERENCES ion_peak_candidate_matches(id) ON DELETE CASCADE,
  decision TEXT NOT NULL CHECK (decision IN ('undecided', 'accepted', 'accepted_ms2_only', 'rejected')),
  rejection_reason TEXT CHECK (
    rejection_reason IS NULL OR rejection_reason IN (
      'wrong_rt', 'poor_peak_shape', 'intensity_too_low', 'mass_error_too_high',
      'likely_interference', 'duplicate_detection', 'not_selected', 'wrong_mapping',
      'ms2_signal_too_low', 'ms2_precursor_only', 'ms2_explainability_poor', 'other'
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

INSERT INTO eic_candidate_reviews_v022 SELECT * FROM eic_candidate_reviews;
-- statement-break

DROP TABLE eic_candidate_reviews;
-- statement-break

ALTER TABLE eic_candidate_reviews_v022 RENAME TO eic_candidate_reviews;
-- statement-break

CREATE INDEX idx_eic_candidate_review_decision ON eic_candidate_reviews(decision, updated_at);
