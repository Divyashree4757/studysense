-- =====================================================================
-- database/schema.sql  (PostgreSQL - for cloud deployment)
-- Creates all tables for the Student Academic Performance Analysis System.
-- Used automatically when DB_DRIVER=postgres. Safe to run many times
-- because every statement uses IF NOT EXISTS.
-- =====================================================================

CREATE TABLE IF NOT EXISTS users (
  user_id       SERIAL PRIMARY KEY,
  full_name     TEXT NOT NULL,
  email         TEXT NOT NULL UNIQUE,
  password_hash TEXT NOT NULL,
  role          TEXT NOT NULL CHECK (role IN ('admin','teacher','student')),
  is_active     INTEGER NOT NULL DEFAULT 1 CHECK (is_active IN (0,1)),
  created_at    TEXT NOT NULL DEFAULT (to_char(now(), 'YYYY-MM-DD HH24:MI:SS')),
  last_login    TEXT
);

CREATE TABLE IF NOT EXISTS students (
  student_id  TEXT PRIMARY KEY,
  user_id     INTEGER UNIQUE REFERENCES users(user_id) ON DELETE SET NULL,
  full_name   TEXT NOT NULL,
  gender      TEXT CHECK (gender IN ('Male','Female','Other')),
  department  TEXT,
  semester    INTEGER CHECK (semester BETWEEN 1 AND 8),
  created_at  TEXT NOT NULL DEFAULT (to_char(now(), 'YYYY-MM-DD HH24:MI:SS'))
);

CREATE TABLE IF NOT EXISTS uploaded_datasets (
  dataset_id    SERIAL PRIMARY KEY,
  file_name     TEXT NOT NULL,
  uploaded_by   INTEGER REFERENCES users(user_id) ON DELETE SET NULL,
  n_rows        INTEGER NOT NULL,
  n_cols        INTEGER NOT NULL,
  n_missing     INTEGER NOT NULL DEFAULT 0,
  n_duplicates  INTEGER NOT NULL DEFAULT 0,
  is_cleaned    INTEGER NOT NULL DEFAULT 0 CHECK (is_cleaned IN (0,1)),
  is_synthetic  INTEGER NOT NULL DEFAULT 0 CHECK (is_synthetic IN (0,1)),
  uploaded_at   TEXT NOT NULL DEFAULT (to_char(now(), 'YYYY-MM-DD HH24:MI:SS'))
);

CREATE TABLE IF NOT EXISTS academic_records (
  record_id              SERIAL PRIMARY KEY,
  student_id             TEXT NOT NULL REFERENCES students(student_id) ON DELETE CASCADE,
  dataset_id             INTEGER REFERENCES uploaded_datasets(dataset_id) ON DELETE SET NULL,
  study_hours            DOUBLE PRECISION NOT NULL CHECK (study_hours BETWEEN 0 AND 16),
  attendance             DOUBLE PRECISION NOT NULL CHECK (attendance BETWEEN 0 AND 100),
  sleep_hours            DOUBLE PRECISION NOT NULL CHECK (sleep_hours BETWEEN 0 AND 14),
  assignment_completion  DOUBLE PRECISION NOT NULL CHECK (assignment_completion BETWEEN 0 AND 100),
  previous_scores        DOUBLE PRECISION NOT NULL CHECK (previous_scores BETWEEN 0 AND 100),
  academic_performance   DOUBLE PRECISION NOT NULL CHECK (academic_performance BETWEEN 0 AND 100),
  semester               INTEGER CHECK (semester BETWEEN 1 AND 8),
  study_days             DOUBLE PRECISION CHECK (study_days BETWEEN 0 AND 7),
  recorded_at            TEXT NOT NULL DEFAULT (to_char(now(), 'YYYY-MM-DD HH24:MI:SS'))
);

CREATE TABLE IF NOT EXISTS analysis_history (
  analysis_id    SERIAL PRIMARY KEY,
  user_id        INTEGER REFERENCES users(user_id) ON DELETE SET NULL,
  dataset_id     INTEGER REFERENCES uploaded_datasets(dataset_id) ON DELETE SET NULL,
  analysis_type  TEXT NOT NULL CHECK (analysis_type IN
                  ('descriptive','correlation','hypothesis','regression','prediction','report')),
  summary        TEXT,
  created_at     TEXT NOT NULL DEFAULT (to_char(now(), 'YYYY-MM-DD HH24:MI:SS'))
);

CREATE TABLE IF NOT EXISTS predictions (
  prediction_id          SERIAL PRIMARY KEY,
  user_id                INTEGER REFERENCES users(user_id) ON DELETE SET NULL,
  student_id             TEXT REFERENCES students(student_id) ON DELETE SET NULL,
  model_type             TEXT NOT NULL CHECK (model_type IN ('linear','random_forest')),
  study_hours            DOUBLE PRECISION NOT NULL,
  attendance             DOUBLE PRECISION NOT NULL,
  sleep_hours            DOUBLE PRECISION NOT NULL,
  assignment_completion  DOUBLE PRECISION NOT NULL,
  previous_scores        DOUBLE PRECISION NOT NULL,
  predicted_score        DOUBLE PRECISION NOT NULL,
  created_at             TEXT NOT NULL DEFAULT (to_char(now(), 'YYYY-MM-DD HH24:MI:SS'))
);

CREATE TABLE IF NOT EXISTS activity_log (
  log_id      SERIAL PRIMARY KEY,
  user_id     INTEGER REFERENCES users(user_id) ON DELETE SET NULL,
  action      TEXT NOT NULL,
  details     TEXT,
  created_at  TEXT NOT NULL DEFAULT (to_char(now(), 'YYYY-MM-DD HH24:MI:SS'))
);

-- StudySense features ---------------------------------------------------
CREATE TABLE IF NOT EXISTS attendance_subjects (
  attendance_id     SERIAL PRIMARY KEY,
  student_id        TEXT NOT NULL REFERENCES students(student_id) ON DELETE CASCADE,
  subject           TEXT NOT NULL,
  classes_held      INTEGER NOT NULL CHECK (classes_held >= 0),
  classes_attended  INTEGER NOT NULL CHECK (classes_attended >= 0 AND classes_attended <= classes_held),
  updated_at        TEXT NOT NULL DEFAULT (to_char(now(), 'YYYY-MM-DD HH24:MI:SS')),
  UNIQUE (student_id, subject)
);

CREATE TABLE IF NOT EXISTS recommendation_history (
  rec_id          SERIAL PRIMARY KEY,
  student_id      TEXT NOT NULL REFERENCES students(student_id) ON DELETE CASCADE,
  generated_by    INTEGER REFERENCES users(user_id) ON DELETE SET NULL,
  priority        TEXT NOT NULL CHECK (priority IN ('High','Medium','Low')),
  area            TEXT NOT NULL,
  recommendation  TEXT NOT NULL,
  reason          TEXT,
  created_at      TEXT NOT NULL DEFAULT (to_char(now(), 'YYYY-MM-DD HH24:MI:SS'))
);

CREATE TABLE IF NOT EXISTS twin_scenarios (
  scenario_id  SERIAL PRIMARY KEY,
  student_id   TEXT NOT NULL REFERENCES students(student_id) ON DELETE CASCADE,
  user_id      INTEGER REFERENCES users(user_id) ON DELETE SET NULL,
  name         TEXT NOT NULL,
  inputs       TEXT NOT NULL,
  real_score   DOUBLE PRECISION,
  twin_score   DOUBLE PRECISION,
  created_at   TEXT NOT NULL DEFAULT (to_char(now(), 'YYYY-MM-DD HH24:MI:SS'))
);

CREATE INDEX IF NOT EXISTS idx_attendance_student ON attendance_subjects(student_id);
CREATE INDEX IF NOT EXISTS idx_recs_student ON recommendation_history(student_id);
CREATE INDEX IF NOT EXISTS idx_records_student  ON academic_records(student_id);
CREATE INDEX IF NOT EXISTS idx_records_dataset  ON academic_records(dataset_id);
CREATE INDEX IF NOT EXISTS idx_history_user     ON analysis_history(user_id);
CREATE INDEX IF NOT EXISTS idx_predictions_user ON predictions(user_id);
CREATE INDEX IF NOT EXISTS idx_activity_time    ON activity_log(created_at);
