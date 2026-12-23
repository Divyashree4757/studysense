# System Architecture

## 1. Layers

```
┌──────────────────────────── Browser ────────────────────────────┐
│ HTML5 + Bootstrap 5 (bslib) + CSS + JavaScript + Plotly + DT     │
└───────────────▲──────────────────────────────┬───────────────────┘
                │ outputs (HTML, JSON charts)  │ inputs (clicks, forms, files)
                │        WebSocket (Shiny)     ▼
┌──────────────────────── R Shiny server (app.R) ──────────────────┐
│ Page modules: modules/mod_*.R   (UI + server per page)           │
│   ↓ call                                                         │
│ Backend functions: R/*.R                                          │
│   authentication · validation · import · cleaning · processing    │
│   correlation · statistics · regression · prediction · insights   │
│   report generation                                               │
└───────────────▲──────────────────────────────┬───────────────────┘
                │ data frames                  │ parameterized SQL (DBI)
┌───────────────┴──────────────── Database ────▼───────────────────┐
│ SQLite (local: database/app.sqlite)  or  PostgreSQL (cloud)       │
│ users · students · academic_records · uploaded_datasets           │
│ analysis_history · predictions · activity_log                     │
└───────────────────────────────────────────────────────────────────┘
```

## 2. How the frontend and backend communicate

Shiny keeps a WebSocket connection open between the browser and an R session on the server.

1. The user moves a slider or clicks a button. The browser sends the new **input** value to R.
2. Every **reactive expression** that uses that input is marked out of date and recalculated. For example, `all_data()` → `apply_filters()` → `dashboard_kpis()`.
3. The affected **outputs** (charts, tables, text) are re-rendered and sent back. Only those parts of the page change; there is no page reload.

There is no separate REST API. The module server functions are the backend controllers.

## 3. How R talks to the database

- `db_connect()` opens one shared connection when the app starts. For SQLite it also turns on foreign keys and WAL mode.
- Every query goes through `db_query()` / `db_execute()` with `?` placeholders. User input is passed separately as parameters, so it can never change the SQL (SQL-injection protection).
- Multi-step writes (dataset import, deleting a dataset, linking accounts) run inside `DBI::dbWithTransaction()`, so they save completely or not at all.
- A counter (`data_ver`) increases after each write. Every reactive that reads records depends on it, so all pages refresh automatically.

## 4. Data flow for an uploaded dataset

```
Upload file → validate_upload_file() (type, size, signature)
           → read_dataset() (all text) → standardise_columns()
           → validate_columns() + validate_ranges()      [shown to the user]
           → clean_dataset() (IDs, duplicates, gender, numeric, ranges, missing, outliers) → cleaning log
           → import_dataset_to_db() in one transaction   → uploaded_datasets + students + academic_records
           → data_ver + 1 → dashboard, charts, statistics and models update
```

## 5. Database design (ER summary)

```
users (1) ──── (0..1) students (1) ──── (many) academic_records (many) ──── (0..1) uploaded_datasets
  │                                                                                   │
  ├──── (many) analysis_history ──────────────────────────────────────────────────────┘
  ├──── (many) predictions ──── (0..1) students
  └──── (many) activity_log
```

| Table | Primary key | Foreign keys | Key constraints |
|---|---|---|---|
| users | user_id | - | email UNIQUE; role IN (admin, teacher, student); is_active 0/1 |
| students | student_id | user_id → users (SET NULL) | user_id UNIQUE; gender IN (...); semester 1-8 |
| uploaded_datasets | dataset_id | uploaded_by → users | is_cleaned/is_synthetic 0/1 |
| academic_records | record_id | student_id → students (CASCADE), dataset_id → uploaded_datasets | CHECK ranges on all six numbers |
| analysis_history | analysis_id | user_id, dataset_id | analysis_type IN (...) |
| predictions | prediction_id | user_id, student_id | model_type IN (linear, random_forest) |
| activity_log | log_id | user_id | - |

Indexes: `academic_records(student_id)`, `academic_records(dataset_id)`, `analysis_history(user_id)`, `predictions(user_id)`, `activity_log(created_at)`.

Full SQL: `database/schema.sql`.

## 6. Security design

| Threat | Protection |
|---|---|
| Password theft | `sodium::password_store()` (Argon2id, salted); plain text is never stored or logged |
| Guessing passwords | Generic error message; 5 failures lock the login form for 60 s per session; failures are logged |
| SQL injection | Parameterized queries only; table names checked against a whitelist |
| Unauthorised pages | Menu built from `ROLE_PAGES`, **and** each module re-checks the role on the server with `require_role()` / `allowed()` |
| Malicious uploads | Extension whitelist, 5 MB limit (`shiny.maxRequestSize`), xlsx signature check, binary-content check for CSV, 50,000-row limit, read-only parsing (no code executed) |
| HTML injection | Free-text inputs pass through `sanitize_text()`; DT escapes table content |
| Leaking internals | `shiny.sanitize.errors = TRUE`; the admin panel shows no paths or credentials |
| Secrets in code | Passwords and database credentials come from `.Renviron`, which is git-ignored |

## 7. Statistical methods

- **Descriptive statistics:** mean, median, mode, min, max, SD, variance, skewness (`psych::skew`)
- **Correlation:** Pearson (linear) and Spearman (rank) with `cor.test()`; strength bands 0.1 / 0.3 / 0.5 / 0.7
- **Hypothesis test:** H0: rho = 0 vs H1: rho ≠ 0, two-sided Pearson t-test, alpha = 0.05; extra Welch t-test above vs below the median study time
- **Regression:** `lm()`. Simple (score ~ study hours) and multiple (5 predictors), with coefficients, 95% CIs, R², adjusted R², F-test, residual plots, Q-Q plot, Shapiro-Wilk test and VIF
- **Prediction:** `caret::createDataPartition` 80/20 split (seed 2026); Linear Regression vs Random Forest (300 trees); RMSE, MAE and R² on the test set; variable importance (|t| and %IncMSE); per-input contribution = coefficient × (value − training mean)
