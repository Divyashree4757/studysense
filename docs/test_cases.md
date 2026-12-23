# Test Cases

Environment used for the recorded results: R 4.3.3 on Ubuntu 24.04, Chromium (headless) driven by Playwright for the UI tests, and the bundled synthetic dataset (150 records). Run the unit tests yourself with `testthat::test_dir("tests/testthat")`, then fill the "Actual Output" column again on your own machine before submission.

## A. Automated unit & integration tests (`tests/testthat/test-backend.R`)
Result of the recorded run: **31 tests (21 core + 10 StudySense), 0 failures.**

| Test ID | Feature | Input | Expected Output | Actual Output | Status |
|---|---|---|---|---|---|
| DB-01 | Database bootstrap | Empty temporary DB | 7 tables, 5 users, 150 records | 7 tables, 5 users, 150 records | Pass |
| DB-04 | Demo accounts | Bootstrap, then run again | 1 admin, 2 teachers, 2 students linked to STU001/STU002; no duplicates | As expected | Pass |
| DB-02 | Student CRUD | Add, update, delete TST001 | Each step reflected in DB | As expected | Pass |
| DB-03 | DB constraints | Study_Hours = 30 | Insert rejected by CHECK | Error raised | Pass |
| SEC-01 | Password hashing | Stored hash for admin | Hash ≠ plain text; verify OK; wrong fails | As expected | Pass |
| SEC-02 | Login | Correct / wrong password | ok = TRUE / generic error | As expected | Pass |
| SEC-03 | SQL injection | `' OR '1'='1` as email & password | Login fails; no rows returned | Login failed, 0 rows | Pass |
| SEC-04 | Registration validation | Short password, duplicate email, bad email | All rejected | All rejected | Pass |
| SEC-05 | Role permissions | teacher→admin, student→students | Denied; student→prediction allowed | As expected | Pass |
| SEC-06 | Upload validation | .exe file, 10 MB CSV | Rejected; small .csv accepted | As expected | Pass |
| DATA-01 | Import & validation | sample_students_raw.csv | All columns found, 5 duplicates | 5 duplicates | Pass |
| DATA-02 | Cleaning | Raw sample | No NA, no duplicates, all in range, valid genders | As expected (149 rows) | Pass |
| DATA-03 | Column aliases | student_id, hours_studied, exam_score | Standard names | Student_ID, Study_Hours, Academic_Performance | Pass |
| STAT-01 | Descriptive stats | Sample data | Equal to base `mean()` / `sd()` | Equal | Pass |
| STAT-02 | Correlation | Sample data | Equal to `cor()`; correct strength labels | r = 0.6897 | Pass |
| STAT-03 | Hypothesis decision | Sample data; random noise | Decision follows p; noise → fail to reject | As expected | Pass |
| STAT-04 | Regression | Multiple model | 0 < R² < 1; adj. R² ≤ R² | R² = 0.710, adj. 0.700 | Pass |
| PRED-01 | Model training | Sample data | 2 models; predictions in 0-100 | LM 66.8, RF 65.2 | Pass |
| PRED-02 | Too little data | 10 rows | Clear error message | "At least 30 records are needed..." | Pass |
| PRED-03 | Metric formulas | actual (1,2,3), predicted (1,2,4) | MAE = 0.333, RMSE = 0.577 | Equal | Pass |
| RPT-01 | Reports | All 7 report types | PDF and Excel files created | All created (7-50 KB) | Pass |

## B. Functional / UI tests (browser, end-to-end)

| Test ID | Feature | Input | Expected Output | Actual Output | Status |
|---|---|---|---|---|---|
| UI-01 | Landing page | Open app URL | Hero, objectives, features, steps, benefits, footer | Displayed | Pass |
| UI-02 | Wrong login | admin + wrong password | "Invalid email or password." | Same message | Pass |
| UI-03 | Teacher login | teacher1 and teacher2 | Teacher dashboard: welcome banner, 8 KPIs, charts, support list | Displayed for both; 150 students, avg score 62.7 | Pass |
| UI-03b | Admin dashboard | admin | System KPIs, users-by-role chart, 14-day activity, log, academic snapshot | Displayed | Pass |
| UI-03c | Student dashboards | student1, student2 | Each sees only own record (STU001 / STU002) | Different data per student | Pass |
| UI-04 | All teacher pages | Open each menu item | No error messages | No errors on 10 pages | Pass |
| UI-05 | Upload & clean | sample_students_raw.csv | Cleaning log; 149 rows saved | "Saved 149 records as dataset #2." | Pass |
| UI-06 | Prediction | Default sliders, Predict | Two scores + explanation, saved to history | LM 60.4, RF 60.3, 2 rows in history | Pass |
| UI-07 | Report download | PDF, Excel, HTML, CSV | Four files download | 49 KB, 17 KB, 2.6 MB, 6 KB | Pass |
| UI-08 | Responsive design | 390 × 844 viewport | KPI cards in 2 columns, collapsible menu | As expected | Pass |
| UI-09 | Logout | Menu → Log out | Back to landing page | Landing shown | Pass |
| UI-10 | Admin panel | Admin login → Admin tabs | Users, permissions, activity, DB info | Displayed | Pass |
| UI-11 | Student role | student1 login | Only Dashboard, Prediction, Reports, profile menu | Exactly these | Pass |
| UI-12 | Student privacy | Student → Reports | Only own report / prediction summary | As expected | Pass |
| UI-13 | Registration | Weak password, then valid | Error, then "Account created" | As expected | Pass |

## C. Tests to run yourself before submission

| Test ID | Feature | Steps | Expected Output |
|---|---|---|---|
| M-01 | Login lockout | Enter a wrong password 5 times | "Too many failed attempts" for 60 s |
| M-02 | Deactivated user | Admin deactivates the teacher, who then tries to log in | "This account is deactivated" |
| M-03 | Change password | Profile → change → log out → log in with new password | Works; old password fails |
| M-04 | Excel upload | Save the template as .xlsx and upload it | Read correctly |
| M-05 | Filters | Dashboard → Gender = Female | All KPIs and charts change |
| M-06 | Chart download | Click the camera icon on any chart | PNG downloaded |
| M-07 | Deployed app | Repeat UI-01 to UI-13 on the public link | Same results |

## D. StudySense Lab tests (`tests/testthat/test-studysense.R` and browser)

| Test ID | Feature | Input | Expected Output | Actual Output | Status |
|---|---|---|---|---|---|
| SS-00 | Latest-record analysis | 750 records (5 semesters) | 150 latest rows; r(study, score) unchanged | 150 rows; r = 0.6897 | Pass |
| ATT-01 | 75% arithmetic | H=40, A=28 / H=40, A=36 / 20 upcoming for 35/44 | Need 8 / can skip 8 / attend 13 | 8 / 8 / 13 | Pass |
| ATT-02 | Attendance editing | attended > held; mark present | Rejected; count +1 | As expected | Pass |
| DNA-01 | K-Means profiles | 150 students, k = 5 | 5 distinct names, all students assigned | As expected (silhouette 0.21) | Pass |
| FAC-01 | Hidden factors | Sample data | Shared effects found; sleep optimum 6-9 h | Assignments & study days shared; sleep optimum 7.8 h | Pass |
| ANO-01 | Anomalies | Sample data + history | Each flag has reason, severity, suggestion | As expected | Pass |
| REC-01 | Recommender | STU001 vs STU002 | Different, explained, sorted by priority; saved to history | As expected | Pass |
| TWIN-01 | Digital twin | +2 study hours | Twin estimate higher; real record unchanged; unreliable goals blank | As expected | Pass |
| JRN-01 | Journey | 5 semesters / 1 record | Summary / no invented history | As expected | Pass |
| UI-SS | All 8 features | teacher1, student1, admin | Pages load without errors; students see only own data and not features 3-4 | 0 errors | Pass |
