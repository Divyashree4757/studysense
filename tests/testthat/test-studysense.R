# =====================================================================
# tests/testthat/test-studysense.R  -  Tests for the 8 StudySense features
# Run: testthat::test_dir("tests/testthat")
# =====================================================================
library(testthat)
root <- normalizePath(file.path(testthat::test_path(), "..", ".."))
old <- setwd(root)
source("config/app_config.R")
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f)
con <- db_connect(modifyList(APP_CONFIG, list(sqlite_path = tempfile(fileext = ".sqlite"))))
invisible(capture.output(bootstrap_database(con)))
hist <- get_analysis_data(con)
latest <- get_analysis_data(con, latest_only = TRUE)
models <- train_models(latest)

test_that("SS-00 latest record per student keeps the core results unchanged", {
  expect_equal(nrow(latest), 150)
  expect_equal(nrow(hist), 750)
  expect_true(all(latest$Semester == 5))
  expect_equal(round(cor(latest$Study_Hours, latest$Academic_Performance), 4), 0.6897)
})

test_that("ATT-01 75% attendance arithmetic is exact", {
  expect_equal(classes_needed(40, 28), 8L)            # (28+8)/(40+8) = 75%
  expect_equal(classes_needed(40, 30), 0L)            # already exactly 75%
  expect_equal(classes_can_skip(40, 36), 8L)          # 36/(40+8) = 75%
  expect_equal(classes_can_skip(40, 29), 0L)
  p <- plan_remaining(44, 35, 20)
  expect_equal(p$must_attend, 13); expect_true((35 + 13) / (44 + 20) >= 0.75)
  expect_false(plan_remaining(40, 10, 5)$feasible)
  expect_equal(attendance_status(c(90, 77, 70, 50)), c("Safe", "Borderline", "Shortage", "Critical shortage"))
})
test_that("ATT-02 attendance edits validate input", {
  expect_error(save_attendance(con, "STU001", "Maths", 10, 12), "cannot be more")
  save_attendance(con, "STU001", "Maths", 10, 8)
  a <- get_attendance(con, "STU001"); expect_true("Maths" %in% a$subject)
  id <- a$attendance_id[a$subject == "Maths"]; mark_class(con, id, TRUE)
  a <- get_attendance(con, "STU001"); expect_equal(a$classes_attended[a$subject == "Maths"], 9)
})

test_that("DNA-01 K-Means gives distinct, data-backed profile names", {
  d <- run_study_dna(latest, 5)
  expect_equal(length(unique(d$profile_names)), 5)
  expect_equal(sum(d$centers$Students), 150)
  expect_true(d$silhouette > 0)
  expect_true(predict_profile(d, record_inputs_list(latest[1, ])) %in% d$profile_names)
})

test_that("FAC-01 factor detector finds shared and curved effects", {
  f <- detect_factors(latest)
  expect_true(all(c("Genuine driver", "Explained by other factors") %in% f$Verdict))
  sl <- f[f$var == "Sleep_Hours", ]
  expect_true(!is.na(sl$Optimum) && sl$Optimum > 6 && sl$Optimum < 9)   # generator peak is 7.5
})

test_that("ANO-01 anomalies have reasons, severities and suggestions", {
  a <- detect_anomalies(latest, hist)
  expect_gt(nrow(a), 0)
  expect_true(all(nzchar(a$Reason)) && all(nzchar(a$Suggestion)))
  expect_true(all(a$Severity %in% SEVERITY_LEVELS))
})

test_that("REC-01 recommendations are personal, prioritised and explained", {
  r1 <- generate_recommendations(latest[latest$Student_ID == "STU001", ], latest, models)
  r2 <- generate_recommendations(latest[latest$Student_ID == "STU002", ], latest, models)
  expect_false(identical(r1$Why, r2$Why))
  expect_true(all(nzchar(r1$Why)))
  expect_equal(as.character(r1$Priority), as.character(sort(r1$Priority)))
  save_recommendations(con, "STU001", 1, r1)
  expect_equal(nrow(get_recommendation_history(con, "STU001")), nrow(r1))
})

test_that("TWIN-01 simulation keeps real and simulated values apart", {
  real <- record_inputs_list(latest[1, ]); sim <- real; sim$Study_Hours <- real$Study_Hours + 2
  x <- simulate_scenario(models, real, sim)
  expect_gt(x$sim_est, x$real_est)                     # study hours has a positive coefficient
  expect_equal(real$Study_Hours, latest$Study_Hours[1]) # real record untouched
  g <- goal_seek(models, real, 80)
  expect_true(all(g$Achievable %in% c("Yes", "Not within realistic range", "No reliable effect in the model")))
  expect_true(all(is.na(g$Needed[g$Achievable == "No reliable effect in the model"])))
})

test_that("JRN-01 journey uses real records only", {
  s <- journey_summary(student_history(hist, "STU001"))
  expect_equal(s$semesters, 5)
  expect_null(journey_summary(student_history(latest, "STU001")[1, ]))   # one record -> no invented history
})

DBI::dbDisconnect(con)
setwd(old)
