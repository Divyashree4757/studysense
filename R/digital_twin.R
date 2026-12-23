# =====================================================================
# R/digital_twin.R  -  Features 2 and 6: What-If Simulator & Digital Twin
# Both use the trained regression model. Every simulated value is a
# HYPOTHETICAL ESTIMATE, kept separate from the student's real record.
# =====================================================================

TWIN_VARS <- PREDICTORS
TWIN_LIMITS <- list(Study_Hours = c(0, 12), Attendance = c(0, 100), Sleep_Hours = c(3, 12),
                    Assignment_Completion = c(0, 100), Previous_Scores = c(0, 100), Study_Days = c(0, 7))

record_inputs_list <- function(rec) {
  out <- lapply(c(PREDICTORS, "Study_Days", "Academic_Performance"), function(v) {
    x <- rec[[v]]; if (is.null(x) || !length(x)) NA_real_ else as.numeric(x[1]) })
  stats::setNames(out, c(PREDICTORS, "Study_Days", "Academic_Performance"))
}

#' Compare the real profile with a simulated one
simulate_scenario <- function(models, real, sim) {
  p_real <- predict_score(models, real[PREDICTORS]); p_sim <- predict_score(models, sim[PREDICTORS])
  changes <- do.call(rbind, lapply(c(PREDICTORS, "Study_Days"), function(v) {
    a <- real[[v]]; b <- sim[[v]]
    data.frame(Indicator = unname(VAR_LABELS[[v]]), Real = a, Simulated = b,
               Change = if (is.na(a) || is.na(b)) NA else b - a, stringsAsFactors = FALSE)
  }))
  list(real_est = p_real$linear, sim_est = p_sim$linear, diff = p_sim$linear - p_real$linear,
       real_rf = p_real$random_forest, sim_rf = p_sim$random_forest, changes = changes,
       contrib = explain_prediction(models, sim[PREDICTORS]))
}

#' How the estimate changes as ONE input moves across its range, others fixed
sensitivity_curve <- function(models, base, var, n = 40) {
  rg <- TWIN_LIMITS[[var]]; xs <- seq(rg[1], rg[2], length.out = n)
  ys <- vapply(xs, function(x) { b <- base; b[[var]] <- x; predict_score(models, b[PREDICTORS])$linear }, numeric(1))
  data.frame(x = xs, estimate = ys)
}

#' Goal seek: change needed in each single input to reach a target estimate
goal_seek <- function(models, base, target) {
  cf <- stats::coef(models$lm)[-1]; now <- predict_score(models, base[PREDICTORS])$linear
  pv <- summary(models$lm)$coefficients[-1, 4]
  do.call(rbind, lapply(names(cf), function(v) {
    need <- (target - now) / cf[[v]]; new <- base[[v]] + need; rg <- TWIN_LIMITS[[v]]
    if (pv[[v]] >= APP_CONFIG$alpha) { need <- NA; new <- NA }
    data.frame(Indicator = unname(VAR_LABELS[[v]]), Current = round(base[[v]], 1), Needed = round(new, 1),
               Change = round(need, 1),
               Achievable = if (pv[[v]] >= APP_CONFIG$alpha) "No reliable effect in the model"
                                            else if (new >= rg[1] && new <= rg[2]) "Yes" else "Not within realistic range",
               stringsAsFactors = FALSE)
  }))
}

save_twin <- function(con, student_id, user_id, name, sim, real_score, twin_score) {
  db_execute(con, "INSERT INTO twin_scenarios (student_id, user_id, name, inputs, real_score, twin_score, created_at)
                   VALUES (?, ?, ?, ?, ?, ?, ?)",
             list(student_id, as.integer(user_id), sanitize_text(name, 60),
                  as.character(jsonlite::toJSON(sim, auto_unbox = TRUE)), real_score, twin_score, now_text()))
}

get_twins <- function(con, student_id) {
  db_query(con, "SELECT scenario_id, name, ROUND(real_score, 1) AS real_estimate, ROUND(twin_score, 1) AS twin_estimate,
                        inputs, created_at FROM twin_scenarios WHERE student_id = ? ORDER BY scenario_id DESC", list(student_id))
}
