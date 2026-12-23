# =====================================================================
# R/regression.R  -  Linear regression and model diagnostics
# =====================================================================

# Simple regression: Academic_Performance ~ Study_Hours
fit_simple_regression <- function(df) {
  stats::lm(Academic_Performance ~ Study_Hours, data = df)
}

# Multiple regression with all five predictors
fit_multiple_regression <- function(df) {
  stats::lm(Academic_Performance ~ Study_Hours + Attendance + Sleep_Hours +
              Assignment_Completion + Previous_Scores, data = df)
}

# Coefficient table with 95% confidence intervals
regression_table <- function(model, alpha = APP_CONFIG$alpha) {
  t <- broom::tidy(model, conf.int = TRUE, conf.level = 1 - alpha)
  data.frame(Term = t$term, Estimate = round(t$estimate, 4), Std_Error = round(t$std.error, 4),
             t_value = round(t$statistic, 3), P_Value = fmt_p_table(t$p.value),
             CI_Lower = round(t$conf.low, 4), CI_Upper = round(t$conf.high, 4),
             Significant = ifelse(t$p.value < alpha, "Yes", "No"))
}

regression_summary <- function(model) {
  g <- broom::glance(model)
  list(r_squared = g$r.squared, adj_r_squared = g$adj.r.squared,
       f_statistic = g$statistic, p_value = g$p.value, sigma = g$sigma,
       n = stats::nobs(model), aic = g$AIC)
}

# Variance inflation factor: values above 5 suggest multicollinearity
regression_vif <- function(model) {
  if (length(stats::coef(model)) < 3) return(NULL)
  v <- car::vif(model)
  data.frame(Variable = names(v), VIF = round(unname(v), 3),
             Interpretation = ifelse(v < 5, "OK", "High - predictors overlap"))
}

regression_equation <- function(model, digits = 3) {
  cf <- stats::coef(model)
  terms <- vapply(names(cf)[-1], function(n)
    sprintf("%s %s x %s", if (cf[n] < 0) "-" else "+", formatC(abs(cf[n]), digits = digits, format = "f"), n),
    character(1))
  paste("Score =", formatC(cf[1], digits = digits, format = "f"), paste(terms, collapse = " "))
}

explain_simple_regression <- function(model, alpha = APP_CONFIG$alpha) {
  cf <- stats::coef(model); s <- regression_summary(model)
  p_slope <- summary(model)$coefficients["Study_Hours", 4]
  sprintf(paste("On average, each additional hour of daily study is associated with a %.2f-point %s in academic score.",
                "Study hours alone explain %.1f%% of the variation in scores (R-squared = %.3f).",
                "The slope is %s (p %s)."),
          abs(cf["Study_Hours"]), if (cf["Study_Hours"] >= 0) "increase" else "decrease",
          100 * s$r_squared, s$r_squared,
          if (p_slope < alpha) "statistically significant" else "not statistically significant",
          fmt_p(p_slope))
}

# Data for residual plots
residual_data <- function(model) {
  data.frame(Fitted = stats::fitted(model), Residual = stats::resid(model),
             Std_Residual = stats::rstandard(model))
}

# Shapiro-Wilk test for normal residuals (n must be 3-5000)
residual_normality <- function(model) {
  r <- stats::resid(model)
  if (length(r) < 3 || length(r) > 5000) return(NULL)
  st <- stats::shapiro.test(r)
  list(W = unname(st$statistic), p_value = st$p.value)
}
