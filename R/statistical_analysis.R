# =====================================================================
# R/statistical_analysis.R  -  Module E: Hypothesis testing
#
# H0: There is no statistically significant relationship between study
#     hours and academic performance (population correlation rho = 0).
# H1: There is a statistically significant relationship (rho != 0).
# Significance level alpha = 0.05 (two-sided test).
# =====================================================================

hypothesis_test_study_hours <- function(df, alpha = APP_CONFIG$alpha) {
  ct <- stats::cor.test(df$Study_Hours, df$Academic_Performance,
                        method = "pearson", alternative = "two.sided", conf.level = 1 - alpha)
  r <- unname(ct$estimate); p <- ct$p.value
  reject <- p < alpha
  list(
    n = nrow(df), r = r, r_squared = r^2,
    t_statistic = unname(ct$statistic), df = unname(ct$parameter), p_value = p,
    ci_low = ct$conf.int[1], ci_high = ct$conf.int[2], alpha = alpha,
    decision = if (reject) "Reject H0" else "Fail to reject H0",
    conclusion = if (reject)
      sprintf("Because p %s is less than %.2f, we reject H0. There IS a statistically significant %s relationship between study hours and academic performance (r = %.3f). About %.1f%% of the variation in scores is shared with study hours. This shows association, not proof that studying more causes higher marks.",
              fmt_p(p), alpha,
              tolower(correlation_direction(r)), r, 100 * r^2)
    else
      sprintf("Because p %s is not less than %.2f, we fail to reject H0. The data does not show a statistically significant relationship between study hours and academic performance (r = %.3f).",
              fmt_p(p), alpha, r)
  )
}

# Compare mean scores between students who study above vs below the median
# (Welch two-sample t-test) - an extra, easy-to-explain test.
t_test_high_low_study <- function(df, alpha = APP_CONFIG$alpha) {
  med <- stats::median(df$Study_Hours)
  grp <- ifelse(df$Study_Hours > med, "Above median", "At/below median")
  if (length(unique(grp)) < 2) return(NULL)
  tt <- stats::t.test(df$Academic_Performance ~ grp)
  list(median_hours = med, means = tapply(df$Academic_Performance, grp, mean),
       t = unname(tt$statistic), p_value = tt$p.value,
       significant = tt$p.value < alpha)
}

# Format a p-value for sentences: "< 0.001" or "= 0.0234"
fmt_p <- function(p) if (is.na(p)) "= NA" else if (p < 0.001) "< 0.001" else sprintf("= %.4f", p)

# Format p-values for tables: scientific notation when very small
fmt_p_table <- function(p) ifelse(is.na(p), NA_character_,
  ifelse(p < 0.0001, formatC(p, format = "e", digits = 2), sprintf("%.4f", p)))
