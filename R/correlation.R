# =====================================================================
# R/correlation.R  -  Pearson / Spearman correlation analysis
# =====================================================================

# Describe the size of a correlation coefficient in words
correlation_strength <- function(r) {
  a <- abs(r)
  dplyr::case_when(is.na(r) ~ "Not available",
                   a < 0.10 ~ "Negligible", a < 0.30 ~ "Weak",
                   a < 0.50 ~ "Moderate",   a < 0.70 ~ "Strong",
                   TRUE ~ "Very strong")
}
correlation_direction <- function(r) ifelse(is.na(r) | abs(r) < 0.10, "None",
                                            ifelse(r > 0, "Positive", "Negative"))

# Correlation of every predictor with Academic_Performance
correlation_with_target <- function(df, method = "pearson",
                                    target = "Academic_Performance",
                                    alpha = APP_CONFIG$alpha) {
  do.call(rbind, lapply(PREDICTORS, function(v) {
    ct <- suppressWarnings(stats::cor.test(df[[v]], df[[target]], method = method, exact = FALSE))
    r <- unname(ct$estimate)
    data.frame(Variable = VAR_LABELS[[v]], Method = tools::toTitleCase(method),
               Coefficient = round(r, 4), P_Value = fmt_p_table(ct$p.value),
               Direction = correlation_direction(r), Strength = correlation_strength(r),
               Significant = ifelse(ct$p.value < alpha, "Yes", "No"), row.names = NULL)
  }))
}

correlation_matrix <- function(df, method = "pearson") {
  cols <- c(PREDICTORS, "Academic_Performance")
  m <- stats::cor(df[, cols], method = method, use = "pairwise.complete.obs")
  dimnames(m) <- list(unname(VAR_LABELS[cols]), unname(VAR_LABELS[cols]))
  m
}

# Plain-language explanation of one correlation
explain_correlation <- function(r, p, x_label, y_label = "academic score",
                                alpha = APP_CONFIG$alpha) {
  sig <- if (p < alpha) "statistically significant" else "not statistically significant"
  dir <- if (r > 0) "higher %s tends to go with higher %s" else "higher %s tends to go with lower %s"
  sprintf("The correlation between %s and %s is r = %.3f (%s, %s; p %s). %s. Correlation shows association, not cause.",
          tolower(x_label), y_label, r, tolower(correlation_strength(r)),
          tolower(correlation_direction(r)), fmt_p(p),
          if (p < alpha) paste0("This is ", sig, ": ", sprintf(dir, tolower(x_label), y_label))
          else paste0("This is ", sig, " at the ", alpha, " level"))
}
