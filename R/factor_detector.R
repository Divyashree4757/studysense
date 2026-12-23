# =====================================================================
# R/factor_detector.R  -  Feature 3: Hidden Performance Factor Detector
# Goes beyond simple correlation:
#   - raw Pearson and Spearman correlation
#   - PARTIAL correlation (each factor with the others held constant)
#   - standardised regression coefficients (beta)
#   - a test for curved (non-linear) relationships
# A factor whose raw correlation disappears once the others are held
# constant is "explained by other factors"; one that only appears then
# is a "hidden effect". Curved patterns reveal an optimum.
# =====================================================================

FACTOR_VARS <- c(PREDICTORS, "Study_Days")

factor_data <- function(df) {
  v <- intersect(FACTOR_VARS, names(df))
  v <- v[vapply(v, function(x) sum(!is.na(df[[x]])) >= 10 && stats::sd(df[[x]], na.rm = TRUE) > 0, logical(1))]
  d <- df[stats::complete.cases(df[, c(v, "Academic_Performance")]), c(v, "Academic_Performance")]
  list(data = d, vars = v)
}

partial_cor <- function(d, v, others, target = "Academic_Performance") {
  if (!length(others)) { ct <- stats::cor.test(d[[v]], d[[target]]); return(c(r = unname(ct$estimate), p = ct$p.value)) }
  ry <- stats::resid(stats::lm(stats::reformulate(others, target), d))
  rx <- stats::resid(stats::lm(stats::reformulate(others, v), d))
  r <- stats::cor(rx, ry); n <- nrow(d); k <- length(others)
  t <- r * sqrt((n - 2 - k) / (1 - r^2))
  c(r = r, p = 2 * stats::pt(-abs(t), n - 2 - k))
}

detect_factors <- function(df, alpha = APP_CONFIG$alpha) {
  fd <- factor_data(df); d <- fd$data; v <- fd$vars
  if (nrow(d) < 20) stop("At least 20 complete records are needed.")
  z <- as.data.frame(scale(d))
  beta <- stats::coef(stats::lm(stats::reformulate(v, "Academic_Performance"), z))[-1]
  out <- do.call(rbind, lapply(v, function(x) {
    pe <- stats::cor.test(d[[x]], d$Academic_Performance)
    sp <- suppressWarnings(stats::cor.test(d[[x]], d$Academic_Performance, method = "spearman", exact = FALSE))
    pc <- partial_cor(d, x, setdiff(v, x))
    q  <- stats::lm(stats::as.formula(sprintf("Academic_Performance ~ %s + I(%s^2)", x, x)), d)
    qc <- summary(q)$coefficients
    q_p <- qc[3, 4]; b1 <- qc[2, 1]; b2 <- qc[3, 1]
    optimum <- if (q_p < alpha && b2 < 0) -b1 / (2 * b2) else NA
    raw_sig <- pe$p.value < alpha; part_sig <- pc[["p"]] < alpha
    verdict <- if (raw_sig && part_sig) "Genuine driver"
               else if (raw_sig && !part_sig) "Explained by other factors"
               else if (!raw_sig && part_sig) "Hidden effect"
               else "No detectable relationship"
    data.frame(Factor = unname(VAR_LABELS[[x]]), var = x,
               Pearson_r = unname(pe$estimate), Pearson_p = pe$p.value,
               Spearman_rho = unname(sp$estimate),
               Partial_r = pc[["r"]], Partial_p = pc[["p"]],
               Std_Beta = unname(beta[x]),
               Curve_p = q_p, Optimum = optimum,
               Verdict = verdict, stringsAsFactors = FALSE)
  }))
  out <- out[order(-abs(out$Partial_r)), ]
  rownames(out) <- NULL
  out
}

factor_insights <- function(f, alpha = APP_CONFIG$alpha) {
  ins <- character(0)
  top <- f[1, ]
  ins <- c(ins, sprintf("Strongest independent factor: %s (partial r = %.2f, standardised beta = %.2f). It stays important even when all other factors are held constant.",
                        top$Factor, top$Partial_r, top$Std_Beta))
  pos <- f[f$Pearson_r > 0 & f$Pearson_p < alpha, ]; neg <- f[f$Pearson_r < 0 & f$Pearson_p < alpha, ]
  if (nrow(pos)) { b <- pos[which.max(pos$Pearson_r), ]
    ins <- c(ins, sprintf("Strongest positive association: %s (r = %.2f).", b$Factor, b$Pearson_r)) }
  ins <- c(ins, if (nrow(neg)) { b <- neg[which.min(neg$Pearson_r), ]
    sprintf("Strongest negative association: %s (r = %.2f).", b$Factor, b$Pearson_r) }
    else "No factor shows a statistically significant negative association with score in this dataset.")
  for (i in which(f$Verdict == "Explained by other factors"))
    ins <- c(ins, sprintf("%s looks related on its own (r = %.2f), but the link disappears once other factors are held constant (partial r = %.2f, p = %.3f). Its apparent effect is mostly shared with other habits.",
                          f$Factor[i], f$Pearson_r[i], f$Partial_r[i], f$Partial_p[i]))
  for (i in which(f$Verdict == "Hidden effect"))
    ins <- c(ins, sprintf("%s shows no clear link on its own, but a significant one once other factors are held constant (partial r = %.2f): a hidden effect.",
                          f$Factor[i], f$Partial_r[i]))
  for (i in which(!is.na(f$Optimum)))
    ins <- c(ins, sprintf("%s has a curved relationship with score (p = %.3f for the curve): scores peak around %.1f and fall on either side. A straight-line correlation understates this factor.",
                          f$Factor[i], f$Curve_p[i], f$Optimum[i]))
  c(ins, "All results describe associations in this dataset; they do not prove that changing a factor will change scores.")
}
