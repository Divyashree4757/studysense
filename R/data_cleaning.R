# =====================================================================
# R/data_cleaning.R  -  Module C: Data cleaning
# Every step is recorded in a cleaning log so the user can see exactly
# what was changed (important for an honest analysis).
# =====================================================================

standardise_gender <- function(x) {
  g <- tolower(trimws(as.character(x)))
  out <- rep(NA_character_, length(g))
  out[g %in% c("m", "male", "man", "boy")]     <- "Male"
  out[g %in% c("f", "female", "woman", "girl")] <- "Female"
  out[g %in% c("o", "other", "others", "non-binary", "nonbinary")] <- "Other"
  out
}

# Find outliers with the IQR rule (below Q1 - 1.5*IQR or above Q3 + 1.5*IQR)
find_outliers <- function(df, cols = names(NUMERIC_RANGES)) {
  res <- lapply(cols, function(col) {
    x <- df[[col]]; if (is.null(x)) return(NULL)
    q <- stats::quantile(x, c(.25, .75), na.rm = TRUE); iqr <- q[2] - q[1]
    lo <- unname(q[1] - 1.5 * iqr); hi <- unname(q[2] + 1.5 * iqr)
    idx <- which(!is.na(x) & (x < lo | x > hi))
    if (!length(idx)) return(NULL)
    data.frame(Row = idx, Student_ID = df$Student_ID[idx], Column = col, Value = x[idx],
               Lower_Limit = round(lo, 2), Upper_Limit = round(hi, 2))
  })
  out <- do.call(rbind, res)
  if (is.null(out)) data.frame(Row = integer(), Student_ID = character(), Column = character(),
                               Value = numeric(), Lower_Limit = numeric(), Upper_Limit = numeric())
  else out
}

#' Clean a raw dataset
#' @param missing  "median" (fill numeric gaps with the median) or "remove" (drop rows)
#' @param invalid  "set_na" (treat as missing), "cap" (clip to range) or "remove" (drop rows)
#' @param outliers "keep" (only report) or "remove"
clean_dataset <- function(df, missing = "median", invalid = "set_na",
                          outliers = "keep", remove_duplicates = TRUE) {
  log <- data.frame(Step = character(), Rows_Affected = integer(), Details = character())
  add <- function(step, n, det) log[nrow(log) + 1, ] <<- list(step, as.integer(n), det)
  start_rows <- nrow(df)
  add("Start", start_rows, sprintf("%d rows, %d columns", nrow(df), ncol(df)))

  # 1. Keep only known columns ---------------------------------------------
  keep <- intersect(c(REQUIRED_COLUMNS, OPTIONAL_COLUMNS), names(df))
  dropped <- setdiff(names(df), keep)
  df <- df[, keep, drop = FALSE]
  if (length(dropped)) add("Removed unknown columns", 0, paste(dropped, collapse = ", "))

  # 2. Student ID must exist --------------------------------------------------
  df$Student_ID <- trimws(as.character(df$Student_ID))
  bad_id <- is.na(df$Student_ID) | !nzchar(df$Student_ID) | !is_valid_student_id(df$Student_ID)
  if (any(bad_id)) { df <- df[!bad_id, ]; add("Removed rows with missing/invalid Student_ID", sum(bad_id), "IDs must be 1-20 letters/digits") }

  # 3. Exact duplicate rows ----------------------------------------------------
  if (remove_duplicates) {
    dup <- duplicated(df)
    if (any(dup)) { df <- df[!dup, ]; add("Removed duplicate rows", sum(dup), "Exact copies of another row") }
  }

  # 4. Gender -------------------------------------------------------------------
  g <- standardise_gender(df$Gender)
  fixed <- sum(!is.na(df$Gender) & !is.na(g) & df$Gender != g)
  if (fixed) add("Standardised gender values", fixed, "e.g. 'M' -> 'Male', 'f' -> 'Female'")
  unknown <- sum(is.na(g))
  if (unknown) add("Unknown/missing gender set to 'Other'", unknown, "Could not be mapped to Male/Female")
  g[is.na(g)] <- "Other"; df$Gender <- g

  # 5. Numeric conversion -------------------------------------------------------
  for (col in names(NUMERIC_RANGES)) {
    raw <- df[[col]]
    num <- suppressWarnings(as.numeric(gsub("%", "", as.character(raw))))
    bad <- sum(is.na(num) & !is.na(raw))
    if (bad) add(paste("Non-numeric values in", col), bad, "Converted to missing (NA)")
    df[[col]] <- num
  }

  # 6. Out-of-range (invalid) values ----------------------------------------------
  for (col in names(NUMERIC_RANGES)) {
    rg <- NUMERIC_RANGES[[col]]; x <- df[[col]]
    bad <- which(!is.na(x) & (x < rg[1] | x > rg[2]))
    if (!length(bad)) next
    if (invalid == "cap") {
      df[[col]] <- pmin(pmax(x, rg[1]), rg[2])
      add(paste("Capped out-of-range", col), length(bad), sprintf("Clipped to %s-%s", rg[1], rg[2]))
    } else if (invalid == "remove") {
      df <- df[-bad, ]
      add(paste("Removed rows with invalid", col), length(bad), sprintf("Valid range %s-%s", rg[1], rg[2]))
    } else {
      df[[col]][bad] <- NA
      add(paste("Invalid", col, "set to missing"), length(bad), sprintf("Valid range %s-%s", rg[1], rg[2]))
    }
  }

  # 7. Missing values ----------------------------------------------------------------
  num_cols <- names(NUMERIC_RANGES)
  # The outcome (Academic_Performance) is never filled in - inventing a
  # score would bias the analysis - so those rows are always removed.
  no_target <- is.na(df$Academic_Performance)
  if (any(no_target)) { df <- df[!no_target, ]; add("Removed rows with missing Academic_Performance", sum(no_target), "Outcome values are never imputed") }
  miss_rows <- !stats::complete.cases(df[, num_cols])
  if (any(miss_rows)) {
    if (missing == "remove") {
      df <- df[!miss_rows, ]
      add("Removed rows with missing values", sum(miss_rows), "Listwise deletion")
    } else {
      for (col in num_cols) {
        n <- sum(is.na(df[[col]]))
        if (n) {
          med <- stats::median(df[[col]], na.rm = TRUE)
          df[[col]][is.na(df[[col]])] <- med
          add(paste("Filled missing", col), n, sprintf("Median = %.2f", med))
        }
      }
    }
  }

  # 8. Outliers --------------------------------------------------------------------------
  out <- find_outliers(df)
  if (nrow(out)) {
    if (outliers == "remove") {
      rows <- unique(out$Row); df <- df[-rows, ]
      add("Removed outlier rows (IQR rule)", length(rows), "Values beyond 1.5 x IQR")
    } else {
      add("Outliers detected (kept)", length(unique(out$Row)), "Reported only; values are valid")
    }
  }

  # 9. Optional StudySense columns (never cause a row to be removed) ---------------
  for (col in intersect(names(OPTIONAL_RANGES), names(df))) {
    x <- suppressWarnings(as.numeric(as.character(df[[col]]))); rg <- OPTIONAL_RANGES[[col]]
    bad <- !is.na(x) & (x < rg[1] | x > rg[2])
    if (any(bad)) { x[bad] <- NA; add(paste("Invalid", col, "set to missing"), sum(bad), sprintf("Valid range %s-%s", rg[1], rg[2])) }
    if (col == "Study_Days" && anyNA(x) && any(!is.na(x))) {
      med <- stats::median(x, na.rm = TRUE); n <- sum(is.na(x)); x[is.na(x)] <- med
      add("Filled missing Study_Days", n, sprintf("Median = %.1f", med))
    }
    df[[col]] <- if (col == "Semester") as.integer(round(x)) else x
  }

  # 10. Final tidy-up ------------------------------------------------------------------------
  df <- df[order(df$Student_ID), ]; rownames(df) <- NULL
  for (col in num_cols) df[[col]] <- round(df[[col]], 2)
  add("Final", nrow(df), sprintf("%d rows kept, %d removed", nrow(df), start_rows - nrow(df)))
  list(data = df, log = log, outliers = out)
}
