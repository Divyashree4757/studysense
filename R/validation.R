# =====================================================================
# R/validation.R  -  Input, file, column and range validation
# =====================================================================

is_valid_email <- function(email) {
  grepl("^[A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+\\.[A-Za-z]{2,}$", email)
}

is_valid_student_id <- function(id) grepl("^[A-Za-z0-9_-]{1,20}$", id)

# Check an uploaded file BEFORE reading it.
# Returns character vector of errors (empty = OK).
validate_upload_file <- function(name, size_bytes, path = NULL) {
  errs <- character(0)
  ext <- tolower(tools::file_ext(name))
  if (!ext %in% APP_CONFIG$allowed_extensions)
    errs <- c(errs, sprintf("File type '.%s' is not allowed. Use CSV or Excel (.xlsx/.xls).", ext))
  if (size_bytes > APP_CONFIG$max_upload_mb * 1024^2)
    errs <- c(errs, sprintf("File is larger than %d MB.", APP_CONFIG$max_upload_mb))
  if (size_bytes == 0) errs <- c(errs, "File is empty.")
  # Check the real file signature, not only the extension
  if (!length(errs) && !is.null(path) && ext == "xlsx") {
    sig <- readBin(path, "raw", 2)
    if (!identical(sig, as.raw(c(0x50, 0x4B)))) errs <- c(errs, "File is not a valid .xlsx workbook.")
  }
  if (!length(errs) && !is.null(path) && ext == "csv") {
    head_bytes <- readBin(path, "raw", min(size_bytes, 2048))
    if (any(head_bytes == as.raw(0))) errs <- c(errs, "File does not look like a text CSV file.")
  }
  errs
}

# Check that all required columns exist (case-insensitive match is fixed
# by standardise_columns() in data_import.R before this is called).
validate_columns <- function(df) {
  missing <- setdiff(REQUIRED_COLUMNS, names(df))
  list(ok = length(missing) == 0, missing = missing,
       extra = setdiff(names(df), c(REQUIRED_COLUMNS, OPTIONAL_COLUMNS)))
}

# Count values outside the valid range for each numeric column
validate_ranges <- function(df) {
  out <- lapply(names(NUMERIC_RANGES), function(col) {
    if (!col %in% names(df)) return(NULL)
    x  <- suppressWarnings(as.numeric(df[[col]]))
    rg <- NUMERIC_RANGES[[col]]
    data.frame(Column = col, Valid_Range = paste(rg[1], "-", rg[2]),
               Non_Numeric = sum(is.na(x) & !is.na(df[[col]]) & nzchar(trimws(as.character(df[[col]])))),
               Out_Of_Range = sum(!is.na(x) & (x < rg[1] | x > rg[2])))
  })
  do.call(rbind, out)
}

# Validate one record entered in a form. Returns character vector of errors.
validate_record <- function(rec) {
  errs <- character(0)
  for (col in names(NUMERIC_RANGES)) {
    v <- rec[[col]]; rg <- NUMERIC_RANGES[[col]]
    if (is.null(v) || length(v) != 1 || is.na(v) || !is.numeric(v)) {
      errs <- c(errs, paste(VAR_LABELS[[col]], "is required."))
    } else if (v < rg[1] || v > rg[2]) {
      errs <- c(errs, sprintf("%s must be between %s and %s.", VAR_LABELS[[col]], rg[1], rg[2]))
    }
  }
  errs
}

# Remove characters that could break HTML output (used for free text)
sanitize_text <- function(x, max_len = 200) {
  x <- gsub("[<>]", "", as.character(x))
  substr(trimws(x), 1, max_len)
}
