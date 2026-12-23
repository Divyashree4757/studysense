# =====================================================================
# R/data_import.R  -  Module B: Data import
# Reads CSV / Excel files, standardises column names and detects types.
# =====================================================================

# Map common column-name variations to the official names
standardise_columns <- function(df) {
  key <- function(x) tolower(gsub("[^A-Za-z]", "", x))
  official <- c(REQUIRED_COLUMNS, OPTIONAL_COLUMNS)
  lookup <- setNames(official, key(official))
  aliases <- c(studentid = "Student_ID", id = "Student_ID", sex = "Gender",
               hoursstudied = "Study_Hours", studyhoursperday = "Study_Hours",
               attendancepercent = "Attendance", sleep = "Sleep_Hours",
               assignments = "Assignment_Completion", assignmentscompleted = "Assignment_Completion",
               previousscore = "Previous_Scores", previousexamscore = "Previous_Scores",
               examscore = "Academic_Performance", score = "Academic_Performance",
               marks = "Academic_Performance", finalscore = "Academic_Performance",
               studentname = "Name", studydaysperweek = "Study_Days", studydays = "Study_Days",
               daysstudied = "Study_Days", sem = "Semester")
  lookup <- c(lookup, aliases)
  k <- key(names(df))
  names(df) <- ifelse(k %in% names(lookup), lookup[k], names(df))
  df
}

# Read a CSV or Excel file into a data frame (all columns as text first,
# so that bad values can be reported instead of silently becoming NA).
read_dataset <- function(path, original_name) {
  ext <- tolower(tools::file_ext(original_name))
  df <- tryCatch({
    if (ext == "csv") {
      readr::read_csv(path, col_types = readr::cols(.default = readr::col_character()),
                      na = c("", "NA", "N/A", "null", "NULL", "-"),
                      show_col_types = FALSE, progress = FALSE)
    } else {
      readxl::read_excel(path, col_types = "text", na = c("", "NA", "N/A", "null", "-"))
    }
  }, error = function(e) stop("Could not read the file: ", conditionMessage(e)))
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  if (nrow(df) == 0) stop("The file has no data rows.")
  if (nrow(df) > 50000) stop("The file has more than 50,000 rows; please upload a smaller file.")
  df <- standardise_columns(df)
  df[] <- lapply(df, function(x) if (is.character(x)) trimws(x) else x)
  df
}

# Detect the best type for each column (numeric / text) after reading
detect_types <- function(df) {
  data.frame(
    Column = names(df),
    Detected_Type = vapply(df, function(x) {
      v <- x[!is.na(x)]
      if (!length(v)) return("empty")
      num <- suppressWarnings(as.numeric(v))
      if (mean(!is.na(num)) >= 0.9) "numeric" else "text"
    }, character(1)),
    Missing = vapply(df, function(x) sum(is.na(x)), integer(1)),
    Unique  = vapply(df, function(x) length(unique(x[!is.na(x)])), integer(1)),
    Example = vapply(df, function(x) { v <- x[!is.na(x)]; if (length(v)) as.character(v[1]) else "" },
                     character(1)),
    row.names = NULL)
}

# Quick profile used in the dataset page and in uploaded_datasets table
profile_dataset <- function(df) {
  list(n_rows = nrow(df), n_cols = ncol(df),
       n_missing = sum(is.na(df)),
       n_duplicates = sum(duplicated(df)))
}
