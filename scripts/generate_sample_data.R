# =====================================================================
# scripts/generate_sample_data.R
# Creates a SYNTHETIC (computer-generated) dataset of 150 students.
#
#   data/sample_students.csv      clean data, loaded into the database
#   data/sample_students_raw.csv  same data with deliberate problems
#                                 (missing values, duplicates, invalid
#                                 values) to demonstrate data cleaning
#
# IMPORTANT: This is NOT real student data. The relationships were
# programmed using reasonable assumptions so that the analysis has
# something meaningful to find. Always say so in your report.
#
# Run from the project folder in the RStudio Console:
#   source("scripts/generate_sample_data.R")
# =====================================================================

set.seed(2026)
n <- 150

first <- c("Aarav","Vivaan","Aditya","Arjun","Sai","Rohan","Karthik","Rahul","Varun","Nikhil",
           "Ananya","Diya","Priya","Sneha","Kavya","Meera","Pooja","Divya","Isha","Lakshmi",
           "Manoj","Suresh","Harsha","Pranav","Akash","Shreya","Nandini","Bhavana","Keerthi","Tanvi")
last  <- c("Rao","Sharma","Reddy","Kumar","Patil","Nair","Iyer","Gowda","Shetty","Joshi","Hegde","Naik")

gender <- sample(c("Male", "Female", "Other"), n, replace = TRUE, prob = c(.49, .49, .02))
study  <- round(pmin(10, pmax(0.5, rnorm(n, 4.2, 1.9))), 1)               # hours per day
attend <- round(pmin(100, pmax(45, 62 + 4.5 * study + rnorm(n, 0, 8))), 1)  # %
sleep  <- round(pmin(10, pmax(4, rnorm(n, 7, 1.1))), 1)
assign <- round(pmin(100, pmax(30, 55 + 5 * study + rnorm(n, 0, 10))), 0)
prev   <- round(pmin(98, pmax(30, rnorm(n, 66, 12))), 0)

# Score: built from the factors + random noise (so the relationship is not perfect)
score <- 8 + 2.6 * study + 0.18 * attend - 1.4 * (sleep - 7.5)^2 + 0.08 * assign +
         0.38 * prev + rnorm(n, 0, 5.5)
score <- round(pmin(100, pmax(15, score)), 0)

ids <- sprintf("STU%03d", 1:n)
names_ <- paste(sample(first, n, TRUE), sample(last, n, TRUE))

clean <- data.frame(Student_ID = ids, Name = names_, Gender = gender, Study_Hours = study,
                    Attendance = attend, Sleep_Hours = sleep, Assignment_Completion = assign,
                    Previous_Scores = prev, Academic_Performance = score)

dir.create("data", showWarnings = FALSE)
write.csv(clean, "data/sample_students.csv", row.names = FALSE)

# ---- Raw version with deliberate data-quality problems --------------------
raw <- clean
raw$Gender[c(3, 17, 40, 77)] <- c("M", "f", "female", "MALE")       # inconsistent labels
raw$Study_Hours[c(12, 55)]   <- NA                                  # missing
raw$Sleep_Hours[c(30, 91)]   <- NA
raw$Attendance[c(8, 120)]    <- c(120, 135)                         # impossible (>100%)
raw$Study_Hours[64]          <- -3                                  # impossible (<0)
raw$Academic_Performance[101] <- NA
raw <- rbind(raw, raw[c(5, 22, 60, 88, 140), ])                     # 5 duplicates
raw$Previous_Scores <- as.character(raw$Previous_Scores)
raw$Previous_Scores[45] <- "abc"                                    # non-numeric
raw <- raw[sample(nrow(raw)), ]
write.csv(raw, "data/sample_students_raw.csv", row.names = FALSE, na = "")

# =====================================================================
# Extra SYNTHETIC data for the StudySense features (separate random seed,
# so the columns above stay exactly the same as before)
#   - Study_Days_Per_Week : study consistency (days per week with study)
#   - Semester            : the records above are semester 5
#   - data/sample_history.csv    : semesters 1-4 for every student
#   - data/sample_attendance.csv : subject-wise classes held / attended
# =====================================================================
set.seed(9001)
days <- round(pmin(7, pmax(1, 1.2 + 0.45 * study + 0.03 * (assign - 75) + rnorm(n, 0, 1.1))))
cram <- sample(n, 20)                                   # "last-minute" studiers
days[cram] <- sample(1:2, 20, replace = TRUE)
clean$Semester <- 5L
clean$Study_Days_Per_Week <- days
write.csv(clean, "data/sample_students.csv", row.names = FALSE)

clamp <- function(x, lo, hi) pmin(hi, pmax(lo, x))
hist_rows <- list()
for (i in seq_len(n)) {
  drift <- rnorm(1, 1.5, 2.5)                            # typical change per semester
  sc <- numeric(4); sc[4] <- prev[i]                     # semester 4 score = "previous score"
  for (s in 3:1) sc[s] <- clamp(round(sc[s + 1] - drift + rnorm(1, 0, 4)), 20, 98)
  pv <- c(clamp(round(sc[1] + rnorm(1, 0, 6)), 20, 98), sc[1:3])
  slope <- runif(1, 0, 0.35)
  for (s in 1:4) {
    hist_rows[[length(hist_rows) + 1]] <- data.frame(
      Student_ID = ids[i], Name = names_[i], Gender = gender[i],
      Study_Hours = round(clamp(study[i] - slope * (5 - s) + rnorm(1, 0, 0.5), 0.3, 12), 1),
      Attendance  = round(clamp(attend[i] + rnorm(1, 0, 4), 40, 100), 1),
      Sleep_Hours = round(clamp(sleep[i] + rnorm(1, 0, 0.4), 4, 10), 1),
      Assignment_Completion = round(clamp(assign[i] + rnorm(1, 0, 5), 25, 100)),
      Previous_Scores = pv[s], Academic_Performance = sc[s],
      Semester = s, Study_Days_Per_Week = round(clamp(days[i] + rnorm(1, 0, 0.8), 1, 7)))
  }
}
history <- do.call(rbind, hist_rows)
write.csv(history, "data/sample_history.csv", row.names = FALSE)

subjects <- data.frame(Subject = c("Computer Networks", "Database Management Systems",
                                   "Software Engineering", "Theory of Computation", "R Programming Lab"),
                       Held = c(46, 44, 42, 40, 24))
att <- do.call(rbind, lapply(seq_len(n), function(i) data.frame(
  Student_ID = ids[i], Subject = subjects$Subject, Classes_Held = subjects$Held,
  Classes_Attended = round(subjects$Held * clamp(attend[i] / 100 + rnorm(nrow(subjects), 0, 0.06), 0.3, 1)))))
write.csv(att, "data/sample_attendance.csv", row.names = FALSE)

cat("Created data/sample_students.csv (", nrow(clean), "rows) and",
    "data/sample_students_raw.csv (", nrow(raw), "rows, with errors for cleaning demo),",
    "data/sample_history.csv (", nrow(history), "rows) and data/sample_attendance.csv (", nrow(att), "rows)\n")
