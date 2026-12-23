# =====================================================================
# R/study_dna.R  -  Feature 1: Study Pattern DNA
# K-Means clustering groups students with similar learning behaviour.
# Each cluster is then named by comparing its centre (z-scores) with
# the definition of each learning profile.
# =====================================================================

DNA_FEATURES <- c("Study_Hours", "Study_Days", "Sleep_Hours", "Attendance",
                  "Assignment_Completion", "Academic_Performance")
DNA_LABELS <- c(Study_Hours = "Study hours", Study_Days = "Study days/week", Sleep_Hours = "Sleep",
                Attendance = "Attendance", Assignment_Completion = "Assignments",
                Academic_Performance = "Score")

LEARNING_PROFILES <- data.frame(
  name = c("Consistent Performer", "Smart-Time Learner", "Long-Hour Learner",
           "Last-Minute Learner", "Irregular Learner",
           "High-Effort Achiever", "Sleep-Deprived Learner", "Well-Rested Learner",
           "Low-Attendance Learner", "Struggling Learner", "Balanced Learner"),
  description = c(
    "Studies on most days, attends regularly, submits work and scores well.",
    "Scores well with moderate study time: efficient use of study hours.",
    "Puts in long study hours, but scores are lower than that effort suggests.",
    "Studies on very few days, so learning is squeezed close to deadlines.",
    "Low consistency across the board: study days, attendance and assignments are all low.",
    "Studies long hours and scores highly: effort is paying off.",
    "Sleeps noticeably less than classmates; other habits are close to average.",
    "Sleeps more than classmates; other habits are close to average.",
    "Attends fewer classes than classmates.",
    "Scores below classmates without one clear habit explaining it.",
    "Close to the class average on every habit."),
  color = c("#059669", "#2563EB", "#D97706", "#7C3AED", "#DC2626",
            "#0EA5E9", "#B45309", "#14B8A6", "#E11D48", "#9F1239", "#64748B"),
  icon = c("medal", "bolt", "hourglass-half", "stopwatch", "shuffle",
           "trophy", "moon", "bed", "calendar-xmark", "life-ring", "scale-balanced"),
  stringsAsFactors = FALSE)

# How well a cluster centre (z-scores) matches each of the 5 core profiles
profile_match_scores <- function(z) {
  g <- function(v) unname(z[[v]])
  c(`Consistent Performer` = g("Study_Days") + g("Attendance") + g("Academic_Performance") + 0.5 * g("Assignment_Completion"),
    `Smart-Time Learner`   = 1.5 * (g("Academic_Performance") - g("Study_Hours")),
    `Long-Hour Learner`    = 1.5 * (g("Study_Hours") - g("Academic_Performance")),
    `Last-Minute Learner`  = -2 * g("Study_Days") + 0.5 * g("Study_Hours"),
    `Irregular Learner`    = -g("Study_Days") - g("Attendance") - g("Assignment_Completion"))
}
MATCH_THRESHOLD <- 1.0   # a core profile name is used only when the match is clear

# Name for a cluster that matches no core profile: from its strongest trait
trait_name <- function(z) {
  if (max(abs(z)) < 0.5) return("Balanced Learner")
  if (z[["Academic_Performance"]] > 0.6 && z[["Study_Hours"]] > 0.6) return("High-Effort Achiever")
  v <- names(z)[which.max(abs(z))]; up <- z[[v]] > 0
  switch(v,
    Study_Hours = if (up) "Long-Hour Learner" else "Struggling Learner",
    Study_Days = if (up) "Consistent Performer" else "Last-Minute Learner",
    Sleep_Hours = if (up) "Well-Rested Learner" else "Sleep-Deprived Learner",
    Attendance = if (up) "Consistent Performer" else "Low-Attendance Learner",
    Assignment_Completion = if (up) "Consistent Performer" else "Irregular Learner",
    Academic_Performance = if (up) "Smart-Time Learner" else "Struggling Learner")
}

# Give each cluster a distinct name: clear core matches first, then traits
name_clusters <- function(centers_z) {
  k <- nrow(centers_z)
  m <- t(apply(centers_z, 1, profile_match_scores))
  out <- rep(NA_character_, k)
  avail_r <- seq_len(k); avail_c <- seq_len(ncol(m))
  repeat {
    if (!length(avail_r) || !length(avail_c)) break
    sub <- m[avail_r, avail_c, drop = FALSE]
    if (max(sub) < MATCH_THRESHOLD) break
    idx <- which(sub == max(sub), arr.ind = TRUE)[1, ]
    out[avail_r[idx[1]]] <- colnames(m)[avail_c[idx[2]]]
    avail_r <- avail_r[-idx[1]]; avail_c <- avail_c[-idx[2]]
  }
  for (i in which(is.na(out))) {
    nm <- trait_name(centers_z[i, ]); base <- nm; j <- 2
    while (nm %in% out) { nm <- paste0(base, " ", j); j <- j + 1 }
    out[i] <- nm
  }
  out
}

# Plain-language signature of a cluster from its centre
cluster_signature <- function(z) {
  lab <- DNA_LABELS[names(z)]
  hi <- names(z)[z >= 0.4]; lo <- names(z)[z <= -0.4]
  fmt <- function(v) paste(sprintf("%s (%+.1f SD)", lab[v], z[v]), collapse = ", ")
  paste0(if (length(hi)) paste0("Above class average: ", fmt(hi), ". ") else "",
         if (length(lo)) paste0("Below class average: ", fmt(lo), ".") else "",
         if (!length(hi) && !length(lo)) "Close to the class average on every habit." else "")
}

dna_ready_data <- function(df) {
  df <- df[stats::complete.cases(df[, setdiff(DNA_FEATURES, "Study_Days")]), ]
  if (!"Study_Days" %in% names(df) || all(is.na(df$Study_Days))) stop("Study_Days (days per week) is needed for Study Pattern DNA. Upload data with a Study_Days_Per_Week column.")
  df$Study_Days[is.na(df$Study_Days)] <- stats::median(df$Study_Days, na.rm = TRUE)
  df
}

#' Run K-Means on the latest record of each student
run_study_dna <- function(df, k = 5, seed = APP_CONFIG$random_seed) {
  df <- dna_ready_data(df)
  if (nrow(df) < 3 * k) stop(sprintf("At least %d students are needed for %d clusters.", 3 * k, k))
  X <- scale(as.matrix(df[, DNA_FEATURES]))
  set.seed(seed)
  km <- stats::kmeans(X, centers = k, nstart = 25, iter.max = 50)
  names_ <- name_clusters(km$centers)
  df$Cluster <- km$cluster
  df$Profile <- names_[km$cluster]
  sil <- cluster::silhouette(km$cluster, stats::dist(X))
  pca <- stats::prcomp(X)
  centers_raw <- stats::aggregate(df[, DNA_FEATURES], list(Cluster = df$Cluster), mean)
  centers_raw$Profile <- names_[centers_raw$Cluster]
  centers_raw$Students <- as.integer(table(df$Cluster)[as.character(centers_raw$Cluster)])
  list(data = df, km = km, profile_names = names_, centers_z = km$centers, centers = centers_raw,
       center = attr(X, "scaled:center"), scale = attr(X, "scaled:scale"),
       silhouette = mean(sil[, "sil_width"]), pca = pca,
       pca_var = summary(pca)$importance[2, 1:2], k = k)
}

#' Elbow + silhouette for k = 2..8 (helps choose k)
dna_choose_k <- function(df, ks = 2:8, seed = APP_CONFIG$random_seed) {
  df <- dna_ready_data(df); X <- scale(as.matrix(df[, DNA_FEATURES])); d <- stats::dist(X)
  do.call(rbind, lapply(ks, function(k) {
    set.seed(seed); km <- stats::kmeans(X, k, nstart = 25, iter.max = 50)
    data.frame(k = k, within_ss = km$tot.withinss,
               silhouette = mean(cluster::silhouette(km$cluster, d)[, "sil_width"]))
  }))
}

#' Which profile does a (possibly simulated) student vector belong to?
predict_profile <- function(dna, values) {
  v <- (unlist(values[DNA_FEATURES]) - dna$center) / dna$scale
  d <- apply(dna$centers_z, 1, function(cz) sqrt(sum((cz - v)^2)))
  dna$profile_names[which.min(d)]
}

#' Student's z-scores (relative to the class) for the radar chart
student_dna_z <- function(dna, values) {
  (unlist(values[DNA_FEATURES]) - dna$center) / dna$scale
}

profile_info <- function(name) {
  p <- LEARNING_PROFILES[LEARNING_PROFILES$name == sub(" [0-9]+$", "", name), ]
  if (!nrow(p)) data.frame(name = name, description = "A mix of the other profiles.", color = COLORS$grey,
                           icon = "circle-half-stroke", stringsAsFactors = FALSE) else p
}
