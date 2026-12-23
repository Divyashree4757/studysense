# =====================================================================
# R/prediction.R  -  Module F: Predictive modelling
# Trains Linear Regression and Random Forest on 80% of the data and
# evaluates them on the remaining 20% (data the models never saw).
# =====================================================================

MIN_ROWS_FOR_MODEL <- 30

model_formula <- Academic_Performance ~ Study_Hours + Attendance + Sleep_Hours +
  Assignment_Completion + Previous_Scores

regression_metrics <- function(actual, predicted) {
  c(RMSE = sqrt(mean((actual - predicted)^2)),
    MAE  = mean(abs(actual - predicted)),
    R_squared = 1 - sum((actual - predicted)^2) / sum((actual - mean(actual))^2))
}

train_models <- function(df, seed = APP_CONFIG$random_seed, ratio = APP_CONFIG$train_ratio,
                         include_rf = TRUE) {
  df <- df[stats::complete.cases(df[, c(PREDICTORS, "Academic_Performance")]), ]
  if (nrow(df) < MIN_ROWS_FOR_MODEL)
    stop(sprintf("At least %d records are needed to train a model (found %d).", MIN_ROWS_FOR_MODEL, nrow(df)))
  set.seed(seed)
  idx   <- caret::createDataPartition(df$Academic_Performance, p = ratio, list = FALSE)
  train <- df[idx, ]; test <- df[-idx, ]

  lm_fit  <- stats::lm(model_formula, data = train)
  lm_pred <- stats::predict(lm_fit, test)
  metrics <- data.frame(Model = "Linear Regression",
                        t(round(regression_metrics(test$Academic_Performance, lm_pred), 4)))
  test_pred <- data.frame(Actual = test$Academic_Performance, Linear = lm_pred)

  rf_fit <- NULL
  if (include_rf) {
    set.seed(seed)
    rf_fit  <- randomForest::randomForest(model_formula, data = train, ntree = 300, importance = TRUE)
    rf_pred <- stats::predict(rf_fit, test)
    metrics <- rbind(metrics, data.frame(Model = "Random Forest",
                        t(round(regression_metrics(test$Academic_Performance, rf_pred), 4))))
    test_pred$RandomForest <- rf_pred
  }
  list(lm = lm_fit, rf = rf_fit, metrics = metrics, test_pred = test_pred,
       n_train = nrow(train), n_test = nrow(test), trained_at = Sys.time())
}

# Importance of each input variable
variable_importance <- function(models) {
  lm_t <- abs(summary(models$lm)$coefficients[-1, "t value"])
  out <- data.frame(Variable = unname(VAR_LABELS[names(lm_t)]),
                    Linear_abs_t = round(unname(lm_t), 3))
  if (!is.null(models$rf)) {
    imp <- randomForest::importance(models$rf, type = 1)       # %IncMSE
    out$RF_IncMSE <- round(imp[names(lm_t), 1], 3)
  }
  out[order(-out$Linear_abs_t), ]
}

clamp_score <- function(x) pmin(100, pmax(0, x))

# Predict for one new student (a named list with the 5 inputs)
predict_score <- function(models, inputs) {
  nd <- as.data.frame(inputs[PREDICTORS])
  res <- list(linear = clamp_score(unname(stats::predict(models$lm, nd))))
  if (!is.null(models$rf)) res$random_forest <- clamp_score(unname(stats::predict(models$rf, nd)))
  res
}

# How much each input pushed the linear prediction up/down compared with
# an "average" student (coefficient x difference from the training mean)
explain_prediction <- function(models, inputs) {
  cf <- stats::coef(models$lm)[-1]
  means <- colMeans(models$lm$model[, names(cf)])
  contrib <- cf * (unlist(inputs[names(cf)]) - means)
  data.frame(Variable = unname(VAR_LABELS[names(cf)]),
             Your_Value = unlist(inputs[names(cf)]), Average = round(means, 2),
             Effect_on_Score = round(contrib, 2), row.names = NULL)
}
