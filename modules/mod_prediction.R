# =====================================================================
# modules/mod_prediction.R  -  Page 10: Predictive analytics
# =====================================================================

mod_prediction_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    page_header("Score Prediction", "Estimate an academic score from study habits", "brain"),
    shiny::div(class = "alert alert-warning small", shiny::icon("triangle-exclamation"),
      " A prediction is an ", shiny::strong("estimate"), " based on patterns in past data. It is not an actual exam result, and it does not prove that changing one habit will cause a change in marks."),
    bslib::layout_columns(col_widths = c(4, 8),
      bslib::card(bslib::card_header("Enter student details"), bslib::card_body(
        shiny::sliderInput(ns("Study_Hours"), "Study hours per day", 0, 12, 4, step = 0.5),
        shiny::sliderInput(ns("Attendance"), "Attendance (%)", 0, 100, 80),
        shiny::sliderInput(ns("Sleep_Hours"), "Sleep hours", 3, 12, 7, step = 0.5),
        shiny::sliderInput(ns("Assignment_Completion"), "Assignment completion (%)", 0, 100, 80),
        shiny::sliderInput(ns("Previous_Scores"), "Previous exam score", 0, 100, 65),
        shiny::actionButton(ns("predict"), "Predict score", icon = shiny::icon("wand-magic-sparkles"), class = "btn-primary w-100"))),
      shiny::div(
        shiny::uiOutput(ns("result")),
        bslib::layout_columns(col_widths = c(6, 6),
          ui_card("How each input affected the estimate (linear model)", plotly::plotlyOutput(ns("contrib"), height = 300)),
          ui_card("Important input variables", plotly::plotlyOutput(ns("importance"), height = 300))))),
    shiny::uiOutput(ns("model_section")),
    ui_card("Your saved predictions", DT::DTOutput(ns("history"))))
}

mod_prediction_server <- function(id, con, user, all_data, db_version, bump) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    hist_v <- shiny::reactiveVal(0)
    models <- shiny::reactive({
      shiny::req(user())
      d <- all_data()
      shiny::validate(shiny::need(nrow(d) >= MIN_ROWS_FOR_MODEL,
                                  sprintf("At least %d records are needed to train the models.", MIN_ROWS_FOR_MODEL)))
      shiny::withProgress(message = "Training models...", train_models(d))
    })
    inputs <- shiny::eventReactive(input$predict, {
      stats::setNames(lapply(PREDICTORS, function(p) as.numeric(input[[p]])), PREDICTORS)
    })
    pred <- shiny::reactive({ m <- models(); i <- inputs(); list(scores = predict_score(m, i), explain = explain_prediction(m, i)) })

    shiny::observeEvent(pred(), {
      p <- pred(); i <- inputs(); u <- user()
      for (mt in names(p$scores)) safely_run(db_insert(con, "predictions", list(
        user_id = as.integer(u$user_id), student_id = if (u$role == "student" && !is.na(u$student_id)) u$student_id else NA_character_,
        model_type = mt, study_hours = i$Study_Hours, attendance = i$Attendance, sleep_hours = i$Sleep_Hours,
        assignment_completion = i$Assignment_Completion, previous_scores = i$Previous_Scores,
        predicted_score = round(p$scores[[mt]], 2), created_at = now_text()), "prediction_id"), "Could not save prediction")
      log_activity(con, u$user_id, "PREDICTION")
      hist_v(hist_v() + 1)   # refresh history table only (do not retrain models)
    })

    output$result <- shiny::renderUI({
      if (input$predict == 0) return(shiny::div(class = "alert alert-light border", shiny::icon("hand-pointer"),
                                                " Adjust the sliders and click ", shiny::strong("Predict score"), "."))
      p <- pred(); lm_s <- p$scores$linear; rf_s <- p$scores$random_forest
      met <- models()$metrics
      shiny::div(class = "kpi-grid",
        kpi_card("Predicted score (Linear Regression)", fmt_num(lm_s), "chart-line", COLORS$blue,
                 sprintf("typical error +/- %.1f marks (RMSE)", met$RMSE[1])),
        if (!is.null(rf_s)) kpi_card("Predicted score (Random Forest)", fmt_num(rf_s), "tree", COLORS$purple,
                                     sprintf("typical error +/- %.1f marks (RMSE)", met$RMSE[2])),
        kpi_card("Expected category", as.character(performance_category(lm_s)), "award", COLORS$green, "based on linear model"))
    })
    output$contrib <- plotly::renderPlotly({
      e <- pred()$explain; e <- e[order(e$Effect_on_Score), ]
      plotly::plot_ly(e, x = ~Effect_on_Score, y = ~factor(Variable, levels = Variable), type = "bar", orientation = "h",
                      marker = list(color = ifelse(e$Effect_on_Score >= 0, COLORS$green, COLORS$red)),
                      text = ~paste0("Your value: ", Your_Value, "<br>Average: ", Average, "<br>Effect: ", Effect_on_Score, " marks"),
                      hoverinfo = "text", textposition = "none") |>
        plotly::layout(xaxis = list(title = "Marks above/below an average student"), yaxis = list(title = "")) |>
        style_plotly("prediction_explanation")
    })
    output$importance <- plotly::renderPlotly({
      vi <- variable_importance(models())
      p <- plotly::plot_ly(vi, y = ~Variable, x = ~Linear_abs_t, type = "bar", orientation = "h", name = "Linear |t|",
                           marker = list(color = COLORS$blue))
      if ("RF_IncMSE" %in% names(vi)) p <- plotly::add_trace(p, x = ~RF_IncMSE, name = "Random Forest %IncMSE", marker = list(color = COLORS$purple))
      p |> plotly::layout(barmode = "group", xaxis = list(title = ""), yaxis = list(title = ""),
                          legend = list(orientation = "h", y = -0.15)) |> style_plotly("variable_importance")
    })

    # Model evaluation (teachers/admins see full details)
    output$model_section <- shiny::renderUI({
      shiny::req(user()$role %in% c("admin", "teacher"))
      bslib::layout_columns(col_widths = c(5, 7),
        ui_card("Model evaluation on test data", DT::DTOutput(ns("metrics")), shiny::uiOutput(ns("split_info"))),
        ui_card("Predicted vs actual (test set)", plotly::plotlyOutput(ns("pva"), height = 300)))
    })
    output$metrics <- DT::renderDT(dt_table(models()$metrics, 5, dom = "t"))
    output$split_info <- shiny::renderUI({
      m <- models(); best <- m$metrics$Model[which.min(m$metrics$RMSE)]
      shiny::p(class = "small text-muted mt-2", sprintf(
        "Trained on %d records (80%%), tested on %d unseen records (20%%). Lower RMSE/MAE and higher R-squared are better. Best on this split: %s.",
        m$n_train, m$n_test, best))
    })
    output$pva <- plotly::renderPlotly({
      tp <- models()$test_pred
      p <- plotly::plot_ly(tp, x = ~Actual, y = ~Linear, type = "scatter", mode = "markers", name = "Linear Regression",
                           marker = list(color = COLORS$blue))
      if ("RandomForest" %in% names(tp)) p <- plotly::add_markers(p, y = ~RandomForest, name = "Random Forest", marker = list(color = COLORS$purple))
      p |> plotly::add_lines(x = c(0, 100), y = c(0, 100), inherit = FALSE, name = "Perfect prediction", line = list(dash = "dash", color = COLORS$grey)) |>
        plotly::layout(xaxis = list(title = "Actual score"), yaxis = list(title = "Predicted score"),
                       legend = list(orientation = "h", y = -0.25)) |> style_plotly("predicted_vs_actual")
    })
    output$history <- DT::renderDT({
      hist_v(); u <- user(); shiny::req(u)
      dt_table(db_query(con, "SELECT prediction_id, model_type, study_hours, attendance, sleep_hours, assignment_completion,
                              previous_scores, ROUND(predicted_score, 1) AS predicted_score, created_at
                              FROM predictions WHERE user_id = ? ORDER BY prediction_id DESC LIMIT 100",
                        list(as.integer(u$user_id))), 5)
    })
  })
}
