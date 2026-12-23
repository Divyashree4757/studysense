# =====================================================================
# modules/mod_statistics.R  -  Page 9: Hypothesis test & regression
# =====================================================================

mod_statistics_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    page_header("Statistical Analysis", "Hypothesis testing and linear regression (alpha = 0.05)", "square-root-variable"),
    bslib::card(bslib::card_header(class = "d-flex align-items-center", "Hypothesis test: study hours and academic performance",
                                   shiny::actionButton(ns("save"), "Save results", icon = shiny::icon("floppy-disk"),
                                                       class = "btn-outline-primary btn-sm ms-auto")),
      bslib::card_body(
        bslib::layout_columns(col_widths = c(6, 6),
          shiny::div(class = "hyp-box",
            shiny::p(shiny::strong("H0 (null): "), "There is no statistically significant relationship between study hours and academic performance (rho = 0)."),
            shiny::p(shiny::strong("H1 (alternative): "), "There is a statistically significant relationship between study hours and academic performance (rho != 0)."),
            shiny::p(class = "small text-muted mb-0", "Test: Pearson correlation t-test, two-sided, significance level 0.05.")),
          shiny::uiOutput(ns("hyp_numbers"))),
        shiny::uiOutput(ns("hyp_result")),
        shiny::uiOutput(ns("ttest")))),
    bslib::layout_columns(col_widths = c(6, 6),
      ui_card("Simple linear regression: Score ~ Study Hours",
        shiny::uiOutput(ns("simple_fit")), DT::DTOutput(ns("simple_tab")), shiny::uiOutput(ns("simple_explain"))),
      ui_card("Multiple linear regression: Score ~ all 5 factors",
        shiny::uiOutput(ns("multi_fit")), DT::DTOutput(ns("multi_tab")))),
    bslib::layout_columns(col_widths = c(4, 4, 4),
      ui_card("Residuals vs fitted", plotly::plotlyOutput(ns("resid"), height = 280),
              shiny::p(class = "chart-note", "Points should scatter randomly around 0 with no pattern.")),
      ui_card("Normal Q-Q plot of residuals", plotly::plotlyOutput(ns("qq"), height = 280),
              shiny::p(class = "chart-note", "Points close to the line mean residuals are roughly normal.")),
      ui_card("Diagnostics", shiny::uiOutput(ns("diag")), DT::DTOutput(ns("vif")))))
}

mod_statistics_server <- function(id, con, user, all_data) {
  shiny::moduleServer(id, function(input, output, session) {
    d <- shiny::reactive({ require_role(user(), c("admin", "teacher")); x <- all_data()
                           shiny::validate(shiny::need(nrow(x) >= 10, "At least 10 records are needed.")); x })
    hyp <- shiny::reactive(hypothesis_test_study_hours(d()))
    ms  <- shiny::reactive(fit_simple_regression(d()))
    mm  <- shiny::reactive(fit_multiple_regression(d()))

    output$hyp_numbers <- shiny::renderUI({
      h <- hyp()
      stat <- function(label, value) shiny::div(class = "stat-pill", shiny::span(label), shiny::strong(value))
      shiny::div(class = "stat-grid",
        stat("n", h$n), stat("Pearson r", sprintf("%.4f", h$r)), stat("R-squared", sprintf("%.4f", h$r_squared)),
        stat("t statistic", sprintf("%.3f", h$t_statistic)), stat("df", h$df),
        stat("p-value", format.pval(h$p_value, digits = 4)),
        stat("95% CI for r", sprintf("[%.3f, %.3f]", h$ci_low, h$ci_high)), stat("Decision", h$decision))
    })
    output$hyp_result <- shiny::renderUI({
      h <- hyp()
      shiny::div(class = paste("alert mt-3", if (h$p_value < h$alpha) "alert-success" else "alert-warning"),
                 shiny::h5(shiny::icon(if (h$p_value < h$alpha) "circle-check" else "circle-xmark"), " ", h$decision),
                 shiny::p(class = "mb-1", h$conclusion),
                 shiny::p(class = "small mb-0", shiny::strong("What is a p-value? "),
                          "It is the probability of seeing a relationship at least this strong if H0 were true. ",
                          "A p-value below 0.05 means such a result would be very unlikely by chance alone."))
    })
    output$ttest <- shiny::renderUI({
      t <- t_test_high_low_study(d()); if (is.null(t)) return(NULL)
      shiny::p(class = "small text-muted", sprintf(
        "Extra check (Welch t-test): students studying more than the median (%.1f h) average %.1f marks vs %.1f for the rest (t = %.2f, p %s, %s).",
        t$median_hours, t$means[["Above median"]], t$means[["At/below median"]], t$t, fmt_p(t$p_value),
        if (t$significant) "significant" else "not significant"))
    })

    fit_line <- function(m) {
      s <- regression_summary(m)
      shiny::p(shiny::span(class = "badge bg-primary me-1", sprintf("R-squared = %.3f", s$r_squared)),
               shiny::span(class = "badge bg-secondary me-1", sprintf("Adj. R-squared = %.3f", s$adj_r_squared)),
               shiny::span(class = "badge bg-info me-1", sprintf("F p %s", fmt_p(s$p_value))),
               shiny::span(class = "badge bg-light text-dark", sprintf("n = %d", s$n)),
               shiny::br(), shiny::code(regression_equation(m, 3)))
    }
    output$simple_fit <- shiny::renderUI(fit_line(ms()))
    output$multi_fit  <- shiny::renderUI(fit_line(mm()))
    output$simple_tab <- DT::renderDT(dt_table(regression_table(ms()), 5, dom = "t"))
    output$multi_tab  <- DT::renderDT(dt_table(regression_table(mm()), 10, dom = "t"))
    output$simple_explain <- shiny::renderUI(shiny::div(class = "alert alert-light border mt-2 small", explain_simple_regression(ms())))

    output$resid <- plotly::renderPlotly({
      r <- residual_data(mm())
      plotly::plot_ly(r, x = ~Fitted, y = ~Residual, type = "scatter", mode = "markers",
                      marker = list(color = COLORS$blue, opacity = .7)) |>
        plotly::layout(shapes = list(list(type = "line", x0 = min(r$Fitted), x1 = max(r$Fitted), y0 = 0, y1 = 0,
                                          line = list(dash = "dash", color = COLORS$red)))) |>
        style_plotly("residuals")
    })
    output$qq <- plotly::renderPlotly({
      r <- sort(stats::rstandard(mm())); q <- stats::qnorm(stats::ppoints(length(r)))
      plotly::plot_ly(x = q, y = r, type = "scatter", mode = "markers", marker = list(color = COLORS$purple), name = "Residuals") |>
        plotly::add_lines(x = range(q), y = range(q), inherit = FALSE, name = "Normal line", line = list(color = COLORS$navy)) |>
        plotly::layout(xaxis = list(title = "Theoretical quantiles"), yaxis = list(title = "Standardised residuals"),
                       showlegend = FALSE) |> style_plotly("qq_plot")
    })
    output$diag <- shiny::renderUI({
      sw <- residual_normality(mm())
      shiny::tagList(
        if (!is.null(sw)) shiny::p(class = "small", sprintf("Shapiro-Wilk normality test: W = %.3f, p %s. %s", sw$W, fmt_p(sw$p_value),
          if (sw$p_value < 0.05) "Residuals deviate from normality (common with real data; interpret p-values with care)."
          else "No evidence against normal residuals.")),
        shiny::p(class = "small mb-1", shiny::strong("Variance Inflation Factor (VIF)"), " - values above 5 mean predictors overlap strongly:"))
    })
    output$vif <- DT::renderDT(dt_table(regression_vif(mm()), 5, dom = "t"))

    shiny::observeEvent(input$save, {
      h <- hyp(); s1 <- regression_summary(ms()); s2 <- regression_summary(mm())
      ok <- safely_run({
        save_analysis(con, user()$user_id, "hypothesis", h[c("n", "r", "t_statistic", "p_value", "decision")])
        save_analysis(con, user()$user_id, "regression", list(simple_r2 = s1$r_squared, multiple_r2 = s2$r_squared,
                      multiple_adj_r2 = s2$adj_r_squared, equation = regression_equation(mm())))
      }, "Save failed")
      if (!is.null(ok)) notify("Hypothesis test and regression saved to history.")
    })
  })
}
