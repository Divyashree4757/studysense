# =====================================================================
# modules/mod_dashboard.R  -  Page 3: Main dashboard
# Every number is calculated from the database at run time.
# =====================================================================

mod_dashboard_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    page_header("Dashboard", "Live overview of student performance", "gauge-high"),
    shiny::uiOutput(ns("body")))
}

mod_dashboard_server <- function(id, con, user, all_data, db_version) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    filter_server_logic(input, session, con, db_version)

    data_f <- shiny::reactive({
      apply_filters(all_data(), input$f_gender, input$f_hours, input$f_dataset)
    })

    # ---- Each role gets its own dashboard layout -----------------------------
    output$body <- shiny::renderUI({
      u <- user(); shiny::req(u)
      first <- sub("^(Prof\\.|Dr\\.)\\s+", "", u$full_name); first <- strsplit(first, " ")[[1]][1]
      if (u$role == "student") return(shiny::tagList(
        welcome_banner("student", paste0("Hi ", first, "!"), "Here is how your study habits compare with your class.", "user-graduate"),
        student_view_ui(ns)))
      if (u$role == "admin") return(shiny::tagList(
        welcome_banner("admin", paste("Welcome,", u$full_name), "System overview: users, activity, data and academic snapshot.", "user-shield"),
        admin_view_ui(ns)))
      shiny::tagList(
        welcome_banner("teacher", paste("Welcome,", u$full_name), shiny::textOutput(ns("support_line"), inline = TRUE), "chalkboard-user"),
        bslib::layout_sidebar(
          sidebar = bslib::sidebar(title = "Filters", width = 260, open = "desktop", filter_controls(ns)),
          shiny::uiOutput(ns("kpis")),
          bslib::layout_columns(col_widths = c(6, 6),
            ui_card("Performance overview: study hours vs score", plotly::plotlyOutput(ns("p_overview"), height = 320)),
            ui_card("Study-hour distribution", plotly::plotlyOutput(ns("p_hours"), height = 320))),
          bslib::layout_columns(col_widths = c(5, 7),
            ui_card("Academic performance distribution", plotly::plotlyOutput(ns("p_perf"), height = 300)),
            ui_card("Key insights", shiny::uiOutput(ns("insights")))),
          bslib::layout_columns(col_widths = c(7, 5),
            ui_card("Students who may need support", DT::DTOutput(ns("support_tbl"))),
            ui_card("Recent uploads", DT::DTOutput(ns("recent_uploads"))))))
    })

    output$support_line <- shiny::renderText({
      d <- data_f(); n <- sum(d$Academic_Performance < 55)
      sprintf("%d students in the current view score below 55 and may need support.", n)
    })
    output$support_tbl <- DT::renderDT({
      s <- students_needing_support(data_f())
      dt_table(utils::head(s[, c("Student_ID", "Name", "Study_Hours", "Attendance", "Academic_Performance", "Reason")], 50), 5)
    })

    output$kpis <- shiny::renderUI({
      k <- dashboard_kpis(data_f())
      shiny::div(class = "kpi-grid",
        kpi_card("Total students", fmt_num(k$students, 0), "users", COLORS$navy, paste(fmt_num(k$records, 0), "records")),
        kpi_card("Avg study hours", fmt_num(k$avg_study, 2), "clock", COLORS$blue, "per day"),
        kpi_card("Avg academic score", fmt_num(k$avg_score), "star", COLORS$purple, "out of 100"),
        kpi_card("Highest score", fmt_num(k$max_score, 0), "arrow-trend-up", COLORS$green),
        kpi_card("Lowest score", fmt_num(k$min_score, 0), "arrow-trend-down", COLORS$red),
        kpi_card("Avg attendance", paste0(fmt_num(k$avg_att), "%"), "calendar-check", "#0EA5E9"),
        kpi_card("Avg sleep", fmt_num(k$avg_sleep, 2), "bed", COLORS$amber, "hours"),
        kpi_card("Assignment completion", paste0(fmt_num(k$avg_assign), "%"), "list-check", COLORS$navy, "average rate"))
    })

    output$p_overview <- plotly::renderPlotly({
      d <- data_f(); shiny::validate(shiny::need(nrow(d) > 2, "Not enough data for this filter."))
      fit <- stats::lm(Academic_Performance ~ Study_Hours, d)
      xs <- seq(min(d$Study_Hours), max(d$Study_Hours), length.out = 50)
      plotly::plot_ly(d, x = ~Study_Hours, y = ~Academic_Performance, type = "scatter", mode = "markers",
                      color = ~Gender, colors = PALETTE[1:3],
                      text = ~paste0(Student_ID, " - ", Name, "<br>Study: ", Study_Hours, " h<br>Score: ", Academic_Performance),
                      hoverinfo = "text", marker = list(size = 8, opacity = .75)) |>
        plotly::add_lines(x = xs, y = stats::predict(fit, data.frame(Study_Hours = xs)), inherit = FALSE,
                          name = "Trend", line = list(color = COLORS$navy, width = 3)) |>
        plotly::layout(xaxis = list(title = "Study hours per day"), yaxis = list(title = "Academic score")) |>
        style_plotly("overview")
    })

    output$p_hours <- plotly::renderPlotly({
      d <- data_f(); shiny::validate(shiny::need(nrow(d) > 0, "No data."))
      plotly::plot_ly(d, x = ~Study_Hours, type = "histogram", nbinsx = 15,
                      marker = list(color = COLORS$blue, line = list(color = "white", width = 1))) |>
        plotly::layout(xaxis = list(title = "Study hours per day"), yaxis = list(title = "Students"), bargap = .05) |>
        style_plotly("study_hours_distribution")
    })

    output$p_perf <- plotly::renderPlotly({
      d <- data_f(); shiny::validate(shiny::need(nrow(d) > 0, "No data."))
      t <- as.data.frame(table(Category = performance_category(d$Academic_Performance)))
      plotly::plot_ly(t, x = ~Category, y = ~Freq, type = "bar", text = ~Freq, textposition = "outside",
                      marker = list(color = c(COLORS$red, COLORS$amber, COLORS$blue, COLORS$green))) |>
        plotly::layout(xaxis = list(title = ""), yaxis = list(title = "Students", range = c(0, max(t$Freq) * 1.2))) |>
        style_plotly("performance_distribution")
    })

    output$insights <- shiny::renderUI({
      d <- data_f()
      ins <- safely_run(generate_insights(d), "Insights")
      if (is.null(ins)) return(empty_state())
      shiny::tags$ul(class = "insight-list",
        lapply(seq_len(min(5, nrow(ins))), function(i)
          shiny::tags$li(shiny::icon(ins$Icon[i]), shiny::span(ins$Insight[i]))))
    })

    output$recent_uploads <- DT::renderDT({
      db_version()
      d <- get_datasets(con)
      dt_table(utils::head(d[, c("dataset_id", "file_name", "n_rows", "source", "uploaded_at")], 5), 5, dom = "t")
    })


    # ---- Admin role: system overview dashboard ----------------------------------
    admin_view_ui <- function(ns) {
      shiny::tagList(
        shiny::div(class = "section-label", "System"),
        shiny::uiOutput(ns("a_kpis")),
        bslib::layout_columns(col_widths = c(4, 8),
          ui_card("Users by role", plotly::plotlyOutput(ns("a_roles"), height = 280)),
          ui_card("System activity - last 14 days", plotly::plotlyOutput(ns("a_activity"), height = 280))),
        bslib::layout_columns(col_widths = c(7, 5),
          ui_card("Recent system activity", DT::DTOutput(ns("a_log"))),
          ui_card("Recent uploads", DT::DTOutput(ns("recent_uploads")))),
        shiny::div(class = "section-label mt-2", "Academic snapshot (all students)"),
        shiny::uiOutput(ns("a_academic")))
    }
    admin_tick <- shiny::reactive({ db_version(); shiny::invalidateLater(30000); Sys.time() })
    output$a_kpis <- shiny::renderUI({
      shiny::req(user()$role == "admin"); admin_tick()
      r <- db_query(con, "SELECT role, COUNT(*) AS n, SUM(is_active) AS active FROM users GROUP BY role")
      n <- function(role) { v <- r$n[r$role == role]; if (length(v)) v else 0 }
      today <- format(Sys.Date(), "%Y-%m-%d")
      logins <- db_query(con, "SELECT COUNT(*) AS n FROM activity_log WHERE action = 'LOGIN' AND created_at >= ?", list(today))$n
      fails  <- db_query(con, "SELECT COUNT(*) AS n FROM activity_log WHERE action = 'LOGIN_FAILED' AND created_at >= ?", list(today))$n
      cnt <- stats::setNames(get_table_counts(con)$rows, get_table_counts(con)$table)
      shiny::div(class = "kpi-grid",
        kpi_card("Total users", sum(r$n), "users", COLORS$navy, sprintf("%d active", sum(r$active))),
        kpi_card("Admins / Teachers", paste(n("admin"), "/", n("teacher")), "user-tie", COLORS$blue),
        kpi_card("Student accounts", n("student"), "user-graduate", COLORS$purple),
        kpi_card("Logins today", logins, "right-to-bracket", COLORS$green, sprintf("%d failed attempts", fails)),
        kpi_card("Datasets", cnt[["uploaded_datasets"]], "database", "#0EA5E9", sprintf("%d records", cnt[["academic_records"]])),
        kpi_card("Predictions", cnt[["predictions"]], "brain", COLORS$amber, sprintf("%d saved analyses", cnt[["analysis_history"]])))
    })
    output$a_roles <- plotly::renderPlotly({
      shiny::req(user()$role == "admin"); admin_tick()
      r <- db_query(con, "SELECT role, COUNT(*) AS n FROM users GROUP BY role")
      plotly::plot_ly(r, labels = ~tools::toTitleCase(role), values = ~n, type = "pie", hole = .55,
                      textinfo = "label+value", marker = list(colors = c(COLORS$navy, COLORS$purple, COLORS$blue))) |>
        plotly::layout(showlegend = FALSE) |> style_plotly("users_by_role")
    })
    output$a_activity <- plotly::renderPlotly({
      shiny::req(user()$role == "admin"); admin_tick()
      since <- format(Sys.Date() - 13, "%Y-%m-%d")
      a <- db_query(con, "SELECT substr(created_at, 1, 10) AS day, action FROM activity_log WHERE created_at >= ?", list(since))
      days <- format(seq(Sys.Date() - 13, Sys.Date(), by = "day"), "%Y-%m-%d")
      grp <- function(x) ifelse(x %in% c("LOGIN", "LOGOUT", "REGISTER"), "Logins & accounts",
                         ifelse(x == "LOGIN_FAILED", "Failed logins",
                         ifelse(x %in% c("PREDICTION", "REPORT", "EXPORT"), "Predictions & reports", "Data changes")))
      a$Group <- if (nrow(a)) grp(a$action) else character(0)
      p <- plotly::plot_ly()
      cols <- c("Logins & accounts" = COLORS$blue, "Data changes" = COLORS$purple,
                "Predictions & reports" = COLORS$green, "Failed logins" = COLORS$red)
      for (g in names(cols)) {
        y <- vapply(days, function(d) sum(a$day == d & a$Group == g), numeric(1))
        p <- plotly::add_bars(p, x = days, y = y, name = g, marker = list(color = cols[[g]]))
      }
      p |> plotly::layout(barmode = "stack", xaxis = list(title = "", type = "category", tickangle = -40),
                          yaxis = list(title = "Events"), legend = list(orientation = "h", y = -0.35)) |>
        style_plotly("system_activity")
    })
    output$a_log <- DT::renderDT({
      shiny::req(user()$role == "admin"); admin_tick()
      dt_table(db_query(con, "SELECT a.created_at AS time, COALESCE(u.full_name, '-') AS user, a.action, a.details
                              FROM activity_log a LEFT JOIN users u ON u.user_id = a.user_id
                              ORDER BY a.log_id DESC LIMIT 50"), 6)
    })
    output$a_academic <- shiny::renderUI({
      shiny::req(user()$role == "admin")
      k <- dashboard_kpis(all_data())
      shiny::div(class = "kpi-grid",
        kpi_card("Students", fmt_num(k$students, 0), "users", COLORS$navy),
        kpi_card("Avg study hours", fmt_num(k$avg_study, 2), "clock", COLORS$blue),
        kpi_card("Avg academic score", fmt_num(k$avg_score), "star", COLORS$purple),
        kpi_card("Highest / lowest", paste(fmt_num(k$max_score, 0), "/", fmt_num(k$min_score, 0)), "arrows-up-down", COLORS$green),
        kpi_card("Avg attendance", paste0(fmt_num(k$avg_att), "%"), "calendar-check", "#0EA5E9"),
        kpi_card("Assignment completion", paste0(fmt_num(k$avg_assign), "%"), "list-check", COLORS$amber))
    })

    # ---- Student role: personal dashboard ------------------------------------
    student_view_ui <- function(ns) {
      shiny::tagList(
        shiny::uiOutput(ns("s_kpis")),
        bslib::layout_columns(col_widths = c(7, 5),
          ui_card("Your latest record vs class average", plotly::plotlyOutput(ns("s_compare"), height = 340)),
          ui_card("Where you stand", shiny::uiOutput(ns("s_rank")))),
        ui_card("Your academic records", DT::DTOutput(ns("s_records"))))
    }
    my_data <- shiny::reactive({
      u <- user(); d <- all_data()
      if (is.na(u$student_id)) d[0, ] else d[d$Student_ID == u$student_id, ]
    })
    output$s_kpis <- shiny::renderUI({
      d <- my_data()
      if (!nrow(d)) return(shiny::div(class = "alert alert-info",
        "Your account is not linked to a student record yet. Ask your teacher or the administrator to link your Student ID."))
      last <- d[nrow(d), ]
      shiny::div(class = "kpi-grid",
        kpi_card("Latest score", fmt_num(last$Academic_Performance, 0), "star", COLORS$purple),
        kpi_card("Study hours", fmt_num(last$Study_Hours, 1), "clock", COLORS$blue, "per day"),
        kpi_card("Attendance", paste0(fmt_num(last$Attendance), "%"), "calendar-check", "#0EA5E9"),
        kpi_card("Sleep", fmt_num(last$Sleep_Hours, 1), "bed", COLORS$amber, "hours"))
    })
    output$s_compare <- plotly::renderPlotly({
      d <- my_data(); shiny::req(nrow(d) > 0)
      cols <- names(NUMERIC_RANGES); last <- unlist(d[nrow(d), cols]); avg <- colMeans(all_data()[, cols])
      plotly::plot_ly(y = unname(VAR_LABELS[cols]), x = last, type = "bar", orientation = "h", name = "You",
                      marker = list(color = COLORS$purple)) |>
        plotly::add_trace(x = avg, name = "Class average", marker = list(color = "#CBD5E1")) |>
        plotly::layout(barmode = "group", xaxis = list(title = ""), yaxis = list(title = "")) |> style_plotly("my_comparison")
    })
    output$s_rank <- shiny::renderUI({
      d <- my_data(); shiny::req(nrow(d) > 0)
      sc <- d$Academic_Performance[nrow(d)]; all <- all_data()$Academic_Performance
      pct <- round(100 * mean(all <= sc))
      shiny::div(class = "text-center p-3",
        shiny::div(class = "big-number", paste0(pct, "%")),
        shiny::p(sprintf("Your latest score (%s) is equal to or higher than %d%% of records in the class.", sc, pct)),
        shiny::p(class = "badge bg-primary fs-6", as.character(performance_category(sc))),
        shiny::p(class = "small text-muted mt-3", "Use the Prediction page to estimate how changes in habits relate to expected scores."))
    })
    output$s_records <- DT::renderDT({
      d <- my_data(); shiny::req(nrow(d) > 0)
      dt_table(d[, c("Student_ID", names(NUMERIC_RANGES), "recorded_at")])
    })
  })
}
