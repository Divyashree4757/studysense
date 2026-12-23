# =====================================================================
# R/ui_helpers.R  -  Small reusable UI building blocks
# =====================================================================

app_theme <- function() {
  bslib::bs_theme(
    version = 5, bg = "#FFFFFF", fg = "#0F172A",
    primary = COLORS$blue, secondary = COLORS$purple, info = "#0EA5E9",
    success = COLORS$green, warning = COLORS$amber, danger = COLORS$red,
    base_font = bslib::font_google("Inter", local = FALSE),
    heading_font = bslib::font_google("Inter", local = FALSE),
    "border-radius" = "0.75rem", "card-border-radius" = "1rem",
    "navbar-bg" = COLORS$navy)
}

kpi_card <- function(title, value, icon_name, color = COLORS$blue, subtitle = NULL) {
  shiny::div(class = "kpi-card",
    shiny::div(class = "kpi-icon", style = sprintf("background:%s1A;color:%s", color, color),
               shiny::icon(icon_name)),
    shiny::div(shiny::div(class = "kpi-title", title),
               shiny::div(class = "kpi-value", value),
               if (!is.null(subtitle)) shiny::div(class = "kpi-sub", subtitle)))
}

page_header <- function(title, subtitle = NULL, icon_name = NULL) {
  shiny::div(class = "page-header",
    shiny::h3(if (!is.null(icon_name)) shiny::icon(icon_name), title),
    if (!is.null(subtitle)) shiny::p(class = "text-muted mb-0", subtitle))
}

# Card with a header
ui_card <- function(title, ..., full_screen = TRUE, height = NULL, class = NULL) {
  bslib::card(full_screen = full_screen, height = height, class = class,
              bslib::card_header(title), bslib::card_body(...))
}

# Plotly with consistent look + download (camera) button
style_plotly <- function(p, filename = "chart") {
  p |>
    plotly::layout(font = list(family = "Inter, sans-serif", color = "#0F172A"),
                   paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
                   margin = list(l = 50, r = 20, t = 30, b = 50),
                   hoverlabel = list(bgcolor = "white")) |>
    plotly::config(displaylogo = FALSE,
                   toImageButtonOptions = list(format = "png", filename = filename, scale = 2),
                   modeBarButtonsToRemove = c("lasso2d", "select2d"))
}

dt_table <- function(df, page_length = 10, dom = "frtip", ...) {
  DT::datatable(df, rownames = FALSE, filter = "none", selection = "single",
                class = "compact stripe hover",
                options = list(pageLength = page_length, scrollX = TRUE, dom = dom, ...))
}

fmt_num <- function(x, digits = 1) {
  if (is.null(x) || length(x) == 0 || is.na(x)) "-" else formatC(x, format = "f", digits = digits, big.mark = ",")
}

empty_state <- function(msg = "No data available. Upload a dataset or add students first.") {
  shiny::div(class = "empty-state", shiny::icon("database"), shiny::p(msg))
}

notify <- function(msg, type = "message", duration = 4) {
  shiny::showNotification(msg, type = type, duration = duration)
}

# Run code safely: show a friendly error instead of crashing the session
safely_run <- function(expr, error_msg = "Something went wrong") {
  tryCatch(expr, error = function(e) {
    notify(paste0(error_msg, ": ", conditionMessage(e)), "error", 8)
    NULL
  })
}

filter_controls <- function(ns, max_hours = 16) {
  shiny::tagList(
    shiny::selectInput(ns("f_gender"), "Gender", choices = c("All", VALID_GENDERS),
                       selected = "All", multiple = TRUE),
    shiny::sliderInput(ns("f_hours"), "Study hours range", min = 0, max = max_hours,
                       value = c(0, max_hours), step = 0.5),
    shiny::selectInput(ns("f_dataset"), "Dataset", choices = c("All datasets" = "all")),
    shiny::actionButton(ns("f_reset"), "Reset filters", icon = shiny::icon("rotate-left"),
                        class = "btn-outline-secondary btn-sm w-100"))
}

# Keep dataset dropdown in sync and support Reset
filter_server_logic <- function(input, session, con, db_version) {
  shiny::observe({
    db_version()
    ds <- get_datasets(con)
    ch <- c("All datasets" = "all", stats::setNames(as.character(ds$dataset_id),
                                                    paste0("#", ds$dataset_id, " ", ds$file_name)))
    shiny::updateSelectInput(session, "f_dataset", choices = ch,
                             selected = shiny::isolate(input$f_dataset) %||% "all")
  })
  shiny::observeEvent(input$f_reset, {
    shiny::updateSelectInput(session, "f_gender", selected = "All")
    shiny::updateSliderInput(session, "f_hours", value = c(0, 16))
    shiny::updateSelectInput(session, "f_dataset", selected = "all")
  })
}

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

welcome_banner <- function(role, title, subtitle, icon_name) {
  shiny::div(class = paste0("welcome welcome-", role), shiny::div(class = "w-icon", shiny::icon(icon_name)),
             shiny::div(shiny::h4(title), shiny::p(subtitle)))
}

# ---- StudySense shared helpers -----------------------------------------------
# A student picker: teachers/admins choose any student, students see only themselves
student_picker_ui <- function(ns) shiny::uiOutput(ns("picker"))

student_picker_server <- function(input, output, session, user, latest_data) {
  output$picker <- shiny::renderUI({
    u <- user(); shiny::req(u)
    if (u$role == "student") return(NULL)
    d <- latest_data(); shiny::req(nrow(d) > 0)
    ch <- stats::setNames(d$Student_ID, paste(d$Student_ID, "-", d$Name))
    shiny::selectizeInput(session$ns("sid"), "Student", ch,
                          selected = shiny::isolate(input$sid) %||% ch[[1]], width = "100%")
  })
  shiny::reactive({
    u <- user(); shiny::req(u)
    if (u$role == "student") {
      shiny::validate(shiny::need(!is.na(u$student_id),
        "Your account is not linked to a student record yet. Ask the administrator to link your Student ID."))
      return(u$student_id)
    }
    shiny::req(input$sid); input$sid
  })
}

disclaimer <- function(text, icon_name = "circle-info", class = "alert-warning") {
  shiny::div(class = paste("alert small py-2", class), shiny::icon(icon_name), " ", text)
}

priority_badge <- function(p) {
  cls <- c(High = "bg-danger", Medium = "bg-warning text-dark", Low = "bg-secondary")[[as.character(p)]]
  shiny::span(class = paste("badge", cls), as.character(p))
}

feature_header <- function(num, title, tagline, icon_name) {
  shiny::div(class = "feature-header",
    shiny::div(class = "feature-num", num),
    shiny::div(shiny::h3(shiny::icon(icon_name), title), shiny::p(class = "text-muted mb-0", tagline)))
}
