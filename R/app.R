# Internal helpers ----------------------------------------------------------

#' Standardize an issues data frame
#' @noRd
.standardize_issues <- function(df) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) {
    return(data.frame(
      rule_id = character(), severity = character(), domain = character(),
      variable = character(), count = integer(), message = character(),
      record = character(), stringsAsFactors = FALSE
    ))
  }
  names(df) <- tolower(names(df))
  expected <- c("rule_id", "severity", "domain", "variable", "count", "message", "record")
  for (col in expected) {
    if (!col %in% names(df)) df[[col]] <- NA
  }
  df$severity <- tools::toTitleCase(tolower(as.character(df$severity)))
  df$severity[!df$severity %in% c("Reject", "Error", "Warning", "Note")] <- "Note"
  if (!is.numeric(df$count)) df$count <- suppressWarnings(as.integer(df$count))
  df
}

#' Try to load a single source row from a study folder
#' @noRd
.lookup_source_row <- function(study_path, domain, record) {
  if (is.null(study_path) || !dir.exists(study_path) || is.na(domain) || is.na(record)) {
    return(NULL)
  }
  domain <- toupper(as.character(domain))
  record <- suppressWarnings(as.integer(record))
  if (is.na(record) || record < 1) return(NULL)

  candidates <- list.files(study_path, pattern = paste0("^", domain, "\\.(csv|rds|xpt)$"),
                           ignore.case = TRUE, full.names = TRUE)
  if (length(candidates) == 0) return(NULL)

  f <- candidates[1]
  ext <- tolower(tools::file_ext(f))
  df <- tryCatch({
    if (ext == "csv") {
      utils::read.csv(f, stringsAsFactors = FALSE)
    } else if (ext == "rds") {
      readRDS(f)
    } else if (ext == "xpt" && requireNamespace("haven", quietly = TRUE)) {
      haven::read_xpt(f)
    } else {
      NULL
    }
  }, error = function(e) NULL)

  if (is.null(df) || nrow(df) < record) return(NULL)
  as.data.frame(df[record, , drop = FALSE])
}

#' Path for persistent saved views
#' @noRd
.views_file <- function() {
  file.path(tools::R_user_dir("openstudyapp", which = "data"), "saved_views.rds")
}

#' Load persistent views
#' @noRd
.load_views <- function() {
  f <- .views_file()
  if (file.exists(f)) {
    tryCatch(readRDS(f), error = function(e) list())
  } else {
    list()
  }
}

#' Save persistent views
#' @noRd
.save_views <- function(views) {
  dir.create(dirname(.views_file()), recursive = TRUE, showWarnings = FALSE)
  tryCatch(saveRDS(views, .views_file()), error = function(e) NULL)
}

#' Bundled example issues data
#'
#' @return A data frame of issues.
#' @export
#' @examples
#' head(example_issues())
example_issues <- function() {
  path <- system.file("extdata", "example_issues.csv", package = "openstudyapp")
  if (!nzchar(path)) stop("Example data not found. Is the package installed?")
  read_osv_report(path)
}

#' Read an openstudyval report
#'
#' @param x Path to a CSV file, an object of class `osv_report`, or a data frame.
#' @return A data frame of issues with standardized columns.
#' @export
#' @examples
#' \dontrun{
#' issues <- read_osv_report("validation-report.csv")
#' }
read_osv_report <- function(x) {
  if (inherits(x, "osv_report")) {
    df <- as.data.frame(x)
  } else if (is.data.frame(x)) {
    df <- x
  } else if (is.character(x) && length(x) == 1 && file.exists(x)) {
    df <- utils::read.csv(x, stringsAsFactors = FALSE)
  } else {
    stop("Provide a path to a CSV, an osv_report, or a data frame.", call. = FALSE)
  }
  .standardize_issues(df)
}

#' Deploy openstudyapp
#'
#' Helper that prints deployment instructions for rsconnect and Docker.
#'
#' @return Invisibly, a list of deployment notes.
#' @export
deploy_openstudyapp <- function() {
  cat("=== openstudyapp deployment helpers ===\n\n")
  cat("1. rsconnect / shinyapps.io:\n")
  cat("   Create an app.R:\n")
  cat("     library(openstudyapp)\n")
  cat("     run_openstudyapp()\n")
  cat("   Then: rsconnect::deployApp()\n\n")
  cat("2. Docker:\n")
  cat("   Sample Dockerfile at:\n")
  cat("   ", system.file("docker", "Dockerfile", package = "openstudyapp"), "\n\n")
  invisible(list(
    rsconnect = "Use an app.R that calls run_openstudyapp()",
    docker = system.file("docker", "Dockerfile", package = "openstudyapp")
  ))
}

#' Launch the openstudyapp explorer
#'
#' @param report Optional. A path to a CSV report, an `osv_report` object, or a data frame of issues.
#' @param study_path Optional path to the original study folder for source-row lookup.
#' @param ... Additional arguments passed to `shiny::shinyApp()`.
#' @return A Shiny app object.
#' @export
#' @examples
#' \dontrun{
#' run_openstudyapp()
#' }
run_openstudyapp <- function(report = NULL, study_path = NULL, ...) {
  default_cols <- c("severity", "rule_id", "domain", "variable", "count", "message")

  ui <- bslib::page_sidebar(
    title = "openstudyapp",
    theme = bslib::bs_theme(
      version = 5,
      bootswatch = "flatly",
      primary = "#2c3e50",
      base_font = bslib::font_google("Inter")
    ),
    sidebar = bslib::sidebar(
      title = "Controls",
      width = 400,
      shiny::div(
        class = "d-flex justify-content-between align-items-center mb-3",
        shiny::tags$span("Theme"),
        shiny::actionButton("toggle_theme", "Dark / Light", class = "btn-sm btn-outline-secondary")
      ),
      shiny::div(
        class = "d-grid gap-2 mb-3",
        shiny::actionButton("load_example", "Load Example Report",
                            class = "btn-outline-primary", icon = shiny::icon("flask"))
      ),
      shiny::fileInput("report_file", "Upload primary CSV report",
                       accept = c(".csv", ".CSV"), buttonLabel = "Browse..."),
      shiny::fileInput("report_file2", "Upload second report (comparison)",
                       accept = c(".csv", ".CSV"), buttonLabel = "Browse..."),
      shiny::hr(),
      shiny::div(
        class = "d-flex gap-2 mb-2",
        shiny::actionButton("preset_critical", "Reject + Error", class = "btn-sm btn-outline-danger"),
        shiny::actionButton("preset_all", "All Severities", class = "btn-sm btn-outline-secondary")
      ),
      shiny::selectInput("severity", "Severity",
                         choices = c("Reject", "Error", "Warning", "Note"),
                         selected = c("Reject", "Error", "Warning"), multiple = TRUE),
      shiny::selectInput("domain", "Domain", choices = character(0), multiple = TRUE),
      shiny::textInput("search", "Search", placeholder = "rule, message, variable..."),
      shiny::checkboxGroupInput("columns", "Columns to show",
                                choices = default_cols, selected = default_cols),
      shiny::hr(),
      shiny::textInput("view_name", "Save current filters as", placeholder = "e.g. Critical only"),
      shiny::div(class = "d-grid gap-2",
                 shiny::actionButton("save_view", "Save View (persistent)", class = "btn-sm btn-outline-primary"),
                 shiny::selectInput("load_view", "Load saved view", choices = character(0))),
      shiny::div(class = "d-grid gap-2 mt-2",
                 shiny::actionButton("reset_filters", "Reset Filters",
                                     class = "btn-outline-secondary btn-sm",
                                     icon = shiny::icon("rotate-left"))),
      shiny::hr(),
      shiny::div(class = "d-grid gap-2",
                 shiny::downloadButton("download_csv", "Download CSV", class = "btn-sm"),
                 shiny::downloadButton("download_xlsx", "Download Excel", class = "btn-sm"),
                 shiny::downloadButton("download_html", "Export HTML Report", class = "btn-sm")),
      shiny::br(),
      shiny::tags$div(class = "text-muted small",
                      "Companion to openstudyval. Hooks for definecore / clintrace when installed.")
    ),
    shiny::div(
      class = "container-fluid",
      bslib::card(bslib::card_header("Summary"), shiny::uiOutput("summary_ui")),
      bslib::card(bslib::card_header("Issues (primary)"), DT::DTOutput("issues_table")),
      bslib::card(bslib::card_header("Comparison / Second report (diff highlighted)"), DT::DTOutput("issues_table2")),
      bslib::card(bslib::card_header("Issue Detail"), shiny::uiOutput("detail_ui"))
    )
  )

  server <- function(input, output, session) {
    issues <- shiny::reactiveVal(NULL)
    issues2 <- shiny::reactiveVal(NULL)
    study_dir <- shiny::reactiveVal(study_path)
    saved_views <- shiny::reactiveVal(.load_views())
    is_dark <- shiny::reactiveVal(FALSE)

    # Theme toggle
    shiny::observeEvent(input$toggle_theme, {
      is_dark(!is_dark())
      theme <- if (is_dark()) {
        bslib::bs_theme(version = 5, bootswatch = "darkly", primary = "#2c3e50")
      } else {
        bslib::bs_theme(version = 5, bootswatch = "flatly", primary = "#2c3e50")
      }
      session$setCurrentTheme(theme)
    })

    shiny::observe({
      views <- saved_views()
      shiny::updateSelectInput(session, "load_view", choices = c("", names(views)))
    })

    shiny::observeEvent(input$load_example, {
      issues(.standardize_issues(example_issues()))
      shiny::showNotification("Example report loaded", type = "message", duration = 3)
    })

    shiny::observeEvent(input$report_file, {
      shiny::req(input$report_file)
      tryCatch({
        df <- utils::read.csv(input$report_file$datapath, stringsAsFactors = FALSE)
        if (nrow(df) == 0) stop("Empty file")
        issues(.standardize_issues(df))
        shiny::showNotification("Primary report loaded", type = "message", duration = 3)
      }, error = function(e) {
        shiny::showNotification(paste("Failed to load primary report:", conditionMessage(e)), type = "error", duration = 5)
      })
    })

    shiny::observeEvent(input$report_file2, {
      shiny::req(input$report_file2)
      tryCatch({
        df <- utils::read.csv(input$report_file2$datapath, stringsAsFactors = FALSE)
        if (nrow(df) == 0) stop("Empty file")
        issues2(.standardize_issues(df))
        shiny::showNotification("Second report loaded", type = "message", duration = 3)
      }, error = function(e) {
        shiny::showNotification(paste("Failed to load second report:", conditionMessage(e)), type = "error", duration = 5)
      })
    })

    shiny::observe({
      if (!is.null(report)) {
        tryCatch({
          issues(read_osv_report(report))
        }, error = function(e) {
          shiny::showNotification(paste("Could not load supplied report:", conditionMessage(e)), type = "error")
        })
      }
    })

    shiny::observe({
      data <- issues()
      if (!is.null(data) && nrow(data) > 0) {
        domains <- sort(unique(stats::na.omit(data$domain)))
        shiny::updateSelectInput(session, "domain", choices = domains, selected = domains)
        all_cols <- intersect(names(data), c(default_cols, "record"))
        shiny::updateCheckboxGroupInput(session, "columns", choices = all_cols,
                                        selected = intersect(default_cols, all_cols))
      }
    })

    shiny::observeEvent(input$preset_critical, {
      shiny::updateSelectInput(session, "severity", selected = c("Reject", "Error"))
    })
    shiny::observeEvent(input$preset_all, {
      shiny::updateSelectInput(session, "severity", selected = c("Reject", "Error", "Warning", "Note"))
    })

    shiny::observeEvent(input$save_view, {
      nm <- trimws(input$view_name)
      if (!nzchar(nm)) {
        shiny::showNotification("Enter a name for the view", type = "warning")
        return()
      }
      views <- saved_views()
      views[[nm]] <- list(
        severity = input$severity,
        domain = input$domain,
        search = input$search,
        columns = input$columns
      )
      saved_views(views)
      .save_views(views)
      shiny::updateSelectInput(session, "load_view", choices = c("", names(views)))
      shiny::showNotification(paste("Saved view persistently:", nm), type = "message")
    })

    shiny::observeEvent(input$load_view, {
      nm <- input$load_view
      if (!nzchar(nm)) return()
      views <- saved_views()
      if (!nm %in% names(views)) return()
      v <- views[[nm]]
      shiny::updateSelectInput(session, "severity", selected = v$severity)
      if (length(v$domain)) shiny::updateSelectInput(session, "domain", selected = v$domain)
      shiny::updateTextInput(session, "search", value = v$search %||% "")
      if (length(v$columns)) shiny::updateCheckboxGroupInput(session, "columns", selected = v$columns)
    })

    shiny::observeEvent(input$reset_filters, {
      shiny::updateSelectInput(session, "severity", selected = c("Reject", "Error", "Warning"))
      data <- issues()
      if (!is.null(data) && "domain" %in% names(data)) {
        domains <- sort(unique(stats::na.omit(data$domain)))
        shiny::updateSelectInput(session, "domain", selected = domains)
      }
      shiny::updateTextInput(session, "search", value = "")
    })

    filtered <- shiny::reactive({
      data <- issues()
      if (is.null(data) || nrow(data) == 0) return(data)
      if (length(input$severity) > 0) data <- data[data$severity %in% input$severity, , drop = FALSE]
      if (length(input$domain) > 0 && "domain" %in% names(data)) {
        data <- data[data$domain %in% input$domain | is.na(data$domain), , drop = FALSE]
      }
      if (nzchar(input$search)) {
        pat <- input$search
        cols <- intersect(c("message", "rule_id", "variable", "domain"), names(data))
        if (length(cols)) {
          match <- Reduce(`|`, lapply(cols, function(col) grepl(pat, data[[col]], ignore.case = TRUE)))
          data <- data[match, , drop = FALSE]
        }
      }
      data
    })

    filtered2 <- shiny::reactive({
      data <- issues2()
      if (is.null(data) || nrow(data) == 0) return(data)
      if (length(input$severity) > 0) data <- data[data$severity %in% input$severity, , drop = FALSE]
      if (length(input$domain) > 0 && "domain" %in% names(data)) {
        data <- data[data$domain %in% input$domain | is.na(data$domain), , drop = FALSE]
      }
      if (nzchar(input$search)) {
        pat <- input$search
        cols <- intersect(c("message", "rule_id", "variable", "domain"), names(data))
        if (length(cols)) {
          match <- Reduce(`|`, lapply(cols, function(col) grepl(pat, data[[col]], ignore.case = TRUE)))
          data <- data[match, , drop = FALSE]
        }
      }
      data
    })

    # Diff annotation for second table
    annotated2 <- shiny::reactive({
      d1 <- filtered()
      d2 <- filtered2()
      if (is.null(d2) || nrow(d2) == 0) return(d2)
      if (is.null(d1) || nrow(d1) == 0) {
        d2$diff_status <- "Only in second"
        return(d2)
      }
      # Simple key-based comparison
      key1 <- paste(d1$rule_id, d1$domain, d1$variable, sep = "|")
      key2 <- paste(d2$rule_id, d2$domain, d2$variable, sep = "|")
      d2$diff_status <- ifelse(key2 %in% key1, "In both", "Only in second")
      d2
    })

    output$summary_ui <- shiny::renderUI({
      data <- filtered()
      data2 <- filtered2()
      if (is.null(data) || nrow(data) == 0) {
        return(shiny::tags$p(class = "text-muted fst-italic", "No primary data loaded or no issues match filters."))
      }
      counts <- table(factor(data$severity, levels = c("Reject", "Error", "Warning", "Note")))
      theme_map <- c(Reject = "danger", Error = "warning", Warning = "info", Note = "secondary")
      boxes <- lapply(names(counts), function(sev) {
        bslib::value_box(title = sev, value = as.integer(counts[[sev]]),
                         theme = theme_map[[sev]], showcase = shiny::icon("circle-exclamation"))
      })
      extra <- NULL
      if (!is.null(data2) && nrow(data2) > 0) {
        extra <- shiny::tags$p(class = "mt-2 text-muted",
                                paste("Second report issues (filtered):", nrow(data2)))
      }
      shiny::tagList(bslib::layout_column_wrap(width = 1/4, gap = "1rem", !!!boxes), extra)
    })

    make_dt <- function(data, annotate = FALSE) {
      if (is.null(data) || nrow(data) == 0) return(NULL)
      cols <- if (length(input$columns)) input$columns else default_cols
      cols <- intersect(cols, names(data))
      if (annotate && "diff_status" %in% names(data)) cols <- c(cols, "diff_status")
      if (length(cols) == 0) cols <- intersect(default_cols, names(data))
      data <- data[, cols, drop = FALSE]
      dt <- DT::datatable(data,
                          options = list(pageLength = 15, scrollX = TRUE, dom = "ltip",
                                         columnDefs = list(list(className = "dt-left", targets = "_all"))),
                          rownames = FALSE, selection = "single",
                          class = "table table-striped table-hover compact")
      if ("severity" %in% names(data)) {
        dt <- DT::formatStyle(dt, "severity",
          backgroundColor = DT::styleEqual(c("Reject", "Error", "Warning", "Note"),
                                           c("#f8d7da", "#fff3cd", "#d1ecf1", "#e2e3e5")),
          fontWeight = "bold")
      }
      if (annotate && "diff_status" %in% names(data)) {
        dt <- DT::formatStyle(dt, "diff_status",
          backgroundColor = DT::styleEqual(c("Only in second", "In both"),
                                           c("#ffe6e6", "#e6ffe6")))
      }
      dt
    }

    output$issues_table <- DT::renderDT({ make_dt(filtered()) })
    output$issues_table2 <- DT::renderDT({ make_dt(annotated2(), annotate = TRUE) })

    output$detail_ui <- shiny::renderUI({
      data <- filtered()
      idx <- input$issues_table_rows_selected
      if (is.null(data) || is.null(idx) || length(idx) == 0) {
        return(shiny::tags$p(class = "text-muted fst-italic", "Select a row in the primary table to view details."))
      }
      row <- data[idx, , drop = FALSE]
      items <- lapply(names(row), function(nm) {
        val <- row[[nm]]
        if (is.na(val) || identical(val, "")) val <- shiny::tags$em("--")
        shiny::tags$div(class = "row mb-2",
                        shiny::tags$div(class = "col-sm-3 fw-bold text-muted", nm),
                        shiny::tags$div(class = "col-sm-9", as.character(val)))
      })

      # Actual soft hooks
      integ <- shiny::tags$div(class = "mt-3 small")
      if (requireNamespace("definecore", quietly = TRUE)) {
        integ <- shiny::tagList(integ,
          shiny::tags$p(class = "text-success", "definecore is installed -- metadata cross-checks available."))
        # Example hook (adjust if real API differs)
        if (exists("get_define_info", where = asNamespace("definecore"), inherits = FALSE)) {
          integ <- shiny::tagList(integ, shiny::tags$p("definecore::get_define_info hook available."))
        }
      } else {
        integ <- shiny::tagList(integ, shiny::tags$p(class = "text-muted", "definecore not installed."))
      }
      if (requireNamespace("clintrace", quietly = TRUE)) {
        integ <- shiny::tagList(integ,
          shiny::tags$p(class = "text-success", "clintrace is installed -- traceability linking available."))
      } else {
        integ <- shiny::tagList(integ, shiny::tags$p(class = "text-muted", "clintrace not installed."))
      }

      source_ui <- NULL
      sp <- study_dir()
      if (!is.null(sp) && dir.exists(sp)) {
        src <- tryCatch(.lookup_source_row(sp, row$domain, row$record), error = function(e) NULL)
        if (!is.null(src)) {
          source_ui <- shiny::tagList(
            shiny::hr(),
            shiny::tags$h6("Source data row"),
            shiny::tags$div(class = "table-responsive",
              shiny::tags$table(class = "table table-sm table-bordered",
                shiny::tags$thead(shiny::tags$tr(lapply(names(src), function(n) shiny::tags$th(n)))),
                shiny::tags$tbody(shiny::tags$tr(lapply(src[1, ], function(v) shiny::tags$td(as.character(v)))))
              )
            )
          )
        }
      }
      shiny::tagList(items, integ, source_ui)
    })

    output$download_csv <- shiny::downloadHandler(
      filename = function() paste0("openstudyapp-filtered-", Sys.Date(), ".csv"),
      content = function(file) {
        tryCatch(utils::write.csv(filtered(), file, row.names = FALSE),
                 error = function(e) shiny::showNotification("CSV export failed", type = "error"))
      }
    )
    output$download_xlsx <- shiny::downloadHandler(
      filename = function() paste0("openstudyapp-filtered-", Sys.Date(), ".xlsx"),
      content = function(file) {
        if (!requireNamespace("writexl", quietly = TRUE)) {
          shiny::showNotification("Install writexl for Excel export", type = "error")
          return()
        }
        tryCatch(writexl::write_xlsx(filtered(), path = file),
                 error = function(e) shiny::showNotification("Excel export failed", type = "error"))
      }
    )
    output$download_html <- shiny::downloadHandler(
      filename = function() paste0("openstudyapp-report-", Sys.Date(), ".html"),
      content = function(file) {
        data <- filtered()
        if (is.null(data) || nrow(data) == 0) {
          writeLines("<html><body><p>No data</p></body></html>", file)
          return()
        }
        html <- paste0(
          "<!DOCTYPE html><html><head><meta charset='utf-8'><title>openstudyapp Report</title>",
          "<style>body{font-family:sans-serif;margin:2em} table{border-collapse:collapse;width:100%} ",
          "th,td{border:1px solid #ccc;padding:6px;text-align:left} th{background:#f5f5f5}</style></head><body>",
          "<h1>openstudyapp Filtered Report</h1>",
          "<p>Generated: ", Sys.time(), "</p>",
          "<table><thead><tr>",
          paste(paste0("<th>", names(data), "</th>"), collapse = ""),
          "</tr></thead><tbody>",
          paste(apply(data, 1, function(r) paste0("<tr>", paste(paste0("<td>", r, "</td>"), collapse = ""), "</tr>")), collapse = ""),
          "</tbody></table></body></html>"
        )
        writeLines(html, file)
      }
    )
  }

  shiny::shinyApp(ui, server, options = list(launch.browser = TRUE), ...)
}
