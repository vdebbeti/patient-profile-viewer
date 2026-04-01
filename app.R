# ============================================================
# Patient Profile Plot — R Shiny Application
# Supports SAS (.sas7bdat), Excel (.xlsx/.xls), CSV inputs
# Domains: AE (Adverse Events), CM (Concomitant Meds), DS (Disposition)
# ============================================================

library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(ggplot2)
library(plotly)
library(haven)
library(readxl)
library(lubridate)
library(DT)
library(shinyWidgets)
library(stringr)
library(scales)
library(htmlwidgets)

# ── Explicit namespace aliases to avoid masking conflicts ────
filter  <- dplyr::filter
select  <- dplyr::select
layout  <- plotly::layout

# ============================================================
# Global Helpers  (must be defined BEFORE ui)
# ============================================================

# Nav label helper — used in ui definition below
icon_text <- function(ico, txt) tagList(icon(ico), " ", txt)

# Read any supported file format
read_file <- function(path, ext) {
  ext <- tolower(ext)
  if (ext == "sas7bdat") {
    df <- haven::read_sas(path)
    df <- as.data.frame(df)
    df <- dplyr::mutate(df, dplyr::across(where(haven::is.labelled), haven::as_factor))
    df <- dplyr::mutate(df, dplyr::across(where(is.factor), as.character))
  } else if (ext %in% c("xlsx", "xls")) {
    df <- as.data.frame(readxl::read_excel(path))
  } else if (ext == "csv") {
    df <- read.csv(path, stringsAsFactors = FALSE, na.strings = c("", "NA", "."))
  } else {
    stop("Unsupported format: ", ext)
  }
  colnames(df) <- toupper(colnames(df))
  df
}

# Guess a column name from CDISC candidate list
guess_col <- function(cols, candidates) {
  m <- intersect(toupper(candidates), toupper(cols))
  if (length(m)) m[1] else NA_character_
}

# Parse ISO8601 / free-text dates
parse_date_col <- function(x) {
  suppressWarnings(
    lubridate::parse_date_time(x, orders = c("Ymd", "Y-m-d", "Y-m", "Y"), quiet = TRUE)
  )
}

# Severity colour palette
ae_sev_colours <- c(
  "MILD" = "#4CAF50", "MODERATE" = "#FF9800", "SEVERE" = "#F44336",
  "LIFE-THREATENING" = "#9C27B0", "FATAL" = "#212121",
  "1" = "#4CAF50", "2" = "#FF9800", "3" = "#F44336",
  "4" = "#9C27B0", "5" = "#212121", "UNKNOWN" = "#9E9E9E"
)

# selectInput wrapper with pre-selection
sel_input <- function(id, label, choices, selected_val) {
  chosen <- if (!is.na(selected_val) && selected_val %in% choices) selected_val else "(none)"
  selectInput(id, label, choices = choices, selected = chosen, selectize = FALSE)
}

# ============================================================
# UI
# ============================================================
ui <- page_navbar(
  title = "Patient Profile Viewer",
  theme = bs_theme(
    bootswatch = "flatly",
    primary    = "#2C3E50",
    base_font  = font_google("Inter")
  ),
  window_title = "Patient Profile Viewer",

  # ── Tab 1: Data Upload ─────────────────────────────────────
  nav_panel(
    title = icon_text("upload", "Data Upload"),
    icon  = icon("upload"),
    layout_columns(
      col_widths = c(4, 4, 4),

      card(
        card_header(class = "bg-danger text-white",
                    icon("exclamation-triangle"), " Adverse Events (AE)"),
        fileInput("ae_file", NULL,
                  accept      = c(".sas7bdat", ".xlsx", ".xls", ".csv"),
                  placeholder = "SAS / Excel / CSV",
                  buttonLabel = "Browse"),
        uiOutput("ae_col_ui"),
        uiOutput("ae_rows_ui")
      ),

      card(
        card_header(class = "bg-primary text-white",
                    icon("pills"), " Concomitant Medications (CM)"),
        fileInput("cm_file", NULL,
                  accept      = c(".sas7bdat", ".xlsx", ".xls", ".csv"),
                  placeholder = "SAS / Excel / CSV",
                  buttonLabel = "Browse"),
        uiOutput("cm_col_ui"),
        uiOutput("cm_rows_ui")
      ),

      card(
        card_header(class = "bg-success text-white",
                    icon("clipboard-check"), " Disposition (DS)"),
        fileInput("ds_file", NULL,
                  accept      = c(".sas7bdat", ".xlsx", ".xls", ".csv"),
                  placeholder = "SAS / Excel / CSV",
                  buttonLabel = "Browse"),
        uiOutput("ds_col_ui"),
        uiOutput("ds_rows_ui")
      )
    ),

    card(
      card_header(icon("sliders"), " Global Settings"),
      layout_columns(
        col_widths = c(3, 3, 3, 3),
        radioGroupButtons(
          "time_type", "Time axis",
          choices   = c("Study Day" = "day", "Calendar Date" = "date"),
          selected  = "day",
          justified = TRUE, size = "sm"
        ),
        checkboxGroupInput(
          "show_domains", "Domains to display",
          choices  = c("AE", "CM", "DS"),
          selected = c("AE", "CM", "DS"),
          inline   = TRUE
        ),
        numericInput("ref_start", "Reference start day", value = 1),
        actionButton("load_btn", "Re-detect Columns",
                     class = "btn-warning w-100 mt-3",
                     icon  = icon("sync"))
      )
    )
  ),

  # ── Tab 2: Patient Profile Plot ───────────────────────────
  nav_panel(
    title = icon_text("chart-bar", "Patient Profile"),
    icon  = icon("chart-bar"),
    layout_sidebar(
      sidebar = sidebar(
        width = 270,
        h6(icon("filter"), " Filters", class = "text-muted"),
        uiOutput("pt_select_ui"),
        hr(),
        h6(icon("palette"), " Plot Options", class = "text-muted"),
        sliderInput("plot_height", "Plot height (px)", 300, 1400, 650, step = 50),
        checkboxInput("show_labels", "Show event labels", TRUE),
        checkboxInput("show_grid",   "Show gridlines",    TRUE),
        selectInput("color_ae_by", "Colour AE by",
                    choices  = c("Severity" = "sev", "Seriousness" = "ser", "Term" = "term"),
                    selected = "sev"),
        hr(),
        downloadButton("dl_png",  "Download PNG",
                       class = "btn-outline-secondary btn-sm w-100 mb-1"),
        downloadButton("dl_pdf",  "Download PDF",
                       class = "btn-outline-secondary btn-sm w-100 mb-1"),
        downloadButton("dl_html", "Download HTML (interactive)",
                       class = "btn-outline-info btn-sm w-100")
      ),

      card(
        full_screen = TRUE,
        card_header(
          class = "d-flex justify-content-between align-items-center",
          uiOutput("plot_title_ui"),
          uiOutput("subject_nav_ui")
        ),
        plotlyOutput("profile_plot", height = "600px")
      )
    )
  ),

  # ── Tab 3: Data Preview ───────────────────────────────────
  nav_panel(
    title = icon_text("table", "Data Preview"),
    icon  = icon("table"),
    navset_tab(
      nav_panel("AE", DTOutput("ae_table")),
      nav_panel("CM", DTOutput("cm_table")),
      nav_panel("DS", DTOutput("ds_table"))
    )
  ),

  # ── Tab 4: Summary ────────────────────────────────────────
  nav_panel(
    title = icon_text("chart-pie", "Summary"),
    icon  = icon("chart-pie"),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("AE — Top Terms by Severity"),  plotlyOutput("ae_summary_plot")),
      card(card_header("CM — Top Terms by Category"),  plotlyOutput("cm_summary_plot"))
    ),
    card(card_header("Disposition Events"), plotlyOutput("ds_summary_plot"))
  )
)

# ============================================================
# SERVER
# ============================================================
server <- function(input, output, session) {

  # ── Reactive: raw data ────────────────────────────────────
  ae_raw <- reactiveVal(NULL)
  cm_raw <- reactiveVal(NULL)
  ds_raw <- reactiveVal(NULL)

  # ── Detected column names ─────────────────────────────────
  ae_det <- reactiveValues(
    subjid = NA, startday = NA, endday = NA,
    startdte = NA, enddte = NA,
    term = NA, sev = NA, grade = NA, ser = NA, rel = NA
  )
  cm_det <- reactiveValues(
    subjid = NA, startday = NA, endday = NA,
    startdte = NA, enddte = NA, term = NA, cat = NA
  )
  ds_det <- reactiveValues(
    subjid = NA, day = NA, dte = NA, term = NA, cat = NA
  )

  # ── File upload observers ─────────────────────────────────
  observeEvent(input$ae_file, {
    req(input$ae_file)
    df <- tryCatch(
      read_file(input$ae_file$datapath, tools::file_ext(input$ae_file$name)),
      error = function(e) {
        showNotification(paste("AE read error:", e$message), type = "error"); NULL
      }
    )
    if (!is.null(df)) { ae_raw(df); detect_ae(df) }
  })

  observeEvent(input$cm_file, {
    req(input$cm_file)
    df <- tryCatch(
      read_file(input$cm_file$datapath, tools::file_ext(input$cm_file$name)),
      error = function(e) {
        showNotification(paste("CM read error:", e$message), type = "error"); NULL
      }
    )
    if (!is.null(df)) { cm_raw(df); detect_cm(df) }
  })

  observeEvent(input$ds_file, {
    req(input$ds_file)
    df <- tryCatch(
      read_file(input$ds_file$datapath, tools::file_ext(input$ds_file$name)),
      error = function(e) {
        showNotification(paste("DS read error:", e$message), type = "error"); NULL
      }
    )
    if (!is.null(df)) { ds_raw(df); detect_ds(df) }
  })

  observeEvent(input$load_btn, {
    if (!is.null(ae_raw())) detect_ae(ae_raw())
    if (!is.null(cm_raw())) detect_cm(cm_raw())
    if (!is.null(ds_raw())) detect_ds(ds_raw())
    showNotification("Columns re-detected.", type = "message")
  })

  # ── Column detection ──────────────────────────────────────
  detect_ae <- function(df) {
    cn <- colnames(df)
    ae_det$subjid   <- guess_col(cn, c("USUBJID","SUBJID","PATID","SUBJECT","SUBJECTID","PTID"))
    ae_det$startday <- guess_col(cn, c("AESTDY","AESTDY_N","STARTDAY","STDY","AESSTDY"))
    ae_det$endday   <- guess_col(cn, c("AEENDY","AEENDY_N","ENDDAY","ENDY"))
    ae_det$startdte <- guess_col(cn, c("AESTDTC","AESTDT","AESTDATE","START_DATE","STARTDATE"))
    ae_det$enddte   <- guess_col(cn, c("AEENDTC","AEENDT","AEENDDATE","END_DATE","ENDDATE"))
    ae_det$term     <- guess_col(cn, c("AEDECOD","AETERM","AELLT","AEHLGT","AEHLT"))
    ae_det$sev      <- guess_col(cn, c("AESEV","SEVERITY","AETOXGR","AEGR","GRADE"))
    ae_det$ser      <- guess_col(cn, c("AESER","SERIOUS","SAE"))
    ae_det$rel      <- guess_col(cn, c("AEREL","AEACN","RELATED","DRUGREL"))
  }

  detect_cm <- function(df) {
    cn <- colnames(df)
    cm_det$subjid   <- guess_col(cn, c("USUBJID","SUBJID","PATID","SUBJECT","SUBJECTID","PTID"))
    cm_det$startday <- guess_col(cn, c("CMSTDY","CMSTDY_N","STARTDAY","STDY"))
    cm_det$endday   <- guess_col(cn, c("CMENDY","CMENDY_N","ENDDAY","ENDY"))
    cm_det$startdte <- guess_col(cn, c("CMSTDTC","CMSTDT","CMSTDATE","START_DATE","STARTDATE"))
    cm_det$enddte   <- guess_col(cn, c("CMENDTC","CMENDT","CMENDDATE","END_DATE","ENDDATE"))
    cm_det$term     <- guess_col(cn, c("CMDECOD","CMTRT","CMNAM","CMTERM"))
    cm_det$cat      <- guess_col(cn, c("CMCAT","CMCLAS","ATC","CATEGORY","CMCATCD"))
  }

  detect_ds <- function(df) {
    cn <- colnames(df)
    ds_det$subjid <- guess_col(cn, c("USUBJID","SUBJID","PATID","SUBJECT","SUBJECTID","PTID"))
    ds_det$day    <- guess_col(cn, c("DSSTDY","DSSTDY_N","STUDYDAY","STDY","DAY"))
    ds_det$dte    <- guess_col(cn, c("DSSTDTC","DSSTDT","DSSTDATE","DATE"))
    ds_det$term   <- guess_col(cn, c("DSDECOD","DSTERM","DISPOSITION","DSVAL"))
    ds_det$cat    <- guess_col(cn, c("DSCAT","DSSCAT","CATEGORY","DSGRP"))
  }

  # ── Column-mapping UIs ────────────────────────────────────
  output$ae_col_ui <- renderUI({
    req(ae_raw())
    cn <- c("(none)", colnames(ae_raw()))
    tagList(
      tags$small(class = "text-danger fw-bold", "Column Mapping"),
      fluidRow(
        column(6, sel_input("ae_sub",  "Subject ID", cn, ae_det$subjid)),
        column(6, sel_input("ae_term", "AE Term",    cn, ae_det$term))
      ),
      fluidRow(
        column(6, sel_input("ae_std",  "Start Day",  cn, ae_det$startday)),
        column(6, sel_input("ae_end",  "End Day",    cn, ae_det$endday))
      ),
      fluidRow(
        column(6, sel_input("ae_stdtc","Start Date", cn, ae_det$startdte)),
        column(6, sel_input("ae_endtc","End Date",   cn, ae_det$enddte))
      ),
      fluidRow(
        column(6, sel_input("ae_sev",  "Severity",   cn, ae_det$sev)),
        column(6, sel_input("ae_ser",  "Serious",    cn, ae_det$ser))
      )
    )
  })

  output$ae_rows_ui <- renderUI({
    req(ae_raw())
    tags$small(class = "text-muted",
      sprintf("%d rows \u00d7 %d cols", nrow(ae_raw()), ncol(ae_raw())))
  })

  output$cm_col_ui <- renderUI({
    req(cm_raw())
    cn <- c("(none)", colnames(cm_raw()))
    tagList(
      tags$small(class = "text-primary fw-bold", "Column Mapping"),
      fluidRow(
        column(6, sel_input("cm_sub",  "Subject ID", cn, cm_det$subjid)),
        column(6, sel_input("cm_term", "CM Term",    cn, cm_det$term))
      ),
      fluidRow(
        column(6, sel_input("cm_std",  "Start Day",  cn, cm_det$startday)),
        column(6, sel_input("cm_end",  "End Day",    cn, cm_det$endday))
      ),
      fluidRow(
        column(6, sel_input("cm_stdtc","Start Date", cn, cm_det$startdte)),
        column(6, sel_input("cm_endtc","End Date",   cn, cm_det$enddte))
      ),
      fluidRow(
        column(12, sel_input("cm_cat", "Category",   cn, cm_det$cat))
      )
    )
  })

  output$cm_rows_ui <- renderUI({
    req(cm_raw())
    tags$small(class = "text-muted",
      sprintf("%d rows \u00d7 %d cols", nrow(cm_raw()), ncol(cm_raw())))
  })

  output$ds_col_ui <- renderUI({
    req(ds_raw())
    cn <- c("(none)", colnames(ds_raw()))
    tagList(
      tags$small(class = "text-success fw-bold", "Column Mapping"),
      fluidRow(
        column(6, sel_input("ds_sub",  "Subject ID", cn, ds_det$subjid)),
        column(6, sel_input("ds_term", "DS Term",    cn, ds_det$term))
      ),
      fluidRow(
        column(6, sel_input("ds_day",  "Study Day",  cn, ds_det$day)),
        column(6, sel_input("ds_dte",  "Date",       cn, ds_det$dte))
      ),
      fluidRow(
        column(12, sel_input("ds_cat", "Category",   cn, ds_det$cat))
      )
    )
  })

  output$ds_rows_ui <- renderUI({
    req(ds_raw())
    tags$small(class = "text-muted",
      sprintf("%d rows \u00d7 %d cols", nrow(ds_raw()), ncol(ds_raw())))
  })

  # ── All unique subjects ───────────────────────────────────
  all_subjects <- reactive({
    ids <- character(0)
    ae <- ae_raw(); cm <- cm_raw(); ds <- ds_raw()
    ae_s <- input$ae_sub; cm_s <- input$cm_sub; ds_s <- input$ds_sub
    if (!is.null(ae) && !is.null(ae_s) && ae_s != "(none)" && ae_s %in% colnames(ae))
      ids <- c(ids, as.character(ae[[ae_s]]))
    if (!is.null(cm) && !is.null(cm_s) && cm_s != "(none)" && cm_s %in% colnames(cm))
      ids <- c(ids, as.character(cm[[cm_s]]))
    if (!is.null(ds) && !is.null(ds_s) && ds_s != "(none)" && ds_s %in% colnames(ds))
      ids <- c(ids, as.character(ds[[ds_s]]))
    sort(unique(ids))
  })

  output$pt_select_ui <- renderUI({
    subjs <- all_subjects()
    if (length(subjs) == 0)
      return(tags$p("Upload data first.", class = "text-muted small"))
    pickerInput(
      "selected_pt", "Select Patient(s)",
      choices  = subjs,
      selected = subjs[1],
      multiple = TRUE,
      options  = list(`live-search` = TRUE, `actions-box` = TRUE, size = 8)
    )
  })

  output$subject_nav_ui <- renderUI({
    subjs <- all_subjects()
    if (length(subjs) == 0) return(NULL)
    tagList(
      actionButton("prev_pt", NULL, icon = icon("chevron-left"),
                   class = "btn-sm btn-outline-secondary"),
      tags$span(class = "mx-1 small text-muted",
                textOutput("pt_counter", inline = TRUE)),
      actionButton("next_pt", NULL, icon = icon("chevron-right"),
                   class = "btn-sm btn-outline-secondary")
    )
  })

  pt_index <- reactiveVal(1)

  observeEvent(input$next_pt, {
    subjs <- all_subjects()
    i <- min(pt_index() + 1, length(subjs))
    pt_index(i)
    updatePickerInput(session, "selected_pt", selected = subjs[i])
  })

  observeEvent(input$prev_pt, {
    subjs <- all_subjects()
    i <- max(pt_index() - 1, 1)
    pt_index(i)
    updatePickerInput(session, "selected_pt", selected = subjs[i])
  })

  output$pt_counter <- renderText({
    subjs <- all_subjects()
    sel   <- input$selected_pt
    if (length(subjs) == 0 || is.null(sel)) return("")
    sprintf("%d / %d", match(sel[1], subjs, nomatch = 1L), length(subjs))
  })

  output$plot_title_ui <- renderUI({
    sel <- input$selected_pt
    if (is.null(sel) || length(sel) == 0)
      return(tags$h6("Patient Profile Plot"))
    lbl <- if (length(sel) == 1) paste("Patient:", sel[1]) else
      paste(length(sel), "patients selected")
    tags$h6(icon("user"), lbl, class = "mb-0")
  })

  # ── Time-axis helper ──────────────────────────────────────
  use_day <- reactive({ input$time_type == "day" })

  get_x_col <- function(df, day_col, dte_col) {
    # Returns a numeric vector for use as x axis
    day_ok <- !is.null(day_col) && !is.na(day_col) && day_col != "(none)" && day_col %in% colnames(df)
    dte_ok <- !is.null(dte_col) && !is.na(dte_col) && dte_col != "(none)" && dte_col %in% colnames(df)
    if (use_day() && day_ok) {
      return(suppressWarnings(as.numeric(df[[day_col]])))
    }
    if (dte_ok) {
      return(as.numeric(parse_date_col(as.character(df[[dte_col]]))))
    }
    if (day_ok) {
      return(suppressWarnings(as.numeric(df[[day_col]])))
    }
    rep(NA_real_, nrow(df))
  }

  # ── Plot data builders ────────────────────────────────────
  ae_plot_data <- reactive({
    req(ae_raw(), input$ae_sub)
    if (input$ae_sub == "(none)") return(NULL)
    sel_pts <- input$selected_pt
    if (is.null(sel_pts) || length(sel_pts) == 0) return(NULL)

    df <- ae_raw() |> dplyr::filter(.data[[input$ae_sub]] %in% sel_pts)
    if (nrow(df) == 0) return(NULL)

    df$x_start <- get_x_col(df, input$ae_std,  input$ae_stdtc)
    df$x_end   <- get_x_col(df, input$ae_end,  input$ae_endtc)
    df$x_end   <- ifelse(is.na(df$x_end), df$x_start + 1, df$x_end)

    df$subject <- as.character(df[[input$ae_sub]])
    term_col <- if (!is.null(input$ae_term) && input$ae_term != "(none)") input$ae_term else NA
    sev_col  <- if (!is.null(input$ae_sev)  && input$ae_sev  != "(none)") input$ae_sev  else NA
    ser_col  <- if (!is.null(input$ae_ser)  && input$ae_ser  != "(none)") input$ae_ser  else NA

    df$term    <- if (!is.na(term_col) && term_col %in% colnames(df)) as.character(df[[term_col]]) else "AE"
    df$sev     <- if (!is.na(sev_col)  && sev_col  %in% colnames(df)) toupper(trimws(as.character(df[[sev_col]]))) else "UNKNOWN"
    df$ser     <- if (!is.na(ser_col)  && ser_col  %in% colnames(df)) as.character(df[[ser_col]]) else "N"

    dplyr::select(df, subject, term, sev, ser, x_start, x_end) |>
      dplyr::filter(!is.na(x_start))
  })

  cm_plot_data <- reactive({
    req(cm_raw(), input$cm_sub)
    if (input$cm_sub == "(none)") return(NULL)
    sel_pts <- input$selected_pt
    if (is.null(sel_pts) || length(sel_pts) == 0) return(NULL)

    df <- cm_raw() |> dplyr::filter(.data[[input$cm_sub]] %in% sel_pts)
    if (nrow(df) == 0) return(NULL)

    df$x_start <- get_x_col(df, input$cm_std,  input$cm_stdtc)
    df$x_end   <- get_x_col(df, input$cm_end,  input$cm_endtc)
    df$x_end   <- ifelse(is.na(df$x_end), df$x_start + 1, df$x_end)

    df$subject <- as.character(df[[input$cm_sub]])
    term_col <- if (!is.null(input$cm_term) && input$cm_term != "(none)") input$cm_term else NA
    cat_col  <- if (!is.null(input$cm_cat)  && input$cm_cat  != "(none)") input$cm_cat  else NA

    df$term <- if (!is.na(term_col) && term_col %in% colnames(df)) as.character(df[[term_col]]) else "CM"
    df$cat  <- if (!is.na(cat_col)  && cat_col  %in% colnames(df)) as.character(df[[cat_col]])  else "Other"

    dplyr::select(df, subject, term, cat, x_start, x_end) |>
      dplyr::filter(!is.na(x_start))
  })

  ds_plot_data <- reactive({
    req(ds_raw(), input$ds_sub)
    if (input$ds_sub == "(none)") return(NULL)
    sel_pts <- input$selected_pt
    if (is.null(sel_pts) || length(sel_pts) == 0) return(NULL)

    df <- ds_raw() |> dplyr::filter(.data[[input$ds_sub]] %in% sel_pts)
    if (nrow(df) == 0) return(NULL)

    df$x_pos   <- get_x_col(df, input$ds_day, input$ds_dte)
    df$subject <- as.character(df[[input$ds_sub]])
    term_col   <- if (!is.null(input$ds_term) && input$ds_term != "(none)") input$ds_term else NA
    cat_col    <- if (!is.null(input$ds_cat)  && input$ds_cat  != "(none)") input$ds_cat  else NA

    df$term <- if (!is.na(term_col) && term_col %in% colnames(df)) as.character(df[[term_col]]) else "DS"
    df$cat  <- if (!is.na(cat_col)  && cat_col  %in% colnames(df)) as.character(df[[cat_col]])  else "Disposition"

    dplyr::select(df, subject, term, cat, x_pos) |>
      dplyr::filter(!is.na(x_pos))
  })

  # ── Build ggplot ──────────────────────────────────────────
  build_plot <- reactive({
    sel_pts  <- input$selected_pt
    show_dom <- input$show_domains

    if (is.null(sel_pts) || length(sel_pts) == 0) {
      return(empty_plot("Select a patient to display their profile."))
    }

    ae <- if ("AE" %in% show_dom) tryCatch(ae_plot_data(), error = function(e) NULL) else NULL
    cm <- if ("CM" %in% show_dom) tryCatch(cm_plot_data(), error = function(e) NULL) else NULL
    ds <- if ("DS" %in% show_dom) tryCatch(ds_plot_data(), error = function(e) NULL) else NULL

    has_ae <- !is.null(ae) && nrow(ae) > 0
    has_cm <- !is.null(cm) && nrow(cm) > 0
    has_ds <- !is.null(ds) && nrow(ds) > 0

    if (!has_ae && !has_cm && !has_ds) {
      return(empty_plot("No data for selected patient(s). Check column mapping."))
    }

    # ── Collect x range ──────────────────────────────────────
    all_x <- c(
      if (has_ae) c(ae$x_start, ae$x_end) else NULL,
      if (has_cm) c(cm$x_start, cm$x_end) else NULL,
      if (has_ds) ds$x_pos else NULL
    )
    x_rng <- range(all_x, na.rm = TRUE)
    x_pad <- max(diff(x_rng) * 0.04, 2)

    # ── Y lanes: one per (subject × domain) ──────────────────
    multi <- length(sel_pts) > 1

    make_lane <- function(subject, domain) {
      if (multi) paste0(subject, "  \u25ba  ", domain) else domain
    }

    # Assign integer y positions so we can stack domains cleanly
    lane_order <- character(0)
    if (has_ae) {
      ae_lanes <- unique(paste(ae$subject, "AE"))
      for (pt in sel_pts) {
        lbl <- make_lane(pt, "Adverse Events")
        if (any(ae$subject == pt)) lane_order <- c(lane_order, lbl)
      }
    }
    if (has_cm) {
      for (pt in sel_pts) {
        lbl <- make_lane(pt, "Medications")
        if (any(cm$subject == pt)) lane_order <- c(lane_order, lbl)
      }
    }
    if (has_ds) {
      for (pt in sel_pts) {
        lbl <- make_lane(pt, "Disposition")
        if (any(ds$subject == pt)) lane_order <- c(lane_order, lbl)
      }
    }
    lane_order <- unique(lane_order)
    lane_y     <- setNames(seq_along(lane_order), lane_order)

    p <- ggplot() +
      theme_minimal(base_size = 12) +
      theme(
        panel.grid.major.x = if (isTRUE(input$show_grid))
          element_line(colour = "grey88", linewidth = 0.4) else element_blank(),
        panel.grid.minor.x = element_blank(),
        panel.grid.major.y = element_blank(),
        panel.grid.minor.y = element_blank(),
        axis.text.y        = element_text(size = 9),
        axis.title.y       = element_blank(),
        legend.position    = "bottom",
        legend.title       = element_text(size = 9, face = "bold"),
        legend.text        = element_text(size = 8),
        plot.title         = element_text(face = "bold", size = 13),
        plot.subtitle      = element_text(size = 9, colour = "grey45"),
        plot.background    = element_rect(fill = "white", colour = NA)
      )

    # ── AE bars ───────────────────────────────────────────────
    if (has_ae) {
      colour_by <- input$color_ae_by
      ae$fill_var <- switch(colour_by,
        sev  = ae$sev,
        ser  = ifelse(toupper(ae$ser) %in% c("Y","YES","TRUE","1"), "SERIOUS", "NON-SERIOUS"),
        term = ae$term,
        ae$sev
      )
      ae$lane <- make_lane(ae$subject, "Adverse Events")
      ae$y    <- lane_y[ae$lane]
      ae$tip  <- paste0("<b>", ae$term, "</b><br>",
                        "Severity: ", ae$sev, "<br>",
                        "Serious: ", ae$ser, "<br>",
                        "Start: ", round(ae$x_start, 1), "  End: ", round(ae$x_end, 1))

      p <- p +
        geom_rect(data = ae,
                  aes(xmin = x_start, xmax = x_end,
                      ymin = y - 0.38, ymax = y + 0.38,
                      fill = fill_var, text = tip),
                  alpha = 0.85, colour = "white", linewidth = 0.25)

      if (isTRUE(input$show_labels) && nrow(ae) <= 80) {
        p <- p +
          geom_text(data = ae,
                    aes(x = (x_start + x_end) / 2, y = y,
                        label = stringr::str_trunc(term, 16)),
                    size = 2.6, colour = "white", fontface = "bold", vjust = 0.5)
      }
    }

    # ── CM bars ───────────────────────────────────────────────
    if (has_cm) {
      cm$lane <- make_lane(cm$subject, "Medications")
      cm$y    <- lane_y[cm$lane]
      cm$tip  <- paste0("<b>", cm$term, "</b><br>",
                        "Category: ", cm$cat, "<br>",
                        "Start: ", round(cm$x_start, 1), "  End: ", round(cm$x_end, 1))

      p <- p +
        geom_rect(data = cm,
                  aes(xmin = x_start, xmax = x_end,
                      ymin = y - 0.38, ymax = y + 0.38,
                      fill = cat, text = tip),
                  alpha = 0.75, colour = "white", linewidth = 0.25)

      if (isTRUE(input$show_labels) && nrow(cm) <= 80) {
        p <- p +
          geom_text(data = cm,
                    aes(x = (x_start + x_end) / 2, y = y,
                        label = stringr::str_trunc(term, 16)),
                    size = 2.6, colour = "white", vjust = 0.5)
      }
    }

    # ── DS diamonds ───────────────────────────────────────────
    if (has_ds) {
      ds$lane <- make_lane(ds$subject, "Disposition")
      ds$y    <- lane_y[ds$lane]
      ds$tip  <- paste0("<b>", ds$term, "</b><br>",
                        "Category: ", ds$cat, "<br>",
                        "Day: ", round(ds$x_pos, 1))

      p <- p +
        geom_point(data = ds,
                   aes(x = x_pos, y = y,
                       colour = term, shape = cat, text = tip),
                   size = 4, stroke = 1.2) +
        scale_shape_manual(
          values = rep(c(23, 24, 21, 22, 25), length.out = 20),
          name   = "DS Category"
        ) +
        scale_colour_brewer(palette = "Dark2", name = "DS Event")
    }

    # ── Y axis & title ─────────────────────────────────────────
    p <- p +
      scale_x_continuous(
        name   = if (use_day()) "Study Day" else "Date",
        expand = expansion(add = x_pad)
      ) +
      scale_y_continuous(
        breaks = seq_along(lane_order),
        labels = lane_order,
        expand = expansion(add = 0.6)
      ) +
      scale_fill_manual(
        values = scales::hue_pal()(length(unique(c(
          if (has_ae) ae$fill_var else NULL,
          if (has_cm) cm$cat      else NULL
        )))),
        name = "AE Severity / CM Category",
        na.value = "grey70"
      ) +
      labs(
        title    = if (length(sel_pts) == 1) paste("Patient Profile \u2014", sel_pts[1])
                   else paste("Patient Profiles \u2014", length(sel_pts), "subjects"),
        subtitle = paste("Domains:", paste(show_dom, collapse = " | "),
                         " \u2022 ", format(Sys.Date(), "%d %b %Y"))
      )

    p
  })

  empty_plot <- function(msg) {
    ggplot() +
      annotate("text", x = 0.5, y = 0.5, label = msg,
               size = 4.5, colour = "grey55", hjust = 0.5) +
      theme_void() +
      theme(plot.background = element_rect(fill = "white", colour = NA))
  }

  # ── Render profile plot ───────────────────────────────────
  output$profile_plot <- renderPlotly({
    p <- build_plot()
    req(p)
    h <- if (is.null(input$plot_height)) 600 else input$plot_height
    ggplotly(p, height = h, tooltip = "text") |>
      plotly::layout(
        legend    = list(orientation = "h", x = 0, y = -0.18),
        hoverlabel = list(bgcolor = "white", font = list(size = 12))
      ) |>
      plotly::config(
        displaylogo = FALSE,
        toImageButtonOptions = list(format = "png", scale = 2)
      )
  })

  # ── Data preview tables ───────────────────────────────────
  dt_opts <- list(scrollX = TRUE, pageLength = 10, dom = "lfrtip")

  output$ae_table <- DT::renderDT({
    req(ae_raw())
    DT::datatable(ae_raw(), filter = "top", options = dt_opts)
  })
  output$cm_table <- DT::renderDT({
    req(cm_raw())
    DT::datatable(cm_raw(), filter = "top", options = dt_opts)
  })
  output$ds_table <- DT::renderDT({
    req(ds_raw())
    DT::datatable(ds_raw(), filter = "top", options = dt_opts)
  })

  # ── Summary plots ─────────────────────────────────────────
  output$ae_summary_plot <- renderPlotly({
    req(ae_raw())
    ae <- ae_raw()
    t_col <- if (!is.null(input$ae_term) && input$ae_term != "(none)") input$ae_term else NULL
    s_col <- if (!is.null(input$ae_sev)  && input$ae_sev  != "(none)") input$ae_sev  else NULL
    if (is.null(t_col) || !(t_col %in% colnames(ae)))
      return(plotly::plotly_empty() |> plotly::layout(title = "Upload AE with a Term column"))

    grp <- if (!is.null(s_col) && s_col %in% colnames(ae)) s_col else NULL
    df <- ae |>
      dplyr::mutate(TERM = as.character(.data[[t_col]]),
                    SEV  = if (!is.null(grp)) toupper(trimws(as.character(.data[[grp]]))) else "ALL") |>
      dplyr::count(TERM, SEV) |>
      dplyr::arrange(dplyr::desc(n)) |>
      dplyr::slice_head(n = 30)

    p <- ggplot(df, aes(x = reorder(TERM, n), y = n, fill = SEV,
                        text = paste0(TERM, "\n", SEV, ": n=", n))) +
      geom_col() + coord_flip() +
      scale_fill_manual(values = ae_sev_colours, na.value = "grey70") +
      labs(x = NULL, y = "Count", fill = "Severity") +
      theme_minimal(base_size = 10)
    ggplotly(p, tooltip = "text")
  })

  output$cm_summary_plot <- renderPlotly({
    req(cm_raw())
    cm <- cm_raw()
    t_col <- if (!is.null(input$cm_term) && input$cm_term != "(none)") input$cm_term else NULL
    c_col <- if (!is.null(input$cm_cat)  && input$cm_cat  != "(none)") input$cm_cat  else NULL
    if (is.null(t_col) || !(t_col %in% colnames(cm)))
      return(plotly::plotly_empty() |> plotly::layout(title = "Upload CM with a Term column"))

    grp <- if (!is.null(c_col) && c_col %in% colnames(cm)) c_col else t_col
    df <- cm |>
      dplyr::mutate(TERM = as.character(.data[[t_col]]),
                    CAT  = as.character(.data[[grp]])) |>
      dplyr::count(TERM, CAT) |>
      dplyr::arrange(dplyr::desc(n)) |>
      dplyr::slice_head(n = 25)

    p <- ggplot(df, aes(x = reorder(TERM, n), y = n, fill = CAT,
                        text = paste0(TERM, "\n", CAT, ": n=", n))) +
      geom_col() + coord_flip() +
      labs(x = NULL, y = "Count", fill = "Category") +
      theme_minimal(base_size = 10)
    ggplotly(p, tooltip = "text")
  })

  output$ds_summary_plot <- renderPlotly({
    req(ds_raw())
    ds <- ds_raw()
    t_col <- if (!is.null(input$ds_term) && input$ds_term != "(none)") input$ds_term else NULL
    if (is.null(t_col) || !(t_col %in% colnames(ds)))
      return(plotly::plotly_empty() |> plotly::layout(title = "Upload DS with a Term column"))

    df <- ds |>
      dplyr::mutate(TERM = as.character(.data[[t_col]])) |>
      dplyr::count(TERM) |>
      dplyr::arrange(dplyr::desc(n))

    plotly::plot_ly(df, labels = ~TERM, values = ~n,
                    type = "pie", hole = 0.38,
                    textinfo = "label+percent",
                    hoverinfo = "label+value+percent") |>
      plotly::layout(title   = list(text = "Disposition Events", x = 0.5),
                     showlegend = TRUE,
                     legend     = list(orientation = "v"))
  })

  # ── Downloads ─────────────────────────────────────────────
  output$dl_png <- downloadHandler(
    filename = function() paste0("patient_profile_", Sys.Date(), ".png"),
    content  = function(file) {
      p <- build_plot(); req(p)
      ggplot2::ggsave(file, plot = p, width = 14, height = 8, dpi = 150, bg = "white")
    }
  )
  output$dl_pdf <- downloadHandler(
    filename = function() paste0("patient_profile_", Sys.Date(), ".pdf"),
    content  = function(file) {
      p <- build_plot(); req(p)
      ggplot2::ggsave(file, plot = p, width = 14, height = 8, device = "pdf", bg = "white")
    }
  )
  output$dl_html <- downloadHandler(
    filename = function() paste0("patient_profile_", Sys.Date(), ".html"),
    content  = function(file) {
      p <- build_plot(); req(p)
      pl <- ggplotly(p, height = input$plot_height)
      htmlwidgets::saveWidget(pl, file, selfcontained = TRUE)
    }
  )
}

# ============================================================
# Run
# ============================================================
shinyApp(ui, server)
