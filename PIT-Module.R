# PIT-module.R ----
library(shiny)
library(shinydashboard)
library(shinyjs)
library(shinyWidgets)
library(DT)
library(data.table)
library(readxl)
library(tidyverse)
library(plyr)
library(future)
library(promises)
library(plotly)
library(stringr)
library(reshape2)
library(base64enc)
library(parallel)
library(purrr)
library(tidyr)
library(Hmisc)
library(openxlsx)


gc(FALSE)
options(scipen = 999)

# Step1 HELPER FUNCTIONS ----

PIT_UTC_CACHE_VERSION <- "Version_Dec_2026_NoCET_UTC_v2"

# Step1.1 UNIVERSAL TAX CREDIT PARAMETER VALIDATION ----
pit_utc_value <- function(params, year, context = "PIT calculation") {
  required <- c("Year", "Parameters", "Value")
  if (!all(required %in% names(params))) {
    stop("Missing tax credit parameter columns in ", context, ".", call. = FALSE)
  }
  idx <- which(params$Year == year &
                 trimws(as.character(params$Parameters)) == "universal_tax_credit")
  if (length(idx) != 1L) {
    stop("Expected exactly one universal_tax_credit row for ", year, " in ",
         context, "; found ", length(idx), ". Check the Excel parameter workbook.",
         call. = FALSE)
  }
  if ("Regime" %in% names(params) &&
      !identical(trimws(as.character(params$Regime[idx])), "Employment income")) {
    stop("universal_tax_credit must have Regime = Employment income for ", year,
         ".", call. = FALSE)
  }
  value <- suppressWarnings(as.numeric(as.character(params$Value[idx])))
  if (length(value) != 1L || !is.finite(value) || value < 0) {
    stop("universal_tax_credit must be a finite, non-negative amount for ", year,
         " in ", context, ".", call. = FALSE)
  }
  value
}

pit_utc_validate_parameters <- function(params, years, context = "PIT parameters") {
  if (!length(years) || anyNA(years)) stop("No valid tax credit years in ", context, ".")
  invisible(vapply(unique(years), function(yr) pit_utc_value(params, yr, context), numeric(1)))
}

# Step1.2 CACHE COMPATIBILITY ----
pit_utc_check_cache <- function(metadata, fast_year = NULL, year = NULL) {
  rebuild <- function() stop("PIT cache is missing or incompatible with the current parameter schema. ",
                             "Run InitialLoad-Module.R for all simulation years and restart Shiny.",
                             call. = FALSE)
  if (!is.list(metadata) || !identical(metadata$cache_version, PIT_UTC_CACHE_VERSION) ||
      !is.character(metadata$cache_build_id) || length(metadata$cache_build_id) != 1L ||
      is.na(metadata$cache_build_id) || !nzchar(metadata$cache_build_id)) rebuild()
  pit_utc_validate_parameters(metadata$pit_simulation_parameters_raw,
                              metadata$available_years, "cached BU parameters")
  if (!is.null(fast_year)) {
    if (!is.list(fast_year) || !identical(fast_year$cache_version, PIT_UTC_CACHE_VERSION) ||
        !identical(fast_year$cache_build_id, metadata$cache_build_id) ||
        !identical(as.integer(fast_year$year), as.integer(year))) rebuild()
  }
  invisible(TRUE)
}

# Step1.3 GENERAL HELPERS ----

safe_display_number <- function(x, digits = 2) {
  x <- suppressWarnings(as.numeric(x))
  if (length(x) == 0L || is.na(x[1])) return(NA_real_)
  round(x[1], digits)
}

format_etr_percent <- function(x, digits = 2) {
  x <- suppressWarnings(as.numeric(gsub("%", "", as.character(x))))
  if (length(x) == 0L || is.na(x[1])) return("NA")
  x <- x[1]
  # re_effects_final already reports the average tax rate in percentage units.
  # A credit can reduce it below 1%; do not scale it again.
  paste0(formatC(round(x, digits), format = "f", digits = digits), "%")
}

get_re_value <- function(re_tbl, col_name, indicator_name = "Average tax rate") {
  if (is.null(re_tbl) || length(re_tbl) == 0L) return(NA_real_)
  re_tbl <- as.data.frame(re_tbl)
  if (!col_name %in% names(re_tbl)) return(NA_real_)
  if ("Indicator" %in% names(re_tbl)) {
    idx <- which(tolower(trimws(as.character(re_tbl$Indicator))) == tolower(trimws(indicator_name)))[1]
    if (is.na(idx)) idx <- 1L
  } else { idx <- 1L }
  suppressWarnings(as.numeric(gsub("%", "", as.character(re_tbl[[col_name]][idx]))))
}

prepare_mil_only_result_table <- function(tbl) {
  dt <- data.table::as.data.table(data.table::copy(tbl))
  if (nrow(dt) == 0L && length(names(dt)) == 0L) return(dt)
  old_names <- names(dt)
  new_names <- old_names
  new_names <- gsub("_lcu_mil", "_mil", new_names, fixed = TRUE)
  new_names <- gsub("pit_bu_mil", "pitax_bu_mil", new_names, fixed = TRUE)
  new_names <- gsub("pit_sim_mil", "pitax_sim_mil", new_names, fixed = TRUE)
  new_names <- gsub("bu_pit_mil", "pitax_bu_mil", new_names, fixed = TRUE)
  new_names <- gsub("sim_pit_mil", "pitax_sim_mil", new_names, fixed = TRUE)
  duplicate_new_names <- duplicated(new_names)
  if (!any(duplicate_new_names)) data.table::setnames(dt, old_names, new_names)
  raw_lcu_columns <- names(dt)[grepl("lcu", names(dt), ignore.case = TRUE) & !grepl("mil", names(dt), ignore.case = TRUE)]
  if (length(raw_lcu_columns) > 0L) dt[, (raw_lcu_columns) := NULL]
  cols_round_1 <- intersect(c("gross_income_mil","gross_income_bu_mil","gross_income_sim_mil",
                              "pitax_bu_mil","pitax_sim_mil","fiscal_impact_mil"), names(dt))
  if (length(cols_round_1) > 0L)
    dt[, (cols_round_1) := lapply(.SD, function(x) round(suppressWarnings(as.numeric(x)), 1)), .SDcols = cols_round_1]
  # Keep available ETR precision until display; do not pre-round rates to one decimal.
  rate_cols <- intersect(c("etr_bu_percent", "etr_sim_percent"), names(dt))
  if (length(rate_cols) > 0L)
    dt[, (rate_cols) := lapply(.SD, function(x) suppressWarnings(as.numeric(x))), .SDcols = rate_cols]
  dt[]
}

# Consistent numeric display across results tables; never format year or category codes.
format_pit_result_numbers <- function(widget, tbl, counts = character(),
                                      monetary = character(), rates = character()) {
  for (spec in list(list(columns = counts, digits = 0L),
                    list(columns = monetary, digits = 1L),
                    list(columns = rates, digits = 2L))) {
    columns <- intersect(spec$columns, names(tbl))
    if (length(columns) > 0L)
      widget <- DT::formatRound(widget, columns = columns, digits = spec$digits, mark = ",")
  }
  widget
}

# Redistribution table presentation only; keep the calculation results unchanged.
re_difference_palette <- list(
  text       = c(favourable = "#217346", unfavourable = "#C00000", neutral = "#595959")
)

prepare_re_display_table <- function(tbl) {
  out <- as.data.frame(data.table::copy(tbl))
  excluded_indicators <- c(
    "Tax rate component t/(1-t)",
    "Change in Atkinson (epsilon = 0.2)",
    "Change in Atkinson (epsilon = 1.2)"
  )
  out <- out[!out$Indicator %in% excluded_indicators,
             c("Indicator", "Business as usual", "Simulation", "Difference"), drop = FALSE]
  
  # Match economic direction by indicator name, not table row position.
  higher_is_favourable <- c(
    "PIT concentration coefficient",
    "Kakwani progressivity index",
    "Reynolds-Smolensky index",
    "Redistributive effect",
    "Change in Atkinson (epsilon = 0.7)"
  )
  lower_is_favourable <- c(
    "Gini post-tax income",
    "Post-tax income concentration coefficient",
    "Atkinson-Plotnick reranking effect"
  )
  direction <- rep(0L, nrow(out))
  direction[out$Indicator %in% higher_is_favourable] <- 1L
  direction[out$Indicator %in% lower_is_favourable]  <- -1L
  
  # Use the already rounded Difference; zero, NA and undefined values are neutral.
  score <- direction * out$Difference
  out$RE_DifferenceClass <- rep("neutral", nrow(out))
  out$RE_DifferenceClass[is.finite(score) & score > 0] <- "favourable"
  out$RE_DifferenceClass[is.finite(score) & score < 0] <- "unfavourable"
  out
}

# Income-group comparison: presentation only, using existing aggregated BU/SIM results.
prepare_income_group_display_table <- function(bu, sim) {
  required <- c("income_bin", "taxpayers", "gross_income", "pitax", "etr")
  bin_order <- c("Zero", "0-50k", "50k-100k", "100k-250k", "250k-500k", "500k-1m", "1m+", "Unclassified")
  
  prepare_side <- function(x, side) {
    if (is.null(x) || !all(required %in% names(x)))
      stop(side, " income-bin results are missing required columns.", call. = FALSE)
    x <- as.data.frame(x)[, required, drop = FALSE]
    x$income_bin <- as.character(x$income_bin)
    x$income_bin[is.na(x$income_bin)] <- "Unclassified"
    if (any(!x$income_bin %in% bin_order) || anyDuplicated(x$income_bin))
      stop(side, " income-bin results contain unexpected or duplicate income groups.", call. = FALSE)
    for (nm in required[-1L]) {
      if (!is.numeric(x[[nm]]))
        stop(side, " income-bin column ", nm, " must be numeric.", call. = FALSE)
    }
    if (any(!is.finite(x$taxpayers) | x$taxpayers < 0 | x$taxpayers != floor(x$taxpayers)))
      stop(side, " income-bin results contain invalid taxpayer counts.", call. = FALSE)
    if (any(!is.finite(x$gross_income)) || any(!is.finite(x$pitax)))
      stop(side, " income-bin results contain non-finite income or PIT totals.", call. = FALSE)
    x$etr[!is.finite(x$etr) | x$gross_income == 0] <- NA_real_
    x
  }
  
  bu <- prepare_side(bu, "BU")
  sim <- prepare_side(sim, "SIM")
  if (nrow(bu) == 0L || nrow(sim) == 0L)
    stop("No income-bin results are available.", call. = FALSE)
  
  # Full join by group; never silently discard an unmatched group or assume zero.
  joined <- merge(bu, sim, by = "income_bin", all = TRUE, sort = FALSE,
                  suffixes = c("_bu", "_sim"))
  if (anyNA(joined$taxpayers_bu) || anyNA(joined$taxpayers_sim) ||
      any(joined$taxpayers_bu != joined$taxpayers_sim))
    stop("BU and SIM income-bin groups or taxpayer counts do not match.", call. = FALSE)
  joined <- joined[order(match(joined$income_bin, bin_order)), , drop = FALSE]
  
  safe_etr <- function(tax, income) {
    if (!is.finite(tax) || !is.finite(income) || income == 0) return(NA_real_)
    tax / income
  }
  # Aggregate the original, unrounded LCU amounts before converting to millions.
  total <- data.frame(
    income_bin = "Total",
    taxpayers_bu = sum(joined$taxpayers_bu),
    gross_income_bu = sum(joined$gross_income_bu),
    pitax_bu = sum(joined$pitax_bu),
    etr_bu = safe_etr(sum(joined$pitax_bu), sum(joined$gross_income_bu)),
    taxpayers_sim = sum(joined$taxpayers_sim),
    gross_income_sim = sum(joined$gross_income_sim),
    pitax_sim = sum(joined$pitax_sim),
    etr_sim = safe_etr(sum(joined$pitax_sim), sum(joined$gross_income_sim)),
    stringsAsFactors = FALSE
  )
  joined <- rbind(joined, total[, names(joined), drop = FALSE])
  
  data.frame(
    `Income group` = joined$income_bin,
    Taxpayers = joined$taxpayers_bu,
    `BU gross income (LCU Mil)` = round(joined$gross_income_bu / 1e6, 1),
    `SIM gross income (LCU Mil)` = round(joined$gross_income_sim / 1e6, 1),
    `BU PIT (LCU Mil)` = round(joined$pitax_bu / 1e6, 1),
    `SIM PIT (LCU Mil)` = round(joined$pitax_sim / 1e6, 1),
    `Fiscal impact (LCU Mil)` = round((joined$pitax_sim - joined$pitax_bu) / 1e6, 1),
    `BU ETR (%)` = round(joined$etr_bu * 100, 2),
    `SIM ETR (%)` = round(joined$etr_sim * 100, 2),
    `ETR impact (pp)` = round((joined$etr_sim - joined$etr_bu) * 100, 2),
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

# Identify discrepancies beyond the possible accumulation of decile rounding.
check_income_distribution_totals <- function(decile, income) {
  decile <- as.data.frame(decile)
  income <- as.data.frame(income)
  monetary <- c("BU gross income (LCU Mil)", "SIM gross income (LCU Mil)",
                "BU PIT (LCU Mil)", "SIM PIT (LCU Mil)", "Fiscal impact (LCU Mil)")
  if (!all(c("Decile group", "Taxpayers", monetary) %in% names(decile)) ||
      !all(c("Income group", "Taxpayers", monetary) %in% names(income))) return(character())
  dec_total <- decile[which(decile[["Decile group"]] == "Total"), , drop = FALSE]
  inc_total <- income[which(income[["Income group"]] == "Total"), , drop = FALSE]
  if (nrow(dec_total) != 1L || nrow(inc_total) != 1L) return(character())
  tolerance <- 0.05 * nrow(decile) + 1e-8
  differences <- abs(as.numeric(unlist(dec_total[, monetary, drop = FALSE], use.names = FALSE)) -
                       as.numeric(unlist(inc_total[, monetary, drop = FALSE], use.names = FALSE)))
  mismatches <- monetary[which(!is.finite(differences) | differences > tolerance)]
  if (!isTRUE(dec_total$Taxpayers == inc_total$Taxpayers)) mismatches <- c("Taxpayers", mismatches)
  mismatches
}

# Step2 UI ----

ui <- dashboardPage(
  title = "PIT Module",
  skin = "blue",
  dashboardHeader(
    titleWidth = 280,
    title = tags$div(
      class = "pit-header-flex",
      uiOutput("headerImage"),
      tags$span("PIT Module", class = "pit-header-title")
    )
  ),
  dashboardSidebar(
    width = 280,
    sidebarMenu(
      id = "tabs",
      menuItem("Input", tabName = "input", icon = icon("file-excel")),
      menuItem("Simulation Parameters", icon = icon("list-alt"), startExpanded = TRUE,
               menuSubItem("Policy Parameters", tabName = "PolicyParameters", icon = icon("pen-to-square"))),
      menuItem("Results", icon = icon("magnifying-glass-chart"),
               menuSubItem("Main Results",           tabName = "MainResultsSimulation",    icon = icon("gauge")),
               menuSubItem("Income Type Results",    tabName = "IncomeTypeResults",         icon = icon("table")),
               menuSubItem("Sector Results",         tabName = "SectorResults",             icon = icon("industry")),
               menuSubItem("Redistribution Effects", tabName = "MainRedistributionEffects", icon = icon("square-poll-vertical")),
               menuSubItem("Distribution Effects",   tabName = "MainDistributionTables",    icon = icon("chart-column"))),
      menuItem("Visualizations", tabName = "CustomsDuties-charts", icon = icon("chart-simple"),
               menuSubItem("Dashboards", tabName = "PIT_Revenues", icon = icon("chart-column")))
    )
  ),
  dashboardBody(
    useShinyjs(),
    tags$head(
      tags$style(HTML("
        :root {
          --pit-bg: #f4f7fb; --pit-card: #ffffff; --pit-ink: #22313f; --pit-muted: #6c7a89;
          --pit-header: #284E7B; --pit-navbar: #3A6C9B; --pit-header-hover: #23456B;
          --pit-sidebar: #1E2D3B; --pit-sidebar-active: #243849; --pit-sidebar-hover: #243849;
          --pit-tree: #182634; --pit-tree-active: #2F3F4F;
          --pit-primary: #3A6C9B; --pit-success: #2A9D8F; --pit-warning: #E9A03B;
          --pit-danger: #D9534F; --pit-border: #D9E2EC;
        }
        body, .content-wrapper, .right-side { font-family: 'Segoe UI', Arial, sans-serif; background-color: var(--pit-bg) !important; }
        .content-wrapper, .right-side, .content { background-color: var(--pit-bg) !important; }
        .skin-blue .main-header .logo { background-color: var(--pit-header) !important; font-weight: 700; font-size: 18px; letter-spacing: 0.2px; }
        .skin-blue .main-header .logo:hover { background-color: var(--pit-header-hover) !important; }
        .skin-blue .main-header .navbar { background-color: var(--pit-navbar) !important; }
        .skin-blue .main-sidebar, .skin-blue .left-side { background-color: var(--pit-sidebar) !important; }
        .skin-blue .sidebar-menu > li.header { color: #cbd5e1; background: var(--pit-sidebar) !important; }
        .skin-blue .sidebar-menu > li > a { border-left: 4px solid transparent; }
        .skin-blue .sidebar-menu > li.active > a, .skin-blue .sidebar-menu > li.menu-open > a { border-left-color: var(--pit-primary) !important; background: var(--pit-sidebar-active) !important; color: #ffffff !important; }
        .skin-blue .sidebar-menu > li:hover > a { background: var(--pit-sidebar-hover) !important; color: #ffffff !important; }
        .skin-blue .treeview-menu { background: var(--pit-tree) !important; }
        .skin-blue .treeview-menu > li.active > a, .skin-blue .treeview-menu > li > a:hover { color: #ffffff !important; background: var(--pit-tree-active) !important; }
        .content { padding: 18px; }
        .box { border-radius: 12px; border-top: 4px solid var(--pit-navbar); box-shadow: 0 8px 18px rgba(31,41,55,0.08); background-color: var(--pit-card) !important; }
        .box-header.with-border { border-bottom: 1px solid var(--pit-border); }
        .box-header.with-border, .box-body { background-color: var(--pit-card) !important; border-radius: 12px; }
        .box-title { font-weight: 700; color: var(--pit-ink); }
        .small-box, .info-box { border-radius: 12px; box-shadow: 0 8px 18px rgba(31,41,55,0.08); }
        .pit-header-flex { display: flex; align-items: center; gap: 12px; }
        .pit-header-title { font-size: 22px; font-weight: 700; white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
        .pit-subtle-note { color: var(--pit-muted); font-size: 13px; margin-top: 8px; }
        .pit-button-row { display: flex; gap: 8px; flex-wrap: wrap; margin-top: 18px; }
        .pit-right-button-row { display: flex; justify-content: flex-end; gap: 10px; flex-wrap: wrap; margin-top: 15px; }
        .btn { border-radius: 7px !important; font-weight: 600; }
        .btn-primary { background-color: var(--pit-primary) !important; border-color: var(--pit-primary) !important; }
        .btn-success { background-color: var(--pit-success) !important; border-color: var(--pit-success) !important; }
        .btn-warning { background-color: var(--pit-warning) !important; border-color: var(--pit-warning) !important; color: #1f2937 !important; }
        .btn-danger { background-color: var(--pit-danger) !important; border-color: var(--pit-danger) !important; }
        .control-label { font-weight: 700; color: var(--pit-ink); }
        .form-control, .selectize-input { border-radius: 7px !important; border-color: var(--pit-border) !important; background-color: white !important; }
        .selectize-input.focus, .form-control:focus { border-color: var(--pit-navbar) !important; box-shadow: 0 0 0 2px rgba(58,108,155,0.15) !important; }
        table.dataTable thead th { color: var(--pit-ink); font-weight: 700; background-color: #EAF1F7; }
        .dataTables_wrapper .dataTables_paginate .paginate_button.current { background: var(--pit-navbar) !important; color: #ffffff !important; border-color: var(--pit-navbar) !important; }
        .table-caption-bold { caption-side: top; font-weight: 700; color: var(--pit-ink); font-size: 16px; padding: 8px 0; }
        .progress-overlay { position: fixed; top: 0; left: 0; width: 100%; height: 100%; background: rgba(0,0,0,0.35); z-index: 99999; display: none; }
        .progress-center-box { position: absolute; top: 50%; left: 50%; transform: translate(-50%,-50%); width: 440px; max-width: 90%; background: #ffffff; border-radius: 12px; padding: 28px 28px 22px 28px; box-shadow: 0 10px 30px rgba(0,0,0,0.20); text-align: center; }
        .progress-center-title { font-size: 20px; font-weight: 700; color: #1f2d3d; margin-bottom: 10px; }
        .progress-center-text { font-size: 14px; color: #5c6b7a; margin-bottom: 14px; }
        .progress { height: 18px; margin-bottom: 0; border-radius: 10px; overflow: hidden; }
        .progress-bar { background-color: var(--pit-primary) !important; transition: width 0.45s ease !important; }
        .progress-center-percent { font-size: 14px; font-weight: 700; color: #2f6c99; margin-bottom: 8px; }
      "))
    ),
    div(id = "pitProgressOverlay", class = "progress-overlay",
        div(class = "progress-center-box",
            div(class = "progress-center-title", "Running PIT Simulation"),
            div(id = "pitProgressPercent", class = "progress-center-percent", "0%"),
            div(id = "pitProgressText", class = "progress-center-text", "Preparing simulation..."),
            div(class = "progress",
                div(id = "pitProgressBar", class = "progress-bar progress-bar-striped active",
                    role = "progressbar", `aria-valuemin` = "0", `aria-valuemax` = "100",
                    `aria-valuenow` = "0", style = "width: 0%;")))),
    tabItems(
      tabItem(tabName = "input",
              fluidRow(box(width = 12, title = tags$span(icon("file-excel"), " Data Input"), status = "primary", solidHeader = FALSE,
                           fluidRow(
                             column(6, tags$h4("Precomputed BU cache"), verbatimTextOutput("pitCacheStatus")),
                             column(6, br(), p(class = "pit-subtle-note",
                                               "This PIT module does not read the Excel workbook directly. First run InitialLoad-Module.R. That script reads Data/PIT/ProcessedData/pit_simulation_parameters.xlsx and Data/PIT/ProcessedData/PIT_27112026.rds (IALS21), builds the BU cache in Data/PIT/Cache, and Shiny then runs only the Simulation side.")))))),
      tabItem(tabName = "PolicyParameters",
              fluidRow(box(width = 12, title = tags$span(icon("sliders"), " Simulation Settings"), status = "primary", solidHeader = FALSE,
                           fluidRow(
                             column(4,
                                    sliderInput("SimulationYear", "Detailed simulation year", min = 2025, max = 2029, step = 1, value = 2025, width = "100%", round = 0, sep = ""),
                                    uiOutput("ParameterYearSelect"), uiOutput("RegimeSelect"), uiOutput("PolicyParameter"),
                                    uiOutput("Descriptions_Select"), uiOutput("ParametersSelect")),
                             column(4,
                                    numericInput("default_Year",  "Selected parameter year", value = 0, min = 0, step = 1),
                                    numericInput("default_Value", "Value",                   value = 0, min = 0, step = 0.01),
                                    switchInput("applyToFutureYears", "Apply value to subsequent years", value = FALSE, onLabel = "On", offLabel = "Off"),
                                    p(class = "pit-subtle-note", "When enabled, the selected PIT parameter value is applied from the selected parameter year through future available years.")),
                             column(4, br(),
                                    div(class = "pit-button-row",
                                        actionButton("addValuesValue",  "Add to Table", icon = icon("plus"),   class = "btn-success"),
                                        actionButton("clearValuesTable","Clear Table",  icon = icon("eraser"), class = "btn-warning")))))),
              fluidRow(box(width = 12, title = tags$span(icon("table"), " Selected Simulation Parameters"), status = "primary", solidHeader = FALSE,
                           DTOutput("pit_simulation_parameters_updated"),
                           div(class = "pit-right-button-row",
                               actionButton("savepit_simulation_parameters_updated", "Save Data",      icon = icon("floppy-disk"), class = "btn-primary"),
                               actionButton("calc_Customs_Sim_Button",               "Run Simulation", icon = icon("play"),        class = "btn-success"))))),
      tabItem(tabName = "MainResultsSimulation",
              fluidRow(box(width = 12, title = tags$span(icon("gauge"), " Main Results"), status = "primary", solidHeader = FALSE, DTOutput("PIT_SUMMARY_TABLES")))),
      tabItem(tabName = "IncomeTypeResults",
              fluidRow(box(width = 12, title = tags$span(icon("table"), " Income Type Results"), status = "primary", solidHeader = FALSE, DTOutput("INCOME_TYPE_RESULTS_TABLES")))),
      tabItem(tabName = "SectorResults",
              fluidRow(box(width = 12, title = tags$span(icon("industry"), " Sector Results"), status = "primary", solidHeader = FALSE, DTOutput("NACE_SECTOR_RESULTS_TABLES")))),
      tabItem(tabName = "MainResultsTE",
              fluidRow(box(width = 12, title = tags$span(icon("wallet"), " Tax Expenditures"), status = "primary", solidHeader = FALSE, DTOutput("TE_TABLES")))),
      tabItem(tabName = "MainRedistributionEffects",
              fluidRow(box(width = 12, title = tags$span(icon("square-poll-vertical"), " Redistribution Effects"), status = "primary", solidHeader = FALSE,
                           DTOutput("RE_TABLES"), uiOutput("RE_TABLES_LEGEND")))),
      tabItem(tabName = "MainDistributionTables",
              fluidRow(box(width = 12, title = tags$span(icon("chart-column"), " Distribution Effects"), status = "primary", solidHeader = FALSE,
                           DTOutput("DIST_TABLES"),
                           tags$div(style = "margin-top: 24px;", DTOutput("INCOME_GROUP_DIST_TABLES")),
                           uiOutput("INCOME_GROUP_DIST_NOTE")))),
      tabItem(tabName = "PIT_Revenues",
              fluidRow(box(width = 12, title = tags$span(icon("chart-column"), " Dashboard Visualizations"), status = "primary", solidHeader = FALSE,
                           fluidRow(column(6, selectInput("chartSelectPIT_Revenues", "Select Chart",
                                                          choices = c("Structure_Charts","Distribution_Charts"), selected = "Structure_Charts"))),
                           fluidRow(infoBoxOutput("infoBox1", width = 6), infoBoxOutput("infoBox2", width = 6)),
                           fluidRow(column(12, uiOutput("additionalCharts"))))))
    )
  )
)

# Step3 SERVER ----

server <- function(input, output, session) {
  
  # Step3.1 PROGRESS OVERLAY ----
  pit_show_progress <- function(value = 0.05, text = "Preparing simulation...") {
    value <- max(0, min(1, as.numeric(value)))
    pct   <- round(value * 100)
    shinyjs::html(id = "pitProgressPercent", html = paste0(pct, "%"), add = FALSE)
    shinyjs::html(id = "pitProgressText",    html = text,              add = FALSE)
    shinyjs::runjs(sprintf("
      (function() {
        if (window.pitProgressTimer) clearInterval(window.pitProgressTimer);
        window.pitProgressStartTime = Date.now();
        window.pitProgressStartPct  = %s;
        window.pitProgressPct       = %s;
        $('#pitProgressPercent').text('%s%%');
        $('#pitProgressBar').css('width','%s%%').attr('aria-valuenow','%s');
        $('#pitProgressOverlay').show();
        window.pitProgressTimer = setInterval(function() {
          var elapsed     = (Date.now() - window.pitProgressStartTime) / 1000.0;
          var startPct    = window.pitProgressStartPct || 5;
          var animatedPct = startPct + (95 - startPct) * (1 - Math.exp(-elapsed / 10.0));
          animatedPct     = Math.min(95, animatedPct);
          if (!window.pitProgressPct || animatedPct > window.pitProgressPct) window.pitProgressPct = animatedPct;
          var shownPct = Math.floor(window.pitProgressPct);
          $('#pitProgressPercent').text(shownPct + '%%');
          $('#pitProgressBar').css('width', window.pitProgressPct + '%%').attr('aria-valuenow', shownPct);
          var label = 'Preparing simulation...';
          if (shownPct >= 15 && shownPct < 65) label = 'Running PIT TaxCalculator...';
          else if (shownPct >= 65 && shownPct < 85) label = 'Aggregating PIT results...';
          else if (shownPct >= 85) label = 'Finalizing simulation...';
          $('#pitProgressText').text(label);
        }, 200);
      })();", pct, pct, pct, pct, pct))
  }
  
  pit_update_progress <- function(value, text = NULL) {
    value <- max(0, min(1, as.numeric(value)))
    pct   <- round(value * 100)
    if (!is.null(text)) shinyjs::html(id = "pitProgressText", html = text, add = FALSE)
    shinyjs::html(id = "pitProgressPercent", html = paste0(pct, "%"), add = FALSE)
    shinyjs::runjs(sprintf("
      (function() {
        var requestedPct = %s;
        if (!window.pitProgressPct || requestedPct > window.pitProgressPct) window.pitProgressPct = requestedPct;
        $('#pitProgressPercent').text(Math.floor(window.pitProgressPct) + '%%');
        $('#pitProgressBar').css('width', window.pitProgressPct + '%%').attr('aria-valuenow', Math.floor(window.pitProgressPct));
      })();", pct))
  }
  
  pit_hide_progress <- function() {
    shinyjs::runjs("
      (function() {
        if (window.pitProgressTimer) { clearInterval(window.pitProgressTimer); window.pitProgressTimer = null; }
        window.pitProgressPct = 0; window.pitProgressStartTime = null; window.pitProgressStartPct = null;
        $('#pitProgressOverlay').hide();
      })();")
  }
  
  # Step3.2 LOAD BU CACHE ----
  pit_cache_tag  <- Sys.getenv("PIT_CACHE_TAG", unset = "dev")
  pit_cache_path <- file.path("Data", "PIT", "Cache", paste0("PIT_BU_cache_", pit_cache_tag, ".RData"))
  
  if (!file.exists(pit_cache_path)) {
    showModal(modalDialog(title = "Missing PIT BU cache",
                          paste0("Please first run InitialLoad-Module.R. Expected cache file: ", pit_cache_path),
                          easyClose = TRUE, footer = NULL))
  } else {
    load(pit_cache_path, envir = .GlobalEnv)
    if (!exists("PIT_CACHE", envir = .GlobalEnv)) stop("Cache file exists but object PIT_CACHE was not found.")
    pit_cache <- get("PIT_CACHE", envir = .GlobalEnv)
    pit_utc_check_cache(pit_cache)
    assign("pit_simulation_parameters_raw",     data.table::copy(pit_cache$pit_simulation_parameters_raw), envir = .GlobalEnv)
    assign("pit_simulation_parameters_updated", data.table::copy(pit_cache$pit_simulation_parameters_raw), envir = .GlobalEnv)
    if (length(pit_cache$available_years) > 0L)
      updateSliderInput(session, "SimulationYear",
                        min   = min(pit_cache$available_years, na.rm = TRUE),
                        max   = max(pit_cache$available_years, na.rm = TRUE),
                        value = min(pit_cache$available_years, na.rm = TRUE))
  }
  
  output$pitCacheStatus <- renderText({
    if (!exists("PIT_CACHE", envir = .GlobalEnv))
      return(paste0("Cache not loaded. Expected file: ", pit_cache_path, "\nRun: source(\"InitialLoad-Module.R\")"))
    pc <- get("PIT_CACHE", envir = .GlobalEnv)
    paste0("Loaded cache: ", pit_cache_path, "\nCache version: ", pc$cache_version,
           "\nCache tag: ", pc$cache_tag, "\nYears: ",
           paste(pc$available_years, collapse = ", "), "\nParameter source: ",
           pc$paths$pit_parameters_path, "\nPIT data source: ", pc$paths$pit_long_data_path)
  })
  
  output$headerImage <- renderUI({
    img_path <- "img/WB_pic.png"
    if (file.exists(img_path)) {
      img_data <- base64enc::dataURI(file = img_path, mime = "image/png")
      tags$img(src = img_data, height = "40px", style = "float:left; margin-right:12px;")
    } else { tags$span(icon("chart-pie"), style = "margin-right:8px;") }
  })
  
  # Step3.3 INPUT OBSERVERS ----
  observeEvent(input$SimulationYear, {
    assign("SimulationYear",  input$SimulationYear, envir = .GlobalEnv)
    assign("simulation_year", input$SimulationYear, envir = .GlobalEnv)
    cat("Simulation year updated:", input$SimulationYear, "\n")
  })
  observeEvent(input$PersonalAllowance,         { assign("PersonalAllowance",         input$PersonalAllowance,         envir = .GlobalEnv) })
  observeEvent(input$HighestBaseSSC_Employment, { assign("HighestBaseSSC_Employment", input$HighestBaseSSC_Employment, envir = .GlobalEnv) })
  observeEvent(input$SSC_rate,                  { assign("SSC_rate",                  input$SSC_rate,                  envir = .GlobalEnv) })
  observeEvent(input$tax_regime,                { assign("tax_regime",                input$tax_regime,                envir = .GlobalEnv) })
  
  shinyjs::disable("default_Year")
  
  # Step3.4 PARAMETER TABLE ----
  get_pit_parameter_table_from_cache <- function() {
    if (exists("pit_simulation_parameters_raw", envir = .GlobalEnv))
      return(data.table::copy(get("pit_simulation_parameters_raw", envir = .GlobalEnv)))
    if (exists("PIT_CACHE", envir = .GlobalEnv))
      return(data.table::copy(get("PIT_CACHE", envir = .GlobalEnv)$pit_simulation_parameters_raw))
    data.table::data.table()
  }
  
  pit_parameters_initial_dt <- get_pit_parameter_table_from_cache()
  
  make_empty_parameter_update_table <- function(source_dt) {
    source_dt <- data.table::as.data.table(source_dt)
    if (ncol(source_dt) == 0L) return(data.table::data.table())
    data.table::copy(source_dt[0])
  }
  
  reset_selected_parameter_to_default <- function() {
    req(input$ParameterYearSelect, input$RegimeSelect, input$PolicyParameter,
        input$Descriptions_Select, input$ParametersSelect, excelData())
    selected_row <- excelData() %>%
      dplyr::filter(Year == input$ParameterYearSelect, Regime == input$RegimeSelect,
                    PolicyParameter == input$PolicyParameter, Descriptions == input$Descriptions_Select,
                    Parameters == input$ParametersSelect)
    if (nrow(selected_row) >= 1L) {
      selected_row <- selected_row[1, ]
      updateNumericInput(session, "default_Value", value = selected_row$Value)
      updateNumericInput(session, "default_Year",  value = selected_row$Year)
      return(invisible(selected_row))
    }
    invisible(NULL)
  }
  
  excelData <- reactiveVal(data.table::copy(pit_parameters_initial_dt))
  
  if (nrow(pit_parameters_initial_dt) > 0L) {
    assign("pit_simulation_parameters_raw",     data.table::copy(pit_parameters_initial_dt), envir = .GlobalEnv)
    assign("pit_simulation_parameters_updated", data.table::copy(pit_parameters_initial_dt), envir = .GlobalEnv)
  }
  
  pit_simulation_parameters_updated <- reactiveVal(make_empty_parameter_update_table(pit_parameters_initial_dt))
  
  output$ParameterYearSelect <- renderUI({
    if (!is.null(excelData()) && nrow(data.table::as.data.table(excelData())) > 0L) {
      available_years <- sort(unique(excelData()$Year))
      selectInput("ParameterYearSelect", "Parameter year", choices = available_years,
                  selected = ifelse(input$SimulationYear %in% available_years, input$SimulationYear, min(available_years, na.rm = TRUE)))
    } else { selectInput("ParameterYearSelect", "Parameter year", choices = NULL) }
  })
  
  output$RegimeSelect <- renderUI({
    req(input$ParameterYearSelect)
    if (!is.null(excelData()) && nrow(data.table::as.data.table(excelData())) > 0L) {
      dt <- excelData() %>% dplyr::filter(Year == input$ParameterYearSelect)
      selectInput("RegimeSelect", "Regime", choices = unique(dt$Regime))
    } else { selectInput("RegimeSelect", "Regime", choices = NULL) }
  })
  
  output$PolicyParameter <- renderUI({
    req(input$ParameterYearSelect, input$RegimeSelect)
    if (!is.null(excelData()) && nrow(data.table::as.data.table(excelData())) > 0L) {
      dt <- excelData() %>% dplyr::filter(Year == input$ParameterYearSelect, Regime == input$RegimeSelect)
      selectInput("PolicyParameter", "Policy Parameter Selection", choices = unique(dt$PolicyParameter))
    } else { selectInput("PolicyParameter", "Policy Parameter Selection", choices = NULL) }
  })
  
  output$Descriptions_Select <- renderUI({
    req(input$ParameterYearSelect, input$RegimeSelect, input$PolicyParameter)
    if (!is.null(excelData()) && nrow(data.table::as.data.table(excelData())) > 0L) {
      dt <- excelData() %>% dplyr::filter(Year == input$ParameterYearSelect, Regime == input$RegimeSelect, PolicyParameter == input$PolicyParameter)
      selectInput("Descriptions_Select", "Description of parameter", choices = unique(dt$Descriptions))
    } else { selectInput("Descriptions_Select", "Description of parameter", choices = NULL) }
  })
  
  output$ParametersSelect <- renderUI({
    req(input$ParameterYearSelect, input$RegimeSelect, input$PolicyParameter, input$Descriptions_Select)
    if (!is.null(excelData()) && nrow(data.table::as.data.table(excelData())) > 0L) {
      dt <- excelData() %>% dplyr::filter(Year == input$ParameterYearSelect, Regime == input$RegimeSelect,
                                          PolicyParameter == input$PolicyParameter, Descriptions == input$Descriptions_Select)
      selectInput("ParametersSelect", "Selected variable", choices = unique(dt$Parameters))
    } else { selectInput("ParametersSelect", "Selected variable", choices = NULL) }
  })
  
  observeEvent(list(input$ParameterYearSelect, input$RegimeSelect, input$PolicyParameter,
                    input$Descriptions_Select, input$ParametersSelect), {
                      req(input$ParameterYearSelect, input$RegimeSelect, input$PolicyParameter,
                          input$Descriptions_Select, input$ParametersSelect, excelData())
                      selected_row <- reset_selected_parameter_to_default()
                      if (!is.null(selected_row)) { cat("Selected parameter:\n"); print(selected_row) }
                      else cat("No matching row found for selected year, regime and parameter.\n")
                    }, ignoreInit = TRUE)
  
  observeEvent(input$addValuesValue, {
    req(input$ParameterYearSelect, input$RegimeSelect, input$PolicyParameter,
        input$Descriptions_Select, input$ParametersSelect, excelData())
    selected_year  <- as.numeric(input$ParameterYearSelect)
    selected_value <- input$default_Value
    if (identical(input$ParametersSelect, "universal_tax_credit") &&
        (length(selected_value) != 1L || !is.numeric(selected_value) ||
         !is.finite(selected_value) || selected_value < 0)) {
      shiny::showModal(shiny::modalDialog(title = "Invalid tax credit",
                                          "Enter a finite, non-negative annual amount for universal_tax_credit.",
                                          easyClose = TRUE))
      return()
    }
    all_years      <- sort(unique(excelData()$Year))
    years_to_update <- if (isTRUE(input$applyToFutureYears)) all_years[all_years >= selected_year] else selected_year
    new_entries_list <- lapply(years_to_update, function(yy) {
      row_yy <- excelData() %>% dplyr::filter(Year == yy, Regime == input$RegimeSelect,
                                              PolicyParameter == input$PolicyParameter,
                                              Descriptions == input$Descriptions_Select, Parameters == input$ParametersSelect)
      if (nrow(row_yy) == 0) {
        row_template <- excelData() %>% dplyr::filter(Year == selected_year, Regime == input$RegimeSelect,
                                                      PolicyParameter == input$PolicyParameter,
                                                      Descriptions == input$Descriptions_Select, Parameters == input$ParametersSelect)
        if (nrow(row_template) == 0) return(NULL)
        row_yy <- row_template[1, ]; row_yy$Year <- yy
      } else { row_yy <- row_yy[1, ] }
      row_yy$Value <- selected_value
      data.table::as.data.table(row_yy)
    })
    new_entries <- data.table::rbindlist(new_entries_list, use.names = TRUE, fill = TRUE)
    if (nrow(new_entries) == 0) {
      showModal(modalDialog(title = "Error", "No matching parameter row was found.", easyClose = TRUE, footer = NULL))
      return()
    }
    combined_updates <- data.table::rbindlist(list(pit_simulation_parameters_updated(), new_entries), use.names = TRUE, fill = TRUE)
    key_cols <- intersect(c("Year","Regime","PolicyParameter","Descriptions","Parameters"), names(combined_updates))
    combined_updates <- combined_updates[!duplicated(combined_updates[, ..key_cols], fromLast = TRUE)]
    data.table::setorder(combined_updates, Year, Regime, PolicyParameter, Parameters)
    pit_simulation_parameters_updated(combined_updates)
    reset_selected_parameter_to_default()
    cat("New entries added to pit_simulation_parameters_updated:\n"); print(new_entries)
  })
  
  observeEvent(input$clearValuesTable, {
    pit_simulation_parameters_updated(make_empty_parameter_update_table(excelData()))
    cat("pit_simulation_parameters_updated table cleared\n")
  })
  
  observeEvent(input$savepit_simulation_parameters_updated, {
    req(excelData())
    ValueTableUpdate <- data.table::as.data.table(pit_simulation_parameters_updated())
    assign("ValueTableUpdate", data.table::copy(ValueTableUpdate), envir = .GlobalEnv)
    pit_simulation_parameters_updated_copy <- data.table::as.data.table(data.table::copy(excelData()))
    if (nrow(ValueTableUpdate) > 0) {
      for (i in seq_len(nrow(ValueTableUpdate))) {
        row <- ValueTableUpdate[i]
        pit_simulation_parameters_updated_copy[
          Year == row$Year & Regime == row$Regime & PolicyParameter == row$PolicyParameter &
            Descriptions == row$Descriptions & Parameters == row$Parameters, Value := row$Value]
      }
    }
    credit_validation_error <- tryCatch({
      pit_utc_validate_parameters(pit_simulation_parameters_updated_copy,
                                  sort(unique(excelData()$Year)), "saved SIM parameters")
      NULL
    }, error = function(e) conditionMessage(e))
    if (!is.null(credit_validation_error)) {
      shiny::showModal(shiny::modalDialog(title = "Invalid tax credit", credit_validation_error,
                                          easyClose = TRUE))
      return()
    }
    assign("pit_simulation_parameters_updated", data.table::copy(pit_simulation_parameters_updated_copy), envir = .GlobalEnv)
    cat("pit_simulation_parameters_updated assigned to GlobalEnv\n")
  })
  
  output$pit_simulation_parameters_updated <- renderDT({
    updates_to_show <- pit_simulation_parameters_updated()
    if (ncol(updates_to_show) == 0L && !is.null(excelData()))
      updates_to_show <- make_empty_parameter_update_table(excelData())
    datatable(updates_to_show, options = list(dom = "t", paging = FALSE, scrollX = TRUE), editable = TRUE, rownames = FALSE)
  })
  
  reactive_simulation_results <- reactiveVal()
  
  # Step3.5 CHART STORE AND PERMANENT RENDERERS ----
  # Renderers are defined once and read from chart_store, so charts refresh on every run.
  chart_store <- reactiveValues(
    dist       = NULL,
    struct     = NULL,
    kpi_year   = NULL,
    re_effects = NULL
  )
  
  output$labor_capital_plt      <- renderPlotly({ req(chart_store$dist); chart_store$dist$dist_centile_groups_plt })
  output$labor_capital_type_plt <- renderPlotly({ req(chart_store$dist); chart_store$dist$dist_decile_groups_plt })
  output$PIT_RevenuesTotal_plt  <- renderPlotly({ req(chart_store$dist); chart_store$dist$PIT_RevenuesTotal_plt  })
  output$treemap_nace_type_plt  <- renderPlotly({ req(chart_store$dist); chart_store$dist$pit_bins_sim_sub_plt   })
  
  output$structure_gross_inc_pie_plt <- renderPlotly({ req(chart_store$struct); chart_store$struct$structure_gross_inc_pie_plt })
  output$gross_inc_dec_plt           <- renderPlotly({ req(chart_store$struct); chart_store$struct$gross_inc_dec_plt           })
  output$structure_pit_inc_pie_plt   <- renderPlotly({ req(chart_store$struct); chart_store$struct$structure_pit_inc_pie_plt   })
  output$gross_pit_dec_plt           <- renderPlotly({ req(chart_store$struct); chart_store$struct$gross_pit_dec_plt           })
  
  output$infoBox1 <- renderInfoBox({
    if (!is.null(chart_store$dist) && !is.null(chart_store$re_effects)) {
      bu_etr <- get_re_value(re_tbl = chart_store$re_effects, col_name = "Business as usual", indicator_name = "Average tax rate")
      infoBox(title = paste0("AVERAGE TAX RATE (BU, ", chart_store$kpi_year, ")"),
              value = format_etr_percent(bu_etr, 2), icon = icon("percent"), color = "light-blue")
    } else if (!is.null(chart_store$struct)) {
      infoBox(title = "STRUCTURE CHARTS", value = paste("Year", chart_store$kpi_year), icon = icon("chart-area"), color = "light-blue")
    } else { infoBox(title = "No simulation yet", value = "-", icon = icon("circle-info"), color = "orange") }
  })
  
  output$infoBox2 <- renderInfoBox({
    if (!is.null(chart_store$dist) && !is.null(chart_store$re_effects)) {
      sim_etr <- get_re_value(re_tbl = chart_store$re_effects, col_name = "Simulation", indicator_name = "Average tax rate")
      infoBox(title = paste0("AVERAGE TAX RATE (SIM, ", chart_store$kpi_year, ")"),
              value = format_etr_percent(sim_etr, 2), icon = icon("percent"), color = "orange")
    } else if (!is.null(chart_store$struct)) {
      infoBox(title = "DETAILED SIMULATION YEAR", value = chart_store$kpi_year, icon = icon("calendar"), color = "orange")
    } else { infoBox(title = "No simulation yet", value = "-", icon = icon("circle-info"), color = "light-blue") }
  })
  
  # Step3.6 CLEAR OLD OUTPUTS ----
  clear_simulation_outputs <- function() {
    old_objects <- c(
      "PIT_BU_dt","PIT_SIM_dt","PIT_BU_taxpayer_dt","PIT_SIM_taxpayer_dt",
      "PIT_BU_selected","PIT_SIM_selected","merged_PIT_BU_SIM","merged_PIT_BU_SIM_final",
      "pit_summary_df","pit_summary_df_final","pit_income_type_year_table","pit_income_type_year_table_final",
      "pit_nace_sector_table","pit_nace_sector_table_final","re_effects_final",
      "pit_decile_distribution_bu_sim","pit_decile_distribution_bu_sim_raw","pit_centile_distribution_bu_sim",
      "pit_result_bins_bu_sub","pit_result_bins_sim_sub","structure_gross_inc","structure_pit",
      "long_df","long_df_pit","taxcalculator_elapsed_seconds",
      "aggregation_elapsed_seconds","simulation_total_elapsed_seconds","SimulationRunID"
    )
    rm(list = intersect(old_objects, ls(envir = .GlobalEnv)), envir = .GlobalEnv)
    gc(FALSE)
  }
  
  # Step3.7 RUN SIMULATION ----
  observeEvent(input$calc_Customs_Sim_Button, {
    reactive_simulation_results(NULL)
    clear_simulation_outputs()
    
    output$additionalCharts <- renderUI({
      tags$div(style = "padding: 20px; color: #777;", "Simulation is running. Charts will refresh after calculation finishes.")
    })
    
    if (is.null(excelData()) || nrow(data.table::as.data.table(excelData())) == 0L) {
      showModal(modalDialog(title = "Error", "No PIT cache/parameter table is loaded. Please first run InitialLoad-Module.R.", easyClose = TRUE, footer = NULL))
      return()
    }
    
    if (!exists("pit_simulation_parameters_updated", envir = .GlobalEnv))
      assign("pit_simulation_parameters_updated", data.table::copy(excelData()), envir = .GlobalEnv)
    
    pit_cache_tag  <- Sys.getenv("PIT_CACHE_TAG", unset = "dev")
    pit_cache_path <- file.path("Data", "PIT", "Cache", paste0("PIT_BU_cache_", pit_cache_tag, ".RData"))
    
    if (!file.exists(pit_cache_path)) {
      showModal(modalDialog(title = "Error", paste0("PIT BU cache was not found at: ", pit_cache_path, ". Please first run InitialLoad-Module.R."), easyClose = TRUE, footer = NULL))
      return()
    }
    
    load(pit_cache_path, envir = .GlobalEnv)
    pit_cache_for_sim <- get("PIT_CACHE", envir = .GlobalEnv)
    
    params_raw_for_sim <- data.table::copy(pit_cache_for_sim$pit_simulation_parameters_raw)
    params_updated_for_sim <- if (exists("pit_simulation_parameters_updated", envir = .GlobalEnv))
      data.table::copy(data.table::as.data.table(get("pit_simulation_parameters_updated", envir = .GlobalEnv)))
    else data.table::copy(params_raw_for_sim)
    
    # Reject stale caches and invalid credits before starting the future worker.
    credit_validation_error <- tryCatch({
      pit_utc_check_cache(pit_cache_for_sim)
      pit_utc_validate_parameters(params_updated_for_sim, pit_cache_for_sim$available_years,
                                  "SIM parameters")
      NULL
    }, error = function(e) conditionMessage(e))
    if (!is.null(credit_validation_error)) {
      shiny::showModal(shiny::modalDialog(title = "PIT cache or tax credit error",
                                          credit_validation_error, easyClose = TRUE))
      return()
    }
    simulation_year_for_sim <- as.integer(input$SimulationYear)
    fast_year_key           <- as.character(simulation_year_for_sim)
    
    if (is.null(pit_cache_for_sim$fast_year_files) || !fast_year_key %in% names(pit_cache_for_sim$fast_year_files)) {
      showModal(modalDialog(title = "Error",
                            paste0("No TRUE FAST PIT cache exists for SimulationYear ", simulation_year_for_sim,
                                   ". Please run InitialLoad-Module.R again with this year."), easyClose = TRUE, footer = NULL))
      return()
    }
    
    fast_year_file_for_sim <- file.path("Data", "PIT", "Cache",
                                        paste0("PIT_FAST_", pit_cache_tag, "_", simulation_year_for_sim, ".RData"))
    fast_year_file_for_sim <- normalizePath(fast_year_file_for_sim, mustWork = FALSE)
    
    if (!file.exists(fast_year_file_for_sim)) {
      showModal(modalDialog(title = "Error",
                            paste0("The selected-year TRUE FAST cache file was not found: ", fast_year_file_for_sim,
                                   ". Please run InitialLoad-Module.R again."), easyClose = TRUE, footer = NULL))
      return()
    }
    
    run_id_for_sim <- paste0(format(Sys.time(), "%Y%m%d_%H%M%OS3"), "_", sample.int(1000000000L, 1L))
    pit_show_progress(0.05, "Preparing simulation...")
    
    future({
      simulation_total_start_time <- Sys.time()
      simulation_run_id_local     <- run_id_for_sim
      
      cat("\n============================================================\n")
      cat("NEW PIT SIMULATION STARTED (IALS21 only)\n")
      cat("Run ID:", simulation_run_id_local, "\n")
      cat("SimulationYear:", simulation_year_for_sim, "\n")
      cat("Start time:", format(simulation_total_start_time, "%Y-%m-%d %H:%M:%OS3"), "\n")
      cat("============================================================\n")
      
      old_objects <- c(
        "dt","growth_factors","MACRO_FISCAL_INDICATORS","pit_simulation_parameters_raw",
        "pit_simulation_parameters_updated","SimulationYear","simulation_year","SimulationRunID",
        "PIT_BU_dt","PIT_SIM_dt","PIT_BU_taxpayer_dt","PIT_SIM_taxpayer_dt","PIT_BU_selected","PIT_SIM_selected",
        "PIT_FAST_YEAR","merged_PIT_BU_SIM","merged_PIT_BU_SIM_final","pit_summary_df","pit_summary_df_final",
        "pit_income_type_year_table","pit_income_type_year_table_final","pit_nace_sector_table","pit_nace_sector_table_final",
        "re_effects_final","pit_decile_distribution_bu_sim","pit_decile_distribution_bu_sim_raw","pit_centile_distribution_bu_sim",
        "pit_result_bins_bu_sub","pit_result_bins_sim_sub","structure_gross_inc","structure_pit","long_df","long_df_pit",
        "taxcalculator_elapsed_seconds","aggregation_elapsed_seconds",
        "taxcalculator_finished_at","aggregation_finished_at"
      )
      rm(list = intersect(old_objects, ls(envir = .GlobalEnv)), envir = .GlobalEnv)
      gc(FALSE)
      
      load(pit_cache_path,         envir = .GlobalEnv)
      #load(fast_year_file_for_sim, envir = .GlobalEnv)
      
      pit_cache_worker <- get("PIT_CACHE", envir = .GlobalEnv)
      
      assign("pit_simulation_parameters_raw",     params_raw_for_sim,      envir = .GlobalEnv)
      assign("pit_simulation_parameters_updated", params_updated_for_sim,  envir = .GlobalEnv)
      assign("SimulationYear",                    simulation_year_for_sim, envir = .GlobalEnv)
      assign("simulation_year",                   simulation_year_for_sim, envir = .GlobalEnv)
      assign("SimulationRunID",                   simulation_run_id_local, envir = .GlobalEnv)
      assign("PIT_INITIAL_CACHE",                 pit_cache_worker,        envir = .GlobalEnv)
      assign("taxcalc_mode",                      "TRUE_FAST_SIM_ONLY",    envir = .GlobalEnv)
      assign("taxcalc_selected_only",             TRUE,                    envir = .GlobalEnv)
      
      taxcalculator_elapsed_seconds_local <- NA_real_
      aggregation_elapsed_seconds_local   <- NA_real_
      
      
      tax_time <- system.time({ source("Scripts/PIT/Run-MultiYear-IALS.R", local = .GlobalEnv) })
      taxcalculator_elapsed_seconds_local <- as.numeric(tax_time[["elapsed"]])
      assign("taxcalculator_elapsed_seconds", taxcalculator_elapsed_seconds_local, envir = .GlobalEnv)
      cat("Multi-year TaxCalculator_IALS finished in", round(taxcalculator_elapsed_seconds_local, 2), "seconds\n")
      
      
      agg_time <- system.time({
        source("Scripts/PIT/Calc-AggregationOfData.R", local = .GlobalEnv)
        finalize_tables_script <- "Scripts/PIT/Finalize-PIT-Tables.R"
        if (file.exists(finalize_tables_script)) source(finalize_tables_script, local = .GlobalEnv)
      })
      aggregation_elapsed_seconds_local <- as.numeric(agg_time[["elapsed"]])
      assign("aggregation_elapsed_seconds", aggregation_elapsed_seconds_local, envir = .GlobalEnv)
      
      simulation_total_finished_at           <- Sys.time()
      simulation_total_elapsed_seconds_local <- as.numeric(difftime(simulation_total_finished_at, simulation_total_start_time, units = "secs"))
      
      cat("============================================================\n")
      cat("NEW PIT SIMULATION FINISHED\n")
      cat("Run ID:", simulation_run_id_local, "\n")
      cat("Total elapsed seconds:",  round(simulation_total_elapsed_seconds_local, 2), "\n")
      cat("Tax calculator seconds:", round(taxcalculator_elapsed_seconds_local, 2),    "\n")
      cat("Aggregation seconds:",    round(aggregation_elapsed_seconds_local, 2),      "\n")
      cat("============================================================\n")
      
      list(
        simulation_run_id                  = simulation_run_id_local,
        simulation_started_at              = simulation_total_start_time,
        simulation_finished_at             = simulation_total_finished_at,
        simulation_total_elapsed_seconds   = simulation_total_elapsed_seconds_local,
        taxcalculator_elapsed_seconds      = taxcalculator_elapsed_seconds_local,
        aggregation_elapsed_seconds        = aggregation_elapsed_seconds_local,
        pit_summary_df                     = get("pit_summary_df",                  envir = .GlobalEnv),
        pit_income_type_year_table_final   = if (exists("pit_income_type_year_table_final", envir = .GlobalEnv)) get("pit_income_type_year_table_final", envir = .GlobalEnv) else data.table::data.table(),
        pit_nace_sector_table_final        = if (exists("pit_nace_sector_table_final",      envir = .GlobalEnv)) get("pit_nace_sector_table_final",      envir = .GlobalEnv) else data.table::data.table(),
        re_effects_final                   = get("re_effects_final",                envir = .GlobalEnv),
        pit_decile_distribution_bu_sim     = get("pit_decile_distribution_bu_sim",  envir = .GlobalEnv),
        pit_result_bins_sim_sub            = get("pit_result_bins_sim_sub",         envir = .GlobalEnv),
        merged_PIT_BU_SIM                  = get("merged_PIT_BU_SIM",               envir = .GlobalEnv),
        forecast_horizon                   = get("forecast_horizon",                envir = .GlobalEnv),
        pit_centile_distribution_bu_sim    = get("pit_centile_distribution_bu_sim", envir = .GlobalEnv),
        pit_decile_distribution_bu_sim_raw = get("pit_decile_distribution_bu_sim_raw", envir = .GlobalEnv),
        pit_result_bins_bu_sub             = get("pit_result_bins_bu_sub",          envir = .GlobalEnv),
        structure_gross_inc                = get("structure_gross_inc",             envir = .GlobalEnv),
        structure_pit                      = get("structure_pit",                   envir = .GlobalEnv),
        long_df                            = get("long_df",                         envir = .GlobalEnv),
        long_df_pit                        = get("long_df_pit",                     envir = .GlobalEnv),
        simulation_year                    = get("simulation_year",                 envir = .GlobalEnv),
        SimulationYear                     = get("SimulationYear",                  envir = .GlobalEnv)
      )
    }, seed = TRUE) %...>% (function(results) {
      
      pit_update_progress(1.00, "Simulation completed.")
      pit_hide_progress()
      
      showModal(modalDialog(
        title = "Success",
        tagList(
          p("Simulation is done!"),
          p(paste("Run ID:",                 results$simulation_run_id)),
          p(paste("Total seconds:",          safe_display_number(results$simulation_total_elapsed_seconds, 2))),
          p(paste("Tax calculator seconds:", safe_display_number(results$taxcalculator_elapsed_seconds,   2))),
          p(paste("Aggregation seconds:",    safe_display_number(results$aggregation_elapsed_seconds,     2)))
        ), easyClose = TRUE, footer = NULL))
      
      for (nm in names(results)) assign(nm, results[[nm]], envir = .GlobalEnv)
      
      heavy_objects_main_session <- c(
        "dt","dt_for_sim","weights_pit","growth_factors","growth_factors_for_sim",
        "MACRO_FISCAL_INDICATORS","macro_for_sim","params_raw_for_sim","params_updated_for_sim",
        "PIT_taxpayer_wide_dt","PIT_BU_long_dt","PIT_SIM_long_dt","PIT_BU_dt","PIT_SIM_dt",
        "PIT_BU_selected","PIT_SIM_selected","PIT_FAST_YEAR","PIT_BU_taxpayer_dt","PIT_SIM_taxpayer_dt",
        "pit_long_grown_dt","pit_long_base_dt","taxpayer_common","dt_work")
      rm(list = intersect(heavy_objects_main_session, ls(envir = .GlobalEnv)), envir = .GlobalEnv)
      gc(FALSE)
      
      PIT_memory_summary_after_cleanup <- data.table::data.table(object = ls(envir = .GlobalEnv))
      PIT_memory_summary_after_cleanup[, size_bytes := vapply(object, function(x) as.numeric(object.size(get(x, envir = .GlobalEnv))), numeric(1))]
      PIT_memory_summary_after_cleanup[, `:=`(size_MB = round(size_bytes/1024^2,2), size_GB = round(size_bytes/1024^3,3))]
      data.table::setorder(PIT_memory_summary_after_cleanup, -size_bytes)
      assign("PIT_memory_summary_after_cleanup", PIT_memory_summary_after_cleanup, envir = .GlobalEnv)
      
      # Only set the reactive value here; charts are updated by the observer in the main session.
      reactive_simulation_results(results)
      
    }) %...!% (function(e) {
      pit_hide_progress()
      showModal(modalDialog(title = "Error", paste("Error during calculation:", e$message), easyClose = TRUE, footer = NULL))
    })
  })
  
  # Step3.8 TABLE OUTPUTS ----
  strip_html_js <- JS("function(data,row,column,node){return $('<div>').html(data).text();}")
  
  output$PIT_SUMMARY_TABLES <- renderDT({
    req(reactive_simulation_results())
    res <- reactive_simulation_results()
    tbl <- res$pit_summary_df
    result_table <- datatable(
      tbl,
      caption = tags$caption(paste("PIT Projections,", min(res$forecast_horizon), "-", max(res$forecast_horizon)), class = "table-caption-bold"),
      extensions = "Buttons",
      options = list(pageLength = 15, dom = "Blfrtip",
                     buttons = list(list(extend="copyHtml5", text="Copy", filename="PIT_Projections", exportOptions=list(format=list(body=strip_html_js))),
                                    list(extend="csvHtml5",  text="CSV",  filename="PIT_Projections", exportOptions=list(format=list(body=strip_html_js))),
                                    list(extend="print",     text="Print",                            exportOptions=list(format=list(body=strip_html_js)))),
                     autoWidth = TRUE, escape = FALSE, lengthMenu = list(c(10,25,50,-1),c(10,25,50,"All"))),
      rownames = FALSE)
    format_pit_result_numbers(
      result_table, tbl,
      monetary = c("Business as usual (LCU Mil)", "Simulation (LCU Mil)", "Fiscal impact (LCU Mil)"),
      rates = c("Fiscal impact (%)", "Business as usual (Pct of GDP)",
                "Simulation (Pct of GDP)", "Fiscal impact (Pct of GDP)"))
  })
  
  output$INCOME_TYPE_RESULTS_TABLES <- renderDT({
    req(reactive_simulation_results())
    tbl <- prepare_mil_only_result_table(reactive_simulation_results()$pit_income_type_year_table_final)
    result_table <- datatable(
      tbl,
      caption = tags$caption("Income Type Results", class = "table-caption-bold"),
      extensions = "Buttons",
      options = list(pageLength = 20, dom = "Blfrtip",
                     buttons = list(list(extend="copyHtml5",text="Copy",filename="Income_Type_Results"),
                                    list(extend="csvHtml5", text="CSV", filename="Income_Type_Results"),
                                    list(extend="print",    text="Print")),
                     scrollX = TRUE, autoWidth = TRUE, lengthMenu = list(c(10,25,50,-1),c(10,25,50,"All"))),
      rownames = FALSE)
    format_pit_result_numbers(
      result_table, tbl, counts = "taxpayers",
      monetary = c("gross_income_mil", "gross_income_bu_mil", "gross_income_sim_mil",
                   "pitax_bu_mil", "pitax_sim_mil", "fiscal_impact_mil"),
      rates = c("etr_bu_percent", "etr_sim_percent"))
  })
  
  output$NACE_SECTOR_RESULTS_TABLES <- renderDT({
    req(reactive_simulation_results())
    tbl <- prepare_mil_only_result_table(reactive_simulation_results()$pit_nace_sector_table_final)
    result_table <- datatable(
      tbl,
      caption = tags$caption(paste("Sector Results,", reactive_simulation_results()$SimulationYear), class = "table-caption-bold"),
      extensions = "Buttons",
      options = list(pageLength = 20, dom = "Blfrtip",
                     buttons = list(list(extend="copyHtml5",text="Copy",filename="Sector_Results"),
                                    list(extend="csvHtml5", text="CSV", filename="Sector_Results"),
                                    list(extend="print",    text="Print")),
                     scrollX = TRUE, autoWidth = TRUE, lengthMenu = list(c(10,25,50,-1),c(10,25,50,"All"))),
      rownames = FALSE)
    format_pit_result_numbers(
      result_table, tbl, counts = "taxpayers",
      monetary = c("gross_income_mil", "gross_income_bu_mil", "gross_income_sim_mil",
                   "pitax_bu_mil", "pitax_sim_mil", "fiscal_impact_mil"),
      rates = c("etr_bu_percent", "etr_sim_percent"))
  })
  
  output$RE_TABLES <- renderDT({
    req(reactive_simulation_results())
    res <- reactive_simulation_results()
    req(res$re_effects_final)
    re_display <- prepare_re_display_table(res$re_effects_final)
    
    # Export only the four visible columns (never the hidden colour class).
    re_export_options <- list(columns = 0:3, format = list(body = strip_html_js))
    re_palette <- re_difference_palette
    
    re_table <- datatable(
      re_display,
      caption = tags$caption(paste("Redistributive Effects,", res$simulation_year), class = "table-caption-bold"),
      extensions = "Buttons",
      options = list(pageLength = 15, dom = "Blfrtip",
                     buttons = list(list(extend="copyHtml5", text="Copy", filename="RE_effects", exportOptions=re_export_options),
                                    list(extend="csvHtml5",  text="CSV",  filename="RE_effects", exportOptions=re_export_options),
                                    list(extend="print",     text="Print",                       exportOptions=re_export_options)),
                     columnDefs = list(
                       list(targets = 4, visible = FALSE, searchable = FALSE, orderable = FALSE),
                       list(targets = 3, render = JS("function(data, type, row, meta) {
                         if (type === 'display' && (data === null || data === undefined || data === '' || data === 'NA' || !isFinite(Number(data)))) return 'NA';
                         return data;
                       }"))
                     ),
                     autoWidth = TRUE, escape = FALSE, lengthMenu = list(c(10,25,50,-1),c(10,25,50,"All"))),
      rownames = FALSE)
    
    DT::formatStyle(
      re_table, columns = "Difference", valueColumns = "RE_DifferenceClass",
      color = DT::styleEqual(names(re_palette$text), unname(re_palette$text)),
      fontWeight = "600"
    )
  })
  
  output$RE_TABLES_LEGEND <- renderUI({
    req(reactive_simulation_results())
    req(reactive_simulation_results()$re_effects_final)
    legend_item <- function(key, label) {
      tags$span(style = paste0("color: ", re_difference_palette$text[[key]], "; font-weight: 600;"),
                label)
    }
    tags$div(class = "pit-subtle-note",
             style = "display: flex; align-items: center; flex-wrap: wrap; gap: 8px 18px; margin-top: 10px;",
             tags$strong("Difference (Simulation - BU):"),
             legend_item("favourable", "Favourable"),
             legend_item("unfavourable", "Unfavourable"),
             legend_item("neutral", "Neutral / no change / unavailable (NA)"))
  })
  
  output$DIST_TABLES <- renderDT({
    req(reactive_simulation_results())
    tbl <- reactive_simulation_results()$pit_decile_distribution_bu_sim
    result_table <- datatable(
      tbl,
      caption = tags$caption(paste("Distribution by Decile Groups,", reactive_simulation_results()$SimulationYear), class = "table-caption-bold"),
      extensions = "Buttons",
      options = list(pageLength = 15, dom = "Blfrtip",
                     buttons = list(list(extend="copyHtml5", text="Copy", filename="DistTable", exportOptions=list(format=list(body=strip_html_js))),
                                    list(extend="csvHtml5",  text="CSV",  filename="DistTable", exportOptions=list(format=list(body=strip_html_js))),
                                    list(extend="print",     text="Print",                      exportOptions=list(format=list(body=strip_html_js)))),
                     autoWidth = TRUE, escape = FALSE, lengthMenu = list(c(10,25,50,-1),c(10,25,50,"All"))),
      rownames = FALSE)
    result_table <- format_pit_result_numbers(
      result_table, tbl, counts = "Taxpayers",
      monetary = c("BU gross income (LCU Mil)", "SIM gross income (LCU Mil)",
                   "BU PIT (LCU Mil)", "SIM PIT (LCU Mil)", "Fiscal impact (LCU Mil)"),
      rates = c("BU ETR (%)", "SIM ETR (%)", "ETR impact (pp)"))
    DT::formatStyle(result_table, columns = "Decile group", target = "row",
                    fontWeight = DT::styleEqual("Total", "bold", default = "normal"))
  })
  
  # Reuse the worker results without rerunning the microsimulation.
  income_group_distribution <- reactive({
    res <- reactive_simulation_results()
    req(res)
    validate(need(!is.null(res$pit_result_bins_bu_sub) && !is.null(res$pit_result_bins_sim_sub),
                  "Income-group results are not available for this simulation."))
    tbl <- tryCatch(prepare_income_group_display_table(res$pit_result_bins_bu_sub,
                                                       res$pit_result_bins_sim_sub),
                    error = function(e) e)
    if (inherits(tbl, "error")) validate(need(FALSE, conditionMessage(tbl)))
    tbl
  })
  
  output$INCOME_GROUP_DIST_TABLES <- renderDT({
    tbl <- income_group_distribution()
    res <- reactive_simulation_results()
    filename <- paste0("Distribution_by_Income_Groups_", res$SimulationYear)
    export_options <- list(format = list(body = strip_html_js))
    income_table <- DT::datatable(
      tbl,
      caption = tags$caption(paste("Distribution by Income Groups,", res$SimulationYear), class = "table-caption-bold"),
      extensions = "Buttons",
      options = list(pageLength = 15, dom = "Blfrtip", order = list(),
                     buttons = list(list(extend = "copyHtml5", text = "Copy", filename = filename, exportOptions = export_options),
                                    list(extend = "csvHtml5", text = "CSV", filename = filename, exportOptions = export_options),
                                    list(extend = "print", text = "Print", exportOptions = export_options)),
                     autoWidth = TRUE, lengthMenu = list(c(10,25,50,-1),c(10,25,50,"All"))),
      rownames = FALSE)
    income_table <- DT::formatRound(income_table, columns = "Taxpayers", digits = 0, mark = ",")
    income_table <- DT::formatRound(income_table, columns = names(tbl)[3:7], digits = 1, mark = ",")
    income_table <- DT::formatRound(income_table, columns = names(tbl)[8:10], digits = 2, mark = ",")
    DT::formatStyle(income_table, columns = "Income group", target = "row",
                    fontWeight = DT::styleEqual("Total", "bold", default = "normal"))
  })
  
  output$INCOME_GROUP_DIST_NOTE <- renderUI({
    res <- reactive_simulation_results()
    req(res)
    tbl <- income_group_distribution()
    mismatches <- check_income_distribution_totals(res$pit_decile_distribution_bu_sim, tbl)
    if (!length(mismatches)) return(NULL)
    tags$p(class = "pit-subtle-note",
           paste0("Reconciliation note: decile and income-group totals differ beyond rounding for ",
                  paste(mismatches, collapse = "; "),
                  ". The source tables use different SIM PIT measures (pitax_sim_for_etr vs pitax_sim); ",
                  "the reported source results have not been adjusted."))
  })
  
  # Step3.9 CHART HELPERS ----
  show_missing_chart_script <- function(chart_file) {
    output$additionalCharts <- renderUI({
      div(style = "padding: 15px; background-color: #fff3cd; border: 1px solid #ffeeba; border-radius: 4px;",
          tags$b("Chart script not found: "), tags$code(chart_file), tags$br(),
          "The simulation results are available, but the external chart script must be copied to this path before charts can be rendered.")
    })
  }
  
  source_chart_file <- function(chart_file) {
    if (!file.exists(chart_file)) {
      cat("Chart script not found:", chart_file, "\n")
      show_missing_chart_script(chart_file)
      return(FALSE)
    }
    source(chart_file)
    TRUE
  }
  
  # Step3.10 UPDATE CHARTS ----
  # Writes to chart_store only. Called from the observers below in the main session.
  updateCharts <- function() {
    if (is.null(reactive_simulation_results())) {
      cat("Charts not updated: no simulation results yet.\n")
      return(invisible(NULL))
    }
    cat("Updating charts after simulation\n")
    
    results    <- reactive_simulation_results()
    chart_type <- isolate(input$chartSelectPIT_Revenues)
    cat("Selected chart type:", chart_type, "\n")
    
    merged_PIT_BU_SIM                  <- results$merged_PIT_BU_SIM
    forecast_horizon                   <- results$forecast_horizon
    pit_summary_df                     <- results$pit_summary_df
    pit_centile_distribution_bu_sim    <- results$pit_centile_distribution_bu_sim
    pit_decile_distribution_bu_sim_raw <- results$pit_decile_distribution_bu_sim_raw
    pit_result_bins_bu_sub             <- results$pit_result_bins_bu_sub
    pit_result_bins_sim_sub            <- results$pit_result_bins_sim_sub
    pit_income_type_year_table_final   <- results$pit_income_type_year_table_final
    pit_nace_sector_table_final        <- results$pit_nace_sector_table_final
    re_effects_final                   <- results$re_effects_final
    structure_gross_inc                <- results$structure_gross_inc
    structure_pit                      <- results$structure_pit
    long_df_pit                        <- results$long_df_pit
    long_df                            <- results$long_df
    SimulationYear                     <- results$SimulationYear
    simulation_year                    <- results$simulation_year
    
    if (is.null(merged_PIT_BU_SIM) || is.null(forecast_horizon)) {
      cat("Error: merged_PIT_BU_SIM or forecast_horizon not found in simulation results\n")
      return(invisible(NULL))
    }
    
    if (chart_type == "Structure_Charts") {
      cat("Preparing Structure_Charts charts\n")
      chart_file <- "Scripts/PIT/Charts-StructureGrossIncome.R"
      if (!source_chart_file(chart_file)) return(invisible(NULL))
      
      Charts_structure <- Structure_GrossIncome_Charts(structure_gross_inc, structure_pit, long_df, SimulationYear, long_df_pit = long_df_pit)
      
      chart_store$struct     <- Charts_structure
      chart_store$dist       <- NULL
      chart_store$kpi_year   <- SimulationYear
      chart_store$re_effects <- NULL
      
      output$additionalCharts <- renderUI({
        tagList(
          fluidRow(column(6, plotlyOutput("structure_gross_inc_pie_plt", height = "400px")),
                   column(6, plotlyOutput("gross_inc_dec_plt",           height = "400px"))),
          fluidRow(column(6, plotlyOutput("structure_pit_inc_pie_plt",   height = "400px")),
                   column(6, plotlyOutput("gross_pit_dec_plt",           height = "400px"))))
      })
      
    } else if (chart_type == "Distribution_Charts") {
      cat("Preparing Distribution_Charts charts\n")
      chart_file <- "Scripts/PIT/Charts-Distribution.R"
      if (!source_chart_file(chart_file)) return(invisible(NULL))
      
      charts_dist <- Distribution_Charts(
        merged_PIT_BU_SIM, pit_centile_distribution_bu_sim, pit_decile_distribution_bu_sim_raw,
        pit_result_bins_bu_sub, pit_result_bins_sim_sub, pit_income_type_year_table_final,
        pit_nace_sector_table_final, simulation_year,
        pit_summary_df = pit_summary_df)
      
      chart_store$dist       <- charts_dist
      chart_store$struct     <- NULL
      chart_store$kpi_year   <- simulation_year
      chart_store$re_effects <- re_effects_final
      
      output$additionalCharts <- renderUI({
        tagList(
          fluidRow(column(6, plotlyOutput("labor_capital_plt",      height = "400px")),
                   column(6, plotlyOutput("labor_capital_type_plt", height = "400px"))),
          fluidRow(column(6, plotlyOutput("PIT_RevenuesTotal_plt",  height = "400px")),
                   column(6, plotlyOutput("treemap_nace_type_plt",  height = "400px"))))
      })
    }
  }
  
  # Step3.11 CHART OBSERVERS ----
  observeEvent(reactive_simulation_results(), {
    req(reactive_simulation_results())
    updateCharts()
  }, ignoreNULL = TRUE, ignoreInit = TRUE)
  
  observeEvent(input$chartSelectPIT_Revenues, {
    req(reactive_simulation_results())
    updateCharts()
  }, ignoreInit = TRUE)
  
} # end server

shinyApp(ui = ui, server = server)
