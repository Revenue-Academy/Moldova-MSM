# -*- coding: UTF-8 -*-
# =============================================================================
# VAT-module.R
# VAT POLICY SIMULATOR - SHINY APP (BAU vs REFORM) | Version 1.2 illustrative prototype
# =============================================================================
#
# START:
#   FIRST TIME / CHANGED INPUTS: source("InitialLoad-Module.R")
#   EVERYDAY START: shiny::runApp("VAT-module.R") from the project root.
#   The app loads Data/VAT/Cache/vat_prepared_data.rds and both Excel workbooks
#   from Data/VAT/Parameters/. Raw/ and the two legacy cache files are
#   optional at startup; the prepared RDS in Cache/ is required.
#
# Run Simulation computes 2025-2029 with VAT_Engine.R, year by year:
#   cached year rates + schedule overrides -> vat_map_year -> energy_map_year
#   -> vat_tables_year -> vat_distribution_year; then vat_project_fiscal once.
# No script is sourced in the loop and no Excel is written during a run.
# Excel files are written only when a download button is clicked (VAT_Export.R).
#
# The Policy Change Schedule holds only what-if changes. A scheduled change
# overrides the year-tab rate for that line from Effective_From until replaced.
# Only VAT items can be scheduled in Shiny. Energy assumptions, fiscal
# projection parameters and distribution parameters come from model workbooks.
# Annual VAT timing factors remain governed by the year tabs.
# VAT inputs and display tables use percentages; schedule/engine values remain decimals.
# Year selectors: effective_from controls the VAT editor and schedule;
# view_year independently selects results. Run Simulation always runs all years.
# =============================================================================

# Step1 Libraries, model objects and options ----
# No prior InitialLoad session is needed; attach the same data packages first.
vat_required_pkgs <- c("data.table", "dplyr", "tidyr", "purrr", "tibble",
                       "readxl", "openxlsx", "survey", "haven", "shiny", "shinydashboard",
                       "shinyjs", "shinyWidgets", "DT", "plotly", "htmlwidgets", "htmltools")
vat_missing_pkgs <- vat_required_pkgs[!vapply(vat_required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(vat_missing_pkgs))
  stop("Run Install_Required_Packages.R first. Missing: ", paste(vat_missing_pkgs, collapse = ", "), call. = FALSE)
if ("package:plyr" %in% search()) detach("package:plyr", character.only = TRUE)
suppressPackageStartupMessages({
  library(data.table)
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(tibble)
  library(readxl)
  library(openxlsx)
  library(survey)
  library(haven)
})
library(shiny)
library(shinydashboard)
library(shinyjs)
library(shinyWidgets)
library(DT)
library(plotly)
library(readxl)
library(openxlsx)
library(dplyr)
library(tidyr)
library(tibble)
options(scipen = 999)

# Step1a Independent startup and portable data validation ----
# Detect the project root without relying on a previously defined path1.
vat_find_project_root <- function(entry_script) {
  root_of <- function(p) {
    p <- normalizePath(p, winslash = "/", mustWork = FALSE)
    if (grepl("/Scripts/VAT$", p, ignore.case = TRUE)) p <- dirname(dirname(p))
    p
  }
  valid <- function(p) dir.exists(file.path(p, "Data", "VAT")) &&
    file.exists(file.path(p, "Scripts", "VAT", "VAT_Engine.R"))
  override <- Sys.getenv("VAT_MODEL_ROOT", unset = "")
  if (nzchar(override)) {
    p <- root_of(override)
    if (!valid(p)) stop("Invalid VAT_MODEL_ROOT: ", p, call. = FALSE)
    return(p)
  }
  candidates <- character()
  add_file <- function(p) {
    if (is.character(p) && length(p) == 1L && !is.na(p) && nzchar(p) &&
        basename(p) == entry_script && file.exists(p)) {
      candidates <<- c(candidates, dirname(normalizePath(p, winslash = "/")))
    }
  }
  # source(), sys.source() and Shiny's file loader may expose the script path.
  for (fr in rev(sys.frames())) {
    add_file(tryCatch(get0("ofile", envir = fr, inherits = FALSE), error = function(e) NULL))
    add_file(tryCatch(get0("file", envir = fr, inherits = FALSE), error = function(e) NULL))
  }
  args <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(args)) for (a in args) add_file(sub("^--file=", "", a))
  # RStudio fallback for interactive execution when no source path exists.
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    doc <- tryCatch(rstudioapi::getActiveDocumentContext()$path,
                    error = function(e) "")
    add_file(doc)
  }
  # Shiny normally sets the working directory to the application directory.
  candidates <- c(candidates, getwd())
  roots <- unique(vapply(candidates, root_of, character(1), USE.NAMES = FALSE))
  ok <- vapply(roots, valid, logical(1))
  if (any(ok)) return(roots[which(ok)[1L]])
  stop("Cannot locate the VAT project root. Expected Data/VAT and Scripts/VAT/VAT_Engine.R.\n",
       "Checked: ", paste(roots, collapse = "; "), "\n",
       "Set VAT_MODEL_ROOT to the project folder if necessary.", call. = FALSE)
}

path1 <- vat_find_project_root("VAT-module.R")
path_vat_model <- path1
path_vat_data <- file.path(path1, "Data", "VAT")
path_vat_raw <- file.path(path_vat_data, "Raw")
path_vat_parameters <- file.path(path_vat_data, "Parameters")
path_vat_cache <- file.path(path_vat_data, "Cache")
path_vat_scripts <- file.path(path1, "Scripts", "VAT")
scripts_dir <- path_vat_scripts
output_dir <- file.path(path1, "Output")
path_vat_prepared <- file.path(path_vat_cache, "vat_prepared_data.rds")
min_year <- 2025L
max_year <- 2029L

vat_startup_error <- function(...) stop(..., "\nRun InitialLoad-Module.R to regenerate Data/VAT/Cache/vat_prepared_data.rds, then restart the app.", call. = FALSE)
vat_load_prepared <- function(path, data_dir, model_root, scripts_dir) {
  if (!file.exists(path)) vat_startup_error("Prepared VAT data not found: ", path)
  x <- tryCatch(readRDS(path), error = function(e) vat_startup_error("Cannot read prepared VAT data: ", conditionMessage(e)))
  if (!is.list(x) || !identical(x$schema, "VAT-prepared-v2") ||
      !is.list(x$data) || !is.list(x$settings) || !is.list(x$fingerprint) ||
      !identical(x$fingerprint$version, "VAT-cache-v4-prepared"))
    vat_startup_error("Unrecognized prepared VAT data format.")
  if (!identical(as.integer(x$settings$model_years), 2025:2029) ||
      !identical(as.integer(x$settings$base_year), 2025L) ||
      length(x$settings$first_reform_year) != 1L ||
      !x$settings$first_reform_year %in% 2025:2029)
    vat_startup_error("Invalid prepared simulation years/settings.")
  required <- c("final_2025", "long_base", "energy_spend", "vat_rates_by_year",
                "division_dict", "coicop_dict", "coicop_dict_d3")
  absent <- required[!vapply(required, function(nm) !is.null(x$data[[nm]]), logical(1))]
  if (length(absent)) vat_startup_error("Missing prepared objects: ", paste(absent, collapse = ", "))
  if (!is.data.frame(x$data$final_2025) || !nrow(x$data$final_2025) ||
      !all(c("ID", "weight", "dec_exp", "ec") %in% names(x$data$final_2025)) ||
      !is.data.frame(x$data$long_base) || !nrow(x$data$long_base) ||
      !all(c("ID", "weight", "coicop_code", "coicop_cat", "cost_annual") %in% names(x$data$long_base)) ||
      !is.list(x$data$energy_spend) || !all(c("elec", "gas_piped", "gas_bottled") %in% names(x$data$energy_spend)) ||
      !is.list(x$data$vat_rates_by_year) || !setequal(names(x$data$vat_rates_by_year), as.character(2025:2029)))
    vat_startup_error("Prepared household, expenditure, energy or annual rate data are invalid.")
  check_hashes <- function(paths, expected, optional = character()) {
    for (p in paths) {
      nm <- basename(p)
      if (!file.exists(p)) {
        if (nm %in% optional) next
        vat_startup_error("Required input not found: ", p)
      }
      h <- unname(tools::md5sum(p))
      old <- unname(expected[nm])
      if (length(old) != 1L || is.na(old) || is.na(h) || !identical(h, old))
        vat_startup_error("Prepared data are outdated or incompatible with: ", nm)
    }
  }
  # Input names are configured solely in InitialLoad-Module.R and saved in
  # the fingerprint. Require a complete, portable role-to-filename mapping.
  input_files <- x$fingerprint$input_files
  roles <- c("hbs_rdata", "ref_file", "vat_rates")
  if (!is.character(input_files) || length(input_files) != length(roles) ||
      !setequal(names(input_files), roles) || anyNA(input_files) ||
      any(!nzchar(trimws(input_files))) || any(input_files %in% c(".", "..")) ||
      any(grepl("[/\\\\:]", input_files)) || anyDuplicated(tolower(input_files)))
    vat_startup_error("Invalid prepared input filename metadata.")
  hashes <- x$fingerprint$data_md5
  if (!is.character(hashes) || length(hashes) != length(roles) ||
      !setequal(names(hashes), unname(input_files)) || anyNA(hashes) ||
      any(!grepl("^[[:xdigit:]]{32}$", hashes)))
    vat_startup_error("Invalid prepared input checksum metadata.")
  # The folders are determined by input role; only filenames are configurable.
  input_paths <- file.path(data_dir, c("Raw", "Parameters", "Parameters"),
                           unname(input_files[roles]))
  check_hashes(input_paths, hashes, optional = input_files[["hbs_rdata"]])
  check_hashes(c(file.path(model_root, "InitialLoad-Module.R"), file.path(scripts_dir, "VAT_Engine.R")),
               x$fingerprint$scripts_md5, optional = "InitialLoad-Module.R")
  x
}
vat_prepared <- vat_load_prepared(path_vat_prepared, path_vat_data, path_vat_model, scripts_dir)
# Resolve current workbook paths relative to this project, never the old disk.
ref_file <- file.path(path_vat_parameters, vat_prepared$fingerprint$input_files[["ref_file"]])
path_vat_rates <- file.path(path_vat_parameters, vat_prepared$fingerprint$input_files[["vat_rates"]])
year_rates_file <- path_vat_rates
# Only load known fields into the app's environment, not arbitrary RDS names.
final_2025 <- vat_prepared$data$final_2025
long_base <- vat_prepared$data$long_base
energy_spend <- vat_prepared$data$energy_spend
vat_rates_by_year <- vat_prepared$data$vat_rates_by_year
division_dict <- vat_prepared$data$division_dict
coicop_dict <- vat_prepared$data$coicop_dict
coicop_dict_d3 <- vat_prepared$data$coicop_dict_d3
coicop_class <- vat_prepared$data$coicop_class
model_years <- as.integer(vat_prepared$settings$model_years)
base_year <- as.integer(vat_prepared$settings$base_year)
first_reform_year <- as.integer(vat_prepared$settings$first_reform_year)
# Source function-only scripts locally so the app is independent of old globals.
source(file.path(scripts_dir, "VAT_Engine.R"), local = TRUE)
source(file.path(scripts_dir, "VAT_Export.R"), local = TRUE)
cat("VAT prepared data loaded: ", path_vat_prepared, "\n", sep = "")

if (!file.exists(year_rates_file)) stop("Year-rates workbook not found: ", year_rates_file)
# Fixed permanent baseline; imported scenario data are held in each Shiny session.
baseline_tabs <- vat_read_scenario_workbook(year_rates_file, min_year:max_year)
for (yy in names(baseline_tabs)) {
  cached <- get_vat_rates(as.integer(yy))$vat_excel_raw
  live <- baseline_tabs[[yy]]
  ix <- match(vat_scenario_key(live), vat_scenario_key(cached))
  if (anyNA(ix) || nrow(live) != nrow(cached) ||
      !all(vapply(c("vat_rate", vat_scenario_fields), function(f)
        all(vat_scenario_equal(live[[f]], cached[[f]][ix])), logical(1))))
    stop("Permanent baseline has changed since initialization. Rerun InitialLoad-Module.R.", call. = FALSE)
}

# Energy parameters: fixed baseline law and optional explicit alternate workbook.
ep_bau <- read_energy_params(ref_file)
bau_ref_file <- Sys.getenv("VAT_BAU_REF_FILE", unset = "")
if (nzchar(bau_ref_file) && !file.exists(bau_ref_file))
  stop("VAT_BAU_REF_FILE not found: ", bau_ref_file, call. = FALSE)
ep_base_law <- if (nzchar(bau_ref_file)) read_energy_params(bau_ref_file) else ep_bau

ensure_type <- function(d) {
  if (!"type" %in% names(d)) d$type <- ""
  d$type <- ifelse(is.na(d$type), "", as.character(d$type))
  d
}

# Step2 Helper Functions ----
ch <- function(x) if (length(x) == 0 || is.na(x)) "" else as.character(x)
same_val <- function(a, b) {
  if (length(a) == 0) a <- NA
  if (length(b) == 0) b <- NA
  if (is.na(a) && is.na(b)) return(TRUE)
  if (is.na(a) || is.na(b)) return(FALSE)
  if (is.numeric(a) && is.numeric(b)) return(abs(a - b) < 1e-9)
  identical(as.character(a), as.character(b))
}

make_key <- function(d) {
  cd <- if ("coicop_code" %in% names(d)) as.character(d$coicop_code) else as.character(d$coicop)
  tp <- if ("type" %in% names(d)) as.character(d$type) else rep("", length(cd))
  dup <- cd %in% cd[duplicated(cd)]
  ifelse(dup, paste0(tp, "::", cd), cd)
}

# VAT-only schedule fields. Both the cleaned rate table and the raw year tab
# use the same code/type lookup; the raw tab calls its code column 'coicop'.
vat_schedule_fields <- c("vat_rate_reform", "reform_threshold",
                         "vat_rate_reform_above_threshold")

vat_override_index <- function(tbl, item) {
  codes <- if ("coicop_code" %in% names(tbl)) as.character(tbl$coicop_code) else as.character(tbl$coicop)
  types <- as.character(tbl$type)
  # Explicit raw keys retain distinct survey records, even when a COICOP
  # editor alias targets a physical utility rather than the diary row.
  if (startsWith(item, "@policy:")) {
    target <- substring(item, nchar("@policy:") + 1L)
    idx <- which(paste(types, codes, sep = "|") == target)
    if (length(idx) != 1L) stop("Missing or ambiguous general rate policy row: ", target, call. = FALSE)
    return(idx)
  }
  alias <- c("45101" = "1", "non_food_diary::45101" = "1",
             "45211" = "7", "non_food_diary::45211" = "7")
  if (item %in% names(alias)) {
    physical <- which(types == "utilities" & codes == unname(alias[item]))
    if (length(physical) == 1L) return(physical)
    if (length(physical) > 1L) stop("Ambiguous physical utility: ", item, call. = FALSE)
  }
  ref <- vat_ref[vat_ref$row_key == item, , drop = FALSE]
  if (nrow(ref) != 1L) stop("Unknown VAT item: ", item, call. = FALSE)
  idx <- which(codes == ref$code_chr[1] & types == ref$type[1])
  if (length(idx) != 1L) stop("Missing or ambiguous VAT item in year tab: ", item, call. = FALSE)
  idx
}

# Resolve the actual policy row rather than the displayed COICOP alias.
# Division 04 electricity and piped gas aliases target physical utility 1/7.
# Distinct raw type/code records are not merged.
vat_schedule_target <- function(item, tbl = baseline_tabs[[as.character(min_year)]]) {
  j <- vat_override_index(tbl, item)
  vat_scenario_key(tbl)[j]
}
vat_schedule_key <- function(schedule, include_year = TRUE,
                             tbl = baseline_tabs[[as.character(min_year)]]) {
  if (!nrow(schedule)) return(character())
  target <- vapply(as.character(schedule$Item), vat_schedule_target,
                   character(1), tbl = tbl, USE.NAMES = FALSE)
  key <- paste(target, schedule$Field, sep = "|")
  if (include_year) paste(schedule$Effective_From, key, sep = "|") else key
}
vat_validate_schedule <- function(schedule) {
  if (!nrow(schedule)) return(invisible(TRUE))
  years <- suppressWarnings(as.numeric(schedule$Effective_From))
  if (any(!is.finite(years) | years != floor(years) | years < min_year | years > max_year))
    stop("Invalid effective year in the policy schedule.", call. = FALSE)
  if (anyNA(schedule$Field) || any(!schedule$Field %in% vat_schedule_fields))
    stop("Invalid parameter in the policy schedule.", call. = FALSE)
  val <- suppressWarnings(as.numeric(schedule$Reform_Value))
  if (any(!is.finite(val) | val < 0 | (schedule$Field != "reform_threshold" & val > 1)))
    stop("Invalid rate or threshold in the policy schedule.", call. = FALSE)
  keys <- vat_schedule_key(schedule)
  if (anyDuplicated(keys))
    stop("Duplicate year / policy row / parameter in the schedule: ",
         paste(unique(keys[duplicated(keys)]), collapse = ", "), call. = FALSE)
  invisible(TRUE)
}

apply_vat_overrides <- function(tbl, active_changes) {
  if (nrow(active_changes) == 0L) return(tbl)
  if (anyDuplicated(vat_schedule_key(active_changes, include_year = FALSE, tbl = tbl)))
    stop("Conflicting active overrides for the same policy row and parameter.", call. = FALSE)
  for (i in seq_len(nrow(active_changes))) {
    item <- active_changes$Item[i]
    field <- active_changes$Field[i]
    if (!field %in% vat_schedule_fields || !field %in% names(tbl)) {
      stop("Invalid scheduled VAT field: ", field, call. = FALSE)
    }
    idx <- vat_override_index(tbl, item)
    value <- suppressWarnings(as.numeric(active_changes$Reform_Value[i]))
    if (!is.finite(value) || value < 0 || (field != "reform_threshold" && value > 1)) {
      stop("Invalid scheduled VAT value for ", item, " / ", field, call. = FALSE)
    }
    tbl[[field]][idx] <- value
  }
  tbl
}

resolve_changes <- function(schedule, yr) {
  if (nrow(schedule) == 0) return(schedule)
  vat_validate_schedule(schedule)
  active <- schedule[schedule$Effective_From <= as.integer(yr), , drop = FALSE]
  if (nrow(active) == 0) return(active)
  active <- active[order(active$Effective_From, seq_len(nrow(active))), , drop = FALSE]
  key <- vat_schedule_key(active, include_year = FALSE)
  active <- active[!duplicated(key, fromLast = TRUE), , drop = FALSE]
  active[order(active$Item, active$Field), , drop = FALSE]
}


# Build the exact rates and timing metadata used by both the simulation and fiscal projection.
# New measures use January 1 of Effective_From. Edits to an imported measure
# already in force in the selected effective year inherit its original date.
# A genuinely later imported measure is not retrospectively inherited.
# Different timing factors on distinct rows remain decomposed by the engine.
vat_scenario_apply_schedule <- function(raw, baseline, active, year, source_tabs) {
  if (!nrow(active)) return(raw)
  d <- apply_vat_overrides(raw, active)
  idx <- vapply(active$Item, function(item) vat_override_index(raw, item), integer(1))
  changed_from_import <- vapply(seq_len(nrow(active)), function(i) {
    f <- active$Field[i]
    !vat_scenario_equal(d[[f]][idx[i]], raw[[f]][idx[i]])
  }, logical(1))
  # Resolve timing from the workbook snapshot at each schedule entry's start
  # year, not from a future tab. This prevents an earlier manual reform from
  # silently acquiring the timing of a later imported reform.
  starts <- as.Date(paste0(active$Effective_From, "-01-01"))
  for (yy in unique(active$Effective_From)) {
    rows <- which(active$Effective_From == yy)
    source <- source_tabs[[as.character(yy)]]
    pos <- match(vat_scenario_key(raw)[idx[rows]], vat_scenario_key(source))
    if (anyNA(pos)) stop("Missing policy row in effective-year workbook.", call. = FALSE)
    inherited <- vat_scenario_scope(source)[pos] &
      !is.na(source$reform_start_date[pos]) &
      source$reform_start_date[pos] <= as.Date(paste0(yy, "-12-31"))
    starts[rows[inherited]] <- source$reform_start_date[pos[inherited]]
  }
  raw_scoped <- vat_scenario_scope(raw)
  for (j in unique(idx[changed_from_import])) {
    sel <- which(idx == j & changed_from_import)
    if (!vat_scenario_changed(d[j, , drop = FALSE], baseline[j, , drop = FALSE])) {
      d$reform_in_scope[j] <- "No"
      d$reform_group[j] <- NA_character_
      d$reform_start_date[j] <- as.Date(NA_character_)
      d$reform_effective_year[j] <- NA_integer_
      d$timing_factor[j] <- 0
      d$reform_scope_change[j] <- "UNCHANGED"
      next
    }
    dates <- starts[sel]
    factors <- vat_expected_timing(dates, year)
    if (length(unique(factors)) != 1L) stop("VAT_RATES_", year,
                                            ": manual fields for ", vat_scenario_key(raw)[j], " have different timing factors", call. = FALSE)
    imported_active <- raw_scoped[j] && !is.na(raw$reform_start_date[j]) &&
      raw$reform_start_date[j] <= as.Date(paste0(year, "-12-31"))
    if (imported_active) {
      # Keep the exact workbook date and factor (including allowed rounding).
      # Compare expected factors with the same tolerance as workbook validation.
      if (abs(raw$timing_factor[j] - factors[1]) > .001)
        stop("VAT_RATES_", year, ": manual timing conflicts with a different imported reform for ",
             vat_scenario_key(raw)[j], ". Set compatible dates in the reform workbook.", call. = FALSE)
      d$reform_scope_change[j] <- "CHANGED"
    } else {
      start <- min(dates)
      d$reform_in_scope[j] <- "Yes"
      d$reform_group[j] <- vat_scenario_group(d)[j]
      d$reform_start_date[j] <- start
      d$reform_effective_year[j] <- as.integer(format(start, "%Y"))
      d$timing_factor[j] <- factors[1]
      d$reform_scope_change[j] <- "CHANGED"
    }
  }
  vat_scenario_validate_year(d, baseline, year)
  d
}

# Shared annual scenario preparation for both simulation and workbook export.
vat_effective_scenario_tabs <- function(tabs, baseline, schedule, years) {
  stats::setNames(lapply(years, function(yy) {
    k <- as.character(yy)
    d <- vat_scenario_apply_schedule(tabs[[k]], baseline[[k]],
                                     resolve_changes(schedule, yy), yy, tabs)
    vat_scenario_validate_year(d, baseline[[k]], yy)
    d
  }), as.character(years))
}

# Reverse the initialization reader's column mapping. Excel vat_rate is the
# in-force simulation rate; internal vat_rate is the permanent baseline rate.
vat_scenario_excel_tab <- function(d) {
  data.frame(classification = as.character(d$classification),
             coicop = as.character(d$coicop), label = as.character(d$label),
             type = as.character(d$type),
             vat_rate = d$vat_rate_reform, vat_rate_baseline = d$vat_rate,
             threshold_kwh_month = d$reform_threshold,
             vat_rate_above_threshold = d$vat_rate_reform_above_threshold,
             reform_in_scope = as.character(d$reform_in_scope),
             reform_group = as.character(d$reform_group),
             reform_effective_year = d$reform_effective_year,
             reform_start_date = as.character(d$reform_start_date),
             vat_rate_reform = d$vat_rate_reform,
             timing_factor = d$timing_factor,
             reform_scope_change = as.character(d$reform_scope_change),
             reform_legal_basis = as.character(d$reform_legal_basis),
             stringsAsFactors = FALSE, check.names = FALSE)
}

# Validate the actual written file using the same reader as GUI import.
# Excel treats empty text cells as missing; compare those equivalently.
vat_scenario_roundtrip_check <- function(original, reread) {
  if (!identical(names(original), names(reread)))
    stop("Export round-trip failed: annual worksheets differ", call. = FALSE)
  for (yy in names(original)) {
    a <- original[[yy]]; b <- reread[[yy]]
    if (!identical(vat_scenario_key(a), vat_scenario_key(b)))
      stop("Export round-trip failed: policy keys differ in ", yy, call. = FALSE)
    for (f in names(a)) {
      if (!f %in% names(b)) stop("Export round-trip missing field: ", f, call. = FALSE)
      x <- a[[f]]; y <- b[[f]]
      if (is.character(x) || is.character(y)) {
        x <- as.character(x); y <- as.character(y)
        x[!is.na(x) & !nzchar(x)] <- NA_character_
        y[!is.na(y) & !nzchar(y)] <- NA_character_
      }
      if (!all(vat_scenario_equal(x, y)))
        stop("Export round-trip failed in VAT_RATES_", yy, ": ", f, call. = FALSE)
    }
  }
  invisible(TRUE)
}

vat_write_active_scenario <- function(tabs, baseline, file) {
  sheets <- stats::setNames(lapply(tabs, vat_scenario_excel_tab),
                            paste0("VAT_RATES_", names(tabs)))
  tmp <- tempfile(fileext = ".xlsx")
  on.exit(unlink(tmp), add = TRUE)
  openxlsx::write.xlsx(sheets, tmp, overwrite = TRUE, asTable = FALSE)
  reread <- vat_read_scenario_workbook(tmp, as.integer(names(tabs)), baseline)
  vat_scenario_roundtrip_check(tabs, reread)
  if (!file.copy(tmp, file, overwrite = TRUE))
    stop("Could not deliver the validated scenario workbook", call. = FALSE)
  invisible(TRUE)
}

dt_simple <- function(df, ...) datatable(df, rownames = FALSE, extensions = "Buttons",
                                         options = list(dom = "Bfrtip", buttons = c("copy", "csv"), pageLength = 15, scrollX = TRUE), ...)
empty_changes <- function() data.frame(Effective_From = integer(), Item = character(),
                                       Field = character(), Baseline_Value = character(), Reform_Value = character(),
                                       Description = character(), stringsAsFactors = FALSE)
short_txt <- function(x, n = 80) ifelse(nchar(x) > n, paste0(substr(x, 1, n - 3), "..."), x)

# Step2.0 Bulk VAT scheduling (same schedule format and annual validation) ----
# Match the current simulation rate at the start year, not the immutable baseline.
# Build every replacement from one snapshot, so 8 -> 20 and 20 -> 22 do not cascade.
vat_bulk_rules <- function(pref, old_pref, new_pref, standard, old_std, new_std) {
  append_rule <- function(enabled, label, from, to) {
    if (!isTRUE(enabled)) return(NULL)
    valid <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 0 && x <= 100
    if (!valid(from) || !valid(to)) stop(label, ": enter both rates between 0 and 100%.", call. = FALSE)
    if (abs(from - to) <= 1e-7) stop(label, ": current and new rates must differ; uncheck unused rules.", call. = FALSE)
    data.frame(Rule = label, From = from / 100, To = to / 100, stringsAsFactors = FALSE)
  }
  rules <- dplyr::bind_rows(append_rule(pref, "Preferential rate", old_pref, new_pref),
                            append_rule(standard, "Standard rate", old_std, new_std))
  if (!nrow(rules)) stop("Select at least one VAT rate change.", call. = FALSE)
  if (nrow(rules) > 1L && abs(diff(rules$From)) <= 1e-9)
    stop("The two current rates must be different. Use one rule for each original rate.", call. = FALSE)
  rules
}

vat_bulk_item_keys <- function(raw) {
  # Prefer existing editor keys where they resolve to this actual raw record.
  # Electricity/gas editor aliases target physical utilities, not their
  # ordinary diary counterparts. Keep distinct raw rows addressable.
  raw_keys <- vat_scenario_key(raw)
  ref_keys <- paste(vat_ref$type, vat_ref$code_chr, sep = "|")
  ref_items <- as.character(vat_ref$row_key)
  aliases <- c("45101" = "1", "non_food_diary::45101" = "1",
               "45211" = "7", "non_food_diary::45211" = "7")
  active_aliases <- names(aliases)[paste0("utilities|", aliases) %in% raw_keys]
  keep <- !is.na(ref_items) & !ref_items %in% active_aliases & !duplicated(ref_items) &
    !startsWith(ref_items, "@policy:")
  pos <- match(raw_keys, ref_keys[keep])
  out <- paste0("@policy:", raw_keys)
  out[!is.na(pos)] <- ref_items[keep][pos[!is.na(pos)]]
  # General changes use the same visible COICOP aliases as individual edits.
  for (code in c("45101", "45211")) {
    utility <- if (code == "45101") "1" else "7"
    hit <- which(raw_keys == paste0("utilities|", utility))
    alias <- ref_items[ref_keys == paste0("non_food_diary|", code)]
    if (length(hit) == 1L)
      out[hit] <- if (length(alias) == 1L && alias %in% active_aliases) alias else paste0("non_food_diary::", code)
  }
  out
}

vat_bulk_plan <- function(tabs, baseline, schedule, year, rules, include_special = FALSE,
                          years = min_year:max_year) {
  if (length(year) != 1L || !is.finite(year) || !year %in% years)
    stop("Choose a valid effective year.", call. = FALSE)
  vat_validate_schedule(schedule)
  k <- as.character(year)
  original <- tabs[[k]]
  current <- apply_vat_overrides(original, resolve_changes(schedule, year))
  keys <- vat_scenario_key(current)
  items <- vat_bulk_item_keys(current)
  type <- as.character(current$type)
  # Only electricity and piped gas are supported as physical utility reforms.
  supported <- type != "utilities" | as.character(current$coicop) %in% c("1", "7")
  special <- type == "utilities" | vat_scenario_group(current) != "Whole products" |
    !is.na(current$reform_threshold)
  eligible <- supported & (isTRUE(include_special) | !special)
  fields <- c("vat_rate_reform", "vat_rate_reform_above_threshold")
  additions <- list()
  counts <- rules
  counts$Main_rates <- 0L
  counts$Above_threshold_rates <- 0L
  counts$Policy_rows <- 0L
  counts$Excluded_matching_fields <- 0L
  for (i in seq_len(nrow(rules))) {
    matched_rows <- integer()
    for (f in fields) {
      val <- current[[f]]
      match_rate <- is.finite(val) & abs(val - rules$From[i]) <= 1e-9
      # Include threshold bands and explicit paired rates on flat physical
      # utility rules (the engine requires equal rates when threshold is blank).
      if (f == "vat_rate_reform_above_threshold") {
        match_rate <- match_rate & (!is.na(current$reform_threshold) | type == "utilities")
      }
      allowed <- eligible & (f == "vat_rate_reform" | isTRUE(include_special))
      hit <- which(match_rate & allowed)
      counts$Excluded_matching_fields[i] <- counts$Excluded_matching_fields[i] + sum(match_rate & !allowed)
      if (!length(hit)) next
      matched_rows <- union(matched_rows, hit)
      if (f == "vat_rate_reform") {
        counts$Main_rates[i] <- length(hit)
      } else {
        counts$Above_threshold_rates[i] <- length(hit)
      }
      desc <- as.character(current$label[hit])
      desc[is.na(desc)] <- ""
      additions[[length(additions) + 1L]] <- data.frame(
        Effective_From = as.integer(year), Item = items[hit], Field = f,
        Baseline_Value = as.character(val[hit]), Reform_Value = as.character(rules$To[i]),
        Description = desc, stringsAsFactors = FALSE)
    }
    counts$Policy_rows[i] <- length(matched_rows)
  }
  if (!length(additions)) return(list(new = empty_changes(), counts = counts))
  new <- dplyr::bind_rows(additions)
  vat_validate_schedule(new)
  ko <- vat_schedule_key(schedule)
  kn <- vat_schedule_key(new)
  conflict <- match(kn, ko)
  replaced <- !is.na(conflict)
  if (any(replaced)) new$Item[replaced] <- schedule$Item[conflict[replaced]]
  candidate <- dplyr::bind_rows(schedule[!ko %in% kn, , drop = FALSE], new)
  candidate <- candidate[order(candidate$Effective_From, candidate$Item, candidate$Field), , drop = FALSE]
  rownames(candidate) <- NULL
  target_fields <- vat_schedule_key(new, FALSE)
  targets <- vapply(new$Item, vat_schedule_target, character(1), USE.NAMES = FALSE)
  prior <- schedule[schedule$Effective_From < year & vat_schedule_key(schedule, FALSE) %in% target_fields, , drop = FALSE]
  future <- schedule[schedule$Effective_From > year & vat_schedule_key(schedule, FALSE) %in% target_fields, , drop = FALSE]
  imported <- unique(targets[vat_scenario_scope(original)[match(targets, keys)]])
  # Detect later workbook rate changes for matched fields, even if a later
  # manual override will ultimately take precedence. Never silently rewrite the workbook.
  future_workbook <- list()
  for (yy in years[years > year]) {
    later <- tabs[[as.character(yy)]]
    ix <- match(targets, vat_scenario_key(later))
    start_ix <- match(targets, keys)
    differs <- vapply(seq_len(nrow(new)), function(i) {
      f <- new$Field[i]
      !same_val(later[[f]][ix[i]], original[[f]][start_ix[i]])
    }, logical(1))
    if (any(differs)) future_workbook[[as.character(yy)]] <- unique(target_fields[differs])
  }
  # Reuse the existing atomic checks across all years, including timing conflicts.
  vat_validate_schedule(candidate)
  vat_effective_scenario_tabs(tabs, baseline, candidate, years)
  list(new = new, counts = counts, candidate = candidate, replaced = sum(replaced),
       rows = length(unique(targets)), prior = nrow(prior), future = future,
       imported = length(imported), future_workbook = future_workbook)
}

# Step2.1 VAT display helpers (do not modify stored schedule values) ----
vat_display_number <- function(x, signed = FALSE, suffix = "", digits = 6L) {
  x <- suppressWarnings(as.numeric(x))
  out <- rep("N/A", length(x))
  ok <- is.finite(x)
  if (!any(ok)) return(out)
  y <- round(x[ok], digits)
  y[y == 0] <- 0
  txt <- formatC(y, format = "f", digits = digits, decimal.mark = ".")
  txt <- sub("0+$", "", txt)
  txt <- sub("[.]$", "", txt)
  if (any(ok)) {
    unit <- rep_len(suffix, length(x))[ok]
    out[ok] <- paste0(ifelse(signed & y > 0, "+", ""), txt, unit)
  }
  out
}
vat_display_pct <- function(x) vat_display_number(100 * as.numeric(x), suffix = "%")

# Preserve the original row order so DT selections still index rv$chg.
# Previous is the value displayed when the entry was added or replaced.
vat_schedule_display <- function(d) {
  rate <- d$Field %in% c("vat_rate_reform", "vat_rate_reform_above_threshold")
  previous <- suppressWarnings(as.numeric(d$Baseline_Value))
  reform <- suppressWarnings(as.numeric(d$Reform_Value))
  scale <- ifelse(rate, 100, 1)
  delta <- (reform - previous) * scale
  parameter <- c(vat_rate_reform = "VAT rate",
                 reform_threshold = "Threshold",
                 vat_rate_reform_above_threshold = "VAT rate above threshold")
  label <- unname(parameter[d$Field])
  label[is.na(label)] <- d$Field[is.na(label)]
  data.frame(
    "Effective year" = d$Effective_From,
    "COICOP code" = sub("^@policy:([^|]+)[|]", "\\1::", d$Item),
    "Product" = d$Description,
    "Parameter" = label,
    "Previous" = vat_display_number(previous * scale, suffix = ifelse(rate, "%", "")),
    "Reform" = vat_display_number(reform * scale, suffix = ifelse(rate, "%", "")),
    "Change" = vat_display_number(delta, signed = TRUE, suffix = ifelse(rate, " pp", "")),
    check.names = FALSE, stringsAsFactors = FALSE)
}

vat_schedule_dt <- function(d, selection = "none", export = FALSE) {
  show <- vat_schedule_display(d)
  opts <- list(pageLength = 10, scrollX = TRUE, autoWidth = TRUE,
               order = list(), dom = if (export) "Bfrtip" else "frtip",
               columnDefs = list(
                 list(targets = c(4, 5, 6), className = "dt-right vat-schedule-number",
                      orderable = FALSE),
                 list(targets = 1, className = "vat-schedule-code"),
                 list(targets = 2, className = "vat-schedule-product")),
               language = list(emptyTable = "No VAT policy changes scheduled."))
  if (export) opts$buttons <- c("copy", "csv")
  dt <- datatable(show, rownames = FALSE, selection = selection,
                  extensions = if (export) "Buttons" else character(),
                  class = "stripe hover compact", options = opts)
  if (nrow(show)) {
    values <- unique(show$Change)
    colors <- ifelse(startsWith(values, "+"), "#b45309",
                     ifelse(startsWith(values, "-"), "#16875b", "#536477"))
    dt <- formatStyle(dt, "Change", color = styleEqual(values, colors), fontWeight = "600")
  }
  dt
}

# Step3 COICOP Division / Class Structure ----
vat_ref <- ensure_type(as.data.frame(get_vat_rates(min_year)$vat_excel))
vat_ref$type <- as.character(vat_ref$type)
vat_ref$code_chr <- as.character(vat_ref$coicop_code)
vat_ref$row_key <- make_key(vat_ref)
if (!"label" %in% names(vat_ref)) vat_ref$label <- ""
vat_ref$label <- ifelse(is.na(vat_ref$label), "", as.character(vat_ref$label))
n_chr <- nchar(vat_ref$code_chr)
code_len <- max(n_chr, na.rm = TRUE)
is_short <- !is.na(n_chr) & n_chr < 5
pad_n <- pmax(0L, code_len - ifelse(is.na(n_chr), code_len, n_chr))
vat_ref$code_pad <- paste0(strrep("0", pad_n), vat_ref$code_chr)
short_grp <- ifelse(vat_ref$type %in% "utilities", "U1", "U2")
vat_ref$div2 <- ifelse(is_short, short_grp, substr(vat_ref$code_pad, 1, 2))
vat_ref$cls4 <- ifelse(is_short, paste0("OTH_", short_grp), substr(vat_ref$code_pad, 1, 4))
valid_divs <- c(sprintf("%02d", 1:13), "U1", "U2")
vat_ref <- vat_ref[vat_ref$div2 %in% valid_divs, , drop = FALSE]
# Keep the complete original reference for schedule lookups and bulk matching.
# The editor has one physical policy control per electricity/piped gas item.
# The displayed COICOP code is an alias; coicop_code and type stay physical.
vat_editor_reference <- function(ref) {
  view <- ref
  for (code in c("45101", "45211")) {
    utility <- if (code == "45101") "1" else "7"
    physical <- which(view$type == "utilities" & view$code_chr == utility)
    if (length(physical) != 1L) next
    diary_codes <- if (code == "45101") code else c(code, "181132")
    diary <- which(view$type == "non_food_diary" & view$code_chr %in% diary_codes)
    canonical <- diary[view$code_chr[diary] == code]
    alias <- view[physical, , drop = FALSE]
    alias$row_key <- if (length(canonical) == 1L) view$row_key[canonical] else paste0("non_food_diary::", code)
    alias$code_chr <- code
    alias$code_pad <- paste0("0", code)
    alias$div2 <- "04"
    alias$cls4 <- if (code == "45101") "0451" else "0452"
    alias$label <- if (code == "45101") "Electricity" else "Piped gas"
    # Replace in place where possible; retain the order of all other items.
    at <- if (length(canonical) == 1L) canonical else physical
    view[at, ] <- alias
    remove <- setdiff(c(physical, diary), at)
    if (length(remove)) view <- view[-remove, , drop = FALSE]
  }
  view
}
vat_editor_ref <- vat_editor_reference(vat_ref)
div_codes <- sort(unique(vat_editor_ref$div2))

pad2 <- function(x) {
  x <- gsub("[^0-9]", "", as.character(x)); n <- nchar(x); n[is.na(n)] <- 2L
  paste0(strrep("0", pmax(0L, 2L - n)), x)
}
div_names <- NULL
if (!is.null(division_dict)) {
  dd <- as.data.frame(division_dict)
  ccode <- intersect(c("coicop_code", "division", "na_code"), names(dd))
  cname <- intersect(c("label_en", "label", "name"), names(dd))
  if (length(cname)) {
    best <- 0
    for (cc in ccode) {
      k <- pad2(dd[[cc]]); n <- sum(k %in% div_codes)
      if (n > best) {
        best <- n
        div_names <- stats::setNames(as.character(dd[[cname[1]]]), k)
        div_names <- div_names[!duplicated(names(div_names))]
      }
    }
  }
}
std_div_names <- c("01" = "Food and non-alcoholic beverages", "02" = "Alcoholic beverages, tobacco and narcotics",
                   "03" = "Clothing and footwear", "04" = "Housing, water, electricity, gas and other fuels",
                   "05" = "Furnishings, household equipment and routine maintenance", "06" = "Health", "07" = "Transport",
                   "08" = "Communication", "09" = "Recreation and culture", "10" = "Education",
                   "11" = "Restaurants and hotels", "12" = "Miscellaneous goods and services")
nm_or <- function(map, key, default = "") {
  if (is.null(map)) return(default)
  v <- map[key]; if (!length(v) || is.na(v)) default else unname(v)
}
division_choices <- stats::setNames(div_codes, vapply(div_codes, function(k) {
  n <- if (k == "U1") "Utilities and services (SCRT4 lines)"
  else if (k == "U2") "Durables and large purchases (12-month recall)"
  else {
    x <- nm_or(div_names, k, "")
    if (!nzchar(x) && k %in% names(std_div_names)) x <- unname(std_div_names[k])
    x
  }
  if (nzchar(n)) paste0(k, " - ", n) else k
}, character(1)))
cls_names <- NULL
if (!is.null(coicop_class)) {
  cc <- as.data.frame(coicop_class)
  if (all(c("class_code", "class_name") %in% names(cc)))
    cls_names <- stats::setNames(as.character(cc$class_name), as.character(cc$class_code))
}
class_label <- function(k) {
  disp <- sub("^OTH_", "", k)
  n <- nm_or(cls_names, k, "")
  if (!nzchar(n)) {
    labs <- unique(vat_editor_ref$label[vat_editor_ref$cls4 == k]); labs <- labs[nzchar(labs)]
    if (length(labs)) {
      n <- paste(head(labs, 2), collapse = "; ")
      if (length(labs) > 2) n <- paste0(n, " ...")
    }
  }
  if (nzchar(n)) paste0(disp, " - ", short_txt(n, 90)) else disp
}
energy_map <- list()

division_colors <- c(
  "Food and non-alcoholic beverages" = "#4169E1",
  "Alcoholic beverages, tobacco and narcotics" = "#00FFFF",
  "Clothing and footwear" = "#FF8C00",
  "Housing, water, electricity, gas and other fuels" = "#FF0000",
  "Furnishings, household equipment and maintenance" = "#A52A2A",
  "Health" = "#7FFF00",
  "Transport" = "#FFA500",
  "Information and communication" = "#800080",
  "Recreation, sport and culture" = "#FFD700",
  "Education services" = "#FF6347",
  "Restaurants and accommodation services" = "#00CED1",
  "Insurance and financial services" = "#C71585",
  "Personal care, social protection and miscellaneous" = "#228B22"
)

# Step3.1 Imported-policy reporting (workbook rows, not household coverage) ----
# Use the model's dictionary for diary rows and its explicit flat-aggregate
# prefixes where available; never guess a division for unmatched policy codes.
vat_import_division <- function(d) {
  code <- as.character(d$coicop)
  type <- as.character(d$type)
  cat <- rep(NA_character_, nrow(d))
  cat[type == "food_diary"] <- "A.01"
  if (!is.null(coicop_dict)) {
    dict <- coicop_dict
    if (all(c("code", "division") %in% names(dict))) {
      ix <- which(type == "food_diary")
      alcohol <- as.character(dict$division[match(code[ix], as.character(dict$code))]) %in%
        c("Alcoholic Beverages", "Tobacco")
      cat[ix[alcohol]] <- "A.02"
    }
  }
  cat[type == "eatout"] <- "A.11"
  cat[type == "utilities" & code %in% c("1", "7")] <- "A.04"
  if (!is.null(coicop_dict_d3)) {
    dict <- coicop_dict_d3
    if (all(c("chelt", "coicop_cat") %in% names(dict))) {
      ix <- which(type == "non_food_diary")
      cat[ix] <- as.character(dict$coicop_cat[match(code[ix], as.character(dict$chelt))])
    }
  }
  # Model-specific aggregate prefixes, not generic COICOP prefix padding.
  prefix_map <- c("31" = "A.03", "32" = "A.03", "41" = "A.04", "42" = "A.04",
                  "43" = "A.04", "44" = "A.04", "45" = "A.04", "81" = "A.08",
                  "82" = "A.08", "83" = "A.08", "10" = "A.10", "16" = "A.12", "17" = "A.12")
  ix <- which(is.na(cat) & d$classification == "COICOP")
  cat[ix] <- unname(prefix_map[substr(code[ix], 1L, 2L)])
  cat[vat_scenario_group(d) %in% c("Electricity (threshold)", "Gas (threshold)")] <- "A.04"
  cats <- paste0("A.", sprintf("%02d", 1:13))
  labels <- stats::setNames(names(division_colors), cats)
  out <- unname(labels[cat])
  out[is.na(out)] <- paste0("Unclassified (", type[is.na(out)], ")")
  out
}

vat_import_policy_report <- function(d, baseline) {
  changed <- vat_scenario_changed(d, baseline)
  ix <- which(changed)
  rate_delta <- d$vat_rate_reform[ix] - baseline$vat_rate[ix]
  result <- list(rows = length(ix), increases = sum(rate_delta > 1e-9, na.rm = TRUE),
                 reductions = sum(rate_delta < -1e-9, na.rm = TRUE), detail = data.frame(),
                 summary = data.frame())
  if (!length(ix)) return(result)
  division <- vat_import_division(d[ix, , drop = FALSE])
  group <- as.character(d$reform_group[ix])
  group[is.na(group)] <- "N/A"
  labels <- c(vat_rate_reform = "VAT rate", reform_threshold = "Threshold (kWh/month)",
              vat_rate_reform_above_threshold = "VAT rate above threshold")
  details <- lapply(vat_scenario_fields, function(f) {
    before <- if (f == "vat_rate_reform") baseline$vat_rate[ix] else baseline[[f]][ix]
    after <- d[[f]][ix]
    sel <- which(!vat_scenario_equal(before, after))
    if (!length(sel)) return(NULL)
    rate <- f != "reform_threshold"
    scale <- if (rate) 100 else 1
    data.frame(Division = division[sel], `Reform group` = group[sel],
               `COICOP code` = as.character(d$coicop[ix[sel]]), Product = d$label[ix[sel]],
               Type = d$type[ix[sel]], Parameter = unname(labels[f]),
               Baseline = vat_display_number(before[sel] * scale, suffix = if (rate) "%" else ""),
               Reform = vat_display_number(after[sel] * scale, suffix = if (rate) "%" else ""),
               Change = vat_display_number((after[sel] - before[sel]) * scale, signed = TRUE,
                                           suffix = if (rate) " pp" else ""),
               `Start date` = as.character(d$reform_start_date[ix[sel]]),
               `Timing factor` = d$timing_factor[ix[sel]], check.names = FALSE,
               stringsAsFactors = FALSE)
  })
  detail <- dplyr::bind_rows(details)
  result$detail <- as.data.frame(detail)
  result$summary <- detail %>%
    dplyr::group_by(Division, `Reform group`, Parameter, Baseline, Reform, Change,
                    `Start date`, `Timing factor`) %>%
    dplyr::summarise(`Policy rows` = dplyr::n(), .groups = "drop") %>%
    dplyr::arrange(Division, `Reform group`, Parameter, Baseline, Reform) %>%
    as.data.frame()
  result
}

vat_import_report_dt <- function(d, detailed = FALSE) {
  if (!nrow(d)) return(datatable(data.frame(Message = "No imported policy changes for this year."),
                                 rownames = FALSE, options = list(dom = "t")))
  dt <- datatable(d, rownames = FALSE, selection = "none", escape = TRUE,
                  extensions = "Buttons", class = "stripe hover compact",
                  options = list(dom = "Bfrtip", buttons = c("copy", "csv"), pageLength = if (detailed) 15 else 10,
                                 scrollX = TRUE, autoWidth = TRUE, order = list()))
  dt <- formatRound(dt, "Timing factor", digits = 4)
  vals <- unique(d$Change)
  formatStyle(dt, "Change", color = styleEqual(vals, ifelse(startsWith(vals, "+"), "#b45309",
                                                            ifelse(startsWith(vals, "-"), "#16875b", "#536477"))), fontWeight = "600")
}

# Step3.0 Presentation helpers for all existing fiscal projection variants ----
vat_projection_variants <- c("Lower", "Middle", "Upper")
vat_fiscal_wide_view <- function(fiscal, variant) {
  d <- fiscal %>%
    dplyr::filter(Variant == variant) %>%
    dplyr::arrange(Year) %>%
    dplyr::select(Year, Baseline_VAT_Mln, Simulation_VAT_Mln, Fiscal_Impact_Reform_Mln) %>%
    tidyr::pivot_longer(-Year, names_to = "Indicator", values_to = "Amount_Mln") %>%
    dplyr::mutate(Indicator = dplyr::recode(Indicator,
                                            Baseline_VAT_Mln = "1. Baseline VAT Revenue (million LCU)",
                                            Simulation_VAT_Mln = "2. Simulation VAT Revenue (million LCU)",
                                            Fiscal_Impact_Reform_Mln = "3. Net Fiscal Impact of Reform (million LCU)")) %>%
    tidyr::pivot_wider(names_from = Year, values_from = Amount_Mln)
  d
}

# Exactly the ordering and individual weights used by vat_dist_curve_index().
# Do not silently filter the distribution sample or invent a curve for zero VAT.
vat_curve_points <- function(y, rank_by, w) {
  if (!length(y) || length(y) != length(rank_by) || length(y) != length(w) ||
      any(!is.finite(y)) || any(!is.finite(rank_by)) || any(!is.finite(w)) ||
      any(w <= 0) || !is.finite(sum(w)) || sum(w) <= 0) return(NULL)
  ord <- order(rank_by)
  ww <- w[ord] / sum(w[ord])
  yw <- y[ord] * ww
  total <- sum(yw)
  if (!is.finite(total) || total <= 0) return(NULL)
  data.frame(Population = c(0, cumsum(ww)), Share = c(0, cumsum(yw) / total))
}

vat_filename_part <- function(x) {
  nm <- tools::file_path_sans_ext(basename(as.character(x)[1L]))
  nm <- gsub("[^A-Za-z0-9_-]", "_", nm)
  if (is.na(nm) || !nzchar(nm)) nm <- "scenario"
  substr(nm, 1L, 100L)
}

# Step3.1 Scenario comparison: compact, immutable results snapshots ----
# Keep the fiscal projection and the reported distribution/PP indicators; never
# retain household microdata or rerun the engine for a comparison.
vat_comparison_metrics <- function() {
  data.frame(
    Key = c("Baseline", "Simulation", "Impact", "Revenue_pct", "Impact_gdp_pct", "Average_ETR",
            "Kakwani", "Gini_net", "RS", "PP"),
    Indicator = c("Baseline VAT revenue (million LCU)",
                  "Simulation VAT revenue (million LCU)",
                  "Net fiscal impact (million LCU)", "Revenue change (%)",
                  "Net fiscal impact (% of GDP)",
                  "Effective Tax Rate (ETR) - simulation (%)",
                  "Kakwani index - simulation", "Net expenditure Gini - simulation",
                  "Reynolds-Smolensky index - simulation",
                  "Purchasing power impact - national (%)"),
    Digits = c(1L, 1L, 1L, 2L, 2L, 3L, 4L, 4L, 6L, 3L),
    Signed = c(FALSE, FALSE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, TRUE),
    stringsAsFactors = FALSE)
}
vat_comparison_number <- function(x, digits = 1L, signed = FALSE, grouped = FALSE) {
  if (length(x) != 1L || !is.numeric(x) || !is.finite(x)) return("N/A")
  x <- round(x, digits)
  if (x == 0) x <- 0
  paste0(if (signed && x > 0) "+" else "",
         formatC(x, format = "f", digits = digits,
                 big.mark = if (grouped) "," else ""))
}
vat_comparison_snapshot <- function(runs, proj, completed, name, years) {
  # completed is the exact scenario/schedule captured at successful run time.
  fiscal <- as.data.frame(proj$fiscal_impact_summary)
  needed <- c("Year", "Variant", "Baseline_VAT_Mln", "Simulation_VAT_Mln",
              "Fiscal_Impact_Reform_Mln")
  if (!all(needed %in% names(fiscal))) stop("Fiscal projection summary is unavailable.", call. = FALSE)
  if (!all(as.character(years) %in% names(runs))) stop("A complete five-year run is required.", call. = FALSE)
  for (variant in vat_projection_variants) {
    f <- fiscal[which(fiscal$Variant == variant), needed, drop = FALSE]
    if (nrow(f) != length(years) || anyDuplicated(f$Year) || !setequal(f$Year, years))
      stop(paste("The", variant, "variant does not contain exactly one row per year."), call. = FALSE)
    if (!all(is.finite(unlist(f[, needed[3:5], drop = FALSE]))))
      stop(paste("Fiscal projection contains unavailable values for", variant), call. = FALSE)
  }
  middle <- fiscal[which(fiscal$Variant == "Middle"), needed, drop = FALSE]
  middle <- middle[match(years, middle$Year), , drop = FALSE]
  # A missing optional distribution indicator remains N/A, never zero.
  value <- function(d, field, label, column) {
    if (is.null(d) || !all(c(field, column) %in% names(d))) return(NA_real_)
    j <- which(as.character(d[[field]]) == label)
    if (length(j) != 1L) return(NA_real_)
    v <- suppressWarnings(as.numeric(d[[column]][j]))
    if (length(v) != 1L || !is.finite(v)) NA_real_ else v
  }
  annual <- dplyr::bind_rows(lapply(seq_along(years), function(i) {
    yy <- years[i]
    r <- runs[[as.character(yy)]]
    d <- r$dist$indices_summary
    pp <- r$tb$purchasing_power_table
    b <- middle$Baseline_VAT_Mln[i]
    sim <- middle$Simulation_VAT_Mln[i]
    impact <- middle$Fiscal_Impact_Reform_Mln[i]
    index <- function(label) value(d, "Index", label, "Simulation")
    data.frame(Year = yy, Baseline = b, Simulation = sim, Impact = impact,
               Revenue_pct = if (b != 0) 100 * impact / b else NA_real_,
               Average_ETR = index("Average ETR (expenditure-based, mean of household ETRs)"),
               Aggregate_ETR = index("Aggregate ETR (total VAT / total expenditure, equivalised)"),
               Kakwani = index("Kakwani (1977) progressivity index"),
               Gini_net = index("Gini - net equivalised expenditure"),
               RS = index("Reynolds-Smolensky (1977): Gini(gross) - C(net)"),
               PP = value(pp, "dec_exp", "National", "pp_impact_pct"))
  }))
  list(name = name, source = completed$source, run_at = completed$run_at,
       saved_at = Sys.time(), annual = annual, fiscal = fiscal,
       effective_tabs = completed$effective_tabs, schedule = completed$schedule)
}

# Step4 User Interface ----
# Optional header logo: embed the local image so it works outside the working directory.
vat_header_image <- function() {
  img_path <- file.path(path1, "img", "WB_pic.png")
  if (file.exists(img_path) && requireNamespace("base64enc", quietly = TRUE)) {
    img_data <- tryCatch(base64enc::dataURI(file = img_path, mime = "image/png"),
                         error = function(e) NULL)
    if (!is.null(img_data))
      return(tags$img(src = img_data, alt = "", class = "vat-header-image", height = "40px"))
  }
  tags$span(class = "vat-header-fallback", icon("chart-pie"))
}
ui <- dashboardPage(
  title = "VAT Module",
  skin = "blue",
  dashboardHeader(title = tags$div(class = "vat-header-flex", vat_header_image(),
                                   tags$span("VAT Policy Simulator", class = "vat-header-title")),
                  titleWidth = 280),
  dashboardSidebar(width = 280,
                   sidebarMenu(id = "tabs",
                               menuItem("Scenario Management", icon = icon("file-excel"), tabName = "scenario", selected = TRUE),
                               menuItem("Simulation", icon = icon("sliders"),
                                        menuSubItem("Policy Parameters", tabName = "params", icon = icon("pen-to-square"))),
                               menuItem("Revenue Impact", icon = icon("magnifying-glass-chart"),
                                        menuSubItem("Fiscal Impact", tabName = "fiscal", icon = icon("coins"))),
                               menuItem("Distribution", icon = icon("scale-balanced"),
                                        menuSubItem("Indices and Tables", tabName = "dist", icon = icon("table"))),
                               menuItem("Visualizations", icon = icon("chart-simple"),
                                        menuSubItem("Charts", tabName = "charts", icon = icon("chart-column"))),
                               menuItem("Scenario Comparison", icon = icon("table"), tabName = "comparison"),
                               menuItem("Downloads", icon = icon("download"), tabName = "downloads")),
                   br(),
                   div(style = "padding:0 15px;",
                       p(style = "color:#b8c7ce;font-size:12px;", "Synthetic illustrative data only"),
                       selectInput("view_year", "Results for year",
                                   choices = min_year:max_year, selected = min_year),
                       selectInput("projection_variant", "Fiscal projection variant",
                                   choices = vat_projection_variants, selected = "Middle"),
                       div(style = "color:#b8c7ce;font-size:12px;",
                           textOutput("results_year_status")))),
  dashboardBody(
    useShinyjs(),
    tags$head(tags$style(HTML("body,.content-wrapper,.right-side{font-family:'Segoe UI',Arial,sans-serif;background-color:#f4f7fb!important}.skin-blue .main-header .logo{background-color:#1f4e79!important;font-weight:600}.skin-blue .main-header .navbar{background-color:#2f6c99!important}.skin-blue .main-sidebar{background-color:#1e2d3b!important}.box{border-radius:10px;border-top:3px solid #3c8dbc;box-shadow:0 2px 8px rgba(0,0,0,.08);background-color:#f4f7fb!important}.box-header.with-border,.box-body{background-color:#f4f7fb!important}.control-label{font-weight:600;color:#22313f}.subtle-note{color:#6c7a89;font-size:13px}.btn-success{background-color:#2a9d8f!important;border-color:#2a9d8f!important}.btn-warning{background-color:#e9a03b!important;border-color:#e9a03b!important;color:white!important}.button-row{display:flex;gap:10px;flex-wrap:wrap;margin-top:14px}.right-button-row{display:flex;justify-content:flex-end;gap:10px;margin-top:15px}"))),
    # Keep the header and sidebar widths unchanged; logo sits left of the title.
    tags$head(tags$style(HTML("
      .skin-blue .main-header .logo .vat-header-flex {
        display:flex; align-items:center; justify-content:flex-start; gap:10px;
        height:50px; line-height:normal; white-space:nowrap; }
      .vat-header-image { height:40px; width:auto; max-width:52px;
        object-fit:contain; flex-shrink:0; }
      .vat-header-fallback { flex-shrink:0; }
      .vat-header-title { font-size:18px; font-weight:600; }
    "))),
    # Native checkbox styled as a keyboard-accessible switch; no new package required.
    tags$head(tags$style(HTML("
      .vat-bulk-switch .shiny-input-container { width:auto; margin-bottom:8px; }
      .vat-bulk-switch .checkbox label { display:inline-flex; align-items:center;
        gap:10px; padding-left:0; font-weight:600; color:#22313f; cursor:pointer; }
      .vat-bulk-switch input[type='checkbox'] { appearance:none; -webkit-appearance:none;
        position:static; margin:0; width:42px; height:23px; flex:0 0 42px;
        border:1px solid #8493a2; border-radius:14px; cursor:pointer;
        background:radial-gradient(circle at 11px 50%, #fff 0 8px, transparent 8.5px), #8493a2; }
      .vat-bulk-switch input[type='checkbox']:checked { border-color:#2f6c99;
        background:radial-gradient(circle at 29px 50%, #fff 0 8px, transparent 8.5px), #2f6c99; }
      .vat-bulk-switch input[type='checkbox']:focus-visible { outline:2px solid #1f4e79; outline-offset:3px; }
    "))),
    # Immediate browser lock; the server independently guards policy mutation and simulation.
    tags$head(tags$script(HTML(r"---(
      (function () {
        var stage = "idle";
        var lockedIds = ["run_sim", "clear_btn", "remove_btn", "add_btn",
                         "load_reform", "reset_reform", "confirm_scenario", "comparison_save"];
        var held = [];
        var messages = {
          preparing: "Preparing VAT rate changes... Please wait.",
          review: "Review and confirm or cancel the proposed changes before running the simulation.",
          applying: "Applying VAT rate changes... Please wait.",
          cancelling: "Cancelling VAT rate changes..."
        };
        function setStage(next) {
          stage = next;
          var locked = next !== "idle";
          if (locked) {
            lockedIds.forEach(function (id) {
              var el = document.getElementById(id);
              if (el && !el.disabled) { el.disabled = true; held.push(el); }
            });
          } else {
            held.forEach(function (el) { el.disabled = false; });
            held = [];
          }
          var apply = document.getElementById("bulk_apply");
          if (apply) {
            apply.setAttribute("aria-disabled", locked ? "true" : "false");
            apply.style.opacity = locked ? "0.65" : "";
          }
          var note = document.getElementById("general_rate_progress");
          if (note) {
            note.textContent = messages[next] || "";
            note.style.display = locked ? "block" : "none";
          }
        }
        function block(e) { e.preventDefault(); e.stopImmediatePropagation(); }
        document.addEventListener("click", function (e) {
          var btn = e.target.closest && e.target.closest("button");
          if (!btn) return;
          var id = btn.id;
          if (id === "bulk_apply") {
            if (stage !== "idle") { block(e); return; }
            setStage("preparing");
          } else if (stage !== "idle" && lockedIds.indexOf(id) !== -1) {
            block(e);
          } else if (id === "confirm_policy_override" || id === "general_rate_cancel") {
            if (stage === "review") {
              setStage(id === "general_rate_cancel" ? "cancelling" : "applying");
            } else if (stage !== "idle") { block(e); }
          }
        }, true);
        $(function () {
          Shiny.addCustomMessageHandler("vat_general_rate_stage", function (message) {
            setStage(message.stage);
          });
          $(document).on("shiny:disconnected", function () { setStage("idle"); });
        });
      })();
    )---"))),
    # Centered VAT simulation progress and completion overlay. No extra packages.
    tags$head(tags$style(HTML("
      #vatProgressOverlay { display:none; position:fixed; inset:0; z-index:20000;
        background:rgba(30,45,59,.35); align-items:center; justify-content:center;
        padding:16px; box-sizing:border-box; }
      #vatProgressOverlay.vat-visible { display:flex; }
      #vatProgressOverlay .vat-progress-panel { width:540px; max-width:100%;
        max-height:calc(100vh - 32px); overflow:auto; background:white; border-radius:9px;
        box-shadow:0 10px 36px rgba(0,0,0,.22); color:#22313f;
        font-family:'Segoe UI',Arial,sans-serif; }
      #vatProgressOverlay .vat-progress-running { padding:28px 30px 30px; text-align:center; }
      #vatProgressOverlay h2 { margin:0 0 14px; font-size:24px; font-weight:700; }
      #vatProgressPercent { color:#2f6c99; font-size:18px; font-weight:700; margin:0 0 12px; }
      #vatProgressText { color:#65717e; font-size:16px; min-height:44px; margin:0 0 10px; }
      #vatProgressOverlay .vat-progress-track { height:22px; border-radius:12px;
        overflow:hidden; background:#f0f1f3; }
      #vatProgressBar { width:0%; height:100%; background-color:#386b9c;
        background-image:linear-gradient(45deg,rgba(255,255,255,.13) 25%,transparent 25%,
          transparent 50%,rgba(255,255,255,.13) 50%,rgba(255,255,255,.13) 75%,transparent 75%);
        background-size:40px 40px; transition:width .25s ease;
        animation:vat-progress-stripes 1.2s linear infinite; }
      @keyframes vat-progress-stripes { from {background-position:40px 0;} to {background-position:0 0;} }
      @media (prefers-reduced-motion:reduce) { #vatProgressBar { animation:none; transition:none; } }
      #vatProgressOverlay .vat-progress-result { padding:0; font-size:15px; }
      #vatProgressOverlay .vat-result-header { padding:18px 22px; border-bottom:1px solid #e9edf0; }
      #vatProgressOverlay .vat-result-header h2 { font-size:21px; font-weight:600; margin:0; }
      #vatProgressOverlay .vat-result-body { padding:20px 22px 10px; overflow-wrap:anywhere; }
      #vatProgressOverlay .vat-result-body p { margin:0 0 12px; }
      #vatProgressOverlay .vat-result-footer { padding:12px 22px; text-align:right; border-top:1px solid #e9edf0; }
      #vatProgressOverlay [hidden] { display:none !important; }
    "))),
    tags$div(id = "vatProgressOverlay", role = "dialog", `aria-modal` = "true",
             `aria-labelledby` = "vatProgressHeading", `aria-hidden` = "true", tabindex = "-1",
             div(class = "vat-progress-panel",
                 div(id = "vatProgressRunning", class = "vat-progress-running",
                     tags$h2(id = "vatProgressHeading", "Running VAT Simulation"),
                     div(id = "vatProgressPercent", "0%"),
                     div(id = "vatProgressText", role = "status", `aria-live` = "polite", "Preparing simulation..."),
                     div(class = "vat-progress-track", role = "progressbar", id = "vatProgressTrack",
                         `aria-label` = "VAT simulation progress", `aria-valuemin` = "0", `aria-valuemax` = "100",
                         `aria-valuenow` = "0", div(id = "vatProgressBar"))),
                 div(id = "vatProgressResult", class = "vat-progress-result", hidden = "hidden",
                     div(class = "vat-result-header", tags$h2(id = "vatResultHeading", "Success")),
                     div(class = "vat-result-body",
                         p("Simulation is done! All five years are ready."),
                         p(tags$strong("Run ID: "), tags$span(id = "vatResultRunId")),
                         p(tags$strong("Total seconds: "), tags$span(id = "vatResultTotal")),
                         p(tags$strong("Annual simulation seconds: "), tags$span(id = "vatResultAnnual")),
                         p(tags$strong("Fiscal projection seconds: "), tags$span(id = "vatResultFiscal"))),
                     div(class = "vat-result-footer",
                         tags$button(id = "vatProgressDismiss", type = "button", class = "btn btn-primary", "OK"))))),
    tags$head(tags$script(HTML(r"---(
      (function () {
        var state = "idle", lastPct = 0, previousFocus = null;
        function el(id) { return document.getElementById(id); }
        function text(id, value) { el(id).textContent = String(value); }
        function progress(value, label) {
          var pct = Math.max(lastPct, Math.min(100, Math.max(0, Number(value) || 0)));
          lastPct = pct;
          text("vatProgressPercent", Math.round(pct) + "%");
          el("vatProgressBar").style.width = pct + "%";
          el("vatProgressTrack").setAttribute("aria-valuenow", Math.round(pct));
          if (label != null) text("vatProgressText", label);
        }
        function begin() {
          if (state !== "running") {
            previousFocus = document.activeElement;
            lastPct = 0;
            state = "running";
            el("vatProgressRunning").hidden = false;
            el("vatProgressResult").hidden = true;
            el("vatProgressOverlay").setAttribute("aria-labelledby", "vatProgressHeading");
            el("vatProgressOverlay").setAttribute("aria-hidden", "false");
            el("vatProgressOverlay").classList.add("vat-visible");
            progress(0, "Preparing simulation...");
            el("vatProgressOverlay").focus();
          }
        }
        function close() {
          state = "idle";
          el("vatProgressOverlay").classList.remove("vat-visible");
          el("vatProgressOverlay").setAttribute("aria-hidden", "true");
          if (previousFocus && document.contains(previousFocus) && !previousFocus.disabled) previousFocus.focus();
          previousFocus = null;
          lastPct = 0;
        }
        function success(msg) {
          begin();
          progress(100, "Simulation complete.");
          text("vatResultRunId", msg.run_id);
          text("vatResultTotal", msg.total);
          text("vatResultAnnual", msg.annual);
          text("vatResultFiscal", msg.fiscal);
          state = "success";
          el("vatProgressRunning").hidden = true;
          el("vatProgressResult").hidden = false;
          el("vatProgressOverlay").setAttribute("aria-labelledby", "vatResultHeading");
          el("vatProgressDismiss").focus();
        }
        function block(e) { e.preventDefault(); e.stopImmediatePropagation(); }
        // Window capture runs before the existing general-rate document capture.
        // Never disable the initial Shiny action button before its click is delivered.
        window.addEventListener("click", function (e) {
          var btn = e.target.closest && e.target.closest("button");
          if (state !== "idle") {
            if (state === "success" && btn && btn.id === "vatProgressDismiss") { block(e); close(); }
            else block(e);
            return;
          }
          if (btn && btn.id === "run_sim" && !btn.disabled && !e.defaultPrevented) {
            var app = window.Shiny && Shiny.shinyapp;
            if (!app || (typeof app.isConnected === "function" && !app.isConnected())) return;
            begin();
          }
        }, true);
        window.addEventListener("keydown", function (e) {
          if (state === "idle") return;
          if (state === "success" && e.key === "Escape") { block(e); close(); return; }
          if (state === "success" && (e.key === "Enter" || e.key === " ") &&
              document.activeElement === el("vatProgressDismiss")) return;
          if (e.key === "Tab" || e.key === "Enter" || e.key === " " || e.key === "Escape") block(e);
        }, true);
        $(function () {
          // Move outside the dashboard wrappers so the overlay covers the whole viewport.
          document.body.appendChild(el("vatProgressOverlay"));
          Shiny.addCustomMessageHandler("vat_simulation_progress", function (msg) {
            if (msg.stage === "hide") close();
            else if (msg.stage === "success") success(msg);
            else { begin(); progress(msg.pct, msg.text); }
          });
          $(document).on("shiny:disconnected", close);
        });
      })();
    )---"))),
    # Compact decile legend: real HTML rows, not a clipped native Plotly legend.
    # The overlay occupies no layout space and does not reposition the bars.
    tags$head(tags$style(HTML("
      #plt_rev_decile .vat-decile-legend { position:absolute; z-index:5;
        background:rgba(255,255,255,0.68); padding:2px 3px;
        pointer-events:none; max-width:100%; box-sizing:border-box; }
      #plt_rev_decile .vat-decile-legend button { display:flex; align-items:center;
        gap:4px; width:100%; height:12px; min-height:0; margin:0; padding:0;
        border:0; background:transparent; text-align:left; color:#24364a;
        font-family:Arial,sans-serif; font-size:6px; line-height:12px;
        white-space:nowrap; cursor:pointer; pointer-events:auto; }
      #plt_rev_decile .vat-decile-legend .vat-legend-swatch { display:block;
        flex:0 0 9px; width:9px; height:9px; }
      #plt_rev_decile .vat-decile-legend button[aria-pressed='false'] { opacity:.40; }
      #plt_rev_decile .vat-decile-legend button:focus-visible { outline:1px solid #1f4e79; }
    "))),
    # Policy impact overview: scoped styling for the five fiscal summary cards.
    tags$head(tags$style(HTML("
      #fiscal_overview_ui .vat-overview { margin-bottom: 4px; }
      #fiscal_overview_ui .vat-overview-heading {
        display: flex; align-items: center; justify-content: space-between;
        flex-wrap: wrap; gap: 8px; margin-bottom: 6px;
      }
      #fiscal_overview_ui .vat-overview-heading h3 {
        color: #1f4e79; font-size: 19px; font-weight: 600; margin: 0;
      }
      #fiscal_overview_ui .vat-overview-year {
        color: #1f4e79; font-weight: 600; font-size: 13px;
        background: #e5edf6; border-radius: 4px; padding: 5px 10px;
      }
      #fiscal_overview_ui .vat-overview-note {
        color: #536477; font-size: 13px; margin: 0 0 15px;
      }
      #fiscal_overview_ui .vat-kpi-grid {
        display: grid; grid-template-columns: repeat(5, minmax(0, 1fr)); gap: 14px;
      }
      #fiscal_overview_ui .vat-kpi {
        background: #ffffff; border: 1px solid #dbe3ec;
        border-top: 3px solid #1f77b4; border-radius: 8px;
        padding: 15px 14px; min-width: 0; box-shadow: 0 2px 6px rgba(0,0,0,.04);
      }
      #fiscal_overview_ui .vat-kpi-simulation { border-top-color: #ff7f0e; }
      #fiscal_overview_ui .vat-kpi-positive { border-top-color: #16875b; }
      #fiscal_overview_ui .vat-kpi-negative { border-top-color: #b45339; }
      #fiscal_overview_ui .vat-kpi-neutral { border-top-color: #8a9bad; }
      #fiscal_overview_ui .vat-kpi-label {
        display: flex; justify-content: space-between; align-items: flex-start;
        gap: 6px; color: #536477; font-size: 13px; font-weight: 600;
        min-height: 38px; line-height: 1.4;
      }
      #fiscal_overview_ui .vat-kpi-label i { color: #7c91a6; font-size: 17px; }
      #fiscal_overview_ui .vat-kpi-value {
        color: #1f4e79; font-size: 28px; font-weight: 700;
        font-variant-numeric: tabular-nums; line-height: 1.2;
        overflow-wrap: anywhere; margin: 7px 0;
      }
      #fiscal_overview_ui .vat-kpi-positive .vat-kpi-value { color: #16875b; }
      #fiscal_overview_ui .vat-kpi-negative .vat-kpi-value { color: #b45339; }
      #fiscal_overview_ui .vat-kpi-neutral .vat-kpi-value { color: #536477; }
      #fiscal_overview_ui .vat-kpi-unit { color: #6c7a89; font-size: 12px; }
      #fiscal_overview_ui .vat-overview-status {
        color: #536477; font-size: 13px; margin: 12px 0 0;
      }
      @media (max-width: 1200px) {
        #fiscal_overview_ui .vat-kpi-grid { grid-template-columns: repeat(2, minmax(0, 1fr)); }
      }
      @media (max-width: 520px) {
        #fiscal_overview_ui .vat-kpi-grid { grid-template-columns: minmax(0, 1fr); }
      }
    "))),
    # Policy schedule styling is scoped to the schedule and applied changes.
    tags$head(tags$style(HTML("
      #chg_tbl, #applied_tbl { color: #24364a; font-size: 13px; }
      #chg_tbl table.dataTable, #applied_tbl table.dataTable {
        background: #ffffff; border-bottom: 1px solid #dbe3ec;
      }
      #chg_tbl table.dataTable thead th, #applied_tbl table.dataTable thead th {
        background: #1f4e79; color: #ffffff; font-weight: 600;
        padding: 11px 12px; border-bottom: 0; vertical-align: middle;
      }
      #chg_tbl table.dataTable tbody td, #applied_tbl table.dataTable tbody td {
        padding: 10px 12px; border-top: 1px solid #e6ebf0;
        vertical-align: middle; line-height: 1.5;
      }
      #chg_tbl table.dataTable tbody tr.selected td {
        background: #dceaf7 !important;
      }
      #chg_tbl .vat-schedule-number, #applied_tbl .vat-schedule-number {
        text-align: right; white-space: nowrap; font-variant-numeric: tabular-nums;
      }
      #chg_tbl .vat-schedule-code, #applied_tbl .vat-schedule-code { white-space: nowrap; }
      #chg_tbl .vat-schedule-product, #applied_tbl .vat-schedule-product {
        min-width: 160px; white-space: normal; font-weight: 500;
      }
      #chg_tbl .dataTables_filter, #applied_tbl .dataTables_filter { margin-bottom: 10px; }
      #chg_count { color: #536477; font-size: 13px; padding-top: 8px; }
    "))),
    tags$head(tags$style(HTML("
      #import_policy_summary_ui .import-heading { color:#1f4e79; font-weight:600; margin-bottom:8px; }
      #import_policy_summary_ui .import-grid { display:grid; grid-template-columns:repeat(3,minmax(0,1fr)); gap:14px; margin:12px 0; }
      #import_policy_summary_ui .import-card { background:#fff; border:1px solid #dbe3ec; border-radius:8px; padding:12px 14px; }
      #import_policy_summary_ui .import-label { color:#536477; font-size:13px; }
      #import_policy_summary_ui .import-value { color:#1f4e79; font-size:26px; font-weight:700; font-variant-numeric:tabular-nums; }
      #import_summary_tbl table.dataTable thead th, #import_detail_tbl table.dataTable thead th { background:#1f4e79; color:#fff; font-weight:600; padding:10px 12px; }
      #import_summary_tbl table.dataTable tbody td, #import_detail_tbl table.dataTable tbody td { padding:9px 12px; vertical-align:middle; }
      @media(max-width:600px) { #import_policy_summary_ui .import-grid { grid-template-columns:1fr; } }
    "))),
    tags$head(tags$style(HTML("
      .vat-download-grid { display:grid; grid-template-columns:repeat(auto-fit,minmax(245px,1fr)); gap:16px; }
      .vat-download-card { background:#fff; border:1px solid #dbe3ec; border-top:3px solid #1f4e79; border-radius:8px; padding:18px; display:flex; flex-direction:column; gap:10px; }
      .vat-download-title { color:#1f4e79; font-weight:600; font-size:16px; }
      .vat-download-description { color:#536477; font-size:13px; flex:1; }
      .vat-download-filename { color:#536477; font-size:12px; overflow-wrap:anywhere; }
      .vat-download-card .btn { align-self:flex-start; white-space:normal; text-align:left; }
      .vat-download-card .btn.disabled { pointer-events:none; opacity:.5; }
    "))),
    # Distribution table styling is scoped to indices_tbl only.
    tags$head(tags$style(HTML("
      #indices_tbl { color: #24364a; font-size: 13px; }
      #indices_tbl table.dataTable {
        width: 100% !important; background: #ffffff;
        border-collapse: separate; border-spacing: 0;
        border-bottom: 1px solid #dbe3ec;
      }
      #indices_tbl table.dataTable thead th {
        background: #1f4e79; color: #ffffff; font-weight: 600;
        padding: 12px 14px; border-bottom: 0; vertical-align: middle;
      }
      #indices_tbl table.dataTable tbody td {
        background: #ffffff; padding: 11px 14px;
        border-top: 1px solid #e6ebf0; vertical-align: middle;
        white-space: normal; line-height: 1.5;
      }
      #indices_tbl table.dataTable tbody tr:hover td {
        background: #f5f9fd;
      }
      #indices_tbl table.dataTable tbody tr.dtrg-group td,
      #indices_tbl table.dataTable tbody tr.dtrg-group th,
      #indices_tbl table.dataTable tbody tr.group td,
      #indices_tbl table.dataTable tbody tr.group th {
        background: #e5edf6 !important; color: #1f4e79;
        font-weight: 700; font-size: 13px; text-align: left;
        padding: 10px 14px; border-top: 2px solid #c8d8e8;
        border-bottom: 1px solid #d3e0ec;
      }
      #indices_tbl .index-name { font-weight: 500; }
      #indices_tbl td.index-number {
        text-align: right; white-space: nowrap !important;
        font-variant-numeric: tabular-nums;
      }
      #indices_tbl td.index-simulation { color: #1f4e79; font-weight: 600; }
      #indices_tbl td.index-change { font-weight: 600; color: #64748b; }
      #indices_tbl td.index-change.index-change-neutral { color: #64748b; }
      #indices_tbl td.index-change.index-change-favorable { color: #16875b; }
      #indices_tbl td.index-change.index-change-adverse { color: #b45339; }
      #indices_tbl td.index-interpretation { color: #536477; font-size: 13px; }
      #indices_tbl .dataTables_filter { margin-bottom: 10px; }
      #indices_tbl .dt-buttons { margin-bottom: 10px; }
      #indices_tbl .dt-button {
        background: #ffffff; color: #1f4e79;
        border: 1px solid #c8d8e8; border-radius: 4px;
      }
    "))),
    # Scoped comparison styling; do not change the existing tables or charts.
    tags$head(tags$style(HTML("
      .comparison-status { background:#e5edf6; color:#1f4e79; padding:12px;
        border-radius:5px; margin-bottom:12px; }
      #comparison_library_content { margin-bottom:16px; }
      #comparison_library_content .comparison-status { margin-bottom:0; }
      .comparison-grid { display:grid; grid-template-columns:repeat(auto-fit,minmax(210px,1fr)); gap:14px; }
      .comparison-card { background:#fff; border:1px solid #dbe3ec; border-top:3px solid #1f77b4;
        border-radius:8px; padding:15px; min-width:0; overflow-wrap:anywhere; }
      .comparison-card-name { color:#1f4e79; font-size:15px; font-weight:600; }
      .comparison-card-value { font-size:26px; font-weight:700; font-variant-numeric:tabular-nums; margin:8px 0; }
      .comparison-card-unit { color:#536477; font-size:12px; }
      #comparison_tbl table.dataTable thead th, #comparison_library_tbl table.dataTable thead th {
        background:#1f4e79; color:white; font-weight:600; padding:11px 12px; }
      #comparison_tbl table.dataTable tbody td, #comparison_library_tbl table.dataTable tbody td {
        background:#fff; border-top:1px solid #e6ebf0; padding:10px 12px; }
      #comparison_tbl td.compare-number { text-align:right; font-variant-numeric:tabular-nums; white-space:nowrap; }
      #comparison_tbl td.compare-impact { font-weight:600; }
      #comparison_tbl .dt-buttons { margin-bottom:10px; }
      #comparison_tbl .dt-button { background:white; color:#1f4e79; border:1px solid #c8d8e8; border-radius:4px; }
    "))),
    tabItems(
      tabItem(tabName = "scenario",
              fluidRow(box(width = 12, title = tags$span(icon("file-excel"), " VAT Reform Scenario"), status = "primary",
                           p(class = "subtle-note", paste("Permanent baseline:", basename(year_rates_file), "(never overwritten)")),
                           fluidRow(column(6, fileInput("reform_upload", "Import VAT reform workbook (.xlsx)",
                                                        accept = ".xlsx", multiple = FALSE)),
                                    column(6, br(), div(class = "button-row",
                                                        actionButton("load_reform", "Load reform workbook", icon = icon("upload"), class = "btn-primary"),
                                                        actionButton("reset_reform", "Reset to baseline", icon = icon("undo"), class = "btn-default")))),
                           p(class = "subtle-note", "Use the same five annual VAT_RATES worksheets and unchanged baseline rates. Loading or resetting a scenario clears additional manual changes after confirmation. VAT_RATES_MASTER is not used."),
                           uiOutput("scenario_info"))),
              fluidRow(box(width = 12, title = tags$span(icon("download"), " Export Active Reform Scenario"), status = "primary",
                           p(class = "subtle-note", "Save the complete active policy scenario, including imported VAT rates and any additional manual changes, for later reimport or sharing."),
                           downloadButton("dl_active_scenario", "Export active reform workbook (Excel)"),
                           p(class = "subtle-note", "Exports all five effective annual policy tabs. Does not require a simulation run; the exported file is validated for reimport."))),
              p(class = "subtle-note", "To modify policy rates or calculate results, go to Simulation > Policy Parameters. Click Run Simulation there to calculate results.")),
      tabItem(tabName = "params",
              fluidRow(box(width = 12, title = tags$span(icon("sliders"), " General VAT Rate Changes"), status = "primary",
                           div(class = "vat-bulk-switch",
                               checkboxInput("bulk_mode", "Enable general VAT rate changes", value = FALSE)),
                           conditionalPanel(condition = "input.bulk_mode === false",
                                            p(class = "subtle-note", "Individual COICOP editing is active. Enable general VAT rate changes to replace matching rates. Switching modes retains the policy change schedule.")),
                           conditionalPanel(condition = "input.bulk_mode === true",
                                            p(class = "subtle-note", "General VAT rate editing is active. Individual COICOP editing is temporarily hidden. Turn off general VAT rate changes to add individual exceptions."),
                                            p(class = "subtle-note", "Replace all matching current simulation rates in one operation. Rates are matched in the selected start year, including imported and manual changes already in force; both rules use the same original snapshot."),
                                            fluidRow(
                                              column(3, selectInput("bulk_year", "Effective from year", choices = min_year:max_year, selected = 2027)),
                                              column(4, checkboxInput("bulk_pref", "Change preferential VAT rate", value = TRUE),
                                                     fluidRow(column(6, numericInput("bulk_old_pref", "Current VAT rate (%)", value = 8, min = 0, max = 100, step = .01)),
                                                              column(6, numericInput("bulk_new_pref", "New VAT rate (%)", value = 10, min = 0, max = 100, step = .01)))),
                                              column(5, checkboxInput("bulk_std", "Change standard VAT rate", value = TRUE),
                                                     fluidRow(column(6, numericInput("bulk_old_std", "Current VAT rate (%)", value = 20, min = 0, max = 100, step = .01)),
                                                              column(6, numericInput("bulk_new_std", "New VAT rate (%)", value = 22, min = 0, max = 100, step = .01))))),
                                            checkboxInput("bulk_special", "Include energy and special VAT rates", value = TRUE),
                                            conditionalPanel(condition = "input.bulk_special === true",
                                                             p(class = "subtle-note", "When enabled, general VAT rate changes also apply to matching supported energy and above-threshold VAT rates. Consumption thresholds remain unchanged. Unsupported physical utility records remain excluded.")),
                                            p(class = "subtle-note", "New measures start on 1 January; edits to active imported measures retain their timing. Overrides apply from the selected year until a later manual change."),
                                            actionButton("bulk_apply", "Apply General VAT Rate Changes", icon = icon("check"), class = "btn-primary"),
                                            div(id = "general_rate_progress", role = "status", `aria-live` = "polite",
                                                style = "display:none;margin-top:10px;color:#1f4e79;font-weight:600;")))),
              conditionalPanel(condition = "input.bulk_mode === false",
                               fluidRow(box(width = 12, title = tags$span(icon("sliders"), " Simulation Settings"), status = "primary",
                                            p(class = "subtle-note", "Only VAT rates and thresholds can be scheduled here. Energy, fiscal projection and distribution assumptions are fixed by the model workbooks. Run Simulation always calculates 2025-2029. Use Results for year in the sidebar to inspect annual results. Distribution results use synthetic 2025 HBS data."),
                                            fluidRow(
                                              column(4,
                                                     selectInput("effective_from", "Effective from year",
                                                                 choices = min_year:max_year, selected = min_year),
                                                     selectInput("div_sel", "COICOP division", choices = division_choices),
                                                     uiOutput("class_ui"), uiOutput("item_ui")),
                                              column(5, uiOutput("bau_info"), uiOutput("fields_ui")),
                                              column(3, br(),
                                                     p(class = "subtle-note", "VAT rates are entered as percentages (e.g. 20 means 20%). Thresholds retain their original quantity units. Changes stay active from the effective year onward until replaced. Edits to active imported reforms preserve their original timing. New measures start on 1 January (first-year fiscal timing 11/12 with the existing one-month collection lag). Use Excel for other dates."),
                                                     div(class = "button-row",
                                                         actionButton("add_btn", "Add to Table", icon = icon("plus"), class = "btn-success")))),
                                            hr(),
                                            p(class = "subtle-note", "All items of the selected class. The selected policy row is highlighted. Manual overrides are identified below; repeated codes with different types can be separate policy records."),
                                            DTOutput("sub_tbl")))),
              fluidRow(box(width = 12, title = tags$span(icon("table"), " Additional Policy Change Schedule"), status = "primary",
                           p(class = "subtle-note", "Each VAT override starts in its effective year and remains active until replaced. Only one value per actual policy row, parameter and effective year is allowed. Conflicting replacements require confirmation. Previous is the value shown when the entry was added or replaced. Rate changes are in percentage points (pp); thresholds retain their original units."),
                           div(class = "button-row",
                               actionButton("clear_btn", "Clear Table", icon = icon("eraser"), class = "btn-warning"),
                               actionButton("remove_btn", "Remove selected rows", icon = icon("trash"), class = "btn-default")),
                           DTOutput("chg_tbl"),
                           textOutput("chg_count"),
                           div(class = "right-button-row",
                               actionButton("open_comparison", "Save / Compare Results", icon = icon("table"), class = "btn-default"),
                               actionButton("run_sim", "Run Simulation", icon = icon("play"), class = "btn-success")),
                           br(), verbatimTextOutput("status_txt")))),
      tabItem(tabName = "fiscal",
              fluidRow(box(width = 12, status = "primary",
                           uiOutput("fiscal_overview_ui"))),
              fluidRow(box(width = 12, title = "Imported VAT Reform - Policy Summary", status = "primary",
                           uiOutput("import_policy_summary_ui"),
                           DTOutput("import_summary_tbl"),
                           checkboxInput("show_import_details", "Show individual imported policy changes", value = FALSE),
                           conditionalPanel(condition = "input.show_import_details", DTOutput("import_detail_tbl")))),
              fluidRow(box(width = 12, title = "Additional manual changes applied in this run", DTOutput("applied_tbl"))),
              fluidRow(box(width = 12, title = "Total VAT Revenue & Net Fiscal Impact by Year (million LCU)",
                           textOutput("fiscal_variant_note"),
                           p(class = "subtle-note", "Summary of Baseline VAT, Simulation VAT, and net annual reform yield for all forecast years."),
                           DTOutput("fiscal_impact_wide_tbl"))),
              fluidRow(box(width = 12, title = "VAT by COICOP division - selected year",
                           p(class = "subtle-note", "HBS-level VAT calculations before fiscal scaling, timing and price adjustments; independent of the projection variant."),
                           p(class = "subtle-note", "Note: A.04 is modelled as one flat row. Its baseline VAT covers gas only. VAT on solid fuels, liquid fuels, wood, and the 20% hot water and central heating expenses is not yet included, so the A.04 baseline VAT is a lower bound."),
                           DTOutput("fiscal_div")))),
      tabItem(tabName = "dist",
              fluidRow(box(width = 12, title = "Distributional indices (selected year)",
                           p(class = "subtle-note", style = "margin-bottom:8px;",
                             tags$span(style = "color:#16875b;font-weight:600;", "Green: favourable"), " | ",
                             tags$span(style = "color:#b45339;font-weight:600;", "Red: adverse"), " | ",
                             tags$span(style = "color:#64748b;font-weight:600;", "Grey: no change / unavailable"),
                             " \u2014 distributional and household tax burden perspective; not an overall fiscal assessment."),
                           DTOutput("indices_tbl"))),
              fluidRow(box(width = 12, title = "Lorenz and VAT concentration curves", status = "primary",
                           p(class = "subtle-note", "Ranked by gross equivalised expenditure; individual population weights and the same household sample as the distributional indices. VAT curves are omitted if their total is zero or unavailable."),
                           div(style = "width:100%; max-width:720px; margin:0 auto;",
                               plotlyOutput("plt_lorenz", width = "100%", height = "690px"))))),
      tabItem(tabName = "charts",
              fluidRow(
                box(width = 6, height = 480, title = "Estimated VAT revenue: Baseline vs Simulation, 2025-2029 (million LCU)",
                    plotlyOutput("plt_rev_forecast", height = "410px")),
                box(width = 6, height = 480, title = "VAT revenue by COICOP division: Baseline vs Simulation (million LCU)",
                    plotlyOutput("plt_rev_div", height = "410px"))),
              fluidRow(
                box(width = 6, height = 480, title = "VAT revenue by decile: Baseline vs Simulation (million LCU)",
                    plotlyOutput("plt_rev_decile", height = "410px")),
                box(width = 6, height = 480, title = "Effective Tax Rate (ETR) by decile: Baseline vs Simulation (%)",
                    plotlyOutput("plt_etr", height = "410px"))),
              fluidRow(
                box(width = 6, height = 480, title = "Poverty indices (%)",
                    plotlyOutput("plt_fgt", height = "410px")),
                box(width = 6, height = 480, title = "Change in VAT burden by expenditure decile (percentage points)",
                    plotlyOutput("plt_etr_diff", height = "410px")))),
      tabItem(tabName = "comparison",
              fluidRow(box(width = 12, title = "Save Scenario Results", status = "primary",
                           uiOutput("comparison_current_status"),
                           fluidRow(column(7, textInput("comparison_name", "Scenario name", value = "", width = "100%")),
                                    column(5, br(), actionButton("comparison_save", "Save scenario results", icon = icon("save"), class = "btn-success"))),
                           p(class = "subtle-note", "Save a completed five-year simulation before importing or editing another reform. Saved scenarios stay available in this session only, including after Reset to baseline. They are not saved to disk."))),
              fluidRow(box(width = 12, title = "Saved Scenarios", status = "primary",
                           uiOutput("comparison_library_content"),
                           fluidRow(column(8, selectizeInput("comparison_selected", "Scenarios to compare", choices = NULL,
                                                             multiple = TRUE, width = "100%")),
                                    column(4, br(), actionButton("comparison_remove", "Remove selected saved scenarios", icon = icon("trash"), class = "btn-default"))),
                           p(class = "subtle-note", "Select one or more saved scenarios. Removing them does not modify the active reform or its results."))),
              fluidRow(box(width = 12, title = "VAT Reform - Scenario Comparison", status = "primary",
                           uiOutput("comparison_cards"),
                           p(class = "subtle-note", "Fiscal results use the selected projection variant, nominal prices. Household indicators use the synthetic 2025 HBS and the annual scenario's VAT rules, not the fiscal projection timing adjustments. National purchasing power is household-weighted; the ETR and inequality indices use the engine's equivalised population-weighted distribution."),
                           DTOutput("comparison_tbl"))),
              fluidRow(box(width = 12, title = "Annual Net Fiscal Impact by Scenario (million LCU)", status = "primary",
                           textOutput("comparison_variant_note"),
                           div(style = "width:100%; max-width:720px; margin:0 auto;",
                               plotlyOutput("comparison_plot", width = "100%", height = "540px"))))),
      tabItem(tabName = "downloads",
              box(width = 12, title = "Excel outputs",
                  p(class = "subtle-note", "ETR uses the selected results year. Fiscal projections cover all five years; the additional policy schedule contains all manual changes. Complete scenario workbooks are available under Scenario Management."),
                  uiOutput("downloads_status"),
                  div(class = "vat-download-grid",
                      div(class = "vat-download-card",
                          div(class = "vat-download-title", icon("file-excel"), " VAT incidence and ETR"),
                          div(class = "vat-download-description", "Household incidence, effective tax rates, purchasing power and fiscal tables for the selected year."),
                          div(class = "vat-download-filename", textOutput("dl_etr_name")),
                          downloadButton("dl_etr", "Download ETR workbook", class = "btn-primary")),
                      div(class = "vat-download-card",
                          div(class = "vat-download-title", icon("file-excel"), " Fiscal projections"),
                          div(class = "vat-download-description", "Five-year projections for all variants. The first summary sheet follows the selected variant."),
                          div(class = "vat-download-filename", textOutput("dl_proj_name")),
                          downloadButton("dl_proj", "Download fiscal workbook", class = "btn-primary")),
                      div(class = "vat-download-card",
                          div(class = "vat-download-title", icon("file-excel"), " Additional policy changes"),
                          div(class = "vat-download-description", "Current manual overrides only, in the original schedule format. Complete reform workbooks remain in Scenario Management."),
                          div(class = "vat-download-filename", textOutput("dl_chg_name")),
                          downloadButton("dl_chg", "Download policy schedule", class = "btn-primary"))))))))

# Step5 Server ----
server <- function(input, output, session) {
  rv <- reactiveValues(chg = empty_changes(), results = list(), applied = list(), proj = NULL,
                       scenario_tabs = baseline_tabs, scenario_name = "Baseline", scenario_version = 0L,
                       pending_scenario = NULL, pending_override = NULL, completed_run = NULL,
                       status = "Baseline ready. Import a reform or run the simulation.")
  output$status_txt <- renderText(rv$status)
  general_rate_busy <- reactiveVal(FALSE)
  general_rate_stage <- function(stage) {
    general_rate_busy(stage != "idle")
    session$sendCustomMessage("vat_general_rate_stage", list(stage = stage))
  }
  # Session-local registry: independent of the currently active policy inputs.
  saved_scenarios <- reactiveVal(list())
  comparison_next_id <- reactiveVal(0L)
  pending_comparison_remove <- reactiveVal(character())
  
  invalidate_results <- function(message) {
    rv$results <- list()
    rv$applied <- list()
    rv$proj <- NULL
    rv$completed_run <- NULL
    rv$status <- message
  }
  observeEvent(list(rv$chg, rv$scenario_version), {
    invalidate_results("Scenario or policy schedule changed. Run the simulation again.")
  }, ignoreInit = TRUE)
  
  output$scenario_info <- renderUI({
    tabs <- rv$scenario_tabs
    changed <- vapply(names(tabs), function(yy) as.integer(sum(vat_scenario_changed(tabs[[yy]], baseline_tabs[[yy]]))), integer(1))
    div(style = "background:#e5edf6;padding:12px;border-radius:5px;color:#1f4e79;",
        tags$strong(paste("Active scenario:", rv$scenario_name)), br(),
        tags$span(paste(length(tabs), "validated annual tabs | Changed policy rows by year:",
                        paste(paste0(names(changed), ": ", changed), collapse = " | "))), br(),
        tags$small("Counts exclude additional manual changes. Run Simulation to refresh results."))
  })
  activate_scenario <- function(tabs, name) {
    rv$scenario_tabs <- tabs
    rv$scenario_name <- name
    rv$chg <- empty_changes()
    rv$scenario_version <- rv$scenario_version + 1L
    rv$pending_scenario <- NULL
    rv$pending_override <- NULL
    invalidate_results(paste(name, "loaded. Run the simulation."))
    showNotification(paste("Active scenario:", name), type = "message")
  }
  request_scenario <- function(tabs, name) {
    if (nrow(rv$chg)) {
      rv$pending_scenario <- list(tabs = tabs, name = name)
      showModal(modalDialog(title = "Replace active scenario?",
                            paste("Load", name, "and clear the current additional policy schedule?"),
                            footer = tagList(modalButton("Cancel"), actionButton("confirm_scenario", "Replace scenario", class = "btn-primary")),
                            easyClose = FALSE))
    } else activate_scenario(tabs, name)
  }
  observeEvent(input$confirm_scenario, {
    req(!isTRUE(general_rate_busy()))
    p <- rv$pending_scenario
    req(!is.null(p))
    removeModal()
    activate_scenario(p$tabs, p$name)
  })
  observeEvent(input$load_reform, {
    req(!isTRUE(general_rate_busy()))
    if (is.null(input$reform_upload)) {
      showNotification("Select an Excel reform workbook first.", type = "warning")
      return()
    }
    rv$pending_scenario <- NULL
    tryCatch({
      if (tolower(tools::file_ext(input$reform_upload$name)) != "xlsx") stop("Select an .xlsx workbook", call. = FALSE)
      tabs <- vat_read_scenario_workbook(input$reform_upload$datapath, min_year:max_year, baseline_tabs)
      request_scenario(tabs, basename(input$reform_upload$name))
    }, error = function(err) {
      showModal(modalDialog(title = "Reform workbook rejected", conditionMessage(err),
                            "The active scenario and its results have not been changed.", easyClose = TRUE))
    })
  })
  observeEvent(input$reset_reform, {
    req(!isTRUE(general_rate_busy()))
    rv$pending_scenario <- NULL
    request_scenario(baseline_tabs, "Baseline")
  })
  
  # Step5.1 Parameter selection ----
  class_choices <- reactive({
    req(input$div_sel)
    cl <- sort(unique(vat_editor_ref$cls4[vat_editor_ref$div2 == input$div_sel]))
    stats::setNames(cl, vapply(cl, class_label, character(1)))
  })
  output$class_ui <- renderUI({
    req(input$div_sel)
    selectInput("class_sel", "COICOP class", choices = class_choices())
  })
  output$item_ui <- renderUI({
    req(input$div_sel, input$class_sel, input$class_sel %in% unname(class_choices()))
    d <- vat_editor_ref[vat_editor_ref$div2 == input$div_sel & vat_editor_ref$cls4 == input$class_sel, , drop = FALSE]
    req(nrow(d) > 0)
    selectInput("vat_item", "COICOP item",
                choices = stats::setNames(d$row_key, paste0(d$code_chr, " - ", short_txt(d$label, 80))))
  })
  
  # Rates in force for the effective year (cached year tab + active schedule changes)
  vat_view <- reactive({
    yr <- suppressWarnings(as.integer(input$effective_from))
    req(length(yr) == 1L, !is.na(yr), yr >= min_year, yr <= max_year)
    v  <- vat_editor_ref
    raw <- apply_vat_overrides(rv$scenario_tabs[[as.character(yr)]], resolve_changes(rv$chg, yr))
    yt <- ensure_type(as.data.frame(vat_scenario_rates(raw)$vat_excel))
    yt$key <- paste(yt$type, as.character(yt$coicop_code), sep = "|")
    v$key  <- paste(v$type, as.character(v$coicop_code), sep = "|")
    idx <- match(v$key, yt$key)
    ok  <- !is.na(idx)
    for (f in c("vat_rate", vat_schedule_fields)) {
      if (f %in% names(yt)) v[[f]][ok] <- yt[[f]][idx[ok]]
    }
    v
  })
  sub_df <- reactive({
    req(input$div_sel, input$class_sel, input$class_sel %in% unname(class_choices()))
    v <- vat_view()
    v[v$div2 == input$div_sel & v$cls4 == input$class_sel, , drop = FALSE]
  })
  output$sub_tbl <- renderDT({
    d <- sub_df()
    yr <- as.integer(input$effective_from)
    active <- resolve_changes(rv$chg, yr)
    targets <- vapply(d$row_key, vat_schedule_target, character(1), USE.NAMES = FALSE)
    active_targets <- vapply(active$Item, vat_schedule_target, character(1), USE.NAMES = FALSE)
    source <- vapply(targets, function(k) {
      y <- unique(active$Effective_From[active_targets == k])
      if (!length(y)) "Workbook" else paste0("Manual: ", paste(sort(y), collapse = ", "))
    }, character(1))
    show <- data.frame(Code = d$code_chr, Name = d$label,
                       "Baseline rate (%)" = vat_display_pct(d$vat_rate),
                       "Simulation rate (%)" = vat_display_pct(d$vat_rate_reform),
                       Threshold = d$reform_threshold,
                       "Rate above threshold (%)" = vat_display_pct(d$vat_rate_reform_above_threshold),
                       "Record type" = d$type, "Policy source" = source,
                       .row_key = d$row_key, check.names = FALSE)
    dt <- datatable(show, rownames = FALSE, selection = "none",
                    options = list(dom = "t", paging = FALSE, scrollX = TRUE,
                                   columnDefs = list(list(targets = ncol(show)-1L, visible = FALSE, searchable = FALSE))))
    cs <- if (is.null(input$vat_item)) "" else input$vat_item
    if (nzchar(cs) && cs %in% show$.row_key)
      dt <- formatStyle(dt, ".row_key", target = "row", fontWeight = styleEqual(cs, "bold"),
                        backgroundColor = styleEqual(cs, "#fff3cd"))
    dt
  })
  cur_item <- reactive({
    d <- sub_df(); req(input$vat_item)
    r <- d[d$row_key == input$vat_item, , drop = FALSE]
    validate(need(nrow(r) == 1L, "Selected policy record is missing or ambiguous."))
    r
  })
  output$bau_info <- renderUI({
    b <- cur_item()
    p(class = "subtle-note", paste0(b$code_chr, " - ", b$label,
                                    " | Year: ", input$effective_from,
                                    " | Baseline rate: ", vat_display_pct(b$vat_rate),
                                    " | Current simulation rate: ", vat_display_pct(b$vat_rate_reform)))
  })
  output$fields_ui <- renderUI({
    b <- cur_item()
    has_thr <- !is.na(b$reform_threshold)
    tagList(
      numericInput("f_rate", if (has_thr) "Simulation VAT rate up to threshold (%)" else "Simulation VAT rate (%)",
                   value = 100 * b$vat_rate_reform, min = 0, max = 100, step = .01),
      if (has_thr) fluidRow(
        column(6, numericInput("f_thr", "Threshold", value = b$reform_threshold, min = 0)),
        column(6, numericInput("f_above", "Rate above threshold (%)", value = 100 * b$vat_rate_reform_above_threshold, min = 0, max = 100, step = .01))))
  })
  
  # Step5.2 Policy change schedule ----
  # Validate candidate schedules atomically before modifying reactive state.
  # This checks all five years, including same-row timing conflicts with imports.
  commit_schedule <- function(candidate, message) {
    tryCatch({
      vat_validate_schedule(candidate)
      vat_effective_scenario_tabs(rv$scenario_tabs, baseline_tabs, candidate, min_year:max_year)
      rv$chg <- candidate
      showNotification(message, type = "message")
    }, error = function(err) {
      showModal(modalDialog(title = "Policy change rejected", conditionMessage(err),
                            "The existing schedule and results have not been changed.", easyClose = TRUE))
    })
  }
  # Bulk changes use the same pending confirmation and commit path as individual changes.
  observeEvent(input$bulk_apply, {
    if (isTRUE(general_rate_busy())) return()
    if (!isTRUE(input$bulk_mode)) { general_rate_stage("idle"); return() }
    general_rate_stage("preparing")
    rv$pending_override <- NULL
    awaiting_confirmation <- FALSE
    tryCatch({
      yr <- suppressWarnings(as.integer(input$bulk_year))
      rules <- vat_bulk_rules(input$bulk_pref, input$bulk_old_pref, input$bulk_new_pref,
                              input$bulk_std, input$bulk_old_std, input$bulk_new_std)
      plan <- vat_bulk_plan(rv$scenario_tabs, baseline_tabs, rv$chg, yr, rules, input$bulk_special)
      counts <- plan$counts
      detail <- lapply(seq_len(nrow(counts)), function(i) {
        tags$li(paste0(counts$Rule[i], ": ", vat_display_pct(counts$From[i]), " -> ",
                       vat_display_pct(counts$To[i]), " | ", counts$Policy_rows[i], " policy row(s), ",
                       counts$Main_rates[i], " main rate(s), ", counts$Above_threshold_rates[i],
                       " above-threshold rate(s)",
                       if (counts$Excluded_matching_fields[i]) paste0("; ", counts$Excluded_matching_fields[i], " matching field(s) excluded by scope") else ""))
      })
      if (!nrow(plan$new)) {
        showModal(modalDialog(title = "No matching VAT rates", tags$ul(detail),
                              p("No changes were made. Check the current rates, selected year and special-rate option."), easyClose = TRUE))
        return()
      }
      msg <- paste0("General VAT changes applied: ", nrow(plan$new) - plan$replaced, " new and ",
                    plan$replaced, " replaced scheduled parameter(s) across ", plan$rows, " policy row(s).")
      rv$pending_override <- list(candidate = plan$candidate, original = rv$chg,
                                  version = rv$scenario_version, message = msg, bulk_mode = TRUE)
      showModal(modalDialog(title = "Confirm General VAT Rate Changes", size = "l",
                            p(paste0("Overrides apply from ", yr, " to ", max_year, ", unless replaced by a later manual change. New measures start on 1 January; active imported measures retain their timing.")),
                            tags$ul(detail),
                            p(paste(nrow(plan$new), "rate field(s) across", plan$rows, "distinct policy rows will be scheduled.")),
                            p(paste(nrow(plan$new) - plan$replaced, "new schedule entries;", plan$replaced, "same-year entries will be replaced.")),
                            if (plan$prior) p(paste("Earlier manual changes on", plan$prior, "schedule entries are superseded from the selected year (earlier years are retained).")),
                            if (plan$imported) p(paste("Warning:", plan$imported, "matched policy row(s) have imported reform scope in the selected year. Active imported measures retain their timing; incompatible later reforms are rejected.")),
                            if (nrow(plan$future)) p(paste("Warning:", nrow(plan$future), "later manual changes remain in force from their effective years:",
                                                           paste(sort(unique(plan$future$Effective_From)), collapse = ", "))),
                            if (length(plan$future_workbook)) p(paste("Warning: matched annual workbook rate fields also change in",
                                                                      paste(names(plan$future_workbook), collapse = ", "), ". General rate overrides take precedence unless superseded by a later manual change.")),
                            p("The permanent baseline is not modified. Changes will appear in the Additional Policy Change Schedule. Run Simulation to refresh the results."),
                            footer = tagList(actionButton("general_rate_cancel", "Cancel", class = "btn-default"),
                                             actionButton("confirm_policy_override", "Confirm changes", class = "btn-primary")),
                            easyClose = FALSE))
      general_rate_stage("review")
      awaiting_confirmation <- TRUE
    }, error = function(err) {
      showModal(modalDialog(title = "General VAT change rejected", conditionMessage(err),
                            "The existing schedule and results have not been changed.", easyClose = TRUE))
    }, finally = {
      if (!awaiting_confirmation) {
        rv$pending_override <- NULL
        general_rate_stage("idle")
      }
    })
  }, priority = 100)
  observeEvent(input$general_rate_cancel, {
    if (!isTRUE(general_rate_busy())) return()
    tryCatch({
      rv$pending_override <- NULL
      removeModal()
    }, finally = general_rate_stage("idle"))
  })
  observeEvent(input$add_btn, {
    req(!isTRUE(general_rate_busy()))
    req(identical(input$bulk_mode, FALSE))
    rv$pending_override <- NULL
    yr <- as.integer(input$effective_from)
    req(!is.na(yr), yr >= min_year, yr <= max_year)
    req(input$class_sel, input$vat_item)
    b <- cur_item()
    # Validate user-facing percentages before converting them to model decimals.
    valid_number <- function(x, upper = Inf) {
      is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 0 && x <= upper
    }
    if (!valid_number(input$f_rate, 100)) {
      showNotification("Enter a VAT rate between 0 and 100%.", type = "error")
      return()
    }
    fields <- list(vat_rate_reform = input$f_rate / 100)
    if (!is.na(b$reform_threshold)) {
      if (!valid_number(input$f_thr) || !valid_number(input$f_above, 100)) {
        showNotification("Enter a non-negative threshold and an above-threshold VAT rate between 0 and 100%.", type = "error")
        return()
      }
      fields$reform_threshold <- input$f_thr
      fields$vat_rate_reform_above_threshold <- input$f_above / 100
    } else if (b$type == "utilities" && as.character(b$coicop_code) %in% c("1", "7") &&
               !is.na(b$vat_rate_reform_above_threshold)) {
      # A flat physical utility can store the same rate twice. Keep both
      # explicit rates equal rather than creating an invalid threshold rule.
      fields$vat_rate_reform_above_threshold <- input$f_rate / 100
    }
    # An unchanged value is not a new reform. Preserve existing entries as-is.
    new <- list()
    for (f in names(fields)) {
      v <- fields[[f]]
      if (same_val(b[[f]], v)) next
      new[[length(new) + 1L]] <- data.frame(
        Effective_From = yr, Item = b$row_key, Field = f,
        Baseline_Value = ch(b[[f]]), Reform_Value = ch(v),
        Description = b$label, stringsAsFactors = FALSE)
    }
    if (!length(new)) {
      showNotification("No new change: these values already apply in the selected year.", type = "warning")
      return()
    }
    new <- dplyr::bind_rows(new)
    old <- rv$chg
    tryCatch({
      vat_validate_schedule(old)
      vat_validate_schedule(new)
      ko <- vat_schedule_key(old)
      kn <- vat_schedule_key(new)
      conflict <- match(kn, ko)
      replaced <- !is.na(conflict)
      # Keep original row keys for existing entries, including aliases.
      if (any(replaced)) new$Item[replaced] <- old$Item[conflict[replaced]]
      out <- dplyr::bind_rows(old[!ko %in% kn, , drop = FALSE], new)
      out <- out[order(out$Effective_From, out$Item, out$Field), , drop = FALSE]
      rownames(out) <- NULL
      vat_validate_schedule(out)
      # Later scheduled changes are intentional and are not overwritten.
      future <- old[old$Effective_From > yr & vat_schedule_key(old, FALSE) %in%
                      vat_schedule_key(new, FALSE), , drop = FALSE]
      msg <- paste0(sum(!replaced), " new and ", sum(replaced), " replaced scheduled parameter(s).")
      if (any(replaced) || nrow(future)) {
        rv$pending_override <- list(candidate = out, original = old,
                                    version = rv$scenario_version, message = msg, bulk_mode = FALSE)
        labels <- c(vat_rate_reform = "VAT rate", reform_threshold = "Threshold",
                    vat_rate_reform_above_threshold = "Above-threshold VAT rate")
        fmt <- function(x, f) if (f == "reform_threshold") vat_display_number(x) else vat_display_pct(x)
        detail <- lapply(which(replaced), function(i) {
          j <- conflict[i]; f <- new$Field[i]
          tags$li(paste0(new$Description[i], " | ", yr, " | ", labels[[f]], ": ",
                         fmt(old$Reform_Value[j], f), " -> ", fmt(new$Reform_Value[i], f)))
        })
        showModal(modalDialog(title = if (any(replaced)) "Replace existing policy change?" else "Later changes already scheduled",
                              if (any(replaced)) tagList(p("A different value is already scheduled for the same policy record, parameter and effective year."),
                                                         tags$ul(detail), p("Confirm to replace the existing value, not add a duplicate.")),
                              if (nrow(future)) p(paste("Later changes remain in force from their own effective years:",
                                                        paste(sort(unique(future$Effective_From)), collapse = ", "))),
                              p("Cancel to keep the existing schedule unchanged."),
                              footer = tagList(modalButton("Cancel"), actionButton("confirm_policy_override", "Confirm changes", class = "btn-primary")),
                              easyClose = FALSE))
      } else commit_schedule(out, msg)
    }, error = function(err) {
      showModal(modalDialog(title = "Policy change rejected", conditionMessage(err),
                            "The existing schedule and results have not been changed.", easyClose = TRUE))
    })
  })
  observeEvent(input$confirm_policy_override, {
    general_confirmation <- isTRUE(general_rate_busy())
    if (general_confirmation) general_rate_stage("applying")
    tryCatch({
      pending <- rv$pending_override
      rv$pending_override <- NULL
      removeModal()
      if (is.null(pending)) return()
      if (!identical(pending$bulk_mode, input$bulk_mode)) {
        showNotification("The policy editing mode has changed. Please submit the policy change again.", type = "warning")
        return()
      }
      if (!identical(pending$original, rv$chg) || !identical(pending$version, rv$scenario_version)) {
        showNotification("The schedule or scenario has changed. Please submit the policy change again.", type = "warning")
        return()
      }
      commit_schedule(pending$candidate, pending$message)
    }, finally = {
      if (general_confirmation) general_rate_stage("idle")
    })
  })
  observeEvent(input$clear_btn, {
    req(!isTRUE(general_rate_busy()))
    rv$pending_override <- NULL; rv$chg <- empty_changes()
  })
  observeEvent(input$remove_btn, {
    req(!isTRUE(general_rate_busy()))
    sel <- input$chg_tbl_rows_selected
    req(length(sel) > 0)
    rv$pending_override <- NULL
    # Removing an override can expose an earlier incompatible timing rule.
    commit_schedule(rv$chg[-sel, , drop = FALSE], "Selected policy changes removed.")
  })
  output$chg_tbl <- renderDT({
    vat_schedule_dt(rv$chg, selection = "multiple")
  })
  output$chg_count <- renderText({
    d <- rv$chg
    paste0(nrow(d), " scheduled change(s) | ", length(unique(d$Item)), " affected item(s)")
  })
  
  # Step5.3 Run all years with the engine ----
  observeEvent(input$run_sim, {
    if (isTRUE(general_rate_busy())) {
      session$sendCustomMessage("vat_simulation_progress", list(stage = "hide"))
      return()
    }
    # Neither year selector limits the simulation horizon.
    t0 <- Sys.time()
    elapsed0 <- proc.time()[["elapsed"]]
    elapsed_since <- function(start) unname(proc.time()[["elapsed"]] - start)
    annual_seconds <- 0
    fiscal_seconds <- 0
    completed <- FALSE
    progress <- function(pct, text) {
      session$sendCustomMessage("vat_simulation_progress", list(stage = "progress", pct = pct, text = text))
    }
    progress(0, "Preparing simulation...")
    # A failed rerun cannot be saved as a successful new scenario.
    rv$completed_run <- NULL
    tryCatch(withCallingHandlers({
      years <- seq.int(min_year, max_year)
      annual <- vector("list", length(years))
      nonenergy_parts <- stats::setNames(vector("list", length(years)), as.character(years))
      runs <- list()
      active_by_year <- list()
      
      # Fixed distribution assumptions, read once per run (not per year).
      dp <- vat_read_dist_params(ref_file)
      if (anyNA(unlist(dp)) || !all(is.finite(unlist(dp))))
        stop("Invalid distribution parameters", call. = FALSE)
      
      # Validate every effective year before executing any simulations.
      effective_tabs <- vat_effective_scenario_tabs(rv$scenario_tabs, baseline_tabs, rv$chg, years)
      start_year <- vat_scenario_first_year(effective_tabs)
      annual_start <- proc.time()[["elapsed"]]
      for (i in seq_along(years)) {
        yy <- years[i]
        active <- resolve_changes(rv$chg, yy)
        r_y <- vat_scenario_rates(effective_tabs[[as.character(yy)]])
        
        progress(5 + 80 * (i - 1) / length(years),
                 paste("Simulating", yy, "- VAT liabilities and distributional effects..."))
        # Fixed energy assumptions on both sides; only scenario VAT rules vary.
        s <- vat_simulate_year(yy, ep_sim = ep_base_law, ep_base = ep_base_law,
                               dist_params = dp, rates = r_y, vat_excel = r_y$vat_excel,
                               first_reform_year = start_year, scenario_energy = TRUE,
                               long_base = long_base, final_2025 = final_2025,
                               energy_spend = energy_spend, ref_file = ref_file)
        
        nonenergy_parts[[as.character(yy)]] <- vat_scenario_nonenergy_parts(
          effective_tabs[[as.character(yy)]], yy, s$long, start_year, long_base, final_2025)
        
        fd <- as.data.frame(s$tb$fiscal_by_division)
        if (!"Year" %in% names(fd)) fd <- dplyr::mutate(fd, Year = yy, .before = 1)
        annual[[i]] <- fd
        runs[[as.character(yy)]] <- s
        active_by_year[[as.character(yy)]] <- active
        progress(5 + 80 * i / length(years), paste(yy, "completed."))
      }
      
      annual_seconds <- elapsed_since(annual_start)
      progress(85, paste("Preparing fiscal projections", min_year, "to", max_year, "..."))
      fiscal_start <- proc.time()[["elapsed"]]
      proj <- vat_project_fiscal(dplyr::bind_rows(annual),
                                 ref_file = ref_file,
                                 year_rates_file = year_rates_file,
                                 price_basis = "nominal",
                                 projection_params_by_year = NULL,
                                 verbose = FALSE, scenario_year_tabs = effective_tabs,
                                 scenario_nonenergy_parts = nonenergy_parts)
      fiscal_seconds <- elapsed_since(fiscal_start)
      progress(96, "Finalizing simulation results...")
      
      rv$results <- runs
      rv$applied <- active_by_year
      rv$proj <- proj
      rv$completed_run <- list(source = rv$scenario_name, run_at = Sys.time(),
                               effective_tabs = effective_tabs, schedule = rv$chg)
      updateTextInput(session, "comparison_name",
                      value = tools::file_path_sans_ext(basename(rv$scenario_name)))
      # Keep the sidebar year selection independent of policy editing and reruns.
      rv$status <- paste0("Scenario: ", rv$scenario_name, ". All years ", min_year, " to ", max_year, " complete in ",
                          round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1),
                          " sec. Use Results for year in the sidebar to inspect annual results.")
      fmt_seconds <- function(x) formatC(x, format = "f", digits = 2)
      session$sendCustomMessage("vat_simulation_progress", list(
        stage = "success",
        run_id = paste0(format(t0, "%Y%m%d_%H%M%OS3"), "_", input$run_sim),
        total = fmt_seconds(elapsed_since(elapsed0)),
        annual = fmt_seconds(annual_seconds), fiscal = fmt_seconds(fiscal_seconds)))
      completed <- TRUE
    }, warning = function(w) {
      # Known diagnostics for the illustrative dataset only: keep all other
      # warnings and errors visible. The engine and its checks are unchanged.
      msg <- conditionMessage(w)
      known_mapping <- grepl(
        "^[0-9]+ rows have no baseline VAT rate in year [0-9]{4}$", msg)
      known_band_gap <- startsWith(msg, "Band spending differs from ec_annual by ") &&
        endsWith(msg, "Band tables cover the mapped expenditure rows only.")
      if (known_mapping || known_band_gap)
        invokeRestart("muffleWarning")
    }), error = function(err) {
      rv$status <- paste("Simulation failed:", conditionMessage(err))
      showModal(modalDialog(title = "Simulation error", conditionMessage(err), easyClose = TRUE))
    }, finally = {
      if (!completed) session$sendCustomMessage("vat_simulation_progress", list(stage = "hide"))
    })
  })
  
  # Step5.3.1 Save and compare completed scenarios (session only) ----
  observeEvent(input$open_comparison, {
    updateTabItems(session, "tabs", selected = "comparison")
  })
  comparison_ready <- reactive({
    !is.null(rv$completed_run) && !is.null(rv$proj) &&
      all(as.character(min_year:max_year) %in% names(rv$results))
  })
  output$comparison_current_status <- renderUI({
    if (!comparison_ready()) return(div(class = "comparison-status",
                                        tags$strong(paste("Active scenario:", rv$scenario_name)), br(),
                                        "Run Simulation successfully before saving a scenario."))
    div(class = "comparison-status", tags$strong(paste("Completed run:", rv$completed_run$source)), br(),
        paste("All five years ready |", nrow(rv$completed_run$schedule), "manual schedule entries |",
              format(rv$completed_run$run_at, "%Y-%m-%d %H:%M:%S")))
  })
  refresh_comparison_choices <- function(lib, selected) {
    ids <- if (length(lib)) names(lib) else character(0)
    labels <- vapply(lib, function(x) x$name, character(1))
    updateSelectizeInput(session, "comparison_selected", choices = stats::setNames(ids, labels),
                         selected = as.character(intersect(selected, ids)), server = FALSE)
  }
  observeEvent(input$comparison_save, {
    req(!isTRUE(general_rate_busy()))
    if (!comparison_ready()) {
      showNotification("Run Simulation successfully before saving results.", type = "warning")
      return()
    }
    nm <- trimws(if (is.null(input$comparison_name)) "" else input$comparison_name)
    if (!nzchar(nm) || nchar(nm) > 100L || grepl("[[:cntrl:]]", nm)) {
      showNotification("Enter a scenario name of 1-100 characters, without line breaks.", type = "warning")
      return()
    }
    lib <- saved_scenarios()
    if (any(tolower(vapply(lib, function(x) x$name, character(1))) == tolower(nm))) {
      showNotification("A saved scenario already has that name. Choose a different name.", type = "warning")
      return()
    }
    tryCatch({
      snap <- vat_comparison_snapshot(rv$results, rv$proj, rv$completed_run, nm, min_year:max_year)
      i <- comparison_next_id() + 1L
      id <- paste0("scenario_", i)
      snap$number <- i
      lib[[id]] <- snap
      comparison_next_id(i)
      saved_scenarios(lib)
      refresh_comparison_choices(lib, c(input$comparison_selected, id))
      showNotification(paste("Saved scenario:", nm), type = "message")
    }, error = function(err) {
      showNotification(paste("Cannot save results:", conditionMessage(err)), type = "error", duration = NULL)
    })
  })
  observeEvent(input$comparison_remove, {
    ids <- intersect(input$comparison_selected, names(saved_scenarios()))
    if (!length(ids)) {
      showNotification("Select saved scenarios to remove first.", type = "warning")
      return()
    }
    pending_comparison_remove(ids)
    showModal(modalDialog(title = "Remove saved scenarios?",
                          paste("Remove", length(ids), "saved scenario(s) from this session? Active policy inputs and results will not change."),
                          footer = tagList(modalButton("Cancel"),
                                           actionButton("comparison_confirm_remove", "Remove saved scenarios", class = "btn-danger")),
                          easyClose = FALSE))
  })
  observeEvent(input$comparison_confirm_remove, {
    ids <- pending_comparison_remove()
    lib <- saved_scenarios()
    keep <- setdiff(names(lib), ids)
    lib <- lib[keep]
    saved_scenarios(lib)
    refresh_comparison_choices(lib, setdiff(input$comparison_selected, ids))
    pending_comparison_remove(character())
    removeModal()
    showNotification("Selected saved scenarios removed.", type = "message")
  })
  # Render the empty-state message in normal document flow, not inside a
  # zero-height DT validation container. Mount the table only when populated.
  output$comparison_library_content <- renderUI({
    if (!length(saved_scenarios()))
      return(div(class = "comparison-status", "No scenarios saved yet."))
    DTOutput("comparison_library_tbl")
  })
  output$comparison_library_tbl <- renderDT({
    lib <- saved_scenarios()
    req(length(lib) > 0L)
    d <- dplyr::bind_rows(lapply(lib, function(x) data.frame(
      Scenario = x$name, `Source workbook` = x$source,
      `Manual schedule entries` = nrow(x$schedule),
      `Run completed` = format(x$run_at, "%Y-%m-%d %H:%M:%S"),
      `Saved at` = format(x$saved_at, "%Y-%m-%d %H:%M:%S"),
      check.names = FALSE)))
    datatable(d, rownames = FALSE, selection = "none", escape = TRUE,
              options = list(dom = "ft", paging = FALSE, scrollX = TRUE, ordering = FALSE))
  })
  comparison_chosen <- reactive({
    lib <- saved_scenarios()
    lib[intersect(input$comparison_selected, names(lib))]
  })
  comparison_year <- reactive({
    yy <- suppressWarnings(as.integer(input$view_year))
    req(length(yy) == 1L, !is.na(yy), yy %in% min_year:max_year)
    yy
  })
  selected_variant <- reactive({
    v <- input$projection_variant
    if (length(v) != 1L || !v %in% vat_projection_variants) "Middle" else v
  })
  # Snapshots already retain all fiscal variants. Household measures are invariant
  # to the fiscal projection variant, so only the four fiscal fields are replaced.
  comparison_annual <- function(x, variant) {
    d <- x$annual
    f <- x$fiscal[which(x$fiscal$Variant == variant), , drop = FALSE]
    f <- f[match(d$Year, f$Year), , drop = FALSE]
    d$Baseline <- f$Baseline_VAT_Mln
    d$Simulation <- f$Simulation_VAT_Mln
    d$Impact <- f$Fiscal_Impact_Reform_Mln
    d$Revenue_pct <- ifelse(is.finite(d$Baseline) & d$Baseline != 0,
                            100 * d$Impact / d$Baseline, NA_real_)
    d
  }
  comparison_row <- function(x, yy) {
    d <- comparison_annual(x, selected_variant())
    r <- d[match(yy, d$Year), , drop = FALSE]
    # Same annual nominal GDP denominator and units as the fiscal overview card.
    gdp_mln <- nominal_gdp_mln(yy)
    r$Impact_gdp_pct <- if (is.finite(r$Impact[1]) && is.finite(gdp_mln) && gdp_mln > 0)
      100 * (r$Impact[1] / gdp_mln) else NA_real_
    r
  }
  output$fiscal_variant_note <- renderText(paste(selected_variant(), "variant | Nominal prices"))
  output$comparison_variant_note <- renderText(paste("All five years;", selected_variant(), "variant, nominal prices."))
  comparison_colors <- c("#4169E1", "#E67E22", "#16875B", "#8E44AD", "#008C95", "#C0392B", "#7F8C8D", "#A0522D")
  output$comparison_cards <- renderUI({
    lib <- comparison_chosen()
    yy <- comparison_year()
    if (!length(lib)) return(div(class = "comparison-status", "Save a completed run and select scenarios to compare."))
    div(tags$h4(paste("Results for", yy, "-", selected_variant(), "variant"), style = "color:#1f4e79;font-weight:600;"),
        div(class = "comparison-grid", lapply(lib, function(x) {
          d <- comparison_row(x, yy)
          v <- d$Impact[1]
          shade <- if (!is.finite(v) || v == 0) "#536477" else if (v > 0) "#16875b" else "#b45339"
          div(class = "comparison-card", style = paste0("border-top-color:", comparison_colors[(x$number - 1L) %% length(comparison_colors) + 1L]),
              div(class = "comparison-card-name", x$name),
              div(class = "comparison-card-unit", x$source),
              div(class = "comparison-card-value", style = paste0("color:", shade),
                  vat_comparison_number(v, 1L, TRUE, TRUE)),
              div(class = "comparison-card-unit", "Net fiscal impact (million LCU)"),
              div(class = "comparison-card-unit", paste("Revenue change:",
                                                        if (is.finite(d$Revenue_pct[1])) paste0(vat_comparison_number(d$Revenue_pct[1], 2L, TRUE), "%") else "N/A")))
        })))
  })
  output$comparison_tbl <- renderDT({
    lib <- comparison_chosen()
    validate(need(length(lib) > 0L, "Select saved scenarios to compare."))
    yy <- comparison_year()
    m <- vat_comparison_metrics()
    d <- data.frame(Indicator = m$Indicator, stringsAsFactors = FALSE)
    # Prefix user labels so even a scenario named 'Indicator' cannot collide.
    for (x in lib) {
      r <- comparison_row(x, yy)
      d[[paste0("Scenario: ", x$name)]] <- vapply(seq_len(nrow(m)), function(i)
        vat_comparison_number(r[[m$Key[i]]][1], m$Digits[i], m$Signed[i]), character(1))
    }
    datatable(d, rownames = FALSE, selection = "none", escape = TRUE, extensions = "Buttons",
              options = list(dom = "Bt", buttons = list("copy", list(extend = "csv", filename = paste0("VAT_Scenario_Comparison_", yy, "_", selected_variant()))),
                             paging = FALSE, ordering = FALSE, scrollX = TRUE,
                             columnDefs = list(list(targets = seq_len(ncol(d) - 1L), className = "compare-number"))))
  }, server = FALSE)
  output$comparison_plot <- renderPlotly({
    lib <- comparison_chosen()
    validate(need(length(lib) > 0L, "Select saved scenarios to compare."))
    p <- plotly::plot_ly()
    for (x in lib) {
      p <- plotly::add_bars(p, data = comparison_annual(x, selected_variant()), x = ~as.character(Year), y = ~Impact,
                            name = as.character(htmltools::htmlEscape(x$name)),
                            text = ~format(round(Impact, 1), nsmall = 1, trim = TRUE, scientific = FALSE),
                            textposition = "outside", cliponaxis = FALSE,
                            textfont = list(size = 10),
                            marker = list(color = comparison_colors[(x$number - 1L) %% length(comparison_colors) + 1L]),
                            hovertemplate = "%{x}: %{y:,.1f} million LCU<extra>%{fullData.name}</extra>")
    }
    plotly::layout(p, autosize = TRUE, barmode = "group",
                   xaxis = list(title = "", type = "category", tickangle = 0,
                                tickfont = list(size = 11), automargin = TRUE,
                                categoryorder = "array", categoryarray = as.character(min_year:max_year)),
                   yaxis = list(title = "Net fiscal impact (million LCU)", zeroline = TRUE,
                                zerolinewidth = 2, zerolinecolor = "#8795a5", automargin = TRUE),
                   legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.15,
                                 yanchor = "top", font = list(size = 10)),
                   margin = list(l = 80, r = 25, t = 35, b = 150),
                   annotations = list(list(x = 0, y = -0.35, xref = "paper", yref = "paper", xanchor = "left",
                                           text = "Source: Synthetic illustrative model data", showarrow = FALSE,
                                           font = list(size = 10, color = "#6c7a89"))))
  })
  
  # Step5.4 Results access ----
  # The sidebar selector is always available, and retains its value across runs.
  # Changing it only changes displayed results; it never runs the engine.
  output$results_year_status <- renderText({
    if (!length(rv$results)) return(paste("Scenario:", rv$scenario_name, "| No results yet. Run Simulation first."))
    req(input$view_year, input$view_year %in% names(rv$results))
    paste0("Scenario: ", rv$scenario_name, " | Displaying ", input$view_year, "; additional scheduled changes: ",
           nrow(rv$applied[[input$view_year]]))
  })
  cur_res <- reactive({ req(input$view_year); s <- rv$results[[input$view_year]]; req(s); s })
  get_res <- function(n) {
    s <- cur_res()
    for (part in list(s$tb, s$en, s$dist, rv$proj)) {
      if (!is.null(part) && !is.null(part[[n]])) return(part[[n]])
    }
    NULL
  }
  
  # Step5.4.1 Policy impact overview (selected variant and results year) ----
  # Optional nominal GDP input: growth_inputs in the configured reference workbook.
  # GDP is in billion LCU; projected VAT revenue is in million LCU.
  # Missing, duplicate or invalid GDP values must never prevent a simulation.
  nominal_gdp_mln <- function(yr) {
    g <- vat_prepared$data$growth_inputs
    if (!is.data.frame(g) || !all(c("year", "gdp_nominal_bil_lcu") %in% names(g)))
      return(NA_real_)
    years <- suppressWarnings(as.numeric(as.character(g$year)))
    ix <- which(is.finite(years) & years == yr)
    if (length(ix) != 1L) return(NA_real_)
    val <- suppressWarnings(as.numeric(as.character(g$gdp_nominal_bil_lcu[ix]))) * 1000
    if (length(val) != 1L || !is.finite(val) || val <= 0) return(NA_real_)
    val
  }
  # Read the same projected national totals as the fiscal impact table.
  # This is presentation only: the annual simulation and projection are unchanged.
  fiscal_overview <- reactive({
    yr <- suppressWarnings(as.integer(input$view_year))
    if (length(yr) != 1L || is.na(yr) || !yr %in% min_year:max_year) return(NULL)
    if (is.null(rv$proj) || !as.character(yr) %in% names(rv$results)) return(NULL)
    x <- rv$proj$fiscal_impact_summary
    need <- c("Year", "Variant", "Baseline_VAT_Mln", "Simulation_VAT_Mln",
              "Fiscal_Impact_Reform_Mln")
    if (is.null(x) || !all(need %in% names(x))) return(NULL)
    x <- as.data.frame(x)
    d <- x[which(x$Year == yr & x$Variant == selected_variant()), , drop = FALSE]
    if (nrow(d) != 1L) return(NULL)
    baseline <- d$Baseline_VAT_Mln[1]
    simulation <- d$Simulation_VAT_Mln[1]
    impact <- d$Fiscal_Impact_Reform_Mln[1]
    if (!all(is.finite(c(baseline, simulation, impact)))) return(NULL)
    # Percentage change is relative to baseline; undefined if baseline is zero.
    change_pct <- if (baseline != 0) 100 * impact / baseline else NA_real_
    gdp_mln <- nominal_gdp_mln(yr)
    impact_gdp_pct <- if (is.finite(gdp_mln) && gdp_mln > 0) 100 * (impact / gdp_mln) else NA_real_
    list(baseline = baseline, simulation = simulation,
         impact = impact, change_pct = change_pct, impact_gdp_pct = impact_gdp_pct)
  })
  
  output$fiscal_overview_ui <- renderUI({
    yr <- input$view_year
    if (is.null(yr) || length(yr) != 1L || !yr %in% as.character(min_year:max_year))
      yr <- as.character(min_year)
    v <- fiscal_overview()
    if (is.null(v)) v <- list(baseline = NA_real_, simulation = NA_real_,
                              impact = NA_real_, change_pct = NA_real_, impact_gdp_pct = NA_real_)
    fmt <- function(x, digits = 1, signed = FALSE, suffix = "") {
      if (!is.finite(x)) return("N/A")
      # Avoid displaying signed zero after rounding for presentation.
      x <- round(x, digits)
      if (x == 0) x <- 0
      paste0(if (signed && x > 0) "+" else "",
             formatC(x, format = "f", digits = digits, big.mark = ","), suffix)
    }
    direction <- function(x, digits = 1) {
      if (!is.finite(x) || round(x, digits) == 0) return("neutral")
      if (x > 0) "positive" else "negative"
    }
    kpi <- function(label, value, unit, icon_name, style = "") {
      div(class = paste("vat-kpi", style),
          div(class = "vat-kpi-label", tags$span(label), icon(icon_name)),
          div(class = "vat-kpi-value", value),
          div(class = "vat-kpi-unit", unit))
    }
    div(class = "vat-overview",
        div(class = "vat-overview-heading",
            tags$h3("VAT Reform - Impact Overview"),
            tags$span(class = "vat-overview-year", paste("Results for", yr))),
        p(class = "vat-overview-note",
          paste("Projected annual VAT revenue |", selected_variant(), "variant | Nominal prices | Synthetic illustrative data")),
        div(class = "vat-kpi-grid",
            kpi("Baseline VAT revenue", fmt(v$baseline), "Million LCU", "landmark"),
            kpi("Simulation VAT revenue", fmt(v$simulation), "Million LCU", "chart-column",
                "vat-kpi-simulation"),
            kpi("Net fiscal impact", fmt(v$impact, signed = TRUE), "Million LCU", "coins",
                paste0("vat-kpi-", direction(v$impact))),
            kpi("Revenue change", fmt(v$change_pct, digits = 2, signed = TRUE, suffix = "%"),
                "Relative to baseline", "percent", paste0("vat-kpi-", direction(v$change_pct, 2))),
            kpi("Net fiscal impact (% of GDP)", fmt(v$impact_gdp_pct, digits = 2, signed = TRUE, suffix = "%"),
                if (is.finite(nominal_gdp_mln(as.integer(yr)))) "Relative to nominal GDP" else "Nominal GDP not available",
                "percent", paste0("vat-kpi-", direction(v$impact_gdp_pct, 2)))),
        if (is.null(rv$proj) || !length(rv$results))
          p(class = "vat-overview-status", "Run Simulation to generate current fiscal results.")
        else if (!is.finite(v$baseline))
          p(class = "vat-overview-status", "Fiscal projection results are unavailable for this year.")
        else if (v$baseline == 0)
          p(class = "vat-overview-status", "Percentage change is undefined because baseline revenue is zero."))
  })
  
  # Imported-only report: never confuse workbook changes with manual overrides
  # or with measured fiscal effects. Require current results for the chosen year.
  imported_policy_report <- reactive({
    yr <- input$view_year
    if (is.null(yr) || !yr %in% names(rv$results)) return(NULL)
    vat_import_policy_report(rv$scenario_tabs[[yr]], baseline_tabs[[yr]])
  })
  output$import_policy_summary_ui <- renderUI({
    r <- imported_policy_report()
    if (is.null(r)) return(p(class = "subtle-note", "Run Simulation to display the imported policy measures for the selected results year."))
    card <- function(label, value) div(class = "import-card",
                                       div(class = "import-label", label), div(class = "import-value", format(value, big.mark = ",", trim = TRUE)))
    div(div(class = "import-heading", icon("file-excel"), " ", rv$scenario_name,
            " | Results for ", input$view_year),
        div(class = "import-grid", card("Changed imported policy rows", r$rows),
            card("Base VAT rate reductions", r$reductions),
            card("Base VAT rate increases", r$increases)),
        p(class = "subtle-note", "Compared with the permanent annual baseline workbook, before manual overrides. Counts are policy rows, not households. The rate cards exclude threshold and above-threshold changes. Blank threshold values are shown as a dash; summary rows group identical policy changes, not expenditure-weighted rates."))
  })
  output$import_summary_tbl <- renderDT({
    r <- imported_policy_report(); req(!is.null(r))
    vat_import_report_dt(r$summary)
  }, server = FALSE)
  output$import_detail_tbl <- renderDT({
    r <- imported_policy_report(); req(!is.null(r))
    vat_import_report_dt(r$detail, detailed = TRUE)
  }, server = FALSE)
  
  
  # Step5.5 Tables ----
  output$applied_tbl <- renderDT({
    req(input$view_year, input$view_year %in% names(rv$results))
    a <- rv$applied[[input$view_year]]
    if (is.null(a) || !nrow(a))
      return(datatable(data.frame(Message = "No scheduled overrides active; year-tab rates still apply"),
                       rownames = FALSE, options = list(dom = "t")))
    vat_schedule_dt(a, export = TRUE)
  })
  output$fiscal_impact_wide_tbl <- renderDT({
    x <- get_res("fiscal_impact_summary"); req(x)
    d <- vat_fiscal_wide_view(x, selected_variant())
    datatable(as.data.frame(d), rownames = FALSE, extensions = "Buttons",
              options = list(dom = "Bt", buttons = list("copy", list(extend = "csv",
                                                                     filename = paste0("Fiscal_Impact_", vat_filename_part(rv$scenario_name), "_", selected_variant()))),
                             paging = FALSE, ordering = FALSE))
  })
  output$fiscal_impact_summary_tbl <- renderDT({
    x <- get_res("fiscal_impact_summary"); req(x)
    datatable(as.data.frame(x), rownames = FALSE,
              options = list(pageLength = 15, scrollX = TRUE, dom = "Bfrtip", buttons = c("copy", "csv")))
  })
  show_obj <- function(name) renderDT({
    x <- get_res(name); req(x)
    d <- as.data.frame(x)
    names(d) <- gsub("_BU", "_Baseline", names(d), fixed = TRUE)
    dt_simple(d)
  })
  output$fiscal_div <- renderDT({
    x <- get_res("fiscal_by_division"); req(x)
    div_clean_map <- c(
      "A.01" = "01 - Food & non-alcoholic beverages", "A.02" = "02 - Alcoholic beverages & tobacco",
      "A.03" = "03 - Clothing and footwear", "A.04" = "04 - Housing, water, electricity & gas",
      "A.04.ELEC" = "04 - Electricity", "A.04.GAS" = "04 - Gas",
      "A.05" = "05 - Furnishings & household equipment", "A.06" = "06 - Health",
      "A.07" = "07 - Transport", "A.08" = "08 - Information & communication",
      "A.09" = "09 - Recreation, sport & culture", "A.10" = "10 - Education",
      "A.11" = "11 - Restaurants and hotels", "A.12" = "12 - Insurance & financial services",
      "A.13" = "13 - Personal care & miscellaneous")
    xd <- as.data.frame(x)
    grp_cols <- intersect("Year", names(xd))
    a04_sub <- xd[startsWith(as.character(xd$coicop_cat), "A.04") & xd$coicop_cat != "A.04", , drop = FALSE]
    if (nrow(a04_sub) > 0) {
      a04_own <- xd[xd$coicop_cat == "A.04", , drop = FALSE]
      a04_all <- dplyr::bind_rows(a04_own, a04_sub) %>%
        mutate(across(c(total_expenditure_mln, total_vat_baseline_mln, total_vat_sim_mln), ~ tidyr::replace_na(as.numeric(.x), 0)))
      a04_tot <- a04_all %>%
        group_by(across(all_of(grp_cols))) %>%
        summarise(total_expenditure_mln = sum(total_expenditure_mln),
                  total_vat_baseline_mln = sum(total_vat_baseline_mln),
                  total_vat_sim_mln = sum(total_vat_sim_mln), .groups = "drop") %>%
        mutate(coicop_cat = "A.04",
               vat_change_mln = total_vat_sim_mln - total_vat_baseline_mln,
               avg_eff_rate_pct = ifelse(total_expenditure_mln > 0, 100 * total_vat_baseline_mln / total_expenditure_mln, NA_real_))
      keep_cols <- intersect(names(xd), names(a04_tot))
      xd <- dplyr::bind_rows(xd[xd$coicop_cat != "A.04", , drop = FALSE], a04_tot[, keep_cols, drop = FALSE])
      xd <- xd[order(match(xd$coicop_cat, c("A.01","A.02","A.03","A.04","A.04.ELEC","A.04.GAS","A.05","A.06","A.07","A.08","A.09","A.10","A.11","A.12","A.13"))), , drop = FALSE]
    }
    d <- xd %>%
      mutate(Division_Name = ifelse(coicop_cat %in% names(div_clean_map), div_clean_map[coicop_cat], coicop_cat),
             .after = coicop_cat) %>%
      rename(Code = coicop_cat, Division = Division_Name,
             Total_Expenditure_Mln = total_expenditure_mln, Baseline_VAT_Mln = total_vat_baseline_mln,
             Simulation_VAT_Mln = total_vat_sim_mln, VAT_Change_Mln = vat_change_mln,
             Avg_Effective_Rate_Pct = avg_eff_rate_pct) %>%
      select(-Avg_Effective_Rate_Pct)
    dt_simple(d)
  })
  # Distribution indices: convert engine section markers to real DT row groups.
  # This is a display-only transformation; the engine object and Excel export
  # retain their original data, labels, and numerical precision.
  output$indices_tbl <- renderDT({
    x <- get_res("indices_summary"); req(x)
    d <- as.data.frame(x)
    required <- c("Index", "Baseline", "Simulation", "Interpretation")
    validate(need(all(required %in% names(d)),
                  "Distributional indices are not available in the expected format."))
    d <- d[, required, drop = FALSE]
    idx <- trimws(as.character(d$Index))
    is_section <- !is.na(idx) & grepl("^---.*---$", idx)
    section_labels <- c(
      "GINI COEFFICIENTS" = "Gini coefficients",
      "CONCENTRATION COEFFICIENTS" = "Concentration coefficients",
      "PROGRESSIVITY AND REDISTRIBUTION" = "Progressivity and redistribution",
      "AVERAGE TAX RATE" = "Average tax rate",
      "DECOMPOSITION CHECK: RS = K * t/(1-t)" = "Decomposition check: RS = K * t/(1-t)"
    )
    # Fill the current section down to its indicators, keeping engine row order.
    section <- character(nrow(d))
    current_section <- "Distributional indices"
    for (i in seq_len(nrow(d))) {
      if (is_section[i]) {
        key <- trimws(sub("---$", "", sub("^---", "", idx[i])))
        current_section <- if (key %in% names(section_labels)) {
          unname(section_labels[key])
        } else {
          key
        }
      }
      section[i] <- current_section
    }
    d$Section <- section
    # Hide decomposition diagnostics, net-expenditure concentration and aggregate
    # ETR from Shiny (including Copy/CSV). Keep all engine/Excel results intact.
    # Display the population-weighted mean ETR, as used by both decile charts.
    show_row <- !is_section & !startsWith(d$Section, "Decomposition check:") &
      !(idx %in% c("Concentration index - net expenditure",
                   "Aggregate ETR (total VAT / total expenditure, equivalised)"))
    d <- d[show_row, c("Section", required), drop = FALSE]
    d$Index <- as.character(d$Index)
    d$Index[d$Index == "Average ETR (expenditure-based, mean of household ETRs)"] <-
      "Effective Tax Rate (ETR) (%)"
    rownames(d) <- NULL
    
    # Change is Simulation minus Baseline, at the precision of the engine's
    # reported indices. ETR values are already percentages, so their difference
    # is in percentage points (no further multiplication by 100).
    is_etr <- d$Section == "Average tax rate"
    is_rs <- startsWith(as.character(d$Index), "Reynolds-Smolensky")
    is_rerank <- startsWith(as.character(d$Index), "Reranking:")
    digits <- ifelse(is_etr, 3L, ifelse(is_rs | is_rerank, 6L, 4L))
    delta <- mapply(function(a, b, k) {
      if (!is.finite(a) || !is.finite(b)) return(NA_real_)
      round(b - a, digits = k)
    }, d$Baseline, d$Simulation, digits, USE.NAMES = FALSE)
    d$Change <- vapply(seq_along(delta), function(i) {
      v <- delta[i]
      if (!is.finite(v)) return("NA")
      if (v == 0) v <- 0 # avoid a displayed negative zero
      paste0(if (v > 0) "+" else "",
             formatC(v, format = "f", digits = digits[i]),
             if (is_etr[i]) " pp" else "")
    }, character(1))
    
    # Indicator-specific direction from the distributional and household tax
    # burden perspective. With fixed gross ranks and gross Gini, higher VAT
    # concentration implies higher progressivity. Higher ETR is a higher burden,
    # not necessarily an adverse fiscal policy outcome.
    is_gini <- d$Section == "Gini coefficients"
    is_kakwani <- startsWith(as.character(d$Index), "Kakwani (1977)")
    is_conc_vat <- as.character(d$Index) == "Concentration index - VAT burden"
    lower_better <- is_gini | is_rerank | is_etr
    higher_better <- is_kakwani | is_rs | is_conc_vat
    d$Change_Style <- rep("index-change-neutral", nrow(d))
    favorable <- is.finite(delta) & ((lower_better & delta < 0) |
                                       (higher_better & delta > 0))
    adverse <- is.finite(delta) & ((lower_better & delta > 0) |
                                     (higher_better & delta < 0))
    d$Change_Style[favorable] <- "index-change-favorable"
    d$Change_Style[adverse] <- "index-change-adverse"
    d <- d[, c("Section", "Index", "Baseline", "Simulation", "Change",
               "Interpretation", "Change_Style"), drop = FALSE]
    
    # RowGroup generates full-width headers rather than fake indicator rows.
    # Export Section and Change, but not the internal styling field.
    export_cols <- list(columns = 0:5)
    datatable(
      d, rownames = FALSE, selection = "none", escape = TRUE,
      extensions = c("Buttons", "RowGroup"),
      class = "compact hover",
      options = list(
        dom = "Bfrt", paging = FALSE, ordering = FALSE,
        info = FALSE, scrollX = TRUE, autoWidth = TRUE,
        rowGroup = list(dataSrc = 0),
        buttons = list(
          list(extend = "copy", text = "Copy", exportOptions = export_cols),
          list(extend = "csv", text = "CSV", exportOptions = export_cols,
               filename = paste0("Distributional_indices_", input$view_year))
        ),
        columnDefs = list(
          list(targets = 0, visible = FALSE, searchable = TRUE),
          list(targets = 1, width = "29%", className = "index-name"),
          list(targets = 2, width = "11%", className = "dt-right index-number"),
          list(targets = 3, width = "11%", className = "dt-right index-number index-simulation"),
          list(targets = 4, width = "13%", className = "dt-right index-number index-change"),
          list(targets = 5, width = "36%", className = "index-interpretation"),
          list(targets = 6, visible = FALSE, searchable = FALSE)
        ),
        rowCallback = htmlwidgets::JS(
          "function(row, data) {",
          "  $('td.index-change', row).removeClass('index-change-neutral index-change-favorable index-change-adverse').addClass(data[6]);",
          "}"
        ),
        language = list(search = "Find an indicator:",
                        zeroRecords = "No matching indicators")
      )
    )
  }, server = FALSE)
  output$atk_tbl     <- show_obj("atkinson_results")
  output$band_tbl    <- show_obj("vat_band_budget_share")
  
  # Step5.6 Charts ----
  output$plt_rev_decile <- renderPlotly({
    d <- cur_res()$rev
    req(d, nrow(d) > 0)
    decile_scenario_levels <- unlist(lapply(1:10, function(k) c(paste0("D", k, " Base"), paste0("D", k, " Sim"))))
    d <- d %>%
      mutate(Decile_No = as.integer(as.character(dec_exp)),
             Scenario = factor(Scenario, levels = c("Baseline", "Simulation")),
             x_group = factor(ifelse(Scenario == "Baseline", paste0("D", Decile_No, " Base"), paste0("D", Decile_No, " Sim")),
                              levels = decile_scenario_levels)) %>%
      arrange(Decile_No, Scenario, Division)
    # Use the fixed COICOP palette rather than a year-dependent palette.
    present_divisions <- unique(as.character(d$Division))
    missing_colors <- setdiff(present_divisions, names(division_colors))
    shiny::validate(shiny::need(length(missing_colors) == 0L,
                                paste("Missing chart colour for:", paste(missing_colors, collapse = ", "))))
    div_levels <- names(division_colors)[names(division_colors) %in% present_divisions]
    d$Division <- factor(as.character(d$Division), levels = div_levels)
    pal <- division_colors[div_levels]
    plot_ly(data = d, x = ~x_group, y = ~VAT_mln, color = ~Division, colors = pal, type = "bar",
            text = ~paste("Decile:", Decile, "<br>Scenario:", Scenario, "<br>Division:", Division,
                          "<br>VAT revenue:", format(round(VAT_mln, 1), nsmall = 1), "million LCU"),
            hoverinfo = "text", textposition = "none") %>%
      layout(barmode = "stack",
             title = list(text = paste("VAT revenue by expenditure decile -", input$view_year), x = 0.04, font = list(size = 13)),
             xaxis = list(title = "", tickangle = -90, tickfont = list(size = 9),
                          categoryorder = "array", categoryarray = decile_scenario_levels),
             yaxis = list(title = "VAT revenue (million LCU)", rangemode = "tozero", tickformat = ",d", separatethousands = TRUE),
             showlegend = FALSE,
             margin = list(b = 75, r = 15, t = 25, l = 65),
             annotations = list(list(x = 0, y = -0.16, text = "Source: Synthetic illustrative model data", showarrow = FALSE,
                                     xref = "paper", yref = "paper", xanchor = "left", yanchor = "top", font = list(size = 9, color = "#6c7a89")))) %>%
      htmlwidgets::onRender("function(el, x, data) {
  // A compact, interactive overlay avoids Plotly's native legend height limit.
  // No relayout, axis-domain change, margin change or chart resizing is used.
  var old = el.querySelector('.vat-decile-legend');
  if (old) old.remove();
  if (el._vatDecileAfterplot && typeof el.removeListener === 'function') {
    el.removeListener('plotly_afterplot', el._vatDecileAfterplot);
  }
  if (window.getComputedStyle(el).position === 'static') el.style.position = 'relative';
  var panel = document.createElement('div');
  panel.className = 'vat-decile-legend';
  panel.setAttribute('role', 'group');
  panel.setAttribute('aria-label', 'COICOP divisions: click to show or hide');
  el.appendChild(panel);
  var signature = null;
  function updateLegend() {
    if (!el._fullLayout || !el._fullLayout._size || !el.data) return;
    var size = el._fullLayout._size;
    panel.style.left = (size.l + .02 * size.w) + 'px';
    panel.style.top = Math.max(0, size.t - .02 * size.h) + 'px';
    var traces = el.data.map(function(t, i) { return {trace:t, index:i}; }).reverse();
    var nextSignature = JSON.stringify(traces.map(function(t) { return t.trace.name; }));
    if (signature !== nextSignature) {
      signature = nextSignature;
      panel.textContent = '';
      traces.forEach(function(item) {
        var name = String(item.trace.name || '');
        var btn = document.createElement('button');
        btn.type = 'button';
        btn.dataset.traceIndex = String(item.index);
        btn.title = name;
        var swatch = document.createElement('span');
        swatch.className = 'vat-legend-swatch';
        swatch.style.backgroundColor = (data.colors && data.colors[name]) ||
          (item.trace.marker && typeof item.trace.marker.color === 'string' ? item.trace.marker.color : '#808080');
        var label = document.createElement('span');
        label.textContent = name;
        btn.appendChild(swatch);
        btn.appendChild(label);
        btn.addEventListener('click', function(ev) {
          ev.stopPropagation();
          var i = Number(btn.dataset.traceIndex);
          var t = el.data[i];
          if (!t) return;
          var visible = t.visible !== false && t.visible !== 'legendonly';
          Plotly.restyle(el, {visible: visible ? 'legendonly' : true}, [i]);
        });
        panel.appendChild(btn);
      });
    }
    Array.prototype.forEach.call(panel.querySelectorAll('button'), function(btn) {
      var t = el.data[Number(btn.dataset.traceIndex)];
      var visible = t && t.visible !== false && t.visible !== 'legendonly';
      btn.setAttribute('aria-pressed', visible ? 'true' : 'false');
    });
  }
  el._vatDecileAfterplot = updateLegend;
  if (typeof el.on === 'function') el.on('plotly_afterplot', updateLegend);
  updateLegend();
}", data = list(colors = as.list(pal)))
  })
  
  output$plt_rev_forecast <- renderPlotly({
    proj <- get_res("projection_summary"); req(proj)
    d <- as.data.frame(proj) %>% filter(Component == "Total", Variant == selected_variant()) %>% arrange(Year)
    req(nrow(d) > 0)
    plot_ly() %>%
      add_trace(data = d, x = ~Year, y = ~Projected_Baseline_VAT_Mln, type = "scatter", mode = "lines+markers",
                name = "Baseline", line = list(color = "#1f77b4", width = 2.5, dash = "solid"), marker = list(size = 6),
                text = ~paste("Year:", Year, "<br>Estimated baseline VAT:", Projected_Baseline_VAT_Mln, "million LCU"),
                hoverinfo = "text") %>%
      add_trace(data = d, x = ~Year, y = ~Projected_Simulation_VAT_Mln, type = "scatter", mode = "lines+markers",
                name = "Simulation", line = list(color = "#ff7f0e", width = 2.5, dash = "dot"), marker = list(size = 6),
                text = ~paste("Year:", Year, "<br>Estimated simulation VAT:", Projected_Simulation_VAT_Mln, "million LCU"),
                hoverinfo = "text") %>%
      layout(title = list(text = paste(selected_variant(), "variant | Nominal prices"),
                          x = 0.5, xanchor = "center", y = 0.98, yanchor = "top",
                          font = list(size = 13)),
             xaxis = list(title = "", dtick = 1),
             yaxis = list(title = "Estimated VAT revenue (million LCU)", rangemode = "tozero", tickformat = ",d", separatethousands = TRUE),
             legend = list(orientation = "h", x = 0.5, xanchor = "center",
                           y = 1.0, yanchor = "bottom"),
             margin = list(b = 45, r = 25, t = 65, l = 70),
             annotations = list(list(x = 0, y = 0, yshift = -28, text = "Source: Synthetic illustrative model data", showarrow = FALSE,
                                     xref = "paper", yref = "paper", xanchor = "left", yanchor = "top", font = list(size = 9, color = "#6c7a89"))))
  })
  
  output$plt_rev_div <- renderPlotly({
    x <- get_res("fiscal_by_division"); req(x)
    div_clean_map <- c(
      "A.01" = "01 - Food & non-alcoholic beverages", "A.02" = "02 - Alcoholic beverages & tobacco",
      "A.03" = "03 - Clothing and footwear", "A.04" = "04 - Housing, water, electricity & gas",
      "A.05" = "05 - Furnishings & household equip.", "A.06" = "06 - Health", "A.07" = "07 - Transport",
      "A.08" = "08 - Information & communication", "A.09" = "09 - Recreation, sport & culture",
      "A.10" = "10 - Education", "A.11" = "11 - Restaurants and hotels",
      "A.12" = "12 - Insurance & financial services", "A.13" = "13 - Personal care & misc.")
    xd <- as.data.frame(x) %>% filter(coicop_cat != "TOTAL")
    a04_rows <- xd[startsWith(as.character(xd$coicop_cat), "A.04"), , drop = FALSE]
    a04_one <- a04_rows %>%
      summarise(coicop_cat = "A.04",
                total_vat_baseline_mln = sum(total_vat_baseline_mln, na.rm = TRUE),
                total_vat_sim_mln = sum(total_vat_sim_mln, na.rm = TRUE))
    d <- dplyr::bind_rows(xd[!startsWith(as.character(xd$coicop_cat), "A.04"), , drop = FALSE], a04_one) %>%
      mutate(Division_Name = ifelse(coicop_cat %in% names(div_clean_map), div_clean_map[coicop_cat], coicop_cat)) %>%
      select(Division_Name, total_vat_baseline_mln, total_vat_sim_mln) %>%
      pivot_longer(cols = c(total_vat_baseline_mln, total_vat_sim_mln), names_to = "Scenario", values_to = "VAT_mln") %>%
      mutate(Scenario = dplyr::recode(Scenario, total_vat_baseline_mln = "Baseline", total_vat_sim_mln = "Simulation"),
             Division_Name = factor(Division_Name, levels = unname(div_clean_map[c("A.01","A.02","A.03","A.04","A.05","A.06","A.07","A.08","A.09","A.10","A.11","A.12","A.13")])))
    d$Division_Name <- factor(d$Division_Name, levels = rev(levels(d$Division_Name)))
    plot_ly(d, x = ~VAT_mln, y = ~Division_Name, color = ~Scenario, type = "bar", orientation = "h",
            colors = c("Baseline" = "#1f77b4", "Simulation" = "#ff7f0e"), hoverinfo = "text",
            hovertext = ~paste("Division:", Division_Name, "<br>Scenario:", Scenario, "<br>VAT revenue:",
                               formatC(round(VAT_mln, 1), format = "f", digits = 1, big.mark = ","), "million LCU")) %>%
      layout(barmode = "group",
             xaxis = list(title = "VAT revenue (million LCU)", rangemode = "tozero", tickformat = ",d", separatethousands = TRUE, tickfont = list(size = 9)),
             yaxis = list(title = "", tickfont = list(size = 9)),
             legend = list(orientation = "h", x = 0.25, y = 1.15),
             margin = list(b = 50, r = 20, t = 50, l = 190),
             annotations = list(list(x = 0, y = 0, xshift = -180, yshift = -28, text = "Source: Synthetic illustrative model data", showarrow = FALSE,
                                     xref = "paper", yref = "paper", xanchor = "left", yanchor = "top", font = list(size = 8, color = "#6c7a89"))))
  })
  
  output$plt_etr <- renderPlotly({
    x <- get_res("etr_by_decile"); req(x)
    d <- as.data.frame(x) %>%
      filter(!Decile %in% c("National", "Total", "TOTAL")) %>%
      mutate(Decile_Num = as.integer(gsub("[^0-9]", "", as.character(Decile))),
             Decile_Label = paste0("D", Decile_Num)) %>%
      arrange(Decile_Num) %>%
      mutate(Decile_Label = factor(Decile_Label, levels = paste0("D", 1:10))) %>%
      select(Decile = Decile_Label, Baseline = ETR_exp_BU_pct, Simulation = ETR_exp_SIM_pct)
    plot_ly(data = d) %>%
      add_trace(x = ~Decile, y = ~Baseline, type = "scatter", mode = "lines+markers", name = "Baseline",
                line = list(color = "#1f77b4", width = 2.5, dash = "solid"), marker = list(size = 6)) %>%
      add_trace(x = ~Decile, y = ~Simulation, type = "scatter", mode = "lines+markers", name = "Simulation",
                line = list(color = "#ff7f0e", width = 2.5, dash = "dot"), marker = list(size = 6)) %>%
      layout(title = paste("Effective Tax Rate (ETR) by decile -", input$view_year),
             xaxis = list(title = list(text = "Equivalised expenditure decile", standoff = 4), categoryorder = "array", categoryarray = paste0("D", 1:10)),
             yaxis = list(title = "ETR (% of gross expenditure)", rangemode = "tozero"),
             margin = list(b = 65, r = 20, t = 45, l = 60),
             annotations = list(list(x = 0, y = 0, xshift = -48, yshift = -43, text = "Source: Synthetic illustrative model data", showarrow = FALSE,
                                     xref = "paper", yref = "paper", xanchor = "left", yanchor = "top", font = list(size = 9, color = "#6c7a89"))))
  })
  
  output$plt_fgt <- renderPlotly({
    x <- get_res("fgt_results"); req(x)
    poverty_labels <- c("Headcount", "Poverty Gap", "Squared Gap")
    d <- as.data.frame(x) %>% select(Index, Pre_VAT, Post_VAT_BU, Post_VAT_SIM) %>%
      pivot_longer(-Index, names_to = "Stage", values_to = "Value") %>%
      mutate(Index = factor(dplyr::recode(as.character(Index),
                                          "FGT-0 Headcount" = "Headcount",
                                          "FGT-1 Poverty Gap" = "Poverty Gap",
                                          "FGT-2 Squared Gap" = "Squared Gap"), levels = poverty_labels),
             Stage = dplyr::recode(Stage, Pre_VAT = "Pre-VAT", Post_VAT_BU = "Post-VAT Baseline", Post_VAT_SIM = "Post-VAT Simulation"),
             Value_pct = Value * 100,
             Bar_label = paste0(formatC(round(Value_pct, 2), format = "f", digits = 2), "%"))
    plot_ly(d, x = ~Index, y = ~Value_pct, color = ~Stage, type = "bar",
            text = ~Bar_label, textposition = "outside", textfont = list(size = 9, color = "#2c3e50"),
            colors = c("Post-VAT Baseline" = "#1f77b4", "Post-VAT Simulation" = "#ff7f0e", "Pre-VAT" = "#00CC96")) %>%
      layout(title = list(text = paste("Poverty indices -", input$view_year), font = list(size = 15)), barmode = "group",
             xaxis = list(title = "", type = "category", categoryorder = "array", categoryarray = poverty_labels,
                          tickangle = 0, tickfont = list(size = 10), automargin = TRUE),
             yaxis = list(title = "Rate (%)", rangemode = "tozero", automargin = TRUE),
             legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.05,
                           yanchor = "top", font = list(size = 9)),
             margin = list(b = 55, r = 20, t = 45, l = 60),
             annotations = list(list(x = 0, y = -0.12, text = "Source: Synthetic illustrative model data", showarrow = FALSE,
                                     xref = "paper", yref = "paper", xanchor = "left", yanchor = "top", font = list(size = 9, color = "#6c7a89"))))
  })
  
  output$plt_etr_diff <- renderPlotly({
    x <- get_res("etr_by_decile"); req(x)
    d <- as.data.frame(x) %>%
      filter(!Decile %in% c("National", "Total", "TOTAL")) %>%
      mutate(Decile_Num = as.integer(gsub("[^0-9]", "", as.character(Decile))),
             Decile_Label = paste0("D", Decile_Num),
             ETR_Diff_pp = round(ETR_exp_SIM_pct - ETR_exp_BU_pct, 2),
             Bar_Color = ifelse(ETR_Diff_pp >= 0, "#1f77b4", "#56B4E9"),
             Bar_Text = paste0(ifelse(ETR_Diff_pp > 0, "+", ""), formatC(ETR_Diff_pp, format = "f", digits = 2), " pp")) %>%
      arrange(Decile_Num) %>%
      mutate(Decile_Label = factor(Decile_Label, levels = paste0("D", 1:10)))
    plot_ly(d, x = ~Decile_Label, y = ~ETR_Diff_pp, type = "bar",
            marker = list(color = ~Bar_Color, line = list(color = "#2c3e50", width = 0.5)),
            text = ~Bar_Text, textposition = "outside", textfont = list(size = 9, color = "#2c3e50"),
            hoverinfo = "text",
            hovertext = ~paste("Decile:", Decile_Label,
                               "<br>Baseline ETR:", formatC(ETR_exp_BU_pct, format = "f", digits = 2), "%",
                               "<br>Simulation ETR:", formatC(ETR_exp_SIM_pct, format = "f", digits = 2), "%",
                               "<br>Change in VAT burden:", Bar_Text)) %>%
      layout(title = list(text = paste("Change in VAT burden by expenditure decile (pp) -", input$view_year), font = list(size = 13)),
             xaxis = list(title = list(text = "Equivalised expenditure decile", standoff = 4), categoryorder = "array", categoryarray = paste0("D", 1:10)),
             yaxis = list(title = "Difference in ETR (percentage points)", zeroline = TRUE, zerolinewidth = 1.5, zerolinecolor = "#7f8c8d"),
             margin = list(b = 65, r = 20, t = 45, l = 60),
             annotations = list(list(x = 0, y = 0, xshift = -48, yshift = -43, text = "Source: Synthetic illustrative model data", showarrow = FALSE,
                                     xref = "paper", yref = "paper", xanchor = "left", yanchor = "top", font = list(size = 9, color = "#6c7a89"))))
  })
  
  # Plot the very same distribution sample and gross-expenditure order as the indices.
  output$plt_lorenz <- renderPlotly({
    h <- cur_res()$dist$dist_hh
    required <- c("eq_ec_annual", "vat_eq_bu", "vat_eq_sim", "weight_ind")
    validate(need(!is.null(h) && all(required %in% names(h)), "Distribution sample is unavailable."))
    rank <- h$eq_ec_annual
    w <- h$weight_ind
    gross <- vat_curve_points(rank, rank, w)
    validate(need(!is.null(gross), "Gross expenditure curve is unavailable."))
    curves <- list("Gross expenditure (Lorenz)" = gross,
                   "Baseline VAT (concentration)" = vat_curve_points(h$vat_eq_bu, rank, w),
                   "Simulation VAT (concentration)" = vat_curve_points(h$vat_eq_sim, rank, w))
    shades <- c("#4169E1", "#FF8C00", "#228B22")
    p <- plotly::plot_ly()
    p <- plotly::add_lines(p, x = c(0, 1), y = c(0, 1), name = "Equality line",
                           line = list(color = "#94a3b8", dash = "dash", width = 1.5),
                           hoverinfo = "skip")
    for (i in seq_along(curves)) {
      d <- curves[[i]]
      if (is.null(d)) next
      p <- plotly::add_lines(p, data = d, x = ~Population, y = ~Share,
                             name = names(curves)[i], line = list(color = shades[i], width = 2.5,
                                                                  dash = if (i == 3L) "dot" else "solid"),
                             hovertemplate = "Population: %{x:.1%}<br>Cumulative share: %{y:.1%}<extra>%{fullData.name}</extra>")
    }
    omitted <- names(curves)[vapply(curves, is.null, logical(1))]
    note <- paste("Source: Synthetic illustrative model data.",
                  if (length(omitted)) paste("Unavailable:", paste(omitted, collapse = "; ")) else "")
    # Equal units on both axes: the equality line is visually 45 degrees.
    # Preserve the full range, including any negative or >100% cumulative values.
    yr <- range(c(0, 1, unlist(lapply(curves, function(d) if (!is.null(d)) d$Share))), finite = TRUE)
    plotly::layout(p, autosize = TRUE,
                   title = list(text = paste("Lorenz and VAT concentration curves -", input$view_year), font = list(size = 16)),
                   xaxis = list(title = "Cumulative population share", range = c(0, 1),
                                tickformat = ".0%", constrain = "domain", automargin = TRUE),
                   yaxis = list(title = "Cumulative expenditure / VAT share", range = yr,
                                tickformat = ".0%", scaleanchor = "x", scaleratio = 1,
                                constrain = "domain", automargin = TRUE),
                   legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.13,
                                 yanchor = "top", font = list(size = 11)),
                   margin = list(l = 80, r = 25, t = 55, b = 150),
                   annotations = list(list(x = 0, y = -0.27, text = note, xref = "paper", yref = "paper",
                                           xanchor = "left", yanchor = "top", showarrow = FALSE,
                                           font = list(size = 10, color = "#6c7a89"))))
  })
  
  # Step5.7 Downloads (Excel written only here) ----
  # Filenames identify the completed run; the manual schedule uses active inputs.
  completed_source <- reactive({
    if (!is.null(rv$completed_run)) rv$completed_run$source else rv$scenario_name
  })
  etr_filename <- reactive(paste0("ETR_", vat_filename_part(completed_source()), "_", input$view_year, ".xlsx"))
  proj_filename <- reactive(paste0("FiscalProjection_", vat_filename_part(completed_source()), "_",
                                   min_year, "-", max_year, "_", selected_variant(), ".xlsx"))
  chg_filename <- reactive(paste0("PolicyChangeSchedule_", vat_filename_part(rv$scenario_name), ".xlsx"))
  output$dl_etr_name <- renderText(etr_filename())
  output$dl_proj_name <- renderText(proj_filename())
  output$dl_chg_name <- renderText(chg_filename())
  output$downloads_status <- renderUI({
    if (!comparison_ready()) return(p(class = "subtle-note", "Run Simulation to enable result downloads. The current manual schedule can be exported at any time."))
    p(class = "subtle-note", paste("Completed scenario:", completed_source(), "| Results year:", input$view_year,
                                   "| Fiscal summary:", selected_variant(), "variant"))
  })
  observe({
    ready <- comparison_ready()
    shinyjs::toggleState("dl_etr", condition = ready && isTRUE(input$view_year %in% names(rv$results)))
    shinyjs::toggleState("dl_proj", condition = ready)
  })
  output$dl_etr <- downloadHandler(
    filename = etr_filename,
    content = function(file) {
      req(comparison_ready(), input$view_year %in% names(rv$results))
      s <- rv$results[[input$view_year]]
      vat_export_etr(c(s$tb, s$en), out_file = file)
    })
  output$dl_proj <- downloadHandler(
    filename = proj_filename,
    content = function(file) {
      req(comparison_ready())
      # Copy for export only. Keep all variant sheets, change the first summary
      # sheet to the selected variant and identify it in the existing Notes sheet.
      p <- rv$proj
      p$fiscal_impact_wide <- vat_fiscal_wide_view(p$fiscal_impact_summary, selected_variant())
      p$notes <- dplyr::bind_rows(p$notes, data.frame(Item = "Fiscal_Impact_Summary variant", Note = selected_variant()),
                                  data.frame(Item = "Scenario", Note = completed_source()))
      vat_export_projection(p, out_file = file)
    })
  output$dl_active_scenario <- downloadHandler(
    filename = function() {
      nm <- tools::file_path_sans_ext(basename(rv$scenario_name))
      nm <- gsub("[^A-Za-z0-9_-]", "_", nm)
      if (!nzchar(nm)) nm <- "scenario"
      paste0("Active_Reform_", substr(nm, 1L, 100L), ".xlsx")
    },
    content = function(file) {
      tryCatch({
        tabs <- vat_effective_scenario_tabs(rv$scenario_tabs, baseline_tabs, rv$chg, min_year:max_year)
        vat_write_active_scenario(tabs, baseline_tabs, file)
      }, error = function(err) {
        showNotification(paste("Scenario export failed:", conditionMessage(err)), type = "error", duration = NULL)
        stop(conditionMessage(err), call. = FALSE)
      })
    })
  
  output$dl_chg <- downloadHandler(filename = chg_filename,
                                   content = function(file) openxlsx::write.xlsx(rv$chg, file, overwrite = TRUE))
}

shinyApp(ui = ui, server = server)
