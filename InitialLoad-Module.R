
# I.VAT -------------------------------------------------------------------


# =============================================================================
# InitialLoad-Module.R
# VAT incidence model,  single initial script (Dec 2026)
# =============================================================================
#
# PURPOSE
#   The ONLY initial script. Replaces 00_SETUP.R and VAT_Rates_By_Year.R and
#   takes over every policy-independent step of the old 01-06:
#     - packages, paths, settings, input checks
#     - VAT rate year tabs (read once) and all parameter sheets (read once)
#     - household data preparation                      (old 01) - DONE
#     - expenditure rows without rates                  (old 02) - DONE
#     - energy spending by household                    (old 03) - DONE (Steps 8.6, 9.3)
#     - BUSINESS AS USUAL VAT mapping 2025-2029         (old 02) - DONE
#     - tables for the simulation year                  (old 04) - DONE (Step 9.4)
#     - projection (old 05) and distribution (old 06)            - TO ADD
#   Legacy results are saved to Data/VAT/Cache/. A portable operational RDS is
#   published to Data/VAT/Cache/vat_prepared_data.rds on successful completion.
#
# CACHE VALIDITY
#   The fingerprint covers input file contents, the initialization and engine
#   scripts, and key preparation settings. UI and export edits do not rebuild.
#
# NOT INCLUDED
#   07_NACE_ETR.R - standalone, used for other purposes.
#
# FOLDERS
#   Scripts/VAT/           scripts
#   Data/VAT/Raw/          raw household data
#   Data/VAT/Parameters/   Excel inputs
#   Data/VAT/Cache/        cache and prepared operational RDS
#   Output/                Excel outputs
#
# INPUTS (Data/VAT/Raw/ and Data/VAT/Parameters/):
#   Configure filenames in Step0 below, in this script only.
#   Household RData: hhold_2025, outgoing_2025, SCRTD1_2025, SCRTD2_2025,
#                    SCRTD3_2025, SCRT4_2025
#   Model parameter workbook and annual VAT policy workbook.
#
# OPTIONAL OVERRIDES (set before sourcing)
#   price_basis, simulation_year, force_rebuild
# =============================================================================
rm(list = ls())
options(scipen = 999)

# Step0 INPUT FILENAMES ----
# Edit only these three settings when changing the model input files.
# Use filenames, not absolute paths. The folders are resolved in Step3.

vat_simulation_rates <- "vat_rates_baseline.xlsx"  # Data/VAT/Parameters/
vat_input_parameters <- "vat_inputs_parameters.xlsx"    # Data/VAT/Parameters/
vat_hbs_data         <- "hbs_2025.RData"    # Data/VAT/Raw/
#vat_hbs_data         <- "hbs_2025_synthetic.RData"    # Data/VAT/Raw/



# Step1 PACKAGES ----

vat_required_pkgs <- c("data.table", "dplyr", "tidyr", "purrr", "tibble",
                       "readxl", "openxlsx", "survey", "haven")
vat_missing_pkgs <- vat_required_pkgs[
  !vapply(vat_required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(vat_missing_pkgs) > 0) {
  stop("Install missing packages: ", paste(vat_missing_pkgs, collapse = ", "),
       call. = FALSE)
}

# plyr masks dplyr's summarise() and count(): detach it if attached
if ("package:plyr" %in% search()) {
  detach("package:plyr", character.only = TRUE)
  cat("plyr detached (it masks dplyr summarise/count)\n")
}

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


# Step2 PROJECT PATH DETECTION ----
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

path1 <- vat_find_project_root("InitialLoad-Module.R")


# Step3 PATHS ----

path_vat_model   <- path1
path_vat_data    <- file.path(path1, "Data", "VAT")
path_vat_scripts <- file.path(path1, "Scripts", "VAT")
path_vat_raw     <- file.path(path_vat_data, "Raw")
path_vat_parameters <- file.path(path_vat_data, "Parameters")
path_vat_cache   <- file.path(path_vat_data, "Cache")
output_dir       <- file.path(path1, "Output")
scripts_dir      <- path_vat_scripts          # kept: older code uses scripts_dir

if (!dir.exists(path_vat_data)) {
  stop("Folder not found: ", path_vat_data,
       "\npath1 = ", path1, " (it must be the model root)", call. = FALSE)
}

# INPUT FILENAMES: use the settings defined in Step0.
# The RDS stores filenames, not absolute paths; VAT-module.R resolves them
# by input role in the current project. Keep these internal role names.
vat_input_names <- c(
  hbs_rdata = vat_hbs_data,
  ref_file  = vat_input_parameters,
  vat_rates = vat_simulation_rates
)
if (anyNA(vat_input_names) || any(!nzchar(trimws(vat_input_names))) ||
    any(vat_input_names %in% c(".", "..")) ||
    any(grepl("[/\\\\:]", vat_input_names)) ||
    anyDuplicated(tolower(vat_input_names)))
  stop("Use three distinct filenames (not paths) for the inputs in Raw/ and Parameters/.", call. = FALSE)
path_hbs_rdata <- file.path(path_vat_raw, vat_input_names[["hbs_rdata"]])
ref_file       <- file.path(path_vat_parameters, vat_input_names[["ref_file"]])
path_vat_rates <- file.path(path_vat_parameters, vat_input_names[["vat_rates"]])

path_vat_cache_file  <- file.path(path_vat_cache, "vat_cache.rds")
path_vat_fingerprint <- file.path(path_vat_cache, "fingerprint.rds")
path_vat_prepared    <- file.path(path_vat_cache, "vat_prepared_data.rds")

dir.create(path_vat_raw, showWarnings = FALSE, recursive = TRUE)
dir.create(path_vat_parameters, showWarnings = FALSE, recursive = TRUE)
dir.create(path_vat_cache, showWarnings = FALSE, recursive = TRUE)
dir.create(output_dir,     showWarnings = FALSE, recursive = TRUE)


# Step4 SETTINGS ----

model_years       <- 2025:2029
base_year         <- 2025L
first_reform_year <- 2027L        # moved from old 02 (same value)

if (!exists("price_basis", envir = globalenv(), inherits = FALSE)) {
  price_basis <- "nominal"
}
if (!price_basis %in% c("nominal", "constant_2025")) {
  stop("price_basis must be 'nominal' or 'constant_2025'", call. = FALSE)
}
if (!exists("simulation_year", envir = globalenv(), inherits = FALSE)) {
  simulation_year <- base_year
}
simulation_year <- as.integer(simulation_year)
if (length(simulation_year) != 1L || !simulation_year %in% model_years) {
  stop("simulation_year must be one of ", paste(model_years, collapse = ", "),
       call. = FALSE)
}
if (!exists("force_rebuild", envir = globalenv(), inherits = FALSE)) {
  force_rebuild <- FALSE
}


# Step5 INPUT FILE CHECK ----

vat_input_files <- c(hbs_rdata = path_hbs_rdata,
                     ref_file  = ref_file,
                     vat_rates = path_vat_rates)
vat_missing_files <- vat_input_files[!file.exists(vat_input_files)]
if (length(vat_missing_files) > 0) {
  stop("Input files not found:\n  ",
       paste(vat_missing_files, collapse = "\n  "), call. = FALSE)
}


# Step6 Shared annual VAT rate functions now live in VAT_Engine.R.

# Step7 CACHE FINGERPRINT ----
# Content hashes are portable between computers. UI/export changes do not
# invalidate household preparation. Rebuild once when migrating the old cache.
vat_cache_version <- "VAT-cache-v4-prepared"
vat_fingerprint <- function() {
  scr <- c(InitialLoad_Module = file.path(path_vat_model, "InitialLoad-Module.R"),
           VAT_Engine = file.path(path_vat_scripts, "VAT_Engine.R"))
  hashes <- function(files) {
    z <- unname(tools::md5sum(files))
    if (anyNA(z)) stop("Cannot fingerprint: ", paste(files[is.na(z)], collapse = ", "), call. = FALSE)
    setNames(z, basename(files))
  }
  list(version = vat_cache_version,
       input_files = setNames(basename(vat_input_files), names(vat_input_files)),
       data_md5 = hashes(vat_input_files),
       scripts_md5 = hashes(scr), model_years = model_years,
       first_reform_year = first_reform_year, price_basis = price_basis)
}
vat_cache_is_valid <- function() {
  file.exists(path_vat_cache_file) && file.exists(path_vat_fingerprint) &&
    isTRUE(tryCatch(identical(readRDS(path_vat_fingerprint), vat_fingerprint()),
                    error = function(e) FALSE))
}

# Step8 BUILD FUNCTIONS ----

# Step8.4 HOUSEHOLD DATA PREPARATION (old 01, Steps 1-4.4, logic unchanged) ----
# Runs once at cache build. dplyr code kept as in old 01 so that final_2025
# has identical rows, row order and values.
vat_prepare_household <- function(hbs, ref_file) {
  
  hhold_2025    <- hbs$hhold_2025
  outgoing_2025 <- hbs$outgoing_2025
  SCRTD1_2025   <- hbs$SCRTD1_2025
  SCRTD2_2025   <- hbs$SCRTD2_2025
  SCRTD3_2025   <- hbs$SCRTD3_2025
  SCRT4_2025    <- hbs$SCRT4_2025
  
  # Step8.4.1 Aggregate totals per household ----
  food_home_total <- SCRTD1_2025 %>%
    group_by(ID) %>%
    summarise(food_home_cost = sum(cost_month, na.rm = TRUE))
  
  food_out_total <- SCRTD2_2025 %>%
    group_by(ID) %>%
    summarise(food_out_cost = sum(cost_t, na.rm = TRUE))
  
  utilities_total <- SCRTD3_2025 %>%
    group_by(ID) %>%
    summarise(utilities_cost = sum(cost, na.rm = TRUE))
  
  # Step8.4.2 Wide format, one column per COICOP code ----
  # d1_ food at home (SCRTD1), d2_ food away (SCRTD2), d3_ non-food (SCRTD3)
  food_home_wide <- SCRTD1_2025 %>%
    group_by(ID, chelt) %>%
    summarise(cost = sum(cost_month, na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = chelt, values_from = cost,
                names_prefix = "d1_", values_fill = 0)
  
  food_out_wide <- SCRTD2_2025 %>%
    group_by(ID, chelt) %>%
    summarise(cost = sum(cost_t, na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = chelt, values_from = cost,
                names_prefix = "d2_", values_fill = 0)
  
  utilities_wide <- SCRTD3_2025 %>%
    group_by(ID, chelt) %>%
    summarise(cost = sum(cost, na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = chelt, values_from = cost,
                names_prefix = "d3_", values_fill = 0)
  
  # Step8.4.3 Merge into final_2025 (duplicate weight removed) ----
  final_2025 <- hhold_2025 %>%
    left_join(outgoing_2025 %>% select(-weight), by = "ID") %>%
    left_join(food_home_total, by = "ID") %>%
    left_join(food_out_total,  by = "ID") %>%
    left_join(utilities_total, by = "ID") %>%
    left_join(food_home_wide,  by = "ID") %>%
    left_join(food_out_wide,   by = "ID") %>%
    left_join(utilities_wide,  by = "ID")
  
  final_2025 <- final_2025 %>%
    mutate(
      food_home_cost = replace_na(food_home_cost, 0),
      food_out_cost  = replace_na(food_out_cost,  0),
      utilities_cost = replace_na(utilities_cost, 0)
    ) %>%
    mutate(across(starts_with("d1_"), ~ replace_na(., 0))) %>%
    mutate(across(starts_with("d2_"), ~ replace_na(., 0))) %>%
    mutate(across(starts_with("d3_"), ~ replace_na(., 0)))
  
  # Step8.4.4 n_children and n_adults from hh_type + hh_typec ----
  # hh_typec: 1 = 1 child, 2 = 2 children, 3 = 3+ children, 4 = none
  # hh_type:  4 couple with children (2 adults), 5 single parent (1 adult),
  #           6 other with children (min 2 adults assumed, flagged)
  final_2025 <- final_2025 %>%
    mutate(
      n_children = case_when(
        as.integer(hh_typec) == 4 ~ 0L,
        as.integer(hh_typec) == 1 ~ 1L,
        as.integer(hh_typec) == 2 ~ 2L,
        as.integer(hh_type)  == 4 ~ as.integer(hh_size) - 2L,
        as.integer(hh_type)  == 5 ~ as.integer(hh_size) - 1L,
        as.integer(hh_type)  == 6 ~ as.integer(hh_size) - 2L,
        TRUE ~ 0L
      ),
      n_adults = pmax(as.integer(hh_size) - n_children, 1L),
      n_adults_approx = (as.integer(hh_type) == 6 &
                           as.integer(hh_typec) == 3)
    )
  
  cat("n_children/n_adults derived:\n")
  cat("  Households with n_adults_approx flag:",
      sum(final_2025$n_adults_approx), "(",
      round(mean(final_2025$n_adults_approx) * 100, 1), "% of sample)\n")
  cat("  Mean n_children:", round(mean(final_2025$n_children), 2), "\n")
  cat("  Mean n_adults:  ", round(mean(final_2025$n_adults),   2), "\n")
  cat("  Max discrepancy hh_size vs n_adults + n_children:",
      max(abs(final_2025$hh_size -
                (final_2025$n_adults + final_2025$n_children))), "\n")
  
  # Step8.4.5 Basic validation ----
  cat("\nfinal_2025 rows:", nrow(final_2025), "\n")
  cat("Matches hhold_2025:", nrow(final_2025) == nrow(hhold_2025), "\n")
  cat("Weight columns:", sum(grepl("weight", colnames(final_2025))), "\n")
  
  #
  
  # Step8.4.7 Reference dictionaries ----
  coicop_dict        <- read_excel(ref_file, sheet = "coicop_dict") %>%
    mutate(code = as.character(code))
  coicop_dict_d3     <- read_excel(ref_file, sheet = "coicop_dict_d3") %>%
    mutate(chelt = as.character(chelt))
  utilities_dict     <- read_excel(ref_file, sheet = "utilities_dict") %>%
    mutate(rind = as.integer(rind))
  division_dict      <- read_excel(ref_file, sheet = "division_dict")
  division_to_coicop <- read_excel(ref_file, sheet = "division_to_coicop")
  crosswalk          <- read_excel(ref_file, sheet = "crosswalk") %>%
    mutate(coicop_code = as.character(coicop_code))
  
  cat("\nReference tables loaded:\n")
  cat("  coicop_dict rows:        ", nrow(coicop_dict),        "\n")
  cat("  coicop_dict_d3 rows:     ", nrow(coicop_dict_d3),     "\n")
  cat("  utilities_dict rows:     ", nrow(utilities_dict),     "\n")
  cat("  division_dict rows:      ", nrow(division_dict),      "\n")
  cat("  division_to_coicop rows: ", nrow(division_to_coicop), "\n")
  cat("  crosswalk rows:          ", nrow(crosswalk),          "\n")
  
  # Step8.4.8 Energy extraction from SCRT4_2025 ----
  # rind 1 electricity, 7 piped gas, 8 bottled LPG, 9 thermal
  electricity <- SCRT4_2025 %>%
    filter(rind == 1) %>%
    group_by(ID) %>%
    summarise(elec_cost_month  = sum(chelcur, na.rm = TRUE),
              elec_cost_annual = sum(chelcur, na.rm = TRUE) * 12)
  
  gas_piped <- SCRT4_2025 %>%
    filter(rind == 7) %>%
    group_by(ID) %>%
    summarise(gas_piped_cost_month  = sum(chelcur, na.rm = TRUE),
              gas_piped_cost_annual = sum(chelt12, na.rm = TRUE))
  
  gas_bottled <- SCRT4_2025 %>%
    filter(rind == 8) %>%
    group_by(ID) %>%
    summarise(gas_bottled_cost_month  = sum(chelcur, na.rm = TRUE),
              gas_bottled_cost_annual = sum(chelt12, na.rm = TRUE))
  
  gas_total <- SCRT4_2025 %>%
    filter(rind %in% c(7, 8)) %>%
    group_by(ID) %>%
    summarise(gas_total_cost_month  = sum(chelcur, na.rm = TRUE),
              gas_total_cost_annual = sum(chelt12, na.rm = TRUE))
  
  thermal <- SCRT4_2025 %>%
    filter(rind == 9) %>%
    group_by(ID) %>%
    summarise(thermal_cost_month  = sum(chelcur, na.rm = TRUE),
              thermal_cost_annual = sum(chelt12, na.rm = TRUE))
  
  energy_cols <- c("elec_cost_month",        "elec_cost_annual",
                   "gas_piped_cost_month",   "gas_piped_cost_annual",
                   "gas_bottled_cost_month", "gas_bottled_cost_annual",
                   "gas_total_cost_month",   "gas_total_cost_annual",
                   "thermal_cost_month",     "thermal_cost_annual")
  
  final_2025 <- final_2025 %>%
    select(-any_of(energy_cols)) %>%
    left_join(electricity, by = "ID") %>%
    left_join(gas_piped,   by = "ID") %>%
    left_join(gas_bottled, by = "ID") %>%
    left_join(gas_total,   by = "ID") %>%
    left_join(thermal,     by = "ID") %>%
    mutate(across(all_of(energy_cols), ~ replace_na(., 0)))
  
  cat("\nEnergy variables merged into final_2025.\n")
  cat("Households with electricity:", sum(final_2025$elec_cost_month > 0), "\n")
  cat("Households with gas piped:  ", sum(final_2025$gas_piped_cost_month > 0), "\n")
  cat("Households with gas bottled:", sum(final_2025$gas_bottled_cost_month > 0), "\n")
  cat("Households with thermal:    ", sum(final_2025$thermal_cost_month > 0), "\n")
  
  # Step8.4.9 Per capita variables ----
  final_2025 <- final_2025 %>%
    mutate(
      ec_percapita               = ec                     / hh_size,
      ec_cash_percapita          = ec_cash                / hh_size,
      food_home_percapita        = food_home_cost         / hh_size,
      food_out_percapita         = food_out_cost          / hh_size,
      utilities_percapita        = utilities_cost         / hh_size,
      elec_percapita             = elec_cost_month        / hh_size,
      elec_annual_percapita      = elec_cost_annual       / hh_size,
      gas_piped_percapita        = gas_piped_cost_month   / hh_size,
      gas_piped_annual_percapita = gas_piped_cost_annual  / hh_size,
      gas_bottled_percapita      = gas_bottled_cost_month / hh_size,
      gas_total_percapita        = gas_total_cost_month   / hh_size,
      thermal_percapita          = thermal_cost_month     / hh_size,
      thermal_annual_percapita   = thermal_cost_annual    / hh_size
    )
  
  
  # Step8.4.6 Cross check diary vs outgoing (unweighted, validation only) ----
  # Food at home: d1 diary vs na01c. Food away: d2 diary vs na11c.
  # Housing A.04: A.04 diary rows (d3 codes mapped via coicop_dict_d3) plus
  # SCRT4 energy (electricity, gas, thermal), vs na04c. All amounts monthly.
  d3_map_chk <- read_excel(ref_file, sheet = "coicop_dict_d3") %>%
    mutate(chelt = as.character(chelt))
  d3_cols_all <- names(final_2025)[grepl("^d3_", names(final_2025))]
  a04_cols <- intersect(
    paste0("d3_", d3_map_chk$chelt[d3_map_chk$coicop_cat == "A.04"]),
    d3_cols_all)
  a04_diary_month <- if (length(a04_cols) > 0) {
    rowSums(final_2025[a04_cols], na.rm = TRUE)
  } else {
    rep(0, nrow(final_2025))
  }
  energy_month <- final_2025$elec_cost_month +
    final_2025$gas_total_cost_month +
    final_2025$thermal_cost_month
  
  crosscheck <- tibble(
    Source = c("Food at home", "Food away from home", "Housing A.04 (utilities)"),
    Diary_built = c(
      sum(rowSums(select(final_2025, starts_with("d1_")), na.rm = TRUE)),
      sum(rowSums(select(final_2025, starts_with("d2_")), na.rm = TRUE)),
      sum(a04_diary_month + energy_month, na.rm = TRUE)
    ),
    Outgoing_cash = c(
      sum(final_2025$na01c, na.rm = TRUE),
      sum(final_2025$na11c, na.rm = TRUE),
      sum(final_2025$na04c, na.rm = TRUE)
    )
  ) %>%
    mutate(
      Diff_pct          = round((Diary_built - Outgoing_cash) / Outgoing_cash * 100, 2),
      Diary_vs_outgoing = ifelse(abs(Diff_pct) < 5, "GOOD", "CHECK")
    )
  
  cat("\nCross Check [UNWEIGHTED - validation only, monthly]\n")
  crosscheck %>%
    mutate(across(c(Diary_built, Outgoing_cash),
                  ~ format(round(., 0), big.mark = ","))) %>%
    print(width = Inf)
  
  
  # Step8.4.10 Survey design ----
  hbs_design <- svydesign(ids = ~1, strata = ~strata, weights = ~weight,
                          data = final_2025)
  
  cat("\nSurvey design created.\n")
  cat("Total weighted households:", round(sum(final_2025$weight), 0), "\n")
  cat("Total sample households:  ", nrow(final_2025), "\n")
  
  # Step8.4.11 National summaries (weighted) ----
  cat("\nNational Level - Total Consumption [WEIGHTED]\n")
  tibble(
    Metric = c("Total consumption (ec)", "Total cash consumption (ec_cash)",
               "Food at home", "Food away from home", "Utilities"),
    Weighted_national_total_mln = round(c(
      sum(final_2025$ec             * final_2025$weight, na.rm = TRUE) * 12 / 1e6,
      sum(final_2025$ec_cash        * final_2025$weight, na.rm = TRUE) * 12 / 1e6,
      sum(final_2025$food_home_cost * final_2025$weight, na.rm = TRUE) * 12 / 1e6,
      sum(final_2025$food_out_cost  * final_2025$weight, na.rm = TRUE) * 12 / 1e6,
      sum(final_2025$utilities_cost * final_2025$weight, na.rm = TRUE) * 12 / 1e6
    ), 1)
  ) %>% print(width = Inf)
  
  cat("\nEnergy Expenditure - National Summary [WEIGHTED]\n")
  tibble(
    Category = c("Electricity (monthly annualised)",
                 "Gas - Piped (annual chelt12)",
                 "Gas - Bottled LPG (annual chelt12)",
                 "Thermal Heating (annual chelt12)"),
    Wgt_national_total_mln = round(c(
      sum(final_2025$elec_cost_month         * final_2025$weight, na.rm = TRUE) * 12 / 1e6,
      sum(final_2025$gas_piped_cost_annual   * final_2025$weight, na.rm = TRUE)       / 1e6,
      sum(final_2025$gas_bottled_cost_annual * final_2025$weight, na.rm = TRUE)       / 1e6,
      sum(final_2025$thermal_cost_annual     * final_2025$weight, na.rm = TRUE)       / 1e6
    ), 1)
  ) %>% print(width = Inf)
  
  list(final_2025         = final_2025,
       hbs_design         = hbs_design,
       crosscheck         = crosscheck,
       coicop_dict        = coicop_dict,
       coicop_dict_d3     = coicop_dict_d3,
       utilities_dict     = utilities_dict,
       division_dict      = division_dict,
       division_to_coicop = division_to_coicop,
       crosswalk          = crosswalk,
       # raw diaries kept for old 02 / 03 until their review is done
       SCRTD1_2025        = SCRTD1_2025,
       SCRTD2_2025        = SCRTD2_2025,
       SCRTD3_2025        = SCRTD3_2025,
       SCRT4_2025         = SCRT4_2025)
}


# Step8.9 BUILD THE CACHE ----
vat_build_cache <- function() {
  
  t0 <- Sys.time()
  build_fingerprint <- vat_fingerprint()
  cache <- list()
  
  # Step8.1 VAT rate year tabs (read once) ----
  rates <- setNames(
    lapply(model_years, function(y) read_vat_rates_year(path_vat_rates, y)),
    as.character(model_years))
  year_check <- check_vat_year_tables(rates)
  print(year_check, row.names = FALSE)
  if (any(year_check$status != "OK")) {
    stop("VAT rate year tabs failed the check (see table above)", call. = FALSE)
  }
  cache$vat_rates_by_year <- rates
  cache$year_check        <- year_check
  
  # Step8.2 Workbook sheets check ----
  required_sheets <- c("VAT_mapping_import", "energy_parameters",
                       "projection_parameters", "distribution_parameters",
                       "growth_inputs", "model_settings",
                       "coicop_dict", "coicop_dict_d3", "utilities_dict",
                       "division_dict", "division_to_coicop", "crosswalk")
  ref_sheets  <- readxl::excel_sheets(ref_file)
  miss_sheets <- setdiff(required_sheets, ref_sheets)
  if (length(miss_sheets) > 0) {
    stop("Sheets missing from ", basename(ref_file), ": ",
         paste(miss_sheets, collapse = ", "), call. = FALSE)
  }
  
  # Step8.3 Parameter sheets (read once) ----
  rd <- function(sheet) readxl::read_excel(ref_file, sheet = sheet)
  cache$energy_parameters       <- rd("energy_parameters")
  cache$projection_parameters   <- rd("projection_parameters")
  cache$growth_inputs           <- rd("growth_inputs")
  cache$model_settings          <- rd("model_settings")
  cache$distribution_parameters <- rd("distribution_parameters")
  for (s in c("energy_params_sim", "energy_params_base")) {
    if (s %in% ref_sheets) cache[[s]] <- rd(s)
  }
  
  # max_expenditure_income_ratio (old 06, Step1)
  ms <- cache$model_settings
  mx <- suppressWarnings(as.numeric(
    ms$proposed_value[ms$parameter == "max_expenditure_income_ratio"]))
  if (length(mx) != 1L || !is.finite(mx) || mx <= 0) {
    stop("model_settings: max_expenditure_income_ratio must be positive",
         call. = FALSE)
  }
  cache$max_exp_income_ratio <- mx
  
  # Distribution parameters: columns 'parameter' and 'value' (or
  # 'proposed_value'); atkinson_epsilons "0.2, 0.7, 1.2" or one row each
  dp <- cache$distribution_parameters
  names(dp) <- tolower(trimws(names(dp)))
  val_col <- intersect(c("value", "proposed_value"), names(dp))[1]
  if (!"parameter" %in% names(dp) || is.na(val_col)) {
    stop("distribution_parameters: needs columns 'parameter' and 'value'",
         call. = FALSE)
  }
  dp_get <- function(p) {
    v <- suppressWarnings(as.numeric(dp[[val_col]][dp$parameter == p][1]))
    if (!is.finite(v)) stop("distribution_parameters: ", p, " not numeric",
                            call. = FALSE)
    v
  }
  eps_txt <- as.character(dp[[val_col]][dp$parameter == "atkinson_epsilons"])
  eps <- suppressWarnings(as.numeric(unlist(strsplit(eps_txt, "[,;[:space:]]+"))))
  eps <- eps[is.finite(eps)]
  if (length(eps) == 0) stop("atkinson_epsilons has no numeric values",
                             call. = FALSE)
  cache$dist_params <- list(alpha_eq           = dp_get("alpha_eq"),
                            beta_eq            = dp_get("beta_eq"),
                            poverty_line_share = dp_get("poverty_line_share"),
                            atkinson_epsilons  = eps)
  
  # Step8.4 Household data preparation (old 01) ----
  hbs <- new.env()
  load(path_hbs_rdata, envir = hbs)
  need <- c("hhold_2025", "outgoing_2025", "SCRTD1_2025", "SCRTD2_2025",
            "SCRTD3_2025", "SCRT4_2025")
  miss_obj <- setdiff(need, ls(hbs))
  if (length(miss_obj) > 0) {
    stop(basename(path_hbs_rdata), " is missing: ", paste(miss_obj, collapse = ", "),
         call. = FALSE)
  }
  cache <- c(cache, vat_prepare_household(hbs, ref_file))
  rm(hbs)
  
  # Step8.5 EXPENDITURE ROWS WITHOUT RATES (old 02, Step 2) ----
  # Rows, costs and labels do not depend on VAT rates: built once here.
  # dplyr code kept as in old 02 so row order and values are identical.
  # vat_map_year() (VAT_Engine.R) attaches the rates of any year.
  
  final_2025     <- cache$final_2025
  coicop_dict    <- cache$coicop_dict
  coicop_dict_d3 <- cache$coicop_dict_d3 %>% mutate(chelt = as.character(chelt))
  
  d3_decomposed_divisions <- c("A.05", "A.06", "A.07", "A.09", "A.13")
  d1_cols <- names(final_2025)[grepl("^d1_", names(final_2025))]
  d2_cols <- names(final_2025)[grepl("^d2_", names(final_2025))]
  d3_cols <- names(final_2025)[grepl("^d3_", names(final_2025))]
  base_cols <- c("ID", "weight", "coicop_cat", "division", "coicop_code",
                 "label_en", "row_type", "cost_month", "cost_annual")
  
  # Step8.5.1 Household D3 totals by division ----
  d3_raw_hh_totals <- final_2025 %>%
    select(ID, all_of(d3_cols)) %>%
    pivot_longer(cols = all_of(d3_cols), names_to = "d3_variable",
                 values_to = "cost_month") %>%
    mutate(chelt = sub("^d3_", "", d3_variable),
           cost_month = replace_na(cost_month, 0)) %>%
    filter(cost_month > 0) %>%
    left_join(coicop_dict_d3 %>% select(chelt, coicop_cat, vat_scope), by = "chelt") %>%
    filter(vat_scope == "IN_SCOPE", coicop_cat %in% d3_decomposed_divisions) %>%
    group_by(ID, coicop_cat) %>%
    summarise(d3_total_month = sum(cost_month, na.rm = TRUE), .groups = "drop")
  
  # Step8.5.2 Scale factors to cap D3 at the NA aggregate ----
  d3_scale_factors <- final_2025 %>%
    select(ID, A.05 = na05, A.06 = na06, A.07 = na07, A.09 = na09, A.13 = na13) %>%
    pivot_longer(cols = c(A.05, A.06, A.07, A.09, A.13),
                 names_to = "coicop_cat", values_to = "na_cost_month") %>%
    mutate(na_cost_month = replace_na(na_cost_month, 0)) %>%
    left_join(d3_raw_hh_totals, by = c("ID", "coicop_cat")) %>%
    mutate(d3_total_month = replace_na(d3_total_month, 0),
           scale_factor = case_when(d3_total_month == 0             ~ 1,
                                    d3_total_month <= na_cost_month ~ 1,
                                    TRUE ~ na_cost_month / d3_total_month)) %>%
    select(ID, coicop_cat, na_cost_month, scale_factor)
  
  cat("\nHouseholds scaled down by division (D3 exceeded na):\n")
  d3_scale_factors %>%
    filter(scale_factor < 1) %>%
    group_by(coicop_cat) %>%
    summarise(hh_scaled = n(), min_scale = round(min(scale_factor), 3),
              avg_scale = round(mean(scale_factor), 3), .groups = "drop") %>%
    print(width = Inf)
  
  # Step8.5.3 D3 product rows ----
  d3_product_long <- final_2025 %>%
    select(ID, weight, all_of(d3_cols)) %>%
    pivot_longer(cols = all_of(d3_cols), names_to = "d3_variable",
                 values_to = "cost_month") %>%
    mutate(chelt = sub("^d3_", "", d3_variable),
           cost_month = replace_na(cost_month, 0)) %>%
    filter(cost_month > 0) %>%
    left_join(coicop_dict_d3 %>%
                select(chelt, coicop_cat, division, vat_scope, label_en),
              by = "chelt") %>%
    filter(vat_scope == "IN_SCOPE", coicop_cat %in% d3_decomposed_divisions) %>%
    left_join(d3_scale_factors %>% select(ID, coicop_cat, scale_factor),
              by = c("ID", "coicop_cat")) %>%
    mutate(cost_month  = cost_month * scale_factor,
           cost_annual = cost_month * 12,
           row_type    = "d3_product") %>%
    select(ID, weight, coicop_cat, division, coicop_code = chelt, label_en,
           row_type, cost_month, cost_annual)
  
  cat("\nD3 product rows by division:\n")
  d3_product_long %>%
    group_by(coicop_cat) %>%
    summarise(products = n_distinct(coicop_code), records = n(),
              weighted_mln = round(sum(cost_annual * weight, na.rm = TRUE) / 1e6, 1),
              .groups = "drop") %>%
    print(width = Inf)
  
  # Step8.5.4 Residual rows A.05, A.06, A.07, A.09 ----
  d3_hh_division_totals <- d3_product_long %>%
    filter(coicop_cat != "A.13") %>%
    group_by(ID, coicop_cat) %>%
    summarise(d3_cost_month = sum(cost_month, na.rm = TRUE), .groups = "drop")
  
  d3_residual_long <- final_2025 %>%
    select(ID, weight, A.05 = na05, A.06 = na06, A.07 = na07, A.09 = na09) %>%
    pivot_longer(cols = c(A.05, A.06, A.07, A.09),
                 names_to = "coicop_cat", values_to = "na_cost_month") %>%
    mutate(na_cost_month = replace_na(na_cost_month, 0)) %>%
    left_join(d3_hh_division_totals, by = c("ID", "coicop_cat")) %>%
    mutate(d3_cost_month  = replace_na(d3_cost_month, 0),
           residual_month = pmax(na_cost_month - d3_cost_month, 0)) %>%
    filter(residual_month > 0) %>%
    mutate(cost_month  = residual_month,
           cost_annual = residual_month * 12,
           coicop_code = paste0(coicop_cat, ".RES"),
           label_en    = paste0(coicop_cat, " residual (D3-derived rate)"),
           division    = paste0(coicop_cat, " residual"),
           row_type    = "residual") %>%
    select(all_of(base_cols))
  
  cat("\nResidual rows by division:\n")
  d3_residual_long %>%
    group_by(coicop_cat) %>%
    summarise(households = n_distinct(ID),
              weighted_mln = round(sum(cost_annual * weight, na.rm = TRUE) / 1e6, 1),
              .groups = "drop") %>%
    print(width = Inf)
  
  # Step8.5.5 Flat aggregate rows A.03, A.04, A.08, A.10, A.11 (less d2), A.12 ----
  food_out_long_temp <- final_2025 %>%
    select(ID, weight, all_of(d2_cols)) %>%
    pivot_longer(cols = all_of(d2_cols), names_to = "d2_variable",
                 values_to = "cost_month") %>%
    mutate(coicop_code = sub("^d2_", "", d2_variable),
           cost_month  = replace_na(cost_month, 0)) %>%
    filter(cost_month > 0)
  
  d2_hh_totals <- food_out_long_temp %>%
    group_by(ID) %>%
    summarise(d2_cost_month = sum(cost_month, na.rm = TRUE), .groups = "drop")
  
  flat_na_long <- final_2025 %>%
    select(ID, weight, A.03 = na03, A.04 = na04, A.08 = na08,
           A.10 = na10, A.11 = na11, A.12 = na12) %>%
    pivot_longer(cols = c(A.03, A.04, A.08, A.10, A.11, A.12),
                 names_to = "coicop_cat", values_to = "cost_month") %>%
    left_join(d2_hh_totals, by = "ID") %>%
    mutate(d2_cost_month = replace_na(d2_cost_month, 0),
           cost_month = case_when(coicop_cat == "A.11" ~
                                    pmax(cost_month - d2_cost_month, 0),
                                  TRUE ~ cost_month)) %>%
    select(-d2_cost_month) %>%
    filter(!is.na(cost_month), cost_month > 0) %>%
    mutate(cost_annual = cost_month * 12,
           coicop_code = coicop_cat,
           division    = paste0(coicop_cat, " flat aggregate"),
           label_en    = paste0(coicop_cat, " flat aggregate"),
           row_type    = "flat_aggregate") %>%
    select(all_of(base_cols))
  
  cat("\nFlat aggregate rows by division:\n")
  flat_na_long %>%
    group_by(coicop_cat) %>%
    summarise(households = n_distinct(ID),
              weighted_mln = round(sum(cost_annual * weight, na.rm = TRUE) / 1e6, 1),
              .groups = "drop") %>%
    print(width = Inf)
  
  # Step8.5.6 Food at home rows (d1) ----
  food_home_long <- final_2025 %>%
    select(ID, weight, all_of(d1_cols)) %>%
    pivot_longer(cols = all_of(d1_cols), names_to = "d1_variable",
                 values_to = "cost_month") %>%
    mutate(coicop_code = sub("^d1_", "", d1_variable),
           cost_month  = replace_na(cost_month, 0)) %>%
    filter(cost_month > 0) %>%
    left_join(coicop_dict %>% select(code, label_en, division),
              by = c("coicop_code" = "code")) %>%
    mutate(coicop_cat  = case_when(division %in% c("Alcoholic Beverages", "Tobacco") ~ "A.02",
                                   TRUE ~ "A.01"),
           cost_annual = cost_month * 12,
           row_type    = "d1_product") %>%
    select(all_of(base_cols))
  
  # Step8.5.7 Food at home residual (na01c minus diary A.01) ----
  food_diary_hh_totals <- food_home_long %>%
    filter(coicop_cat == "A.01") %>%
    group_by(ID) %>%
    summarise(diary_cost_month = sum(cost_month, na.rm = TRUE), .groups = "drop")
  
  food_residual_long <- final_2025 %>%
    select(ID, weight, na01c) %>%
    left_join(food_diary_hh_totals, by = "ID") %>%
    mutate(diary_cost_month = replace_na(diary_cost_month, 0),
           residual_month   = pmax(na01c - diary_cost_month, 0)) %>%
    filter(residual_month > 0) %>%
    mutate(coicop_cat  = "A.01",
           division    = "Food at home residual",
           coicop_code = "A.01.RES",
           label_en    = "Food at home residual (diary-derived rate)",
           row_type    = "residual",
           cost_month  = residual_month,
           cost_annual = residual_month * 12) %>%
    select(all_of(base_cols))
  
  cat("\nFood residual rows:", nrow(food_residual_long), "\n")
  cat("Food residual weighted (million LCU):",
      round(sum(food_residual_long$cost_annual * food_residual_long$weight,
                na.rm = TRUE) / 1e6, 1), "\n")
  
  # Step8.5.8 Food away from home rows (d2) ----
  food_out_long <- food_out_long_temp %>%
    left_join(coicop_dict %>% select(code, label_en, division),
              by = c("coicop_code" = "code")) %>%
    mutate(coicop_cat  = "A.11",
           cost_annual = cost_month * 12,
           row_type    = "d2_product") %>%
    select(all_of(base_cols))
  
  # Step8.5.9 Combine (same order as old 02) and reconcile ----
  long_base <- bind_rows(food_home_long, food_residual_long, food_out_long,
                         d3_product_long, d3_residual_long, flat_na_long)
  
  cat("\nlong_base summary by division and row type:\n")
  long_base %>%
    group_by(coicop_cat, row_type) %>%
    summarise(rows = n(),
              weighted_mln = round(sum(cost_annual * weight, na.rm = TRUE) / 1e6, 1),
              .groups = "drop") %>%
    arrange(coicop_cat, row_type) %>%
    print(n = Inf, width = Inf)
  
  na_totals <- final_2025 %>%
    summarise(A.05 = sum(na05 * weight * 12, na.rm = TRUE),
              A.06 = sum(na06 * weight * 12, na.rm = TRUE),
              A.07 = sum(na07 * weight * 12, na.rm = TRUE),
              A.09 = sum(na09 * weight * 12, na.rm = TRUE),
              A.13 = sum(na13 * weight * 12, na.rm = TRUE)) %>%
    pivot_longer(everything(), names_to = "coicop_cat", values_to = "na_mln") %>%
    mutate(na_mln = round(na_mln / 1e6, 1))
  
  cat("\nReconciliation - coverage must be 100%:\n")
  long_base %>%
    filter(coicop_cat %in% d3_decomposed_divisions) %>%
    group_by(coicop_cat) %>%
    summarise(long_mln = round(sum(cost_annual * weight, na.rm = TRUE) / 1e6, 1),
              .groups = "drop") %>%
    left_join(na_totals, by = "coicop_cat") %>%
    mutate(diff_mln = long_mln - na_mln,
           coverage_pct = round(100 * long_mln / na_mln, 2)) %>%
    print(width = Inf)
  
  cache$long_base <- long_base
  
  # Step8.6 ENERGY SPEND BY HOUSEHOLD (old 03, Steps 4.2 and 6.1) ----
  # Only monthly spending from SCRT4 is cached. kWh, m3 and VAT depend on the
  # prices in energy_parameters, so they are computed at run time (VAT_Engine.R).
  # SCRT4_2025 is taken from the cache (Step8.4), not from the global session.
  if (is.null(cache$SCRT4_2025)) {
    stop("SCRT4_2025 missing from the cache (Step8.4)", call. = FALSE)
  }
  cache$energy_spend <- energy_build_spend(cache$SCRT4_2025)
  cat("\nEnergy spend rows: electricity", nrow(cache$energy_spend$elec),
      "| piped gas", nrow(cache$energy_spend$gas_piped),
      "| bottled gas", nrow(cache$energy_spend$gas_bottled), "\n")
  
  
  # Step8.7 BUSINESS AS USUAL 2025-2029 ----
  # Done: VAT mapping (old 02) for every year with the year-tab rates.
  # To add: energy (03), tables (04), projection (05), distribution (06).
  assign("vat_rates_by_year", cache$vat_rates_by_year, envir = globalenv())
  cache$bau_by_year <- list()
  for (y in model_years) {
    r <- get_vat_rates(y)
    m <- vat_map_year(r$vat_excel, long_base, final_2025, y, first_reform_year,
                      vat_excel_raw = r$vat_excel_raw)
    cache$bau_by_year[[as.character(y)]] <- list(
      hh_vat                 = m$hh_vat,
      agg_dict               = m$agg_dict,
      d3_residual_rates      = m$d3_residual_rates,
      food_residual_vat_rate = m$food_residual_vat_rate,
      totals                 = m$totals)
  }
  cat("\nBAU VAT mapping by year (weighted, million LCU):\n")
  bind_rows(lapply(cache$bau_by_year, `[[`, "totals")) %>%
    mutate(across(-Year, ~ round(., 1))) %>%
    print(width = Inf)
  
  
  # Step8.8 Save ----
  cache$settings <- list(model_years = model_years, base_year = base_year,
                         first_reform_year = first_reform_year,
                         price_basis = price_basis, built_at = Sys.time())
  if (!identical(build_fingerprint, vat_fingerprint()))
    stop("Input files or preparation scripts changed during the cache build. Rerun initialization.", call. = FALSE)
  saveRDS(cache, path_vat_cache_file)
  saveRDS(build_fingerprint, path_vat_fingerprint)
  
  cat("\nCache built in",
      round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1), "sec\n")
  cache
}


# Step9 LOAD OR BUILD ----

engine_file <- file.path(path_vat_scripts, "VAT_Engine.R")
if (!file.exists(engine_file)) stop("Not found: ", engine_file, call. = FALSE)
source(engine_file, local = FALSE)            # functions only

export_file <- file.path(path_vat_scripts, "VAT_Export.R")
if (file.exists(export_file)) source(export_file, local = FALSE)   # Excel writers only

if (isTRUE(force_rebuild) || !vat_cache_is_valid()) {
  cat("VAT cache missing or out of date: building...\n")
  vat_cache <- vat_build_cache()
} else {
  cat("VAT cache valid: loading", path_vat_cache_file, "\n")
  vat_cache <- readRDS(path_vat_cache_file)
}

# Step9.1 Cached objects under their old names ----
list2env(vat_cache[setdiff(names(vat_cache), "settings")], envir = globalenv())

# Step9.2 Mapping for the simulation year (old 02): no Excel read ----
r_sim <- get_vat_rates(simulation_year)
m_sim <- vat_map_year(r_sim$vat_excel, long_base, final_2025, simulation_year,
                      first_reform_year, vat_excel_raw = r_sim$vat_excel_raw,
                      verbose = TRUE)
vat_excel_raw    <- r_sim$vat_excel_raw
vat_excel        <- m_sim$vat_excel
long_coicop_2025 <- m_sim$long_coicop_2025
hh_vat           <- m_sim$hh_vat
vat_full         <- m_sim$vat_full
agg_dict         <- m_sim$agg_dict

# Step9.3 Energy (old 03) for the simulation year ----
# Prices are read from the Excel file at every run, so a price change needs
# no cache rebuild.
ep_now <- read_energy_params(ref_file)
use_bau_file <- exists("bau_ref_file") && is.character(bau_ref_file) &&
  file.exists(bau_ref_file)
epb_now <- if (use_bau_file) read_energy_params(bau_ref_file) else ep_now

en <- energy_map_year(energy_spend, hh_vat, final_2025, ep_now, epb_now,
                      r_sim$vat_excel_raw, simulation_year, first_reform_year,
                      verbose = TRUE)
list2env(en, envir = globalenv())

# Step9.4 Tables (old 04) for the simulation year ----
# Runs only when VAT_Engine.R contains vat_tables_year() (Part 3).
if (exists("vat_tables_year", mode = "function")) {
  tb <- vat_tables_year(long_coicop_2025, final_2025, en$hh_vat_corrected,
                        en$fiscal_simulation, en$energy_elec_phys,
                        en$energy_gas_phys, simulation_year)
  list2env(tb, envir = globalenv())
} else {
  cat("Tables (old 04) skipped: vat_tables_year() not in VAT_Engine.R yet\n")
}

# Step10 EXPORT PREPARED OPERATIONAL DATA ----
# This file is the independent application's data source. Do not serialize
# survey designs, raw diary tables, legacy annual mappings or functions.
vat_publish_prepared <- function(cache, fingerprint, destination) {
  required <- c("final_2025", "long_base", "energy_spend", "vat_rates_by_year",
                "division_dict", "coicop_dict", "coicop_dict_d3")
  optional <- c("utilities_dict", "division_to_coicop", "crosswalk", "coicop_class",
                "energy_parameters", "projection_parameters", "growth_inputs",
                "distribution_parameters", "model_settings", "dist_params",
                "max_exp_income_ratio", "year_check", "energy_params_sim", "energy_params_base")
  missing <- setdiff(required, names(cache))
  missing <- unique(c(missing, required[vapply(required, function(nm) is.null(cache[[nm]]), logical(1))]))
  if (length(missing))
    stop("Prepared data are incomplete: ", paste(missing, collapse = ", "), call. = FALSE)
  bundle <- list(schema = "VAT-prepared-v2", settings = cache$settings,
                 fingerprint = fingerprint,
                 data = cache[intersect(c(required, optional), names(cache))])
  # Write and read back a temporary file before replacing the published RDS.
  tmp <- tempfile("vat_prepared_", tmpdir = dirname(destination), fileext = ".rds")
  backup <- tempfile("vat_prepared_backup_", tmpdir = dirname(destination), fileext = ".rds")
  on.exit(unlink(tmp), add = TRUE)
  saveRDS(bundle, tmp, compress = "gzip")
  check <- readRDS(tmp)
  # Some table classes contain transient external pointers; validate the
  # serialized schema, metadata and core dimensions rather than pointer identity.
  if (!identical(check$schema, bundle$schema) ||
      !identical(check$settings, bundle$settings) ||
      !identical(check$fingerprint, bundle$fingerprint) ||
      !identical(names(check$data), names(bundle$data)) ||
      !identical(lapply(check$data, dim), lapply(bundle$data, dim)))
    stop("Prepared RDS read-back failed.", call. = FALSE)
  rm(check)
  had_old <- file.exists(destination)
  if (had_old && !file.rename(destination, backup))
    stop("Cannot replace prepared data (close any application using the file): ", destination, call. = FALSE)
  if (!file.rename(tmp, destination)) {
    if (had_old && !file.rename(backup, destination))
      stop("Cannot publish prepared data. Previous file retained at: ", backup, call. = FALSE)
    stop("Cannot publish prepared data: ", destination, call. = FALSE)
  }
  if (had_old) unlink(backup)
  invisible(destination)
}
vat_prepared_fingerprint <- readRDS(path_vat_fingerprint)
if (!identical(vat_prepared_fingerprint, vat_fingerprint()))
  stop("Inputs changed since cache preparation. Rerun initialization.", call. = FALSE)
# An optional class dictionary is used only if it is actually in the workbook.
if ("coicop_class" %in% readxl::excel_sheets(ref_file))
  vat_cache$coicop_class <- readxl::read_excel(ref_file, sheet = "coicop_class")
vat_publish_prepared(vat_cache, vat_prepared_fingerprint, path_vat_prepared)
cat("Prepared operational data saved: ", path_vat_prepared, "\n", sep = "")

force_rebuild <- FALSE

cat("================================================================\n")
cat("InitialLoad-Module.R COMPLETE\n")
cat("  Model root:      ", path_vat_model, "\n")
cat("  Years:           ", paste(range(model_years), collapse = "-"), "\n")
cat("  Simulation year: ", simulation_year, "\n")
cat("  Price basis:     ", price_basis, "\n")
cat("  First reform yr: ", first_reform_year, "\n")
cat("  final_2025 rows: ", nrow(final_2025), "\n")
cat("  long_base rows:  ", nrow(long_base), "\n")
cat("  Cached objects:  ", length(vat_cache), "\n")
cat("================================================================\n")


# II.PIT ------------------------------------------------------------------
# InitialLoad-Module.R ----


library(tidyverse)
library(readxl)
library(reshape2)
library(data.table)
library(plyr)
library(readr)

# Step1 DATA PREPARATION PATH AND INPUT FILES ----
# Detect the PIT project root independently of Part I (VAT).
pit_find_project_root <- function() {
  valid_root <- function(p) {
    dir.exists(file.path(p, "Data", "PIT", "ProcessedData")) &&
      file.exists(file.path(p, "Scripts", "PIT", "TaxCalculator.R")) &&
      file.exists(file.path(p, "Scripts", "PIT", "TaxCalculator_IALS.R"))
  }
  
  # Optional explicit override (no VAT settings required).
  override <- Sys.getenv("PIT_MODEL_ROOT", unset = "")
  if (nzchar(override)) {
    p <- normalizePath(override, winslash = "/", mustWork = FALSE)
    if (!valid_root(p)) stop("Invalid PIT_MODEL_ROOT: ", p, call. = FALSE)
    return(p)
  }
  
  # Search from a directory (or script file) upwards to the project root.
  find_up <- function(p) {
    if (!is.character(p) || length(p) != 1L || is.na(p) ||
        !nzchar(p) || !file.exists(p)) return(NULL)
    p <- normalizePath(p, winslash = "/", mustWork = TRUE)
    if (!dir.exists(p)) p <- dirname(p)
    repeat {
      if (valid_root(p)) return(p)
      parent <- dirname(p)
      if (identical(parent, p)) return(NULL)
      p <- parent
    }
  }
  
  # 1. Script location when using source() or sys.source().
  for (fr in rev(sys.frames())) {
    for (nm in c("ofile", "file")) {
      root <- find_up(get0(nm, envir = fr, inherits = FALSE))
      if (!is.null(root)) return(root)
    }
  }
  
  # 2. Script location when using Rscript.
  args <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  for (a in args) {
    root <- find_up(sub("^--file=", "", a))
    if (!is.null(root)) return(root)
  }
  
  # 3. Active RStudio script when running selected lines / Part II only.
  if (requireNamespace("rstudioapi", quietly = TRUE) &&
      rstudioapi::isAvailable()) {
    doc <- tryCatch(rstudioapi::getActiveDocumentContext()$path,
                    error = function(e) "")
    root <- find_up(doc)
    if (!is.null(root)) return(root)
  }
  
  # 4. Current working directory and its parents.
  root <- find_up(getwd())
  if (!is.null(root)) return(root)
  
  stop("Cannot locate the PIT project root. Expected Data/PIT/ProcessedData ",
       "and both TaxCalculator scripts under Scripts/PIT.\n",
       "Current working directory: ", getwd(), "\n",
       "Open the project script in RStudio or set PIT_MODEL_ROOT.",
       call. = FALSE)
}

path_pit_model <- pit_find_project_root()
setwd(path_pit_model)
message("PIT project root: ", path_pit_model)

# Optional data preparation (not run by default): Warining !! This operation can be very slow !
source(file.path(path_pit_model, "Scripts", "PIT", "DataPrep", "DataPrep.R"))

growth_factors   <- readr::read_csv("Data/PIT/ProcessedData/growth_factors.csv")
macro_indicators <- readxl::read_excel("Data/PIT/ProcessedData/macro_indicators.xlsx")

local({
  options(scipen = 999)
  data.table::setDTthreads(max(1L, parallel::detectCores(logical = TRUE) - 1L))
  
  # Step2 PATHS AND RUN SETTINGS ----
  INIT_PIT_VERSION <- "Version_Dec_2026_NoCET_UTC_v2"
  cache_build_id <- paste0(format(Sys.time(), "%Y%m%d_%H%M%OS6"), "_",
                           sample.int(1000000000L, 1L))
  
  cache_tag <- Sys.getenv("PIT_CACHE_TAG", unset = "dev")
  cache_tag <- gsub("[^A-Za-z0-9_\\-]", "_", cache_tag)
  
  pit_long_data_path <- "Data/PIT/ProcessedData/PIT_27112026.rds"
  # Older input file, if needed:
  # pit_long_data_path <- "Data/PIT/ProcessedData/PIT_26092026.rds"
  
  pit_parameters_path   <- "Data/PIT/ProcessedData/pit_simulation_parameters.xlsx"
  growth_factors_path   <- "Data/PIT/ProcessedData/growth_factors.csv"
  macro_indicators_path <- "Data/PIT/ProcessedData/macro_indicators.xlsx"
  taxcalculator_script  <- "Scripts/PIT/TaxCalculator.R"
  fast_sim_script       <- "Scripts/PIT/TaxCalculator_IALS.R"
  
  cache_dir <- file.path("Data", "PIT", "Cache")
  cache_output_path <- file.path(cache_dir, paste0("PIT_BU_cache_", cache_tag, ".RData"))
  
  required_paths <- c(
    pit_long_data_path,
    pit_parameters_path,
    growth_factors_path,
    macro_indicators_path,
    taxcalculator_script,
    fast_sim_script
  )
  missing_paths <- required_paths[!file.exists(required_paths)]
  if (length(missing_paths) > 0L) {
    stop("Missing required file(s): ", paste(missing_paths, collapse = ", "))
  }
  
  dir.create(dirname(cache_output_path), recursive = TRUE, showWarnings = FALSE)
  
  message("============================================================")
  message("InitialLoad-Module started: ", INIT_PIT_VERSION, " (IALS21 only, no CET18)")
  message("Cache tag: ", cache_tag)
  message("Metadata cache output: ", cache_output_path)
  message("Growth factors source: ", growth_factors_path)
  message("Macro indicators source: ", macro_indicators_path)
  message("Start time: ", format(Sys.time(), "%Y-%m-%d %H:%M:%OS3"))
  message("============================================================")
  
  growth_factors_base <- data.table::as.data.table(data.table::copy(growth_factors))
  macro_base          <- data.table::as.data.table(data.table::copy(macro_indicators))
  
  message("Growth factors rows: ", nrow(growth_factors_base), "; columns: ", ncol(growth_factors_base))
  message("Macro indicators rows: ", nrow(macro_base), "; columns: ", ncol(macro_base))
  
  # Step3 HELPER FUNCTIONS ----
  
  # Step3.1 UNIVERSAL TAX CREDIT PARAMETER VALIDATION ----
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
  
  # Step3.2 DATA PREPARATION HELPERS ----
  normalize_code <- function(x) {
    toupper(trimws(as.character(x)))
  }
  
  to_numeric_fast <- function(x) {
    if (is.numeric(x)) return(as.numeric(x))
    if (is.factor(x)) x <- as.character(x)
    if (is.logical(x)) return(as.numeric(x))
    if (inherits(x, "integer64")) return(as.numeric(x))
    x <- trimws(as.character(x))
    x <- gsub("%", "", x, fixed = TRUE)
    x <- gsub(",", "", x, fixed = TRUE)
    x <- gsub(" ", "", x, fixed = TRUE)
    suppressWarnings(as.numeric(x))
  }
  
  add_missing_numeric_cols <- function(x, cols) {
    for (cc in cols) {
      if (!cc %in% names(x)) x[, (cc) := 0.0]
    }
    x[]
  }
  
  read_pit_parameter_excel <- function(path) {
    x <- readxl::read_excel(path, col_names = TRUE)
    required_cols <- c("Year", "Regime", "PolicyParameter", "Descriptions",
                       "Parameters", "Value")
    missing_cols <- setdiff(required_cols, names(x))
    if (length(missing_cols) > 0L) {
      stop("The PIT parameter Excel file must contain columns: ",
           paste(required_cols, collapse = ", "),
           ". Missing: ", paste(missing_cols, collapse = ", "))
    }
    # Keep the current policy parameter schema, in workbook column order.
    parameter_cols <- intersect(names(x), c(required_cols, "AdditionalInfo"))
    x <- data.table::as.data.table(x[, parameter_cols, drop = FALSE])
    x[, Year := as.integer(to_numeric_fast(Year))]
    x[, Value := to_numeric_fast(Value)]
    x[, Regime := as.character(Regime)]
    x[, PolicyParameter := as.character(PolicyParameter)]
    x[, Descriptions := as.character(Descriptions)]
    x[, Parameters := as.character(Parameters)]
    if ("AdditionalInfo" %in% names(x)) x[, AdditionalInfo := as.character(AdditionalInfo)]
    x[]
  }
  
  standardize_growth_factors <- function(growth_dt) {
    growth_dt <- data.table::as.data.table(data.table::copy(growth_dt))
    names(growth_dt) <- trimws(as.character(names(growth_dt)))
    
    year_idx <- which(tolower(names(growth_dt)) == "year")[1]
    if (is.na(year_idx)) stop("growth_factors.csv is missing required column: Year")
    names(growth_dt)[year_idx] <- "Year"
    
    scenario_idx <- which(tolower(names(growth_dt)) == "scenario")
    if (length(scenario_idx) > 0L) names(growth_dt)[scenario_idx[1]] <- "Scenario"
    
    id_cols   <- intersect(c("Year", "Scenario"), names(growth_dt))
    code_cols <- setdiff(names(growth_dt), id_cols)
    if (length(code_cols) == 0L) stop("growth_factors.csv has no income-code columns.")
    
    normalized_code_cols <- normalize_code(code_cols)
    duplicated_codes <- normalized_code_cols[duplicated(normalized_code_cols)]
    if (length(duplicated_codes) > 0L) {
      stop("Duplicate income-code columns after cleaning names: ",
           paste(unique(duplicated_codes), collapse = ", "))
    }
    
    new_names <- names(growth_dt)
    new_names[match(code_cols, new_names)] <- normalized_code_cols
    names(growth_dt) <- new_names
    growth_dt[, Year := as.integer(to_numeric_fast(Year))]
    for (cc in normalized_code_cols) growth_dt[, (cc) := to_numeric_fast(get(cc))]
    
    growth_long_dt <- data.table::melt(
      growth_dt,
      id.vars = "Year",
      measure.vars = normalized_code_cols,
      variable.name = "codsur_cdc",
      value.name = "growth_factor",
      variable.factor = FALSE
    )
    growth_long_dt[, codsur_cdc := normalize_code(codsur_cdc)]
    growth_long_dt[, growth_factor := to_numeric_fast(growth_factor)]
    data.table::setkey(growth_long_dt, Year, codsur_cdc)
    growth_long_dt[]
  }
  
  standardize_macro_data <- function(macro_dt) {
    macro_dt <- data.table::as.data.table(data.table::copy(macro_dt))
    names(macro_dt) <- trimws(as.character(names(macro_dt)))
    
    year_idx <- which(tolower(names(macro_dt)) == "year")[1]
    if (is.na(year_idx)) stop("macro_indicators.xlsx is missing required column: Year")
    names(macro_dt)[year_idx] <- "Year"
    
    gdp_candidates <- c("Nominal_GDP", "nominal_gdp", "NOMINAL_GDP", "GDP", "gdp",
                        "NominalGDP", "nominalGDP")
    gdp_idx <- which(tolower(names(macro_dt)) %in% tolower(gdp_candidates))[1]
    if (is.na(gdp_idx)) {
      stop("macro_indicators.xlsx is missing a nominal GDP column. Expected one of: ",
           paste(gdp_candidates, collapse = ", "))
    }
    names(macro_dt)[gdp_idx] <- "Nominal_GDP"
    
    pit_candidates <- c("PIT", "pit", "Personal_Income_Tax", "personal_income_tax")
    pit_idx <- which(tolower(names(macro_dt)) %in% tolower(pit_candidates))[1]
    if (!is.na(pit_idx)) names(macro_dt)[pit_idx] <- "PIT"
    
    macro_dt[, Year := as.integer(to_numeric_fast(Year))]
    macro_dt[, Nominal_GDP := to_numeric_fast(Nominal_GDP)]
    if ("PIT" %in% names(macro_dt)) {
      macro_dt[, PIT := to_numeric_fast(PIT)]
    } else {
      macro_dt[, PIT := NA_real_]
    }
    
    macro_dt <- macro_dt[!is.na(Year) & !is.na(Nominal_GDP), .(Year, Nominal_GDP, PIT)]
    if (nrow(macro_dt) == 0L) stop("macro_indicators.xlsx has no valid Year/Nominal_GDP rows after cleaning.")
    if (any(duplicated(macro_dt$Year))) {
      stop("macro_indicators.xlsx has duplicated Year values: ",
           paste(unique(macro_dt$Year[duplicated(macro_dt$Year)]), collapse = ", "))
    }
    data.table::setkey(macro_dt, Year)
    macro_dt[]
  }
  
  # CAP_GAIN and NON_RES columns in growth_factors.csv are not IALS21 income codes,
  # so they are excluded from the income-code lookup.
  make_growth_multiplier_table <- function(growth_long_dt, base_year, target_year, codes_needed) {
    growth_long_dt <- data.table::as.data.table(growth_long_dt)
    base_year   <- as.integer(base_year)
    target_year <- as.integer(target_year)
    codes_needed <- normalize_code(codes_needed)
    codes_needed <- unique(codes_needed[!is.na(codes_needed) & nzchar(codes_needed)])
    
    if (length(codes_needed) == 0L) {
      return(data.table::data.table(codsur_cdc = character(), growth_multiplier = numeric()))
    }
    
    codes_needed    <- setdiff(codes_needed, c("CAP_GAIN", "NON_RES"))
    available_codes <- sort(unique(growth_long_dt$codsur_cdc))
    missing_codes   <- setdiff(codes_needed, available_codes)
    if (length(missing_codes) > 0L) {
      stop("Growth factors are missing income-code column(s): ", paste(missing_codes, collapse = ", "))
    }
    
    if (target_year < base_year) {
      return(data.table::data.table(
        codsur_cdc = codes_needed,
        growth_multiplier = rep(1.0, length(codes_needed))
      ))
    }
    
    required_years  <- seq(from = base_year, to = target_year, by = 1L)
    available_years <- sort(unique(growth_long_dt$Year))
    missing_years   <- setdiff(required_years, available_years)
    if (length(missing_years) > 0L) {
      stop("growth_factors.csv is missing required year row(s): ", paste(missing_years, collapse = ", "))
    }
    
    growth_window <- growth_long_dt[Year >= base_year & Year <= target_year & codsur_cdc %chin% codes_needed]
    expected_n <- length(required_years)
    counts_dt  <- growth_window[, .(n_years = .N), by = .(codsur_cdc)]
    short_codes <- counts_dt[n_years != expected_n, codsur_cdc]
    missing_count_codes <- setdiff(codes_needed, counts_dt$codsur_cdc)
    bad_codes <- unique(c(short_codes, missing_count_codes))
    if (length(bad_codes) > 0L) {
      stop("Missing growth factor year values for income code(s): ",
           paste(bad_codes, collapse = ", "),
           " between base year ", base_year, " and target year ", target_year, ".")
    }
    
    growth_window[, .(growth_multiplier = prod(growth_factor)), by = .(codsur_cdc)]
  }
  
  clean_pit_runtime_objects <- function() {
    runtime_objects <- c(
      "dt", "MACRO_FISCAL_INDICATORS",
      "pit_simulation_parameters_raw", "pit_simulation_parameters_updated",
      "SimulationYear", "simulation_year", "SimulationRunID",
      "forecast_horizon", "scenario_years", "scenarios", "horizon_end_year",
      "taxcalc_mode", "taxcalc_selected_only", "PIT_CACHE", "PIT_INITIAL_CACHE",
      "PIT_FAST_YEAR", "PIT_BU_long_dt", "PIT_SIM_long_dt", "PIT_BU_dt",
      "PIT_SIM_dt", "PIT_BU_selected", "PIT_SIM_selected", "PIT_BU_taxpayer_dt",
      "PIT_SIM_taxpayer_dt", "PIT_taxpayer_wide_dt", "pit_long_grown_dt",
      "pit_long_base_dt", "taxpayer_common", "dt_work", "merged_PIT_BU_SIM_fast",
      "PIT_summary_fast_lcu_dt", "merged_PIT_BU_SIM", "merged_PIT_BU_SIM_final",
      "pit_summary_df", "pit_summary_df_final", "pit_income_type_year_table",
      "pit_income_type_year_table_final", "pit_nace_sector_table",
      "pit_nace_sector_table_final", "re_effects_final",
      "pit_decile_distribution_bu_sim", "pit_decile_distribution_bu_sim_raw",
      "pit_centile_distribution_bu_sim", "pit_result_bins_bu_sub",
      "pit_result_bins_sim_sub", "structure_gross_inc", "structure_pit",
      "long_df", "long_df_pit", "taxcalculator_elapsed_seconds",
      "aggregation_elapsed_seconds", "taxcalculator_finished_at",
      "aggregation_finished_at", "IALS21_AGG_REF"
    )
    rm(list = intersect(runtime_objects, ls(envir = .GlobalEnv)), envir = .GlobalEnv)
    gc(FALSE)
  }
  
  prepare_fast_year_base <- function(dt_base, growth_long_dt, base_year, target_year) {
    DT <- data.table::copy(dt_base)
    data.table::setDT(DT)
    
    required_cols <- c("tinsal_cds", "codsur_cdc", "gross_income")
    missing_cols <- setdiff(required_cols, names(DT))
    if (length(missing_cols) > 0L) {
      stop("Input long PIT data is missing column(s): ", paste(missing_cols, collapse = ", "))
    }
    
    DT[, tinsal_cds := as.character(tinsal_cds)]
    DT[, codsur_cdc := normalize_code(codsur_cdc)]
    DT[, gross_income := to_numeric_fast(gross_income)]
    DT[is.na(gross_income), gross_income := 0.0]
    
    numeric_cols <- c("sumsc_p_cur_SAL", "sumsc_m_cur_SAL", "sumsc_sm_cur_SAL",
                      "sumsc_n_cur_SAL", "sumsc_h_cur_SAL", "percentile", "decile")
    add_missing_numeric_cols(DT, numeric_cols)
    for (cc in numeric_cols) DT[, (cc) := to_numeric_fast(get(cc))]
    
    if (!"nace_2" %in% names(DT)) DT[, nace_2 := NA_character_]
    if (!"location_cdc" %in% names(DT)) DT[, location_cdc := NA_character_]
    DT[, cod_fiscal := tinsal_cds]
    
    growth_multiplier_dt <- make_growth_multiplier_table(
      growth_long_dt = growth_long_dt,
      base_year = base_year,
      target_year = target_year,
      codes_needed = DT[, unique(codsur_cdc)]
    )
    DT[growth_multiplier_dt, growth_multiplier := i.growth_multiplier, on = .(codsur_cdc)]
    
    missing_growth_after_join <- DT[is.na(growth_multiplier), unique(codsur_cdc)]
    if (length(missing_growth_after_join) > 0L) {
      stop("Missing joined growth multiplier for income code(s): ",
           paste(missing_growth_after_join, collapse = ", "))
    }
    
    DT[, gross_income_grown := gross_income * growth_multiplier]
    taxpayer_base_dt <- DT[
      ,
      .(
        total_gross_income = sum(gross_income_grown, na.rm = TRUE),
        wage_gross_income  = sum(gross_income_grown[codsur_cdc == "SAL"], na.rm = TRUE),
        inv_gross_income   = sum(gross_income_grown[codsur_cdc != "SAL"], na.rm = TRUE),
        bus_gross_income   = 0.0,
        total_ssc = 0.0,
        total_per_exemption = 0.0,
        decile_group  = suppressWarnings(as.integer(decile[which.max(!is.na(decile))])),
        centile_group = suppressWarnings(as.integer(percentile[which.max(!is.na(percentile))])),
        nace_2       = as.character(nace_2[which.max(!is.na(nace_2))]),
        location_cdc = as.character(location_cdc[which.max(!is.na(location_cdc))])
      ),
      by = .(cod_fiscal)
    ]
    
    taxpayer_base_dt[is.na(decile_group), decile_group := 1L]
    taxpayer_base_dt[is.na(centile_group), centile_group := 1L]
    taxpayer_base_dt[, decile_group  := pmax(1L, pmin(10L,  as.integer(decile_group)))]
    taxpayer_base_dt[, centile_group := pmax(1L, pmin(100L, as.integer(centile_group)))]
    taxpayer_base_dt[, taxpayer_id := .I]
    data.table::setcolorder(taxpayer_base_dt, c("taxpayer_id", "cod_fiscal"))
    
    map_dt <- taxpayer_base_dt[, .(cod_fiscal, taxpayer_id)]
    data.table::setkey(map_dt, cod_fiscal)
    data.table::setkey(DT, cod_fiscal)
    DT[map_dt, taxpayer_id := i.taxpayer_id]
    
    sal_base_dt <- DT[
      codsur_cdc == "SAL",
      .(
        taxpayer_id,
        gross_income_grown,
        sumsc_p_cur_SAL  = data.table::fifelse(is.na(sumsc_p_cur_SAL),  0.0, sumsc_p_cur_SAL),
        sumsc_m_cur_SAL  = data.table::fifelse(is.na(sumsc_m_cur_SAL),  0.0, sumsc_m_cur_SAL),
        sumsc_sm_cur_SAL = data.table::fifelse(is.na(sumsc_sm_cur_SAL), 0.0, sumsc_sm_cur_SAL),
        sumsc_n_cur_SAL  = data.table::fifelse(is.na(sumsc_n_cur_SAL),  0.0, sumsc_n_cur_SAL),
        sumsc_h_cur_SAL  = data.table::fifelse(is.na(sumsc_h_cur_SAL),  0.0, sumsc_h_cur_SAL)
      )
    ]
    nonsal_base_dt <- DT[codsur_cdc != "SAL", .(taxpayer_id, codsur_cdc, gross_income_grown)]
    
    list(
      taxpayer_base_dt = taxpayer_base_dt,
      sal_base_dt = sal_base_dt,
      nonsal_base_dt = nonsal_base_dt
    )
  }
  
  # Step4 LOAD PIT DATA AND EXCEL PARAMETERS ----
  message("Reading PIT microdata RDS: ", pit_long_data_path)
  dt_base <- data.table::as.data.table(readRDS(pit_long_data_path))
  
  pit_code_map <- c(
    "DIV" = "DIVA", "DIV A" = "DIVA", "DOBB" = "DOB",
    "DOBBA" = "DOB", "DON P" = "DONPF", "PLA" = "PL", "SALA" = "SAL"
  )
  
  if (!"codsur_cdc" %in% names(dt_base)) stop("PIT microdata is missing required column: codsur_cdc")
  dt_base[, codsur_cdc := toupper(trimws(as.character(codsur_cdc)))]
  
  codes_before_standardization <- dt_base[codsur_cdc %in% names(pit_code_map), .N, by = codsur_cdc][order(codsur_cdc)]
  if (nrow(codes_before_standardization) > 0L) {
    message("PIT income-code aliases found before standardization:")
    print(codes_before_standardization)
  } else {
    message("No PIT income-code aliases from pit_code_map were found.")
  }
  
  dt_base[codsur_cdc %in% names(pit_code_map), codsur_cdc := unname(pit_code_map[codsur_cdc])]
  message("PIT income codes after standardization:")
  print(sort(unique(dt_base$codsur_cdc)))
  message("PIT observation count by standardized income code:")
  print(dt_base[, .N, by = codsur_cdc][order(codsur_cdc)])
  
  message("Standardizing growth factors imported at the top")
  growth_long_dt <- standardize_growth_factors(growth_factors_base)
  message("Standardizing macro indicators imported at the top")
  macro_base <- standardize_macro_data(macro_base)
  
  message("Reading PIT parameter Excel: ", pit_parameters_path)
  pit_params_raw <- read_pit_parameter_excel(pit_parameters_path)
  
  base_year <- attr(dt_base, "base_year")
  if (is.null(base_year) || is.na(base_year)) {
    if ("Year" %in% names(dt_base)) {
      base_year <- min(to_numeric_fast(dt_base$Year), na.rm = TRUE)
    } else {
      base_year <- min(growth_long_dt$Year, na.rm = TRUE)
    }
  }
  base_year <- as.integer(base_year)
  
  parameter_years <- sort(unique(pit_params_raw$Year))
  parameter_years <- parameter_years[!is.na(parameter_years)]
  if (length(parameter_years) == 0L) stop("No valid years found in ", pit_parameters_path)
  # Step4.1 UNIVERSAL TAX CREDIT VALIDATION ----
  pit_utc_validate_parameters(pit_params_raw, parameter_years, "Excel BU parameters")
  # The fast cache maps the same original taxpayer ID to taxpayer_id.
  if (!"tinsal_cds" %in% names(dt_base)) stop("PIT microdata is missing tinsal_cds.")
  salary_ids <- dt_base[codsur_cdc == "SAL", as.character(tinsal_cds)]
  if (anyNA(salary_ids) || any(!nzchar(trimws(salary_ids)))) {
    stop("SAL records must have valid tinsal_cds IDs for the annual universal_tax_credit.")
  }
  rm(salary_ids)
  
  cache_years_env <- Sys.getenv("PIT_CACHE_YEARS", unset = "")
  if (nzchar(cache_years_env)) {
    years_to_cache <- as.integer(trimws(unlist(strsplit(cache_years_env, ",", fixed = TRUE))))
    years_to_cache <- years_to_cache[!is.na(years_to_cache) & years_to_cache %in% parameter_years]
    if (length(years_to_cache) == 0L) {
      stop("PIT_CACHE_YEARS was set, but none of those years exist in the parameter table. ",
           "Available years: ", paste(parameter_years, collapse = ", "))
    }
  } else {
    years_to_cache <- parameter_years
  }
  
  message("Base year: ", base_year)
  message("Years to cache: ", paste(years_to_cache, collapse = ", "))
  message("Number of PIT microdata rows: ", nrow(dt_base))
  message("Number of unique PIT income codes after standardization: ", data.table::uniqueN(dt_base$codsur_cdc))
  
  # Step5 IALS21 DECILE AND CENTILE RANKING ----
  # Ranking income = IALS21 gross income per taxpayer (all income codes, base year).
  message("Step5 - Ranking taxpayers on IALS21 gross income (no CET18)...")
  dt_base[, tinsal_cds := as.character(tinsal_cds)]
  rank_dt <- dt_base[, .(ials_gross = sum(to_numeric_fast(gross_income), na.rm = TRUE)), by = .(tinsal_cds)]
  rank_dt[, decile_new  := as.integer(dplyr::ntile(ials_gross, 10L))]
  rank_dt[, centile_new := as.integer(dplyr::ntile(ials_gross, 100L))]
  
  data.table::setkey(rank_dt, tinsal_cds)
  data.table::setkey(dt_base, tinsal_cds)
  dt_base[rank_dt, `:=`(decile = i.decile_new, percentile = i.centile_new)]
  
  decile_check <- dt_base[!is.na(decile), .(
    n_rows = .N,
    taxpayers = data.table::uniqueN(tinsal_cds)
  ), by = .(decile)][order(decile)]
  message("Step5 OK - ranked taxpayers: ", format(nrow(rank_dt), big.mark = ","),
          " | decile distribution (IALS21 rows):")
  print(decile_check)
  
  rm(rank_dt, decile_check)
  gc(FALSE)
  
  # Step6 RUN BU AND CREATE FAST-YEAR CACHES ----
  fast_year_files <- list()
  year_metadata <- list()
  pit_by_year_table <- data.table::data.table()
  initial_total_start <- Sys.time()
  
  for (yy in years_to_cache) {
    yy <- as.integer(yy)
    message("Creating TRUE FAST cache for year: ", yy)
    clean_pit_runtime_objects()
    
    run_id <- paste0("INIT_BU_", yy, "_", format(Sys.time(), "%Y%m%d_%H%M%OS3"), "_",
                     sample.int(1000000000L, 1L))
    
    assign("dt", data.table::copy(dt_base), envir = .GlobalEnv)
    assign("growth_factors", data.table::copy(growth_factors_base), envir = .GlobalEnv)
    assign("MACRO_FISCAL_INDICATORS", data.table::copy(macro_base), envir = .GlobalEnv)
    assign("pit_simulation_parameters_raw", data.table::copy(pit_params_raw), envir = .GlobalEnv)
    assign("pit_simulation_parameters_updated", data.table::copy(pit_params_raw), envir = .GlobalEnv)
    assign("SimulationYear", yy, envir = .GlobalEnv)
    assign("simulation_year", yy, envir = .GlobalEnv)
    assign("SimulationRunID", run_id, envir = .GlobalEnv)
    assign("taxcalc_mode", "BU_ONLY", envir = .GlobalEnv)
    assign("taxcalc_selected_only", TRUE, envir = .GlobalEnv)
    
    tax_time <- system.time({
      source(taxcalculator_script, local = .GlobalEnv)
    })
    
    if (!exists("PIT_taxpayer_wide_dt", envir = .GlobalEnv)) {
      stop("TaxCalculator.R did not create PIT_taxpayer_wide_dt for year ", yy)
    }
    
    wide_dt <- data.table::as.data.table(data.table::copy(get("PIT_taxpayer_wide_dt", envir = .GlobalEnv)))
    total_pit_bu_lcu <- wide_dt[, sum(pitax_bu, na.rm = TRUE)]
    nominal_gdp_lcu  <- macro_base[Year == yy, Nominal_GDP][1]
    official_pit_lcu <- macro_base[Year == yy, PIT][1]
    
    if (is.na(nominal_gdp_lcu) || nominal_gdp_lcu == 0) {
      stop("macro_indicators.xlsx has missing or zero Nominal_GDP for year ", yy,
           ". Cannot calculate PIT as share of GDP.")
    }
    
    # total_pit_bu_lcu is in LCU, Nominal_GDP is in MDL mln.
    pit_share_gdp_pct <- (total_pit_bu_lcu / 1e6) / nominal_gdp_lcu * 100
    official_pit_share_gdp_pct <- if (length(official_pit_lcu) > 0L && !is.na(official_pit_lcu)) {
      official_pit_lcu / nominal_gdp_lcu * 100
    } else {
      NA_real_
    }
    
    message("Preparing selected-year SIM base for year ", yy)
    prep_time <- system.time({
      fast_base <- prepare_fast_year_base(
        dt_base = dt_base,
        growth_long_dt = growth_long_dt,
        base_year = base_year,
        target_year = yy
      )
    })
    
    map_dt <- fast_base$taxpayer_base_dt[, .(cod_fiscal, taxpayer_id)]
    data.table::setkey(map_dt, cod_fiscal)
    data.table::setkey(wide_dt, cod_fiscal)
    wide_dt[map_dt, taxpayer_id := i.taxpayer_id]
    
    bu_wide_dt <- wide_dt[
      !is.na(taxpayer_id),
      .(taxpayer_id, cod_fiscal, wages_pit_bu, investment_pit_bu, business_pit_bu, pitax_bu)
    ]
    
    PIT_FAST_YEAR <- list(
      cache_version = INIT_PIT_VERSION,
      cache_build_id = cache_build_id,
      cache_tag = cache_tag,
      year = yy,
      created_at = Sys.time(),
      SimulationRunID = run_id,
      taxcalculator_elapsed_seconds = as.numeric(tax_time[["elapsed"]]),
      prep_elapsed_seconds = as.numeric(prep_time[["elapsed"]]),
      taxpayer_base_dt = fast_base$taxpayer_base_dt,
      sal_base_dt = fast_base$sal_base_dt,
      nonsal_base_dt = fast_base$nonsal_base_dt,
      bu_wide_dt = bu_wide_dt,
      macro_indicators = data.table::copy(macro_base)
    )
    
    MACRO_FISCAL_INDICATORS <- data.table::copy(macro_base)
    growth_factors <- data.table::copy(growth_factors_base)
    
    fast_year_path <- file.path("Data", "PIT", "Cache", paste0("PIT_FAST_", cache_tag, "_", yy, ".RData"))
    
    compress_mode <- Sys.getenv("PIT_FAST_COMPRESS", unset = "FALSE")
    compress_arg <- if (toupper(compress_mode) %in% c("FALSE", "NO", "0")) FALSE else compress_mode
    
    save(PIT_FAST_YEAR, MACRO_FISCAL_INDICATORS, growth_factors,
         file = fast_year_path, compress = compress_arg)
    file_size_mb <- file.info(fast_year_path)$size / 1024^2
    
    pit_by_year_table <- data.table::rbindlist(
      list(
        pit_by_year_table,
        data.table::data.table(
          Year = yy,
          Total_PIT_BU_LCU = total_pit_bu_lcu,
          Total_PIT_BU_LCU_Mil = total_pit_bu_lcu / 1e6,
          Nominal_GDP_LCU = nominal_gdp_lcu,
          Official_PIT_LCU = official_pit_lcu,
          PIT_BU_Share_GDP_Pct = pit_share_gdp_pct,
          Official_PIT_Share_GDP_Pct = official_pit_share_gdp_pct,
          Tax_Seconds = as.numeric(tax_time[["elapsed"]]),
          Prep_Seconds = as.numeric(prep_time[["elapsed"]]),
          Fast_Cache_MB = file_size_mb
        )
      ),
      use.names = TRUE,
      fill = TRUE
    )
    
    fast_year_files[[as.character(yy)]] <- fast_year_path
    year_metadata[[as.character(yy)]] <- list(
      year = yy,
      fast_year_path = fast_year_path,
      file_size_mb = file_size_mb,
      taxcalculator_elapsed_seconds = as.numeric(tax_time[["elapsed"]]),
      prep_elapsed_seconds = as.numeric(prep_time[["elapsed"]]),
      taxpayers = nrow(fast_base$taxpayer_base_dt),
      sal_rows = nrow(fast_base$sal_base_dt),
      nonsal_rows = nrow(fast_base$nonsal_base_dt)
    )
    
    message("Finished TRUE FAST cache for ", yy,
            ". Tax seconds: ", round(as.numeric(tax_time[["elapsed"]]), 2),
            "; prep seconds: ", round(as.numeric(prep_time[["elapsed"]]), 2),
            "; file MB: ", round(file_size_mb, 1))
  }
  
  # Step7 TOTAL PIT AND PIT AS A SHARE OF GDP ----
  data.table::setorder(pit_by_year_table, Year)
  pit_by_year_table_display <- data.table::copy(pit_by_year_table)
  pit_by_year_table_display[, `:=`(
    Total_PIT_BU_LCU = round(Total_PIT_BU_LCU, 2),
    Total_PIT_BU_LCU_Mil = round(Total_PIT_BU_LCU_Mil, 2),
    Nominal_GDP_LCU = round(Nominal_GDP_LCU, 2),
    Official_PIT_LCU = round(Official_PIT_LCU, 2),
    PIT_BU_Share_GDP_Pct = round(PIT_BU_Share_GDP_Pct, 4),
    Official_PIT_Share_GDP_Pct = round(Official_PIT_Share_GDP_Pct, 4),
    Tax_Seconds = round(Tax_Seconds, 2),
    Prep_Seconds = round(Prep_Seconds, 2),
    Fast_Cache_MB = round(Fast_Cache_MB, 1)
  )]
  
  message("============================================================")
  message("BU PIT by year and PIT as share of GDP (unscaled TaxCalculator totals)")
  print(pit_by_year_table_display)
  message("============================================================")
  
  assign("initial_pit_by_year_table", data.table::copy(pit_by_year_table), envir = .GlobalEnv)
  
  # Step8 SAVE METADATA CACHE ----
  clean_pit_runtime_objects()
  MACRO_FISCAL_INDICATORS <- data.table::copy(macro_base)
  growth_factors <- data.table::copy(growth_factors_base)
  
  # growth_factors is kept in PIT_CACHE for the rate deltas of non-selected years
  # in Scripts/PIT/Calc-AggregationOfData.R.
  PIT_CACHE <- list(
    cache_version = INIT_PIT_VERSION,
    cache_build_id = cache_build_id,
    cache_tag = cache_tag,
    created_at = Sys.time(),
    growth_factors = data.table::copy(growth_factors_base),
    total_elapsed_seconds = as.numeric(difftime(Sys.time(), initial_total_start, units = "secs")),
    base_year = base_year,
    paths = list(
      pit_long_data_path = pit_long_data_path,
      growth_factors_path = growth_factors_path,
      macro_path = macro_indicators_path,
      macro_indicators_path = macro_indicators_path,
      pit_parameters_path = pit_parameters_path,
      taxcalculator_script = taxcalculator_script,
      fast_sim_script = fast_sim_script
    ),
    available_years = years_to_cache,
    pit_simulation_parameters_raw = pit_params_raw,
    pit_by_year_table = pit_by_year_table,
    fast_year_files = fast_year_files,
    year_metadata = year_metadata
  )
  
  PIT_INITIAL_CACHE <- PIT_CACHE
  save(PIT_CACHE, PIT_INITIAL_CACHE, MACRO_FISCAL_INDICATORS, growth_factors,
       file = cache_output_path, compress = "gzip")
  
  assign("PIT_CACHE", PIT_CACHE, envir = .GlobalEnv)
  assign("PIT_INITIAL_CACHE", PIT_INITIAL_CACHE, envir = .GlobalEnv)
  assign("MACRO_FISCAL_INDICATORS", MACRO_FISCAL_INDICATORS, envir = .GlobalEnv)
  assign("growth_factors", growth_factors, envir = .GlobalEnv)
  
  cache_size_mb <- file.info(cache_output_path)$size / 1024^2
  message("============================================================")
  message("InitialLoad-Module finished (IALS21 only, no CET18)")
  message("Saved metadata cache: ", normalizePath(cache_output_path, mustWork = FALSE))
  message("Metadata cache size MB: ", round(cache_size_mb, 1))
  message("Fast year files:")
  for (yy in names(fast_year_files)) {
    message("  ", yy, ": ", normalizePath(fast_year_files[[yy]], mustWork = FALSE))
  }
  message("Cache years: ", paste(years_to_cache, collapse = ", "))
  message("Total seconds: ", round(PIT_CACHE$total_elapsed_seconds, 2))
  message("============================================================")
  
  invisible(PIT_CACHE)
})