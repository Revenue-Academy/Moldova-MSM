# Scripts/PIT/CET18_Simulation.R ------------------------------------------
#
# PURPOSE:
#   CET18 reform simulation. Fully self-contained script.
#   Sourced at Shiny runtime AFTER TaxCalculator_SIM_Fast.R and
#   BEFORE Calc-AggregationOfData.R.
#   Can also be run standalone for testing.
#
# STEPS:
#   Step 1  Load libraries and set options
#   Step 2  Load CET18 microdata from RDS
#   Step 3  Load simulation parameters
#   Step 4  Load IALS21 data
#   Step 5  Set simulation year and extract policy parameters
#   Step 6  Compute scaling factors
#   Step 7  Coerce all CET18 numeric variables
#   Step 8  Compute formula baselines (Part A calibration)
#   Step 9  Build and print calibration table
#   Step 10 Apply capital gains reform delta (K section)
#   Step 11 Apply dividend reform delta (C section residents)
#   Step 12 Apply exemption scaling deltas (D section)
#   Step 13 Apply health insurance delta (E section)
#   Step 14 Compute DE simulation and full F chain
#   Step 15 Apply H8 dividend delta (non-resident dividends)
#   Step 16 Apply J section deltas (non-residents only)
#   Step 17 Verify all deltas
#   Step 18 Build combined calibration and reform summary table
#   Step 19 Build PIT breakdown table (withheld vs payable)
#   Step 20 Compute IALS21 dividend reform impact
#   Step 21 Build total PIT summary table (CET18 + IALS21)
#   Step 22 Build reform decomposition table
#   Step 23 Inject CET18 deltas into PIT_taxpayer_wide_dt
#   Step 24 Update pit_summary_df with corrected total PIT
#   Step 25 Build cet18_declaration_summary (separate table, NOT appended to income type)
#   Step 26 Assign all outputs to GlobalEnv and clean up
#
# KEY METHODOLOGICAL NOTES:
#   K8: k8_sim = k8_cur x (cg_rate_sim / cg_rate_bu)
#       Do NOT use (k6tot-k7tot) x cg_rate_sim - diverges +424%
#   DE: use de_cur as baseline - contains SFS adjustments beyond D7+E4
#       Apply only delta_d7 + delta_e1 on top
#   J:  use j2_cur as baseline - h7c4_cur understates actual withholding
#       Apply delta_j1 on top for NON-RESIDENTS ONLY
#   e4 variable in data: NOT CET18 form field E4 - completely ignored
#   Double counting: NEVER add c5c4_cur to IALS21 total
#   Total PIT = IALS21 withheld + CET18 F8 + CET18 J4 - F9 - J5
# -------------------------------------------------------------------------

ials21_data_path <- "Data/PIT/ProcessedData/PIT_27112026.rds"

# Step 1 Load libraries and set options ----

suppressPackageStartupMessages({
  library(data.table)
  library(dplyr)
  library(tibble)
  library(readxl)
})

options(scipen = 999)
data.table::setDTthreads(max(1L, parallel::detectCores(logical = TRUE) - 1L))

#CET18_SIM_START <- Sys.time()
CET18_SIM_START <- Sys.time()

# Step 0 Safety loader ----
# Reload PIT_FAST_YEAR if cleaned up by previous simulation run
if (!exists("PIT_FAST_YEAR", envir = .GlobalEnv)) {
  if (!is.null(tryCatch(get("PIT_CACHE", envir = .GlobalEnv), error = function(e) NULL))) {
    sim_yr_safe <- as.character(
      get("SimulationYear", envir = .GlobalEnv, inherits = FALSE) %||% 2027L
    )
    load(PIT_CACHE$fast_year_files[[sim_yr_safe]])
    message("Safety loader: PIT_FAST_YEAR reloaded for year ", sim_yr_safe)
  }
}


message("============================================================")
message("CET18_Simulation.R started")
message("Start time: ", format(CET18_SIM_START, "%Y-%m-%d %H:%M:%S"))
message("============================================================")


# Step 2 Load CET18 microdata from RDS ----

cet18_data_path <- "Data/CET18_26092026.rds"

if (!is.null(tryCatch(get("PIT_CACHE", envir = .GlobalEnv), error = function(e) NULL)) &&
    !is.null(get("PIT_CACHE", envir = .GlobalEnv)$cet18_slim)) {
  
  message("Step 2 - Using cet18_slim from PIT_CACHE (built by InitPIT.R)")
  df <- data.table::as.data.table(
    data.table::copy(get("PIT_CACHE", envir = .GlobalEnv)$cet18_slim)
  )
  
} else if (exists("cet18_dt", envir = .GlobalEnv)) {
  
  message("Step 2 - Using cet18_dt from .GlobalEnv")
  df <- data.table::as.data.table(get("cet18_dt", envir = .GlobalEnv))
  
} else if (file.exists(cet18_data_path)) {
  
  message("Step 2 - Loading CET18 from RDS: ", cet18_data_path)
  df <- data.table::as.data.table(readRDS(cet18_data_path))
  
} else {
  stop("Step 2 ERROR - CET18 data not found in PIT_CACHE, .GlobalEnv, or at: ",
       cet18_data_path)
}

df[["IDNP codificat"]] <- as.character(as.numeric(df[["IDNP codificat"]]))

message("Step 2 OK - CET18 rows: ", format(nrow(df), big.mark = ","),
        " | columns: ", ncol(df))


# Step 3 Load simulation parameters ----

pit_parameters_path <- "Data/pit_simulation_parameters.xlsx"

if (exists("pit_simulation_parameters_updated", envir = .GlobalEnv)) {
  message("Step 3 - Using pit_simulation_parameters_updated from .GlobalEnv (SIM)")
  params_sim_full <- data.table::as.data.table(
    get("pit_simulation_parameters_updated", envir = .GlobalEnv))
} else if (file.exists(pit_parameters_path)) {
  message("Step 3 - Reading SIM parameters from Excel: ", pit_parameters_path)
  params_sim_full <- data.table::as.data.table(
    readxl::read_excel(pit_parameters_path))
} else {
  stop("Step 3 ERROR - SIM parameters not found.")
}

if (exists("pit_simulation_parameters_raw", envir = .GlobalEnv)) {
  message("Step 3 - Using pit_simulation_parameters_raw from .GlobalEnv (BU)")
  params_raw_full <- data.table::as.data.table(
    get("pit_simulation_parameters_raw", envir = .GlobalEnv))
} else if (file.exists(pit_parameters_path)) {
  params_raw_full <- data.table::as.data.table(
    readxl::read_excel(pit_parameters_path))
} else {
  stop("Step 3 ERROR - BU parameters not found.")
}

params_sim_full[, Year  := as.integer(suppressWarnings(as.numeric(Year)))]
params_sim_full[, Value := suppressWarnings(as.numeric(Value))]
params_raw_full[, Year  := as.integer(suppressWarnings(as.numeric(Year)))]
params_raw_full[, Value := suppressWarnings(as.numeric(Value))]

message("Step 3 OK - parameters loaded. Years: ",
        paste(sort(unique(params_raw_full$Year)), collapse = ", "))


# Step 4 Load IALS21 data ----

#ials21_data_path <- "Data/PIT_26092026.rds"

#ials21_data_path <- "Data/PIT/ProcessedData/PIT_26092026.rds"


if (exists("IALS21_merged_cleaned_agg", envir = .GlobalEnv)) {
  message("Step 4 - Using IALS21_merged_cleaned_agg from .GlobalEnv")
  ials21 <- data.table::as.data.table(
    get("IALS21_merged_cleaned_agg", envir = .GlobalEnv))
} else if (file.exists(ials21_data_path)) {
  message("Step 4 - Loading IALS21 from: ", ials21_data_path)
  ials21 <- data.table::as.data.table(readRDS(ials21_data_path))
} else {
  message("Step 4 WARNING - IALS21 not found. DIVA reform delta set to 0.")
  ials21 <- data.table::data.table()
}

message("Step 4 OK - IALS21 rows: ", format(nrow(ials21), big.mark = ","))


# Step 5 Set simulation year and extract policy parameters ----

if (exists("SimulationYear", envir = .GlobalEnv)) {
  sim_year <- as.integer(get("SimulationYear", envir = .GlobalEnv))
} else {
  sim_year <- 2027L
  message("Step 5 - SimulationYear not in .GlobalEnv. Defaulting to 2027.")
}

base_year <- if (!is.null(tryCatch(get("PIT_CACHE", envir = .GlobalEnv)$base_year, error = function(e) NULL))) {
  as.integer(get("PIT_CACHE", envir = .GlobalEnv)$base_year)
} else {
  min(params_raw_full$Year, na.rm = TRUE)
}

params_bu_yr   <- params_raw_full[Year == sim_year]
params_sim_yr  <- params_sim_full[Year == sim_year]
params_base_yr <- params_raw_full[Year == base_year]

if (nrow(params_bu_yr) == 0L) {
  stop("Step 5 ERROR - no BU parameters for year ", sim_year,
       ". Available: ", paste(sort(unique(params_raw_full$Year)), collapse = ", "))
}

get_param <- function(params_dt, param_name, year, context) {
  vals <- params_dt[Parameters == param_name, Value]
  vals <- vals[!is.na(vals)]
  if (length(vals) == 0L)
    stop("Step 5 ERROR - missing parameter '", param_name,
         "' for year ", year, " in ", context)
  as.numeric(vals[length(vals)])
}

rate1_bu  <- get_param(params_bu_yr,  "rate1", sim_year, "BU")
rate1_sim <- get_param(params_sim_yr, "rate1", sim_year, "SIM")
pit_rate  <- rate1_bu

cg_rate_bu  <- get_param(params_bu_yr,  "cg_inclusion_rate", sim_year, "BU CG")
cg_rate_sim <- get_param(params_sim_yr, "cg_inclusion_rate", sim_year, "SIM CG")

rate_DIVA_bu  <- get_param(params_bu_yr,  "DIVA", sim_year, "BU DIVA")
rate_DIVA_sim <- get_param(params_sim_yr, "DIVA", sim_year, "SIM DIVA")

ins_prem_bu   <- get_param(params_bu_yr,   "ins_prem_art36_par6", sim_year,  "BU ins")
ins_prem_base <- get_param(params_base_yr, "ins_prem_art36_par6", base_year, "base ins")

per_ex_d1_sim   <- get_param(params_sim_yr,  "per_ex_art33_par1",     sim_year,  "SIM D1")
per_ex_d1_base  <- get_param(params_base_yr, "per_ex_art33_par1",     base_year, "base D1")
per_ex_d2_sim   <- get_param(params_sim_yr,  "per_ex_inc_art33_par2", sim_year,  "SIM D2")
per_ex_d2_base  <- get_param(params_base_yr, "per_ex_inc_art33_par2", base_year, "base D2")
ex_spouse_sim   <- get_param(params_sim_yr,  "ex_spouse_art34_par2",  sim_year,  "SIM D4")
ex_spouse_base  <- get_param(params_base_yr, "ex_spouse_art34_par2",  base_year, "base D4")
ex_dep_sim      <- get_param(params_sim_yr,  "ex_dep_art35_par1",     sim_year,  "SIM D5")
ex_dep_base     <- get_param(params_base_yr, "ex_dep_art35_par1",     base_year, "base D5")
ex_dep_dis_sim  <- get_param(params_sim_yr,  "ex_dep_dis_art35_par2", sim_year,  "SIM D6")
ex_dep_dis_base <- get_param(params_base_yr, "ex_dep_dis_art35_par2", base_year, "base D6")

message("Step 5 OK - SimulationYear: ", sim_year, " | base_year: ", base_year)
message("  rate1 BU / SIM            : ", rate1_bu,     " / ", rate1_sim)
message("  cg_inclusion_rate BU / SIM: ", cg_rate_bu,   " / ", cg_rate_sim)
message("  DIVA rate BU / SIM        : ", rate_DIVA_bu, " / ", rate_DIVA_sim)
message("  ins_prem_art36_par6 BU    : ", ins_prem_bu)


# Step 6 Compute scaling factors ----

scale_d1 <- per_ex_d1_sim  / per_ex_d1_base
scale_d2 <- per_ex_d2_sim  / per_ex_d2_base
scale_d4 <- ex_spouse_sim  / ex_spouse_base
scale_d5 <- ex_dep_sim     / ex_dep_base
scale_d6 <- ex_dep_dis_sim / ex_dep_dis_base
scale_e1 <- ins_prem_bu    / ins_prem_base

message("Step 6 OK - scaling factors:")
message("  D1:", round(scale_d1,4), " D2:", round(scale_d2,4),
        " D4:", round(scale_d4,4), " D5:", round(scale_d5,4),
        " D6:", round(scale_d6,4), " E1:", round(scale_e1,4))


# Step 7 Coerce all CET18 numeric variables ----

num_vars_cet18 <- c(
  "c1c3_cur","c1c4_cur","c2c3_cur","c2c4_cur",
  "c311c3_cur","c311c4_cur","c31c3_cur","c31c4_cur",
  "c321c3_cur","c321c4_cur","c322c3_cur","c322c4_cur",
  "c32c3_cur","c32c4_cur","c3c3_cur","c3c4_cur",
  "c4c3_cur","c4c4_cur","c5c3_cur","c5c4_cur",
  "d1_cur","d2_cur","d3_cur","d4_cur",
  "d5_cur","d6_cur","d7_cur","de_cur",
  "e1_cur","e2_cur","e3",
  "f1_cur","f2_cur","f3_cur","f4_cur",
  "f5_cur","f6_cur","f7_cur","f8_cur","f9_cur",
  "h1c3_cur","h1c4_cur","h2c3_cur","h2c4_cur",
  "h3c3_cur","h3c4_cur","h4c3_cur","h4c4_cur",
  "h5c3_cur","h5c4_cur","h6c3_cur","h6c4_cur",
  "h7c3_cur","h7c4_cur","h8c3_cur","h8c4_cur",
  "j1_cur","j2_cur","j3_cur","j4_cur","j5_cur",
  "k3tot_cur","k5tot_cur","k6tot_cur","k7tot_cur","k8_cur"
)

vars_present <- intersect(num_vars_cet18, names(df))
vars_missing <- setdiff(num_vars_cet18,  names(df))

if (length(vars_missing) > 0L) {
  message("Step 7 WARNING - fields not found, set to 0: ",
          paste(vars_missing, collapse = ", "))
  for (vv in vars_missing) df[, (vv) := 0.0]
}

df <- df |>
  dplyr::mutate(dplyr::across(
    dplyr::all_of(vars_present),
    ~ suppressWarnings(as.numeric(replace(as.character(.), is.na(.), "0")))
  )) |>
  data.table::as.data.table()

message("Step 7 OK - ", length(vars_present), " numeric fields coerced")


# Step 8 Compute formula baselines ----

s <- function(x) round(sum(x, na.rm = TRUE) / 1e6, 2)

if (!"k8_base" %in% names(df)) {
  df[, k8_base := pmax(k6tot_cur - k7tot_cur, 0) * 0.50]
}
if (!"c31c3_base" %in% names(df)) {
  df[, c31c3_base := c311c3_cur]
  df[, c32c3_base := c321c3_cur + c322c3_cur]
  df[, c3c3_base  := c31c3_base + c32c3_base]
  df[, c31c4_base := c311c4_cur]
  df[, c32c4_base := c321c4_cur + c322c4_cur]
  df[, c3c4_base  := c31c4_base + c32c4_base]
}
if (!"c5c3_base" %in% names(df)) {
  df[, c5c3_base := c1c3_cur + c2c3_cur + c3c3_base + c4c3_cur]
  df[, c5c4_base := c1c4_cur + c2c4_cur + c3c4_base + c4c4_cur]
}
if (!"d_personal_base" %in% names(df)) {
  df[, d_personal_base := dplyr::if_else(d2_cur > 0, d2_cur, d1_cur)]
  df[, d_spouse_base   := dplyr::if_else(d4_cur > 0, d4_cur, d3_cur)]
  df[, d7_base         := d_personal_base + d_spouse_base + d5_cur + d6_cur]
  df[, e4_base         := e1_cur + e2_cur + e3]
  df[, de_base         := d7_base + e4_base]
}
if (!"f1_base" %in% names(df)) {
  df[, f1_base := pmax(c5c3_base - de_base, 0)]
  df[, f3_base := pmax(f2_cur - f1_base, 0)]
  df[, f4_base := f1_base + f3_base]
  df[, f5_base := f4_base * pit_rate]
  df[, f6_base := f5_base - c5c4_base]
  df[, f8_base := pmax(f6_base - f7_cur, 0)]
  df[, f9_base := pmax(f7_cur  - f6_base, 0)]
}
if (!"h7c3_base" %in% names(df)) {
  df[, h7c3_base := h1c3_cur+h2c3_cur+h3c3_cur+h4c3_cur+h5c3_cur+h6c3_cur]
  df[, h7c4_base := h1c4_cur+h2c4_cur+h3c4_cur+h4c4_cur+h5c4_cur+h6c4_cur]
  df[, j1_base   := h7c3_base * pit_rate]
  df[, j2_base   := j1_base - h7c4_base]
  df[, j4_base   := pmax(j2_base - j3_cur, 0)]
  df[, j5_base   := pmax(j3_cur  - j2_base, 0)]
}

message("Step 8 OK - formula baselines ready")
message("  k8_cur   (MDL mln): ", s(df$k8_cur))
message("  f8_cur   (MDL mln): ", s(df$f8_cur))
message("  j4_cur   (MDL mln): ", s(df$j4_cur))
message("  c5c3_cur (MDL mln): ", s(df$c5c3_cur))


# Step 9 Build and print calibration table ----

make_calib_row <- function(label, formula_val, declared_val) {
  diff_mln <- round(formula_val - declared_val, 2)
  diff_pct <- ifelse(
    is.na(declared_val) | declared_val == 0, NA_real_,
    round((formula_val - declared_val) / abs(declared_val) * 100, 2))
  tibble::tibble(
    Category              = label,
    Formula_baseline_mln  = round(formula_val,  2),
    Original_declared_mln = round(declared_val, 2),
    Diff_mln              = diff_mln,
    Diff_pct              = diff_pct,
    Status = dplyr::case_when(
      is.na(diff_pct)      ~ "\u2014",
      abs(diff_pct) < 1    ~ "OK",
      abs(diff_pct) < 5    ~ "MINOR GAP",
      TRUE                 ~ "PROBLEM")
  )
}

hdr_c <- function(label) tibble::tibble(
  Category = label, Formula_baseline_mln = NA_real_,
  Original_declared_mln = NA_real_, Diff_mln = NA_real_,
  Diff_pct = NA_real_, Status = NA_character_)

calib_table <- dplyr::bind_rows(
  hdr_c("===== SECTION K ====="),
  make_calib_row("K8 = (K6-K7) x 50%",
                 s(df$k8_base),    s(df$k8_cur)),
  hdr_c("===== SECTION C - RESIDENTS ====="),
  make_calib_row("C1 col3 - Salary",
                 s(df$c1c3_cur),   s(df$c1c3_cur)),
  make_calib_row("C2 col3 - Capital gain",
                 s(df$c2c3_cur),   s(df$c2c3_cur)),
  make_calib_row("C3.1.1 col3 - Dividends",
                 s(df$c311c3_cur), s(df$c311c3_cur)),
  make_calib_row("C3.1 col3 = C3.1.1",
                 s(df$c31c3_base), s(df$c31c3_cur)),
  make_calib_row("C3.2.1 col3 - Interest",
                 s(df$c321c3_cur), s(df$c321c3_cur)),
  make_calib_row("C3.2.2 col3 - Royalty",
                 s(df$c322c3_cur), s(df$c322c3_cur)),
  make_calib_row("C3.2 col3 = C3.2.1+C3.2.2",
                 s(df$c32c3_base), s(df$c32c3_cur)),
  make_calib_row("C3 col3 = C3.1+C3.2",
                 s(df$c3c3_base),  s(df$c3c3_cur)),
  make_calib_row("C4 col3 - Other income",
                 s(df$c4c3_cur),   s(df$c4c3_cur)),
  make_calib_row("C5 col3 = C1+C2+C3+C4  TOTAL GROSS",
                 s(df$c5c3_base),  s(df$c5c3_cur)),
  make_calib_row("C5 col4 = C1w+C2w+C3w+C4w  TOTAL WITHHELD",
                 s(df$c5c4_base),  s(df$c5c4_cur)),
  hdr_c("===== SECTION D ====="),
  make_calib_row("D1 - Standard personal exemption",
                 s(df$d1_cur), s(df$d1_cur)),
  make_calib_row("D2 - Increased personal exemption",
                 s(df$d2_cur), s(df$d2_cur)),
  make_calib_row("D3 - Standard spouse exemption",
                 s(df$d3_cur), s(df$d3_cur)),
  make_calib_row("D4 - Increased spouse exemption",
                 s(df$d4_cur), s(df$d4_cur)),
  make_calib_row("D5 - Dependents",
                 s(df$d5_cur), s(df$d5_cur)),
  make_calib_row("D6 - Disabled dependents",
                 s(df$d6_cur), s(df$d6_cur)),
  make_calib_row("D7 = (D1orD2)+(D3orD4)+D5+D6  TOTAL EXEMPTIONS",
                 s(df$d7_base), s(df$d7_cur)),
  hdr_c("===== SECTION E ====="),
  make_calib_row("E1 - Health insurance premiums",
                 s(df$e1_cur), s(df$e1_cur)),
  make_calib_row("E2 - Social security contributions",
                 s(df$e2_cur), s(df$e2_cur)),
  make_calib_row("E3 - Other deductions (external source)",
                 s(df$e3),     s(df$e3)),
  make_calib_row("E4 = E1+E2+E3  TOTAL DEDUCTIONS",
                 s(df$e4_base),
                 s(df$e1_cur + df$e2_cur + df$e3)),
  hdr_c("===== FROM/DE ====="),
  make_calib_row("DE = D7+E4",
                 s(df$de_base), s(df$de_cur)),
  hdr_c("===== SECTION F ====="),
  make_calib_row("F1 = max(C5-DE, 0)",
                 s(df$f1_base), s(df$f1_cur)),
  make_calib_row("F2 - Donations (declared)",
                 s(df$f2_cur),  s(df$f2_cur)),
  make_calib_row("F3 = max(F2-F1, 0)",
                 s(df$f3_base), s(df$f3_cur)),
  make_calib_row("F4 = F1+F3  FINAL TAXABLE INCOME",
                 s(df$f4_base), s(df$f4_cur)),
  make_calib_row("F5 = F4 x 12%  GROSS PIT",
                 s(df$f5_base), s(df$f5_cur)),
  make_calib_row("F6 = F5-C5col4",
                 s(df$f6_base), s(df$f6_cur)),
  make_calib_row("F7 - Self-paid (declared)",
                 s(df$f7_cur),  s(df$f7_cur)),
  make_calib_row("F8 = max(F6-F7, 0)  TAX PAYABLE",
                 s(df$f8_base), s(df$f8_cur)),
  make_calib_row("F9 = max(F7-F6, 0)  OVERPAID",
                 s(df$f9_base), s(df$f9_cur)),
  hdr_c("===== SECTION H - NON-RESIDENTS ====="),
  make_calib_row("H1 col3 - Salary",
                 s(df$h1c3_cur), s(df$h1c3_cur)),
  make_calib_row("H2 col3 - Lease/rent",
                 s(df$h2c3_cur), s(df$h2c3_cur)),
  make_calib_row("H3 col3 - Capital gain",
                 s(df$h3c3_cur), s(df$h3c3_cur)),
  make_calib_row("H4 col3 - Interest",
                 s(df$h4c3_cur), s(df$h4c3_cur)),
  make_calib_row("H5 col3 - Royalty",
                 s(df$h5c3_cur), s(df$h5c3_cur)),
  make_calib_row("H6 col3 - Other",
                 s(df$h6c3_cur), s(df$h6c3_cur)),
  make_calib_row("H7 col3 = H1+H2+H3+H4+H5+H6  (H8 SEPARATE)",
                 s(df$h7c3_base), s(df$h7c3_cur)),
  make_calib_row("H7 col4 - Withheld",
                 s(df$h7c4_base), s(df$h7c4_cur)),
  make_calib_row("H8 col3 - Dividends (SEPARATE from H7)",
                 s(df$h8c3_cur),  s(df$h8c3_cur)),
  hdr_c("===== SECTION J ====="),
  make_calib_row("J1 = H7 x 12%  GROSS TAX Art.91",
                 s(df$j1_base), s(df$j1_cur)),
  make_calib_row("J2 = J1-H7col4",
                 s(df$j2_base), s(df$j2_cur)),
  make_calib_row("J3 - Self-paid (declared)",
                 s(df$j3_cur),  s(df$j3_cur)),
  make_calib_row("J4 = max(J2-J3, 0)  TAX PAYABLE",
                 s(df$j4_base), s(df$j4_cur)),
  make_calib_row("J5 = max(J3-J2, 0)  OVERPAID",
                 s(df$j5_base), s(df$j5_cur)),
  hdr_c("===== GRAND TOTAL PIT (CET18 only) ====="),
  make_calib_row("Total withheld (C5col4 + H7col4)",
                 s(df$c5c4_base) + s(df$h7c4_base),
                 s(df$c5c4_cur)  + s(df$h7c4_cur)),
  make_calib_row("Total payable (F8 + J4)",
                 s(df$f8_base) + s(df$j4_base),
                 s(df$f8_cur)  + s(df$j4_cur)),
  make_calib_row("TOTAL PIT CET18 = withheld + payable",
                 s(df$c5c4_base)+s(df$h7c4_base)+s(df$f8_base)+s(df$j4_base),
                 s(df$c5c4_cur) +s(df$h7c4_cur) +s(df$f8_cur) +s(df$j4_cur))
)

message("\n================================================================")
message(" Step 9 - CALIBRATION CHECK")
message(" Formula_baseline vs Original_declared")
message(" Status: OK = <1%  |  MINOR GAP = 1-5%  |  PROBLEM = >5%")
message("================================================================\n")
print(calib_table, n = Inf)

calib_summary <- calib_table |>
  dplyr::filter(!is.na(Status) & Status != "\u2014") |>
  dplyr::count(Status)

message("\n=== CALIBRATION SUMMARY ===")
print(calib_summary)

n_problems <- sum(calib_summary$n[calib_summary$Status == "PROBLEM"], na.rm = TRUE)
if (n_problems > 0L) {
  message("Step 9 WARNING: ", n_problems, " PROBLEM(s) - all expected (K8, J section).")
} else {
  message("Step 9 OK - calibration within acceptable tolerance.")
}


# Step 10 Apply capital gains reform delta (K section) ----

df[, k8_reform := k8_cur * (cg_rate_sim / cg_rate_bu)]
df[, delta_k8  := k8_reform - k8_cur]
df[, delta_c2  := delta_k8]

message("Step 10 OK - delta_k8 (MDL mln): ", s(df$delta_k8))


# Step 11 Apply dividend reform delta (C section residents) ----

# df[, delta_c311_withheld := dplyr::if_else(
#   c311c3_cur > 0,
#   c311c3_cur * (rate_DIVA_sim - rate_DIVA_bu),
#   0.0)]
# 
# df[, c5c3_sim := c5c3_cur + delta_c2]
# df[, c5c4_sim := c5c4_cur + delta_c311_withheld]
# 
# message("Step 11 OK - delta_c311_withheld (MDL mln): ", s(df$delta_c311_withheld))

# Step 11 Apply dividend reform delta (C section residents) ----
# Resident dividend withholding effect is ALREADY included in the IALS21 DIVA delta (Step 20).
# Setting to 0 here avoids double counting.

df[, delta_c311_withheld := 0.0]

df[, c5c3_sim := c5c3_cur + delta_c2]
df[, c5c4_sim := c5c4_cur + delta_c311_withheld]

message("Step 11 OK - delta_c311_withheld (MDL mln): ", s(df$delta_c311_withheld),
        " | resident dividends handled in Step 20 (IALS21 DIVA)")


# Step 12 Apply exemption scaling deltas (D section) ----

df[, d_personal_sim := dplyr::case_when(
  d2_cur > 0 ~ d2_cur * scale_d2,
  d1_cur > 0 ~ d1_cur * scale_d1,
  TRUE       ~ 0.0)]

df[, d_spouse_sim := dplyr::case_when(
  d4_cur > 0 ~ d4_cur * scale_d4,
  d3_cur > 0 ~ d3_cur * scale_d1,
  TRUE       ~ 0.0)]

df[, d5_sim   := d5_cur * scale_d5]
df[, d6_sim   := d6_cur * scale_d6]
df[, d7_sim   := d_personal_sim + d_spouse_sim + d5_sim + d6_sim]
df[, delta_d7 := d7_sim - d7_cur]

message("Step 12 OK - delta_d7 (MDL mln): ", s(df$delta_d7))


# Step 13 Apply health insurance delta (E section) ----

df[, e1_sim   := e1_cur * scale_e1]
df[, delta_e1 := e1_sim - e1_cur]

message("Step 13 OK - delta_e1 (MDL mln): ", s(df$delta_e1))


# Step 14 Compute DE simulation and full F chain ----
# Formula-to-formula: both baseline and simulation are computed with the same
# formula chain, so calibration gaps against declared values do not appear as reform effects.

df[, delta_de := delta_d7 + delta_e1]
df[, de_sim   := de_cur + delta_de]

# Baseline formula chain (BU rate)
df[, f1_bu_chain := pmax(c5c3_cur - de_cur, 0)]
df[, f3_bu_chain := pmax(f2_cur - f1_bu_chain, 0)]
df[, f5_bu_chain := (f1_bu_chain + f3_bu_chain) * rate1_bu]
df[, f6_bu_chain := f5_bu_chain - c5c4_cur]
df[, f8_bu_chain := pmax(f6_bu_chain - f7_cur, 0)]

# Simulation formula chain (SIM rate)
df[, f1_sim   := pmax(c5c3_sim - de_sim, 0)]
df[, f3_sim   := pmax(f2_cur - f1_sim, 0)]
df[, f4_sim   := f1_sim + f3_sim]
df[, f5_sim   := f4_sim * rate1_sim]
df[, f6_sim   := f5_sim - c5c4_sim]
df[, f8_sim   := pmax(f6_sim - f7_cur, 0)]
df[, f9_sim   := pmax(f7_cur - f6_sim, 0)]

# Change measured against the formula baseline, not against declared F8
df[, delta_f8 := f8_sim - f8_bu_chain]

message("Step 14 OK - F chain computed | delta_f8 (MDL mln): ", s(df$delta_f8))



# Step 15 Apply H8 dividend delta (non-resident dividends) ----

df[, delta_h8_withheld := dplyr::if_else(
  h8c3_cur > 0,
  h8c3_cur * (rate_DIVA_sim - rate_DIVA_bu),
  0.0)]

df[, h7c3_sim := h7c3_cur]
df[, h7c4_sim := h7c4_cur]

message("Step 15 OK - delta_h8_withheld (MDL mln): ", s(df$delta_h8_withheld))


# # Step 16 Apply J section deltas (non-residents only) ----
# 
# df[, is_nonresident := (j1_cur > 0 | h7c3_cur > 0 | h7c4_cur > 0)]
# 
# df[, delta_h3 := dplyr::if_else(
#   is_nonresident & h3c3_cur > 0,
#   h3c3_cur * (cg_rate_sim / cg_rate_bu - 1),
#   0.0)]
# 
# df[, delta_j1 := dplyr::if_else(is_nonresident, delta_h3 * rate1_sim, 0.0)]
# df[, j2_sim   := dplyr::if_else(is_nonresident, j2_cur + delta_j1, j2_cur)]
# df[, j4_sim   := dplyr::if_else(is_nonresident, pmax(j2_sim - j3_cur, 0), j4_cur)]
# df[, j5_sim   := dplyr::if_else(is_nonresident, pmax(j3_cur - j2_sim, 0), j5_cur)]
# df[, delta_j4 := j4_sim - j4_cur]
# 
# message("Step 16 OK - J section deltas applied")
# message("  non-residents : ", format(sum(df$is_nonresident, na.rm=TRUE), big.mark=","))
# message("  delta_j4 (MDL mln): ", s(df$delta_j4))

# Step 16 Apply J section deltas (non-residents only) ----

df[, is_nonresident := (j1_cur > 0 | h7c3_cur > 0 | h7c4_cur > 0)]

df[, delta_h3 := dplyr::if_else(
  is_nonresident & h3c3_cur > 0,
  h3c3_cur * (cg_rate_sim / cg_rate_bu - 1),
  0.0)]

df[, delta_j1 := dplyr::if_else(is_nonresident, delta_h3 * rate1_sim, 0.0)]

# Formula-to-formula deltas: declared J4/J5 differ from the formula (calibration gap),
# so the change is measured on the formula and added to the declared value.
df[, j4_formula_bu  := pmax(j2_cur - j3_cur, 0)]
df[, j4_formula_sim := pmax(j2_cur + delta_j1 - j3_cur, 0)]
df[, j5_formula_bu  := pmax(j3_cur - j2_cur, 0)]
df[, j5_formula_sim := pmax(j3_cur - (j2_cur + delta_j1), 0)]

df[, delta_j4 := dplyr::if_else(is_nonresident, j4_formula_sim - j4_formula_bu, 0.0)]
df[, delta_j5 := dplyr::if_else(is_nonresident, j5_formula_sim - j5_formula_bu, 0.0)]

df[, j2_sim := dplyr::if_else(is_nonresident, j2_cur + delta_j1, j2_cur)]
df[, j4_sim := j4_cur + delta_j4]
df[, j5_sim := pmax(j5_cur + delta_j5, 0)]

message("Step 16 OK - J section deltas applied (formula-to-formula)")
message("  non-residents : ", format(sum(df$is_nonresident, na.rm = TRUE), big.mark = ","))
message("  delta_j4 (MDL mln): ", s(df$delta_j4))
message("  delta_j5 (MDL mln): ", s(df$delta_j5))



# Step 17 Verify all deltas ----

message("\n=== Step 17 - DELTA VERIFICATION (MDL mln) ===")
message("  delta_k8            : ", s(df$delta_k8))
message("  delta_c311_withheld : ", s(df$delta_c311_withheld))
message("  delta_h8_withheld   : ", s(df$delta_h8_withheld))
message("  delta_d7            : ", s(df$delta_d7))
message("  delta_e1            : ", s(df$delta_e1))
message("  delta_f8            : ", s(df$delta_f8))
message("  delta_j4            : ", s(df$delta_j4))


# Step 18 Build combined calibration and reform summary table ----

make_row <- function(label, formula_val, declared_val, sim_val) {
  calib_pct  <- ifelse(is.na(declared_val)|declared_val==0, NA_real_,
                       round((formula_val-declared_val)/abs(declared_val)*100,2))
  reform_pct <- ifelse(is.na(declared_val)|declared_val==0, NA_real_,
                       round((sim_val-declared_val)/abs(declared_val)*100,2))
  tibble::tibble(
    Category              = label,
    Formula_baseline_mln  = round(formula_val,  2),
    Original_declared_mln = round(declared_val, 2),
    Calibration_diff_pct  = calib_pct,
    Calibration_status    = dplyr::case_when(
      is.na(calib_pct)      ~ "\u2014",
      abs(calib_pct) < 1    ~ "OK",
      abs(calib_pct) < 5    ~ "MINOR GAP",
      TRUE                  ~ "PROBLEM"),
    Reform_sim_mln        = round(sim_val, 2),
    Reform_delta_mln      = round(sim_val - declared_val, 2),
    Reform_delta_pct      = reform_pct
  )
}

hdr_s <- function(label) tibble::tibble(
  Category=label, Formula_baseline_mln=NA_real_,
  Original_declared_mln=NA_real_, Calibration_diff_pct=NA_real_,
  Calibration_status=NA_character_, Reform_sim_mln=NA_real_,
  Reform_delta_mln=NA_real_, Reform_delta_pct=NA_real_)

summary_table <- dplyr::bind_rows(
  hdr_s("===== RESIDENTS ====="),
  make_row("C5 col3 - Gross income = C1+C2+C3+C4",
           s(df$c5c3_base), s(df$c5c3_cur), s(df$c5c3_sim)),
  make_row("C5 col4 - Tax withheld at source",
           s(df$c5c4_base), s(df$c5c4_cur), s(df$c5c4_sim)),
  make_row("D7 - Total exemptions",
           s(df$d7_base),   s(df$d7_cur),   s(df$d7_sim)),
  make_row("E1 - Health insurance deduction",
           s(df$e1_cur),    s(df$e1_cur),   s(df$e1_sim)),
  make_row("E4 - Total deductions = E1+E2+E3",
           s(df$e4_base),
           s(df$e1_cur+df$e2_cur+df$e3),
           s(df$e1_sim+df$e2_cur+df$e3)),
  make_row("DE - Total exemptions + deductions",
           s(df$de_base),   s(df$de_cur),   s(df$de_sim)),
  make_row("F1 - Taxable income before donations",
           s(df$f1_base),   s(df$f1_cur),   s(df$f1_sim)),
  make_row("F4 - Final taxable income",
           s(df$f4_base),   s(df$f4_cur),   s(df$f4_sim)),
  make_row("F5 - Gross PIT = F4 x 12%",
           s(df$f5_base),   s(df$f5_cur),   s(df$f5_sim)),
  make_row("F6 - Net tax after withheld",
           s(df$f6_base),   s(df$f6_cur),   s(df$f6_sim)),
  make_row("F8 - Tax payable = max(F6-F7, 0)",
           s(df$f8_base),   s(df$f8_cur),   s(df$f8_sim)),
  make_row("F9 - Tax overpaid = max(F7-F6, 0)",
           s(df$f9_base),   s(df$f9_cur),   s(df$f9_sim)),
  hdr_s("===== CAPITAL GAINS ====="),
  make_row("K8 - Taxable capital gain (inclusion rate change)",
           s(df$k8_base),   s(df$k8_cur),   s(df$k8_reform)),
  hdr_s("===== NON-RESIDENTS ====="),
  make_row("H7 col3 - Gross income",
           s(df$h7c3_base), s(df$h7c3_cur), s(df$h7c3_sim)),
  make_row("H7 col4 - Tax withheld",
           s(df$h7c4_base), s(df$h7c4_cur), s(df$h7c4_sim)),
  make_row("J1 - Gross tax Art.91",
           s(df$j1_base),   s(df$j1_cur),   s(df$j1_cur+df$delta_j1)),
  make_row("J4 - Tax payable = max(J2-J3, 0)",
           s(df$j4_base),   s(df$j4_cur),   s(df$j4_sim)),
  make_row("J5 - Tax overpaid",
           s(df$j5_base),   s(df$j5_cur),   s(df$j5_sim)),
  hdr_s("===== GRAND TOTAL CET18 ====="),
  make_row("Total withheld (C5col4+H7col4)",
           s(df$c5c4_base)+s(df$h7c4_base),
           s(df$c5c4_cur) +s(df$h7c4_cur),
           s(df$c5c4_sim) +s(df$h7c4_sim)),
  make_row("Total payable (F8+J4)",
           s(df$f8_base)+s(df$j4_base),
           s(df$f8_cur) +s(df$j4_cur),
           s(df$f8_sim) +s(df$j4_sim)),
  make_row("TOTAL PIT CET18 = withheld+payable",
           s(df$c5c4_base)+s(df$h7c4_base)+s(df$f8_base)+s(df$j4_base),
           s(df$c5c4_cur) +s(df$h7c4_cur) +s(df$f8_cur) +s(df$j4_cur),
           s(df$c5c4_sim) +s(df$h7c4_sim) +s(df$f8_sim) +s(df$j4_sim))
)

message("\n================================================================")
message(" Step 18 - COMBINED CALIBRATION + REFORM TABLE | Year: ", sim_year)
message(" Values in MDL millions")
message("================================================================\n")
print(summary_table, n = Inf)


# Step 19 Build PIT breakdown table (withheld vs payable) ----

pit_breakdown <- tibble::tibble(
  Component = c(
    "--- RESIDENTS ---",
    "Withheld at source (C5 col4)",
    "  of which: salary (C1 col4)",
    "  of which: dividends (C3.1.1 col4)",
    "  of which: foreign income (C3 col4)",
    "  of which: other income (C4 col4)",
    "Payable at declaration (F8)",
    "Overpaid / refund (F9)",
    "TOTAL RESIDENT PIT",
    "--- NON-RESIDENTS ---",
    "Withheld at source (H7 col4)",
    "  of which: salary (H1 col4)",
    "  of which: lease/rent (H2 col4)",
    "  of which: capital gain (H3 col4)",
    "  of which: interest (H4 col4)",
    "  of which: royalty (H5 col4)",
    "  of which: other (H6 col4)",
    "Dividends H8 col4 (SEPARATE from H7)",
    "Payable at declaration (J4)",
    "Overpaid / refund (J5)",
    "TOTAL NON-RESIDENT PIT",
    "--- GRAND TOTAL CET18 ---",
    "Total withheld",
    "Total payable",
    "GRAND TOTAL PIT"
  ),
  Declared_mln = c(
    NA, s(df$c5c4_cur), s(df$c1c4_cur), s(df$c311c4_cur),
    s(df$c3c4_cur), s(df$c4c4_cur), s(df$f8_cur), s(df$f9_cur),
    s(df$c5c4_cur)+s(df$f8_cur),
    NA, s(df$h7c4_cur), s(df$h1c4_cur), s(df$h2c4_cur),
    s(df$h3c4_cur), s(df$h4c4_cur), s(df$h5c4_cur), s(df$h6c4_cur),
    s(df$h8c4_cur), s(df$j4_cur), s(df$j5_cur),
    s(df$h7c4_cur)+s(df$j4_cur),
    NA,
    s(df$c5c4_cur)+s(df$h7c4_cur),
    s(df$f8_cur)+s(df$j4_cur),
    s(df$c5c4_cur)+s(df$h7c4_cur)+s(df$f8_cur)+s(df$j4_cur)
  ),
  Reform_sim_mln = c(
    NA, s(df$c5c4_sim), s(df$c1c4_cur),
    s(df$c311c4_cur)+s(df$delta_c311_withheld),
    s(df$c3c4_cur)+s(df$delta_c311_withheld),
    s(df$c4c4_cur), s(df$f8_sim), s(df$f9_sim),
    s(df$c5c4_sim)+s(df$f8_sim),
    NA, s(df$h7c4_sim), s(df$h1c4_cur), s(df$h2c4_cur),
    s(df$h3c4_cur), s(df$h4c4_cur), s(df$h5c4_cur), s(df$h6c4_cur),
    s(df$h8c4_cur)+s(df$delta_h8_withheld),
    s(df$j4_sim), s(df$j5_sim),
    s(df$h7c4_sim)+s(df$j4_sim),
    NA,
    s(df$c5c4_sim)+s(df$h7c4_sim),
    s(df$f8_sim)+s(df$j4_sim),
    s(df$c5c4_sim)+s(df$h7c4_sim)+s(df$f8_sim)+s(df$j4_sim)
  )
) |>
  dplyr::mutate(
    Delta_mln = round(Reform_sim_mln - Declared_mln, 2),
    Delta_pct = dplyr::case_when(
      is.na(Declared_mln)|Declared_mln==0 ~ NA_real_,
      TRUE ~ round((Reform_sim_mln-Declared_mln)/abs(Declared_mln)*100,2)),
    Declared_mln   = round(Declared_mln,   2),
    Reform_sim_mln = round(Reform_sim_mln, 2)
  )

message("\n================================================================")
message(" Step 19 - PIT BREAKDOWN: WITHHELD vs PAYABLE | RES vs NON-RES")
message(" Values in MDL millions")
message("================================================================\n")
print(pit_breakdown, n = Inf)


# # Step 20 Compute IALS21 dividend reform impact ----
# 
# ials_diva_delta_mln       <- 0.0
# ials21_total_withheld_mln <- 0.0
# 
# if (nrow(ials21) > 0L &&
#     all(c("codsur_cdc","gross_income","tax_withheld") %in% names(ials21))) {
#   
#   ials21_total_withheld_mln <- sum(ials21$tax_withheld, na.rm=TRUE) / 1e6
#   
#   ials_diva <- ials21[codsur_cdc == "DIVA", .(
#     gross_dividends_mln = sum(gross_income, na.rm=TRUE) / 1e6
#   )]
#   ials_diva[, delta_dividend_mln := gross_dividends_mln * (rate_DIVA_sim - rate_DIVA_bu)]
#   ials_diva_delta_mln <- ials_diva$delta_dividend_mln[1]
#   
#   message("Step 20 OK - IALS21 DIVA reform (rate differential method):")
#   message("  Gross dividends (MDL mln)  : ", round(ials_diva$gross_dividends_mln, 2))
#   message("  rate_DIVA_bu               : ", rate_DIVA_bu)
#   message("  rate_DIVA_sim              : ", rate_DIVA_sim)
#   message("  Delta DIVA     (MDL mln)   : ", round(ials_diva_delta_mln,           2))
#   message("  IALS21 total withheld (mln): ", round(ials21_total_withheld_mln,     2))
#   
# } else {
#   message("Step 20 WARNING - IALS21 unavailable. DIVA delta set to 0.")
# }

# Step 20 Compute IALS21 dividend reform impact ----

ials_diva_delta_mln       <- 0.0
ials21_total_withheld_mln <- 0.0

# Dividend codes in IALS21 (same list as Init-CET18.R and Calc-AggregationOfData.R)
div_codes <- c("DIVA", "DIV A", "DIV")

if (nrow(ials21) > 0L &&
    all(c("codsur_cdc", "gross_income", "tax_withheld") %in% names(ials21))) {
  
  ials21_total_withheld_mln <- sum(ials21$tax_withheld, na.rm = TRUE) / 1e6
  
  ials_diva <- ials21[codsur_cdc %in% div_codes, .(
    gross_dividends_mln = sum(gross_income, na.rm = TRUE) / 1e6
  )]
  ials_diva[, delta_dividend_mln := gross_dividends_mln * (rate_DIVA_sim - rate_DIVA_bu)]
  ials_diva_delta_mln <- ials_diva$delta_dividend_mln[1]
  
  message("Step 20 OK - IALS21 DIVA reform (rate differential method):")
  message("  Dividend codes used         : ", paste(div_codes, collapse = ", "))
  message("  Gross dividends (MDL mln)   : ", round(ials_diva$gross_dividends_mln, 2))
  message("  rate_DIVA_bu                : ", rate_DIVA_bu)
  message("  rate_DIVA_sim               : ", rate_DIVA_sim)
  message("  Delta DIVA     (MDL mln)    : ", round(ials_diva_delta_mln, 2))
  message("  IALS21 total withheld (mln) : ", round(ials21_total_withheld_mln, 2))
  
} else {
  message("Step 20 WARNING - IALS21 unavailable. DIVA delta set to 0.")
}


# Step 21 Build total PIT summary table (CET18 + IALS21) ----

f8_bu_mln  <- s(df$f8_cur)
f8_sim_mln <- s(df$f8_sim)
j4_bu_mln  <- s(df$j4_cur)
j4_sim_mln <- s(df$j4_sim)
f9_bu_mln  <- s(df$f9_cur)
f9_sim_mln <- s(df$f9_sim)
j5_bu_mln  <- s(df$j5_cur)
j5_sim_mln <- s(df$j5_sim)

cet18_total_pit_summary <- tibble::tibble(
  Component = c(
    "IALS21 - all withheld at source (SAL+DIVA+FOL+ROY+all)",
    "CET18 - F8 residents payable",
    "CET18 - J4 non-residents payable",
    "CET18 - F9 residents refund (negative)",
    "CET18 - J5 non-residents refund (negative)",
    "TOTAL PIT"
  ),
  Baseline_mln = c(
    round(ials21_total_withheld_mln, 2),
    round(f8_bu_mln,  2),
    round(j4_bu_mln,  2),
    round(-f9_bu_mln, 2),
    round(-j5_bu_mln, 2),
    NA_real_
  ),
  Reform_sim_mln = c(
    round(ials21_total_withheld_mln + ials_diva_delta_mln, 2),
    round(f8_sim_mln,  2),
    round(j4_sim_mln,  2),
    round(-f9_sim_mln, 2),
    round(-j5_sim_mln, 2),
    NA_real_
  )
) |>
  dplyr::mutate(
    Delta_mln = round(Reform_sim_mln - Baseline_mln, 2),
    Delta_pct = dplyr::case_when(
      is.na(Baseline_mln)|Baseline_mln==0 ~ NA_real_,
      TRUE ~ round((Reform_sim_mln-Baseline_mln)/abs(Baseline_mln)*100,2))
  )

cet18_total_pit_summary$Baseline_mln[6]   <- round(sum(cet18_total_pit_summary$Baseline_mln[1:5],   na.rm=TRUE),2)
cet18_total_pit_summary$Reform_sim_mln[6] <- round(sum(cet18_total_pit_summary$Reform_sim_mln[1:5], na.rm=TRUE),2)
cet18_total_pit_summary$Delta_mln[6] <- round(cet18_total_pit_summary$Reform_sim_mln[6] - cet18_total_pit_summary$Baseline_mln[6],2)
cet18_total_pit_summary$Delta_pct[6] <- round(cet18_total_pit_summary$Delta_mln[6] / cet18_total_pit_summary$Baseline_mln[6]*100,2)

baseline_total_mln <- cet18_total_pit_summary$Baseline_mln[6]

message("\n=== Step 21 - TOTAL PIT BASELINE vs REFORM (MDL mln) ===")
print(cet18_total_pit_summary, n = Inf)

# Step 22 Build reform decomposition table ----

df_cg_only <- data.table::copy(df)

df_cg_only[, c5c3_cg     := c5c3_cur + delta_c2]
df_cg_only[, c5c4_cg     := c5c4_cur]

# Capital-gains-only profile: exemptions and deductions stay at baseline.
# Their effects are reported separately in items 5 and 6.
df_cg_only[, de_cg       := de_cur]
df_cg_only[, f1_cg       := pmax(c5c3_cg - de_cg, 0)]
df_cg_only[, f3_cg       := pmax(f2_cur - f1_cg, 0)]
df_cg_only[, f4_cg       := f1_cg + f3_cg]
df_cg_only[, f5_cg       := f4_cg * rate1_sim]
df_cg_only[, f6_cg       := f5_cg - c5c4_cg]
df_cg_only[, f8_cg       := pmax(f6_cg - f7_cur, 0)]

# Same formula baseline as Step 14
df_cg_only[, delta_f8_cg := f8_cg - f8_bu_chain]

# J4 measured formula to formula (same logic as Step 16)
df_cg_only[, delta_j4_cg := dplyr::if_else(
  is_nonresident,
  pmax(j2_cur + delta_j1 - j3_cur, 0) - pmax(j2_cur - j3_cur, 0),
  0.0)]

delta_capgain_actual    <- round(s(df_cg_only$delta_f8_cg) + s(df_cg_only$delta_j4_cg), 2)
delta_capgain_linear    <- round(s(df$delta_k8) * rate1_sim, 2)
delta_capgain_threshold <- round(delta_capgain_actual - delta_capgain_linear, 2)

# Resident dividends: NOT added here. Their effect is in delta_div_ials21 (Step 20).
delta_div_cet18_res     <- 0.0
delta_div_cet18_nonres  <- round(s(df$delta_h8_withheld), 2)
delta_div_ials21        <- round(ials_diva_delta_mln, 2)
delta_exempt            <- round(s(df$delta_d7) * (-rate1_sim), 2)
delta_e1_impact         <- round(s(df$delta_e1) * (-rate1_sim), 2)
delta_total             <- round(
  delta_capgain_actual + delta_div_ials21 + delta_div_cet18_res +
    delta_div_cet18_nonres + delta_exempt + delta_e1_impact, 2)

safe_pct <- function(x) {
  ifelse(is.na(baseline_total_mln) | baseline_total_mln == 0,
         NA_real_,
         round(x / baseline_total_mln * 100, 3))
}

cet18_decomp_table <- tibble::tibble(
  Reform_element = c(
    "1. Capital gains inclusion rate change (actual F8+J4 simulation)",
    "   Linear approximation for reference (delta_k8 x rate1)",
    "   Threshold crossing effect (actual minus linear)",
    "2. Dividends IALS21 rate change (dominant effect, includes residents)",
    "3. Dividends CET18 residents C3.1.1 (included in item 2, set to 0)",
    "4. Dividends CET18 non-residents H8",
    "5. Exemption changes D7 (parametric scaling)",
    "6. Health insurance deduction E1 (parametric scaling)",
    "7. Donation reform",
    "TOTAL IDENTIFIABLE REFORM IMPACT"
  ),
  MDL_millions = c(
    delta_capgain_actual,    delta_capgain_linear,
    delta_capgain_threshold, delta_div_ials21,
    delta_div_cet18_res,     delta_div_cet18_nonres,
    delta_exempt,            delta_e1_impact,
    NA_real_,                delta_total
  ),
  Pct_of_baseline = c(
    safe_pct(delta_capgain_actual),    safe_pct(delta_capgain_linear),
    safe_pct(delta_capgain_threshold), safe_pct(delta_div_ials21),
    safe_pct(delta_div_cet18_res),     safe_pct(delta_div_cet18_nonres),
    safe_pct(delta_exempt),            safe_pct(delta_e1_impact),
    NA_real_,                          safe_pct(delta_total)
  ),
  Source = c(
    "CET18 - actual simulation",
    "CET18 - linear approximation",
    "CET18 - nonlinear threshold effect",
    "IALS21 (residents and all other withheld dividends)",
    "Included in IALS21 - not added separately",
    "CET18",
    "CET18",
    "CET18",
    "NOT simulatable - withheld at source, not identifiable in CET18",
    "CET18 + IALS21"
  )
) |>
  dplyr::mutate(
    MDL_millions    = round(MDL_millions,    2),
    Pct_of_baseline = round(Pct_of_baseline, 3)
  )

message("\n=== Step 22 - DECOMPOSITION BY REFORM ELEMENT ===")
message("Baseline total PIT: ", baseline_total_mln, " MDL mln")
message("NOTE: Capital gains uses ACTUAL simulation result (not linear)")
message("      Threshold crossing = taxpayers switching from overpaid to payable\n")
print(cet18_decomp_table, n = Inf)




# Step 23 Inject CET18 deltas into PIT_taxpayer_wide_dt ----

if (exists("PIT_taxpayer_wide_dt", envir = .GlobalEnv)) {
  
  wide_dt <- data.table::as.data.table(
    get("PIT_taxpayer_wide_dt", envir = .GlobalEnv))
  
  cet18_inject_dt <- df[, .(
    cod_fiscal         = as.character(`IDNP codificat`),
    cet18_f8_bu_tmp    = f8_cur,
    cet18_j4_bu_tmp    = j4_cur,
    cet18_k8_bu_tmp    = k8_cur,
    cet18_k8_sim_tmp   = k8_reform,
    cet18_delta_f8_tmp = delta_f8,
    cet18_delta_j4_tmp = delta_j4
  )]
  
  data.table::setkey(cet18_inject_dt, cod_fiscal)
  data.table::setkey(wide_dt,         cod_fiscal)
  
  reform_active <- abs(cg_rate_sim  - cg_rate_bu)  > 1e-9 |
    abs(rate_DIVA_sim - rate_DIVA_bu) > 1e-9 |
    abs(rate1_sim    - rate1_bu)      > 1e-9 |
    abs(scale_d1 - 1) > 1e-9 | abs(scale_d2 - 1) > 1e-9 |
    abs(scale_d4 - 1) > 1e-9 | abs(scale_d5 - 1) > 1e-9 |
    abs(scale_d6 - 1) > 1e-9 | abs(scale_e1 - 1) > 1e-9
  
  message("Step 23 - reform_active: ", reform_active)
  
  wide_dt[cet18_inject_dt, `:=`(
    cet18_f8_bu_tmp    = i.cet18_f8_bu_tmp,
    cet18_j4_bu_tmp    = i.cet18_j4_bu_tmp,
    cet18_k8_bu_tmp    = i.cet18_k8_bu_tmp,
    cet18_k8_sim_tmp   = i.cet18_k8_sim_tmp,
    cet18_delta_f8_tmp = i.cet18_delta_f8_tmp,
    cet18_delta_j4_tmp = i.cet18_delta_j4_tmp
  )]
  
  wide_dt[is.na(cet18_f8_bu_tmp),    cet18_f8_bu_tmp    := 0.0]
  wide_dt[is.na(cet18_j4_bu_tmp),    cet18_j4_bu_tmp    := 0.0]
  wide_dt[is.na(cet18_k8_bu_tmp),    cet18_k8_bu_tmp    := 0.0]
  wide_dt[is.na(cet18_k8_sim_tmp),   cet18_k8_sim_tmp   := 0.0]
  wide_dt[is.na(cet18_delta_f8_tmp), cet18_delta_f8_tmp := 0.0]
  wide_dt[is.na(cet18_delta_j4_tmp), cet18_delta_j4_tmp := 0.0]
  
  # BU: add F8+J4 and K8 capital gains
  # wide_dt[, investment_pit_bu  := investment_pit_bu  + cet18_f8_bu_tmp + cet18_j4_bu_tmp]
  # wide_dt[, pitax_bu           := pmax(wages_pit_bu  + investment_pit_bu + business_pit_bu, 0)]
  
  
  # wide_dt[, inv_gross_income   := inv_gross_income   + cet18_k8_bu_tmp]
  # wide_dt[, total_gross_income := total_gross_income + cet18_k8_bu_tmp]
  # 
  # # SIM: add F8+J4 and reform deltas (only when reform active)
  # if (reform_active) {
  #   wide_dt[, investment_pit_sim := investment_pit_sim + cet18_f8_bu_tmp + cet18_j4_bu_tmp +
  #             cet18_delta_f8_tmp + cet18_delta_j4_tmp]
  #   wide_dt[, inv_gross_income   := inv_gross_income   - cet18_k8_bu_tmp + cet18_k8_sim_tmp]
  #   wide_dt[, total_gross_income := total_gross_income - cet18_k8_bu_tmp + cet18_k8_sim_tmp]
  # } else {
  #   wide_dt[, investment_pit_sim := investment_pit_sim + cet18_f8_bu_tmp + cet18_j4_bu_tmp]
  # }
  # 
  # wide_dt[, pitax_sim := pmax(wages_pit_sim + investment_pit_sim + business_pit_sim, 0)]
  
  # BU: add K8 capital gains only
  # F8+J4 removed from individual injection - handled at aggregate level
  # in Calc-AggregationOfData.R to avoid ETR distortion in low centiles
  wide_dt[, inv_gross_income   := inv_gross_income   + cet18_k8_bu_tmp]
  wide_dt[, total_gross_income := total_gross_income + cet18_k8_bu_tmp]
  
  # SIM: add reform deltas only (F8+J4 base handled at aggregate level)
  if (reform_active) {
    wide_dt[, investment_pit_sim := investment_pit_sim +
              cet18_delta_f8_tmp + cet18_delta_j4_tmp]
    wide_dt[, inv_gross_income   := inv_gross_income   - cet18_k8_bu_tmp + cet18_k8_sim_tmp]
    wide_dt[, total_gross_income := total_gross_income - cet18_k8_bu_tmp + cet18_k8_sim_tmp]
  }
  
  wide_dt[, pitax_bu  := pmax(wages_pit_bu  + investment_pit_bu  + business_pit_bu,  0)]
  wide_dt[, pitax_sim := pmax(wages_pit_sim + investment_pit_sim + business_pit_sim, 0)]
  
  
  wide_dt[, `:=`(
    cet18_f8_bu_tmp    = NULL, cet18_j4_bu_tmp    = NULL,
    cet18_k8_bu_tmp    = NULL, cet18_k8_sim_tmp   = NULL,
    cet18_delta_f8_tmp = NULL, cet18_delta_j4_tmp = NULL
  )]
  
  n_matched <- sum(cet18_inject_dt$cod_fiscal %in% wide_dt$cod_fiscal)
  
  message("Step 23 OK - CET18 injected into PIT_taxpayer_wide_dt")
  message("  Matched taxpayers       : ", format(n_matched,    big.mark = ","))
  message("  F8_bu injected (mln)    : ", s(df$f8_cur))
  message("  J4_bu injected (mln)    : ", s(df$j4_cur))
  message("  K8_bu injected (mln)    : ", s(df$k8_cur))
  message("  delta_f8 injected (mln) : ", s(df$delta_f8))
  message("  delta_j4 injected (mln) : ", s(df$delta_j4))
  
  assign("PIT_taxpayer_wide_dt", wide_dt, envir = .GlobalEnv)
  
} else {
  message("Step 23 INFO - PIT_taxpayer_wide_dt not in .GlobalEnv. Standalone mode.")
}


# Step 24 Update pit_summary_df with corrected total PIT ----

if (exists("pit_summary_df", envir = .GlobalEnv)) {
  
  pit_summary_df <- data.table::as.data.table(
    get("pit_summary_df", envir = .GlobalEnv))
  
  if ("year" %in% names(pit_summary_df) &&
      sim_year %in% pit_summary_df$year) {
    
    cet18_pit_bu_mln  <- round(f8_bu_mln  + j4_bu_mln  - f9_bu_mln  - j5_bu_mln,  2)
    cet18_pit_sim_mln <- round(f8_sim_mln + j4_sim_mln - f9_sim_mln - j5_sim_mln, 2)
    
    # pit_summary_df[year == sim_year,
    #                `Simulation (LCU Mil)` :=
    #                  `Business as usual (LCU Mil)` +
    #                  round(ials_diva_delta_mln, 2) +
    #                  round(cet18_pit_sim_mln - cet18_pit_bu_mln, 2)]
    
    # pit_summary_df[year == sim_year,
    #                `Simulation (LCU Mil)` :=
    #                  `Business as usual (LCU Mil)` +
    #                  round(cet18_pit_sim_mln - cet18_pit_bu_mln, 2)]
    
    # Only update SIM if DIVA reform is active for this sim_year
    # If no reform: SIM = BU so FI = 0 for sim_year row
    # cet18_net_delta <- round(cet18_pit_sim_mln - cet18_pit_bu_mln, 2)
    # diva_delta_step24 <- if (abs(rate_DIVA_sim - rate_DIVA_bu) > 1e-9) {
    #   round(ials_diva_delta_mln, 2)
    # } else {
    #   0.0
    # }
    # pit_summary_df[year == sim_year,
    #                `Simulation (LCU Mil)` :=
    #                  `Business as usual (LCU Mil)` +
    #                  cet18_net_delta +
    #                  diva_delta_step24]
    
    # DIVA delta handled by Calc-AggregationOfData.R for ALL years consistently
    # Step 24 only applies CET18 F8/J4 net delta (small residual correction)
    # cet18_net_delta <- round(cet18_pit_sim_mln - cet18_pit_bu_mln, 2)
    # pit_summary_df[year == sim_year,
    #                `Simulation (LCU Mil)` :=
    #                  `Business as usual (LCU Mil)` +
    #                  cet18_net_delta]
    # 
    
    cet18_net_delta <- round(cet18_pit_sim_mln - cet18_pit_bu_mln, 2)
    pit_summary_df[year == sim_year,
                   `Simulation (LCU Mil)` :=
                     `Business as usual (LCU Mil)` +
                     cet18_net_delta]
    
    
    pit_summary_df[year == sim_year,
                   `Fiscal impact (LCU Mil)` :=
                     round(`Simulation (LCU Mil)` - `Business as usual (LCU Mil)`, 2)]
    
    pit_summary_df[year == sim_year,
                   `Fiscal impact (%)` :=
                     round(`Fiscal impact (LCU Mil)` /
                             `Business as usual (LCU Mil)` * 100, 2)]
    
    message("Step 24 OK - pit_summary_df updated for year ", sim_year)
    message("  BU  (LCU Mil) : ",
            pit_summary_df[year == sim_year, `Business as usual (LCU Mil)`])
    message("  SIM (LCU Mil) : ",
            pit_summary_df[year == sim_year, `Simulation (LCU Mil)`])
    message("  FI  (LCU Mil) : ",
            pit_summary_df[year == sim_year, `Fiscal impact (LCU Mil)`])
    
    assign("pit_summary_df",       pit_summary_df, envir = .GlobalEnv)
    assign("pit_summary_df_final", pit_summary_df, envir = .GlobalEnv)
    
  } else {
    message("Step 24 INFO - year ", sim_year,
            " not in pit_summary_df. Skipping. Standalone mode.")
  }
  
} else {
  message("Step 24 INFO - pit_summary_df not in .GlobalEnv. Skipping. Standalone mode.")
}


# Step 25 Build cet18_declaration_summary ----
# SEPARATE table - NOT appended to pit_income_type_year_table_final
# CET18 declaration layer is shown in its own Shiny tab
#
# Columns:
#   total_filers    : all CET18 filers with F8>0 or J4>0 (90,585 / 3,346)
#   unique_filers   : those NOT in IALS21 (4,129 / 443)
#   overlap_filers  : those also in IALS21 (already counted in SAL/DIVA/etc rows)
#
# ETR: set to NA - not meaningful
#   F8: F8 is residual after exemptions/deductions/withheld; gross income
#       (C5col3) double-counts IALS21; K8 alone gives 79% which is wrong
#   J4: J4/H7col3 = 18.3% is technically calculable but set to NA for
#       consistency with F8 and to avoid misleading comparisons

n_f8_total <- nrow(df[f8_cur > 0])
n_j4_total <- nrow(df[j4_cur > 0])

if (nrow(ials21) > 0L && "tinsal_cds" %in% names(ials21)) {
  ials21_ids_vec  <- unique(as.character(ials21$tinsal_cds))
  df_ids_vec      <- as.character(df$`IDNP codificat`)
  is_unique_cet18 <- !df_ids_vec %in% ials21_ids_vec
  n_f8 <- nrow(df[f8_cur > 0 & is_unique_cet18])
  n_j4 <- nrow(df[j4_cur > 0 & is_unique_cet18])
  message("Step 25 - F8 total: ", n_f8_total, " | unique to CET18: ", n_f8,
          " | overlap with IALS21: ", n_f8_total - n_f8)
  message("Step 25 - J4 total: ", n_j4_total, " | unique to CET18: ", n_j4,
          " | overlap with IALS21: ", n_j4_total - n_j4)
} else {
  n_f8 <- n_f8_total
  n_j4 <- n_j4_total
  message("Step 25 - IALS21 not available - using total filer counts")
}

gross_f8_bu_mln  <- s(df$k8_cur)     # K8 capital gains - unique CET18 income
gross_f8_sim_mln <- s(df$k8_reform)
gross_j4_bu_mln  <- s(df$h7c3_cur)   # H7 col3 - non-resident gross income
gross_j4_sim_mln <- s(df$h7c3_sim)

cet18_declaration_summary <- data.table::data.table(
  year                 = sim_year,
  codsur_cdc           = c("F8_CET18",                  "J4_CET18"),
  description          = c("Residents - tax payable",   "Non-residents - tax payable"),
  total_filers         = c(n_f8_total,                   n_j4_total),
  unique_filers        = c(n_f8,                         n_j4),
  overlap_with_ials21  = c(n_f8_total - n_f8,            n_j4_total - n_j4),
  gross_income_bu_mil  = c(round(gross_f8_bu_mln,  2),   round(gross_j4_bu_mln,  2)),
  gross_income_sim_mil = c(round(gross_f8_sim_mln, 2),   round(gross_j4_sim_mln, 2)),
  pitax_bu_mil         = c(round(f8_bu_mln,  2),         round(j4_bu_mln,  2)),
  pitax_sim_mil        = c(round(f8_sim_mln, 2),         round(j4_sim_mln, 2)),
  # fiscal_impact_mil    = c(round(f8_sim_mln - f8_bu_mln, 2),
  #                          round(j4_sim_mln - j4_bu_mln, 2)),
  fiscal_impact_mil    = c(round(if(reform_active) f8_sim_mln - f8_bu_mln else 0, 2),
                           round(if(reform_active) j4_sim_mln - j4_bu_mln else 0, 2)),
  
  refund_bu_mil        = c(round(f9_bu_mln, 2),          round(j5_bu_mln, 2)),
  refund_sim_mil       = c(round(f9_sim_mln, 2),         round(j5_sim_mln, 2)),
  net_pit_bu_mil       = c(round(f8_bu_mln  - f9_bu_mln,  2),
                           round(j4_bu_mln  - j5_bu_mln,  2)),
  net_pit_sim_mil      = c(round(f8_sim_mln - f9_sim_mln, 2),
                           round(j4_sim_mln - j5_sim_mln, 2)),
  etr_bu_percent       = c(NA_real_,  NA_real_),
  etr_sim_percent      = c(NA_real_,  NA_real_),
  etr_note             = c("NA - see methodology note", "NA - see methodology note"),
  calculation_logic    = c("CET18_F8_declaration",       "CET18_J4_declaration")
)

assign("cet18_declaration_summary", cet18_declaration_summary, envir = .GlobalEnv)

message("Step 25 OK - cet18_declaration_summary built (separate table, NOT in income type table)")
message("  F8_CET18: total=", n_f8_total, " unique=", n_f8,
        " overlap=", n_f8_total - n_f8,
        " | BU=", round(f8_bu_mln, 2), " SIM=", round(f8_sim_mln, 2),
        " FI=", round(f8_sim_mln - f8_bu_mln, 2), " MDL mln")
message("  J4_CET18: total=", n_j4_total, " unique=", n_j4,
        " overlap=", n_j4_total - n_j4,
        " | BU=", round(j4_bu_mln, 2), " SIM=", round(j4_sim_mln, 2),
        " FI=", round(j4_sim_mln - j4_bu_mln, 2), " MDL mln")


# Step 26 Assign all outputs to GlobalEnv and clean up ----

if (!exists("cet18_individual_sim")) {
  cet18_individual_sim <- df[, .(
    `IDNP codificat` = `IDNP codificat`,
    k8_cur, k8_reform, delta_k8,
    c5c3_cur, c5c3_sim, c5c4_cur, c5c4_sim,
    d7_cur, d7_sim, delta_d7,
    e1_cur, e1_sim, delta_e1,
    de_cur, de_sim, delta_de,
    f8_cur, f8_sim, delta_f8,
    f9_cur, f9_sim,
    h7c3_cur, h7c3_sim, h7c4_cur, h7c4_sim,
    delta_j1, delta_h3,
    j4_cur, j4_sim, delta_j4,
    j5_cur, j5_sim,
    is_nonresident, delta_c311_withheld, delta_h8_withheld
  )]
}

assign("cet18_individual_sim",       cet18_individual_sim,       envir = .GlobalEnv)
assign("cet18_total_pit_summary",    cet18_total_pit_summary,    envir = .GlobalEnv)
assign("cet18_decomp_table",         cet18_decomp_table,         envir = .GlobalEnv)
assign("cet18_summary_table",        summary_table,              envir = .GlobalEnv)
assign("cet18_calib_table",          calib_table,                envir = .GlobalEnv)
assign("cet18_pit_breakdown",        pit_breakdown,              envir = .GlobalEnv)
assign("cet18_declaration_summary",  cet18_declaration_summary,  envir = .GlobalEnv)

assign("cet18_agg_correction", list(
  sim_year                  = sim_year,
  #sim_year                  = as.integer(PIT_CACHE$base_year),
  cet18_data_year           = as.integer(PIT_CACHE$base_year),
  f8_bu_mln                 = f8_bu_mln,
  j4_bu_mln                 = j4_bu_mln,
  f9_bu_mln                 = f9_bu_mln,
  j5_bu_mln                 = j5_bu_mln,
  f8_sim_mln                = f8_sim_mln,
  j4_sim_mln                = j4_sim_mln,
  f9_sim_mln                = f9_sim_mln,
  j5_sim_mln                = j5_sim_mln,
  #ials_diva_delta_mln       = ials_diva_delta_mln,
  ials_diva_delta_mln       = ials_diva_delta_mln,
  #ials_diva_gross_mln       = if (exists("ials_diva_gross_mln")) ials_diva_gross_mln else NA_real_,
  #ials_diva_gross_mln       = if (exists("ials_diva") && !is.null(ials_diva$gross_dividends_mln)) ials_diva$gross_dividends_mln[1] else NA_real_,
  
  ials_diva_gross_mln       = if (exists("ials_diva") && !is.null(ials_diva$gross_dividends_mln)) ials_diva$gross_dividends_mln[1] else NA_real_,
  ials_gross_by_code        = if (exists("ials21", envir = .GlobalEnv)) {
    ials21_tmp <- data.table::as.data.table(get("ials21", envir = .GlobalEnv))
    ials21_agg <- ials21_tmp[, .(gross_mln = sum(gross_income, na.rm = TRUE) / 1e6), by = .(codsur_cdc)]
    setNames(as.list(ials21_agg$gross_mln), ials21_agg$codsur_cdc)
  } else { list() },
  
  
  rate_DIVA_bu              = rate_DIVA_bu,
  rate_DIVA_sim             = rate_DIVA_sim,
  
  ials21_total_withheld_mln = ials21_total_withheld_mln
), envir = .GlobalEnv)

rm(df, df_cg_only, params_bu_yr, params_sim_yr, params_base_yr,
   params_raw_full, params_sim_full,
   make_calib_row, make_row, hdr_c, hdr_s,
   get_param, s, safe_pct)
gc(FALSE)

elapsed <- round(
  as.numeric(difftime(Sys.time(), CET18_SIM_START, units = "secs")), 2)

message("============================================================")
message("CET18_Simulation.R finished - elapsed: ", elapsed, " seconds")
message("Outputs assigned to .GlobalEnv:")
message("  cet18_individual_sim      : ",
        format(nrow(get("cet18_individual_sim", envir=.GlobalEnv)),
               big.mark=","), " taxpayer rows")
message("  cet18_declaration_summary : F8/J4 declaration layer (separate Shiny tab)")
message("  cet18_total_pit_summary   : total PIT baseline vs reform")
message("  cet18_decomp_table        : decomposition by reform element")
message("  cet18_summary_table       : calibration + reform combined table")
message("  cet18_pit_breakdown       : withheld vs payable | res vs non-res")
message("  cet18_calib_table         : Part A calibration check")
message("  cet18_agg_correction      : correction values for Calc-AggregationOfData.R")
if (exists("PIT_taxpayer_wide_dt", envir=.GlobalEnv))
  message("  PIT_taxpayer_wide_dt      : pitax_sim updated with CET18 deltas")
if (exists("pit_summary_df", envir=.GlobalEnv))
  message("  pit_summary_df            : fiscal impact corrected")
message("============================================================")

invisible(NULL)
