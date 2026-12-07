# Scripts/PIT/TaxCalculator_CET.R ------------------------------------------
#
# PURPOSE:
#   CET18 reform simulation (v10, based on v3 consistency version).
#   Sourced at Shiny runtime AFTER TaxCalculator_SIM_Fast.R and
#   BEFORE Calc-AggregationOfData.R. Can also be run standalone.
#
# STEPS:
#   Step0  Safety loader
#   Step1  Libraries and options
#   Step1b Helpers
#   Step2  Load CET18 microdata (E4-E8 read from source file if missing in cache)
#   Step3  Load simulation parameters
#   Step4  Load IALS21 data
#   Step5  Simulation year and policy parameters
#   Step6  Scaling factors
#   Step7  Coerce CET18 numeric variables
#   Step8  Non-resident flag and formula baselines
#   Step9  Calibration table
#   Step10 Capital gains delta (K)
#   Step11 Resident dividend delta (C) - set to 0, handled in Step20
#   Step12 Exemption delta (D)
#   Step13 Health insurance delta (E1)
#   Step14 DE and F chain (formula-to-formula; declared F8/F9 updated by delta)
#   Step15 H8 non-resident dividend delta (switch: include_h8_withheld)
#   Step16 J section deltas (non-residents only, formula-to-formula)
#   Step17 Delta verification
#   Step18 Combined calibration and reform table
#   Step19 PIT breakdown table
#   Step20 IALS21 dividend reform impact
#   Step21 Total PIT summary (CET18 + IALS21 + H8)
#   Step22 Reform decomposition with reconciliation residual
#   Step23 Inject CET18 deltas into PIT_taxpayer_wide_dt
#   Step24 Update pit_summary_df (if present)
#   Step25 cet18_declaration_summary
#   Step26 Assign outputs to GlobalEnv
#   Step27 CET18-only taxpayers (rows added to PIT_taxpayer_wide_dt)
#
# KEY METHODOLOGICAL NOTES:
#   K8:  k8_base = max(K6-K7,0) x cg_rate_bu for RESIDENTS; zero for non-residents
#        (matches Init-CET18.R k8_base_res). k8_reform uses the same residents-only
#        rule with cg_rate_sim. Declared K8 is a calibration check only.
#   DE:  baseline de_cur; reform delta = delta_d7 + delta_e1
#   J:   formula-to-formula deltas added to declared J4/J5 (non-residents only)
#   F8/F9: declared values + formula delta (f8_sim_decl, f9_sim_decl)
#   H8:  non-resident dividends are NOT in IALS21; switch include_h8_withheld = FALSE
#   Non-resident flag: (h7c3 + h8c3) > 0, same definition as Init-CET18.R.
#   Double counting: NEVER add c5c4_cur to IALS21 total.
#   Total PIT = IALS21 withheld + CET18 F8 + CET18 J4 - F9 - J5
#
# CHANGES IN v10 (relative to v3 consistency version / v9):
#   a) Step8: is_nonres_cet18 and is_nonresident defined before the K8 base.
#   b) Step8: k8_base is zero for non-residents (matches Init-CET18.R).
#   c) Step9: duplicate row "C2 col3 - Capital gain vs K8 base" removed.
#   d) Step10: k8_reform uses the same residents-only rule as k8_base, so the
#      K8 delta for non-residents is zero.
#   e) Step16: the is_nonresident line is removed here. The flag is defined in
#      Step8 without j1_cur (v9 used j1_cur, which was circular).
#   Not changed in v10: delta_f8 / delta_f9 are still applied to all taxpayers.
# -------------------------------------------------------------------------

ials21_data_path    <- "Data/PIT/ProcessedData/PIT_27112026.rds"
include_h8_withheld <- FALSE  # Step15 switch: TRUE = include H8 delta, FALSE = exclude

# Step0 SAFETY LOADER ----
if (!exists("PIT_FAST_YEAR", envir = .GlobalEnv)) {
  pit_cache_obj <- tryCatch(get("PIT_CACHE", envir = .GlobalEnv), error = function(e) NULL)
  if (!is.null(pit_cache_obj)) {
    sim_yr_safe <- as.character(
      if (exists("SimulationYear", envir = .GlobalEnv)) get("SimulationYear", envir = .GlobalEnv) else 2027L)
    load(pit_cache_obj$fast_year_files[[sim_yr_safe]])
    message("Step0 - PIT_FAST_YEAR reloaded for year ", sim_yr_safe)
  }
}

# Step1 LIBRARIES AND OPTIONS ----
suppressPackageStartupMessages({
  library(data.table)
  library(dplyr)
  library(tibble)
  library(readxl)
})
options(scipen = 999)
data.table::setDTthreads(max(1L, parallel::detectCores(logical = TRUE) - 1L))
CET18_SIM_START <- Sys.time()

message("============================================================")
message("CET18_Simulation.R started | ", format(CET18_SIM_START, "%Y-%m-%d %H:%M:%S"))
message("============================================================")

# Step1b HELPERS ----

# Normalise person keys to character without scientific notation
norm_idnp <- function(x) {
  out <- if (is.numeric(x)) sprintf("%.0f", x) else trimws(as.character(x))
  out[is.na(x)] <- NA_character_
  out
}

# Sum in MDL millions, rounded
s <- function(x) round(sum(x, na.rm = TRUE) / 1e6, 2)

get_param <- function(params_dt, param_name, year, context) {
  vals <- params_dt[Parameters == param_name, Value]
  vals <- vals[!is.na(vals)]
  if (length(vals) == 0L)
    stop("Step5 ERROR - missing parameter '", param_name,
         "' for year ", year, " in ", context)
  as.numeric(vals[length(vals)])
}

# check = FALSE marks identity rows (formula equals declared by construction)
make_calib_row <- function(label, formula_val, declared_val, check = TRUE) {
  diff_mln <- round(formula_val - declared_val, 2)
  diff_pct <- ifelse(is.na(declared_val) | declared_val == 0, NA_real_,
                     round(diff_mln / abs(declared_val) * 100, 2))
  status <- dplyr::case_when(
    !check           ~ "n/a (identity)",
    is.na(diff_pct)  ~ "\u2014",
    abs(diff_pct) < 1 ~ "OK",
    abs(diff_pct) < 5 ~ "MINOR GAP",
    TRUE             ~ "PROBLEM")
  tibble::tibble(
    Category              = label,
    Formula_baseline_mln  = round(formula_val,  2),
    Original_declared_mln = round(declared_val, 2),
    Diff_mln              = diff_mln,
    Diff_pct              = diff_pct,
    Status                = status)
}

hdr_c <- function(label) tibble::tibble(
  Category = label, Formula_baseline_mln = NA_real_,
  Original_declared_mln = NA_real_, Diff_mln = NA_real_,
  Diff_pct = NA_real_, Status = NA_character_)

make_row <- function(label, formula_val, declared_val, sim_val) {
  calib_pct  <- ifelse(is.na(declared_val) | declared_val == 0, NA_real_,
                       round((formula_val - declared_val) / abs(declared_val) * 100, 2))
  reform_pct <- ifelse(is.na(declared_val) | declared_val == 0, NA_real_,
                       round((sim_val - declared_val) / abs(declared_val) * 100, 2))
  tibble::tibble(
    Category              = label,
    Formula_baseline_mln  = round(formula_val,  2),
    Original_declared_mln = round(declared_val, 2),
    Calibration_diff_pct  = calib_pct,
    Calibration_status    = dplyr::case_when(
      is.na(calib_pct)     ~ "\u2014",
      abs(calib_pct) < 1   ~ "OK",
      abs(calib_pct) < 5   ~ "MINOR GAP",
      TRUE                 ~ "PROBLEM"),
    Reform_sim_mln        = round(sim_val, 2),
    Reform_delta_mln      = round(sim_val - declared_val, 2),
    Reform_delta_pct      = reform_pct)
}

hdr_s <- function(label) tibble::tibble(
  Category = label, Formula_baseline_mln = NA_real_,
  Original_declared_mln = NA_real_, Calibration_diff_pct = NA_real_,
  Calibration_status = NA_character_, Reform_sim_mln = NA_real_,
  Reform_delta_mln = NA_real_, Reform_delta_pct = NA_real_)

# Step2 LOAD CET18 MICRODATA ----

cet18_data_path  <- "Data/PIT/ProcessedData/CET18_27112026.rds"
cet18_extra_cols <- c("e4", "e5", "e6", "e7", "e8")

pit_cache_obj <- tryCatch(get("PIT_CACHE", envir = .GlobalEnv), error = function(e) NULL)

if (!is.null(pit_cache_obj) && !is.null(pit_cache_obj$cet18_slim)) {
  message("Step2 - Using cet18_slim from PIT_CACHE")
  df <- data.table::as.data.table(data.table::copy(pit_cache_obj$cet18_slim))
} else if (exists("cet18_dt", envir = .GlobalEnv)) {
  message("Step2 - Using cet18_dt from .GlobalEnv")
  df <- data.table::as.data.table(data.table::copy(get("cet18_dt", envir = .GlobalEnv)))
} else if (file.exists(cet18_data_path)) {
  message("Step2 - Loading CET18 from RDS: ", cet18_data_path)
  df <- data.table::as.data.table(readRDS(cet18_data_path))
} else {
  stop("Step2 ERROR - CET18 data not found in PIT_CACHE, .GlobalEnv, or at: ", cet18_data_path)
}

# The cache does not carry E4-E8 (declared deductions). If they are missing,
# the full source file is read instead. Step 7 coerces them to numeric.
missing_extra <- setdiff(cet18_extra_cols, names(df))
if (length(missing_extra) > 0L) {
  if (!file.exists(cet18_data_path))
    stop("Step2 ERROR - ", paste(missing_extra, collapse = ", "),
         " not in cache and source file not found: ", cet18_data_path)
  message("Step2 - ", paste(missing_extra, collapse = ", "),
          " missing from cache. Reading full source file: ", cet18_data_path)
  df <- data.table::as.data.table(readRDS(cet18_data_path))
}

df[, `IDNP codificat` := norm_idnp(`IDNP codificat`)]

message("Step2 OK - CET18 rows: ", format(nrow(df), big.mark = ","),
        " | columns: ", ncol(df),
        " | E4-E8 present: ", paste(intersect(cet18_extra_cols, names(df)), collapse = ", "))

# Step3 LOAD SIMULATION PARAMETERS ----

pit_parameters_path <- "Data/pit_simulation_parameters.xlsx"

if (exists("pit_simulation_parameters_updated", envir = .GlobalEnv)) {
  message("Step3 - Using pit_simulation_parameters_updated (SIM) from .GlobalEnv")
  params_sim_full <- data.table::as.data.table(
    data.table::copy(get("pit_simulation_parameters_updated", envir = .GlobalEnv)))
} else if (file.exists(pit_parameters_path)) {
  message("Step3 - Reading SIM parameters from Excel: ", pit_parameters_path)
  params_sim_full <- data.table::as.data.table(readxl::read_excel(pit_parameters_path))
} else {
  stop("Step3 ERROR - SIM parameters not found.")
}

if (exists("pit_simulation_parameters_raw", envir = .GlobalEnv)) {
  message("Step3 - Using pit_simulation_parameters_raw (BU) from .GlobalEnv")
  params_raw_full <- data.table::as.data.table(
    data.table::copy(get("pit_simulation_parameters_raw", envir = .GlobalEnv)))
} else if (file.exists(pit_parameters_path)) {
  params_raw_full <- data.table::as.data.table(readxl::read_excel(pit_parameters_path))
} else {
  stop("Step3 ERROR - BU parameters not found.")
}

params_sim_full[, Year  := as.integer(suppressWarnings(as.numeric(Year)))]
params_sim_full[, Value := suppressWarnings(as.numeric(Value))]
params_raw_full[, Year  := as.integer(suppressWarnings(as.numeric(Year)))]
params_raw_full[, Value := suppressWarnings(as.numeric(Value))]

message("Step3 OK - parameters loaded. BU years: ",
        paste(sort(unique(params_raw_full$Year)), collapse = ", "))

# Step4 LOAD IALS21 DATA ----

if (exists("IALS21_merged_cleaned_agg", envir = .GlobalEnv)) {
  message("Step4 - Using IALS21_merged_cleaned_agg from .GlobalEnv")
  ials21 <- data.table::as.data.table(
    data.table::copy(get("IALS21_merged_cleaned_agg", envir = .GlobalEnv)))
} else if (file.exists(ials21_data_path)) {
  message("Step4 - Loading IALS21 from: ", ials21_data_path)
  ials21 <- data.table::as.data.table(readRDS(ials21_data_path))
} else {
  message("Step4 WARNING - IALS21 not found. DIVA reform delta set to 0.")
  ials21 <- data.table::data.table()
}

if (nrow(ials21) > 0L && "tinsal_cds" %in% names(ials21)) {
  ials21[, tinsal_cds := norm_idnp(tinsal_cds)]
  message("Step4 INFO - unique tinsal_cds: ",
          format(data.table::uniqueN(ials21$tinsal_cds), big.mark = ","))
}

message("Step4 OK - IALS21 rows: ", format(nrow(ials21), big.mark = ","),
        " | CHECK against source file row count before using totals")

# Step5 SIMULATION YEAR AND POLICY PARAMETERS ----

sim_year <- if (exists("SimulationYear", envir = .GlobalEnv)) {
  as.integer(get("SimulationYear", envir = .GlobalEnv))
} else {
  message("Step5 - SimulationYear not in .GlobalEnv. Defaulting to 2027.")
  2027L
}

base_year <- if (!is.null(pit_cache_obj) && !is.null(pit_cache_obj$base_year)) {
  as.integer(pit_cache_obj$base_year)
} else {
  min(params_raw_full$Year, na.rm = TRUE)
}

params_bu_yr   <- params_raw_full[Year == sim_year]
params_sim_yr  <- params_sim_full[Year == sim_year]
params_base_yr <- params_raw_full[Year == base_year]

if (nrow(params_bu_yr) == 0L) {
  stop("Step5 ERROR - no BU parameters for year ", sim_year,
       ". Available: ", paste(sort(unique(params_raw_full$Year)), collapse = ", "))
}

rate1_bu  <- get_param(params_bu_yr,  "rate1", sim_year, "BU")
rate1_sim <- get_param(params_sim_yr, "rate1", sim_year, "SIM")
pit_rate  <- rate1_bu

cg_rate_bu  <- get_param(params_bu_yr,  "cg_inclusion_rate", sim_year, "BU CG")
cg_rate_sim <- get_param(params_sim_yr, "cg_inclusion_rate", sim_year, "SIM CG")

rate_DIVA_bu  <- get_param(params_bu_yr,  "DIVA", sim_year, "BU DIVA")
rate_DIVA_sim <- get_param(params_sim_yr, "DIVA", sim_year, "SIM DIVA")

ins_prem_bu   <- get_param(params_bu_yr,   "ins_prem_art36_par6", sim_year,  "BU ins")
ins_prem_sim  <- get_param(params_sim_yr,  "ins_prem_art36_par6", sim_year,  "SIM ins")
ins_prem_base <- get_param(params_base_yr, "ins_prem_art36_par6", base_year, "base ins")

per_ex_d1_sim   <- get_param(params_sim_yr,  "per_ex_art33_par1",       sim_year,  "SIM D1")
per_ex_d1_base  <- get_param(params_base_yr, "per_ex_art33_par1",       base_year, "base D1")
per_ex_d2_sim   <- get_param(params_sim_yr,  "per_ex_inc_art33_par2",   sim_year,  "SIM D2")
per_ex_d2_base  <- get_param(params_base_yr, "per_ex_inc_art33_par2",   base_year, "base D2")
ex_spouse_sim   <- get_param(params_sim_yr,  "ex_spouse_art34_par2",    sim_year,  "SIM D4")
ex_spouse_base  <- get_param(params_base_yr, "ex_spouse_art34_par2",    base_year, "base D4")
ex_dep_sim      <- get_param(params_sim_yr,  "ex_dep_art35_par1",       sim_year,  "SIM D5")
ex_dep_base     <- get_param(params_base_yr, "ex_dep_art35_par1",       base_year, "base D5")
ex_dep_dis_sim  <- get_param(params_sim_yr,  "ex_dep_dis_art35_par2",   sim_year,  "SIM D6")
ex_dep_dis_base <- get_param(params_base_yr, "ex_dep_dis_art35_par2",   base_year, "base D6")

message("Step5 OK - SimulationYear: ", sim_year, " | base_year: ", base_year)
message("  rate1 BU / SIM             : ", rate1_bu, " / ", rate1_sim)
message("  cg_inclusion_rate BU / SIM : ", cg_rate_bu, " / ", cg_rate_sim)
message("  DIVA rate BU / SIM         : ", rate_DIVA_bu, " / ", rate_DIVA_sim)
message("  ins_prem_art36_par6 BU/SIM/base: ", ins_prem_bu, " / ", ins_prem_sim,
        " / ", ins_prem_base)

# Step6 SCALING FACTORS ----
# All exemption and deduction scales use the same convention: SIM year vs base year.
# Declared values are the base for the reform delta.

scale_d1 <- per_ex_d1_sim  / per_ex_d1_base
scale_d2 <- per_ex_d2_sim  / per_ex_d2_base
scale_d4 <- ex_spouse_sim  / ex_spouse_base
scale_d5 <- ex_dep_sim     / ex_dep_base
scale_d6 <- ex_dep_dis_sim / ex_dep_dis_base
scale_e1 <- ins_prem_sim   / ins_prem_base

message("Step6 OK - scaling factors:")
message("  D1:", round(scale_d1, 4), " D2:", round(scale_d2, 4),
        " D4:", round(scale_d4, 4), " D5:", round(scale_d5, 4),
        " D6:", round(scale_d6, 4), " E1:", round(scale_e1, 4))

# Step7 COERCE CET18 NUMERIC VARIABLES ----

num_vars_cet18 <- c(
  "c1c3_cur","c1c4_cur","c2c3_cur","c2c4_cur",
  "c311c3_cur","c311c4_cur","c31c3_cur","c31c4_cur",
  "c321c3_cur","c321c4_cur","c322c3_cur","c322c4_cur",
  "c32c3_cur","c32c4_cur","c3c3_cur","c3c4_cur",
  "c4c3_cur","c4c4_cur","c5c3_cur","c5c4_cur",
  "d1_cur","d2_cur","d3_cur","d4_cur",
  "d5_cur","d6_cur","d7_cur","de_cur",
  "e1_cur","e2_cur","e3","e4","e5","e6","e7","e8",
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
vars_missing <- setdiff(num_vars_cet18, names(df))

if (length(vars_missing) > 0L) {
  message("Step7 WARNING - fields not found, set to 0: ", paste(vars_missing, collapse = ", "))
  for (vv in vars_missing) data.table::set(df, j = vv, value = 0.0)
}

for (vv in vars_present) {
  x <- suppressWarnings(as.numeric(as.character(df[[vv]])))
  x[is.na(x)] <- 0
  data.table::set(df, j = vv, value = x)
}

message("Step7 OK - ", length(vars_present), " numeric fields coerced")

# Step8 NON-RESIDENT FLAG AND FORMULA BASELINES ----

# Non-resident flag: same definition as Init-CET18.R Step 5.3.
# Defined before any use. Does not depend on j1_cur (v9 used j1_cur, which was circular).
df[, is_nonres_cet18 := as.integer((h7c3_cur + h8c3_cur) > 0)]
df[, is_nonresident  := is_nonres_cet18 == 1L]

# K8 base: residents only. Non-resident K8 base is zero, as in Init-CET18.R (k8_base_res).
#df[, k8_base := pmax(k6tot_cur - k7tot_cur, 0) * cg_rate_bu * (1L - is_nonres_cet18)]
df[, k8_base := pmax(k6tot_cur - k7tot_cur, 0) * cg_rate_bu * (1L - is_nonres_cet18) * as.integer(!is.na(k8_cur) & k8_cur > 0)]


df[, c31c3_base := c311c3_cur]
df[, c32c3_base := c321c3_cur + c322c3_cur]
df[, c3c3_base  := c31c3_base + c32c3_base]
df[, c31c4_base := c311c4_cur]
df[, c32c4_base := c321c4_cur + c322c4_cur]
df[, c3c4_base  := c31c4_base + c32c4_base]

df[, c5c3_base := c1c3_cur + c2c3_cur + c3c3_base + c4c3_cur]
df[, c5c4_base := c1c4_cur + c2c4_cur + c3c4_base + c4c4_cur]

df[, d_personal_base := dplyr::if_else(d2_cur > 0, d2_cur, d1_cur)]
df[, d_spouse_base   := dplyr::if_else(d4_cur > 0, d4_cur, d3_cur)]
df[, d7_base         := d_personal_base + d_spouse_base + d5_cur + d6_cur]
df[, e4_base := e1_cur + e2_cur + e3 + e4 + e5 + e6 + e7 + e8]

df[, de_base         := d7_base + e4_base]

df[, f1_base := pmax(c5c3_base - de_base, 0)]
df[, f3_base := pmax(f2_cur - f1_base, 0)]
df[, f4_base := f1_base + f3_base]
df[, f5_base := f4_base * pit_rate]
df[, f6_base := f5_base - c5c4_base]
df[, f8_base := pmax(f6_base - f7_cur, 0)]
df[, f9_base := pmax(f7_cur - f6_base, 0)]

df[, h7c3_base := h1c3_cur + h2c3_cur + h3c3_cur + h4c3_cur + h5c3_cur + h6c3_cur]
df[, h7c4_base := h1c4_cur + h2c4_cur + h3c4_cur + h4c4_cur + h5c4_cur + h6c4_cur]
df[, j1_base   := h7c3_base * pit_rate]
df[, j2_base   := j1_base - h7c4_base]
df[, j4_base   := pmax(j2_base - j3_cur, 0)]
df[, j5_base   := pmax(j3_cur - j2_base, 0)]

message("Step8 OK - non-residents: ", format(sum(df$is_nonresident), big.mark = ","),
        " | K8 base excluded for non-residents (MDL mln): ",
        round(sum(pmax(df$k6tot_cur - df$k7tot_cur, 0) * cg_rate_bu * df$is_nonres_cet18) / 1e6, 2))
message("Step8 OK - formula baselines ready")
message("  k8_cur   (MDL mln): ", s(df$k8_cur))
message("  k8_base  (MDL mln): ", s(df$k8_base))
message("  f8_cur   (MDL mln): ", s(df$f8_cur))
message("  j4_cur   (MDL mln): ", s(df$j4_cur))
message("  c5c3_cur (MDL mln): ", s(df$c5c3_cur))

# Step9 CALIBRATION TABLE ----
# check = FALSE: formula equals declared by construction, so no test is possible.
# v10: duplicate "C2 col3 - Capital gain vs K8 base" row removed (same comparison as the K8 row).
# NOTE: the K8 rows compare the residents-only model base with declared K8 for residents
#       (declared K8 x (1 - is_nonres_cet18)). The all-taxpayer row compares with declared K8 (822 MDL mln).

calib_table <- dplyr::bind_rows(
  hdr_c("===== SECTION K ====="),
  
  
 
  
  make_calib_row("K8 base vs declared K8, all taxpayers (PROBLEM by design: non-residents excluded from base)", s(df$k8_base), s(df$k8_cur)),
  
  make_calib_row("K8 base residents vs declared K8 (residents only)", s(df$k8_base), s(df$k8_cur * (1L - df$is_nonres_cet18))),
  
  hdr_c("===== SECTION C - RESIDENTS ====="),
  make_calib_row("C1 col3 - Salary",               s(df$c1c3_cur),   s(df$c1c3_cur),   FALSE),
  make_calib_row("C3.1.1 col3 - Dividends",        s(df$c311c3_cur), s(df$c311c3_cur), FALSE),
  make_calib_row("C3.1 col3 = C3.1.1",             s(df$c31c3_base), s(df$c31c3_cur)),
  make_calib_row("C3.2.1 col3 - Interest",         s(df$c321c3_cur), s(df$c321c3_cur), FALSE),
  make_calib_row("C3.2.2 col3 - Royalty",          s(df$c322c3_cur), s(df$c322c3_cur), FALSE),
  make_calib_row("C3.2 col3 = C3.2.1+C3.2.2",      s(df$c32c3_base), s(df$c32c3_cur)),
  make_calib_row("C3 col3 = C3.1+C3.2",            s(df$c3c3_base),  s(df$c3c3_cur)),
  make_calib_row("C4 col3 - Other income",         s(df$c4c3_cur),   s(df$c4c3_cur),   FALSE),
  make_calib_row("C5 col3 = C1+C2+C3+C4 TOTAL GROSS", s(df$c5c3_base), s(df$c5c3_cur)),
  make_calib_row("C5 col4 = C1w+C2w+C3w+C4w TOTAL WITHHELD", s(df$c5c4_base), s(df$c5c4_cur)),
  hdr_c("===== SECTION D ====="),
  make_calib_row("D1 - Standard personal exemption",  s(df$d1_cur), s(df$d1_cur), FALSE),
  make_calib_row("D2 - Increased personal exemption", s(df$d2_cur), s(df$d2_cur), FALSE),
  make_calib_row("D3 - Standard spouse exemption",    s(df$d3_cur), s(df$d3_cur), FALSE),
  make_calib_row("D4 - Increased spouse exemption",   s(df$d4_cur), s(df$d4_cur), FALSE),
  make_calib_row("D5 - Dependents",                   s(df$d5_cur), s(df$d5_cur), FALSE),
  make_calib_row("D6 - Disabled dependents",          s(df$d6_cur), s(df$d6_cur), FALSE),
  make_calib_row("D7 = (D1 or D2)+(D3 or D4)+D5+D6 TOTAL", s(df$d7_base), s(df$d7_cur)),
  hdr_c("===== SECTION E ====="),
  make_calib_row("E1 - Health insurance premiums",    s(df$e1_cur), s(df$e1_cur), FALSE),
  make_calib_row("E2 - Social security contributions", s(df$e2_cur), s(df$e2_cur), FALSE),
  make_calib_row("E3 - Other deductions (external)",  s(df$e3),     s(df$e3),     FALSE),
  make_calib_row("E4 = E1..E8 TOTAL DEDUCTIONS (declared = DE - D7)", s(df$e4_base),
                 s(df$de_cur - df$d7_cur)),
  hdr_c("===== DE ====="),
  make_calib_row("DE = D7+E4", s(df$de_base), s(df$de_cur)),
  hdr_c("===== SECTION F ====="),
  make_calib_row("F1 = max(C5-DE, 0)",               s(df$f1_base), s(df$f1_cur)),
  make_calib_row("F2 - Donations (declared)",        s(df$f2_cur), s(df$f2_cur), FALSE),
  make_calib_row("F3 = max(F2-F1, 0)",               s(df$f3_base), s(df$f3_cur)),
  make_calib_row("F4 = F1+F3 FINAL TAXABLE INCOME",  s(df$f4_base), s(df$f4_cur)),
  make_calib_row("F5 = F4 x rate1 GROSS PIT",        s(df$f5_base), s(df$f5_cur)),
  make_calib_row("F6 = F5-C5col4",                   s(df$f6_base), s(df$f6_cur)),
  make_calib_row("F7 - Self-paid (declared)",        s(df$f7_cur), s(df$f7_cur), FALSE),
  make_calib_row("F8 = max(F6-F7, 0) TAX PAYABLE",   s(df$f8_base), s(df$f8_cur)),
  make_calib_row("F9 = max(F7-F6, 0) OVERPAID",      s(df$f9_base), s(df$f9_cur)),
  hdr_c("===== SECTION H - NON-RESIDENTS ====="),
  make_calib_row("H1 col3 - Salary",     s(df$h1c3_cur), s(df$h1c3_cur), FALSE),
  make_calib_row("H2 col3 - Lease/rent", s(df$h2c3_cur), s(df$h2c3_cur), FALSE),
  make_calib_row("H3 col3 - Capital gain", s(df$h3c3_cur), s(df$h3c3_cur), FALSE),
  make_calib_row("H4 col3 - Interest",   s(df$h4c3_cur), s(df$h4c3_cur), FALSE),
  make_calib_row("H5 col3 - Royalty",    s(df$h5c3_cur), s(df$h5c3_cur), FALSE),
  make_calib_row("H6 col3 - Other",      s(df$h6c3_cur), s(df$h6c3_cur), FALSE),
  make_calib_row("H7 col3 = H1+...+H6 (H8 SEPARATE)", s(df$h7c3_base), s(df$h7c3_cur)),
  make_calib_row("H7 col4 - Withheld",   s(df$h7c4_base), s(df$h7c4_cur)),
  make_calib_row("H8 col3 - Dividends (SEPARATE)", s(df$h8c3_cur), s(df$h8c3_cur), FALSE),
  hdr_c("===== SECTION J ====="),
  make_calib_row("J1 = H7 x rate1 GROSS TAX Art.91", s(df$j1_base), s(df$j1_cur)),
  make_calib_row("J2 = J1-H7col4",       s(df$j2_base), s(df$j2_cur)),
  make_calib_row("J3 - Self-paid (declared)", s(df$j3_cur), s(df$j3_cur), FALSE),
  make_calib_row("J4 = max(J2-J3, 0) TAX PAYABLE", s(df$j4_base), s(df$j4_cur)),
  make_calib_row("J5 = max(J3-J2, 0) OVERPAID",    s(df$j5_base), s(df$j5_cur)),
  hdr_c("===== GRAND TOTAL PIT (CET18 only) ====="),
  make_calib_row("Total withheld (C5col4 + H7col4)",
                 s(df$c5c4_base) + s(df$h7c4_base), s(df$c5c4_cur) + s(df$h7c4_cur)),
  make_calib_row("Total payable (F8 + J4)",
                 s(df$f8_base) + s(df$j4_base), s(df$f8_cur) + s(df$j4_cur)),
  make_calib_row("TOTAL PIT CET18 = withheld + payable",
                 s(df$c5c4_base) + s(df$h7c4_base) + s(df$f8_base) + s(df$j4_base),
                 s(df$c5c4_cur)  + s(df$h7c4_cur)  + s(df$f8_cur)  + s(df$j4_cur))
)

message("\n================================================================")
message(" Step9 - CALIBRATION CHECK (formula baseline vs declared)")
message(" OK = <1% | MINOR GAP = 1-5% | PROBLEM = >5% | n/a = identity row")
message("================================================================\n")
print(calib_table, n = Inf)

calib_summary <- calib_table |>
  dplyr::filter(Status %in% c("OK", "MINOR GAP", "PROBLEM")) |>
  dplyr::count(Status)

message("\n=== CALIBRATION SUMMARY (tested rows only) ===")
print(calib_summary)

n_problems <- sum(calib_summary$n[calib_summary$Status == "PROBLEM"], na.rm = TRUE)
message(if (n_problems > 0L) paste0("Step9 WARNING: ", n_problems, " PROBLEM row(s)")
        else "Step9 OK - no PROBLEM rows")

# Step10 CAPITAL GAINS DELTA (K SECTION) ----
# k8_reform uses the same residents-only rule as k8_base, so the non-resident delta is zero.

#df[, k8_reform := pmax(k6tot_cur - k7tot_cur, 0) * cg_rate_sim * (1L - is_nonres_cet18)]
df[, k8_reform := pmax(k6tot_cur - k7tot_cur, 0) * cg_rate_sim * (1L - is_nonres_cet18) * as.integer(!is.na(k8_cur) & k8_cur > 0)]

df[, delta_k8  := k8_reform - k8_base]
df[, delta_c2  := delta_k8]

message("Step10 OK - delta_k8 (MDL mln): ", s(df$delta_k8))

# Step11 RESIDENT DIVIDENDS (C SECTION) ----
# Resident dividend withholding is already inside IALS21 DIVA records (Step20).

df[, delta_c311_withheld := 0.0]
df[, c5c3_sim := c5c3_cur + delta_c2]
df[, c5c4_sim := c5c4_cur + delta_c311_withheld]

message("Step11 OK - delta_c311_withheld = 0 (handled in Step20 via IALS21)")

# Step12 EXEMPTION DELTAS (D SECTION) ----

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

message("Step12 OK - delta_d7 (MDL mln): ", s(df$delta_d7))

# Step13 HEALTH INSURANCE DELTA (E1) ----

df[, e1_sim   := e1_cur * scale_e1]
df[, delta_e1 := e1_sim - e1_cur]

message("Step13 OK - delta_e1 (MDL mln): ", s(df$delta_e1))

# Step14 DE AND F CHAIN (formula-to-formula) ----
# Baseline and reform use the same formula chain, so calibration gaps against
# declared values do not appear as reform effects. The declared F8/F9 are then
# moved by the formula delta.

df[, delta_de := delta_d7 + delta_e1]
df[, de_sim   := de_cur + delta_de]

# Baseline chain (BU rate)
df[, f1_bu_chain := pmax(c5c3_cur - de_cur, 0)]
df[, f3_bu_chain := pmax(f2_cur - f1_bu_chain, 0)]
df[, f4_bu_chain := f1_bu_chain + f3_bu_chain]
df[, f5_bu_chain := f4_bu_chain * rate1_bu]
df[, f6_bu_chain := f5_bu_chain - c5c4_cur]
df[, f8_bu_chain := pmax(f6_bu_chain - f7_cur, 0)]
df[, f9_bu_chain := pmax(f7_cur - f6_bu_chain, 0)]

# Simulation chain (SIM rate)
df[, f1_sim := pmax(c5c3_sim - de_sim, 0)]
df[, f3_sim := pmax(f2_cur - f1_sim, 0)]
df[, f4_sim := f1_sim + f3_sim]
df[, f5_sim := f4_sim * rate1_sim]
df[, f6_sim := f5_sim - c5c4_sim]
df[, f8_sim := pmax(f6_sim - f7_cur, 0)]
df[, f9_sim := pmax(f7_cur - f6_sim, 0)]

# Formula deltas
df[, delta_f8 := f8_sim - f8_bu_chain]
df[, delta_f9 := f9_sim - f9_bu_chain]

# Declared values moved by the formula delta (equal to declared when no reform)
df[, f8_sim_decl := pmax(f8_cur + delta_f8, 0)]
df[, f9_sim_decl := pmax(f9_cur + delta_f9, 0)]

message("Step14 OK - delta_f8: ", s(df$delta_f8), " | delta_f9: ", s(df$delta_f9),
        " (MDL mln)")

# Step15 H8 NON-RESIDENT DIVIDEND DELTA ----
# H8 dividends are NOT in IALS21. The delta is CET18-only.
# Switch: include_h8_withheld (top of script). Current decision: FALSE.

df[, delta_h8_withheld := dplyr::if_else(
  h8c3_cur > 0, h8c3_cur * (rate_DIVA_sim - rate_DIVA_bu), 0.0)]
df[, delta_h8_used := if (include_h8_withheld) delta_h8_withheld else 0.0]

df[, h7c3_sim := h7c3_cur]
df[, h7c4_sim := h7c4_cur]

message("Step15 OK - delta_h8_withheld: ", s(df$delta_h8_withheld),
        " | included in totals: ", include_h8_withheld)

# Step16 J SECTION DELTAS (non-residents only, formula-to-formula) ----
# is_nonresident is defined in Step8 (v10). The v9 definition using j1_cur was removed.

df[, delta_h3 := dplyr::if_else(
  is_nonresident & h3c3_cur > 0,
  h3c3_cur * (cg_rate_sim / cg_rate_bu - 1), 0.0)]

df[, delta_j1 := dplyr::if_else(is_nonresident, delta_h3 * rate1_sim, 0.0)]

df[, j4_formula_bu  := pmax(j2_cur - j3_cur, 0)]
df[, j4_formula_sim := pmax(j2_cur + delta_j1 - j3_cur, 0)]
df[, j5_formula_bu  := pmax(j3_cur - j2_cur, 0)]
df[, j5_formula_sim := pmax(j3_cur - (j2_cur + delta_j1), 0)]

df[, delta_j4 := dplyr::if_else(is_nonresident, j4_formula_sim - j4_formula_bu, 0.0)]
df[, delta_j5 := dplyr::if_else(is_nonresident, j5_formula_sim - j5_formula_bu, 0.0)]

df[, j2_sim := dplyr::if_else(is_nonresident, j2_cur + delta_j1, j2_cur)]
df[, j4_sim := j4_cur + delta_j4]
df[, j5_sim := pmax(j5_cur + delta_j5, 0)]

message("Step16 OK - non-residents: ", format(sum(df$is_nonresident, na.rm = TRUE), big.mark = ","),
        " | delta_j4: ", s(df$delta_j4), " | delta_j5: ", s(df$delta_j5))

# Step17 DELTA VERIFICATION ----

message("\n=== Step17 - DELTA VERIFICATION (MDL mln) ===")
message("  delta_k8            : ", s(df$delta_k8))
message("  delta_c311_withheld : ", s(df$delta_c311_withheld))
message("  delta_h8_used       : ", s(df$delta_h8_used))
message("  delta_d7            : ", s(df$delta_d7))
message("  delta_e1            : ", s(df$delta_e1))
message("  delta_f8            : ", s(df$delta_f8))
message("  delta_f9            : ", s(df$delta_f9))
message("  delta_j4            : ", s(df$delta_j4))

# Step18 COMBINED CALIBRATION AND REFORM TABLE ----

summary_table <- dplyr::bind_rows(
  hdr_s("===== RESIDENTS ====="),
  make_row("C5 col3 - Gross income",
           s(df$c5c3_base), s(df$c5c3_cur), s(df$c5c3_sim)),
  make_row("C5 col4 - Tax withheld at source",
           s(df$c5c4_base), s(df$c5c4_cur), s(df$c5c4_sim)),
  make_row("D7 - Total exemptions",
           s(df$d7_base), s(df$d7_cur), s(df$d7_sim)),
  make_row("E1 - Health insurance deduction",
           s(df$e1_cur), s(df$e1_cur), s(df$e1_sim)),
  make_row("E4 - Total deductions",
           s(df$e4_base), s(df$de_cur - df$d7_cur),
           s(df$e4_base + df$delta_e1)),
  make_row("DE - Exemptions + deductions",
           s(df$de_base), s(df$de_cur), s(df$de_sim)),
  make_row("F1 - Taxable income before donations",
           s(df$f1_base), s(df$f1_cur), s(df$f1_sim)),
  make_row("F4 - Final taxable income",
           s(df$f4_base), s(df$f4_cur), s(df$f4_sim)),
  make_row("F5 - Gross PIT",
           s(df$f5_base), s(df$f5_cur), s(df$f5_sim)),
  make_row("F6 - Net tax after withheld",
           s(df$f6_base), s(df$f6_cur), s(df$f6_sim)),
  make_row("F8 - Tax payable",
           s(df$f8_base), s(df$f8_cur), s(df$f8_sim_decl)),
  make_row("F9 - Tax overpaid",
           s(df$f9_base), s(df$f9_cur), s(df$f9_sim_decl)),
  hdr_s("===== CAPITAL GAINS ====="),
  # make_row("K8 - Taxable capital gain",
  #          s(df$k8_base), s(df$k8_cur), s(df$k8_reform)),
  make_row("K8 - Taxable capital gain (residents only)",
           s(df$k8_base), s(df$k8_cur * (1L - df$is_nonres_cet18)), s(df$k8_reform)),
  
  hdr_s("===== NON-RESIDENTS ====="),
  make_row("H7 col3 - Gross income",
           s(df$h7c3_base), s(df$h7c3_cur), s(df$h7c3_sim)),
  make_row("H7 col4 - Tax withheld",
           s(df$h7c4_base), s(df$h7c4_cur), s(df$h7c4_sim)),
  make_row("J1 - Gross tax Art.91",
           s(df$j1_base), s(df$j1_cur), s(df$j1_cur + df$delta_j1)),
  make_row("J4 - Tax payable",
           s(df$j4_base), s(df$j4_cur), s(df$j4_sim)),
  make_row("J5 - Tax overpaid",
           s(df$j5_base), s(df$j5_cur), s(df$j5_sim)),
  hdr_s("===== GRAND TOTAL CET18 ====="),
  make_row("Total withheld (C5col4 + H7col4)",
           s(df$c5c4_base) + s(df$h7c4_base),
           s(df$c5c4_cur)  + s(df$h7c4_cur),
           s(df$c5c4_sim)  + s(df$h7c4_sim)),
  make_row("Total payable (F8 + J4)",
           s(df$f8_base) + s(df$j4_base),
           s(df$f8_cur)  + s(df$j4_cur),
           s(df$f8_sim_decl) + s(df$j4_sim)),
  make_row("TOTAL PIT CET18 = withheld + payable",
           s(df$c5c4_base) + s(df$h7c4_base) + s(df$f8_base) + s(df$j4_base),
           s(df$c5c4_cur)  + s(df$h7c4_cur)  + s(df$f8_cur)  + s(df$j4_cur),
           s(df$c5c4_sim)  + s(df$h7c4_sim)  + s(df$f8_sim_decl) + s(df$j4_sim))
)

message("\n================================================================")
message(" Step18 - COMBINED CALIBRATION + REFORM TABLE | Year: ", sim_year)
message(" Values in MDL millions")
message("================================================================\n")
print(summary_table, n = Inf)

# Step19 PIT BREAKDOWN: WITHHELD vs PAYABLE ----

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
    s(df$c5c4_cur) + s(df$f8_cur),
    NA, s(df$h7c4_cur), s(df$h1c4_cur), s(df$h2c4_cur),
    s(df$h3c4_cur), s(df$h4c4_cur), s(df$h5c4_cur), s(df$h6c4_cur),
    s(df$h8c4_cur), s(df$j4_cur), s(df$j5_cur),
    s(df$h7c4_cur) + s(df$j4_cur),
    NA,
    s(df$c5c4_cur) + s(df$h7c4_cur),
    s(df$f8_cur) + s(df$j4_cur),
    s(df$c5c4_cur) + s(df$h7c4_cur) + s(df$f8_cur) + s(df$j4_cur)
  ),
  Reform_sim_mln = c(
    NA, s(df$c5c4_sim), s(df$c1c4_cur),
    s(df$c311c4_cur) + s(df$delta_c311_withheld),
    s(df$c3c4_cur)   + s(df$delta_c311_withheld),
    s(df$c4c4_cur), s(df$f8_sim_decl), s(df$f9_sim_decl),
    s(df$c5c4_sim) + s(df$f8_sim_decl),
    NA, s(df$h7c4_sim), s(df$h1c4_cur), s(df$h2c4_cur),
    s(df$h3c4_cur), s(df$h4c4_cur), s(df$h5c4_cur), s(df$h6c4_cur),
    s(df$h8c4_cur) + s(df$delta_h8_used),
    s(df$j4_sim), s(df$j5_sim),
    s(df$h7c4_sim) + s(df$j4_sim),
    NA,
    s(df$c5c4_sim) + s(df$h7c4_sim),
    s(df$f8_sim_decl) + s(df$j4_sim),
    s(df$c5c4_sim) + s(df$h7c4_sim) + s(df$f8_sim_decl) + s(df$j4_sim)
  )
) |>
  dplyr::mutate(
    Delta_mln = round(Reform_sim_mln - Declared_mln, 2),
    Delta_pct = dplyr::case_when(
      is.na(Declared_mln) | Declared_mln == 0 ~ NA_real_,
      TRUE ~ round((Reform_sim_mln - Declared_mln) / abs(Declared_mln) * 100, 2)),
    Declared_mln   = round(Declared_mln,   2),
    Reform_sim_mln = round(Reform_sim_mln, 2)
  )

message("\n================================================================")
message(" Step19 - PIT BREAKDOWN: WITHHELD vs PAYABLE | RES vs NON-RES")
message("================================================================\n")
print(pit_breakdown, n = Inf)

# Step20 IALS21 DIVIDEND REFORM IMPACT ----

ials_diva_delta_mln       <- 0.0
ials_diva_gross_mln       <- NA_real_
ials21_total_withheld_mln <- 0.0

div_codes <- c("DIVA", "DIV A", "DIV")

if (nrow(ials21) > 0L &&
    all(c("codsur_cdc", "gross_income", "tax_withheld") %in% names(ials21))) {
  
  ials21_total_withheld_mln <- sum(ials21$tax_withheld, na.rm = TRUE) / 1e6
  
  ials_diva <- ials21[codsur_cdc %in% div_codes, .(
    gross_dividends_mln = sum(gross_income, na.rm = TRUE) / 1e6)]
  ials_diva[, delta_dividend_mln := gross_dividends_mln * (rate_DIVA_sim - rate_DIVA_bu)]
  
  ials_diva_gross_mln <- ials_diva$gross_dividends_mln[1]
  ials_diva_delta_mln <- ials_diva$delta_dividend_mln[1]
  
  message("Step20 OK - IALS21 DIVA reform (rate differential):")
  message("  Dividend codes              : ", paste(div_codes, collapse = ", "))
  message("  Gross dividends (MDL mln)   : ", round(ials_diva_gross_mln, 2))
  message("  Delta DIVA (MDL mln)        : ", round(ials_diva_delta_mln, 2))
  message("  IALS21 total withheld (mln) : ", round(ials21_total_withheld_mln, 2))
} else {
  message("Step20 WARNING - IALS21 unavailable. DIVA delta set to 0.")
}

# Step21 TOTAL PIT SUMMARY (CET18 + IALS21 + H8) ----

f8_bu_mln  <- s(df$f8_cur)
f8_sim_mln <- s(df$f8_sim_decl)
j4_bu_mln  <- s(df$j4_cur)
j4_sim_mln <- s(df$j4_sim)
f9_bu_mln  <- s(df$f9_cur)
f9_sim_mln <- s(df$f9_sim_decl)
j5_bu_mln  <- s(df$j5_cur)
j5_sim_mln <- s(df$j5_sim)
h8_delta_mln <- s(df$delta_h8_used)

cet18_total_pit_summary <- tibble::tibble(
  Component = c(
    "IALS21 - all withheld at source (SAL+DIVA+FOL+ROY+all)",
    "CET18 - F8 residents payable",
    "CET18 - J4 non-residents payable",
    "CET18 - F9 residents refund (negative)",
    "CET18 - J5 non-residents refund (negative)",
    "CET18 - H8 non-resident dividend withholding (delta only)",
    "TOTAL PIT"
  ),
  Baseline_mln = c(
    round(ials21_total_withheld_mln, 2),
    round(f8_bu_mln, 2),
    round(j4_bu_mln, 2),
    round(-f9_bu_mln, 2),
    round(-j5_bu_mln, 2),
    0,
    NA_real_
  ),
  Reform_sim_mln = c(
    round(ials21_total_withheld_mln + ials_diva_delta_mln, 2),
    round(f8_sim_mln, 2),
    round(j4_sim_mln, 2),
    round(-f9_sim_mln, 2),
    round(-j5_sim_mln, 2),
    round(h8_delta_mln, 2),
    NA_real_
  )
) |>
  dplyr::mutate(
    Delta_mln = round(Reform_sim_mln - Baseline_mln, 2),
    Delta_pct = dplyr::case_when(
      is.na(Baseline_mln) | Baseline_mln == 0 ~ NA_real_,
      TRUE ~ round((Reform_sim_mln - Baseline_mln) / abs(Baseline_mln) * 100, 2))
  )

total_row <- nrow(cet18_total_pit_summary)
cet18_total_pit_summary$Baseline_mln[total_row]   <- round(sum(cet18_total_pit_summary$Baseline_mln[1:(total_row - 1)], na.rm = TRUE), 2)
cet18_total_pit_summary$Reform_sim_mln[total_row] <- round(sum(cet18_total_pit_summary$Reform_sim_mln[1:(total_row - 1)], na.rm = TRUE), 2)
cet18_total_pit_summary$Delta_mln[total_row]      <- round(cet18_total_pit_summary$Reform_sim_mln[total_row] - cet18_total_pit_summary$Baseline_mln[total_row], 2)
cet18_total_pit_summary$Delta_pct[total_row]      <- round(cet18_total_pit_summary$Delta_mln[total_row] / cet18_total_pit_summary$Baseline_mln[total_row] * 100, 2)

baseline_total_mln          <- cet18_total_pit_summary$Baseline_mln[total_row]
reform_total_delta_sim_year <- cet18_total_pit_summary$Delta_mln[total_row]

cet18_net_delta <- round((f8_sim_mln + j4_sim_mln - f9_sim_mln - j5_sim_mln) -
                           (f8_bu_mln + j4_bu_mln - f9_bu_mln - j5_bu_mln), 2)

message("\n=== Step21 - TOTAL PIT BASELINE vs REFORM (MDL mln) ===")
print(cet18_total_pit_summary, n = Inf)
message("Step21 - reform_total_delta_sim_year: ", reform_total_delta_sim_year)

# Step22 REFORM DECOMPOSITION WITH RECONCILIATION ----
# Capital gains effect is measured at the BU rate (pure capital gains effect).
# Rate and parameter effects are linear approximations in items 5 and 6.

df_cg_only <- data.table::copy(df)

df_cg_only[, c5c3_cg := c5c3_cur + delta_c2]
df_cg_only[, f1_cg   := pmax(c5c3_cg - de_cur, 0)]
df_cg_only[, f3_cg   := pmax(f2_cur - f1_cg, 0)]
df_cg_only[, f5_cg   := (f1_cg + f3_cg) * rate1_bu]
df_cg_only[, f6_cg   := f5_cg - c5c4_cur]
df_cg_only[, f8_cg   := pmax(f6_cg - f7_cur, 0)]
df_cg_only[, delta_f8_cg := f8_cg - f8_bu_chain]

df_cg_only[, delta_j4_cg := dplyr::if_else(
  is_nonresident,
  pmax(j2_cur + delta_j1 - j3_cur, 0) - pmax(j2_cur - j3_cur, 0),
  0.0)]

delta_capgain_actual    <- round(s(df_cg_only$delta_f8_cg) + s(df_cg_only$delta_j4_cg), 2)
delta_capgain_linear    <- round(s(df$delta_k8) * rate1_bu, 2)
delta_capgain_threshold <- round(delta_capgain_actual - delta_capgain_linear, 2)

delta_div_cet18_res    <- 0.0
delta_div_cet18_nonres <- round(h8_delta_mln, 2)
delta_div_ials21       <- round(ials_diva_delta_mln, 2)
delta_exempt           <- round(s(df$delta_d7) * (-rate1_sim), 2)
delta_e1_impact        <- round(s(df$delta_e1) * (-rate1_sim), 2)

delta_total_items <- round(
  delta_capgain_actual + delta_div_ials21 + delta_div_cet18_res +
    delta_div_cet18_nonres + delta_exempt + delta_e1_impact, 2)

reconciliation_residual <- round(reform_total_delta_sim_year - delta_total_items, 2)

safe_pct <- function(x) {
  ifelse(is.na(baseline_total_mln) | baseline_total_mln == 0,
         NA_real_, round(x / baseline_total_mln * 100, 3))
}

cet18_decomp_table <- tibble::tibble(
  Reform_element = c(
    "1. Capital gains inclusion rate change (F8+J4, BU rate)",
    "   Linear approximation (delta_k8 x rate1 BU)",
    "   Threshold crossing effect (actual minus linear)",
    "2. Dividends IALS21 rate change (includes residents)",
    "3. Dividends CET18 residents C3.1.1 (in item 2, set to 0)",
    "4. Dividends CET18 non-residents H8 (switch include_h8_withheld)",
    "5. Exemption changes D7 (linear, rate1 SIM)",
    "6. Health insurance deduction E1 (linear, rate1 SIM)",
    "7. Donation reform (not simulatable)",
    "TOTAL IDENTIFIABLE REFORM IMPACT (items 1, 2, 3, 4, 5, 6)",
    "RECONCILIATION RESIDUAL vs Step21 total"
  ),
  MDL_millions = c(
    delta_capgain_actual, delta_capgain_linear, delta_capgain_threshold,
    delta_div_ials21, delta_div_cet18_res, delta_div_cet18_nonres,
    delta_exempt, delta_e1_impact, NA_real_,
    delta_total_items, reconciliation_residual
  ),
  Pct_of_baseline = c(
    safe_pct(delta_capgain_actual), safe_pct(delta_capgain_linear),
    safe_pct(delta_capgain_threshold), safe_pct(delta_div_ials21),
    safe_pct(delta_div_cet18_res), safe_pct(delta_div_cet18_nonres),
    safe_pct(delta_exempt), safe_pct(delta_e1_impact), NA_real_,
    safe_pct(delta_total_items), safe_pct(reconciliation_residual)
  ),
  Source = c(
    "CET18 - actual simulation at BU rate",
    "CET18 - linear approximation",
    "CET18 - nonlinear threshold effect",
    "IALS21",
    "Included in IALS21 - not added separately",
    "CET18 non-residents",
    "CET18 - linear",
    "CET18 - linear",
    "NOT simulatable",
    "CET18 + IALS21",
    "Step21 total minus item total (rate effects and nonlinearity not in items)"
  )
) |>
  dplyr::mutate(
    MDL_millions    = round(MDL_millions, 2),
    Pct_of_baseline = round(Pct_of_baseline, 3)
  )

message("\n=== Step22 - DECOMPOSITION BY REFORM ELEMENT ===")
message("Baseline total PIT: ", baseline_total_mln, " MDL mln")
print(cet18_decomp_table, n = Inf)
message("Step22 - reconciliation residual: ", reconciliation_residual,
        " MDL mln (non-zero = effects not in items)")

# Step23 INJECT CET18 DELTAS INTO PIT_taxpayer_wide_dt ----

reform_active <- abs(cg_rate_sim   - cg_rate_bu)   > 1e-9 |
  abs(rate_DIVA_sim - rate_DIVA_bu) > 1e-9 |
  abs(rate1_sim     - rate1_bu)     > 1e-9 |
  abs(scale_d1 - 1) > 1e-9 | abs(scale_d2 - 1) > 1e-9 |
  abs(scale_d4 - 1) > 1e-9 | abs(scale_d5 - 1) > 1e-9 |
  abs(scale_d6 - 1) > 1e-9 | abs(scale_e1 - 1) > 1e-9

message("Step23 - reform_active: ", reform_active)

if (exists("PIT_taxpayer_wide_dt", envir = .GlobalEnv)) {
  
  wide_dt <- data.table::as.data.table(
    data.table::copy(get("PIT_taxpayer_wide_dt", envir = .GlobalEnv)))
  wide_dt[, cod_fiscal := as.character(cod_fiscal)]
  
  # Freeze pre-injection gross base and Init decile/centile per taxpayer.
  # Step 27 derives cut points from these so CET-only rows match Init exactly.
  assign("cet18_pre_inj_ref", data.table::data.table(
    cod_fiscal = wide_dt$cod_fiscal,
    g  = wide_dt$total_gross_income,
    dg = wide_dt$decile_group,
    cg = wide_dt$centile_group), envir = .GlobalEnv)
  
  cet18_inject_dt <- df[, .(
    cod_fiscal         = `IDNP codificat`,
    cet18_k8_bu_tmp    = k8_base,
    cet18_k8_sim_tmp   = k8_reform,
    cet18_delta_f8_tmp = delta_f8,
    cet18_delta_j4_tmp = delta_j4
  )]
  
  data.table::setkey(cet18_inject_dt, cod_fiscal)
  data.table::setkey(wide_dt, cod_fiscal)
  
  wide_dt[cet18_inject_dt, `:=`(
    cet18_k8_bu_tmp    = i.cet18_k8_bu_tmp,
    cet18_k8_sim_tmp   = i.cet18_k8_sim_tmp,
    cet18_delta_f8_tmp = i.cet18_delta_f8_tmp,
    cet18_delta_j4_tmp = i.cet18_delta_j4_tmp
  )]
  
  wide_dt[is.na(cet18_k8_bu_tmp),    cet18_k8_bu_tmp    := 0.0]
  wide_dt[is.na(cet18_k8_sim_tmp),   cet18_k8_sim_tmp   := 0.0]
  wide_dt[is.na(cet18_delta_f8_tmp), cet18_delta_f8_tmp := 0.0]
  wide_dt[is.na(cet18_delta_j4_tmp), cet18_delta_j4_tmp := 0.0]
  
  # BU: K8 capital gains only. F8/J4 base handled at aggregate level.
  wide_dt[, inv_gross_income   := inv_gross_income   + cet18_k8_bu_tmp]
  wide_dt[, total_gross_income := total_gross_income + cet18_k8_bu_tmp]
  
  # SIM: reform deltas only, and only when a reform is active
  if (reform_active) {
    wide_dt[, investment_pit_sim := investment_pit_sim +
              cet18_delta_f8_tmp + cet18_delta_j4_tmp]
    wide_dt[, inv_gross_income   := inv_gross_income   - cet18_k8_bu_tmp + cet18_k8_sim_tmp]
    wide_dt[, total_gross_income := total_gross_income - cet18_k8_bu_tmp + cet18_k8_sim_tmp]
  }
  
  wide_dt[, pitax_bu  := pmax(wages_pit_bu  + investment_pit_bu  + business_pit_bu,  0)]
  wide_dt[, pitax_sim := pmax(wages_pit_sim + investment_pit_sim + business_pit_sim, 0)]
  
  wide_dt[, `:=`(
    cet18_k8_bu_tmp = NULL, cet18_k8_sim_tmp = NULL,
    cet18_delta_f8_tmp = NULL, cet18_delta_j4_tmp = NULL
  )]
  
  n_matched <- sum(cet18_inject_dt$cod_fiscal %in% wide_dt$cod_fiscal)
  
  message("Step23 OK - CET18 injected into PIT_taxpayer_wide_dt")
  message("  Matched taxpayers       : ", format(n_matched, big.mark = ","))
  message("  K8_bu injected (mln)    : ", s(df$k8_base))
  message("  delta_f8 injected (mln) : ", s(df$delta_f8))
  message("  delta_j4 injected (mln) : ", s(df$delta_j4))
  
  assign("PIT_taxpayer_wide_dt", wide_dt, envir = .GlobalEnv)
} else {
  message("Step23 INFO - PIT_taxpayer_wide_dt not in .GlobalEnv. Standalone mode.")
}

# Step24 UPDATE pit_summary_df (if present) ----
# SIM = BU + total reform delta for the simulation year (includes IALS21 DIVA).

if (exists("pit_summary_df", envir = .GlobalEnv)) {
  
  pit_summary_df <- data.table::as.data.table(
    data.table::copy(get("pit_summary_df", envir = .GlobalEnv)))
  
  if ("year" %in% names(pit_summary_df) && sim_year %in% pit_summary_df$year) {
    
    pit_summary_df[year == sim_year,
                   `Simulation (LCU Mil)` :=
                     `Business as usual (LCU Mil)` + reform_total_delta_sim_year]
    
    pit_summary_df[year == sim_year,
                   `Fiscal impact (LCU Mil)` :=
                     round(`Simulation (LCU Mil)` - `Business as usual (LCU Mil)`, 2)]
    
    pit_summary_df[year == sim_year,
                   `Fiscal impact (%)` :=
                     round(`Fiscal impact (LCU Mil)` / `Business as usual (LCU Mil)` * 100, 2)]
    
    message("Step24 OK - pit_summary_df updated for year ", sim_year)
    assign("pit_summary_df",       pit_summary_df, envir = .GlobalEnv)
    assign("pit_summary_df_final", pit_summary_df, envir = .GlobalEnv)
  } else {
    message("Step24 INFO - year ", sim_year, " not in pit_summary_df. Skipping.")
  }
} else {
  message("Step24 INFO - pit_summary_df not in .GlobalEnv. Skipped (Calc uses cet18_agg_correction).")
}

# Step25 cet18_declaration_summary (separate table, NOT in income type table) ----

n_f8_total <- nrow(df[f8_cur > 0])
n_j4_total <- nrow(df[j4_cur > 0])

if (nrow(ials21) > 0L && "tinsal_cds" %in% names(ials21)) {
  ials21_ids_vec  <- unique(ials21$tinsal_cds)
  is_unique_cet18 <- !df$`IDNP codificat` %in% ials21_ids_vec
  n_f8 <- nrow(df[f8_cur > 0 & is_unique_cet18])
  n_j4 <- nrow(df[j4_cur > 0 & is_unique_cet18])
} else {
  n_f8 <- n_f8_total
  n_j4 <- n_j4_total
  message("Step25 - IALS21 not available - using total filer counts")
}

cet18_declaration_summary <- data.table::data.table(
  year                 = sim_year,
  codsur_cdc           = c("F8_CET18", "J4_CET18"),
  description          = c("Residents - tax payable", "Non-residents - tax payable"),
  total_filers         = c(n_f8_total, n_j4_total),
  unique_filers        = c(n_f8, n_j4),
  overlap_with_ials21  = c(n_f8_total - n_f8, n_j4_total - n_j4),
  gross_income_bu_mil  = c(s(df$k8_base), s(df$h7c3_cur)),
  gross_income_sim_mil = c(s(df$k8_reform), s(df$h7c3_sim)),
  pitax_bu_mil         = c(f8_bu_mln, j4_bu_mln),
  pitax_sim_mil        = c(f8_sim_mln, j4_sim_mln),
  fiscal_impact_mil    = c(round(if (reform_active) s(df$delta_f8) else 0, 2),
                           round(if (reform_active) s(df$delta_j4) else 0, 2)),
  refund_bu_mil        = c(f9_bu_mln, j5_bu_mln),
  refund_sim_mil       = c(f9_sim_mln, j5_sim_mln),
  net_pit_bu_mil       = c(round(f8_bu_mln - f9_bu_mln, 2), round(j4_bu_mln - j5_bu_mln, 2)),
  net_pit_sim_mil      = c(round(f8_sim_mln - f9_sim_mln, 2), round(j4_sim_mln - j5_sim_mln, 2)),
  etr_bu_percent       = c(NA_real_, NA_real_),
  etr_sim_percent      = c(NA_real_, NA_real_),
  etr_note             = c("NA - see methodology note", "NA - see methodology note"),
  calculation_logic    = c("CET18_F8_declaration", "CET18_J4_declaration")
)

message("Step25 OK - cet18_declaration_summary built")
message("  F8: total=", n_f8_total, " unique=", n_f8, " | FI=", round(s(df$delta_f8), 2))
message("  J4: total=", n_j4_total, " unique=", n_j4, " | FI=", round(s(df$delta_j4), 2))

# Step26 ASSIGN OUTPUTS TO GLOBALENV AND CLEAN UP ----

cet18_individual_sim <- df[, .(
  `IDNP codificat`,
  k8_cur, k8_base, k8_reform, delta_k8,
  c5c3_cur, c5c3_sim, c5c4_cur, c5c4_sim,
  d7_cur, d7_sim, delta_d7,
  e1_cur, e1_sim, delta_e1,
  de_cur, de_sim, delta_de,
  f8_cur, f8_sim_decl, delta_f8,
  f9_cur, f9_sim_decl, delta_f9,
  h7c3_cur, h7c3_sim, h7c4_cur, h7c4_sim,
  delta_j1, delta_h3,
  j4_cur, j4_sim, delta_j4,
  j5_cur, j5_sim, delta_j5,
  is_nonresident, delta_c311_withheld, delta_h8_withheld, delta_h8_used
)]

cet18_agg_correction <- list(
  sim_year                    = sim_year,
  cet18_data_year             = base_year,
  f8_bu_mln                   = f8_bu_mln,
  j4_bu_mln                   = j4_bu_mln,
  f9_bu_mln                   = f9_bu_mln,
  j5_bu_mln                   = j5_bu_mln,
  f8_sim_mln                  = f8_sim_mln,
  j4_sim_mln                  = j4_sim_mln,
  f9_sim_mln                  = f9_sim_mln,
  j5_sim_mln                  = j5_sim_mln,
  cet18_net_delta_mln         = cet18_net_delta,
  h8_delta_mln                = h8_delta_mln,
  reform_total_delta_sim_year = reform_total_delta_sim_year,
  ials_diva_delta_mln         = ials_diva_delta_mln,
  ials_diva_gross_mln         = ials_diva_gross_mln,
  ials_gross_by_code          = if (nrow(ials21) > 0L && "codsur_cdc" %in% names(ials21)) {
    agg <- ials21[, .(gross_mln = sum(gross_income, na.rm = TRUE) / 1e6), by = .(codsur_cdc)]
    setNames(as.list(agg$gross_mln), as.character(agg$codsur_cdc))
  } else list(),
  rate_DIVA_bu                = rate_DIVA_bu,
  rate_DIVA_sim               = rate_DIVA_sim,
  ials21_total_withheld_mln   = ials21_total_withheld_mln,
  reform_active               = reform_active
)

assign("cet18_individual_sim",      cet18_individual_sim,      envir = .GlobalEnv)
assign("cet18_total_pit_summary",   cet18_total_pit_summary,   envir = .GlobalEnv)
assign("cet18_decomp_table",        cet18_decomp_table,        envir = .GlobalEnv)
assign("cet18_summary_table",       summary_table,             envir = .GlobalEnv)
assign("cet18_calib_table",         calib_table,               envir = .GlobalEnv)
assign("cet18_pit_breakdown",       pit_breakdown,             envir = .GlobalEnv)
assign("cet18_declaration_summary", cet18_declaration_summary, envir = .GlobalEnv)
assign("cet18_agg_correction",      cet18_agg_correction,      envir = .GlobalEnv)

rm(df, df_cg_only, params_bu_yr, params_sim_yr, params_base_yr,
   params_raw_full, params_sim_full,
   make_calib_row, make_row, hdr_c, hdr_s, get_param, s, safe_pct)
gc(FALSE)

# Step27 CET18-ONLY TAXPAYERS ----
# BU and C1-C5 col3: cet18_slim (GlobalEnv, else PIT_CACHE).
# SIM declared columns: cet18_individual_sim if present, else SIM = BU.
# Ranking: Init decile/centile (PIT_CACHE$cet18_only_rank), same base as Init. Net tax per IDNP: max(F8 + J4 - F9 - J5, 0).
# Aggregate correction for the group is applied in Calc via cet18_only_bu_mln.

rank_obj <- if (!is.null(pit_cache_obj)) pit_cache_obj$cet18_only_rank else NULL
cet18_src <- if (exists("cet18_slim", envir = .GlobalEnv)) {
  get("cet18_slim", envir = .GlobalEnv)
} else if (!is.null(pit_cache_obj)) {
  pit_cache_obj$cet18_slim
} else {
  NULL
}

if (is.null(rank_obj) || nrow(rank_obj) == 0L) {
  message("Step27 INFO - cet18_only_rank not in PIT_CACHE. Skipped.")
} else if (is.null(cet18_src)) {
  message("Step27 INFO - cet18_slim not found in GlobalEnv or PIT_CACHE. Skipped.")
} else if (!exists("PIT_taxpayer_wide_dt", envir = .GlobalEnv)) {
  message("Step27 INFO - PIT_taxpayer_wide_dt not in .GlobalEnv. Skipped (standalone mode).")
} else {
  
  ials_ids_vec <- if (nrow(ials21) > 0L) unique(ials21$tinsal_cds) else character(0)
  rank_keys    <- unique(na.omit(as.character(rank_obj$tinsal_cds)))
  
  src <- data.table::as.data.table(cet18_src)
  src[, idnp := norm_idnp(`IDNP codificat`)]
  rank_keys <- unique(na.omit(norm_idnp(rank_keys)))
  src <- src[!is.na(idnp) & !idnp %in% ials_ids_vec & idnp %in% rank_keys]
  
  bu_dt <- src[, .(
    c1c3 = sum(c1c3_cur, na.rm = TRUE),
    c2c3 = sum(c2c3_cur, na.rm = TRUE),
    c3c3 = sum(c3c3_cur, na.rm = TRUE),
    c4c3 = sum(c4c3_cur, na.rm = TRUE),
    c5c3 = sum(c5c3_cur, na.rm = TRUE),
    f8_bu = sum(f8_cur, na.rm = TRUE),
    j4_bu = sum(j4_cur, na.rm = TRUE),
    f9_bu = sum(f9_cur, na.rm = TRUE),
    j5_bu = sum(j5_cur, na.rm = TRUE)
  ), by = idnp]
  
  sim_src_ok <- exists("cet18_individual_sim", envir = .GlobalEnv) &&
    all(c("f8_sim_decl", "j4_sim", "f9_sim_decl", "j5_sim") %in%
          names(get("cet18_individual_sim", envir = .GlobalEnv)))
  
  if (sim_src_ok) {
    ind <- data.table::as.data.table(get("cet18_individual_sim", envir = .GlobalEnv))
    ind[, idnp := norm_idnp(`IDNP codificat`)]
    sim_dt <- ind[idnp %in% bu_dt$idnp, .(
      f8_sim = sum(f8_sim_decl, na.rm = TRUE),
      j4_sim = sum(j4_sim,      na.rm = TRUE),
      f9_sim = sum(f9_sim_decl, na.rm = TRUE),
      j5_sim = sum(j5_sim,      na.rm = TRUE)
    ), by = idnp]
    bu_dt <- merge(bu_dt, sim_dt, by = "idnp", all.x = TRUE)
  } else {
    message("Step27 INFO - SIM declared columns not available. SIM = BU for CET-only group.")
    bu_dt[, `:=`(f8_sim = NA_real_, j4_sim = NA_real_, f9_sim = NA_real_, j5_sim = NA_real_)]
  }
  for (cc in c("f8", "j4", "f9", "j5")) {
    sc <- paste0(cc, "_sim"); bc <- paste0(cc, "_bu")
    bu_dt[is.na(get(sc)), (sc) := get(bc)]
  }
  
  bu_dt[, net_unfloored := f8_bu + j4_bu - f9_bu - j5_bu]
  bu_dt[, net_bu  := pmax(net_unfloored, 0)]
  bu_dt[, net_sim := pmax(f8_sim + j4_sim - f9_sim - j5_sim, 0)]
  
  wide_dt <- data.table::as.data.table(get("PIT_taxpayer_wide_dt", envir = .GlobalEnv))
  wide_dt[, cod_fiscal := as.character(cod_fiscal)]
  
  # Decile and centile come from Init (cet18_only_rank), which ranks the same
  # population on the same base (K8 + C5 col 3). No cut points are rebuilt here.
  rank_src <- data.table::as.data.table(rank_obj)
  rank_src[, idnp := norm_idnp(tinsal_cds)]
  rank_src <- unique(
    rank_src[!is.na(idnp), .(idnp, decile_init = as.integer(decile), centile_init = as.integer(centile))],
    by = "idnp"
  )
  bu_dt <- merge(bu_dt, rank_src, by = "idnp", all.x = TRUE)
  
  n_miss_init <- sum(is.na(bu_dt$decile_init) | is.na(bu_dt$centile_init))
  message("Step27 CHECK - CET-only decile/centile from Init | rows: ", nrow(bu_dt),
          " | without Init rank: ", n_miss_init)
  bu_dt[is.na(decile_init), decile_init := 1L]
  bu_dt[is.na(centile_init), centile_init := 1L]
  bu_dt[, decile_new  := decile_init]
  bu_dt[, centile_new := centile_init]
  
  new_rows <- data.table::data.table(
    cod_fiscal          = bu_dt$idnp,
    taxpayer_id         = paste0("CET_ONLY_", bu_dt$idnp),
    total_gross_income  = bu_dt$c5c3,
    wage_gross_income   = bu_dt$c1c3,
    inv_gross_income    = bu_dt$c2c3 + bu_dt$c3c3,
    bus_gross_income    = bu_dt$c4c3,
    total_ssc           = 0.0,
    total_per_exemption = 0.0,
    decile_group        = bu_dt$decile_new,
    centile_group       = bu_dt$centile_new,
    nace_2              = NA_character_,
    location_cdc        = NA_character_,
    wages_pit_bu        = bu_dt$net_bu,
    investment_pit_bu   = 0.0,
    business_pit_bu     = 0.0,
    pitax_bu            = bu_dt$net_bu,
    wages_pit_sim       = bu_dt$net_sim,
    investment_pit_sim  = 0.0,
    business_pit_sim    = 0.0,
    pitax_sim           = bu_dt$net_sim
  )
  
  wide_dt <- data.table::rbindlist(list(wide_dt, new_rows), use.names = TRUE, fill = TRUE)
  assign("PIT_taxpayer_wide_dt", wide_dt, envir = .GlobalEnv)
  
  agg_bu_cut  <- sum(bu_dt$net_bu)  / 1e6
  agg_sim_cut <- sum(bu_dt$net_sim) / 1e6
  cet18_agg_correction$cet18_only_bu_mln  <- agg_bu_cut
  cet18_agg_correction$cet18_only_sim_mln <- agg_sim_cut
  cet18_agg_correction$cet18_only_rows    <- nrow(bu_dt)
  assign("cet18_agg_correction", cet18_agg_correction, envir = .GlobalEnv)
  
  message("Step27 OK - CET-only rows added: ", nrow(bu_dt),
          " | total rows: ", format(nrow(wide_dt), big.mark = ","))
  message("  CET-only net BU (MDL mln, floored)  : ", round(agg_bu_cut, 2))
  message("  Floor effect (unfloored - floored)  : ",
          round((sum(bu_dt$net_unfloored) - sum(bu_dt$net_bu)) / 1e6, 3))
  message("  CET-only net SIM (MDL mln, floored) : ", round(agg_sim_cut, 2))
  message("  Decile counts (new rows)            : ",
          paste(table(factor(bu_dt$decile_new, levels = 1:10)), collapse = " "))
}

elapsed <- round(as.numeric(difftime(Sys.time(), CET18_SIM_START, units = "secs")), 2)

message("============================================================")
message("CET18_Simulation.R finished - elapsed: ", elapsed, " seconds")
message("  reform_total_delta_sim_year : ", reform_total_delta_sim_year, " MDL mln")
message("  reconciliation residual     : ", reconciliation_residual, " MDL mln")
message("============================================================")

invisible(NULL)
