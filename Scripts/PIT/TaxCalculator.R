# TaxCalculator.R ----

local({
  
  # Step1 SCRIPT VERSION ----
  TAXCALC_SCRIPT_VERSION <- "TaxCalculator_Long_v1_v27_UTC_2026_12_06"
  message("Loaded ", TAXCALC_SCRIPT_VERSION)
  
  suppressPackageStartupMessages({
    library(data.table)
  })
  
  options(scipen = 999)
  data.table::setDTthreads(max(1L, parallel::detectCores(logical = TRUE) - 1L))
  
  TAXCALC_START_TIME <- Sys.time()
  
  if (!exists("SimulationRunID", envir = .GlobalEnv)) {
    assign(
      "SimulationRunID",
      paste0(
        format(Sys.time(), "%Y%m%d_%H%M%OS3"),
        "_",
        sample.int(1000000000L, 1L)
      ),
      envir = .GlobalEnv
    )
  }
  
  SimulationRunID <- get("SimulationRunID", envir = .GlobalEnv)
  
  message("============================================================")
  message("TaxCalculator_Long_v1 started. Run ID: ", SimulationRunID)
  message("Start time: ", format(TAXCALC_START_TIME, "%Y-%m-%d %H:%M:%OS3"))
  message("============================================================")
  
  # Step2 CACHE MODE ----
  # Modes:
  #   BU_AND_SIM = original behavior
  #   BU_ONLY    = used by Init-CET18.R to build the BU cache
  #   SIM_ONLY   = used by Shiny to run only simulation and inject cached BU
  taxcalc_mode <- if (exists("taxcalc_mode", envir = .GlobalEnv)) {
    toupper(trimws(as.character(get("taxcalc_mode", envir = .GlobalEnv)[1])))
  } else {
    "BU_AND_SIM"
  }
  
  valid_taxcalc_modes <- c("BU_AND_SIM", "BU_ONLY", "SIM_ONLY")
  
  if (!taxcalc_mode %in% valid_taxcalc_modes) {
    stop(
      "Invalid taxcalc_mode: ",
      taxcalc_mode,
      ". Valid values are: ",
      paste(valid_taxcalc_modes, collapse = ", ")
    )
  }
  
  use_cached_bu <- identical(taxcalc_mode, "SIM_ONLY") &&
    (
      exists("PIT_CACHE", envir = .GlobalEnv) ||
        exists("PIT_INITIAL_CACHE", envir = .GlobalEnv)
    )
  
  if (identical(taxcalc_mode, "SIM_ONLY") && !use_cached_bu) {
    stop(
      "SIM_ONLY mode requires PIT_CACHE or PIT_INITIAL_CACHE in GlobalEnv. ",
      "Load Data/PIT/Cache/PIT_BU_cache_<tag>.RData first."
    )
  }
  
  taxcalc_selected_only <- if (exists("taxcalc_selected_only", envir = .GlobalEnv)) {
    isTRUE(as.logical(get("taxcalc_selected_only", envir = .GlobalEnv)[1]))
  } else {
    identical(taxcalc_mode, "SIM_ONLY") &&
      !identical(
        toupper(trimws(Sys.getenv("PIT_SIM_SELECTED_ONLY", unset = "TRUE"))),
        "FALSE"
      )
  }
  
  message("TaxCalculator mode: ", taxcalc_mode)
  message("Use cached BU: ", use_cached_bu)
  message("Selected-year-only fast mode: ", taxcalc_selected_only)
  
  old_tax_objects <- c(
    "PIT_BU_long_dt",
    "PIT_SIM_long_dt",
    "PIT_BU_dt",
    "PIT_SIM_dt",
    "PIT_BU_selected",
    "PIT_SIM_selected",
    "PIT_BU_taxpayer_dt",
    "PIT_SIM_taxpayer_dt",
    "pit_long_grown_dt",
    "pit_long_base_dt",
    "taxpayer_common",
    "dt_work",
    "PIT_taxpayer_wide_dt",
    "taxcalculator_elapsed_seconds",
    "taxcalculator_finished_at",
    "PIT_summary_fast_lcu_dt",
    "merged_PIT_BU_SIM_fast",
    "pit_income_type_year_table",
    "pit_income_type_year_table_final",
    "pit_nace_sector_table",
    "pit_nace_sector_table_final"
  )
  
  rm(
    list = intersect(old_tax_objects, ls(envir = .GlobalEnv)),
    envir = .GlobalEnv
  )
  
  gc(FALSE)
  
  # Step3 HELPER FUNCTIONS ----
  PIT_UTC_CACHE_VERSION <- "Version_Dec_2026_NoCET_UTC_v2"
  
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
  
  # Step3.2 NON-REFUNDABLE TAX CREDIT PER TAXPAYER ----
  pit_utc_apply <- function(pit_before, taxpayer_id, credit) {
    if (!is.numeric(credit) || length(credit) != 1L || !is.finite(credit) || credit < 0) {
      stop("Invalid universal_tax_credit: expected a finite, non-negative amount.", call. = FALSE)
    }
    # Exact no-op for the baseline and any scenario with zero credit.
    if (credit == 0 || !length(pit_before)) return(pit_before)
    if (!is.numeric(pit_before) || any(!is.finite(pit_before) | pit_before < 0)) {
      stop("Invalid salary PIT before applying universal_tax_credit.", call. = FALSE)
    }
    if (length(taxpayer_id) != length(pit_before) || anyNA(taxpayer_id) ||
        any(!nzchar(trimws(as.character(taxpayer_id))))) {
      stop("Valid taxpayer IDs are required to apply universal_tax_credit once per year.", call. = FALSE)
    }
    # Preserve the existing record-level PIT calculation. Aggregate only to cap
    # the credit at annual salary PIT, then distribute the reduction proportionally.
    credit_dt <- data.table::data.table(tp_id = taxpayer_id, pit_before = pit_before)
    credit_dt[, pit_total := sum(pit_before), by = tp_id]
    if (any(!is.finite(credit_dt$pit_total))) stop("Non-finite annual salary PIT.")
    remaining_share <- numeric(nrow(credit_dt))
    positive <- credit_dt$pit_total > 0
    remaining_share[positive] <- pmax(credit_dt$pit_total[positive] - credit, 0) /
      credit_dt$pit_total[positive]
    pmax(credit_dt$pit_before * remaining_share, 0)
  }
  
  # Step3.3 CACHE COMPATIBILITY ----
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
  
  # Step3.4 GENERAL HELPERS ----
  
  normalize_code <- function(x) {
    toupper(trimws(as.character(x)))
  }
  
  to_numeric_fast <- function(x) {
    if (is.numeric(x)) {
      return(as.numeric(x))
    }
    
    if (is.factor(x)) {
      x <- as.character(x)
    }
    
    if (is.logical(x)) {
      return(as.numeric(x))
    }
    
    if (inherits(x, "integer64")) {
      return(as.numeric(x))
    }
    
    x <- as.character(x)
    x <- trimws(x)
    x <- gsub("%", "", x, fixed = TRUE)
    x <- gsub(",", "", x, fixed = TRUE)
    x <- gsub(" ", "", x, fixed = TRUE)
    
    suppressWarnings(as.numeric(x))
  }
  
  safe_round <- function(x, digits = 2) {
    round(to_numeric_fast(x), digits)
  }
  
  add_missing_numeric_cols <- function(x, cols) {
    for (cc in cols) {
      if (!cc %in% names(x)) {
        x[, (cc) := 0.0]
      }
    }
    
    x[]
  }
  
  standardize_params <- function(x) {
    x <- data.table::as.data.table(data.table::copy(x))
    
    required <- c(
      "Year",
      "Parameters",
      "Value"
    )
    
    missing <- setdiff(required, names(x))
    
    if (length(missing) > 0L) {
      stop(
        "Parameter table is missing column(s): ",
        paste(missing, collapse = ", ")
      )
    }
    
    x[, Year := as.integer(to_numeric_fast(Year))]
    x[, Parameters := trimws(as.character(Parameters))]
    x[, Value := to_numeric_fast(Value)]
    
    if ("Regime" %in% names(x)) {
      x[, Regime := as.character(Regime)]
    }
    
    if ("PolicyParameter" %in% names(x)) {
      x[, PolicyParameter := as.character(PolicyParameter)]
    }
    
    if ("Descriptions" %in% names(x)) {
      x[, Descriptions := as.character(Descriptions)]
    }
    
    if ("AdditionalInfo" %in% names(x)) {
      x[, AdditionalInfo := as.character(AdditionalInfo)]
    }
    
    x[]
  }
  
  merge_parameter_updates <- function(raw, updates) {
    raw <- standardize_params(raw)
    updates <- standardize_params(updates)
    
    if (nrow(updates) == 0L) {
      return(raw)
    }
    
    key_candidates <- c(
      "Year",
      "Regime",
      "PolicyParameter",
      "Descriptions",
      "Parameters"
    )
    
    key_cols <- key_candidates[
      key_candidates %in% names(raw) &
        key_candidates %in% names(updates)
    ]
    
    if (!all(c("Year", "Parameters") %in% key_cols)) {
      key_cols <- c("Year", "Parameters")
    }
    
    out <- data.table::copy(raw)
    
    data.table::setkeyv(out, key_cols)
    data.table::setkeyv(updates, key_cols)
    
    out[updates, Value := i.Value]
    
    out[]
  }
  
  get_params_for_year <- function(params_dt, year, label = "parameter table") {
    params_dt <- data.table::as.data.table(params_dt)
    year <- as.integer(to_numeric_fast(year)[1])
    
    out <- params_dt[Year == year]
    
    if (nrow(out) == 0L) {
      stop(
        "No PIT parameters found for year ",
        year,
        " in ",
        label,
        ". Available years: ",
        paste(sort(unique(params_dt$Year)), collapse = ", ")
      )
    }
    
    out[]
  }
  
  get_param_strict <- function(
    params_dt,
    param_name,
    year,
    context = "PIT calculation"
  ) {
    vals <- params_dt[Parameters == param_name, Value]
    vals <- vals[!is.na(vals)]
    
    if (length(vals) == 0L) {
      stop(
        "Missing required PIT parameter '",
        param_name,
        "' for simulation year ",
        year,
        " in ",
        context,
        "."
      )
    }
    
    as.numeric(vals[length(vals)])
  }
  
  # Step4 GROWTH FACTORS ----
  
  standardize_growth_factors <- function(growth_dt) {
    growth_dt <- data.table::as.data.table(data.table::copy(growth_dt))
    
    names(growth_dt) <- trimws(as.character(names(growth_dt)))
    
    year_idx <- which(tolower(names(growth_dt)) == "year")[1]
    
    if (is.na(year_idx)) {
      stop("growth_factors input/CSV is missing required column: Year")
    }
    
    names(growth_dt)[year_idx] <- "Year"
    
    scenario_idx <- which(tolower(names(growth_dt)) == "scenario")
    
    if (length(scenario_idx) > 0L) {
      names(growth_dt)[scenario_idx[1]] <- "Scenario"
    }
    
    id_cols <- intersect(c("Year", "Scenario"), names(growth_dt))
    code_cols <- setdiff(names(growth_dt), id_cols)
    
    if (length(code_cols) == 0L) {
      stop(
        "growth_factors input/CSV has no income-code columns. ",
        "Expected columns such as SAL, DOB, DIVA, AL."
      )
    }
    
    normalized_code_cols <- normalize_code(code_cols)
    
    duplicated_codes <- normalized_code_cols[duplicated(normalized_code_cols)]
    
    if (length(duplicated_codes) > 0L) {
      stop(
        "Duplicate income-code columns in growth_factors input/CSV after cleaning names: ",
        paste(unique(duplicated_codes), collapse = ", ")
      )
    }
    
    new_names <- names(growth_dt)
    match_idx <- match(code_cols, new_names)
    new_names[match_idx] <- normalized_code_cols
    names(growth_dt) <- new_names
    
    growth_dt[, Year := as.integer(to_numeric_fast(Year))]
    
    code_cols <- normalized_code_cols
    
    for (cc in code_cols) {
      growth_dt[, (cc) := to_numeric_fast(get(cc))]
    }
    
    growth_long_dt <- data.table::melt(
      growth_dt,
      id.vars = "Year",
      measure.vars = code_cols,
      variable.name = "codsur_cdc",
      value.name = "growth_factor",
      variable.factor = FALSE
    )
    
    data.table::setDT(growth_long_dt)
    
    growth_long_dt[, codsur_cdc := normalize_code(codsur_cdc)]
    growth_long_dt[, growth_factor := to_numeric_fast(growth_factor)]
    
    invalid_growth <- growth_long_dt[
      is.na(Year) |
        is.na(codsur_cdc) |
        !nzchar(codsur_cdc) |
        is.na(growth_factor)
    ]
    
    if (nrow(invalid_growth) > 0L) {
      bad_codes <- unique(invalid_growth$codsur_cdc)
      bad_codes <- bad_codes[!is.na(bad_codes) & nzchar(bad_codes)]
      
      stop(
        "growth_factors input/CSV contains missing/invalid growth values. ",
        "Affected code(s): ",
        paste(head(bad_codes, 20L), collapse = ", ")
      )
    }
    
    data.table::setkey(growth_long_dt, Year, codsur_cdc)
    
    growth_long_dt[]
  }
  
  make_growth_multiplier_table <- function(
    growth_long_dt,
    base_year,
    target_year,
    codes_needed
  ) {
    growth_long_dt <- data.table::as.data.table(growth_long_dt)
    
    base_year <- as.integer(base_year)
    target_year <- as.integer(target_year)
    
    codes_needed <- normalize_code(codes_needed)
    codes_needed <- unique(codes_needed[!is.na(codes_needed) & nzchar(codes_needed)])
    
    if (length(codes_needed) == 0L) {
      return(
        data.table::data.table(
          codsur_cdc = character(),
          growth_multiplier = numeric()
        )
      )
    }
    
    available_codes <- sort(unique(growth_long_dt$codsur_cdc))
    missing_codes <- setdiff(codes_needed, available_codes)
    
    if (length(missing_codes) > 0L) {
      stop(
        "Growth factors are missing income-code column(s): ",
        paste(missing_codes, collapse = ", "),
        ". Available growth code columns are: ",
        paste(available_codes, collapse = ", ")
      )
    }
    
    # Apply growth factors starting with the base year itself.
    # Example: if base_year = 2023 and target_year = 2024,
    # the multiplier uses 2023 and 2024 growth factors.
    if (target_year < base_year) {
      return(
        data.table::data.table(
          codsur_cdc = codes_needed,
          growth_multiplier = rep(1.0, length(codes_needed))
        )
      )
    }
    
    required_years <- seq(
      from = base_year,
      to = target_year,
      by = 1L
    )
    
    available_years <- sort(unique(growth_long_dt$Year))
    missing_years <- setdiff(required_years, available_years)
    
    if (length(missing_years) > 0L) {
      stop(
        "growth_factors input/CSV is missing required year row(s): ",
        paste(missing_years, collapse = ", ")
      )
    }
    
    growth_window <- growth_long_dt[
      Year >= base_year &
        Year <= target_year &
        codsur_cdc %chin% codes_needed
    ]
    
    expected_n <- length(required_years)
    
    counts_dt <- growth_window[
      ,
      .(n_years = .N),
      by = .(codsur_cdc)
    ]
    
    short_codes <- counts_dt[
      n_years != expected_n,
      codsur_cdc
    ]
    
    missing_count_codes <- setdiff(codes_needed, counts_dt$codsur_cdc)
    bad_codes <- unique(c(short_codes, missing_count_codes))
    
    if (length(bad_codes) > 0L) {
      stop(
        "Missing growth factor year values for income code(s): ",
        paste(bad_codes, collapse = ", "),
        " between base year ",
        base_year,
        " and target year ",
        target_year,
        "."
      )
    }
    
    out <- growth_window[
      ,
      .(
        growth_multiplier = prod(growth_factor)
      ),
      by = .(codsur_cdc)
    ]
    
    out[]
  }
  
  # Step5 TAX FORMULAS ----
  
  get_policy_ratio_strict <- function(
    target_params_dt,
    base_params_dt,
    param_name,
    year,
    context
  ) {
    target_value <- get_param_strict(
      target_params_dt,
      param_name,
      year,
      context
    )
    
    base_value <- get_param_strict(
      base_params_dt,
      param_name,
      year,
      paste0(context, " base-year denominator")
    )
    
    if (is.na(base_value) || base_value == 0) {
      stop(
        "Base-year policy value for '",
        param_name,
        "' is missing or zero in ",
        context,
        ". Cannot scale observed salary exemption amounts."
      )
    }
    
    as.numeric(target_value) / as.numeric(base_value)
  }
  
  # Step5.1 PERSONAL ALLOWANCE ELIGIBILITY HELPER (Art. 33, P and M only) ----
  # CHANGED: personal allowance threshold (new function)
  # Eligibility income summed per taxpayer (tinsal_cds). Full cliff:
  # returns 1 if total < threshold (P and M kept), 0 otherwise (P and M removed).
  calc_pm_eligible <- function(elig_inc, tp_id, threshold) {
    elig_inc <- to_numeric_fast(elig_inc)
    elig_inc[is.na(elig_inc)] <- 0.0
    
    if (is.null(tp_id)) {
      warning("calc_pm_eligible: tinsal_cds not available; threshold tested per SAL record.")
      return(as.numeric(elig_inc < threshold))
    }
    
    if (length(tp_id) != length(elig_inc)) {
      stop("calc_pm_eligible: tp_id and eligibility income have different lengths.")
    }
    
    tp_id <- as.character(tp_id)
    no_id <- is.na(tp_id) | !nzchar(trimws(tp_id))
    tp_id[no_id] <- paste0("row_", which(no_id))
    
    elig_dt <- data.table::data.table(tp_id = tp_id, elig_inc = elig_inc)
    elig_dt[, elig_inc_tp := sum(elig_inc), by = tp_id]
    
    as.numeric(elig_dt$elig_inc_tp < threshold)
  }
  
  # CHANGED: personal allowance threshold (new argument tp_id)
  calc_salary_pit_vector <- function(
    gross_income_grown,
    sumsc_p_cur_SAL,
    sumsc_m_cur_SAL,
    sumsc_sm_cur_SAL,
    sumsc_n_cur_SAL,
    sumsc_h_cur_SAL,
    params_dt,
    base_params_dt,
    year,
    context,
    tp_id = NULL
  ) {
    
    gross_income_grown <- to_numeric_fast(gross_income_grown)
    gross_income_grown[is.na(gross_income_grown)] <- 0.0
    
    sumsc_p_cur_SAL <- to_numeric_fast(sumsc_p_cur_SAL)
    sumsc_m_cur_SAL <- to_numeric_fast(sumsc_m_cur_SAL)
    sumsc_sm_cur_SAL <- to_numeric_fast(sumsc_sm_cur_SAL)
    sumsc_n_cur_SAL <- to_numeric_fast(sumsc_n_cur_SAL)
    sumsc_h_cur_SAL <- to_numeric_fast(sumsc_h_cur_SAL)
    
    sumsc_p_cur_SAL[is.na(sumsc_p_cur_SAL)] <- 0.0
    sumsc_m_cur_SAL[is.na(sumsc_m_cur_SAL)] <- 0.0
    sumsc_sm_cur_SAL[is.na(sumsc_sm_cur_SAL)] <- 0.0
    sumsc_n_cur_SAL[is.na(sumsc_n_cur_SAL)] <- 0.0
    sumsc_h_cur_SAL[is.na(sumsc_h_cur_SAL)] <- 0.0
    
    rate1 <- get_param_strict(params_dt, "rate1", year, context)
    rate2 <- get_param_strict(params_dt, "rate2", year, context)
    rate3 <- get_param_strict(params_dt, "rate3", year, context)
    rate4 <- get_param_strict(params_dt, "rate4", year, context)
    
    tbrk1 <- get_param_strict(params_dt, "tbrk1", year, context)
    tbrk2 <- get_param_strict(params_dt, "tbrk2", year, context)
    tbrk3 <- get_param_strict(params_dt, "tbrk3", year, context)
    
    toggle_progression_wages <- get_param_strict(
      params_dt,
      "toggle_progression_wages",
      year,
      context
    )
    
    toggle_scale_wages <- get_param_strict(
      params_dt,
      "toggle_scale_wages",
      year,
      context
    )
    
    scaling_factor_wages <- get_param_strict(
      params_dt,
      "scaling_factor_wages",
      year,
      context
    )
    
    ins_prem_art36_par6 <- get_param_strict(
      params_dt,
      "ins_prem_art36_par6",
      year,
      context
    )
    
    ratio_personal <- get_policy_ratio_strict(
      params_dt,
      base_params_dt,
      "per_ex_art33_par1",
      year,
      context
    )
    
    ratio_income <- get_policy_ratio_strict(
      params_dt,
      base_params_dt,
      "per_ex_inc_art33_par2",
      year,
      context
    )
    
    ratio_spouse <- get_policy_ratio_strict(
      params_dt,
      base_params_dt,
      "ex_spouse_art34_par2",
      year,
      context
    )
    
    ratio_dependent <- get_policy_ratio_strict(
      params_dt,
      base_params_dt,
      "ex_dep_art35_par1",
      year,
      context
    )
    
    ratio_disabled_dependent <- get_policy_ratio_strict(
      params_dt,
      base_params_dt,
      "ex_dep_dis_art35_par2",
      year,
      context
    )
    
    if (isTRUE(as.numeric(toggle_scale_wages) >= 1)) {
      gross_wage_for_tax <- gross_income_grown * scaling_factor_wages
    } else {
      gross_wage_for_tax <- gross_income_grown
    }
    
    # Step5.2 PERSONAL ALLOWANCE INCOME THRESHOLD (Art. 33, P and M only) ----
    # CHANGED: personal allowance threshold
    ex_personal_income_threshold <- as.numeric(
      get_param_strict(
        params_dt,
        "ex_personal_income_threshold",
        year,
        context
      )
    )
    
    insurance_deduction <- gross_wage_for_tax * ins_prem_art36_par6
    
    # Step5.3 ELIGIBILITY PER TAXPAYER (SAL gross minus 9% insurance, summed by tinsal_cds) ----
    # CHANGED: personal allowance threshold
    pm_eligible <- calc_pm_eligible(
      elig_inc  = gross_wage_for_tax - insurance_deduction,
      tp_id     = tp_id,
      threshold = ex_personal_income_threshold
    )
    
    # Step5.4 EXEMPTIONS: P and M subject to threshold; Sm, N and H unaffected ----
    # CHANGED: personal allowance threshold
    scaled_actual_exemptions <-
      (sumsc_p_cur_SAL * ratio_personal +
         sumsc_m_cur_SAL * ratio_income) * pm_eligible +
      sumsc_sm_cur_SAL * ratio_spouse +
      sumsc_n_cur_SAL * ratio_dependent +
      sumsc_h_cur_SAL * ratio_disabled_dependent
    
    salary_deductions <- scaled_actual_exemptions + insurance_deduction
    
    tax_base <- pmax(gross_wage_for_tax - salary_deductions, 0)
    
    if (isTRUE(as.numeric(toggle_progression_wages) >= 1)) {
      pit_vec <- calc_progressive_tax(
        tax_base,
        rate1,
        rate2,
        rate3,
        rate4,
        tbrk1,
        tbrk2,
        tbrk3
      )
    } else {
      pit_vec <- tax_base * rate1
    }
    
    # Step5.5 UNIVERSAL TAX CREDIT (SAL ONLY) ----
    universal_tax_credit <- pit_utc_value(params_dt, year, context)
    pit_utc_apply(pit_vec, tp_id, universal_tax_credit)
  }
  
  calc_salary_diagnostic_totals <- function(
    salary_dt,
    growth_multiplier,
    params_dt,
    base_params_dt,
    year,
    context
  ) {
    if (nrow(salary_dt) == 0L) {
      return(
        data.table::data.table(
          ratio_personal = NA_real_,
          ratio_income = NA_real_,
          ratio_spouse = NA_real_,
          ratio_dependent = NA_real_,
          ratio_disabled_dependent = NA_real_,
          sumsc_p_scaled_lcu = 0.0,
          sumsc_m_scaled_lcu = 0.0,
          sumsc_sm_scaled_lcu = 0.0,
          sumsc_n_scaled_lcu = 0.0,
          sumsc_h_scaled_lcu = 0.0,
          gross_wage_for_tax_lcu = 0.0,
          scaled_actual_exemptions_lcu = 0.0,
          insurance_deduction_lcu = 0.0,
          tax_base_lcu = 0.0,
          pit_lcu = 0.0
        )
      )
    }
    
    salary_dt <- data.table::as.data.table(data.table::copy(salary_dt))
    
    salary_dt[, gross_income := to_numeric_fast(gross_income)]
    salary_dt[is.na(gross_income), gross_income := 0.0]
    
    gross_income_grown <- salary_dt$gross_income * growth_multiplier
    
    toggle_scale_wages <- get_param_strict(
      params_dt,
      "toggle_scale_wages",
      year,
      context
    )
    
    scaling_factor_wages <- get_param_strict(
      params_dt,
      "scaling_factor_wages",
      year,
      context
    )
    
    ins_prem_art36_par6 <- get_param_strict(
      params_dt,
      "ins_prem_art36_par6",
      year,
      context
    )
    
    ratio_personal <- get_policy_ratio_strict(
      params_dt,
      base_params_dt,
      "per_ex_art33_par1",
      year,
      context
    )
    
    ratio_income <- get_policy_ratio_strict(
      params_dt,
      base_params_dt,
      "per_ex_inc_art33_par2",
      year,
      context
    )
    
    ratio_spouse <- get_policy_ratio_strict(
      params_dt,
      base_params_dt,
      "ex_spouse_art34_par2",
      year,
      context
    )
    
    ratio_dependent <- get_policy_ratio_strict(
      params_dt,
      base_params_dt,
      "ex_dep_art35_par1",
      year,
      context
    )
    
    ratio_disabled_dependent <- get_policy_ratio_strict(
      params_dt,
      base_params_dt,
      "ex_dep_dis_art35_par2",
      year,
      context
    )
    
    if (isTRUE(as.numeric(toggle_scale_wages) >= 1)) {
      gross_wage_for_tax <- gross_income_grown * scaling_factor_wages
    } else {
      gross_wage_for_tax <- gross_income_grown
    }
    
    salary_dt[, sumsc_p_cur_SAL := to_numeric_fast(sumsc_p_cur_SAL)]
    salary_dt[, sumsc_m_cur_SAL := to_numeric_fast(sumsc_m_cur_SAL)]
    salary_dt[, sumsc_sm_cur_SAL := to_numeric_fast(sumsc_sm_cur_SAL)]
    salary_dt[, sumsc_n_cur_SAL := to_numeric_fast(sumsc_n_cur_SAL)]
    salary_dt[, sumsc_h_cur_SAL := to_numeric_fast(sumsc_h_cur_SAL)]
    
    salary_dt[is.na(sumsc_p_cur_SAL), sumsc_p_cur_SAL := 0.0]
    salary_dt[is.na(sumsc_m_cur_SAL), sumsc_m_cur_SAL := 0.0]
    salary_dt[is.na(sumsc_sm_cur_SAL), sumsc_sm_cur_SAL := 0.0]
    salary_dt[is.na(sumsc_n_cur_SAL), sumsc_n_cur_SAL := 0.0]
    salary_dt[is.na(sumsc_h_cur_SAL), sumsc_h_cur_SAL := 0.0]
    
    # Step5.6 DIAGNOSTIC: APPLY THE SAME P/M THRESHOLD RULE ----
    # CHANGED: personal allowance threshold
    ex_personal_income_threshold <- as.numeric(
      get_param_strict(
        params_dt,
        "ex_personal_income_threshold",
        year,
        context
      )
    )
    
    insurance_deduction <- gross_wage_for_tax * ins_prem_art36_par6
    
    diag_tp_id <- if ("tinsal_cds" %in% names(salary_dt)) salary_dt$tinsal_cds else NULL
    
    pm_eligible <- calc_pm_eligible(
      elig_inc  = gross_wage_for_tax - insurance_deduction,
      tp_id     = diag_tp_id,
      threshold = ex_personal_income_threshold
    )
    
    sumsc_p_scaled <- salary_dt$sumsc_p_cur_SAL * ratio_personal * pm_eligible
    sumsc_m_scaled <- salary_dt$sumsc_m_cur_SAL * ratio_income * pm_eligible
    sumsc_sm_scaled <- salary_dt$sumsc_sm_cur_SAL * ratio_spouse
    sumsc_n_scaled <- salary_dt$sumsc_n_cur_SAL * ratio_dependent
    sumsc_h_scaled <- salary_dt$sumsc_h_cur_SAL * ratio_disabled_dependent
    
    scaled_actual_exemptions <-
      sumsc_p_scaled +
      sumsc_m_scaled +
      sumsc_sm_scaled +
      sumsc_n_scaled +
      sumsc_h_scaled
    
    tax_base <- pmax(
      gross_wage_for_tax - scaled_actual_exemptions - insurance_deduction,
      0
    )
    
    pit_vec <- calc_salary_pit_vector(
      gross_income_grown = gross_income_grown,
      sumsc_p_cur_SAL = salary_dt$sumsc_p_cur_SAL,
      sumsc_m_cur_SAL = salary_dt$sumsc_m_cur_SAL,
      sumsc_sm_cur_SAL = salary_dt$sumsc_sm_cur_SAL,
      sumsc_n_cur_SAL = salary_dt$sumsc_n_cur_SAL,
      sumsc_h_cur_SAL = salary_dt$sumsc_h_cur_SAL,
      params_dt = params_dt,
      base_params_dt = base_params_dt,
      year = year,
      context = context,
      tp_id = diag_tp_id
    )
    
    data.table::data.table(
      ratio_personal = ratio_personal,
      ratio_income = ratio_income,
      ratio_spouse = ratio_spouse,
      ratio_dependent = ratio_dependent,
      ratio_disabled_dependent = ratio_disabled_dependent,
      sumsc_p_scaled_lcu = sum(sumsc_p_scaled, na.rm = TRUE),
      sumsc_m_scaled_lcu = sum(sumsc_m_scaled, na.rm = TRUE),
      sumsc_sm_scaled_lcu = sum(sumsc_sm_scaled, na.rm = TRUE),
      sumsc_n_scaled_lcu = sum(sumsc_n_scaled, na.rm = TRUE),
      sumsc_h_scaled_lcu = sum(sumsc_h_scaled, na.rm = TRUE),
      gross_wage_for_tax_lcu = sum(gross_wage_for_tax, na.rm = TRUE),
      scaled_actual_exemptions_lcu = sum(scaled_actual_exemptions, na.rm = TRUE),
      insurance_deduction_lcu = sum(insurance_deduction, na.rm = TRUE),
      tax_base_lcu = sum(tax_base, na.rm = TRUE),
      pit_lcu = sum(pit_vec, na.rm = TRUE)
    )
  }
  
  
  calc_progressive_tax <- function(
    taxable,
    rate1,
    rate2,
    rate3,
    rate4,
    tbrk1,
    tbrk2,
    tbrk3
  ) {
    taxable <- pmax(to_numeric_fast(taxable), 0)
    
    rate1 * pmin(taxable, tbrk1) +
      rate2 * pmin(
        pmax(taxable - tbrk1, 0),
        pmax(tbrk2 - tbrk1, 0)
      ) +
      rate3 * pmin(
        pmax(taxable - tbrk2, 0),
        pmax(tbrk3 - tbrk2, 0)
      ) +
      rate4 * pmax(taxable - tbrk3, 0)
  }
  
  make_income_rate_table <- function(
    params_dt,
    codes_needed,
    year,
    context
  ) {
    codes_needed <- normalize_code(codes_needed)
    codes_needed <- sort(unique(codes_needed[!is.na(codes_needed) & nzchar(codes_needed)]))
    
    if (length(codes_needed) == 0L) {
      return(
        data.table::data.table(
          codsur_cdc = character(),
          income_tax_rate = numeric()
        )
      )
    }
    
    params_work <- data.table::as.data.table(data.table::copy(params_dt))
    params_work[, Parameters_norm := normalize_code(Parameters)]
    
    if ("PolicyParameter" %in% names(params_work)) {
      rate_dt <- params_work[
        PolicyParameter == "Rates" & Parameters_norm %chin% codes_needed,
        .(
          codsur_cdc = Parameters_norm,
          income_tax_rate = as.numeric(Value)
        )
      ]
    } else {
      rate_dt <- params_work[
        Parameters_norm %chin% codes_needed,
        .(
          codsur_cdc = Parameters_norm,
          income_tax_rate = as.numeric(Value)
        )
      ]
    }
    
    if (nrow(rate_dt) > 0L) {
      rate_dt <- rate_dt[!is.na(income_tax_rate)]
      rate_dt <- rate_dt[!duplicated(codsur_cdc, fromLast = TRUE)]
    }
    
    missing_codes <- setdiff(codes_needed, rate_dt$codsur_cdc)
    
    if (length(missing_codes) > 0L) {
      stop(
        "Missing non-salary income tax rate(s) in Excel for simulation year ",
        year,
        " in ",
        context,
        ": ",
        paste(missing_codes, collapse = ", "),
        ". Add rows where Parameters equals these codsur_cdc income codes."
      )
    }
    
    rate_dt[]
  }
  
  apply_policy_to_rows <- function(
    DT,
    params_dt,
    base_params_dt,
    year,
    suffix,
    context
  ) {
    pit_col <- paste0("pitax_", suffix, "_row")
    rate_col <- paste0("income_tax_rate_", suffix, "_tmp")
    
    DT[, (pit_col) := 0.0]
    
    # CHANGED: personal allowance threshold (tp_id = tinsal_cds passed)
    DT[
      codsur_cdc == "SAL",
      (pit_col) := calc_salary_pit_vector(
        gross_income_grown = gross_income_grown,
        sumsc_p_cur_SAL = sumsc_p_cur_SAL,
        sumsc_m_cur_SAL = sumsc_m_cur_SAL,
        sumsc_sm_cur_SAL = sumsc_sm_cur_SAL,
        sumsc_n_cur_SAL = sumsc_n_cur_SAL,
        sumsc_h_cur_SAL = sumsc_h_cur_SAL,
        params_dt = params_dt,
        base_params_dt = base_params_dt,
        year = year,
        context = context,
        tp_id = if ("tinsal_cds" %in% names(DT)) tinsal_cds else NULL
      )
    ]
    
    codes_needed <- DT[
      codsur_cdc != "SAL" & gross_income_grown > 0,
      unique(codsur_cdc)
    ]
    
    income_rates_dt <- make_income_rate_table(
      params_dt = params_dt,
      codes_needed = codes_needed,
      year = year,
      context = context
    )
    
    if (nrow(income_rates_dt) > 0L) {
      DT[
        income_rates_dt,
        (rate_col) := i.income_tax_rate,
        on = .(codsur_cdc)
      ]
      
      missing_after_join <- DT[
        codsur_cdc != "SAL" &
          gross_income_grown > 0 &
          is.na(get(rate_col)),
        unique(codsur_cdc)
      ]
      
      if (length(missing_after_join) > 0L) {
        stop(
          "Missing joined non-salary income tax rate(s) for simulation year ",
          year,
          " in ",
          context,
          ": ",
          paste(missing_after_join, collapse = ", ")
        )
      }
      
      DT[
        codsur_cdc != "SAL",
        (pit_col) := pmax(gross_income_grown, 0) * get(rate_col)
      ]
      
      DT[, (rate_col) := NULL]
    }
    
    DT[is.na(get(pit_col)), (pit_col) := 0.0]
    
    invisible(DT)
  }
  
  calc_salary_pit_total_fast <- function(
    salary_dt,
    growth_multiplier,
    params_dt,
    base_params_dt,
    year,
    context
  ) {
    if (nrow(salary_dt) == 0L) {
      return(0.0)
    }
    
    salary_dt <- data.table::as.data.table(data.table::copy(salary_dt))
    
    salary_dt[, gross_income := to_numeric_fast(gross_income)]
    salary_dt[is.na(gross_income), gross_income := 0.0]
    
    gross_wage_grown <- salary_dt$gross_income * growth_multiplier
    
    # CHANGED: personal allowance threshold (tp_id = tinsal_cds passed)
    pit_vec <- calc_salary_pit_vector(
      gross_income_grown = gross_wage_grown,
      sumsc_p_cur_SAL = salary_dt$sumsc_p_cur_SAL,
      sumsc_m_cur_SAL = salary_dt$sumsc_m_cur_SAL,
      sumsc_sm_cur_SAL = salary_dt$sumsc_sm_cur_SAL,
      sumsc_n_cur_SAL = salary_dt$sumsc_n_cur_SAL,
      sumsc_h_cur_SAL = salary_dt$sumsc_h_cur_SAL,
      params_dt = params_dt,
      base_params_dt = base_params_dt,
      year = year,
      context = context,
      tp_id = if ("tinsal_cds" %in% names(salary_dt)) salary_dt$tinsal_cds else NULL
    )
    
    sum(pit_vec, na.rm = TRUE)
  }
  
  calc_non_salary_pit_total_fast <- function(
    non_salary_base_dt,
    params_dt,
    year,
    growth_multiplier_dt,
    context
  ) {
    if (nrow(non_salary_base_dt) == 0L) {
      return(0.0)
    }
    
    tmp <- data.table::copy(non_salary_base_dt)
    
    tmp[
      growth_multiplier_dt,
      growth_multiplier := i.growth_multiplier,
      on = .(codsur_cdc)
    ]
    
    missing_growth <- tmp[
      is.na(growth_multiplier),
      unique(codsur_cdc)
    ]
    
    if (length(missing_growth) > 0L) {
      stop(
        "Missing non-salary growth factor(s) for ",
        context,
        ": ",
        paste(missing_growth, collapse = ", ")
      )
    }
    
    tmp[, gross_income_year := gross_income_base * growth_multiplier]
    
    codes_needed <- tmp[
      gross_income_year > 0,
      unique(codsur_cdc)
    ]
    
    income_rates_dt <- make_income_rate_table(
      params_dt = params_dt,
      codes_needed = codes_needed,
      year = year,
      context = context
    )
    
    if (nrow(income_rates_dt) > 0L) {
      tmp[
        income_rates_dt,
        income_tax_rate := i.income_tax_rate,
        on = .(codsur_cdc)
      ]
    }
    
    missing_rates <- tmp[
      gross_income_year > 0 & is.na(income_tax_rate),
      unique(codsur_cdc)
    ]
    
    if (length(missing_rates) > 0L) {
      stop(
        "Missing fast-summary non-salary tax rate(s) for simulation year ",
        year,
        " in ",
        context,
        ": ",
        paste(missing_rates, collapse = ", ")
      )
    }
    
    tmp[is.na(income_tax_rate), income_tax_rate := 0.0]
    
    sum(
      pmax(tmp$gross_income_year, 0) * tmp$income_tax_rate,
      na.rm = TRUE
    )
  }
  
  build_fast_multiyear_summary <- function(
    base_dt,
    params_raw_dt,
    params_updated_dt,
    growth_long_dt,
    base_year,
    forecast_years
  ) {
    base_dt <- data.table::as.data.table(base_dt)
    
    forecast_years <- sort(unique(as.integer(forecast_years)))
    forecast_years <- forecast_years[!is.na(forecast_years)]
    
    codes_needed_all <- base_dt[, unique(codsur_cdc)]
    codes_needed_all <- normalize_code(codes_needed_all)
    codes_needed_all <- codes_needed_all[
      !is.na(codes_needed_all) & nzchar(codes_needed_all)
    ]
    
    # CHANGED: personal allowance threshold (tinsal_cds kept for per-taxpayer test)
    salary_base_cols <- intersect(
      c(
        "tinsal_cds",
        "gross_income",
        "sumsc_p_cur_SAL",
        "sumsc_m_cur_SAL",
        "sumsc_sm_cur_SAL",
        "sumsc_n_cur_SAL",
        "sumsc_h_cur_SAL"
      ),
      names(base_dt)
    )
    
    salary_base_dt <- base_dt[codsur_cdc == "SAL", ..salary_base_cols]
    
    salary_base_dt[, gross_income := to_numeric_fast(gross_income)]
    salary_base_dt[is.na(gross_income), gross_income := 0.0]
    
    base_params_dt <- get_params_for_year(
      params_raw_dt,
      base_year,
      "raw Excel base-year parameters"
    )
    
    non_salary_base_dt <- base_dt[
      codsur_cdc != "SAL",
      .(
        gross_income_base = sum(gross_income, na.rm = TRUE)
      ),
      by = .(codsur_cdc)
    ]
    
    out <- data.table::rbindlist(
      lapply(
        forecast_years,
        function(yy) {
          growth_multiplier_yy_dt <- make_growth_multiplier_table(
            growth_long_dt = growth_long_dt,
            base_year = base_year,
            target_year = yy,
            codes_needed = codes_needed_all
          )
          
          gf_sal_yy <- growth_multiplier_yy_dt[
            codsur_cdc == "SAL",
            growth_multiplier
          ]
          
          if (length(gf_sal_yy) == 0L || is.na(gf_sal_yy[1])) {
            gf_sal_yy <- 1.0
          } else {
            gf_sal_yy <- gf_sal_yy[1]
          }
          
          params_bu_yy <- get_params_for_year(
            params_raw_dt,
            yy,
            "raw Excel parameters"
          )
          
          params_sim_yy <- get_params_for_year(
            params_updated_dt,
            yy,
            "updated Excel parameters"
          )
          
          salary_gross_yy <- salary_base_dt$gross_income * gf_sal_yy
          
          non_salary_gross_yy <- if (nrow(non_salary_base_dt) == 0L) {
            0.0
          } else {
            tmp_non_salary_gross <- data.table::copy(non_salary_base_dt)
            
            tmp_non_salary_gross[
              growth_multiplier_yy_dt,
              growth_multiplier := i.growth_multiplier,
              on = .(codsur_cdc)
            ]
            
            missing_non_salary_growth <- tmp_non_salary_gross[
              is.na(growth_multiplier),
              unique(codsur_cdc)
            ]
            
            if (length(missing_non_salary_growth) > 0L) {
              stop(
                "Missing non-salary growth factor(s) for fast summary year ",
                yy,
                ": ",
                paste(missing_non_salary_growth, collapse = ", ")
              )
            }
            
            sum(
              tmp_non_salary_gross$gross_income_base *
                tmp_non_salary_gross$growth_multiplier,
              na.rm = TRUE
            )
          }
          
          wages_pit_bu_yy <- calc_salary_pit_total_fast(
            salary_dt = salary_base_dt,
            growth_multiplier = gf_sal_yy,
            params_dt = params_bu_yy,
            base_params_dt = base_params_dt,
            year = yy,
            context = paste0("fast business-as-usual summary ", yy)
          )
          
          wages_pit_sim_yy <- calc_salary_pit_total_fast(
            salary_dt = salary_base_dt,
            growth_multiplier = gf_sal_yy,
            params_dt = params_sim_yy,
            base_params_dt = base_params_dt,
            year = yy,
            context = paste0("fast simulation summary ", yy)
          )
          
          investment_pit_bu_yy <- calc_non_salary_pit_total_fast(
            non_salary_base_dt = non_salary_base_dt,
            params_dt = params_bu_yy,
            year = yy,
            growth_multiplier_dt = growth_multiplier_yy_dt[codsur_cdc != "SAL"],
            context = paste0("fast business-as-usual summary ", yy)
          )
          
          investment_pit_sim_yy <- calc_non_salary_pit_total_fast(
            non_salary_base_dt = non_salary_base_dt,
            params_dt = params_sim_yy,
            year = yy,
            growth_multiplier_dt = growth_multiplier_yy_dt[codsur_cdc != "SAL"],
            context = paste0("fast simulation summary ", yy)
          )
          
          total_gross_income_yy <-
            sum(salary_gross_yy, na.rm = TRUE) +
            non_salary_gross_yy
          
          data.table::data.table(
            year = yy,
            scenarios = "direct",
            
            pitax_bu = wages_pit_bu_yy + investment_pit_bu_yy,
            pitax_sim = wages_pit_sim_yy + investment_pit_sim_yy,
            
            wages_pit_bu = wages_pit_bu_yy,
            investment_pit_bu = investment_pit_bu_yy,
            business_pit_bu = 0.0,
            
            wages_pit_sim = wages_pit_sim_yy,
            investment_pit_sim = investment_pit_sim_yy,
            business_pit_sim = 0.0,
            
            total_gross_income_bu = total_gross_income_yy,
            total_gross_income_sim = total_gross_income_yy,
            
            wage_gross_income_bu = sum(salary_gross_yy, na.rm = TRUE),
            inv_gross_income_bu = non_salary_gross_yy,
            bus_gross_income_bu = 0.0,
            
            wage_gross_income_sim = sum(salary_gross_yy, na.rm = TRUE),
            inv_gross_income_sim = non_salary_gross_yy,
            bus_gross_income_sim = 0.0
          )
        }
      ),
      use.names = TRUE,
      fill = TRUE
    )
    
    out[, `:=`(
      calc_pitax_bu = pitax_bu,
      calc_pitax_sim = pitax_sim,
      wages_inc_bu = wage_gross_income_bu,
      wages_inc_sim = wage_gross_income_sim,
      investment_inc_bu = inv_gross_income_bu,
      investment_inc_sim = inv_gross_income_sim,
      business_inc_bu = bus_gross_income_bu,
      business_inc_sim = bus_gross_income_sim
    )]
    
    value_cols <- setdiff(
      names(out),
      c("year", "scenarios")
    )
    
    out_mil <- data.table::copy(out)
    
    out_mil[
      ,
      (value_cols) := lapply(
        .SD,
        function(z) {
          to_numeric_fast(z) / 1e6
        }
      ),
      .SDcols = value_cols
    ]
    
    data.table::setorder(out_mil, year)
    
    list(
      lcu = out,
      mil = out_mil
    )
  }
  
  # Step6 LOAD INPUTS ----
  
  if (exists("dt", envir = .GlobalEnv)) {
    src_dt <- data.table::as.data.table(get("dt", envir = .GlobalEnv))
  } else {
    stop("Object 'dt' not found in GlobalEnv. Load the PIT long data before running TaxCalculator.R.")
  }
  
  # CSV GROWTH FIX VERSION 1
  # Prefer the growth_factors object passed by Init-CET18.R.
  # Init-CET18.R reads Data/PIT/growth_factors.csv and assigns it to .GlobalEnv
  # before sourcing this TaxCalculator.R in BU_ONLY mode.
  if (exists("growth_factors", envir = .GlobalEnv)) {
    growth_factors <- data.table::as.data.table(
      data.table::copy(get("growth_factors", envir = .GlobalEnv))
    )
    growth_factors_path <- "GlobalEnv:growth_factors"
  } else {
    growth_factors_path <- "Data/PIT/growth_factors.csv"
    
    if (!file.exists(growth_factors_path)) {
      stop("Growth factors file does not exist at: ", growth_factors_path)
    }
    
    if (!requireNamespace("readr", quietly = TRUE)) {
      stop("Package 'readr' is required to read: ", growth_factors_path)
    }
    
    growth_factors <- data.table::as.data.table(
      readr::read_csv(growth_factors_path, show_col_types = FALSE)
    )
  }
  
  growth_long_dt <- standardize_growth_factors(growth_factors)
  
  cat("DEBUG: Tax calculator is using growth factors from: ", growth_factors_path, "\n")
  cat("DEBUG: First growth-factor rows used by TaxCalculator.R:\n")
  print(utils::head(growth_factors))
  
  cat("DEBUG: Growth factor income-code columns used:\n")
  print(sort(unique(growth_long_dt$codsur_cdc)))
  
  pit_parameters_path <- "Data/pit_simulation_parameters.xlsx"
  
  if (exists("pit_simulation_parameters_raw", envir = .GlobalEnv)) {
    pit_simulation_parameters_raw <- standardize_params(
      get("pit_simulation_parameters_raw", envir = .GlobalEnv)
    )
  } else if (file.exists(pit_parameters_path)) {
    if (!requireNamespace("readxl", quietly = TRUE)) {
      stop("Package 'readxl' is required to read the PIT parameter Excel file: ", pit_parameters_path)
    }
    pit_simulation_parameters_raw <- standardize_params(
      readxl::read_excel(pit_parameters_path, col_names = TRUE)
    )
  } else {
    stop("Object 'pit_simulation_parameters_raw' not found and PIT parameter Excel file does not exist at: ", pit_parameters_path)
  }
  
  if (exists("pit_simulation_parameters_updated", envir = .GlobalEnv)) {
    pit_simulation_parameters_updated <- merge_parameter_updates(
      pit_simulation_parameters_raw,
      get("pit_simulation_parameters_updated", envir = .GlobalEnv)
    )
  } else {
    pit_simulation_parameters_updated <- data.table::copy(pit_simulation_parameters_raw)
  }
  
  if (exists("SimulationYear", envir = .GlobalEnv)) {
    SimulationYear <- as.integer(
      to_numeric_fast(
        get("SimulationYear", envir = .GlobalEnv)
      )[1]
    )
  } else if (nrow(growth_long_dt) > 0L) {
    SimulationYear <- max(growth_long_dt$Year, na.rm = TRUE)
  } else {
    stop("SimulationYear is missing and cannot be inferred.")
  }
  
  simulation_year <- SimulationYear
  
  assign("SimulationYear", SimulationYear, envir = .GlobalEnv)
  assign("simulation_year", simulation_year, envir = .GlobalEnv)
  
  base_year <- attr(src_dt, "base_year")
  
  if (is.null(base_year) || is.na(base_year)) {
    if ("Year" %in% names(src_dt)) {
      base_year <- min(to_numeric_fast(src_dt$Year), na.rm = TRUE)
    } else {
      base_year <- min(growth_long_dt$Year, na.rm = TRUE)
    }
  }
  
  base_year <- as.integer(base_year)
  
  param_years_raw <- sort(unique(pit_simulation_parameters_raw$Year))
  param_years_updated <- sort(unique(pit_simulation_parameters_updated$Year))
  growth_years <- sort(unique(growth_long_dt$Year))
  
  horizon_end_year <- suppressWarnings(
    max(
      c(
        param_years_raw,
        param_years_updated,
        growth_years
      ),
      na.rm = TRUE
    )
  )
  
  if (!is.finite(horizon_end_year) || is.na(horizon_end_year)) {
    horizon_end_year <- SimulationYear
  }
  
  horizon_end_year <- as.integer(horizon_end_year)
  
  forecast_horizon <- if (horizon_end_year >= base_year) {
    seq(base_year, horizon_end_year)
  } else {
    base_year
  }
  
  scenario_years <- forecast_horizon
  scenarios <- paste0("t", seq_along(forecast_horizon) - 1L)
  
  assign("forecast_horizon", forecast_horizon, envir = .GlobalEnv)
  assign("scenario_years", scenario_years, envir = .GlobalEnv)
  assign("scenarios", scenarios, envir = .GlobalEnv)
  assign("horizon_end_year", horizon_end_year, envir = .GlobalEnv)
  
  params_bu <- get_params_for_year(
    pit_simulation_parameters_raw,
    SimulationYear,
    "raw Excel parameters"
  )
  
  params_sim <- get_params_for_year(
    pit_simulation_parameters_updated,
    SimulationYear,
    "updated Excel parameters"
  )
  
  params_base <- get_params_for_year(
    pit_simulation_parameters_raw,
    base_year,
    "raw Excel base-year parameters"
  )
  
  # Validate both selected-year parameters even when there are no SAL observations.
  pit_utc_value(params_bu, SimulationYear, "BU parameters")
  pit_utc_value(params_sim, SimulationYear, "SIM parameters")
  
  # Step7 PREPARE DATA ----
  
  DT <- data.table::copy(src_dt)
  data.table::setDT(DT)
  
  required_cols <- c(
    "tinsal_cds",
    "codsur_cdc",
    "gross_income"
  )
  
  missing_cols <- setdiff(required_cols, names(DT))
  
  if (length(missing_cols) > 0L) {
    stop(
      "Input long PIT data is missing column(s): ",
      paste(missing_cols, collapse = ", ")
    )
  }
  
  DT[, tinsal_cds := as.character(tinsal_cds)]
  DT[, codsur_cdc := normalize_code(codsur_cdc)]
  DT[, gross_income := to_numeric_fast(gross_income)]
  DT[is.na(gross_income), gross_income := 0.0]
  
  
  numeric_cols <- c(
    "sumsc_p_cur_SAL",
    "sumsc_m_cur_SAL",
    "sumsc_sm_cur_SAL",
    "sumsc_n_cur_SAL",
    "sumsc_h_cur_SAL",
    "total_per_exemption",
    "health_ssc",
    "tax_withheld",
    "state_scc",
    "percentile",
    "decile"
  )
  
  if (!all(c("decile", "percentile") %in% names(DT))) {
    stop("Input PIT data must contain columns 'decile' and 'percentile'.")
  }
  
  add_missing_numeric_cols(DT, numeric_cols)
  
  for (cc in numeric_cols) {
    DT[, (cc) := to_numeric_fast(get(cc))]
  }
  
  if (!"nace_2" %in% names(DT)) {
    DT[, nace_2 := NA_character_]
  }
  
  if (!"location_cdc" %in% names(DT)) {
    DT[, location_cdc := NA_character_]
  }
  
  DT[, cod_fiscal := tinsal_cds]
  
  cat("DEBUG: PIT data income codes used:\n")
  print(sort(unique(DT$codsur_cdc)))
  
  # Fast multi-year summary for Main Results.
  # In SIM_ONLY selected-year mode this is skipped because it recalculates
  # expensive multi-year BU/SIM summaries and destroys the cache speed gain.
  # Aggregation will then show the selected SimulationYear only.
  
  if (!taxcalc_selected_only) {
    fast_summary_result <- build_fast_multiyear_summary(
      base_dt = DT,
      params_raw_dt = pit_simulation_parameters_raw,
      params_updated_dt = pit_simulation_parameters_updated,
      growth_long_dt = growth_long_dt,
      base_year = base_year,
      forecast_years = forecast_horizon
    )
    
    PIT_summary_fast_lcu_dt <- fast_summary_result$lcu
    merged_PIT_BU_SIM_fast <- fast_summary_result$mil
    
    assign("PIT_summary_fast_lcu_dt", PIT_summary_fast_lcu_dt, envir = .GlobalEnv)
    assign("merged_PIT_BU_SIM_fast", merged_PIT_BU_SIM_fast, envir = .GlobalEnv)
  } else {
    message("Skipping fast multi-year summary in SIM_ONLY selected-year mode.")
  }
  
  
  # Small in-memory income-type table for checking calculation by code and year.
  # No RDS or CSV files are written.
  if (!taxcalc_selected_only) {
    diagnostic_income_codes <- c(
      "DOB", "PLS", "SAL", "FOL", "LIV", "PL", "DIVA", "NOR",
      "ROY", "TAXI", "DONPF", "CSM", "VMS", "PUB", "SER", "AGRAC",
      "DON", "RCSA", "PLT", "AL"
    )
    
    # Observed salary exemption columns to show in the diagnostic table.
    # total_per_exemption in this table is the sum of these five columns.
    sal_exemption_cols <- c(
      "sumsc_p_cur_SAL",
      "sumsc_m_cur_SAL",
      "sumsc_sm_cur_SAL",
      "sumsc_n_cur_SAL",
      "sumsc_h_cur_SAL"
    )
    
    add_missing_numeric_cols(DT, sal_exemption_cols)
    
    for (cc in sal_exemption_cols) {
      DT[, (cc) := to_numeric_fast(get(cc))]
      DT[is.na(get(cc)), (cc) := 0.0]
    }
    
    base_income_type_dt <- DT[
      codsur_cdc %chin% diagnostic_income_codes,
      .(
        base_rows = .N,
        base_taxpayers = data.table::uniqueN(tinsal_cds),
        base_gross_income_lcu = sum(gross_income, na.rm = TRUE),
        
        sumsc_p_cur_SAL = sum(sumsc_p_cur_SAL, na.rm = TRUE),
        sumsc_m_cur_SAL = sum(sumsc_m_cur_SAL, na.rm = TRUE),
        sumsc_sm_cur_SAL = sum(sumsc_sm_cur_SAL, na.rm = TRUE),
        sumsc_n_cur_SAL = sum(sumsc_n_cur_SAL, na.rm = TRUE),
        sumsc_h_cur_SAL = sum(sumsc_h_cur_SAL, na.rm = TRUE)
      ),
      by = .(codsur_cdc)
    ]
    
    base_income_type_dt[
      ,
      total_per_exemption :=
        sumsc_p_cur_SAL +
        sumsc_m_cur_SAL +
        sumsc_sm_cur_SAL +
        sumsc_n_cur_SAL +
        sumsc_h_cur_SAL
    ]
    
    # These exemption columns are meaningful only for SAL in this diagnostic table.
    base_income_type_dt[
      codsur_cdc != "SAL",
      `:=`(
        sumsc_p_cur_SAL = 0.0,
        sumsc_m_cur_SAL = 0.0,
        sumsc_sm_cur_SAL = 0.0,
        sumsc_n_cur_SAL = 0.0,
        sumsc_h_cur_SAL = 0.0,
        total_per_exemption = 0.0
      )
    ]
    
    income_code_order_dt <- data.table::data.table(
      codsur_cdc = diagnostic_income_codes,
      code_order = seq_along(diagnostic_income_codes)
    )
    
    base_income_type_dt <- merge(
      income_code_order_dt,
      base_income_type_dt,
      by = "codsur_cdc",
      all.x = TRUE,
      sort = FALSE
    )
    
    base_income_type_dt[is.na(base_rows), base_rows := 0L]
    base_income_type_dt[is.na(base_taxpayers), base_taxpayers := 0L]
    base_income_type_dt[is.na(base_gross_income_lcu), base_gross_income_lcu := 0.0]
    
    base_income_type_dt[is.na(sumsc_p_cur_SAL), sumsc_p_cur_SAL := 0.0]
    base_income_type_dt[is.na(sumsc_m_cur_SAL), sumsc_m_cur_SAL := 0.0]
    base_income_type_dt[is.na(sumsc_sm_cur_SAL), sumsc_sm_cur_SAL := 0.0]
    base_income_type_dt[is.na(sumsc_n_cur_SAL), sumsc_n_cur_SAL := 0.0]
    base_income_type_dt[is.na(sumsc_h_cur_SAL), sumsc_h_cur_SAL := 0.0]
    base_income_type_dt[is.na(total_per_exemption), total_per_exemption := 0.0]
    
    pit_income_type_year_table <- data.table::rbindlist(
      lapply(
        forecast_horizon,
        function(yy) {
          yy <- as.integer(yy)
          
          growth_multiplier_yy_dt <- make_growth_multiplier_table(
            growth_long_dt = growth_long_dt,
            base_year = base_year,
            target_year = yy,
            codes_needed = diagnostic_income_codes
          )
          
          params_bu_yy <- get_params_for_year(
            pit_simulation_parameters_raw,
            yy,
            "raw Excel parameters"
          )
          
          params_sim_yy <- get_params_for_year(
            pit_simulation_parameters_updated,
            yy,
            "updated Excel parameters"
          )
          
          tmp <- data.table::copy(base_income_type_dt)
          
          tmp[
            growth_multiplier_yy_dt,
            growth_multiplier := i.growth_multiplier,
            on = .(codsur_cdc)
          ]
          
          tmp[is.na(growth_multiplier), growth_multiplier := 1.0]
          
          tmp[
            ,
            grown_gross_income_lcu := base_gross_income_lcu * growth_multiplier
          ]
          
          bu_rates_yy <- make_income_rate_table(
            params_dt = params_bu_yy,
            codes_needed = setdiff(diagnostic_income_codes, "SAL"),
            year = yy,
            context = paste0("income-type diagnostic BU ", yy)
          )
          
          data.table::setnames(
            bu_rates_yy,
            "income_tax_rate",
            "bu_tax_rate"
          )
          
          sim_rates_yy <- make_income_rate_table(
            params_dt = params_sim_yy,
            codes_needed = setdiff(diagnostic_income_codes, "SAL"),
            year = yy,
            context = paste0("income-type diagnostic SIM ", yy)
          )
          
          data.table::setnames(
            sim_rates_yy,
            "income_tax_rate",
            "sim_tax_rate"
          )
          
          tmp[
            bu_rates_yy,
            bu_tax_rate := i.bu_tax_rate,
            on = .(codsur_cdc)
          ]
          
          tmp[
            sim_rates_yy,
            sim_tax_rate := i.sim_tax_rate,
            on = .(codsur_cdc)
          ]
          
          tmp[
            ,
            `:=`(
              bu_pit_lcu = 0.0,
              sim_pit_lcu = 0.0,
              calculation_logic = "non_salary_rate_by_code"
            )
          ]
          
          tmp[
            codsur_cdc != "SAL" & grown_gross_income_lcu > 0,
            bu_pit_lcu := grown_gross_income_lcu * bu_tax_rate
          ]
          
          tmp[
            codsur_cdc != "SAL" & grown_gross_income_lcu > 0,
            sim_pit_lcu := grown_gross_income_lcu * sim_tax_rate
          ]
          
          fast_yy <- PIT_summary_fast_lcu_dt[year == yy]
          
          gf_sal_diag <- growth_multiplier_yy_dt[
            codsur_cdc == "SAL",
            growth_multiplier
          ]
          
          if (length(gf_sal_diag) == 0L || is.na(gf_sal_diag[1])) {
            gf_sal_diag <- 1.0
          } else {
            gf_sal_diag <- gf_sal_diag[1]
          }
          
          # CHANGED: personal allowance threshold (tinsal_cds kept for per-taxpayer test)
          salary_diag_cols <- intersect(
            c(
              "tinsal_cds",
              "gross_income",
              "sumsc_p_cur_SAL",
              "sumsc_m_cur_SAL",
              "sumsc_sm_cur_SAL",
              "sumsc_n_cur_SAL",
              "sumsc_h_cur_SAL"
            ),
            names(DT)
          )
          
          salary_diag_base_dt <- DT[codsur_cdc == "SAL", ..salary_diag_cols]
          
          bu_salary_diag <- calc_salary_diagnostic_totals(
            salary_dt = salary_diag_base_dt,
            growth_multiplier = gf_sal_diag,
            params_dt = params_bu_yy,
            base_params_dt = params_base,
            year = yy,
            context = paste0("income-type diagnostic BU salary ", yy)
          )
          
          sim_salary_diag <- calc_salary_diagnostic_totals(
            salary_dt = salary_diag_base_dt,
            growth_multiplier = gf_sal_diag,
            params_dt = params_sim_yy,
            base_params_dt = params_base,
            year = yy,
            context = paste0("income-type diagnostic SIM salary ", yy)
          )
          
          tmp[
            ,
            `:=`(
              bu_ratio_personal = NA_real_,
              bu_ratio_income = NA_real_,
              bu_ratio_spouse = NA_real_,
              bu_ratio_dependent = NA_real_,
              bu_ratio_disabled_dependent = NA_real_,
              sim_ratio_personal = NA_real_,
              sim_ratio_income = NA_real_,
              sim_ratio_spouse = NA_real_,
              sim_ratio_dependent = NA_real_,
              sim_ratio_disabled_dependent = NA_real_,
              bu_sumsc_p_scaled_lcu = NA_real_,
              bu_sumsc_m_scaled_lcu = NA_real_,
              bu_sumsc_sm_scaled_lcu = NA_real_,
              bu_sumsc_n_scaled_lcu = NA_real_,
              bu_sumsc_h_scaled_lcu = NA_real_,
              sim_sumsc_p_scaled_lcu = NA_real_,
              sim_sumsc_m_scaled_lcu = NA_real_,
              sim_sumsc_sm_scaled_lcu = NA_real_,
              sim_sumsc_n_scaled_lcu = NA_real_,
              sim_sumsc_h_scaled_lcu = NA_real_,
              bu_salary_scaled_actual_exemptions_lcu = NA_real_,
              sim_salary_scaled_actual_exemptions_lcu = NA_real_,
              bu_salary_insurance_deduction_lcu = NA_real_,
              sim_salary_insurance_deduction_lcu = NA_real_,
              bu_salary_tax_base_lcu = NA_real_,
              sim_salary_tax_base_lcu = NA_real_
            )
          ]
          
          if (nrow(fast_yy) == 1L) {
            tmp[
              codsur_cdc == "SAL",
              `:=`(
                bu_tax_rate = get_param_strict(
                  params_bu_yy,
                  "rate1",
                  yy,
                  paste0("income-type diagnostic BU salary ", yy)
                ),
                sim_tax_rate = get_param_strict(
                  params_sim_yy,
                  "rate1",
                  yy,
                  paste0("income-type diagnostic SIM salary ", yy)
                ),
                bu_pit_lcu = fast_yy$wages_pit_bu,
                sim_pit_lcu = fast_yy$wages_pit_sim,
                bu_ratio_personal = bu_salary_diag$ratio_personal[1],
                bu_ratio_income = bu_salary_diag$ratio_income[1],
                bu_ratio_spouse = bu_salary_diag$ratio_spouse[1],
                bu_ratio_dependent = bu_salary_diag$ratio_dependent[1],
                bu_ratio_disabled_dependent =
                  bu_salary_diag$ratio_disabled_dependent[1],
                sim_ratio_personal = sim_salary_diag$ratio_personal[1],
                sim_ratio_income = sim_salary_diag$ratio_income[1],
                sim_ratio_spouse = sim_salary_diag$ratio_spouse[1],
                sim_ratio_dependent = sim_salary_diag$ratio_dependent[1],
                sim_ratio_disabled_dependent =
                  sim_salary_diag$ratio_disabled_dependent[1],
                bu_sumsc_p_scaled_lcu = bu_salary_diag$sumsc_p_scaled_lcu[1],
                bu_sumsc_m_scaled_lcu = bu_salary_diag$sumsc_m_scaled_lcu[1],
                bu_sumsc_sm_scaled_lcu = bu_salary_diag$sumsc_sm_scaled_lcu[1],
                bu_sumsc_n_scaled_lcu = bu_salary_diag$sumsc_n_scaled_lcu[1],
                bu_sumsc_h_scaled_lcu = bu_salary_diag$sumsc_h_scaled_lcu[1],
                sim_sumsc_p_scaled_lcu = sim_salary_diag$sumsc_p_scaled_lcu[1],
                sim_sumsc_m_scaled_lcu = sim_salary_diag$sumsc_m_scaled_lcu[1],
                sim_sumsc_sm_scaled_lcu = sim_salary_diag$sumsc_sm_scaled_lcu[1],
                sim_sumsc_n_scaled_lcu = sim_salary_diag$sumsc_n_scaled_lcu[1],
                sim_sumsc_h_scaled_lcu = sim_salary_diag$sumsc_h_scaled_lcu[1],
                bu_salary_scaled_actual_exemptions_lcu =
                  bu_salary_diag$scaled_actual_exemptions_lcu[1],
                sim_salary_scaled_actual_exemptions_lcu =
                  sim_salary_diag$scaled_actual_exemptions_lcu[1],
                bu_salary_insurance_deduction_lcu =
                  bu_salary_diag$insurance_deduction_lcu[1],
                sim_salary_insurance_deduction_lcu =
                  sim_salary_diag$insurance_deduction_lcu[1],
                bu_salary_tax_base_lcu =
                  bu_salary_diag$tax_base_lcu[1],
                sim_salary_tax_base_lcu =
                  sim_salary_diag$tax_base_lcu[1],
                calculation_logic = "salary_actual_exemptions_scaled"
              )
            ]
          }
          
          tmp[
            ,
            `:=`(
              year = yy,
              bu_etr_percent = 100 * bu_pit_lcu / grown_gross_income_lcu,
              sim_etr_percent = 100 * sim_pit_lcu / grown_gross_income_lcu,
              fiscal_impact_lcu = sim_pit_lcu - bu_pit_lcu
            )
          ]
          
          tmp[
            grown_gross_income_lcu == 0,
            `:=`(
              bu_etr_percent = NA_real_,
              sim_etr_percent = NA_real_
            )
          ]
          
          tmp[
            ,
            `:=`(
              base_gross_income_lcu_mil = base_gross_income_lcu / 1e6,
              grown_gross_income_lcu_mil = grown_gross_income_lcu / 1e6,
              
              sumsc_p_cur_SAL_lcu_mil = sumsc_p_cur_SAL / 1e6,
              sumsc_m_cur_SAL_lcu_mil = sumsc_m_cur_SAL / 1e6,
              sumsc_sm_cur_SAL_lcu_mil = sumsc_sm_cur_SAL / 1e6,
              sumsc_n_cur_SAL_lcu_mil = sumsc_n_cur_SAL / 1e6,
              sumsc_h_cur_SAL_lcu_mil = sumsc_h_cur_SAL / 1e6,
              total_per_exemption_lcu_mil = total_per_exemption / 1e6,
              
              bu_sumsc_p_scaled_lcu_mil = bu_sumsc_p_scaled_lcu / 1e6,
              bu_sumsc_m_scaled_lcu_mil = bu_sumsc_m_scaled_lcu / 1e6,
              bu_sumsc_sm_scaled_lcu_mil = bu_sumsc_sm_scaled_lcu / 1e6,
              bu_sumsc_n_scaled_lcu_mil = bu_sumsc_n_scaled_lcu / 1e6,
              bu_sumsc_h_scaled_lcu_mil = bu_sumsc_h_scaled_lcu / 1e6,
              bu_total_per_exemption_scaled_lcu_mil =
                bu_salary_scaled_actual_exemptions_lcu / 1e6,
              sim_sumsc_p_scaled_lcu_mil = sim_sumsc_p_scaled_lcu / 1e6,
              sim_sumsc_m_scaled_lcu_mil = sim_sumsc_m_scaled_lcu / 1e6,
              sim_sumsc_sm_scaled_lcu_mil = sim_sumsc_sm_scaled_lcu / 1e6,
              sim_sumsc_n_scaled_lcu_mil = sim_sumsc_n_scaled_lcu / 1e6,
              sim_sumsc_h_scaled_lcu_mil = sim_sumsc_h_scaled_lcu / 1e6,
              sim_total_per_exemption_scaled_lcu_mil =
                sim_salary_scaled_actual_exemptions_lcu / 1e6,
              
              bu_pit_lcu_mil = bu_pit_lcu / 1e6,
              sim_pit_lcu_mil = sim_pit_lcu / 1e6,
              fiscal_impact_lcu_mil = fiscal_impact_lcu / 1e6,
              bu_salary_scaled_actual_exemptions_lcu_mil =
                bu_salary_scaled_actual_exemptions_lcu / 1e6,
              sim_salary_scaled_actual_exemptions_lcu_mil =
                sim_salary_scaled_actual_exemptions_lcu / 1e6,
              bu_salary_insurance_deduction_lcu_mil =
                bu_salary_insurance_deduction_lcu / 1e6,
              sim_salary_insurance_deduction_lcu_mil =
                sim_salary_insurance_deduction_lcu / 1e6,
              bu_salary_tax_base_lcu_mil =
                bu_salary_tax_base_lcu / 1e6,
              sim_salary_tax_base_lcu_mil =
                sim_salary_tax_base_lcu / 1e6
            )
          ]
          
          tmp[
            ,
            .(
              year,
              codsur_cdc,
              base_rows,
              base_taxpayers,
              growth_multiplier,
              base_gross_income_lcu_mil,
              grown_gross_income_lcu_mil,
              
              sumsc_p_cur_SAL,
              sumsc_m_cur_SAL,
              sumsc_sm_cur_SAL,
              sumsc_n_cur_SAL,
              sumsc_h_cur_SAL,
              total_per_exemption,
              
              sumsc_p_cur_SAL_lcu_mil,
              sumsc_m_cur_SAL_lcu_mil,
              sumsc_sm_cur_SAL_lcu_mil,
              sumsc_n_cur_SAL_lcu_mil,
              sumsc_h_cur_SAL_lcu_mil,
              total_per_exemption_lcu_mil,
              
              bu_ratio_personal,
              bu_ratio_income,
              bu_ratio_spouse,
              bu_ratio_dependent,
              bu_ratio_disabled_dependent,
              sim_ratio_personal,
              sim_ratio_income,
              sim_ratio_spouse,
              sim_ratio_dependent,
              sim_ratio_disabled_dependent,
              
              bu_sumsc_p_scaled_lcu_mil,
              bu_sumsc_m_scaled_lcu_mil,
              bu_sumsc_sm_scaled_lcu_mil,
              bu_sumsc_n_scaled_lcu_mil,
              bu_sumsc_h_scaled_lcu_mil,
              bu_total_per_exemption_scaled_lcu_mil,
              sim_sumsc_p_scaled_lcu_mil,
              sim_sumsc_m_scaled_lcu_mil,
              sim_sumsc_sm_scaled_lcu_mil,
              sim_sumsc_n_scaled_lcu_mil,
              sim_sumsc_h_scaled_lcu_mil,
              sim_total_per_exemption_scaled_lcu_mil,
              
              bu_tax_rate,
              sim_tax_rate,
              bu_pit_lcu_mil,
              sim_pit_lcu_mil,
              fiscal_impact_lcu_mil,
              bu_etr_percent,
              sim_etr_percent,
              bu_salary_scaled_actual_exemptions_lcu_mil,
              sim_salary_scaled_actual_exemptions_lcu_mil,
              bu_salary_insurance_deduction_lcu_mil,
              sim_salary_insurance_deduction_lcu_mil,
              bu_salary_tax_base_lcu_mil,
              sim_salary_tax_base_lcu_mil,
              calculation_logic,
              code_order
            )
          ]
        }
      ),
      use.names = TRUE,
      fill = TRUE
    )
    
    data.table::setorder(pit_income_type_year_table, year, code_order)
    
    pit_income_type_year_table[
      ,
      code_order := NULL
    ]
    
    pit_income_type_year_table_final <- data.table::copy(pit_income_type_year_table)
    
    assign(
      "pit_income_type_year_table",
      pit_income_type_year_table,
      envir = .GlobalEnv
    )
    
    assign(
      "pit_income_type_year_table_final",
      pit_income_type_year_table_final,
      envir = .GlobalEnv
    )
    
    cat("DEBUG: Created in-memory income-type year table: pit_income_type_year_table_final\n")
    
  } else {
    pit_income_type_year_table <- data.table::data.table()
    pit_income_type_year_table_final <- data.table::data.table()
    
    assign(
      "pit_income_type_year_table",
      pit_income_type_year_table,
      envir = .GlobalEnv
    )
    
    assign(
      "pit_income_type_year_table_final",
      pit_income_type_year_table_final,
      envir = .GlobalEnv
    )
    
    message("Skipping multi-year income-type diagnostic table in SIM_ONLY selected-year mode.")
  }
  
  growth_multiplier_dt <- make_growth_multiplier_table(
    growth_long_dt = growth_long_dt,
    base_year = base_year,
    target_year = SimulationYear,
    codes_needed = DT[, unique(codsur_cdc)]
  )
  
  DT[
    growth_multiplier_dt,
    growth_multiplier := i.growth_multiplier,
    on = .(codsur_cdc)
  ]
  
  missing_growth_after_join <- DT[
    is.na(growth_multiplier),
    unique(codsur_cdc)
  ]
  
  if (length(missing_growth_after_join) > 0L) {
    stop(
      "Missing joined growth multiplier for income code(s): ",
      paste(missing_growth_after_join, collapse = ", ")
    )
  }
  
  DT[, gross_income_grown := gross_income * growth_multiplier]
  
  # Step8 TAX CALCULATION ----
  # apply_policy_to_rows passes tinsal_cds to calc_salary_pit_vector,
  # so the P/M threshold is tested per taxpayer here as well.
  
  if (!identical(taxcalc_mode, "SIM_ONLY")) {
    apply_policy_to_rows(
      DT = DT,
      params_dt = params_bu,
      base_params_dt = params_base,
      year = SimulationYear,
      suffix = "bu",
      context = "business-as-usual calculation"
    )
  } else {
    # BU will be injected from PIT_CACHE after taxpayer aggregation.
    DT[, pitax_bu_row := 0.0]
  }
  
  if (!identical(taxcalc_mode, "BU_ONLY")) {
    apply_policy_to_rows(
      DT = DT,
      params_dt = params_sim,
      base_params_dt = params_base,
      year = SimulationYear,
      suffix = "sim",
      context = "simulation calculation"
    )
  } else {
    # For Init-CET18.R, SIM mirrors BU so existing aggregation remains valid.
    DT[, pitax_sim_row := pitax_bu_row]
  }
  
  # Step9 TAXPAYER AGGREGATION ----
  
  PIT_taxpayer_wide_dt <- DT[
    ,
    .(
      total_gross_income = sum(gross_income_grown, na.rm = TRUE),
      
      wage_gross_income = sum(
        gross_income_grown[codsur_cdc == "SAL"],
        na.rm = TRUE
      ),
      
      inv_gross_income = sum(
        gross_income_grown[codsur_cdc != "SAL"],
        na.rm = TRUE
      ),
      
      bus_gross_income = 0.0,
      
      total_ssc = 0.0,
      total_per_exemption = 0.0,
      
      wages_pit_bu = sum(
        pitax_bu_row[codsur_cdc == "SAL"],
        na.rm = TRUE
      ),
      
      investment_pit_bu = sum(
        pitax_bu_row[codsur_cdc != "SAL"],
        na.rm = TRUE
      ),
      
      business_pit_bu = 0.0,
      
      wages_pit_sim = sum(
        pitax_sim_row[codsur_cdc == "SAL"],
        na.rm = TRUE
      ),
      
      investment_pit_sim = sum(
        pitax_sim_row[codsur_cdc != "SAL"],
        na.rm = TRUE
      ),
      
      business_pit_sim = 0.0,
      
      decile_group = suppressWarnings(
        as.integer(decile[which.max(!is.na(decile))])
      ),
      
      centile_group = suppressWarnings(
        as.integer(percentile[which.max(!is.na(percentile))])
      ),
      
      nace_2 = as.character(nace_2[which.max(!is.na(nace_2))]),
      location_cdc = as.character(location_cdc[which.max(!is.na(location_cdc))])
    ),
    by = .(cod_fiscal)
  ]
  
  PIT_taxpayer_wide_dt[
    ,
    pitax_bu := pmax(
      wages_pit_bu +
        investment_pit_bu +
        business_pit_bu,
      0
    )
  ]
  
  PIT_taxpayer_wide_dt[
    ,
    pitax_sim := pmax(
      wages_pit_sim +
        investment_pit_sim +
        business_pit_sim,
      0
    )
  ]
  
  if (use_cached_bu) {
    cache_obj <- if (exists("PIT_CACHE", envir = .GlobalEnv)) {
      get("PIT_CACHE", envir = .GlobalEnv)
    } else {
      get("PIT_INITIAL_CACHE", envir = .GlobalEnv)
    }
    
    pit_utc_check_cache(cache_obj)
    fast_file <- cache_obj$fast_year_files[[as.character(SimulationYear)]]
    
    if (is.null(fast_file) || !file.exists(fast_file)) {
      stop(
        "BU fast cache file for SimulationYear ", SimulationYear,
        " not found: ", fast_file,
        ". Run Scripts/PIT/Init-CET18.R again or check PIT_CACHE_YEARS."
      )
    }
    
    fast_env <- new.env()
    load(fast_file, envir = fast_env)
    
    if (!exists("PIT_FAST_YEAR", envir = fast_env, inherits = FALSE) ||
        is.null(fast_env$PIT_FAST_YEAR$bu_wide_dt)) {
      stop("PIT_FAST_YEAR$bu_wide_dt not found in ", fast_file)
    }
    
    pit_utc_check_cache(cache_obj, fast_env$PIT_FAST_YEAR, SimulationYear)
    if (pit_utc_value(params_bu, SimulationYear, "BU parameters") !=
        pit_utc_value(cache_obj$pit_simulation_parameters_raw, SimulationYear, "cached BU parameters")) {
      stop("BU universal_tax_credit differs from the cached baseline. Rebuild the BU cache.")
    }
    cached_bu <- data.table::as.data.table(data.table::copy(fast_env$PIT_FAST_YEAR$bu_wide_dt))
    rm(fast_env)
    invisible(gc(FALSE))
    
    required_cached_bu_cols <- c(
      "cod_fiscal",
      "wages_pit_bu",
      "investment_pit_bu",
      "business_pit_bu",
      "pitax_bu"
    )
    
    missing_cached_bu_cols <- setdiff(required_cached_bu_cols, names(cached_bu))
    
    if (length(missing_cached_bu_cols) > 0L) {
      stop(
        "bu_wide_dt is missing column(s): ",
        paste(missing_cached_bu_cols, collapse = ", "),
        ". Columns present: ",
        paste(names(cached_bu), collapse = ", ")
      )
    }
    
    cached_bu[, cod_fiscal := as.character(cod_fiscal)]
    PIT_taxpayer_wide_dt[, cod_fiscal := as.character(cod_fiscal)]
    
    if (anyDuplicated(cached_bu$cod_fiscal) > 0L) {
      stop("BU cache has duplicated cod_fiscal values for SimulationYear ", SimulationYear, ".")
    }
    
    unmatched_n <- sum(!PIT_taxpayer_wide_dt$cod_fiscal %in% cached_bu$cod_fiscal)
    
    if (unmatched_n > 0L) {
      stop(
        "BU cache does not cover ", unmatched_n,
        " SIM taxpayer row(s) for SimulationYear ", SimulationYear,
        ". Rebuild the BU cache."
      )
    }
    
    cached_bu <- cached_bu[
      ,
      .(
        cod_fiscal,
        wages_pit_bu_cached = wages_pit_bu,
        investment_pit_bu_cached = investment_pit_bu,
        business_pit_bu_cached = business_pit_bu,
        pitax_bu_cached = pitax_bu
      )
    ]
    
    data.table::setkey(PIT_taxpayer_wide_dt, cod_fiscal)
    data.table::setkey(cached_bu, cod_fiscal)
    
    PIT_taxpayer_wide_dt[
      cached_bu,
      `:=`(
        wages_pit_bu = i.wages_pit_bu_cached,
        investment_pit_bu = i.investment_pit_bu_cached,
        business_pit_bu = i.business_pit_bu_cached,
        pitax_bu = i.pitax_bu_cached
      )
    ]
    
    missing_bu_after_cache <- PIT_taxpayer_wide_dt[is.na(pitax_bu), .N]
    
    if (missing_bu_after_cache > 0L) {
      stop("Cached BU merge failed for ", missing_bu_after_cache, " taxpayer row(s).")
    }
    
    message("Injected cached BU taxpayer results for SimulationYear ", SimulationYear)
  }
  
  n_dec_na <- sum(is.na(PIT_taxpayer_wide_dt$decile_group))
  n_cen_na <- sum(is.na(PIT_taxpayer_wide_dt$centile_group))
  
  if (n_dec_na + n_cen_na > 0L) {
    stop(
      "Missing decile/centile for ", n_dec_na, " decile and ",
      n_cen_na, " centile taxpayer row(s). Check the input data."
    )
  }
  
  PIT_taxpayer_wide_dt[
    ,
    decile_group := pmax(
      1L,
      pmin(10L, as.integer(decile_group))
    )
  ]
  
  PIT_taxpayer_wide_dt[
    ,
    centile_group := pmax(
      1L,
      pmin(100L, as.integer(centile_group))
    )
  ]
  
  PIT_BU_taxpayer_dt <- PIT_taxpayer_wide_dt[
    ,
    .(
      cod_fiscal,
      gross_income = total_gross_income,
      wages_inc = wage_gross_income,
      investment_inc = inv_gross_income,
      business_inc = bus_gross_income,
      wages_pit = wages_pit_bu,
      investment_pit = investment_pit_bu,
      business_pit = business_pit_bu,
      pitax = pitax_bu,
      decile_group,
      centile_group,
      nace_2,
      location_cdc
    )
  ]
  
  PIT_SIM_taxpayer_dt <- PIT_taxpayer_wide_dt[
    ,
    .(
      cod_fiscal,
      gross_income = total_gross_income,
      wages_inc = wage_gross_income,
      investment_inc = inv_gross_income,
      business_inc = bus_gross_income,
      wages_pit = wages_pit_sim,
      investment_pit = investment_pit_sim,
      business_pit = business_pit_sim,
      pitax = pitax_sim,
      decile_group,
      centile_group,
      nace_2,
      location_cdc
    )
  ]
  
  PIT_BU_dt <- PIT_BU_taxpayer_dt
  PIT_SIM_dt <- PIT_SIM_taxpayer_dt
  PIT_BU_selected <- PIT_BU_taxpayer_dt
  PIT_SIM_selected <- PIT_SIM_taxpayer_dt
  
  assign("PIT_taxpayer_wide_dt", PIT_taxpayer_wide_dt, envir = .GlobalEnv)
  assign("PIT_BU_taxpayer_dt", PIT_BU_taxpayer_dt, envir = .GlobalEnv)
  assign("PIT_SIM_taxpayer_dt", PIT_SIM_taxpayer_dt, envir = .GlobalEnv)
  assign("PIT_BU_dt", PIT_BU_dt, envir = .GlobalEnv)
  assign("PIT_SIM_dt", PIT_SIM_dt, envir = .GlobalEnv)
  assign("PIT_BU_selected", PIT_BU_selected, envir = .GlobalEnv)
  assign("PIT_SIM_selected", PIT_SIM_selected, envir = .GlobalEnv)
  
  # Step10 NACE SECTOR RESULTS ----
  # Selected-year PIT by NACE sector for Shiny table and later charts.
  # No RDS or CSV files are written.
  sector_work_dt <- data.table::copy(PIT_taxpayer_wide_dt)
  
  if (!"nace_2" %in% names(sector_work_dt)) {
    sector_work_dt[, nace_2 := NA_character_]
  }
  
  sector_work_dt[, nace_2 := trimws(as.character(nace_2))]
  sector_work_dt[is.na(nace_2) | !nzchar(nace_2), nace_2 := "Unknown"]
  
  pit_nace_sector_table <- sector_work_dt[
    ,
    .(
      taxpayers = data.table::uniqueN(cod_fiscal),
      gross_income_lcu = sum(total_gross_income, na.rm = TRUE),
      pit_bu_lcu = sum(pitax_bu, na.rm = TRUE),
      pit_sim_lcu = sum(pitax_sim, na.rm = TRUE)
    ),
    by = .(nace_2)
  ]
  
  pit_nace_sector_table[
    ,
    `:=`(
      year = SimulationYear,
      fiscal_impact_lcu = pit_sim_lcu - pit_bu_lcu,
      gross_income_lcu_mil = gross_income_lcu / 1e6,
      pit_bu_lcu_mil = pit_bu_lcu / 1e6,
      pit_sim_lcu_mil = pit_sim_lcu / 1e6,
      fiscal_impact_lcu_mil = (pit_sim_lcu - pit_bu_lcu) / 1e6,
      etr_bu_percent = 100 * pit_bu_lcu / gross_income_lcu,
      etr_sim_percent = 100 * pit_sim_lcu / gross_income_lcu
    )
  ]
  
  pit_nace_sector_table[
    gross_income_lcu == 0,
    `:=`(
      etr_bu_percent = NA_real_,
      etr_sim_percent = NA_real_
    )
  ]
  
  data.table::setorder(pit_nace_sector_table, -pit_sim_lcu_mil, nace_2)
  
  pit_nace_sector_table_final <- pit_nace_sector_table[
    ,
    .(
      year,
      nace_2,
      taxpayers,
      gross_income_lcu_mil,
      pit_bu_lcu_mil,
      pit_sim_lcu_mil,
      fiscal_impact_lcu_mil,
      etr_bu_percent,
      etr_sim_percent
    )
  ]
  
  assign("pit_nace_sector_table", pit_nace_sector_table, envir = .GlobalEnv)
  assign("pit_nace_sector_table_final", pit_nace_sector_table_final, envir = .GlobalEnv)
  
  cat("DEBUG: Created in-memory NACE sector table: pit_nace_sector_table_final\n")
  
  assign("forecast_horizon", forecast_horizon, envir = .GlobalEnv)
  assign("simulation_year", simulation_year, envir = .GlobalEnv)
  assign("SimulationYear", SimulationYear, envir = .GlobalEnv)
  
  rm(DT, src_dt, growth_factors, sector_work_dt)
  gc(FALSE)
  
  taxcalculator_finished_at <- Sys.time()
  
  taxcalculator_elapsed_seconds <- as.numeric(
    difftime(
      taxcalculator_finished_at,
      TAXCALC_START_TIME,
      units = "secs"
    )
  )
  
  assign(
    "taxcalculator_finished_at",
    taxcalculator_finished_at,
    envir = .GlobalEnv
  )
  
  assign(
    "taxcalculator_elapsed_seconds",
    taxcalculator_elapsed_seconds,
    envir = .GlobalEnv
  )
  
  message("============================================================")
  message("TaxCalculator_Long_v1 finished. Run ID: ", SimulationRunID)
  message("Elapsed seconds: ", safe_round(taxcalculator_elapsed_seconds, 2))
  message(
    "Created PIT_taxpayer_wide_dt with ",
    format(nrow(PIT_taxpayer_wide_dt), big.mark = ","),
    " taxpayer rows."
  )
  message("============================================================")
  
  invisible(NULL)
  
})
