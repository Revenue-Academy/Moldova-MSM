# TaxCalculator_IALS.R ----


local({
  
  # Step1 SCRIPT VERSION ----
  TAXCALC_FAST_VERSION <- "TaxCalculator_IALS_v3_UTC_2026_12_06"
  message("Loaded ", TAXCALC_FAST_VERSION)
  
  suppressPackageStartupMessages({
    library(data.table)
  })
  
  options(scipen = 999)
  data.table::setDTthreads(max(1L, parallel::detectCores(logical = TRUE) - 1L))
  
  TAXCALC_START_TIME <- Sys.time()
  
  if (!exists("SimulationRunID", envir = .GlobalEnv)) {
    assign(
      "SimulationRunID",
      paste0(format(Sys.time(), "%Y%m%d_%H%M%OS3"), "_", sample.int(1000000000L, 1L)),
      envir = .GlobalEnv
    )
  }
  
  SimulationRunID <- get("SimulationRunID", envir = .GlobalEnv)
  
  message("============================================================")
  message("TaxCalculator_SIM_Fast started. Run ID: ", SimulationRunID)
  message("Start time: ", format(TAXCALC_START_TIME, "%Y-%m-%d %H:%M:%OS3"))
  message("============================================================")
  
  # Step2 HELPER FUNCTIONS ----
  PIT_UTC_CACHE_VERSION <- "Version_Dec_2026_NoCET_UTC_v2"
  
  # Step2.1 UNIVERSAL TAX CREDIT PARAMETER VALIDATION ----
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
  
  # Step2.2 NON-REFUNDABLE TAX CREDIT PER TAXPAYER ----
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
  
  # Step2.3 CACHE COMPATIBILITY ----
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
  
  # Step2.4 GENERAL HELPERS ----
  
  normalize_code <- function(x) toupper(trimws(as.character(x)))
  
  `%||%` <- function(x, y) if (is.null(x) || length(x) == 0L || is.na(x[1])) y else x
  
  to_numeric_fast <- function(x) {
    if (is.numeric(x)) return(as.numeric(x))
    if (is.factor(x)) x <- as.character(x)
    if (is.logical(x)) return(as.numeric(x))
    if (inherits(x, "integer64")) return(as.numeric(x))
    x <- as.character(x)
    x <- trimws(x)
    x <- gsub("%", "", x, fixed = TRUE)
    x <- gsub(",", "", x, fixed = TRUE)
    x <- gsub(" ", "", x, fixed = TRUE)
    suppressWarnings(as.numeric(x))
  }
  
  safe_round <- function(x, digits = 2) round(to_numeric_fast(x), digits)
  
  safe_divide <- function(num, den) {
    data.table::fifelse(is.na(den) | den == 0, NA_real_, num / den)
  }
  
  standardize_params <- function(x) {
    x <- data.table::as.data.table(data.table::copy(x))
    required <- c("Year", "Parameters", "Value")
    missing <- setdiff(required, names(x))
    if (length(missing) > 0L) {
      stop("Parameter table is missing column(s): ", paste(missing, collapse = ", "))
    }
    x[, Year := as.integer(to_numeric_fast(Year))]
    x[, Parameters := trimws(as.character(Parameters))]
    x[, Value := to_numeric_fast(Value)]
    if ("Regime" %in% names(x)) x[, Regime := as.character(Regime)]
    if ("PolicyParameter" %in% names(x)) x[, PolicyParameter := as.character(PolicyParameter)]
    if ("Descriptions" %in% names(x)) x[, Descriptions := as.character(Descriptions)]
    if ("AdditionalInfo" %in% names(x)) x[, AdditionalInfo := as.character(AdditionalInfo)]
    x[]
  }
  
  get_params_for_year <- function(params_dt, year, label = "parameter table") {
    params_dt <- data.table::as.data.table(params_dt)
    year <- as.integer(to_numeric_fast(year)[1])
    out <- params_dt[Year == year]
    if (nrow(out) == 0L) {
      stop(
        "No PIT parameters found for year ", year, " in ", label,
        ". Available years: ", paste(sort(unique(params_dt$Year)), collapse = ", ")
      )
    }
    out[]
  }
  
  get_param_strict <- function(params_dt, param_name, year, context = "PIT calculation") {
    vals <- params_dt[Parameters == param_name, Value]
    vals <- vals[!is.na(vals)]
    if (length(vals) == 0L) {
      stop(
        "Missing required PIT parameter '", param_name, "' for simulation year ",
        year, " in ", context, "."
      )
    }
    as.numeric(vals[length(vals)])
  }
  
  get_policy_ratio_strict <- function(target_params_dt, base_params_dt, param_name, year, context) {
    target_value <- get_param_strict(target_params_dt, param_name, year, context)
    base_value <- get_param_strict(
      base_params_dt,
      param_name,
      year,
      paste0(context, " base-year denominator")
    )
    if (is.na(base_value) || base_value == 0) {
      stop(
        "Base-year policy value for '", param_name,
        "' is missing or zero in ", context,
        ". Cannot scale observed salary exemption amounts."
      )
    }
    as.numeric(target_value) / as.numeric(base_value)
  }
  
  calc_progressive_tax <- function(taxable, rate1, rate2, rate3, rate4, tbrk1, tbrk2, tbrk3) {
    taxable <- pmax(to_numeric_fast(taxable), 0)
    rate1 * pmin(taxable, tbrk1) +
      rate2 * pmin(pmax(taxable - tbrk1, 0), pmax(tbrk2 - tbrk1, 0)) +
      rate3 * pmin(pmax(taxable - tbrk2, 0), pmax(tbrk3 - tbrk2, 0)) +
      rate4 * pmax(taxable - tbrk3, 0)
  }
  
  make_income_rate_table <- function(params_dt, codes_needed, year, context) {
    codes_needed <- normalize_code(codes_needed)
    codes_needed <- sort(unique(codes_needed[!is.na(codes_needed) & nzchar(codes_needed)]))
    codes_needed <- setdiff(codes_needed, "SAL")
    
    if (length(codes_needed) == 0L) {
      return(data.table::data.table(codsur_cdc = character(), income_tax_rate = numeric()))
    }
    
    params_work <- data.table::as.data.table(data.table::copy(params_dt))
    params_work[, Parameters_norm := normalize_code(Parameters)]
    
    # if ("PolicyParameter" %in% names(params_work)) {
    #   rate_dt <- params_work[
    #     PolicyParameter == "Rates" & Parameters_norm %chin% codes_needed,
    #     .(codsur_cdc = Parameters_norm, income_tax_rate = as.numeric(Value))
    #   ]
    # } else {
    #   rate_dt <- params_work[
    #     Parameters_norm %chin% codes_needed,
    #     .(codsur_cdc = Parameters_norm, income_tax_rate = as.numeric(Value))
    #   ]
    # }
    
    if ("PolicyParameter" %in% names(params_work)) {
      rate_dt <- params_work[
        PolicyParameter == "Rates" &
          Year == year &
          Parameters_norm %chin% codes_needed,
        .(codsur_cdc = Parameters_norm, income_tax_rate = as.numeric(Value))
      ]
    } else {
      rate_dt <- params_work[
        Year == year &
          Parameters_norm %chin% codes_needed,
        .(codsur_cdc = Parameters_norm, income_tax_rate = as.numeric(Value))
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
        year, " in ", context, ": ", paste(missing_codes, collapse = ", "),
        ". Add rows where Parameters equals these codsur_cdc income codes."
      )
    }
    
    rate_dt[]
  }
  
  # Step3 SALARY PIT CALCULATION ----
  calc_salary_pit_fast <- function(sal_dt, params_dt, base_params_dt, year, context) {
    if (nrow(sal_dt) == 0L) return(numeric())
    
    rate1 <- get_param_strict(params_dt, "rate1", year, context)
    rate2 <- get_param_strict(params_dt, "rate2", year, context)
    rate3 <- get_param_strict(params_dt, "rate3", year, context)
    rate4 <- get_param_strict(params_dt, "rate4", year, context)
    
    tbrk1 <- get_param_strict(params_dt, "tbrk1", year, context)
    tbrk2 <- get_param_strict(params_dt, "tbrk2", year, context)
    tbrk3 <- get_param_strict(params_dt, "tbrk3", year, context)
    
    toggle_progression_wages <- get_param_strict(params_dt, "toggle_progression_wages", year, context)
    toggle_scale_wages <- get_param_strict(params_dt, "toggle_scale_wages", year, context)
    scaling_factor_wages <- get_param_strict(params_dt, "scaling_factor_wages", year, context)
    ins_prem_art36_par6 <- get_param_strict(params_dt, "ins_prem_art36_par6", year, context)
    
    # Step3.1 PERSONAL ALLOWANCE INCOME THRESHOLD (Art. 33, P and M only) ----
    # CHANGED: personal allowance threshold
    ex_personal_income_threshold <- as.numeric(
      get_param_strict(params_dt, "ex_personal_income_threshold", year, context)
    )
    
    ratio_personal <- get_policy_ratio_strict(params_dt, base_params_dt, "per_ex_art33_par1", year, context)
    ratio_income <- get_policy_ratio_strict(params_dt, base_params_dt, "per_ex_inc_art33_par2", year, context)
    ratio_spouse <- get_policy_ratio_strict(params_dt, base_params_dt, "ex_spouse_art34_par2", year, context)
    ratio_dependent <- get_policy_ratio_strict(params_dt, base_params_dt, "ex_dep_art35_par1", year, context)
    ratio_disabled_dependent <- get_policy_ratio_strict(params_dt, base_params_dt, "ex_dep_dis_art35_par2", year, context)
    
    gross_income_grown <- sal_dt$gross_income_grown
    
    if (isTRUE(as.numeric(toggle_scale_wages) >= 1)) {
      gross_wage_for_tax <- gross_income_grown * scaling_factor_wages
    } else {
      gross_wage_for_tax <- gross_income_grown
    }
    
    insurance_deduction <- gross_wage_for_tax * ins_prem_art36_par6
    
    # Step3.2 ELIGIBILITY INCOME PER TAXPAYER (SAL gross minus insurance, summed per taxpayer) ----
    # CHANGED: personal allowance threshold (tinsal_cds if present, else taxpayer_id)
    if ("tinsal_cds" %in% names(sal_dt)) {
      tp_id <- as.character(sal_dt$tinsal_cds)
      tp_id_label <- "tinsal_cds"
    } else if ("taxpayer_id" %in% names(sal_dt)) {
      tp_id <- as.character(sal_dt$taxpayer_id)
      tp_id_label <- "taxpayer_id"
    } else {
      warning("calc_salary_pit_fast: tinsal_cds and taxpayer_id not available; threshold tested per SAL record.")
      tp_id <- as.character(seq_len(nrow(sal_dt)))
      tp_id_label <- "SAL record"
    }
    
    message("calc_salary_pit_fast (", context, "): P/M threshold ",
            format(ex_personal_income_threshold, big.mark = ","),
            " tested per ", tp_id_label)
    
    elig_dt <- data.table::data.table(
      tp_id    = tp_id,
      elig_inc = gross_wage_for_tax - insurance_deduction
    )
    elig_dt[, elig_inc_tp := sum(elig_inc, na.rm = TRUE), by = tp_id]
    
    # Full cliff: P and M granted only if eligibility income is strictly below the threshold
    pm_eligible <- as.numeric(elig_dt$elig_inc_tp < ex_personal_income_threshold)
    
    # Step3.3 EXEMPTIONS: P and M subject to threshold; Sm, N and H unaffected ----
    # CHANGED: personal allowance threshold
    scaled_actual_exemptions <-
      (sal_dt$sumsc_p_cur_SAL * ratio_personal +
         sal_dt$sumsc_m_cur_SAL * ratio_income) * pm_eligible +
      sal_dt$sumsc_sm_cur_SAL * ratio_spouse +
      sal_dt$sumsc_n_cur_SAL * ratio_dependent +
      sal_dt$sumsc_h_cur_SAL * ratio_disabled_dependent
    
    tax_base <- pmax(gross_wage_for_tax - scaled_actual_exemptions - insurance_deduction, 0)
    
    if (isTRUE(as.numeric(toggle_progression_wages) >= 1)) {
      pit_vec <- calc_progressive_tax(tax_base, rate1, rate2, rate3, rate4, tbrk1, tbrk2, tbrk3)
    } else {
      pit_vec <- tax_base * rate1
    }
    
    # Step3.4 UNIVERSAL TAX CREDIT (SAL ONLY) ----
    universal_tax_credit <- pit_utc_value(params_dt, year, context)
    # The prepared cache uses taxpayer_id; never substitute individual record IDs.
    credit_id <- if ("taxpayer_id" %in% names(sal_dt)) sal_dt$taxpayer_id else
      if ("tinsal_cds" %in% names(sal_dt)) sal_dt$tinsal_cds else NULL
    pit_utc_apply(pit_vec, credit_id, universal_tax_credit)
  }
  
  # Step4 LOAD INPUTS ----
  
  required_global <- c(
    "PIT_CACHE",
    "PIT_FAST_YEAR",
    "pit_simulation_parameters_raw",
    "pit_simulation_parameters_updated",
    "SimulationYear"
  )
  
  missing_global <- required_global[!vapply(required_global, exists, logical(1), envir = .GlobalEnv)]
  
  if (length(missing_global) > 0L) {
    stop("TaxCalculator_SIM_Fast missing required object(s): ", paste(missing_global, collapse = ", "))
  }
  
  PIT_CACHE <- get("PIT_CACHE", envir = .GlobalEnv)
  PIT_FAST_YEAR <- get("PIT_FAST_YEAR", envir = .GlobalEnv)
  pit_simulation_parameters_raw <- standardize_params(get("pit_simulation_parameters_raw", envir = .GlobalEnv))
  pit_simulation_parameters_updated <- standardize_params(get("pit_simulation_parameters_updated", envir = .GlobalEnv))
  SimulationYear <- as.integer(to_numeric_fast(get("SimulationYear", envir = .GlobalEnv))[1])
  simulation_year <- SimulationYear
  pit_utc_check_cache(PIT_CACHE, PIT_FAST_YEAR, SimulationYear)
  
  if (!identical(as.integer(PIT_FAST_YEAR$year), SimulationYear)) {
    stop(
      "Loaded PIT_FAST_YEAR is for year ", PIT_FAST_YEAR$year,
      " but SimulationYear is ", SimulationYear, "."
    )
  }
  
  base_year <- as.integer(PIT_CACHE$base_year %||% min(pit_simulation_parameters_raw$Year, na.rm = TRUE))
  
  params_sim <- get_params_for_year(pit_simulation_parameters_updated, SimulationYear, "updated Excel parameters")
  params_bu <- get_params_for_year(pit_simulation_parameters_raw, SimulationYear, "raw Excel BU parameters")
  params_base <- get_params_for_year(pit_simulation_parameters_raw, base_year, "raw Excel base-year parameters")
  # Validate both scenarios even in a year without SAL records.
  utc_bu <- pit_utc_value(params_bu, SimulationYear, "BU parameters")
  utc_sim <- pit_utc_value(params_sim, SimulationYear, "SIM parameters")
  if (utc_bu != pit_utc_value(PIT_CACHE$pit_simulation_parameters_raw, SimulationYear, "cached BU parameters")) {
    stop("BU universal_tax_credit differs from the cached baseline. Rebuild the BU cache.")
  }
  message("Universal tax credit (", SimulationYear, "): BU = ", utc_bu, "; SIM = ", utc_sim)
  
  assign("SimulationYear", SimulationYear, envir = .GlobalEnv)
  assign("simulation_year", simulation_year, envir = .GlobalEnv)
  assign("forecast_horizon", SimulationYear, envir = .GlobalEnv)
  assign("scenario_years", SimulationYear, envir = .GlobalEnv)
  assign("scenarios", "direct", envir = .GlobalEnv)
  assign("horizon_end_year", SimulationYear, envir = .GlobalEnv)
  
  # Step5 CALCULATE SIM ----
  
  taxpayer_base_dt <- data.table::as.data.table(data.table::copy(PIT_FAST_YEAR$taxpayer_base_dt))
  bu_wide_dt <- data.table::as.data.table(data.table::copy(PIT_FAST_YEAR$bu_wide_dt))
  sal_base_dt <- data.table::as.data.table(data.table::copy(PIT_FAST_YEAR$sal_base_dt))
  nonsal_base_dt <- data.table::as.data.table(data.table::copy(PIT_FAST_YEAR$nonsal_base_dt))
  
  message("Fast cache rows: taxpayers=", nrow(taxpayer_base_dt),
          ", SAL rows=", nrow(sal_base_dt),
          ", non-SAL rows=", nrow(nonsal_base_dt))
  
  if (nrow(sal_base_dt) > 0L) {
    sal_base_dt[, pitax_sim_row := calc_salary_pit_fast(
      sal_dt = sal_base_dt,
      params_dt = params_sim,
      base_params_dt = params_base,
      year = SimulationYear,
      context = "fast selected-year salary simulation"
    )]
    
    sim_wages_by_taxpayer <- sal_base_dt[
      ,
      .(wages_pit_sim = sum(pitax_sim_row, na.rm = TRUE)),
      by = .(taxpayer_id)
    ]
  } else {
    sim_wages_by_taxpayer <- data.table::data.table(taxpayer_id = integer(), wages_pit_sim = numeric())
  }
  
  if (nrow(nonsal_base_dt) > 0L) {
    rate_dt <- make_income_rate_table(
      params_dt = params_sim,
      codes_needed = unique(nonsal_base_dt$codsur_cdc),
      year = SimulationYear,
      context = "fast selected-year non-salary simulation"
    )
    
    data.table::setkey(nonsal_base_dt, codsur_cdc)
    data.table::setkey(rate_dt, codsur_cdc)
    
    nonsal_base_dt[
      rate_dt,
      income_tax_rate := i.income_tax_rate
    ]
    
    if (nonsal_base_dt[is.na(income_tax_rate) & gross_income_grown > 0, .N] > 0L) {
      stop("Missing joined income_tax_rate in fast selected-year simulation.")
    }
    
    nonsal_base_dt[, pitax_sim_row := gross_income_grown * income_tax_rate]
    
    sim_inv_by_taxpayer <- nonsal_base_dt[
      ,
      .(investment_pit_sim = sum(pitax_sim_row, na.rm = TRUE)),
      by = .(taxpayer_id)
    ]
  } else {
    sim_inv_by_taxpayer <- data.table::data.table(taxpayer_id = integer(), investment_pit_sim = numeric())
  }
  
  PIT_taxpayer_wide_dt <- data.table::copy(taxpayer_base_dt)
  
  PIT_taxpayer_wide_dt[, `:=`(
    wages_pit_sim = 0.0,
    investment_pit_sim = 0.0,
    business_pit_sim = 0.0,
    wages_pit_bu = 0.0,
    investment_pit_bu = 0.0,
    business_pit_bu = 0.0,
    pitax_bu = 0.0
  )]
  
  data.table::setkey(PIT_taxpayer_wide_dt, taxpayer_id)
  data.table::setkey(sim_wages_by_taxpayer, taxpayer_id)
  data.table::setkey(sim_inv_by_taxpayer, taxpayer_id)
  data.table::setkey(bu_wide_dt, taxpayer_id)
  
  PIT_taxpayer_wide_dt[
    sim_wages_by_taxpayer,
    wages_pit_sim := i.wages_pit_sim
  ]
  
  PIT_taxpayer_wide_dt[
    sim_inv_by_taxpayer,
    investment_pit_sim := i.investment_pit_sim
  ]
  
  PIT_taxpayer_wide_dt[
    bu_wide_dt,
    `:=`(
      wages_pit_bu = i.wages_pit_bu,
      investment_pit_bu = i.investment_pit_bu,
      business_pit_bu = i.business_pit_bu,
      pitax_bu = i.pitax_bu
    )
  ]
  
  PIT_taxpayer_wide_dt[is.na(wages_pit_sim), wages_pit_sim := 0.0]
  PIT_taxpayer_wide_dt[is.na(investment_pit_sim), investment_pit_sim := 0.0]
  PIT_taxpayer_wide_dt[is.na(business_pit_sim), business_pit_sim := 0.0]
  PIT_taxpayer_wide_dt[is.na(wages_pit_bu), wages_pit_bu := 0.0]
  PIT_taxpayer_wide_dt[is.na(investment_pit_bu), investment_pit_bu := 0.0]
  PIT_taxpayer_wide_dt[is.na(business_pit_bu), business_pit_bu := 0.0]
  PIT_taxpayer_wide_dt[is.na(pitax_bu), pitax_bu := 0.0]
  
  PIT_taxpayer_wide_dt[, pitax_sim := pmax(wages_pit_sim + investment_pit_sim + business_pit_sim, 0)]
  PIT_taxpayer_wide_dt[, pitax_bu := pmax(pitax_bu, 0)]
  
  PIT_taxpayer_wide_dt[is.na(decile_group), decile_group := 1L]
  PIT_taxpayer_wide_dt[is.na(centile_group), centile_group := 1L]
  PIT_taxpayer_wide_dt[, decile_group := pmax(1L, pmin(10L, as.integer(decile_group)))]
  PIT_taxpayer_wide_dt[, centile_group := pmax(1L, pmin(100L, as.integer(centile_group)))]
  
  # Step6 DIAGNOSTIC TABLES ----
  
  # The Income Type Results table must contain BOTH BU and SIM values.
  # This is calculated here, while row-level SAL/non-SAL data are still available.
  # Do not reconstruct these values later from taxpayer-wide totals because that
  # loses codsur_cdc detail and leaves pitax_bu_mil empty.
  
  income_type_bu <- data.table::data.table()
  income_type_sim <- data.table::data.table()
  
  if (nrow(sal_base_dt) > 0L) {
    sal_base_dt[, pitax_bu_row := calc_salary_pit_fast(
      sal_dt = sal_base_dt,
      params_dt = params_bu,
      base_params_dt = params_base,
      year = SimulationYear,
      context = "fast selected-year salary BU"
    )]
    
    income_type_bu <- data.table::rbindlist(
      list(
        income_type_bu,
        sal_base_dt[, .(
          year = SimulationYear,
          codsur_cdc = "SAL",
          taxpayers_bu = data.table::uniqueN(taxpayer_id),
          gross_income_bu_mil = sum(gross_income_grown, na.rm = TRUE) / 1e6,
          pitax_bu_mil = sum(pitax_bu_row, na.rm = TRUE) / 1e6
        )]
      ),
      use.names = TRUE,
      fill = TRUE
    )
    
    income_type_sim <- data.table::rbindlist(
      list(
        income_type_sim,
        sal_base_dt[, .(
          year = SimulationYear,
          codsur_cdc = "SAL",
          taxpayers_sim = data.table::uniqueN(taxpayer_id),
          gross_income_sim_mil = sum(gross_income_grown, na.rm = TRUE) / 1e6,
          pitax_sim_mil = sum(pitax_sim_row, na.rm = TRUE) / 1e6
        )]
      ),
      use.names = TRUE,
      fill = TRUE
    )
  }
  
  if (nrow(nonsal_base_dt) > 0L) {
    rate_bu_dt <- make_income_rate_table(
      params_dt = params_bu,
      codes_needed = unique(nonsal_base_dt$codsur_cdc),
      year = SimulationYear,
      context = "fast selected-year non-salary BU"
    )
    
    nonsal_base_dt[
      rate_bu_dt,
      income_tax_rate_bu := i.income_tax_rate,
      on = .(codsur_cdc)
    ]
    
    if (nonsal_base_dt[is.na(income_tax_rate_bu) & gross_income_grown > 0, .N] > 0L) {
      stop("Missing joined income_tax_rate_bu in fast selected-year BU income-type calculation.")
    }
    
    nonsal_base_dt[, pitax_bu_row := gross_income_grown * income_tax_rate_bu]
    
    income_type_bu <- data.table::rbindlist(
      list(
        income_type_bu,
        nonsal_base_dt[, .(
          year = SimulationYear,
          taxpayers_bu = data.table::uniqueN(taxpayer_id),
          gross_income_bu_mil = sum(gross_income_grown, na.rm = TRUE) / 1e6,
          pitax_bu_mil = sum(pitax_bu_row, na.rm = TRUE) / 1e6
        ), by = .(codsur_cdc)]
      ),
      use.names = TRUE,
      fill = TRUE
    )
    
    income_type_sim <- data.table::rbindlist(
      list(
        income_type_sim,
        nonsal_base_dt[, .(
          year = SimulationYear,
          taxpayers_sim = data.table::uniqueN(taxpayer_id),
          gross_income_sim_mil = sum(gross_income_grown, na.rm = TRUE) / 1e6,
          pitax_sim_mil = sum(pitax_sim_row, na.rm = TRUE) / 1e6
        ), by = .(codsur_cdc)]
      ),
      use.names = TRUE,
      fill = TRUE
    )
  }
  
  if (nrow(income_type_bu) == 0L) {
    income_type_bu <- data.table::data.table(
      year = integer(),
      codsur_cdc = character(),
      taxpayers_bu = numeric(),
      gross_income_bu_mil = numeric(),
      pitax_bu_mil = numeric()
    )
  }
  
  if (nrow(income_type_sim) == 0L) {
    income_type_sim <- data.table::data.table(
      year = integer(),
      codsur_cdc = character(),
      taxpayers_sim = numeric(),
      gross_income_sim_mil = numeric(),
      pitax_sim_mil = numeric()
    )
  }
  
  pit_income_type_year_table_final <- merge(
    income_type_bu,
    income_type_sim,
    by = c("year", "codsur_cdc"),
    all = TRUE
  )
  
  if (nrow(pit_income_type_year_table_final) > 0L) {
    pit_income_type_year_table_final[is.na(taxpayers_bu), taxpayers_bu := 0]
    pit_income_type_year_table_final[is.na(taxpayers_sim), taxpayers_sim := 0]
    pit_income_type_year_table_final[, taxpayers := pmax(taxpayers_bu, taxpayers_sim, na.rm = TRUE)]
    pit_income_type_year_table_final[!is.finite(taxpayers), taxpayers := NA_real_]
    
    value_cols <- c(
      "gross_income_bu_mil",
      "gross_income_sim_mil",
      "pitax_bu_mil",
      "pitax_sim_mil"
    )
    
    for (cc in value_cols) {
      if (!cc %in% names(pit_income_type_year_table_final)) {
        pit_income_type_year_table_final[, (cc) := 0.0]
      }
      pit_income_type_year_table_final[is.na(get(cc)), (cc) := 0.0]
    }
    
    pit_income_type_year_table_final[, fiscal_impact_mil := pitax_sim_mil - pitax_bu_mil]
    pit_income_type_year_table_final[, etr_bu_percent := data.table::fifelse(
      gross_income_bu_mil > 0,
      100 * pitax_bu_mil / gross_income_bu_mil,
      NA_real_
    )]
    pit_income_type_year_table_final[, etr_sim_percent := data.table::fifelse(
      gross_income_sim_mil > 0,
      100 * pitax_sim_mil / gross_income_sim_mil,
      NA_real_
    )]
    
    pit_income_type_year_table_final <- pit_income_type_year_table_final[
      ,
      .(
        year,
        codsur_cdc,
        taxpayers,
        gross_income_bu_mil,
        gross_income_sim_mil,
        pitax_bu_mil,
        pitax_sim_mil,
        fiscal_impact_mil,
        etr_bu_percent,
        etr_sim_percent
      )
    ]
    
    data.table::setorder(pit_income_type_year_table_final, year, codsur_cdc)
  }
  
  pit_nace_sector_table_final <- PIT_taxpayer_wide_dt[
    ,
    .(
      taxpayers = .N,
      gross_income_mil = sum(total_gross_income, na.rm = TRUE) / 1e6,
      pitax_bu_mil = sum(pitax_bu, na.rm = TRUE) / 1e6,
      pitax_sim_mil = sum(pitax_sim, na.rm = TRUE) / 1e6,
      fiscal_impact_mil = sum(pitax_sim - pitax_bu, na.rm = TRUE) / 1e6
    ),
    by = .(nace_2)
  ]
  
  pit_nace_sector_table_final[, year := SimulationYear]
  pit_nace_sector_table_final[, etr_bu_percent := data.table::fifelse(
    gross_income_mil > 0,
    100 * pitax_bu_mil / gross_income_mil,
    NA_real_
  )]
  pit_nace_sector_table_final[, etr_sim_percent := data.table::fifelse(
    gross_income_mil > 0,
    100 * pitax_sim_mil / gross_income_mil,
    NA_real_
  )]
  
  data.table::setcolorder(
    pit_nace_sector_table_final,
    c(
      "year",
      "nace_2",
      "taxpayers",
      "gross_income_mil",
      "pitax_bu_mil",
      "pitax_sim_mil",
      "fiscal_impact_mil",
      "etr_bu_percent",
      "etr_sim_percent"
    )
  )
  
  # Step7 OUTPUT OBJECTS ----
  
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
      centile_group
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
      centile_group
    )
  ]
  
  assign("PIT_taxpayer_wide_dt", PIT_taxpayer_wide_dt, envir = .GlobalEnv)
  assign("PIT_BU_taxpayer_dt", PIT_BU_taxpayer_dt, envir = .GlobalEnv)
  assign("PIT_SIM_taxpayer_dt", PIT_SIM_taxpayer_dt, envir = .GlobalEnv)
  assign("pit_income_type_year_table_final", pit_income_type_year_table_final, envir = .GlobalEnv)
  assign("pit_nace_sector_table_final", pit_nace_sector_table_final, envir = .GlobalEnv)
  
  taxcalculator_finished_at <- Sys.time()
  taxcalculator_elapsed_seconds <- as.numeric(
    difftime(taxcalculator_finished_at, TAXCALC_START_TIME, units = "secs")
  )
  
  assign("taxcalculator_finished_at", taxcalculator_finished_at, envir = .GlobalEnv)
  assign("taxcalculator_elapsed_seconds", taxcalculator_elapsed_seconds, envir = .GlobalEnv)
  
  message("============================================================")
  message("TaxCalculator_SIM_Fast finished. Run ID: ", SimulationRunID)
  message("Elapsed seconds: ", round(taxcalculator_elapsed_seconds, 2))
  message("Created PIT_taxpayer_wide_dt with ", format(nrow(PIT_taxpayer_wide_dt), big.mark = ","), " taxpayer rows.")
  message("============================================================")
  
})
