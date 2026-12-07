setwd(path1)

# 1. Import input files ----------------------------------------------------

growth_factors <- readr::read_csv("Data/PIT/ProcessedData/growth_factors.csv")
macro_indicators <- readxl::read_excel(
  "Data/PIT/ProcessedData/macro_indicators.xlsx"
)

# 2. Set paths and run settings -------------------------------------------

local({
  options(scipen = 999)
  data.table::setDTthreads(max(1L, parallel::detectCores(logical = TRUE) - 1L))
  
  INIT_PIT_VERSION <- "Version_Nov_2026_C"
  
  # CHANGE C: K8 inclusion rate used for the formula base (form Section K).
  K8_INCLUSION_RATE <- 0.50
  
  cache_tag <- Sys.getenv("PIT_CACHE_TAG", unset = "dev")
  cache_tag <- gsub("[^A-Za-z0-9_\\-]", "_", cache_tag)
  
  pit_long_data_path <- "Data/PIT/ProcessedData/PIT_27112026.rds"
  cet18_data_path <- "Data/PIT/ProcessedData/CET18_27112026.rds"
  # Older input files, if needed:
  # pit_long_data_path <- "Data/PIT/ProcessedData/PIT_26092026.rds"
  # cet18_data_path <- "Data/PIT/ProcessedData/CET18_26092026.rds"
  
  pit_parameters_path <- "Data/PIT/ProcessedData/pit_simulation_parameters.xlsx"
  growth_factors_path <- "Data/PIT/ProcessedData/growth_factors.csv"
  macro_indicators_path <- "Data/PIT/ProcessedData/macro_indicators.xlsx"
  taxcalculator_script <- "Scripts/PIT/TaxCalculator.R"
  fast_sim_script <- "Scripts/PIT/TaxCalculator_SIM_Fast.R"
  
  cache_dir <- file.path("Data", "PIT", "Cache")
  cache_output_path <- file.path(
    cache_dir,
    paste0("PIT_BU_cache_", cache_tag, ".RData")
  )
  
  required_paths <- c(
    pit_long_data_path,
    pit_parameters_path,
    growth_factors_path,
    macro_indicators_path,
    taxcalculator_script
  )
  missing_paths <- required_paths[!file.exists(required_paths)]
  
  if (length(missing_paths) > 0L) {
    stop(
      "Missing required file(s): ",
      paste(missing_paths, collapse = ", ")
    )
  }
  
  dir.create(dirname(cache_output_path), recursive = TRUE, showWarnings = FALSE)
  
  message("============================================================")
  message("InitPIT started: ", INIT_PIT_VERSION)
  message("Cache tag: ", cache_tag)
  message("Metadata cache output: ", cache_output_path)
  message("Growth factors source: ", growth_factors_path)
  message("Macro indicators source: ", macro_indicators_path)
  message("K8 inclusion rate: ", K8_INCLUSION_RATE)
  message("Start time: ", format(Sys.time(), "%Y-%m-%d %H:%M:%OS3"))
  message("============================================================")
  
  growth_factors_base <- data.table::as.data.table(
    data.table::copy(growth_factors)
  )
  macro_base <- data.table::as.data.table(
    data.table::copy(macro_indicators)
  )
  
  message(
    "Growth factors rows: ", nrow(growth_factors_base),
    "; columns: ", ncol(growth_factors_base)
  )
  message(
    "Macro indicators rows: ", nrow(macro_base),
    "; columns: ", ncol(macro_base)
  )
  
  # 3. Helper functions ----------------------------------------------------
  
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
    required_cols <- c(
      "Year", "Regime", "PolicyParameter", "Descriptions",
      "LongName", "Parameters", "Value"
    )
    missing_cols <- setdiff(required_cols, names(x))
    
    if (length(missing_cols) > 0L) {
      stop(
        "The PIT parameter Excel file must contain columns: ",
        paste(required_cols, collapse = ", "),
        ". Missing: ", paste(missing_cols, collapse = ", ")
      )
    }
    
    x <- data.table::as.data.table(x)
    x[, Year := as.integer(to_numeric_fast(Year))]
    x[, Value := to_numeric_fast(Value)]
    x[, Regime := as.character(Regime)]
    x[, PolicyParameter := as.character(PolicyParameter)]
    x[, Descriptions := as.character(Descriptions)]
    x[, LongName := as.character(LongName)]
    x[, Parameters := as.character(Parameters)]
    
    if ("AdditionalInfo" %in% names(x)) {
      x[, AdditionalInfo := as.character(AdditionalInfo)]
    }
    x[]
  }
  
  standardize_growth_factors <- function(growth_dt) {
    growth_dt <- data.table::as.data.table(data.table::copy(growth_dt))
    names(growth_dt) <- trimws(as.character(names(growth_dt)))
    
    year_idx <- which(tolower(names(growth_dt)) == "year")[1]
    if (is.na(year_idx)) stop("growth_factors.csv is missing required column: Year")
    names(growth_dt)[year_idx] <- "Year"
    
    scenario_idx <- which(tolower(names(growth_dt)) == "scenario")
    if (length(scenario_idx) > 0L) {
      names(growth_dt)[scenario_idx[1]] <- "Scenario"
    }
    
    id_cols <- intersect(c("Year", "Scenario"), names(growth_dt))
    code_cols <- setdiff(names(growth_dt), id_cols)
    if (length(code_cols) == 0L) {
      stop("growth_factors.csv has no income-code columns.")
    }
    
    normalized_code_cols <- normalize_code(code_cols)
    duplicated_codes <- normalized_code_cols[duplicated(normalized_code_cols)]
    if (length(duplicated_codes) > 0L) {
      stop(
        "Duplicate income-code columns after cleaning names: ",
        paste(unique(duplicated_codes), collapse = ", ")
      )
    }
    
    new_names <- names(growth_dt)
    new_names[match(code_cols, new_names)] <- normalized_code_cols
    names(growth_dt) <- new_names
    growth_dt[, Year := as.integer(to_numeric_fast(Year))]
    
    for (cc in normalized_code_cols) {
      growth_dt[, (cc) := to_numeric_fast(get(cc))]
    }
    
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
    if (is.na(year_idx)) {
      stop("macro_indicators.xlsx is missing required column: Year")
    }
    names(macro_dt)[year_idx] <- "Year"
    
    gdp_candidates <- c(
      "Nominal_GDP", "nominal_gdp", "NOMINAL_GDP", "GDP", "gdp",
      "NominalGDP", "nominalGDP"
    )
    gdp_idx <- which(tolower(names(macro_dt)) %in% tolower(gdp_candidates))[1]
    if (is.na(gdp_idx)) {
      stop(
        "macro_indicators.xlsx is missing a nominal GDP column. Expected one of: ",
        paste(gdp_candidates, collapse = ", ")
      )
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
    
    macro_dt <- macro_dt[
      !is.na(Year) & !is.na(Nominal_GDP),
      .(Year, Nominal_GDP, PIT)
    ]
    if (nrow(macro_dt) == 0L) {
      stop("macro_indicators.xlsx has no valid Year/Nominal_GDP rows after cleaning.")
    }
    
    if (any(duplicated(macro_dt$Year))) {
      stop(
        "macro_indicators.xlsx has duplicated Year values: ",
        paste(unique(macro_dt$Year[duplicated(macro_dt$Year)]), collapse = ", ")
      )
    }
    
    data.table::setkey(macro_dt, Year)
    macro_dt[]
  }
  
  # Exclude CAP_GAIN and NON_RES from IALS21 income-code lookup. These columns
  # are present in growth_factors.csv for CET18 scaling only; they are not
  # codsur_cdc codes in dt_base and must not be looked up as income codes.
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
      return(data.table::data.table(
        codsur_cdc = character(), growth_multiplier = numeric()
      ))
    }
    
    cet18_growth_cols <- c("CAP_GAIN", "NON_RES")
    codes_needed <- setdiff(codes_needed, cet18_growth_cols)
    available_codes <- sort(unique(growth_long_dt$codsur_cdc))
    missing_codes <- setdiff(codes_needed, available_codes)
    
    if (length(missing_codes) > 0L) {
      stop(
        "Growth factors are missing income-code column(s): ",
        paste(missing_codes, collapse = ", ")
      )
    }
    
    if (target_year < base_year) {
      return(data.table::data.table(
        codsur_cdc = codes_needed,
        growth_multiplier = rep(1.0, length(codes_needed))
      ))
    }
    
    required_years <- seq(from = base_year, to = target_year, by = 1L)
    available_years <- sort(unique(growth_long_dt$Year))
    missing_years <- setdiff(required_years, available_years)
    if (length(missing_years) > 0L) {
      stop(
        "growth_factors.csv is missing required year row(s): ",
        paste(missing_years, collapse = ", ")
      )
    }
    
    growth_window <- growth_long_dt[
      Year >= base_year & Year <= target_year & codsur_cdc %chin% codes_needed
    ]
    expected_n <- length(required_years)
    counts_dt <- growth_window[, .(n_years = .N), by = .(codsur_cdc)]
    short_codes <- counts_dt[n_years != expected_n, codsur_cdc]
    missing_count_codes <- setdiff(codes_needed, counts_dt$codsur_cdc)
    bad_codes <- unique(c(short_codes, missing_count_codes))
    
    if (length(bad_codes) > 0L) {
      stop(
        "Missing growth factor year values for income code(s): ",
        paste(bad_codes, collapse = ", "),
        " between base year ", base_year, " and target year ", target_year, "."
      )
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
      "aggregation_finished_at"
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
      "sumsc_p_cur_SAL", "sumsc_m_cur_SAL", "sumsc_sm_cur_SAL",
      "sumsc_n_cur_SAL", "sumsc_h_cur_SAL", "percentile", "decile"
    )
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
      stop(
        "Missing joined growth multiplier for income code(s): ",
        paste(missing_growth_after_join, collapse = ", ")
      )
    }
    
    DT[, gross_income_grown := gross_income * growth_multiplier]
    taxpayer_base_dt <- DT[
      ,
      .(
        total_gross_income = sum(gross_income_grown, na.rm = TRUE),
        wage_gross_income = sum(gross_income_grown[codsur_cdc == "SAL"], na.rm = TRUE),
        inv_gross_income = sum(gross_income_grown[codsur_cdc != "SAL"], na.rm = TRUE),
        bus_gross_income = 0.0,
        total_ssc = 0.0,
        total_per_exemption = 0.0,
        decile_group = suppressWarnings(as.integer(decile[which.max(!is.na(decile))])),
        centile_group = suppressWarnings(as.integer(percentile[which.max(!is.na(percentile))])),
        nace_2 = as.character(nace_2[which.max(!is.na(nace_2))]),
        location_cdc = as.character(location_cdc[which.max(!is.na(location_cdc))])
      ),
      by = .(cod_fiscal)
    ]
    
    taxpayer_base_dt[is.na(decile_group), decile_group := 1L]
    taxpayer_base_dt[is.na(centile_group), centile_group := 1L]
    taxpayer_base_dt[, decile_group := pmax(1L, pmin(10L, as.integer(decile_group)))]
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
        sumsc_p_cur_SAL = data.table::fifelse(is.na(sumsc_p_cur_SAL), 0.0, sumsc_p_cur_SAL),
        sumsc_m_cur_SAL = data.table::fifelse(is.na(sumsc_m_cur_SAL), 0.0, sumsc_m_cur_SAL),
        sumsc_sm_cur_SAL = data.table::fifelse(is.na(sumsc_sm_cur_SAL), 0.0, sumsc_sm_cur_SAL),
        sumsc_n_cur_SAL = data.table::fifelse(is.na(sumsc_n_cur_SAL), 0.0, sumsc_n_cur_SAL),
        sumsc_h_cur_SAL = data.table::fifelse(is.na(sumsc_h_cur_SAL), 0.0, sumsc_h_cur_SAL)
      )
    ]
    nonsal_base_dt <- DT[
      codsur_cdc != "SAL",
      .(taxpayer_id, codsur_cdc, gross_income_grown)
    ]
    
    list(
      taxpayer_base_dt = taxpayer_base_dt,
      sal_base_dt = sal_base_dt,
      nonsal_base_dt = nonsal_base_dt
    )
  }
  
  # 4. Load PIT data and Excel parameters -------------------------------
  
  message("Reading PIT microdata RDS: ", pit_long_data_path)
  dt_base <- data.table::as.data.table(readRDS(pit_long_data_path))
  
  pit_code_map <- c(
    "DIV" = "DIVA", "DIV A" = "DIVA", "DOBB" = "DOB",
    "DOBBA" = "DOB", "DON P" = "DONPF", "PLA" = "PL", "SALA" = "SAL"
  )
  
  if (!"codsur_cdc" %in% names(dt_base)) {
    stop("PIT microdata is missing required column: codsur_cdc")
  }
  dt_base[, codsur_cdc := toupper(trimws(as.character(codsur_cdc)))]
  
  codes_before_standardization <- dt_base[
    codsur_cdc %in% names(pit_code_map), .N, by = codsur_cdc
  ][order(codsur_cdc)]
  if (nrow(codes_before_standardization) > 0L) {
    message("PIT income-code aliases found before standardization:")
    print(codes_before_standardization)
  } else {
    message("No PIT income-code aliases from pit_code_map were found.")
  }
  
  dt_base[
    codsur_cdc %in% names(pit_code_map),
    codsur_cdc := unname(pit_code_map[codsur_cdc])
  ]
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
  if (length(parameter_years) == 0L) {
    stop("No valid years found in ", pit_parameters_path)
  }
  
  cache_years_env <- Sys.getenv("PIT_CACHE_YEARS", unset = "")
  if (nzchar(cache_years_env)) {
    years_to_cache <- as.integer(
      trimws(unlist(strsplit(cache_years_env, ",", fixed = TRUE)))
    )
    years_to_cache <- years_to_cache[
      !is.na(years_to_cache) & years_to_cache %in% parameter_years
    ]
    if (length(years_to_cache) == 0L) {
      stop(
        "PIT_CACHE_YEARS was set, but none of those years exist in the parameter table. ",
        "Available years: ", paste(parameter_years, collapse = ", ")
      )
    }
  } else {
    years_to_cache <- parameter_years
  }
  
  message("Base year: ", base_year)
  message("Years to cache: ", paste(years_to_cache, collapse = ", "))
  message("Number of PIT microdata rows: ", nrow(dt_base))
  message(
    "Number of unique PIT income codes after standardization: ",
    data.table::uniqueN(dt_base$codsur_cdc)
  )
  
  # 5. Load CET18, calibrate, and correct decile/centile groups ----------
  
  message("============================================================")
  message("Section 5 - CET18 calibration and decile correction")
  message("============================================================")
  
  # Step 5.1 Load CET18 from RDS
  if (exists("cet18_dt", envir = .GlobalEnv)) {
    message("Step 5.1 - Using cet18_dt already in .GlobalEnv")
    cet18_dt <- data.table::as.data.table(get("cet18_dt", envir = .GlobalEnv))
  } else if (file.exists(cet18_data_path)) {
    message("Step 5.1 - Loading CET18 from: ", cet18_data_path)
    cet18_dt <- data.table::as.data.table(readRDS(cet18_data_path))
  } else {
    stop(
      "Step 5.1 ERROR - CET18 RDS not found at: ", cet18_data_path,
      "\nCheck cet18_data_path in Section 2."
    )
  }
  
  # Convert IDNP to character before joining.
  cet18_dt[["IDNP codificat"]] <- as.character(
    as.numeric(cet18_dt[["IDNP codificat"]])
  )
  message("Step 5.1 OK - CET18 rows: ", format(nrow(cet18_dt), big.mark = ","))
  
  # Step 5.2 Coerce numeric variables
  num_vars_cet18 <- c(
    "c1c3_cur", "c1c4_cur", "c2c3_cur", "c2c4_cur",
    "c311c3_cur", "c311c4_cur", "c31c3_cur", "c31c4_cur",
    "c321c3_cur", "c321c4_cur", "c322c3_cur", "c322c4_cur",
    "c32c3_cur", "c32c4_cur", "c3c3_cur", "c3c4_cur",
    "c4c3_cur", "c4c4_cur", "c5c3_cur", "c5c4_cur",
    "d1_cur", "d2_cur", "d3_cur", "d4_cur", "d5_cur", "d6_cur",
    "d7_cur", "de_cur", "e1_cur", "e2_cur", "e3",
    "f1_cur", "f2_cur", "f3_cur", "f4_cur", "f5_cur", "f6_cur",
    "f7_cur", "f8_cur", "f9_cur",
    "h1c3_cur", "h1c4_cur", "h2c3_cur", "h2c4_cur",
    "h3c3_cur", "h3c4_cur", "h4c3_cur", "h4c4_cur",
    "h5c3_cur", "h5c4_cur", "h6c3_cur", "h6c4_cur",
    "h7c3_cur", "h7c4_cur", "h8c3_cur", "h8c4_cur",
    "j1_cur", "j2_cur", "j3_cur", "j4_cur", "j5_cur",
    "k3tot_cur", "k5tot_cur", "k6tot_cur", "k7tot_cur", "k8_cur"
  )
  
  vars_present_cet18 <- intersect(num_vars_cet18, names(cet18_dt))
  vars_missing_cet18 <- setdiff(num_vars_cet18, names(cet18_dt))
  if (length(vars_missing_cet18) > 0L) {
    message(
      "Step 5.2 WARNING - fields not found, set to 0: ",
      paste(vars_missing_cet18, collapse = ", ")
    )
    for (vv in vars_missing_cet18) cet18_dt[, (vv) := 0.0]
  }
  
  cet18_dt <- cet18_dt |>
    dplyr::mutate(dplyr::across(
      dplyr::all_of(vars_present_cet18),
      ~ suppressWarnings(as.numeric(replace(as.character(.), is.na(.), "0")))
    )) |>
    data.table::as.data.table()
  
  pit_rate_cet18 <- 0.12
  message("Step 5.2 OK - ", length(vars_present_cet18), " numeric fields coerced")
  
  # Step 5.3 Compute formula baselines
  s <- function(x) round(sum(x, na.rm = TRUE) / 1e6, 2)
  
  # CHANGE C: K8 base uses the inclusion rate constant.
  #cet18_dt[, k8_base := pmax(k6tot_cur - k7tot_cur, 0) * K8_INCLUSION_RATE]
  cet18_dt[, k8_base := pmax(k6tot_cur - k7tot_cur, 0) * K8_INCLUSION_RATE *
             (1L - as.integer((h7c3_cur + h8c3_cur) > 0)) *
             as.integer(!is.na(k8_cur) & k8_cur > 0)]
  
  
  # CHANGE C: non-resident flag. Non-residents report capital gains in H3 and
  # are taxed through J1 at 12%, so they are excluded from the K8 base.
  # Proxy: any H7 col3 or H8 col3 income declared.
  cet18_dt[, is_nonres_cet18 := as.integer((h7c3_cur + h8c3_cur) > 0)]
  #cet18_dt[, k8_base_res := k8_base * (1 - is_nonres_cet18)]
  cet18_dt[, k8_base_res := k8_base]
  
  
  message(
    "Step 5.3 - non-residents flagged: ",
    format(cet18_dt[is_nonres_cet18 == 1L, .N], big.mark = ","),
    " rows | K8 base excluded (MDL mln): ",
    round(
      cet18_dt[
        is_nonres_cet18 == 1L,
        sum(
          pmax(k6tot_cur - k7tot_cur, 0) * K8_INCLUSION_RATE,
          na.rm = TRUE
        )
      ] / 1e6, 2
    )
  )
    
    
    cet18_dt[, c31c3_base := c311c3_cur]
    cet18_dt[, c32c3_base := c321c3_cur + c322c3_cur]
    cet18_dt[, c3c3_base := c31c3_base + c32c3_base]
    cet18_dt[, c31c4_base := c311c4_cur]
    cet18_dt[, c32c4_base := c321c4_cur + c322c4_cur]
    cet18_dt[, c3c4_base := c31c4_base + c32c4_base]
    cet18_dt[, c5c3_base := c1c3_cur + c2c3_cur + c3c3_base + c4c3_cur]
    cet18_dt[, c5c4_base := c1c4_cur + c2c4_cur + c3c4_base + c4c4_cur]
    cet18_dt[, d_personal_base := dplyr::if_else(d2_cur > 0, d2_cur, d1_cur)]
    cet18_dt[, d_spouse_base := dplyr::if_else(d4_cur > 0, d4_cur, d3_cur)]
    cet18_dt[, d7_base := d_personal_base + d_spouse_base + d5_cur + d6_cur]
    cet18_dt[, e4_base := e1_cur + e2_cur + e3]
    cet18_dt[, de_base := d7_base + e4_base]
    cet18_dt[, f1_base := pmax(c5c3_base - de_base, 0)]
    cet18_dt[, f3_base := pmax(f2_cur - f1_base, 0)]
    cet18_dt[, f4_base := f1_base + f3_base]
    cet18_dt[, f5_base := f4_base * pit_rate_cet18]
    cet18_dt[, f6_base := f5_base - c5c4_base]
    cet18_dt[, f8_base := pmax(f6_base - f7_cur, 0)]
    cet18_dt[, f9_base := pmax(f7_cur - f6_base, 0)]
    cet18_dt[, h7c3_base := h1c3_cur + h2c3_cur + h3c3_cur + h4c3_cur + h5c3_cur + h6c3_cur]
    cet18_dt[, h7c4_base := h1c4_cur + h2c4_cur + h3c4_cur + h4c4_cur + h5c4_cur + h6c4_cur]
    cet18_dt[, j1_base := h7c3_base * pit_rate_cet18]
    cet18_dt[, j2_base := j1_base - h7c4_base]
    cet18_dt[, j4_base := pmax(j2_base - j3_cur, 0)]
    cet18_dt[, j5_base := pmax(j3_cur - j2_base, 0)]
    
    message("Step 5.3 OK - formula baselines computed")
    message("  k8_cur   (MDL mln): ", s(cet18_dt$k8_cur))
    message("  k8_base  (MDL mln): ", s(cet18_dt$k8_base))
    message("  k8_base_res (MDL mln): ", s(cet18_dt$k8_base_res))
    message("  f8_cur   (MDL mln): ", s(cet18_dt$f8_cur))
    message("  j4_cur   (MDL mln): ", s(cet18_dt$j4_cur))
    message("  c5c3_cur (MDL mln): ", s(cet18_dt$c5c3_cur))
    
    # Step 5.4 Build and print calibration table
    make_calib_row <- function(label, formula_val, declared_val) {
      diff_mln <- round(formula_val - declared_val, 2)
      diff_pct <- ifelse(
        is.na(declared_val) | declared_val == 0,
        NA_real_,
        round((formula_val - declared_val) / abs(declared_val) * 100, 2)
      )
      tibble::tibble(
        Category = label,
        Formula_baseline_mln = round(formula_val, 2),
        Original_declared_mln = round(declared_val, 2),
        Diff_mln = diff_mln,
        Diff_pct = diff_pct,
        Status = dplyr::case_when(
          is.na(diff_pct) ~ "-",
          abs(diff_pct) < 1 ~ "OK",
          abs(diff_pct) < 5 ~ "MINOR GAP",
          TRUE ~ "PROBLEM"
        )
      )
    }
    
    hdr_c <- function(label) tibble::tibble(
      Category = label,
      Formula_baseline_mln = NA_real_,
      Original_declared_mln = NA_real_,
      Diff_mln = NA_real_,
      Diff_pct = NA_real_,
      Status = NA_character_
    )
    
    calib_table <- dplyr::bind_rows(
      hdr_c("===== SECTION K ====="),
      make_calib_row("K8 base (K6-K7) x incl. rate vs declared K8", s(cet18_dt$k8_base), s(cet18_dt$k8_cur)),
      #make_calib_row("K8 base residents only vs declared C2 col3", s(cet18_dt$k8_base_res), s(cet18_dt$c2c3_cur)),
      make_calib_row("K8 base residents only vs declared K8 (residents)", s(cet18_dt$k8_base_res), s(cet18_dt$k8_cur * (1L - cet18_dt$is_nonres_cet18))),
      hdr_c("===== SECTION C - RESIDENTS ====="),
      make_calib_row("C1 col3 - Salary", s(cet18_dt$c1c3_cur), s(cet18_dt$c1c3_cur)),
      make_calib_row("C2 col3 - Capital gain", s(cet18_dt$c2c3_cur), s(cet18_dt$c2c3_cur)),
      make_calib_row("C3.1.1 col3 - Dividends", s(cet18_dt$c311c3_cur), s(cet18_dt$c311c3_cur)),
      make_calib_row("C3.1 col3 = C3.1.1", s(cet18_dt$c31c3_base), s(cet18_dt$c31c3_cur)),
      make_calib_row("C3.2.1 col3 - Interest", s(cet18_dt$c321c3_cur), s(cet18_dt$c321c3_cur)),
      make_calib_row("C3.2.2 col3 - Royalty", s(cet18_dt$c322c3_cur), s(cet18_dt$c322c3_cur)),
      make_calib_row("C3.2 col3 = C3.2.1+C3.2.2", s(cet18_dt$c32c3_base), s(cet18_dt$c32c3_cur)),
      make_calib_row("C3 col3 = C3.1+C3.2", s(cet18_dt$c3c3_base), s(cet18_dt$c3c3_cur)),
      make_calib_row("C4 col3 - Other income", s(cet18_dt$c4c3_cur), s(cet18_dt$c4c3_cur)),
      make_calib_row("C5 col3 = C1+C2+C3+C4 TOTAL GROSS", s(cet18_dt$c5c3_base), s(cet18_dt$c5c3_cur)),
      make_calib_row("C5 col4 = C1w+C2w+C3w+C4w TOTAL WITHHELD", s(cet18_dt$c5c4_base), s(cet18_dt$c5c4_cur)),
      hdr_c("===== SECTION D ====="),
      make_calib_row("D1 - Standard personal exemption", s(cet18_dt$d1_cur), s(cet18_dt$d1_cur)),
      make_calib_row("D2 - Increased personal exemption", s(cet18_dt$d2_cur), s(cet18_dt$d2_cur)),
      make_calib_row("D3 - Standard spouse exemption", s(cet18_dt$d3_cur), s(cet18_dt$d3_cur)),
      make_calib_row("D4 - Increased spouse exemption", s(cet18_dt$d4_cur), s(cet18_dt$d4_cur)),
      make_calib_row("D5 - Dependents", s(cet18_dt$d5_cur), s(cet18_dt$d5_cur)),
      make_calib_row("D6 - Disabled dependents", s(cet18_dt$d6_cur), s(cet18_dt$d6_cur)),
      make_calib_row("D7 = (D1orD2)+(D3orD4)+D5+D6 TOTAL EXEMPTIONS", s(cet18_dt$d7_base), s(cet18_dt$d7_cur)),
      hdr_c("===== SECTION E ====="),
      make_calib_row("E1 - Health insurance premiums", s(cet18_dt$e1_cur), s(cet18_dt$e1_cur)),
      make_calib_row("E2 - Social security contributions", s(cet18_dt$e2_cur), s(cet18_dt$e2_cur)),
      make_calib_row("E3 - Other deductions (external source)", s(cet18_dt$e3), s(cet18_dt$e3)),
      make_calib_row("E4 = E1+E2+E3 TOTAL DEDUCTIONS", s(cet18_dt$e4_base), s(cet18_dt$e1_cur + cet18_dt$e2_cur + cet18_dt$e3)),
      hdr_c("===== FROM/DE ====="),
      make_calib_row("DE = D7+E4", s(cet18_dt$de_base), s(cet18_dt$de_cur)),
      hdr_c("===== SECTION F ====="),
      make_calib_row("F1 = max(C5-DE, 0)", s(cet18_dt$f1_base), s(cet18_dt$f1_cur)),
      make_calib_row("F2 - Donations (declared)", s(cet18_dt$f2_cur), s(cet18_dt$f2_cur)),
      make_calib_row("F3 = max(F2-F1, 0)", s(cet18_dt$f3_base), s(cet18_dt$f3_cur)),
      make_calib_row("F4 = F1+F3 FINAL TAXABLE INCOME", s(cet18_dt$f4_base), s(cet18_dt$f4_cur)),
      make_calib_row("F5 = F4 x 12% GROSS PIT", s(cet18_dt$f5_base), s(cet18_dt$f5_cur)),
      make_calib_row("F6 = F5-C5col4", s(cet18_dt$f6_base), s(cet18_dt$f6_cur)),
      make_calib_row("F7 - Self-paid (declared)", s(cet18_dt$f7_cur), s(cet18_dt$f7_cur)),
      make_calib_row("F8 = max(F6-F7, 0) TAX PAYABLE", s(cet18_dt$f8_base), s(cet18_dt$f8_cur)),
      make_calib_row("F9 = max(F7-F6, 0) OVERPAID", s(cet18_dt$f9_base), s(cet18_dt$f9_cur)),
      hdr_c("===== SECTION H - NON-RESIDENTS ====="),
      make_calib_row("H1 col3 - Salary", s(cet18_dt$h1c3_cur), s(cet18_dt$h1c3_cur)),
      make_calib_row("H2 col3 - Lease/rent", s(cet18_dt$h2c3_cur), s(cet18_dt$h2c3_cur)),
      make_calib_row("H3 col3 - Capital gain", s(cet18_dt$h3c3_cur), s(cet18_dt$h3c3_cur)),
      make_calib_row("H4 col3 - Interest", s(cet18_dt$h4c3_cur), s(cet18_dt$h4c3_cur)),
      make_calib_row("H5 col3 - Royalty", s(cet18_dt$h5c3_cur), s(cet18_dt$h5c3_cur)),
      make_calib_row("H6 col3 - Other", s(cet18_dt$h6c3_cur), s(cet18_dt$h6c3_cur)),
      make_calib_row("H7 col3 = H1+H2+H3+H4+H5+H6 (H8 SEPARATE)", s(cet18_dt$h7c3_base), s(cet18_dt$h7c3_cur)),
      make_calib_row("H7 col4 - Withheld", s(cet18_dt$h7c4_base), s(cet18_dt$h7c4_cur)),
      make_calib_row("H8 col3 - Dividends (SEPARATE from H7)", s(cet18_dt$h8c3_cur), s(cet18_dt$h8c3_cur)),
      hdr_c("===== SECTION J ====="),
      make_calib_row("J1 = H7 x 12% GROSS TAX Art.91", s(cet18_dt$j1_base), s(cet18_dt$j1_cur)),
      make_calib_row("J2 = J1-H7col4", s(cet18_dt$j2_base), s(cet18_dt$j2_cur)),
      make_calib_row("J3 - Self-paid (declared)", s(cet18_dt$j3_cur), s(cet18_dt$j3_cur)),
      make_calib_row("J4 = max(J2-J3, 0) TAX PAYABLE", s(cet18_dt$j4_base), s(cet18_dt$j4_cur)),
      make_calib_row("J5 = max(J3-J2, 0) OVERPAID", s(cet18_dt$j5_base), s(cet18_dt$j5_cur)),
      hdr_c("===== GRAND TOTAL PIT (CET18 only) ====="),
      make_calib_row(
        "Total withheld (C5col4 + H7col4)",
        s(cet18_dt$c5c4_base) + s(cet18_dt$h7c4_base),
        s(cet18_dt$c5c4_cur) + s(cet18_dt$h7c4_cur)
      ),
      make_calib_row(
        "Total payable (F8 + J4)",
        s(cet18_dt$f8_base) + s(cet18_dt$j4_base),
        s(cet18_dt$f8_cur) + s(cet18_dt$j4_cur)
      ),
      make_calib_row(
        "TOTAL PIT CET18 = withheld + payable",
        s(cet18_dt$c5c4_base) + s(cet18_dt$h7c4_base) + s(cet18_dt$f8_base) + s(cet18_dt$j4_base),
        s(cet18_dt$c5c4_cur) + s(cet18_dt$h7c4_cur) + s(cet18_dt$f8_cur) + s(cet18_dt$j4_cur)
      )
    )
    
    message("\n============================================================")
    message("Step 5.4 - CET18 CALIBRATION CHECK")
    message("Formula_baseline vs Original_declared")
    message("Status: OK = <1% | MINOR GAP = 1-5% | PROBLEM = >5%")
    message("============================================================\n")
    print(calib_table, n = Inf)
    
    calib_summary <- calib_table |>
      dplyr::filter(!is.na(Status) & Status != "-") |>
      dplyr::count(Status)
    message("\n=== CALIBRATION SUMMARY ===")
    print(calib_summary)
    
    n_problems <- sum(calib_summary$n[calib_summary$Status == "PROBLEM"], na.rm = TRUE)
    if (n_problems > 0L) {
      message("WARNING: ", n_problems, " PROBLEM(s) detected.")
    } else {
      message("Step 5.4 OK - calibration within acceptable tolerance.")
    }
    
    # Step 5.5 Aggregate IALS21 gross income per taxpayer
    # Whole IALS21 file, all income codes. Taxpayers identified by tinsal_cds.
    message("Step 5.5 - Aggregating IALS21 gross income per taxpayer...")
    ials_gross_dt <- dt_base[
      , .(ials_gross = sum(gross_income, na.rm = TRUE)),
      by = .(tinsal_cds)
    ]
    ials_gross_dt[, tinsal_cds := as.character(tinsal_cds)]
    ials_gross_dt[, in_ials := TRUE]
    message(
      "Step 5.5 OK - IALS21 unique taxpayers: ",
      format(nrow(ials_gross_dt), big.mark = ",")
    )
    
    # Step 5.6 Aggregate CET18 to one row per IDNP
    # Several CET18 rows can share one IDNP. Summing per IDNP ensures each person
    # appears once in the ranking base.
    #   k8  = K8 base, residents only (CHANGE C: was declared k8_cur).
    #   c5c3 = declared gross income (C5 col 3). Added ONLY for IDNPs with no IALS21
    #          record, because for matched IDNPs it duplicates IALS21 income.
    message("Step 5.6 - Aggregating CET18 to one row per IDNP...")
    cet18_person_dt <- cet18_dt[
      , .(
        k8 = sum(k8_base_res, na.rm = TRUE),
        c5c3 = sum(c5c3_cur, na.rm = TRUE)
      ),
      by = .(tinsal_cds = as.character(`IDNP codificat`))
    ]
    message(
      "Step 5.6 OK - CET18 unique IDNPs: ",
      format(nrow(cet18_person_dt), big.mark = ",")
    )
    
    # Step 5.7 Build combined ranking base and recompute decile and centile
    # Population = all IALS21 taxpayers + CET18 IDNPs not found in IALS21.
    # Ranking income:
    #   IALS21 taxpayer:     ials_gross + k8_base_res
    #   CET18-only taxpayer: k8_base_res + c5c3
    message("Step 5.7 - Building combined ranking base and recomputing decile and centile...")
    rank_dt <- merge(
      ials_gross_dt, cet18_person_dt,
      by = "tinsal_cds", all = TRUE
    )
    rank_dt[is.na(in_ials), in_ials := FALSE]
    rank_dt[is.na(ials_gross), ials_gross := 0.0]
    rank_dt[is.na(k8), k8 := 0.0]
    rank_dt[is.na(c5c3), c5c3 := 0.0]
    rank_dt[, total_gross_merged := ials_gross + k8 + data.table::fifelse(in_ials, 0.0, c5c3)]
    
    rank_dt[, decile_merged := as.integer(dplyr::ntile(total_gross_merged, 10L))]
    rank_dt[, centile_merged := as.integer(dplyr::ntile(total_gross_merged, 100L))]
    
    n_cet_only <- rank_dt[in_ials == FALSE, .N]
    message(
      "Step 5.7 OK - ranked taxpayers: ", format(nrow(rank_dt), big.mark = ","),
      " | IALS21: ", format(rank_dt[in_ials == TRUE, .N], big.mark = ","),
      " | CET18-only: ", format(n_cet_only, big.mark = ",")
    )
    message(
      "          CET18-only K8 base residents (MDL mln): ",
      round(rank_dt[in_ials == FALSE, sum(k8)] / 1e6, 2),
      " | declared gross C5 col 3 (MDL mln): ",
      round(rank_dt[in_ials == FALSE, sum(c5c3)] / 1e6, 2)
    )
    message(
      "          IALS21 taxpayers with K8 base added: ",
      format(rank_dt[in_ials == TRUE & k8 > 0, .N], big.mark = ","),
      " | K8 base added (MDL mln): ",
      round(rank_dt[in_ials == TRUE, sum(k8)] / 1e6, 2)
    )
    
    decile_lookup_dt <- rank_dt[
      , .(
        tinsal_cds,
        in_ials,
        decile_new = decile_merged,
        centile_new = centile_merged
      )
    ]
    
    # Step 5.8 Replace decile and percentile in dt_base (IALS21 taxpayers only)
    # CET18-only taxpayers have no dt_base rows, so their groups are kept in
    # cet18_only_rank (Step 5.9) and are not written here.
    message("Step 5.8 - Replacing decile and percentile in dt_base for IALS21 taxpayers...")
    data.table::setkey(decile_lookup_dt, tinsal_cds)
    dt_base[, tinsal_cds := as.character(tinsal_cds)]
    data.table::setkey(dt_base, tinsal_cds)
    dt_base[decile_lookup_dt, `:=`(decile = i.decile_new, percentile = i.centile_new)]
    
    decile_check <- dt_base[!is.na(decile), .(
      n_rows = .N,
      taxpayers = data.table::uniqueN(tinsal_cds)
    ), by = .(decile)][order(decile)]
    message("Step 5.8 OK - decile distribution after correction (IALS21 rows):")
    print(decile_check)
    
    # Step 5.9 Build cet18_slim and CET18-only ranking table
    message("Step 5.9 - Building cet18_slim and cet18_only_rank...")
    slim_cols <- c(
      "IDNP codificat", "k6tot_cur", "k7tot_cur", "k8_cur", "k8_base", "k8_base_res",
      "is_nonres_cet18",
      "c1c3_cur", "c1c4_cur", "c2c3_cur", "c2c4_cur",
      "c311c3_cur", "c311c4_cur", "c31c3_cur", "c31c4_cur",
      "c321c3_cur", "c321c4_cur", "c322c3_cur", "c322c4_cur",
      "c32c3_cur", "c32c4_cur", "c3c3_cur", "c3c4_cur",
      "c4c3_cur", "c4c4_cur", "c5c3_cur", "c5c4_cur", "c5c3_base", "c5c4_base",
      "d1_cur", "d2_cur", "d3_cur", "d4_cur", "d5_cur", "d6_cur", "d7_cur", "de_cur",
      "d_personal_base", "d_spouse_base", "d7_base",
      "e1_cur", "e2_cur", "e3", "e4_base", "de_base",
      "f1_cur", "f2_cur", "f3_cur", "f4_cur", "f5_cur", "f6_cur", "f7_cur", "f8_cur", "f9_cur",
      "f1_base", "f3_base", "f4_base", "f5_base", "f6_base", "f8_base", "f9_base",
      "h1c3_cur", "h1c4_cur", "h2c3_cur", "h2c4_cur",
      "h3c3_cur", "h3c4_cur", "h4c3_cur", "h4c4_cur",
      "h5c3_cur", "h5c4_cur", "h6c3_cur", "h6c4_cur",
      "h7c3_cur", "h7c4_cur", "h8c3_cur", "h8c4_cur", "h7c3_base", "h7c4_base",
      "j1_cur", "j2_cur", "j3_cur", "j4_cur", "j5_cur",
      "j1_base", "j2_base", "j4_base", "j5_base"
    )
    slim_cols_present <- intersect(slim_cols, names(cet18_dt))
    cet18_slim <- cet18_dt[, ..slim_cols_present]
    message(
      "Step 5.9 OK - cet18_slim rows: ", format(nrow(cet18_slim), big.mark = ","),
      " | columns: ", ncol(cet18_slim)
    )
    
    cet18_only_rank <- rank_dt[
      in_ials == FALSE,
      .(
        tinsal_cds,
        k8,
        c5c3,
        total_gross_merged,
        decile = decile_merged,
        centile = centile_merged
      )
    ]
    message(
      "Step 5.9 OK - cet18_only_rank rows: ", format(nrow(cet18_only_rank), big.mark = ","),
      " | deciles: ", paste(sort(unique(cet18_only_rank$decile)), collapse = ", ")
    )
    
    rm(
      cet18_dt, cet18_person_dt, rank_dt, decile_lookup_dt,
      decile_check, ials_gross_dt
    )
    gc(FALSE)
    message("============================================================")
    message("Section 5 complete - CET18 calibration and decile correction done")
    message("============================================================")
    
    # 6. Run BU and create fast-year caches -------------------------------
    
    fast_year_files <- list()
    year_metadata <- list()
    pit_by_year_table <- data.table::data.table()
    initial_total_start <- Sys.time()
    
    for (yy in years_to_cache) {
      yy <- as.integer(yy)
      message("Creating TRUE FAST cache for year: ", yy)
      clean_pit_runtime_objects()
      
      run_id <- paste0(
        "INIT_BU_", yy, "_",
        format(Sys.time(), "%Y%m%d_%H%M%OS3"), "_",
        sample.int(1000000000L, 1L)
      )
      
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
      
      wide_dt <- data.table::as.data.table(
        data.table::copy(get("PIT_taxpayer_wide_dt", envir = .GlobalEnv))
      )
      total_pit_bu_lcu <- wide_dt[, sum(pitax_bu, na.rm = TRUE)]
      nominal_gdp_lcu <- macro_base[Year == yy, Nominal_GDP][1]
      official_pit_lcu <- macro_base[Year == yy, PIT][1]
      
      if (is.na(nominal_gdp_lcu) || nominal_gdp_lcu == 0) {
        stop(
          "macro_indicators.xlsx has missing or zero Nominal_GDP for year ", yy,
          ". Cannot calculate PIT as share of GDP."
        )
      }
      
      # CHANGE D: total_pit_bu_lcu is in LCU, Nominal_GDP is in MDL mln.
      # Convert PIT to MDL mln (divide by 1e6) before dividing by GDP, so the
      # share is in percent of GDP.
      pit_share_gdp_pct <- (total_pit_bu_lcu / 1e6) / nominal_gdp_lcu * 100
      official_pit_share_gdp_pct <- if (
        length(official_pit_lcu) > 0L && !is.na(official_pit_lcu)
      ) {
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
      
      # CHANGE E: cod_fiscal added to bu_wide_dt so the SIM_ONLY injection path
      # (TaxCalculator.R) finds the column it requires.
      bu_wide_dt <- wide_dt[
        !is.na(taxpayer_id),
        .(taxpayer_id, cod_fiscal, wages_pit_bu, investment_pit_bu, business_pit_bu, pitax_bu)
      ]
      
      PIT_FAST_YEAR <- list(
        cache_version = INIT_PIT_VERSION,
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
      
      fast_year_path <- file.path(
        "Data", "PIT", "Cache",
        paste0("PIT_FAST_", cache_tag, "_", yy, ".RData")
      )
      
      compress_mode <- Sys.getenv("PIT_FAST_COMPRESS", unset = "FALSE")
      compress_arg <- if (toupper(compress_mode) %in% c("FALSE", "NO", "0")) {
        FALSE
      } else {
        compress_mode
      }
      
      save(
        PIT_FAST_YEAR, MACRO_FISCAL_INDICATORS, growth_factors,
        file = fast_year_path, compress = compress_arg
      )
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
      
      message(
        "Finished TRUE FAST cache for ", yy,
        ". Tax seconds: ", round(as.numeric(tax_time[["elapsed"]]), 2),
        "; prep seconds: ", round(as.numeric(prep_time[["elapsed"]]), 2),
        "; file MB: ", round(file_size_mb, 1)
      )
    }
    
    # 7. Show total PIT and PIT as a share of GDP -------------------------
    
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
    message("BU PIT by year and PIT as share of GDP")
    print(pit_by_year_table_display)
    message("============================================================")
    
    assign("initial_pit_by_year_table", data.table::copy(pit_by_year_table), envir = .GlobalEnv)
    
    # 8. Save metadata cache ----------------------------------------------
    
    clean_pit_runtime_objects()
    MACRO_FISCAL_INDICATORS <- data.table::copy(macro_base)
    growth_factors <- data.table::copy(growth_factors_base)
    
    # growth_factors is retained in PIT_CACHE because Calc-AggregationOfData.R
    # uses it to calculate the CAP_GAIN cumulative growth ratio.
    PIT_CACHE <- list(
      cache_version = INIT_PIT_VERSION,
      cache_tag = cache_tag,
      created_at = Sys.time(),
      growth_factors = data.table::copy(growth_factors_base),
      total_elapsed_seconds = as.numeric(
        difftime(Sys.time(), initial_total_start, units = "secs")
      ),
      base_year = base_year,
      paths = list(
        pit_long_data_path = pit_long_data_path,
        cet18_data_path = cet18_data_path,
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
      year_metadata = year_metadata,
      k8_inclusion_rate = K8_INCLUSION_RATE,
      cet18_slim = cet18_slim,
      cet18_only_rank = cet18_only_rank,
      cet18_calibration = calib_table,
      cet18_path = cet18_data_path,
      cet18_rows = nrow(cet18_slim),
      cet18_n_problems = n_problems,
      cet18_prepared_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    )
    
    PIT_INITIAL_CACHE <- PIT_CACHE
    save(
      PIT_CACHE,
      PIT_INITIAL_CACHE,
      MACRO_FISCAL_INDICATORS,
      growth_factors,
      file = cache_output_path,
      compress = "gzip"
    )
    
    assign("PIT_CACHE", PIT_CACHE, envir = .GlobalEnv)
    assign("PIT_INITIAL_CACHE", PIT_INITIAL_CACHE, envir = .GlobalEnv)
    assign("MACRO_FISCAL_INDICATORS", MACRO_FISCAL_INDICATORS, envir = .GlobalEnv)
    assign("growth_factors", growth_factors, envir = .GlobalEnv)
    
    cache_size_mb <- file.info(cache_output_path)$size / 1024^2
    message("============================================================")
    message("InitPIT finished")
    message("Saved metadata cache: ", normalizePath(cache_output_path, mustWork = FALSE))
    message("Metadata cache size MB: ", round(cache_size_mb, 1))
    message("CET18 slim rows in PIT_CACHE: ", format(nrow(PIT_CACHE$cet18_slim), big.mark = ","))
    message("CET18-only ranked taxpayers in PIT_CACHE: ", format(nrow(PIT_CACHE$cet18_only_rank), big.mark = ","))
    message("CET18 calibration problems: ", PIT_CACHE$cet18_n_problems)
    message("Fast year files:")
    for (yy in names(fast_year_files)) {
      message("  ", yy, ": ", normalizePath(fast_year_files[[yy]], mustWork = FALSE))
    }
    message("Cache years: ", paste(years_to_cache, collapse = ", "))
    message("Total seconds: ", round(PIT_CACHE$total_elapsed_seconds, 2))
    message("============================================================")
    
    invisible(PIT_CACHE)
})
  
  
  
  
  