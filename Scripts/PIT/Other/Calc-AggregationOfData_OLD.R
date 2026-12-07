# Calc-AggregationOfData.R -----------------------------------------------
# Active production file generated from Calc-AggregationOfData_Long_v1.R.
# Aggregation for the long-format PIT model. No weights.
# Consumes PIT_taxpayer_wide_dt from TaxCalculator_Long_v1.R and preserves the
# final object names used by Shiny and chart scripts.

local({
  
  suppressPackageStartupMessages({
    library(data.table)
  })
  
  `%||%` <- function(x, y) if (is.null(x) || length(x) == 0L || is.na(x[1])) y else x
  
  options(scipen = 999)
  # Step 0 Safety loader â reload PIT_FAST_YEAR if missing ----
  if (!exists("PIT_FAST_YEAR", envir = .GlobalEnv)) {
    sim_yr_safe <- as.character(
      tryCatch(get("SimulationYear", envir = .GlobalEnv), error = function(e) 2027L)
    )
    load(PIT_CACHE$fast_year_files[[sim_yr_safe]])
    message("Safety loader: PIT_FAST_YEAR reloaded for year ", sim_yr_safe)
  }
  if (!exists("PIT_taxpayer_wide_dt", envir = .GlobalEnv)) {
    stop("PIT_taxpayer_wide_dt missing â simulation did not complete. Re-run simulation.")
  }
  
  setDTthreads(max(1L, parallel::detectCores(logical = TRUE) - 1L))
  
  AGGREGATION_START_TIME <- Sys.time()
  # Always regenerate SimulationRunID so Shiny reactives fire on every run
  assign("SimulationRunID", paste0(format(Sys.time(), "%Y%m%d_%H%M%OS3"), "_", sample.int(1000000000L, 1L)), envir = .GlobalEnv)
  SimulationRunID <- get("SimulationRunID", envir = .GlobalEnv)
  
  message("============================================================")
  message("Calc-AggregationOfData_Long_v1 v9 multiyear started. Run ID: ", SimulationRunID)
  message("Start time: ", format(AGGREGATION_START_TIME, "%Y-%m-%d %H:%M:%OS3"))
  message("============================================================")
  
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
  
  safe_round  <- function(x, digits = 2) round(to_numeric_fast(x), digits)
  safe_divide <- function(num, den) fifelse(is.na(den) | den == 0, NA_real_, num / den)
  
  unweighted_gini <- function(x) {
    x <- to_numeric_fast(x)
    x <- x[is.finite(x) & !is.na(x)]
    n <- length(x)
    if (n == 0L) return(NA_real_)
    if (sum(x) == 0) return(0)
    x <- sort(pmax(x, 0))
    (2 * sum(seq_len(n) * x) / (n * sum(x))) - (n + 1) / n
  }
  
  old_outputs <- c(
    "merged_PIT_BU_SIM", "merged_PIT_BU_SIM_final", "merged_PIT_BU_SIM_fast", "SimulationRunID",
    "pit_summary_df", "pit_summary_df_final",
    "pit_decile_distribution_bu_sim", "pit_decile_distribution_bu_sim_raw",
    "pit_centile_distribution_bu_sim", "pit_result_bins_bu_sub", "pit_result_bins_sim_sub",
    "re_effects_final", "structure_gross_inc", "structure_pit", "long_df", "long_df_pit",
    "aggregation_elapsed_seconds", "aggregation_finished_at",
    "PIT_memory_summary_after_cleanup", "etr_chart_ymax"
  )
  
  rm(list = intersect(old_outputs, ls(envir = .GlobalEnv)), envir = .GlobalEnv)
  gc(FALSE)
  
  if (!exists("PIT_taxpayer_wide_dt", envir = .GlobalEnv)) {
    stop("PIT_taxpayer_wide_dt is missing. Please run TaxCalculator.R first.")
  }
  DT <- as.data.table(get("PIT_taxpayer_wide_dt", envir = .GlobalEnv))
  
  if (exists("SimulationYear", envir = .GlobalEnv)) {
    SimulationYear <- as.integer(to_numeric_fast(get("SimulationYear", envir = .GlobalEnv))[1])
  } else if (exists("simulation_year", envir = .GlobalEnv)) {
    SimulationYear <- as.integer(to_numeric_fast(get("simulation_year", envir = .GlobalEnv))[1])
  } else {
    stop("SimulationYear is missing.")
  }
  simulation_year <- SimulationYear
  assign("simulation_year", simulation_year, envir = .GlobalEnv)
  
  if (!exists("forecast_horizon", envir = .GlobalEnv)) forecast_horizon <- SimulationYear
  else forecast_horizon <- get("forecast_horizon", envir = .GlobalEnv)
  
  required_cols <- c(
    "cod_fiscal", "total_gross_income", "wage_gross_income", "inv_gross_income", "bus_gross_income",
    "wages_pit_bu", "investment_pit_bu", "business_pit_bu",
    "wages_pit_sim", "investment_pit_sim", "business_pit_sim",
    "pitax_bu", "pitax_sim", "decile_group", "centile_group"
  )
  missing_cols <- setdiff(required_cols, names(DT))
  if (length(missing_cols) > 0L) stop("PIT_taxpayer_wide_dt is missing required column(s): ", paste(missing_cols, collapse = ", "))
  
  # Recompute decile and centile AFTER CET18 K8 injection
  DT[, decile_group  := dplyr::ntile(total_gross_income, 10L)]
  DT[, centile_group := dplyr::ntile(total_gross_income, 100L)]
  message("Decile and centile recomputed after CET18 K8 injection.")
  # DT pitax_sim is kept from microsim â preserves correct distributional
  # pattern (DIVA concentrated at top, rate1 uniform across all percentiles).
  # Cap pitax_sim so it never exceeds total_gross_income (ETR <= 100%)
  # This eliminates microsim artifacts at bottom percentiles where
  # taxable income after deductions is near zero.
  DT[pitax_sim > total_gross_income & total_gross_income > 0, pitax_sim := total_gross_income]
  DT[pitax_sim < 0, pitax_sim := 0]
  message("pitax_sim capped at total_gross_income (ETR <= 100%) to prevent chart artifacts.")
  
  # pitax_sim_for_etr = pitax_sim from microsim only ----
  # CET18 injection adds F8/J4 to pitax_sim but total_gross_income
  # does not include CET18 C5col3 gross â causing ETR > nominal rate.
  # Solution: use etr_sim_same_bu_denominator in charts (computed below
  # in make_distribution) which uses BU gross as denominator for both
  # BU and SIM â giving a clean apples-to-apples comparison.
  # pitax_sim_for_etr = pure microsim only (wages + investment + business)
  # Excludes CET18 F8/J4 injection which inflates pitax_sim for ~90k taxpayers
  # without adding corresponding CET18 gross income to the denominator.
  # This gives correct ETR chart â aggregate pit_summary_df is unaffected.
  DT[, pitax_sim_for_etr := pmax(wages_pit_sim + investment_pit_sim + business_pit_sim, 0)]
  # Cap at total_gross_income to prevent ETR > 100% at bottom percentiles
  DT[pitax_sim_for_etr > total_gross_income & total_gross_income > 0,
     pitax_sim_for_etr := total_gross_income]
  
  # ----------------------------- main summary -------------------------------
  
  summary_all <- DT[, .(
    pitax_bu           = sum(pitax_bu,           na.rm = TRUE),
    pitax_sim          = sum(pitax_sim,          na.rm = TRUE),
    wages_pit_bu       = sum(wages_pit_bu,       na.rm = TRUE),
    investment_pit_bu  = sum(investment_pit_bu,  na.rm = TRUE),
    business_pit_bu    = sum(business_pit_bu,    na.rm = TRUE),
    wages_pit_sim      = sum(wages_pit_sim,      na.rm = TRUE),
    investment_pit_sim = sum(investment_pit_sim, na.rm = TRUE),
    business_pit_sim   = sum(business_pit_sim,   na.rm = TRUE),
    total_gross_income_bu  = sum(total_gross_income, na.rm = TRUE),
    total_gross_income_sim = sum(total_gross_income, na.rm = TRUE),
    wage_gross_income_bu   = sum(wage_gross_income,  na.rm = TRUE),
    inv_gross_income_bu    = sum(inv_gross_income,   na.rm = TRUE),
    bus_gross_income_bu    = sum(bus_gross_income,   na.rm = TRUE),
    wage_gross_income_sim  = sum(wage_gross_income,  na.rm = TRUE),
    inv_gross_income_sim   = sum(inv_gross_income,   na.rm = TRUE),
    bus_gross_income_sim   = sum(bus_gross_income,   na.rm = TRUE)
  )]
  
  selected_merged_row <- cbind(
    data.table(year = SimulationYear, scenarios = "direct"),
    summary_all[, lapply(.SD, function(z) to_numeric_fast(z) / 1e6)]
  )
  selected_merged_row[, `:=`(
    calc_pitax_bu      = pitax_bu,
    calc_pitax_sim     = pitax_sim,
    wages_inc_bu       = wage_gross_income_bu,
    wages_inc_sim      = wage_gross_income_sim,
    investment_inc_bu  = inv_gross_income_bu,
    investment_inc_sim = inv_gross_income_sim,
    business_inc_bu    = bus_gross_income_bu,
    business_inc_sim   = bus_gross_income_sim
  )]
  
  # Step 1 Apply IALS21 scale ratio to sim year row ----
  # pitax_sim reset to pitax_bu â ALL reform deltas applied uniformly
  # by the aggregate loop below for ALL years including SimulationYear.
  if (exists("cet18_agg_correction", envir = .GlobalEnv) &&
      !is.null(get("cet18_agg_correction", envir = .GlobalEnv)$ials21_total_withheld_mln) &&
      exists("PIT_CACHE", envir = .GlobalEnv) &&
      !is.null(get("PIT_CACHE", envir = .GlobalEnv)$pit_by_year_table)) {
    
    ials21_actual_mln  <- get("cet18_agg_correction", envir = .GlobalEnv)$ials21_total_withheld_mln
    pit_tbl            <- data.table::as.data.table(get("PIT_CACHE", envir = .GlobalEnv)$pit_by_year_table)
    taxcalc_base_mln   <- pit_tbl[as.integer(Year) == min(as.integer(Year)), Total_PIT_BU_LCU_Mil][1]
    ials21_scale_ratio <- ials21_actual_mln / taxcalc_base_mln
    
    selected_merged_row[, pitax_bu      := round(pitax_bu * ials21_scale_ratio, 2)]
    selected_merged_row[, calc_pitax_bu := pitax_bu]
    
    # Use microsim total for SimulationYear pitax_sim.
    # This captures ALL reform effects: rate changes, deduction changes,
    # bracket changes â anything the microsim computed at taxpayer level.
    # Scale by ials21_scale_ratio to align with official IALS21 aggregate.
    microsim_total_mln <- round(
      sum(DT$pitax_sim, na.rm = TRUE) / 1e6 * ials21_scale_ratio, 2)
    selected_merged_row[, pitax_sim      := microsim_total_mln]
    selected_merged_row[, calc_pitax_sim := microsim_total_mln]
    message("SimYear microsim total (scaled, MDL mln): ", microsim_total_mln,
            " | BU: ", round(selected_merged_row$pitax_bu, 2))
    
    message("IALS21 scale ratio applied to sim year row: ", round(ials21_scale_ratio, 6),
            " (IALS21: ", round(ials21_actual_mln, 2),
            " / TaxCalc base: ", round(taxcalc_base_mln, 2), ")")
  }
  
  # Build merged_PIT_BU_SIM_fast from PIT_CACHE if not already in GlobalEnv.
  if (!exists("merged_PIT_BU_SIM_fast", envir = .GlobalEnv) &&
      exists("PIT_CACHE", envir = .GlobalEnv) &&
      !is.null(get("PIT_CACHE", envir = .GlobalEnv)$pit_by_year_table)) {
    
    pit_by_yr <- data.table::as.data.table(
      get("PIT_CACHE", envir = .GlobalEnv)$pit_by_year_table)
    
    pit_by_yr[, year      := as.integer(Year)]
    pit_by_yr[, pitax_bu  := Total_PIT_BU_LCU_Mil]
    pit_by_yr[, pitax_sim := Total_PIT_BU_LCU_Mil]
    
    ials21_actual_mln <- NA_real_
    
    if (exists("cet18_agg_correction", envir = .GlobalEnv) &&
        !is.null(get("cet18_agg_correction", envir = .GlobalEnv)$ials21_total_withheld_mln)) {
      ials21_actual_mln <- get("cet18_agg_correction", envir = .GlobalEnv)$ials21_total_withheld_mln
      message("IALS21 total from cet18_agg_correction: ", round(ials21_actual_mln, 2))
    } else if (exists("IALS21_merged_cleaned_agg", envir = .GlobalEnv)) {
      ials21_tmp        <- get("IALS21_merged_cleaned_agg", envir = .GlobalEnv)
      ials21_actual_mln <- sum(ials21_tmp$tax_withheld, na.rm = TRUE) / 1e6
      message("IALS21 total from IALS21_merged_cleaned_agg: ", round(ials21_actual_mln, 2))
    }
    
    if (!is.na(ials21_actual_mln) && ials21_actual_mln > 0) {
      taxcalc_base_mln   <- pit_by_yr[year == min(pit_by_yr$year), pitax_bu]
      ials21_scale_ratio <- ials21_actual_mln / taxcalc_base_mln
      pit_by_yr[, pitax_bu  := round(pitax_bu  * ials21_scale_ratio, 2)]
      pit_by_yr[, pitax_sim := round(pitax_sim * ials21_scale_ratio, 2)]
      message("IALS21 scale ratio applied to merged_PIT_BU_SIM_fast: ", round(ials21_scale_ratio, 6))
    } else {
      message("IALS21 scaling skipped â actual total not available.")
    }
    
    assign("merged_PIT_BU_SIM_fast", pit_by_yr, envir = .GlobalEnv)
    message("merged_PIT_BU_SIM_fast built from PIT_CACHE$pit_by_year_table")
  }
  
  if (exists("merged_PIT_BU_SIM_fast", envir = .GlobalEnv)) {
    merged_PIT_BU_SIM <- as.data.table(copy(get("merged_PIT_BU_SIM_fast", envir = .GlobalEnv)))
    merged_PIT_BU_SIM[, year := as.integer(to_numeric_fast(year))]
    merged_PIT_BU_SIM <- merged_PIT_BU_SIM[year != SimulationYear]
    merged_PIT_BU_SIM <- rbindlist(
      list(merged_PIT_BU_SIM, selected_merged_row),
      use.names = TRUE,
      fill      = TRUE
    )
    setorder(merged_PIT_BU_SIM, year)
  } else {
    merged_PIT_BU_SIM <- copy(selected_merged_row)
  }
  
  merged_PIT_BU_SIM_final <- copy(merged_PIT_BU_SIM)
  
  pit_summary_df <- merged_PIT_BU_SIM[, .(
    year,
    `Business as usual (LCU Mil)` = safe_round(pitax_bu,             1),
    `Simulation (LCU Mil)`        = safe_round(pitax_sim,            1),
    `Fiscal impact (LCU Mil)`     = safe_round(pitax_sim - pitax_bu, 1),
    `Fiscal impact (%)`           = safe_round(safe_divide(pitax_sim - pitax_bu, pitax_bu) * 100, 2)
  )]
  
  pit_summary_df_final <- copy(pit_summary_df)
  
  # ----------------------------- CET18 correction ---------------------------
  
  if (exists("cet18_agg_correction", envir = .GlobalEnv) &&
      exists("PIT_CACHE", envir = .GlobalEnv) &&
      !is.null(get("PIT_CACHE", envir = .GlobalEnv)$growth_factors)) {
    
    cet18_corr <- get("cet18_agg_correction", envir = .GlobalEnv)
    corr_year  <- as.integer(cet18_corr$cet18_data_year %||% cet18_corr$sim_year)
    
    cet18_bu_net_mln <- round(
      cet18_corr$f8_bu_mln + cet18_corr$j4_bu_mln -
        cet18_corr$f9_bu_mln - cet18_corr$j5_bu_mln, 2)
    
    gf_dt <- data.table::as.data.table(
      get("PIT_CACHE", envir = .GlobalEnv)$growth_factors)
    gf_dt[, year := as.integer(Year)]
    gf_dt <- gf_dt[order(year)]
    gf_dt[, cum_cap_gain := cumprod(CAP_GAIN)]
    
    corr_cum <- gf_dt[year == corr_year, cum_cap_gain]
    if (length(corr_cum) == 0 || is.na(corr_cum)) corr_cum <- 1.0
    
    params_bu_full  <- data.table::as.data.table(PIT_CACHE$pit_simulation_parameters_raw)
    params_sim_full <- data.table::as.data.table(
      get("pit_simulation_parameters_updated", envir = .GlobalEnv))
    
    ials_gross_by_code <- cet18_corr$ials_gross_by_code
    if (is.null(ials_gross_by_code)) ials_gross_by_code <- list()
    
    cap_gain_gross_mln <- 0.0
    if (!is.null(cet18_corr$cap_gain_gross_mln)) {
      cap_gain_gross_mln <- cet18_corr$cap_gain_gross_mln
    } else if (!is.null(cet18_corr$k8_gross_mln)) {
      cap_gain_gross_mln <- cet18_corr$k8_gross_mln
    }
    
    # Compute bracket-specific SAL gross bases from IALS21
    # rate1 applies to income below bracket1
    # rate2/rate3/rate4 apply to income above respective brackets
    sal_gross_base_total <- sum(unlist(ials_gross_by_code[c("SAL","SALA")]), na.rm = TRUE)
    if (is.na(sal_gross_base_total) || sal_gross_base_total <= 0) {
      sal_gross_base_total <- if (!is.null(cet18_corr$ials_diva_gross_mln)) 0 else 0
    }
    
    # Get bracket values from BU params (use corr_year or first available)
    get_bracket <- function(ln) {
      v <- params_bu_full[LongName == ln & Year == corr_year, Value]
      if (length(v) == 0) v <- params_bu_full[LongName == ln, Value]
      if (length(v) == 0) return(Inf)
      v[1]
    }
    b1 <- get_bracket("PIT tax bracket 1")
    b2 <- get_bracket("PIT tax bracket 2")
    b3 <- get_bracket("PIT tax bracket 3")
    b4 <- get_bracket("PIT tax bracket 4")
    
    # Compute bracket bases from ials21 if available
    sal_base_rate1 <- sal_gross_base_total  # fallback: full base
    sal_base_rate2 <- sal_gross_base_total
    sal_base_rate3 <- sal_gross_base_total
    sal_base_rate4 <- sal_gross_base_total
    
    if (exists("ials21", envir = .GlobalEnv) && is.finite(b1)) {
      ials21_tmp <- data.table::as.data.table(get("ials21", envir = .GlobalEnv))
      sal_tmp    <- ials21_tmp[codsur_cdc %in% c("SAL","SALA")]
      if (nrow(sal_tmp) > 0) {
        sal_base_rate1 <- sum(sal_tmp[gross_income <= b1, gross_income], na.rm = TRUE) / 1e6
        sal_base_rate2 <- sum(sal_tmp[gross_income > b1, gross_income], na.rm = TRUE) / 1e6
        sal_base_rate3 <- sum(sal_tmp[gross_income > b2, gross_income], na.rm = TRUE) / 1e6
        sal_base_rate4 <- sum(sal_tmp[gross_income > b3, gross_income], na.rm = TRUE) / 1e6
        message("Bracket-specific SAL bases (MDL mln): rate1=", round(sal_base_rate1,1),
                " rate2=", round(sal_base_rate2,1),
                " rate3=", round(sal_base_rate3,1),
                " rate4=", round(sal_base_rate4,1))
      }
    }
    
    code_alias_map <- list(
      "rate1"                        = c("SAL", "SALA"),
      "PIT tax rate 2"               = c("SAL", "SALA"),
      "PIT tax rate 3"               = c("SAL", "SALA"),
      "PIT tax rate 4"               = c("SAL", "SALA"),
      "Capital gains inclusion rate" = c("CAP_GAIN"),
      "SAL"   = c("SAL",   "SALA"),
      "DOB"   = c("DOB",   "DOBBA", "DOBB"),
      "PLS"   = c("PLS"),
      "FOL"   = c("FOL"),
      "LIV"   = c("LIV"),
      "PL"    = c("PL",    "PLA"),
      "DIVA"  = c("DIVA",  "DIV A", "DIV"),
      "NOR"   = c("NOR"),
      "ROY"   = c("ROY"),
      "TAXI"  = c("TAXI"),
      "DONPF" = c("DONPF"),
      "CSM"   = c("CSM"),
      "VMS"   = c("VMS"),
      "PUB"   = c("PUB"),
      "SER"   = c("SER"),
      "AGRAC" = c("AGRAC"),
      "DON"   = c("DON"),
      "RCSA"  = c("RCSA"),
      "DON_P" = c("DON P", "DON_P"),
      "PLT"   = c("PLT"),
      "AL"    = c("AL")
    )
    
    message("CET18 correction | cet18_bu_net_mln: ", cet18_bu_net_mln,
            " | corr_year: ", corr_year,
            " | SimulationYear: ", SimulationYear)
    
    for (yr in pit_summary_df$year) {
      
      yr_cum <- gf_dt[year == yr, cum_cap_gain]
      if (length(yr_cum) == 0 || is.na(yr_cum)) yr_cum <- corr_cum
      growth_ratio    <- safe_divide(to_numeric_fast(yr_cum), to_numeric_fast(corr_cum))
      if (is.na(growth_ratio) || !is.finite(growth_ratio)) growth_ratio <- 1.0
      cet18_bu_net_yr <- round(cet18_bu_net_mln * growth_ratio, 1)
      
      total_rate_delta_yr <- 0.0
      
      for (long_name in names(code_alias_map)) {
        rate_bu_code  <- params_bu_full[ Year == yr & LongName == long_name, Value]
        rate_sim_code <- params_sim_full[Year == yr & LongName == long_name, Value]
        if (length(rate_bu_code)  == 0) next
        if (length(rate_sim_code) == 0) next
        rate_bu_code  <- rate_bu_code[1]
        rate_sim_code <- rate_sim_code[1]
        if (is.na(rate_bu_code) || is.na(rate_sim_code)) next
        if (abs(rate_sim_code - rate_bu_code) < 1e-9) next
        
        alias_codes <- code_alias_map[[long_name]]
        
        if (long_name == "Capital gains inclusion rate") {
          gross_base_mln <- cap_gain_gross_mln
        } else if (long_name == "rate1") {
          gross_base_mln <- sal_base_rate1
        } else if (long_name == "PIT tax rate 2") {
          gross_base_mln <- sal_base_rate2
        } else if (long_name == "PIT tax rate 3") {
          gross_base_mln <- sal_base_rate3
        } else if (long_name == "PIT tax rate 4") {
          gross_base_mln <- sal_base_rate4
        } else {
          gross_base_mln <- sum(unlist(ials_gross_by_code[alias_codes]), na.rm = TRUE)
          if ((is.na(gross_base_mln) || gross_base_mln <= 0) &&
              long_name == "DIVA" &&
              !is.null(cet18_corr$ials_diva_gross_mln) &&
              !is.na(cet18_corr$ials_diva_gross_mln)) {
            gross_base_mln <- cet18_corr$ials_diva_gross_mln
            message("    DIVA: using ials_diva_gross_mln fallback: ", round(gross_base_mln, 1))
          }
        }
        if (is.na(gross_base_mln) || gross_base_mln <= 0) next
        
        gf_col <- NULL
        for (alias in c(long_name, alias_codes)) {
          if (alias %in% names(gf_dt)) { gf_col <- alias; break }
        }
        if (is.null(gf_col)) {
          code_growth_ratio <- 1.0
        } else {
          cum_col_name <- paste0("cum_", gf_col)
          if (!cum_col_name %in% names(gf_dt)) gf_dt[, (cum_col_name) := cumprod(get(gf_col))]
          corr_cum_code <- gf_dt[year == corr_year, get(cum_col_name)]
          yr_cum_code   <- gf_dt[year == yr,        get(cum_col_name)]
          if (length(corr_cum_code) == 0 || is.na(corr_cum_code)) corr_cum_code <- 1.0
          if (length(yr_cum_code)   == 0 || is.na(yr_cum_code))   yr_cum_code   <- corr_cum_code
          code_growth_ratio <- safe_divide(yr_cum_code, corr_cum_code)
          if (is.na(code_growth_ratio) || !is.finite(code_growth_ratio)) code_growth_ratio <- 1.0
        }
        
        code_delta          <- round(gross_base_mln * code_growth_ratio * (rate_sim_code - rate_bu_code), 1)
        total_rate_delta_yr <- total_rate_delta_yr + code_delta
        
        message("    code=", long_name,
                " rate_bu=",   round(rate_bu_code,      4),
                " rate_sim=",  round(rate_sim_code,     4),
                " gross_mln=", round(gross_base_mln,    1),
                " growth=",    round(code_growth_ratio, 4),
                " delta=",     code_delta)
      }
      
      message("  yr=", yr,
              " growth_ratio=",     round(growth_ratio,       4),
              " cet18_bu_net_yr=",  cet18_bu_net_yr,
              " total_rate_delta=", total_rate_delta_yr)
      
      pit_summary_df[year == yr,
                     `Business as usual (LCU Mil)` :=
                       round(`Business as usual (LCU Mil)` + cet18_bu_net_yr, 1)]
      
      pit_summary_df[year == yr,
                     `Simulation (LCU Mil)` :=
                       round(`Simulation (LCU Mil)` + cet18_bu_net_yr + total_rate_delta_yr, 1)]
      
      pit_summary_df[year == yr,
                     `Fiscal impact (LCU Mil)` :=
                       round(`Simulation (LCU Mil)` - `Business as usual (LCU Mil)`, 1)]
      
      pit_summary_df[year == yr,
                     `Fiscal impact (%)` :=
                       round(safe_divide(`Fiscal impact (LCU Mil)`,
                                         `Business as usual (LCU Mil)`) * 100, 2)]
    }
    
    # Propagate microsim FI ratio to non-SimulationYear rows ----
    # Deduction/structural changes only run through microsim for SimulationYear.
    # For other years >= reform start year, scale using microsim sim/bu ratio.
    # Years before reform start keep FI=0 (no reform applied yet).
    sim_yr_bu  <- pit_summary_df[year == SimulationYear, `Business as usual (LCU Mil)`]
    sim_yr_sim <- pit_summary_df[year == SimulationYear, `Simulation (LCU Mil)`]
    if (length(sim_yr_bu) > 0 && length(sim_yr_sim) > 0 &&
        !is.na(sim_yr_bu) && sim_yr_bu > 0) {
      fi_ratio <- sim_yr_sim / sim_yr_bu
      if (abs(fi_ratio - 1.0) > 1e-6) {
        # Determine reform start year â first year where sim differs from BU
        params_sim_tmp <- data.table::as.data.table(
          get("pit_simulation_parameters_updated", envir = .GlobalEnv))
        params_bu_tmp  <- data.table::as.data.table(
          PIT_CACHE$pit_simulation_parameters_raw)
        merged_tmp <- merge(
          params_bu_tmp[ , .(Year, Parameters, bu_val  = Value)],
          params_sim_tmp[, .(Year, Parameters, sim_val = Value)],
          by = c("Year", "Parameters"))
        changed_years <- merged_tmp[abs(sim_val - bu_val) > 1e-9, unique(Year)]
        reform_start_year <- if (length(changed_years) > 0) {
          min(changed_years, na.rm = TRUE)
        } else {
          SimulationYear
        }
        message("Reform start year detected: ", reform_start_year)
        for (yr_other in pit_summary_df[year != SimulationYear, year]) {
          bu_other <- pit_summary_df[year == yr_other, `Business as usual (LCU Mil)`]
          existing_fi <- pit_summary_df[year == yr_other, `Fiscal impact (LCU Mil)`]
          # Only apply to years >= reform start and where rate loop gave FI=0
          if (yr_other >= reform_start_year &&
              !is.na(existing_fi) && existing_fi == 0 &&
              !is.na(bu_other) && bu_other > 0) {
            new_sim <- round(bu_other * fi_ratio, 1)
            pit_summary_df[year == yr_other, `Simulation (LCU Mil)`     := new_sim]
            pit_summary_df[year == yr_other, `Fiscal impact (LCU Mil)`  := round(new_sim - bu_other, 1)]
            pit_summary_df[year == yr_other, `Fiscal impact (%)`        := round((new_sim - bu_other) / bu_other * 100, 2)]
          }
        }
        message("Microsim FI ratio (", round(fi_ratio,6), ") applied to years >= ", reform_start_year)
      }
    }
    
    pit_summary_df_final <- copy(pit_summary_df)
    
    message("------------------------------------------------------------")
    message("CET18 correction applied | corr_year: ", corr_year, " | SimulationYear: ", SimulationYear)
    for (yr in pit_summary_df$year) {
      message("  [", yr, "] BU: ",
              pit_summary_df[year == yr, `Business as usual (LCU Mil)`],
              " SIM: ", pit_summary_df[year == yr, `Simulation (LCU Mil)`],
              " FI: ",  pit_summary_df[year == yr, `Fiscal impact (LCU Mil)`])
    }
    message("------------------------------------------------------------")
    
  } else {
    message("CET18 correction skipped â cet18_agg_correction or PIT_CACHE$growth_factors not found.")
  }
  
  # ----------------------------- distribution tables ------------------------
  
  make_distribution <- function(group_col) {
    out <- DT[, .(
      sum_calc_pitax_bu          = sum(pitax_bu,             na.rm = TRUE),
      sum_calc_pitax_sim         = sum(pitax_sim_for_etr,    na.rm = TRUE),
      mean_calc_pitax_bu         = mean(pitax_bu,            na.rm = TRUE),
      mean_calc_pitax_sim        = mean(pitax_sim_for_etr,   na.rm = TRUE),
      sum_total_gross_income_bu  = sum(total_gross_income,   na.rm = TRUE),
      sum_total_gross_income_sim = sum(total_gross_income,   na.rm = TRUE),
      taxpayers = .N
    ), by = group_col]
    out[, `:=`(
      etr_bu  = safe_divide(sum_calc_pitax_bu,  sum_total_gross_income_bu),
      etr_sim = safe_divide(sum_calc_pitax_sim, sum_total_gross_income_sim),
      diff_pit          = sum_calc_pitax_sim - sum_calc_pitax_bu,
      diff_gross_income = sum_total_gross_income_sim - sum_total_gross_income_bu,
      diff_etr          = safe_divide(sum_calc_pitax_sim, sum_total_gross_income_sim) -
        safe_divide(sum_calc_pitax_bu,  sum_total_gross_income_bu),
      etr_sim_same_bu_denominator = safe_divide(sum_calc_pitax_sim, sum_total_gross_income_bu)
    )]
    out[, diff_etr_same_bu_denominator := etr_sim_same_bu_denominator - etr_bu]
    setorderv(out, group_col)
    out[]
  }
  
  add_etr_chart_columns <- function(x) {
    x <- as.data.table(copy(x))
    etr_cap_bu  <- min(suppressWarnings(stats::quantile(x$etr_bu,  0.98, na.rm = TRUE)), 1.0)
    etr_cap_sim <- min(suppressWarnings(stats::quantile(x$etr_sim, 0.98, na.rm = TRUE)), 1.0)
    if (!is.finite(etr_cap_bu))  etr_cap_bu  <- 1.0
    if (!is.finite(etr_cap_sim)) etr_cap_sim <- 1.0
    x[, `:=`(
      etr_bu_chart  = pmin(etr_bu,  etr_cap_bu),
      # Use etr_sim_same_bu_denominator for chart: pitax_sim / gross_income_bu
      # This avoids ETR > nominal rate caused by CET18 injection adding tax
      # to pitax_sim without adding the corresponding CET18 gross income to
      # the denominator. The chart shows correct relative ETR shift.
      etr_sim_chart = pmin(etr_sim_same_bu_denominator, etr_cap_sim),
      etr_sim_same_bu_denominator_chart = pmin(etr_sim_same_bu_denominator, etr_cap_sim)
    )]
    attr(x, "etr_chart_ymax") <- max(etr_cap_bu, etr_cap_sim, na.rm = TRUE)
    x[]
  }
  
  pit_decile_distribution_bu_sim_raw <- add_etr_chart_columns(make_distribution("decile_group"))
  pit_centile_distribution_bu_sim    <- add_etr_chart_columns(make_distribution("centile_group"))
  etr_chart_ymax <- attr(pit_centile_distribution_bu_sim, "etr_chart_ymax")
  if (!is.finite(etr_chart_ymax)) etr_chart_ymax <- 1
  
  pit_decile_distribution_bu_sim <- pit_decile_distribution_bu_sim_raw[, .(
    `Decile group`               = decile_group,
    Taxpayers                    = taxpayers,
    `BU gross income (LCU Mil)`  = safe_round(sum_total_gross_income_bu  / 1e6, 1),
    `SIM gross income (LCU Mil)` = safe_round(sum_total_gross_income_sim / 1e6, 1),
    `BU PIT (LCU Mil)`           = safe_round(sum_calc_pitax_bu          / 1e6, 1),
    `SIM PIT (LCU Mil)`          = safe_round(sum_calc_pitax_sim         / 1e6, 1),
    `Fiscal impact (LCU Mil)`    = safe_round(diff_pit                   / 1e6, 1),
    `BU ETR (%)`                 = safe_round(etr_bu  * 100, 2),
    `SIM ETR (%)`                = safe_round(etr_sim * 100, 2),
    `ETR impact (pp)`            = safe_round(diff_etr * 100, 2)
  )]
  
  # Step ADD TOTAL ROW to decile distribution table ----
  decile_total_row <- data.table::data.table(
    `Decile group`               = "Total",
    Taxpayers                    = sum(pit_decile_distribution_bu_sim$Taxpayers,                   na.rm = TRUE),
    `BU gross income (LCU Mil)`  = safe_round(sum(pit_decile_distribution_bu_sim$`BU gross income (LCU Mil)`,  na.rm = TRUE), 1),
    `SIM gross income (LCU Mil)` = safe_round(sum(pit_decile_distribution_bu_sim$`SIM gross income (LCU Mil)`, na.rm = TRUE), 1),
    `BU PIT (LCU Mil)`           = safe_round(sum(pit_decile_distribution_bu_sim$`BU PIT (LCU Mil)`,           na.rm = TRUE), 1),
    `SIM PIT (LCU Mil)`          = safe_round(sum(pit_decile_distribution_bu_sim$`SIM PIT (LCU Mil)`,          na.rm = TRUE), 1),
    `Fiscal impact (LCU Mil)`    = safe_round(sum(pit_decile_distribution_bu_sim$`Fiscal impact (LCU Mil)`,    na.rm = TRUE), 1),
    `BU ETR (%)`                 = safe_round(
      sum(pit_decile_distribution_bu_sim$`BU PIT (LCU Mil)`,  na.rm = TRUE) /
        sum(pit_decile_distribution_bu_sim$`BU gross income (LCU Mil)`,  na.rm = TRUE) * 100, 2),
    `SIM ETR (%)`                = safe_round(
      sum(pit_decile_distribution_bu_sim$`SIM PIT (LCU Mil)`, na.rm = TRUE) /
        sum(pit_decile_distribution_bu_sim$`SIM gross income (LCU Mil)`, na.rm = TRUE) * 100, 2),
    `ETR impact (pp)`            = safe_round(
      sum(pit_decile_distribution_bu_sim$`SIM PIT (LCU Mil)`, na.rm = TRUE) /
        sum(pit_decile_distribution_bu_sim$`SIM gross income (LCU Mil)`, na.rm = TRUE) * 100 -
        sum(pit_decile_distribution_bu_sim$`BU PIT (LCU Mil)`,  na.rm = TRUE) /
        sum(pit_decile_distribution_bu_sim$`BU gross income (LCU Mil)`,  na.rm = TRUE) * 100, 2)
  )
  
  pit_decile_distribution_bu_sim <- data.table::rbindlist(
    list(pit_decile_distribution_bu_sim, decile_total_row),
    use.names = TRUE,
    fill      = TRUE
  )
  
  # ----------------------------- income-bin tables --------------------------
  
  DT[, income_bin := cut(
    total_gross_income,
    breaks = c(-Inf, 0, 50000, 100000, 250000, 500000, 1000000, Inf),
    labels = c("Zero", "0-50k", "50k-100k", "100k-250k", "250k-500k", "500k-1m", "1m+"),
    right  = FALSE
  )]
  
  pit_result_bins_bu_sub <- DT[, .(
    taxpayers    = .N,
    gross_income = sum(total_gross_income, na.rm = TRUE),
    pitax        = sum(pitax_bu,           na.rm = TRUE),
    etr          = safe_divide(sum(pitax_bu, na.rm = TRUE), sum(total_gross_income, na.rm = TRUE))
  ), by = income_bin][order(income_bin)]
  
  pit_result_bins_sim_sub <- DT[, .(
    taxpayers    = .N,
    gross_income = sum(total_gross_income, na.rm = TRUE),
    pitax        = sum(pitax_sim,          na.rm = TRUE),
    etr          = safe_divide(sum(pitax_sim, na.rm = TRUE), sum(total_gross_income, na.rm = TRUE))
  ), by = income_bin][order(income_bin)]
  
  # ----------------------------- dashboard structure data -------------------
  
  income_decile <- DT[, .(
    wages_inc      = sum(wage_gross_income, na.rm = TRUE),
    investment_inc = sum(inv_gross_income,  na.rm = TRUE),
    business_inc   = sum(bus_gross_income,  na.rm = TRUE)
  ), by = decile_group]
  
  long_df <- data.table::melt(
    income_decile,
    id.vars       = "decile_group",
    measure.vars  = c("wages_inc", "investment_inc", "business_inc"),
    variable.name = "income_type",
    value.name    = "value"
  )
  data.table::setDT(long_df)
  long_df[, scenario := "sim"]
  setcolorder(long_df, c("decile_group", "scenario", "income_type", "value"))
  setorder(long_df, decile_group, income_type)
  
  structure_gross_inc <- long_df[, .(value = sum(value, na.rm = TRUE)), by = income_type][order(income_type)]
  
  pit_decile <- DT[, .(
    wages_pit      = sum(wages_pit_sim,      na.rm = TRUE),
    investment_pit = sum(investment_pit_sim, na.rm = TRUE),
    business_pit   = sum(business_pit_sim,   na.rm = TRUE)
  ), by = decile_group]
  
  long_df_pit <- data.table::melt(
    pit_decile,
    id.vars       = "decile_group",
    measure.vars  = c("wages_pit", "investment_pit", "business_pit"),
    variable.name = "income_type",
    value.name    = "value"
  )
  data.table::setDT(long_df_pit)
  long_df_pit[, scenario := "sim"]
  setcolorder(long_df_pit, c("decile_group", "scenario", "income_type", "value"))
  setorder(long_df_pit, decile_group, income_type)
  
  structure_pit <- long_df_pit[, .(value = sum(value, na.rm = TRUE)), by = income_type][order(income_type)]
  
  # ----------------------------- redistribution effects ---------------------
  
  calc_re_indicators <- function(pit_col, label) {
    income <- DT$total_gross_income
    pit    <- DT[[pit_col]]
    post   <- income - pit
    avg_tax_rate      <- safe_divide(sum(pit, na.rm = TRUE), sum(income, na.rm = TRUE))
    gini_gross        <- unweighted_gini(income)
    gini_post         <- unweighted_gini(post)
    concentration_pit <- unweighted_gini(pit)
    data.table(
      Indicator = c(
        "Average tax rate", "Gini gross income", "Gini post-tax income",
        "Redistributive effect", "Kakwani index", "Top 1 percent PIT share"
      ),
      value = c(
        avg_tax_rate,
        gini_gross,
        gini_post,
        gini_gross - gini_post,
        concentration_pit - gini_gross,
        safe_divide(sum(pit[DT$centile_group == 100], na.rm = TRUE), sum(pit, na.rm = TRUE))
      ),
      scenario = label
    )
  }
  
  re_bu  <- calc_re_indicators("pitax_bu",  "Business as usual")
  re_sim <- calc_re_indicators("pitax_sim", "Simulation")
  re_effects_final <- merge(
    re_bu[,  .(Indicator, `Business as usual` = value)],
    re_sim[, .(Indicator, Simulation          = value)],
    by  = "Indicator",
    all = TRUE
  )
  re_effects_final[, Difference := Simulation - `Business as usual`]
  
  re_percent_indicators <- c("Average tax rate", "Top 1 percent PIT share")
  re_effects_final[Indicator %chin% re_percent_indicators,
                   `:=`(
                     `Business as usual` = safe_round(`Business as usual` * 100, 2),
                     Simulation          = safe_round(Simulation           * 100, 2),
                     Difference          = safe_round(Difference           * 100, 2)
                   )]
  re_effects_final[!Indicator %chin% re_percent_indicators,
                   `:=`(
                     `Business as usual` = safe_round(`Business as usual`, 4),
                     Simulation          = safe_round(Simulation,          4),
                     Difference          = safe_round(Difference,          4)
                   )]
  
  # Compatibility lightweight taxpayer tables for code that still expects them.
  PIT_BU_selected <- DT[, .(
    cod_fiscal,
    gross_income   = total_gross_income,
    wages_inc      = wage_gross_income,
    investment_inc = inv_gross_income,
    business_inc   = bus_gross_income,
    wages_pit      = wages_pit_bu,
    investment_pit = investment_pit_bu,
    business_pit   = business_pit_bu,
    pitax          = pitax_bu,
    decile_group, centile_group, nace_2, location_cdc
  )]
  PIT_SIM_selected <- DT[, .(
    cod_fiscal,
    gross_income   = total_gross_income,
    wages_inc      = wage_gross_income,
    investment_inc = inv_gross_income,
    business_inc   = bus_gross_income,
    wages_pit      = wages_pit_sim,
    investment_pit = investment_pit_sim,
    business_pit   = business_pit_sim,
    pitax          = pitax_sim,
    decile_group, centile_group, nace_2, location_cdc
  )]
  
  PIT_BU_dt             <- PIT_BU_selected
  PIT_SIM_dt            <- PIT_SIM_selected
  PIT_BU_combined_list  <- list(direct = PIT_BU_selected)
  PIT_SIM_combined_list <- list(direct = PIT_SIM_selected)
  
  # ----------------------------- assign outputs -----------------------------
  
  output_names <- c(
    "merged_PIT_BU_SIM", "merged_PIT_BU_SIM_final",
    "pit_summary_df", "pit_summary_df_final",
    "pit_decile_distribution_bu_sim", "pit_decile_distribution_bu_sim_raw",
    "pit_centile_distribution_bu_sim", "pit_result_bins_bu_sub", "pit_result_bins_sim_sub",
    "re_effects_final", "structure_gross_inc", "structure_pit", "long_df", "long_df_pit",
    "forecast_horizon", "simulation_year", "SimulationYear", "etr_chart_ymax"
  )
  for (nm in output_names) assign(nm, get(nm), envir = .GlobalEnv)
  
  # GDP % columns â computed after pit_summary_df is assigned to GlobalEnv
  if (exists("PIT_CACHE", envir = .GlobalEnv) &&
      !is.null(get("PIT_CACHE", envir = .GlobalEnv)$pit_by_year_table)) {
    
    gdp_dt <- data.table::as.data.table(
      get("PIT_CACHE", envir = .GlobalEnv)$pit_by_year_table)[,
                                                              .(year = as.integer(Year), Nominal_GDP = as.numeric(Nominal_GDP_LCU))]
    
    pit_summary_df <- get("pit_summary_df", envir = .GlobalEnv)
    pit_summary_df[gdp_dt, Nominal_GDP := i.Nominal_GDP, on = "year"]
    pit_summary_df[, `Business as usual (Pct of GDP)` :=
                     round(`Business as usual (LCU Mil)` / Nominal_GDP * 100, 2)]
    pit_summary_df[, `Simulation (Pct of GDP)` :=
                     round(`Simulation (LCU Mil)` / Nominal_GDP * 100, 2)]
    pit_summary_df[, `Fiscal impact (Pct of GDP)` :=
                     round(`Fiscal impact (LCU Mil)` / Nominal_GDP * 100, 2)]
    pit_summary_df[, Nominal_GDP := NULL]
    
    assign("pit_summary_df",       pit_summary_df, envir = .GlobalEnv)
    assign("pit_summary_df_final", pit_summary_df, envir = .GlobalEnv)
    
    message("GDP % columns computed and reassigned to GlobalEnv")
  }
  
  heavy_to_remove <- c(
    "PIT_taxpayer_wide_dt", "PIT_BU_long_dt", "PIT_SIM_long_dt", "PIT_BU_dt", "PIT_SIM_dt",
    "PIT_BU_selected", "PIT_SIM_selected", "PIT_BU_taxpayer_dt", "PIT_SIM_taxpayer_dt",
    "pit_long_grown_dt", "pit_long_base_dt", "taxpayer_common", "dt_work", "DT"
  )
  rm(list = intersect(heavy_to_remove, ls(envir = .GlobalEnv)), envir = .GlobalEnv)
  gc(FALSE)
  
  PIT_memory_summary_after_cleanup <- data.table(object = ls(envir = .GlobalEnv))
  PIT_memory_summary_after_cleanup[, size_bytes := vapply(
    object,
    function(x) as.numeric(object.size(get(x, envir = .GlobalEnv))),
    numeric(1)
  )]
  PIT_memory_summary_after_cleanup[, `:=`(
    size_MB = round(size_bytes / 1024^2, 2),
    size_GB = round(size_bytes / 1024^3, 3)
  )]
  setorder(PIT_memory_summary_after_cleanup, -size_bytes)
  assign("PIT_memory_summary_after_cleanup", PIT_memory_summary_after_cleanup, envir = .GlobalEnv)
  
  aggregation_finished_at     <- Sys.time()
  aggregation_elapsed_seconds <- as.numeric(difftime(aggregation_finished_at, AGGREGATION_START_TIME, units = "secs"))
  assign("aggregation_finished_at",     aggregation_finished_at,     envir = .GlobalEnv)
  assign("aggregation_elapsed_seconds", aggregation_elapsed_seconds, envir = .GlobalEnv)
  
  message("============================================================")
  message("Calc-AggregationOfData_Long_v1 finished. Run ID: ", SimulationRunID)
  message("Elapsed seconds: ", safe_round(aggregation_elapsed_seconds, 2))
  message("Final Shiny/chart objects created; heavy taxpayer-level objects removed.")
  message("============================================================")
  
  invisible(NULL)
  
})
