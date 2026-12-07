# Calc-AggregationOfData.R ----


local({
  
  suppressPackageStartupMessages({
    library(data.table)
  })
  
  `%||%` <- function(x, y) if (is.null(x) || length(x) == 0L || is.na(x[1])) y else x
  
  options(scipen = 999)
  
  # Step1 SAFETY LOADER ----
  if (!exists("PIT_FAST_YEAR", envir = .GlobalEnv)) {
    sim_yr_safe <- as.character(
      tryCatch(get("SimulationYear", envir = .GlobalEnv),
               error = function(e) names(PIT_CACHE$fast_year_files)[1])
    )
    load(PIT_CACHE$fast_year_files[[sim_yr_safe]])
    message("Safety loader: PIT_FAST_YEAR reloaded for year ", sim_yr_safe)
  }
  if (!exists("PIT_taxpayer_wide_dt", envir = .GlobalEnv)) {
    stop("PIT_taxpayer_wide_dt missing - simulation did not complete. Re-run simulation.")
  }
  
  data.table::setDTthreads(max(1L, parallel::detectCores(logical = TRUE) - 1L))
  
  AGGREGATION_START_TIME <- Sys.time()
  assign("SimulationRunID", paste0(format(Sys.time(), "%Y%m%d_%H%M%OS3"), "_", sample.int(1000000000L, 1L)), envir = .GlobalEnv)
  SimulationRunID <- get("SimulationRunID", envir = .GlobalEnv)
  
  message("============================================================")
  message("Calc-AggregationOfData v12 (multi-year microsimulation, IALS21 only) started. Run ID: ", SimulationRunID)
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
  safe_divide <- function(num, den) data.table::fifelse(is.na(den) | den == 0, NA_real_, num / den)
  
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
  
  DT <- data.table::as.data.table(get("PIT_taxpayer_wide_dt", envir = .GlobalEnv))
  
  if (exists("SimulationYear", envir = .GlobalEnv)) {
    SimulationYear <- as.integer(to_numeric_fast(get("SimulationYear", envir = .GlobalEnv))[1])
  } else if (exists("simulation_year", envir = .GlobalEnv)) {
    SimulationYear <- as.integer(to_numeric_fast(get("simulation_year", envir = .GlobalEnv))[1])
  } else {
    stop("SimulationYear is missing.")
  }
  simulation_year <- SimulationYear
  assign("simulation_year", simulation_year, envir = .GlobalEnv)
  
  forecast_horizon <- SimulationYear
  
  required_cols <- c(
    "cod_fiscal", "total_gross_income", "wage_gross_income", "inv_gross_income", "bus_gross_income",
    "wages_pit_bu", "investment_pit_bu", "business_pit_bu",
    "wages_pit_sim", "investment_pit_sim", "business_pit_sim",
    "pitax_bu", "pitax_sim", "decile_group", "centile_group"
  )
  missing_cols <- setdiff(required_cols, names(DT))
  if (length(missing_cols) > 0L) stop("PIT_taxpayer_wide_dt is missing required column(s): ", paste(missing_cols, collapse = ", "))
  
  # Step2 USE DECILE AND CENTILE FROM INITIALLOAD-MODULE (NO RECALCULATION) ----
  if (anyNA(DT$decile_group) || anyNA(DT$centile_group)) {
    stop("decile_group / centile_group contain NA. The InitialLoad-Module.R ranking was not fully carried over.")
  }
  decile_counts <- DT[, .N, by = decile_group][order(decile_group)]
  message("Using InitialLoad-Module.R decile/centile (no recalculation). Decile counts: ",
          paste(decile_counts$N, collapse = " "))
  
  # Step3 CAP PITAX_SIM FOR DISTRIBUTION OUTPUTS ----
  DT[, pitax_sim_raw := pitax_sim]
  DT[pitax_sim > total_gross_income & total_gross_income > 0, pitax_sim := total_gross_income]
  DT[pitax_sim < 0, pitax_sim := 0]
  message("pitax_sim capped at total_gross_income (ETR <= 100%) for distribution outputs only.")
  
  DT[, pitax_sim_for_etr := pmax(wages_pit_sim + investment_pit_sim + business_pit_sim, 0)]
  DT[pitax_sim_for_etr > total_gross_income & total_gross_income > 0,
     pitax_sim_for_etr := total_gross_income]
  
  
  # Step4 BASE TABLE FROM PIT_CACHE (NO SCALING) ----
  # Main Results shows unscaled microsimulation totals, identical to Income Type,
  # Sector and distribution outputs. IALS21 actual withheld is not used.
  pit_tbl <- NULL
  if (exists("PIT_CACHE", envir = .GlobalEnv) &&
      !is.null(get("PIT_CACHE", envir = .GlobalEnv)$pit_by_year_table)) {
    pit_tbl <- data.table::as.data.table(get("PIT_CACHE", envir = .GlobalEnv)$pit_by_year_table)
    pit_tbl[, year := as.integer(Year)]
  }
  base_year <- if (!is.null(pit_tbl)) min(pit_tbl$year) else SimulationYear
  message("No IALS21 scaling: all years show unscaled microsimulation totals.")
  
  # Step5 SIMULATION-YEAR SUMMARY ROW ----
  summary_all <- DT[, .(
    pitax_bu           = sum(pitax_bu,           na.rm = TRUE),
    pitax_sim          = sum(pitax_sim_raw,      na.rm = TRUE),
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
    data.table::data.table(year = SimulationYear, scenarios = "direct"),
    summary_all[, lapply(.SD, function(z) to_numeric_fast(z) / 1e6)]
  )
  
  raw_bu_mln  <- selected_merged_row$pitax_bu
  raw_sim_mln <- selected_merged_row$pitax_sim
  bu_mln      <- round(raw_bu_mln,  2)
  sim_mln     <- round(raw_sim_mln, 2)
  
  selected_merged_row[, `:=`(
    pitax_bu           = bu_mln,
    pitax_sim          = sim_mln,
    calc_pitax_bu      = bu_mln,
    calc_pitax_sim     = sim_mln,
    wages_inc_bu       = wage_gross_income_bu,
    wages_inc_sim      = wage_gross_income_sim,
    investment_inc_bu  = inv_gross_income_bu,
    investment_inc_sim = inv_gross_income_sim,
    business_inc_bu    = bus_gross_income_bu,
    business_inc_sim   = bus_gross_income_sim
  )]
  
  message("SimYear ", SimulationYear, " (unscaled, MDL mln) BU: ", bu_mln,
          " | SIM: ", sim_mln, " | delta: ", round(sim_mln - bu_mln, 2))
  
  # Step6 OTHER YEARS FROM MULTI-YEAR MICROSIMULATION ----
  multi_tot <- if (exists("pit_multi_year_totals", envir = .GlobalEnv))
    data.table::as.data.table(get("pit_multi_year_totals", envir = .GlobalEnv)) else NULL
  
  if (!is.null(multi_tot)) {
    sel_chk <- multi_tot[year == SimulationYear, pitax_sim_raw_mln]
    if (length(sel_chk) == 0L || abs(sel_chk[1] - raw_sim_mln) > 0.01) {
      warning("pit_multi_year_totals does not match the selected-year microsimulation (stale). Not used.")
      multi_tot <- NULL
    } else if (!is.null(pit_tbl) && !all(pit_tbl$year %in% multi_tot$year)) {
      warning("pit_multi_year_totals does not cover all cache years. Not used.")
      multi_tot <- NULL
    }
  }
  
  base_years_dt <- if (!is.null(pit_tbl)) data.table::copy(pit_tbl)
  else if (!is.null(multi_tot)) data.table::data.table(year = multi_tot$year) else NULL
  
  if (!is.null(base_years_dt)) {
    other_years <- base_years_dt[year != SimulationYear]
    if (!is.null(multi_tot)) {
      other_years[multi_tot, `:=`(
        pitax_bu  = round(i.pitax_bu_raw_mln,  2),
        pitax_sim = round(i.pitax_sim_raw_mln, 2),
        total_gross_income_bu  = i.gross_income_mln,
        total_gross_income_sim = i.gross_income_mln
      ), on = "year"]
      message("Other years: full microsimulation from pit_multi_year_totals (unscaled).")
      
      if (!is.null(pit_tbl)) {
        bu_chk <- merge(multi_tot[, .(year, micro_bu = pitax_bu_raw_mln)],
                        pit_tbl[, .(year, cache_bu = Total_PIT_BU_LCU_Mil)], by = "year")
        bu_chk[, diff := round(micro_bu - cache_bu, 2)]
        message("BU check, microsimulation vs cache (MDL mln): ",
                paste0(bu_chk$year, "=", bu_chk$diff, collapse = " "))
        if (any(abs(bu_chk$diff) > 1)) warning("Microsimulation BU differs from cache BU by more than 1 MDL mln.")
      }
    } else {
      warning("pit_multi_year_totals not available: other years show BU only (SIM = BU).")
      other_years[, pitax_bu  := round(Total_PIT_BU_LCU_Mil, 2)]
      other_years[, pitax_sim := pitax_bu]
    }
    other_years[, `:=`(calc_pitax_bu = pitax_bu, calc_pitax_sim = pitax_sim, scenarios = "direct")]
    
    merged_PIT_BU_SIM <- data.table::rbindlist(list(other_years, selected_merged_row), use.names = TRUE, fill = TRUE)
    data.table::setorder(merged_PIT_BU_SIM, year)
  } else {
    merged_PIT_BU_SIM <- data.table::copy(selected_merged_row)
  }
  
  assign("merged_PIT_BU_SIM_fast", merged_PIT_BU_SIM[, .(year, pitax_bu, pitax_sim)], envir = .GlobalEnv)
  merged_PIT_BU_SIM_final <- data.table::copy(merged_PIT_BU_SIM)
  forecast_horizon <- sort(unique(as.integer(merged_PIT_BU_SIM$year)))
  
  
  # Step7 SUMMARY TABLE ----
  pit_summary_df <- merged_PIT_BU_SIM[, .(
    year,
    `Business as usual (LCU Mil)` = safe_round(pitax_bu,             1),
    `Simulation (LCU Mil)`        = safe_round(pitax_sim,            1),
    `Fiscal impact (LCU Mil)`     = safe_round(pitax_sim - pitax_bu, 1),
    `Fiscal impact (%)`           = safe_round(safe_divide(pitax_sim - pitax_bu, pitax_bu) * 100, 2)
  )]
  pit_summary_df_final <- data.table::copy(pit_summary_df)
  
  # Step8 SUMMARY LOG ----
  message("------------------------------------------------------------")
  for (yr in pit_summary_df$year) {
    message("  [", yr, "] BU: ", pit_summary_df[year == yr, `Business as usual (LCU Mil)`],
            " SIM: ", pit_summary_df[year == yr, `Simulation (LCU Mil)`],
            " FI: ",  pit_summary_df[year == yr, `Fiscal impact (LCU Mil)`])
  }
  message("------------------------------------------------------------")
  
  # Step9 DISTRIBUTION TABLES ----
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
    data.table::setorderv(out, group_col)
    out[]
  }
  
  add_etr_chart_columns <- function(x) {
    x <- data.table::as.data.table(data.table::copy(x))
    etr_cap_bu  <- min(suppressWarnings(stats::quantile(x$etr_bu,  0.98, na.rm = TRUE)), 1.0)
    etr_cap_sim <- min(suppressWarnings(stats::quantile(x$etr_sim, 0.98, na.rm = TRUE)), 1.0)
    if (!is.finite(etr_cap_bu))  etr_cap_bu  <- 1.0
    if (!is.finite(etr_cap_sim)) etr_cap_sim <- 1.0
    x[, `:=`(
      etr_bu_chart  = pmin(etr_bu,  etr_cap_bu),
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
  
  # Step10 DECILE TOTAL ROW ----
  d <- pit_decile_distribution_bu_sim
  bu_pit_tot  <- sum(d$`BU PIT (LCU Mil)`,           na.rm = TRUE)
  sim_pit_tot <- sum(d$`SIM PIT (LCU Mil)`,          na.rm = TRUE)
  bu_inc_tot  <- sum(d$`BU gross income (LCU Mil)`,  na.rm = TRUE)
  sim_inc_tot <- sum(d$`SIM gross income (LCU Mil)`, na.rm = TRUE)
  decile_total_row <- data.table::data.table(
    `Decile group`               = "Total",
    Taxpayers                    = sum(d$Taxpayers, na.rm = TRUE),
    `BU gross income (LCU Mil)`  = safe_round(bu_inc_tot, 1),
    `SIM gross income (LCU Mil)` = safe_round(sim_inc_tot, 1),
    `BU PIT (LCU Mil)`           = safe_round(bu_pit_tot, 1),
    `SIM PIT (LCU Mil)`          = safe_round(sim_pit_tot, 1),
    `Fiscal impact (LCU Mil)`    = safe_round(sum(d$`Fiscal impact (LCU Mil)`, na.rm = TRUE), 1),
    `BU ETR (%)`                 = safe_round(bu_pit_tot / bu_inc_tot * 100, 2),
    `SIM ETR (%)`                = safe_round(sim_pit_tot / sim_inc_tot * 100, 2),
    `ETR impact (pp)`            = safe_round(sim_pit_tot / sim_inc_tot * 100 - bu_pit_tot / bu_inc_tot * 100, 2)
  )
  pit_decile_distribution_bu_sim <- data.table::rbindlist(
    list(pit_decile_distribution_bu_sim, decile_total_row),
    use.names = TRUE,
    fill      = TRUE
  )
  
  # Step11 INCOME-BIN TABLES ----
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
  
  # Step12 DASHBOARD STRUCTURE DATA ----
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
  data.table::setcolorder(long_df, c("decile_group", "scenario", "income_type", "value"))
  data.table::setorder(long_df, decile_group, income_type)
  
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
  data.table::setcolorder(long_df_pit, c("decile_group", "scenario", "income_type", "value"))
  data.table::setorder(long_df_pit, decile_group, income_type)
  
  structure_pit <- long_df_pit[, .(value = sum(value, na.rm = TRUE)), by = income_type][order(income_type)]
  
  # Step13 REDISTRIBUTION EFFECTS ----
  # Thomas (2020), OECD Taxation Working Papers No. 49, pp. 20-21,
  # Table 8; https://doi.org/10.1787/b76ced82-en
  # Adaptation: unweighted taxpayers; gross income and PIT, not expenditure/VAT.
  # Keep the existing Step13 tax convention (BU actual model tax, SIM capped PIT).
  # One common finite sample for both scenarios; never silently truncate income.
  re_income_all <- to_numeric_fast(DT$total_gross_income)
  re_bu_all     <- to_numeric_fast(DT$pitax_bu)
  re_sim_all    <- to_numeric_fast(DT$pitax_sim)
  re_keep <- is.finite(re_income_all) & is.finite(re_bu_all) & is.finite(re_sim_all)
  if (any(!re_keep)) warning("Step13: excluded ", sum(!re_keep),
                             " taxpayers with non-finite income or PIT in either scenario.")
  re_income <- re_income_all[re_keep]
  re_centile <- DT$centile_group[re_keep]
  # Midranks handle equal gross incomes without arbitrary ordering.
  re_rank <- rank(re_income, ties.method = "average")
  re_divide <- function(a, b) {
    if (!is.finite(a) || !is.finite(b) || b == 0) return(NA_real_)
    a / b
  }
  re_concentration <- function(x, r) {
    n <- length(x)
    sx <- sum(x)
    if (n == 0L || !is.finite(sx) || sx <= 0) return(NA_real_)
    sum((2 * (r - 0.5) / n - 1) * (x / sx))
  }
  re_gini <- function(x) {
    if (!length(x)) return(NA_real_)
    if (all(x == 0)) return(0)
    re_concentration(x, rank(x, ties.method = "average"))
  }
  re_atkinson <- function(x, epsilon) {
    # Standard Atkinson requires nonnegative values and a positive mean.
    if (!length(x) || any(x < 0) || mean(x) <= 0) return(NA_real_)
    # Zero income is retained: limiting Atkinson index is 1 for epsilon >= 1.
    if (epsilon >= 1 && any(x == 0)) return(1)
    z <- x / mean(x)
    if (epsilon == 1) return(1 - exp(mean(log(z))))
    1 - mean(z^(1 - epsilon))^(1 / (1 - epsilon))
  }
  re_eps <- c(0.2, 0.7, 1.2)
  re_gini_gross <- re_gini(re_income)
  re_atkinson_gross <- vapply(re_eps, function(e) re_atkinson(re_income, e), numeric(1))
  calc_re_indicators <- function(pit, label) {
    income <- re_income
    post <- income - pit
    if (any(income < 0) || any(post < 0)) {
      warning("Step13 ", label, ": negative gross or net income retained in signed-income ",
              "Gini/concentration calculations (positive aggregate required); ",
              "Atkinson changes are NA where undefined.")
    }
    if (any(income == 0) || any(post == 0)) {
      message("Step13 ", label, ": zero gross/net incomes retained; Atkinson epsilon 1.2 ",
              "is 1 for any nonnegative distribution with zeros and a positive mean.")
    }
    t <- if (sum(income) > 0) re_divide(sum(pit), sum(income)) else NA_real_
    gini_post <- re_gini(post)
    c_pit <- re_concentration(pit, re_rank)
    c_net <- re_concentration(post, re_rank)
    k <- c_pit - re_gini_gross
    rs <- re_gini_gross - c_net
    tax_component <- if (is.finite(t) && t < 1) re_divide(t, 1 - t) else NA_real_
    re <- re_gini_gross - gini_post
    rerank <- gini_post - c_net
    atkinson_post <- vapply(re_eps, function(e) re_atkinson(post, e), numeric(1))
    # Numerical consistency check before rounding (where defined).
    if (all(is.finite(c(rs, tax_component, k))) &&
        !isTRUE(all.equal(rs, tax_component * k, tolerance = 1e-8))) {
      warning("Step13 ", label, ": RS decomposition check failed.")
    }
    top_share <- re_divide(sum(pit[re_centile == 100]), sum(pit))
    data.table::data.table(
      Indicator = c(
        "Average tax rate", "Gini gross income", "Gini post-tax income",
        "PIT concentration coefficient", "Post-tax income concentration coefficient",
        "Kakwani progressivity index", "Reynolds-Smolensky index", "Tax rate component t/(1-t)",
        "Redistributive effect", "Atkinson-Plotnick reranking effect",
        "Change in Atkinson (epsilon = 0.2)", "Change in Atkinson (epsilon = 0.7)",
        "Change in Atkinson (epsilon = 1.2)", "Top 1 percent PIT share"
      ),
      value = c(t, re_gini_gross, gini_post, c_pit, c_net, k, rs, tax_component,
                re, rerank, re_atkinson_gross - atkinson_post, top_share),
      scenario = label
    )
  }
  
  re_bu  <- calc_re_indicators(re_bu_all[re_keep],  "Business as usual")
  re_sim <- calc_re_indicators(re_sim_all[re_keep], "Simulation")
  re_effects_final <- data.table::data.table(
    Indicator = re_bu$Indicator,
    `Business as usual` = re_bu$value,
    Simulation = re_sim$value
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
  
  # Step14 ASSIGN OUTPUTS ----
  output_names <- c(
    "merged_PIT_BU_SIM", "merged_PIT_BU_SIM_final",
    "pit_summary_df", "pit_summary_df_final",
    "pit_decile_distribution_bu_sim", "pit_decile_distribution_bu_sim_raw",
    "pit_centile_distribution_bu_sim", "pit_result_bins_bu_sub", "pit_result_bins_sim_sub",
    "re_effects_final", "structure_gross_inc", "structure_pit", "long_df", "long_df_pit",
    "forecast_horizon", "simulation_year", "SimulationYear", "etr_chart_ymax"
  )
  for (nm in output_names) assign(nm, get(nm), envir = .GlobalEnv)
  
  # Step15 GDP PERCENT COLUMNS ----
  if (!is.null(pit_tbl)) {
    gdp_dt <- pit_tbl[, .(year, Nominal_GDP = as.numeric(Nominal_GDP_LCU))]
    pit_summary_df <- get("pit_summary_df", envir = .GlobalEnv)
    pit_summary_df[gdp_dt, Nominal_GDP := i.Nominal_GDP, on = "year"]
    pit_summary_df[, `Business as usual (Pct of GDP)` := round(`Business as usual (LCU Mil)` / Nominal_GDP * 100, 2)]
    pit_summary_df[, `Simulation (Pct of GDP)`        := round(`Simulation (LCU Mil)`        / Nominal_GDP * 100, 2)]
    pit_summary_df[, `Fiscal impact (Pct of GDP)`     := round(`Fiscal impact (LCU Mil)`     / Nominal_GDP * 100, 2)]
    pit_summary_df[, Nominal_GDP := NULL]
    assign("pit_summary_df",       pit_summary_df, envir = .GlobalEnv)
    assign("pit_summary_df_final", pit_summary_df, envir = .GlobalEnv)
    message("GDP % columns computed and reassigned to GlobalEnv")
  }
  
  # Step16 CLEANUP ----
  heavy_to_remove <- c(
    "PIT_taxpayer_wide_dt",
    "PIT_BU_long_dt", "PIT_SIM_long_dt", "PIT_BU_dt", "PIT_SIM_dt",
    "PIT_BU_selected", "PIT_SIM_selected", "PIT_BU_taxpayer_dt", "PIT_SIM_taxpayer_dt",
    "pit_long_grown_dt", "pit_long_base_dt", "taxpayer_common", "dt_work", "DT",
    "wide_dt", "ials21_ids_vec"
  )
  rm(list = intersect(heavy_to_remove, ls(envir = .GlobalEnv)), envir = .GlobalEnv)
  
  PIT_memory_summary_after_cleanup <- data.table::data.table(object = ls(envir = .GlobalEnv))
  PIT_memory_summary_after_cleanup[, size_bytes := vapply(
    object,
    function(x) as.numeric(object.size(get(x, envir = .GlobalEnv))),
    numeric(1)
  )]
  PIT_memory_summary_after_cleanup[, `:=`(
    size_MB = round(size_bytes / 1024^2, 2),
    size_GB = round(size_bytes / 1024^3, 3)
  )]
  data.table::setorder(PIT_memory_summary_after_cleanup, -size_bytes)
  assign("PIT_memory_summary_after_cleanup", PIT_memory_summary_after_cleanup, envir = .GlobalEnv)
  
  aggregation_finished_at     <- Sys.time()
  aggregation_elapsed_seconds <- as.numeric(difftime(aggregation_finished_at, AGGREGATION_START_TIME, units = "secs"))
  assign("aggregation_finished_at",     aggregation_finished_at,     envir = .GlobalEnv)
  assign("aggregation_elapsed_seconds", aggregation_elapsed_seconds, envir = .GlobalEnv)
  
  message("============================================================")
  message("Calc-AggregationOfData v12 finished. Run ID: ", SimulationRunID)
  message("Elapsed seconds: ", safe_round(aggregation_elapsed_seconds, 2))
  message("============================================================")
  
  invisible(NULL)
})

gc(FALSE)
