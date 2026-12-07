# =============================================================================
# VAT_Engine.R
# VAT incidence model, : simulation functions (v2, Dec 2026)
# =============================================================================
#
# FUNCTIONS ONLY. Nothing is read or run when this file is sourced.
# Sourced by InitialLoad-Module.R (cache build and every load).
# Used by VAT-module.R and 05_Fiscal_Projection.R (v6).
#
# Shared annual rate, mapping and energy helpers are defined in this file.
# Prepared household objects are supplied by the caller or loaded by VAT-module.R.
#
# PART 1 - Helpers and rate table (old 02)         Step1-Step3
# PART 2 - Energy (old 03)                         Step4-Step5
#   energy_rules(), energy_map_year()
# PART 3 - Tables (old 04), no Excel               Step6
#   vat_tables_year()
# PART 4 - Fiscal projection (old 05)              Step7
#   vat_project_fiscal(), vat_fiscal_inputs_all_years()
# PART 5 - Distribution (old 06 v3)                Step8
#   vat_distribution_year(), vat_decile_division_rev()
# YEAR RUNNER                                      Step9
#   vat_simulate_year()
# Excel output: VAT_Export.R
#
# CHANGES FROM v1
#   1. Header updated; commented-out energy helper block removed (the helpers
#      live in InitialLoad-Module.R); vat_engine_check() stops with a clear
#      message if a required function is missing.
#   2. Part 2: prices and compensation months are validated (> 0, end >= start).
#   3. Part 3 (bug fix, old 04): the ETR_Decomposed baseline columns for
#      A.04.ELEC and A.04.GAS now use baseline energy VAT (vat_elec_annual_bu,
#      gas_total_vat_ann_bu). v1 used simulated VAT in both columns.
#   4. Part 4: new vat_fiscal_inputs_all_years() builds the annual
#      fiscal_by_division table for every year (same path as the app), so the
#      standalone projection no longer reuses one year for all years.
#   5. Part 5 = 06 v3: deciles by individual weight (midpoint of cumulative
#      weight share); Gini and concentration curves start at (0,0); band tables
#      use distribution deciles; shares use weight_ind, million LCU uses the
#      household weight; "Blended rate" renamed "Mixed-product rate"; FGT
#      Change_*_pp only for headcount, Change_*_x100 for gap indices;
#      final_2025 attributes joined only if missing; band checks added;
#      dist_params returned for the export method note.
#   6. vat_decile_division_rev(): A.12 and A.13 labels corrected (COICOP 2018).
# =============================================================================


# Step1 HELPERS ----

# Stop early if a function defined outside this file is missing
vat_engine_check <- function(fns = c("vat_map_year", "get_vat_rates", "ep_get",
                                     "kwh_from_spend", "band_vat_from_qty")) {
  miss <- fns[!vapply(fns, exists, logical(1), mode = "function",
                      envir = environment(vat_engine_check), inherits = TRUE)]
  if (length(miss) > 0) {
    stop("Functions not found: ", paste(miss, collapse = ", "),
         ". Source the complete VAT_Engine.R and load the prepared model data.", call. = FALSE)
  }
  invisible(TRUE)
}

# VAT contained in a VAT-inclusive cost (old 02, Steps 3.5 and 4.3)
vat_from_gross <- function(cost, rate) {
  fifelse(is.na(rate), NA_real_,
          fifelse(rate == 0, 0, cost * rate / (1 + rate)))
}

# Rate category label (old 02, Steps 3.5 and 4.4)
vat_category_label <- function(rate) {
  fcase(is.na(rate),                "Unknown",
        rate == 0,                  "Exempt/Zero",
        rate > 0    & rate <= 0.10, "Preferential (8%)",
        rate > 0.10 & rate <= 0.12, "Preferential (12%)",
        rate > 0.12,                "Standard (20%)",
        default = "Unknown")
}


# Step2 RATE TABLE PREPARATION (old 02, Steps 1.1-1.2) ----

vat_prepare_rate_table <- function(vat_excel_in, vat_excel_raw = NULL, year = NA) {
  
  vat_src <- as.data.frame(vat_excel_in)
  if (!"coicop_code" %in% names(vat_src)) vat_src$coicop_code <- as.character(vat_src$coicop)
  if (!"classification" %in% names(vat_src)) vat_src$classification <- "COICOP"
  
  # 'type' identifies the non-food diary rows; take it from the year tab if absent
  if (!"type" %in% names(vat_src)) {
    if (is.null(vat_excel_raw)) {
      stop("Rate table has no 'type' column and vat_excel_raw was not given",
           call. = FALSE)
    }
    raw_src <- as.data.frame(vat_excel_raw)
    if (!"coicop_code" %in% names(raw_src)) raw_src$coicop_code <- as.character(raw_src$coicop)
    if (!"classification" %in% names(raw_src)) raw_src$classification <- "COICOP"
    type_map <- raw_src %>%
      transmute(coicop_code    = as.character(coicop_code),
                classification = as.character(classification),
                type           = as.character(type)) %>%
      distinct(coicop_code, classification, .keep_all = TRUE)
    vat_src <- vat_src %>%
      mutate(coicop_code    = as.character(coicop_code),
             classification = as.character(classification)) %>%
      left_join(type_map, by = c("coicop_code", "classification"))
  }
  
  req_cols <- c("coicop_code", "type", "classification", "vat_rate",
                "vat_rate_reform", "reform_scope_change", "reform_threshold",
                "vat_rate_reform_above_threshold")
  miss_cols <- setdiff(req_cols, names(vat_src))
  if (length(miss_cols) > 0) {
    stop("VAT rate table is missing columns: ", paste(miss_cols, collapse = ", "),
         call. = FALSE)
  }
  if (!any(vat_src$type == "non_food_diary", na.rm = TRUE)) {
    stop("No non_food_diary rows in the VAT rate table (VAT_RATES_", year, ")",
         call. = FALSE)
  }
  
  vat_base <- vat_src[, req_cols] %>%
    mutate(
      coicop_code                     = as.character(coicop_code),
      type                            = as.character(type),
      classification                  = as.character(classification),
      vat_rate                        = as.numeric(vat_rate),
      vat_rate_reform                 = as.numeric(vat_rate_reform),
      reform_scope_change             = as.character(reform_scope_change),
      reform_threshold                = as.numeric(reform_threshold),
      vat_rate_reform_above_threshold = as.numeric(vat_rate_reform_above_threshold),
      has_threshold                   = !is.na(reform_threshold)
    )
  
  vat_x <- vat_base %>%
    filter(classification == "COICOP") %>%
    select(coicop_code, vat_rate, vat_rate_reform, reform_scope_change,
           reform_threshold, vat_rate_reform_above_threshold, has_threshold)
  
  dup <- unique(vat_x$coicop_code[duplicated(vat_x$coicop_code)])
  if (length(dup) > 0) {
    warning(length(dup), " COICOP codes appear more than once in VAT_RATES_",
            year, ": ", paste(head(dup, 20), collapse = ", "), call. = FALSE)
  }
  
  list(vat_base = vat_base, vat_x = vat_x)
}


# Step3 FLAT AGGREGATE RATES (old 02, Step 3.1) ----
# Mean of two-digit prefix means; A.04 = 0 (energy in Part 2);
# A.11 = mean of codes 111xxx/112xxx, reform rate = baseline (Option 2).

vat_build_agg_dict <- function(vat_x) {
  pre <- substr(vat_x$coicop_code, 1, 2)
  avg_r  <- sapply(split(vat_x$vat_rate,        pre), mean, na.rm = TRUE)
  avg_rr <- sapply(split(vat_x$vat_rate_reform, pre), mean, na.rm = TRUE)
  get_rate <- function(prefixes, avg) mean(avg[names(avg) %in% prefixes], na.rm = TRUE)
  
  spec <- list(A.03 = c("31", "32"),
               A.04 = c("41", "42", "43", "44", "45"),
               A.08 = c("81", "82", "83"),
               A.10 = c("10"),
               A.11 = c("18"),
               A.12 = c("16", "17"))
  codes <- names(spec)
  vr  <- vapply(spec, get_rate, numeric(1), avg = avg_r)
  vrr <- vapply(spec, get_rate, numeric(1), avg = avg_rr)
  vr[codes == "A.04"]  <- 0
  vrr[codes == "A.04"] <- 0
  
  a11 <- grepl("^11[12][0-9]{3}$", vat_x$coicop_code)
  vr[codes == "A.11"]  <- mean(vat_x$vat_rate[a11], na.rm = TRUE)
  vrr[codes == "A.11"] <- vr[codes == "A.11"]
  
  tibble(coicop_code                     = codes,
         vat_rate                        = unname(vr),
         vat_rate_reform                 = unname(vrr),
         reform_scope_change             = ifelse(abs(vrr - vr) > 1e-9,
                                                  "CHANGED", "UNCHANGED"),
         reform_threshold                = NA_real_,
         vat_rate_reform_above_threshold = NA_real_,
         has_threshold                   = FALSE)
}


# =============================================================================
# PART 2 - ENERGY (old 03, v3.1): electricity and piped gas, ETR by decile
# Physical quantities are computed from the cached spend and the prices in
# energy_parameters read at run time.
# =============================================================================


# Step4 UTILITY RULES (old 03, Steps 3 and 5) ----


# Step4.1 Scenario workbook helpers (session-local, no cache or file writes) ----
vat_scenario_key <- function(d) paste(as.character(d$type), as.character(d$coicop), sep = "|")

vat_scenario_equal <- function(a, b, tol = 1e-9) {
  if (is.numeric(a) && is.numeric(b)) {
    (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & abs(a - b) <= tol)
  } else {
    (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & as.character(a) == as.character(b))
  }
}

vat_scenario_scope <- function(d) {
  !is.na(d$reform_in_scope) & trimws(as.character(d$reform_in_scope)) == "Yes"
}

# Physical utilities and their original COICOP diary counterparts share a
# policy group. Ordinary products may have descriptive workbook subgroup names.
vat_scenario_group <- function(d) {
  type <- trimws(as.character(d$type))
  code <- trimws(as.character(d$coicop))
  elec <- (type == "utilities" & code == "1") |
    (type == "non_food_diary" & code == "45101")
  gas <- (type == "utilities" & code == "7") |
    (type == "non_food_diary" & code %in% c("45211", "181132"))
  ifelse(elec, "Electricity (threshold)",
         ifelse(gas, "Gas (threshold)", "Whole products"))
}

vat_scenario_fields <- c("vat_rate_reform", "reform_threshold", "vat_rate_reform_above_threshold")

vat_scenario_changed <- function(d, baseline) {
  changed <- !vat_scenario_equal(d$vat_rate_reform, baseline$vat_rate)
  for (f in vat_scenario_fields[-1L]) {
    changed <- changed | !vat_scenario_equal(d[[f]], baseline[[f]])
  }
  changed
}

vat_scenario_validate_year <- function(d, baseline, year) {
  sh <- paste0("VAT_RATES_", year)
  fail <- function(msg) stop(sh, ": ", msg, call. = FALSE)
  if (anyNA(d$type) || anyNA(d$coicop) || any(!nzchar(trimws(as.character(d$coicop)))) ||
      anyDuplicated(vat_scenario_key(d))) fail("missing or duplicate type / COICOP identifiers")
  if (!identical(vat_scenario_key(d), vat_scenario_key(baseline))) fail("COICOP keys do not match baseline")
  if (!all(vat_scenario_equal(d$classification, baseline$classification))) fail("classification differs from baseline")
  if (!all(vat_scenario_equal(d$vat_rate, baseline$vat_rate))) fail("vat_rate_baseline differs from the permanent baseline")
  for (f in c("vat_rate", "vat_rate_reform", "vat_rate_reform_above_threshold")) {
    v <- d[[f]]
    if (any(!is.na(v) & (!is.finite(v) | v < 0 | v > 1))) fail(paste("invalid rate:", f))
  }
  if (any(xor(is.na(d$vat_rate), is.na(d$vat_rate_reform)))) fail("baseline and simulation rate coverage differs")
  v <- d$reform_threshold
  if (any(!is.na(v) & (!is.finite(v) | v < 0))) fail("invalid threshold")
  scope_text <- trimws(as.character(d$reform_in_scope))
  if (anyNA(scope_text) || any(!scope_text %in% c("Yes", "No"))) fail("reform_in_scope must be Yes or No")
  scoped <- vat_scenario_scope(d)
  changed <- vat_scenario_changed(d, baseline)
  if (any(changed & !scoped)) fail(paste("changed rates or thresholds outside reform scope:",
                                         paste(head(vat_scenario_key(d)[changed & !scoped], 5), collapse = ", ")))
  # The current energy engine models only electricity (1) and piped gas (7).
  if (any(changed & d$type == "utilities" & !as.character(d$coicop) %in% c("1", "7")))
    fail("a changed utility other than electricity (1) or piped gas (7) is not supported by the current engine")
  tf <- d$timing_factor
  if (any(!is.na(tf) & (!is.finite(tf) | tf < 0 | tf > 1))) fail("timing_factor outside 0-1")
  if (any(scoped & (is.na(tf) | is.na(d$reform_start_date)))) fail("active scope requires start date and timing factor")
  group <- trimws(as.character(d$reform_group))
  expected <- vat_scenario_group(d)
  energy_groups <- c("Electricity (threshold)", "Gas (threshold)")
  bad_group <- scoped & (is.na(group) | !nzchar(group) |
                           (expected %in% energy_groups & group != expected) |
                           (expected == "Whole products" & group %in% energy_groups))
  if (any(bad_group)) fail(paste("invalid or missing reform_group for:",
                                 paste(head(vat_scenario_key(d)[bad_group], 5), collapse = ", ")))
  if (any(!scoped & !is.na(tf) & abs(tf) > 1e-9)) fail("out-of-scope rows must have zero or blank timing factors")
  if (any(scoped)) {
    sy <- as.integer(format(d$reform_start_date[scoped], "%Y"))
    ey <- d$reform_effective_year[scoped]
    if (any(!is.na(ey) & ey != sy)) fail("reform_effective_year differs from reform_start_date")
    if (any(abs(tf[scoped] - vat_expected_timing(d$reform_start_date[scoped], year)) > .001))
      fail("timing_factor differs from the existing one-month collection-lag convention")
    if (any(changed[scoped] & sy > year)) fail("changed in-force rate or threshold before reform start year")
  }
  # Ordinary subgroups may have different implementation dates. Do not
  # reject future (unchanged) rows or unmapped illustrative products here.
  # The non-energy timing is resolved against actual mapped VAT at run time.
  # Each physical energy component has one utility row; diary aliases retain
  # their own workbook timing for any ordinary mapped VAT effects.
  # Check actual energy rules before simulation; flat rates may omit both threshold fields.
  for (code in c("1", "7")) {
    ix <- which(d$type == "utilities" & as.character(d$coicop) == code & scoped)
    if (length(ix) && is.null(read_utility_rule_tab(d, code, allow_flat = TRUE)))
      fail(paste("incomplete or invalid energy rule for utility", code))
  }
  invisible(TRUE)
}

vat_read_scenario_workbook <- function(path, years, baseline_tabs = NULL) {
  years <- as.integer(years)
  tabs <- stats::setNames(lapply(years, function(yy) {
    d <- read_vat_rates_year(path, yy)
    # The shared annual rate reader deliberately does not retain reform_group.
    raw <- as.data.frame(readxl::read_excel(path, sheet = paste0("VAT_RATES_", yy)))
    if (!"reform_group" %in% names(raw)) stop("VAT_RATES_", yy, ": missing reform_group", call. = FALSE)
    if (nrow(raw) != nrow(d) || !identical(vat_scenario_key(raw), vat_scenario_key(d)))
      stop("VAT_RATES_", yy, ": inconsistent workbook row order", call. = FALSE)
    d$reform_group <- as.character(raw$reform_group)
    # Reject nonnumeric populated input cells rather than silently treating them as blanks.
    for (f in c("vat_rate", "vat_rate_baseline", "threshold_kwh_month", "vat_rate_above_threshold", "timing_factor")) {
      x <- raw[[f]]
      if (any(!is.na(x) & nzchar(trimws(as.character(x))) & is.na(suppressWarnings(as.numeric(x)))))
        stop("VAT_RATES_", yy, ": nonnumeric value in ", f, call. = FALSE)
    }
    d
  }), as.character(years))
  checks <- check_vat_year_tables(tabs)
  if (any(checks$status != "OK")) stop("Annual VAT workbook validation failed for year(s): ",
                                       paste(checks$year[checks$status != "OK"], collapse = ", "), call. = FALSE)
  for (yy in names(tabs)) {
    d <- tabs[[yy]]
    if (is.null(baseline_tabs)) {
      b <- d
      if (any(vat_scenario_scope(d)) || !all(vat_scenario_equal(d$vat_rate, d$vat_rate_reform)))
        stop("Permanent baseline VAT_RATES_", yy, " contains an active reform or differing VAT rates", call. = FALSE)
    } else {
      b <- baseline_tabs[[yy]]
      if (!setequal(vat_scenario_key(d), vat_scenario_key(b)) || nrow(d) != nrow(b))
        stop("VAT_RATES_", yy, ": missing or additional type / COICOP keys", call. = FALSE)
      d <- d[match(vat_scenario_key(b), vat_scenario_key(d)), , drop = FALSE]
    }
    vat_scenario_validate_year(d, b, as.integer(yy))
    tabs[[yy]] <- d
  }
  tabs
}

vat_scenario_rates <- function(raw) {
  cleaned <- raw %>% dplyr::rename(coicop_code = coicop) %>%
    dplyr::mutate(coicop_code = as.character(coicop_code)) %>%
    dplyr::filter(!is.na(coicop_code), !is.na(vat_rate))
  list(vat_excel_raw = raw, vat_excel = cleaned)
}

# Candidates for the ordinary VAT mapping: use all changed in-force rates,
# including any diary energy aliases that actually enter the ordinary mapping.
# Threshold-only changes are handled by the physical energy engine.
vat_scenario_nonenergy_rows <- function(d) {
  which(vat_scenario_scope(d) &
          !vat_scenario_equal(d$vat_rate_reform, d$vat_rate))
}

# Decompose non-energy VAT changes by workbook timing factor. Process policy
# changes in descending timing-factor order (earlier collection first). Each
# step measures the incremental VAT change from the preceding policy state.
# This telescopes exactly to the full-year mapped change and respects the
# nonlinear gross VAT formula, including average-rate expenditure categories.
# The collection-lag factors are read from Excel, not derived or averaged here.
vat_scenario_nonenergy_parts <- function(d, year, mapped_long, first_reform_year,
                                         long_base, final_2025) {
  fail <- function(msg) stop("VAT_RATES_", year, ": ", msg, call. = FALSE)
  rows <- vat_scenario_nonenergy_rows(d)
  factors <- sort(unique(d$timing_factor[rows]), decreasing = TRUE, na.last = TRUE)
  if (any(!is.finite(factors) | factors < 0 | factors > 1))
    fail("invalid timing for changed rates")
  empty <- data.frame(Year = integer(), Timing_Factor = numeric(),
                      Raw_HBS_Change_Mln = numeric())
  keys <- c("ID", "row_type", "coicop_code", "coicop_cat")
  needed <- c(keys, "vat_rate", "sim_vat_rate", "vat_amount", "sim_vat_amount",
              "cost_annual", "weight")
  if (!all(needed %in% names(mapped_long))) fail("missing mapped VAT data for timing decomposition")
  ordinary <- which(!mapped_long$coicop_cat %in% c("A.04.ELEC", "A.04.GAS", "TOTAL"))
  weighted <- function(amount, weight) {
    z <- amount * weight
    z[is.na(z)] <- 0 # same missing-value convention as the fiscal tables
    if (any(!is.finite(z))) fail("non-finite weighted VAT in timing decomposition")
    z
  }
  a <- mapped_long[ordinary, , drop = FALSE]
  if (any(xor(is.na(a$vat_rate), is.na(a$sim_vat_rate))) ||
      any(is.infinite(a$vat_rate) | is.infinite(a$sim_vat_rate)))
    fail("baseline and simulation mapped rate coverage differs")
  original <- weighted(a$vat_amount, a$weight)
  final <- weighted(a$sim_vat_amount, a$weight)
  actual <- final - original
  close <- function(x, y) all(abs(x-y) <= 1e-6 + 1e-9 * pmax(abs(x), abs(y)))
  if (!length(factors)) {
    if (!close(actual, rep(0, length(actual)))) fail("mapped VAT changes have no timing metadata")
    return(empty)
  }
  if (length(factors) == 1L) return(data.frame(
    Year = year, Timing_Factor = factors, Raw_HBS_Change_Mln = sum(actual)/1e6))
  
  previous <- original
  amount_sum <- rep(0, length(original))
  values <- numeric(length(factors))
  relevant <- logical(length(factors))
  for (i in seq_along(factors)) {
    if (i == length(factors)) {
      # The final policy state has already been mapped by the main simulation.
      current <- final
    } else {
      # Keep all earlier/current rate changes; neutralise only later changes.
      partial <- d
      later <- rows[d$timing_factor[rows] < factors[i]]
      partial$vat_rate_reform[later] <- partial$vat_rate[later]
      partial$reform_scope_change[later] <- "UNCHANGED"
      rates <- vat_scenario_rates(partial)
      probe <- vat_map_year(rates$vat_excel, long_base, final_2025, year,
                            first_reform_year, vat_excel_raw = rates$vat_excel_raw)$long_coicop_2025
      if (!identical(as.data.frame(probe[, keys]), as.data.frame(mapped_long[, keys])))
        fail("row alignment changed during timing decomposition")
      p <- probe[ordinary, , drop = FALSE]
      if (any(xor(is.na(a$sim_vat_rate), is.na(p$sim_vat_rate))) ||
          any(is.infinite(p$sim_vat_rate)))
        fail("mapped rate coverage changed during timing decomposition")
      current <- weighted(p$sim_vat_amount, p$weight)
    }
    increment <- current - previous
    amount_sum <- amount_sum + increment
    values[i] <- sum(increment)/1e6
    relevant[i] <- any(increment != 0)
    previous <- current
  }
  if (!close(amount_sum, actual))
    fail("timing-group effects do not reconcile with full mapped VAT change")
  data.frame(Year = rep(year, sum(relevant)), Timing_Factor = factors[relevant],
             Raw_HBS_Change_Mln = values[relevant])
}

# Legacy scalar API: retained for callers that genuinely require one factor.
# Use vat_scenario_nonenergy_parts + scenario_nonenergy_parts for mixed timing.
vat_scenario_nonenergy_timing <- function(d, year, mapped_long, first_reform_year,
                                          long_base, final_2025) {
  p <- vat_scenario_nonenergy_parts(d, year, mapped_long, first_reform_year,
                                    long_base, final_2025)
  if (nrow(p) > 1L) stop("Use scenario_nonenergy_parts for multiple timing factors", call. = FALSE)
  if (!nrow(p)) NA_real_ else p$Timing_Factor[1L]
}

vat_scenario_first_year <- function(tabs) {
  dates <- unlist(lapply(tabs, function(d) as.integer(format(d$reform_start_date[vat_scenario_scope(d)], "%Y"))))
  dates <- dates[is.finite(dates)]
  if (length(dates)) min(dates) else max(as.integer(names(tabs))) + 1L
}

read_utility_rule_tab <- function(rates_raw, code, allow_flat = FALSE) {
  if (is.null(rates_raw)) return(NULL)
  row <- rates_raw[as.character(rates_raw$coicop) == code &
                     trimws(as.character(rates_raw$type)) == "utilities",
                   , drop = FALSE]
  if (nrow(row) != 1) return(NULL)
  rule <- list(
    rate_below = suppressWarnings(as.numeric(row$vat_rate_reform[1])),
    rate_above = suppressWarnings(as.numeric(row$vat_rate_reform_above_threshold[1])),
    threshold  = suppressWarnings(as.numeric(row$reform_threshold[1]))
  )
  if (isTRUE(allow_flat) && is.na(rule$threshold) && is.na(rule$rate_above) &&
      is.finite(rule$rate_below)) rule$rate_above <- rule$rate_below
  if (is.na(rule$threshold) && !is.na(rule$rate_above) &&
      !is.na(rule$rate_below) && rule$rate_above == rule$rate_below) {
    rule$threshold <- Inf
  }
  if (any(is.na(unlist(rule)))) return(NULL)
  rule
}

energy_rules <- function(rates_raw, year, ep, epb, first_reform_year, scenario_energy = FALSE) {
  
  elec_base <- list(
    rate_below = ep_get(epb, "vat_rate_elec_below"),
    rate_above = ep_get(epb, "vat_rate_elec_above"),
    threshold  = ep_get(epb, "vat_threshold_kwh"),
    source     = "energy_parameters (baseline)"
  )
  yr_e <- read_utility_rule_tab(rates_raw, "1")
  elec_sim <- if (isTRUE(scenario_energy)) elec_base else if (!is.null(yr_e)) {
    c(yr_e, list(source = paste0("year tab VAT_RATES_", year)))
  } else {
    warning("Electricity row (coicop 1, type utilities) not found in VAT_RATES_",
            year, ". Using energy_parameters for the simulation.", call. = FALSE)
    list(rate_below = ep_get(ep, "vat_rate_elec_below"),
         rate_above = ep_get(ep, "vat_rate_elec_above"),
         threshold  = ep_get(ep, "vat_threshold_kwh"),
         source     = "energy_parameters (fallback)")
  }
  
  gas_base <- list(
    rate_below = ep_get(epb, "vat_rate_gas_piped"),
    rate_above = ep_get(epb, "vat_rate_gas_piped"),
    threshold  = Inf,
    source     = "energy_parameters (baseline, flat)"
  )
  yr_g <- read_utility_rule_tab(rates_raw, "7")
  gas_sim <- if (isTRUE(scenario_energy)) gas_base else if (year < first_reform_year) {
    c(gas_base[c("rate_below", "rate_above", "threshold")],
      list(source = "baseline law (before first reform year)"))
  } else if (!is.null(yr_g)) {
    c(yr_g, list(source = paste0("year tab VAT_RATES_", year,
                                 " (piped gas, coicop 7)")))
  } else {
    warning("Piped gas row (coicop 7, type utilities) not found in VAT_RATES_",
            year, ". Using flat energy_parameters rate for the simulation.",
            call. = FALSE)
    list(rate_below = ep_get(ep, "vat_rate_gas_piped"),
         rate_above = ep_get(ep, "vat_rate_gas_piped"),
         threshold  = Inf,
         source     = "energy_parameters (fallback, flat)")
  }
  
  if (isTRUE(scenario_energy)) {
    # In a scenario, a non-active utility uses the permanent baseline law.
    # Active utility rules are taken from the scenario tab, not the fixed 2027 gate.
    scenario_rule <- function(code, base) {
      ix <- which(as.character(rates_raw$coicop) == code & rates_raw$type == "utilities")
      if (!length(ix)) return(base)
      if (length(ix) != 1L) stop("Expected one utility row for code ", code, " in ", year, call. = FALSE)
      d <- rates_raw[ix, , drop = FALSE]
      if (!vat_scenario_scope(d) || as.integer(format(d$reform_start_date, "%Y")) > year) return(base)
      r <- read_utility_rule_tab(rates_raw, code, allow_flat = TRUE)
      if (is.null(r)) stop("Invalid active utility rule for code ", code, " in ", year, call. = FALSE)
      c(r, list(source = paste0("active scenario VAT_RATES_", year)))
    }
    elec_sim <- scenario_rule("1", elec_base)
    gas_sim <- scenario_rule("7", gas_base)
  }
  list(elec = list(baseline = elec_base, simulation = elec_sim),
       gas  = list(baseline = gas_base,  simulation = gas_sim))
}


# Step5 ENERGY FOR ONE YEAR (old 03, Steps 4-7) ----

energy_map_year <- function(energy_spend, hh_vat, final_2025, ep, epb, rates_raw,
                            year, first_reform_year = 2027L, verbose = FALSE, scenario_energy = FALSE) {
  
  vat_engine_check(c("ep_get", "kwh_from_spend", "band_vat_from_qty"))
  
  year <- as.integer(year)
  if (length(year) != 1L || is.na(year) || !year %in% 2025:2029) {
    stop("year must be one of 2025 to 2029", call. = FALSE)
  }
  
  # Step5.1 Parameters and checks ----
  comp_months <- function(src) {
    m_start <- as.integer(ep_get(src, "comp_months_start"))
    m_end   <- as.integer(ep_get(src, "comp_months_end"))
    if (is.na(m_start) || is.na(m_end) || m_start < 1 || m_end > 12 || m_end < m_start) {
      stop("comp_months_start / comp_months_end must be months 1-12 with end >= start",
           call. = FALSE)
    }
    length(m_start:m_end)
  }
  
  price_elec      <- ep_get(ep, "price_elec_kwh")
  net_tariff      <- ep_get(ep, "net_tariff_below")
  comp_thr        <- ep_get(ep, "comp_threshold_kwh")
  n_comp          <- comp_months(ep)
  n_noncomp       <- 12 - n_comp
  b_price         <- ep_get(epb, "price_elec_kwh")
  b_net_tariff    <- ep_get(epb, "net_tariff_below")
  b_comp_thr      <- ep_get(epb, "comp_threshold_kwh")
  b_n_comp        <- comp_months(epb)
  b_n_noncomp     <- 12 - b_n_comp
  gas_price_piped   <- ep_get(ep, "gas_price_piped_m3")
  gas_price_bottled <- ep_get(ep, "gas_price_bottled_kg")
  rate_bottled      <- ep_get(ep, "vat_rate_gas_bottled")
  b_rate_piped      <- ep_get(epb, "vat_rate_gas_piped")
  b_rate_bottled    <- ep_get(epb, "vat_rate_gas_bottled")
  
  prices <- c(price_elec_kwh = price_elec, net_tariff_below = net_tariff,
              gas_price_piped_m3 = gas_price_piped,
              gas_price_bottled_kg = gas_price_bottled,
              base_price_elec_kwh = b_price, base_net_tariff_below = b_net_tariff)
  bad <- names(prices)[!is.finite(prices) | prices <= 0]
  if (length(bad) > 0) {
    stop("Energy prices must be positive: ", paste(bad, collapse = ", "), call. = FALSE)
  }
  
  rules     <- energy_rules(rates_raw, year, ep, epb, first_reform_year, scenario_energy)
  elec_base <- rules$elec$baseline
  elec_sim  <- rules$elec$simulation
  gas_sim   <- rules$gas$simulation
  
  # Step5.2 Electricity physical quantities and VAT ----
  energy_elec_phys <- energy_spend$elec %>%
    mutate(
      kwh_avg_month   = kwh_from_spend(elec_net_month, price_elec, net_tariff,
                                       comp_thr, n_comp, n_noncomp),
      kwh_annual      = kwh_avg_month * 12,
      spend_total_ann = kwh_annual * price_elec,
      near_vat_threshold = abs(kwh_avg_month - elec_sim$threshold) <= 10
    ) %>%
    mutate(
      vat_elec_annual   = band_vat_from_qty(kwh_avg_month, price_elec, elec_sim),
      eff_vat_rate_elec = ifelse(spend_total_ann > 0,
                                 vat_elec_annual / spend_total_ann, NA_real_)
    )
  
  elec_bau <- energy_spend$elec %>%
    mutate(
      kwh_bu             = kwh_from_spend(elec_net_month, b_price, b_net_tariff,
                                          b_comp_thr, b_n_comp, b_n_noncomp),
      vat_elec_annual_bu = band_vat_from_qty(kwh_bu, b_price, elec_base)
    ) %>%
    select(ID, vat_elec_annual_bu)
  
  energy_elec_phys <- energy_elec_phys %>%
    left_join(elec_bau, by = "ID") %>%
    mutate(vat_elec_annual_bu = replace_na(vat_elec_annual_bu, 0))
  
  # Step5.3 Piped and bottled gas physical quantities and VAT ----
  energy_gas_phys <- full_join(energy_spend$gas_piped, energy_spend$gas_bottled,
                               by = "ID") %>%
    mutate(
      gas_piped_spend_month   = replace_na(gas_piped_spend_month,   0),
      gas_bottled_spend_month = replace_na(gas_bottled_spend_month, 0),
      gas_piped_m3_month      = gas_piped_spend_month / gas_price_piped,
      gas_piped_m3_annual     = gas_piped_m3_month * 12,
      gas_bottled_kg_month    = gas_bottled_spend_month / gas_price_bottled,
      gas_bottled_kg_annual   = gas_bottled_kg_month * 12,
      gas_piped_spend_ann     = gas_piped_spend_month * 12,
      gas_bottled_spend_ann   = gas_bottled_spend_month * 12
    ) %>%
    mutate(
      vat_gas_piped_ann   = band_vat_from_qty(gas_piped_m3_month, gas_price_piped,
                                              gas_sim),
      vat_gas_bottled_ann = gas_bottled_spend_ann * rate_bottled /
        (1 + rate_bottled),
      gas_total_vat_ann   = vat_gas_piped_ann + vat_gas_bottled_ann,
      vat_gas_piped_ann_bu   = gas_piped_spend_ann * b_rate_piped /
        (1 + b_rate_piped),
      vat_gas_bottled_ann_bu = gas_bottled_spend_ann * b_rate_bottled /
        (1 + b_rate_bottled),
      gas_total_vat_ann_bu   = vat_gas_piped_ann_bu + vat_gas_bottled_ann_bu
    )
  
  # Step5.4 Fiscal simulation at household level ----
  fiscal_simulation <- final_2025 %>%
    select(ID, dec_exp, hh_size, weight, ec, ec_cash) %>%
    left_join(hh_vat %>% select(ID, current_vat, sim_vat, total_expenditure),
              by = "ID") %>%
    left_join(energy_elec_phys %>%
                select(ID, vat_elec_annual, vat_elec_annual_bu, spend_total_ann),
              by = "ID") %>%
    left_join(energy_gas_phys %>%
                select(ID, gas_total_vat_ann, gas_total_vat_ann_bu,
                       gas_piped_spend_ann, gas_bottled_spend_ann),
              by = "ID") %>%
    mutate(
      vat_elec_annual       = replace_na(vat_elec_annual,       0),
      vat_elec_annual_bu    = replace_na(vat_elec_annual_bu,    0),
      gas_total_vat_ann     = replace_na(gas_total_vat_ann,     0),
      gas_total_vat_ann_bu  = replace_na(gas_total_vat_ann_bu,  0),
      gas_piped_spend_ann   = replace_na(gas_piped_spend_ann,   0),
      gas_bottled_spend_ann = replace_na(gas_bottled_spend_ann, 0),
      spend_total_ann       = replace_na(spend_total_ann,       0),
      current_vat           = replace_na(current_vat,           0),
      sim_vat               = replace_na(sim_vat,               0),
      total_expenditure     = replace_na(total_expenditure,     0),
      total_vat_corrected     = current_vat + vat_elec_annual_bu + gas_total_vat_ann_bu,
      total_vat_sim_corrected = sim_vat     + vat_elec_annual    + gas_total_vat_ann,
      ec_annual      = ec      * 12,
      ec_cash_annual = ec_cash * 12,
      etr_corrected     = ifelse(ec_annual > 0,
                                 total_vat_corrected     / ec_annual, NA_real_),
      etr_sim_corrected = ifelse(ec_annual > 0,
                                 total_vat_sim_corrected / ec_annual, NA_real_)
    )
  
  # Step5.5 ETR and decile tables ----
  etr_table_corrected <- fiscal_simulation %>%
    group_by(dec_exp) %>%
    summarise(
      mean_ec_annual     = weighted.mean(ec_annual,               weight, na.rm = TRUE),
      mean_total_vat     = weighted.mean(total_vat_corrected,     weight, na.rm = TRUE),
      mean_total_vat_sim = weighted.mean(total_vat_sim_corrected, weight, na.rm = TRUE),
      etr_baseline_pct   = round(weighted.mean(etr_corrected,     weight,
                                               na.rm = TRUE) * 100, 2),
      etr_simulation_pct = round(weighted.mean(etr_sim_corrected, weight,
                                               na.rm = TRUE) * 100, 2),
      .groups = "drop"
    ) %>%
    mutate(etr_change_pp = round(etr_simulation_pct - etr_baseline_pct, 3))
  
  decile_table_corrected <- fiscal_simulation %>%
    group_by(dec_exp) %>%
    summarise(
      households_sample   = n(),
      households_weighted = round(sum(weight), 0),
      mean_ec_month       = round(weighted.mean(ec, weight, na.rm = TRUE), 0),
      mean_ec_percapita   = round(weighted.mean(ec / hh_size, weight, na.rm = TRUE), 0),
      mean_vat_non_energy = round(weighted.mean(current_vat, weight, na.rm = TRUE), 0),
      mean_vat_elec_bu    = round(weighted.mean(vat_elec_annual_bu, weight, na.rm = TRUE), 0),
      mean_vat_elec       = round(weighted.mean(vat_elec_annual, weight, na.rm = TRUE), 0),
      mean_vat_gas_bu     = round(weighted.mean(gas_total_vat_ann_bu, weight, na.rm = TRUE), 0),
      mean_vat_gas        = round(weighted.mean(gas_total_vat_ann, weight, na.rm = TRUE), 0),
      mean_vat_total      = round(weighted.mean(total_vat_corrected, weight, na.rm = TRUE), 0),
      etr_baseline_pct    = round(weighted.mean(etr_corrected, weight, na.rm = TRUE) * 100, 2),
      etr_simulation_pct  = round(weighted.mean(etr_sim_corrected, weight, na.rm = TRUE) * 100, 2),
      etr_change_pp       = round(
        weighted.mean(etr_sim_corrected, weight, na.rm = TRUE) * 100 -
          weighted.mean(etr_corrected,   weight, na.rm = TRUE) * 100, 3),
      .groups = "drop"
    )
  
  hh_vat_corrected <- fiscal_simulation %>%
    select(ID, dec_exp, hh_size, weight, ec_annual, ec_cash_annual,
           current_vat, sim_vat, vat_elec_annual, vat_elec_annual_bu,
           gas_total_vat_ann, gas_total_vat_ann_bu,
           spend_total_ann, gas_piped_spend_ann, gas_bottled_spend_ann,
           total_vat_corrected, total_vat_sim_corrected,
           etr_corrected, etr_sim_corrected)
  
  elec_phys_by_decile <- energy_elec_phys %>%
    left_join(final_2025 %>% select(ID, dec_exp, weight), by = "ID") %>%
    group_by(dec_exp) %>%
    summarise(
      mean_kwh_month     = round(weighted.mean(kwh_avg_month, weight, na.rm = TRUE), 1),
      mean_spend_annual  = round(weighted.mean(spend_total_ann, weight, na.rm = TRUE), 0),
      mean_vat_bu_annual = round(weighted.mean(vat_elec_annual_bu, weight, na.rm = TRUE), 0),
      mean_vat_annual    = round(weighted.mean(vat_elec_annual, weight, na.rm = TRUE), 0),
      mean_eff_rate_pct  = round(weighted.mean(eff_vat_rate_elec, weight,
                                               na.rm = TRUE) * 100, 2),
      hh_with_elec       = n(),
      .groups = "drop"
    )
  
  gas_phys_by_decile <- energy_gas_phys %>%
    left_join(final_2025 %>% select(ID, dec_exp, weight), by = "ID") %>%
    group_by(dec_exp) %>%
    summarise(
      mean_m3_piped_month    = round(weighted.mean(gas_piped_m3_month, weight, na.rm = TRUE), 1),
      mean_vat_piped_bu_ann  = round(weighted.mean(vat_gas_piped_ann_bu, weight, na.rm = TRUE), 0),
      mean_vat_piped_ann     = round(weighted.mean(vat_gas_piped_ann, weight, na.rm = TRUE), 0),
      mean_vat_bottled_ann   = round(weighted.mean(vat_gas_bottled_ann, weight, na.rm = TRUE), 0),
      mean_vat_gas_total_bu  = round(weighted.mean(gas_total_vat_ann_bu, weight, na.rm = TRUE), 0),
      mean_vat_gas_total_ann = round(weighted.mean(gas_total_vat_ann, weight, na.rm = TRUE), 0),
      .groups = "drop"
    )
  
  # Step5.6 Printout (diagnostic only) ----
  if (verbose) {
    fs <- fiscal_simulation
    w_mln <- function(x) round(sum(x * fs$weight, na.rm = TRUE) / 1e6, 1)
    cat("\nEnergy VAT, year ", year, " (weighted, million LCU):\n", sep = "")
    cat("  Electricity baseline / simulation:", w_mln(fs$vat_elec_annual_bu), "/",
        w_mln(fs$vat_elec_annual), "\n")
    cat("  Gas total baseline / simulation:  ", w_mln(fs$gas_total_vat_ann_bu), "/",
        w_mln(fs$gas_total_vat_ann), "\n")
    cat("  Total corrected baseline / simulation:", w_mln(fs$total_vat_corrected), "/",
        w_mln(fs$total_vat_sim_corrected), "\n")
    cat("  Electricity rule:", elec_sim$source, "\n")
    cat("  Piped gas rule:  ", gas_sim$source, "\n")
  }
  
  list(elec_rules             = rules$elec,
       gas_rules              = rules$gas,
       energy_elec_phys       = energy_elec_phys,
       energy_gas_phys        = energy_gas_phys,
       fiscal_simulation      = fiscal_simulation,
       hh_vat_corrected       = hh_vat_corrected,
       etr_table_corrected    = etr_table_corrected,
       decile_table_corrected = decile_table_corrected,
       elec_phys_by_decile    = elec_phys_by_decile,
       gas_phys_by_decile     = gas_phys_by_decile)
}


# =============================================================================
# PART 3 - TABLES (old 04): purchasing power, basket, ETR decomposed, fiscal
# No Excel here (see VAT_Export.R).
# =============================================================================


# Step6 TABLES FOR ONE YEAR (old 04) ----

vat_tables_year <- function(long_coicop_2025, final_2025, hh_vat_corrected,
                            fiscal_simulation, energy_elec_phys,
                            energy_gas_phys, year) {
  
  # Step6.1 Purchasing power by household (old 04, Step 11.1) ----
  purchasing_power_hh <- hh_vat_corrected %>%
    mutate(
      vat_change_annual = total_vat_sim_corrected - total_vat_corrected,
      pp_impact_pct     = ifelse(ec_annual > 0,
                                 -vat_change_annual / ec_annual * 100,
                                 NA_real_)
    )
  
  # Step6.2 Purchasing power by decile and national row (old 04, 11.2-11.3) ----
  pp_summary <- function(d) {
    d %>% summarise(
      mean_ec_annual_lcu    = round(weighted.mean(ec_annual, weight, na.rm = TRUE), 0),
      mean_vat_baseline_lcu = round(weighted.mean(total_vat_corrected, weight, na.rm = TRUE), 0),
      mean_vat_sim_lcu      = round(weighted.mean(total_vat_sim_corrected, weight, na.rm = TRUE), 0),
      mean_vat_change_lcu   = round(weighted.mean(vat_change_annual, weight, na.rm = TRUE), 0),
      pp_impact_pct         = round(weighted.mean(pp_impact_pct, weight, na.rm = TRUE), 3),
      etr_baseline_pct      = round(weighted.mean(etr_corrected, weight, na.rm = TRUE) * 100, 2),
      etr_simulation_pct    = round(weighted.mean(etr_sim_corrected, weight, na.rm = TRUE) * 100, 2),
      etr_change_pp         = round(
        weighted.mean(etr_sim_corrected, weight, na.rm = TRUE) * 100 -
          weighted.mean(etr_corrected,   weight, na.rm = TRUE) * 100, 3),
      .groups = "drop"
    )
  }
  
  purchasing_power_table <- purchasing_power_hh %>%
    group_by(dec_exp) %>%
    pp_summary() %>%
    mutate(dec_exp = as.character(dec_exp)) %>%
    bind_rows(purchasing_power_hh %>% pp_summary() %>%
                mutate(dec_exp = "National", .before = 1))
  
  # Step6.3 Consumption basket by decile (old 04, Step 12) ----
  basket_hh <- long_coicop_2025 %>%
    group_by(ID, coicop_cat) %>%
    summarise(
      cost_annual_division = sum(cost_annual, na.rm = TRUE),
      vat_annual_division  = sum(vat_amount,  na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(final_2025 %>% select(ID, dec_exp, weight, ec), by = "ID") %>%
    mutate(ec_annual = ec * 12)
  
  basket_by_decile <- basket_hh %>%
    group_by(dec_exp, coicop_cat) %>%
    summarise(
      mean_cost_annual = weighted.mean(cost_annual_division, weight, na.rm = TRUE),
      mean_vat_annual  = weighted.mean(vat_annual_division,  weight, na.rm = TRUE),
      mean_ec_annual   = weighted.mean(ec_annual,            weight, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      budget_share_pct = round(mean_cost_annual / mean_ec_annual * 100, 2),
      vat_share_pct    = round(mean_vat_annual  / mean_ec_annual * 100, 2)
    )
  
  basket_wide_budget <- basket_by_decile %>%
    select(coicop_cat, dec_exp, budget_share_pct) %>%
    pivot_wider(names_from = dec_exp, values_from = budget_share_pct,
                names_prefix = "D") %>%
    arrange(coicop_cat)
  
  basket_wide_vat <- basket_by_decile %>%
    select(coicop_cat, dec_exp, vat_share_pct) %>%
    pivot_wider(names_from = dec_exp, values_from = vat_share_pct,
                names_prefix = "D") %>%
    arrange(coicop_cat)
  
  consumption_basket <- basket_wide_budget %>%
    rename_with(~ paste0(.x, "_budget_share"), -coicop_cat) %>%
    left_join(basket_wide_vat %>%
                rename_with(~ paste0(.x, "_vat_share"), -coicop_cat),
              by = "coicop_cat")
  
  # # Step6.4 ETR decomposed by division and decile (old 04) ----
  # etr_decomposed <- long_coicop_2025 %>%
  #   left_join(final_2025 %>% select(ID, dec_exp, ec), by = "ID") %>%
  #   mutate(ec_annual = ec * 12) %>%
  #   group_by(dec_exp, coicop_cat) %>%
  #   summarise(
  #     vat_annual_div     = weighted.mean(vat_amount,     weight, na.rm = TRUE),
  #     sim_vat_annual_div = weighted.mean(sim_vat_amount, weight, na.rm = TRUE),
  #     ec_annual_mean     = weighted.mean(ec_annual,      weight, na.rm = TRUE),
  #     .groups = "drop"
  #   ) %>%
  #   mutate(
  #     etr_contribution_baseline_pct = round(vat_annual_div     / ec_annual_mean * 100, 3),
  #     etr_contribution_sim_pct      = round(sim_vat_annual_div / ec_annual_mean * 100, 3)
  #   )
  # Step6.4 ETR decomposed by division and decile (old 04) ----
  # Drop columns that the join would duplicate (dec_exp, ec, ec_annual)
  long_nodup <- long_coicop_2025 %>%
    dplyr::select(-dplyr::any_of(c("dec_exp", "ec", "ec_annual")))
  
  etr_decomposed <- long_nodup %>%
    dplyr::left_join(final_2025 %>% dplyr::select(ID, dec_exp, ec), by = "ID") %>%
    dplyr::mutate(ec_annual = ec * 12) %>%
    dplyr::group_by(dec_exp, coicop_cat) %>%
    dplyr::summarise(
      vat_annual_div     = weighted.mean(vat_amount,     weight, na.rm = TRUE),
      sim_vat_annual_div = weighted.mean(sim_vat_amount, weight, na.rm = TRUE),
      ec_annual_mean     = weighted.mean(ec_annual,      weight, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      etr_contribution_baseline_pct = round(vat_annual_div     / ec_annual_mean * 100, 3),
      etr_contribution_sim_pct      = round(sim_vat_annual_div / ec_annual_mean * 100, 3)
    )
  
  
  
  # Bug fix (v2): baseline column uses baseline energy VAT
  energy_decomposed <- fiscal_simulation %>%
    group_by(dec_exp) %>%
    summarise(
      vat_annual_div     = weighted.mean(vat_elec_annual_bu, weight, na.rm = TRUE),
      sim_vat_annual_div = weighted.mean(vat_elec_annual,    weight, na.rm = TRUE),
      ec_annual_mean     = weighted.mean(ec_annual,          weight, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      coicop_cat                    = "A.04.ELEC",
      etr_contribution_baseline_pct = round(vat_annual_div     / ec_annual_mean * 100, 3),
      etr_contribution_sim_pct      = round(sim_vat_annual_div / ec_annual_mean * 100, 3)
    )
  
  gas_decomposed <- fiscal_simulation %>%
    group_by(dec_exp) %>%
    summarise(
      vat_annual_div     = weighted.mean(gas_total_vat_ann_bu, weight, na.rm = TRUE),
      sim_vat_annual_div = weighted.mean(gas_total_vat_ann,    weight, na.rm = TRUE),
      ec_annual_mean     = weighted.mean(ec_annual,            weight, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      coicop_cat                    = "A.04.GAS",
      etr_contribution_baseline_pct = round(vat_annual_div     / ec_annual_mean * 100, 3),
      etr_contribution_sim_pct      = round(sim_vat_annual_div / ec_annual_mean * 100, 3)
    )
  
  etr_decomposed_full <- bind_rows(etr_decomposed, energy_decomposed,
                                   gas_decomposed) %>%
    arrange(dec_exp, coicop_cat)
  
  etr_decomposed_wide <- etr_decomposed_full %>%
    select(coicop_cat, dec_exp, etr_contribution_baseline_pct) %>%
    pivot_wider(names_from = dec_exp,
                values_from = etr_contribution_baseline_pct,
                names_prefix = "D") %>%
    arrange(coicop_cat)
  
  # Step6.5 Fiscal by division (old 04) ----
  fiscal_by_division <- long_coicop_2025 %>%
    group_by(coicop_cat) %>%
    summarise(
      total_expenditure_mln  = round(sum(cost_annual    * weight, na.rm = TRUE) / 1e6, 1),
      total_vat_baseline_mln = round(sum(vat_amount     * weight, na.rm = TRUE) / 1e6, 1),
      total_vat_sim_mln      = round(sum(sim_vat_amount * weight, na.rm = TRUE) / 1e6, 1),
      .groups = "drop"
    ) %>%
    mutate(
      vat_change_mln   = round(total_vat_sim_mln - total_vat_baseline_mln, 1),
      avg_eff_rate_pct = round(total_vat_baseline_mln / total_expenditure_mln * 100, 2)
    )
  
  w_e <- left_join(energy_elec_phys, final_2025 %>% select(ID, weight), by = "ID")$weight
  w_g <- left_join(energy_gas_phys,  final_2025 %>% select(ID, weight), by = "ID")$weight
  
  energy_rows_fiscal <- tibble(
    coicop_cat = c("A.04.ELEC", "A.04.GAS"),
    total_expenditure_mln = c(
      round(sum(energy_elec_phys$spend_total_ann * w_e, na.rm = TRUE) / 1e6, 1),
      round(sum((energy_gas_phys$gas_piped_spend_ann +
                   energy_gas_phys$gas_bottled_spend_ann) * w_g,
                na.rm = TRUE) / 1e6, 1)
    ),
    total_vat_baseline_mln = c(
      round(sum(energy_elec_phys$vat_elec_annual_bu * w_e, na.rm = TRUE) / 1e6, 1),
      round(sum(energy_gas_phys$gas_total_vat_ann_bu * w_g, na.rm = TRUE) / 1e6, 1)
    ),
    total_vat_sim_mln = c(
      round(sum(energy_elec_phys$vat_elec_annual  * w_e, na.rm = TRUE) / 1e6, 1),
      round(sum(energy_gas_phys$gas_total_vat_ann * w_g, na.rm = TRUE) / 1e6, 1)
    )
  ) %>%
    mutate(
      vat_change_mln   = round(total_vat_sim_mln - total_vat_baseline_mln, 1),
      avg_eff_rate_pct = round(total_vat_baseline_mln / total_expenditure_mln * 100, 2)
    )
  
  fiscal_by_division <- bind_rows(fiscal_by_division, energy_rows_fiscal) %>%
    arrange(coicop_cat) %>%
    mutate(Year = as.integer(year), .before = 1)
  
  # Step6.6 Fiscal by code (old 04) ----
  fiscal_by_code <- long_coicop_2025 %>%
    group_by(coicop_cat, coicop_code, label_en, row_type, vat_rate, sim_vat_rate) %>%
    summarise(
      total_expenditure_mln  = round(sum(cost_annual    * weight, na.rm = TRUE) / 1e6, 1),
      total_vat_baseline_mln = round(sum(vat_amount     * weight, na.rm = TRUE) / 1e6, 1),
      total_vat_sim_mln      = round(sum(sim_vat_amount * weight, na.rm = TRUE) / 1e6, 1),
      .groups = "drop"
    ) %>%
    mutate(
      vat_change_mln = round(total_vat_sim_mln - total_vat_baseline_mln, 1),
      vat_rate_pct   = round(vat_rate     * 100, 1),
      sim_rate_pct   = round(sim_vat_rate * 100, 1)
    ) %>%
    arrange(coicop_cat, coicop_code)
  
  list(purchasing_power_hh    = purchasing_power_hh,
       purchasing_power_table = purchasing_power_table,
       basket_hh              = basket_hh,
       basket_by_decile       = basket_by_decile,
       basket_wide_budget     = basket_wide_budget,
       basket_wide_vat        = basket_wide_vat,
       consumption_basket     = consumption_basket,
       etr_decomposed         = etr_decomposed,
       energy_decomposed      = energy_decomposed,
       gas_decomposed         = gas_decomposed,
       etr_decomposed_full    = etr_decomposed_full,
       etr_decomposed_wide    = etr_decomposed_wide,
       energy_rows_fiscal     = energy_rows_fiscal,
       fiscal_by_division     = fiscal_by_division,
       fiscal_by_code         = fiscal_by_code)
}

# =============================================================================
# PART 4 - FISCAL PROJECTION (old 05)
# Same calculations, rounding and checks as 05_Fiscal_Projection.R (v5).
# No Excel here. Export: vat_export_projection() in VAT_Export.R.
#
# Input fiscal_year_inputs: Year, coicop_cat, vat_change_mln,
#   total_vat_baseline_mln, total_vat_sim_mln (one block per policy year,
#   starting in the base year of growth_inputs).
# =============================================================================


# Step7 ANNUAL INPUTS FOR ALL YEARS (same path as the app) ----
# Runs mapping, energy and tables for each year and stacks fiscal_by_division.
# Used by 05_Fiscal_Projection.R (v6) so the standalone projection matches the app.

vat_fiscal_inputs_all_years <- function(years, ep_sim, ep_base,
                                        first_reform_year = get("first_reform_year", envir = environment(vat_fiscal_inputs_all_years)),
                                        verbose = FALSE) {
  years <- sort(as.integer(years))
  dplyr::bind_rows(lapply(years, function(yy) {
    ep_s <- if (is.list(ep_sim))  ep_sim[[as.character(yy)]]  else ep_sim
    ep_b <- if (is.list(ep_base)) ep_base[[as.character(yy)]] else ep_base
    s <- vat_simulate_year(yy, ep_sim = ep_s, ep_base = ep_b,
                           dist_params = NULL, with_dist = FALSE,
                           first_reform_year = first_reform_year,
                           verbose = verbose)
    s$tb$fiscal_by_division
  }))
}



# Step7.1 PROJECTION ----

vat_project_fiscal <- function(fiscal_year_inputs, ref_file, year_rates_file,
                               price_basis = "nominal",
                               projection_params_by_year = NULL,
                               verbose = TRUE, scenario_year_tabs = NULL,
                               scenario_nonenergy_timing = NULL,
                               scenario_nonenergy_parts = NULL) {
  
  # Step7.1.1 Checks and price basis ----
  if (!price_basis %in% c("constant_2025", "nominal")) {
    stop("price_basis must be \"constant_2025\" or \"nominal\"", call. = FALSE)
  }
  if (!file.exists(ref_file)) stop("Consolidated model workbook not found: ", ref_file, call. = FALSE)
  if (is.null(scenario_year_tabs) && !file.exists(year_rates_file)) stop("Year-tab workbook not found: ", year_rates_file, call. = FALSE)
  if (verbose) cat("\nPrice basis:", price_basis, "\n")
  
  # Step7.1.2 Projection parameters and HFCE growth ----
  pp <- as.data.frame(readxl::read_excel(ref_file, sheet = "projection_parameters"))
  
  growth <- as.data.frame(readxl::read_excel(ref_file, sheet = "growth_inputs"))
  if (!all(c("year", "hfce_nominal_bil_lcu") %in% names(growth))) {
    stop("growth_inputs must have columns: year, hfce_nominal_bil_lcu", call. = FALSE)
  }
  growth$year <- suppressWarnings(as.integer(growth$year))
  growth$hfce_nominal_bil_lcu <- suppressWarnings(as.numeric(growth$hfce_nominal_bil_lcu))
  growth <- growth[order(growth$year), , drop = FALSE]
  
  if (anyNA(growth$year) || anyDuplicated(growth$year) ||
      !identical(growth$year, seq.int(min(growth$year), max(growth$year))) ||
      anyNA(growth$hfce_nominal_bil_lcu) || any(growth$hfce_nominal_bil_lcu <= 0)) {
    stop("growth_inputs: years must be consecutive and unique, and HFCE levels must be positive",
         call. = FALSE)
  }
  
  growth$growth_factor <- c(1, tail(growth$hfce_nominal_bil_lcu, -1) /
                              head(growth$hfce_nominal_bil_lcu, -1))
  growth$cum_index     <- cumprod(growth$growth_factor)
  
  forecast_years <- growth$year
  base_year      <- min(growth$year)
  
  if (verbose) {
    cat("\nYear-specific HFCE growth (base year = 1):\n")
    print(growth[, c("year", "hfce_nominal_bil_lcu", "growth_factor", "cum_index")],
          row.names = FALSE)
  }
  
  # Step7.1.3 Fiscal inputs ----
  fiscal_year_inputs <- as.data.frame(fiscal_year_inputs)
  
  req <- c("Year", "coicop_cat", "vat_change_mln", "total_vat_baseline_mln", "total_vat_sim_mln")
  if (!all(req %in% names(fiscal_year_inputs))) {
    stop("fiscal_year_inputs missing: ",
         paste(setdiff(req, names(fiscal_year_inputs)), collapse = ", "), call. = FALSE)
  }
  fiscal_year_inputs$Year <- as.integer(fiscal_year_inputs$Year)
  
  if (anyDuplicated(fiscal_year_inputs[c("Year", "coicop_cat")])) {
    stop("Duplicate Year / coicop_cat in fiscal_year_inputs", call. = FALSE)
  }
  if (!all(fiscal_year_inputs$Year %in% growth$year)) {
    stop("Fiscal input year missing in growth_inputs", call. = FALSE)
  }
  if (min(fiscal_year_inputs$Year) != base_year) {
    stop("Annual simulation inputs must begin in base year ", base_year, call. = FALSE)
  }
  if (!all(forecast_years[forecast_years <= max(fiscal_year_inputs$Year)] %in%
           fiscal_year_inputs$Year)) {
    stop("Fiscal policy simulations are missing one or more years", call. = FALSE)
  }
  
  if (max(fiscal_year_inputs$Year) < max(forecast_years)) {
    last_input_year <- max(fiscal_year_inputs$Year)
    last_rows    <- fiscal_year_inputs[fiscal_year_inputs$Year == last_input_year, , drop = FALSE]
    future_years <- forecast_years[forecast_years > last_input_year]
    warning("Policy inputs end in ", last_input_year, "; held flat for ",
            paste(future_years, collapse = ", "), call. = FALSE)
    fiscal_year_inputs <- dplyr::bind_rows(
      fiscal_year_inputs,
      dplyr::bind_rows(lapply(future_years, function(yy) transform(last_rows, Year = yy)))
    )
  }
  
  # Step7.1.4 Macro parameters by year ----
  years_needed <- sort(unique(forecast_years))
  if (is.null(projection_params_by_year) ||
      !all(years_needed %in% unique(as.integer(projection_params_by_year$Year)))) {
    projection_params_by_year <- dplyr::bind_rows(lapply(
      years_needed, function(yy) transform(pp, Year = yy)))
    if (verbose) message("projection_params_by_year rebuilt for years: ",
                         paste(years_needed, collapse = ", "))
  }
  projection_params_by_year <- as.data.frame(projection_params_by_year)
  
  val_for <- function(yy, name, variant = "ALL") {
    v <- suppressWarnings(as.numeric(projection_params_by_year$value[
      projection_params_by_year$Year == yy &
        projection_params_by_year$parameter == name &
        as.character(projection_params_by_year$variant) == variant]))
    if (length(v) != 1 || !is.finite(v)) {
      stop("Missing/invalid fiscal parameter for ", yy, ": ", name, " / ", variant, call. = FALSE)
    }
    v
  }
  
  variants   <- c("Lower", "Middle", "Upper")
  components <- c("Non-energy", "Electricity", "Gas")
  
  scaling <- dplyr::bind_rows(lapply(forecast_years, function(yy) {
    dplyr::bind_rows(lapply(variants, function(v) {
      ir <- val_for(yy, "imputed_rent_pct")
      op <- val_for(yy, "own_production_pct")
      fi <- val_for(yy, "fisim_pct", v)
      sf <- val_for(yy, "raw_factor") * (1 - (ir + op + fi) / 100)
      cf <- 1 - val_for(yy, "compliance_gap_pct") / 100
      en <- val_for(yy, "energy_scale_toggle")
      if (sf <= 0 || cf < 0 || !en %in% c(0, 1)) {
        stop("Invalid fiscal assumptions for ", yy, " / ", v, call. = FALSE)
      }
      data.frame(Year = yy, Variant = v,
                 Scaling_factor = sf, Compliance_factor = cf,
                 Energy_scale_toggle = en, FISIM_pct = fi)
    }))
  }))
  
  # Shared component mapping for timing validation and annual HBS changes.
  comp_of <- function(code) {
    ifelse(code == "A.04.ELEC", "Electricity",
           ifelse(code == "A.04.GAS", "Gas", "Non-energy"))
  }
  
  # Group-level inputs are calculated from the same mapped annual scenario.
  if (!is.null(scenario_nonenergy_parts)) {
    if (is.null(scenario_year_tabs) || !is.null(scenario_nonenergy_timing) ||
        !is.list(scenario_nonenergy_parts) ||
        !setequal(names(scenario_nonenergy_parts), as.character(forecast_years)) ||
        anyDuplicated(names(scenario_nonenergy_parts)))
      stop("Supply one timing decomposition per forecast year with active scenario tabs", call. = FALSE)
  }
  # Step7.1.5 Timing factors from the year tabs ----
  read_timing_year <- function(yy) {
    sh <- paste0("VAT_RATES_", yy)
    if (!is.null(scenario_year_tabs)) {
      d <- scenario_year_tabs[[as.character(yy)]]
      if (is.null(d)) stop("Active scenario missing ", sh, call. = FALSE)
    } else {
      if (!sh %in% readxl::excel_sheets(year_rates_file)) {
        stop("Sheet missing in year-tab workbook: ", sh, call. = FALSE)
      }
      d <- as.data.frame(readxl::read_excel(year_rates_file, sheet = sh))
    }
    need <- c("coicop", "reform_group", "reform_in_scope", "timing_factor")
    miss <- setdiff(need, names(d))
    if (length(miss)) stop("Year tab ", sh, " missing columns: ", paste(miss, collapse = ", "),
                           call. = FALSE)
    
    in_scope <- !is.na(d$reform_in_scope) &
      trimws(as.character(d$reform_in_scope)) == "Yes"
    tf       <- suppressWarnings(as.numeric(d$timing_factor))
    grp      <- trimws(as.character(d$reform_group))
    
    one_value <- function(sel, what, component) {
      sel <- which(!is.na(sel) & sel)
      
      # A genuine no-reform component needs no timing metadata. Only allow
      # zero as a fallback if every reported fiscal row has zero change.
      # Never mask a simulated reform whose timing information is missing.
      if (!length(sel)) {
        f <- fiscal_year_inputs[
          fiscal_year_inputs$Year == yy &
            fiscal_year_inputs$coicop_cat != "TOTAL", , drop = FALSE]
        f <- f[which(comp_of(f$coicop_cat) == component), , drop = FALSE]
        check_cols <- c("vat_change_mln", "total_vat_baseline_mln", "total_vat_sim_mln")
        values <- as.matrix(f[, check_cols, drop = FALSE])
        no_change <- nrow(f) > 0L && all(is.finite(values)) &&
          all(abs(f$vat_change_mln) <= 1e-9) &&
          all(abs(f$total_vat_sim_mln - f$total_vat_baseline_mln) <= 1e-9)
        if (no_change) return(0)
        stop("No in-scope timing rows for ", what, " in ", sh,
             ", but zero VAT change cannot be verified. Check reform scope, ",
             "timing metadata and baseline/simulation rates or energy rules.",
             call. = FALSE)
      }
      
      v <- unique(tf[sel])
      if (length(v) != 1L || !is.finite(v)) {
        stop("Timing factor for ", what, " in ", sh, " is missing or not unique: ",
             paste(v, collapse = ", "), call. = FALSE)
      }
      v
    }
    
    if (is.null(scenario_year_tabs)) {
      # Standalone legacy workbook path: preserve the original group selection.
      nonenergy <- one_value(in_scope & grp == "Whole products", "non-energy (Whole products)", "Non-energy")
      electricity <- one_value(in_scope & grp == "Electricity (threshold)", "electricity", "Electricity")
      gas <- one_value(in_scope & grp == "Gas (threshold)", "piped gas", "Gas")
    } else {
      # For imported scenarios, use the resolved timing from actual VAT mapping.
      candidates <- vat_scenario_nonenergy_rows(d)
      if (!is.null(scenario_nonenergy_parts)) {
        p <- scenario_nonenergy_parts[[as.character(yy)]]
        if (!is.data.frame(p) || !all(c("Year", "Timing_Factor", "Raw_HBS_Change_Mln") %in% names(p)) ||
            anyNA(p$Year) || any(p$Year != yy) || anyDuplicated(p$Timing_Factor) ||
            any(!is.finite(p$Timing_Factor)) || any(!is.finite(p$Raw_HBS_Change_Mln)) ||
            any(!p$Timing_Factor %in% tf[candidates]))
          stop("Invalid non-energy timing decomposition for ", yy, call. = FALSE)
        nonenergy <- if (nrow(p) > 1L) NA_real_ else if (nrow(p) == 1L) p$Timing_Factor[1L] else
          one_value(rep(FALSE, nrow(d)), "non-energy", "Non-energy")
      } else if (!is.null(scenario_nonenergy_timing)) {
        if (!as.character(yy) %in% names(scenario_nonenergy_timing))
          stop("Missing resolved non-energy timing for ", yy, call. = FALSE)
        chosen <- unname(scenario_nonenergy_timing[as.character(yy)])
        if (!is.na(chosen) && !chosen %in% tf[candidates])
          stop("Resolved non-energy timing not found in active workbook for ", yy, call. = FALSE)
        sel <- candidates[!is.na(chosen) & tf[candidates] == chosen]
      } else {
        sel <- candidates
      }
      if (is.null(scenario_nonenergy_parts))
        nonenergy <- one_value(seq_len(nrow(d)) %in% sel, "non-energy", "Non-energy")
      # Only the physical utility rows drive the separate energy calculation.
      # Their COICOP diary counterparts are valid but do not set utility timing.
      electricity <- one_value(in_scope & d$type == "utilities" & as.character(d$coicop) == "1",
                               "electricity", "Electricity")
      gas <- one_value(in_scope & d$type == "utilities" & as.character(d$coicop) == "7",
                       "piped gas", "Gas")
    }
    data.frame(
      Year = yy,
      Component = components,
      Timing_Factor = c(nonenergy, electricity, gas),
      stringsAsFactors = FALSE
    )
  }
  
  timing_tbl <- dplyr::bind_rows(lapply(forecast_years, read_timing_year))
  
  if (any(timing_tbl$Timing_Factor < 0 | timing_tbl$Timing_Factor > 1, na.rm = TRUE)) {
    stop("Timing factors outside 0-1 in year tabs", call. = FALSE)
  }
  for (cn in components) {
    tf_c <- timing_tbl$Timing_Factor[timing_tbl$Component == cn]
    if (is.null(scenario_year_tabs) && any(diff(tf_c) < 0)) {
      stop("Timing factor for ", cn, " falls after the reform starts; check year tabs", call. = FALSE)
    }
  }
  
  if (verbose) {
    cat("\nTiming factors read from active year tabs:\n")
    print(tidyr::pivot_wider(timing_tbl, names_from = Year, values_from = Timing_Factor),
          row.names = FALSE)
  }
  
  # Step7.1.6 Allocate annual HBS changes to components ----
  annual_hbs <- fiscal_year_inputs %>%
    dplyr::filter(coicop_cat != "TOTAL") %>%
    dplyr::mutate(Component = comp_of(coicop_cat)) %>%
    dplyr::group_by(Year, Component) %>%
    dplyr::summarise(
      HBS_Baseline_Mln   = sum(total_vat_baseline_mln, na.rm = TRUE),
      HBS_Simulation_Mln = sum(total_vat_sim_mln,      na.rm = TRUE),
      HBS_Change_Mln     = sum(vat_change_mln,         na.rm = TRUE),
      .groups = "drop"
    ) %>%
    tidyr::complete(
      Year = forecast_years,
      Component = components,
      fill = list(HBS_Baseline_Mln = 0, HBS_Simulation_Mln = 0, HBS_Change_Mln = 0)
    )
  
  # Keep legacy rounded division totals for single-factor cases to preserve
  # existing results. Mixed cases use exact mapped contributions before rounding;
  # never normalise by the net change (it can be zero with opposing reforms).
  timing_detail <- dplyr::bind_rows(lapply(seq_len(nrow(annual_hbs)), function(i) {
    h <- annual_hbs[i, , drop = FALSE]
    yy <- h$Year[1L]; cn <- h$Component[1L]
    tf <- timing_tbl$Timing_Factor[timing_tbl$Year == yy & timing_tbl$Component == cn]
    p <- if (cn == "Non-energy" && !is.null(scenario_nonenergy_parts))
      scenario_nonenergy_parts[[as.character(yy)]] else NULL
    mixed <- !is.null(p) && nrow(p) > 1L
    if (mixed) {
      # Each published division change is a difference of two rounded amounts.
      # Its error relative to the unrounded difference is at most 0.1 million.
      n_div <- sum(fiscal_year_inputs$Year == yy & fiscal_year_inputs$coicop_cat != "TOTAL" &
                     comp_of(fiscal_year_inputs$coicop_cat) == cn, na.rm = TRUE)
      if (abs(sum(p$Raw_HBS_Change_Mln) - h$HBS_Change_Mln) > 0.100001 * n_div + 1e-7)
        stop("Timing decomposition does not reconcile with reported VAT for ", yy, call. = FALSE)
      raw <- p$Raw_HBS_Change_Mln
      used <- raw
      tf <- p$Timing_Factor
    } else {
      raw <- if (!is.null(p) && nrow(p) == 1L) p$Raw_HBS_Change_Mln else NA_real_
      used <- h$HBS_Change_Mln
    }
    if (any(!is.finite(tf)) || any(!is.finite(used)))
      stop("Missing timing or VAT changes for ", yy, " / ", cn, call. = FALSE)
    data.frame(Year = yy, Component = cn, Timing_Factor = tf,
               Raw_HBS_Change_Mln = raw, HBS_Change_Mln = used,
               Timing_Adjusted_HBS_Mln = used * tf,
               Precision = if (mixed) "Unrounded mapped effects" else "Existing rounded division totals")
  }))
  
  if (verbose && anyNA(timing_tbl$Timing_Factor)) {
    cat("\nTiming-group breakdown (million LCU):\n")
    print(timing_detail, row.names = FALSE)
  }
  
  # Step7.1.7 Project each component ----
  project_component <- function(variant, component) {
    base <- annual_hbs[annual_hbs$Component == component,
                       c("Year", "HBS_Baseline_Mln", "HBS_Simulation_Mln", "HBS_Change_Mln")]
    base <- base[match(forecast_years, base$Year), , drop = FALSE]
    
    setting <- scaling[scaling$Variant == variant, , drop = FALSE]
    setting <- setting[match(forecast_years, setting$Year), , drop = FALSE]
    
    tt <- timing_tbl[timing_tbl$Component == component, , drop = FALSE]
    tt <- tt[match(forecast_years, tt$Year), , drop = FALSE]
    
    detail <- timing_detail[timing_detail$Component == component, , drop = FALSE]
    full_hbs <- vapply(forecast_years, function(yy)
      sum(detail$HBS_Change_Mln[detail$Year == yy]), numeric(1))
    timed_hbs <- vapply(forecast_years, function(yy)
      sum(detail$Timing_Adjusted_HBS_Mln[detail$Year == yy]), numeric(1))
    base$HBS_Change_Mln <- full_hbs
    if (anyNA(base$HBS_Change_Mln) || anyNA(setting$Year) || anyNA(timed_hbs)) {
      stop("Missing annual values for ", variant, " / ", component, call. = FALSE)
    }
    
    is_energy <- component != "Non-energy"
    
    sf <- if (is_energy) {
      ifelse(setting$Energy_scale_toggle == 0, 1, setting$Scaling_factor)
    } else {
      setting$Scaling_factor
    }
    cf <- if (is_energy) {
      ifelse(setting$Energy_scale_toggle == 0, 1, setting$Compliance_factor)
    } else {
      setting$Compliance_factor
    }
    tf <- tt$Timing_Factor
    
    after_scaling    <- round(base$HBS_Change_Mln * sf, 1)
    after_compliance <- round(base$HBS_Change_Mln * sf * cf, 1)
    full_effect      <- base$HBS_Change_Mln * sf * cf
    
    price_index <- if (price_basis == "nominal") {
      growth$cum_index[match(forecast_years, growth$year)]
    } else {
      rep(1, length(forecast_years))
    }
    
    # Preserve the exact existing multiplication order for single timing factors.
    # Mixed years apply each factor to its own effect before scaling/aggregation.
    timed_effect <- ifelse(is.na(tf), timed_hbs * sf * cf, full_effect * tf)
    projected_change <- round(timed_effect * price_index, 1)
    
    base_vat_factor <- if (is_energy && setting$Energy_scale_toggle[1] == 0) {
      1
    } else {
      sf[1] * cf[1]
    }
    base_vat_2025  <- base$HBS_Baseline_Mln[1] * base_vat_factor
    projected_base <- round(base_vat_2025 * price_index, 1)
    projected_sim  <- round(projected_base + projected_change, 1)
    
    data.frame(
      Year                         = forecast_years,
      Variant                      = variant,
      Component                    = component,
      HBS_Change_Mln               = round(base$HBS_Change_Mln, 1),
      Scaling_Factor               = round(sf, 3),
      After_Scaling_Mln            = after_scaling,
      Compliance_Factor            = round(cf, 2),
      After_Compliance_Mln         = after_compliance,
      Timing_Factor                = round(tf, 4), # NA means multiple factors; see timing_detail
      Timing_Adjusted_HBS_Mln      = round(timed_hbs, 6),
      After_Timing_Mln              = round(timed_effect, 1),
      Projected_Change_Mln         = projected_change,
      Projected_Baseline_VAT_Mln   = projected_base,
      Projected_Simulation_VAT_Mln = projected_sim
    )
  }
  
  projection_components <- dplyr::bind_rows(lapply(variants, function(v)
    dplyr::bind_rows(lapply(components, function(cn) project_component(v, cn)))))
  
  # Step7.1.8 Totals and summary tables ----
  totals_components <- projection_components %>%
    dplyr::group_by(Year, Variant) %>%
    dplyr::summarise(
      HBS_Change_Mln               = round(sum(HBS_Change_Mln), 1),
      Scaling_Factor               = NA_real_,
      After_Scaling_Mln            = round(sum(After_Scaling_Mln), 1),
      Compliance_Factor            = NA_real_,
      After_Compliance_Mln         = round(sum(After_Compliance_Mln), 1),
      Timing_Factor                = NA_real_,
      Timing_Adjusted_HBS_Mln      = round(sum(Timing_Adjusted_HBS_Mln), 6),
      After_Timing_Mln              = round(sum(After_Timing_Mln), 1),
      Projected_Change_Mln         = round(sum(Projected_Change_Mln), 1),
      Projected_Baseline_VAT_Mln   = round(sum(Projected_Baseline_VAT_Mln), 1),
      Projected_Simulation_VAT_Mln = round(sum(Projected_Simulation_VAT_Mln), 1),
      .groups = "drop"
    ) %>%
    dplyr::mutate(Component = "Total")
  
  projection_summary <- dplyr::bind_rows(projection_components, totals_components) %>%
    dplyr::left_join(growth %>% dplyr::transmute(Year = year,
                                                 HFCE_Bil_LCU  = hfce_nominal_bil_lcu,
                                                 Growth_Factor = round(growth_factor, 4),
                                                 Cum_Index     = round(cum_index, 4)),
                     by = "Year") %>%
    dplyr::select(Year, Variant, Component,
                  HBS_Change_Mln,
                  Scaling_Factor, After_Scaling_Mln,
                  Compliance_Factor, After_Compliance_Mln,
                  Timing_Factor, Timing_Adjusted_HBS_Mln, After_Timing_Mln,
                  HFCE_Bil_LCU, Growth_Factor, Cum_Index,
                  Projected_Change_Mln,
                  Projected_Baseline_VAT_Mln, Projected_Simulation_VAT_Mln) %>%
    dplyr::arrange(Year, factor(Variant, levels = variants),
                   factor(Component, levels = c("Non-energy", "Electricity", "Gas", "Total")))
  
  fiscal_impact_summary <- projection_summary %>%
    dplyr::filter(Component == "Total") %>%
    dplyr::select(Year, Variant,
                  Baseline_VAT_Mln         = Projected_Baseline_VAT_Mln,
                  Simulation_VAT_Mln       = Projected_Simulation_VAT_Mln,
                  Fiscal_Impact_Reform_Mln = Projected_Change_Mln) %>%
    dplyr::arrange(Year, factor(Variant, levels = variants))
  
  fiscal_impact_wide <- fiscal_impact_summary %>%
    dplyr::filter(Variant == "Middle") %>%
    dplyr::select(Year, Baseline_VAT_Mln, Simulation_VAT_Mln, Fiscal_Impact_Reform_Mln) %>%
    tidyr::pivot_longer(-Year, names_to = "Indicator", values_to = "Amount_Mln") %>%
    dplyr::mutate(Indicator = dplyr::recode(Indicator,
                                            Baseline_VAT_Mln         = "1. Baseline VAT Revenue (million LCU)",
                                            Simulation_VAT_Mln       = "2. Simulation VAT Revenue (million LCU)",
                                            Fiscal_Impact_Reform_Mln = "3. Net Fiscal Impact of Reform (million LCU)")) %>%
    tidyr::pivot_wider(names_from = Year, values_from = Amount_Mln)
  
  # Step7.1.9 Notes (for the export) ----
  price_note <- if (price_basis == "nominal") {
    "Nominal: reform effect and baseline VAT multiplied by the cumulative HFCE index (base year = 1)."
  } else {
    "Constant 2025 prices: reform effect and baseline VAT held at 2025 levels (no HFCE index)."
  }
  notes <- data.frame(
    Item = c("Price basis", "Timing rule", "Scaling and compliance",
             "Scope", "Annual inputs", "Limitation"),
    Note = c(
      price_note,
      "Reform effects use each year-tab timing factor before aggregation. A blank component timing factor means mixed timing (see Timing_Breakdown). Single-factor results retain rounded division inputs; mixed non-energy effects use unrounded incremental mapped VAT changes in descending timing-factor order (earlier collections first), with constant gross expenditure. A component with no in-scope timing rows uses 0 only when reported VAT changes are zero.",
      "Scaling = raw factor x (1 - (imputed rent + own production + FISIM)/100); compliance = 1 - compliance gap/100. Energy factors are 1 while the energy scale toggle is 0.",
      "Non-energy, electricity (kWh threshold, 45101 and 1) and piped gas (150 m3 threshold, 45211, 7 and 181132). Bottled LPG (45221) out of scope.",
      paste0("HBS changes simulated separately for each year: ",
             paste(sort(unique(fiscal_year_inputs$Year)), collapse = ", "), "."),
      "Thresholds are tested on average monthly consumption from the household survey, not monthly bills; the effect for households near the threshold may be overstated."
    ),
    stringsAsFactors = FALSE
  )
  
  # Step7.1.10 Identity check ----
  chk_price <- if (price_basis == "nominal") {
    growth$cum_index[match(projection_components$Year, growth$year)]
  } else {
    1
  }
  chk_diff <- abs(projection_components$Projected_Change_Mln -
                    round(projection_components$After_Timing_Mln * chk_price, 1))
  
  if (verbose) {
    cat("\nFiscal projection from", min(forecast_years), "through", max(forecast_years), "\n")
    mid <- projection_summary[projection_summary$Variant == "Middle", ]
    cat("\nMiddle variant, change by component and year (", price_basis, "):\n", sep = "")
    print(mid[, c("Year", "Component", "After_Compliance_Mln", "Timing_Factor",
                  "Projected_Change_Mln")], row.names = FALSE)
    cat(sprintf("\nIdentity check (change = after-timing x price index), max abs diff: %.2f %s\n",
                max(chk_diff, na.rm = TRUE),
                if (max(chk_diff, na.rm = TRUE) <= 0.2) "PASS" else "CHECK"))
  }
  
  list(
    price_basis               = price_basis,
    forecast_years            = forecast_years,
    growth                    = growth,
    scaling                   = scaling,
    timing_tbl                = timing_tbl,
    timing_detail             = timing_detail,
    fiscal_year_inputs        = fiscal_year_inputs,
    projection_params_by_year = projection_params_by_year,
    annual_hbs                = annual_hbs,
    projection_components     = projection_components,
    projection_summary        = projection_summary,
    fiscal_impact_summary     = fiscal_impact_summary,
    fiscal_impact_wide        = fiscal_impact_wide,
    notes                     = notes,
    identity_max_diff         = max(chk_diff, na.rm = TRUE)
  )
}


# =============================================================================
# PART 5 - DISTRIBUTION (old 06 v3)
# No Excel here: vat_export_distribution() in VAT_Export.R.
# =============================================================================


# Step8 DISTRIBUTION PARAMETERS FROM THE WORKBOOK ----

# vat_read_dist_params <- function(ref_file) {
#   d <- as.data.frame(readxl::read_excel(ref_file, sheet = "distribution_parameters"))
#   g <- function(n) {
#     v <- d$value[d$parameter == n]
#     if (length(v) < 1 || is.na(v[1])) {
#       stop("distribution_parameters: missing ", n, call. = FALSE)
#     }
#     v[1]
#   }
#   out <- list(alpha_eq           = as.numeric(g("alpha_eq")),
#               beta_eq            = as.numeric(g("beta_eq")),
#               poverty_line_share = as.numeric(g("poverty_line_share")),
#               atkinson_epsilons  = as.numeric(trimws(strsplit(as.character(
#                 g("atkinson_epsilons")), ",")[[1]])))
#   if (anyNA(unlist(out)) || out$beta_eq <= 0 || out$poverty_line_share <= 0) {
#     stop("distribution_parameters: invalid values", call. = FALSE)
#   }
#   out
# }

vat_read_dist_params <- function(ref_file) {
  d <- as.data.frame(readxl::read_excel(ref_file, sheet = "distribution_parameters"))
  g <- function(n) {
    v <- d$value[d$parameter == n]
    if (length(v) < 1 || is.na(v[1])) {
      stop("distribution_parameters: missing ", n, call. = FALSE)
    }
    v[1]
  }
  out <- list(alpha_eq           = as.numeric(g("alpha_eq")),
              beta_eq            = as.numeric(g("beta_eq")),
              poverty_line_share = as.numeric(g("poverty_line_share")),
              atkinson_epsilons  = as.numeric(trimws(strsplit(as.character(
                g("atkinson_epsilons")), ",")[[1]])))
  if (anyNA(unlist(out)) || out$beta_eq <= 0 || out$poverty_line_share <= 0) {
    stop("distribution_parameters: invalid values", call. = FALSE)
  }
  ms <- as.data.frame(readxl::read_excel(ref_file, sheet = "model_settings"))
  mr <- suppressWarnings(as.numeric(
    ms$proposed_value[ms$parameter == "max_expenditure_income_ratio"]))
  if (length(mr) != 1L || !is.finite(mr) || mr <= 0) {
    stop("model_settings: max_expenditure_income_ratio must be positive", call. = FALSE)
  }
  out$max_exp_income_ratio <- mr
  out
}


# Step8.1 INDEX FUNCTIONS ----

# Weighted deciles: midpoint of each unit's cumulative weight share
# (no unit is split between deciles)
vat_weighted_deciles <- function(x, w, n = 10L) {
  ord  <- order(x)
  cw   <- cumsum(w[ord]) / sum(w)
  mid  <- cw - w[ord] / sum(w) / 2
  dec  <- integer(length(x))
  dec[ord] <- pmin(n, as.integer(floor(mid * n)) + 1L)
  dec
}

# Lorenz / concentration area by trapezoids, curve starting at (0,0)
vat_dist_curve_index <- function(y, rank_by, w) {
  ord  <- order(rank_by)
  y    <- y[ord]
  w    <- w[ord] / sum(w[ord])
  cumw <- c(0, cumsum(w))
  cumy <- c(0, cumsum(y * w) / sum(y * w))
  B    <- sum(diff(cumw) * (cumy[-1] + cumy[-length(cumy)]) / 2)
  1 - 2 * B
}

vat_dist_gini <- function(x, w) vat_dist_curve_index(x, x, w)

vat_dist_concentration <- function(y, rank_by, w) vat_dist_curve_index(y, rank_by, w)

vat_dist_wtd_quantile <- function(x, w, prob) {
  ord  <- order(x)
  x    <- x[ord]
  w    <- w[ord]
  cumw <- cumsum(w) / sum(w)
  approx(cumw, x, xout = prob, rule = 2, ties = "ordered")$y
}

vat_dist_atkinson <- function(x, w, epsilon) {
  w    <- w / sum(w)
  xbar <- sum(x * w)
  ede  <- if (epsilon == 1) {
    exp(sum(w * log(pmax(x, 1e-10))))
  } else {
    (sum(w * pmax(x, 0) ^ (1 - epsilon))) ^ (1 / (1 - epsilon))
  }
  1 - ede / xbar
}

vat_dist_fgt <- function(x, w, z, alpha) {
  w    <- w / sum(w)
  poor <- x < z
  if (alpha == 0) return(sum(w[poor]))
  gaps <- ((z - x[poor]) / z) ^ alpha
  sum(w[poor] * gaps)
}


# Step8.2 DISTRIBUTION FOR ONE YEAR (old 06 v3) ----

vat_distribution_year <- function(fiscal_simulation, final_2025, long_coicop_2025,
                                  dist_params, ref_file,
                                  include_income_outputs = FALSE, verbose = TRUE) {
  
  # model_settings <- readxl::read_excel(ref_file, sheet = "model_settings")
  # max_exp_income_ratio <- suppressWarnings(as.numeric(
  #   model_settings$proposed_value[
  #     model_settings$parameter == "max_expenditure_income_ratio"]))
  # if (length(max_exp_income_ratio) != 1L || !is.finite(max_exp_income_ratio) ||
  #     max_exp_income_ratio <= 0) {
  #   stop("model_settings: max_expenditure_income_ratio must be positive", call. = FALSE)
  # }
  max_exp_income_ratio <- dist_params$max_exp_income_ratio
  if (is.null(max_exp_income_ratio)) {
    stop("dist_params has no max_exp_income_ratio. Call vat_read_dist_params() first.",
         call. = FALSE)
  }
  
  
  alpha_eq <- dist_params$alpha_eq
  beta_eq  <- dist_params$beta_eq
  
  # Step8.2.1 Household dataset (attributes joined only if missing) ----
  attr_cols <- c("n_adults", "n_children", "n_adults_approx", "hh_type", "hh_typec")
  add_cols  <- setdiff(attr_cols, names(fiscal_simulation))
  dist_hh <- fiscal_simulation
  if (length(add_cols) > 0) {
    dist_hh <- dist_hh %>%
      dplyr::left_join(final_2025 %>% dplyr::select(ID, dplyr::all_of(add_cols)), by = "ID")
  }
  
  n_in <- nrow(dist_hh)
  
  # Step8.2.2 Distribution base = long table (same base as VAT bands) ----
  if (!all(c("ID", "cost_annual") %in% names(long_coicop_2025))) {
    stop("long_coicop_2025 must contain ID and cost_annual", call. = FALSE)
  }
  long_ann_hh <- long_coicop_2025 %>%
    dplyr::group_by(ID) %>%
    dplyr::summarise(long_ann = sum(cost_annual, na.rm = TRUE), .groups = "drop")
  dist_hh <- dist_hh %>%
    dplyr::left_join(long_ann_hh, by = "ID") %>%
    dplyr::mutate(ec_annual_diary = ec_annual,
                  ec_annual       = dplyr::coalesce(long_ann, ec_annual)) %>%
    dplyr::select(-long_ann)
  
  dist_hh <- dist_hh %>%
    dplyr::mutate(
      weight_ind = weight * hh_size,
      eq_size = (n_adults + alpha_eq * n_children) ^ beta_eq,
      eq_ec_annual = ec_annual / eq_size,
      eq_income_annual = ec_cash_annual / eq_size,
      eq_net_ec_annual_bu  = (ec_annual - total_vat_corrected)     / eq_size,
      eq_net_ec_annual_sim = (ec_annual - total_vat_sim_corrected) / eq_size,
      vat_eq_bu  = total_vat_corrected     / eq_size,
      vat_eq_sim = total_vat_sim_corrected / eq_size,
      etr_exp_bu  = total_vat_corrected     / ec_annual,
      etr_exp_sim = total_vat_sim_corrected / ec_annual,
      etr_inc_bu = ifelse(ec_cash_annual > 0,
                          total_vat_corrected / ec_cash_annual,
                          NA_real_)
    ) %>%
    dplyr::filter(
      ec_annual    > 0,
      eq_ec_annual > 0,
      ifelse(!is.na(eq_income_annual) & eq_income_annual > 0,
             eq_ec_annual / eq_income_annual <= max_exp_income_ratio,
             TRUE)
    )
  n_excluded <- n_in - nrow(dist_hh)
  
  if (anyNA(dist_hh$eq_size) || any(dist_hh$weight_ind <= 0, na.rm = TRUE)) {
    stop("Missing equivalence size or non-positive individual weight in dist_hh", call. = FALSE)
  }
  
  # Deciles by individual weight, on the long-based equivalised expenditure
  dist_hh$dec_dist <- vat_weighted_deciles(dist_hh$eq_ec_annual, dist_hh$weight_ind)
  
  
  
  
  
  
  # Step8.2.2 Gini, concentration, Kakwani, RS ----
  w_ind <- dist_hh$weight_ind
  
  gini_gross   <- vat_dist_gini(dist_hh$eq_ec_annual,         w_ind)
  gini_net_bu  <- vat_dist_gini(dist_hh$eq_net_ec_annual_bu,  w_ind)
  gini_net_sim <- vat_dist_gini(dist_hh$eq_net_ec_annual_sim, w_ind)
  
  conc_vat_bu  <- vat_dist_concentration(dist_hh$vat_eq_bu,  dist_hh$eq_ec_annual, w_ind)
  conc_vat_sim <- vat_dist_concentration(dist_hh$vat_eq_sim, dist_hh$eq_ec_annual, w_ind)
  conc_net_bu  <- vat_dist_concentration(dist_hh$eq_net_ec_annual_bu,  dist_hh$eq_ec_annual, w_ind)
  conc_net_sim <- vat_dist_concentration(dist_hh$eq_net_ec_annual_sim, dist_hh$eq_ec_annual, w_ind)
  
  kakwani_bu  <- conc_vat_bu  - gini_gross
  kakwani_sim <- conc_vat_sim - gini_gross
  # RS = Gini(gross) - C(net): redistribution before reranking
  rs_bu  <- gini_gross - conc_net_bu
  rs_sim <- gini_gross - conc_net_sim
  
  avg_etr_bu  <- weighted.mean(dist_hh$etr_exp_bu,  w_ind, na.rm = TRUE)
  avg_etr_sim <- weighted.mean(dist_hh$etr_exp_sim, w_ind, na.rm = TRUE)
  
  t_agg_bu  <- sum(w_ind * dist_hh$vat_eq_bu)  / sum(w_ind * dist_hh$eq_ec_annual)
  t_agg_sim <- sum(w_ind * dist_hh$vat_eq_sim) / sum(w_ind * dist_hh$eq_ec_annual)
  rs_check_bu  <- kakwani_bu  * t_agg_bu  / (1 - t_agg_bu)
  rs_check_sim <- kakwani_sim * t_agg_sim / (1 - t_agg_sim)
  
  indices_summary <- tibble::tibble(
    Index = c(
      "--- GINI COEFFICIENTS ---",
      "Gini - gross equivalised expenditure",
      "Gini - net equivalised expenditure",
      "Change in Gini (net - gross)",
      "--- CONCENTRATION COEFFICIENTS ---",
      "Concentration index - VAT burden",
      "Concentration index - net expenditure",
      "--- PROGRESSIVITY AND REDISTRIBUTION ---",
      "Kakwani (1977) progressivity index",
      "Reynolds-Smolensky (1977): Gini(gross) - C(net)",
      "Reranking: Gini(net) - C(net)",
      "--- AVERAGE TAX RATE ---",
      "Average ETR (expenditure-based, mean of household ETRs)",
      "Aggregate ETR (total VAT / total expenditure, equivalised)",
      "--- DECOMPOSITION CHECK: RS = K * t/(1-t) ---",
      "RS from decomposition formula",
      "Difference (RS direct - RS formula)"
    ),
    Baseline = c(
      NA, round(gini_gross, 4), round(gini_net_bu, 4), round(gini_net_bu - gini_gross, 4),
      NA, round(conc_vat_bu, 4), round(conc_net_bu, 4),
      NA, round(kakwani_bu, 4), round(rs_bu, 6), round(gini_net_bu - conc_net_bu, 6),
      NA, round(avg_etr_bu * 100, 3), round(t_agg_bu * 100, 3),
      NA, round(rs_check_bu, 6), round(rs_bu - rs_check_bu, 8)
    ),
    Simulation = c(
      NA, round(gini_gross, 4), round(gini_net_sim, 4), round(gini_net_sim - gini_gross, 4),
      NA, round(conc_vat_sim, 4), round(conc_net_sim, 4),
      NA, round(kakwani_sim, 4), round(rs_sim, 6), round(gini_net_sim - conc_net_sim, 6),
      NA, round(avg_etr_sim * 100, 3), round(t_agg_sim * 100, 3),
      NA, round(rs_check_sim, 6), round(rs_sim - rs_check_sim, 8)
    ),
    Interpretation = c(
      "",
      "Inequality of welfare - higher = more unequal",
      "Inequality after VAT - higher = more unequal",
      "Positive = VAT increases inequality",
      "",
      "C > Gini = progressive | C < Gini = regressive",
      "Net expenditure ranked by gross expenditure",
      "",
      "K > 0 = progressive | K < 0 = regressive | K = 0 = proportional",
      "RS > 0 = reduces inequality | RS < 0 = increases inequality (before reranking)",
      "Zero or positive; size of reranking caused by VAT",
      "",
      "VAT / gross expenditure (%), mean of household ratios",
      "t used in the decomposition check",
      "",
      "Should equal RS - validates computation",
      "Should be ~0 - rounding only"
    )
  )
  
  kakwani_results <- tibble::tibble(
    Scenario       = c("Baseline", "Simulation"),
    Gini_gross_exp = round(gini_gross, 4),
    Gini_net_exp   = round(c(gini_net_bu, gini_net_sim), 4),
    Conc_VAT       = round(c(conc_vat_bu, conc_vat_sim), 4),
    Conc_net_exp   = round(c(conc_net_bu, conc_net_sim), 4),
    Kakwani_index  = round(c(kakwani_bu, kakwani_sim), 4),
    Direction      = ifelse(c(kakwani_bu, kakwani_sim) > 0, "Progressive", "Regressive")
  )
  
  rs_results <- tibble::tibble(
    Scenario     = c("Baseline", "Simulation"),
    Gini_gross   = round(gini_gross, 4),
    Conc_net_exp = round(c(conc_net_bu, conc_net_sim), 4),
    RS_index     = round(c(rs_bu, rs_sim), 6),
    RS_check     = round(c(rs_check_bu, rs_check_sim), 6),
    Reranking    = round(c(gini_net_bu - conc_net_bu, gini_net_sim - conc_net_sim), 6),
    Avg_ETR_pct  = round(c(avg_etr_bu, avg_etr_sim) * 100, 3),
    Direction    = ifelse(c(rs_bu, rs_sim) < 0,
                          "VAT increases inequality", "VAT reduces inequality")
  )
  
  # Step8.2.3 ETR by equivalised decile ----
  build_etr_row <- function(data, dec_label) {
    data %>%
      dplyr::summarise(
        Decile             = dec_label,
        Mean_eq_exp_annual = round(weighted.mean(eq_ec_annual, weight_ind, na.rm = TRUE), 0),
        Mean_VAT_BU        = round(weighted.mean(total_vat_corrected, weight_ind, na.rm = TRUE), 0),
        Mean_VAT_SIM       = round(weighted.mean(total_vat_sim_corrected, weight_ind, na.rm = TRUE), 0),
        ETR_exp_BU_pct     = round(weighted.mean(etr_exp_bu, weight_ind, na.rm = TRUE) * 100, 3),
        ETR_exp_SIM_pct    = round(weighted.mean(etr_exp_sim, weight_ind, na.rm = TRUE) * 100, 3),
        ETR_change_pp      = round(
          weighted.mean(etr_exp_sim, weight_ind, na.rm = TRUE) * 100 -
            weighted.mean(etr_exp_bu, weight_ind, na.rm = TRUE) * 100, 3),
        Pop_share_pct      = round(sum(weight_ind) / sum(w_ind) * 100, 2)
      )
  }
  
  etr_by_decile <- dist_hh %>%
    dplyr::group_by(dec_dist) %>%
    dplyr::group_modify(~ build_etr_row(.x, as.character(.y$dec_dist))) %>%
    dplyr::ungroup() %>%
    dplyr::select(-dec_dist)
  
  etr_national   <- build_etr_row(dist_hh, "National")
  etr_dist_table <- dplyr::bind_rows(etr_by_decile, etr_national)
  
  # Step8.2.4 Savings pattern (optional) ----
  savings_pattern <- NULL
  if (include_income_outputs) {
    savings_pattern <- dist_hh %>%
      dplyr::group_by(dec_dist) %>%
      dplyr::summarise(
        Decile              = dplyr::first(dec_dist),
        Mean_eq_expenditure = round(weighted.mean(eq_ec_annual, weight_ind, na.rm = TRUE), 0),
        Mean_eq_income      = round(weighted.mean(eq_income_annual, weight_ind, na.rm = TRUE), 0),
        Exp_to_income_ratio = round(weighted.mean(
          eq_ec_annual / pmax(eq_income_annual, 1), weight_ind, na.rm = TRUE), 3),
        Pct_dissavers       = round(weighted.mean(eq_ec_annual > eq_income_annual,
                                                  weight_ind, na.rm = TRUE) * 100, 1),
        ETR_exp_pct         = round(weighted.mean(etr_exp_bu, weight_ind, na.rm = TRUE) * 100, 3),
        ETR_income_pct      = round(weighted.mean(etr_inc_bu, weight_ind, na.rm = TRUE) * 100, 3),
        .groups = "drop"
      ) %>%
      dplyr::select(-dec_dist)
  }
  
  # Step8.2.5 Atkinson ----
  epsilons <- dist_params$atkinson_epsilons
  atkinson_results <- purrr::map_dfr(epsilons, function(eps) {
    A_gross   <- vat_dist_atkinson(dist_hh$eq_ec_annual,         w_ind, eps)
    A_net_bu  <- vat_dist_atkinson(dist_hh$eq_net_ec_annual_bu,  w_ind, eps)
    A_net_sim <- vat_dist_atkinson(dist_hh$eq_net_ec_annual_sim, w_ind, eps)
    tibble::tibble(
      Epsilon      = eps,
      A_gross      = round(A_gross, 4),
      A_net_BU     = round(A_net_bu, 4),
      A_net_SIM    = round(A_net_sim, 4),
      Change_BU    = round(A_net_bu - A_gross, 4),
      Change_SIM   = round(A_net_sim - A_gross, 4),
      Direction_BU = ifelse(A_net_bu > A_gross,
                            "VAT increases inequality", "VAT reduces inequality")
    )
  })
  
  # Step8.2.6 FGT ----
  poverty_line <- dist_params$poverty_line_share *
    vat_dist_wtd_quantile(dist_hh$eq_ec_annual, w_ind, 0.5)
  
  alphas       <- c(0, 1, 2)
  alpha_labels <- c("FGT-0 Headcount", "FGT-1 Poverty Gap", "FGT-2 Squared Gap")
  
  fgt_results <- purrr::map2_dfr(alphas, alpha_labels, function(a, lbl) {
    fgt_gross   <- vat_dist_fgt(dist_hh$eq_ec_annual,         w_ind, poverty_line, a)
    fgt_net_bu  <- vat_dist_fgt(dist_hh$eq_net_ec_annual_bu,  w_ind, poverty_line, a)
    fgt_net_sim <- vat_dist_fgt(dist_hh$eq_net_ec_annual_sim, w_ind, poverty_line, a)
    is_head <- a == 0
    tibble::tibble(
      Index          = lbl,
      Poverty_line   = round(poverty_line, 0),
      Weight         = "individual (weight_ind)",
      Pre_VAT        = round(fgt_gross, 4),
      Post_VAT_BU    = round(fgt_net_bu, 4),
      Post_VAT_SIM   = round(fgt_net_sim, 4),
      Change_BU      = round(fgt_net_bu - fgt_gross, 4),
      Change_SIM     = round(fgt_net_sim - fgt_gross, 4),
      # Percentage points only make sense for the headcount
      Change_BU_pp   = if (is_head) round((fgt_net_bu  - fgt_gross) * 100, 2) else NA_real_,
      Change_SIM_pp  = if (is_head) round((fgt_net_sim - fgt_gross) * 100, 2) else NA_real_,
      # Gap indices: change x 100 (index points, not pp)
      Change_BU_x100  = if (is_head) NA_real_ else round((fgt_net_bu  - fgt_gross) * 100, 3),
      Change_SIM_x100 = if (is_head) NA_real_ else round((fgt_net_sim - fgt_gross) * 100, 3)
    )
  })
  
  chk_headcount <- round(sum(w_ind[dist_hh$eq_ec_annual < poverty_line]) / sum(w_ind), 4)
  if (abs(chk_headcount - fgt_results$Pre_VAT[1]) > 1e-9) {
    stop("FGT headcount check failed: ", chk_headcount, " vs ", fgt_results$Pre_VAT[1],
         call. = FALSE)
  }
  
  # Step8.2.7 Comparison with the pipeline ETR ----
  # Pipeline: household deciles of total expenditure (dec_exp), household weight.
  # Distribution: equivalised deciles (dec_dist), individual weight.
  comparison_table <- etr_by_decile %>%
    dplyr::mutate(dec = dplyr::row_number()) %>%
    dplyr::select(dec, Decile, ETR_dist_pct = ETR_exp_BU_pct) %>%
    dplyr::left_join(
      fiscal_simulation %>%
        dplyr::group_by(dec_exp) %>%
        dplyr::summarise(
          ETR_pipeline_pct = round(weighted.mean(etr_corrected, weight, na.rm = TRUE) * 100, 3),
          .groups = "drop"
        ) %>%
        dplyr::rename(dec = dec_exp),
      by = "dec"
    ) %>%
    dplyr::mutate(Diff_pp = round(ETR_dist_pct - ETR_pipeline_pct, 3)) %>%
    dplyr::select(-dec)
  
  # Step8.2.8 Spending by VAT band (distribution deciles) ----
  band_levels <- c("Exempt / Zero rated", "Preferential 8%", "Preferential 12%",
                   "Standard 20%", "Mixed-product rate", "Unknown / Flat aggregate")
  
  long_vat_band <- long_coicop_2025 %>%
    dplyr::select(-dplyr::any_of(c("dec_dist", "weight_ind", "dec_exp"))) %>%
    dplyr::inner_join(dist_hh %>% dplyr::select(ID, dec_dist, weight_ind), by = "ID") %>%
    dplyr::mutate(
      vat_band = dplyr::case_when(
        is.na(vat_rate)              ~ "Unknown / Flat aggregate",
        abs(vat_rate - 0.00) < 1e-6  ~ "Exempt / Zero rated",
        abs(vat_rate - 0.08) < 1e-6  ~ "Preferential 8%",
        abs(vat_rate - 0.12) < 1e-6  ~ "Preferential 12%",
        abs(vat_rate - 0.20) < 1e-6  ~ "Standard 20%",
        TRUE                         ~ "Mixed-product rate"
      ),
      vat_band  = factor(vat_band, levels = band_levels),
      spend_ind = cost_annual * weight_ind,   # shares (individual weight)
      vat_ind   = vat_amount  * weight_ind,
      spend_hh  = cost_annual * weight        # million LCU (household weight)
    )
  stopifnot(!anyNA(long_vat_band$vat_band))
  
  blended_rates <- long_vat_band %>%
    dplyr::filter(vat_band == "Mixed-product rate") %>%
    dplyr::count(vat_rate, name = "rows") %>%
    dplyr::arrange(vat_rate)
  
  band_wide <- function(df, value_col, pct = TRUE) {
    dec_tot <- df %>%
      dplyr::group_by(dec_dist) %>%
      dplyr::summarise(tot = sum(.data[[value_col]], na.rm = TRUE), .groups = "drop")
    nat_tot <- sum(df[[value_col]], na.rm = TRUE)
    
    by_dec <- df %>%
      dplyr::group_by(dec_dist, vat_band) %>%
      dplyr::summarise(v = sum(.data[[value_col]], na.rm = TRUE), .groups = "drop") %>%
      dplyr::left_join(dec_tot, by = "dec_dist") %>%
      dplyr::mutate(out = if (pct) v / tot * 100 else v / 1e6) %>%
      dplyr::select(dec_dist, vat_band, out)
    
    by_nat <- df %>%
      dplyr::group_by(vat_band) %>%
      dplyr::summarise(v = sum(.data[[value_col]], na.rm = TRUE), .groups = "drop") %>%
      dplyr::mutate(dec_dist = 0L, out = if (pct) v / nat_tot * 100 else v / 1e6) %>%
      dplyr::select(dec_dist, vat_band, out)
    
    tt <- dplyr::bind_rows(by_dec, by_nat) %>%
      tidyr::complete(vat_band = factor(band_levels, levels = band_levels),
                      dec_dist, fill = list(out = 0)) %>%
      dplyr::mutate(dec_label = ifelse(dec_dist == 0, "National", paste0("D", dec_dist)),
                    out = round(out, if (pct) 2 else 1)) %>%
      dplyr::select(vat_band, dec_label, out) %>%
      tidyr::pivot_wider(names_from = dec_label, values_from = out, values_fill = 0) %>%
      dplyr::arrange(vat_band) %>%
      dplyr::mutate(vat_band = as.character(vat_band)) %>%
      dplyr::select(VAT_Band = vat_band, D1, D2, D3, D4, D5, D6, D7, D8, D9, D10, National)
    
    dplyr::bind_rows(tt, tt %>%
                       dplyr::summarise(dplyr::across(where(is.numeric), sum)) %>%
                       dplyr::mutate(VAT_Band = "TOTAL") %>%
                       dplyr::select(VAT_Band, dplyr::everything()))
  }
  
  vat_band_budget_share  <- band_wide(long_vat_band, "spend_ind", pct = TRUE)
  vat_band_revenue_share <- band_wide(long_vat_band, "vat_ind",   pct = TRUE)
  vat_band_abs           <- band_wide(long_vat_band, "spend_hh",  pct = FALSE)
  
  # Step8.2.9 Checks ----
  # Internal: band totals must add up to total spending (stops)
  total_spend_check <- sum(long_vat_band$spend_hh, na.rm = TRUE)
  band_spend_check  <- sum(tapply(long_vat_band$spend_hh, long_vat_band$vat_band, sum,
                                  na.rm = TRUE), na.rm = TRUE)
  if (abs(total_spend_check - band_spend_check) > 1) {
    stop("VAT band spending does not reconcile to total spending", call. = FALSE)
  }
  # External: diary spending vs ec_annual for the same households (warning)
  # independent_total <- sum(dist_hh$ec_annual * dist_hh$weight, na.rm = TRUE)
  independent_total <- sum(dist_hh$ec_annual_diary * dist_hh$weight, na.rm = TRUE)
  
  
  rel_gap <- (total_spend_check - independent_total) / independent_total
  if (abs(rel_gap) > 0.001) {
    warning(sprintf("Band spending differs from ec_annual by %.2f%% (%.1f vs %.1f million LCU). ",
                    rel_gap * 100, total_spend_check / 1e6, independent_total / 1e6),
            "Band tables cover the mapped expenditure rows only.", call. = FALSE)
  }
  
  if (verbose) {
    cat("\nDistribution (households kept:", nrow(dist_hh), "| excluded:", n_excluded, ")\n")
    cat(sprintf("  Poverty line (LCU/year):        %.2f\n", poverty_line))
    cat(sprintf("  Gini gross / net BU / net SIM:  %.4f / %.4f / %.4f\n",
                gini_gross, gini_net_bu, gini_net_sim))
    cat(sprintf("  Kakwani BU / SIM:               %.4f / %.4f\n", kakwani_bu, kakwani_sim))
    cat(sprintf("  RS BU / SIM:                    %.6f / %.6f\n", rs_bu, rs_sim))
    cat(sprintf("  FGT-0 pre / BU / SIM:           %.2f%% / %.2f%% / %.2f%%\n",
                fgt_results$Pre_VAT[1] * 100, fgt_results$Post_VAT_BU[1] * 100,
                fgt_results$Post_VAT_SIM[1] * 100))
    cat(sprintf("  Band spending vs ec_annual:     %.2f%%\n", rel_gap * 100))
  }
  
  list(
    dist_hh                = dist_hh,
    indices_summary        = indices_summary,
    kakwani_results        = kakwani_results,
    rs_results             = rs_results,
    etr_by_decile          = etr_by_decile,
    etr_dist_table         = etr_dist_table,
    savings_pattern        = savings_pattern,
    atkinson_results       = atkinson_results,
    fgt_results            = fgt_results,
    comparison_table       = comparison_table,
    vat_band_budget_share  = vat_band_budget_share,
    vat_band_revenue_share = vat_band_revenue_share,
    vat_band_abs           = vat_band_abs,
    blended_rates          = blended_rates,
    poverty_line           = poverty_line,
    band_spend_gap_pct     = rel_gap * 100,
    n_excluded             = n_excluded,
    dist_params            = dist_params,
    max_exp_income_ratio   = max_exp_income_ratio,
    include_income_outputs = include_income_outputs
  )
}


# Step8.3 VAT BY DECILE AND DIVISION (app chart) ----

vat_decile_division_rev <- function(long_coicop_2025, final_2025,
                                    energy_elec_phys, energy_gas_phys) {
  hh_dec <- final_2025 %>% dplyr::select(ID, dec_exp)
  w_dec  <- final_2025 %>% dplyr::select(ID, weight, dec_exp)
  
  p_non <- long_coicop_2025 %>%
    dplyr::select(-dplyr::any_of("dec_exp")) %>%
    dplyr::left_join(hh_dec, by = "ID") %>%
    dplyr::filter(!is.na(dec_exp)) %>%
    dplyr::group_by(dec_exp, coicop_cat) %>%
    dplyr::summarise(Baseline   = sum(vat_amount * weight, na.rm = TRUE) / 1e6,
                     Simulation = sum(sim_vat_amount * weight, na.rm = TRUE) / 1e6,
                     .groups = "drop")
  
  p_elec <- energy_elec_phys %>%
    dplyr::left_join(w_dec, by = "ID") %>%
    dplyr::filter(!is.na(dec_exp)) %>%
    dplyr::group_by(dec_exp) %>%
    dplyr::summarise(coicop_cat = "A.04.ELEC",
                     Baseline   = sum(vat_elec_annual_bu * weight, na.rm = TRUE) / 1e6,
                     Simulation = sum(vat_elec_annual * weight, na.rm = TRUE) / 1e6,
                     .groups = "drop")
  
  p_gas <- energy_gas_phys %>%
    dplyr::left_join(w_dec, by = "ID") %>%
    dplyr::filter(!is.na(dec_exp)) %>%
    dplyr::group_by(dec_exp) %>%
    dplyr::summarise(coicop_cat = "A.04.GAS",
                     Baseline   = sum(gas_total_vat_ann_bu * weight, na.rm = TRUE) / 1e6,
                     Simulation = sum(gas_total_vat_ann * weight, na.rm = TRUE) / 1e6,
                     .groups = "drop")
  
  all_div <- dplyr::bind_rows(p_non, p_elec, p_gas) %>%
    dplyr::mutate(COICOP_Division = ifelse(startsWith(as.character(coicop_cat), "A.04"),
                                           "A.04", as.character(coicop_cat))) %>%
    dplyr::group_by(dec_exp, COICOP_Division) %>%
    dplyr::summarise(Baseline = sum(Baseline, na.rm = TRUE),
                     Simulation = sum(Simulation, na.rm = TRUE), .groups = "drop")
  
  # COICOP 2018 divisions (A.12 insurance and financial, A.13 personal care etc.)
  division_labels <- c(
    "A.01" = "Food and non-alcoholic beverages",
    "A.02" = "Alcoholic beverages, tobacco and narcotics",
    "A.03" = "Clothing and footwear",
    "A.04" = "Housing, water, electricity, gas and other fuels",
    "A.05" = "Furnishings, household equipment and maintenance",
    "A.06" = "Health",
    "A.07" = "Transport",
    "A.08" = "Information and communication",
    "A.09" = "Recreation, sport and culture",
    "A.10" = "Education services",
    "A.11" = "Restaurants and accommodation services",
    "A.12" = "Insurance and financial services",
    "A.13" = "Personal care, social protection and miscellaneous")
  division_levels <- unname(division_labels)
  
  unknown <- setdiff(unique(all_div$COICOP_Division), names(division_labels))
  if (length(unknown) > 0) {
    warning("Divisions without a label (dropped from chart): ",
            paste(unknown, collapse = ", "), call. = FALSE)
  }
  
  all_div$Division <- unname(division_labels[all_div$COICOP_Division])
  all_div <- all_div[!is.na(all_div$Division), , drop = FALSE]
  
  all_div %>%
    tidyr::pivot_longer(cols = c(Baseline, Simulation), names_to = "Scenario", values_to = "VAT_mln") %>%
    dplyr::mutate(Scenario = factor(Scenario, levels = c("Baseline", "Simulation")),
                  Decile   = factor(paste0("D", dec_exp), levels = paste0("D", 1:10)),
                  Division = factor(Division, levels = division_levels),
                  VAT_mln  = round(VAT_mln, 2)) %>%
    dplyr::select(dec_exp, Division, Scenario, VAT_mln, Decile)
}


# =============================================================================
# YEAR RUNNER
# =============================================================================


# Step9 ONE POLICY YEAR (used by VAT-module.R and 05 v6) ----
# rates     : get_vat_rates(year) output (read if NULL)
# vat_excel : rate table with schedule overrides (rates$vat_excel if NULL)
# ep_sim    : energy parameters for the simulation (named numeric vector)
# ep_base   : energy parameters for the baseline law
# with_dist : FALSE skips distribution and the decile x division chart

vat_simulate_year <- function(year, ep_sim, ep_base, dist_params = NULL,
                              rates = NULL, vat_excel = NULL, with_dist = TRUE,
                              first_reform_year = get("first_reform_year", envir = environment(vat_simulate_year)),
                              long_base    = get("long_base",    envir = environment(vat_simulate_year)),
                              final_2025   = get("final_2025",   envir = environment(vat_simulate_year)),
                              energy_spend = get("energy_spend", envir = environment(vat_simulate_year)),
                              ref_file     = get("ref_file",     envir = environment(vat_simulate_year)),
                              verbose = FALSE, scenario_energy = FALSE) {
  vat_engine_check()
  year <- as.integer(year)
  if (is.null(rates))     rates     <- get_vat_rates(year)
  if (is.null(vat_excel)) vat_excel <- rates$vat_excel
  if (with_dist && is.null(dist_params)) dist_params <- vat_read_dist_params(ref_file)
  
  m <- vat_map_year(vat_excel, long_base, final_2025, year, first_reform_year,
                    vat_excel_raw = rates$vat_excel_raw, verbose = verbose)
  
  en <- energy_map_year(energy_spend, m$hh_vat, final_2025, ep_sim, ep_base,
                        rates$vat_excel_raw, year, first_reform_year,
                        verbose = verbose, scenario_energy = scenario_energy)
  
  tb <- vat_tables_year(m$long_coicop_2025, final_2025, en$hh_vat_corrected,
                        en$fiscal_simulation, en$energy_elec_phys,
                        en$energy_gas_phys, year)
  
  dist <- NULL
  rev  <- NULL
  if (with_dist) {
    dist <- vat_distribution_year(en$fiscal_simulation, final_2025, m$long_coicop_2025,
                                  dist_params, ref_file, verbose = verbose)
    rev  <- vat_decile_division_rev(m$long_coicop_2025, final_2025,
                                    en$energy_elec_phys, en$energy_gas_phys)
  }
  
  list(year = year, hh_vat = m$hh_vat, long = m$long_coicop_2025,
       tb = tb, en = en, dist = dist, rev = rev)
}


energy_build_spend <- function(scrt4) {
  monthly <- function(code, col) {
    out <- scrt4 %>%
      filter(rind == code) %>%
      group_by(ID) %>%
      summarise(v = sum(chelcur, na.rm = TRUE), .groups = "drop")
    names(out)[2] <- col
    out
  }
  list(elec        = monthly(1, "elec_net_month"),
       gas_piped   = monthly(7, "gas_piped_spend_month"),
       gas_bottled = monthly(8, "gas_bottled_spend_month"))
}

# Step1 ENERGY HELPERS (from 03_Energy_ETR.R v3.2) ----

read_energy_params <- function(src, sheet = "energy_parameters") {
  d <- if (is.character(src)) {
    as.data.frame(readxl::read_excel(src, sheet = sheet))
  } else {
    as.data.frame(src)
  }
  setNames(as.numeric(d$value), d$parameter)
}

ep_get <- function(src, name) {
  val <- if (is.data.frame(src)) {
    suppressWarnings(as.numeric(src$value[src$parameter == name][1]))
  } else {
    suppressWarnings(as.numeric(unname(src[name])))
  }
  if (length(val) != 1L || is.na(val)) {
    stop("Energy parameter not found: ", name, call. = FALSE)
  }
  val
}

kwh_from_spend <- function(net_month, price, net_tariff, comp_thr,
                           n_comp, n_noncomp) {
  spend_thr <- net_tariff * comp_thr
  kwh_comp  <- ifelse(net_month <= spend_thr,
                      net_month / net_tariff,
                      comp_thr + (net_month - spend_thr) / price)
  kwh_non   <- net_month / price
  (kwh_comp * n_comp + kwh_non * n_noncomp) / 12
}

band_vat_from_qty <- function(qty_avg_month, price, rule) {
  qty_below <- pmin(qty_avg_month, rule$threshold)
  qty_above <- pmax(qty_avg_month - rule$threshold, 0)
  sp_below  <- qty_below * price * 12
  sp_above  <- qty_above * price * 12
  sp_below * rule$rate_below / (1 + rule$rate_below) +
    sp_above * rule$rate_above / (1 + rule$rate_above)
}

# Step2 BUSINESS AS USUAL VAT MAPPING (from 02_VAT_Mapping.R) ----

vat_map_year <- function(vat_excel, long_base, final_2025, year,
                         first_reform_year = 2027L, vat_excel_raw = NULL,
                         verbose = FALSE) {
  year <- as.integer(year)
  first_reform_year <- as.integer(first_reform_year)
  
  # Step2.1 Rate table ----
  src <- as.data.frame(vat_excel)
  if (!"coicop_code" %in% names(src)) src$coicop_code <- as.character(src$coicop)
  if (!"classification" %in% names(src)) src$classification <- "COICOP"
  if (!"type" %in% names(src)) {
    if (is.null(vat_excel_raw)) {
      stop("Rate table has no 'type' column and vat_excel_raw was not given",
           call. = FALSE)
    }
    raw <- as.data.frame(vat_excel_raw)
    if (!"coicop_code" %in% names(raw)) raw$coicop_code <- as.character(raw$coicop)
    if (!"classification" %in% names(raw)) raw$classification <- "COICOP"
    tm <- raw %>%
      transmute(coicop_code    = as.character(coicop_code),
                classification = as.character(classification),
                type           = as.character(type)) %>%
      distinct(coicop_code, classification, .keep_all = TRUE)
    src <- src %>%
      mutate(coicop_code    = as.character(coicop_code),
             classification = as.character(classification)) %>%
      left_join(tm, by = c("coicop_code", "classification"))
  }
  req <- c("coicop_code", "type", "classification", "vat_rate",
           "vat_rate_reform", "reform_threshold",
           "vat_rate_reform_above_threshold")
  miss <- setdiff(req, names(src))
  if (length(miss) > 0) {
    stop("VAT rate table is missing columns: ", paste(miss, collapse = ", "),
         call. = FALSE)
  }
  rt <- src %>%
    transmute(
      coicop_code    = as.character(coicop_code),
      type           = as.character(type),
      classification = as.character(classification),
      vat_rate       = as.numeric(vat_rate),
      vat_rate_reform = as.numeric(vat_rate_reform),
      reform_scope_change = if ("reform_scope_change" %in% names(src)) {
        as.character(reform_scope_change)
      } else NA_character_,
      reform_threshold = as.numeric(reform_threshold),
      vat_rate_reform_above_threshold = as.numeric(vat_rate_reform_above_threshold)
    )
  if (!any(rt$type == "non_food_diary", na.rm = TRUE)) {
    stop("No non_food_diary rows in the VAT rate table (year ", year, ")",
         call. = FALSE)
  }
  
  excel <- rt %>%
    filter(classification == "COICOP") %>%
    select(coicop_code, vat_rate, vat_rate_reform, reform_scope_change,
           reform_threshold, vat_rate_reform_above_threshold)
  n_dup <- sum(duplicated(excel$coicop_code))
  if (n_dup > 0) {
    warning(n_dup, " COICOP codes appear more than once in VAT_RATES_", year,
            call. = FALSE)
  }
  
  d3_lookup <- rt %>%
    filter(type == "non_food_diary") %>%
    transmute(chelt = as.character(as.integer(coicop_code)),
              d3_vat = vat_rate, d3_vat_reform = vat_rate_reform) %>%
    distinct(chelt, .keep_all = TRUE)
  
  # Step2.2 Flat aggregate rates by two-digit prefix ----
  pre    <- substr(excel$coicop_code, 1, 2)
  avg_r  <- tapply(excel$vat_rate,        pre, mean, na.rm = TRUE)
  avg_rr <- tapply(excel$vat_rate_reform, pre, mean, na.rm = TRUE)
  get_rate <- function(prefixes, avg) mean(avg[names(avg) %in% prefixes], na.rm = TRUE)
  
  spec <- list(A.03 = c("31", "32"),
               A.04 = c("41", "42", "43", "44", "45"),
               A.08 = c("81", "82", "83"),
               A.10 = c("10"),
               A.11 = c("18"),
               A.12 = c("16", "17"))
  agg <- tibble(
    coicop_code     = names(spec),
    vat_rate        = unname(vapply(spec, get_rate, numeric(1), avg = avg_r)),
    vat_rate_reform = unname(vapply(spec, get_rate, numeric(1), avg = avg_rr))
  )
  agg$vat_rate[agg$coicop_code == "A.04"]        <- 0
  agg$vat_rate_reform[agg$coicop_code == "A.04"] <- 0
  
  # A.11 flat rate: restaurant and accommodation codes only (see 02, Step3.1)
  a11 <- excel[grepl("^11[12][0-9]{3}$", excel$coicop_code), , drop = FALSE]
  r11 <- mean(a11$vat_rate, na.rm = TRUE)
  agg$vat_rate[agg$coicop_code == "A.11"]        <- r11
  agg$vat_rate_reform[agg$coicop_code == "A.11"] <- r11
  agg$reform_scope_change <- ifelse(abs(agg$vat_rate_reform - agg$vat_rate) > 1e-9,
                                    "CHANGED", "UNCHANGED")
  
  # Step2.3 Attach rates to the rows of long_base ----
  lb <- as_tibble(long_base)
  lb$vat_rate     <- NA_real_
  lb$sim_vat_rate <- NA_real_
  
  i_d3 <- which(lb$row_type == "d3_product")
  m    <- match(as.character(lb$coicop_code[i_d3]), d3_lookup$chelt)
  lb$vat_rate[i_d3]     <- d3_lookup$d3_vat[m]
  lb$sim_vat_rate[i_d3] <- d3_lookup$d3_vat_reform[m]
  
  i_fd <- which(lb$row_type %in% c("d1_product", "d2_product"))
  m    <- match(lb$coicop_code[i_fd], excel$coicop_code)
  lb$vat_rate[i_fd]     <- excel$vat_rate[m]
  lb$sim_vat_rate[i_fd] <- excel$vat_rate_reform[m]
  
  i_fl <- which(lb$row_type == "flat_aggregate")
  m    <- match(lb$coicop_code[i_fl], agg$coicop_code)
  lb$vat_rate[i_fl]     <- agg$vat_rate[m]
  lb$sim_vat_rate[i_fl] <- agg$vat_rate_reform[m]
  
  # Step2.4 Residual effective rates (D3 for A.05-A.09, diary for A.01) ----
  d3r <- lb %>%
    filter(row_type == "d3_product", coicop_cat != "A.13") %>%
    group_by(coicop_cat) %>%
    summarise(
      wc = sum(cost_annual * weight, na.rm = TRUE),
      wv = sum(cost_annual * vat_rate / (1 + vat_rate) * weight, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(residual_eff_rate = wv / wc)
  
  d1 <- lb[lb$row_type == "d1_product", , drop = FALSE]
  food_rate <- sum(d1$cost_month * d1$vat_rate, na.rm = TRUE) /
    sum(d1$cost_month[!is.na(d1$vat_rate)], na.rm = TRUE)
  
  i_r3 <- which(lb$row_type == "residual" & lb$coicop_cat %in% d3r$coicop_cat)
  m    <- match(lb$coicop_cat[i_r3], d3r$coicop_cat)
  lb$vat_rate[i_r3]     <- d3r$residual_eff_rate[m]
  lb$sim_vat_rate[i_r3] <- d3r$residual_eff_rate[m]
  
  i_rf <- which(lb$row_type == "residual" & lb$coicop_cat == "A.01")
  lb$vat_rate[i_rf]     <- food_rate
  lb$sim_vat_rate[i_rf] <- food_rate
  
  # Step2.5 VAT amounts ----
  lb <- lb %>%
    mutate(
      vat_amount     = ifelse(is.na(vat_rate), NA_real_,
                              cost_annual * vat_rate / (1 + vat_rate)),
      sim_vat_amount = ifelse(is.na(sim_vat_rate), NA_real_,
                              cost_annual * sim_vat_rate / (1 + sim_vat_rate))
    )
  
  n_unmapped <- sum(is.na(lb$vat_rate))
  if (n_unmapped > 0) {
    warning(n_unmapped, " rows have no baseline VAT rate in year ", year,
            call. = FALSE)
  }
  
  # Step2.6 Totals and no-change check ----
  base_mln <- sum(lb$vat_amount * lb$weight, na.rm = TRUE) / 1e6
  sim_mln  <- sum(lb$sim_vat_amount * lb$weight, na.rm = TRUE) / 1e6
  totals <- tibble(Year = year,
                   Baseline_VAT_Mln   = round(base_mln, 1),
                   Simulation_VAT_Mln = round(sim_mln, 1),
                   Change_Mln         = round(sim_mln - base_mln, 1))
  
  if (year < first_reform_year && abs(sim_mln - base_mln) > 0.05) {
    warning("Year ", year, " is before ", first_reform_year,
            " but VAT change is ", round(sim_mln - base_mln, 2),
            " million LCU. Check VAT_RATES_", year, call. = FALSE)
  }
  
  # Step2.7 Household aggregation ----
  hh_vat <- lb %>%
    group_by(ID) %>%
    summarise(current_vat       = sum(vat_amount, na.rm = TRUE),
              sim_vat           = sum(sim_vat_amount, na.rm = TRUE),
              total_expenditure = sum(cost_annual, na.rm = TRUE),
              .groups = "drop") %>%
    mutate(vat_change = sim_vat - current_vat) %>%
    left_join(final_2025 %>% select(ID, dec_exp, hh_size, weight), by = "ID")
  
  list(hh_vat                 = hh_vat,
       long_coicop_2025       = lb,
       vat_excel              = excel,
       vat_full               = bind_rows(excel, agg %>%
                                            select(coicop_code, vat_rate,
                                                   vat_rate_reform,
                                                   reform_scope_change)),
       agg_dict               = agg,
       d3_residual_rates      = d3r %>% select(coicop_cat, residual_eff_rate),
       food_residual_vat_rate = food_rate,
       food_residual_sim_vat_rate = food_rate,
       totals                 = totals)
}



# SHARED ANNUAL VAT RATE FUNCTIONS (moved from InitialLoad-Module.R; unchanged) ----

# Step6.1 Read one year's rate schedule (replaces the previous version) ----
read_vat_rates_year <- function(path, year) {
  if (!file.exists(path)) stop("Year-rates workbook not found: ", path)
  sheet <- paste0("VAT_RATES_", year)
  if (!sheet %in% readxl::excel_sheets(path))
    stop("Sheet ", sheet, " not found in ", basename(path))
  
  d <- as.data.frame(readxl::read_excel(path, sheet = sheet))
  
  required <- c("classification", "coicop", "label", "type",
                "vat_rate", "vat_rate_baseline", "threshold_kwh_month",
                "vat_rate_above_threshold", "reform_in_scope",
                "reform_effective_year", "reform_start_date", "timing_factor",
                "reform_scope_change", "reform_legal_basis")
  miss <- setdiff(required, names(d))
  if (length(miss))
    stop("Missing columns in ", sheet, ": ", paste(miss, collapse = ", "))
  
  d$coicop <- as.character(d$coicop)
  
  # reform_start_date may arrive as an Excel serial number or as text
  # sd <- d$reform_start_date
  # start <- if (is.numeric(sd)) as.Date(sd, origin = "1899-12-30") else
  #   suppressWarnings(as.Date(as.character(sd)))
  sd <- d$reform_start_date
  start <- if (inherits(sd, "POSIXt")) as.Date(sd) else
    if (is.numeric(sd)) as.Date(sd, origin = "1899-12-30") else
      suppressWarnings(as.Date(as.character(sd)))
  
  
  data.frame(
    classification                  = d$classification,
    coicop                          = d$coicop,
    label                           = d$label,
    type                            = d$type,
    vat_rate                        = as.numeric(d$vat_rate_baseline),  # pre-reform law
    vat_rate_reform                 = as.numeric(d$vat_rate),           # in force this year
    reform_threshold                = as.numeric(d$threshold_kwh_month),
    vat_rate_reform_above_threshold = as.numeric(d$vat_rate_above_threshold),
    reform_in_scope                 = d$reform_in_scope,
    reform_effective_year           = suppressWarnings(as.integer(d$reform_effective_year)),
    reform_start_date               = start,
    timing_factor                   = as.numeric(d$timing_factor),
    reform_scope_change             = d$reform_scope_change,
    reform_legal_basis              = d$reform_legal_basis,
    stringsAsFactors = FALSE
  )
}

# Step6.2 Expected timing factor (one-month payment lag) ----
# Payments start the month after the start month, so the factor is
# (12 - start month) / 12 in the start year, 1 in later years, 0 in earlier years.
vat_expected_timing <- function(start, year) {
  sy <- as.integer(format(start, "%Y"))
  sm <- as.integer(format(start, "%m"))
  ifelse(sy > year, 0, ifelse(sy < year, 1, (12 - sm) / 12))
}

# Step6.3 Check year tables (rates, duplicates, timing vs start date) ----
check_vat_year_tables <- function(rates_list, tol = 0.001) {
  res <- lapply(names(rates_list), function(y) {
    v <- rates_list[[y]]
    yr <- as.integer(y)
    
    bad_rate <- sum((!is.na(v$vat_rate) & (v$vat_rate < 0 | v$vat_rate > 1)) |
                      (!is.na(v$vat_rate_reform) &
                         (v$vat_rate_reform < 0 | v$vat_rate_reform > 1)),
                    na.rm = TRUE)
    dup <- sum(duplicated(paste(v$type, v$coicop)))
    
    # Timing rows: reform in scope must have a start date and a timing factor
    scoped <- !is.na(v$reform_in_scope) & v$reform_in_scope == "Yes"
    no_date <- sum(scoped & is.na(v$reform_start_date))
    no_tf   <- sum(scoped & is.na(v$timing_factor))
    has_d   <- !is.na(v$reform_start_date) & !is.na(v$timing_factor)
    exp_tf  <- rep(NA_real_, nrow(v))
    exp_tf[has_d] <- vat_expected_timing(v$reform_start_date[has_d], yr)
    tf_bad  <- sum(has_d & abs(v$timing_factor - exp_tf) > tol, na.rm = TRUE)
    
    if (tf_bad > 0) {
      cat("Timing mismatch in", y, "- rows (start date, workbook factor, expected):\n")
      idx <- which(has_d & abs(v$timing_factor - exp_tf) > tol)
      print(data.frame(label = v$label[idx],
                       start = v$reform_start_date[idx],
                       workbook = v$timing_factor[idx],
                       expected = round(exp_tf[idx], 4)), row.names = FALSE)
    }
    
    ok <- bad_rate == 0 && dup == 0 && no_date == 0 && no_tf == 0 && tf_bad == 0
    data.frame(year = yr, rows = nrow(v), bad_rates = bad_rate,
               duplicate_codes = dup, scoped_no_date = no_date,
               scoped_no_timing = no_tf, timing_mismatch = tf_bad,
               status = if (ok) "OK" else "CHECK",
               stringsAsFactors = FALSE)
  })
  do.call(rbind, res)
}


# Step6.4 Check year tables already read (no second read of the workbook) ----
#check_vat_year_tables <- function(rates_list) {
check_vat_year_tables_unused <- function(rates_list) {
  
  res <- lapply(names(rates_list), function(y) {
    v <- rates_list[[y]]
    bad <- sum(
      (!is.na(v$vat_rate) & (v$vat_rate < 0 | v$vat_rate > 1)) |
        (!is.na(v$vat_rate_reform) &
           (v$vat_rate_reform < 0 | v$vat_rate_reform > 1)),
      na.rm = TRUE)
    dup <- sum(duplicated(paste(v$type, v$coicop)))
    data.frame(year = as.integer(y), rows = nrow(v), bad_rates = bad,
               duplicate_codes = dup,
               status = if (bad == 0 && dup == 0) "OK" else "CHECK",
               stringsAsFactors = FALSE)
  })
  do.call(rbind, res)
}

# Step6.5 Rates for one year from the cache (old 01, Steps 4.5.2-4.5.3) ----
# Returns list(vat_excel_raw, vat_excel). No Excel read.
get_vat_rates <- function(year) {
  year <- as.character(as.integer(year))
  if (!year %in% names(vat_rates_by_year)) {
    stop("No VAT rates cached for year ", year, call. = FALSE)
  }
  raw <- vat_rates_by_year[[year]]
  if (nrow(raw) == 0L || all(is.na(raw$coicop))) {
    stop("VAT rates for ", year, " contain no mapping data", call. = FALSE)
  }
  cleaned <- raw %>%
    rename(coicop_code = coicop) %>%
    mutate(coicop_code = as.character(coicop_code)) %>%
    filter(!is.na(coicop_code), !is.na(vat_rate))
  list(vat_excel_raw = raw, vat_excel = cleaned)
}


