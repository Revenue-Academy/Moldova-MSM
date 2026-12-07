# Finalize-PIT-Tables.R ----
# Standardizes PIT Income Type and NACE Sector result tables for Shiny tables/charts.
# IALS21 only, CET18 removed completely.
# It also reconstructs Income Type BU values from available BU objects when the
# original aggregation output contains only SIM values.
# Sourced from PIT-module.R after Scripts/PIT/Calc-AggregationOfData.R.

suppressPackageStartupMessages({
  library(data.table)
})

# Step1 HELPERS ----

to_numeric_safe_pit <- function(x) {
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

sum_or_na <- function(x) {
  x <- to_numeric_safe_pit(x)
  if (length(x) == 0L || all(is.na(x))) {
    return(NA_real_)
  }
  sum(x, na.rm = TRUE)
}

first_existing_col <- function(dt, candidates) {
  candidates <- candidates[candidates %in% names(dt)]
  if (length(candidates) == 0L) {
    return(NULL)
  }
  candidates[1L]
}

has_useful_values <- function(x) {
  x <- to_numeric_safe_pit(x)
  any(!is.na(x))
}

current_pit_simulation_year <- function() {
  if (exists("simulation_year", envir = .GlobalEnv)) {
    return(as.integer(get("simulation_year", envir = .GlobalEnv)))
  }
  if (exists("SimulationYear", envir = .GlobalEnv)) {
    return(as.integer(get("SimulationYear", envir = .GlobalEnv)))
  }
  NA_integer_
}

rename_if_present <- function(dt, old, new) {
  dt <- as.data.table(dt)
  if (old %in% names(dt) && !new %in% names(dt)) {
    setnames(dt, old, new)
  }
  dt[]
}

remove_raw_lcu_columns <- function(dt) {
  dt <- as.data.table(dt)
  raw_lcu_cols <- names(dt)[
    grepl("lcu", names(dt), ignore.case = TRUE) &
      !grepl("mil", names(dt), ignore.case = TRUE)
  ]
  if (length(raw_lcu_cols) > 0L) {
    dt[, (raw_lcu_cols) := NULL]
  }
  dt[]
}

make_numeric_col_from_candidates <- function(dt, new_col, mil_candidates = character(), lcu_candidates = character()) {
  dt <- as.data.table(dt)
  
  if (new_col %in% names(dt)) {
    dt[, (new_col) := to_numeric_safe_pit(get(new_col))]
    return(dt[])
  }
  
  mil_col <- first_existing_col(dt, mil_candidates)
  if (!is.null(mil_col)) {
    dt[, (new_col) := to_numeric_safe_pit(get(mil_col))]
    return(dt[])
  }
  
  lcu_col <- first_existing_col(dt, lcu_candidates)
  if (!is.null(lcu_col)) {
    dt[, (new_col) := to_numeric_safe_pit(get(lcu_col)) / 1e6]
    return(dt[])
  }
  
  dt[, (new_col) := NA_real_]
  dt[]
}

fill_missing_from_col <- function(dt, target_col, source_col) {
  dt <- as.data.table(dt)
  
  if (!source_col %in% names(dt)) {
    return(dt[])
  }
  
  if (!target_col %in% names(dt)) {
    dt[, (target_col) := get(source_col)]
    return(dt[])
  }
  
  dt[
    is.na(get(target_col)) & !is.na(get(source_col)),
    (target_col) := get(source_col)
  ]
  
  dt[]
}

rename_cols_to_calc <- function(dt, cols) {
  dt <- as.data.table(dt)
  cols <- intersect(cols, names(dt))
  if (length(cols) > 0L) {
    setnames(dt, old = cols, new = paste0(cols, "_calc"))
  }
  dt[]
}

# Step2 INCOME TYPE AGGREGATION FROM AVAILABLE OBJECTS ----

normalise_income_source <- function(dt, simulation_year) {
  dt <- as.data.table(copy(dt))
  
  if (nrow(dt) == 0L) {
    return(dt)
  }
  
  cod_col <- first_existing_col(
    dt,
    c(
      "codsur_cdc",
      "income_type",
      "income_code",
      "income_source",
      "codsur",
      "cdc",
      "Code"
    )
  )
  
  if (is.null(cod_col)) {
    return(data.table())
  }
  
  if (cod_col != "codsur_cdc") {
    dt[, codsur_cdc := as.character(get(cod_col))]
  } else {
    dt[, codsur_cdc := as.character(codsur_cdc)]
  }
  
  dt[, codsur_cdc := trimws(codsur_cdc)]
  dt[is.na(codsur_cdc) | !nzchar(codsur_cdc), codsur_cdc := "Unknown"]
  
  if (!"year" %in% names(dt)) {
    if ("Year" %in% names(dt)) {
      dt[, year := as.integer(to_numeric_safe_pit(Year))]
    } else if (!is.na(simulation_year)) {
      dt[, year := as.integer(simulation_year)]
    } else {
      dt[, year := NA_integer_]
    }
  } else {
    dt[, year := as.integer(to_numeric_safe_pit(year))]
  }
  
  if (!is.na(simulation_year) && "year" %in% names(dt)) {
    dt <- dt[is.na(year) | year == as.integer(simulation_year)]
    dt[is.na(year), year := as.integer(simulation_year)]
  }
  
  dt[]
}

aggregate_income_type_from_source <- function(source_name, scenario = c("bu", "sim"), simulation_year = current_pit_simulation_year()) {
  scenario <- match.arg(scenario)
  
  if (!exists(source_name, envir = .GlobalEnv)) {
    return(NULL)
  }
  
  src <- get(source_name, envir = .GlobalEnv)
  if (is.null(src)) {
    return(NULL)
  }
  
  dt <- tryCatch(
    as.data.table(copy(src)),
    error = function(e) data.table()
  )
  
  dt <- normalise_income_source(dt, simulation_year)
  if (nrow(dt) == 0L) {
    return(NULL)
  }
  
  if (scenario == "bu") {
    pit_mil_candidates <- c(
      "pitax_bu_mil",
      "pit_bu_mil",
      "bu_pit_mil",
      "sum_calc_pitax_bu_mil",
      "calc_pitax_bu_mil"
    )
    pit_lcu_candidates <- c(
      "pitax_bu_lcu",
      "pit_bu_lcu",
      "bu_pit_lcu",
      "calc_pitax_bu",
      "sum_calc_pitax_bu",
      "pitax_bu",
      "pit_bu",
      "tax_bu",
      "calc_pitax",
      "sum_calc_pitax",
      "pitax",
      "PIT"
    )
    gross_mil_candidates <- c(
      "gross_income_bu_mil",
      "base_gross_income_mil",
      "gross_income_mil",
      "gross_income_lcu_mil"
    )
    gross_lcu_candidates <- c(
      "gross_income_bu_lcu",
      "base_gross_income_lcu",
      "gross_income_lcu",
      "gross_income"
    )
    pit_out   <- "pitax_bu_mil"
    gross_out <- "gross_income_bu_mil"
  } else {
    pit_mil_candidates <- c(
      "pitax_sim_mil",
      "pit_sim_mil",
      "sim_pit_mil",
      "sum_calc_pitax_sim_mil",
      "calc_pitax_sim_mil"
    )
    pit_lcu_candidates <- c(
      "pitax_sim_lcu",
      "pit_sim_lcu",
      "sim_pit_lcu",
      "calc_pitax_sim",
      "sum_calc_pitax_sim",
      "pitax_sim",
      "pit_sim",
      "tax_sim",
      "calc_pitax",
      "sum_calc_pitax",
      "pitax",
      "PIT"
    )
    gross_mil_candidates <- c(
      "gross_income_sim_mil",
      "grown_gross_income_mil",
      "gross_income_mil",
      "gross_income_lcu_mil"
    )
    gross_lcu_candidates <- c(
      "gross_income_sim_lcu",
      "grown_gross_income_lcu",
      "gross_income_lcu",
      "gross_income"
    )
    pit_out   <- "pitax_sim_mil"
    gross_out <- "gross_income_sim_mil"
  }
  
  dt <- make_numeric_col_from_candidates(
    dt,
    ".__pit_mil_tmp__",
    mil_candidates = pit_mil_candidates,
    lcu_candidates = pit_lcu_candidates
  )
  
  dt <- make_numeric_col_from_candidates(
    dt,
    ".__gross_mil_tmp__",
    mil_candidates = gross_mil_candidates,
    lcu_candidates = gross_lcu_candidates
  )
  
  if (!has_useful_values(dt$.__pit_mil_tmp__)) {
    return(NULL)
  }
  
  id_col <- first_existing_col(
    dt,
    c(
      "taxpayer_id",
      "taxpayer",
      "id_taxpayer",
      "TIN",
      "tin",
      "pin",
      "pid",
      "person_id",
      "case_id"
    )
  )
  
  taxpayer_col <- first_existing_col(
    dt,
    c("taxpayers", "base_taxpayers", "n_taxpayers", "count_taxpayers")
  )
  
  if (!is.null(taxpayer_col)) {
    agg <- dt[
      ,
      .(
        taxpayers = sum_or_na(get(taxpayer_col)),
        gross_tmp = sum_or_na(.__gross_mil_tmp__),
        pit_tmp   = sum_or_na(.__pit_mil_tmp__)
      ),
      by = .(year, codsur_cdc)
    ]
  } else if (!is.null(id_col)) {
    agg <- dt[
      ,
      .(
        taxpayers = uniqueN(get(id_col)),
        gross_tmp = sum_or_na(.__gross_mil_tmp__),
        pit_tmp   = sum_or_na(.__pit_mil_tmp__)
      ),
      by = .(year, codsur_cdc)
    ]
  } else {
    agg <- dt[
      ,
      .(
        taxpayers = .N,
        gross_tmp = sum_or_na(.__gross_mil_tmp__),
        pit_tmp   = sum_or_na(.__pit_mil_tmp__)
      ),
      by = .(year, codsur_cdc)
    ]
  }
  
  setnames(agg, "gross_tmp", gross_out)
  setnames(agg, "pit_tmp",   pit_out)
  
  if (!has_useful_values(agg[[pit_out]])) {
    return(NULL)
  }
  
  setorder(agg, year, codsur_cdc)
  agg[]
}

find_income_type_aggregate <- function(scenario = c("bu", "sim"), simulation_year = current_pit_simulation_year()) {
  scenario <- match.arg(scenario)
  
  source_candidates <- if (scenario == "bu") {
    c(
      "PIT_BU_selected",
      "PIT_BU_dt",
      "PIT_BU_long_dt",
      "PIT_BU_taxpayer_dt",
      "PIT_FAST_YEAR",
      "pit_income_type_year_table_final",
      "pit_income_type_year_table"
    )
  } else {
    c(
      "PIT_SIM_selected",
      "PIT_SIM_dt",
      "PIT_SIM_long_dt",
      "PIT_SIM_taxpayer_dt",
      "pit_income_type_year_table_final",
      "pit_income_type_year_table"
    )
  }
  
  for (source_name in source_candidates) {
    agg <- aggregate_income_type_from_source(
      source_name     = source_name,
      scenario        = scenario,
      simulation_year = simulation_year
    )
    
    if (!is.null(agg) && nrow(agg) > 0L) {
      message(
        "Income type ",
        toupper(scenario),
        " values reconstructed from object: ",
        source_name
      )
      return(agg)
    }
  }
  
  NULL
}

# Step3 STANDARDIZE INCOME TYPE TABLE ----

standardize_income_type_table <- function(tbl) {
  simulation_year <- current_pit_simulation_year()
  dt <- as.data.table(copy(tbl))
  
  if (nrow(dt) == 0L && length(names(dt)) == 0L) {
    dt <- data.table(
      year                 = integer(),
      codsur_cdc           = character(),
      taxpayers            = numeric(),
      gross_income_bu_mil  = numeric(),
      gross_income_sim_mil = numeric(),
      pitax_bu_mil         = numeric(),
      pitax_sim_mil        = numeric(),
      fiscal_impact_mil    = numeric(),
      etr_bu_percent       = numeric(),
      etr_sim_percent      = numeric()
    )
  }
  
  dt <- rename_if_present(dt, "base_taxpayers",             "taxpayers")
  dt <- rename_if_present(dt, "bu_pit_lcu_mil",             "pitax_bu_mil")
  dt <- rename_if_present(dt, "sim_pit_lcu_mil",            "pitax_sim_mil")
  dt <- rename_if_present(dt, "pit_bu_lcu_mil",             "pitax_bu_mil")
  dt <- rename_if_present(dt, "pit_sim_lcu_mil",            "pitax_sim_mil")
  dt <- rename_if_present(dt, "bu_pit_mil",                 "pitax_bu_mil")
  dt <- rename_if_present(dt, "sim_pit_mil",                "pitax_sim_mil")
  dt <- rename_if_present(dt, "base_gross_income_lcu_mil",  "gross_income_bu_mil")
  dt <- rename_if_present(dt, "grown_gross_income_lcu_mil", "gross_income_sim_mil")
  dt <- rename_if_present(dt, "fiscal_impact_lcu_mil",      "fiscal_impact_mil")
  
  if (!"year" %in% names(dt)) {
    dt[, year := simulation_year]
  }
  
  if (!"codsur_cdc" %in% names(dt)) {
    dt[, codsur_cdc := NA_character_]
  }
  
  dt[, year       := as.integer(to_numeric_safe_pit(year))]
  dt[, codsur_cdc := trimws(as.character(codsur_cdc))]
  dt[is.na(codsur_cdc) | !nzchar(codsur_cdc), codsur_cdc := "Unknown"]
  
  dt <- make_numeric_col_from_candidates(
    dt, "gross_income_bu_mil",
    mil_candidates = c("gross_income_bu_mil",  "base_gross_income_mil"),
    lcu_candidates = c("gross_income_bu_lcu",  "base_gross_income_lcu")
  )
  
  dt <- make_numeric_col_from_candidates(
    dt, "gross_income_sim_mil",
    mil_candidates = c("gross_income_sim_mil", "grown_gross_income_mil"),
    lcu_candidates = c("gross_income_sim_lcu", "grown_gross_income_lcu")
  )
  
  dt <- make_numeric_col_from_candidates(
    dt, "pitax_bu_mil",
    mil_candidates = c("pitax_bu_mil",  "bu_pit_mil",  "pit_bu_mil"),
    lcu_candidates = c("pitax_bu_lcu",  "bu_pit_lcu",  "pit_bu_lcu")
  )
  
  dt <- make_numeric_col_from_candidates(
    dt, "pitax_sim_mil",
    mil_candidates = c("pitax_sim_mil", "sim_pit_mil", "pit_sim_mil"),
    lcu_candidates = c("pitax_sim_lcu", "sim_pit_lcu", "pit_sim_lcu")
  )
  
  if (!"taxpayers" %in% names(dt)) {
    dt[, taxpayers := NA_real_]
  } else {
    dt[, taxpayers := to_numeric_safe_pit(taxpayers)]
  }
  
  bu_missing  <- !"pitax_bu_mil"  %in% names(dt) || !has_useful_values(dt$pitax_bu_mil)
  sim_missing <- !"pitax_sim_mil" %in% names(dt) || !has_useful_values(dt$pitax_sim_mil)
  
  bu_agg  <- NULL
  sim_agg <- NULL
  
  if (bu_missing || !has_useful_values(dt$gross_income_bu_mil)) {
    bu_agg <- find_income_type_aggregate("bu", simulation_year)
  }
  
  if (sim_missing || !has_useful_values(dt$gross_income_sim_mil)) {
    sim_agg <- find_income_type_aggregate("sim", simulation_year)
  }
  
  if (!is.null(bu_agg) && nrow(bu_agg) > 0L) {
    bu_agg <- rename_cols_to_calc(bu_agg, c("taxpayers", "gross_income_bu_mil", "pitax_bu_mil"))
    dt <- merge(dt, bu_agg, by = c("year", "codsur_cdc"), all = TRUE)
    dt <- fill_missing_from_col(dt, "taxpayers",           "taxpayers_calc")
    dt <- fill_missing_from_col(dt, "gross_income_bu_mil", "gross_income_bu_mil_calc")
    dt <- fill_missing_from_col(dt, "pitax_bu_mil",        "pitax_bu_mil_calc")
  }
  
  if (!is.null(sim_agg) && nrow(sim_agg) > 0L) {
    sim_agg <- rename_cols_to_calc(sim_agg, c("taxpayers", "gross_income_sim_mil", "pitax_sim_mil"))
    dt <- merge(dt, sim_agg, by = c("year", "codsur_cdc"), all = TRUE)
    dt <- fill_missing_from_col(dt, "taxpayers",            "taxpayers_calc")
    dt <- fill_missing_from_col(dt, "gross_income_sim_mil", "gross_income_sim_mil_calc")
    dt <- fill_missing_from_col(dt, "pitax_sim_mil",        "pitax_sim_mil_calc")
  }
  
  helper_cols <- names(dt)[grepl("_calc$", names(dt))]
  if (length(helper_cols) > 0L) {
    dt[, (helper_cols) := NULL]
  }
  
  dt[, fiscal_impact_mil := pitax_sim_mil - pitax_bu_mil]
  dt[, etr_bu_percent  := fifelse(gross_income_bu_mil  > 0, 100 * pitax_bu_mil  / gross_income_bu_mil,  NA_real_)]
  dt[, etr_sim_percent := fifelse(gross_income_sim_mil > 0, 100 * pitax_sim_mil / gross_income_sim_mil, NA_real_)]
  
  dt <- remove_raw_lcu_columns(dt)
  
  keep_cols <- c(
    "year", "codsur_cdc", "taxpayers",
    "gross_income_bu_mil", "gross_income_sim_mil",
    "pitax_bu_mil", "pitax_sim_mil",
    "fiscal_impact_mil", "etr_bu_percent", "etr_sim_percent"
  )
  keep_cols <- keep_cols[keep_cols %in% names(dt)]
  dt <- dt[, ..keep_cols]
  
  if ("year" %in% names(dt) && !is.na(simulation_year)) {
    dt <- dt[year == as.integer(simulation_year)]
  }
  
  income_cols_round_1 <- intersect(
    c("gross_income_bu_mil", "gross_income_sim_mil",
      "pitax_bu_mil", "pitax_sim_mil",
      "fiscal_impact_mil", "etr_bu_percent", "etr_sim_percent"),
    names(dt)
  )
  
  if (length(income_cols_round_1) > 0L) {
    dt[, (income_cols_round_1) := lapply(
      .SD, function(x) round(to_numeric_safe_pit(x), 1)
    ), .SDcols = income_cols_round_1]
  }
  
  if (nrow(dt) > 0L) {
    setorder(dt, year, codsur_cdc)
  }
  
  setcolorder(dt, keep_cols)
  dt[]
}

# Step4 STANDARDIZE SECTOR TABLE ----

standardize_sector_table <- function(tbl) {
  dt <- as.data.table(copy(tbl))
  
  if (nrow(dt) == 0L && length(names(dt)) == 0L) {
    return(data.table())
  }
  
  dt <- rename_if_present(dt, "gross_income_lcu_mil",  "gross_income_mil")
  dt <- rename_if_present(dt, "pit_bu_lcu_mil",        "pitax_bu_mil")
  dt <- rename_if_present(dt, "pit_sim_lcu_mil",       "pitax_sim_mil")
  dt <- rename_if_present(dt, "pitax_bu_lcu_mil",      "pitax_bu_mil")
  dt <- rename_if_present(dt, "pitax_sim_lcu_mil",     "pitax_sim_mil")
  dt <- rename_if_present(dt, "fiscal_impact_lcu_mil", "fiscal_impact_mil")
  
  dt <- make_numeric_col_from_candidates(
    dt, "gross_income_mil",
    mil_candidates = c("gross_income_mil", "gross_income_lcu_mil"),
    lcu_candidates = c("gross_income_lcu")
  )
  
  dt <- make_numeric_col_from_candidates(
    dt, "pitax_bu_mil",
    mil_candidates = c("pitax_bu_mil", "pit_bu_mil",  "pit_bu_lcu_mil"),
    lcu_candidates = c("pitax_bu_lcu", "pit_bu_lcu")
  )
  
  dt <- make_numeric_col_from_candidates(
    dt, "pitax_sim_mil",
    mil_candidates = c("pitax_sim_mil", "pit_sim_mil", "pit_sim_lcu_mil"),
    lcu_candidates = c("pitax_sim_lcu", "pit_sim_lcu")
  )
  
  if (!"fiscal_impact_mil" %in% names(dt)) {
    dt[, fiscal_impact_mil := pitax_sim_mil - pitax_bu_mil]
  } else {
    dt[, fiscal_impact_mil := to_numeric_safe_pit(fiscal_impact_mil)]
  }
  
  if (!"taxpayers" %in% names(dt)) {
    dt[, taxpayers := NA_real_]
  } else {
    dt[, taxpayers := to_numeric_safe_pit(taxpayers)]
  }
  
  if (!"year" %in% names(dt)) {
    dt[, year := current_pit_simulation_year()]
  } else {
    dt[, year := as.integer(to_numeric_safe_pit(year))]
  }
  
  if (!"nace_2" %in% names(dt)) {
    dt[, nace_2 := "Unknown"]
  } else {
    dt[, nace_2 := trimws(as.character(nace_2))]
    dt[is.na(nace_2) | !nzchar(nace_2), nace_2 := "Unknown"]
  }
  
  dt[, etr_bu_percent  := fifelse(gross_income_mil > 0, 100 * pitax_bu_mil  / gross_income_mil, NA_real_)]
  dt[, etr_sim_percent := fifelse(gross_income_mil > 0, 100 * pitax_sim_mil / gross_income_mil, NA_real_)]
  
  cols_round_1 <- intersect(
    c("gross_income_mil", "pitax_bu_mil", "pitax_sim_mil",
      "fiscal_impact_mil", "etr_bu_percent", "etr_sim_percent"),
    names(dt)
  )
  
  if (length(cols_round_1) > 0L) {
    dt[, (cols_round_1) := lapply(
      .SD, function(x) round(to_numeric_safe_pit(x), 1)
    ), .SDcols = cols_round_1]
  }
  
  dt <- remove_raw_lcu_columns(dt)
  
  keep_cols <- c(
    "year", "nace_2", "taxpayers", "gross_income_mil",
    "pitax_bu_mil", "pitax_sim_mil",
    "fiscal_impact_mil", "etr_bu_percent", "etr_sim_percent"
  )
  keep_cols <- keep_cols[keep_cols %in% names(dt)]
  dt <- dt[, ..keep_cols]
  
  # Sort by nace_2 numeric ascending (01, 02 ... 99), unknowns last
  if (nrow(dt) > 0L) {
    dt[, nace_2_numeric := suppressWarnings(as.integer(nace_2))]
    data.table::setorder(dt, year, nace_2_numeric, na.last = TRUE)
    dt[, nace_2_numeric := NULL]
  }
  
  setcolorder(dt, keep_cols)
  dt[]
}

# Step5 NACE 2-DIGIT LOOKUP ----
# nace_2      = 2-digit NACE code (join key, kept as-is)
# section     = NACE section letter (A, B, C ...)
# description = official sector description

nace2_labels <- data.table::data.table(
  nace_2 = c(
    "01", "02", "03",
    "05", "06", "07", "08", "09",
    "10", "11", "12", "13", "14", "15", "16", "17", "18", "19",
    "20", "21", "22", "23", "24", "25", "26", "27", "28", "29",
    "30", "31", "32", "33",
    "35",
    "36", "37", "38", "39",
    "41", "42", "43",
    "45", "46", "47",
    "49", "50", "51", "52", "53",
    "55", "56",
    "58", "59", "60", "61", "62", "63",
    "64", "65", "66",
    "68",
    "69", "70", "71", "72", "73", "74", "75",
    "77", "78", "79", "80", "81", "82",
    "84",
    "85",
    "86", "87", "88",
    "90", "91", "92", "93",
    "94", "95", "96",
    "97", "98",
    "99",
    "NotAvailable"
  ),
  section = c(
    "A", "A", "A",
    "B", "B", "B", "B", "B",
    "C", "C", "C", "C", "C", "C", "C", "C", "C", "C",
    "C", "C", "C", "C", "C", "C", "C", "C", "C", "C",
    "C", "C", "C", "C",
    "D",
    "E", "E", "E", "E",
    "F", "F", "F",
    "G", "G", "G",
    "H", "H", "H", "H", "H",
    "I", "I",
    "J", "J", "J", "J", "J", "J",
    "K", "K", "K",
    "L",
    "M", "M", "M", "M", "M", "M", "M",
    "N", "N", "N", "N", "N", "N",
    "O",
    "P",
    "Q", "Q", "Q",
    "R", "R", "R", "R",
    "S", "S", "S",
    "T", "T",
    "U",
    "Z"
  ),
  description = c(
    "Agriculture, forestry and fishing",
    "Agriculture, forestry and fishing",
    "Agriculture, forestry and fishing",
    "Mining and quarrying",
    "Mining and quarrying",
    "Mining and quarrying",
    "Mining and quarrying",
    "Mining and quarrying",
    "Manufacturing",
    "Manufacturing",
    "Manufacturing",
    "Manufacturing",
    "Manufacturing",
    "Manufacturing",
    "Manufacturing",
    "Manufacturing",
    "Manufacturing",
    "Manufacturing",
    "Manufacturing",
    "Manufacturing",
    "Manufacturing",
    "Manufacturing",
    "Manufacturing",
    "Manufacturing",
    "Manufacturing",
    "Manufacturing",
    "Manufacturing",
    "Manufacturing",
    "Manufacturing",
    "Manufacturing",
    "Manufacturing",
    "Manufacturing",
    "Electricity, gas, steam and air conditioning supply",
    "Water supply; sewerage; waste management and remediation activities",
    "Water supply; sewerage; waste management and remediation activities",
    "Water supply; sewerage; waste management and remediation activities",
    "Water supply; sewerage; waste management and remediation activities",
    "Construction",
    "Construction",
    "Construction",
    "Wholesale and retail trade; repair of motor vehicles and motorcycles",
    "Wholesale and retail trade; repair of motor vehicles and motorcycles",
    "Wholesale and retail trade; repair of motor vehicles and motorcycles",
    "Transportation and storage",
    "Transportation and storage",
    "Transportation and storage",
    "Transportation and storage",
    "Transportation and storage",
    "Accommodation and food service activities",
    "Accommodation and food service activities",
    "Information and communication",
    "Information and communication",
    "Information and communication",
    "Information and communication",
    "Information and communication",
    "Information and communication",
    "Financial and insurance activities",
    "Financial and insurance activities",
    "Financial and insurance activities",
    "Real estate activities",
    "Professional, scientific and technical activities",
    "Professional, scientific and technical activities",
    "Professional, scientific and technical activities",
    "Professional, scientific and technical activities",
    "Professional, scientific and technical activities",
    "Professional, scientific and technical activities",
    "Professional, scientific and technical activities",
    "Administrative and support service activities",
    "Administrative and support service activities",
    "Administrative and support service activities",
    "Administrative and support service activities",
    "Administrative and support service activities",
    "Administrative and support service activities",
    "Public administration and defence; compulsory social security",
    "Education",
    "Human health and social work activities",
    "Human health and social work activities",
    "Human health and social work activities",
    "Arts, entertainment and recreation",
    "Arts, entertainment and recreation",
    "Arts, entertainment and recreation",
    "Arts, entertainment and recreation",
    "Other service activities",
    "Other service activities",
    "Other service activities",
    "Activities of households as employers; undifferentiated goods and services producing activities of households for own use",
    "Activities of households as employers; undifferentiated goods and services producing activities of households for own use",
    "Activities of extraterritorial organisations and bodies",
    "Not classified"
  )
)

# Step6 RUN INCOME TYPE POSTPROCESSING ----

if (exists("pit_income_type_year_table_final", envir = .GlobalEnv)) {
  pit_income_type_year_table_final <- standardize_income_type_table(
    get("pit_income_type_year_table_final", envir = .GlobalEnv)
  )
  assign("pit_income_type_year_table_final", pit_income_type_year_table_final, envir = .GlobalEnv)
  assign("pit_income_type_year_table", copy(pit_income_type_year_table_final), envir = .GlobalEnv)
  message("Postprocessed pit_income_type_year_table_final: BU/SIM million columns only.")
} else {
  bu_agg  <- find_income_type_aggregate("bu")
  sim_agg <- find_income_type_aggregate("sim")
  
  if (!is.null(bu_agg) || !is.null(sim_agg)) {
    if (is.null(bu_agg))  bu_agg  <- data.table(year = integer(), codsur_cdc = character())
    if (is.null(sim_agg)) sim_agg <- data.table(year = integer(), codsur_cdc = character())
    
    pit_income_type_year_table_final <- merge(
      bu_agg, sim_agg,
      by  = c("year", "codsur_cdc"),
      all = TRUE
    )
    
    pit_income_type_year_table_final <- standardize_income_type_table(
      pit_income_type_year_table_final
    )
    
    assign("pit_income_type_year_table_final", pit_income_type_year_table_final, envir = .GlobalEnv)
    assign("pit_income_type_year_table", copy(pit_income_type_year_table_final), envir = .GlobalEnv)
    message("Created pit_income_type_year_table_final from available BU/SIM objects.")
  }
}

# Step7 RUN SECTOR POSTPROCESSING ----

if (exists("pit_nace_sector_table_final", envir = .GlobalEnv)) {
  pit_nace_sector_table_final <- standardize_sector_table(
    get("pit_nace_sector_table_final", envir = .GlobalEnv)
  )
  assign("pit_nace_sector_table_final", pit_nace_sector_table_final, envir = .GlobalEnv)
  assign("pit_nace_sector_table", copy(pit_nace_sector_table_final), envir = .GlobalEnv)
  message("Postprocessed pit_nace_sector_table_final: LCU million columns only.")
}

# Step8 ADD SECTION LETTER AND DESCRIPTION TO SECTOR TABLE ----

if (exists("pit_nace_sector_table", envir = .GlobalEnv)) {
  pit_nace_sector_table <- merge(
    get("pit_nace_sector_table", envir = .GlobalEnv),
    nace2_labels[, .(nace_2, section, description)],
    by    = "nace_2",
    all.x = TRUE
  )
  
  # Label any unmatched codes
  pit_nace_sector_table[is.na(section),     section     := "Z"]
  pit_nace_sector_table[is.na(description), description := "Not classified"]
  
  # Sort: section A -> Z, then nace_2 numeric within section, unknowns last
  pit_nace_sector_table[, nace_2_numeric := suppressWarnings(as.integer(nace_2))]
  data.table::setorder(pit_nace_sector_table, section, nace_2_numeric, na.last = TRUE)
  pit_nace_sector_table[, nace_2_numeric := NULL]
  
  # Column order: nace_2 | section | description | rest
  data.table::setcolorder(
    pit_nace_sector_table,
    c(
      "nace_2", "section", "description",
      setdiff(names(pit_nace_sector_table), c("nace_2", "section", "description"))
    )
  )
  
  assign("pit_nace_sector_table",       pit_nace_sector_table, envir = .GlobalEnv)
  assign("pit_nace_sector_table_final", pit_nace_sector_table, envir = .GlobalEnv)
  message("NACE section letter and description added; table sorted A to Z.")
}
