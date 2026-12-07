# Run-MultiYear-IALS.R ----

local({
  
  suppressPackageStartupMessages(library(data.table))
  
  # Step1 INPUTS AND FILE CHECK ----
  if (!exists("PIT_CACHE", envir = .GlobalEnv)) stop("PIT_CACHE missing. Run InitialLoad-Module.R first.")
  pc            <- get("PIT_CACHE", envir = .GlobalEnv)
  selected_year <- as.integer(get("SimulationYear", envir = .GlobalEnv))
  all_years     <- sort(as.integer(pc$available_years))
  if (!selected_year %in% all_years) stop("SimulationYear ", selected_year, " is not a cache year.")
  run_years <- c(setdiff(all_years, selected_year), selected_year)
  cache_tag <- Sys.getenv("PIT_CACHE_TAG", unset = "dev")
  
  fast_file_for <- function(yr) {
    f <- NULL
    if (!is.null(pc$fast_year_files) && as.character(yr) %in% names(pc$fast_year_files))
      f <- as.character(pc$fast_year_files[[as.character(yr)]])
    if (is.null(f) || !file.exists(f))
      f <- file.path("Data", "PIT", "Cache", paste0("PIT_FAST_", cache_tag, "_", yr, ".RData"))
    if (!file.exists(f)) stop("Fast cache file not found for year ", yr, ": ", f)
    f
  }
  fast_files <- unname(vapply(run_years, fast_file_for, character(1)))
  
  per_year_outputs <- c("PIT_FAST_YEAR", "PIT_taxpayer_wide_dt", "PIT_BU_taxpayer_dt", "PIT_SIM_taxpayer_dt",
                        "pit_income_type_year_table_final", "pit_nace_sector_table_final")
  
  message("============================================================")
  message("Multi-year microsimulation. Years: ", paste(run_years, collapse = ", "),
          " (selected year ", selected_year, " last)")
  message("============================================================")
  
  # Step2 LOOP OVER YEARS ----
  totals <- vector("list", length(run_years))
  for (i in seq_along(run_years)) {
    yr <- run_years[i]
    rm(list = intersect(per_year_outputs, ls(envir = .GlobalEnv)), envir = .GlobalEnv)
    gc(FALSE)
    t0 <- Sys.time()
    
    load(fast_files[i], envir = .GlobalEnv)
    if (!exists("PIT_FAST_YEAR", envir = .GlobalEnv)) stop("PIT_FAST_YEAR not found in ", fast_files[i])
    assign("SimulationYear",  yr, envir = .GlobalEnv)
    assign("simulation_year", yr, envir = .GlobalEnv)
    
    source("Scripts/PIT/TaxCalculator_IALS.R", local = .GlobalEnv)
    
    w <- get("PIT_taxpayer_wide_dt", envir = .GlobalEnv)
    totals[[i]] <- data.table::data.table(
      year                   = yr,
      taxpayers              = nrow(w),
      gross_income_mln       = sum(w$total_gross_income, na.rm = TRUE) / 1e6,
      pitax_bu_raw_mln       = sum(w$pitax_bu,           na.rm = TRUE) / 1e6,
      pitax_sim_raw_mln      = sum(w$pitax_sim,          na.rm = TRUE) / 1e6,
      wages_pit_bu_mln       = sum(w$wages_pit_bu,       na.rm = TRUE) / 1e6,
      wages_pit_sim_mln      = sum(w$wages_pit_sim,      na.rm = TRUE) / 1e6,
      investment_pit_bu_mln  = sum(w$investment_pit_bu,  na.rm = TRUE) / 1e6,
      investment_pit_sim_mln = sum(w$investment_pit_sim, na.rm = TRUE) / 1e6
    )
    rm(w)
    
    message(sprintf("Multi-year run %d (%d of %d): BU %.1f | SIM %.1f | delta %.1f (unscaled MDL mln) | %.1f s",
                    yr, i, length(run_years),
                    totals[[i]]$pitax_bu_raw_mln, totals[[i]]$pitax_sim_raw_mln,
                    totals[[i]]$pitax_sim_raw_mln - totals[[i]]$pitax_bu_raw_mln,
                    as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  }
  
  # Step3 OUTPUT ----
  pit_multi_year_totals <- data.table::rbindlist(totals, use.names = TRUE)
  data.table::setorder(pit_multi_year_totals, year)
  assign("pit_multi_year_totals", pit_multi_year_totals, envir = .GlobalEnv)
  assign("SimulationYear",  selected_year, envir = .GlobalEnv)
  assign("simulation_year", selected_year, envir = .GlobalEnv)
  message("pit_multi_year_totals created (", nrow(pit_multi_year_totals), " years). Selected year: ", selected_year)
})
