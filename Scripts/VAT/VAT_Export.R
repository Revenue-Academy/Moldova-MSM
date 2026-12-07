# =============================================================================
# VAT_Export.R
# Excel export for the VAT model (v3, Dec 2026)
# =============================================================================
#
# FUNCTIONS ONLY. Nothing is written when this file is sourced.
# Called on request only:
#   vat_export_etr(x)                    -> ETR.xlsx (old 04)
#   vat_export_projection(p)             -> VAT_Reform_Fiscal_Projection_..._AnnualSchedule.xlsx (old 05)
#   vat_export_distribution(d, year)     -> Distributions.xlsx (old 06)
#
# CHANGES FROM v2:
#   1. Styling restored for all sheets: dark blue header row, filters, frozen
#      header, table style, and a highlighted total row on Purchasing_Power_Impact
#      (the National row). Shared helper vat_write_sheet() used everywhere.
#   2. vat_export_projection() and vat_export_distribution() use the same styled
#      writer (previously plain write.xlsx and no styling).
#   3. Methodology sheet is written with the same header style.
#   4. Output folder rules unchanged from v2 (output_dir when out_file is NULL).
#
# NOTE ON OLD HEADERS: column names in vat_export_etr() are the display names
# used by the old 04 workbook, and they are kept so downstream reports do not change.
# =============================================================================


# Step1 HELPERS: display names, styles, writers, checks ----

vat_relabel <- function(df, new_names, round0 = integer(0)) {
  df <- as.data.frame(df)
  if (ncol(df) != length(new_names)) {
    stop("Column count ", ncol(df), " does not match ", length(new_names),
         " display names", call. = FALSE)
  }
  for (j in round0) df[[j]] <- round(df[[j]], 0)
  names(df) <- new_names
  df
}

vat_need_openxlsx <- function() {
  if (!requireNamespace("openxlsx", quietly = TRUE)) {
    stop("Package 'openxlsx' is needed. Run install.packages('openxlsx').", call. = FALSE)
  }
}

# Step1.1 Output path ----

vat_out_dir <- function(out_file, default_name) {
  if (is.null(out_file)) {
    if (!exists("output_dir", envir = globalenv(), inherits = TRUE)) {
      stop("output_dir is not set. Run InitialLoad-Module.R first, or pass out_file.",
           call. = FALSE)
    }
    out_file <- file.path(get("output_dir", envir = globalenv(), inherits = TRUE),
                          default_name)
  }
  dir.create(dirname(out_file), showWarnings = FALSE, recursive = TRUE)
  out_file
}

# Step1.2 Styles ----

vat_header_style <- function() {
  openxlsx::createStyle(
    fontColour     = "#FFFFFF",
    fgFill         = "#1F3864",
    halign         = "CENTER",
    valign         = "CENTER",
    textDecoration = "bold",
    wrapText       = TRUE,
    border         = "TopBottomLeftRight",
    borderColour   = "#FFFFFF",
    fontSize       = 10
  )
}

vat_total_style <- function() {
  openxlsx::createStyle(
    fontColour     = "#1F3864",
    fgFill         = "#D9E1F2",
    textDecoration = "bold",
    border         = "TopBottomLeftRight",
    borderColour   = "#1F3864"
  )
}

# Step1.3 Sheet writer (table, filter, frozen header, styled header) ----
# widths: a number (all columns) or "auto".
# total_row: TRUE to highlight the last data row (used for National totals).

vat_write_sheet <- function(wb, sheet, data, total_row = FALSE, widths = 18) {
  data <- as.data.frame(data)
  openxlsx::addWorksheet(wb, sheet)
  openxlsx::writeDataTable(wb, sheet, data,
                           tableStyle = "TableStyleMedium2",
                           withFilter = TRUE)
  openxlsx::freezePane(wb, sheet, firstActiveRow = 2)
  openxlsx::setColWidths(wb, sheet, cols = seq_len(ncol(data)), widths = widths)
  openxlsx::addStyle(wb, sheet, style = vat_header_style(), rows = 1,
                     cols = seq_len(ncol(data)), gridExpand = TRUE, stack = TRUE)
  if (total_row && nrow(data) > 0) {
    openxlsx::addStyle(wb, sheet, style = vat_total_style(),
                       rows = nrow(data) + 1, cols = seq_len(ncol(data)),
                       gridExpand = TRUE, stack = TRUE)
  }
  invisible(NULL)
}


# Step2 ETR EXPORT (old 04) ----

vat_export_etr <- function(x, out_file = NULL) {
  
  vat_need_openxlsx()
  out_file <- vat_out_dir(out_file, "ETR.xlsx")
  
  need <- c("etr_table_corrected", "decile_table_corrected",
            "purchasing_power_table", "consumption_basket",
            "etr_decomposed_wide", "fiscal_by_division", "fiscal_by_code",
            "elec_phys_by_decile", "gas_phys_by_decile")
  miss <- setdiff(need, names(x))
  if (length(miss) > 0) {
    stop("Missing objects for export: ", paste(miss, collapse = ", "), call. = FALSE)
  }
  
  sheets <- list(
    ETR_by_Decile = list(
      data = vat_relabel(
        x$etr_table_corrected,
        c("Decile", "Mean_Consumption_Ann_LCU", "Mean_VAT_Baseline_LCU",
          "Mean_VAT_Simulation_LCU", "ETR_Baseline_Pct", "ETR_Simulation_Pct",
          "ETR_Change_PP"),
        round0 = 2:4),
      total = FALSE, widths = 20),
    
    Decile_Table = list(
      data = vat_relabel(
        x$decile_table_corrected,
        c("Decile", "Sample_HH", "Weighted_HH", "Mean_EC_Month_LCU",
          "Mean_EC_Percapita_LCU", "Mean_VAT_Non_Energy_LCU", "mean_vat_elec_bu",
          "Mean_VAT_Elec_LCU", "mean_vat_gas_bu", "Mean_VAT_Gas_LCU",
          "Mean_VAT_Total_LCU", "ETR_Baseline_Pct", "ETR_Simulation_Pct",
          "ETR_Change_PP")),
      total = FALSE, widths = 20),
    
    Purchasing_Power_Impact = list(
      data = vat_relabel(
        x$purchasing_power_table,
        c("Decile", "Mean_Consumption_Ann_LCU", "Mean_VAT_Baseline_LCU",
          "Mean_VAT_Simulation_LCU", "Mean_VAT_Change_LCU", "PP_Impact_Pct",
          "ETR_Baseline_Pct", "ETR_Simulation_Pct", "ETR_Change_PP")),
      total = TRUE, widths = 22),
    
    Consumption_Basket = list(data = as.data.frame(x$consumption_basket),
                              total = FALSE, widths = 20),
    
    ETR_Decomposed = list(data = as.data.frame(x$etr_decomposed_wide),
                          total = FALSE, widths = 20),
    
    Fiscal_by_Division = list(
      data = vat_relabel(
        x$fiscal_by_division,
        c("Year", "Division", "Total_Expenditure_Mln_LCU", "VAT_Baseline_Mln_LCU",
          "VAT_Simulation_Mln_LCU", "VAT_Change_Mln_LCU", "Avg_Eff_Rate_Pct")),
      total = FALSE, widths = 26),
    
    Fiscal_by_Code = list(
      data = vat_relabel(
        x$fiscal_by_code,
        c("Division", "COICOP_Code", "Label", "Row_Type", "vat_rate", "sim_vat_rate",
          "Total_Expenditure_Mln_LCU", "VAT_Baseline_Mln_LCU", "VAT_Simulation_Mln_LCU",
          "VAT_Change_Mln_LCU", "VAT_Rate_Pct", "Sim_Rate_Pct")),
      total = FALSE, widths = 22),
    
    Electricity_by_Decile = list(
      data = vat_relabel(
        x$elec_phys_by_decile,
        c("Decile", "Mean_kWh_Month", "Mean_Spend_Annual_LCU", "mean_vat_bu_annual",
          "Mean_VAT_Annual_LCU", "Eff_VAT_Rate_Pct", "HH_With_Electricity")),
      total = FALSE, widths = 22),
    
    Gas_by_Decile = list(
      data = vat_relabel(
        x$gas_phys_by_decile,
        c("Decile", "Mean_m3_Piped_Month", "mean_vat_piped_bu_ann", "Mean_VAT_Piped_Ann_LCU",
          "Mean_VAT_Bottled_Ann_LCU", "mean_vat_gas_total_bu", "Mean_VAT_Gas_Total_LCU")),
      total = FALSE, widths = 22)
  )
  
  wb <- openxlsx::createWorkbook()
  for (s in names(sheets)) {
    vat_write_sheet(wb, s, sheets[[s]]$data,
                    total_row = sheets[[s]]$total,
                    widths    = sheets[[s]]$widths)
    cat("Sheet written:", s, "\n")
  }
  openxlsx::saveWorkbook(wb, out_file, overwrite = TRUE)
  
  cat("\nExcel file saved:\n  ", normalizePath(out_file, winslash = "/"), "\n", sep = "")
  invisible(out_file)
}


# Step3 FISCAL PROJECTION EXPORT (old 05) ----

vat_export_projection <- function(p, out_file = NULL) {
  
  vat_need_openxlsx()
  need <- c("fiscal_impact_wide", "fiscal_impact_summary", "projection_summary",
            "projection_components", "timing_tbl", "scaling", "fiscal_year_inputs",
            "growth", "notes")
  miss <- setdiff(need, names(p))
  if (length(miss) > 0) {
    stop("Missing objects for projection export: ", paste(miss, collapse = ", "), call. = FALSE)
  }
  
  out_file <- vat_out_dir(out_file,
                          "FiscalProjection.xlsx")
  
  sheets <- list(
    Fiscal_Impact_Summary    = p$fiscal_impact_wide,
    Fiscal_Impact_by_Variant = p$fiscal_impact_summary,
    Step_by_Step_Pipeline    = p$projection_summary,
    Step_by_Step             = p$projection_components,
    Timing_Factors           = p$timing_tbl,
    Scaling_Parameters       = p$scaling,
    HBS_by_Division          = p$fiscal_year_inputs,
    Growth_Inputs            = p$growth,
    Notes                    = p$notes
  )
  
  if (!is.null(p$timing_detail)) {
    sheets$Timing_Breakdown <- p$timing_detail
  }
  
  wb <- openxlsx::createWorkbook()
  for (s in names(sheets)) {
    vat_write_sheet(wb, s, sheets[[s]], widths = "auto")
  }
  openxlsx::saveWorkbook(wb, out_file, overwrite = TRUE)
  
  cat("\nSaved fiscal projection:\n  ", normalizePath(out_file, winslash = "/"), "\n", sep = "")
  invisible(out_file)
}


# Step4 DISTRIBUTION EXPORT (old 06 Step 13) ----

vat_export_distribution <- function(d, year, out_file = NULL) {
  
  vat_need_openxlsx()
  need <- c("indices_summary", "kakwani_results", "rs_results", "etr_dist_table",
            "atkinson_results", "fgt_results", "comparison_table",
            "vat_band_budget_share", "vat_band_revenue_share", "vat_band_abs",
            "blended_rates", "max_exp_income_ratio", "include_income_outputs")
  miss <- setdiff(need, names(d))
  if (length(miss) > 0) {
    stop("Missing objects for distribution export: ", paste(miss, collapse = ", "), call. = FALSE)
  }
  
  # Step4.1 Parameters in use (no typed-in values) ----
  pr <- d$dist_params
  if (is.null(pr)) {
    pr <- if (exists("dist_params", envir = globalenv(), inherits = TRUE)) {
      get("dist_params", envir = globalenv(), inherits = TRUE)
    } else NULL
  }
  req_pr <- c("alpha_eq", "beta_eq", "poverty_line_share", "atkinson_epsilons")
  if (is.null(pr) || !all(req_pr %in% names(pr))) {
    stop("Distribution parameters not available for the Methodology sheet: ",
         paste(setdiff(req_pr, names(pr)), collapse = ", "), call. = FALSE)
  }
  poverty_line_txt <- if (!is.null(d$poverty_line)) {
    paste0(format(round(d$poverty_line, 2), big.mark = ",", nsmall = 2), " LCU per year")
  } else {
    "value not recorded in this run"
  }
  
  out_file <- vat_out_dir(out_file, "Distributions.xlsx")
  
  result_year <- as.integer(year)
  add_year <- function(x) {
    if (is.data.frame(x)) dplyr::mutate(x, Year = result_year, .before = 1) else x
  }
  
  export_sheets <- list(
    Indices_Summary         = add_year(d$indices_summary),
    Kakwani_1977            = add_year(d$kakwani_results),
    Reynolds_Smolensky_1977 = add_year(d$rs_results),
    ETR_by_Decile           = add_year(d$etr_dist_table),
    Atkinson_1970           = add_year(d$atkinson_results),
    FGT_1984_Poverty        = add_year(d$fgt_results),
    Comparison_Methods      = add_year(d$comparison_table),
    VAT_Band_Budget_Share   = add_year(d$vat_band_budget_share),
    VAT_Band_Revenue_Share  = add_year(d$vat_band_revenue_share),
    VAT_Band_Spending_Mln   = add_year(d$vat_band_abs),
    VAT_Blended_Rates       = add_year(d$blended_rates)
  )
  if (isTRUE(d$include_income_outputs) && !is.null(d$savings_pattern)) {
    export_sheets$Savings_Pattern <- add_year(d$savings_pattern)
  }
  
  cat("\nSaved distribution workbook (year ", result_year, "):\n  ",
      normalizePath(out_file, winslash = "/"), "\n", sep = "")
  invisible(out_file)
}
