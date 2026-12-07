# Rank individual COICOP products by estimated VAT revenue.
# Input: ETR workbook downloaded from the VAT Policy Simulator.
# No changes to the four existing VAT model scripts are required.

vat_revenue_by_coicop <- function(file = file.choose(),
                                  top_n = 20,
                                  scenario = c("Baseline", "Simulation")) {
  scenario <- match.arg(scenario)
  if (!requireNamespace("readxl", quietly = TRUE) ||
      !requireNamespace("dplyr", quietly = TRUE)) {
    stop("Install the readxl and dplyr packages first.")
  }
  if (length(top_n) != 1L || is.na(top_n) || top_n <= 0 ||
      (is.finite(top_n) && top_n != floor(top_n))) {
    stop("top_n must be a positive integer or Inf.")
  }
  
  # Read codes as text (preserving leading zeros).
  x <- readxl::read_excel(file, sheet = "Fiscal_by_Code", col_types = "text")
  required <- c("Division", "COICOP_Code", "Label", "Row_Type",
                "vat_rate", "sim_vat_rate", "Total_Expenditure_Mln_LCU",
                "VAT_Baseline_Mln_LCU", "VAT_Simulation_Mln_LCU")
  if (!all(required %in% names(x))) {
    stop("The selected workbook does not have the expected Fiscal_by_Code columns.")
  }
  numeric_cols <- c("vat_rate", "sim_vat_rate", "Total_Expenditure_Mln_LCU",
                    "VAT_Baseline_Mln_LCU", "VAT_Simulation_Mln_LCU")
  x[numeric_cols] <- lapply(x[numeric_cols], as.numeric)
  
  # Exclude division-level aggregates and residual spending.
  x <- dplyr::filter(x, Row_Type %in% c("d1_product", "d2_product", "d3_product"))
  valid <- !is.na(x$COICOP_Code) & nzchar(trimws(x$COICOP_Code)) &
    is.finite(x$vat_rate) & is.finite(x$sim_vat_rate) &
    is.finite(x$VAT_Baseline_Mln_LCU) & is.finite(x$VAT_Simulation_Mln_LCU) &
    is.finite(x$Total_Expenditure_Mln_LCU)
  if (any(!valid)) warning(sum(!valid), " product rows excluded because code, VAT rate or amount is missing/invalid.")
  x <- x[valid, , drop = FALSE]
  if (!nrow(x)) stop("No mapped product-level rows found in the workbook.")
  
  # Combine any multiple records belonging to the same individual code.
  label_text <- function(v) paste(unique(v[!is.na(v) & nzchar(v)]), collapse = "; ")
  out <- x |>
    dplyr::group_by(COICOP_Code) |>
    dplyr::summarise(
      Commodity = label_text(Label),
      Division = label_text(Division),
      Expenditure_Mln_LCU = sum(Total_Expenditure_Mln_LCU),
      VAT_Baseline_Mln_LCU = sum(VAT_Baseline_Mln_LCU),
      VAT_Simulation_Mln_LCU = sum(VAT_Simulation_Mln_LCU),
      .groups = "drop"
    ) |>
    dplyr::mutate(VAT_Change_Mln_LCU = round(VAT_Simulation_Mln_LCU - VAT_Baseline_Mln_LCU, 1))
  
  rank_col <- if (scenario == "Baseline") "VAT_Baseline_Mln_LCU" else "VAT_Simulation_Mln_LCU"
  total <- sum(out[[rank_col]])
  out$Revenue_Share_Pct <- if (total > 0) round(100 * out[[rank_col]] / total, 2) else NA_real_
  out <- out[order(-out[[rank_col]], out$COICOP_Code), , drop = FALSE]
  out$Rank <- seq_len(nrow(out))
  out <- dplyr::select(out, Rank, COICOP_Code, Commodity, Division,
                       Expenditure_Mln_LCU, VAT_Baseline_Mln_LCU,
                       VAT_Simulation_Mln_LCU, VAT_Change_Mln_LCU, Revenue_Share_Pct)
  if (is.finite(top_n)) out <- utils::head(out, top_n)
  as.data.frame(out)
}

# EXAMPLES (run after sourcing this file):
etr_file <- file.choose()  # Select downloaded ETR workbook for the desired year
ranking <- vat_revenue_by_coicop(etr_file, top_n = 30, scenario = "Baseline")
View(ranking)
# View(vat_revenue_by_coicop(etr_file, top_n = Inf, scenario = "Simulation"))
# subset(vat_revenue_by_coicop(etr_file, top_n = Inf), COICOP_Code == "11131")
#
# Revenue_Share_Pct is the share of total mapped product-level VAT revenue,
# calculated before limiting the table to the top N codes.
# Values are survey-weighted annual VAT in million LCU, already rounded in
# the engine's Fiscal_by_Code table. Not scaled fiscal projections.
# Separate electricity/gas calculations and unallocated aggregate/residual
# amounts are not included in the product-level ranking.
