# =============================================================================
# 07_NACE_ETR.R
# Effective VAT rate (ETR) by NACE industry, Moldova 2025: RATE ONLY (no Propex)
# Formula: Thomas (2020), footnote 2 and equation (7).
#
#   ETR_buyer = sum_i( rate_i * value_i,buyer ) / sum_i( value_i,buyer )
#
#   Industry buyers j : value = IC_ij + GFCF_ij
#   Per NACE row      : sales of row i to HH, NPISH, GOV and GFCF, with ETR = rate_i
#   Final demand total: all suppliers weighted by their sales to that buyer
#   rate_i            : VAT rate of supplying industry i
#
#   FISIM (column ic_fisim) is excluded from the ETR weights by design: it is an
#   imputed financial service without a VAT rate and is not one of the 51 rows.
#
# Units: the workbook does not state the units of ETR_Value_Matrix. Value columns
# are named "_thous_mdl" because the HFCE check indicates thousand MDL. This is an
# inference, not a label in the workbook. Confirm before quoting values.
#
# Inputs (all in Data/VAT/Case under path_vat_model)
#   HBS_MDA_Consolidated_Model.xlsx
#     ETR_Value_Matrix : code, description, ic_* (buyers), total_intermediate_consumption,
#                        hhc, gov, npish, gfcf, ic_fisim, and aggregate columns
#     growth_inputs    : year, hfce_nominal_bil_mdl (used only for the units check)
#     ETR_Value_GFCF   : OPTIONAL. GFCF by buyer (same layout as ETR_Value_Matrix)
#     ETR_Rate_Override: OPTIONAL. Columns nace, vat_rate. Overrides any rate.
#   FinalMapping_VAT_MDA_with_Reform_v1.xlsx : tab "full"
#   ETR_NACE_Concordance_Moldova_2025.xlsx   : tab "Concordance"
# Output: Output/ETR_NACE_Moldova_2025.xlsx
# =============================================================================

# Step1 PACKAGES ----
suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(tibble)
  library(writexl)
})

# Step2 PATHS, THE 51 INDUSTRY ROWS AND SETTINGS ----
path_mapping <- file.path(path_vat_model, "Data", "VAT", "Case", "FinalMapping_VAT_MDA_with_Reform_v1.xlsx")
path_model   <- file.path(path_vat_model, "Data", "VAT", "Case", "vat_inputs_parameters.xlsx")
path_conc    <- file.path(path_vat_model, "Data", "VAT", "Case", "ETR_NACE_Concordance_Moldova_2025.xlsx")
path_out     <- file.path(output_dir, "ETR_NACE_Moldova_2025.xlsx")

for (p in c(path_mapping, path_model, path_conc)) {
  if (!file.exists(p)) stop("File not found: ", p, call. = FALSE)
}
sheets_model <- excel_sheets(path_model)

nace_rows <- c("A", "B", "C", "D15.1", "D15.2", "D15.3", "D15.4", "D15.5", "D15.6",
               "D15.7-15.8", "D15.9", "D16", "D17", "D18", "D19", "D20", "D21", "D22",
               "D23-24", "D25", "D26", "D27", "D28", "D29", "D30", "D31", "D32", "D33",
               "D34-35", "D36", "D37", "E", "F", "G", "H", "I60-63", "I64", "J", "K70",
               "K71", "K72", "K73", "K74", "L", "M", "N", "O90", "O91", "O92", "O93", "P")
n_ind <- length(nace_rows)
if (n_ind != 51) stop("nace_rows must contain 51 codes.", call. = FALSE)

# Rows with no products in the concordance: they get the standard rate
standard_rate   <- 0.20
no_product_rows <- c("D15.3", "D20", "D25", "D27", "D37", "K71", "K73")

# Column names in the value matrix, e.g. "D15.7-15.8" -> "ic_d15_7_15_8"
ic_cols <- paste0("ic_", tolower(gsub("[.-]", "_", nace_rows)))

# Step3 HELPERS ----
# Convert an industry-by-industry block to numbers; stop on text
to_numeric_block <- function(df, cols, label) {
  raw <- as.matrix(as.data.frame(df[, cols, drop = FALSE], stringsAsFactors = FALSE))
  nm  <- matrix(suppressWarnings(as.numeric(raw)), nrow = nrow(raw))
  bad <- !is.na(raw) & trimws(raw) != "" & is.na(nm)
  if (any(bad)) {
    stop(label, ": non-numeric cells in rows ",
         paste(unique(df$code[row(bad)[bad]]), collapse = ", "),
         ". Remove text or notes from these cells.", call. = FALSE)
  }
  nm[is.na(nm)] <- 0
  nm
}

# Read one numeric column of the value matrix (blank -> 0)
num_col <- function(col) {
  v <- suppressWarnings(as.numeric(mat[[col]]))
  v[is.na(v)] <- 0
  v
}

# Step4 READ THE VALUE MATRIX ----
mat <- read_excel(path_model, sheet = "ETR_Value_Matrix", col_types = "text")
mat$code <- trimws(as.character(mat$code))

miss_rows <- setdiff(nace_rows, mat$code)
if (length(miss_rows) > 0) {
  stop("Rows missing from ETR_Value_Matrix: ", paste(miss_rows, collapse = ", "), call. = FALSE)
}

fd_cols <- c("hhc", "gov", "npish", "gfcf",
             "changes_in_inventories_and_valuables", "exports",
             "gross_capital_formation", "total_final_consumption",
             "total_final_use", "total_use_purchasers",
             "ic_fisim", "total_intermediate_consumption")
miss_cols <- setdiff(c(ic_cols, fd_cols), names(mat))
if (length(miss_cols) > 0) {
  stop("Columns missing from ETR_Value_Matrix: ", paste(miss_cols, collapse = ", "), call. = FALSE)
}
mat <- mat[match(nace_rows, mat$code), ]

IC <- to_numeric_block(mat, ic_cols, "ETR_Value_Matrix (IC)")
dimnames(IC) <- list(nace_rows, nace_rows)   # rows = supplier i, columns = buyer j

# Check: row sums of IC (51 buyers) vs total intermediate consumption less FISIM
tic         <- suppressWarnings(as.numeric(mat$total_intermediate_consumption))
tic[is.na(tic)] <- 0
fisim_buyer <- suppressWarnings(as.numeric(mat$ic_fisim))
fisim_buyer[is.na(fisim_buyer)] <- 0
tic_diff     <- rowSums(IC) - (tic - fisim_buyer)
tic_max_diff <- max(abs(tic_diff), na.rm = TRUE)

gfcf_tot <- num_col("gfcf")                  # GFCF of each supplying industry (total)

# Step5 GFCF BY BUYER ----
# Preferred: sheet ETR_Value_GFCF (GFCF by investing industry, same layout).
# Interim: if absent, each supplier's GFCF is shared across buyers in proportion
# to its IC purchases. This affects only the industry IC+GFCF values and ETRs.
if ("ETR_Value_GFCF" %in% sheets_model) {
  g <- read_excel(path_model, sheet = "ETR_Value_GFCF", col_types = "text")
  g$code <- trimws(as.character(g$code))
  if (anyNA(match(nace_rows, g$code))) {
    stop("Rows missing from ETR_Value_GFCF: ",
         paste(setdiff(nace_rows, g$code), collapse = ", "), call. = FALSE)
  }
  miss_gc <- setdiff(ic_cols, names(g))
  if (length(miss_gc) > 0) {
    stop("Columns missing from ETR_Value_GFCF: ", paste(miss_gc, collapse = ", "), call. = FALSE)
  }
  g  <- g[match(nace_rows, g$code), ]
  GF <- to_numeric_block(g, ic_cols, "ETR_Value_GFCF")
  dimnames(GF) <- list(nace_rows, nace_rows)
  gfcf_method  <- "Matrix: ETR_Value_GFCF (GFCF by investing industry)"
  gfcf_unalloc <- 0
} else {
  rs <- rowSums(IC)
  GF <- matrix(0, nrow = n_ind, ncol = n_ind, dimnames = dimnames(IC))
  for (i in seq_len(n_ind)) {
    if (rs[i] > 0) GF[i, ] <- gfcf_tot[i] * IC[i, ] / rs[i]
  }
  gfcf_unalloc <- sum(gfcf_tot[rs == 0])
  gfcf_method  <- "Interim: supplier GFCF allocated in proportion to IC purchases (assumption)"
  message("ETR_Value_GFCF not found: using the interim GFCF allocation. See Checks sheet.")
}

# GFCF allocation check: GFCF allocated per supplier vs GFCF in column gfcf
gf_alloc_diff <- rowSums(GF) - gfcf_tot
gf_alloc_diff[rowSums(IC) == 0 & gfcf_tot > 0] <- 0   # unallocated rows reported separately
gf_alloc_max <- max(abs(gf_alloc_diff), na.rm = TRUE)

# Step6 VAT RATE BY SUPPLYING INDUSTRY ----
# Source 1: mean nominal VAT rate of the products the concordance maps to each row.
# Source 2: standard rate for the seven rows with no products.
# Source 3 (overrides all): sheet ETR_Rate_Override.
full <- read_excel(path_mapping, sheet = "full", col_types = "text") %>%
  transmute(coicop   = trimws(coicop),
            vat_rate = suppressWarnings(as.numeric(vat_rate))) %>%
  filter(nchar(coicop) %in% c(5, 6)) %>%
  distinct(coicop, .keep_all = TRUE)

conc <- read_excel(path_conc, sheet = "Concordance", col_types = "text") %>%
  transmute(coicop = trimws(coicop), nace = trimws(nace_code)) %>%
  left_join(full, by = "coicop")

if (anyNA(conc$vat_rate)) {
  stop("Concordance codes with no VAT rate in 'full': ",
       paste(head(conc$coicop[is.na(conc$vat_rate)], 20), collapse = ", "), call. = FALSE)
}

rate_conc <- conc %>%
  filter(nace != "EXCLUDE") %>%
  group_by(nace) %>%
  summarise(rate_concordance = mean(vat_rate), n_products = n(), .groups = "drop")

if ("ETR_Rate_Override" %in% sheets_model) {
  ovr <- read_excel(path_model, sheet = "ETR_Rate_Override", col_types = "text") %>%
    transmute(nace = trimws(nace), rate_override = suppressWarnings(as.numeric(vat_rate)))
} else {
  ovr <- tibble(nace = character(), rate_override = numeric())
}

rates <- tibble(nace = nace_rows) %>%
  left_join(rate_conc, by = "nace") %>%
  left_join(ovr, by = "nace") %>%
  mutate(n_products    = tidyr::replace_na(n_products, 0L),
         rate_standard = if_else(n_products == 0 & nace %in% no_product_rows,
                                 standard_rate, NA_real_),
         rate_used     = coalesce(rate_override, rate_concordance, rate_standard),
         rate_source   = case_when(!is.na(rate_override)    ~ "Override (ETR_Rate_Override)",
                                   !is.na(rate_concordance) ~ "Mean of mapped products (concordance)",
                                   !is.na(rate_standard)    ~ "Standard rate 20% (no products mapped)",
                                   TRUE                     ~ "MISSING"))

r       <- rates$rate_used
rate_ok <- !is.na(r)
r0      <- ifelse(rate_ok, r, 0)

# Step7 ETR BY NACE ROW: INDUSTRY BUYERS AND FINAL DEMAND COLUMNS ----
TOT <- IC + GF                                   # supplier i x buyer j

val_ic  <- colSums(IC)
val_gf  <- colSums(GF)
val_tot <- val_ic + val_gf

num_ic  <- colSums(IC * r0)
num_tot <- colSums(TOT * r0)

miss_ic  <- colSums(IC[!rate_ok, , drop = FALSE])
miss_tot <- colSums(TOT[!rate_ok, , drop = FALSE])

etr_ind <- tibble(
  nace                 = nace_rows,
  value_IC_thous_mdl   = val_ic,
  value_GFCF_thous_mdl = val_gf,
  value_total_thous_mdl = val_tot,
  ETR_IC_only          = ifelse(val_ic > 0 & miss_ic == 0, num_ic / val_ic, NA_real_),
  ETR_IC_plus_GFCF     = ifelse(val_tot > 0 & miss_tot == 0, num_tot / val_tot, NA_real_)
)

# Sales of each NACE row to final-demand buyers. Each row has one VAT rate,
# so the ETR for a row's sales to a buyer equals the row's rate when it has sales.
sales_fd <- tibble(
  nace                    = nace_rows,
  rate_used               = r,
  value_HH_thous_mdl      = num_col("hhc"),
  value_NPISH_thous_mdl   = num_col("npish"),
  value_GOV_thous_mdl     = num_col("gov"),
  value_GFCF_sold_thous_mdl = gfcf_tot
) %>%
  mutate(ETR_HH        = ifelse(value_HH_thous_mdl > 0 & rate_ok, rate_used, NA_real_),
         ETR_NPISH     = ifelse(value_NPISH_thous_mdl > 0 & rate_ok, rate_used, NA_real_),
         ETR_GOV       = ifelse(value_GOV_thous_mdl > 0 & rate_ok, rate_used, NA_real_),
         ETR_GFCF_sold = ifelse(value_GFCF_sold_thous_mdl > 0 & rate_ok, rate_used, NA_real_)) %>%
  select(-rate_used)

etr_tbl <- etr_ind %>%
  left_join(sales_fd, by = "nace") %>%
  mutate(check = case_when(
    value_IC_thous_mdl == 0 & value_GFCF_thous_mdl == 0 & value_HH_thous_mdl > 0 ~
      "No intermediate purchases or GFCF (final demand only)",
    value_IC_thous_mdl == 0 & value_GFCF_thous_mdl == 0 ~
      "No intermediate purchases or GFCF in matrix",
    miss_tot[match(nace, nace_rows)] > 0 ~
      "Some suppliers have no VAT rate (see Rates_used)",
    TRUE ~ "OK"))

# Step7b FINAL DEMAND TOTALS BY BUYER (all suppliers, no Propex) ----
# Equation (7) uses hhc, gov, npish and gfcf. Inventories, exports and FISIM are
# reference only. Aggregates are sums of components and must not be added again.
fd_spec <- tibble(
  buyer   = c("HH_final_consumption", "GOV_final_consumption", "NPISH_final_consumption",
              "GFCF_total", "Changes_in_inventories", "Exports",
              "IC_FISIM (intermediate, FISIM column)",
              "AGG_total_final_consumption", "AGG_gross_capital_formation",
              "AGG_total_final_use", "AGG_total_use_purchasers"),
  col     = c("hhc", "gov", "npish", "gfcf",
              "changes_in_inventories_and_valuables", "exports",
              "ic_fisim",
              "total_final_consumption", "gross_capital_formation",
              "total_final_use", "total_use_purchasers"),
  in_vttl = c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE),
  type    = c(rep("Final demand (equation 7)", 4),
              rep("Final demand (reference only)", 2),
              "Intermediate (reference only)",
              rep("Aggregate: do not add", 4))
)

final_demand_tbl <- bind_rows(lapply(seq_len(nrow(fd_spec)), function(k) {
  v <- num_col(fd_spec$col[k])
  total <- sum(v)
  missing_value <- sum(v[!rate_ok])
  tibble(buyer               = fd_spec$buyer[k],
         type                = fd_spec$type[k],
         in_VTTL             = fd_spec$in_vttl[k],
         value_thous_mdl     = total,
         negative_cells      = sum(v < 0),
         ETR                 = if (total > 0 && missing_value == 0) sum(r0 * v) / total else NA_real_,
         note                = case_when(missing_value > 0 ~ "Some suppliers have no VAT rate",
                                         total <= 0        ~ "Total is zero or negative: ETR not meaningful",
                                         TRUE              ~ "OK"))
}))

# Step8 CHECKS ----
# Units check: household total vs 2025 HFCE from growth_inputs (bil MDL).
# Reports the implied size of the workbook unit; it does not change any value.
hhc_total <- sum(num_col("hhc"))
hfce_2025 <- NA_real_
if ("growth_inputs" %in% sheets_model) {
  gi <- read_excel(path_model, sheet = "growth_inputs")
  if (all(c("year", "hfce_nominal_bil_mdl") %in% names(gi))) {
    hfce_2025 <- suppressWarnings(as.numeric(gi$hfce_nominal_bil_mdl[gi$year == 2025]))[1]
  }
}
units_text <- if (is.na(hfce_2025)) {
  "Not checked: growth_inputs 2025 HFCE not found"
} else {
  paste0("Household total = ", format(round(hhc_total / 1e6, 1), big.mark = ","),
         " bil MDL if units are thousand MDL; HFCE 2025 = ", hfce_2025,
         " bil MDL; difference ", round(100 * (hhc_total / 1e6 / hfce_2025 - 1), 2), "%")
}

no_purchase_rows <- etr_tbl$nace[etr_tbl$value_IC_thous_mdl == 0 & etr_tbl$value_GFCF_thous_mdl == 0]
extra_ic_cols <- setdiff(names(mat)[startsWith(names(mat), "ic_")], c(ic_cols, "ic_fisim"))

checks <- tibble(
  item = c("GFCF method (industry buyers)",
           "Total GFCF in column gfcf (units of ETR_Value_Matrix)",
           "GFCF not allocated: suppliers with no IC purchases",
           "Max abs difference: GFCF allocated per supplier vs column gfcf",
           "Max abs difference: row sums of IC (51 buyers) vs total_intermediate_consumption less ic_fisim (FISIM excluded by design)",
           "Units check (household total vs HFCE 2025)",
           "Industry rows with an ETR (of 51)",
           "Rows with no intermediate purchases or GFCF",
           "Suppliers with rate from standard 20% (assumed)",
           "Suppliers with no VAT rate",
           "Extra ic_ columns not in the 51-row list (other than ic_fisim)",
           "Supplier rate method",
           "Units"),
  value = c(gfcf_method,
            format(round(sum(gfcf_tot), 1), big.mark = ","),
            format(round(gfcf_unalloc, 1), big.mark = ","),
            format(round(gf_alloc_max, 2), big.mark = ","),
            format(round(tic_max_diff, 2), big.mark = ","),
            units_text,
            paste0(sum(!is.na(etr_tbl$ETR_IC_plus_GFCF)), " of ", n_ind),
            if (length(no_purchase_rows) > 0) paste(no_purchase_rows, collapse = ", ") else "None",
            if (any(!is.na(rates$rate_standard))) paste(rates$nace[!is.na(rates$rate_standard)], collapse = ", ") else "None",
            if (any(!rate_ok)) paste(rates$nace[!rate_ok], collapse = ", ") else "None",
            if (length(extra_ic_cols) > 0) paste(extra_ic_cols, collapse = ", ") else "None",
            "Simple mean of product VAT rates in the concordance (unweighted by expenditure)",
            "Value columns are labelled thous_mdl (inferred from the HFCE check). The workbook does not state the unit; confirm before quoting values")
)

# Step9 WRITE OUTPUT ----
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
write_xlsx(list(
  ETR_by_NACE      = etr_tbl,
  Final_demand_ETR = final_demand_tbl,
  Rates_used       = rates,
  Checks           = checks
), path = path_out)

message("ETR written to: ", path_out)
print(etr_tbl, width = Inf, n = 60)
print(final_demand_tbl, width = Inf)
print(checks, width = Inf)
