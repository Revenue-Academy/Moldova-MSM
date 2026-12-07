# SCRIPT 06 - EXPENDITURE-BASED DISTRIBUTIONAL ANALYSIS (v3)
# HBS 2025 - VAT Incidence Analysis
# ==============================================================================
#
# PURPOSE:
#   Standard distributional indicators for VAT incidence. All indicators are
#   expenditure-based (VAT burden / gross expenditure), not income-based.
#
# INDICATORS:
#   1. Average ETR by equivalised expenditure decile
#   2. Gini coefficients - gross and net equivalised expenditure
#   3. Concentration indices - VAT and net expenditure
#   4. Kakwani (1977) progressivity index
#   5. Reynolds & Smolensky (1977) redistributive effect
#   6. Atkinson (1970) inequality index
#   7. Foster, Greer & Thorbecke (1984) poverty indices
#   8. VAT spending and revenue shares by VAT band (statutory and mixed rates)
#   Optional (off by default): savings pattern and income-based ETR
#
# UNIT OF ANALYSIS AND WEIGHTS:
#   Individual - every index uses weight_ind = weight * hh_size.
#   Equivalised deciles (dec_dist) are individually weighted (weight_ind).
#   Household-weighted headcounts are NOT reported.
#
# POVERTY LINE:
#   50% of the weighted median of gross equivalised expenditure (weight_ind).
#   One line is used for every scenario (pre-VAT, post-VAT baseline and
#   post-VAT simulation), so changes in headcount come only from VAT.
#
# STANDALONE - runs after Script 03. Requires:
#   final_2025         - household dataset (n_adults, n_children)
#   fiscal_simulation  - household-level corrected VAT (Script 03)
#   long_coicop_2025   - product-level expenditure with VAT rates (Script 02)
#   ref_file, dist_params, output_dir, simulation_year (from earlier scripts)
#
# OUTPUTS:
#   dist_hh, indices_summary, kakwani_results, rs_results, etr_dist_table,
#   atkinson_results, fgt_results, comparison_table, vat_band_budget_share,
#   vat_band_revenue_share, vat_band_abs, poverty_line
#   Distributions.xlsx
# ==============================================================================

library(dplyr)
library(tidyr)
library(purrr)
library(tibble)
library(openxlsx)

cat("================================================================\n")
cat("SCRIPT 06 - EXPENDITURE-BASED DISTRIBUTIONAL ANALYSIS (v3)\n")
cat("================================================================\n\n")


# Step1 SETTINGS AND PARAMETERS ----

# Switch for the savings and income outputs. They rely on an income proxy
# (eq_income_annual = ec_cash / eq_size) that has not been validated, so they
# are kept out of the export by default.
include_income_outputs <- FALSE

model_settings <- readxl::read_excel(ref_file, sheet = "model_settings")
max_exp_income_ratio <- suppressWarnings(as.numeric(
  model_settings$proposed_value[
    model_settings$parameter == "max_expenditure_income_ratio"]))
if (length(max_exp_income_ratio) != 1L || !is.finite(max_exp_income_ratio) ||
    max_exp_income_ratio <= 0) {
  stop("model_settings: max_expenditure_income_ratio must be positive")
}

alpha_eq <- dist_params$alpha_eq
beta_eq  <- dist_params$beta_eq

cat("Equivalisation scale (Cutler & Katz 1992):\n")
cat("  alpha (child weight):    ", alpha_eq, "\n")
cat("  beta  (economies scale): ", beta_eq,  "\n")
cat("  Income outputs included: ", include_income_outputs, "\n\n")


# Step2 HOUSEHOLD-LEVEL DISTRIBUTIONAL DATASET ----

# Take household attributes from final_2025 only when fiscal_simulation does
# not already carry them. This avoids duplicate .x / .y columns.
attr_cols <- c("n_adults", "n_children", "n_adults_approx", "hh_type", "hh_typec")
attr_cols <- setdiff(attr_cols, names(fiscal_simulation))

dist_hh <- fiscal_simulation %>%
  left_join(final_2025 %>% select(ID, all_of(attr_cols)), by = "ID") %>%
  mutate(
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
  filter(
    ec_annual    > 0,
    eq_ec_annual > 0,
    ifelse(!is.na(eq_income_annual) & eq_income_annual > 0,
           eq_ec_annual / eq_income_annual <= max_exp_income_ratio,
           TRUE)
  )

cat("dist_hh rows after exclusions:", nrow(dist_hh), "\n")
cat("Rows removed:                 ", nrow(fiscal_simulation) - nrow(dist_hh), "\n")
cat("n_adults_approx flagged:      ", sum(dist_hh$n_adults_approx), "\n\n")


# Step3 EQUIVALISED EXPENDITURE DECILES (INDIVIDUALLY WEIGHTED) ----
#
# Each decile holds 10% of the individual weight (weight_ind), not 10% of the
# households. A household is assigned by the midpoint of its cumulative weight
# share, so a household is never split across two deciles.

weighted_deciles <- function(x, w, n_groups = 10) {
  ord   <- order(x)
  w_ord <- w[ord] / sum(w)
  mid   <- cumsum(w_ord) - w_ord / 2
  d_ord <- pmin(n_groups, floor(mid * n_groups) + 1L)
  d     <- integer(length(x))
  d[ord] <- as.integer(d_ord)
  d
}

dist_hh <- dist_hh %>%
  mutate(dec_dist = weighted_deciles(eq_ec_annual, weight_ind, 10))

cat("Equivalised expenditure decile ranges (individual weights):\n")
dist_hh %>%
  group_by(dec_dist) %>%
  summarise(
    min_eq_ec  = round(min(eq_ec_annual), 0),
    max_eq_ec  = round(max(eq_ec_annual), 0),
    mean_eq_ec = round(weighted.mean(eq_ec_annual, weight_ind), 0),
    n_hh       = n(),
    share_ind  = round(sum(weight_ind) / sum(dist_hh$weight_ind) * 100, 2),
    .groups = "drop"
  ) %>%
  print(width = Inf)


# Step4 CORE COMPUTATION FUNCTIONS ----

# Weighted Gini coefficient (trapezoidal Lorenz approximation, origin included)
compute_gini <- function(x, w) {
  ord  <- order(x)
  x    <- x[ord]
  w    <- w[ord] / sum(w[ord])
  cumw <- c(0, cumsum(w))
  cumx <- c(0, cumsum(x * w) / sum(x * w))
  B    <- sum((cumw[-1] - cumw[-length(cumw)]) *
                (cumx[-1] + cumx[-length(cumx)]) / 2)
  1 - 2 * B
}

# Weighted concentration coefficient (trapezoidal, origin included)
# y       = variable measured (VAT or net expenditure)
# rank_by = ranking variable (gross equivalised expenditure)
compute_concentration <- function(y, rank_by, w) {
  ord  <- order(rank_by)
  y    <- y[ord]
  w    <- w[ord] / sum(w[ord])
  cumw <- c(0, cumsum(w))
  cumy <- c(0, cumsum(y * w) / sum(y * w))
  B    <- sum((cumw[-1] - cumw[-length(cumw)]) *
                (cumy[-1] + cumy[-length(cumy)]) / 2)
  1 - 2 * B
}

# Weighted quantile
wtd_quantile <- function(x, w, prob) {
  ord  <- order(x)
  x    <- x[ord]
  w    <- w[ord]
  cumw <- cumsum(w) / sum(w)
  approx(cumw, x, xout = prob, rule = 2)$y
}

# Atkinson index
compute_atkinson <- function(x, w, epsilon) {
  w    <- w / sum(w)
  xbar <- sum(x * w)
  ede  <- if (epsilon == 1) {
    exp(sum(w * log(pmax(x, 1e-10))))
  } else {
    (sum(w * pmax(x, 0) ^ (1 - epsilon))) ^ (1 / (1 - epsilon))
  }
  1 - ede / xbar
}

# FGT poverty index: alpha = 0 headcount, 1 gap, 2 squared gap
compute_fgt <- function(x, w, z, alpha) {
  w    <- w / sum(w)
  poor <- x < z
  if (alpha == 0) return(sum(w[poor]))
  gaps <- ((z - x[poor]) / z) ^ alpha
  sum(w[poor] * gaps)
}


# Step5 GINI, CONCENTRATION, KAKWANI AND RS ----
#
# Gini(gross)            - inequality of welfare before VAT
# Gini(net BU / SIM)     - inequality after VAT (baseline / simulation)
# C(VAT)                 - concentration of VAT, ranked by gross expenditure
# C(net)                 - concentration of net expenditure, same ranking
# RS = Gini(gross) - C(net). RS > 0 means VAT reduces inequality.

cat("Computing Gini and concentration coefficients...\n")

w_ind <- dist_hh$weight_ind

gini_gross   <- compute_gini(dist_hh$eq_ec_annual,        w_ind)
gini_net_bu  <- compute_gini(dist_hh$eq_net_ec_annual_bu,  w_ind)
gini_net_sim <- compute_gini(dist_hh$eq_net_ec_annual_sim, w_ind)

conc_vat_bu  <- compute_concentration(dist_hh$vat_eq_bu,  dist_hh$eq_ec_annual, w_ind)
conc_vat_sim <- compute_concentration(dist_hh$vat_eq_sim, dist_hh$eq_ec_annual, w_ind)
conc_net_bu  <- compute_concentration(dist_hh$eq_net_ec_annual_bu,
                                      dist_hh$eq_ec_annual, w_ind)
conc_net_sim <- compute_concentration(dist_hh$eq_net_ec_annual_sim,
                                      dist_hh$eq_ec_annual, w_ind)

# Kakwani (1977): K = C(VAT) - Gini(gross)
kakwani_bu  <- conc_vat_bu  - gini_gross
kakwani_sim <- conc_vat_sim - gini_gross

# Reynolds-Smolensky (1977): RS = Gini(gross) - C(net)
rs_bu  <- gini_gross - conc_net_bu
rs_sim <- gini_gross - conc_net_sim

# Mean of household ETRs (for display)
avg_etr_bu  <- weighted.mean(dist_hh$etr_exp_bu,  w_ind, na.rm = TRUE)
avg_etr_sim <- weighted.mean(dist_hh$etr_exp_sim, w_ind, na.rm = TRUE)

# Decomposition check RS = K * t / (1 - t), with the AGGREGATE rate t
t_agg_bu  <- sum(w_ind * dist_hh$vat_eq_bu)  / sum(w_ind * dist_hh$eq_ec_annual)
t_agg_sim <- sum(w_ind * dist_hh$vat_eq_sim) / sum(w_ind * dist_hh$eq_ec_annual)

rs_check_bu  <- kakwani_bu  * t_agg_bu  / (1 - t_agg_bu)
rs_check_sim <- kakwani_sim * t_agg_sim / (1 - t_agg_sim)


# Step6 INDICES SUMMARY TABLE ----

indices_summary <- tibble(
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
    "Reynolds-Smolensky (1977) redistributive effect",
    "--- AVERAGE TAX RATE ---",
    "Average ETR (expenditure-based, mean of household ETRs)",
    "--- DECOMPOSITION CHECK: RS = K * t/(1-t) ---",
    "RS from decomposition formula",
    "Difference (RS direct - RS formula)"
  ),
  Baseline = c(
    NA,
    round(gini_gross, 4),
    round(gini_net_bu, 4),
    round(gini_net_bu - gini_gross, 4),
    NA,
    round(conc_vat_bu, 4),
    round(conc_net_bu, 4),
    NA,
    round(kakwani_bu, 4),
    round(rs_bu, 6),
    NA,
    round(avg_etr_bu * 100, 3),
    NA,
    round(rs_check_bu, 6),
    round(rs_bu - rs_check_bu, 8)
  ),
  Simulation = c(
    NA,
    round(gini_gross, 4),
    round(gini_net_sim, 4),
    round(gini_net_sim - gini_gross, 4),
    NA,
    round(conc_vat_sim, 4),
    round(conc_net_sim, 4),
    NA,
    round(kakwani_sim, 4),
    round(rs_sim, 6),
    NA,
    round(avg_etr_sim * 100, 3),
    NA,
    round(rs_check_sim, 6),
    round(rs_sim - rs_check_sim, 8)
  ),
  Interpretation = c(
    "",
    "Inequality of welfare - higher = more unequal",
    "Inequality after VAT - higher = more unequal",
    "Positive = VAT increases inequality",
    "",
    "C > Gini = progressive | C < Gini = regressive",
    "C(net) < Gini(gross) = VAT reduces inequality (RS > 0) | C(net) > Gini(gross) = VAT increases inequality (RS < 0)",
    "",
    "K > 0 = progressive | K < 0 = regressive | K = 0 = proportional",
    "RS > 0 = reduces inequality | RS < 0 = increases inequality",
    "",
    "VAT / gross expenditure (%)",
    "",
    "Should equal RS - validates computation",
    "Should be ~0 - rounding only"
  )
)

cat("\n=== FULL DISTRIBUTIONAL INDICES SUMMARY ===\n")
print(indices_summary, width = Inf)

kakwani_results <- tibble(
  Scenario       = c("Baseline", "Simulation"),
  Gini_gross_exp = round(gini_gross, 4),
  Gini_net_exp   = round(c(gini_net_bu, gini_net_sim), 4),
  Conc_VAT       = round(c(conc_vat_bu, conc_vat_sim), 4),
  Conc_net_exp   = round(c(conc_net_bu, conc_net_sim), 4),
  Kakwani_index  = round(c(kakwani_bu, kakwani_sim), 4),
  Direction      = ifelse(c(kakwani_bu, kakwani_sim) > 0,
                          "Progressive", "Regressive")
)

rs_results <- tibble(
  Scenario     = c("Baseline", "Simulation"),
  Gini_gross   = round(gini_gross, 4),
  Conc_net_exp = round(c(conc_net_bu, conc_net_sim), 4),
  RS_index     = round(c(rs_bu, rs_sim), 6),
  RS_check     = round(c(rs_check_bu, rs_check_sim), 6),
  Avg_ETR_pct  = round(c(avg_etr_bu, avg_etr_sim) * 100, 3),
  Direction    = ifelse(c(rs_bu, rs_sim) < 0,
                        "VAT increases inequality",
                        "VAT reduces inequality")
)

cat("\n=== KAKWANI (1977) PROGRESSIVITY INDEX ===\n")
print(kakwani_results, width = Inf)

cat("\n=== REYNOLDS-SMOLENSKY (1977) REDISTRIBUTIVE EFFECT ===\n")
print(rs_results, width = Inf)


# Step7 AVERAGE ETR BY EQUIVALISED DECILE ----

build_etr_row <- function(data, dec_label) {
  data %>%
    summarise(
      Decile             = dec_label,
      Mean_eq_exp_annual = round(weighted.mean(eq_ec_annual, weight_ind,
                                               na.rm = TRUE), 0),
      Mean_VAT_BU        = round(weighted.mean(total_vat_corrected, weight_ind,
                                               na.rm = TRUE), 0),
      Mean_VAT_SIM       = round(weighted.mean(total_vat_sim_corrected, weight_ind,
                                               na.rm = TRUE), 0),
      ETR_exp_BU_pct     = round(weighted.mean(etr_exp_bu, weight_ind,
                                               na.rm = TRUE) * 100, 3),
      ETR_exp_SIM_pct    = round(weighted.mean(etr_exp_sim, weight_ind,
                                               na.rm = TRUE) * 100, 3),
      ETR_change_pp      = round(
        weighted.mean(etr_exp_sim, weight_ind, na.rm = TRUE) * 100 -
          weighted.mean(etr_exp_bu, weight_ind, na.rm = TRUE) * 100, 3)
    )
}

etr_by_decile <- dist_hh %>%
  group_by(dec_dist) %>%
  group_modify(~ build_etr_row(.x, as.character(.y$dec_dist))) %>%
  ungroup() %>%
  select(-dec_dist)

etr_national   <- build_etr_row(dist_hh, "National")
etr_dist_table <- bind_rows(etr_by_decile, etr_national)

cat("\nETR by equivalised expenditure decile:\n")
print(etr_dist_table, width = Inf)

cat("\nProgressivity direction:\n")
cat("  D1  ETR:", etr_by_decile$ETR_exp_BU_pct[1],  "%\n")
cat("  D10 ETR:", etr_by_decile$ETR_exp_BU_pct[10], "%\n")
cat("  Direction:",
    ifelse(etr_by_decile$ETR_exp_BU_pct[10] > etr_by_decile$ETR_exp_BU_pct[1],
           "PROGRESSIVE", "REGRESSIVE"), "\n")


# Step8 SAVINGS PATTERN AND INCOME ETR (OPTIONAL) ----
# Runs only when include_income_outputs = TRUE. Uses the unvalidated income proxy.

savings_pattern <- NULL
if (include_income_outputs) {
  savings_pattern <- dist_hh %>%
    group_by(dec_dist) %>%
    summarise(
      Decile              = first(dec_dist),
      Mean_eq_expenditure = round(weighted.mean(eq_ec_annual, weight_ind,
                                                na.rm = TRUE), 0),
      Mean_eq_income      = round(weighted.mean(eq_income_annual, weight_ind,
                                                na.rm = TRUE), 0),
      Exp_to_income_ratio = round(weighted.mean(
        eq_ec_annual / pmax(eq_income_annual, 1), weight_ind, na.rm = TRUE), 3),
      Pct_dissavers       = round(mean(eq_ec_annual > eq_income_annual,
                                       na.rm = TRUE) * 100, 1),
      ETR_exp_pct         = round(weighted.mean(etr_exp_bu, weight_ind,
                                                na.rm = TRUE) * 100, 3),
      ETR_income_pct      = round(weighted.mean(etr_inc_bu, weight_ind,
                                                na.rm = TRUE) * 100, 3),
      .groups = "drop"
    ) %>%
    select(-dec_dist)
  
  cat("\nSavings pattern (income proxy - not validated):\n")
  print(savings_pattern, width = Inf)
} else {
  cat("\nSavings pattern and income ETR: skipped (include_income_outputs = FALSE)\n")
}


# Step9 ATKINSON (1970) INEQUALITY INDEX ----
#
# A(epsilon) = 1 - EDE / mean(x). Change > 0 = VAT increases inequality.
# Reference: Atkinson, A.B. (1970). Journal of Economic Theory, 2(3), 244-263.

epsilons <- dist_params$atkinson_epsilons

atkinson_results <- map_dfr(epsilons, function(eps) {
  A_gross   <- compute_atkinson(dist_hh$eq_ec_annual,         w_ind, eps)
  A_net_bu  <- compute_atkinson(dist_hh$eq_net_ec_annual_bu,  w_ind, eps)
  A_net_sim <- compute_atkinson(dist_hh$eq_net_ec_annual_sim, w_ind, eps)
  tibble(
    Epsilon      = eps,
    A_gross      = round(A_gross, 4),
    A_net_BU     = round(A_net_bu, 4),
    A_net_SIM    = round(A_net_sim, 4),
    Change_BU    = round(A_net_bu - A_gross, 4),
    Change_SIM   = round(A_net_sim - A_gross, 4),
    Direction_BU = ifelse(A_net_bu > A_gross,
                          "VAT increases inequality",
                          "VAT reduces inequality")
  )
})

cat("\n=== ATKINSON (1970) INEQUALITY INDEX ===\n")
print(atkinson_results, width = Inf)


# Step10 FOSTER-GREER-THORBECKE (1984) POVERTY INDICES ----
#
# Poverty line: 50% of the weighted median of GROSS equivalised expenditure.
# The same line is used for pre-VAT, post-VAT baseline and post-VAT simulation.
# Weights: individual (weight_ind).
#
# Reference: Foster, J., Greer, J. & Thorbecke, E. (1984).
#            Econometrica, 52(3), 761-766.

poverty_line <- dist_params$poverty_line_share *
  wtd_quantile(dist_hh$eq_ec_annual, w_ind, 0.5)

cat("\nPoverty line (50% of weighted median gross eq. expenditure):",
    round(poverty_line, 2), "MDL/year\n")

alphas       <- c(0, 1, 2)
alpha_labels <- c("FGT-0 Headcount", "FGT-1 Poverty Gap", "FGT-2 Squared Gap")

fgt_results <- map2_dfr(alphas, alpha_labels, function(a, lbl) {
  fgt_gross   <- compute_fgt(dist_hh$eq_ec_annual,         w_ind, poverty_line, a)
  fgt_net_bu  <- compute_fgt(dist_hh$eq_net_ec_annual_bu,  w_ind, poverty_line, a)
  fgt_net_sim <- compute_fgt(dist_hh$eq_net_ec_annual_sim, w_ind, poverty_line, a)
  tibble(
    Index          = lbl,
    Poverty_line   = round(poverty_line, 0),
    Weight         = "individual (weight_ind)",
    Pre_VAT        = round(fgt_gross, 4),
    Post_VAT_BU    = round(fgt_net_bu, 4),
    Post_VAT_SIM   = round(fgt_net_sim, 4),
    Change_BU      = round(fgt_net_bu - fgt_gross, 4),
    Change_SIM     = round(fgt_net_sim - fgt_gross, 4),
    # Percentage points: headcount only (FGT-0 is a share of people)
    Change_BU_pp   = ifelse(a == 0, round((fgt_net_bu - fgt_gross) * 100, 2),
                            NA_real_),
    Change_SIM_pp  = ifelse(a == 0, round((fgt_net_sim - fgt_gross) * 100, 2),
                            NA_real_),
    # Index points x100 for all indices (for gap indices this is not pp)
    Change_BU_x100  = round((fgt_net_bu - fgt_gross) * 100, 2),
    Change_SIM_x100 = round((fgt_net_sim - fgt_gross) * 100, 2)
  )
})

# Self-check: pre-VAT headcount recomputed from the definition.
# Rounded to 4 dp to match the stored Pre_VAT value.
chk_headcount <- round(sum(w_ind[dist_hh$eq_ec_annual < poverty_line]) /
                         sum(w_ind), 4)
if (abs(chk_headcount - fgt_results$Pre_VAT[1]) > 1e-9) {
  stop("FGT headcount check failed: ", chk_headcount, " vs ",
       fgt_results$Pre_VAT[1])
}
cat("Self-check FGT-0 pre-VAT headcount (individual weight): PASS\n")

cat("\n=== FOSTER-GREER-THORBECKE (1984) POVERTY INDICES ===\n")
print(fgt_results, width = Inf)


# Step11 COMPARISON - DISTRIBUTIONAL VS PIPELINE ETR ----
#
# Script 03 deciles are per-household expenditure deciles. This script uses
# individually weighted equivalised expenditure deciles. Differences are
# expected from the method.

comparison_table <- etr_by_decile %>%
  mutate(dec = row_number()) %>%
  select(dec, Decile, ETR_dist_pct = ETR_exp_BU_pct) %>%
  left_join(
    fiscal_simulation %>%
      group_by(dec_exp) %>%
      summarise(
        ETR_pipeline_pct = round(weighted.mean(etr_corrected,
                                               weight, na.rm = TRUE) * 100, 3),
        .groups = "drop"
      ) %>%
      rename(dec = dec_exp),
    by = "dec"
  ) %>%
  mutate(Diff_pp = round(ETR_dist_pct - ETR_pipeline_pct, 3)) %>%
  select(-dec)

cat("\n=== COMPARISON: DISTRIBUTIONAL METHOD vs SCRIPT 03 ===\n")
print(comparison_table, width = Inf)


# Step12 SPENDING BY VAT BAND ----
#
# Bands:
#   Exempt / Zero rated      - statutory 0%
#   Preferential 8%          - statutory 8%
#   Preferential 12%         - statutory 12%
#   Standard 20%             - statutory 20%
#   Mixed-product rate       - weighted-average rates from residual rows of mixed
#                              product groups (not a statutory rate). Any rate
#                              that is not one of the four statutory rates.
#   Unknown / Flat aggregate - rate missing (NA)
#
# Basis: individual weights (weight_ind) and equivalised deciles (dec_dist),
# the same basis as the indices above. Households excluded in Step2 are
# excluded here too.

# Step12.1 Assign VAT band labels and join the individual basis ----

dist_band <- dist_hh %>% select(ID, dec_dist, weight_ind)

long_vat_band <- long_coicop_2025 %>%
  select(-any_of(c("dec_dist", "weight_ind", "dec_exp"))) %>%
  inner_join(dist_band, by = "ID") %>%
  mutate(
    vat_band = case_when(
      is.na(vat_rate)              ~ "Unknown / Flat aggregate",
      abs(vat_rate - 0.00) < 1e-6  ~ "Exempt / Zero rated",
      abs(vat_rate - 0.08) < 1e-6  ~ "Preferential 8%",
      abs(vat_rate - 0.12) < 1e-6  ~ "Preferential 12%",
      abs(vat_rate - 0.20) < 1e-6  ~ "Standard 20%",
      TRUE                         ~ "Mixed-product rate"
    ),
    vat_band = factor(vat_band, levels = c(
      "Exempt / Zero rated",
      "Preferential 8%",
      "Preferential 12%",
      "Standard 20%",
      "Mixed-product rate",
      "Unknown / Flat aggregate"
    ))
  )

cat("\nVAT band row counts:\n")
print(table(long_vat_band$vat_band, useNA = "always"))

# Guard: no row may fall outside the band levels
stopifnot(!anyNA(long_vat_band$vat_band))

# Mixed-rate detail (for the report): distinct rates in the band
blended_rates <- long_vat_band %>%
  filter(vat_band == "Mixed-product rate") %>%
  count(vat_rate, name = "rows") %>%
  arrange(vat_rate)
cat("\nMixed-product rates in use:\n")
print(blended_rates, width = Inf)

# Helper: wide table by equivalised decile with a National column and a TOTAL row
band_wide <- function(df, value_col, pct = TRUE) {
  dec_tot <- df %>%
    group_by(dec_dist) %>%
    summarise(tot = sum(.data[[value_col]], na.rm = TRUE), .groups = "drop")
  nat_tot <- sum(df[[value_col]], na.rm = TRUE)
  
  by_dec <- df %>%
    group_by(dec_dist, vat_band) %>%
    summarise(v = sum(.data[[value_col]], na.rm = TRUE), .groups = "drop") %>%
    left_join(dec_tot, by = "dec_dist") %>%
    mutate(out = if (pct) v / tot * 100 else v / 1e6) %>%
    select(dec_dist, vat_band, out)
  
  by_nat <- df %>%
    group_by(vat_band) %>%
    summarise(v = sum(.data[[value_col]], na.rm = TRUE), .groups = "drop") %>%
    mutate(dec_dist = 0L,
           out = if (pct) v / nat_tot * 100 else v / 1e6) %>%
    select(dec_dist, vat_band, out)
  
  bind_rows(by_dec, by_nat) %>%
    mutate(dec_label = ifelse(dec_dist == 0, "National", paste0("D", dec_dist)),
           out = round(out, if (pct) 2 else 1)) %>%
    select(vat_band, dec_label, out) %>%
    pivot_wider(names_from = dec_label, values_from = out, values_fill = 0) %>%
    select(VAT_Band = vat_band,
           D1, D2, D3, D4, D5, D6, D7, D8, D9, D10, National) %>%
    (function(t) bind_rows(t, t %>%
                             summarise(across(where(is.numeric), sum)) %>%
                             mutate(VAT_Band = "TOTAL") %>%
                             select(VAT_Band, everything())))()
}

# Step12.2 Version A: budget share (% of spending) ----
long_vat_band <- long_vat_band %>%
  mutate(spend_val = cost_annual * weight_ind)
vat_band_budget_share <- band_wide(long_vat_band, "spend_val", pct = TRUE)
cat("\n=== VERSION A: BUDGET SHARE BY VAT BAND (%) ===\n")
print(vat_band_budget_share, width = Inf)

# Step12.3 Version B: VAT revenue share (% of VAT) ----
long_vat_band <- long_vat_band %>%
  mutate(vat_val = vat_amount * weight_ind)
vat_band_revenue_share <- band_wide(long_vat_band, "vat_val", pct = TRUE)
cat("\n=== VERSION B: VAT REVENUE SHARE BY BAND (%) ===\n")
print(vat_band_revenue_share, width = Inf)

# Step12.4 Version C: absolute spending (million MDL) ----
vat_band_abs <- band_wide(long_vat_band, "spend_val", pct = FALSE)
cat("\n=== VERSION C: ABSOLUTE SPENDING BY VAT BAND (million MDL) ===\n")
print(vat_band_abs, width = Inf)

# Step12.5 Reconciliation ----
#
# (a) Internal: the band totals must equal the total of the same rows,
#     computed on unrounded values. Failure here is a coding error. Stops.
# (b) External: the total must match an independent household-level total,
#     ec_annual x weight_ind, taken from dist_hh and not from the product rows.
#     Failure here means product coverage differs from household expenditure.
#     It is reported as a warning with both numbers, and the script continues.

total_spend_check <- sum(long_vat_band$spend_val, na.rm = TRUE)
band_spend_check  <- long_vat_band %>%
  group_by(vat_band) %>%
  summarise(v = sum(spend_val, na.rm = TRUE), .groups = "drop") %>%
  pull(v) %>%
  sum()
dec_spend_check <- long_vat_band %>%
  group_by(dec_dist) %>%
  summarise(v = sum(spend_val, na.rm = TRUE), .groups = "drop") %>%
  pull(v) %>%
  sum()

if (abs(total_spend_check - band_spend_check) > 1 ||
    abs(total_spend_check - dec_spend_check) > 1) {
  stop("VAT band spending does not reconcile to total spending (internal)")
}
cat("\nBand reconciliation (internal): PASS\n")

independent_total <- sum(dist_hh$ec_annual * dist_hh$weight_ind, na.rm = TRUE)
rel_gap <- (total_spend_check - independent_total) / independent_total
cat(sprintf("Product rows total (MDL):          %.0f\n", total_spend_check))
cat(sprintf("Household ec_annual total (MDL):   %.0f\n", independent_total))
cat(sprintf("Relative gap:                      %.3f%%\n", rel_gap * 100))
if (abs(rel_gap) > 0.001) {
  warning(sprintf(
    "Product coverage differs from household expenditure by %.3f%%. Review before use.",
    rel_gap * 100))
  cat("Band reconciliation (external): WARNING\n")
} else {
  cat("Band reconciliation (external): PASS\n")
}


# Step13 EXPORT TO EXCEL ----
# Each sheet gets a Year column. Objects in memory are not changed.

result_year <- if (exists("simulation_year", inherits = TRUE)) {
  as.integer(simulation_year)
} else {
  2025L
}

add_year <- function(x) {
  if (is.data.frame(x)) mutate(x, Year = result_year, .before = 1) else x
}

export_sheets <- list(
  Indices_Summary         = add_year(indices_summary),
  Kakwani_1977            = add_year(kakwani_results),
  Reynolds_Smolensky_1977 = add_year(rs_results),
  ETR_by_Decile           = add_year(etr_dist_table),
  Atkinson_1970           = add_year(atkinson_results),
  FGT_1984_Poverty        = add_year(fgt_results),
  Comparison_Methods      = add_year(comparison_table),
  VAT_Band_Budget_Share   = add_year(vat_band_budget_share),
  VAT_Band_Revenue_Share  = add_year(vat_band_revenue_share),
  VAT_Band_Spending_Mln   = add_year(vat_band_abs),
  VAT_Blended_Rates       = add_year(blended_rates)
)

if (include_income_outputs && !is.null(savings_pattern)) {
  export_sheets$Savings_Pattern <- add_year(savings_pattern)
}
# 
# method_note <- tibble(
#   Item = c(
#     "Unit of analysis",
#     "Weights",
#     "Welfare metric",
#     "Equivalisation scale",
#     "Alpha (child weight)",
#     "Beta (economies of scale)",
#     "Reference - equivalisation",
#     "VAT burden denominator",
#     "Decile ranking",
#     "Gini coefficient",
#     "Concentration coefficient",
#     "Kakwani index reference",
#     "Reynolds-Smolensky reference",
#     "Atkinson index reference",
#     "Atkinson epsilon values",
#     "FGT index reference",
#     "FGT alpha values",
#     "Poverty line",
#     "Poverty line scenarios",
#     "Exclusions applied",
#     "n_adults_approx flag",
#     "VAT band classification",
#     "Band tables basis",
#     "Savings and income outputs",
#     "Moldova data year"
#   ),
#   Description = c(
#     "Individual (weight * hh_size) - equal welfare weight per person",
#     paste0("All indices and band tables use weight_ind (individual). ",
#            "Household-weighted headcounts are not reported; they differ materially from individual ones."),
#     "Equivalised annual gross expenditure (VAT-inclusive)",
#     paste0("eq_size = (n_adults + alpha * n_children) ^ beta, with alpha = ",
#            alpha_eq, " and beta = ", beta_eq),
#     as.character(alpha_eq),
#     as.character(beta_eq),
#     "Cutler, D. & Katz, L. (1992). American Economic Review.",
#     "Gross equivalised expenditure - removes savings bias vs an income denominator",
#     "Equivalised gross expenditure deciles, individually weighted (weight_ind)",
#     "Weighted Gini - trapezoidal approximation of Lorenz curve, origin (0,0) included",
#     "Ranked by gross equivalised expenditure - trapezoidal approximation, origin included",
#     "Kakwani, N.C. (1977). Economic Journal, 87(345), 71-80.",
#     "Reynolds, M. & Smolensky, E. (1977). Academic Press.",
#     "Atkinson, A.B. (1970). Journal of Economic Theory, 2(3), 244-263.",
#     paste(dist_params$atkinson_epsilons, collapse = ", "),
#     "Foster, J., Greer, J. & Thorbecke, E. (1984). Econometrica, 52(3), 761-766.",
#     "0 = headcount, 1 = poverty gap, 2 = squared poverty gap",
#     paste0(dist_params$poverty_line_share * 100,
#            "% of the weighted median of gross equivalised expenditure (weight_ind)"),
#     "One line for all scenarios: pre-VAT, post-VAT baseline, post-VAT simulation. Headcount changes come only from VAT.",
#     paste0("exp/income > ", max_exp_income_ratio,
#            "; ec_annual <= 0; eq_ec_annual <= 0"),
#     "hh_type==6 + hh_typec==3: n_adults = hh_size - n_children (min 2 assumed)",
#     "Four statutory rates (0, 8, 12, 20%) are shown separately. Residual rows of mixed product groups carry weighted-average rates that are not statutory; they are grouped as Mixed-product rate (see VAT_Blended_Rates).",
#     "Individual weights (weight_ind) and equivalised deciles (dec_dist), the same basis as the indices. Households excluded from dist_hh are excluded.",
#     if (include_income_outputs)
#       "Included. Income is a proxy (cash consumption), not measured income; not validated."
#     else
#       "Excluded from export. Income proxy not validated.",
#     "HBS Moldova 2025"
#   )
# )
# 
# wb <- createWorkbook()
# 
# write_dist_sheet <- function(wb, sheet, data) {
#   addWorksheet(wb, sheet)
#   writeData(wb, sheet, data)
#   setColWidths(wb, sheet, cols = 1:ncol(data), widths = "auto")
#   freezePane(wb, sheet, firstActiveRow = 2)
# }
# 
# for (sh in names(export_sheets)) {
#   write_dist_sheet(wb, sh, export_sheets[[sh]])
# }
# 
# write_dist_sheet(wb, "Methodology", method_note)
# setColWidths(wb, "Methodology", cols = 1, widths = 30)
# setColWidths(wb, "Methodology", cols = 2, widths = 90)
# 
# saveWorkbook(
#   wb,
#   file.path(output_dir, "ETR.xlsx"),
#   overwrite = TRUE
# )


# Step14 END OF SCRIPT ----

cat("\n================================================================\n")
cat("SCRIPT 06 COMPLETE (year ", result_year, ")\n", sep = "")
cat("Exported: Distributions.xlsx\n")
cat("Sheets exported: ", paste(names(export_sheets), collapse = ", "), "\n", sep = "")
cat("\nKey results:\n")
cat(sprintf("  Poverty line (MDL/year):          %.2f\n", poverty_line))
cat(sprintf("  Gini (gross eq. expenditure):     %.4f\n", gini_gross))
cat(sprintf("  Gini (net eq. expenditure BU):    %.4f\n", gini_net_bu))
cat(sprintf("  Concentration index VAT (BU):     %.4f\n", conc_vat_bu))
cat(sprintf("  Concentration index net (BU):     %.4f\n", conc_net_bu))
cat(sprintf("  Kakwani index (baseline):         %.4f (%s)\n", kakwani_bu,
            ifelse(kakwani_bu > 0, "PROGRESSIVE", "REGRESSIVE")))
cat(sprintf("  Reynolds-Smolensky (baseline):    %.6f\n", rs_bu))
cat(sprintf("  FGT-0 headcount, pre-VAT:         %.2f%%\n",
            fgt_results$Pre_VAT[1] * 100))
cat(sprintf("  FGT-0 headcount, post-VAT BU:     %.2f%%\n",
            fgt_results$Post_VAT_BU[1] * 100))
cat(sprintf("  FGT-0 change from VAT (BU):       %.2f pp\n",
            fgt_results$Change_BU_pp[1]))
cat("================================================================\n")
