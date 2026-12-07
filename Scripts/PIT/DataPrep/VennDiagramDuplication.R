###############################################################################
# VENN DIAGRAM - PIT MODULE TAXPAYER OVERLAP
#
# PURPOSE:
#   Visualise which taxpayers appear in multiple PIT modules simultaneously.
#   Used to explain the deduplication strategy for the distributional dataset
#   and the double counting corrections applied in the aggregate script.
#
# MODULES COVERED:
#   PD  - Personal Declaration (annual reconciliation form)
#   QS  - Commercial / Services / Rent (simplified flat regime)
#   IS  - Commercial / Services (standard regime, larger taxpayers)
#   WR  - Withholding Tax (interest, rents, lottery, non-resident)
#   WM  - Wage (employer monthly withholding) - independent, shown separately
#
# PACKAGES REQUIRED:
#   ggplot2, ggvenn, scales, grid, gridExtra
#
# INSTALL IF NEEDED:
#   install.packages(c("ggplot2", "ggvenn", "scales", "gridExtra"))
###############################################################################


# Step1 Load packages ----

library(ggplot2)
library(ggvenn)
library(scales)
library(gridExtra)
library(data.table)


# Step2 Confirm datasets exist ----

required_datasets <- c("pit_raw_pd", "pit_raw_qs", "pit_raw_wr")

for (ds in required_datasets) {
  if (!exists(ds, envir = .GlobalEnv, inherits = FALSE)) {
    stop(paste0(ds, " not found. Run preparation scripts first."))
  }
}

has_is <- exists("pit_raw_is", envir = .GlobalEnv, inherits = FALSE)
has_wm <- exists("pit_raw_wm", envir = .GlobalEnv, inherits = FALSE)


# Step3 Extract unique IDs ----

pd_ids <- unique(as.character(pit_raw_pd$id_n))
qs_ids <- unique(as.character(pit_raw_qs$id_n))
wr_ids <- unique(as.character(pit_raw_wr$id_n))

id_list <- list(
  PD = pd_ids,
  QS = qs_ids,
  WR = wr_ids
)

if (has_is) {
  is_ids <- unique(as.character(pit_raw_is$id_n))
  id_list$IS <- is_ids
}

if (has_wm) {
  wm_ids <- unique(as.character(pit_raw_wm$id_n))
}


# Step4 Compute overlap statistics ----

n_pd <- length(pd_ids)
n_qs <- length(qs_ids)
n_wr <- length(wr_ids)
n_is <- if (has_is) length(is_ids) else 0L

pd_qs <- sum(qs_ids %in% pd_ids)
pd_wr <- sum(wr_ids %in% pd_ids)
pd_is <- if (has_is) sum(is_ids %in% pd_ids) else 0L
qs_wr <- sum(wr_ids %in% qs_ids)
qs_is <- if (has_is) sum(is_ids %in% qs_ids) else 0L
wr_is <- if (has_is) sum(is_ids %in% wr_ids) else 0L

cat("==========================================================\n")
cat("  OVERLAP STATISTICS\n")
cat("==========================================================\n")
cat(sprintf("PD unique taxpayers  : %s\n", format(n_pd, big.mark = ",")))
cat(sprintf("QS unique taxpayers  : %s\n", format(n_qs, big.mark = ",")))
cat(sprintf("WR unique taxpayers  : %s\n", format(n_wr, big.mark = ",")))
if (has_is)
  cat(sprintf("IS unique taxpayers  : %s\n", format(n_is, big.mark = ",")))
cat("\n")
cat(sprintf("QS also in PD        : %s (%.1f%% of QS)\n",
            format(pd_qs, big.mark = ","), 100 * pd_qs / n_qs))
cat(sprintf("WR also in PD        : %s (%.1f%% of WR)\n",
            format(pd_wr, big.mark = ","), 100 * pd_wr / n_wr))
if (has_is)
  cat(sprintf("IS also in PD        : %s (%.1f%% of IS)\n",
              format(pd_is, big.mark = ","), 100 * pd_is / n_is))
cat(sprintf("WR also in QS        : %s (%.1f%% of WR)\n",
            format(qs_wr, big.mark = ","), 100 * qs_wr / n_wr))
cat("\n")


# Step5 VENN DIAGRAM 1 - PD / QS / WR (three-way) ----

cat("Building Venn Diagram 1: PD / QS / WR...\n")

venn_data_3 <- list(
  PD = pd_ids,
  QS = qs_ids,
  WR = wr_ids
)

venn_3 <- ggvenn(
  venn_data_3,
  fill_color   = c("#2f6c99", "#2a9d8f", "#e9a03b"),
  fill_alpha   = 0.55,
  stroke_size  = 0.8,
  set_name_size = 6,
  text_size    = 4.5
) +
  labs(
    title    = "PIT Module Taxpayer Overlap: PD / QS / WR",
    subtitle = paste0(
      "PD = Personal Declaration  |  ",
      "QS = Small Business Flat Regime  |  ",
      "WR = Withholding Tax"
    ),
    caption  = paste0(
      "PD: ", format(n_pd, big.mark = ","), " taxpayers  |  ",
      "QS: ", format(n_qs, big.mark = ","), " taxpayers  |  ",
      "WR: ", format(n_wr, big.mark = ","), " taxpayers\n",
      "Source: Kosovo PIT Microsimulation"
    )
  ) +
  theme_void() +
  theme(
    plot.title    = element_text(size = 16, face = "bold",
                                 hjust = 0.5, margin = margin(b = 6)),
    plot.subtitle = element_text(size = 11, hjust = 0.5,
                                 color = "#5c6b7a", margin = margin(b = 10)),
    plot.caption  = element_text(size = 9, hjust = 0.5,
                                 color = "#8a9bac", margin = margin(t = 10)),
    plot.margin   = margin(20, 20, 20, 20)
  )

print(venn_3)


# Step6 VENN DIAGRAM 2 - PD / IS / WR (if IS available) ----

if (has_is) {
  
  cat("Building Venn Diagram 2: PD / IS / WR...\n")
  
  venn_data_is <- list(
    PD = pd_ids,
    IS = is_ids,
    WR = wr_ids
  )
  
  venn_is <- ggvenn(
    venn_data_is,
    fill_color   = c("#2f6c99", "#c0392b", "#e9a03b"),
    fill_alpha   = 0.55,
    stroke_size  = 0.8,
    set_name_size = 6,
    text_size    = 4.5
  ) +
    labs(
      title    = "PIT Module Taxpayer Overlap: PD / IS / WR",
      subtitle = paste0(
        "PD = Personal Declaration  |  ",
        "IS = Standard Business Regime  |  ",
        "WR = Withholding Tax"
      ),
      caption  = paste0(
        "PD: ", format(n_pd, big.mark = ","), " taxpayers  |  ",
        "IS: ", format(n_is, big.mark = ","), " taxpayers  |  ",
        "WR: ", format(n_wr, big.mark = ","), " taxpayers\n",
        "Key finding: IS-PD overlap = ", format(pd_is, big.mark = ","),
        " taxpayers — advance payments double counted\n",
        "Source: Kosovo PIT Microsimulation"
      )
    ) +
    theme_void() +
    theme(
      plot.title    = element_text(size = 16, face = "bold",
                                   hjust = 0.5, margin = margin(b = 6)),
      plot.subtitle = element_text(size = 11, hjust = 0.5,
                                   color = "#5c6b7a", margin = margin(b = 10)),
      plot.caption  = element_text(size = 9, hjust = 0.5,
                                   color = "#8a9bac", margin = margin(t = 10)),
      plot.margin   = margin(20, 20, 20, 20)
    )
  
  print(venn_is)
}


# Step7 VENN DIAGRAM 3 - All four: PD / QS / IS / WR ----

if (has_is) {
  
  cat("Building Venn Diagram 3: PD / QS / IS / WR (four-way)...\n")
  
  venn_data_4 <- list(
    PD = pd_ids,
    QS = qs_ids,
    IS = is_ids,
    WR = wr_ids
  )
  
  venn_4 <- ggvenn(
    venn_data_4,
    fill_color   = c("#2f6c99", "#2a9d8f", "#c0392b", "#e9a03b"),
    fill_alpha   = 0.45,
    stroke_size  = 0.8,
    set_name_size = 5.5,
    text_size    = 4
  ) +
    labs(
      title    = "PIT Module Taxpayer Overlap: All Modules",
      subtitle = paste0(
        "PD = Personal Declaration  |  QS = Small Business  |  ",
        "IS = Standard Business  |  WR = Withholding Tax"
      ),
      caption  = paste0(
        "WM (Wage module) is structurally independent — not shown.\n",
        "WM withholding already credited in PD box [31] — no duplication.\n",
        "Source: Kosovo PIT Microsimulation"
      )
    ) +
    theme_void() +
    theme(
      plot.title    = element_text(size = 16, face = "bold",
                                   hjust = 0.5, margin = margin(b = 6)),
      plot.subtitle = element_text(size = 11, hjust = 0.5,
                                   color = "#5c6b7a", margin = margin(b = 10)),
      plot.caption  = element_text(size = 9, hjust = 0.5,
                                   color = "#8a9bac", margin = margin(t = 10)),
      plot.margin   = margin(20, 20, 20, 20)
    )
  
  print(venn_4)
}


# Step8 Summary bar chart - taxpayers by module ----

cat("Building summary bar chart...\n")

module_sizes <- data.table(
  Module      = c("PD", "QS", "IS", "WR", "WM"),
  Taxpayers   = c(
    n_pd,
    n_qs,
    if (has_is) n_is else 0L,
    n_wr,
    if (has_wm) length(wm_ids) else 0L
  ),
  Description = c(
    "Personal Declaration",
    "Small Business (flat)",
    "Standard Business",
    "Withholding Tax",
    "Wage Withholding"
  ),
  Independent = c(FALSE, FALSE, FALSE, FALSE, TRUE)
)

module_sizes <- module_sizes[Taxpayers > 0L]
module_sizes[, Module := factor(Module, levels = Module[order(-Taxpayers)])]

bar_chart <- ggplot(
  module_sizes,
  aes(
    x    = Module,
    y    = Taxpayers,
    fill = Independent
  )
) +
  geom_col(width = 0.6, show.legend = TRUE) +
  geom_text(
    aes(label = format(Taxpayers, big.mark = ",")),
    vjust  = -0.5,
    size   = 4.5,
    fontface = "bold"
  ) +
  scale_fill_manual(
    values = c("FALSE" = "#2f6c99", "TRUE" = "#2a9d8f"),
    labels = c(
      "FALSE" = "Potential overlap with PD",
      "TRUE"  = "Structurally independent (no overlap)"
    ),
    name = ""
  ) +
  scale_y_continuous(
    labels = comma,
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title    = "Number of Unique Taxpayers by PIT Module",
    subtitle = "WM is structurally independent — wage withholding credited back in PD box [31]",
    x        = "Module",
    y        = "Unique Taxpayers",
    caption  = "Source: Kosovo PIT Microsimulation"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title      = element_text(face = "bold", size = 15, hjust = 0.5),
    plot.subtitle   = element_text(size = 10, hjust = 0.5, color = "#5c6b7a"),
    plot.caption    = element_text(size = 9,  hjust = 0.5, color = "#8a9bac"),
    legend.position = "bottom",
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    axis.text.x     = element_text(size = 13, face = "bold")
  )

print(bar_chart)


# Step9 Overlap summary table ----

cat("Building overlap summary table...\n")

overlap_rows <- list(
  data.table(
    From   = "QS",
    To     = "PD",
    Count  = pd_qs,
    PctFrom = round(100 * pd_qs / n_qs, 1),
    PctTo   = round(100 * pd_qs / n_pd, 1),
    Problem = "Negligible (3 taxpayers)"
  ),
  data.table(
    From   = "WR",
    To     = "PD",
    Count  = pd_wr,
    PctFrom = round(100 * pd_wr / n_wr, 1),
    PctTo   = round(100 * pd_wr / n_pd, 1),
    Problem = "RESOLVED - withholding credited in PD box [31]-[35]"
  ),
  data.table(
    From   = "WR",
    To     = "QS",
    Count  = qs_wr,
    PctFrom = round(100 * qs_wr / n_wr, 1),
    PctTo   = round(100 * qs_wr / n_qs, 1),
    Problem = "No duplication - different regimes, no PD reconciliation"
  )
)

if (has_is) {
  overlap_rows <- c(
    overlap_rows,
    list(
      data.table(
        From   = "IS",
        To     = "PD",
        Count  = pd_is,
        PctFrom = round(100 * pd_is / n_is, 1),
        PctTo   = round(100 * pd_is / n_pd, 1),
        Problem = "FIX REQUIRED - IS quarterly payments in PD box [38]"
      ),
      data.table(
        From   = "IS",
        To     = "QS",
        Count  = qs_is,
        PctFrom = round(100 * qs_is / n_is, 1),
        PctTo   = round(100 * qs_is / n_qs, 1),
        Problem = "Negligible (14 taxpayers)"
      )
    )
  )
}

overlap_table <- data.table::rbindlist(overlap_rows, use.names = TRUE)

setnames(
  overlap_table,
  c("From", "To", "Count", "PctFrom", "PctTo", "Problem"),
  c("From module", "To module", "Taxpayers in both",
    "% of From", "% of To", "Assessment")
)

cat("\n==========================================================\n")
cat("  OVERLAP ASSESSMENT TABLE\n")
cat("==========================================================\n")
print(overlap_table)
cat("\n")


# Step10 Double counting correction summary ----

cat("==========================================================\n")
cat("  DOUBLE COUNTING CORRECTIONS APPLIED\n")
cat("==========================================================\n\n")

cat("1. WR -> PD (RESOLVED)\n")
cat("   WR withholds tax on interest [32], rents [33], lottery [34].\n")
cat("   PD taxpayer declares same income and credits back withholding.\n")
cat("   FIX: PD tax_calc_fun() Step 9.11 subtracts total_witheld_credit_calc.\n")
cat("   PD fiscal output: total_tax_payable_calc = bracket_tax - credits\n\n")

cat("2. IS -> PD (FIX REQUIRED)\n")
cat("   IS captures quarterly advance payments (taxPaymentTotal).\n")
cat("   Same payments appear in PD box [38] as q_advance_business_inc.\n")
cat("   FIX NEEDED: PD fiscal output must be amount_due_calc\n")
cat("   = bracket_tax - withholding_credits - advance_payments\n")
cat("   This ensures IS quarterly payments + PD amount due = full annual PIT\n")
cat("   without double counting the advance payments.\n\n")

cat("3. WM (INDEPENDENT - no fix needed)\n")
cat("   WM captures employer wage withholding.\n")
cat("   PD box [31] credits this back - already in total_witheld_credit_calc.\n")
cat("   WM fiscal output is the withholding amount captured at source.\n")
cat("   PD fiscal output net of this credit avoids duplication.\n\n")

cat("==========================================================\n")
cat("  NEXT STEP: Update TaxCalculator_v1_PD.R Step 15\n")
cat("  Change primary fiscal output from total_tax_payable_calc\n")
cat("  to amount_due_calc\n")
cat("==========================================================\n")



###

pit_raw_pd_dt <- data.table::as.data.table(pit_raw_pd)
pit_raw_pd_dt[, id_n_chr := as.character(id_n)]

pd_ids <- unique(pit_raw_pd_dt$id_n_chr)
qs_ids <- unique(as.character(pit_raw_qs$id_n))
wr_ids <- unique(as.character(pit_raw_wr$id_n))
is_ids <- unique(as.character(pit_raw_is$id_n))

# Taxpayers in PD who also appear in at least one other module
pd_also_in_qs <- pd_ids[pd_ids %in% qs_ids]
pd_also_in_wr <- pd_ids[pd_ids %in% wr_ids]
pd_also_in_is <- pd_ids[pd_ids %in% is_ids]

# Union - all PD taxpayers with ANY duplication
pd_duplicated_any <- unique(c(
  pd_also_in_qs,
  pd_also_in_wr,
  pd_also_in_is
))

cat("PD taxpayers also in QS          :", length(pd_also_in_qs), "\n")
cat("PD taxpayers also in WR          :", length(pd_also_in_wr), "\n")
cat("PD taxpayers also in IS          :", length(pd_also_in_is), "\n")
cat("─────────────────────────────────\n")
cat("PD taxpayers in ANY other module :", length(pd_duplicated_any), "\n")
cat("Total PD taxpayers               :", length(pd_ids), "\n")
cat("PD-only taxpayers (clean)        :", length(pd_ids) - length(pd_duplicated_any), "\n")
cat("Duplication rate                 :", 
    round(100 * length(pd_duplicated_any) / length(pd_ids), 1), "%\n")
