# Step1 Settings ----

library(DiagrammeR)

# Step2 Define the PIT module flow (raw string, no escaping needed) ----

dot <- r"---(
digraph pit_module_flow {
  rankdir=TB;
  nodesep=0.8;
  ranksep=0.9;
  graph [fontname="Arial", bgcolor="white"];

  node [shape=box, style="filled,rounded", fontname="Arial", fontsize=36,
        fontcolor="#18324A", penwidth=2.0, width=9.5, height=1.3,
        color="#2E86C1", fillcolor="#EBF5FB"];

  edge [color="#5D6D7E", penwidth=2.6, arrowsize=1.4, fontname="Arial",
        fontsize=30, fontcolor="#5D6D7E"];

  # Top-level model (red) ----
  "PIT-Module" [label="PIT Microsimulation Model\nPIT-module.R",
        fillcolor="#C0392B", fontcolor="white", color="#7B241C",
        fontsize=44, width=14.0, height=2.4];

  # Initial load (light blue), compact box to the right of the model ----
  "InitialLoad" [label="InitialLoad-Module.R\nRaw data import and cache files",
        fillcolor="#EBF5FB", color="#2E86C1", fontcolor="#18324A",
        fontsize=34, width=6.5, height=1.2];

  # One-year simulation (green), called by the loop ----
  "TaxCalculator_IALS" [label="TaxCalculator_IALS.R\nIALS21 PIT calculation for one year",
        fillcolor="#EAFAF1", color="#27AE60", fontcolor="#145A32"];

  # Multi-year loop (green) ----
  "Run-MultiYear-IALS" [label="Run-MultiYear-IALS.R\nLoops over cache years 2025-2029 (selected year last)",
        fillcolor="#EAFAF1", color="#27AE60", fontcolor="#145A32"];

  # Calculation and aggregation (green) ----
  "Calc-AggregationOfData" [label="Calc-AggregationOfData.R\nBaseline and simulation aggregation across years",
        fillcolor="#EAFAF1", color="#27AE60", fontcolor="#145A32"];
  "Finalize-PIT-Tables" [label="Finalize-PIT-Tables.R\nFinal result tables",
        fillcolor="#EAFAF1", color="#27AE60", fontcolor="#145A32"];

  # Charts (light blue) ----
  "Charts-StructureGrossIncome" [label="Charts-StructureGrossIncome.R\nGross income structure charts"];
  "Charts-Distribution" [label="Charts-Distribution.R\nDistribution charts"];

  # InitialLoad sits on the same row as the model, to its right.
  # dir=back draws the arrowhead at the model, so the arrow points from InitialLoad into it ----
  {rank=same; "PIT-Module"; "InitialLoad";}
  "PIT-Module" -> "InitialLoad" [dir=back, penwidth=3.6, color="#7B241C"];

  # Vertical order: model, then one-year calculation, then loop ----
  "PIT-Module" -> "TaxCalculator_IALS" [style=invis];
  "TaxCalculator_IALS" -> "Run-MultiYear-IALS" [dir=back, label="for each year"];
  "PIT-Module" -> "Run-MultiYear-IALS";

  # Loop passes multi-year totals to aggregation ----
  "Run-MultiYear-IALS" -> "Calc-AggregationOfData" [label="pit_multi_year_totals"];

  # Main PIT flow ----
  "Calc-AggregationOfData" -> "Finalize-PIT-Tables";
  "Finalize-PIT-Tables" -> "Charts-StructureGrossIncome";
  "Finalize-PIT-Tables" -> "Charts-Distribution";

  # Keep the two chart scripts on one row ----
  {rank=same; "Charts-StructureGrossIncome"; "Charts-Distribution";}
}
)---"

# Step3 Draw the flowchart ----

pit_module_flow <- DiagrammeR::grViz(dot)
pit_module_flow

# Step4 Optional: save as HTML ----
# htmlwidgets::saveWidget(pit_module_flow,
#                         file.path(path1, "PIT_Module_flow.html"),
#                         selfcontained = TRUE)

# Step5 Export as a high-resolution PNG ----
# Run once: install.packages(c("DiagrammeRsvg", "rsvg"))

library(DiagrammeRsvg)
library(rsvg)

output_file     <- file.path(path1, "PIT_Module_flow.png")
font_multiplier <- 1.2     # increase (e.g. 1.4, 1.6) to make all text larger
export_width_px <- 2480    # A4 width at 300 dpi

# Step5a Scale every fontsize in the DOT code ----

pattern  <- "fontsize=([0-9]+)"
dot_big  <- dot
hits     <- regmatches(dot_big, gregexpr(pattern, dot_big))[[1]]
new_hits <- paste0("fontsize=", round(as.numeric(sub("fontsize=", "", hits)) * font_multiplier))
regmatches(dot_big, gregexpr(pattern, dot_big)) <- list(new_hits)

# Step5b Render to SVG and export as a fixed-width PNG ----

svg_text <- DiagrammeRsvg::export_svg(DiagrammeR::grViz(dot_big))
rsvg::rsvg_png(charToRaw(svg_text), file = output_file, width = export_width_px)

cat("Saved:", output_file, "\n")
