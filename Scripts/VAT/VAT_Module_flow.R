# Step1 Settings ----

library(DiagrammeR)

# Step2 Define the VAT module flow (raw string, no escaping needed) ----

dot <- r"---(
digraph vat_module_flow {
  rankdir=TB;
  nodesep=0.85;
  ranksep=0.95;
  graph [fontname="Arial", bgcolor="white", pad=0.2, splines=polyline];

  node [shape=box, style="filled,rounded", fontname="Arial", fontsize=30,
        fontcolor="#18324A", penwidth=2.0, width=7.8, height=1.5,
        color="#2E86C1", fillcolor="#EBF5FB", margin="0.20,0.15"];
  edge [color="#5D6D7E", penwidth=2.6, arrowsize=1.4, fontname="Arial",
        fontsize=23, fontcolor="#5D6D7E"];

  "VAT-Module" [label="VAT Microsimulation Model\nVAT-module.R\nScenario management and results (2025-2029)",
        fillcolor="#C0392B", fontcolor="white", color="#7B241C",
        fontsize=34, width=9.2, height=1.9];

  "InitialLoad" [label="InitialLoad-Module.R\nData import, validation and cache files"];

  "Engine" [label="VAT_Engine.R\nVAT incidence and distribution\nMulti-year fiscal projections",
        fillcolor="#EAFAF1", color="#27AE60", fontcolor="#145A32"];

  "Export" [label="VAT_Export.R\nVAT incidence and fiscal Excel outputs"];

  {rank=same; "VAT-Module"; "InitialLoad";}
  "VAT-Module" -> "InitialLoad" [dir=back, penwidth=3.6, color="#7B241C"];
  "VAT-Module" -> "Engine" [dir=both, label="Policy inputs / results"];
  "VAT-Module" -> "Export" [label="Simulation results"];
  {rank=same; "Engine"; "Export";}
}
)---"

# Step3 Draw the flowchart ----

vat_module_flow <- DiagrammeR::grViz(dot)
vat_module_flow

# Step4 Output directory and optional HTML export ----
# Use the existing model root (path1), if available; otherwise use getwd().

output_dir_flow <- if (exists("path1", inherits = TRUE)) path1 else getwd()
dir.create(output_dir_flow, recursive = TRUE, showWarnings = FALSE)

# htmlwidgets::saveWidget(vat_module_flow,
#                         file.path(output_dir_flow, "VAT_Module_flow.html"),
#                         selfcontained = TRUE)

# Step5 Export as a high-resolution PNG ----
# Run once if needed: install.packages(c("DiagrammeR", "DiagrammeRsvg", "rsvg"))

library(DiagrammeRsvg)
library(rsvg)

output_file     <- file.path(output_dir_flow, "VAT_Module_flow.png")
font_multiplier <- 1.2     # increase to make all text larger
export_width_px <- 2480    # A4 width at approximately 300 dpi

# Step5a Scale every fontsize in the DOT code ----

pattern  <- "fontsize=([0-9]+)"
dot_big  <- dot
hits     <- regmatches(dot_big, gregexpr(pattern, dot_big))[[1]]
new_hits <- paste0("fontsize=", round(as.numeric(sub("fontsize=", "", hits)) * font_multiplier))
regmatches(dot_big, gregexpr(pattern, dot_big)) <- list(new_hits)

# Step5b Render to SVG and export as a fixed-width PNG ----

svg_text <- DiagrammeRsvg::export_svg(DiagrammeR::grViz(dot_big))
rsvg::rsvg_png(charToRaw(svg_text), file = output_file, width = export_width_px)

# Optional vector export (useful for reports and publications)
writeLines(svg_text, file.path(output_dir_flow, "VAT_Module_flow.svg"), useBytes = TRUE)

cat("Saved:", output_file, "\n")
