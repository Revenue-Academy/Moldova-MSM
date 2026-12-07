# I. INSTALLING REQUIRED PACKAGES ---------------------------------------------

# Step1 DEFINE PACKAGES ----
pkgs <- unique(c(
  # Shiny and dashboard UI
  "shiny", "shinydashboard", "shinyjs", "shinyWidgets", "shinycssloaders",
  "flexdashboard", "fontawesome", "DT", "plotly", "kableExtra",
  "htmlwidgets", "htmltools",
  # Data handling
  "data.table", "tidyverse", "plyr", "dplyr", "purrr", "tidyr", "tibble",
  "stringr", "reshape2", "forcats", "Hmisc",
  # Data import and Excel I/O
  "haven", "readxl", "openxlsx", "xlsx",
  # Plotting and maps
  "ggplot2", "RColorBrewer", "circlize", "maps", "sf", "countrycode",
  # Statistics and survey analysis
  "survey", "ineq", "sm", "ks",
  # Miscellaneous
  "base64enc", "future", "promises", "parallel", "rstudioapi"
))

# Step2 INSTALL MISSING PACKAGES ----
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing) > 0L) {
  message("Installing: ", paste(missing, collapse = ", "))
  install.packages(missing, dependencies = NA)
} else {
  message("All listed packages are already available.")
}

# Step3 VERIFY PACKAGES ----
# Check that namespaces load, without attaching every package to the search
# path. Model scripts should attach the packages they use or use pkg::function.
failed <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(failed) > 0L) {
  warning("Could not load: ", paste(failed, collapse = ", "))
} else {
  message("All ", length(pkgs), " listed packages are available.")
}

# Step4 OPTIONAL: CHECK VAT MODEL REQUIREMENTS ----
vat_pkgs <- c(
  "data.table", "dplyr", "tidyr", "purrr", "tibble", "readxl", "openxlsx",
  "survey", "haven", "shiny", "shinydashboard", "shinyjs", "shinyWidgets",
  "DT", "plotly", "htmlwidgets", "htmltools"
)
vat_missing <- vat_pkgs[!vapply(vat_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(vat_missing) > 0L) {
  stop("VAT model packages unavailable: ", paste(vat_missing, collapse = ", "),
       call. = FALSE)
} else {
  message("VAT model package check PASSED (", length(vat_pkgs), " packages).")
}
