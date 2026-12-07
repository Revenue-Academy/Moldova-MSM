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


# Create_Tax_Launcher_BAT.R
# Run once on Windows to create Run_Tax_Model.bat beside Tax_Launcher.R.
# The batch file can also be copied with the model to another Windows computer.

create_tax_launcher_bat <- function(model_root = NULL) {
  if (.Platform$OS.type != "windows") {
    stop("Run this generator in R on Windows.", call. = FALSE)
  }
  
  # 1. Find the model root independently of VAT, PIT and path1.
  find_up <- function(p) {
    if (!is.character(p) || length(p) != 1L || is.na(p) ||
        !nzchar(p) || !file.exists(p)) return(NULL)
    p <- normalizePath(p, winslash = "/", mustWork = TRUE)
    if (!dir.exists(p)) p <- dirname(p)
    repeat {
      launcher <- file.path(p, "Tax_Launcher.R")
      if (file.exists(launcher) && !dir.exists(launcher)) return(p)
      parent <- dirname(p)
      if (identical(parent, p)) return(NULL)
      p <- parent
    }
  }
  
  if (!is.null(model_root)) {
    root <- find_up(model_root)
    if (is.null(root)) {
      stop("Cannot find Tax_Launcher.R from model_root: ", model_root,
           call. = FALSE)
    }
  } else {
    candidates <- character()
    for (fr in rev(sys.frames())) {
      for (nm in c("ofile", "file")) {
        p <- tryCatch(get0(nm, envir = fr, inherits = FALSE),
                      error = function(e) NULL)
        if (is.character(p) && length(p) == 1L && !is.na(p) && nzchar(p)) {
          candidates <- c(candidates, p)
        }
      }
    }
    args <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
    candidates <- c(candidates, sub("^--file=", "", args))
    if (requireNamespace("rstudioapi", quietly = TRUE) &&
        rstudioapi::isAvailable()) {
      candidates <- c(candidates, tryCatch(
        rstudioapi::getActiveDocumentContext()$path,
        error = function(e) ""))
    }
    candidates <- unique(c(candidates, getwd()))
    root <- NULL
    for (p in candidates) {
      root <- find_up(p)
      if (!is.null(root)) break
    }
    if (is.null(root)) {
      stop("Cannot locate Tax_Launcher.R. Save/open this generator in the ",
           "model folder, or set the working directory to the model folder.\n",
           "Checked: ", paste(candidates, collapse = "; "), call. = FALSE)
    }
  }
  
  # 2. Detect the R.exe belonging to the currently running R installation.
  r_candidates <- unique(c(file.path(R.home("bin"), "R.exe"),
                           file.path(R.home(), "bin", "R.exe")))
  r_candidates <- r_candidates[file.exists(r_candidates)]
  if (!length(r_candidates)) stop("R.exe not found in R.home().", call. = FALSE)
  r_exe <- normalizePath(r_candidates[1L], winslash = "\\", mustWork = TRUE)
  # Percent signs in a literal batch-file path must be doubled.
  r_hint <- gsub("%", "%%", r_exe, fixed = TRUE)
  
  # 3. Generate a portable batch file. %~dp0 is the batch file's own folder.
  # If the original R installation is absent, look for another local R.
  bat <- c(
    '@echo off',
    'setlocal EnableExtensions DisableDelayedExpansion',
    'title Tax Model - Shiny',
    'pushd "%~dp0"',
    'if errorlevel 1 goto :bad_dir',
    'if not exist "Tax_Launcher.R" goto :missing_model',
    '',
    'rem First try the R installation detected when this file was created.',
    paste0('set "R_EXE=', r_hint, '"'),
    'if exist "%R_EXE%" goto :run',
    'set "R_EXE="',
    '',
    'rem Try R on PATH.',
    'for /f "delims=" %%I in (\'where.exe R.exe 2^>nul\') do if not defined R_EXE set "R_EXE=%%I"',
    'if defined R_EXE goto :run',
    '',
    'rem Try the R installer registry keys (64-bit and 32-bit views).',
    'for %%K in ("HKCU\\Software\\R-core\\R" "HKLM\\Software\\R-core\\R" "HKCU\\Software\\R-core\\R64" "HKLM\\Software\\R-core\\R64") do (',
    '  for /f "tokens=2,*" %%A in (\'reg.exe query "%%~K" /v InstallPath /reg:64 2^>nul\') do if not defined R_EXE if exist "%%B\\bin\\R.exe" set "R_EXE=%%B\\bin\\R.exe"',
    '  for /f "tokens=2,*" %%A in (\'reg.exe query "%%~K" /v InstallPath /reg:32 2^>nul\') do if not defined R_EXE if exist "%%B\\bin\\R.exe" set "R_EXE=%%B\\bin\\R.exe"',
    ')',
    'if defined R_EXE goto :run',
    '',
    'rem Last fallback: common installation folders.',
    'for /d %%D in ("%ProgramFiles%\\R\\R-*" "%ProgramW6432%\\R\\R-*" "%LOCALAPPDATA%\\Programs\\R\\R-*") do if exist "%%~fD\\bin\\R.exe" set "R_EXE=%%~fD\\bin\\R.exe"',
    'if not defined R_EXE goto :missing_r',
    '',
    ':run',
    'echo Model directory: "%CD%"',
    'echo R executable: "%R_EXE%"',
    'echo Starting the Tax Model in your browser...',
    '"%R_EXE%" --no-save --no-restore -e "shiny::runApp(\'Tax_Launcher.R\', launch.browser = TRUE)"',
    'set "EXIT_CODE=%ERRORLEVEL%"',
    'if not "%EXIT_CODE%"=="0" (',
    '  echo The Tax Model stopped with an error. See the R output above.',
    '  pause',
    ')',
    'popd',
    'exit /b %EXIT_CODE%',
    '',
    ':missing_model',
    'echo ERROR: Tax_Launcher.R was not found beside this batch file.',
    'echo Keep Run_Tax_Model.bat in the model folder.',
    'goto :fail',
    '',
    ':missing_r',
    'echo ERROR: R.exe was not found. Install R or regenerate this launcher.',
    'goto :fail',
    '',
    ':fail',
    'popd',
    'pause',
    'exit /b 1',
    '',
    ':bad_dir',
    'echo ERROR: Cannot access the batch file folder.',
    'pause',
    'exit /b 1'
  )
  
  # 4. Save with Windows CRLF line endings and no byte-order mark.
  bat_file <- file.path(root, "Run_Tax_Model.bat")
  con <- file(bat_file, open = "wb")
  tryCatch(
    writeBin(charToRaw(enc2native(paste0(paste(bat, collapse = "\r\n"), "\r\n"))), con),
    finally = close(con)
  )
  message("Model root: ", root)
  message("R executable: ", r_exe)
  message("Batch file created: ", bat_file)
  invisible(bat_file)
}

# Execute the generator. Re-running it replaces Run_Tax_Model.bat.
create_tax_launcher_bat()

