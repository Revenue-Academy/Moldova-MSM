# -*- coding: UTF-8 -*-
# ============================================================
# Moldova Tax Model  - MAIN PORTAL
# Local-module launcher version
# Version: portal_local_modules_v8_pit_vat_2026_11_25
# ============================================================

options(encoding = "UTF-8")

try({
  if (.Platform$OS.type == "windows") {
    Sys.setlocale("LC_CTYPE", "English_United States.utf8")
  } else {
    Sys.setlocale("LC_CTYPE", "en_US.UTF-8")
  }
}, silent = TRUE)

suppressPackageStartupMessages({
  library(shiny)
  library(shinydashboard)
  library(shinyjs)
  library(shinyWidgets)
  library(DT)
  library(fontawesome)
  library(flexdashboard)
  library(base64enc)
  library(callr)
})

# ============================================================
# 1. LOCAL MODULE PATHS AND PORTS
# ============================================================

PORTAL_VERSION <- "portal_local_modules_v8_pit_vat_2026_11_25"

find_launcher_dir <- function() {
  # source() places the active file in the calling frame as `ofile`.
  source_files <- unlist(lapply(sys.frames(), function(frame) {
    get0("ofile", envir = frame, inherits = FALSE,
         ifnotfound = character(0))
  }), use.names = FALSE)
  source_files <- source_files[nzchar(source_files)]
  script_name <- "Tax_Modeling_Toolkit_Portal_PIT_VAT_Launcher.R"
  
  # Prefer the actual file currently being sourced to an arbitrary getwd().
  if (length(source_files)) {
    matching <- source_files[basename(source_files) == script_name]
    if (length(matching)) {
      return(normalizePath(dirname(tail(matching, 1L)),
                           winslash = "/", mustWork = TRUE))
    }
    return(normalizePath(dirname(tail(source_files, 1L)),
                         winslash = "/", mustWork = TRUE))
  }
  
  # Support `Rscript /path/to/TaxModelLauncher_FULL_RDATA.R`.
  cli_args <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(cli_args)) {
    cli_file <- sub("^--file=", "", tail(cli_args, 1L))
    if (file.exists(cli_file)) {
      return(normalizePath(dirname(cli_file), winslash = "/",
                           mustWork = TRUE))
    }
  }
  
  # RStudio Run App usually sets getwd() to the folder of this script.
  normalizePath(getwd(), winslash = "/", mustWork = TRUE)
}

launcher_dir <- find_launcher_dir()
model_root <- launcher_dir
modules_dir <- launcher_dir

# Ensure relative resource paths on the main portal resolve beside this file.
setwd(launcher_dir)
message("Toolkit launcher folder: ", launcher_dir)

module_config <- list(
  PIT = list(title = "PIT Module", script = "PIT-module.R", port = 3861L),
  VAT = list(title = "VAT Module", script = "VAT-module.R", port = 3864L)
)

resolve_module_script <- function(key) {
  files <- list.files(launcher_dir, full.names = TRUE)
  target <- file.path(launcher_dir, module_config[[key]]$script)
  if (!file.exists(target)) {
    matches <- files[tolower(basename(files)) == tolower(module_config[[key]]$script)]
    if (length(matches) != 1L) return(NULL)
    target <- matches[[1L]]
  }
  if (dir.exists(target)) return(NULL)
  normalizePath(target, winslash = "/", mustWork = TRUE)
}

# Background process handles, one per module.
module_procs <- new.env()
# Store the actual port assigned to each child, including fallback ports.
module_ports <- new.env()

# ============================================================
# Launcher helpers
# ============================================================

# TRUE if a process is already listening on the local port.
port_is_open <- function(port) {
  con <- tryCatch(
    suppressWarnings(
      socketConnection("127.0.0.1", port = port, open = "r",
                       blocking = TRUE, timeout = 1)
    ),
    error = function(e) NULL
  )
  if (is.null(con)) return(FALSE)
  close(con)
  TRUE
}

# Check the child process handle, not just whether a TCP port is open.
module_is_alive <- function(key) {
  proc <- module_procs[[key]]
  !is.null(proc) && isTRUE(tryCatch(proc$is_alive(), error = function(e) FALSE))
}

# Prefer the original module port. If it is occupied, choose another free port.
# Never reuse another module's reserved or active port.
choose_module_port <- function(key) {
  preferred <- module_config[[key]]$port
  other_keys <- setdiff(names(module_config), key)
  reserved <- vapply(module_config[other_keys], function(cfg) cfg$port, integer(1))
  active <- unlist(lapply(other_keys, function(other) {
    if (module_is_alive(other)) module_ports[[other]] else NULL
  }), use.names = FALSE)
  candidates <- setdiff(unique(c(preferred, seq.int(3865L, 3965L))),
                        c(reserved, active))
  for (port in candidates) {
    if (!port_is_open(port)) return(as.integer(port))
  }
  stop("No available local port found for ", key, ". Close unused applications and retry.")
}

# Stop only child processes created by this portal. Do not kill unrelated R processes.
stop_module_process <- function(key) {
  proc <- module_procs[[key]]
  if (module_is_alive(key)) {
    tryCatch(proc$kill(), error = function(e) {
      message("Could not stop ", key, " child: ", conditionMessage(e))
    })
  }
  if (!module_is_alive(key)) {
    module_procs[[key]] <- NULL
    module_ports[[key]] <- NULL
  }
  invisible(NULL)
}

# Separate output and error logs, to avoid both processes writing to the same file.
log_path <- function(key, stream = "stderr") {
  file.path(tempdir(), paste0("module_", key, "_", stream, ".log"))
}

log_tail <- function(key, n = 18) {
  read_tail <- function(path) {
    if (!file.exists(path)) return(character(0))
    tryCatch(tail(readLines(path, warn = FALSE, encoding = "UTF-8"), n),
             error = function(e) paste("Could not read log:", conditionMessage(e)))
  }
  errors <- read_tail(log_path(key, "stderr"))
  messages <- read_tail(log_path(key, "stdout"))
  paste(c("STDERR:", if (length(errors)) errors else "(empty)",
          "", "STDOUT:", if (length(messages)) messages else "(empty)"),
        collapse = "\n")
}

# Run the Shiny module in a separate R process.
# Important: several PIT scripts deliberately look for variables in .GlobalEnv.
# Using source(..., local = new.env()) can break a module that works normally
# when launched by itself. Source into the background process's globalenv().
start_module_process <- function(key, script_path) {
  port <- choose_module_port(key)
  module_dir <- launcher_dir  # Exact same folder for both modules.
  message("Assigned ", key, " module port: ", port)
  # Clear logs from any previous launch, so only the new error is shown.
  unlink(c(log_path(key, "stdout"), log_path(key, "stderr")))
  
  # PIT-Module.R itself loads its .Rdata file into the child R process.
  # Do not pass stale objects from RStudio or load PIT data here.
  # Keep the launcher independent of RStudio's Global Environment.
  shared_objects <- list()
  
  # Optional, only if your independently working PIT module needs a separate
  # preparation file. Example, set in the R console BEFORE starting the portal:
  # options(tax_toolkit.pit_prep_script = "Modules/PIT-data-preparation.R")
  prep_script <- NULL
  if (identical(key, "PIT")) {
    prep_script <- getOption("tax_toolkit.pit_prep_script", NULL)
    if (!is.null(prep_script)) {
      if (!is.character(prep_script) || length(prep_script) != 1L ||
          !nzchar(prep_script)) {
        stop("Option tax_toolkit.pit_prep_script must be a single file path.")
      }
      candidates <- c(prep_script, file.path(model_root, prep_script),
                      file.path(module_dir, prep_script))
      found <- candidates[file.exists(candidates)]
      if (!length(found)) {
        stop("PIT preparation script not found: ", prep_script)
      }
      prep_script <- normalizePath(found[[1L]], winslash = "/", mustWork = TRUE)
    }
  }
  
  module_procs[[key]] <- callr::r_bg(
    func = function(script_path, module_dir, port, shared_objects, prep_script, key) {
      options(encoding = "UTF-8")
      setwd(module_dir)
      message("Module working directory: ", getwd())
      message("Module script: ", script_path)
      
      # Seed the child R process with available PIT data, BEFORE sourcing PIT.
      if (length(shared_objects)) {
        list2env(shared_objects, envir = globalenv())
        message("Imported prepared objects: ",
                paste(names(shared_objects), collapse = ", "))
      }
      
      # Initialize VAT paths in the same global environment as the module.
      if (identical(key, "VAT")) {
        assign("model_root", module_dir, envir = globalenv())
      }
      if (!is.null(prep_script)) {
        message("Running ", key, " setup: ", prep_script)
        source(prep_script, local = globalenv(), encoding = "UTF-8")
      }
      message("Loading module: ", script_path)
      # Source directly into the child process Global Environment because
      # PIT checks for prepared data there at simulation time.
      result <- source(script_path, local = globalenv(), encoding = "UTF-8")
      app <- result$value
      
      # Also support scripts that assign an app object, or define ui/server.
      if (!inherits(app, "shiny.appobj") &&
          exists("app", envir = globalenv(), inherits = FALSE)) {
        app <- get("app", envir = globalenv(), inherits = FALSE)
      }
      if (!inherits(app, "shiny.appobj") &&
          exists("ui", envir = globalenv(), inherits = FALSE) &&
          exists("server", envir = globalenv(), inherits = FALSE)) {
        app <- shiny::shinyApp(
          get("ui", envir = globalenv(), inherits = FALSE),
          get("server", envir = globalenv(), inherits = FALSE)
        )
      }
      if (!inherits(app, "shiny.appobj")) {
        stop("Module must return shinyApp(ui, server), define an app object, ",
             "or define ui and server. See module source file.")
      }
      message("Starting module on http://127.0.0.1:", port)
      shiny::runApp(app, port = port, host = "127.0.0.1", launch.browser = FALSE)
    },
    args   = list(script_path = script_path, module_dir = module_dir,
                  port = port, shared_objects = shared_objects,
                  prep_script = prep_script, key = key),
    stdout = log_path(key, "stdout"),
    stderr = log_path(key, "stderr"),
    supervise = TRUE
  )
  module_ports[[key]] <- port
  invisible(TRUE)
}


# ============================================================
# 3. UI HELPERS
# ============================================================

module_card <- function(
    title,
    icon_name,
    description,
    button_id,
    accent = "#2f6c99"
) {
  tags$div(
    class = "module-card",
    tags$div(
      class = "module-card-header",
      actionButton(
        inputId = paste0(button_id, "Icon"),
        label = NULL,
        class = "module-icon",
        title = paste("Open", title),
        style = paste0(
          "background-color:",
          accent,
          ";"
        ),
        icon = icon(icon_name)
      ),
      tags$h3(title)
    ),
    tags$p(
      description,
      class = "module-card-text"
    ),
    tags$div(
      class = "module-card-footer",
      actionButton(
        button_id,
        paste("Open", title),
        icon = icon("play"),
        class = "btn btn-primary module-open-btn"
      )
    )
  )
}

data_notice <- tags$div(
  class = "data-notice",
  tags$h4(
    icon("circle-info"),
    " Data and model inputs"
  ),
  tags$p(
    "Moldova Tax Model is an integrated platform for tax policy analysis. ",
    "Each module uses structured model input data, policy parameters, and assumptions ",
    "to run simulations and present fiscal, distributional, and dashboard outputs."
  )
)

# ============================================================
# 4. UI
# ============================================================

ui <- dashboardPage(
  title = "Moldova Tax Model",
  skin = "blue",
  
  dashboardHeader(
    titleWidth = 280,
    title = tags$div(
      class = "header-flex",
      uiOutput("headerImage")
    )
  ),
  
  dashboardSidebar(
    width = 280,
    sidebarMenu(
      id = "sidebar_tabs",
      selected = "pitModule",
      
      menuItem(
        "About Moldova Tax Model",
        tabName = "aboutModel",
        icon = icon("circle-info")
      ),
      
      menuItem(
        "PIT Module",
        tabName = "pitModule",
        icon = icon("chart-pie")
      ),
      
      menuItem(
        "VAT Module",
        tabName = "vatModule",
        icon = icon("shopping-cart")
      )
    )
  ),
  
  dashboardBody(
    useShinyjs(),
    
    tags$head(
      tags$meta(charset = "utf-8"),
      tags$title("Moldova Tax Model "),
      tags$script(
        HTML("document.title = 'Moldova Tax Model ';")
      ),
      tags$script(HTML("
        $(function() {
          var moduleWindows = {};
          var buttonKeys = {
            activatePIT: 'PIT', activatePITDetail: 'PIT',
            activateVAT: 'VAT', activateVATDetail: 'VAT',
            activatePITIcon: 'PIT', activateVATIcon: 'VAT'
          };

          // The click handler fires synchronously, BEFORE Shiny starts the R
          // callback. A tab opened here is not subject to delayed popup rules.
          $(document).on('click', Object.keys(buttonKeys).map(function(id) {
            return '#' + id;
          }).join(', '), function() {
            var key = buttonKeys[this.id];
            if (!key) return;
            var tab = moduleWindows[key];
            if (tab && !tab.closed) {
              try { tab.focus(); } catch (e) {}
              return;
            }
            tab = window.open('about:blank', '_blank');
            if (tab) {
              moduleWindows[key] = tab;
              try {
                tab.document.title = key + ' Module - Starting';
                tab.document.body.innerHTML =
                  '<div style=\"font:18px Arial,sans-serif;padding:36px;\">' +
                  'Starting ' + key + ' module... Please keep this tab open.' +
                  '</div>';
              } catch (e) {}
            }
          });

          $(document).on('click', 'a[data-value=pitModule], a[data-value=vatModule]', function() {
            var id = $(this).attr('data-value') === 'pitModule' ? 'activatePITDetail' : 'activateVATDetail';
            var button = document.getElementById(id);
            if (button) button.click();
          });

          Shiny.addCustomMessageHandler('open-tax-module', function(data) {
            var tab = moduleWindows[data.key];
            if (tab && !tab.closed) {
              try {
                tab.location.replace(data.url);
                tab.focus();
                return;
              } catch (e) {}
            }
            // Fallback if a browser blocked the initial popup. The visible
            // clickable link in the portal notification always remains usable.
            var fallbackTab = window.open(data.url, '_blank');
            if (fallbackTab) moduleWindows[data.key] = fallbackTab;
          });

          Shiny.addCustomMessageHandler('tax-module-failed', function(data) {
            var tab = moduleWindows[data.key];
            if (tab && !tab.closed) {
              try {
                tab.document.body.innerHTML =
                  '<div style=\"font:18px Arial,sans-serif;padding:36px;\">' +
                  'The ' + data.key + ' module could not start.' +
                  '</div>';
                var details = tab.document.createElement('pre');
                details.style.cssText = 'white-space:pre-wrap;font:13px monospace;' +
                                        'margin:14px 36px;max-height:75vh;overflow:auto';
                details.textContent = data.details ||
                  'Check the error notification in the Toolkit portal.';
                tab.document.body.appendChild(details);
              } catch (e) {}
            }
          });
        });
      ")),
      tags$style(
        HTML("
          body,
          .content-wrapper,
          .right-side {
            font-family: 'Segoe UI', Arial, sans-serif;
            background-color: #f4f7fb !important;
          }

          .content-wrapper,
          .right-side,
          .content {
            background-color: #f4f7fb !important;
          }

          .skin-blue .main-header .logo {
            background-color: #1f4e79 !important;
            font-weight: 600;
            font-size: 18px;
          }

          .skin-blue .main-header .navbar {
            background-color: #2f6c99 !important;
          }

          .skin-blue .main-sidebar {
            background-color: #1e2d3b !important;
          }

          .skin-blue .sidebar-menu > li > a {
            color: #dce6ef !important;
          }

          .skin-blue .sidebar-menu > li.active > a,
          .skin-blue .sidebar-menu > li:hover > a {
            border-left-color: #3c8dbc !important;
            background: #243849 !important;
          }

          .skin-blue .treeview-menu > li > a {
            color: #c7d4df !important;
          }

          .skin-blue .treeview-menu > li.active > a,
          .skin-blue .treeview-menu > li > a:hover {
            color: #ffffff !important;
            background: #2f4154 !important;
          }

          .content {
            padding: 18px;
          }

          .box {
            border-radius: 10px;
            border-top: 3px solid #3c8dbc;
            box-shadow: 0 2px 8px rgba(0,0,0,0.08);
            background-color: #ffffff !important;
          }

          .box-header.with-border,
          .box-body {
            background-color: #ffffff !important;
          }

          .box-header.with-border {
            border-bottom: 1px solid #d9e2ec;
          }

          .header-flex {
            display: flex;
            align-items: center;
            gap: 12px;
          }

          .header-title {
            font-size: 22px;
            font-weight: 600;
            white-space: nowrap;
          }

          .btn {
            border-radius: 6px !important;
          }

          .btn-primary {
            background-color: #2f6c99 !important;
            border-color: #2f6c99 !important;
          }

          .btn-primary:hover {
            background-color: #1f4e79 !important;
            border-color: #1f4e79 !important;
          }

          .page-title {
            font-size: 26px;
            font-weight: 700;
            color: #1f2d3d;
            margin-top: 0;
            margin-bottom: 10px;
          }

          .section-title {
            font-size: 20px;
            font-weight: 700;
            color: #1f2d3d;
            margin-top: 0;
            margin-bottom: 12px;
          }

          .lead-text {
            font-size: 15px;
            line-height: 1.65;
            color: #34495e;
          }

          .subtle-note {
            color: #6c7a89;
            font-size: 13px;
          }

          .data-notice {
            background: #e8f2fb;
            border-left: 5px solid #2f6c99;
            border-radius: 10px;
            padding: 16px 18px;
            margin-bottom: 18px;
            box-shadow: 0 2px 8px rgba(0,0,0,0.06);
          }

          .data-notice h4 {
            margin-top: 0;
            color: #1f4e79;
            font-weight: 700;
          }

          .data-notice p {
            margin-bottom: 0;
            color: #34495e;
            line-height: 1.6;
          }

          .module-grid {
            display: grid;
            grid-template-columns: repeat(auto-fit, minmax(280px, 1fr));
            gap: 18px;
            margin-top: 12px;
          }

          .module-card {
            background: #ffffff;
            border-radius: 12px;
            padding: 20px;
            min-height: 250px;
            box-shadow: 0 2px 10px rgba(0,0,0,0.08);
            border-top: 4px solid #3c8dbc;
            display: flex;
            flex-direction: column;
            justify-content: space-between;
          }

          .module-card-header {
            display: flex;
            align-items: center;
            gap: 12px;
            margin-bottom: 10px;
          }

          .module-card-header h3 {
            margin: 0;
            font-size: 20px;
            font-weight: 700;
            color: #1f2d3d;
          }

          .module-icon {
            width: 42px;
            height: 42px;
            border-radius: 10px;
            display: inline-flex;
            align-items: center;
            justify-content: center;
            color: #ffffff;
            font-size: 18px;
            box-shadow: 0 2px 6px rgba(0,0,0,0.12);
          }

          .module-card-text {
            color: #435466;
            line-height: 1.62;
            font-size: 14px;
            margin-bottom: 16px;
          }

          .module-card-footer {
            text-align: right;
          }

          .module-open-btn {
            min-width: 150px;
          }

          .module-detail-box {
            background: #ffffff;
            border-radius: 12px;
            padding: 20px;
            box-shadow: 0 2px 10px rgba(0,0,0,0.08);
            border-top: 4px solid #2f6c99;
            margin-bottom: 18px;
          }

          .module-detail-box p {
            color: #34495e;
            line-height: 1.65;
            font-size: 15px;
          }

          .feature-list {
            margin-top: 12px;
            padding-left: 20px;
            color: #34495e;
            line-height: 1.7;
          }

          .footer-note {
            color: #6c7a89;
            font-size: 13px;
            margin-top: 10px;
          }
        ")
      )
    ),
    
    tabItems(
      tabItem(
        tabName = "aboutModel",
        fluidRow(
          column(
            width = 12,
            data_notice,
            tags$div(
              class = "module-detail-box",
              tags$h2(
                class = "page-title",
                "About the Moldova Tax Model "
              ),
              tags$p(
                class = "lead-text",
                "The Moldova Tax Model  is an integrated platform for tax policy analysis. ",
                "It brings together two Shiny modules in one portal: Personal Income Tax (PIT) and Value Added Tax (VAT)."
              ),
              tags$p(
                class = "lead-text",
                "The toolkit is designed to help organize Moldova Tax Models, policy parameters, simulations, and results in a consistent interface. ",
                "Each module allows users to review policy parameters, define reform scenarios, run simulations, and examine fiscal outputs through tables and dashboards."
              ),
              tags$p(
                class = "lead-text",
                "The platform supports model workflows where input datasets, assumptions, and policy rules are prepared for each tax area. ",
                "Outputs are intended to support analysis, review, and policy discussion."
              )
            ),
            tags$div(
              class = "module-grid",
              module_card(
                "PIT Module",
                "chart-pie",
                "Simulates personal income tax reforms using taxpayer-level model input data. It applies PIT rates, brackets, deductions, and exemptions to estimate revenue and distributional effects.",
                "activatePIT",
                "#2f6c99"
              ),
              module_card(
                "VAT Module",
                "shopping-cart",
                "Simulates VAT policy changes using supply-use, household, and policy input data. It estimates revenue impact, VAT gap metrics, tax expenditures, and distributional indicators.",
                "activateVAT",
                "#e9a03b"
              )
            )
          )
        )
      ),
      
      tabItem(
        tabName = "pitModule",
        fluidRow(
          column(
            width = 12,
            data_notice,
            tags$div(
              class = "module-detail-box",
              tags$h2(
                class = "page-title",
                "PIT Module"
              ),
              tags$p(
                "The PIT Module provides simulation and analysis for personal income tax policy. ",
                "It uses taxpayer-level model input data to apply PIT rates, brackets, deductions, and exemptions. ",
                "The module is designed to compare baseline and reform scenarios and to estimate the fiscal and distributional effects of policy changes."
              ),
              tags$p(
                "Because the module works at the micro level, it can reflect variation in income sources, household characteristics, employment status, deductions, exemptions, and effective tax rates. ",
                "This makes it useful for analyzing both aggregate revenue effects and distributional outcomes across taxpayer groups."
              ),
              tags$ul(
                class = "feature-list",
                tags$li("Policy simulations for PIT rates, brackets, deductions, and exemptions."),
                tags$li("Revenue impact tables and dashboard visualizations."),
                tags$li("Distributional analysis across taxpayer groups.")
              ),
              tags$p(
                class = "footer-note",
                "Data note: results depend on the input data, parameters, and assumptions loaded for the PIT module."
              ),
              tags$div(
                style = "text-align:right;",
                actionButton(
                  "activatePITDetail",
                  "Open PIT Module",
                  icon = icon("play"),
                  class = "btn-primary"
                )
              )
            )
          )
        )
      ),
      
      tabItem(
        tabName = "vatModule",
        fluidRow(
          column(
            width = 12,
            data_notice,
            tags$div(
              class = "module-detail-box",
              tags$h2(
                class = "page-title",
                "VAT Module"
              ),
              tags$p(
                "The VAT Module provides simulation and analysis for value added tax policy. ",
                "It uses product-level, sector-level, household, and policy input data to combine VAT rates, exemptions, preferential treatment, and consumption information in a VAT simulation model."
              ),
              tags$p(
                "The module estimates VAT revenue impacts, tax expenditures, VAT-gap indicators, sectoral breakdowns, and distributional effects on households. ",
                "It compares baseline VAT outcomes with the results of simulated policy changes."
              ),
              tags$ul(
                class = "feature-list",
                tags$li("VAT policy parameters for products and sectors."),
                tags$li("Revenue impact and tax expenditure tables."),
                tags$li("Dashboards for fiscal impact, sectoral results, VAT gap metrics, and household distributional effects.")
              ),
              tags$p(
                class = "footer-note",
                "Data note: results depend on the input data, parameters, and assumptions loaded for the VAT module."
              ),
              tags$div(
                style = "text-align:right;",
                actionButton(
                  "activateVATDetail",
                  "Open VAT Module",
                  icon = icon("play"),
                  class = "btn-primary"
                )
              )
            )
          )
        )
      )
    )
  )
)

# ============================================================
# 5. SERVER
# ============================================================

server <- function(input, output, session) {
  
  output$headerImage <- renderUI({
    img_candidates <- c(file.path(launcher_dir, "img", "WB_pic.png"),
                        file.path(dirname(launcher_dir), "img", "WB_pic.png"))
    img_found <- img_candidates[file.exists(img_candidates)]
    if (length(img_found)) {
      img_path <- img_found[[1L]]
      img_data <- base64enc::dataURI(file = img_path, mime = "image/png")
      tags$img(src = img_data, height = "34px", style = "margin-left: 8px;")
    } else {
      tags$span("")
    }
  })
  
  pending <- reactiveVal(list())
  
  open_in_client_browser <- function(key) {
    port <- module_ports[[key]]
    if (is.null(port) || !module_is_alive(key)) return(invisible(FALSE))
    url <- sprintf("http://127.0.0.1:%d", port)
    # The link is also displayed as a fallback for blocked client navigation.
    showNotification(
      tags$span("Module ready: ", tags$a(href = url, target = "_blank",
                                         "open in a new tab")),
      type = "message", duration = 20
    )
    session$sendCustomMessage("open-tax-module", list(key = key, url = url))
  }
  
  request_module <- function(key) {
    cfg <- module_config[[key]]
    script_path <- resolve_module_script(key)
    
    if (is.null(script_path)) {
      showNotification(
        paste0(cfg$title, " cannot start: ", cfg$script,
               " was not found beside the launcher. Put both files in: ",
               launcher_dir),
        type = "error", duration = NULL
      )
      session$sendCustomMessage("tax-module-failed", list(key = key, details = paste("Missing file:", file.path(launcher_dir, cfg$script))))
      return(invisible(FALSE))
    }
    
    # Reuse a module only if its own tracked child is still running.
    started_new <- FALSE
    if (module_is_alive(key)) {
      port <- module_ports[[key]]
      if (!is.null(port) && port_is_open(port)) {
        open_in_client_browser(key)
        return(invisible(TRUE))
      }
    } else {
      # An occupied preferred port may belong to an earlier portal or another app.
      # Start this module on a free port instead of opening or killing that app.
      stop_module_process(key)
      launched <- tryCatch(start_module_process(key, script_path),
                           error = function(e) {
                             showNotification(
                               paste(cfg$title, "launch failed:", conditionMessage(e)),
                               type = "error", duration = NULL
                             )
                             session$sendCustomMessage("tax-module-failed", list(key = key, details = conditionMessage(e)))
                             FALSE
                           })
      if (!isTRUE(launched)) return(invisible(FALSE))
      started_new <- TRUE
    }
    
    jobs <- pending()
    if (started_new || is.null(jobs[[key]])) jobs[[key]] <- Sys.time()
    pending(jobs)
    showNotification(
      paste(cfg$title, "is starting; the page will open when it is ready."),
      type = "message", duration = 6
    )
    invisible(TRUE)
  }
  
  # Check every half second without blocking the Shiny portal.
  observe({
    jobs <- pending()
    if (!length(jobs)) return()
    invalidateLater(500, session)
    for (key in names(jobs)) {
      
      cfg <- module_config[[key]]
      port <- module_ports[[key]]
      is_running <- module_is_alive(key)
      elapsed <- as.numeric(difftime(Sys.time(), jobs[[key]], units = "secs"))
      
      if (is_running && !is.null(port) && port_is_open(port)) {
        jobs[[key]] <- NULL
        pending(jobs)
        open_in_client_browser(key)
        next
      }
      
      if (!is_running || elapsed > 180) {
        stop_module_process(key)
        showNotification(
          tags$div(
            tags$b(paste(cfg$title, "could not start.")),
            tags$p("The module was launched from: ", launcher_dir),
            tags$p("Check the filename/path in the error log. Relative data paths are resolved from this folder."),
            tags$pre(log_tail(key), style = "white-space: pre-wrap; font-size: 11px;"),
            tags$small(paste("Error log:", log_path(key, "stderr"))),
            tags$div(tags$small(paste("Output log:", log_path(key, "stdout"))))
          ),
          type = "error", duration = NULL
        )
        jobs[[key]] <- NULL
        pending(jobs)
        session$sendCustomMessage("tax-module-failed",
                                  list(key = key, details = log_tail(key)))
      }
    }
  })
  
  observeEvent(input$activatePITIcon, request_module("PIT"))
  observeEvent(input$activateVATIcon, request_module("VAT"))
  observeEvent(input$activatePIT,           request_module("PIT"))
  observeEvent(input$activatePITDetail,     request_module("PIT"))
  observeEvent(input$activateVAT,           request_module("VAT"))
  observeEvent(input$activateVATDetail,     request_module("VAT"))
}

shinyApp(
  ui = ui,
  server = server,
  onStart = function() {
    # Clean up portal-owned children when the portal application stops.
    shiny::onStop(function() {
      for (key in names(module_config)) stop_module_process(key)
    })
  }
)
