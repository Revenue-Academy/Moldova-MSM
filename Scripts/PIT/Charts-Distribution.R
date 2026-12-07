# Charts-Distribution.R ----

suppressPackageStartupMessages({
  library(plotly)
  library(data.table)
})

# Step1 HELPERS ----

to_numeric_safe_pit_chart <- function(x) {
  if (is.numeric(x)) {
    return(as.numeric(x))
  }
  if (is.factor(x)) {
    x <- as.character(x)
  }
  if (is.logical(x)) {
    return(as.numeric(x))
  }
  if (inherits(x, "integer64")) {
    return(as.numeric(x))
  }
  x <- as.character(x)
  x <- trimws(x)
  x <- gsub("%", "", x, fixed = TRUE)
  x <- gsub(",", "", x, fixed = TRUE)
  x <- gsub(" ", "", x, fixed = TRUE)
  suppressWarnings(as.numeric(x))
}

empty_plotly_message <- function(title, message) {
  plotly::plot_ly() %>%
    plotly::layout(
      title = title,
      xaxis = list(visible = FALSE),
      yaxis = list(visible = FALSE),
      annotations = list(
        list(
          text = message,
          x = 0.5,
          y = 0.5,
          xref = "paper",
          yref = "paper",
          showarrow = FALSE,
          font = list(size = 14)
        )
      )
    ) %>%
    plotly::config(displayModeBar = FALSE)
}

get_first_existing_col <- function(dt, candidates) {
  candidates <- candidates[candidates %in% names(dt)]
  if (length(candidates) == 0L) {
    return(NULL)
  }
  candidates[1L]
}

ensure_chart_col <- function(dt, new_col, mil_candidates, lcu_candidates = character()) {
  dt <- data.table::as.data.table(dt)
  
  if (new_col %in% names(dt)) {
    dt[, (new_col) := to_numeric_safe_pit_chart(get(new_col))]
    return(dt[])
  }
  
  mil_col <- get_first_existing_col(dt, mil_candidates)
  if (!is.null(mil_col)) {
    dt[, (new_col) := to_numeric_safe_pit_chart(get(mil_col))]
    return(dt[])
  }
  
  lcu_col <- get_first_existing_col(dt, lcu_candidates)
  if (!is.null(lcu_col)) {
    dt[, (new_col) := to_numeric_safe_pit_chart(get(lcu_col)) / 1e6]
    return(dt[])
  }
  
  dt[, (new_col) := NA_real_]
  dt[]
}

# Step2 DATA PREPARATION ----

prepare_sector_chart_data <- function(pit_nace_sector_table_final, simulation_year) {
  dt <- data.table::as.data.table(data.table::copy(pit_nace_sector_table_final))
  
  if (nrow(dt) == 0L) {
    return(dt)
  }
  
  if (!"year" %in% names(dt)) {
    dt[, year := as.integer(simulation_year)]
  }
  
  if (!"nace_2" %in% names(dt)) {
    dt[, nace_2 := "Unknown"]
  }
  
  dt[, year := as.integer(to_numeric_safe_pit_chart(year))]
  dt[, nace_2 := trimws(as.character(nace_2))]
  dt[is.na(nace_2) | !nzchar(nace_2), nace_2 := "Unknown"]
  
  dt <- dt[year == as.integer(simulation_year)]
  
  dt <- ensure_chart_col(
    dt,
    "pitax_bu_mil",
    mil_candidates = c("pitax_bu_mil", "pit_bu_mil", "pit_bu_lcu_mil"),
    lcu_candidates = c("pitax_bu_lcu", "pit_bu_lcu")
  )
  
  dt <- ensure_chart_col(
    dt,
    "pitax_sim_mil",
    mil_candidates = c("pitax_sim_mil", "pit_sim_mil", "pit_sim_lcu_mil"),
    lcu_candidates = c("pitax_sim_lcu", "pit_sim_lcu")
  )
  
  dt[, chart_total := data.table::fifelse(is.na(pitax_bu_mil), 0, pitax_bu_mil) + data.table::fifelse(is.na(pitax_sim_mil), 0, pitax_sim_mil)]
  data.table::setorder(dt, -chart_total, nace_2)
  dt[]
}

prepare_income_type_chart_data <- function(pit_income_type_year_table_final, simulation_year) {
  dt <- data.table::as.data.table(data.table::copy(pit_income_type_year_table_final))
  
  if (nrow(dt) == 0L) {
    return(dt)
  }
  
  if (!"year" %in% names(dt)) {
    dt[, year := as.integer(simulation_year)]
  }
  
  if (!"codsur_cdc" %in% names(dt)) {
    dt[, codsur_cdc := "Unknown"]
  }
  
  dt[, year := as.integer(to_numeric_safe_pit_chart(year))]
  dt[, codsur_cdc := trimws(as.character(codsur_cdc))]
  dt[is.na(codsur_cdc) | !nzchar(codsur_cdc), codsur_cdc := "Unknown"]
  
  dt <- dt[year == as.integer(simulation_year)]
  
  dt <- ensure_chart_col(
    dt,
    "pitax_bu_mil",
    mil_candidates = c("pitax_bu_mil", "bu_pit_mil", "bu_pit_lcu_mil", "pit_bu_mil"),
    lcu_candidates = c("pitax_bu_lcu", "bu_pit_lcu", "pit_bu_lcu")
  )
  
  dt <- ensure_chart_col(
    dt,
    "pitax_sim_mil",
    mil_candidates = c("pitax_sim_mil", "sim_pit_mil", "sim_pit_lcu_mil", "pit_sim_mil"),
    lcu_candidates = c("pitax_sim_lcu", "sim_pit_lcu", "pit_sim_lcu")
  )
  
  dt[, chart_total := data.table::fifelse(is.na(pitax_bu_mil), 0, pitax_bu_mil) + data.table::fifelse(is.na(pitax_sim_mil), 0, pitax_sim_mil)]
  data.table::setorder(dt, -chart_total, codsur_cdc)
  dt[]
}

# Step3 DASHBOARD FUNCTION ----

Distribution_Charts <- function(
    merged_PIT_BU_SIM,
    pit_centile_distribution_bu_sim,
    pit_decile_distribution_bu_sim_raw,
    pit_result_bins_bu_sub,
    pit_result_bins_sim_sub,
    pit_income_type_year_table_final = NULL,
    pit_nace_sector_table_final = NULL,
    simulation_year,
    pit_summary_df = NULL
) {
  
  simulation_year <- as.integer(simulation_year)
  
  custom_colors <- c("#1f77b4", "#ff7f0e")
  
  # Step3.1 CHART 1 CENTILE GROUPS ETR ----
  
  dist_centile_groups_plt <- plotly::plot_ly(
    pit_centile_distribution_bu_sim,
    x = ~centile_group,
    y = ~I(etr_bu_chart * 100),
    name = "Business as usual",
    type = "scatter",
    mode = "lines",
    line = list(width = 4, dash = "solid")
  ) %>%
    plotly::add_trace(
      y = ~I(etr_sim_chart * 100),
      name = "Simulation",
      line = list(width = 4, dash = "dash")
    ) %>%
    plotly::layout(
      title = paste("Effective Tax Rate by Percentile Groups (IALS21 microsimulation),", simulation_year),
      xaxis = list(title = "Percentile"),
      yaxis = list(
        title = "Percent",
        ticksuffix = "%"
      ),
      annotations = list(
        list(
          x = -0.02,
          y = -0.1,
          text = "Source: WB staff estimation",
          showarrow = FALSE,
          xref = "paper",
          yref = "paper",
          align = "left"
        ),
        list(
          x = -0.02,
          y = -0.18,
          text = "Note: IALS21 withholding data only. Percentiles ranked on base-year IALS21 gross income.",
          showarrow = FALSE,
          xref = "paper",
          yref = "paper",
          align = "left",
          font = list(size = 10)
        )
      )
    ) %>%
    plotly::config(displayModeBar = FALSE)
  
  # Step3.2 CHART 2 DECILE GROUPS WITH CHECK LINE ----
  
  recon_note <- NULL
  if (!is.null(pit_summary_df)) {
    summary_dt <- as.data.frame(pit_summary_df)
    if (all(c("year", "Simulation (LCU Mil)") %in% names(summary_dt))) {
      summary_years    <- to_numeric_safe_pit_chart(summary_dt[["year"]])
      sim_summary_vals <- to_numeric_safe_pit_chart(summary_dt[["Simulation (LCU Mil)"]])[summary_years == simulation_year]
      sim_summary_vals <- sim_summary_vals[!is.na(sim_summary_vals)]
      sim_summary      <- if (length(sim_summary_vals) > 0L) sim_summary_vals[1L] else NA_real_
      sim_decile       <- sum(pit_decile_distribution_bu_sim_raw$sum_calc_pitax_sim, na.rm = TRUE) / 1e6
      
      if (!is.na(sim_summary)) {
        recon_note <- sprintf(
          paste0(
            "Check: summary SIM total %.1f; microsimulation decile total %.1f; ",
            "difference %.1f LCU Mil (summary is scaled to IALS21 actual withheld; deciles are unscaled)."
          ),
          sim_summary, sim_decile, sim_summary - sim_decile
        )
      }
    }
  }
  
  decile_annotations <- list(
    list(
      x = -0.02,
      y = -0.1,
      text = "Source: WB staff estimation",
      showarrow = FALSE,
      xref = "paper",
      yref = "paper",
      align = "left"
    )
  )
  if (!is.null(recon_note)) {
    decile_annotations <- c(
      decile_annotations,
      list(
        list(
          x = -0.02,
          y = -0.18,
          text = recon_note,
          showarrow = FALSE,
          xref = "paper",
          yref = "paper",
          align = "left",
          font = list(size = 10)
        )
      )
    )
  }
  
  dist_decile_groups_plt <- plotly::plot_ly(
    pit_decile_distribution_bu_sim_raw,
    x = ~decile_group,
    y = ~I(sum_calc_pitax_bu / 1e6),
    name = "Business as usual",
    marker = list(color = custom_colors[1]),
    hoverinfo = "text+y",
    type = "bar",
    barmode = "group"
  ) %>%
    plotly::add_trace(
      y = ~I(sum_calc_pitax_sim / 1e6),
      name = "Simulation",
      marker = list(color = custom_colors[2]),
      hoverinfo = "text+y"
    ) %>%
    plotly::layout(
      title = paste("Tax Revenue by Decile Groups in LCU Mil (IALS21 microsimulation),", simulation_year),
      xaxis = list(
        title = "Decile",
        tickmode = "linear"
      ),
      yaxis = list(title = "LCU Mil"),
      annotations = decile_annotations
    ) %>%
    plotly::config(displayModeBar = FALSE)
  
  # Step3.3 CHART 3 PIT REVENUES BY NACE SECTION ----
  
  if (is.null(pit_nace_sector_table_final)) {
    pit_nace_sector_table_final <- data.table::data.table()
  }
  
  sector_chart_dt <- prepare_sector_chart_data(
    pit_nace_sector_table_final,
    simulation_year
  )
  
  # Aggregate by section (A, B, C ...) instead of individual nace_2 codes
  if (nrow(sector_chart_dt) > 0L &&
      "section" %in% names(sector_chart_dt) &&
      "description" %in% names(sector_chart_dt)) {
    
    sector_chart_dt <- sector_chart_dt[
      !is.na(section) & nzchar(section),
      .(
        pitax_bu_mil  = sum(pitax_bu_mil,  na.rm = TRUE),
        pitax_sim_mil = sum(pitax_sim_mil, na.rm = TRUE),
        description   = description[1L]
      ),
      by = .(section)
    ]
    
    # Flag section K generically (no hard-coded counts)
    sector_chart_dt[
      section == "K",
      description := "Financial and insurance activities (may include unknown employer sector coded as NACE 64 in IALS21)"
    ]
    
    data.table::setorder(sector_chart_dt, section)
  }
  
  if (nrow(sector_chart_dt) == 0L ||
      all(is.na(sector_chart_dt$pitax_bu_mil)) ||
      all(is.na(sector_chart_dt$pitax_sim_mil))) {
    PIT_RevenuesTotal_plt <- empty_plotly_message(
      title   = paste("PIT Revenues by NACE Section,", simulation_year),
      message = "NACE sector BU/SIM revenue data is not available."
    )
  } else {
    
    sector_annotations <- list(
      list(
        x         = 0,
        y         = 0,
        xanchor   = "left",
        yanchor   = "top",
        yshift    = -65,
        text      = "Source: WB staff estimation",
        showarrow = FALSE,
        xref      = "paper",
        yref      = "paper",
        align     = "left",
        font      = list(size = 11)
      )
    )
    
    PIT_RevenuesTotal_plt <- plotly::plot_ly(
      sector_chart_dt,
      x    = ~section,
      y    = ~pitax_bu_mil,
      name = "Business as usual",
      type = "bar",
      marker = list(color = custom_colors[1]),
      customdata = ~description,
      hovertemplate = paste(
        "<b>Section %{x}</b><br>",
        "%{customdata}<br>",
        "Business as usual PIT: %{y:.2f} LCU Mil",
        "<extra></extra>"
      )
    ) %>%
      plotly::add_trace(
        y          = ~pitax_sim_mil,
        name       = "Simulation",
        marker     = list(color = custom_colors[2]),
        customdata = ~description,
        hovertemplate = paste(
          "<b>Section %{x}</b><br>",
          "%{customdata}<br>",
          "Simulation PIT: %{y:.2f} LCU Mil",
          "<extra></extra>"
        )
      ) %>%
      plotly::layout(
        title = paste("PIT Revenues by NACE Section in LCU Mil,", simulation_year),
        xaxis = list(
          title         = list(text = "NACE section", standoff = 8),
          automargin    = TRUE,
          tickangle     = 0,
          categoryorder = "array",
          categoryarray = sector_chart_dt$section
        ),
        yaxis = list(
          title     = "LCU Mil",
          rangemode = "tozero"
        ),
        barmode = "group",
        margin  = list(b = 100, t = 50),
        annotations = sector_annotations
      ) %>%
      plotly::config(displayModeBar = FALSE)
  }
  
  
  # Step3.4 CHART 4 PIT REVENUES BY INCOME TYPE ----
  
  if (is.null(pit_income_type_year_table_final)) {
    pit_income_type_year_table_final <- data.table::data.table()
  }
  
  income_chart_dt <- prepare_income_type_chart_data(
    pit_income_type_year_table_final,
    simulation_year
  )
  
  # Step3.4.1 REMOVE ZERO-VALUE INCOME TYPES ----
  # Keep an income type only if BU or SIM revenue is non-zero
  if (nrow(income_chart_dt) > 0L) {
    keep_income <- (!is.na(income_chart_dt$pitax_bu_mil)  & abs(income_chart_dt$pitax_bu_mil)  > 1e-9) |
      (!is.na(income_chart_dt$pitax_sim_mil) & abs(income_chart_dt$pitax_sim_mil) > 1e-9)
    income_chart_dt <- income_chart_dt[keep_income, ]
  }
  
  if (nrow(income_chart_dt) == 0L ||
      all(is.na(income_chart_dt$pitax_bu_mil)) ||
      all(is.na(income_chart_dt$pitax_sim_mil))) {
    pit_bins_sim_sub_plt <- empty_plotly_message(
      title = paste("PIT Revenues by Income Type,", simulation_year),
      message = "Income type BU/SIM revenue data is not available."
    )
  } else {
    pit_bins_sim_sub_plt <- plotly::plot_ly(
      income_chart_dt,
      x = ~codsur_cdc,
      y = ~pitax_bu_mil,
      name = "Business as usual",
      type = "bar",
      marker = list(color = custom_colors[1]),
      hovertemplate = paste(
        "Income type: %{x}<br>",
        "Business as usual PIT: %{y:.2f} LCU Mil",
        "<extra></extra>"
      )
    ) %>%
      plotly::add_trace(
        y = ~pitax_sim_mil,
        name = "Simulation",
        marker = list(color = custom_colors[2]),
        hovertemplate = paste(
          "Income type: %{x}<br>",
          "Simulation PIT: %{y:.2f} LCU Mil",
          "<extra></extra>"
        )
      ) %>%
      plotly::layout(
        title = paste("PIT Revenues by Income Type in LCU Mil,", simulation_year),
        xaxis = list(
          title = "Income type",
          tickangle = -45,
          categoryorder = "array",
          categoryarray = income_chart_dt$codsur_cdc
        ),
        yaxis = list(
          title = "LCU Mil",
          rangemode = "tozero"
        ),
        barmode = "group",
        margin = list(b = 100),
        annotations = list(
          list(
            x = -0.02,
            y = -0.2,
            text = "Source: WB staff estimation",
            showarrow = FALSE,
            xref = "paper",
            yref = "paper",
            align = "left"
          )
        )
      ) %>%
      plotly::config(displayModeBar = FALSE)
  }
  
  
  
  # Step3.5 RETURN ----
  list(
    dist_centile_groups_plt = dist_centile_groups_plt,
    dist_decile_groups_plt = dist_decile_groups_plt,
    PIT_RevenuesTotal_plt = PIT_RevenuesTotal_plt,
    pit_bins_sim_sub_plt = pit_bins_sim_sub_plt
  )
}
