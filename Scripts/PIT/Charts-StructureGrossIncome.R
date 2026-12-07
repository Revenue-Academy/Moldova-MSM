# Charts-StructureGrossIncome.R ----
# Step1 HELPERS ----

# Remove business income and business PIT rows from chart inputs.
remove_business_income_rows <- function(x) {
  if (is.null(x)) {
    return(x)
  }
  
  x <- as.data.frame(x)
  
  if (!"income_type" %in% names(x)) {
    return(x)
  }
  
  income_type_clean <- tolower(trimws(as.character(x$income_type)))
  
  business_labels <- income_type_clean %in% c(
    "business",
    "business income",
    "business_inc",
    "business gross income",
    "business pit",
    "bus",
    "bus_gross_income",
    "bus_gross_income_bu",
    "bus_gross_income_sim",
    "business_pit_bu",
    "business_pit_sim"
  )
  
  business_contains <- grepl(
    pattern = "business",
    x = income_type_clean,
    fixed = TRUE
  )
  
  x[!(business_labels | business_contains), , drop = FALSE]
}

# Order income types by total value (base R; no dplyr verbs).
order_income_types_by_total <- function(x) {
  if (is.null(x) || nrow(x) == 0 || !all(c("income_type", "value") %in% names(x))) {
    return(character(0))
  }
  totals <- tapply(as.numeric(x$value), as.character(x$income_type), sum, na.rm = TRUE)
  names(sort(totals, decreasing = TRUE))
}

# Fixed colors by income category, independent of order or chart type.
# Original Plotly classic palette: blue (#1f77b4), orange (#ff7f0e).
make_income_type_colors <- function(income_types) {
  labels <- as.character(income_types)
  keys <- tolower(trimws(labels))
  keys <- gsub("[ -]+", "_", keys)
  
  is_wage <- grepl("^(wage|salary|salaries|employment|sal($|_))", keys)
  is_investment <- grepl("^(inv|capital)", keys)
  
  result <- rep(NA_character_, length(keys))
  result[is_wage] <- "#1f77b4"
  result[is_investment] <- "#ff7f0e"
  
  # Keep unexpected categories distinguishable without reusing the two main colors.
  other_colors <- c("#2ca02c", "#d62728", "#9467bd", "#8c564b",
                    "#e377c2", "#7f7f7f", "#bcbd22", "#17becf")
  other_keys <- sort(unique(keys[is.na(result)]))
  if (length(other_keys)) {
    result[is.na(result)] <- rep(other_colors, length.out = length(other_keys))[
      match(keys[is.na(result)], other_keys)
    ]
  }
  unname(result)
}

# Ordered decile labels taken from the input, one entry per decile.
get_decile_levels <- function(x) {
  if (is.null(x) || nrow(x) == 0 || !"decile_group" %in% names(x)) {
    return(character(0))
  }
  if (is.factor(x$decile_group)) {
    lv <- levels(x$decile_group)
    lv <- lv[lv %in% as.character(x$decile_group)]
    return(lv)
  }
  unique(as.character(x$decile_group))
}

# Step2 DASHBOARD FUNCTION ----

Structure_GrossIncome_Charts <- function(
    structure_gross_inc,
    structure_pit,
    long_df,
    SimulationYear,
    long_df_pit = NULL
) {
  
  # Gross income inputs: business income removed.
  structure_gross_inc <- remove_business_income_rows(structure_gross_inc)
  long_df             <- remove_business_income_rows(long_df)
  
  # Resolve PIT decile input before applying the same filter.
  if (is.null(long_df_pit)) {
    if (exists("long_df_pit", envir = .GlobalEnv)) {
      long_df_pit <- get("long_df_pit", envir = .GlobalEnv)
    } else {
      long_df_pit <- long_df[0, , drop = FALSE]
    }
  }
  
  structure_pit <- remove_business_income_rows(structure_pit)
  long_df_pit   <- remove_business_income_rows(long_df_pit)
  
  # Step2.1 CHART PIT STRUCTURE ----
  
  structure_pit_inc_pie_plt <- plotly::plot_ly(
    structure_pit,
    labels = ~income_type,
    values = ~value,
    type = "pie",
    marker = list(colors = make_income_type_colors(structure_pit$income_type)),
    hole = 0.6,
    textinfo = "label+percent",
    insidetextorientation = "radial"
  ) %>%
    plotly::layout(
      title = paste("Structure of PIT by categories", SimulationYear),
      showlegend = TRUE,
      legend = list(
        orientation = "v",
        x = 1.05,
        y = 0.5,
        xanchor = "left",
        yanchor = "middle",
        font = list(size = 10)
      ),
      startangle = 90,
      margin = list(l = 20, r = 20, t = 50, b = 50),
      annotations = list(
        list(
          x = 1.0,
          y = 0.0,
          text = "Source: WB staff estimation",
          showarrow = FALSE,
          xref = "paper",
          yref = "paper",
          xanchor = "center",
          yanchor = "top",
          font = list(size = 12)
        )
      )
    ) %>%
    plotly::config(displayModeBar = FALSE)
  
  # Step2.2 CHART PIT BY DECILE AND TYPE OF INCOME ----
  
  order_levels_pit <- order_income_types_by_total(long_df_pit)
  decile_levels_pit <- get_decile_levels(long_df_pit)
  
  long_df_pit_plot <- as.data.frame(long_df_pit)
  long_df_pit_plot$income_type <- factor(
    as.character(long_df_pit_plot$income_type),
    levels = order_levels_pit
  )
  long_df_pit_plot <- long_df_pit_plot[order(long_df_pit_plot$income_type), , drop = FALSE]
  
  color_mapping_pit <- make_income_type_colors(order_levels_pit)
  
  gross_pit_dec_plt <- plotly::plot_ly(
    long_df_pit_plot,
    x = ~decile_group,
    y = ~value,
    color = ~income_type,
    colors = color_mapping_pit,
    type = "bar",
    barmode = "stack",
    textposition = "inside",
    insidetextfont = list(color = "white")
  ) %>%
    plotly::layout(
      title = paste("PIT by Decile Group and Type of Income ,", SimulationYear),
      xaxis = list(
        title = "",
        categoryorder = "array",
        categoryarray = decile_levels_pit,
        tickvals = decile_levels_pit,
        ticktext = decile_levels_pit
      ),
      yaxis = list(title = ""),
      barmode = "stack",
      annotations = list(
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
    ) %>%
    plotly::config(displayModeBar = FALSE)
  
  # Step2.3 CHART GROSS INCOME STRUCTURE ----
  
  structure_gross_inc_pie_plt <- plotly::plot_ly(
    structure_gross_inc,
    labels = ~income_type,
    values = ~value,
    type = "pie",
    marker = list(colors = make_income_type_colors(structure_gross_inc$income_type)),
    hole = 0.6,
    textinfo = "label+percent",
    insidetextorientation = "radial"
  ) %>%
    plotly::layout(
      title = paste("Structure of gross income by categories ,", SimulationYear),
      showlegend = TRUE,
      legend = list(
        orientation = "v",
        x = 1.05,
        y = 0.5,
        xanchor = "left",
        yanchor = "middle",
        font = list(size = 10)
      ),
      startangle = 90,
      margin = list(l = 20, r = 20, t = 50, b = 50),
      annotations = list(
        list(
          x = 1.0,
          y = 0.0,
          text = "Source: WB staff estimation",
          showarrow = FALSE,
          xref = "paper",
          yref = "paper",
          xanchor = "center",
          yanchor = "top",
          font = list(size = 12)
        )
      )
    ) %>%
    plotly::config(displayModeBar = FALSE)
  
  # Step2.4 CHART GROSS INCOME BY DECILE AND TYPE OF INCOME ----
  
  order_levels_income <- order_income_types_by_total(long_df)
  decile_levels_income <- get_decile_levels(long_df)
  
  long_df_plot <- as.data.frame(long_df)
  long_df_plot$income_type <- factor(
    as.character(long_df_plot$income_type),
    levels = order_levels_income
  )
  long_df_plot <- long_df_plot[order(long_df_plot$income_type), , drop = FALSE]
  
  color_mapping_income <- make_income_type_colors(order_levels_income)
  
  gross_inc_dec_plt <- plotly::plot_ly(
    long_df_plot,
    x = ~decile_group,
    y = ~value,
    color = ~income_type,
    colors = color_mapping_income,
    type = "bar",
    barmode = "stack",
    textposition = "inside",
    insidetextfont = list(color = "white")
  ) %>%
    plotly::layout(
      title = paste("Gross Income by Decile Group and Type of Income ,", SimulationYear),
      xaxis = list(
        title = "",
        categoryorder = "array",
        categoryarray = decile_levels_income,
        tickvals = decile_levels_income,
        ticktext = decile_levels_income
      ),
      yaxis = list(title = ""),
      barmode = "stack",
      annotations = list(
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
    ) %>%
    plotly::config(displayModeBar = FALSE)
  
  # Step2.5 RETURN CHARTS ----
  
  list(
    structure_gross_inc_pie_plt = structure_gross_inc_pie_plt,
    gross_inc_dec_plt = gross_inc_dec_plt,
    structure_pit_inc_pie_plt = structure_pit_inc_pie_plt,
    gross_pit_dec_plt = gross_pit_dec_plt
  )
}
