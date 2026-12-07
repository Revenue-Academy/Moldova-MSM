options(encoding = "UTF-8")
options(scipen = 999)

try({
  if (.Platform$OS.type == "windows") {
    Sys.setlocale("LC_CTYPE", "English_United States.utf8")
  } else {
    Sys.setlocale("LC_CTYPE", "en_US.UTF-8")
  }
}, silent = TRUE)



path3_tmp <- file.path(path1, "Data", "PIT", "ProcessedData")



# Check/install only the packages used in this script
required_packages <- c("readr", "data.table", "dplyr", "tidyr")

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}


# I.IALS21 ----------------------------------------------------------------
      # 
      # # 1. Read IALS data ----
      # path2_tmp <- file.path(path1, "Data", "PIT", "Raw")
      # input_file <- file.path(path2_tmp, "IALS21_cod.txt")
      # 
      # if (!file.exists(input_file)) {
      #   stop("File not found: ", input_file)
      # }
      # 
      # IALS_21_merged_2025 <- readr::read_csv(input_file) |>
      #   data.table::as.data.table()
      # 
      # # 2. Preliminary cleaning ----
      # IALS_21_merged_2025 <- IALS_21_merged_2025 |>
      #   dplyr::filter(
      #     !is.na(tinsal_cds),
      #     trimws(as.character(tinsal_cds)) != "(null)",
      #     trimws(as.character(tinsal_cds)) != "0"
      #   )
      # 
      # table(IALS_21_merged_2025$tinsal_cds, useNA = "ifany")
      # 
      # # 3. Dominant activity by taxpayer ----
      # result <- IALS_21_merged_2025 |>
      #   dplyr::select(activity_cdc, tinsal_cds) |>
      #   dplyr::mutate(
      #     activity_cdc_2dig = substr(as.character(activity_cdc), 1, 2)
      #   ) |>
      #   dplyr::group_by(tinsal_cds, activity_cdc_2dig) |>
      #   dplyr::summarise(n = dplyr::n(), .groups = "drop") |>
      #   dplyr::group_by(tinsal_cds) |>
      #   dplyr::slice_max(order_by = n, n = 1, with_ties = FALSE) |>
      #   dplyr::ungroup() |>
      #   dplyr::group_by(activity_cdc_2dig) |>
      #   dplyr::summarise(
      #     unique_tinsal_cds = dplyr::n_distinct(tinsal_cds),
      #     .groups = "drop"
      #   ) |>
      #   dplyr::arrange(activity_cdc_2dig)
      # 
      # #utils::View(result)
      # 
      # # 4. Dominant activity and codsur by taxpayer ----
      # taxpayer_dominant <- IALS_21_merged_2025 |>
      #   dplyr::select(activity_cdc, tinsal_cds, codsur_cdc) |>
      #   dplyr::mutate(
      #     activity_cdc_2dig = substr(as.character(activity_cdc), 1, 2)
      #   ) |>
      #   dplyr::group_by(tinsal_cds, activity_cdc_2dig, codsur_cdc) |>
      #   dplyr::summarise(n = dplyr::n(), .groups = "drop") |>
      #   dplyr::group_by(tinsal_cds) |>
      #   dplyr::slice_max(order_by = n, n = 1, with_ties = FALSE) |>
      #   dplyr::ungroup()
      # 
      # total_per_nace <- taxpayer_dominant |>
      #   dplyr::group_by(activity_cdc_2dig) |>
      #   dplyr::summarise(
      #     unique_tinsal_cds = dplyr::n_distinct(tinsal_cds),
      #     .groups = "drop"
      #   )
      # 
      # codsur_counts <- taxpayer_dominant |>
      #   dplyr::group_by(activity_cdc_2dig, codsur_cdc) |>
      #   dplyr::summarise(
      #     n_codsur = dplyr::n_distinct(tinsal_cds),
      #     .groups = "drop"
      #   )
      # 
      # codsur_pct_wide <- codsur_counts |>
      #   dplyr::left_join(total_per_nace, by = "activity_cdc_2dig") |>
      #   dplyr::mutate(pct = round(n_codsur / unique_tinsal_cds * 100, 1)) |>
      #   dplyr::select(activity_cdc_2dig, codsur_cdc, pct) |>
      #   tidyr::pivot_wider(
      #     names_from = codsur_cdc,
      #     values_from = pct,
      #     values_fill = 0,
      #     names_prefix = "codsur_"
      #   )
      # 
      # result <- total_per_nace |>
      #   dplyr::left_join(codsur_pct_wide, by = "activity_cdc_2dig") |>
      #   dplyr::arrange(activity_cdc_2dig)
      # 
      # #utils::View(result)
      # 
      # # 5. Convert date column ----
      # IALS_21_merged_2025[, datprezent_dat := as.Date(
      #   gsub("\\[|\\]", "", datprezent_dat),
      #   format = "%Y/%m/%d"
      # )]
      # 
      # #utils::View(IALS_21_merged_2025)
      # 
      # # 6. Select analysis columns ----
      # IALS21_merged_cleaned <- IALS_21_merged_2025 |>
      #   dplyr::select(
      #     tinsal_cds, codsur_cdc, activity_cdc, location_cdc,
      #     sumven_cur, sumsc_p_cur, sumsc_m_cur, sumsc_sm_cur,
      #     sumsc_n_cur, sumsc_h_cur, sumsc_tot_cur,
      #     sumded1_cur, sumimp_cur, sumded2_cur
      #   ) |>
      #   dplyr::distinct()
      # 
      # summary(IALS21_merged_cleaned)
      # 
      # # 7. Check high effective tax rate records ----
      # IALS21_merged_cleaned_test <- IALS21_merged_cleaned |>
      #   dplyr::mutate(etr = round(sumimp_cur / sumven_cur, 2)) |>
      #   dplyr::filter(etr >= 0.18)
      # 
      # length(unique(IALS21_merged_cleaned_test$tinsal_cds))
      # 
      # # Convert to data.table for the data.table operations below
      # data.table::setDT(IALS21_merged_cleaned)
      # 
      # # 8. Remove negative values ----
      # metric_cols <- c(
      #   "sumven_cur", "sumsc_p_cur", "sumsc_m_cur", "sumsc_sm_cur",
      #   "sumsc_n_cur", "sumsc_h_cur", "sumsc_tot_cur",
      #   "sumded1_cur", "sumimp_cur", "sumded2_cur"
      # )
      # 
      # negative_rows <- rowSums(
      #   IALS21_merged_cleaned[, ..metric_cols] < 0,
      #   na.rm = TRUE
      # ) > 0
      # 
      # cat("Rows with at least one negative value:", sum(negative_rows), "\n")
      # 
      # IALS21_merged_cleaned <- IALS21_merged_cleaned[!negative_rows]
      # 
      # cat("Rows remaining:", nrow(IALS21_merged_cleaned), "\n")
      # 
      # # 9. Remove invalid IDs and non-positive gross income ----
      # IALS21_merged_cleaned <- IALS21_merged_cleaned[
      #   !is.na(tinsal_cds) & tinsal_cds != "#VALUE!"
      # ]
      # 
      # IALS21_merged_cleaned <- IALS21_merged_cleaned[sumven_cur >= 1]
      # 
      # cat(
      #   "Min sumven_cur:",
      #   min(IALS21_merged_cleaned$sumven_cur, na.rm = TRUE),
      #   "\n"
      # )
      # 
      # summary(IALS21_merged_cleaned$sumven_cur)
      # 
      # # 10. Aggregate by taxpayer and codsur ----
      # IALS21_merged_cleaned_groups <- IALS21_merged_cleaned |>
      #   dplyr::select(-activity_cdc, -location_cdc) |>
      #   dplyr::ungroup()
      # 
      # data.table::setDT(IALS21_merged_cleaned_groups)
      # 
      # IALS21_merged_cleaned_agg <- IALS21_merged_cleaned_groups[, .(
      #   sumven_cur    = sum(sumven_cur,    na.rm = TRUE),
      #   sumsc_p_cur   = sum(sumsc_p_cur,   na.rm = TRUE),
      #   sumsc_m_cur   = sum(sumsc_m_cur,   na.rm = TRUE),
      #   sumsc_sm_cur  = sum(sumsc_sm_cur,  na.rm = TRUE),
      #   sumsc_n_cur   = sum(sumsc_n_cur,   na.rm = TRUE),
      #   sumsc_h_cur   = sum(sumsc_h_cur,   na.rm = TRUE),
      #   sumsc_tot_cur = sum(sumsc_tot_cur, na.rm = TRUE),
      #   sumded1_cur   = sum(sumded1_cur,   na.rm = TRUE),
      #   sumimp_cur    = sum(sumimp_cur,    na.rm = TRUE),
      #   sumded2_cur   = sum(sumded2_cur,   na.rm = TRUE)
      # ), by = .(tinsal_cds, codsur_cdc)]
      # 
      # # 11. Percentiles and deciles ----
      # dict_per_dec <- IALS21_merged_cleaned_agg[, .(
      #   TOTAL_sumven_cur = sum(sumven_cur, na.rm = TRUE)
      # ), by = tinsal_cds]
      # 
      # dict_per_dec[, `:=`(
      #   percentile = dplyr::ntile(TOTAL_sumven_cur, 100),
      #   decile = dplyr::ntile(TOTAL_sumven_cur, 10)
      # )]
      # 
      # # 12. NACE code by taxpayer and codsur ----
      # IALS21_merged_cleaned_nace <- IALS21_merged_cleaned |>
      #   dplyr::select(tinsal_cds, codsur_cdc, activity_cdc, sumven_cur) |>
      #   dplyr::rename(nace_4 = activity_cdc) |>
      #   dplyr::ungroup()
      # 
      # data.table::setDT(IALS21_merged_cleaned_nace)
      # 
      # IALS21_merged_cleaned_nace[, nace_2 := substr(as.character(nace_4), 1, 2)]
      # 
      # dict_nace <- IALS21_merged_cleaned_nace[
      #   IALS21_merged_cleaned_nace[
      #     , .I[which.max(sumven_cur)],
      #     by = .(tinsal_cds, codsur_cdc)
      #   ]$V1
      # ][, .(tinsal_cds, codsur_cdc, nace_2)]
      # 
      # # 13. Location by taxpayer and codsur ----
      # IALS21_merged_cleaned_regions <- IALS21_merged_cleaned |>
      #   dplyr::select(tinsal_cds, codsur_cdc, location_cdc, sumven_cur) |>
      #   dplyr::ungroup()
      # 
      # data.table::setDT(IALS21_merged_cleaned_regions)
      # 
      # dict_location <- IALS21_merged_cleaned_regions[
      #   IALS21_merged_cleaned_regions[
      #     , .I[which.max(sumven_cur)],
      #     by = .(tinsal_cds, codsur_cdc)
      #   ]$V1
      # ][, .(tinsal_cds, codsur_cdc, location_cdc)]
      # 
      # # 14. Merge aggregate data with derived fields ----
      # IALS21_merged_cleaned_agg <- merge(
      #   IALS21_merged_cleaned_agg,
      #   dict_per_dec[, .(tinsal_cds, percentile, decile)],
      #   by = "tinsal_cds",
      #   all.x = TRUE
      # )
      # 
      # IALS21_merged_cleaned_agg <- merge(
      #   IALS21_merged_cleaned_agg,
      #   dict_nace[, .(tinsal_cds, codsur_cdc, nace_2)],
      #   by = c("tinsal_cds", "codsur_cdc"),
      #   all.x = TRUE
      # )
      # 
      # IALS21_merged_cleaned_agg <- merge(
      #   IALS21_merged_cleaned_agg,
      #   dict_location[, .(tinsal_cds, codsur_cdc, location_cdc)],
      #   by = c("tinsal_cds", "codsur_cdc"),
      #   all.x = TRUE
      # )
      # 
      # # 15. Rename output columns ----
      # IALS21_merged_cleaned_agg <- IALS21_merged_cleaned_agg |>
      #   dplyr::rename(
      #     gross_income = sumven_cur,
      #     sumsc_p_cur_SAL = sumsc_p_cur,
      #     sumsc_m_cur_SAL = sumsc_m_cur,
      #     sumsc_sm_cur_SAL = sumsc_sm_cur,
      #     sumsc_n_cur_SAL = sumsc_n_cur,
      #     sumsc_h_cur_SAL = sumsc_h_cur,
      #     total_per_exemption = sumsc_tot_cur,
      #     health_ssc = sumded1_cur,
      #     state_scc = sumded2_cur,
      #     tax_withheld = sumimp_cur
      #   )
      # 
      # # # 16. Remove temporary objects ----
      # # keep_objects <- c("path1", "path2","path2_tmp")
      # # rm(list = setdiff(ls(), keep_objects))
      # # gc()
      # 
      # 
      # saveRDS(
      #   IALS21_merged_cleaned_agg,
      #   file = file.path(path3_tmp, "PIT_27112026.rds")
      # )
      # 
      # 
      

# I. IALS21 ----------------------------------------------------------------

library(data.table)

# Step1 Read IALS data (IDs read exactly as in your original script) ----

path2_tmp  <- file.path(path1, "Data", "PIT", "Raw")
input_file <- file.path(path2_tmp, "IALS21_cod.txt")

if (!file.exists(input_file)) {
  stop("File not found: ", input_file)
}

IALS_21_merged_2025 <- readr::read_csv(input_file, show_col_types = FALSE) |>
  data.table::as.data.table()

# Check only: shows how readr stored the ID column. Nothing is changed.
cat("Class of tinsal_cds after reading:", class(IALS_21_merged_2025$tinsal_cds), "\n")

# Step2 Preliminary cleaning (comparisons only, IDs are not modified) ----

IALS_21_merged_2025 <- IALS_21_merged_2025[
  !is.na(tinsal_cds) &
    trimws(as.character(tinsal_cds)) != "(null)" &
    trimws(as.character(tinsal_cds)) != "0"
]

# Step3 Convert date column ----

IALS_21_merged_2025[, datprezent_dat := as.Date(
  gsub("\\[|\\]", "", datprezent_dat),
  format = "%Y/%m/%d"
)]

# Step4 Select analysis columns and remove exact duplicates ----

analysis_cols <- c(
  "tinsal_cds", "codsur_cdc", "activity_cdc", "location_cdc",
  "sumven_cur", "sumsc_p_cur", "sumsc_m_cur", "sumsc_sm_cur",
  "sumsc_n_cur", "sumsc_h_cur", "sumsc_tot_cur",
  "sumded1_cur", "sumimp_cur", "sumded2_cur"
)

IALS21_merged_cleaned <- unique(IALS_21_merged_2025[, ..analysis_cols])

# Step5 Remove rows with negative values ----

metric_cols <- c(
  "sumven_cur", "sumsc_p_cur", "sumsc_m_cur", "sumsc_sm_cur",
  "sumsc_n_cur", "sumsc_h_cur", "sumsc_tot_cur",
  "sumded1_cur", "sumimp_cur", "sumded2_cur"
)

neg_flag <- IALS21_merged_cleaned[
  , Reduce(`|`, lapply(.SD, function(x) !is.na(x) & x < 0)),
  .SDcols = metric_cols
]

cat("Rows with at least one negative value:", sum(neg_flag), "\n")
IALS21_merged_cleaned <- IALS21_merged_cleaned[!neg_flag]
cat("Rows remaining:", nrow(IALS21_merged_cleaned), "\n")

# Step6 Remove invalid IDs and gross income below 1 ----

IALS21_merged_cleaned <- IALS21_merged_cleaned[
  !is.na(tinsal_cds) & tinsal_cds != "#VALUE!" & sumven_cur >= 1
]

cat("Min sumven_cur:", min(IALS21_merged_cleaned$sumven_cur, na.rm = TRUE), "\n")

# Step7 One dominant NACE code per taxpayer ----
# Dominant = two-digit activity with the largest total gross income (sumven_cur)
# across all of the taxpayer's records. Records with no activity code are ignored,
# so a missing code cannot be selected. Ties go to the lower code.

nace_totals <- IALS21_merged_cleaned[
  !is.na(activity_cdc),
  .(gross_by_nace = sum(sumven_cur, na.rm = TRUE)),
  by = .(tinsal_cds, nace_2 = substr(as.character(activity_cdc), 1, 2))
]

setorder(nace_totals, tinsal_cds, -gross_by_nace, nace_2)

dominant_nace <- nace_totals[, .(nace_2 = nace_2[1L]), by = tinsal_cds]

cat("Taxpayers with a dominant NACE code:", nrow(dominant_nace), "\n")

# Step8 Aggregate by taxpayer and codsur ----

IALS21_merged_cleaned_agg <- IALS21_merged_cleaned[
  , lapply(.SD, sum, na.rm = TRUE),
  by = .(tinsal_cds, codsur_cdc),
  .SDcols = metric_cols
]

# Step9 Percentiles and deciles by taxpayer ----

dict_per_dec <- IALS21_merged_cleaned_agg[, .(
  TOTAL_sumven_cur = sum(sumven_cur, na.rm = TRUE)
), by = tinsal_cds]

dict_per_dec[, `:=`(
  percentile = dplyr::ntile(TOTAL_sumven_cur, 100),
  decile     = dplyr::ntile(TOTAL_sumven_cur, 10)
)]

# Step10 Location by taxpayer and codsur (location of the largest gross income record) ----

loc_sorted <- IALS21_merged_cleaned[
  order(-sumven_cur),
  .(tinsal_cds, codsur_cdc, location_cdc)
]

dict_location <- loc_sorted[
  !duplicated(loc_sorted, by = c("tinsal_cds", "codsur_cdc"))
]

# Step11 Attach derived fields by reference ----

IALS21_merged_cleaned_agg[dict_per_dec,
                          `:=`(percentile = i.percentile, decile = i.decile),
                          on = "tinsal_cds"
]

IALS21_merged_cleaned_agg[dominant_nace,
                          nace_2 := i.nace_2,
                          on = "tinsal_cds"
]

IALS21_merged_cleaned_agg[dict_location,
                          location_cdc := i.location_cdc,
                          on = c("tinsal_cds", "codsur_cdc")
]

# Step12 Rename output columns ----

setnames(
  IALS21_merged_cleaned_agg,
  old = c("sumven_cur", "sumsc_p_cur", "sumsc_m_cur", "sumsc_sm_cur", "sumsc_n_cur",
          "sumsc_h_cur", "sumsc_tot_cur", "sumded1_cur", "sumimp_cur", "sumded2_cur"),
  new = c("gross_income", "sumsc_p_cur_SAL", "sumsc_m_cur_SAL", "sumsc_sm_cur_SAL",
          "sumsc_n_cur_SAL", "sumsc_h_cur_SAL", "total_per_exemption",
          "health_ssc", "tax_withheld", "state_scc")
)

# Step13 Checks ----

n_nace_per_tp <- IALS21_merged_cleaned_agg[, .(n_nace = uniqueN(nace_2)), by = tinsal_cds]

cat("Maximum distinct nace_2 per taxpayer (should be 1):", max(n_nace_per_tp$n_nace), "\n")
cat("Taxpayers with no valid nace_2:",
    IALS21_merged_cleaned_agg[is.na(nace_2), uniqueN(tinsal_cds)], "\n")
cat("Taxpayers in final table:", uniqueN(IALS21_merged_cleaned_agg$tinsal_cds), "\n")

# Step14 Save ----

saveRDS(
  IALS21_merged_cleaned_agg,
  file = file.path(path3_tmp, "PIT_27112026.rds")
)

cat("Saved:", file.path(path3_tmp, "PIT_27112026.rds"), "\n")


      
      
# II.CET 18 --------------------------------------------------------------------

      # Step1 CHECK AND LOAD REQUIRED PACKAGES ----
      
      required_packages <- c("readxl", "data.table", "dplyr", "tidyr")
      
      missing_packages <- required_packages[
        !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
      ]
      
      if (length(missing_packages) > 0) {
        install.packages(missing_packages)
      }
      
      
      # Step2 READ CET18 2025 DATA ----
      
      cet_file <- file.path(path2_tmp, "CET18_2025.xlsx")
      
      if (!file.exists(cet_file)) {
        stop("CET18 file not found: ", cet_file)
      }
      
      CET18_2025 <- readxl::read_excel(cet_file) |>
        data.table::as.data.table()
      
      library(data.table)
      
      # Step1 Check the ID column exists and how it is stored ----
      
      id_col <- "IDNP codificat"
      stopifnot(id_col %in% names(CET18_2025))
      
      cat("Rows before:", nrow(CET18_2025), "\n")
      cat("Class of IDNP codificat:", class(CET18_2025[[id_col]]), "\n")
      
      # Step2 Count exact duplicates (all columns identical) ----
      
      cat("Exact duplicate rows:", sum(duplicated(CET18_2025)), "\n")
      
      # Step3 Count IDs that appear more than once ----
      
      cat("Rows whose ID appears more than once:",
          sum(duplicated(CET18_2025, by = id_col) |
                duplicated(CET18_2025, by = id_col, fromLast = TRUE)), "\n")
      
      cat("Rows that repeat an ID already seen earlier:",
          sum(duplicated(CET18_2025, by = id_col)), "\n")
      
      # Step4 Inspect repeated IDs before deleting anything ----
      
      repeated_ids <- CET18_2025[
        , if (.N > 1L) .SD, by = id_col
      ]
      #View(head(repeated_ids, 200))
      
      # Step5 Remove exact duplicates only (safe) ----
      
      CET18_2025 <- unique(CET18_2025)
      cat("Rows after removing exact duplicates:", nrow(CET18_2025), "\n")
      
      # Step6 Remove ID duplicates (run only if Step4 shows they should be one row per ID) ----
      # This keeps the first row per ID and drops the rest, even if amounts differ.
      
      # CET18_2025 <- CET18_2025[!duplicated(CET18_2025, by = id_col)]
      # cat("Rows after keeping one row per ID:", nrow(CET18_2025), "\n")
      
      
      
      
      # # Use character IDs for comparisons between the two datasets
      # CET18_2025[, `IDNP codificat` := as.character(`IDNP codificat`)]
      # IALS21_merged_cleaned_agg[, tinsal_cds := as.character(tinsal_cds)]
      # 
      # 
      # # Step3 IDENTIFY AND REMOVE DUPLICATE TAXPAYER IDS ----
      # 
      # duplicates_code_fiscal <- CET18_2025[
      #   duplicated(CET18_2025[["IDNP codificat"]])
      # ]
      # 
      # # Keep the first record for each IDNP codificat
      # CET18_2025 <- unique(CET18_2025, by = "IDNP codificat")
      # 
      # 
      # # Step4 CREATE SUMMARY TABLE OF NUMERIC VARIABLES ----
      # 
      # numeric_cols <- names(CET18_2025)[
      #   vapply(CET18_2025, is.numeric, logical(1))
      # ]
      # 
      # summary_table_cet18 <- data.table::rbindlist(
      #   lapply(numeric_cols, function(col_name) {
      #     x <- summary(CET18_2025[[col_name]])
      #     
      #     data.table::data.table(
      #       indicator = col_name,
      #       stat = names(x),
      #       value = as.numeric(x)
      #     )
      #   }),
      #   fill = TRUE
      # )
      # 
      # summary_table_cet18 <- data.table::dcast(
      #   summary_table_cet18,
      #   indicator ~ stat,
      #   value.var = "value"
      # )
      # 
      # 
      # # Step5 AGGREGATE CET18 DATA ----
      # 
      # CET18_2025_sum <- CET18_2025[
      #   ,
      #   lapply(.SD, sum, na.rm = TRUE),
      #   .SDcols = numeric_cols
      # ]
      # 
      # CET18_2025_long <- data.table::melt(
      #   CET18_2025_sum,
      #   measure.vars = numeric_cols,
      #   variable.name = "metric",
      #   value.name = "value"
      # )
      # 
      # CET18_2025_long[
      #   ,
      #   value := round(value / 1e9, 2)
      # ]
      # 
      # 
      # # Step6 COMPARE TAXPAYER IDS IN IALS21 AND CET18 ----
      # 
      # ials_ids <- IALS21_merged_cleaned_agg[["tinsal_cds"]]
      # cet_ids <- CET18_2025[["IDNP codificat"]]
      # 
      # cat("Common IDs:", length(intersect(ials_ids, cet_ids)), "\n")
      # cat("In IALS only:", length(setdiff(ials_ids, cet_ids)), "\n")
      # cat("In CET18 only:", length(setdiff(cet_ids, ials_ids)), "\n")
      # 
      # 
      # # Step7 IDENTIFY CET18 TAXPAYERS NOT PRESENT IN IALS21 ----
      # 
      # form_CET18_only <- CET18_2025[
      #   !CET18_2025[["IDNP codificat"]] %in% ials_ids
      # ]
      # 
      # cat("Rows in CET18 only:", nrow(form_CET18_only), "\n")
      # 
      # 
      # # Step8 AGGREGATE CET18-ONLY RECORDS ----
      # 
      # numeric_cols_only <- names(form_CET18_only)[
      #   vapply(form_CET18_only, is.numeric, logical(1))
      # ]
      # 
      # form_CET18_only_sum <- form_CET18_only[
      #   ,
      #   lapply(.SD, sum, na.rm = TRUE),
      #   .SDcols = numeric_cols_only
      # ]
      # 
      # form_CET18_only_long <- data.table::melt(
      #   form_CET18_only_sum,
      #   measure.vars = numeric_cols_only,
      #   variable.name = "metric",
      #   value.name = "value"
      # )
      # 
      # form_CET18_only_long[
      #   ,
      #   value := round(value / 1e6, 2)
      # ]
      # 
      # 
      # # Step9 SELECT CET18 COLUMNS FOR RESHAPING ----
      # 
      # columns_to_remove <- c(
      #   "dln_cds", "per_cdc", "anul_num", "tippers_cdn",
      #   "datprezent_dat", "sts_office_cdc", "a4_tara_cdc", "a5_tara_cdc",
      #   "location_cdc", "location_ttl", "message_ind", "preceompl_id_cds",
      #   "tinsot coditicat"
      # )
      # 
      # form_CET18_only_select <- form_CET18_only |>
      #   dplyr::select(-dplyr::any_of(columns_to_remove))
      # 
      # names(form_CET18_only_select) <- gsub(
      #   "_cur", "",
      #   names(form_CET18_only_select)
      # )
      # 
      # 
      # # Step10 PREPARE AND RESHAPE D BLOCK C-VARIABLES ----
      # 
      # c_cols <- c(
      #   "c1c3", "c1c4", "c2c3", "c2c4", "c311c3", "c311c4",
      #   "c31c3", "c31c4", "c321c3", "c321c4", "c322c3", "c322c4",
      #   "c32c3", "c32c4", "c3c3", "c3c4", "c4c3", "c4c4",
      #   "c5c3", "c5c4"
      # )
      # 
      # d_required <- c(
      #   "IDNP codificat", c_cols,
      #   "d1", "d2", "d3", "d4", "d5", "d6", "d7", "de",
      #   "f1", "f2", "f3", "f4", "f5", "f6", "f7", "f8", "f9"
      # )
      # 
      # missing_d <- setdiff(d_required, names(form_CET18_only_select))
      # 
      # if (length(missing_d) > 0) {
      #   stop(
      #     "Missing required D-block columns: ",
      #     paste(missing_d, collapse = ", ")
      #   )
      # }
      # 
      # d_block <- form_CET18_only_select |>
      #   dplyr::select("IDNP codificat", dplyr::all_of(c_cols)) |>
      #   tidyr::pivot_longer(
      #     cols = dplyr::all_of(c_cols),
      #     names_to = "metric_full",
      #     values_to = "value"
      #   ) |>
      #   dplyr::mutate(
      #     metric = sub("c[34]$", "", metric_full),
      #     type = sub("^.*(c[34])$", "\\1", metric_full),
      #     block = "D"
      #   ) |>
      #   tidyr::pivot_wider(
      #     id_cols = c("IDNP codificat", "metric", "block"),
      #     names_from = "type",
      #     values_from = "value"
      #   ) |>
      #   dplyr::left_join(
      #     form_CET18_only_select |>
      #       dplyr::select(
      #         "IDNP codificat",
      #         d1, d2, d3, d4, d5, d6, d7, de,
      #         f1, f2, f3, f4, f5, f6, f7, f8, f9
      #       ),
      #     by = "IDNP codificat"
      #   ) |>
      #   dplyr::mutate(
      #     d1 = ifelse(metric == "c1", d1, NA),
      #     d2 = ifelse(metric == "c1", d2, NA),
      #     d3 = ifelse(metric == "c1", d3, NA),
      #     d4 = ifelse(metric == "c1", d4, NA),
      #     d5 = ifelse(metric == "c1", d5, NA),
      #     d6 = ifelse(metric == "c1", d6, NA),
      #     d7 = ifelse(metric == "c1", d7, NA),
      #     de = ifelse(metric == "c5", de, NA),
      #     f1 = ifelse(metric == "c5", f1, NA),
      #     f2 = ifelse(metric == "c5", f2, NA),
      #     f3 = ifelse(metric == "c5", f3, NA),
      #     f4 = ifelse(metric == "c5", f4, NA),
      #     f5 = ifelse(metric == "c5", f5, NA),
      #     f6 = ifelse(metric == "c5", f6, NA),
      #     f7 = ifelse(metric == "c5", f7, NA),
      #     f8 = ifelse(metric == "c5", f8, NA),
      #     f9 = ifelse(metric == "c5", f9, NA)
      #   ) |>
      #   dplyr::select(
      #     "IDNP codificat", block, metric, c3, c4,
      #     d1, d2, d3, d4, d5, d6, d7, de,
      #     f1, f2, f3, f4, f5, f6, f7, f8, f9
      #   )
      # 
      # 
      # # Step11 PREPARE AND RESHAPE F BLOCK H-VARIABLES ----
      # 
      # h_cols <- c(
      #   "h1c3", "h1c4", "h2c3", "h2c4", "h3c3", "h3c4",
      #   "h4c3", "h4c4", "h5c3", "h5c4", "h6c3", "h6c4",
      #   "h7c3", "h7c4", "h8c3", "h8c4"
      # )
      # 
      # f_required <- c(
      #   "IDNP codificat", h_cols,
      #   "j1", "j2", "j3", "j4", "j5"
      # )
      # 
      # missing_f <- setdiff(f_required, names(form_CET18_only_select))
      # 
      # if (length(missing_f) > 0) {
      #   stop(
      #     "Missing required F-block columns: ",
      #     paste(missing_f, collapse = ", ")
      #   )
      # }
      # 
      # f_block <- form_CET18_only_select |>
      #   dplyr::select("IDNP codificat", dplyr::all_of(h_cols)) |>
      #   tidyr::pivot_longer(
      #     cols = dplyr::all_of(h_cols),
      #     names_to = "metric_full",
      #     values_to = "value"
      #   ) |>
      #   dplyr::mutate(
      #     metric = sub("c[34]$", "", metric_full),
      #     type = sub("^.*(c[34])$", "\\1", metric_full),
      #     block = "F"
      #   ) |>
      #   tidyr::pivot_wider(
      #     id_cols = c("IDNP codificat", "metric", "block"),
      #     names_from = "type",
      #     values_from = "value"
      #   ) |>
      #   dplyr::left_join(
      #     form_CET18_only_select |>
      #       dplyr::select("IDNP codificat", j1, j2, j3, j4, j5),
      #     by = "IDNP codificat"
      #   ) |>
      #   dplyr::mutate(
      #     j1 = ifelse(metric == "h5", j1, NA),
      #     j2 = ifelse(metric == "h5", j2, NA),
      #     j3 = ifelse(metric == "h5", j3, NA),
      #     j4 = ifelse(metric == "h5", j4, NA),
      #     j5 = ifelse(metric == "h5", j5, NA),
      #     d1 = NA_real_, d2 = NA_real_, d3 = NA_real_, d4 = NA_real_,
      #     d5 = NA_real_, d6 = NA_real_, d7 = NA_real_, de = NA_real_,
      #     f1 = NA_real_, f2 = NA_real_, f3 = NA_real_, f4 = NA_real_,
      #     f5 = NA_real_, f6 = NA_real_, f7 = NA_real_, f8 = NA_real_,
      #     f9 = NA_real_
      #   ) |>
      #   dplyr::select(
      #     "IDNP codificat", block, metric, c3, c4,
      #     d1, d2, d3, d4, d5, d6, d7, de,
      #     f1, f2, f3, f4, f5, f6, f7, f8, f9,
      #     j1, j2, j3, j4, j5
      #   )
      # 
      # 
      # # Step12 ADD J-VARIABLES TO D BLOCK ----
      # 
      # d_block <- d_block |>
      #   dplyr::mutate(
      #     j1 = NA_real_, j2 = NA_real_, j3 = NA_real_,
      #     j4 = NA_real_, j5 = NA_real_
      #   )
      # 
      # 
      # # Step13 COMBINE D AND F BLOCKS ----
      # 
      # form_CET18_final <- dplyr::bind_rows(d_block, f_block) |>
      #   dplyr::select(
      #     "IDNP codificat", block, metric, c3, c4,
      #     d1, d2, d3, d4, d5, d6, d7, de,
      #     f1, f2, f3, f4, f5, f6, f7, f8, f9,
      #     j1, j2, j3, j4, j5
      #   )
      # 
      # 
      # # Step14 SAVE CET18 OUTPUT ----
      
      
      
     
      
      
      # Step1 SAVE RDS FILES IN path3_tmp ----
      

      
      saveRDS(
        CET18_2025,
        file = file.path(path3_tmp, "CET18_27112026.rds")
      )
      
      
      # output_file <- file.path(path1, "Data", "CET18_27112026.rds")
      # 
      # saveRDS(
      #   form_CET18_final,
      #   file = output_file
      # )
      # 
      # message("Saved output to: ", output_file)
     
      
      # Step15 REMOVE TEMPORARY OBJECTS ----
      
      keep_objects <- c("path1", "path2")
      rm(list = setdiff(ls(), keep_objects))
      gc()
      