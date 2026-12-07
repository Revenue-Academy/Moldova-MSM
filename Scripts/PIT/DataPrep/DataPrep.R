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


# I. IALS21 ----------------------------------------------------------------

library(data.table)

# Step1 Read IALS data (IDs read exactly as in your original script) ----

path2_tmp  <- file.path(path1, "Data", "PIT", "Raw")
input_file <- file.path(path2_tmp, "IALS21_cod.txt")

if (!file.exists(input_file)) {
  stop("File not found: ", input_file)
}

# IALS_21_merged_2025 <- readr::read_csv(input_file, show_col_types = FALSE) |>
#   data.table::as.data.table()


library(data.table)

input_file <- file.path(path1, "Data", "PIT", "Raw", "IALS21_cod.txt")
if (!file.exists(input_file)) stop("File not found: ", input_file)

# Step1 Read with fread, keeping ID and code columns as text ----
# sep = "," matches read_csv. encoding = "UTF-8" matches readr's default.

text_cols <- c("tinsal_cds", "codsur_cdc", "activity_cdc", "location_cdc")

IALS_21_merged_2025 <- fread(
  input_file,
  sep       = ",",
  encoding  = "UTF-8",
  colClasses = list(character = text_cols),
  showProgress = TRUE
)

# Step2 Check the result ----

cat("Rows:", nrow(IALS_21_merged_2025), "\n")
cat("Columns:", ncol(IALS_21_merged_2025), "\n")
cat("Class of tinsal_cds:", class(IALS_21_merged_2025$tinsal_cds), "\n")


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
      # 
      # # Step1 CHECK AND LOAD REQUIRED PACKAGES ----
      # 
      # required_packages <- c("readxl", "data.table", "dplyr", "tidyr")
      # 
      # missing_packages <- required_packages[
      #   !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
      # ]
      # 
      # if (length(missing_packages) > 0) {
      #   install.packages(missing_packages)
      # }
      # 
      # 
      # # Step2 READ CET18 2025 DATA ----
      # 
      # cet_file <- file.path(path2_tmp, "CET18_2025.xlsx")
      # 
      # if (!file.exists(cet_file)) {
      #   stop("CET18 file not found: ", cet_file)
      # }
      # 
      # CET18_2025 <- readxl::read_excel(cet_file) |>
      #   data.table::as.data.table()
      # 
      # 
      # 
      # # Step1 Check the ID column exists and how it is stored ----
      # 
      # id_col <- "IDNP codificat"
      # stopifnot(id_col %in% names(CET18_2025))
      # 
      # cat("Rows before:", nrow(CET18_2025), "\n")
      # cat("Class of IDNP codificat:", class(CET18_2025[[id_col]]), "\n")
      # 
      # # Step2 Count exact duplicates (all columns identical) ----
      # 
      # cat("Exact duplicate rows:", sum(duplicated(CET18_2025)), "\n")
      # 
      # # Step3 Count IDs that appear more than once ----
      # 
      # cat("Rows whose ID appears more than once:",
      #     sum(duplicated(CET18_2025, by = id_col) |
      #           duplicated(CET18_2025, by = id_col, fromLast = TRUE)), "\n")
      # 
      # cat("Rows that repeat an ID already seen earlier:",
      #     sum(duplicated(CET18_2025, by = id_col)), "\n")
      # 
      # # Step4 Inspect repeated IDs before deleting anything ----
      # 
      # repeated_ids <- CET18_2025[
      #   , if (.N > 1L) .SD, by = id_col
      # ]
      # #View(head(repeated_ids, 200))
      # 
      # # Step5 Remove exact duplicates only (safe) ----
      # 
      # CET18_2025 <- unique(CET18_2025)
      # cat("Rows after removing exact duplicates:", nrow(CET18_2025), "\n")
      # 
      # 
      # # Step6 Remove rows with missing IDNP (cannot be matched to taxpayers) ----
      # 
      # n_before_na <- nrow(CET18_2025)
      # CET18_2025 <- CET18_2025[!is.na(CET18_2025[[id_col]])]
      # cat("Rows with missing IDNP removed:", n_before_na - nrow(CET18_2025), "\n")
      # cat("Rows after removing missing IDNP:", nrow(CET18_2025), "\n")
      # 
      # 
      # 
      # 
      # saveRDS(
      #   CET18_2025,
      #   file = file.path(path3_tmp, "CET18_27112026.rds")
      # )
      # 
      # 
      # # output_file <- file.path(path1, "Data", "CET18_27112026.rds")
      # # 
      # # saveRDS(
      # #   form_CET18_final,
      # #   file = output_file
      # # )
      # # 
      # # message("Saved output to: ", output_file)
      # 
      # 
      # # Step15 REMOVE TEMPORARY OBJECTS ----
      
      keep_objects <- c("path1", "path2")
      rm(list = setdiff(ls(), keep_objects))
      gc()
      