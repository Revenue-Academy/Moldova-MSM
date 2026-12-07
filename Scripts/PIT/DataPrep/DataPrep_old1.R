# INPORT RAW TAX DATA
# -*- coding: UTF-8 -*-

# IDNO-Identificatorul de Stat al Organizației (State Identification Number of the Organization)
# IDNP -Identificatorul de Stat al Persoanei (State Identification Number of the Person)




options(encoding = "UTF-8")
options(scipen = 999)        # disables scientific notation globally

try({
  if (.Platform$OS.type == "windows") {
    Sys.setlocale("LC_CTYPE", "English_United States.utf8")
  } else {
    Sys.setlocale("LC_CTYPE", "en_US.UTF-8")
  }
}, silent = TRUE)


library(tidyverse)
library(readr)
library(data.table)
library(data.table)
library(dplyr)
library(ggplot2)
library(scales)
library(dplyr)
library(tidyr)
library(writexl)

# 1. IALS --------------------------------------------------------------------


              #IALS_21_merged_2025 <- read_csv("Data/Info PIT 22.06.2026/IALS/NEW/24.09.26/ALS21_cod.txt")%>%data.table()


path2_tmp <- paste0(path1, "/Data/PIT/Raw/")
setwd(path2_tmp)
#getwd()



            #IALS_21_merged_2025 <- read_csv("Data/PIT/Raw/IALS21_cod.txt")%>%data.table()
IALS_21_merged_2025 <- read_csv("IALS21_cod.txt")%>%data.table()


# 0.Preliminary counting --------------------------------------------------------

              
                ## CLEANING OF ZERO AND NAN TO AVOID DOUBLE COUNTING
              IALS_21_merged_2025 <- IALS_21_merged_2025 %>%
                filter(!is.na(tinsal_cds), tinsal_cds != 0)
                          

              
              
              IALS_21_merged_2025 <- IALS_21_merged_2025 %>%
                dplyr::filter(
                  trimws(as.character(tinsal_cds)) != "(null)",
                  trimws(as.character(tinsal_cds)) != "0"
                )
              
              
              
              table(IALS_21_merged_2025$tinsal_cds, useNA = "ifany")
              
              
              # 
              # sum(IALS_21_merged_2025$sumimp_cur)
              # 
              # 
              # sum(is.na(IALS_21_merged_2025$tinsal_cds))
              # sum(IALS_21_merged_2025$tinsal_cds == 0)
              
       
              ###
            
            # length(unique(IALS_21_merged_2025$tinsal_cds)) 
            # length(unique(IALS_21_merged_2025$idno_codificat))
            # length(unique(IALS_21_merged_2025$dln_cds))
            # length(unique(IALS_21_merged_2025$nrrind_num)) 
            # length(unique(IALS_21_merged_2025$tinsot_cds))
            # length(unique(IALS_21_merged_2025$codsur_cdc))
            # 
            # unique(IALS_21_merged_2025$codsur_cdc)

            
            
            
              result <- IALS_21_merged_2025 %>%
                dplyr::select(activity_cdc, tinsal_cds) %>%
                dplyr::mutate(
                  activity_cdc_2dig = substr(as.character(activity_cdc), 1, 2)
                ) %>%
                dplyr::group_by(tinsal_cds, activity_cdc_2dig) %>%
                dplyr::summarise(n = dplyr::n(), .groups = "drop") %>%
                dplyr::group_by(tinsal_cds) %>%
                dplyr::slice_max(order_by = n, n = 1, with_ties = FALSE) %>%
                dplyr::ungroup() %>%
                dplyr::group_by(activity_cdc_2dig) %>%
                dplyr::summarise(
                  unique_tinsal_cds = dplyr::n_distinct(tinsal_cds),
                  .groups = "drop"
                ) %>%
                dplyr::arrange(activity_cdc_2dig)
              
            
            
            View(result)
            
            
            
            # NEW
            
    
            
            # Step 1: Assign each taxpayer their dominant 2-digit activity code + codsur_cdc
            taxpayer_dominant <- IALS_21_merged_2025 %>%
              select(activity_cdc, tinsal_cds, codsur_cdc) %>%
              mutate(activity_cdc_2dig = substr(as.character(activity_cdc), 1, 2)) %>%
              group_by(tinsal_cds, activity_cdc_2dig, codsur_cdc) %>%
              summarise(n = n(), .groups = "drop") %>%
              group_by(tinsal_cds) %>%
              slice_max(order_by = n, n = 1, with_ties = FALSE) %>%
              ungroup()
            
            # Step 2: Count unique taxpayers per NACE group (total)
            total_per_nace <- taxpayer_dominant %>%
              group_by(activity_cdc_2dig) %>%
              summarise(unique_tinsal_cds = n_distinct(tinsal_cds), .groups = "drop")
            
            # Step 3: Count unique taxpayers per NACE x codsur_cdc combination
            codsur_counts <- taxpayer_dominant %>%
              group_by(activity_cdc_2dig, codsur_cdc) %>%
              summarise(n_codsur = n_distinct(tinsal_cds), .groups = "drop")
            
            # Step 4: Join totals, compute pct, pivot wide
            codsur_pct_wide <- codsur_counts %>%
              left_join(total_per_nace, by = "activity_cdc_2dig") %>%
              mutate(pct = round(n_codsur / unique_tinsal_cds * 100, 1)) %>%
              select(activity_cdc_2dig, codsur_cdc, pct) %>%
              pivot_wider(
                names_from  = codsur_cdc,
                values_from = pct,
                values_fill = 0,
                names_prefix = "codsur_"
              )
            
            # Step 5: Final table — unique taxpayers + pct columns per codsur_cdc
            result <- total_per_nace %>%
              left_join(codsur_pct_wide, by = "activity_cdc_2dig") %>%
              arrange(activity_cdc_2dig)
            
            
            View(result)
            
            
            
            

            IALS_21_merged_2025[, datprezent_dat := as.Date(
              gsub("\\[|\\]", "", datprezent_dat), 
              format = "%Y/%m/%d"
            )]
            
            
            


            View(IALS_21_merged_2025)

            
            
            
            
            IALS21_merged_cleaned<-IALS_21_merged_2025%>%
              dplyr::select("tinsal_cds","codsur_cdc",
                            "activity_cdc","location_cdc",
                            "sumven_cur","sumsc_p_cur","sumsc_m_cur",
                            "sumsc_sm_cur","sumsc_n_cur","sumsc_h_cur","sumsc_tot_cur","sumded1_cur","sumimp_cur","sumded2_cur")%>%
              ungroup()



            
            summary(IALS21_merged_cleaned)
            
            
            
            
            
            summary_table <- IALS21_merged_cleaned %>%
              select(where(is.numeric)) %>%                         # keep numeric columns only
              summary() %>%                                         # base R summary
              as.data.frame() %>%                                   # convert to data frame
              separate(Freq, into = c("stat", "value"), sep = ":") %>%  # split "Min. : 0.00" etc.
              mutate(
                stat  = trimws(stat),
                value = as.numeric(trimws(value))
              ) %>%
              select(indicator = Var2, stat, value) %>%
              pivot_wider(
                names_from  = stat,
                values_from = value
              )
            
            #View(summary_table)
            
            
            
            
            IALS21_merged_cleaned<-IALS21_merged_cleaned%>%
              dplyr::distinct()
            
            
            IALS21_merged_cleaned_test<-IALS21_merged_cleaned%>%
              mutate(etr=round( sumimp_cur /sumven_cur,2))%>%
              filter(etr >= 0.18)
              
            
            
            
            
            length(unique(IALS21_merged_cleaned_test$tinsal_cds))
            
            
            #View(IALS21_merged_cleaned)
            

            
            setDT(IALS21_merged_cleaned)
            
            

            
      # 1.Data cleaning ---------------------------------------------------------
            # 1.1 Remove negative values ------------------------------------------------
            
            # Define metric columns to check
            metric_cols <- c(
              "sumven_cur", "sumsc_p_cur", "sumsc_m_cur", "sumsc_sm_cur",
              "sumsc_n_cur", "sumsc_h_cur", "sumsc_tot_cur",
              "sumded1_cur", "sumimp_cur", "sumded2_cur"
            )
            
            # Preview how many rows would be removed
            cat("Rows with at least one negative value:", 
                nrow(IALS21_merged_cleaned[rowSums(IALS21_merged_cleaned[, ..metric_cols] < 0, na.rm = TRUE) > 0]), "\n")
            
            # Filter keep only rows where ALL metric columns are >= 0
            IALS21_merged_cleaned <- IALS21_merged_cleaned[
              rowSums(IALS21_merged_cleaned[, ..metric_cols] < 0, na.rm = TRUE) == 0
            ]
            
            cat("Rows remaining:", nrow(IALS21_merged_cleaned), "\n")
            
            
            ### Rows with at least one negative value: 13
            
            
            # 1.2 Remove NAs from ID ------------------------------------------------------------------
            
            
            IALS21_merged_cleaned <- IALS21_merged_cleaned[!is.na(tinsal_cds)]
            
            IALS21_merged_cleaned<-IALS21_merged_cleaned%>%
              dplyr::filter(tinsal_cds !='#VALUE!')
            
            
            # 
            # length(unique(IALS21_merged_cleaned$tinsal_cds))
            # NROW(IALS21_merged_cleaned$tinsal_cds)
            # 
            # 
            # 
            # summary(IALS21_merged_cleaned)
            
            
            
            # 1.3 Gross income above the 1  -----------------------------------------------------------------------
            
            
            IALS21_merged_cleaned<-IALS21_merged_cleaned%>%
              dplyr::filter(sumven_cur>0)
            
            IALS21_merged_cleaned <- IALS21_merged_cleaned[which(sumven_cur >= 1)]
            
            # Confirm
            cat("Min sumven_cur:", min(IALS21_merged_cleaned$sumven_cur, na.rm = TRUE), "\n")
            summary(IALS21_merged_cleaned$sumven_cur)
            
            
            
            # 1.4 Aggregation of data and imputation of variables ----------------------------------------------
              # 1.4.1.Aggregate data ----------------------------------------------------------
            
            IALS21_merged_cleaned_groups<-IALS21_merged_cleaned%>%
              dplyr::select(-c(activity_cdc,location_cdc))%>%
              ungroup()
            
            IALS21_merged_cleaned_agg <- IALS21_merged_cleaned_groups[, .(
                        sumven_cur    = sum(sumven_cur,    na.rm = TRUE),
                        sumsc_p_cur   = sum(sumsc_p_cur,   na.rm = TRUE),
                        sumsc_m_cur   = sum(sumsc_m_cur,   na.rm = TRUE),
                        sumsc_sm_cur  = sum(sumsc_sm_cur,  na.rm = TRUE),
                        sumsc_n_cur   = sum(sumsc_n_cur,   na.rm = TRUE),
                        sumsc_h_cur   = sum(sumsc_h_cur,   na.rm = TRUE),
                        sumsc_tot_cur = sum(sumsc_tot_cur, na.rm = TRUE),
                        sumded1_cur   = sum(sumded1_cur,   na.rm = TRUE),
                        sumimp_cur    = sum(sumimp_cur,    na.rm = TRUE),
                        sumded2_cur   = sum(sumded2_cur,   na.rm = TRUE)
                      ), by = .(tinsal_cds, codsur_cdc)]
      
            
            # sum(IALS21_merged_cleaned_agg$sumimp_cur)/1e09 PIT collection
            # length(unique(IALS21_merged_cleaned_agg$tinsal_cds)) unique 1602116
            
            
            
            # 1.5 Imputation of variables --------------------------------------------------------------------
            # 1.6 Percentile and decile ----------------------------------------------------------------------
            dict_per_dec <- IALS21_merged_cleaned_agg[, .(
              TOTAL_sumven_cur = sum(sumven_cur, na.rm = TRUE)
            ), by = tinsal_cds]
            
            
            dict_per_dec[, `:=`(
              percentile = ntile(TOTAL_sumven_cur, 100),   # 1 to 100
              decile     = ntile(TOTAL_sumven_cur, 10)      # 1 to 10
            )]
            
            
            # 1.7. NACE ----------------------------------

            IALS21_merged_cleaned_nace <- IALS21_merged_cleaned %>%
              dplyr::select(c(tinsal_cds, codsur_cdc, activity_cdc, sumven_cur)) %>%
              dplyr::rename("nace_4" = "activity_cdc") %>%
              ungroup()
            
            setDT(IALS21_merged_cleaned_nace)
            
            IALS21_merged_cleaned_nace[, nace_2 := substr(nace_4, 1, 2)]
            
            dict_nace <- IALS21_merged_cleaned_nace[
              IALS21_merged_cleaned_nace[, .I[which.max(sumven_cur)], by = .(tinsal_cds, codsur_cdc)]$V1
            ][, .(tinsal_cds, codsur_cdc, nace_2)]
            
            
            
            
            
            # 1.8 Regions ----------------------------------------------------------------------

            IALS21_merged_cleaned_regions <- IALS21_merged_cleaned %>%
              dplyr::select(c(tinsal_cds, codsur_cdc, location_cdc, sumven_cur)) %>%
              ungroup()
            
            setDT(IALS21_merged_cleaned_regions)
            
            dict_location <- IALS21_merged_cleaned_regions[
              IALS21_merged_cleaned_regions[, .I[which.max(sumven_cur)], 
                                            by = .(tinsal_cds, codsur_cdc)]$V1
            ][, .(tinsal_cds, codsur_cdc, location_cdc)]
            
            
            
            
            # 1.9 Merging -----------------------------------------------------------------
            
            
            
            
            IALS21_merged_cleaned_agg <- merge(
              IALS21_merged_cleaned_agg,
              dict_per_dec[, .(tinsal_cds, percentile, decile)],
              by = "tinsal_cds",
              all.x = TRUE
            ) |>
              merge(
                dict_nace[, .(tinsal_cds, codsur_cdc, nace_2)],
                by = c("tinsal_cds", "codsur_cdc"),
                all.x = TRUE
              ) |>
              merge(
                dict_location[, .(tinsal_cds, codsur_cdc, location_cdc)],  # <- updated
                by = c("tinsal_cds", "codsur_cdc"),                         # <- updated
                all.x = TRUE
              )
            
            
            
            
            IALS21_merged_cleaned_agg<-IALS21_merged_cleaned_agg%>%
              dplyr::rename(
               # "codsur_cdc"="codsur_cdc_clean",
                "gross_income"="sumven_cur",
                "sumsc_p_cur_SAL"="sumsc_p_cur",
                "sumsc_m_cur_SAL"="sumsc_m_cur",
                "sumsc_sm_cur_SAL"="sumsc_sm_cur",
                "sumsc_n_cur_SAL"="sumsc_n_cur",
                "sumsc_h_cur_SAL"="sumsc_h_cur",
                "total_per_exemption"="sumsc_tot_cur",
                "health_ssc"="sumded1_cur",
                "state_scc"="sumded2_cur",
                "tax_withheld"="sumimp_cur")
            
            
            
            
            # 4. Quick check

            
            # 2.0 Remove objects ----------------------------------------------------------

            keep_objects <- c("path1","path2")
            
            rm(list = setdiff(ls(), keep_objects))
            
            gc()
            
            
            saveRDS(IALS21_merged_cleaned_agg, file = "PIT_27112026.rds")
            
            
            
            
            # #
            # 
            # #            write_xlsx(summary_table, "IALS21_summary_statistics.xlsx")
            # 
            # 'COMPARISION WITH CET18 <---FOR THUIS FIRST RUNNIUNG A CET18 PART'
            # 
            # # # IDs present in BOTH tables
            # # length(intersect(IALS_21_merged_2025$tinsal_cds, CET18_2025$`IDNP codificat`)) #new-182560     old-173007
            # # 
            # # # Count of common IDs
            # # cat("Common IDs:", length(intersect(IALS_21_merged_2025$tinsal_cds, CET18_2025$`IDNP codificat`)), "\n")
            # # 
            # # # IDs in agg but NOT in form_CET18
            # # cat("In agg only:", length(setdiff(IALS21_merged_cleaned_agg$tinsal_cds, CET18_2025$`IDNP codificat`)), "\n")
            # # 
            # # # IDs in form_CET18 but NOT in agg
            # # cat("In form_CET18 only:", length(setdiff( CET18_2025$`IDNP codificat`, IALS21_merged_cleaned_agg$tinsal_cds)), "\n")
            # 
            # 
            # # 3.1 Taxpayers which are not present in the IALS21 ---------------------------
            # 
            # # Keep only IDs that are in form_CET18 but NOT in agg
            # form_CET18_only <- CET18_2025[
            #   !`IDNP codificat` %in% IALS_21_merged_2025$tinsal_cds
            # ]
            # 
            # cat("Rows:", nrow(form_CET18_only), "\n")  # new 6505  old-15858 ID
            # 
            # 
            # 
            # 
            # #Checking sum
            # 
            # # Get all numeric columns
            # numeric_cols <- names(form_CET18_only)[sapply(form_CET18_only, is.numeric)]
            # 
            # # Sum all numeric columns (grand total, no grouping)
            # form_CET18_only_sum <- form_CET18_only[, lapply(.SD, sum, na.rm = TRUE),
            #                                        .SDcols = numeric_cols]
            # 
            # # Pivot longer
            # form_CET18_only_long <- melt(
            #   form_CET18_only_sum,
            #   measure.vars  = numeric_cols,
            #   variable.name = "metric",
            #   value.name    = "value"
            # )
            # 
            # # Divide by 1e06 and round
            # form_CET18_only_long[, value := round(value / 1e06, 2)]
            # 
            # print(form_CET18_only_long)
            # 
            # 
            # Total PIT for budget f8 new 135.09 MIL        old f8  123.49 MIL
            # Total PIT for budget J4 new 17.27 MIL  j4  9.20 MIL
            # Total PIT which is not capture is new 160 MIL          old 132.7 this is 1.8 pct 
            # 6505 taxpayers
            
            
            
            
            
            
            
            
            ### Warning- Numbers are expressed in different units !!! 

       