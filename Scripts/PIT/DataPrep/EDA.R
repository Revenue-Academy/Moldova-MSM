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
library(ggplot2)
library(scales)
library(dplyr)
library(tidyr)

library(writexl)

# 1. IALS --------------------------------------------------------------------


              IALS_21_merged_2025 <- read_csv("Data/Info PIT 22.06.2026/IALS/NEW/24.09.26/ALS21_cod.txt")%>%data.table()

            # General counting --------------------------------------------------------
                NROW(IALS_21_merged_2025)
      NROW(colnames(IALS_21_merged_2025))
      length(unique(IALS_21_merged_2025$tinsal_cds))
      
      sum(IALS_21_merged_2025$sumimp_cur)


              # Count zeros
              sum(IALS_21_merged_2025$tinsal_cds == 0, na.rm = TRUE)
              
              # Count missing values
              sum(is.na(IALS_21_merged_2025$tinsal_cds))
              
              # Show rows where value is 0 or NA
              IALS_21_merged_2025[
                IALS_21_merged_2025$tinsal_cds == 0 |
                  is.na(IALS_21_merged_2025$tinsal_cds),
              ]
              
              
                ## CLEANING OF ZERO AND NAN TO AVOID DOUBLE COUNTING
              IALS_21_merged_2025 <- IALS_21_merged_2025 %>%
                filter(!is.na(tinsal_cds), tinsal_cds != 0)
                          

              
              
              IALS_21_merged_2025 <- IALS_21_merged_2025 %>%
                dplyr::filter(
                  trimws(as.character(tinsal_cds)) != "(null)",
                  trimws(as.character(tinsal_cds)) != "0"
                )
              
              
              
              table(IALS_21_merged_2025$tinsal_cds, useNA = "ifany")
              
              
              
              sum(IALS_21_merged_2025$sumimp_cur)
              
              
              sum(is.na(IALS_21_merged_2025$tinsal_cds))
              sum(IALS_21_merged_2025$tinsal_cds == 0)
              
              
              # 
              # etr_test <- IALS_21_merged_2025 %>%
              #   select(tinsal_cds, codsur_cdc, sumven_cur, sumimp_cur) %>%
              #   mutate(etr = sumimp_cur / sumven_cur) %>%
              #   select(codsur_cdc, tinsal_cds, etr) %>%
              #   group_by(codsur_cdc) %>%
              #   summarise(
              #     n_etr_larger_1 = sum(etr >= 0.06, na.rm = TRUE),
              #     .groups = "drop"
              #   )%>%
              #   dplyr::filter(codsur_cdc=="DOBBA")
              #   
              # View(etr_test)
              # 
              # 
              # 
              # write.csv(etr_test,"etr_test.csv")
              
              
              ###
            
            length(unique(IALS_21_merged_2025$tinsal_cds)) # 1603236
            length(unique(IALS_21_merged_2025$idno_codificat))
            length(unique(IALS_21_merged_2025$dln_cds))
            length(unique(IALS_21_merged_2025$nrrind_num)) # 575185
            length(unique(IALS_21_merged_2025$tinsot_cds))
            length(unique(IALS_21_merged_2025$codsur_cdc))
            
            unique(IALS_21_merged_2025$codsur_cdc)

            
            
       
            
            result <- IALS_21_merged_2025 %>%
              select(activity_cdc, tinsal_cds) %>%
              mutate(activity_cdc_2dig = substr(as.character(activity_cdc), 1, 2)) %>%
              
              # Step 1: For each taxpayer, find their most frequent 2-digit activity code
              group_by(tinsal_cds, activity_cdc_2dig) %>%
              summarise(n = n(), .groups = "drop") %>%
              group_by(tinsal_cds) %>%
              slice_max(order_by = n, n = 1, with_ties = FALSE) %>%  # keep dominant activity per taxpayer
              ungroup() %>%
              
              # Step 2: Now count unique taxpayers per 2-digit activity group
              group_by(activity_cdc_2dig) %>%
              summarise(unique_tinsal_cds = n_distinct(tinsal_cds)) %>%
              arrange(activity_cdc_2dig)
            
            
            View(result)
            
            
            
            # NEW
            
            library(dplyr)
            library(tidyr)
            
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
            
            
            
            
            
            library(dplyr)
            library(tidyr)
            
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
            
            View(summary_table)
            
            
            
            write_xlsx(summary_table, "IALS21_summary_statistics.xlsx")
            
            'COMPARISION WITH CET18 <---FOR THUIS FIRST RUNNIUNG A CET18 PART'
            
            # # IDs present in BOTH tables
            # length(intersect(IALS_21_merged_2025$tinsal_cds, CET18_2025$`IDNP codificat`)) #new-182560     old-173007
            # 
            # # Count of common IDs
            # cat("Common IDs:", length(intersect(IALS_21_merged_2025$tinsal_cds, CET18_2025$`IDNP codificat`)), "\n")
            # 
            # # IDs in agg but NOT in form_CET18
            # cat("In agg only:", length(setdiff(IALS21_merged_cleaned_agg$tinsal_cds, CET18_2025$`IDNP codificat`)), "\n")
            # 
            # # IDs in form_CET18 but NOT in agg
            # cat("In form_CET18 only:", length(setdiff( CET18_2025$`IDNP codificat`, IALS21_merged_cleaned_agg$tinsal_cds)), "\n")
            
            
            # 3.1 Taxpayers which are not present in the IALS21 ---------------------------
            
            # Keep only IDs that are in form_CET18 but NOT in agg
            form_CET18_only <- CET18_2025[
              !`IDNP codificat` %in% IALS_21_merged_2025$tinsal_cds
            ]
            
            cat("Rows:", nrow(form_CET18_only), "\n")  # new 6505  old-15858 ID
            
            
            
            
            #Checking sum
            
            # Get all numeric columns
            numeric_cols <- names(form_CET18_only)[sapply(form_CET18_only, is.numeric)]
            
            # Sum all numeric columns (grand total, no grouping)
            form_CET18_only_sum <- form_CET18_only[, lapply(.SD, sum, na.rm = TRUE),
                                                   .SDcols = numeric_cols]
            
            # Pivot longer
            form_CET18_only_long <- melt(
              form_CET18_only_sum,
              measure.vars  = numeric_cols,
              variable.name = "metric",
              value.name    = "value"
            )
            
            # Divide by 1e06 and round
            form_CET18_only_long[, value := round(value / 1e06, 2)]
            
            print(form_CET18_only_long)
            
            
            # Total PIT for budget f8 new 135.09 MIL        old f8  123.49 MIL
            # Total PIT for budget J4 new 17.27 MIL  j4  9.20 MIL
            # Total PIT which is not capture is new 160 MIL          old 132.7 this is 1.8 pct 
            # 6505 taxpayers
            
            
            
            
            
            
            
            
            ### Warning- Numbers are expressed in different units !!! 
            
            
            
            # cols_to_divide <- c("sumven_cur", 
            #                     
            #                     # "sumsc_p_cur", "sumsc_m_cur",
            #                     # "sumsc_sm_cur", "sumsc_n_cur", "sumsc_h_cur",
            #                     # "sumsc_tot_cur",
            #                     "sumded1_cur", "sumimp_cur", "sumded2_cur")
            # 
            # IALS21_merged_cleaned[, (cols_to_divide) := lapply(.SD, function(x) x / 100), 
            #                       .SDcols = cols_to_divide]
            
      
            
         
            
            View(test_summary)
            
            
            
            
            IALS21_merged_cleaned<-IALS21_merged_cleaned%>%
              dplyr::distinct()
            
            
            IALS21_merged_cleaned_test<-IALS21_merged_cleaned%>%
              mutate(etr=round( sumimp_cur /sumven_cur,2))%>%
              filter(etr >= 0.18)
              
            
            
            
            
            length(unique(IALS21_merged_cleaned_test$tinsal_cds))
            
            
            View(IALS21_merged_cleaned)
            
 #            sumsc_p_cur_SAL"     "sumsc_m_cur_SAL"     "sumsc_sm_cur_SAL"   
 # [8] "sumsc_n_cur_SAL"     "sumsc_h_cur_SAL"     "total_per_exemption"
            
            
            setDT(IALS21_merged_cleaned)
            
            

            # Testing salaries ---

            # 
            # IALS21_merged_cleaned_sal<-IALS21_merged_cleaned%>%
            #   filter(codsur_cdc=="SAL")
            # 
            # 
            # length(unique(IALS21_merged_cleaned_sal$tinsal_cds)) # 856554
            # 
            # length(unique(IALS21_merged_cleaned_sal$nrrind_num)) # 12128
            # 
            # 
            # 
            # 
            # IALS21_merged_cleaned_sal$tinsal_cds
            # 
            # IALS21_merged_cleaned_sal$datprezent_dat
            
            
            
            
            # salary_count <- IALS21_merged_cleaned_sal[, .(
            #                 count = .N
            #               ), by = .(tinsal_cds, month = format(datprezent_dat, "%Y-%m"))]
            #               
            #               # View result
            #               View(salary_count)
            #               
            #               
            #               summary(salary_count)
            # 
            # 
            # 
            #  
            # # Step 1 - count total salary receipts per person across all months
            # total_per_person <- IALS21_merged_cleaned_sal[, .(total_received = .N), by = tinsal_cds]
            # 
            # # Step 2 - group by count and calculate percentage
            # result <- total_per_person[, .(persons = .N), by = total_received]
            # result[, pct := round(persons / sum(persons) * 100, 2)]
            # result[order(total_received)]
            # 



            
         





            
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
            
            
            
            length(unique(IALS21_merged_cleaned$tinsal_cds))
            NROW(IALS21_merged_cleaned$tinsal_cds)
            
            
            
            summary(IALS21_merged_cleaned)
            
            
            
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
            # IALS21_merged_cleaned_nace<-IALS21_merged_cleaned%>%
            #         dplyr::select(c(tinsal_cds,activity_cdc,sumven_cur))%>%
            #         dplyr::rename("nace_4"="activity_cdc")%>%
            #         ungroup()
            # 
            # 
            # IALS21_merged_cleaned_nace[, nace_2 := substr(nace_4, 1, 2)]
            # 
            # dict_nace <- IALS21_merged_cleaned_nace[
            #                                   IALS21_merged_cleaned_nace[, .I[which.max(sumven_cur)], by = tinsal_cds]$V1
            #                                 ][, .(tinsal_cds, nace_2)]
            
            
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
            
            # IALS21_merged_cleaned_regions<-IALS21_merged_cleaned%>%
            #                       dplyr::select(c(tinsal_cds,location_cdc,sumven_cur))%>%
            #                       ungroup()
            #                     
            # 
            # 
            # 
            # dict_location <- IALS21_merged_cleaned_regions[
            #                 IALS21_merged_cleaned_regions[, .I[which.max(sumven_cur)], by = tinsal_cds]$V1
            #               ][, .(tinsal_cds, location_cdc)]
            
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
            # # Correct check Ã¢ÂÂ count unique tinsal_cds per decile
            # IALS21_merged_cleaned_agg[, uniqueN(tinsal_cds), by = decile][order(decile)]
            # 
            # 
            # IALS21_merged_cleaned_agg[is.na(tinsal_cds), .N]
            # 
            
            
            summary(IALS21_merged_cleaned_agg)
            
            
            # sum(IALS21_merged_cleaned_agg$tax_withheld)/1e09 PIT collection
            # length(unique(IALS21_merged_cleaned_agg$tinsal_cds)) unique 1250901
            
            # 2.0 Remove objects ----------------------------------------------------------
            # # Or get a nicely formatted view of ALL objects in your environment, sorted by size
            # sort(sapply(ls(), function(x) object.size(get(x))), decreasing = TRUE) |> 
            #   format(units = "MB")
            
            
            keep_objects <- c("IALS21_merged_cleaned_agg")
            
            rm(list = setdiff(ls(), keep_objects))
            
            gc()
            
            
            saveRDS(IALS21_merged_cleaned_agg, file = "PIT_26092026.rds")
            
            
            

            
       # 2. EDA ---------------------------------------------------------------------


         
              ## ADD NACE
              
              
          library(dplyr)
            library(tibble)
            
            # 1. NACE section names 
            df_nace_names <- tribble(
              ~section, ~nace_description,
              "A", "Agriculture, forestry and fishing",
              "B", "Mining and quarrying",
              "C", "Manufacturing",
              "D", "Electricity, gas, steam and air conditioning supply",
              "E", "Water supply; sewerage; waste management and remediation activities",
              "F", "Construction",
              "G", "Wholesale and retail trade; repair of motor vehicles and motorcycles",
              "H", "Transportation and storage",
              "I", "Accommodation and food service activities",
              "J", "Information and communication",
              "K", "Financial and insurance activities",
              "L", "Real estate activities",
              "M", "Professional, scientific and technical activities",
              "N", "Administrative and support service activities",
              "O", "Public administration and defence; compulsory social security",
              "P", "Education",
              "Q", "Human health and social work activities",
              "R", "Arts, entertainment and recreation",
              "S", "Other service activities",
              "T", "Activities of households as employers; undifferentiated goods- and services-producing activities of households for own use",
              "U", "Activities of extraterritorial organisations and bodies",
              "Other", "Other"
            )
            
            # ââ 2. Division-to-section lookup (NACE Rev. 2, fully verified) ââââââââââââââ
            df_nace_lookup <- tribble(
              ~nace_2, ~section,
              # A â Agriculture, forestry and fishing
              "01", "A", "02", "A", "03", "A",
              # B â Mining and quarrying
              "05", "B", "06", "B", "07", "B", "08", "B", "09", "B",
              # C â Manufacturing
              "10", "C", "11", "C", "12", "C", "13", "C", "14", "C",
              "15", "C", "16", "C", "17", "C", "18", "C", "19", "C",
              "20", "C", "21", "C", "22", "C", "23", "C", "24", "C",
              "25", "C", "26", "C", "27", "C", "28", "C", "29", "C",
              "30", "C", "31", "C", "32", "C", "33", "C",
              # D â Electricity, gas, steam and air conditioning supply
              "35", "D",
              # E â Water supply; sewerage; waste management
              "36", "E", "37", "E", "38", "E", "39", "E",
              # F â Construction
              "41", "F", "42", "F", "43", "F",
              # G â Wholesale and retail trade
              "45", "G", "46", "G", "47", "G",
              # H â Transportation and storage
              "49", "H", "50", "H", "51", "H", "52", "H", "53", "H",
              # I â Accommodation and food service activities
              "55", "I", "56", "I",
              # J â Information and communication
              "58", "J", "59", "J", "60", "J", "61", "J", "62", "J", "63", "J",
              # K â Financial and insurance activities
              "64", "K", "65", "K", "66", "K",
              # L â Real estate activities
              "68", "L",
              # M â Professional, scientific and technical activities
              "69", "M", "70", "M", "71", "M", "72", "M", "73", "M", "74", "M", "75", "M",
              # N â Administrative and support service activities
              "77", "N", "78", "N", "79", "N", "80", "N", "81", "N", "82", "N",
              # O â Public administration and defence
              "84", "O",
              # P â Education
              "85", "P",
              # Q â Human health and social work activities
              "86", "Q", "87", "Q", "88", "Q",
              # R â Arts, entertainment and recreation
              "90", "R", "91", "R", "92", "R", "93", "R",
              # S â Other service activities
              "94", "S", "95", "S", "96", "S",
              # T â Activities of households as employers
              "97", "T", "98", "T",
              # U â Activities of extraterritorial organisations and bodies
              "99", "U"
            )
            
            
            
            #  3. Join to your main table 
            IALS21_merged_cleaned_agg <- IALS21_merged_cleaned_agg %>%
              mutate(nace_2 = as.character(nace_2)) %>%
              left_join(df_nace_lookup, by = "nace_2") %>%
              left_join(df_nace_names, by = "section") %>%
              mutate(
                section          = coalesce(section, "Other"),
                nace_description = coalesce(nace_description, "Other")
              )
            
            
            View(IALS21_merged_cleaned_agg)  
            
            

            # 2.1  By type of incomes ----------------------------------------------------
            
            # Aggregate by codsur_cdc, metrics as separate columns in million lei
            by_types_of_incomes <- IALS21_merged_cleaned_agg[, .(
              
              # Count
              n_records           = .N,
              n_tinsal_cds        = uniqueN(tinsal_cds, na.rm = TRUE),
              
              # Amounts in millions
              gross_income        = round(sum(gross_income,        na.rm = TRUE) / 1e06, 2),
              sumsc_p_cur_SAL     = round(sum(sumsc_p_cur_SAL,     na.rm = TRUE) / 1e06, 2),
              sumsc_m_cur_SAL     = round(sum(sumsc_m_cur_SAL,     na.rm = TRUE) / 1e06, 2),
              sumsc_sm_cur_SAL    = round(sum(sumsc_sm_cur_SAL,    na.rm = TRUE) / 1e06, 2),
              sumsc_n_cur_SAL     = round(sum(sumsc_n_cur_SAL,     na.rm = TRUE) / 1e06, 2),
              sumsc_h_cur_SAL     = round(sum(sumsc_h_cur_SAL,     na.rm = TRUE) / 1e06, 2),
              total_per_exemption = round(sum(total_per_exemption, na.rm = TRUE) / 1e06, 2),
              health_ssc          = round(sum(health_ssc,          na.rm = TRUE) / 1e06, 2),
              tax_withheld        = round(sum(tax_withheld,        na.rm = TRUE) / 1e06, 2),
              state_scc           = round(sum(state_scc,           na.rm = TRUE) / 1e06, 2),
              
              # Effective tax rate
              etr = round(
                sum(tax_withheld, na.rm = TRUE) / sum(gross_income, na.rm = TRUE),
                3
              )
              
            ), by = codsur_cdc]
            
            View(by_types_of_incomes)
            
            
            write.csv(by_types_of_incomes,"by_types_of_incomes_2025.csv")
            
            # 2.2  By NACE (labor+investment)----------------------------------------------------------------------
            
            by_types_of_nace <- IALS21_merged_cleaned_agg[, .(
              
              # Count
              n_records           = .N,
              n_tinsal_cds        = uniqueN(tinsal_cds, na.rm = TRUE),
              
              # Amounts in millions
              gross_income        = round(sum(gross_income,        na.rm = TRUE) / 1e06, 2),
              sumsc_p_cur_SAL     = round(sum(sumsc_p_cur_SAL,     na.rm = TRUE) / 1e06, 2),
              sumsc_m_cur_SAL     = round(sum(sumsc_m_cur_SAL,     na.rm = TRUE) / 1e06, 2),
              sumsc_sm_cur_SAL    = round(sum(sumsc_sm_cur_SAL,    na.rm = TRUE) / 1e06, 2),
              sumsc_n_cur_SAL     = round(sum(sumsc_n_cur_SAL,     na.rm = TRUE) / 1e06, 2),
              sumsc_h_cur_SAL     = round(sum(sumsc_h_cur_SAL,     na.rm = TRUE) / 1e06, 2),
              total_per_exemption = round(sum(total_per_exemption, na.rm = TRUE) / 1e06, 2),
              health_ssc          = round(sum(health_ssc,          na.rm = TRUE) / 1e06, 2),
              tax_withheld        = round(sum(tax_withheld,        na.rm = TRUE) / 1e06, 2),
              state_scc           = round(sum(state_scc,           na.rm = TRUE) / 1e06, 2),
              
              etr = round(
                sum(tax_withheld, na.rm = TRUE) / sum(gross_income, na.rm = TRUE), 2
              )
              
            ), by = .(section, nace_description)]
            
            View(by_types_of_nace)
            
            
            ## check with multiple taxpayers
            
            # 
            # # See the difference per group
            # by_types_of_nace[, diff := n_records - n_tinsal_cds]
            # View(by_types_of_nace[diff > 0])
            
            
            
            
            # 2.3  Only labor --------------------------------------------------------------
            
            by_types_of_nace <- IALS21_merged_cleaned_agg[codsur_cdc == "SAL", .(
              
              # Count
              n_records           = .N,
              n_tinsal_cds        = uniqueN(tinsal_cds, na.rm = TRUE),
              
              # Amounts in millions
              gross_income        = round(sum(gross_income,        na.rm = TRUE) / 1e06, 2),
              sumsc_p_cur_SAL     = round(sum(sumsc_p_cur_SAL,     na.rm = TRUE) / 1e06, 2),
              sumsc_m_cur_SAL     = round(sum(sumsc_m_cur_SAL,     na.rm = TRUE) / 1e06, 2),
              sumsc_sm_cur_SAL    = round(sum(sumsc_sm_cur_SAL,    na.rm = TRUE) / 1e06, 2),
              sumsc_n_cur_SAL     = round(sum(sumsc_n_cur_SAL,     na.rm = TRUE) / 1e06, 2),
              sumsc_h_cur_SAL     = round(sum(sumsc_h_cur_SAL,     na.rm = TRUE) / 1e06, 2),
              total_per_exemption = round(sum(total_per_exemption, na.rm = TRUE) / 1e06, 2),
              health_ssc          = round(sum(health_ssc,          na.rm = TRUE) / 1e06, 2),
              tax_withheld        = round(sum(tax_withheld,        na.rm = TRUE) / 1e06, 2),
              state_scc           = round(sum(state_scc,           na.rm = TRUE) / 1e06, 2),
              
              # Effective tax rate
              etr = round(
                sum(tax_withheld, na.rm = TRUE) / sum(gross_income, na.rm = TRUE),
                2
              )
              
            ), by = .(section, nace_description)]  # <- fixed
            
            View(by_types_of_nace)
            
            
            write.csv(by_types_of_nace,"by_types_of_nace.csv")
            
            # 2.3 Regions ----------------------------------------------------------------------
            
            by_types_of_regions <- IALS21_merged_cleaned_agg[codsur_cdc == "SAL", .(
              
              n_records           = .N,
              n_tinsal_cds        = uniqueN(tinsal_cds, na.rm = TRUE),
              
              gross_income        = round(sum(gross_income,        na.rm = TRUE) / 1e06, 2),
              sumsc_p_cur_SAL     = round(sum(sumsc_p_cur_SAL,     na.rm = TRUE) / 1e06, 2),
              sumsc_m_cur_SAL     = round(sum(sumsc_m_cur_SAL,     na.rm = TRUE) / 1e06, 2),
              sumsc_sm_cur_SAL    = round(sum(sumsc_sm_cur_SAL,    na.rm = TRUE) / 1e06, 2),
              sumsc_n_cur_SAL     = round(sum(sumsc_n_cur_SAL,     na.rm = TRUE) / 1e06, 2),
              sumsc_h_cur_SAL     = round(sum(sumsc_h_cur_SAL,     na.rm = TRUE) / 1e06, 2),
              total_per_exemption = round(sum(total_per_exemption, na.rm = TRUE) / 1e06, 2),
              health_ssc          = round(sum(health_ssc,          na.rm = TRUE) / 1e06, 2),
              tax_withheld        = round(sum(tax_withheld,        na.rm = TRUE) / 1e06, 2),
              state_scc           = round(sum(state_scc,           na.rm = TRUE) / 1e06, 2),
              
              etr = round(
                sum(tax_withheld, na.rm = TRUE) / sum(gross_income, na.rm = TRUE), 2
              )
              
            ), by = location_cdc]
            
            View(by_types_of_regions)
            
            
            
            
            
            # 2.4  Above 1 million on whole income -----------------------------------------------------
            
            above_1_mil<-IALS21_merged_cleaned_agg%>%
              select(tinsal_cds,gross_income,tax_withheld)%>%
              group_by(tinsal_cds)%>%
              summarise(gross_income=sum(gross_income,na.rm = TRUE),
                        tax_withheld=sum(tax_withheld,na.rm = TRUE)
              )%>%
              filter(gross_income>1000000)
            
            sum(above_1_mil$gross_income)/1e06
            sum(above_1_mil$tax_withheld)/1e06
            
            View(above_1_mil)
            
            NROW(above_1_mil)
            
            # 2.5  Above 1 million on wages -----------------------------------------------------
            
            above_1_mil<-IALS21_merged_cleaned_agg%>%
              select(tinsal_cds,codsur_cdc,gross_income,tax_withheld)%>%
              filter(codsur_cdc=="SAL")%>%
              group_by(tinsal_cds)%>%
              summarise(gross_income=sum(gross_income,na.rm = TRUE),
                        tax_withheld=sum(tax_withheld,na.rm = TRUE)
              )%>%
              filter(gross_income>1000000)
            
            sum(above_1_mil$gross_income)/1e06
            sum(above_1_mil$tax_withheld)/1e06
            
            View(above_1_mil)
            
            
            # 2.6  Above 1 million on tax base -----------------------------------------------------
            
            above_1_mil <- IALS21_merged_cleaned_agg %>%
              select(tinsal_cds, codsur_cdc, gross_income, tax_withheld,
                     total_per_exemption, health_ssc, state_scc) %>%
              filter(codsur_cdc == "SAL") %>%
              group_by(tinsal_cds) %>%
              summarise(
                gross_income        = sum(gross_income, na.rm = TRUE),
                tax_base            = sum(gross_income, na.rm = TRUE) - 
                  (sum(total_per_exemption, na.rm = TRUE) + 
                     sum(health_ssc, na.rm = TRUE) + 
                     sum(state_scc, na.rm = TRUE)),
                tax_withheld        = sum(tax_withheld, na.rm = TRUE)
              ) %>%
              filter(tax_base > 1000000)
            
            sum(above_1_mil$gross_income) / 1e06
            sum(above_1_mil$tax_withheld) / 1e06
            
            
            View(above_1_mil)
            
            
            
            
            # 2.7  Heat Map ----------------------------------------------------------------
      

            
                 # 1. Prepare data --
            
            income_structure_base <- as.data.table(copy(IALS21_merged_cleaned_agg))
            
            
            # 2. Check required columns --
            
            needed_cols <- c(
              "decile",
              "codsur_cdc",
              "gross_income"
            )
            
            missing_cols <- setdiff(needed_cols, names(income_structure_base))
            
            if (length(missing_cols) > 0) {
              stop(
                "Missing required columns in IALS21_merged_cleaned_agg: ",
                paste(missing_cols, collapse = ", ")
              )
            }
            
            
            # 3. Clean variables ---
            
            income_structure_base[
              ,
              gross_income := suppressWarnings(as.numeric(gross_income))
            ]
            
            income_structure_base[
              is.na(gross_income),
              gross_income := 0
            ]
            
            income_structure_base[
              ,
              codsur_cdc := as.character(codsur_cdc)
            ]
            
            income_structure_base[
              ,
              decile := as.integer(decile)
            ]
            
            
            # 4. Aggregate gross income by decile and income type --
            
            income_structure_decile_codsur <- income_structure_base[
              ,
              .(
                total_income = sum(gross_income, na.rm = TRUE)
              ),
              by = .(
                decile,
                codsur_cdc
              )
            ]
            
            
            # 5. Add total income by decile and shares --
            
            decile_income_totals <- income_structure_decile_codsur[
              ,
              .(
                decile_total_income = sum(total_income, na.rm = TRUE)
              ),
              by = decile
            ]
            
            income_structure_decile_codsur <- merge(
              income_structure_decile_codsur,
              decile_income_totals,
              by = "decile",
              all.x = TRUE
            )
            
            income_structure_decile_codsur[
              ,
              income_share := data.table::fifelse(
                decile_total_income > 0,
                total_income / decile_total_income,
                NA_real_
              )
            ]
            
            income_structure_decile_codsur[
              ,
              `:=`(
                total_income_mil = round(total_income / 1e06, 1),
                income_share_pct = round(income_share * 100, 1)
              )
            ]
            
            
            # 6. Remove zero-income rows ---
            
            income_structure_decile_codsur <- income_structure_decile_codsur[
              total_income > 0
            ]
            
            
            # 7. Order income types by total income ---
            
            income_type_order <- income_structure_decile_codsur[
              ,
              .(
                income_total_all_deciles = sum(total_income, na.rm = TRUE)
              ),
              by = codsur_cdc
            ][
              order(-income_total_all_deciles),
              codsur_cdc
            ]
            
            income_structure_decile_codsur[
              ,
              codsur_cdc := factor(
                codsur_cdc,
                levels = rev(income_type_order)
              )
            ]
            
            
            # 8. Output table ---
            
            income_structure_decile_codsur_tbl <- income_structure_decile_codsur[
              ,
              .(
                decile,
                codsur_cdc,
                total_income,
                total_income_mil,
                decile_total_income,
                income_share_pct
              )
            ][
              order(decile, -income_share_pct)
            ]
            
            cat("\n================ GROSS INCOME STRUCTURE BY DECILE AND CODSUR ================\n")
            print(income_structure_decile_codsur_tbl)
            
            
            # 9. Optional: filter small income types for readability --
            
            min_share_to_show <- 0
            
            income_types_to_plot <- income_structure_decile_codsur[
              income_share_pct >= min_share_to_show,
              unique(as.character(codsur_cdc))
            ]
            
            income_structure_decile_codsur_plot <- income_structure_decile_codsur[
              as.character(codsur_cdc) %in% income_types_to_plot
            ] %>%
              as.data.frame() %>%
              dplyr::mutate(
                decile = as.factor(decile),
                label_text = paste0(round(income_share_pct, 1), "%"),
                label_color = "white"   # ALL labels white
              )
            
            
            # 10. Heatmap ---
            
            income_structure_decile_codsur_hm_gg <- ggplot(
              income_structure_decile_codsur_plot,
              aes(
                x = decile,
                y = codsur_cdc,
                fill = income_share_pct
              )
            ) +
              geom_tile(color = "white", linewidth = 0.4) +
              geom_text(
                aes(label = label_text),
                color = "white",        # force all text white
                size = 3.5,             # slightly bigger
                fontface = "bold"
              ) +
              scale_fill_viridis_c(
                option = "viridis",
                labels = function(x) paste0(x, "%"),
                name = "Income share"
              ) +
              labs(
                title = "Structure of Gross Income by Decile Groups",
                subtitle = "Income type defined by codsur_cdc",
                x = "Decile group",
                y = "Income type: codsur_cdc"
              ) +
              theme_minimal(base_size = 12) +
              theme(
                plot.title = element_text(face = "bold", size = 16),
                plot.subtitle = element_text(size = 10),
                axis.title = element_text(face = "bold"),
                axis.text.x = element_text(size = 10),
                axis.text.y = element_text(size = 8),
                panel.grid = element_blank(),
                legend.position = "right"
              )
            
            print(income_structure_decile_codsur_hm_gg)
            
            
            # 11. Optional save ---
            
            ggsave(
              filename = "income_structure_decile_codsur_hm_gg.png",
              plot = income_structure_decile_codsur_hm_gg,
              width = 13,
              height = 10,
              dpi = 300
            )          
            
            
            
            
            
            
            
            
            
            
            
            
            





# Load necessary libraries
# Load necessary libraries
library(dplyr)
library(tidyr)
library(flextable)
library(officer)
library(readxl)
library(tidyverse)
library(readr)
library(VIM)               
library(openxlsx)
library(naniar)
library(data.table)
#gg_miss_var(don)

options(scipen = 999)

# Function to calculate percentage difference at aggregate level
calculate_aggregated_percentage_diff <- function(df, column1, column2) {
  
  # Check if columns exist
  if (!(column1 %in% names(df)) | !(column2 %in% names(df))) {
    return(paste("Error: One or both columns (", column1, ", ", column2, ") do not exist in the dataset."))
  }
  
  # Aggregate sums for the two columns
  aggregated_sums <- df %>%
    dplyr::summarise(
      total_col1 = sum(.data[[column1]], na.rm = TRUE),
      total_col2 = sum(.data[[column2]], na.rm = TRUE)
    )
  
  # Extract summed values
  total_col1 <- aggregated_sums$total_col1
  total_col2 <- aggregated_sums$total_col2
  
  # Handle division by zero
  if (total_col2 == 0) {
    return("Error: Division by zero. The sum of column2 is zero, making percentage difference undefined.")
  }
  
  # Calculate percentage difference
  percentage_diff <- ((total_col1 - total_col2) / total_col2) * 100
  
  # Return formatted result
  return(paste("The aggregated percentage difference between", column1, "and", column2, "is:", round(percentage_diff, 2), "%."))
}


convert_second_column_to_character_fun <- function(...) {
  # Get the names of the data frames passed as arguments
  df_names <- as.list(match.call())[-1]
  
  # Iterate over each data frame name
  for (df_name in df_names) {
    # Get the data frame by its name
    df <- get(df_name)
    
    # Check if the data frame is not empty
    if (nrow(df) > 0) {
      # Convert the first column to character format
      df[[2]] <- as.character(df[[2]])
    }
    
    # Assign the modified data frame back to its original name
    assign(df_name, df, envir = .GlobalEnv)
  }
}














# 2.CET 18 ----------------------------------------------------------------


library(readxl)
CET18_2025 <- read_excel("Data/Info PIT 22.06.2026/CET/CET18_2025.xlsx")%>%
  data.table()

            # 1.Raw data --------------------------------------------------------------
            
            unique(CET18_2025$tippers_cdn)
            unique(CET18_2025$sts_office)
            unique(CET18_2025$a4_tara)
            unique(CET18_2025$a5_tara)
            unique(CET18_2025$location)
            unique(CET18_2025$block)
            unique(CET18_2025$message_ind)
            unique(CET18_2025$message_ind)
            
            # Checking unique id
            length(unique(CET18_2025$`Numele, prenumele persoanei`)) #new-189065                old-188843
            length(unique(CET18_2025$`IDNP codificat`)) # Tax Identification Number of a legal entity or individual ? 188865
            length(unique(CET18_2025$preceompl_id)) # What is meaning of this code ? new-156957     old-162858
            
            
            
            # Duplites in data 
            duplicates_code_fiscal <- CET18_2025[duplicated(CET18_2025$`IDNP codificat`), ]
            
            View(duplicates_code_fiscal)
            
            
            # 2,EDA -------------------------------------------------------------------
            
            
            CET18_2025<-CET18_2025%>%data.table()
            
            
            length(unique(CET18_2025$`IDNP codificat`)) #new data 189065 old  data188865
            NROW(CET18_2025)
            
            
            CET18_2025 <- unique(CET18_2025, by = "IDNP codificat")
            
            sum(CET18_2025$c5c4)/1e06 # NEW 2954.791   OLD-2176.989 MIL
            sum(CET18_2025$h7c4)/1e06 # NEW 2.282714  OLD-3.528476 MIL
            sum(CET18_2025$h8c4)/1e06 # 0.00375
            
            
            
            library(dplyr)
            library(tidyr)
            
            summary_table_cet18 <- CET18_2025 %>%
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
            
            View(summary_table_cet18)
            
            
            write_xlsx(summary_table_cet18, "summary_table_cet18.xlsx")
            
            
            # 2.Aggregate sum of all data ---------------------------------------------
            
            #  Block 2: CET18_2025 
            
            # Get all numeric columns
            numeric_cols <- names(CET18_2025)[sapply(CET18_2025, is.numeric)]
            
            # Sum all numeric columns (grand total, no grouping)
            CET18_2025_sum <- CET18_2025[, lapply(.SD, sum, na.rm = TRUE),
                                         .SDcols = numeric_cols]
            
            # Pivot longer
            CET18_2025_long <- melt(
              CET18_2025_sum,      # FIXED: was form_CET18_only_sum
              measure.vars  = numeric_cols,
              variable.name = "metric",
              value.name    = "value"
            )
            
            # Divide by 1e06 and round
            CET18_2025_long[, value := round(value / 1e09, 2)]
            
            print(CET18_2025_long)
            
            
            # Total PIT for budget new-655 MIL         old-f8  418.83 MIL
            # Total PIT for budget NEW-109 MIL         old- j4  44.93 MIL
            #  655+109= 714 MIL
            
            # Explanation
            
            
            # Explanation
            
            # The CET18 form is Moldova's Individual Income Tax Return, used to declare all sources of income
            # and calculate the final Personal Income Tax (PIT) obligation. It covers different income types -
            # wages, capital gains, dividends, interest, royalties, rental income, and foreign income - for both
            # residents and non-residents. For each income source, the form records how much tax was already
            # withheld by the employer or payer (Column 4) and how much the taxpayer paid independently (F7/J3).
            # These amounts are subtracted from the gross tax calculated to arrive at the true net liability.
            # The key outcome of the form is F8 (for residents) or J4 (for non-residents) - this is the final
            # amount still owed to the government budget that has not yet been collected. If this number is
            # positive, the taxpayer has a new active obligation to pay. If instead F9/J5 is filled, it means
            # the taxpayer overpaid and is entitled to a refund. In short, most of the tax is usually already
            # collected through employer withholding - the form simply settles whatever remains.
            
            # The CET18 form calculates the final tax obligation through a chain of formulas:
            # F8 = (F5 - C5 col.4) - F7, where F5 is the gross tax on total taxable income, C5 col.4 is the
            # total tax withheld at source by all payers, and F7 is the total tax paid independently by the
            # taxpayer. While the form does collect income broken down by source (wages, capital gains,
            # dividends, rental income, foreign income, etc.), by the time the calculation reaches F8, all
            # figures have been collapsed into single aggregate totals. As a result, F8 represents one final
            # number with no attribution to any specific income source, making it impossible to directly
            # identify which source of income generated the remaining tax obligation without conducting a
            # manual line-by-line analysis of each income category and comparing declared income against
            # the tax withheld at source in Column 4.
            
            
            # IDs present in BOTH tables
            length(intersect(IALS21_merged_cleaned_agg$tinsal_cds, CET18_2025$`IDNP codificat`)) #new-182560     old-173007
            
            # Count of common IDs
            cat("Common IDs:", length(intersect(IALS21_merged_cleaned_agg$tinsal_cds, CET18_2025$`IDNP codificat`)), "\n")
            
            # IDs in agg but NOT in form_CET18
            cat("In agg only:", length(setdiff(IALS21_merged_cleaned_agg$tinsal_cds, CET18_2025$`IDNP codificat`)), "\n")
            
            # IDs in form_CET18 but NOT in agg
            cat("In form_CET18 only:", length(setdiff( CET18_2025$`IDNP codificat`, IALS21_merged_cleaned_agg$tinsal_cds)), "\n")
            
            
            summary(CET18_2025)
            
            
            
            
       
            
            
            
            
            # 3.Comparison of IALS21 and CET18 -----------------------------------------
                  # 3.1 Taxpayers which are not present in the IALS21 ---------------------------
            
                    # Keep only IDs that are in form_CET18 but NOT in agg
                    form_CET18_only <- CET18_2025[
                      !`IDNP codificat` %in% IALS21_merged_cleaned_agg$tinsal_cds
                    ]
                    
                    cat("Rows:", nrow(form_CET18_only), "\n")  # new 6505  old-15858 ID
            
            
            
                        
                        #Checking sum
                        
                        # Get all numeric columns
                        numeric_cols <- names(form_CET18_only)[sapply(form_CET18_only, is.numeric)]
                        
                        # Sum all numeric columns (grand total, no grouping)
                        form_CET18_only_sum <- form_CET18_only[, lapply(.SD, sum, na.rm = TRUE),
                                                               .SDcols = numeric_cols]
                        
                        # Pivot longer
                        form_CET18_only_long <- melt(
                          form_CET18_only_sum,
                          measure.vars  = numeric_cols,
                          variable.name = "metric",
                          value.name    = "value"
                        )
                        
                        # Divide by 1e06 and round
                        form_CET18_only_long[, value := round(value / 1e06, 2)]
                        
                        print(form_CET18_only_long)
            
            
            # Total PIT for budget f8 new 142.51 MIL        old f8  123.49 MIL
            # Total PIT for budget J4 new 17.8 MIL  j4  9.20 MIL
            # Total PIT which is not capture is new 160 MIL          old 132.7 this is 1.8 pct 
            # 6505 taxpayers
            
         
            
            form_CET18_only_select <- form_CET18_only %>%
              dplyr::select(-c("dln_cds", "per_cdc", "anul_num", "tippers_cdn", 
                               "datprezent_dat", "sts_office_cdc", "a4_tara_cdc", "a5_tara_cdc", 
                               "location_cdc", "location_ttl", "message_ind", "preceompl_id_cds", 
                               "tinsot coditicat"))  # fixed typo here
            
            
            ###  Za sega ovoj pristap go koristam koj ne gi opfaka strancite
            
            
            
            # 
            # library(dplyr)
            # library(tidyr)
            # 
            # pivot_cols <- c(
            #   "c1c3", "c1c4", "c2c3", "c2c4", "c311c3", "c311c4", "c31c3", "c31c4",
            #   "c321c3", "c321c4", "c322c3", "c322c4", "c32c3", "c32c4", "c3c3", "c3c4",
            #   "c4c3", "c4c4", "c5c3", "c5c4"
            # )
            # 
            # base_long <- form_CET18_only_select %>%
            #   dplyr::select(`Cod fiscal`, dplyr::all_of(pivot_cols)) %>%
            #   tidyr::pivot_longer(
            #     cols = dplyr::all_of(pivot_cols),
            #     names_to = "metric_full",
            #     values_to = "value"
            #   ) %>%
            #   dplyr::mutate(
            #     metric = sub("c[34]$", "", metric_full),
            #     type   = sub("^.*(c[34])$", "\\1", metric_full)
            #   ) %>%
            #   tidyr::pivot_wider(
            #     id_cols = c(`Cod fiscal`, metric),
            #     names_from = type,
            #     values_from = value
            #   )
            # 
            # once_part <- form_CET18_only_select %>%
            #   dplyr::select(`Cod fiscal`, d1, d2, d3, d4, d5, d6, d7, de, f1, f2, f3, f4, f5, f6, f7, f8, f9)
            # 
            # form_CET18_final <- base_long %>%
            #   dplyr::left_join(once_part, by = "Cod fiscal") %>%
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
            #   )
            # 
            # View(form_CET18_final)
            # 
            
            # Finala so rezidenti i nerezidenti !!!
            ## ova e napraveno i finilziirani no ne se koristi poradi toa sto poveketo danocni obrznici se veke opateni a tie sto ne se opfateni imaat agregirani danocni obvrski i ne se znae  
            # kade pripagaat odnosno na koja grupa se odensvua bruto dohodot
            
           
            
            names(form_CET18_only_select) <- gsub("_cur", "", names(form_CET18_only_select))
            
            
           
            # 1. D block: c-variables
           
            c_cols <- c(
              "c1c3", "c1c4", "c2c3", "c2c4", "c311c3", "c311c4", "c31c3", "c31c4",
              "c321c3", "c321c4", "c322c3", "c322c4", "c32c3", "c32c4", "c3c3", "c3c4",
              "c4c3", "c4c4", "c5c3", "c5c4"
            )
            
            d_block <- form_CET18_only_select %>%
              dplyr::select(`IDNP codificat`, dplyr::all_of(c_cols)) %>%
              tidyr::pivot_longer(
                cols = dplyr::all_of(c_cols),
                names_to = "metric_full",
                values_to = "value"
              ) %>%
              dplyr::mutate(
                metric = sub("c[34]$", "", metric_full),
                type   = sub("^.*(c[34])$", "\\1", metric_full),
                block  = "D"
              ) %>%
              tidyr::pivot_wider(
                id_cols    = c(`IDNP codificat`, metric, block),
                names_from = type,
                values_from = value
              ) %>%
              dplyr::left_join(
                form_CET18_only_select %>%
                  dplyr::select(`IDNP codificat`, d1, d2, d3, d4, d5, d6, d7, de, f1, f2, f3, f4, f5, f6, f7, f8, f9),
                by = "IDNP codificat"
              ) %>%
              dplyr::mutate(
                d1 = ifelse(metric == "c1", d1, NA),
                d2 = ifelse(metric == "c1", d2, NA),
                d3 = ifelse(metric == "c1", d3, NA),
                d4 = ifelse(metric == "c1", d4, NA),
                d5 = ifelse(metric == "c1", d5, NA),
                d6 = ifelse(metric == "c1", d6, NA),
                d7 = ifelse(metric == "c1", d7, NA),
                de = ifelse(metric == "c5", de, NA),
                f1 = ifelse(metric == "c5", f1, NA),
                f2 = ifelse(metric == "c5", f2, NA),
                f3 = ifelse(metric == "c5", f3, NA),
                f4 = ifelse(metric == "c5", f4, NA),
                f5 = ifelse(metric == "c5", f5, NA),
                f6 = ifelse(metric == "c5", f6, NA),
                f7 = ifelse(metric == "c5", f7, NA),
                f8 = ifelse(metric == "c5", f8, NA),
                f9 = ifelse(metric == "c5", f9, NA)
              ) %>%
              dplyr::select(`IDNP codificat`, block, metric, c3, c4, d1, d2, d3, d4, d5, d6, d7, de, f1, f2, f3, f4, f5, f6, f7, f8, f9)
            
           
            # 2. F block: h-variables
          
            h_cols <- c(
              "h1c3", "h1c4", "h2c3", "h2c4", "h3c3", "h3c4", "h4c3", "h4c4",
              "h5c3", "h5c4", "h6c3", "h6c4", "h7c3", "h7c4", "h8c3", "h8c4"
            )
            
            f_block <- form_CET18_only_select %>%
              dplyr::select(`IDNP codificat`, dplyr::all_of(h_cols)) %>%
              tidyr::pivot_longer(
                cols = dplyr::all_of(h_cols),
                names_to = "metric_full",
                values_to = "value"
              ) %>%
              dplyr::mutate(
                metric = sub("c[34]$", "", metric_full),
                type   = sub("^.*(c[34])$", "\\1", metric_full),
                block  = "F"
              ) %>%
              tidyr::pivot_wider(
                id_cols    = c(`IDNP codificat`, metric, block),
                names_from = type,
                values_from = value
              ) %>%
              dplyr::left_join(
                form_CET18_only_select %>%
                  dplyr::select(`IDNP codificat`, j1, j2, j3, j4, j5),
                by = "IDNP codificat"
              ) %>%
              dplyr::mutate(
                j1 = ifelse(metric == "h5", j1, NA),
                j2 = ifelse(metric == "h5", j2, NA),
                j3 = ifelse(metric == "h5", j3, NA),
                j4 = ifelse(metric == "h5", j4, NA),
                j5 = ifelse(metric == "h5", j5, NA)
              ) %>%
              dplyr::mutate(
                d1 = NA_real_, d2 = NA_real_, d3 = NA_real_, d4 = NA_real_, d5 = NA_real_,
                d6 = NA_real_, d7 = NA_real_, de = NA_real_,
                f1 = NA_real_, f2 = NA_real_, f3 = NA_real_, f4 = NA_real_, f5 = NA_real_,
                f6 = NA_real_, f7 = NA_real_, f8 = NA_real_, f9 = NA_real_
              ) %>%
              dplyr::select(`IDNP codificat`, block, metric, c3, c4, d1, d2, d3, d4, d5, d6, d7, de, f1, f2, f3, f4, f5, f6, f7, f8, f9, j1, j2, j3, j4, j5)
            
          
            # 3. Add missing j columns to D block
    
            d_block <- d_block %>%
              dplyr::mutate(
                j1 = NA_real_, j2 = NA_real_, j3 = NA_real_, j4 = NA_real_, j5 = NA_real_
              )
            
         
            # 4. Final table
           
            form_CET18_final <- dplyr::bind_rows(d_block, f_block) %>%
              dplyr::select(`IDNP codificat`, block, metric, c3, c4, d1, d2, d3, d4, d5, d6, d7, de,
                            f1, f2, f3, f4, f5, f6, f7, f8, f9, j1, j2, j3, j4, j5)
            
            View(form_CET18_final)
            
            
            
            
            
            
            
            
            
            
            
                  # 3.2 Test based on single taxpayer  ---------------------------------------------------------------------

            # Keep only IDs that are in BOTH form_CET18 AND agg
            form_CET18_same_id <- CET18_2025[
              `IDNP codificat` %in% IALS21_merged_cleaned_agg$tinsal_cds
            ]
            
            cat("Rows:", nrow(form_CET18_only), "\n")
            
            
            
            
            
            common_ids <- data.frame(
              IDNP = intersect(IALS21_merged_cleaned_agg$tinsal_cds, CET18_2025$`IDNP codificat`)
            )
            print(common_ids)
            
            
            
       

            
            
            

# 4.Save RDS --------------------------------------------------------------


            
            saveRDS(
              IALS21_merged_cleaned_agg,
              file = "Data/PIT_12092026.rds"
            )            
            
            
            
# 3.TAXI ------------------------------------------------------------------

            # Presumptive tax or Lump-Sum Tax
            
       
            
            library(readxl)
            taxi18_raw <- read_excel("Data/Info PIT 22.06.2026/TAXI/TAXI18_2025.xls", 
                                      sheet = "taxi_parte generala", range = "A2:U4897")
            
                 
            
            length(unique(taxi18_raw$`IDNO codificat`))
            
            
            
            taxi18_raw_sal<-read_excel("Data/Info PIT 22.06.2026/TAXI/TAXI18_2025.xls", 
                                       sheet = "TAXI18_TABEL CU SALARIATI", range = "A4:J50069")
            
            
            
            length(unique(taxi18_raw_sal$`IDNO codificat`)) #247
            length(unique(taxi18_raw_sal$`t1c3_IDNP codificat`)) #7866
            
            
            sum(taxi18_raw_sal$t1c8_cur)/1e09
              
            
            
            
            
            #Checking sum
            
            # Get all numeric columns
            # Ensure the object is a data.table
            library(data.table)
            setDT(taxi18_raw_sal)
            
            # Check column types
            str(taxi18_raw_sal)
            
            # Convert columns to numeric if needed (adjust column names as appropriate)
            cols_to_convert <- names(taxi18_raw_sal)[sapply(taxi18_raw_sal, function(x) is.character(x) || is.factor(x))]
            taxi18_raw_sal[, (cols_to_convert) := lapply(.SD, as.numeric), .SDcols = cols_to_convert]
            
            # Get all numeric columns
            numeric_cols <- names(taxi18_raw_sal)[sapply(taxi18_raw_sal, is.numeric)]
            
            # Verify numeric_cols is not empty before proceeding
            print(numeric_cols)
            
            
            
            # Convert to data.table
            library(data.table)
            setDT(taxi18_raw_sal)
            
            # Get all numeric columns
            numeric_cols <- names(taxi18_raw_sal)[sapply(taxi18_raw_sal, is.numeric)]
            
            # Sum all numeric columns (grand total, no grouping)
            form_TAXI18_only_sum <- taxi18_raw_sal[, lapply(.SD, sum, na.rm = TRUE),
                                                   .SDcols = numeric_cols]
            
            # Pivot longer
            form_TAXI18_only_long <- melt(
              form_TAXI18_only_sum,
              measure.vars  = numeric_cols,
              variable.name = "metric",
              value.name    = "value"
            )
            
            # Divide by 1e06 and round
            form_TAXI18_only_long[, value := round(value / 1e06, 2)]
            
            print(form_TAXI18_only_long)
            
            
            
            
            library(dplyr)
            library(tidyr)
            
            summary_table <- taxi18_raw_sal %>%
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
            
            View(summary_table)
            
            
            
            write_xlsx(summary_table, "taxi18_raw_sal.xlsx")
            
            
            
# II.Business income ------------------------------------------------------
          
            # Summary:
            #  1. UNIF-21 now is changed UNIF-25 - A NEW TAX FORM IS NEEDED
            #  2. VEN-12 different template 
            #  3. UI-17 NEW FORM
            #  4. DAP-24 - A NEW TAX FORM IS NEEDED
            #  5. Taxi18 different template 
            
            #  6. Form AI17 - Missing
            #  7. Form DAJ17 -Missing
            #  8. Form DASS19- Missing
            


            
            
            
            
            
            # 4.UNIF21 Form-Unified Tax Report (Farmers)  -------------------------------------------------------------------------
            
            form_unif21<-read_excel("Data/UNIF VEN DAJ DASS/UNIF21.xlsx", sheet = "UNIF21_tabel general_total  (2", skip = 5)
            
            
            # 010 Profit (losses) obtained in the management period until taxation (row 0101-0102)/------------------------------------
            
            sum_result <- form_unif21 %>%
              dplyr::select("...1",
                            "t1r010","t1r0101","t1r0102") %>%  # Select necessary columns
              dplyr::mutate(tot_t1r010_calc =t1r0101- t1r0102) %>%
              dplyr::mutate(diff=round(tot_t1r010_calc-t1r010,0))
            
            # Function to calculate average percentage difference with error handling
            percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"t1r010", "tot_t1r010_calc")  # Pass actual column names
            print(percentage_diff_result)  
            
            # [1] "The aggregated percentage difference between t1r010 and tot_t1r010_calc is: -0.04 %."
            
            # 040-Income (losses) obtained in the fiscal period, taking into account adjustments (increases/decreases) (row 010 + row 020 - row 030)/ --------
            
            sum_result <- form_unif21 %>%
              dplyr::select("...1",
                            "t1r010","t1r020","t1r030","t1r040") %>%  # Select necessary columns
              dplyr::mutate(tot_t1r040_calc =t1r010+t1r020-t1r030) %>%
              dplyr::mutate(diff=round(tot_t1r040_calc-t1r040,0))
            
            # Function to calculate average percentage difference with error handling
            percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"t1r040", "tot_t1r040_calc")  # Pass actual column names
            print(percentage_diff_result)  
            
            
            # 050-The amount of expenses related to donations for philanthropic purposes and sponsorship for the benefit of the organizations specified in art.36 of the Fiscal Code, within the established limits------------------------------------------------------------
            
            
            sum_result <- form_unif21 %>%
              dplyr::select("...1",
                            "t1r040","t1r050","t1r060")%>%  # Select necessary columns
              dplyr::mutate(etr =t1r050/t1r040) 
            # %>%
            #   dplyr::mutate(tot_t1r040_calc =t1r010+t1r020-t1r030) %>%
            #   dplyr::mutate(diff=round(tot_t1r040_calc-t1r040,0))
            # 
            # # Function to calculate average percentage difference with error handling
            # percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"t1r040", "tot_t1r040_calc")  # Pass actual column names
            # print(percentage_diff_result)  
            
            
            # 060-The amount of expenses related to donations for philanthropic purposes and sponsorship for the benefit of the organizations specified in art.36 of the Fiscal Code, within the established limits------------------------------------------------------------
            
            sum_result <- form_unif21 %>%
              dplyr::select("...1",
                            "t1r040","t1r050","t1r060")%>%  # Select necessary columns
              dplyr::mutate(tot_t1r040_calc =t1r010+t1r020-t1r030) %>%
              dplyr::mutate(diff=round(tot_t1r040_calc-t1r040,0))     
            
            View(sum_result)
            
            
            # 070 The amount of taxable income without taking into account the tax losses of previous years (row 040 - row 050 - row 060 - row 0701) (only the result is indicated
            # positive, and in case of calculating a negative indicator it is to be reflected in line 100)
            
            
            sum_result <- form_unif21 %>%
              dplyr::select("...1",
                            "t1r040","t1r050","t1r060","t1r0701","t1r070")%>%  # Select necessary columns
              dplyr::mutate(tot_t1r170_calc = ifelse(t1r040-t1r050-t1r060-t1r0701<0,0,t1r040-t1r050-t1r060-t1r0701)) %>%
              dplyr::mutate(diff=round(tot_t1r170_calc-t1r070,0))
            
            View(sum_result)
            
            # Function to calculate average percentage difference with error handling
            percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"t1r070", "tot_t1r170_calc")  # Pass actual column names
            print(percentage_diff_result)  
            
            # [1] "The aggregated percentage difference between t1r070 and tot_t1r170_calc is: -0.03 %."
            
            
            # 0901-Amount of taxable income until the application of tax incentives (row 070 - row 080) --------
            
            
            sum_result <- form_unif21 %>%
              dplyr::select("...1",
                            "t1r070","t1r080","t1r0901")%>%  # Select necessary columns
              dplyr::mutate(tot_t1r0901_calc =t1r070-t1r080) %>%
              dplyr::mutate(diff=round(tot_t1r0901_calc-t1r0901,0))
            
            View(sum_result)
            
            # Function to calculate average percentage difference with error handling
            percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"t1r0901", "tot_t1r0901_calc")  # Pass actual column names
            print(percentage_diff_result)  
            
            # [1] "The aggregated percentage difference between t1r0901 and tot_t1r0901_calc is: -0.01 %."
            
            
            # 090 Amount of taxable income (row 0901 - row 0902) --------------------------------
            
            
            sum_result <- form_unif21 %>%
              dplyr::select("...1",
                            "t1r0901","t1r0902","t1r090")%>%  # Select necessary columns
              dplyr::mutate(tot_t1r090_calc =t1r0901-t1r0902) %>%
              dplyr::mutate(diff=round(tot_t1r090_calc-t1r090,0))
            
            View(sum_result)
            
            # Function to calculate average percentage difference with error handling
            percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"t1r090", "tot_t1r090_calc")  # Pass actual column names
            print(percentage_diff_result)  
            
            # [1] "The aggregated percentage difference between t1r090 and tot_t1r090_calc is: 0 %."
            
            
            
            # 150 Amount of taxable income (row 0901 - row 0902) --------------------------------
            
            
            sum_result <- form_unif21 %>%
              dplyr::select("...1",
                            "t1r120","t1r130","t1r150")%>%  # Select necessary columns
              dplyr::mutate(tot_t1r150_calc =t1r120-t1r130) %>%
              dplyr::mutate(diff=round(tot_t1r150_calc-t1r150,0))
            
            View(sum_result)
            
            # Function to calculate average percentage difference with error handling
            percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"t1r150", "tot_t1r150_calc")  # Pass actual column names
            print(percentage_diff_result)  
            
            # [1] "The aggregated percentage difference between t1r150 and tot_t1r150_calc is: 0 %.
            
            
            # 170 The amount of income tax liable to be reflected in the taxpayer's personal file (line 150 - line 160)-----------------------------
            
            sum_result <- form_unif21 %>%
              dplyr::select("...1",
                            "t1r150","t1r160","t1r170")%>%  # Select necessary columns
              dplyr::mutate(tot_t1r170_calc =t1r150-t1r160) %>%
              dplyr::mutate(diff=round(tot_t1r170_calc-t1r170,0))
            
            View(sum_result)
            
            # Function to calculate average percentage difference with error handling
            percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"t1r170", "tot_t1r170_calc")  # Pass actual column names
            print(percentage_diff_result)  
            
            # 1] "The aggregated percentage difference between t1r170 and tot_t1r170_calc is: 0 %."
            
            
            # 190 Total income tax payable (row 150 - row 160 - row 180) -------------------------------------------
            
            sum_result <- form_unif21 %>%
              dplyr::select("...1",
                            "t1r150","t1r160","t1r180","t1r190")%>%  # Select necessary columns
              dplyr::mutate(tot_t1r190_calc =ifelse(t1r150-t1r160-t1r180<0,0,t1r150-t1r160-t1r180)) %>%
              dplyr::mutate(diff=round(tot_t1r190_calc-t1r190,0))
            
            View(sum_result)
            
            # Function to calculate average percentage difference with error handling
            percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"t1r190", "tot_t1r190_calc")  # Pass actual column names
            print(percentage_diff_result)  
            
            # [1] "The aggregated percentage difference between t1r190 and tot_t1r190_calc is: 0 %."
            
            
            # 200 Amount of over payment of income tax (row 160 + row 180 - row 150)
            
            
            sum_result <- form_unif21 %>%
              dplyr::select("...1",
                            "t1r150","t1r160","t1r180","t1r150","t1r200")%>%  # Select necessary columns
              dplyr::mutate(tot_t1r200_calc =ifelse(t1r160+t1r180-t1r150<0,0,t1r160+t1r180-t1r150)) %>%
              dplyr::mutate(diff=round(tot_t1r200_calc-t1r200,0))
            
            View(sum_result)
            
            # Function to calculate average percentage difference with error handling
            percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"t1r200", "tot_t1r200_calc")  # Pass actual column names
            print(percentage_diff_result)  
            
            # [1] "The aggregated percentage difference between t1r200 and tot_t1r200_calc is: 0 %."
            
            
            
            # Annex 1 to table no.1 ------------------------------------
            
            
            
            sum_result <- form_unif21 %>%
              dplyr::select("...1",
                            "a1t1r1201c2","a1t1r1201c3","a1t1r1201c4",
                            "a1t1r1202c2","a1t1r1202c3","a1t1r1202c4",
                            "a1t1r120c2","a1t1r120c3","a1t1r120c4")%>%  # Select necessary columns
              dplyr::mutate(tot_a1t1r1201c4_calc =a1t1r1201c2*(a1t1r1201c3/100))%>%
              dplyr::mutate(tot_a1t1r1202c4_calc =a1t1r1202c2*(a1t1r1202c3/100))%>%
              dplyr::mutate(tot_a1t1r120c4_calc =a1t1r120c2*(a1t1r120c3/100))%>%
              dplyr::mutate(diff1=round(tot_a1t1r1201c4_calc-a1t1r1201c4,0))%>%
              dplyr::mutate(diff2=round(tot_a1t1r1202c4_calc-a1t1r1202c4,0))%>%
              dplyr::mutate(diff3=round(tot_a1t1r120c4_calc-a1t1r120c4,0))
            
            View(sum_result)
            
            # # Function to calculate average percentage difference with error handling
            # percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"t1r200", "tot_t1r200_calc")  # Pass actual column names
            # print(percentage_diff_result)  
            # 
            
            # Podatocite se dobri
            
            
            # write.csv(sum_result,"sum_result_test.csv")
            
            # Annex 2 to table no.1-----------------------------------------------
            
            sum_result <- form_unif21 %>%
              dplyr::select("...1",
                            "a2t1totc6","a2t1totc7","a2t1totc8","a2t1totc9","a2t1totc10","a2t1totc11")
            
            
            View(sum_result)
            
            
            write.csv(sum_result,"sum_result_test.csv")
            
            
            # Podatocite se dobri
            
            # Annex 3 to table no.1 -----------------------------
            
            
            sum_result <- form_unif21 %>%
              dplyr::select("...1",
                            "a3t1r1c1","a3t1r1c2","a3t1r1c3","a3t1r1c4",   
                            "a3t1r2c1","a3t1r2c2","a3t1r2c3","a3t1r2c4" )
            
            
            write.csv(sum_result,"sum_result_test.csv")
            
            # Podatocite se dobri
            
            
            # Annex 4 to table no.1 -----------------------------
            
            
            sum_result <- form_unif21 %>%
              dplyr::select("...1",
                            "a4t1totc3" )
            
            
            write.csv(sum_result,"sum_result_test.csv")
            
            # Podatocite se dobri
            
            View(sum_result)
            
            
            
            
            
            # Annex 5 to table no.1 ------------------------------------    
            
            
            sum_result <- form_unif21 %>%
              dplyr::select("...1",
                            "a5t1totc4","a5t1totc5","a5t1totc6",
                            "a5t1totc7","a5t1totc8",  
                            "a5t1totc9","a5t1totc10")%>%  # Select necessary columns
              dplyr::mutate(tot_a1t1r1201c4_calc =a1t1r1201c2*(a1t1r1201c3/100))%>%
              dplyr::mutate(tot_a1t1r1202c4_calc =a1t1r1202c2*(a1t1r1202c3/100))%>%
              dplyr::mutate(tot_a1t1r120c4_calc =a1t1r120c2*(a1t1r120c3/100))%>%
              dplyr::mutate(diff1=round(tot_a1t1r1201c4_calc-a1t1r1201c4,0))%>%
              dplyr::mutate(diff2=round(tot_a1t1r1202c4_calc-a1t1r1202c4,0))%>%
              dplyr::mutate(diff3=round(tot_a1t1r120c4_calc-a1t1r120c4,0))
            
            View(sum_result)
            
            write.csv(sum_result,"sum_result_test.csv")
            
            
            # Podatocite se dobri
            
            # Table no.3 ----------------------------------------------------------
            
            
            sum_result <- form_unif21 %>%
              dplyr::select("...1",
                            "t3totc6","t3totc8",
                            "t3totc9","t3totc10",
                            "t3totc11","t3totc12",    
                            "t3totc13","t3totc14",    
                            "t3totc15","t3totc16")
            #               )%>%  # Select necessary columns
            # dplyr::mutate(tot_a1t1r1201c4_calc =a1t1r1201c2*(a1t1r1201c3/100))%>%
            # dplyr::mutate(tot_a1t1r1202c4_calc =a1t1r1202c2*(a1t1r1202c3/100))%>%
            # dplyr::mutate(tot_a1t1r120c4_calc =a1t1r120c2*(a1t1r120c3/100))%>%
            # dplyr::mutate(diff1=round(tot_a1t1r1201c4_calc-a1t1r1201c4,0))%>%
            # dplyr::mutate(diff2=round(tot_a1t1r1202c4_calc-a1t1r1202c4,0))%>%
            # dplyr::mutate(diff3=round(tot_a1t1r120c4_calc-a1t1r120c4,0))
            
            View(sum_result)
            
            
            write.csv(sum_result,"sum_result_test.csv")
            
            # Podatocite se dobri
            
            # ----------------------------------------------------------------------
            
            sum_result <- form_unif21 %>%
              dplyr::select("...1",
                            "t4totc8",
                            "t4totc9"
              )
            
            
            write.csv(sum_result,"sum_result_test.csv")
            
            # Podatocite se dobri
            
            View(sum_result)
            
            
            
            
            
            
            
            
            
            
            
            
            
            
            
            
            
            
            
            
            
            
            
            
            
            
            
            
            
            
          # 1. FORM AI17 ----------------------------------------------------------------------       
                                
                                
                                form_ai17 <- read_excel("Data/AI17_2023 tot.xlsx", 
                                                            sheet = "Foaie1", col_types = c("text", 
                                                                                            "text", "text", "text", "numeric", 
                                                                                            "numeric", "numeric", "numeric", 
                                                                                            "numeric", "numeric", "numeric", 
                                                                                            "numeric", "numeric", "numeric", 
                                                                                            "numeric", "date"))
                                
                             
                                
                                unique(form_ai17$`Cod DDF`)
                                
                                
                                View(form_ai17)
                                
          
                                # 3.Income tax according to the rate in force (row.1 x row.2) ---------------
                                
                                                      
                                                      tax_rate_form_ai17<-0.01
                                                      # tax_rate for non residuals 
                                                      
                                                      sub_set <- form_ai17 %>%
                                                        dplyr::select(`Codul fiscal`,starts_with("r")) 
                                                      
                                                      sum_result <- sub_set %>%
                                                        dplyr::select(`Codul fiscal`,r1c2,r2c2,r3c2) %>%  # Select necessary columns
                                                        dplyr::mutate(r3c2_calc = r1c2*tax_rate_form_ai17,
                                                                      etr =if_else(is.na(r3c2 / r1c2) | is.infinite(r3c2 / r1c2), 0, round(r3c2 / r1c2, 3))
                                                                      )%>%
                                                        dplyr::mutate(diff=round(r3c2_calc-r3c2,0))
                                                      
                                                      # Function to calculate average percentage difference with error handling
                                                      percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result, "r3c2", "r3c2_calc")  # Pass actual column names
                                                      print(percentage_diff_result)    
                                                      
                                                      View(sum_result)
                                                      
                                                      
                                                      summary(sum_result)
                                                      
                                                      
                                                      sum_new<-sum_result%>%
                                                         dplyr::filter(diff != 0) #%>%
                                                        # dplyr::select(-c(k6tot_calc,diff))
                                                      
                                                      
                                                      View(sum_new)
                                                      
                                                    
                                                      
                                                      # Load your existing workbook
                                                      wb <- loadWorkbook("data_mda_c.xlsx")
                                                      addWorksheet(wb, "form_ai17_r3c2")
                                                      writeData(wb, "form_ai17_r3c2", sum_new)
                                                      saveWorkbook(wb, "data_mda_c.xlsx", overwrite = TRUE)
                                                      
                                                      
                                                      
                                
                                # 5. Income tax calculated before deducting from it the expenses incurred for the purchase (acquisition) used in the operation of the cash register ------------------------
                                
                                
                                                      sub_set <- form_ai17 %>%
                                                        dplyr::select(`Codul fiscal`,starts_with("r")) 
                                                      
                                                      sum_result <- sub_set %>%
                                                        dplyr::select(`Codul fiscal`,r3c2,r4c2,r5c2) %>%  # Select necessary columns
                                                        dplyr::mutate(r5c2_calc = pmax(r3c2,r4c2))%>%
                                                        dplyr::mutate(diff=round(r5c2_calc-r5c2,0))
                                                      
                                                      # Function to calculate average percentage difference with error handling
                                                      percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result, "r5c2", "r5c2_calc")  # Pass actual column names
                                                      print(percentage_diff_result)    
                                                      
                                                      View(sum_result)
                                                      
                                                      
                                                      summary(sum_result)
                                                      
                                                      
                                                      sum_new<-sum_result%>%
                                                        dplyr::filter(diff != 0) #%>%
                                                      # dplyr::select(-c(k6tot_calc,diff))
                                                      
                                                      
                                                      View(sum_new)  
                                                      
                                                      
                                                      # Load your existing workbook
                                                      wb <- loadWorkbook("data_mda_c.xlsx")
                                                      addWorksheet(wb, "form_ai17_r5c2")
                                                      writeData(wb, "form_ai17_r5c2", sum_new)
                                                      saveWorkbook(wb, "data_mda_c.xlsx", overwrite = TRUE)
                                                      
                                
                                # 8. Amount of income tax to be paid (row 5 - row 6 - row 7) (difference is positive)  --------------------------------------
                                
                                                      sub_set <- form_ai17 %>%
                                                        dplyr::select(`Codul fiscal`,starts_with("r")) 
                                                      
                                                      sum_result <- sub_set %>%
                                                        dplyr::select(`Codul fiscal`,r5c2,r6c2,r7c2,r8c2) %>%  # Select necessary columns
                                                        dplyr::mutate(r8c2_calc =ifelse(r5c2-r6c2-r7c2>0,r5c2-r6c2-r7c2,0))%>%
                                                        dplyr::mutate(diff=round(r8c2_calc-r8c2,0))
                                                      
                                                      # Function to calculate average percentage difference with error handling
                                                      percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result, "r8c2", "r8c2_calc")  # Pass actual column names
                                                      print(percentage_diff_result)    
                                                      
                                                      View(sum_result)
                                                      
                                                      
                                                      summary(sum_result)
                                                      
                                                      
                                                      sum_new<-sum_result%>%
                                                        dplyr::filter(diff != 0) #%>%
                                                      # dplyr::select(-c(k6tot_calc,diff))
                                                      
                                                      
                                                      View(sum_new)  
                                                      
                                                      
                                                      
                                                      # Load your existing workbook
                                                      wb <- loadWorkbook("data_mda_c.xlsx")
                                                      addWorksheet(wb, "form_ai17_r8c2")
                                                      writeData(wb, "form_ai17_r8c2", sum_new)
                                                      saveWorkbook(wb, "data_mda_c.xlsx", overwrite = TRUE)
                                   
                                
                                # 9.Amount of income tax to be paid (row 5 - row 6 - row 7) (difference is negative) -------------------------
                                
                                                      sub_set <- form_ai17 %>%
                                                        dplyr::select(`Codul fiscal`,starts_with("r")) 
                                                      
                                                      sum_result <- sub_set %>%
                                                        dplyr::select(`Codul fiscal`,r5c2,r6c2,r7c2,r9c2) %>%  # Select necessary columns
                                                        dplyr::mutate(r9c2_calc =ifelse(r5c2-r6c2-r7c2<0,r5c2-r6c2-r7c2,0))%>%
                                                        dplyr::mutate(diff=round(r9c2_calc-r9c2,0))
                                                      
                                                      # Function to calculate average percentage difference with error handling
                                                      percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result, "r9c2", "r9c2_calc")  # Pass actual column names
                                                      print(percentage_diff_result)    
                                                      
                                                      View(sum_result)
                                                      
                                                      
                                                      summary(sum_result)
                                                      
                                                      
                                                      sum_new<-sum_result%>%
                                                        dplyr::filter(diff != 0) #%>%
                                                      # dplyr::select(-c(k6tot_calc,diff))
                                                      
                                                      
                                                      View(sum_new)  
                                                      
                                                      
                                                      
                                                      # Load your existing workbook
                                                      wb <- loadWorkbook("data_mda_c.xlsx")
                                                      addWorksheet(wb, "form_ai17_r9c2")
                                                      writeData(wb, "form_ai17_r9c2", sum_new)
                                                      saveWorkbook(wb, "data_mda_c.xlsx", overwrite = TRUE)
                                                      
                                                      
                                                                         
                                                      
                                                                          
                                                      
                                
          
                                
                                
                                
                                
                                
                                
                                
                                
                                
                                
           
                        
                  
                  
                  # summary(Data1)
                  # 
                  # 
                  # duplicates <- Data1[duplicated(Data1$`Numele, prenumele persoanei`), ]
                  # print(duplicates)
                  # 
                  # 
                  # 
                  # 
                  # duplicates2 <- Data1[duplicated(Data1$`preceompl_id`), ]
                  # print(duplicates2)
                  # 
                  # write.csv(duplicates2,"duplicates2.csv")
                  # 
                  # 
                  # View(duplicates2)
                  # 
                  # 
                  # #
                  # 
                  # 
                  # # Separate numeric and non-numeric columns
                  # numeric_cols <- Data1 %>% select(where(is.numeric))
                  # non_numeric_cols <- Data1 %>% select(-where(is.numeric))
                  # 
                  # # Summarize only numeric columns
                  # numeric_summary <- numeric_cols %>%
                  #   summarise(across(everything(), list(
                  #     Min = ~ min(., na.rm = TRUE),
                  #     Max = ~ max(., na.rm = TRUE),
                  #     Mean = ~ mean(., na.rm = TRUE),
                  #     Median = ~ median(., na.rm = TRUE),
                  #     SD = ~ sd(., na.rm = TRUE),
                  #     NA_Count = ~ sum(is.na(.))
                  #   )))
                  # 
                  # # Pivot the numeric summary to long format
                  # numeric_summary_long <- numeric_summary %>%
                  #   pivot_longer(
                  #     cols = everything(),
                  #     names_to = c("Variable", "Statistic"),
                  #     names_sep = "_",
                  #     values_to = "Value"
                  #   )
                  # 
                  # # For non-numeric columns, count unique values and missing values
                  # non_numeric_summary <- non_numeric_cols %>%
                  #   summarise(across(everything(), list(
                  #     Unique_Values = ~ n_distinct(.),
                  #     NA_Count = ~ sum(is.na(.))
                  #   ))) %>%
                  #   pivot_longer(
                  #     cols = everything(),
                  #     names_to = c("Variable", "Statistic"),
                  #     names_sep = "_",
                  #     values_to = "Value"
                  #   )
                  # 
                  # # Combine numeric and non-numeric summaries
                  # full_summary <- bind_rows(numeric_summary_long, non_numeric_summary)
                  # 
                  # # Convert to flextable
                  # summary_table <- flextable(full_summary)
                  # 
                  # # Export to Word document
                  # doc <- read_docx()
                  # doc <- body_add_flextable(doc, summary_table)
                  # print(doc, target = "Full_Summary_Table.docx")
                  # 
                  # # Inform the user
                  # cat("The full summary table has been saved as 'Full_Summary_Table.docx'.")
                  
                  
                  ### 
                  library(readxl)
                  AI17_2023_tot <- read_excel("~/WB/Countries/Moldova/Data/AI17_2023 tot.xlsx")
                  
                  
                  
                  unique(AI17_2023_tot$`Codul fiscal`)
                  
                  
                  duplicates_AI17_2023_tot <- AI17_2023_tot[duplicated(AI17_2023_tot$`Numele, prenumele persoanei`), ]
                  View(duplicates_AI17_2023_tot)
                  
                  
                  
                  duplicates_AI17_2023_tot1 <- AI17_2023_tot[duplicated(AI17_2023_tot$`Codul fiscal`), ]
                  View(duplicates_AI17_2023_tot1)
                  
                  
                  write.csv(duplicates_AI17_2023_tot1,"duplicates_AI17_2023_tot1.csv")
                  
                  
        
        
        




        
        
        
        
# -------------------------------------------------------------------------






                    

# NEW DATA ----------------------------------------------------------------
                    
       
                    
                   
                    
                    
  # 1.Form DAJ17-Declaration on income tax for persons working in the Justice sector --------------------------------------------------------

      form_daj17 <- read_excel("Data/UNIF VEN DAJ DASS/!DAJ17_2023 tot.xlsx", skip = 1)
      form_daj17_annex1 <-read_excel("Data/UNIF VEN DAJ DASS/!DAJ17_2023 tot.xlsx", sheet = "daj17_anexa 1D", skip = 1)
      # 
                    

                #   Import Annex 1d --------------------------------------------------------
            
                                form_daj17_annex1_test<-form_daj17_annex1
                                
                                extract_and_replace_column_names <- function(df) {
                                  # Extract the last part of each column title
                                  new_column_names <- sapply(colnames(df), function(col) {
                                    parts <- unlist(strsplit(col, " "))
                                    return(tail(parts, n = 1))
                                  })
                                  
                                  # Replace the column names with the extracted parts
                                  colnames(df) <- new_column_names
                                  
                                  return(df)
                                }
                                # Replace the column names with the extracted parts
                                form_daj17_annex1_test <- extract_and_replace_column_names(form_daj17_annex1_test)        
                                
                                
                                # second function
                                
                                
                                
                                add_suffix_to_columns <- function(df) {
                                  # Get the column names
                                  col_names <- colnames(df)
                                  
                                  # Initialize a new column names vector
                                  new_col_names <- col_names
                                  
                                  # Loop through the column names
                                  for (i in seq_along(col_names)) {
                                    if (startsWith(col_names[i], "r")) {
                                      # Add suffixes "c3" and "c4" to the next two columns
                                      if (i + 1 <= length(col_names)) {
                                        new_col_names[i + 1] <- paste0(col_names[i], "_c3")
                                      }
                                      if (i + 2 <= length(col_names)) {
                                        new_col_names[i + 2] <- paste0(col_names[i], "_c4")
                                      }
                                    }
                                  }
                                  
                                  # Replace the column names with the new column names
                                  colnames(df) <- new_col_names
                                  
                                  return(df)
                                }
                                
                                
                                
                                # Replace the column names with the extracted parts
                                form_daj17_annex1_clean <- add_suffix_to_columns(form_daj17_annex1_test)        
                                
                                # Delete the first row
                                form_daj17_annex1_clean <- form_daj17_annex1_clean[-1, ]
                                
                                form_daj17_annex1_clean <- form_daj17_annex1_clean %>%
                                  mutate(across(3:ncol(form_daj17_annex1_clean), as.numeric))
                        
            
                # Import Annex 1D ------------------------------------------------------------
            
                                
                                          
                                
                                
                                
                                 
                                form_daj17_annex1 <-read_excel("Data/UNIF VEN DAJ DASS/!DAJ17_2023 tot.xlsx", sheet = "daj17_anexa 1D")
                                form_daj17_annex2<-read_excel("Data/UNIF VEN DAJ DASS/!DAJ17_2023 tot.xlsx", sheet = "DAJ17_anexa 2D")
                  
                  # Converting ID to characters
                  convert_second_column_to_character_fun(
                                                        "form_daj17",
                                                        "form_daj17_annex1",
                                                        "form_daj17_annex2"
                                                         )
                  
                  
                  
                  
                  # Count unique values
                  # sapply(form_daj17)
                  # sapply(form_daj17, function(x) length(unique(x)))
                  
                  
                  
              
                  check_rows_equal_unique_ids <- function(..., id_column = "Cod fiscal") {
                                      dfs <- list(...)
                                      results <- list()
                                      
                                      for (i in seq_along(dfs)) {
                                        df <- dfs[[i]]
                                        
                                        # Count the number of rows in the data frame
                                        num_rows <- nrow(df)
                                        
                                        # Count the number of unique values in the specified column
                                        num_unique_ids <- length(unique(df[[id_column]]))
                                        
                                        # Check if the number of rows is equal to the number of unique values in the specified column
                                        if (num_rows == num_unique_ids) {
                                          results[[i]] <- paste("Data frame", i, ": The number of rows is EQUAL to the number of unique", id_column, "values.")
                                        } else {
                                          results[[i]] <- paste("Data frame", i, ": The number of rows is NOT equal to the number of unique", id_column, "values.")
                                        }
                                      }
                                      
                                      return(results)
                                    }
                                    
            
                  
                  print(check_rows_equal_unique_ids(form_daj17, form_daj17_annex1,form_daj17_annex2,id_column = "Cod fiscal"))
                  
                  # Find the duplicate rows based on the specified column
                  id_column <- "Cod fiscal"
                  duplicate_rows <- form_daj17_annex2 %>%
                    group_by(across(all_of(id_column))) %>%
                    filter(n() > 1) %>%
                    ungroup()
                  
                  # Print the duplicate rows
                  print(duplicate_rows)
                  
                  # #
                  # 
                  # 
                  # sum_numerical_columns <- function(...) {
                  #   dfs <- list(...)
                  #   results <- list()
                  #   
                  #   for (i in seq_along(dfs)) {
                  #     df <- dfs[[i]]
                  #     
                  #     # Select only numerical columns and calculate the sum of each column
                  #     sum_df <- df %>%
                  #       select(where(is.numeric)) %>%
                  #       summarise(across(everything(), sum, na.rm = TRUE))
                  #     
                  #     # Rotate the results using pivot_longer
                  #     pivot_df <- sum_df %>%
                  #       pivot_longer(cols = everything(), names_to = "column", values_to = "sum")
                  #     
                  #     results[[paste("Data frame", i)]] <- pivot_df
                  #   }
                  #   
                  #   return(results)
                  # }
                  
                  
                  #results <- sum_numerical_columns(form_daj17, form_daj17_annex1,form_daj17_annex2)
                  
                  
            
            # 1. Form_daj17 - Checking calculation logic ----------------------------------------------

      # sub_set <- form_daj17 %>%
      #   dplyr::select("cod fiscal",starts_with("t")) 
      

                # 010- Profit (loss) of the current management period until tax (row 01 --------
                
                   
                      sum_result <- form_daj17 %>%
                        dplyr::select("Cod fiscal",
                                      "Profitul (pierderea) r010","Venitul\r\n r0101","Suma cheltuielilor efective r0102") %>%  # Select necessary columns
                        dplyr::mutate(tot_r010_calc = `Venitul\r\n r0101`-`Suma cheltuielilor efective r0102`) %>%
                        dplyr::mutate(diff=round(tot_r010_calc-`Profitul (pierderea) r010`,0))
                      
                      
                      #f8_calc = ifelse(k3tot-k5tot < 0, 0, k3tot-k5tot)
                      
                      # # Sum on aggregate level
                      # sub_group <- sum_result %>%
                      #   dplyr::select( totsctot_cur, totded1_cur_calc) %>%
                      #   dplyr::summarise(
                      #     totded1_cur_calc = sum(totded1_cur_calc, na.rm = TRUE),  # Sum of sum_c3
                      #     totsctot_cur = sum(totsctot_cur, na.rm = TRUE)   # Sum of c5c3
                      #   )
                      # 
                      # Function to calculate average percentage difference with error handling
                      percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"Profitul (pierderea) r010", "tot_r010_calc")  # Pass actual column names
                      print(percentage_diff_result)    
                      
                      # [1] "The aggregated percentage difference between Profitul (pierderea) r010 and tot_r010_calc is: 0.01 %."
                
                # 040-Income (loss) obtained in the tax period, taking into account adjustments (increases/decreases) (row 010 + row 020 - row 030)-------------------------------------
                
                      extract_last_word <- function(name) {
                        # Remove any backslashes and newlines
                        name <- gsub("\\\\|\\r|\\n", "", name)
                        # Split the name by space
                        parts <- unlist(strsplit(name, " "))
                        # Return the last part
                        return(tail(parts, n = 1))
                      }
                      
                      form_daj17_clean<-form_daj17
                      
                      # Rename columns from 6 to 34
                      new_colnames <- colnames(form_daj17_clean)
                      new_colnames[6:34] <- sapply(new_colnames[6:34], extract_last_word)
                      colnames(form_daj17_clean) <- new_colnames
                      
                      colnames(form_daj17_clean)
                      
                      
                      View(form_daj17_clean)
                      
                      
                      
                      sum_result <- form_daj17_clean %>%
                        dplyr::select("Cod fiscal",
                                      "r010","r020","r030","r040"
                        ) %>%  # Select necessary columns
                        dplyr::mutate(tot_r040_calc = r010+r020-r030) %>%
                        dplyr::mutate(diff=round(tot_r040_calc-r040,0))
                
                
                      # Function to calculate average percentage difference with error handling
                      percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r040", "tot_r040_calc")  # Pass actual column names
                      print(percentage_diff_result)    
                
                
                # 050 The amount of expenses related to donations for philanthropic and sponsorship purposes for the benefit of organizations specified in art. 36 of the Fiscal Code, within the established limits (row 040 ÃÂ %)-------------------------------------------------------------------------
                
                      
                      sum_result <- form_daj17_clean %>%
                        dplyr::select("Cod fiscal",
                                      "r040","r050"
                        ) %>% 
                       
                        # Select necessary columns
                        dplyr::mutate(calc = r040/r050) %>%
                        dplyr::filter(calc>0)
                      
                      
                        dplyr::mutate(diff=round(tot_r040_calc-r040,0))
                      
                      
                      # Function to calculate average percentage difference with error handling
                      percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r040", "tot_r040_calc")  # Pass actual column names
                      print(percentage_diff_result)    
                      
                
                # 070 Amount of exemptions (this indicator must not exceed the positive result of the calculation (row 040 - row 050 - row 060) (Annex 2D)-------------------------------------------
                
                      # Da se proveri povtorno so Annex 2d
                      sum_result <- form_daj17_clean %>%
                        dplyr::select("Cod fiscal",
                                      "r040","r050","r060","r070") %>% 
                        dplyr::mutate(tot_r070_calc = r040-r050-r060) %>%
                        dplyr::mutate(diff=round(tot_r070_calc-r070,0))
                    
                    
                      
                      # Function to calculate average percentage difference with error handling
                      percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r070", "tot_r070_calc")  # Pass actual column names
                      print(percentage_diff_result)   
                      
                      
                      View(sum_result)
                      
                      
                      sum_new<-sum_result%>%
                        dplyr::filter(diff != 0) %>%
                        dplyr::select(-c(tot_r070_calc,diff))
                      
                
                # 080-The amount of taxable income without taking into account the tax losses of previous years (row 040 - row 050 - row 060 - row 070) (only the positive result is indicated, and in case of calculating a negative indicator it is to be reflected in row 110)-----------------------------
                
                      
                      sum_result <- form_daj17_clean %>%
                        dplyr::select("Cod fiscal",
                                      "r040","r050","r060","r070","r080") %>% 
                        dplyr::mutate(tot_r080_calc = ifelse(r040-r050-r060-r070<0,0,r040-r050-r060-r070)) %>%
                        dplyr::mutate(diff=round(tot_r080_calc-r080,0))
                      
                      
                      
                      # Function to calculate average percentage difference with error handling
                      percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r080", "tot_r080_calc")  # Pass actual column names
                      print(percentage_diff_result)   
                      
                      
                      View(sum_result)
                      # [1] "The aggregated percentage difference between r080 and tot_r080_calc is: 0 %."
                      
                
                # 090-Amount of taxable income (row 080 - row 090)
                
                      sum_result <- form_daj17_clean %>%
                        dplyr::select("Cod fiscal",
                                      "r080","r090","r100") %>% 
                        dplyr::mutate(tot_r100_calc = r080-r090)%>%
                                        #ifelse(r080>r090,"False","True")) %>%
                        dplyr::mutate(diff=round(tot_r100_calc-r100,0))
                      
                      
                      # 
                      # # Function to calculate average percentage difference with error handling
                      percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r100", "tot_r100_calc")  # Pass actual column names
                      print(percentage_diff_result)
                      
                      # [1] "The aggregated percentage difference between r100 and tot_r100_calc is: 0 %."
                      View(sum_result)
                
              # 110 - Koga nula kaj 80 togas ima iznos kaj 110
                      # Code 110- Amount of tax losses (negative result calculated when determining the indicator in row 080). 
                      
                      
                # 130 Amount of income tax (line 100 line 120)---------------------------------------------------------------------
                      
                      sum_result <- form_daj17_clean %>%
                        dplyr::select("Cod fiscal",
                                      "r100","r120","r130") %>% 
                        dplyr::mutate(tot_r130_calc = r100*(12/100))%>%
                        dplyr::mutate(diff=round(tot_r130_calc-r130,0))
                      
                      # # Function to calculate average percentage difference with error handling
                      percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r130", "tot_r130_calc")  # Pass actual column names
                      print(percentage_diff_result)
                      
                
                # 150 Amount of income tax liable to be reflected in the taxpayer's personal file (line 130 - line 140) ------------------------------------------
                
                      sum_result <- form_daj17_clean %>%
                        dplyr::select("Cod fiscal",
                                      "r130","r140","r150") %>% 
                        dplyr::mutate(tot_r150_calc = r130-r140)%>%
                        dplyr::mutate(diff=round(tot_r150_calc-r150,0))
                      
                      # # Function to calculate average percentage difference with error handling
                      percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r150", "tot_r150_calc")  # Pass actual column names
                      print(percentage_diff_result)
                      
                      # [1] "The aggregated percentage difference between r150 and tot_r150_calc is: 0.01 %."
                      
                      
                
                # 170 Total income tax payable (to be completed if the result of the d --------
                
                      sum_result <- form_daj17_clean %>%
                        dplyr::select("Cod fiscal",
                                      "r130","r140","r160","r170") %>% 
                        dplyr::mutate(tot_r170_calc = ifelse(r130-r140-r160<0,0,r130-r140-r160))%>%
                                       # r130-r140-r160)%>%
                        dplyr::mutate(diff=round(tot_r170_calc-r170,0))
                      
                      # # Function to calculate average percentage difference with error handling
                      percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r170", "tot_r170_calc")  # Pass actual column names
                      print(percentage_diff_result)
                      
                      # [1] "The aggregated percentage difference between r170 and tot_r170_calc is: 0 %."
                
                # 180-Amount of over payment of income tax paid/withheld (to be filled in if the result of the difference is negative, without indicating the sign) (line 130 - line 140 - line 160)------------------------------------
                
                
                      sum_result <- form_daj17_clean %>%
                        dplyr::select("Cod fiscal",
                                      "r130","r140","r160","r180") %>% 
                        dplyr::mutate(tot_r180_calc = ifelse(r130-r140-r160>0,0,abs(r130-r140-r160)))%>%
                        # r130-r140-r160)%>%
                        dplyr::mutate(diff=round(tot_r180_calc-r180,0))
                      
                      # # Function to calculate average percentage difference with error handling
                      percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r180", "tot_r180_calc")  # Pass actual column names
                      print(percentage_diff_result)
                      
                      # [1] "The aggregated percentage difference between r180 and tot_r180_calc is: 0 %."
                      
                 
                      
                      
                      
                      
                      
                      
                      
                      
                      
                      
                      
                      
                      
                      
                      

            # 2. Form_daj17_annex1 - Checking calculation logic --------------------------------------------------
            
                   'Calcuation logic here is perfomred manually'
                                  
                                  daj17_annex1<-form_daj17_annex1_clean%>%
                                    filter(fiscal %in% c("1162526521273","2181351529468","181356575232"))
                                  
                                  
                                  # Load your existing workbook
                                  wb <- loadWorkbook("data_mda_c.xlsx")
                                  addWorksheet(wb, "daj17_annex1")
                                  writeData(wb, "daj17_annex1", daj17_annex1)
                                  saveWorkbook(wb, "data_mda_c.xlsx", overwrite = TRUE)
                                  
                                  
                                  
                                  # # Function to remove rows with NA values in columns starting with "r"
                                  # remove_na_in_r_columns <- function(df) {
                                  #   r_columns <- grep("^r", colnames(df), value = TRUE)
                                  #   na_rows <- apply(df[, r_columns], 1, function(row) any(is.na(row)))
                                  #   df <- df[!na_rows, ]
                                  #   return(df)
                                  # }
                                  # 
                                  # # Apply the function to the data frame
                                  # form_daj17_annex1_clean_test <- remove_na_in_r_columns(form_daj17_annex1_clean)
                                  # 
                                  # 
                                  # write.csv(form_daj17_annex1_clean_test,"form_daj17_annex1_clean_test.csv")
                                  # 
                                  # 
                                  # # Function to calculate sums, create new columns, and calculate differences
                                  # calculate_sums_and_differences <- function(form_daj17_annex1_clean_test) {
                                  #   col_names <- colnames(form_daj17_annex1_clean_test)
                                  #   new_cols <- character()
                                  #   diff_cols <- character()
                                  #   
                                  #   for (i in seq_along(col_names)) {
                                  #     if (grepl("_c3$", col_names[i])) {
                                  #       prev_col <- col_names[i - 1]
                                  #       new_col <- paste0("calc_", prev_col)
                                  #       form_daj17_annex1_clean_test[[new_col]] <- form_daj17_annex1_clean_test[[prev_col]] + form_daj17_annex1_clean_test[[col_names[i]]]
                                  #       new_cols <- c(new_cols, new_col)
                                  #     }
                                  #   }
                                  #   
                                  #   # Calculate differences between new calculated columns and columns ending with "_c4"
                                  #   for (i in seq_along(col_names)) {
                                  #     if (grepl("_c4$", col_names[i])) {
                                  #       calc_col <- paste0("calc_", sub("_c4$", "", col_names[i]))
                                  #       diff_col <- paste0("diff_", calc_col)
                                  #       form_daj17_annex1_clean_test[[diff_col]] <- form_daj17_annex1_clean_test[[calc_col]] - form_daj17_annex1_clean_test[[col_names[i]]]
                                  #       diff_cols <- c(diff_cols, diff_col)
                                  #     }
                                  #   }
                                  #   
                                  #   # Reorder columns to place new columns after "_c3" columns and diff columns after "_c4" columns
                                  #   new_col_order <- character()
                                  #   for (i in seq_along(col_names)) {
                                  #     new_col_order <- c(new_col_order, col_names[i])
                                  #     if (grepl("_c3$", col_names[i])) {
                                  #       new_col_order <- c(new_col_order, new_cols[1])
                                  #       new_cols <- new_cols[-1]
                                  #     }
                                  #     if (grepl("_c4$", col_names[i])) {
                                  #       new_col_order <- c(new_col_order, diff_cols[1])
                                  #       diff_cols <- diff_cols[-1]
                                  #     }
                                  #   }
                                  #   form_daj17_annex1_clean_test <- form_daj17_annex1_clean_test[, new_col_order]
                                  #   
                                  #   return(form_daj17_annex1_clean_test)
                                  # }
                                  # 
                                  # # Apply the function to the data frame
                                  # form_daj17_annex1_clean_test <- calculate_sums_and_differences(form_daj17_annex1_clean_test)
                             
            
            # 3. Form_daj17_annex2 Checking calculation logic -------------------------------------------------------
            
                            form_daj17_annex2
                                  
                                  # Function to rename columns
                                  rename_columns <- function(df) {
                                    new_names <- colnames(df)
                                    for (i in 3:length(new_names)) {
                                      new_names[i] <- sub(".*\\s", "", new_names[i])
                                    }
                                    colnames(df) <- new_names
                                    return(df)
                                  }
                                  
                                  # Rename columns
                                  form_daj17_annex2_clean <- rename_columns(form_daj17_annex2)
                                  
                                  
                                  ### Check column c12
                  
                           sum_result <- form_daj17_annex2_clean %>%
                                  dplyr::select(`Cod fiscal`,
                                                c6,c7,c8,c9,c10,c11,c12) %>% 
                                    dplyr::mutate(tot_c12_calc = c6+c7+c8+c9+c10+c11)%>%
                                    dplyr::mutate(diff=round(tot_c12_calc-c12,0))
                                  
                                  # # Function to calculate average percentage difference with error handling
                                  percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"c12", "tot_c12_calc")  # Pass actual column names
                                  print(percentage_diff_result)
                                  
                                  
                                 
                  # [1] "The aggregated percentage difference between c12 and tot_c12_calc is: 0.09 %."
                  
                  
                                  
                              
                                      
                                  
  # 2.Form DASS19-Declaration on income tax for persons who carry out professional activity in the field of Health ----------------------------------------------------------------------

      form_dass19 <- read_excel("Data/UNIF VEN DAJ DASS/!DASS19_tot 2023.xlsx",skip = 2)
      form_dass19_annex1<- read_excel("Data/UNIF VEN DAJ DASS/!DASS19_tot 2023.xlsx",sheet = "DAS19_anexa 1D")
      form_dass19_annex2<-read_excel("Data/UNIF VEN DAJ DASS/!DASS19_tot 2023.xlsx", sheet = "DAS19_anexa 2D")
      
      

                  # 2.1.1 form_dass19- Checking calculation logic ----------------------------------------------

      # Changing long names with short names
      
      form_dass19_clean<-form_dass19[1:30]
      
      extract_last_word <- function(name) {
                                            # Remove any backslashes and newlines
                                            name <- gsub("\\\\|\\r|\\n", "", name)
                                            # Split the name by space
                                            parts <- unlist(strsplit(name, " "))
                                            # Return the last part
                                            return(tail(parts, n = 1))
      }
      
      
      
      # Rename columns from 6 to 34
      new_colnames <- colnames(form_dass19_clean)
      new_colnames[9:29] <- sapply(new_colnames[9:29], extract_last_word)
      colnames(form_dass19_clean) <- new_colnames
      
    
      form_dass19_clean<-form_dass19_clean%>%
        rename("r0101"="sÃÂnÃÂtÃÂÃÂiir0101",
               "r170"="platÃÂr170")
               
      
      View(form_dass19_clean)
      

                # 010 Profit (profit/loss) of the current management period ascertained according to the accounting data until tax (row 0101  row 0102)-------------------------------------------------------------------------
                
                      sum_result <- form_dass19_clean %>%
                        dplyr::select("Codul fiscal",
                                      "r0101","r0102","r010"
                        ) %>%  # Select necessary columns
                        dplyr::mutate(tot_r010_calc = r0101-r0102) %>%
                        dplyr::mutate(diff=round(tot_r010_calc-r010,0))
                      
                      
                      # Function to calculate average percentage difference with error handling
                      percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r010", "tot_r010_calc")  # Pass actual column names
                      print(percentage_diff_result)    
                      
                      # [1] "The aggregated percentage difference between r010 and tot_r010_calc is: 0 %."
                      
                  
                # 0101-Income obtained during the management period from professional activity in the field of health, including (row 01011 + row 01022):-------------------------------------------------------------------------
                      
                      sum_result <- form_dass19_clean %>%
                        dplyr::select("Codul fiscal",
                                      "r0101","r01011","r01012"
                        ) %>%  # Select necessary columns
                        dplyr::mutate(tot_r0101_calc = r01011+r01012) %>%
                        dplyr::mutate(diff=round(tot_r0101_calc-r0101,0))
                      
                      
                      # Function to calculate average percentage difference with error handling
                      percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r0101", "tot_r0101_calc")  # Pass actual column names
                      print(percentage_diff_result)    
                      
                  
                # 040-Income (loss) obtained in the tax period, taking into account adjustments (increases/decreases) (row 010 + row 020  row 030) --------
                
                      
                      sum_result <- form_dass19_clean %>%
                        dplyr::select("Codul fiscal",
                                      "r010","r020","r030","r040"
                        ) %>%  # Select necessary columns
                        dplyr::mutate(tot_r040_calc = r010+r020-r030) %>%
                        dplyr::mutate(diff=round(tot_r040_calc-r040,0))
                      
                      
                      # Function to calculate average percentage difference with error handling
                      percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r040", "tot_r040_calc")  # Pass actual column names
                      print(percentage_diff_result)    
                      
                      # [1] "The aggregated percentage difference between r040 and tot_r040_calc is: 0 %."
                      
                
                # 050-The amount of expenses related to donations for philanthropic and sponsorship purposes for the benefit of organizations specified in art. 36 of the Fiscal Code, within the established limits (row 040 ÃÂ 5%)--------
                
                      sum_result <- form_dass19_clean %>%
                        dplyr::select("Codul fiscal",
                                      "r040","r050") %>%  # Select necessary columns
                        dplyr::mutate(tot_r050_calc = r040*0.05) %>%
                        dplyr::mutate(diff=round(tot_r050_calc-r050,0))
                      
                      
                      # Function to calculate average percentage difference with error handling
                      percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r050", "tot_r050_calc")  # Pass actual column names
                      print(percentage_diff_result)    
                      
                      # [1] "The aggregated percentage difference between r050 and tot_r050_calc is: -100 %."
                
                
                # 060-Amount of expenses not confirmed by documents, within the established limits (row 040  0.2%)----------------------------
                
                      sum_result <- form_dass19_clean %>%
                        dplyr::select("Codul fiscal",
                                      "r040","r060") %>%  # Select necessary columns
                        dplyr::mutate(tot_r060_calc = r060*0.002) %>%
                        dplyr::mutate(diff=round(tot_r060_calc-r060,0))
                      
                      
                      # Function to calculate average percentage difference with error handling
                      percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r060", "tot_r060_calc")  # Pass actual column names
                      print(percentage_diff_result)    
                      
                      
                      
                      
                      
                # 070-Amount of exemptions (this indicator must not exceed the positive result of the calculation (row 040  row 050  row 060) (Annex 2D) --------
                
                      # sum_result <- form_dass19_clean %>%
                      #   dplyr::select("Codul fiscal",
                      #                 "r040","r050","r060","r070") %>%  # Select necessary columns
                      #   dplyr::mutate(tot_r070_calc = r040-r050-r060) %>%
                      #   dplyr::mutate(diff=round(tot_r070_calc-r070,0))
                      # 
                      # 
                      # # Function to calculate average percentage difference with error handling
                      # percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r070", "tot_r070_calc")  # Pass actual column names
                      # print(percentage_diff_result)    
                      # 
                      
                
                # 080-The amount of taxable income without taking into account the tax losses of previous years (row 040  row 050  row 060  row 070) (only the positive result is indicated, and in case of calculating a negative indicator it is to be reflected in row 110) -------------------------------------------------------------------------
                
                      
                      sum_result <- form_dass19_clean %>%
                        dplyr::select("Codul fiscal",
                                      "r040","r050","r060","r070","r080") %>% 
                        dplyr::mutate(tot_r080_calc = ifelse(r040-r050-r060-r070<0,0,r040-r050-r060-r070)) %>%
                        dplyr::mutate(diff=round(tot_r080_calc-r080,0))
                      
                      
                      
                      # Function to calculate average percentage difference with error handling
                      percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r080", "tot_r080_calc")  # Pass actual column names
                      print(percentage_diff_result)   
                      
                      # [1] "The aggregated percentage difference between r080 and tot_r080_calc is: 0 %."
                      
                
                # 100 Amount of taxable income (row 080  row 090)  ----------------------------------------------------------------------
                
                      # rate proably is 12% ?
                      
                      sum_result <- form_dass19_clean %>%
                        dplyr::select("Codul fiscal",
                                      "r080","r090","r100") %>%  # Select necessary columns
                        dplyr::mutate(tot_r100_calc = r080-r090) %>%
                        dplyr::mutate(diff=round(tot_r100_calc-r100,0))
                      
                      
                      # Function to calculate average percentage difference with error handling
                      percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r100", "tot_r100_calc")  # Pass actual column names
                      print(percentage_diff_result)    
                      
                      # [1] "The aggregated percentage difference between r100 and tot_r100_calc is: 0 %."
                      
                      
                      
                      
                      
                # 150-Amount of income tax payable to be reflected in the taxpayer's personal file (line 130  line 140)-----------------------
                   
                      sum_result <- form_dass19_clean %>%
                        dplyr::select("Codul fiscal",
                                      "r130","r140","r150") %>%  # Select necessary columns
                        dplyr::mutate(tot_r150_calc = r130-r140) %>%
                        dplyr::mutate(diff=round(tot_r150_calc-r150,0))
                      
                      
                      # Function to calculate average percentage difference with error handling
                      percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r150", "tot_r150_calc")  # Pass actual column names
                      print(percentage_diff_result)    
                      
                      # [1] "The aggregated percentage difference between r150 and tot_r150_calc is: 0 %."
                      
                
                # 170-Total income tax payable (to be completed if the result of the difference is positive) (row 130  row 140  row 160)---------
                
                      sum_result <- form_dass19_clean %>%
                        dplyr::select("Codul fiscal",
                                      "r130","r140","r160","r170") %>%  # Select necessary columns
                        dplyr::mutate(tot_r170_calc = r130-r140-r160) %>%
                        dplyr::mutate(diff=round(tot_r170_calc-r170,0))
                      
                      
                      # Function to calculate average percentage difference with error handling
                      percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r170", "tot_r170_calc")  # Pass actual column names
                      print(percentage_diff_result)    
                      
                      # [1] "The aggregated percentage difference between r170 and tot_r170_calc is: 0.36 %."
                
                # 180-Amount of over payment of income tax paid/withheld (to be filled in if the result of the difference is negative, without indicating the sign) (line 130 Ã¢ÂÂ line 140 Ã¢ÂÂ line 160)----------
                      
                      sum_result <- form_dass19_clean %>%
                        dplyr::select("Codul fiscal",
                                      "r130","r140","r160","r180") %>% 
                        dplyr::mutate(tot_r180_calc = ifelse(r130-r140-r160>0,0,abs(r130-r140-r160)))%>%
                        # r130-r140-r160)%>%
                        dplyr::mutate(diff=round(tot_r180_calc-r180,0))
                      
                      # # Function to calculate average percentage difference with error handling
                      percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r180", "tot_r180_calc")  # Pass actual column names
                      print(percentage_diff_result)
                
                      # [1] "The aggregated percentage difference between r180 and tot_r180_calc is: 0 %."
                      
                      
                      
                      
                      
                      
                      
                      
                      
                # Remark : form_dass19_annex1 and form_dass19_annex2 are checked with visual inspections       
                      
                      
      
      
  
                      
      # 3.VEN 12 Form-Declaration on income tax (Entrepreneurs) ---------------------------------
      
                    # Do tuka !!!!! 27/2/2025 da se dozavrsat ovie dve formi :
                      
      form_ven12<-read_excel("Data/UNIF VEN DAJ DASS/!VEN12_2023.xlsx", skip = 5)
      
      # Annexes
      form_ven12_annex1_2d<-read_excel("Data/UNIF VEN DAJ DASS/VEN12_2023 anexe.xlsx", sheet = "1.2D", skip = 3)
      form_ven12_annex2d<-read_excel("Data/UNIF VEN DAJ DASS/VEN12_2023 anexe.xlsx", sheet = "2D", skip = 4)
      form_ven12_annex2_1d<-read_excel("Data/UNIF VEN DAJ DASS/VEN12_2023 anexe.xlsx", sheet = "2.1D", skip = 4)
      form_ven12_annex4d<-read_excel("Data/UNIF VEN DAJ DASS/VEN12_2023 anexe.xlsx", sheet = "4D", skip = 3)
      form_ven12_annex5d<-read_excel("Data/UNIF VEN DAJ DASS/VEN12_2023 anexe.xlsx", sheet = "5D")
      form_ven12_annex6d<-read_excel("Data/UNIF VEN DAJ DASS/VEN12_2023 anexe.xlsx", sheet = "6D", skip = 4)
      form_ven12_annex9d<-read_excel("Data/UNIF VEN DAJ DASS/VEN12_2023 anexe.xlsx", sheet = "9D", skip = 4)
      form_ven12_annex10d<-read_excel("Data/UNIF VEN DAJ DASS/VEN12_2023 anexe.xlsx", sheet = "10D", skip = 3)
     


                  # 3.1. Form_ven12 Checking calculation logic--------------------------------------------------
                      # 010-Profit (loss) of the current management period until tax (row 0101 - row 0102) -------------------------------------------------------------------
                    
                          sum_result <- form_ven12 %>%
                                      dplyr::select("...1",
                                                "r0101","r0102","r010") %>%  # Select necessary columns
                                                dplyr::mutate(tot_r010_calc = r0101-r0102) %>%
                                                dplyr::mutate(diff=round(tot_r010_calc-r010,0))
                                              
                                              # Function to calculate average percentage difference with error handling
                                              percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r010", "tot_r010_calc")  # Pass actual column names
                                              print(percentage_diff_result)    
                                              
                                              
                                              View(sum_result)
                                              
                            # [1] "The aggregated percentage difference between r010 and tot_r010_calc is: 0 %."                
                          
                    
                      # 040-Income (losses) obtained in the fiscal period, taking into account adjustments (increases/decreases) (row 010 + row 020 - row 030)-----------------------
                    
                                              
                                              sum_result <- form_ven12 %>%
                                                dplyr::select("...1",
                                                              "r010","r020","r030","r040"
                                                ) %>%  # Select necessary columns
                                                dplyr::mutate(tot_r040_calc = r010+r020-r030) %>%
                                                dplyr::mutate(diff=round(tot_r040_calc-r040,0))
                                              
                                              
                                              # Function to calculate average percentage difference with error handling
                                              percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r040", "tot_r040_calc")  # Pass actual column names
                                              print(percentage_diff_result)    
                                              
                                              View(sum_result)
                    
                    #[1] "The aggregated percentage difference between r040 and tot_r040_calc is: 0 %."                          
                            
                    
                      # 050-The amount of expenses related to donations for philanthropic and sponsorship purposes in accordance with art.36 para. (1) of the Fiscal Code, within the established limits (row 040 Ã 5%)-----------------------------
                    
                                              
                                              sum_result <- form_ven12 %>%
                                                dplyr::select("...1",
                                                              "r040","r050") %>%  # Select necessary columns
                                                dplyr::mutate(tot_r050_calc = r040*0.05) %>%
                                                #dplyr::mutate(tot_r050_calc = ifelse(r040*0.05<0,0,r040*0.05))%>%
                                                dplyr::mutate(diff=round(tot_r050_calc-r050,0))
                                              
                                              
                                              # Function to calculate average percentage difference with error handling
                                              percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r050", "tot_r050_calc")  # Pass actual column names
                                              print(percentage_diff_result)    
                                              
                                              View(sum_result)
                    
                                   # [1] "The aggregated percentage difference between r050 and tot_r050_calc is: -99.51 %."          
                                              
                                        
                                              
                    
                      # 0701 Sum of exemptions (this indicator must not exceed the positive result of the calculation (row 040 - row 050 - row 060)-------------------------------
                  
                                            sum_result <- form_ven12 %>%
                                              dplyr::select("...1",
                                                            "r040","r050","r060","r0701") %>%  # Select necessary columns
                                              dplyr::mutate(tot_0701_calc = ifelse(r040-r050-r060<0,0,r040-r050-r060))%>%
                                              dplyr::mutate(diff=round(tot_0701_calc-r0701,0))
                  
                                            # Function to calculate average percentage difference with error handling
                                            percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r0701", "tot_0701_calc")  # Pass actual column names
                                            print(percentage_diff_result)
                  
                  
                                            View(sum_result)
                  
                          # [1] "The aggregated percentage difference between r0701 and tot_0701_calc is: -96.23 %."
                                            
                                            
                                            sum_new<-sum_result%>%
                                              dplyr::filter(diff != 0)%>%
                                              dplyr::select(-c(tot_0701_calc,diff))
                                            
                                            
                                            View(sum_new)
                                            
                                            
                                            # Load your existing workbook
                                            wb <- loadWorkbook("data_mda_c.xlsx")
                                            addWorksheet(wb, "ven12_0701")
                                            writeData(wb, "ven12_0701", sum_new)
                                            saveWorkbook(wb, "data_mda_c.xlsx", overwrite = TRUE)      
                                            
                                            
                                            
                                            
                      # 070 Amount of taxable income without taking into account the tax losses of previous years: -----------------
                                                #for taxpayers with the status of legal entity: (row 040 - row 050 - row 060) (only the positive result is indicated, and in case of calculating a negative indicator it is to be reflected in row 100);
                                                #for taxpayers with the status of natural person: (row 040 - row 050 - row 060 - row 0701) (only the positive result is indicated, and in case of calculating a negative indicator it is to be reflected in row 100)
                                                
                      
                                                sum_result <- form_ven12 %>%
                                                  dplyr::select("...1",
                                                                "r040","r050","r060","r070","r100") %>%  # Select necessary columns
                                                  #dplyr::mutate(tot_070_calc = r040-r050-r060) %>%
                                                dplyr::mutate(tot_070_calc = ifelse(r040-r050-r060<0,0,r040-r050-r060)) %>%
                                                  dplyr::mutate(diff=round(tot_070_calc-r070,0))
                                                
                                                # Function to calculate average percentage difference with error handling
                                                percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r070", "tot_070_calc")  # Pass actual column names
                                                print(percentage_diff_result)    
                                                
                                                
                                                View(sum_result)
                                                
                                                sum_new<-sum_result%>%
                                                  dplyr::filter(diff != 0)%>%
                                                  dplyr::select(-c(tot_070_calc,diff))
                                                
                                                
                                                View(sum_new)
                                                
                                                
                                                
                                                # Load your existing workbook
                                                wb <- loadWorkbook("data_mda_c.xlsx")
                                                addWorksheet(wb, "ven12_070")
                                                writeData(wb, "ven12_070", sum_new)
                                                saveWorkbook(wb, "data_mda_c.xlsx", overwrite = TRUE)
                                                
                                                
                                                
                      
                      # 0901-Amount of taxable income until the application of tax incentives (row 070 - row 080)--------------------------------------------
                      
                                                sum_result <- form_ven12 %>%
                                                  dplyr::select("...1",
                                                                "r070","r080","r0901") %>%  # Select necessary columns
                                                  dplyr::mutate(tot_0901_calc = r070-r080) %>%
                                                  dplyr::mutate(diff=round(tot_0901_calc-r0901,0))
                                                
                                                # Function to calculate average percentage difference with error handling
                                                percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r0901", "tot_0901_calc")  # Pass actual column names
                                                print(percentage_diff_result)    
                                                
                                                
                                                
                                                sum_new<-sum_result%>%
                                                  dplyr::filter(diff != 0)%>%
                                                  dplyr::select(-c(tot_070_calc,diff))
                                                
                                                
                                                View(sum_new)
                                                
                      # [1] "The aggregated percentage difference between r0901 and tot_0901_calc is: 0 %."
                         
                      
                      # 090-Amount of taxable income (row 0901 - row 0902)-------------------------------
                      
                                                sum_result <- form_ven12 %>%
                                                  dplyr::select("...1",
                                                                "r0901","r0902","r090") %>%  # Select necessary columns
                                                  dplyr::mutate(tot_r090_calc = r0901-r0902) %>%
                                                  dplyr::mutate(diff=round(tot_r090_calc-r0901,0))
                                                
                                                # Function to calculate average percentage difference with error handling
                                                percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r090", "tot_r090_calc")  # Pass actual column names
                                                print(percentage_diff_result)    
                      
                      # 100 Sum of tax losses (negative result calculated when determining the indicator in row 070)------------------------------
                      
                                                sum_result <- form_ven12 %>%
                                                  dplyr::select("...1",
                                                                "r010","r070","r100")%>%
                                                  dplyr::mutate(tot_r100_calc = ifelse(r010<0,abs(r010),0)) %>%
                                                  dplyr::mutate(diff=round(tot_r100_calc-r100,0))
                                              
                                   
                                              sum_new<-sum_result%>%
                                                dplyr::filter(diff != 0)%>%
                                                dplyr::select(-c(tot_r100_calc,diff))
                                              
                                              
                                              View(sum_new)
                                              
                                              
                                              
                                              
                                              # Load your existing workbook
                                              wb <- loadWorkbook("data_mda_c.xlsx")
                                              addWorksheet(wb, "ven12_100")
                                              writeData(wb, "ven12_100", sum_new)
                                              saveWorkbook(wb, "data_mda_c.xlsx", overwrite = TRUE)
                                              
                      
                      # 110 Income tax rate, %  ----------------------------------------------------------------------
                      
                                              
                                              sum_result <- form_ven12 %>%
                                                dplyr::select("...1",
                                                              "...6",
                                                              "r110")
                                              
                                              # sum_new<-sum_result%>%
                                              #   dplyr::filter(r110 == 0)
                                              # 
                                              # 
                                              # View(sum_new)
                                              # 
                                              # 
                                              # count(unique(sum_result$r110))
                                              # 
                                              # unique_values <- unique(sum_result$r110)
                                              # count_unique_values <- length(unique_values)
                                              # 
                                              # value_counts <- table(sum_result$r110)
                                              
                                              
                                              # Load your existing workbook
                                              wb <- loadWorkbook("data_mda_c.xlsx")
                                              addWorksheet(wb, "ven12_110")
                                              writeData(wb, "ven12_110", sum_result)
                                              saveWorkbook(wb, "data_mda_c.xlsx", overwrite = TRUE)
                                              
                      
                      # 120 Amount of income tax (row 090 x row 110) --------------------------------
                      
                                              sum_result <- form_ven12 %>%
                                                dplyr::select("...1",
                                                              "r090","r110","r120")%>%
                                                dplyr::mutate(tot_r120_calc = r090*(r110/100)) %>%
                                                dplyr::mutate(diff=round(tot_r120_calc-r120,0))
                                              
                                              
                                              View(sum_result)
                                              
                                              sum_new<-sum_result%>%
                                                dplyr::filter(diff != 0)%>%
                                                dplyr::select(-c(tot_r120_calc,diff))
                                              
                                              
                                              View(sum_new)
                                              
                                              # ova e prasano vo prethodnoto prasanje. Greskite se javuvat na mesta kade sto ima nuli. toa znaci deka imaat greski vo samite stapki
                                              
                                              
                                              
                            
                      # 150 Amount of income tax in the current fiscal period, excluding tax facilities (row 120 - row 130) -----------------------------------------------------------------------
                      
                                              
                                              sum_result <- form_ven12 %>%
                                                dplyr::select("...1",
                                                              "r120","r130","r150") %>%  # Select necessary columns
                                                dplyr::mutate(tot_r150_calc = r120-r130) %>%
                                                dplyr::mutate(diff=round(tot_r150_calc-r150,0))
                                              
                                              # Function to calculate average percentage difference with error handling
                                              percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r150", "tot_r150_calc")  # Pass actual column names
                                              print(percentage_diff_result)    
                                              
                      # [1] "The aggregated percentage difference between r150 and tot_r150_calc is: 0 %."                     
                       
                                              
                      
                      # 170 The amount of income tax liable to be reflected in the SIA "Taxpayer's current account" (row 150 - row 160)---------
                                              sum_result <- form_ven12 %>%
                                                dplyr::select("...1",
                                                              "r150","r160","r170") %>%  # Select necessary columns
                                                dplyr::mutate(tot_r170_calc = r150-r160) %>%
                                                dplyr::mutate(diff=round(tot_r170_calc-r170,0))
                                              
                                              # Function to calculate average percentage difference with error handling
                                              percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r170", "tot_r170_calc")  # Pass actual column names
                                              print(percentage_diff_result)  
                                              
                      # [1] "The aggregated percentage difference between r170 and tot_r170_calc is: 0.02 %."
                                              
                      
                      # 180 Total amount of income tax paid during the tax period (row 1801 + row 1802)-------------------------------
                      
                                              sum_result <- form_ven12 %>%
                                                dplyr::select("...1",
                                                              "r1801","r1802","r180") %>%  # Select necessary columns
                                                dplyr::mutate(tot_r180_calc = r1801+r1802) %>%
                                                dplyr::mutate(diff=round(tot_r180_calc-r180,0))
                                              
                                              # Function to calculate average percentage difference with error handling
                                              percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r180", "tot_r180_calc")  # Pass actual column names
                                              print(percentage_diff_result)  
                                                                
                                              
                                              View(sum_result)
                                              # [1] "The aggregated percentage difference between r180 and tot_r180_calc is: 0 %."
                      
                      # 190 Total income tax payable (row 150 - row 160 - row 180)-------------------------------------------------------------------------
                      
                                              sum_result <- form_ven12 %>%
                                                dplyr::select("...1",
                                                              "r150","r160","r180","r190") %>%  # Select necessary columns
                                                dplyr::mutate(tot_r190_calc = ifelse(r150-r160-r180<0,0,r150-r160-r180)) %>%
                                                dplyr::mutate(diff=round(tot_r190_calc-r190,0))
                                              
                                              # Function to calculate average percentage difference with error handling
                                              percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r190", "tot_r190_calc")  # Pass actual column names
                                              print(percentage_diff_result)  
                                              
                                              #[1] "The aggregated percentage difference between r190 and tot_r190_calc is: 0 %."
                      
                      # 200.Amount of over payment of income tax (row 160 + row 180 - row 150)----------------------------------------------------------------------
                      
                                              
                                              sum_result <- form_ven12 %>%
                                                dplyr::select("...1",
                                                              "r150","r160","r180","r200") %>%  # Select necessary columns
                                                dplyr::mutate(tot_r200_calc = ifelse(r160+r180-r150<0,0,r160+r180-r150)) %>%
                                                dplyr::mutate(diff=round(tot_r200_calc-r200,0))
                                              
                                              # Function to calculate average percentage difference with error handling
                                              percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"r200", "tot_r200_calc")  # Pass actual column names
                                              print(percentage_diff_result)  
                                              
                                      # [1] "The aggregated percentage difference between r200 and tot_r200_calc is: 0 %."   
                                              
                                              
                                              
                    
                                              
                      View(form_ven12_annex1_2d)            
                                              
                                              
                                              
                  
                  
                        # 3.2  form_ven12_annex1_2d--------------------------------------------------------------------
                         # ALL ZEROS
                        
                        # 3.2 Form_ven12_annex1_2d Checking calculation logic ------------------------------------------------
                            # Provereni se manuelno. Ima golem broj na koloni kade presmetka e na nacinot edinstveno so promena na znakot
                            
                            # form_ven12_annex9d ----------------------------------------------------
                            
                            
                            sum_result <- form_ven12_annex9d %>%
                              dplyr::select("tinc3_cds",
                                            "c4","c5","c6","c7","c8","c9","c10") %>%  # Select necessary columns
                              dplyr::mutate(tot_c10_calc= c6-c7)%>%
                              dplyr::mutate(diff=round(tot_c10_calc-c10,0))
                            
                            # Function to calculate average percentage difference with error handling
                            percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"c10", "tot_c10_calc")  # Pass actual column names
                            print(percentage_diff_result)  
                            
                            
                            sum_new<-sum_result%>%
                              dplyr::filter(diff != 0)
                            
                            
                            # Load your existing workbook
                            wb <- loadWorkbook("data_mda_c.xlsx")
                            addWorksheet(wb, "ven12_annex9d")
                            writeData(wb, "ven12_annex9d", sum_new)
                            saveWorkbook(wb, "data_mda_c.xlsx", overwrite = TRUE)
                            
                            
                            
                  
                                      
                            
  # 4.UNIF21 Form-Unified Tax Report (Farmers)  -------------------------------------------------------------------------

      form_unif21<-read_excel("Data/UNIF VEN DAJ DASS/UNIF21.xlsx", sheet = "UNIF21_tabel general_total  (2", skip = 5)
     
      
              # 010 Profit (losses) obtained in the management period until taxation (row 0101-0102)/------------------------------------
                  
                  sum_result <- form_unif21 %>%
                    dplyr::select("...1",
                                  "t1r010","t1r0101","t1r0102") %>%  # Select necessary columns
                    dplyr::mutate(tot_t1r010_calc =t1r0101- t1r0102) %>%
                    dplyr::mutate(diff=round(tot_t1r010_calc-t1r010,0))
                  
                  # Function to calculate average percentage difference with error handling
                  percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"t1r010", "tot_t1r010_calc")  # Pass actual column names
                  print(percentage_diff_result)  
              
                    # [1] "The aggregated percentage difference between t1r010 and tot_t1r010_calc is: -0.04 %."
              
              # 040-Income (losses) obtained in the fiscal period, taking into account adjustments (increases/decreases) (row 010 + row 020 - row 030)/ --------
              
                  sum_result <- form_unif21 %>%
                    dplyr::select("...1",
                                  "t1r010","t1r020","t1r030","t1r040") %>%  # Select necessary columns
                    dplyr::mutate(tot_t1r040_calc =t1r010+t1r020-t1r030) %>%
                    dplyr::mutate(diff=round(tot_t1r040_calc-t1r040,0))
                  
                  # Function to calculate average percentage difference with error handling
                  percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"t1r040", "tot_t1r040_calc")  # Pass actual column names
                  print(percentage_diff_result)  
                  
              
              # 050-The amount of expenses related to donations for philanthropic purposes and sponsorship for the benefit of the organizations specified in art.36 of the Fiscal Code, within the established limits------------------------------------------------------------
              
              
                  sum_result <- form_unif21 %>%
                    dplyr::select("...1",
                                  "t1r040","t1r050","t1r060")%>%  # Select necessary columns
                    dplyr::mutate(etr =t1r050/t1r040) 
                  # %>%
                  #   dplyr::mutate(tot_t1r040_calc =t1r010+t1r020-t1r030) %>%
                  #   dplyr::mutate(diff=round(tot_t1r040_calc-t1r040,0))
                  # 
                  # # Function to calculate average percentage difference with error handling
                  # percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"t1r040", "tot_t1r040_calc")  # Pass actual column names
                  # print(percentage_diff_result)  
                    
                    
              # 060-The amount of expenses related to donations for philanthropic purposes and sponsorship for the benefit of the organizations specified in art.36 of the Fiscal Code, within the established limits------------------------------------------------------------
                  
                  sum_result <- form_unif21 %>%
                    dplyr::select("...1",
                                  "t1r040","t1r050","t1r060")%>%  # Select necessary columns
                    dplyr::mutate(tot_t1r040_calc =t1r010+t1r020-t1r030) %>%
                    dplyr::mutate(diff=round(tot_t1r040_calc-t1r040,0))     
                  
                  View(sum_result)
                  
              
              # 070 The amount of taxable income without taking into account the tax losses of previous years (row 040 - row 050 - row 060 - row 0701) (only the result is indicated
              # positive, and in case of calculating a negative indicator it is to be reflected in line 100)
              
              
                  sum_result <- form_unif21 %>%
                    dplyr::select("...1",
                                  "t1r040","t1r050","t1r060","t1r0701","t1r070")%>%  # Select necessary columns
                    dplyr::mutate(tot_t1r170_calc = ifelse(t1r040-t1r050-t1r060-t1r0701<0,0,t1r040-t1r050-t1r060-t1r0701)) %>%
                    dplyr::mutate(diff=round(tot_t1r170_calc-t1r070,0))
                  
                  View(sum_result)
                  
                  # Function to calculate average percentage difference with error handling
                  percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"t1r070", "tot_t1r170_calc")  # Pass actual column names
                  print(percentage_diff_result)  
                  
                  # [1] "The aggregated percentage difference between t1r070 and tot_t1r170_calc is: -0.03 %."
                  
              
              # 0901-Amount of taxable income until the application of tax incentives (row 070 - row 080) --------
              
              
                  sum_result <- form_unif21 %>%
                    dplyr::select("...1",
                                  "t1r070","t1r080","t1r0901")%>%  # Select necessary columns
                    dplyr::mutate(tot_t1r0901_calc =t1r070-t1r080) %>%
                    dplyr::mutate(diff=round(tot_t1r0901_calc-t1r0901,0))
                  
                  View(sum_result)
                  
                  # Function to calculate average percentage difference with error handling
                  percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"t1r0901", "tot_t1r0901_calc")  # Pass actual column names
                  print(percentage_diff_result)  
                  
                  # [1] "The aggregated percentage difference between t1r0901 and tot_t1r0901_calc is: -0.01 %."
                  
              
              # 090 Amount of taxable income (row 0901 - row 0902) --------------------------------
              
                
                  sum_result <- form_unif21 %>%
                    dplyr::select("...1",
                                  "t1r0901","t1r0902","t1r090")%>%  # Select necessary columns
                    dplyr::mutate(tot_t1r090_calc =t1r0901-t1r0902) %>%
                    dplyr::mutate(diff=round(tot_t1r090_calc-t1r090,0))
                  
                  View(sum_result)
                  
                  # Function to calculate average percentage difference with error handling
                  percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"t1r090", "tot_t1r090_calc")  # Pass actual column names
                  print(percentage_diff_result)  
                  
                  # [1] "The aggregated percentage difference between t1r090 and tot_t1r090_calc is: 0 %."
                  
              
               
              # 150 Amount of taxable income (row 0901 - row 0902) --------------------------------
                  
                  
                  sum_result <- form_unif21 %>%
                    dplyr::select("...1",
                                  "t1r120","t1r130","t1r150")%>%  # Select necessary columns
                    dplyr::mutate(tot_t1r150_calc =t1r120-t1r130) %>%
                    dplyr::mutate(diff=round(tot_t1r150_calc-t1r150,0))
                  
                  View(sum_result)
                  
                  # Function to calculate average percentage difference with error handling
                  percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"t1r150", "tot_t1r150_calc")  # Pass actual column names
                  print(percentage_diff_result)  
                  
                  # [1] "The aggregated percentage difference between t1r150 and tot_t1r150_calc is: 0 %.
                  
              
              # 170 The amount of income tax liable to be reflected in the taxpayer's personal file (line 150 - line 160)-----------------------------
              
                  sum_result <- form_unif21 %>%
                    dplyr::select("...1",
                                  "t1r150","t1r160","t1r170")%>%  # Select necessary columns
                    dplyr::mutate(tot_t1r170_calc =t1r150-t1r160) %>%
                    dplyr::mutate(diff=round(tot_t1r170_calc-t1r170,0))
                  
                  View(sum_result)
                  
                  # Function to calculate average percentage difference with error handling
                  percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"t1r170", "tot_t1r170_calc")  # Pass actual column names
                  print(percentage_diff_result)  
              
                  # 1] "The aggregated percentage difference between t1r170 and tot_t1r170_calc is: 0 %."
                  
              
              # 190 Total income tax payable (row 150 - row 160 - row 180) -------------------------------------------
              
                  sum_result <- form_unif21 %>%
                    dplyr::select("...1",
                                  "t1r150","t1r160","t1r180","t1r190")%>%  # Select necessary columns
                    dplyr::mutate(tot_t1r190_calc =ifelse(t1r150-t1r160-t1r180<0,0,t1r150-t1r160-t1r180)) %>%
                    dplyr::mutate(diff=round(tot_t1r190_calc-t1r190,0))
                  
                  View(sum_result)
                  
                  # Function to calculate average percentage difference with error handling
                  percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"t1r190", "tot_t1r190_calc")  # Pass actual column names
                  print(percentage_diff_result)  
                  
                  # [1] "The aggregated percentage difference between t1r190 and tot_t1r190_calc is: 0 %."
                  
              
              # 200 Amount of over payment of income tax (row 160 + row 180 - row 150)
                  
                  
                  sum_result <- form_unif21 %>%
                    dplyr::select("...1",
                                  "t1r150","t1r160","t1r180","t1r150","t1r200")%>%  # Select necessary columns
                    dplyr::mutate(tot_t1r200_calc =ifelse(t1r160+t1r180-t1r150<0,0,t1r160+t1r180-t1r150)) %>%
                    dplyr::mutate(diff=round(tot_t1r200_calc-t1r200,0))
                  
                  View(sum_result)
                  
                  # Function to calculate average percentage difference with error handling
                  percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"t1r200", "tot_t1r200_calc")  # Pass actual column names
                  print(percentage_diff_result)  
                  
              # [1] "The aggregated percentage difference between t1r200 and tot_t1r200_calc is: 0 %."
                  
                  
              
              # Annex 1 to table no.1 ------------------------------------
              
              
                  
                  sum_result <- form_unif21 %>%
                    dplyr::select("...1",
                                  "a1t1r1201c2","a1t1r1201c3","a1t1r1201c4",
                                  "a1t1r1202c2","a1t1r1202c3","a1t1r1202c4",
                                  "a1t1r120c2","a1t1r120c3","a1t1r120c4")%>%  # Select necessary columns
                    dplyr::mutate(tot_a1t1r1201c4_calc =a1t1r1201c2*(a1t1r1201c3/100))%>%
                    dplyr::mutate(tot_a1t1r1202c4_calc =a1t1r1202c2*(a1t1r1202c3/100))%>%
                    dplyr::mutate(tot_a1t1r120c4_calc =a1t1r120c2*(a1t1r120c3/100))%>%
                    dplyr::mutate(diff1=round(tot_a1t1r1201c4_calc-a1t1r1201c4,0))%>%
                    dplyr::mutate(diff2=round(tot_a1t1r1202c4_calc-a1t1r1202c4,0))%>%
                    dplyr::mutate(diff3=round(tot_a1t1r120c4_calc-a1t1r120c4,0))
                  
                  View(sum_result)
                  
                  # # Function to calculate average percentage difference with error handling
                  # percentage_diff_result <- calculate_aggregated_percentage_diff(sum_result,"t1r200", "tot_t1r200_calc")  # Pass actual column names
                  # print(percentage_diff_result)  
                  # 
                  
                  # Podatocite se dobri
                 
                  
                 # write.csv(sum_result,"sum_result_test.csv")
                  
              # Annex 2 to table no.1-----------------------------------------------
                  
                  sum_result <- form_unif21 %>%
                    dplyr::select("...1",
                                  "a2t1totc6","a2t1totc7","a2t1totc8","a2t1totc9","a2t1totc10","a2t1totc11")
                  
                  
                  View(sum_result)
                  
                  
                  write.csv(sum_result,"sum_result_test.csv")
                  
                  
                  # Podatocite se dobri
                  
                  # Annex 3 to table no.1 -----------------------------
                  
                  
                  sum_result <- form_unif21 %>%
                    dplyr::select("...1",
                                  "a3t1r1c1","a3t1r1c2","a3t1r1c3","a3t1r1c4",   
                                  "a3t1r2c1","a3t1r2c2","a3t1r2c3","a3t1r2c4" )
                  
                  
                  write.csv(sum_result,"sum_result_test.csv")
                  
                  # Podatocite se dobri
                  
                  
              # Annex 4 to table no.1 -----------------------------
                  
                  
                  sum_result <- form_unif21 %>%
                    dplyr::select("...1",
                                  "a4t1totc3" )
                  
                  
                  write.csv(sum_result,"sum_result_test.csv")
                  
                  # Podatocite se dobri
                  
                  View(sum_result)
                  
                  
                  
              
                  
              # Annex 5 to table no.1 ------------------------------------    
                  
                  
                  sum_result <- form_unif21 %>%
                    dplyr::select("...1",
                                  "a5t1totc4","a5t1totc5","a5t1totc6",
                                  "a5t1totc7","a5t1totc8",  
                                  "a5t1totc9","a5t1totc10")%>%  # Select necessary columns
                    dplyr::mutate(tot_a1t1r1201c4_calc =a1t1r1201c2*(a1t1r1201c3/100))%>%
                    dplyr::mutate(tot_a1t1r1202c4_calc =a1t1r1202c2*(a1t1r1202c3/100))%>%
                    dplyr::mutate(tot_a1t1r120c4_calc =a1t1r120c2*(a1t1r120c3/100))%>%
                    dplyr::mutate(diff1=round(tot_a1t1r1201c4_calc-a1t1r1201c4,0))%>%
                    dplyr::mutate(diff2=round(tot_a1t1r1202c4_calc-a1t1r1202c4,0))%>%
                    dplyr::mutate(diff3=round(tot_a1t1r120c4_calc-a1t1r120c4,0))
                  
                  View(sum_result)
                  
                  write.csv(sum_result,"sum_result_test.csv")
                  
                  
                  # Podatocite se dobri
              
              # Table no.3 ----------------------------------------------------------
              
                  
                  sum_result <- form_unif21 %>%
                    dplyr::select("...1",
                                  "t3totc6","t3totc8",
                                  "t3totc9","t3totc10",
                                  "t3totc11","t3totc12",    
                                  "t3totc13","t3totc14",    
                                  "t3totc15","t3totc16")
                    #               )%>%  # Select necessary columns
                    # dplyr::mutate(tot_a1t1r1201c4_calc =a1t1r1201c2*(a1t1r1201c3/100))%>%
                    # dplyr::mutate(tot_a1t1r1202c4_calc =a1t1r1202c2*(a1t1r1202c3/100))%>%
                    # dplyr::mutate(tot_a1t1r120c4_calc =a1t1r120c2*(a1t1r120c3/100))%>%
                    # dplyr::mutate(diff1=round(tot_a1t1r1201c4_calc-a1t1r1201c4,0))%>%
                    # dplyr::mutate(diff2=round(tot_a1t1r1202c4_calc-a1t1r1202c4,0))%>%
                    # dplyr::mutate(diff3=round(tot_a1t1r120c4_calc-a1t1r120c4,0))
                  
                  View(sum_result)
                  
                  
                  write.csv(sum_result,"sum_result_test.csv")
                  
                  # Podatocite se dobri
              
              # ----------------------------------------------------------------------
                 
                  sum_result <- form_unif21 %>%
                    dplyr::select("...1",
                                  "t4totc8",
                                  "t4totc9"
                                  )
                  
                  
                  write.csv(sum_result,"sum_result_test.csv")
                  
                  # Podatocite se dobri
                  
                  View(sum_result)
                  
              
              
                  
              
              
              
                  
                  
                  
                  