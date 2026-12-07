library(data.table)

#PIT <- readRDS("Data/PIT_26092026.rds")

PIT <- readRDS("Data/PIT/ProcessedData/PIT_27112026.rds")


View(PIT)



# 1. ----------------------------------------------------------------------


# Aggregate by codsur_cdc, metrics as separate columns in million lei
by_types_of_incomes <- PIT[, .(
  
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




# 2. NACE -----------------------------------------------------------------



## ADD NACE


library(dplyr)
library(tibble)

# 1. NACE section names ----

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

# 2. Division-to-section lookup (NACE Rev. 2) ----

df_nace_lookup <- tribble(
  ~nace_2, ~section,
  # A - Agriculture, forestry and fishing
  "01", "A", "02", "A", "03", "A",
  # B - Mining and quarrying
  "05", "B", "06", "B", "07", "B", "08", "B", "09", "B",
  # C - Manufacturing
  "10", "C", "11", "C", "12", "C", "13", "C", "14", "C",
  "15", "C", "16", "C", "17", "C", "18", "C", "19", "C",
  "20", "C", "21", "C", "22", "C", "23", "C", "24", "C",
  "25", "C", "26", "C", "27", "C", "28", "C", "29", "C",
  "30", "C", "31", "C", "32", "C", "33", "C",
  # D - Electricity, gas, steam and air conditioning supply
  "35", "D",
  # E - Water supply; sewerage; waste management
  "36", "E", "37", "E", "38", "E", "39", "E",
  # F - Construction
  "41", "F", "42", "F", "43", "F",
  # G - Wholesale and retail trade
  "45", "G", "46", "G", "47", "G",
  # H - Transportation and storage
  "49", "H", "50", "H", "51", "H", "52", "H", "53", "H",
  # I - Accommodation and food service activities
  "55", "I", "56", "I",
  # J - Information and communication
  "58", "J", "59", "J", "60", "J", "61", "J", "62", "J", "63", "J",
  # K - Financial and insurance activities
  "64", "K", "65", "K", "66", "K",
  # L - Real estate activities
  "68", "L",
  # M - Professional, scientific and technical activities
  "69", "M", "70", "M", "71", "M", "72", "M", "73", "M", "74", "M", "75", "M",
  # N - Administrative and support service activities
  "77", "N", "78", "N", "79", "N", "80", "N", "81", "N", "82", "N",
  # O - Public administration and defence
  "84", "O",
  # P - Education
  "85", "P",
  # Q - Human health and social work activities
  "86", "Q", "87", "Q", "88", "Q",
  # R - Arts, entertainment and recreation
  "90", "R", "91", "R", "92", "R", "93", "R",
  # S - Other service activities
  "94", "S", "95", "S", "96", "S",
  # T - Activities of households as employers
  "97", "T", "98", "T",
  # U - Activities of extraterritorial organisations and bodies
  "99", "U"
)



#  3. Join to your main table 
PIT_tmp_NACE <- PIT %>%
  mutate(nace_2 = as.character(nace_2)) %>%
  left_join(df_nace_lookup, by = "nace_2") %>%
  left_join(df_nace_names, by = "section") %>%
  mutate(
    section          = coalesce(section, "Other"),
    nace_description = coalesce(nace_description, "Other")
  )


View(PIT_tmp_NACE)  




# 2.2  ALL TYPES OF INCOMESS ---------------------------------------------------------------------

by_types_of_nace <- PIT_tmp_NACE[, .(
  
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

write.csv(by_types_of_nace,"by_types_of_nace.csv")



# 2.3 ONLY WAGES  ---------------------------------------------------------------------

by_types_of_nace_WAGES <- PIT_tmp_NACE[codsur_cdc == "SAL", .(
  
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
                
                View(by_types_of_nace_WAGES)
                
                
                write.csv(by_types_of_nace_WAGES,"by_types_of_nace_WAGES.csv")


# Types of incomes by taxpayers -------------------------------------------

                # Warning !!! to SLOW.....
                
                # # Step1 Set the person ID column ----
                # 
                # id_col <- "tinsal_cds"
                # stopifnot(id_col %in% names(PIT))
                # 
                # cat("Unique people:", uniqueN(PIT[[id_col]]), "\n")
                # 
                # # Step2 Number of distinct income types per person ----
                # # uniqueN counts each codsur_cdc once per person, so several rows of the same type count as one
                # 
                # person_income_types <- PIT[!is.na(codsur_cdc),
                #                            .(n_income_types = uniqueN(codsur_cdc)),
                #                            by = id_col]
                # 
                # # Step3 Maximum, average and median across people ----
                # 
                # cat("People with at least one income type:", nrow(person_income_types), "\n")
                # cat("Maximum income types per person:", max(person_income_types$n_income_types), "\n")
                # cat("Average income types per person:", round(mean(person_income_types$n_income_types), 2), "\n")
                # cat("Median income types per person:", median(person_income_types$n_income_types), "\n")
                # 
                # # Step4 How many people have 1, 2, 3, ... income types ----
                # 
                # distribution <- person_income_types[, .(n_people = .N), by = n_income_types][order(n_income_types)]
                # distribution[, share_pct := round(100 * n_people / sum(n_people), 2)]
                # View(distribution)
                # 
                # write.xlsx(distribution,"distribution.xlsx")
                # 
                # # Step5 Number of people per income type ----
                # 
                # people_per_type <- PIT[!is.na(codsur_cdc),
                #                        .(n_people = uniqueN(get(id_col))),
                #                        by = codsur_cdc][order(-n_people)]
                # View(people_per_type)

                

# Heat Map ----------------------------------------------------------------
                
                
                # 1. Prepare data --
                
                income_structure_base <- as.data.table(copy(PIT))
                
                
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
                
                
                
                




# CET18 -------------------------------------------------------------------


                CET18_tmp <- readRDS("Data/PIT/ProcessedData/CET18_27112026.rds")

                
                
                View(CET18_tmp)



                
                length(unique(CET18_tmp$`IDNP codificat`))
                NROW(CET18_tmp)
