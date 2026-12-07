library(readxl)

# Dictionaries ------------------------------------------------------------

  # 1.Form CET18 ---------------------------------------------------
  
  
              d_tippers_cdn_cet18 <- read_excel("final DataClarification descrierea.xlsx", 
                                             sheet = "Form CET18", range = "A6:B12")
              
              d_sts_office_cet18 <- read_excel("final DataClarification descrierea.xlsx", 
                                            sheet = "Form CET18", range = "D6:E50")
              
              d_a4_tara_cet18<- read_excel("final DataClarification descrierea.xlsx", 
                                        sheet = "Form CET18", range = "G6:H48")
              
              d_a5_tara_cet18<- read_excel("final DataClarification descrierea.xlsx", 
                                        sheet = "Form CET18", range = "J6:K47")
              
              d_location_cet18<- read_excel("final DataClarification descrierea.xlsx", 
                                         sheet = "Form CET18", range = "M6:N897")
              
              d_block_cet18<- read_excel("final DataClarification descrierea.xlsx", 
                                      sheet = "Form CET18", range = "P6:Q27")
              
              d_message_ind_cet18<- read_excel("final DataClarification descrierea.xlsx", 
                                            sheet = "Form CET18", range = "S6:T8")
              
              d_nr_rind_num_cet18<- read_excel("final DataClarification descrierea.xlsx", 
                                            sheet = "Form CET18", range = "V6:W150")
  
  
  # 2.FORM AI17 ---------------------------------------------------------------
  # DDF - Territorial  Fiscal Service Department
  
            d_cod_ddf_ai17<- read_excel("final DataClarification descrierea.xlsx", 
                                      sheet = "FORM AI17", range = "D4:E44")
  
  # 3.FORM IALS21 ----------------------------------------------------------
  
            d_sts_office_cdc_ials21<- read_excel("final DataClarification descrierea.xlsx", 
                                             sheet = "FORM IALS21", range = "B5:C45")      
            
            
            d_location_cdc_ials21<- read_excel("final DataClarification descrierea.xlsx", 
                                           sheet = "FORM IALS21", range = "E5:F1236")    
            
            
            d_activity_cdc_ials21<- read_excel("final DataClarification descrierea.xlsx", 
                                           sheet = "FORM IALS21", range = "H5:I564")    
            
            
            d_nrinscr_num_ials21<- read_excel("final DataClarification descrierea.xlsx", 
                                          sheet = "FORM IALS21", range = "K5:L795") 
            
            
            d_codsur_cdc_ials21<- read_excel("final DataClarification descrierea.xlsx", 
                                         sheet = "FORM IALS21", range = "N5:O32") 
            
            
            d_short_names_ials21<- read_excel("final DataClarification descrierea.xlsx", 
                                          sheet = "FORM IALS21", range = "T5:U40") 
            
  
  
  # Convert fist column into charters 
  
  
            convert_first_column_to_character_fun <- function(...) {
              # Get the names of the data frames passed as arguments
              df_names <- as.list(match.call())[-1]
              
              # Iterate over each data frame name
              for (df_name in df_names) {
                # Get the data frame by its name
                df <- get(df_name)
                
                # Check if the data frame is not empty
                if (nrow(df) > 0) {
                  # Convert the first column to character format
                  df[[1]] <- as.character(df[[1]])
                }
                
                # Assign the modified data frame back to its original name
                assign(df_name, df, envir = .GlobalEnv)
              }
            }
            
            
            
            convert_first_column_to_character_fun(
                                                  "d_tippers_cdn_cet18",
                                                  "d_sts_office_cet18",
                                                  "d_a4_tara_cet18",
                                                  "d_a5_tara_cet18",
                                                  "d_location_cet18",
                                                  "d_block_cet18",
                                                  "d_message_ind_cet18",
                                                  "d_nr_rind_num_cet18",
                                                  "d_cod_ddf_ai17",
                                                  "d_sts_office_cdc_ials21",
                                                  "d_location_cdc_ials21",
                                                  "d_activity_cdc_ials21",
                                                  "d_nrinscr_num_ials21",
                                                  "d_codsur_cdc_ials21"
                                                )
                                      

# 4.3.FORM FORM_VEN12 ---------------------------------------------------------------------

            d_form_ven12<-data.frame(
                                      type_of_letter=c("A","B","C","E"),
                                      type_of_code=c("0","1","2","4"),
                                      type_of_person=c("ind_entrep","sole_prop","farmers","legal_person_prof"))

          #  (A- 0, B- 1, C- 2, E- 4)"	
            

# FORM DJ17 ---------------------------------------------------------------


            d_form_dj17 <- data.frame(
              Code = c("A", "B", "C", "C1", "D", "Is", "F", "G"),
              Description = c("Notary", "Bailiff", "Law Office", "Attorney-at-law who is part of a law firm", "Trainee lawyer", "Authorized Manager", "Mediator", "Forensic Expert")
            )
            