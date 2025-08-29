# Simple wrangle to modify data

#The code was developed as part of the LIFE BOREALWOLF project (LIFE BOREALWOLF, (LIFE18 NAT/FI/000394).
#The project, European Commission or CINEA takes no responsibility for the code or using of the information it contains.
#The code is licensed under the MIT license.
# Copyright (c) 2025 Natural Resources Institute Finland

library('tidyverse')
library('progress')
library('lubridate')
library('fs')


## LOAD DATA ## 

load_data <- function(){
  
  
  

  # Path to input excel file and sheet name in that excel and skip rows or no in that sheet.
  input_file_path <- path("INPUT_FILE_PATH")
  sheet_name <- "Liana-tietokanta"
  skip_n_rows <- 5
  
  if(!file_exists(input_file_path)){
    
    stop("Input file missing")
    
  }
  
  
  
  # Loading data
  susi_uutiset_raw<-readxl::read_excel(input_file_path,col_names = TRUE,col_types="text" ,skip = skip_n_rows,sheet = sheet_name )
  
  
  # Cleaning colnmaes
  susi_uutiset_raw <- susi_uutiset_raw %>%  janitor::clean_names()
  
  
  
  
  ## DATA WRANGLE ##
  
  
  
  #Ennustus ilman koko uutistekstiä...
  #Filter only relevant columns (id, month of publication, target variable, and predictor variables) and change date as datetime and source as factor
  susi_uutiset_osa_df <- susi_uutiset_raw  %>% 
    filter(!is.na(ei_susiuutinen)) %>% 
    mutate(date=lubridate::ymd_hms(date,tz = "UTC"),
           source=factor(source)) %>% 
    mutate(month=month(date, label = TRUE, locale="English")) %>% 
    select(doc_id,month,source,ei_susiuutinen,title,highlight) %>% 
    mutate(across(title:highlight,.fns = ~replace_na(.x," ")))
  
  
  # Make change reverse target variable i.e. 1 = yes wolf news
  susi_uutiset_osa_df <-susi_uutiset_osa_df %>% 
    mutate(kylla_susiuutinen=ifelse(ei_susiuutinen==0,"YES","NO")) %>%  
    mutate(kylla_susiuutinen=factor(kylla_susiuutinen)) %>% 
    select(-ei_susiuutinen) 
  
  return(susi_uutiset_osa_df)
  
  
  
  
}





