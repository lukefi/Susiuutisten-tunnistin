# Simple example to predict with fitted model


#The code was developed as part of the LIFE BOREALWOLF project (LIFE BOREALWOLF, (LIFE18 NAT/FI/000394).
#The project, European Commission or CINEA takes no responsibility for the code or using of the information it contains.
#The code is licensed under the MIT license.
# Copyright (c) 2025 Natural Resources Institute Finland

# Libs
library('tidyverse')
library('progress')
library('tidytext')
library('lubridate')
library('fs')
library('tidymodels')
library('udpipe')
library('textfeatures')


## Helper funcs ##

# Load recipe or model file
load_rds_or_qs <- function(file_path,...){
  
  
  if(path_ext(file_path )== "rds"){
    loaded_data <- readRDS(file_path)
  }else{
    loaded_data <- qs::qread(file_path)
    
  }
  
  return(loaded_data)
}

# calculate predictions using threshold
calculate_predictions_with_threshold <- function(susi_uutiset_df,threshold=0.5, buffer=0.2,... ){
  
  # use recipe to prep data
  susi_uutiset_df_baked <- bake(prepped_recipe, new_data = susi_uutiset_df)
  
  
  
  #Predict
  resultz <- predict(fitted_model,susi_uutiset_df_baked, type = "prob") %>%  
    bind_cols(susi_uutiset_df)
  
  
  lvls <- factor(c("NO","YES"))
  
  resultz <- resultz %>% 
    
    mutate(
      .pred_tresh = probably::make_two_class_pred(
        estimate = .pred_NO, 
        levels = levels(lvls), 
        threshold = threshold,
        buffer = buffer
      ),.before=doc_id) %>% 
    mutate(.pred_tresh_fct = as.factor(.pred_tresh),.before=doc_id) 
  
  return(resultz)
}

# data wrangle
data_wrangle <- function(susi_uutiset_raw){
  
  susi_uutiset_raw  %>% 
    mutate(date=lubridate::ymd_hms(date,tz = "UTC"),
           source=factor(source)) %>% 
    mutate(month=month(date, label = TRUE, locale="English")) %>% 
    select(doc_id,month,source,title,highlight) %>% 
    mutate(across(title:highlight,.fns = ~replace_na(.x," ")))
  
}

# predict i.e. data wrangle and prediction
predict_fitted_model <- function(susi_uutiset_raw,threshold=0.5, buffer=0.2,...){
  
  
  # Data wrangle
  
  susi_uutiset_osa_df <- data_wrangle(susi_uutiset_raw)
  
  
  # Predict
  resultz <- calculate_predictions_with_threshold(susi_uutiset_osa_df,threshold=threshold,buffer=buffer)
  
  
  return(resultz)
}



## Load model ##


# prepped recipe i.e. preprocessing of data

path_prepped_recipe <- path("PREPPED_RECIPE_PATH")

prepped_recipe <- load_rds_or_qs(path_prepped_recipe)

# fitted model

path_model <- path("FITTED_MODEL_PATH")

fitted_model <- load_rds_or_qs(path_model)


## Example


example_input_data <- tibble(doc_id = c("doc_123"),date=c(lubridate::ymd("20200113")),source=c("Helsingin sanomat"),title = c("Susia nähty Helsingissä"),highlight=c("Lenkkeilijä kohtasi suden Vuosaaressa..."))



prediction_results <- predict_fitted_model(example_input_data,threshold=0.5, buffer=0.2)


