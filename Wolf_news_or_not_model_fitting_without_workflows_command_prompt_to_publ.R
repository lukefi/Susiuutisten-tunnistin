# Wolf or not predictor

# Note does not utilize workflows (https://workflows.tidymodels.org/) due to error of handling of strings_as_factors in early versions.

# Script is designed to be run in command prompt
# Using command "Rscript Wolf_news_or_not_model_fitting_without_workflows_command_prompt_to_publ.R"

#The code was developed as part of the LIFE BOREALWOLF project (LIFE BOREALWOLF, (LIFE18 NAT/FI/000394).
#The project, European Commission or CINEA takes no responsibility for the code or using of the information it contains.
#The code is licensed under the MIT license.
# Copyright (c) 2025 Natural Resources Institute Finland


### LIBRARIES ###

library('tidyverse')
library('progress')
library('tidytext')
library('lubridate')
library('fs')
library('tidymodels')
library('textrecipes') 
library('usemodels')
library('udpipe')
#library('textfeatures') #Does not work any more  12022025
library('embed')
library('finetune')
library('parallel')

## working director check ##

print(str_c("Working directory: ",path_wd()),sep="")



## HELPER FUNCS ##

make_dir_if_not_exists <- function(root_dir,new_dir,...){
  
  tmp_path <- path(path_tidy(root_dir),new_dir)
  
  #Create if not exists  
  if (!dir_exists(tmp_path)){
    dir_create(tmp_path)
    
  }
  
  return(tmp_path)  
}

prety_object_size <- function(x){
  lobstr::obj_size(x) %>%  as.numeric() %>%  prettyunits::pretty_bytes()
}


## GET DATA ##

# Data loading script

source(path(path_wd(),"Wolf_news_or_not_data_wrangle_command_prompt_to_publ.R"))


# Load data

susi_uutiset_df <- load_data()

## Embeddings ##


# Load used word embeddings (finnish_4B_parsebank_skgram_ISO)
# The loading needs to be changed to match file type. Here Feather-file format (https://arrow.apache.org/docs/python/feather.html)

path_to_embedding_data_output <- fs::path("EMBEDDING_FILE_PATH")
embeddings_finnish_4B_parsebank_skgram <- arrow::read_feather(path_to_embedding_data_output)


## Language model## 

# This is used for POS-tagging

#Download
udmodel_finnish <- udpipe_download_model(language = "finnish")



# Message to user
message(str_c(lubridate::now(),": ","All data loaded.",sep=""))


### TRAIN TEST SPLIT ###

set.seed(2135) # Replication

susi_or_not_split <- initial_split(susi_uutiset_df, strata = kylla_susiuutinen,prop = 3/4)

# Splits
susi_or_not_train <- training(susi_or_not_split)
susi_or_not_test <- testing(susi_or_not_split)



### BUILD RECIPE ###


# Data preprocessing using recipes (https://recipes.tidymodels.org/)


# CUSTOM TEXTFEATURE EXTRACTION #

n_puncts<-function (x){
  na <- is.na(x)
  if (all(na)) 
    return(0)
  x <- gsub("!|\\.|\\,", "", x)
  m <- gregexpr("[[:punct:]]", x)
  x <- purrr::map_int(m, ~sum(.x > 0, na.rm = TRUE))
  x[na] <- NA_integer_
  x
}

n_nonasciis<-function (x){
  na <- is.na(x)
  if (all(na)) 
    return(0)
  x <- iconv(x, from = "UTF-8", to = "ASCII", sub = "[NONASCII]")
  m <- gregexpr("\\[NONASCII\\]", x)
  x <- purrr::map_int(m, ~sum(.x > 0, na.rm = TRUE))
  x[na] <- NA_integer_
  x
}

n_uq_urls <- function (x){
  na <- is.na(x)
  if (all(na)) 
    return(0)
  m <- gregexpr("https?", x)
  x <- regmatches(x, m)
  x <- lapply(x, unique)
  x <- lengths(x)
  x[na] <- NA_integer_
  x
}

n_urls <- function (x){
  na <- is.na(x)
  if (all(na)) 
    return(0)
  m <- gregexpr("https?", x)
  x <- purrr::map_int(m, ~sum(.x > 0, na.rm = TRUE))
  x[na] <- NA_integer_
  x
}

n_lowers<-function(x){
  na <- is.na(x)
  if (all(na)) 
    return(0)
  m <- gregexpr("[[:lower:]]", x)
  x <- purrr::map_int(m, ~sum(.x > 0, na.rm = TRUE))
  x[na] <- NA_integer_
  x
}

n_caps<-function(x){
  na <- is.na(x)
  if (all(na)) 
    return(0)
  m <- gregexpr("[[:upper:]]", x)
  x <- purrr::map_int(m, ~sum(.x > 0, na.rm = TRUE))
  x[na] <- NA_integer_
  x
}

n_extraspaces <- function(x){
  na <- is.na(x)
  if (all(na)) 
    return(0)
  m <- gregexpr("\\s{2}|\\t|\\n", x)
  x <- purrr::map_int(m, ~sum(.x > 0, na.rm = TRUE))
  x[na] <- NA_integer_
  x
}

n_exclaims<-function(x){
  na <- is.na(x)
  if (all(na)) 
    return(0)
  m <- gregexpr("\\!", x)
  x <- purrr::map_int(m, ~sum(.x > 0, na.rm = TRUE))
  x[na] <- NA_integer_
  x
}

n_periods <- function(x){
  na <- is.na(x)
  if (all(na)) 
    return(0)
  m <- gregexpr("\\.", x)
  x <- purrr::map_int(m, ~sum(.x > 0, na.rm = TRUE))
  x[na] <- NA_integer_
  x
}

n_commas <- function(x){
  na <- is.na(x)
  if (all(na)) 
    return(0)
  m <- gregexpr(",", x)
  x <- purrr::map_int(m, ~sum(.x > 0, na.rm = TRUE))
  x[na] <- NA_integer_
  x
}

n_digits <- function(x){
  na <- is.na(x)
  if (all(na)) 
    return(0)
  m <- gregexpr("\\d", x)
  x <- purrr::map_int(m, ~sum(.x > 0, na.rm = TRUE))
  x[na] <- NA_integer_
  x
}

n_charS <- function(x){
  na <- is.na(x)
  if (all(na)) 
    return(0)
  x <- gsub("\\s", "", x)
  x <- nchar(x)
  x[na] <- NA_integer_
  x
}

n_uq_charS <- function(x){
  na <- is.na(x)
  if (all(na)) 
    return(0)
  x <- gsub("\\s", "", x)
  x <- strsplit(x, "")
  x <- lapply(x, unique)
  x <- lengths(x)
  x[na] <- NA_integer_
  x
}

n_uq_words <- function(x){
  na <- is.na(x)
  if (all(na)) 
    return(0)
  x <- gsub("\\d", "", x)
  x <- strsplit(x, "\\s+")
  x <- lapply(x, unique)
  x <- lengths(x)
  x[na] <- NA_integer_
  x
}

n_words <- function(x){
  na <- is.na(x)
  if (all(na)) 
    return(0)
  x <- gsub("\\d", "", x)
  x <- strsplit(x, "\\s+")
  x <- lengths(x)
  x[na] <- NA_integer_
  x
}


extract_funs <- list(
  n_puncts = n_puncts,
  n_nonasciis = n_nonasciis,
  n_uq_urls = n_uq_urls,
  n_urls = n_urls,
  n_lowers = n_lowers,
  n_caps = n_caps,
  n_extraspaces = n_extraspaces,
  n_exclaims = n_exclaims,
  n_periods = n_periods,
  n_commas = n_commas,
  n_digits = n_digits,
  n_charS = n_charS,
  n_uq_charS = n_uq_charS,
  n_uq_words = n_uq_words,
  n_words = n_words
)

#https://www.hvitfeldt.me/blog/textrecipes-series-pretrained-word-embeddings/
#https://textrecipes.tidymodels.org/reference/step_word_embeddings.html
# https://towardsdatascience.com/document-embedding-techniques-fed3e7a6a25d LUE
#https://embed.tidymodels.org/articles/Applications/Tensorflow.html LUE

## Recipe ##

rec_susi_or_not_embeddings <- recipe(kylla_susiuutinen ~ ., data = susi_or_not_train) %>% # formula
  step_text_normalization(source,title,highlight) %>% 
  update_role(doc_id,new_role =  "ID") %>% 
  step_filter(title !="…" & title !="FALSE") %>% 
  step_filter(highlight !="…" & highlight !="FALSE") %>% 
  step_novel(source) %>% 
  step_unknown(source) %>% 
  step_other(source,threshold = 5,other = "Other")  %>% 
  step_dummy(source,month,keep_original_cols = FALSE,one_hot=TRUE) %>% #one hot encode source(i.e. where news has been published) and month
  step_mutate(title_copy = title) %>%
  step_mutate(highlight_copy = highlight) %>%
  step_textfeature(title_copy, extract_functions = extract_funs,keep_original_cols=FALSE) %>%
  step_textfeature(highlight_copy, extract_functions = extract_funs,keep_original_cols=FALSE) %>% 
  
  step_rename_at(
    starts_with("textfeature_"),
    fn = ~ gsub("copy_", "", .)
  ) %>%
  
  step_rename_at(
    starts_with("textfeature_"),
    fn = ~ gsub("textfeature_", "", .)
  ) %>%
    step_tokenize(title,highlight, engine = "udpipe", 
                training_options = list(model =udmodel_finnish,parallel.cores = 3)) %>%
  #step_pos_filter(title,highlight, keep_tags =pos_tags_to_keep) %>%  # POS-tag filtering of words
  #step_stopwords(title,highlight,custom_stopword_source = fin_stop_words %>%  pull(Stop_word)) %>%  # Stopword filtering of words
  #step_lemma(title,highlight) %>%  # Lemmatization of words
  step_tokenmerge(title,highlight, prefix = "text") %>%
  step_word_embeddings(text, embeddings = embeddings_finnish_4B_parsebank_skgram, aggregation = "sum",keep_original_cols=FALSE) %>% # embedding of words and aggregation to document level using sum-function
  step_zv(all_numeric_predictors()) %>% 
  #step_normalize(all_numeric_predictors())
  step_normalize(all_numeric_predictors(),-contains("source"),-contains("month"))
  

# Recipe test to check preprocessing works as inteded
if(FALSE){
  rec_susi_or_not_embeddings_prep <- prep(rec_susi_or_not_embeddings,strings_as_factors = FALSE)
  
  rec_susi_or_not_embeddings_baked <- bake(rec_susi_or_not_embeddings_prep, new_data =NULL)
  
  rec_susi_or_not_embeddings_baked <- bake(rec_susi_or_not_embeddings_prep, new_data = susi_uutiset_df)
  
  
  rec_susi_or_not_embeddings_baked %>% 
    count(kylla_susiuutinen,sort=TRUE) %>%  
    add_tally(n) %>%  
    mutate(freq=n/nn)
  
  rm(rec_susi_or_not_embeddings_prep, rec_susi_or_not_embeddings_baked)
  
}



# recipe with fix for class imbalance
if (FALSE){
  
  
  # details look https://themis.tidymodels.org/

  #upsample
  
  rec_susi_or_not_embeddings_upsample <- rec_susi_or_not_embeddings  %>% 
    themis::step_upsample(kylla_susiuutinen,skip=TRUE,over_ratio = 0.5)  # over_ratio  = > n (= ratio * majority_n)
  

  
}



### MODEL SPECS ###

#Lasso glmnet
lasso_spec <- logistic_reg(penalty = tune(), mixture = 1) %>%
  set_mode("classification") %>%
  set_engine("glmnet")

lasso_spec

# param_grid_lasso <- grid_regular(
#   penalty(),
#   levels = 50
# )



#svm linear

svm_linear_spec <- svm_linear(cost=tune()) %>%
  set_engine("kernlab") %>%
  set_mode("classification")

svm_linear_spec

#https://fahadtaimur.wordpress.com/2020/07/19/tuning-svm-in-r-2/

# param_grid_svm_linear <- grid_regular(
#   cost(),
#   levels = 10
# )



#svm radial kernel
svm_radial_spec <- svm_rbf(cost = tune(), rbf_sigma = tune()) %>%
  set_mode("classification") %>%
  #set_engine("liquidSVM")
  set_engine("kernlab")
  

svm_radial_spec 

# param_grid_svm_radial <- grid_regular(
#   cost(),
#   rbf_sigma(),
#   levels = 6
# )



xgboost_spec <- 
  boost_tree( trees = tune(), #The number of trees contained in the ensemble.
              min_n = tune(), #The minimum number of data points in a node that is required for the node to be split further.
              tree_depth = tune(), #The maximum depth of the tree (i.e. number of splits).
              mtry =tune(), #The number of predictors that will be randomly sampled at each split when creating the tree models.
              learn_rate = tune(),  #The rate at which the boosting algorithm adapts from iteration-to-iteration.
              loss_reduction = tune(), #The reduction in the loss function required to split further.
              sample_size = tune()) %>%  #The amount of data exposed to the fitting routine.
  set_mode("classification") %>% 
  set_engine("xgboost") 

#https://juliasilge.com/blog/xgboost-tune-volleyball/

# param_grid_xgboost <- grid_latin_hypercube (
#   min_n = min_n(), 
#   tree_depth = tree_depth(), 
#   learn_rate = learn_rate(), 
#   finalize(mtry(range = c(3L, unknown())), susi_or_not_train), #Must be preprocessed dataframe unless number of variables too low...
#  # finalize(mtry(range = c(3L, unknown())), data_pred_test), #Must be preprocessed dataframe unless number of variables too low... 
#   loss_reduction = loss_reduction(), 
#   sample_size = sample_prop(c(0.4, 0.9)),
#   size = 40
# )
# 


xgboost_spec

# NULL MODEL 
null_classification_spec <- null_model() %>%
  set_engine("parsnip") %>%
  set_mode("classification")




# Random forest
rf_spec <- rand_forest(trees = 1e3) |> 
  set_engine("ranger") %>%
  set_mode("classification")

# Random forest with tuning
rf_spec_tune <- rand_forest(trees = 1e3, mtry = tune(), min_n = tune()) |> 
  set_engine("ranger") %>%
  set_mode("classification")



# Additional model specs

if(FALSE){

# svm poly
svm_poly_spec <- svm_poly(cost = tune(),degree = tune(), scale_factor = tune()) %>% 
  set_mode("classification") %>%
  set_engine("kernlab") 

  
  # param_grid_svm_poly <- grid_latin_hypercube(
  #   cost(),
  #   degree(range = c(1,5)),
  #   scale_factor(),
  #   size = 40
  # )


#nearest neighbour
knn_spec <- nearest_neighbor(neighbors = tune()) %>% 
  set_mode("classification") %>%
  set_engine("kknn") 
# 
#   param_grid_knn <- grid_regular(neighbors(range = c(1,20)),levels = 6)
# 


#Decision tree
tree_spec <- decision_tree(
  cost_complexity = tune(),
  tree_depth = tune(),
  min_n = tune()
) %>%
  set_engine("rpart") %>%
  set_mode("classification")

tree_spec

# param_grid_tree<-grid_latin_hypercube(cost_complexity(),
#                               tree_depth(),
#                               min_n(),
#                               size = 40)

#Random forest

rf_spec <- rand_forest(mtry =tune(),trees = 1001,min_n = tune()) %>%
  set_engine("ranger") %>%
  set_mode("classification")

rf_spec

#param_grid_rf <- grid_latin_hypercube(finalize(mtry(range = c(3L, unknown())),rec_susi_or_not_embeddings_juiced), min_n(),size=30)

#param_grid_rf <- grid_latin_hypercube(mtry(range = c(3L, 100)), min_n(),size=30)





}


## Computing ##

# Message to user
message(str_c(lubridate::now(),": ","Starting to prep recipe.",sep=""))


# create an output dir if not exist 

# tmp_embeddings_name <- fs::path_split(fs::path_dir(path_to_embedding_data)) %>% flatten_chr() %>%  last()


tmp_embeddings_name <- fs::path_ext_remove(fs::path_file(path_to_embedding_data_output))

model_out_dir_name <- str_c("Results_",tmp_embeddings_name,lubridate::date(lubridate::now()),sep="_")

model_output_dir <- make_dir_if_not_exists(root_dir = path(path_wd(),"models"),new_dir = model_out_dir_name)



## Prep recipies ##

rec_susi_or_not_embeddings_prep <- prep(rec_susi_or_not_embeddings,strings_as_factors = FALSE)

if(FALSE){
rec_susi_or_not_embeddings_upsample_prep <- prep(rec_susi_or_not_embeddings_upsample,strings_as_factors = FALSE)
}

# save trained recipies

if(FALSE){
  #rds
  tictoc::tic()
  
  output_path<-path(model_output_dir,str_c("Prep_rec_susi_or_not_embeddings_prep",lubridate::today(),sep = "_"),ext="rds")
  
  rec_susi_or_not_embeddings_prep %>% saveRDS(output_path)
  
  
  tictoc::toc()

}

#qs https://cran.r-project.org/web/packages/qs/vignettes/vignette.html



tictoc::tic()

output_path<-path(model_output_dir,str_c("Prep_rec_susi_or_not_embeddings_prep",lubridate::today(),sep = "_"),ext="qs")

rec_susi_or_not_embeddings_prep %>% qs::qsave(file=output_path, nthreads = 3)

tictoc::toc()


# DEBUG check save preprocessing recipe
# tictoc::tic()
# 
# rec_susi_or_not_embeddings_prep_loaded <- qs::qread(file=output_path, nthreads = 3)
# 
# tictoc::toc()


# Message to user
message(str_c(lubridate::now(),": ","Recipe prepped.",sep=""))



## Model fitting functions ##

fit_model_and_prep_data_without_workflow_racetune <- function(formula_to_fit,model_spec,model_param_set,preprocess_recipe_prep,output_filename,model_output_dir=model_output_dir,param_set_grid=TRUE,save_rds=FALSE,...){
  
  
  #prep recipe
  training_data_baked <- bake(preprocess_recipe_prep, new_data = NULL)
  
  
  #cv-folds
  set.seed(123)
  training_data_baked_cvfolds <- vfold_cv(training_data_baked, v = 10,repeats = 1,strata = kylla_susiuutinen)
  
  
  
  
  
  if(param_set_grid){
    model_res <- model_spec %>% 
      tune_race_anova(
        formula_to_fit,
        resamples = training_data_baked_cvfolds,
        # To use non-default parameter ranges
        grid =model_param_set,
        # How to measure performance?
        metrics = metric_set(roc_auc, accuracy, sens, spec,f_meas),
        control = control_race(verbose = TRUE,save_pred = TRUE)
        
      )
    
  }else{
    
    model_res <- model_spec %>% 
      tune_race_anova(
        formula_to_fit,
        resamples = training_data_baked_cvfolds,
        # To use non-default parameter ranges
        param_info =model_param_set,
        # How to measure performance?
        metrics = metric_set(roc_auc, accuracy, sens, spec,f_meas),
        control = control_race(verbose = TRUE,save_pred = TRUE)
        
      )
    
    
    
  }
  
  # Garbage collection
  rm(training_data_baked,training_data_baked_cvfolds)
  
  
  
  # save results
  
  if(save_rds){
    output_rds <- path(model_output_dir,output_filename,ext = "rds")
    
    model_res %>%  saveRDS(output_rds )
    
    print(str_c("Results saved at ",output_rds,sep=""))
    
    
  }else{
    
   # qs https://cran.r-project.org/web/packages/qs/vignettes/vignette.html
    
    output_qs <- path(model_output_dir,output_filename,ext = "qs")
    
    model_res %>% qs::qsave(file=output_qs, nthreads = 2)
    
    print(str_c("Results saved at ",output_qs,sep=""))
    
    
  }
  
  
  return(model_res)
  
  
}



fit_model_and_prep_data_without_workflow_gridtune <- function(formula_to_fit,model_spec,model_param_set, preprocess_recipe_prep,output_filename,model_output_dir=model_output_dir,save_rds=FALSE,...){
  
  #prep recipe
  training_data_baked <- bake(preprocess_recipe_prep, new_data = NULL)
  
  # lobstr::obj_size(bake(rec_susi_or_not_embeddings_prep, new_data = NULL)) %>%  as.numeric() %>%  prettyunits::pretty_bytes()
  
  #cv-folds
  set.seed(123)
  training_data_baked_cvfolds <- vfold_cv(training_data_baked, v = 10,repeats = 1,strata = kylla_susiuutinen)
  
  
  
  model_res <- model_spec %>% 
    tune_grid(
      formula_to_fit,
      resamples = training_data_baked_cvfolds,
      # To use non-default parameter ranges
      grid = model_param_set,
      # How to measure performance?
      metrics = metric_set(roc_auc, accuracy, sens, spec,f_meas),
      control = control_grid(verbose = TRUE,save_pred = TRUE)
      
    )
  
  
  # Garbage collection
  rm(training_data_baked,training_data_baked_cvfolds)
  
  
  
  
  # save results
  
  if(save_rds){
    output_rds <- path(model_output_dir,output_filename,ext = "rds")
    
    model_res %>%  saveRDS(output_rds )
    
    print(str_c("Results saved at ",output_rds,sep=""))
    
    
  }else{
    
    # qs https://cran.r-project.org/web/packages/qs/vignettes/vignette.html
    
    output_qs <- path(model_output_dir,output_filename,ext = "qs")
    
    model_res %>% qs::qsave(file=output_qs, nthreads = 2)
    
    print(str_c("Results saved at ",output_qs,sep=""))
    
    
  }
  
  
  return(model_res)
  
}



## Actual computations ##

# Message to user
message(str_c(lubridate::now(),": ","Starting to compute models",sep=""))

# Select models to fit
fit_models <- c("xgboost")

# Possible options
#fit_models <- c("lasso","svm_linear","svm_radial","null_model","xgboost","rf_no_tune","rf_tune")


# Setup cluster for parallel comp

cl <- makePSOCKcluster(2)
doParallel::registerDoParallel(cl)

#Put variables and libraries to cluster nodes.

# clusterCall(cl,fun =  function(){ library(udpipe)})
# clusterCall(cl,fun =  function(){ library(textrecipes)})
# clusterExport(cl,c('udmodel_finnish','udpipe_lemma_and_pos'))
# 



# Set seed model parameters
set.seed(1553)

#Racing tuning 
# https://www.tidyverse.org/blog/2020/12/finetune-0-0-1/
# https://finetune.tidymodels.org/reference/tune_race_anova.html
# https://finetune.tidymodels.org/reference/tune_race_anova.html#details






## Lasso

if("lasso" %in% fit_models){
  
  param_grid_lasso <- grid_regular(
    penalty(),
    levels = 50
  )
  
  tictoc::tic()
  
  # no samplig
  rs_lasso <- fit_model_and_prep_data_without_workflow_gridtune(formula_to_fit = kylla_susiuutinen ~ . - doc_id,
                                                                model_spec = lasso_spec,
                                                                model_param_set = param_grid_lasso, 
                                                                preprocess_recipe_prep = rec_susi_or_not_embeddings_prep,
                                                                output_filename = "Results_lasso_uutinen_susi_or_not",
                                                                model_output_dir=model_output_dir
  )
  
  tictoc::toc()
  
  # DEBUG memory management
   rm(rs_lasso)
   gc()
  
  
   
   # Message to user
   message(str_c(lubridate::now(),": ","Lasso done",sep=""))
 
}


if("svm_linear" %in% fit_models){

  ## SVM linear
  
  svm_linear_param_set <- hardhat::extract_parameter_set_dials(svm_linear_spec) %>% 
    grid_latin_hypercube(size = 40)
  
  # racetune
  
  tictoc::tic()
  
  
  # no samplig
  rs_svm_linear <- fit_model_and_prep_data_without_workflow_racetune(formula_to_fit = kylla_susiuutinen ~ . - doc_id,
                                                                     model_spec = svm_linear_spec,
                                                                     model_param_set = svm_linear_param_set, 
                                                                     preprocess_recipe_prep = rec_susi_or_not_embeddings_prep,
                                                                     output_filename = "Results_svm_linear_uutinen_susi_or_not",
                                                                     model_output_dir=model_output_dir
  )
  
  
  tictoc::toc()
  
  
  
  # DEBUG memory management
  rm(rs_svm_linear )
  gc()
  
  
  # Message to user
  message(str_c(lubridate::now(),": ","Linear support vector machine done",sep=""))

}



if("svm_radial" %in% fit_models){

  ## SVM radial
  
  svm_radial_param_set <- hardhat::extract_parameter_set_dials(svm_radial_spec) %>% 
    grid_latin_hypercube(size = 40)
  
  
  
  tictoc::tic()
  
  
  # no samplig
  rs_svm_radial <- fit_model_and_prep_data_without_workflow_racetune(formula_to_fit =  kylla_susiuutinen ~ . - doc_id,
                                                                     model_spec = svm_radial_spec,
                                                                     model_param_set = svm_radial_param_set, 
                                                                     preprocess_recipe_prep = rec_susi_or_not_embeddings_prep,
                                                                     output_filename = "Results_svm_radial_uutinen_susi_or_not",
                                                                     model_output_dir=model_output_dir
  )
  
  
  tictoc::toc()
  
  
  
  # DEBUG memory management
  rm(rs_svm_radial )
  gc()
  
  
  # Message to user
  message(str_c(lubridate::now(),": ","Radial support vector machine done",sep=""))


}


if("null_model" %in% fit_models){

  ## NULL MODEL
  
  # no samplig 
  
  #prep recipe
  training_data_baked <- bake(rec_susi_or_not_embeddings_prep, new_data = NULL)
  
  
  #cv-folds
  set.seed(123)
  training_data_baked_cvfolds <- vfold_cv(training_data_baked, v = 10,repeats = 1,strata = kylla_susiuutinen)
  
  
  
  tictoc::tic()
  
  rs_null <- null_classification_spec %>% 
    fit_resamples(
      kylla_susiuutinen ~ . - doc_id,
      resamples = training_data_baked_cvfolds,
      metrics = metric_set(roc_auc, accuracy, sens, spec,f_meas),
      control = control_grid(save_pred = TRUE)
    )
  
  tictoc::toc()
  
  
  output_rds <- path(model_output_dir,"Results_null_uutinen_susi_or_not",ext = "rds")
  
  rs_null %>%  saveRDS(output_rds )
  
  print(str_c("Results saved at ",output_rds,sep=""))
  
  rm(training_data_baked,training_data_baked_cvfolds)
  
  
  
  # DEBUG memory management
  rm(rs_null )
  gc()
  
  
  # Message to user
  message(str_c(lubridate::now(),": ","NULL model done",sep=""))

}


if("xgboost" %in% fit_models){

  ## xgboost
  
  
  xboost_param_set <- hardhat::extract_parameter_set_dials(xgboost_spec)
  
  xboost_param_set <- xboost_param_set %>% 
    update(
      trees=trees(range=c(100,2000)),
      min_n = min_n(range = c(2L,30L)), 
      tree_depth = tree_depth(range = c(1L,20L)), 
      learn_rate = learn_rate(range = c(-5,-0.5)), 
      #mtry=finalize(mtry(range = c(3L, unknown())), rec_susi_or_not_embeddings_juiced ), #Must be preprocessed dataframe unless number of variables too low...
      mtry=mtry(range = c(3L, 200)), #Must be preprocessed dataframe unless number of variables too low...
      loss_reduction = loss_reduction(), 
      sample_size = sample_prop(c(0.4, 0.9))
      
    )
  
  
  tictoc::tic()
  
  
  # no samplig
  rs_xgboost <- fit_model_and_prep_data_without_workflow_racetune(formula_to_fit =  kylla_susiuutinen ~ . - doc_id,
                                                                  model_spec = xgboost_spec,
                                                                  model_param_set = xboost_param_set, 
                                                                  param_set_grid = FALSE,
                                                                  preprocess_recipe_prep = rec_susi_or_not_embeddings_prep,
                                                                  output_filename = "Results_xgboost_uutinen_susi_or_not",
                                                                  model_output_dir=model_output_dir
  )
  
  
  tictoc::toc()
  
  
  
  
  
  
  # DEBUG memory management
  rm(rs_xgboost)
  gc()
  
  
  # Message to user
  message(str_c(lubridate::now(),": ","XGBoost model done",sep=""))


}



if("rf_no_tune" %in% fit_models){
  
  ## Random foretst no tune
  
  # no samplig 
  
  #prep recipe
  training_data_baked <- bake(rec_susi_or_not_embeddings_prep, new_data = NULL)
  
  
  #cv-folds
  set.seed(123)
  training_data_baked_cvfolds <- vfold_cv(training_data_baked, v = 10,repeats = 1,strata = kylla_susiuutinen)
  
  
  
  tictoc::tic()
  
  rs_rf_no_tune <- rf_spec %>% 
    fit_resamples(
      kylla_susiuutinen ~ . - doc_id,
      resamples = training_data_baked_cvfolds,
      metrics = metric_set(roc_auc, accuracy, sens, spec,f_meas),
      control = control_grid(save_pred = TRUE)
    )
  
  tictoc::toc()
  
  
  output_rds <- path(model_output_dir,"Results_rf_no_tune_uutinen_susi_or_not",ext = "rds")
  
  rs_rf_no_tune %>%  saveRDS(output_rds )
  
  print(str_c("Results saved at ",output_rds,sep=""))
  
  rm(training_data_baked,training_data_baked_cvfolds)
  
  
  
  # DEBUG memory management
  rm(rs_rf_no_tune)
  gc()
  
  
  # Message to user
  message(str_c(lubridate::now(),": ","RF no tune model done",sep=""))
  
}


if("rf_tune" %in% fit_models){
  
  ## xgboost
  
  
  rf_param_set <- hardhat::extract_parameter_set_dials(rf_spec_tune)
  
  rf_param_set <- rf_param_set %>% 
    update(
      min_n = min_n(range = c(2L,30L)), 
      #mtry=finalize(mtry(range = c(3L, unknown())), rec_susi_or_not_embeddings_juiced ), #Must be preprocessed dataframe unless number of variables too low...
      mtry=mtry(range = c(3L, 200)), #Must be preprocessed dataframe unless number of variables too low...
    )
  
  
  tictoc::tic()
  
  
  # no samplig
  rs_rf_tune <- fit_model_and_prep_data_without_workflow_racetune(formula_to_fit =  kylla_susiuutinen ~ . - doc_id,
                                                                  model_spec = rf_spec_tune,
                                                                  model_param_set = rf_param_set, 
                                                                  param_set_grid = FALSE,
                                                                  preprocess_recipe_prep = rec_susi_or_not_embeddings_prep,
                                                                  output_filename = "Results_rf_tune_uutinen_susi_or_not",
                                                                  model_output_dir=model_output_dir
  )
  
  
  tictoc::toc()
  
  
  
  
  
  
  # DEBUG memory management
  rm(rs_rf_tune)
  gc()
  
  
  # Message to user
  message(str_c(lubridate::now(),": ","RF tune model done",sep=""))
  
  
}



# Stop cluster
stopCluster(cl)


# Message to user
message(str_c(lubridate::now(),": ","Cluster stopped",sep=""))

# Message to user
message(str_c(lubridate::now(),": ","Done",sep=""))



