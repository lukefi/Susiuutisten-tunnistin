# Evaluation of fitted model performance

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
library('udpipe')
library('embed')
library('finetune')

## HELPER FUNCS ##

collect_metrics_custom <- function(rs_data,name_str,summarize=TRUE,...){
  
  if(summarize){
    
    rs_data %>% 
      collect_metrics(summarize=summarize) %>% 
      mutate(model=str_c(name_str,.config,sep="_")) %>% 
      select(.metric,.estimator ,mean,n, std_err, .config, model)
  }else{
    rs_data %>% 
      collect_metrics(summarize=summarize) %>% 
      mutate(model=str_c(name_str,.config,sep="_")) %>% 
      select(id,.metric,.estimator ,.estimate,.config, model)
    
    
  }
  
  
}

# Func to load resulsts
load_individual_results <- function(input_dir,rm_str_part="_uutinen_type",type_rds=FALSE,...){
  
  if(type_rds){
    
    
    
    dir_ls(input_dir) %>%  
      tibble(file_path=.) %>% 
      mutate(file_name= path_file(file_path),.before=file_path) %>% 
      filter(str_detect(file_name,regex("Results_"))) %>% 
      filter(str_detect(file_name,regex(".rds$"))) %>% 
      mutate(file_name=str_remove_all(file_name,rm_str_part)) %>% 
      mutate(file_name=str_remove_all(file_name,".rds")) %>% 
      mutate(file_name=str_replace(file_name,"Results_","rs_")) %>% 
      mutate(rez = walk2(.x = file_name, .y = file_path, .f = ~assign(
        x=.x,
        value =  readRDS(.y),
        envir = .GlobalEnv
      ))) %>% 
      return()
    
  }else{
    
    dir_ls(input_dir) %>%  
      tibble(file_path=.) %>% 
      mutate(file_name= path_file(file_path),.before=file_path) %>% 
      filter(str_detect(file_name,regex("Results_"))) %>% 
      filter(str_detect(file_name,regex(".qs$"))) %>% 
      mutate(file_name=str_remove_all(file_name,rm_str_part)) %>% 
      mutate(file_name=str_remove_all(file_name,".qs")) %>% 
      mutate(file_name=str_replace(file_name,"Results_","rs_")) %>% 
      mutate(rez = walk2(.x = file_name, .y = file_path, .f = ~assign(
        x=.x,
        value =  qs::qread(.y),
        envir = .GlobalEnv
      ))) %>% 
      return()
    
    
  }
  
}


## Load models ##

input_dir <-  path(path_wd(),"models","Results__finnish_4B_parsebank_skgram_ISO_2025-02-15")

# set output dir for evaluation results
output_dir <- input_dir


load_individual_results(input_dir,rm_str_part = "_uutinen_susi_or_not",type_rds=FALSE)



# Load trained recipe


load_trained_recipies <- function(input_dir,type_rds=FALSE,...){
  
  
  if(type_rds){
    dir_ls(input_dir) %>%  
      tibble(file_path=.) %>% 
      mutate(file_name= path_file(file_path),.before=file_path) %>% 
      filter(str_detect(file_name,regex("Prep_rec_"))) %>% 
      mutate(file_name=str_remove_all(file_name,"Prep_")) %>% 
      mutate(file_name=str_remove_all(file_name,".rds")) %>% 
      mutate(file_name=str_remove_all(file_name,regex("_[:digit:]{4}-[:digit:]{2}-[:digit:]{2}"))) %>% 
      mutate(rez = walk2(.x = file_name, .y = file_path, .f = ~assign(
        x=.x,
        value =  readRDS(.y),
        envir = .GlobalEnv
      ))) %>%  
      return()
    
  }else{
    
    dir_ls(input_dir) %>%  
      tibble(file_path=.) %>% 
      mutate(file_name= path_file(file_path),.before=file_path) %>% 
      filter(str_detect(file_name,regex("Prep_rec_"))) %>% 
      mutate(file_name=str_remove_all(file_name,"Prep_")) %>% 
      mutate(file_name=str_remove_all(file_name,".qs")) %>% 
      mutate(file_name=str_remove_all(file_name,regex("_[:digit:]{4}-[:digit:]{2}-[:digit:]{2}"))) %>% 
      mutate(rez = walk2(.x = file_name, .y = file_path, .f = ~assign(
        x=.x,
        value =  qs::qread(.y),
        envir = .GlobalEnv
      ))) %>%  
      return()
    
    
    
  }
  
}

load_trained_recipies(input_dir)


# Best for individual models 

rs_lasso %>%  show_best(metric = "roc_auc")
#rs_lasso_upsample %>%  show_best(metric = "roc_auc")
#rs_lasso_downsample %>%  show_best(metric = "roc_auc")

rs_svm_linear %>%  show_best(metric = "roc_auc")
#rs_svm_linear_upsample %>%  show_best(metric = "roc_auc")
#rs_svm_linear_downsample%>%  show_best(metric = "roc_auc") 

rs_svm_radial %>%  show_best(metric = "roc_auc")
#rs_svm_radial_upsample %>%  show_best(metric = "roc_auc")
#rs_svm_radial_downsample %>%  show_best(metric = "roc_auc")

rs_null %>%  show_best(metric = "roc_auc")
#rs_null_upsample %>%  show_best(metric = "roc_auc")
#rs_null_downsample %>%  show_best(metric = "roc_auc")

rs_xgboost %>%  show_best(metric = "roc_auc")
#rs_xgboost_upsample %>%  show_best(metric = "roc_auc")
#rs_xgboost_downsample %>%  show_best(metric = "roc_auc")


#Plotting

plot_race(rs_svm_radial)
#plot_race(rs_svm_radial_upsample)
#plot_race(rs_svm_radial_downsample)


plot_race(rs_xgboost)+scale_color_viridis_d()
# plot_race(rs_xgboost_upsample)
# plot_race(rs_xgboost_downsample)


# Uncomment used models
rs_all <- rs_lasso %>% 
  collect_metrics_custom(name_str="lasso") %>% 
  # bind_rows(
  #   rs_lasso_upsample %>% 
  #     collect_metrics_custom(name_str="lasso_upsample")
  # ) %>%
  # bind_rows(
  #   rs_lasso_downsample %>% 
  #     collect_metrics_custom(name_str="lasso_downsample")
  # ) %>%
  #  bind_rows(
  #    rs_svm_linear %>% 
  #      collect_metrics_custom(name_str="svm_linear")
  # ) %>%  
  #  #bind_rows(
  #   rs_svm_linear_upsample %>% 
  #     collect_metrics_custom(name_str="svm_linear_upsample")
  # ) %>% 
  # bind_rows(
  #   rs_svm_linear_downsample %>% 
  #     collect_metrics_custom(name_str="svm_linear_downsample")
  # ) %>% 
  # bind_rows(
  #   rs_svm_radial %>% 
  #     collect_metrics_custom(name_str="svm_radial")
  # ) %>% 
  # # bind_rows(
  #   rs_svm_radial_upsample %>% 
  #     collect_metrics_custom(name_str="svm_radial_upsample")
  # ) %>% 
  # bind_rows(
  #   rs_svm_radial_downsample %>% 
  #     collect_metrics_custom(name_str="svm_radial_downsample")
  # ) %>% 
  bind_rows(
    rs_xgboost %>% 
      collect_metrics_custom(name_str="xgboost")
  ) %>%
  # bind_rows(
  #   rs_xgboost_upsample %>% 
  #     collect_metrics_custom(name_str="xgboost_upsample")
  # ) %>%
  # bind_rows(
  #   rs_xgboost_downsample %>% 
  #     collect_metrics_custom(name_str="xgboost_downsample")
  # ) %>%
  
  bind_rows(
    rs_null %>% 
      collect_metrics_custom(name_str="null")
  ) # %>% 
# bind_rows(
#   rs_null_upsample %>% 
#     collect_metrics_custom(name_str="null_upsample")
# ) %>% 
# bind_rows(
#   rs_null_downsample %>% 
#     collect_metrics_custom(name_str="null_downsample")
# )




# plot metrics
rs_all %>% 
  mutate(std_errs = qnorm(0.95)) %>%
  #mutate(model_col=str_extract(model,"[:alpha:]{1,}(?=_Prep)")) %>% 
  mutate(model_col=str_extract(model,"[:graph:]{1,}(?=_Prep)")) %>% 
  
  ggplot(aes(x=model,y=mean,color=model_col))+
  geom_point()+
  geom_errorbar(
    aes(ymin = mean - std_errs * std_err,
        ymax = mean + std_errs * std_err)
  )+
  geom_hline(yintercept = 0.85,lty="dashed",col="orange")+
  # scale_color_brewer(palette = "Set1")+
  scale_color_viridis_d()+
  facet_wrap(~.metric)+
  theme_bw()+
  theme(panel.grid.major.x = element_blank(),
        panel.grid.minor.x = element_blank(),
        axis.text.x = element_text(angle=90,hjust=1,vjust=0.5))




p<- rs_all %>% 
  mutate(std_errs = qnorm(0.95)) %>%
  #mutate(model_col=str_extract(model,"[:alpha:]{1,}(?=_)")) %>% 
  mutate(model_col=str_extract(model,"[:graph:]{1,}(?=_Prep)")) %>% 
  
  ggplot(aes(x=reorder(model,desc(mean)),y=mean,color=model_col))+
  geom_point()+
  geom_errorbar(
    aes(ymin = mean - std_errs * std_err,
        ymax = mean + std_errs * std_err)
  )+
  geom_hline(yintercept = 0.85,lty="dashed",col="orange")+
  scale_color_brewer(palette = "Set1")+
  facet_wrap(~.metric)+
  theme_bw()+
  theme(panel.grid.major.x = element_blank(),
        panel.grid.minor.x = element_blank(),
        #axis.text.x = element_text(angle=90,hjust=1,vjust=0.5),
        axis.text.x = element_blank(),
        axis.title.x = element_blank())


ggsave(filename = path(output_dir,str_c("Performance_of_models",lubridate::today(),sep = "_"),ext = "png"),
       plot = p,
       device = "png",
       width = 24,
       height = 12,
       units = "cm",
       dpi = 300,)


#https://www.tmwr.org/compare.html

rs_all_indiv <-rs_lasso %>% 
  collect_metrics_custom(name_str="lasso", summarize = FALSE) %>% 
  # bind_rows(
  #   rs_svm_linear %>% 
  #     collect_metrics_custom(name_str="svmLinear", summarize = FALSE)
  # ) %>% 
  # bind_rows(
  #   rs_svm_radial %>% 
  #     collect_metrics_custom(name_str="svmRadial", summarize = FALSE)
  # ) %>% 
  bind_rows(
    rs_xgboost %>% 
      collect_metrics_custom(name_str="xgboost", summarize = FALSE)
  ) %>%
  bind_rows(
    rs_null %>% 
      collect_metrics_custom(name_str="null", summarize = FALSE)
  )


# Check that works as intended
roc_auc_indiv_estimates <- rs_all_indiv %>% 
  filter(.metric=="roc_auc")


roc_auc_wider <- roc_auc_indiv_estimates %>% 
  select(model, .estimate, id) %>% 
  #mutate(model = str_remove_all(model, regex("_Preprocessor[:digit:]{1,}_Model[:digit:]{1,}"))) %>% 
  filter(!model  %in% c("lasso_Preprocessor1_Model47","lasso_Preprocessor1_Model48","lasso_Preprocessor1_Model49","lasso_Preprocessor1_Model50","null_Preprocessor1_Model1")) %>% 
  pivot_wider(id_cols = "id", names_from = "model", values_from = ".estimate")


corrr::correlate(roc_auc_wider %>% select(-id) , quiet = TRUE) %>%  
  pivot_longer(names_to = "term2", values_to = "corr",-term) %>% 
  ggplot(aes(x=term,y=term2,fill=corr))+
  geom_tile()+
  scale_fill_viridis_c()+
  theme_linedraw()



roc_auc_indiv_estimates %>% 
  filter(!model  %in% c("lasso_Preprocessor1_Model47","lasso_Preprocessor1_Model48","lasso_Preprocessor1_Model49","lasso_Preprocessor1_Model50","null_Preprocessor1_Model1")) %>% 
  mutate(model = reorder(model, .estimate)) %>% 
  ggplot(aes(x = model, y = .estimate, group = id, col = id)) + 
  geom_line(alpha = .5, lwd = 1.25) + 
  theme(legend.position = "none") 



## SELECT BEST MODEL ##


# rs_lasso_downsample %>%  collect_metrics() %>%  filter(penalty== rs_lasso_downsample %>%  select_best(metric = "roc_auc") %>%  pull(penalty))
# rs_lasso_downsample %>%  collect_metrics() %>%  filter(penalty== rs_lasso_downsample %>%  select_best(metric = "f_meas") %>%  pull(penalty))
# rs_lasso_downsample %>%  collect_metrics() %>%  filter(penalty== rs_lasso_downsample %>%  select_best(metric = "accuracy") %>%  pull(penalty))

rs_lasso %>%  collect_metrics() %>%  filter(penalty== rs_lasso %>%  select_best(metric = "roc_auc") %>%  pull(penalty))
rs_lasso %>%  collect_metrics() %>%  filter(penalty== rs_lasso %>%  select_best(metric = "f_meas") %>%  pull(penalty))
rs_lasso %>%  collect_metrics() %>%  filter(penalty== rs_lasso %>%  select_best(metric = "accuracy") %>%  pull(penalty))

# rs_lasso_upsample %>%  collect_metrics() %>%  filter(penalty== rs_lasso_upsample %>%  select_best(metric = "roc_auc") %>%  pull(penalty))
# rs_lasso_upsample %>%  collect_metrics() %>%  filter(penalty== rs_lasso_upsample %>%  select_best(metric = "f_meas") %>%  pull(penalty))
# rs_lasso_upsample %>%  collect_metrics() %>%  filter(penalty== rs_lasso_upsample %>%  select_best(metric = "accuracy") %>%  pull(penalty))


rs_svm_linear %>%  collect_metrics() %>%  filter(cost== rs_svm_linear %>%  select_best(metric = "roc_auc") %>%  pull(cost))
rs_svm_linear %>%  collect_metrics() %>%  filter(cost== rs_svm_linear %>%  select_best(metric = "f_meas") %>%  pull(cost))
rs_svm_linear %>%  collect_metrics() %>%  filter(cost== rs_svm_linear %>%  select_best(metric = "accuracy") %>%  pull(cost))


# rs_svm_linear_upsample %>%  collect_metrics() %>%  filter(cost== rs_svm_linear_upsample %>%  select_best(metric = "roc_auc") %>%  pull(cost))
# rs_svm_linear_upsample %>%  collect_metrics() %>%  filter(cost== rs_svm_linear_upsample %>%  select_best(metric = "f_meas") %>%  pull(cost))
# rs_svm_linear_upsample %>%  collect_metrics() %>%  filter(cost== rs_svm_linear_upsample %>%  select_best(metric = "accuracy") %>%  pull(cost))




rs_xgboost %>%  collect_metrics() %>%  filter(.config== rs_xgboost  %>%  select_best(metric = "roc_auc") %>%  pull(.config))
rs_xgboost  %>%  collect_metrics() %>%  filter(.config== rs_xgboost  %>%  select_best(metric = "f_meas") %>%  pull(.config))
rs_xgboost  %>%  collect_metrics() %>%  filter(.config== rs_xgboost  %>%  select_best(metric = "accuracy") %>%  pull(.config))


# rs_xgboost_upsample %>%  collect_metrics() %>%  filter(.config== rs_xgboost_upsample  %>%  select_best(metric = "roc_auc") %>%  pull(.config))
# rs_xgboost_upsample  %>%  collect_metrics() %>%  filter(.config== rs_xgboost_upsample  %>%  select_best(metric = "f_meas") %>%  pull(.config))
# rs_xgboost_upsample  %>%  collect_metrics() %>%  filter(.config== rs_xgboost_upsample  %>%  select_best(metric = "accuracy") %>%  pull(.config))
# 
# 
# rs_svm_radial_upsample %>%  collect_metrics() %>%  filter(.config== rs_svm_radial_upsample %>%  select_best(metric = "roc_auc") %>%  pull(.config))
# rs_svm_radial_upsample  %>%  collect_metrics() %>%  filter(.config== rs_svm_radial_upsample  %>%  select_best(metric = "f_meas") %>%  pull(.config))
# rs_svm_radial_upsample  %>%  collect_metrics() %>%  filter(.config== rs_svm_radial_upsample  %>%  select_best(metric = "accuracy") %>%  pull(.config))



rs_null %>%  collect_metrics() %>%  filter(.config== rs_null  %>%  select_best(metric = "roc_auc") %>%  pull(.config))
rs_null  %>%  collect_metrics() %>%  filter(.config== rs_null  %>%  select_best(metric = "f_meas") %>%  pull(.config))
rs_null  %>%  collect_metrics() %>%  filter(.config== rs_null  %>%  select_best(metric = "accuracy") %>%  pull(.config))





rs_all %>% 
  ggplot(aes(x=.metric,y=mean,col=model,group=model))+
  geom_line()+
  scale_color_viridis_d()+
  theme_bw()+
  theme(legend.position = "none")


#paras 
# rs_xgboost


# best model type
rs_svm_radial_upsample

#best wf
wf_svm_radial_embeddings

## Select best model
rs_xgboost %>% show_best(metric = "roc_auc",n=6)


best_roc_auc <- select_best(rs_xgboost, metric = "roc_auc")


best_f_means <- select_best(rs_xgboost, metric = "f_meas")



# Save best parameters
best_roc_auc %>% 
  write_csv2(file = path(output_dir,str_c("Best_roc_auc_model_params_rs_xgboost",lubridate::today(),sep = "_")))

# Save best parameters
best_f_means %>% 
  write_csv2(file = path(output_dir,str_c("Best_f_means_model_params_rs_xgboost",lubridate::today(),sep = "_")))


# Select simpler model than the best model
if(FALSE){
  
  #Percent loss
  select_by_pct_loss(rs_svm_radial, metric = "roc_auc", limit = 5)
  
  #One standard error
  select_by_one_std_err(rs_svm_radial , metric = "roc_auc")
  
}


### FINALIZE spec ###

finalized_spec <- xgboost_spec %>% 
  finalize_model(best_roc_auc)


finalized_spec <- xgboost_spec %>% 
  finalize_model(best_f_means)

#  LAST FIT DOES NOT WORK WITH ONLY SPEC. PROBABLE SAME RECIPE FACTOR PROBLEM 

# final_fit_model <-   finalized_spec %>% last_fit(
#   preprocessor = kylla_susiuutinen ~ . - doc_id,
#   split = susi_or_not_split,
#   metrics = metric_set(roc_auc, accuracy, sens, spec,f_meas),
# )
# 



# bake training and test data



susi_or_not_train_baked <- bake(rec_susi_or_not_embeddings_prep,new_data=NULL)
susi_or_not_test_baked <-  bake(rec_susi_or_not_embeddings_prep,new_data=susi_or_not_test)


## FINAL RESULTS WITH TEST DATA AND ALL THE TRAINING DATA##



# last_fit_model_all_training <- finalized_spec %>% 
#   fit(formula=kylla_susiuutinen ~ . -doc_id,
#       data = susi_or_not_train_baked,
#     #  metrics = metric_set(roc_auc, accuracy, sens, spec,f_meas)
#       )



last_fit_model_all_training <- finalized_spec %>% 
  fit(formula=kylla_susiuutinen ~ .,
      data = susi_or_not_train_baked %>%  select(-doc_id),
      #  metrics = metric_set(roc_auc, accuracy, sens, spec,f_meas)
  )



last_fit_train  <- last_fit_model_all_training %>% 
  predict(susi_or_not_train_baked, type = "prob") %>% 
  bind_cols(susi_or_not_train_baked) %>% 
  mutate(
    .pred_class = probably::make_two_class_pred(
      estimate = .pred_NO, 
      levels = levels(factor(c("NO","YES"))), 
      threshold = 0.5,
      buffer = 0
    )) %>% 
  mutate(.pred_class_fct = as.factor(.pred_class)) 


used_metric <- metric_set(roc_auc, accuracy, sens, spec,f_meas)


last_fit_train_performance <- used_metric(last_fit_train ,
                                          truth = kylla_susiuutinen,
                                          estimate =.pred_class_fct,
                                          .pred_YES,
                                          event_level = "second"
)



# performance in test set


last_fit_test <- last_fit_model_all_training %>% 
  predict(susi_or_not_test_baked , type = "prob") %>% 
  bind_cols(susi_or_not_test_baked) %>% 
  mutate(
    .pred_class = probably::make_two_class_pred(
      estimate = .pred_NO, 
      levels = levels(factor(c("NO","YES"))), 
      threshold = 0.5,
      buffer = 0
    )) %>% 
  mutate(.pred_class_fct = as.factor(.pred_class)) 

# Performance metrics
#https://yardstick.tidymodels.org/index.html

used_metric <- metric_set(roc_auc, accuracy, sens, spec,f_meas)


last_fit_test_performance <- used_metric(last_fit_test,
                                         truth = kylla_susiuutinen,
                                         estimate =.pred_class_fct,
                                         .pred_YES,
                                         event_level = "second"
)


# Save performance metrics
last_fit_test_performance %>% 
  write_csv2(file = path(output_dir,str_c("Performance_metrics",lubridate::today(),sep = "_",ext="csv")))





# Confusion matrix
p<-last_fit_test  %>%
  conf_mat(kylla_susiuutinen, .pred_class_fct) %>% 
  autoplot(type = "heatmap")

ggsave(filename = path(output_dir,str_c("Test_data_confusion_matrix",lubridate::today(),sep = "_"),ext = "png"),
       plot = p,
       device = "png",
       width = 12,
       height = 8,
       units = "cm",
       dpi = 300,)


# Roc curve
p<-last_fit_test %>%
  roc_curve(truth = kylla_susiuutinen, .pred_YES,event_level = "second") %>%
  autoplot()




ggsave(filename = path(output_dir,str_c("Test_data_ROC_curve",lubridate::today(),sep = "_"),ext = "png"),
       plot = p,
       device = "png",
       width = 12,
       height = 8,
       units = "cm",
       dpi = 300,)


# Variable importance

# https://koalaverse.github.io/vip/articles/vip.html

library(vip)

# Does not work with svm

p<- final_fit_model %>% 
  extract_workflow() %>%
  extract_fit_parsnip() %>%
  vip(geom = "point", num_features = 20)


p<- last_fit_model_all_training %>%  vip::vip( geom = "point", num_features = 20)





ggsave(filename = path(output_dir,str_c("Test_data_variable_imp",lubridate::today(),sep = "_"),ext = "png"),
       plot = p,
       device = "png",
       width = 12,
       height = 8,
       units = "cm",
       dpi = 300,)


# svm version
set.seed(2021) 

p<- last_fit_model_all_data %>% 
  vip(method = "permute", 
      target = "kylla_susiuutinen", metric = "accuracy",
      pred_wrapper = kernlab::predict, train = all_data_baked,
      num_features = 20,
      nsim=10,
      geom = "boxplot",
      all_permutations = TRUE)

ggsave(filename = path(output_dir,str_c("Test_data_variable_imp",lubridate::today(),sep = "_"),ext = "png"),
       plot = p,
       device = "png",
       width = 12,
       height = 8,
       units = "cm",
       dpi = 300,)


### FIT MODEL WITH ALL THE DATA ###

all_data_baked <-  bind_rows(susi_or_not_train_baked,susi_or_not_test_baked)

#old
# last_fit_model_all_data <- finalized_spec %>% 
#   fit(kylla_susiuutinen ~ . - doc_id,
#       all_data_baked,
#       metrics = metric_set(roc_auc, accuracy, sens, spec,f_meas))


# new
last_fit_model_all_data <- finalized_spec %>% 
  fit(kylla_susiuutinen ~ . - doc_id,
      all_data_baked)


#  metrics = metric_set(roc_auc, accuracy, sens, spec,f_meas))





last_fit_all_data <- last_fit_model_all_data %>% 
  predict(all_data_baked, type = "prob") %>% 
  bind_cols(all_data_baked) %>% 
  mutate(
    .pred_class = probably::make_two_class_pred(
      estimate = .pred_NO, 
      levels = levels(factor(c("NO","YES"))), 
      threshold = 0.5,
      buffer = 0
    )) %>% 
  mutate(.pred_class_fct = as.factor(.pred_class)) 


#calculate performance i.e training performance
last_fit_all_data_performance <- used_metric(last_fit_all_data,
                                             truth = kylla_susiuutinen,
                                             estimate =.pred_class_fct,
                                             .pred_YES,
                                             event_level = "second"
)



last_fit_all_data_performance %>% 
  write_csv2(file = path(output_dir,str_c("Performance_metrics_all_data",lubridate::today(),sep = "_",ext="csv")))


# Confusion matrix
p<-last_fit_all_data  %>%
  conf_mat(kylla_susiuutinen, .pred_class_fct) %>% 
  autoplot(type = "heatmap")

ggsave(filename = path(output_dir,str_c("All_data_confusion_matrix",lubridate::today(),sep = "_"),ext = "png"),
       plot = p,
       device = "png",
       width = 12,
       height = 8,
       units = "cm",
       dpi = 300,)


# Roc curve
p<-last_fit_all_data %>%
  roc_curve(truth = kylla_susiuutinen, .pred_YES,event_level = "second") %>%
  autoplot()



ggsave(filename = path(output_dir,str_c("All_data_ROC_curve",lubridate::today(),sep = "_"),ext = "png"),
       plot = p,
       device = "png",
       width = 12,
       height = 8,
       units = "cm",
       dpi = 300,)

# Variable importance

# svm version
set.seed(2021) 

p<- last_fit_model_all_data %>% 
  vip(method = "permute", 
      target = "kylla_susiuutinen", metric = "accuracy",
      pred_wrapper = kernlab::predict, train = all_data_baked,
      num_features = 20,
      nsim=10,
      geom = "boxplot",
      all_permutations = TRUE,
      jitter=TRUE)

ggsave(filename = path(output_dir,str_c("All_data_variable_imp",lubridate::today(),sep = "_"),ext = "png"),
       plot = p,
       device = "png",
       width = 12,
       height = 8,
       units = "cm",
       dpi = 300,)




### SAVING FINALIZED MODEL FOR USE ###

# trained recipe

output_path<-path(output_dir,str_c("Prep_recipe",lubridate::today(),sep = "_"),ext="rds")

rec_susi_or_not_embeddings_prep %>% saveRDS(output_path)



#Save only information which rec to us


output_path<-path(output_dir,str_c("RECIPE_TO_USE",lubridate::today(),sep = "_"),ext="txt")


tibble(RECIPE_TO_USE="rec_susi_or_not_embeddings_prep") %>% 
  write_csv2(output_path)


# fitted model 

# trained only training data
output_path<-path(output_dir,str_c("Last_fit_model_all_training",lubridate::today(),sep = "_"),ext="rds")

last_fit_model_all_training  %>% saveRDS(output_path)


# trained all data (training+testing)
output_path<-path(output_dir,str_c("Last_fit_model_all_training_and_test",lubridate::today(),sep = "_"),ext="rds")

last_fit_model_all_data %>% saveRDS(output_path)


# Finalized spec
output_path<-path(output_dir,str_c("Finalized_model_spec",lubridate::today(),sep = "_"),ext="rds")

finalized_spec%>% saveRDS(output_path)

