library(dplyr)
library(sjlabelled)
library(ggplot2)
library(shapviz)

working_directory 

## Get SHAP for best models
test2 <- (test2 %>% 
            dplyr::select(-any_of(study_id_vars))
          )

caret_shap_best_raw <- caret_shap(df=test2
                              , outcome_var = outcome_vars
                              , pos_class = positive_class
                              , seed = 426
                              , model=get(paste0(best_model_caret_df$label,"_train_caret"))[[paste0(best_model_caret_df$analysis)]]
                              )


