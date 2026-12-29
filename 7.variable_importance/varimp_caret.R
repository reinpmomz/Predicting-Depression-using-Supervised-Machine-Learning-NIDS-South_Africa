library(dplyr)

working_directory
## Get Variable importance for all models

caret_varimp_df <- sapply(ls(pattern = "_train_caret$"), function(x){
  
  modname <- gsub("\\_train_caret", "", x)
  x <- get(x)
  nn <- names(x)
  out_ <- sapply(nn, function(s) {
    out <- caret_varimp(df=test2, model=x[[s]], modname = modname, nreps=n_permutations)
    out$analysis <- s
    return(out)
  }, simplify=FALSE)
  
  out_ <- do.call("rbind", out_)
}, simplify=FALSE)

caret_varimp_all_df <- do.call("rbind", caret_varimp_df) %>%
  dplyr::left_join(data_names_train_df, by = c("analysis")) %>%
  dplyr::left_join(model_names_df, by = c("label")) %>%
  dplyr::filter(!variable %in% c(study_id_vars))

