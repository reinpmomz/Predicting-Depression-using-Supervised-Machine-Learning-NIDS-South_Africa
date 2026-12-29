library(dplyr)
library(tidyr)

working_directory

caret_top_n <- 5
caret_total_n <- as.numeric(ncol(test2[, !names(test2) %in% outcome_vars]))

# Mostly frequently identified variables

## Caret variable importance df
caret_varfreq_df <- caret_varimp_all_df %>%
  dplyr::filter(!variable %in% c("pid")) %>%
  dplyr::left_join(final_attribute %>%
              dplyr::select(variable, label) %>%
              dplyr::rename(terms = label),
            by = c("variable")) %>%
  dplyr::mutate(terms = ifelse(variable %in% c("time_lag"), "time_lag" , terms)) %>%
  tidyr::drop_na(terms) %>%
  dplyr::group_by(variable, label_acronym, analysis, analysis_acronym, terms) %>%
  dplyr::summarise(overall = mean(dropout_loss, na.rm=TRUE), .groups = "drop") %>%
  dplyr::group_by(analysis, analysis_acronym, label_acronym) %>%
  dplyr::arrange(desc(overall), .by_group=TRUE) %>%
  dplyr::mutate(pos = 1:n()) %>%
  dplyr::ungroup() %>% 
  dplyr::mutate(NULL
         , new_pos=ifelse(pos<=caret_top_n, pos, caret_top_n+1)
         #, new_terms=fct_reorder(terms, new_pos, mean)
  ) %>% 
  #filter(as.numeric(new_terms) <= caret_total_n) %>% 
  dplyr::group_by(analysis, analysis_acronym, terms, new_pos) %>% 
  dplyr::count() %>% 
  dplyr::ungroup() %>%
  droplevels()

