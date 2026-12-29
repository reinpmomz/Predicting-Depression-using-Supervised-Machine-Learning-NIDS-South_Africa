library(dplyr)
library(readr)
library(data.table)
library(tidyr)
library(labelled)
library(writexl)


## group variables 
### if empty vector use character()
analysis_vars_df <- selected_vars_df[selected_vars_df$select == "retain" & !is.na(selected_vars_df$select),]

wave_id_vars <- analysis_vars_df$new_variable[analysis_vars_df$select_group == "wave_id" 
                                              & !is.na(analysis_vars_df$select_group)]
study_id_vars <- analysis_vars_df$new_variable[analysis_vars_df$select_group == "study_id" 
                                               & !is.na(analysis_vars_df$select_group)]
date_vars <- analysis_vars_df$new_variable[analysis_vars_df$select_group == "date" 
                                              & !is.na(analysis_vars_df$select_group)]
outcome_vars <- analysis_vars_df$new_variable[analysis_vars_df$select_group  == "outcome" 
                                              & !is.na(analysis_vars_df$select_group)]
socio_demo_vars <- analysis_vars_df$new_variable[analysis_vars_df$select_group  == "socio_demo" 
                                                 & !is.na(analysis_vars_df$select_group)]
symptoms_vars <- analysis_vars_df$new_variable[analysis_vars_df$select_group  == "symptoms" 
                                               | analysis_vars_df$select_group  == "health_conditions" &
                                                 !is.na(analysis_vars_df$select_group)]
ses_vars <- analysis_vars_df$new_variable[analysis_vars_df$select_group  == "ses" 
                                          | analysis_vars_df$select_group  == "ses pca"
                                              & !is.na(analysis_vars_df$select_group)]
tools_vars <- analysis_vars_df$new_variable[analysis_vars_df$select_group  == "ces_d" 
                                               & !is.na(analysis_vars_df$select_group)]
clinical_vars <- analysis_vars_df$new_variable[analysis_vars_df$select_group  == "clinical_anthropometric" 
                                               & !is.na(analysis_vars_df$select_group)]
lifestyle_history_vars <- analysis_vars_df$new_variable[analysis_vars_df$select_group  == "lifestyle_history" 
                                               & !is.na(analysis_vars_df$select_group)]
wellbeing_cohesion_vars <- analysis_vars_df$new_variable[analysis_vars_df$select_group  == "wellbeing_cohesion" 
                                                         & !is.na(analysis_vars_df$select_group)]
environment_vars <- analysis_vars_df$new_variable[analysis_vars_df$select_group  == "environment characteristics" 
                                                         & !is.na(analysis_vars_df$select_group)]
sampling_weight_vars <- analysis_vars_df$new_variable[analysis_vars_df$select_group  == "sampling weight" 
                                                      & !is.na(analysis_vars_df$select_group)]

negative_event_vars <- analysis_vars_df$new_variable[analysis_vars_df$select_group  == "negative_events" 
                                                      & !is.na(analysis_vars_df$select_group)]

### important variables but not included in df_analysis

## save outcome and study_id vars objects
saveRDS(outcome_vars
        , base::file.path(output_Dir, "outcome_vars.rds")
        )

saveRDS(study_id_vars
        , base::file.path(output_Dir, "study_id_vars.rds")
        )


## make dataset with variables for descriptive and inferential statistics
df_analysis <- df_final %>%
  dplyr::filter(best_age_yrs >=15
                ) %>% #Only adults aged 15 and above
  dplyr::filter(questionnaire == "Adult"
                ) %>% #Only adult questionnaire
  dplyr::filter( a_outcome == "Successfully Interviewed"
                ) %>% #Only adult successfully interviewed
  dplyr::filter( h_outcome == "Successfully Interviewed"
                ) %>% #Only households successfully interviewed
  dplyr::select(any_of(c(study_id_vars, wave_id_vars, sampling_weight_vars, date_vars, outcome_vars, socio_demo_vars,
                         symptoms_vars, ses_vars, tools_vars, clinical_vars, lifestyle_history_vars, wellbeing_cohesion_vars,
                         environment_vars, negative_event_vars)
                       )
                ) %>%
  dplyr::mutate(across(where(is.factor),  ~forcats::fct_drop(.x )
                       ) #drop unused factor levels
                ) %>%
  tidyr::drop_na(any_of(outcome_vars)) %>%
  dplyr::arrange( desc(cluster_coalesce) #Arrange clusters in descending order for survey-weight analysis
                  )

analysis_report <- paste0(
  paste0(analysis_vars_df$new_variable,collapse=", ")," ", length(analysis_vars_df$new_variable)
  , " variables used for analysis" ,". ", nrow(df_final)-nrow(df_analysis) , 
  " rows omitted", " Final rows ", nrow(df_analysis) 
)
print(analysis_report)

none_analysis_report <- paste0(
  paste0(selected_vars_df$new_variable[selected_vars_df$select == "drop"],
         collapse=", ")," ", 
  length(selected_vars_df$new_variable[selected_vars_df$select == "drop"])
  , " variables not used for analysis"
)
print(none_analysis_report)

### creating data dictionary
analysis_attribute <- as.data.frame(labelled::generate_dictionary(df_analysis, labels = TRUE, values = TRUE)
                                    ) %>%
    dplyr::mutate(across(c(levels, value_labels), ~as.character(.x))
                  )

### Saving data dictionary
writexl::write_xlsx(analysis_attribute,
                    path = base::file.path(output_Dir, paste0("data_dictionary_analysis.xlsx") )
                    )

## saving clean sample dataset
### csv file
#set.seed(5373)
#readr::write_csv(x = df_final %>% 
#                   dplyr::filter(best_age_yrs >=15
#                                 ) %>% #Only adults aged 15 and above
#                   dplyr::filter(questionnaire == "Adult"
#                                 ) %>% #Only adult questionnaire
#                   dplyr::filter( a_outcome == "Successfully Interviewed"
#                                 ) %>% #Only adult successfully interviewed
#                   dplyr::filter( h_outcome == "Successfully Interviewed"
#                                 ) %>%
#                   tidyr::drop_na(cesd_depression) %>%
#                   dplyr::select(pid, wave_id, h_intrv_d, h_intrv_m, h_intrv_y, best_dob_m, best_dob_y,
#                                 prov2001, best_gen, best_race, best_age_yrs, education_status,
#                                 marital_status, occupation_status, hhsizer, a_rel, #ses_index, #a_fwbrelinc, #geo2001, 
#                                 a_emobth, a_emomnd, a_emodep, a_emoeff, a_emohope, a_emofear, a_emoslp, a_emohap,
#                                 a_emolone, a_emogo, cesd_total_score, cesd_depression,
#                                 adult_bmi, adult_bmi_group, adult_waist, adult_bp_systolic, adult_bp_diastolic, 
#                                 adult_bp_pulse,
#                                 a_hltb, a_hlbp, a_hldia, a_hlstrk, a_hlast, a_hlhrt, a_hlcan, hiv_aids, epilepsy
#                                 ) %>%
#                   dplyr::group_by(pid) %>%
#                   dplyr::add_count(name = "n_waves") %>%
#                   dplyr::ungroup() %>%
#                   dplyr::filter(n_waves == 5 
#                                 #Only participants in all 5 waves
#                                 ) %>%
#                   tidyr::nest(data = !pid) %>%
#                   dplyr::slice_sample(prop = 0.10
#                                       ) %>%
#                   tidyr::unnest(data) %>%
#                   dplyr::mutate(interview_date = lubridate::dmy(paste0(h_intrv_d, "-", h_intrv_m, "-", h_intrv_y))
#                                 , date_of_birth_raw = interview_date %m-% years(best_age_yrs)
#                                 ) %>%
#                   dplyr::group_by(pid) %>%
#                   dplyr::mutate(date_of_birth = data.table::first(na.omit(date_of_birth_raw))
#                                 , prov2001 = data.table::first(na.omit(prov2001))
#                                 ) %>%
#                   dplyr::ungroup() %>%
#                   dplyr::mutate(age_yrs = round(lubridate::time_length(difftime(interview_date, date_of_birth, units = "auto")
#                                                                          , unit = "year"
#                                                                          ),2 #calculating timespan
#                                                   )
#                                 , age_group = if_else(age_yrs < 25 , "15-24 years",
#                                                       if_else(age_yrs < 40 , "25-39 years",
#                                                               if_else(age_yrs < 65 , "40-64 years", "65 years and above"
#                                                                       )
#                                                               )
#                                                       )
#                                 , country = "South Africa"
#                                 , producer = "Southern Africa Labour and Development Research Unit"
#                                 ) %>%
#                   dplyr::select(pid, wave_id, interview_date, date_of_birth,
#                                 prov2001, best_gen, best_race, age_yrs, age_group, education_status,
#                                 marital_status, occupation_status, a_rel, #hhsizer, #ses_index, #a_fwbrelinc, #geo2001, 
#                                 a_emobth, a_emomnd, a_emodep, a_emoeff, a_emohope, a_emofear, a_emoslp, a_emohap,
#                                 a_emolone, a_emogo, cesd_total_score, cesd_depression,
#                                 adult_bmi, adult_bmi_group, adult_waist, adult_bp_systolic, adult_bp_diastolic, 
#                                 adult_bp_pulse,
#                                 a_hltb, a_hlbp, a_hldia, a_hlstrk, a_hlast, a_hlhrt, a_hlcan, hiv_aids, epilepsy,
#                                 country, producer
#                                 ) 
#                 ,
#                 file = base::file.path(output_Dir, "NIDS_merged_all_5waves_final.csv"),
#                 na = ""
#                 )

## saving clean farajamh dataset
#haven::write_dta(data= df_final %>%
#                   dplyr::filter(best_age_yrs >=15
#                                 ) %>% #Only adults aged 15 and above
#                   dplyr::filter(questionnaire == "Adult"
#                                 ) %>% #Only adult questionnaire
#                   dplyr::filter( a_outcome == "Successfully Interviewed"
#                                 ) %>% #Only adult successfully interviewed
#                   dplyr::filter( h_outcome == "Successfully Interviewed"
#                                 ) %>% #Only households successfully interviewed
#                   dplyr::select(any_of(c(study_id_vars, wave_id_vars, sampling_weight_vars, date_vars, outcome_vars,
#                                          socio_demo_vars, symptoms_vars, tools_vars, clinical_vars,
#                                          lifestyle_history_vars, wellbeing_cohesion_vars, environment_vars,
#                                          negative_event_vars
#                                          )
#                                        )
#                                 , hhid_coalesce, ses_index, a_intrv_d, a_intrv_m, a_intrv_y, a_dob_m, a_dob_y
#                                 , adult_waist, adult_bp_systolic, adult_bp_diastolic, adult_bp_pulse
#                                 , a_bhbrth, a_bhlive, a_bhlive_n, a_bhali, a_bhali_n, a_bhdth, a_bhdth_n, a_bhprg
#                                 ) %>%
#                   dplyr::mutate(cesd_total_score = if_else(is.na(cesd_total_score) & 
#                                                              rowSums(across(c(a_emobth:a_emogo), ~as.numeric(.x)-1), na.rm = TRUE
#                                                              ) >= tools_cutoff_df$cesd_cutoff
#                                                            , rowSums(across(c(a_emobth:a_emogo), ~as.numeric(.x)-1), na.rm = TRUE)
#                                                            , cesd_total_score
#                                                            ) #replace 20% NA columns with score greater than or equal to threshold
#                                 , cesd_depression = if_else(cesd_total_score < tools_cutoff_df$cesd_cutoff, "No", "Yes"
#                                                             )
#                                 , cesd_depression = factor(cesd_depression, levels = c("No", "Yes")
#                                                            )
#                                 , across(where(is.factor),  ~forcats::fct_drop(.x )
#                                          ) #drop unused factor levels
#                                 ) %>%
#                   #tidyr::drop_na(any_of(outcome_vars)) %>%
#                   dplyr::arrange( desc(cluster_coalesce) #Arrange clusters in descending order for survey-weight analysis
#                                   ), 
#                 path = base::file.path(output_Dir, "NIDS_wave1_5_merge.dta")
#                 )
