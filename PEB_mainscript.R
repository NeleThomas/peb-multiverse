# Installing and loading packages ####
# (Uncomment the install lines if you run this on a new machine)
# install.packages("tidyverse") 
# install.packages("multiverse")
# install.packages("lme4")
# install.packages("dplyr")
# install.packages("acdcquery")
# install.packages("ggplot2")
# install.packages("future")
# install.packages("patchwork")
# install.packages("metafor")
# install.packages("readxl")

library(tidyverse)
library(multiverse)
library(lme4)
library(dplyr)
library(acdcquery)
library(ggplot2)
library(future)
library(parallel)
library(patchwork) 
library(tidyr)
library(metafor)
library(readr)

# 2. loading Custom Functions ####

source("match_trials_hajcak.R")
source("generate_sca_plot.R")
source("run_meta_analysis.R")
source("effect_size_extraction.R")
source("generate_task_plot.R")
source("generate_sca_plot_main.R")

# load data ####
db_filepath <- "data/acdc.db"# specify location of the db
conn <- connect_to_db(db_filepath) # establish a connection

argument_list <- list()
argument_list <- add_argument(
  list = argument_list,
  conn = conn,
  variable = "publication_id",
  operator = "greater",
  value = 0
)


columns <- c("task_name"
             , "dataset_id"
             , "subject"
             , "block"
             , "trial"
             , "rt"
             , "accuracy"
             , "study_id"
)
all_true <- "and"

raw_data <- query_db(
  conn = conn,
  arguments = argument_list,
  target_vars = columns,
  target_table = "observation_table",
  argument_relation = all_true
)

# NUR ZUM TESTEN 
#raw_data <- raw_data %>% filter(dataset_id %in% unique(raw_data$dataset_id)[1:3])

# ---------------------------------------------------------
# Sample description
# ---------------------------------------------------------
source("sample_description.R")

##################### the multiverse #####################

# ---------------------------------------------------------
# Sort the data before the multiverse
# ---------------------------------------------------------

# rt unit check
rt_check <- raw_data %>%
  group_by(dataset_id) %>%
  summarise(median_rt = median(rt[rt > 0 & rt < 100], na.rm = TRUE))

bad_units <- rt_check %>% filter(is.na(median_rt) | median_rt < 0.1 | median_rt > 5)
if (nrow(bad_units) > 0) {
  stop("RT-unit not correct (must be in seconds) in DS: ",
       paste(bad_units$dataset_id, collapse = ", "))
}

raw_data <- raw_data %>% 
  mutate(
    rt       = ifelse(rt > 0 & rt < 100, rt * 1000, NA),
    accuracy = ifelse(accuracy %in% c(0, 1) & !is.na(rt), accuracy, NA),
    rt       = ifelse(is.na(accuracy), NA, rt)
  ) %>%
  mutate(unique_subject = paste(dataset_id, subject, sep = "_")) %>%
  arrange(unique_subject, block, trial)   # trial order is needed for lag()/lead() in Block 2

# chance level per dataset (Node 4)
chance_levels <- readxl::read_excel("data/ACDC_dataset_info.xlsx") %>%
  transmute(dataset_id, chance = 1 / num_response_options)

# check: chance level available for every dataset?
missing_chance <- setdiff(unique(raw_data$dataset_id),
                          chance_levels$dataset_id[!is.na(chance_levels$chance)])
if (length(missing_chance) > 0) {
  warning("No chance level for DS: ", paste(missing_chance, collapse = ", "),
          " -> fallback 0.5")
}

# fallback: preregistered 50 %
chance_levels <- chance_levels %>% mutate(chance = coalesce(chance, 0.5))


#define the mutiverse 
M <- multiverse()
inside(M, {
  
  # =========================================================================
  # BLOCK 1: Preprocessing & Outlier-Flags (Nodes 1, 2, 3)
  # =========================================================================
  
  df_flags <- raw_data %>%
    mutate(
      # Node 1: Absolute Trial Boundaries 
      rt_abs_valid = branch(node1_trial_bounds, 
                            "yes" ~ rt >= 150 & rt <= 2000, 
                            "no"  ~ TRUE),
      
      # Node 2: data transformation
      target_rt = branch(node2_transform, 
                         "none" ~ rt, 
                         "log"  ~ log(rt))
     ) %>%
    
    # Node 3: Within-unique_subject Outlier (based on 'target_rt')
    group_by(unique_subject) %>%
    mutate(
      rt_within_valid = branch(node3_within_subj_outlier,
                               "no" ~ TRUE,
                               "sd_3" ~ target_rt >= (mean(target_rt[rt_abs_valid == TRUE], na.rm=TRUE) - 3*sd(target_rt[rt_abs_valid == TRUE], na.rm=TRUE)) & 
                                 target_rt <= (mean(target_rt[rt_abs_valid == TRUE], na.rm=TRUE) + 3*sd(target_rt[rt_abs_valid == TRUE], na.rm=TRUE))
      )
    ) %>%
    
    # Regroup 
    group_by(unique_subject, block) %>%
    # final Trial-RT-Flag
    mutate(rt_eligible = rt_abs_valid & rt_within_valid) %>%
    ungroup()
  
  # =========================================================================
  # BLOCK 2: Subject-Level Exclusions (Nodes 4 & 5)
  # =========================================================================
  
  # summary per subject (based on eligible trials)
  subject_summaries <- df_flags %>%
      filter(rt_eligible == TRUE) %>%     # after Node 1 AND Node 3
      group_by(dataset_id, unique_subject) %>%
      summarise(
        subj_acc = mean(accuracy, na.rm = TRUE),
        subj_mean_rt = mean(rt, na.rm = TRUE),     # untransformed, as preregistered
        .groups = "drop"
      ) %>%
      group_by(dataset_id) %>%            # boundaries per dataset
      mutate(
        grand_acc_mean = mean(subj_acc),
        grand_acc_sd = sd(subj_acc)
      ) %>%
    ungroup() %>%
    left_join(chance_levels, by = "dataset_id")   # adds column "chance"
  
  valid_subj_acc <- branch(node4_subj_acc,
                           "no"       ~ subject_summaries,
                           "below_chance" ~ subject_summaries %>% filter(subj_acc > chance),
                           "sd_3"     ~ subject_summaries %>% filter(subj_acc >= (grand_acc_mean - 3*grand_acc_sd) & subj_acc <= (grand_acc_mean + 3*grand_acc_sd)),
                           "both"     ~ subject_summaries %>% filter(subj_acc > chance & subj_acc >= (grand_acc_mean - 3*grand_acc_sd) & subj_acc <= (grand_acc_mean + 3*grand_acc_sd))
  )
  
  valid_subj_final <- branch(node5_subj_rt,
                             "none" ~ valid_subj_acc,
                             "sd_3" ~ valid_subj_acc %>%
                               group_by(dataset_id) %>%       # boundaries after Node 4
                               filter(abs(subj_mean_rt - mean(subj_mean_rt)) <= 3 * sd(subj_mean_rt)) %>%
                               ungroup()
  )
  
  # merge subject flag + define valid trials
  df_flags <- df_flags %>%
    mutate(
      subj_eligible = unique_subject %in% valid_subj_final$unique_subject,
      ok = coalesce(rt_eligible & subj_eligible & !is.na(accuracy), FALSE),
      # invalid trials (outlier, excluded subject, non-response) must not
      # define the status of their neighbours -> their accuracy becomes NA
      acc_valid = if_else(ok, accuracy, NA)
    ) %>%
    group_by(unique_subject, block) %>%
    mutate(
      acc_lag1  = lag(acc_valid, 1),  acc_lag2  = lag(acc_valid, 2),  acc_lag3  = lag(acc_valid, 3),
      acc_lead1 = lead(acc_valid, 1), acc_lead2 = lead(acc_valid, 2), acc_lead3 = lead(acc_valid, 3)
    ) %>%
    ungroup()
  
  # =========================================================================
  # BLOCK 3: Node 6 - Trial elegibility
  # =========================================================================
  
  df_n6 <- branch(node6_eligibility,
                  
                  # -----------------------------------------------------------------------
                  # OPTION 1: No restrictions
                  # -----------------------------------------------------------------------
                  "none" ~ df_flags %>% mutate(
                    elig_e1 = TRUE, elig_con_e1 = TRUE,
                    elig_e2 = TRUE, elig_con_e2 = TRUE,
                    elig_e3 = TRUE, elig_con_e3 = TRUE,
                    elig_classic = TRUE
                  ),
                  
                  # -----------------------------------------------------------------------
                  # OPTION 2: "Target correct"
                  # -----------------------------------------------------------------------
                  "target_correct_blank" ~ df_flags %>% mutate(
                    elig_e1 = (accuracy == 1), elig_con_e1 = (accuracy == 1),
                    elig_e2 = (accuracy == 1), elig_con_e2 = (accuracy == 1),
                    elig_e3 = (accuracy == 1), elig_con_e3 = (accuracy == 1),
                    elig_classic = (accuracy == 1)
                  ),
                  
                  # -----------------------------------------------------------------------
                  # OPTION 3: "CEX"
                  # -----------------------------------------------------------------------
                  
                  "cex_sequence" ~ df_flags %>% mutate(
                    
                    # PE Eligibility (C-E-X):
                    elig_e1 = (acc_lag1 == 0 & acc_lag2 == 1),
                    
                    # Control Eligibility (post-correct)
                    elig_con_e1 = (acc_lag1 == 1),
                    
                    elig_e2     = (acc_lag1 == 1),
                    elig_con_e2 = (acc_lag1 == 1),
                    
                    elig_e3     = (acc_lag1 == 1),
                    elig_con_e3 = (acc_lag1 == 1),
                    
                    elig_classic = (acc_lag1 == 1)
                  ),
                  
                  # -----------------------------------------------------------------------
                  # OPTION 4: Strict CCEC-Sequence (Control = CC)
                  # # -----------------------------------------------------------------------
                  "ccec_strict" ~ df_flags %>% mutate(
                    
                    # POST-ERROR ELIGIBILITY (Always E+1 in Node 7)
                    elig_e1 = (accuracy == 1 & acc_lag1 == 0 & acc_lag2 == 1 & acc_lag3 == 1),
                    
                    # CONTROL ELIGIBILITY (CC for all baselines)
                    elig_con_e1 = (accuracy == 1 & acc_lag1 == 1),
                    
                    elig_e2     = (accuracy == 1 & acc_lag1 == 1),
                    elig_con_e2 = (accuracy == 1 & acc_lag1 == 1),
                    
                    elig_e3     = (accuracy == 1 & acc_lag1 == 1),
                    elig_con_e3 = (accuracy == 1 & acc_lag1 == 1),
                    
                    elig_classic = (accuracy == 1 & acc_lag1 == 1)
                  )
  ) 
  
  # =========================================================================
  # BLOCK 4: Node 7 - TRIAL DEFINITION 
  # =========================================================================
  
  df_n7 <- branch(node7_trial_def,
                  
                  "classic" ~ df_n6 %>%
                    mutate(
                      Trial_Status = case_when(
                        acc_lag1 == 0 & elig_e1 == TRUE ~ "post_error",
                        acc_lag1 == 1 & elig_classic == TRUE ~ "control",
                        TRUE ~ NA_character_
                      )
                    ),
                  
                  "robust_e1" ~ df_n6 %>%
                    mutate(
                      # candidates (trial itself valid, error in between valid)
                      is_pe  = coalesce(acc_lag1  == 0 & elig_e1     & ok, FALSE),           # E+1
                      is_con = coalesce(acc_lead1 == 0 & elig_con_e1 & ok, FALSE) & !is_pe,  # E-1 (E X E: X stays post-error)
                      # paired: E+1 and E-1 of the SAME error (two trials apart);
                      # no group_by needed, the lags above never cross block/subject borders
                      Trial_Status = case_when(
                        is_pe  & lag(is_con, 2, default = FALSE) ~ "post_error",
                        is_con & lead(is_pe, 2, default = FALSE) ~ "control",
                        TRUE ~ NA_character_
                      )
                    ) %>%
                    select(-is_pe, -is_con),
                  
                  "extended_e2" ~ df_n6 %>%
                    mutate(
                      Trial_Status = case_when(
                        acc_lag1 == 0 & elig_e1 == TRUE ~ "post_error",
                        acc_lead2 == 0 & elig_con_e2 == TRUE ~ "control",
                        acc_lag2 == 0 & elig_e2 == TRUE ~ "control",
                        
                        TRUE ~ NA_character_
                      )
                    ),
                  
                  "extended_e3" ~ df_n6 %>%
                    mutate(
                      Trial_Status = case_when(
                        acc_lag1 == 0 & elig_e1 == TRUE ~ "post_error",
                        acc_lead3 == 0 & elig_con_e3 == TRUE ~ "control",
                        acc_lag3 == 0 & elig_e3 == TRUE ~ "control",
                        
                        TRUE ~ NA_character_
                      )
                    ),
                  
                  "matching" ~ match_trials_hajcak(df_n6)
  )
  
  # =========================================================================
  # BLOCK 5: final filter
  # =========================================================================
  
  df_clean_pre <- df_n7 %>%
    filter(!is.na(Trial_Status), ok)   # ok = valid trial (Node 1-5, has a response)
  
  # Node 8: count PE trials
  pe_counts <- df_clean_pre %>%
    filter(Trial_Status == "post_error") %>%
    group_by(unique_subject) %>%
    count() %>%
    ungroup()
  
  df_clean <- branch(node8_min_pe_trials,
                     "none" ~ df_clean_pre,
                     "min_10" ~ df_clean_pre %>% filter(unique_subject %in% pe_counts$unique_subject[pe_counts$n >= 10])
  )
  
  
  # =========================================================================
  # BLOCK 6: Meta-Analysis & Exploratory Meta-Regression via Custom Function
  # =========================================================================
  
  # 1. Call custom function and pass the cleaned data
  meta_results <- run_meta_analysis(df_clean)
  
  # 2. Extract the primary meta-analysis results for the multiverse
  d_value     <- meta_results$d_value
  ci_low      <- meta_results$ci_low
  ci_high     <- meta_results$ci_high
  
  # 3. Extract the exploratory meta-regression results (EMMs & p-value)
  emm_flanker <- meta_results$emm_flanker
  emm_simon   <- meta_results$emm_simon
  emm_stroop  <- meta_results$emm_stroop
  qm_pvalue   <- meta_results$qm_pvalue
  
  # 4. Extract final trial and subject count
  n_trials_final   <- nrow(df_clean)
  n_subjects_final <- length(unique(df_clean$unique_subject))
  
  # Save RAM 
  rm(list = intersect(ls(), c("df_flags", "df_n6", "df_n7", "df_clean_pre", 
                              "df_clean", "pe_counts", "meta_results",
                              "subject_summaries", "valid_subj_acc", "valid_subj_final")))
  gc()
  
})

# OPTIONAL: Uncomment to use multiple CPU cores
# plan(multisession, workers = parallel::detectCores() - 1)

execute_multiverse(M, progress = TRUE)



##########################################################
# BLOCK 4: extract results
##########################################################

final_results_clean <- extract_variables(M, d_value, ci_low, ci_high,
                                         emm_flanker, emm_simon, emm_stroop, qm_pvalue,
                                         n_trials_final, n_subjects_final)

write_csv(final_results_clean, "backup_results.csv")


# Generate Plot using Custom Function
main_sca_plot <- generate_sca_plot_main(final_results_clean)
print(main_sca_plot)
ggsave("SCA_Main_Plot_final.png", main_sca_plot, width = 12, height = 9, dpi = 300)

# extract mean, median and range of effect sizes (general and important Nodes)
effect_sizes <- effect_size_extraction(final_results_clean)

##########################################################
# BLOCK 5: exploratory analysis (task specificity)
##########################################################
# generate task plot and print medians and significance test results

task_plot <- generate_task_plot(final_results_clean)

print(task_plot)

# save plot
ggsave("Task_EMM_Boxplot.png", task_plot, width = 8, height = 6, dpi = 300)

#SCP for exploratory and main analysis
final_sca_plot <- generate_sca_plot(final_results_clean)

final_sca_plot

ggsave("SCA_Exploratory_Plot_final.png", final_sca_plot, width = 12, height = 9, dpi = 300)

# notes and error checks #####

# Durchschnittliche Probandenzahl pro Trial Eligibility (Node 6) berechnen
participant_summary <- final_results_clean %>%
  group_by(node6_eligibility) %>%
  summarise(
    mean_participants = mean(n_subjects_final, na.rm = TRUE),
    sd_participants   = sd(n_subjects_final, na.rm = TRUE),
    min_participants  = min(n_subjects_final, na.rm = TRUE),
    max_participants  = max(n_subjects_final, na.rm = TRUE)
  ) %>%
  arrange(desc(mean_participants)) # Sortiert von den meisten zu den wenigsten Probanden

# Tabelle in der Konsole anzeigen
print(participant_summary)

library(tidyverse)

# ==============================================================================
# Task Percentages berechnen (basierend auf Trials/Zeilen)
# ==============================================================================

task_percentages <- raw_data %>%
  # 1. Aufgaben in die gewünschten Kategorien einteilen (Groß-/Kleinschreibung ignorieren)
  mutate(Task_Group = case_when(
    str_detect(tolower(task_name), "flanker") ~ "Flanker",
    str_detect(tolower(task_name), "simon")   ~ "Simon",
    str_detect(tolower(task_name), "stroop")  ~ "Stroop",
    TRUE ~ "Other"
  )) %>%
  # 2. Zählen und Prozentwerte berechnen
  group_by(Task_Group) %>%
  summarise(
    Total_Trials = n(),
    .groups = "drop"
  ) %>%
  mutate(
    Percentage = round((Total_Trials / sum(Total_Trials)) * 100, 2)
  ) %>%
  arrange(desc(Percentage))

# Tabelle in der Konsole anzeigen
print(task_percentages)