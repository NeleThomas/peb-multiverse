# ==============================================================================
# Main script
# Multiverse analysis of post-error slowing (PES) and post-error accuracy (PEA)
# ==============================================================================

# ==============================================================================
# Packages
# ==============================================================================
# Uncomment the install lines when running the script on a new machine
# install.packages("tidyverse") 
# install.packages("multiverse")
# install.packages("acdcquery")
# install.packages("future")
# install.packages("patchwork")
# install.packages("metafor")
# install.packages("readxl")
# install.packages("clue")

library(tidyverse)
library(multiverse)
library(acdcquery)
library(future)
library(patchwork) 
library(metafor)

# Output folder for results and plots
dir.create("output", showWarnings = FALSE)

# ==============================================================================
# Custom functions
# ==============================================================================

source("match_trials_hajcak.R")
source("generate_sca_plot.R")
source("run_meta_analysis.R")
source("effect_size_extraction.R")
source("generate_task_plot.R")
source("generate_sca_plot_main.R")

# ==============================================================================
# Load data
# ==============================================================================
path_to_db       <- "data/acdc.db"   # location of the database
acdc_version_tag <- "v.1.1.2"        # ACDC release used for the analysis
update_db        <- TRUE             # download this release if the local file differs

if (!file.exists(path_to_db)) {
  download_acdc(dirname(path_to_db), tag = acdc_version_tag)
} else if (update_db) {
  update_acdc(path_to_db, tag = acdc_version_tag, update = TRUE)
}

if (!check_acdc(path_to_db, tag = acdc_version_tag)) {
  stop("ACDC database is not version ", acdc_version_tag)
}

conn <- connect_to_db(path_to_db)   # establish a connection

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
             , "observation_id"   # DB order, needed to separate sessions (see below)
)
all_true <- "and"

raw_data <- query_db(
  conn = conn,
  arguments = argument_list,
  target_vars = columns,
  target_table = "observation_table",
  argument_relation = all_true
)

# For testing only: first 3 datasets
raw_data <- raw_data %>% filter(dataset_id %in% c(65, 72, 75))

# ==============================================================================
# Sample description
# ==============================================================================
source("sample_description.R")

# ==============================================================================
# Data preparation (before the multiverse)
# ==============================================================================

# RT unit check: RTs must be in seconds
rt_check <- raw_data %>%
  group_by(dataset_id) %>%
  summarise(median_rt = median(rt[rt > 0 & rt < 100], na.rm = TRUE))

bad_units <- rt_check %>% filter(is.na(median_rt) | median_rt < 0.1 | median_rt > 5)
if (nrow(bad_units) > 0) {
  stop("RT-unit not correct (must be in seconds) in DS: ",
       paste(bad_units$dataset_id, collapse = ", "))
}

raw_data <- raw_data %>% 
  filter(!block %in% c(-999, -998)) %>%   # blocks -999 / -998 = practice blocks
  mutate(
    rt       = ifelse(rt > 0 & rt < 100, rt * 1000, NA),
    accuracy = ifelse(accuracy %in% c(0, 1) & !is.na(rt), accuracy, NA),
    rt       = ifelse(is.na(accuracy), NA, rt)
  ) %>%
  mutate(unique_subject = paste(dataset_id, subject, sep = "_")) %>%
  # Session: some datasets (DS 2-4, test/retest) repeat the same block/trial numbers in a
  # second session -> k-th occurrence of a block/trial number (in DB order) = session k
  # (all other datasets: session = 1)
  arrange(observation_id) %>%
  group_by(unique_subject, block, trial) %>%
  mutate(session = row_number()) %>%
  ungroup() %>%
  arrange(unique_subject, session, block, trial)   # trial order is needed for lag()/lead() in Block 2

# Chance level per dataset (Node 4)
chance_levels <- readxl::read_excel("data/ACDC_dataset_info.xlsx") %>%
  transmute(dataset_id, chance = 1 / num_response_options)

# Check: chance level available for every dataset?
missing_chance <- setdiff(unique(raw_data$dataset_id),
                          chance_levels$dataset_id[!is.na(chance_levels$chance)])
if (length(missing_chance) > 0) {
  warning("No chance level for DS: ", paste(missing_chance, collapse = ", "),
          " -> fallback 0.5")
}

# Fallback: 50 % (also for datasets that are missing in the Excel file)
chance_levels <- tibble(dataset_id = unique(raw_data$dataset_id)) %>%
  left_join(chance_levels, by = "dataset_id") %>%
  mutate(chance = coalesce(chance, 0.5))


# ==============================================================================
# Multiverse definition
# ==============================================================================
M <- multiverse()
inside(M, {
  
  # ----------------------------------------------------------------------------
  # Block 1: Preprocessing and trial outlier flags (Nodes 1-3)
  # ----------------------------------------------------------------------------
  
  df_flags <- raw_data %>%
    mutate(
      # Node 1: absolute trial boundaries
      rt_abs_valid = branch(node1_trial_bounds, 
                            "yes" ~ rt >= 150 & rt <= 2000, 
                            "no"  ~ TRUE),
      
      # Node 2: data transformation
      target_rt = branch(node2_transform, 
                         "none" ~ rt, 
                         "log"  ~ log(rt))
     ) %>%
    
    # Node 3: within-subject outliers (based on target_rt)
    group_by(unique_subject) %>%
    mutate(
      rt_within_valid = branch(node3_within_subj_outlier,
                               "no" ~ TRUE,
                               "sd_3" ~ target_rt >= (mean(target_rt[rt_abs_valid == TRUE], na.rm=TRUE) - 3*sd(target_rt[rt_abs_valid == TRUE], na.rm=TRUE)) & 
                                 target_rt <= (mean(target_rt[rt_abs_valid == TRUE], na.rm=TRUE) + 3*sd(target_rt[rt_abs_valid == TRUE], na.rm=TRUE))
      )
    ) %>%
    
    group_by(unique_subject, block) %>%
    # Final trial RT flag (Nodes 1 and 3)
    mutate(rt_eligible = rt_abs_valid & rt_within_valid) %>%
    ungroup()
  
  # ----------------------------------------------------------------------------
  # Block 2: Subject-level exclusions (Nodes 4 and 5)
  # ----------------------------------------------------------------------------
  
  # Summary per subject (eligible trials with a response)
  subject_summaries <- df_flags %>%
    filter(rt_eligible == TRUE, !is.na(accuracy)) %>%
      group_by(dataset_id, unique_subject) %>%
      summarise(
        subj_acc = mean(accuracy, na.rm = TRUE),
        subj_mean_rt = mean(rt, na.rm = TRUE),     # untransformed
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
  
  # Merge subject flag and define valid trials
  df_flags <- df_flags %>%
    mutate(
      subj_eligible = unique_subject %in% valid_subj_final$unique_subject,
      ok = coalesce(rt_eligible & subj_eligible & !is.na(accuracy), FALSE),
      # Invalid trials (outlier, excluded subject, non-response) must not
      # define the status of their neighbors -> their accuracy becomes NA
      acc_valid = if_else(ok, accuracy, NA)
    ) %>%
    group_by(unique_subject, session, block) %>%
    mutate(
      acc_lag1  = dplyr::lag(acc_valid, 1),  acc_lag2  = dplyr::lag(acc_valid, 2),  acc_lag3  = dplyr::lag(acc_valid, 3),
      acc_lead1 = dplyr::lead(acc_valid, 1), acc_lead2 = dplyr::lead(acc_valid, 2), acc_lead3 = dplyr::lead(acc_valid, 3)
    ) %>%
    ungroup()
  
  # ----------------------------------------------------------------------------
  # Block 3: Trial eligibility (Node 6)
  # ----------------------------------------------------------------------------
  
  df_n6 <- branch(node6_eligibility,
                  
                  # Option 1: no restrictions
                  "none" ~ df_flags %>% mutate(
                    elig_e1 = TRUE, elig_con_e1 = TRUE,
                    elig_e2 = TRUE, elig_con_e2 = TRUE,
                    elig_e3 = TRUE, elig_con_e3 = TRUE,
                    elig_classic = TRUE
                  ),
                  
                  # Option 2: target correct
                  "target_correct_blank" ~ df_flags %>% mutate(
                    elig_e1 = (accuracy == 1), elig_con_e1 = (accuracy == 1),
                    elig_e2 = (accuracy == 1), elig_con_e2 = (accuracy == 1),
                    elig_e3 = (accuracy == 1), elig_con_e3 = (accuracy == 1),
                    elig_classic = (accuracy == 1)
                  ),
                  
                  # Option 3: CEX sequence
                  
                  "cex_sequence" ~ df_flags %>% mutate(
                    
                    # PE eligibility (C-E-X)
                    elig_e1 = (acc_lag1 == 0 & acc_lag2 == 1),
                    
                    # Control eligibility (post-correct)
                    elig_con_e1 = (acc_lag1 == 1),
                    
                    elig_e2     = (acc_lag1 == 1),
                    elig_con_e2 = (acc_lag1 == 1),
                    
                    elig_e3     = (acc_lag1 == 1),
                    elig_con_e3 = (acc_lag1 == 1),
                    
                    elig_classic = (acc_lag1 == 1)
                  ),
                  
                  # Option 4: strict CCEC sequence (control = CC)
                  "ccec_strict" ~ df_flags %>% mutate(
                    
                    # PE eligibility (always E+1 in Node 7)
                    elig_e1 = (accuracy == 1 & acc_lag1 == 0 & acc_lag2 == 1 & acc_lag3 == 1),
                    
                    # Control eligibility (CC for all baselines)
                    elig_con_e1 = (accuracy == 1 & acc_lag1 == 1),
                    
                    elig_e2     = (accuracy == 1 & acc_lag1 == 1),
                    elig_con_e2 = (accuracy == 1 & acc_lag1 == 1),
                    
                    elig_e3     = (accuracy == 1 & acc_lag1 == 1),
                    elig_con_e3 = (accuracy == 1 & acc_lag1 == 1),
                    
                    elig_classic = (accuracy == 1 & acc_lag1 == 1)
                  )
  ) 
  
  # ----------------------------------------------------------------------------
  # Block 4: Trial definition (Node 7)
  # ----------------------------------------------------------------------------
  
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
                      Trial_Status = case_when(
                        acc_lag1  == 0 & elig_e1     ~ "post_error",   # E+1
                        acc_lead1 == 0 & elig_con_e1 ~ "control",      # E-1 
                        TRUE ~ NA_character_
                      )
                    ),
                  
                  "extended_e2" ~ df_n6 %>%
                    mutate(
                      Trial_Status = case_when(
                        acc_lag1 == 0 & elig_e1 == TRUE ~ "post_error",
                        acc_lead2 == 0 & elig_con_e2 == TRUE ~ "control_pre",    # E-2 
                        acc_lag2 == 0 & elig_e2 == TRUE ~ "control_post",        # E+2
                        TRUE ~ NA_character_
                      )
                    ),
                  
                  "extended_e3" ~ df_n6 %>%
                    mutate(
                      Trial_Status = case_when(
                        acc_lag1 == 0 & elig_e1 == TRUE ~ "post_error",
                        acc_lead3 == 0 & elig_con_e3 == TRUE ~ "control_pre",    # E-3
                        acc_lag3 == 0 & elig_e3 == TRUE ~ "control_post",        # E+3
                        TRUE ~ NA_character_
                      )
                    ),
                  
                  "matching" ~ match_trials_hajcak(df_n6)
  )
  
  # ----------------------------------------------------------------------------
  # Block 5: Final filter and minimum number of PE trials (Node 8)
  # ----------------------------------------------------------------------------
  
  df_clean_pre <- df_n7 %>%
    filter(!is.na(Trial_Status), ok)   # ok = valid trial (Nodes 1-5, has a response)
  
  # Node 8: number of PE trials per subject
  pe_counts <- df_clean_pre %>%
    filter(Trial_Status == "post_error") %>%
    group_by(unique_subject) %>%
    count() %>%
    ungroup()
  
  df_clean <- branch(node8_min_pe_trials,
                     "none" ~ df_clean_pre,
                     "min_10" ~ df_clean_pre %>% filter(unique_subject %in% pe_counts$unique_subject[pe_counts$n >= 10])
  )
  
  
  # ----------------------------------------------------------------------------
  # Block 6: Meta-analyses for PES and PEA
  # ----------------------------------------------------------------------------
  
  # 1. Flag: is PEA calculated in this universe? (not if Node 6 requires correct PE trials)
  pea_allowed <- branch(node6_eligibility,
                        "none"                 ~ TRUE,
                        "target_correct_blank" ~ FALSE,
                        "cex_sequence"         ~ TRUE,
                        "ccec_strict"          ~ FALSE)
  
  # 2. Results as lists (d_value, ci_low, ..., study_data), see run_meta_analysis.R
  #    pes / pea must NOT be removed below: extract_variables() reads them after the run
  pes <- run_meta_analysis(df_clean, dv = "target_rt")
  # PEA not calculated (pea_allowed = FALSE) -> empty input (0 rows) -> all PEA results NA (same structure as PES)
  pea <- run_meta_analysis(if (pea_allowed) df_clean else df_clean[0, ], dv = "accuracy")
  
  # 3. Final number of trials and subjects
  n_trials_final   <- nrow(df_clean)
  n_subjects_final <- length(unique(df_clean$unique_subject))
  
  
  # 4. Mean number of PE and control trials per subject (preregistered descriptives)
  #    control = all non-PE labels (incl. "control_pre"/"control_post" of extended)
  trial_counts <- df_clean %>%
    group_by(unique_subject) %>%
    summarise(n_pe  = sum(Trial_Status == "post_error"),
              n_con = sum(Trial_Status != "post_error"), .groups = "drop")
  n_pe_mean  <- mean(trial_counts$n_pe)
  n_con_mean <- mean(trial_counts$n_con)
  
  # 5. Free memory
  rm(list = intersect(ls(), c("df_flags", "df_n6", "df_n7", "df_clean_pre", 
                              "df_clean", "pe_counts",
                              "subject_summaries", "valid_subj_acc", "valid_subj_final", "trial_counts")))
  gc()
  
})

# ==============================================================================
# Run the multiverse
# ==============================================================================

# Sanity check: number of universes (2*2*2*4*2*4*5*2 = 2560)
n_universes <- nrow(multiverse::expand(M))   # multiverse:: because tidyr also has an expand() function
if (n_universes != 2560) warning("Expected 2560 universes, but M contains ", n_universes)

# Run all universes in parallel
# Each worker holds its own copy of raw_data -> check RAM before adding workers
options(future.globals.maxSize = 2 * 1024^3)   # raw_data (~225 MB) is sent to each worker; default limit is 500 MB
plan(multisession, workers = 4)
execute_multiverse(M, parallel = TRUE, progress = TRUE)
plan(sequential)   # stop the workers and free their RAM




# ==============================================================================
# Extract results
# ==============================================================================

# pes / pea are lists -> extract_variables() returns list columns
results_raw <- extract_variables(M, pes, pea, pea_allowed,
                                 n_trials_final, n_subjects_final, n_pe_mean, n_con_mean)

# Long format: one row per universe x outcome ("pes" / "pea"), one column per result
results_long <- results_raw %>%
  unnest(c(pea_allowed, n_trials_final, n_subjects_final, n_pe_mean, n_con_mean)) %>%  # single values, also stored as lists
  pivot_longer(c(pes, pea), names_to = "outcome", values_to = "res") %>%
  unnest_wider(res) %>%
  filter(outcome == "pes" | pea_allowed)   # PEA only where preregistered -> 2560 PES + 1280 PEA rows

# Sanity check: universes that crashed or produced no estimate
n_errors <- sum(!is.na(unlist(multiverse::expand(M)$.errors)))
message(n_errors, " universes with errors")
print(results_long %>% group_by(outcome) %>% summarise(n_universes = n(), n_no_d = sum(is.na(d_value))))

saveRDS(results_long, "output/results_long.rds")    # complete, incl. dz per dataset (study_data)
write_csv(results_long %>% select(-study_data, -starts_with(".")), "output/backup_results.csv")

# ==============================================================================
# Summaries and plots per outcome (PES, PEA)
# ==============================================================================
# Preliminary plots (final design to follow); the same functions are used for both outcomes,
# file names and plot titles contain the outcome
for (o in c("pes", "pea")) {
  res_o <- results_long %>% filter(outcome == o)
  cat("\n==================", toupper(o), "==================\n")
  
  # Main SCP (overall dz per universe)
  p_main <- generate_sca_plot_main(res_o) + plot_annotation(title = toupper(o))
  ggsave(paste0("output/SCA_Main_Plot_", o, ".png"), p_main, width = 12, height = 9, dpi = 300)
  
  # Mean, median and range of dz (overall and for important nodes)
  effect_size_extraction(res_o)
  
  # Exploratory: task moderator analysis (QM test, EMMs)
  p_task <- generate_task_plot(res_o) + plot_annotation(title = toupper(o))
  ggsave(paste0("output/Task_EMM_Boxplot_", o, ".png"), p_task, width = 8, height = 6, dpi = 300)
  
  p_expl <- generate_sca_plot(res_o) + plot_annotation(title = toupper(o))
  ggsave(paste0("output/SCA_Exploratory_Plot_", o, ".png"), p_expl, width = 12, height = 9, dpi = 300)
}

# ==============================================================================
# Package versions (for the paper)
# ==============================================================================
writeLines(capture.output(sessionInfo()), "output/sessionInfo.txt")
