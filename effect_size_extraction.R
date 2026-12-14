# ==============================================================================
# Custom function: effect_size_extraction
# Prints mean, median and range of dz (overall and for important nodes)
# ==============================================================================

effect_size_extraction <- function(final_results_clean) {
  
# 1. Global effect sizes (mean, median, range)
global_stats <- final_results_clean %>%
  filter(!is.na(d_value)) %>%   # exclude failed universes
  summarise(
    mean_d = mean(d_value),
    median_d = median(d_value),
    min_d = min(d_value),
    max_d = max(d_value)
  )

cat("--- global effect sizes (Cohen's dz) ---\n")
cat("mean d: ", round(global_stats$mean_d, 2), "\n")
cat("median d:     ", round(global_stats$median_d, 2), "\n")
cat("range:        [", round(global_stats$min_d, 2), ", ", round(global_stats$max_d, 2), "]\n\n")


# 2. Effect sizes per trial definition (Node 7)
cat("--- effect sizes per trial definition (Node 7) ---\n")
trial_def_stats <- final_results_clean %>%
  filter(!is.na(d_value)) %>%
  group_by(node7_trial_def) %>% 
  summarise(
    mean_d = mean(d_value),
    median_d = median(d_value),
    n_universes = n(),
    .groups = "drop"
  )
print(trial_def_stats)
cat("\n")


# 3. Effect sizes per absolute trial boundary (Node 1)
cat("--- effect sizes per absolute trial boundary (Node 1) ---\n")
bounds_stats <- final_results_clean %>%
  filter(!is.na(d_value)) %>%
  group_by(node1_trial_bounds) %>% 
  summarise(
    mean_d = mean(d_value),
    median_d = median(d_value),
    n_universes = n(),
    .groups = "drop"
  )
print(bounds_stats)

# 4. Effect sizes per minimum number of PE trials (Node 8)
cat("--- effect sizes per minimum trial count (Node 8) ---\n")
bounds_stats <- final_results_clean %>%
  filter(!is.na(d_value)) %>%
  group_by(node8_min_pe_trials) %>% 
  summarise(
    mean_d = mean(d_value),
    median_d = median(d_value),
    n_universes = n(),
    .groups = "drop"
  )
print(bounds_stats)

# 5. Effect sizes of the robust approach per minimum number of PE trials (Node 8)
cat("\n--- effect sizes: robust approach x minimum trial count ---\n")
robust_interaction_stats <- final_results_clean %>%
  filter(!is.na(d_value)) %>%
  filter(node7_trial_def == "robust_e1") %>%   # robust approach only
  group_by(node8_min_pe_trials) %>% 
  summarise(
    mean_d = mean(d_value),
    median_d = median(d_value),
    max_d = max(d_value),   # highest dz of this combination
    n_universes = n(),
    .groups = "drop"
  )
print(robust_interaction_stats)
}