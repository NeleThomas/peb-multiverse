# ==============================================================================
# Sample description
# Weighted mean age, age range and percentage female (one row per sample)
# ==============================================================================

db_filepath <- "data/acdc.db"   # location of the database
conn <- connect_to_db(db_filepath)   # establish a connection

argument_list <- list()
argument_list <- add_argument(
  list = argument_list,
  conn = conn,
  variable = "publication_id",
  operator = "greater",
  value = 0
)

# 1. Query: demographics are stored once per dataset in dataset_table (no trial data needed)
sample_data <- query_db(
  conn = conn,
  arguments = argument_list,
  target_vars = c("dataset_id", "study_id", "n_participants", "mean_age", "percentage_female"),
  target_table = "dataset_table",
  argument_relation = "and"
)

# 2. Calculations

# One row per sample: datasets of the same study with identical demographics are the
# same participants (several tasks/sessions) -> count them only once
samples <- sample_data %>%
  mutate(percentage_female = ifelse(percentage_female > 1,      # some datasets report percent
                                    percentage_female / 100,     # instead of a proportion
                                    percentage_female)) %>%
  group_by(study_id, mean_age, percentage_female) %>%
  summarise(n_participants = max(n_participants), .groups = "drop")

calc_n_total     <- sum(samples$n_participants)
calc_mean_age    <- weighted.mean(samples$mean_age, samples$n_participants, na.rm = TRUE)
calc_range_age   <- range(samples$mean_age, na.rm = TRUE)
calc_perc_female <- weighted.mean(samples$percentage_female, samples$n_participants, na.rm = TRUE)

# 3. Console output

cat("\n======================================================\n")
cat("                  SAMPLE DESCRIPTION                    \n")
cat("======================================================\n")
cat("Datasets / Studies:      ", nrow(sample_data), "/", n_distinct(sample_data$study_id), "\n")
cat("Participants (total):    ", calc_n_total, "\n")
cat("Weighted Mean Age:       ", round(calc_mean_age, 2), " years\n")
cat("Age Range (Min - Max):   ", calc_range_age[1], "-", calc_range_age[2], " years\n")
cat("Percentage Female:       ", round(calc_perc_female * 100, 2), " %\n")
cat("======================================================\n\n")