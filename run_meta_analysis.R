# ==============================================================================
# Custom function: run_meta_analysis
# Calculates overall Cohen's dz and task-specific EMMs for one universe
#
# Helper fit_rma3(): three-level random-effects model (datasets nested in studies).
# If the default optimizer does not converge (typically when a variance
# component is close to 0), the model is refitted once with optim().
# Returns NULL if both attempts fail.
# ==============================================================================
fit_rma3 <- function(data, mods = ~ 1) {   # ~ 1 = intercept only (overall effect)
  fit <- function(ctrl) tryCatch(
    rma.mv(yi = yi_dz, V = vi_dz, mods = mods, random = ~ 1 | study_id / dataset_id,
           data = data, method = "REML", control = ctrl),
    error = function(e) NULL)
  model <- fit(list())
  if (is.null(model)) model <- fit(list(optimizer = "optim"))
  model
}

run_meta_analysis <- function(df_clean, dv) {   # dv = "target_rt" (PES) or "accuracy" (PEA)
  
  # 1. Subject level: mean of dv for PE and control trials
  subj_data_temp <- df_clean %>%
    group_by(study_id, dataset_id, task_name, unique_subject, Trial_Status) %>%
    summarise(m = mean(.data[[dv]], na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = Trial_Status, values_from = m)
  
  # Condition columns that a branch did not produce (or a strict filter removed) -> NA
  for (col in c("post_error", "control", "control_pre", "control_post")) {
    if (!col %in% names(subj_data_temp)) subj_data_temp[[col]] <- NA_real_
  }
  
  # Extended: control = equally weighted mean of E-n and E+n;
  # if only one side is available, that side is used (rowMeans with na.rm = TRUE)
  # Difference score: PE - control
  subj_data <- subj_data_temp %>%
    mutate(control = coalesce(control, rowMeans(cbind(control_pre, control_post), na.rm = TRUE))) %>%
    filter(!is.na(post_error) & !is.na(control)) %>%
    mutate(diff = post_error - control)
  
  # 2. Dataset level: Cohen's dz per dataset
  study_data <- subj_data %>%
    group_by(study_id, dataset_id, task_name) %>%
    summarise(
      n_subj = n(),
      mean_diff = mean(diff, na.rm = TRUE),
      sd_diff = sd(diff, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    # dz needs at least 2 subjects and a variance > 0
    filter(n_subj >= 2, sd_diff > 0) %>% 
    mutate(
      yi_dz = mean_diff / sd_diff,
      vi_dz = (1 / n_subj) + ((yi_dz^2) / (2 * n_subj))   # sampling variance of dz
    )
  
  # 3. Primary analysis: overall meta-analysis (three-level random-effects model)
  #    defaults if the model cannot be fitted
  d_value <- NA; ci_low <- NA; ci_high <- NA
  sigma2_study <- NA; sigma2_dataset <- NA; pi_low <- NA; pi_high <- NA
  
  if (nrow(study_data) > 1) {
    meta_overall <- fit_rma3(study_data)
    
    if (!is.null(meta_overall)) {
      pred           <- predict(meta_overall)     # prediction interval = expected range for a NEW dataset
      d_value        <- as.numeric(meta_overall$b)
      ci_low         <- meta_overall$ci.lb
      ci_high        <- meta_overall$ci.ub
      sigma2_study   <- meta_overall$sigma2[1]    # heterogeneity between studies
      sigma2_dataset <- meta_overall$sigma2[2]    # heterogeneity between datasets within studies
      pi_low         <- as.numeric(pred$pi.lb)
      pi_high        <- as.numeric(pred$pi.ub)
    }
  }
  
  # 3b. Spread of dz across datasets within this universe (descriptive)
  k_datasets <- nrow(study_data)
  dz_min     <- if (k_datasets > 0) min(study_data$yi_dz) else NA
  dz_max     <- if (k_datasets > 0) max(study_data$yi_dz) else NA
  dz_median  <- median(study_data$yi_dz)   # NA if k = 0
  dz_sd      <- sd(study_data$yi_dz)       # NA if k < 2
  
  
  # 4. Exploratory analysis: moderator analysis by task type
  #    only the three preregistered task types ("other" / "negative priming" excluded)
  task_data <- study_data %>% filter(task_name %in% c("flanker", "simon", "stroop"))
  
  # Defaults if the model cannot be fitted (e.g., only one task type left)
  na_out    <- c(est = NA, lb = NA, ub = NA)
  emm       <- list(flanker = na_out, simon = na_out, stroop = na_out)
  qm_pvalue <- NA
  
  if (length(unique(task_data$task_name)) > 1) {
    
    # (a) Moderator test: model WITH intercept -> QM tests H0 "all task types equal"
    mod_int <- fit_rma3(task_data, mods = ~ task_name)
    if (!is.null(mod_int)) qm_pvalue <- mod_int$QMp
    
    # (b) EMMs + 95% CI: model WITHOUT intercept -> coefficients = task means
    mod_emm <- fit_rma3(task_data, mods = ~ task_name - 1)
    if (!is.null(mod_emm)) {
      for (t in names(emm)) {
        i <- which(rownames(mod_emm$b) == paste0("task_name", t))
        if (length(i) == 1) emm[[t]] <- c(est = as.numeric(mod_emm$b[i]),
                                          lb  = mod_emm$ci.lb[i],
                                          ub  = mod_emm$ci.ub[i])
      }
    }
  }
  
  # 5. Return values 
  return(list(
    d_value        = d_value,
    ci_low         = ci_low,
    ci_high        = ci_high,
    emm_flanker    = emm$flanker[["est"]], emm_flanker_lb = emm$flanker[["lb"]], emm_flanker_ub = emm$flanker[["ub"]],
    emm_simon      = emm$simon[["est"]],   emm_simon_lb   = emm$simon[["lb"]],   emm_simon_ub   = emm$simon[["ub"]],
    emm_stroop     = emm$stroop[["est"]],  emm_stroop_lb  = emm$stroop[["lb"]],  emm_stroop_ub  = emm$stroop[["ub"]],
    qm_pvalue      = qm_pvalue,
    sigma2_study   = sigma2_study,   sigma2_dataset = sigma2_dataset,
    pi_low         = pi_low,         pi_high        = pi_high,
    k_datasets     = k_datasets,
    dz_min         = dz_min,         dz_max         = dz_max,
    dz_median      = dz_median,      dz_sd          = dz_sd,
    study_data     = study_data      # dz per dataset (for later analyses)
  ))
}