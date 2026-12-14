# ==============================================================================
# Custom function: match_trials_hajcak
# Hajcak matching (adapted to PEB_mainscript.R)
#
# Post-error = E+1
# Control    = C+1, where C is chosen so that RT(C) is as close as possible to RT(E)
# Assignment: globally optimal (LSAP, clue::solve_LSAP), squared distance,
#             without replacement, within each subject
#
# Expects (from Blocks 1-3 of the main script):
#   unique_subject, session, block, trial, accuracy (0/1/NA), rt or target_rt,
#   rt_eligible, subj_eligible, elig_e1, elig_classic
# Returns: data with column Trial_Status ("post_error" / "control" / NA)
# ==============================================================================
match_trials_hajcak <- function(data, rt_var = "target_rt") {   # Node 2: log -> matching on log RT

  # 0. Preparation
  #    row_id: running number -> "next trial" = row_id + 1
  data <- data %>%
    arrange(unique_subject, session, block, trial) %>%
    mutate(
      row_id   = row_number(),
      match_rt = .data[[rt_var]]
    )

  # 1. Error trials E: valid, and E+1 (same block) is a valid post-error trial
  #    that is eligible under Node 6
  error_trials <- data %>%
    group_by(unique_subject, session, block) %>%
    mutate(next_is_pe = dplyr::lead(coalesce(elig_e1, FALSE) & ok, 1, default = FALSE)) %>%
    ungroup() %>%
    filter(accuracy == 0, ok, !is.na(match_rt), next_is_pe) %>%
    transmute(unique_subject, error_row = row_id, error_rt = match_rt)

  # 2. Candidates C: correct, valid, and C+1 (same block) is a valid control trial
  #    that is eligible under Node 6
  control_candidates <- data %>%
    group_by(unique_subject, session, block) %>%
    mutate(next_is_control = dplyr::lead(coalesce(elig_classic, FALSE) & ok, 1, default = FALSE)) %>%
    ungroup() %>%
    filter(accuracy == 1, ok, !is.na(match_rt), next_is_control) %>%
    transmute(unique_subject, cand_row = row_id, cand_rt = match_rt)

  # 3. Matching within each subject (LSAP on squared distance)
  #    solve_LSAP requires nrow <= ncol. If there are fewer candidates than errors,
  #    the matrix is transposed: then every candidate gets one error
  err_split  <- split(error_trials, error_trials$unique_subject)
  cand_split <- split(control_candidates, control_candidates$unique_subject)

  matches <- purrr::map_dfr(names(err_split), function(s) {
    e  <- err_split[[s]]
    cc <- cand_split[[s]]
    if (is.null(cc) || nrow(cc) == 0L) return(NULL)

    cost <- outer(e$error_rt, cc$cand_rt, FUN = function(x, y) (x - y)^2)

    if (nrow(e) <= nrow(cc)) {
      a <- as.integer(clue::solve_LSAP(cost))
      tibble(error_row = e$error_row,
             cand_row  = cc$cand_row[a],
             distance  = cost[cbind(seq_along(a), a)])
    } else {
      a <- as.integer(clue::solve_LSAP(t(cost)))
      tibble(error_row = e$error_row[a],
             cand_row  = cc$cand_row,
             distance  = cost[cbind(a, seq_along(a))])
    }
  })

  # 4. Set Trial_Status: E+1 = post_error, C+1 = control
  #    (E+1 and C+1 are always in the same block, see lead() above)
  pe_rows  <- if (nrow(matches) > 0L) matches$error_row + 1L else integer(0)
  con_rows <- if (nrow(matches) > 0L) matches$cand_row  + 1L else integer(0)

  data %>%
    mutate(Trial_Status = case_when(
      row_id %in% pe_rows  ~ "post_error",
      row_id %in% con_rows ~ "control",
      TRUE                 ~ NA_character_
    )) %>%
    select(-row_id, -match_rt)
}
