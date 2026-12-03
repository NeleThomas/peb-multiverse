# ==============================================================================
# Custom Function: match_trials_hajcak
# Hajcak-Matching (angepasst an PEB_mainscript.R)
#
# Post-Error  = E+1
# Kontrolle   = C+1, wobei C so gewählt wird, dass RT(C) möglichst nah an RT(E) liegt.
# Zuordnung: global optimal (LSAP, clue::solve_LSAP), quadrierte Distanz,
#            ohne Zurücklegen, innerhalb jeder Person.
#
# Erwartet (aus Block 1–3 des Hauptskripts):
#   unique_subject, block, trial, accuracy (0/1/NA), rt bzw. target_rt,
#   rt_eligible, subj_eligible, elig_e1, elig_classic
# Gibt zurück: data mit Spalte Trial_Status ("post_error" / "control" / NA)
# ==============================================================================
match_trials_hajcak <- function(data, rt_var = "target_rt") {   # Node 2: log -> Matching auf log-RT

  # ---------------------------------------------------------------
  # 0. Vorbereitung
  #    row_id: fortlaufende Nummer -> "Trial danach" = row_id + 1
  #    ok:     Trial ist gültig (RT- und Personen-Ausschlüsse, keine Non-Response)
  # ---------------------------------------------------------------
  data <- data %>%
    arrange(unique_subject, block, trial) %>%
    mutate(
      row_id   = row_number(),
      match_rt = .data[[rt_var]],
      ok       = coalesce(rt_eligible & subj_eligible & !is.na(accuracy), FALSE)
    )

  # ---------------------------------------------------------------
  # 1. Fehler-Trials E: gültig, und E+1 (im selben Block) ist ein
  #    gültiger, nach Node 6 zulässiger Post-Error-Trial
  # ---------------------------------------------------------------
  error_trials <- data %>%
    group_by(unique_subject, block) %>%
    mutate(next_is_pe = lead(coalesce(elig_e1, FALSE) & ok, 1, default = FALSE)) %>%
    ungroup() %>%
    filter(accuracy == 0, ok, !is.na(match_rt), next_is_pe) %>%
    transmute(unique_subject, error_row = row_id, error_rt = match_rt)

  # ---------------------------------------------------------------
  # 2. Kandidaten C: korrekt, gültig, und C+1 (im selben Block) ist ein
  #    gültiger, nach Node 6 zulässiger Kontroll-Trial
  # ---------------------------------------------------------------
  control_candidates <- data %>%
    group_by(unique_subject, block) %>%
    mutate(next_is_control = lead(coalesce(elig_classic, FALSE) & ok, 1, default = FALSE)) %>%
    ungroup() %>%
    filter(accuracy == 1, ok, !is.na(match_rt), next_is_control) %>%
    transmute(unique_subject, cand_row = row_id, cand_rt = match_rt)

  # ---------------------------------------------------------------
  # 3. Matching innerhalb jeder Person (LSAP auf quadrierter Distanz)
  #    solve_LSAP verlangt nrow <= ncol. Gibt es weniger Kandidaten als
  #    Fehler, wird transponiert: dann bekommt jeder Kandidat einen Fehler.
  # ---------------------------------------------------------------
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

  # ---------------------------------------------------------------
  # 4. Trial_Status setzen: E+1 = post_error, C+1 = control
  #    (E+1 und C+1 liegen garantiert im selben Block, siehe lead() oben)
  # ---------------------------------------------------------------
  pe_rows  <- if (nrow(matches) > 0L) matches$error_row + 1L else integer(0)
  con_rows <- if (nrow(matches) > 0L) matches$cand_row  + 1L else integer(0)

  data %>%
    mutate(Trial_Status = case_when(
      row_id %in% pe_rows  ~ "post_error",
      row_id %in% con_rows ~ "control",
      TRUE                 ~ NA_character_
    )) %>%
    select(-row_id, -match_rt, -ok)
}
