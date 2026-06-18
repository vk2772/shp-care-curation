# Turn cleaned, table-shaped records into a per-patient monthly care-state grid.
#
# The grid is the bridge between curation and sequence analysis: every patient
# becomes a row, every month an aligned column, every cell a single care state.
# Episodes overlap in practice (an HH patient is hospitalised mid-episode), so
# we resolve collisions by clinical priority and use data.table interval joins,
# which map thousands of spells onto a month grid far faster than row-wise logic.

suppressPackageStartupMessages({
  library(data.table)
  library(dplyr)
  library(lubridate)
})

STATE_LEVELS <- c("DECEASED", "INPATIENT", "HOSPICE", "HH", "COMMUNITY")
.priority <- setNames(seq_along(STATE_LEVELS), STATE_LEVELS)  # lower = wins

# Stack every source into one long spell table: patient, state, [start, end].
build_spells <- function(episodes, hospitalizations, deaths, horizon_end) {
  hh_hosp <- episodes |>
    transmute(patient_id, state = care_type,
              start = admit_date, end = discharge_date)
  acute <- hospitalizations |>
    transmute(patient_id, state = "INPATIENT",
              start = admit_date, end = discharge_date)
  # Death is absorbing: hold DECEASED from the death date to the horizon end.
  terminal <- deaths |>
    transmute(patient_id, state = "DECEASED",
              start = death_date, end = horizon_end)

  bind_rows(hh_hosp, acute, terminal) |>
    filter(end >= start) |>
    as.data.table()
}

# Resolve spells into a tidy (patient_id, m, state) grid over `horizon` months.
build_state_grid <- function(episodes, hospitalizations, deaths, horizon = 24L) {
  anchors <- episodes |>
    group_by(patient_id) |>
    summarise(t0 = floor_date(min(admit_date), "month"), .groups = "drop")
  horizon_end <- max(anchors$t0) %m+% months(horizon)

  spells <- build_spells(episodes, hospitalizations, deaths, horizon_end)

  # One row per patient-month with that month's [start, end] interval.
  grid <- as.data.table(anchors)[
    , .(m = seq_len(horizon)), by = .(patient_id, t0)
  ][
    , `:=`(mstart = t0 %m+% months(m - 1L),
           mend   = (t0 %m+% months(m)) - 1L)
  ]

  setkey(spells, patient_id, start, end)
  ov <- foverlaps(
    grid, spells,
    by.x = c("patient_id", "mstart", "mend"),
    by.y = c("patient_id", "start", "end"),
    type = "any", mult = "all", nomatch = NA
  )

  # Per patient-month, keep the highest-priority overlapping state.
  ov[, rank := .priority[state]]
  resolved <- ov[
    order(patient_id, m, rank),
    .(state = state[1L]), by = .(patient_id, m)
  ]

  # Observation window per patient: last month with any real event.
  last_event <- spells[, .(last_end = max(end)), by = patient_id]
  resolved <- merge(resolved, anchors, by = "patient_id")
  resolved <- merge(resolved, last_event, by = "patient_id", all.x = TRUE)
  resolved[, last_m := pmin(
    horizon,
    as.integer(interval(t0, floor_date(last_end, "month")) %/% months(1)) + 1L
  )]

  # Gaps inside the window are COMMUNITY; trailing months are right-censored.
  resolved[is.na(state) & m <= last_m, state := "COMMUNITY"]
  resolved <- resolved[!is.na(state)]

  resolved[, .(patient_id, m, state = factor(state, levels = STATE_LEVELS))] |>
    as_tibble() |>
    arrange(patient_id, m)
}
