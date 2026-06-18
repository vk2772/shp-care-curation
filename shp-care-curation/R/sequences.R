# Final transform: reshape the long state grid into the wide, one-row-per-patient
# sequence format that TraMineR's seqdef() expects, and attach the patient-level
# covariates a downstream model would condition on.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(lubridate)
})

build_sequences <- function(grid, patients) {
  sts <- grid |>
    mutate(col = sprintf("m%02d", m)) |>
    select(patient_id, col, state) |>
    pivot_wider(names_from = col, values_from = state) |>
    arrange(patient_id)

  anchor_age <- grid |>
    distinct(patient_id) |>
    left_join(patients, by = "patient_id")

  covariates <- sts |>
    select(patient_id) |>
    left_join(patients, by = "patient_id") |>
    mutate(
      ever_hospice  = patient_id %in% filter(grid, state == "HOSPICE")$patient_id,
      ever_acute    = patient_id %in% filter(grid, state == "INPATIENT")$patient_id,
      died          = patient_id %in% filter(grid, state == "DECEASED")$patient_id,
      n_months_obs  = grid |>
        count(patient_id) |>
        right_join(tibble(patient_id = sts$patient_id), by = "patient_id") |>
        pull(n)
    )

  list(sts = sts, covariates = covariates, long = grid)
}

write_curated <- function(seqs, out_dir = "data/curated") {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(seqs$sts,        file.path(out_dir, "sequences_sts.csv"))
  readr::write_csv(seqs$long,       file.path(out_dir, "state_grid_long.csv"))
  readr::write_csv(seqs$covariates, file.path(out_dir, "patient_covariates.csv"))
  invisible(seqs)
}
