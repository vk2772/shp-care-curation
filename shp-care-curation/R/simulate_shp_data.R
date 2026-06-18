# Simulate raw, "pre-curation" SHP-style home health & hospice records.
#
# SHP datasets arrive as several loosely-linked extracts (patients, episodes,
# assessments, acute transfers) that have drifted apart over years of feeds:
# patient IDs are formatted differently per source, dates come in whatever the
# originating EHR exported, sentinels stand in for missing values, and episodes
# overlap or contradict each other. This generator reproduces those defects on
# purpose so the curation pipeline has something real to fix.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(readr)
})

# Inject defects at a fixed rate so the curated output is deterministic.
.corrupt <- function(x, p, replacement) {
  i <- which(runif(length(x)) < p)
  x[i] <- if (is.function(replacement)) replacement(length(i)) else replacement
  x
}

# Re-express a Date in one of several source formats, mirroring multi-EHR feeds.
.scatter_dates <- function(d) {
  fmt <- sample(c("ymd", "mdy", "dmy", "excel"), length(d), replace = TRUE,
                prob = c(0.45, 0.30, 0.10, 0.15))
  out <- character(length(d))
  out[fmt == "ymd"]   <- format(d[fmt == "ymd"],   "%Y-%m-%d")
  out[fmt == "mdy"]   <- format(d[fmt == "mdy"],   "%m/%d/%Y")
  out[fmt == "dmy"]   <- format(d[fmt == "dmy"],   "%d-%b-%Y")
  out[fmt == "excel"] <- as.character(as.integer(d[fmt == "excel"] - as.Date("1899-12-30")))
  out[is.na(d)] <- NA_character_
  out
}

simulate_shp_data <- function(n_patients = 1500, seed = 42, out_dir = "data/raw") {
  set.seed(seed)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  pid <- seq_len(n_patients)
  enroll <- as.Date("2021-01-01") + sample(0:540, n_patients, replace = TRUE)

  # ---- patients -----------------------------------------------------------
  patients <- tibble(
    patient_id = sprintf("%05d", pid),                       # canonical width
    sex = sample(c("M", "F", "Male", "Female", "1", "2"), n_patients,
                 replace = TRUE, prob = c(.3, .3, .15, .15, .05, .05)),
    birth_date = .scatter_dates(enroll - sample(60:95, n_patients, TRUE) * 365),
    payer = sample(c("MCR", "MCD", "Medicare", "COM", "MA", "Unknown", ""),
                   n_patients, replace = TRUE,
                   prob = c(.4, .12, .1, .15, .13, .06, .04)),
    region = sample(c("Northeast", "South", "Midwest", "West"), n_patients, TRUE)
  ) |>
    mutate(
      sex = .corrupt(sex, 0.02, ""),                         # stray blanks
      birth_date = .corrupt(birth_date, 0.01, NA_character_)
    )

  # A handful of duplicated patient rows, as happens after a bad re-feed.
  patients <- bind_rows(patients, slice_sample(patients, n = round(n_patients * 0.02)))

  # ---- service episodes (home health + hospice) ---------------------------
  # Each patient gets 1-4 episodes; some hospice patients transition from HH.
  ep <- map_dfr(pid, function(i) {
    k <- sample(1:4, 1, prob = c(.35, .35, .2, .1))
    start <- enroll[i] + cumsum(sample(0:40, k, replace = TRUE))
    los <- sample(c(15, 30, 45, 60, 60, 90), k, replace = TRUE)
    care <- sample(c("HH", "HH", "HH", "HOSPICE"), k, replace = TRUE)
    tibble(
      episode_id = paste0("E", i, "-", seq_len(k)),
      patient_id = i,
      care_type = care,
      admit_date = start,
      discharge_date = start + los
    )
  })

  ep <- ep |>
    mutate(
      # Source tables disagree on ID format: this feed zero-strips and prefixes.
      patient_id = paste0("P-", patient_id),
      care_type = .corrupt(care_type, 0.03,
                           function(n) sample(c("hh", "Hospice", "H H"), n, TRUE)),
      admit_date = .scatter_dates(admit_date),
      discharge_date = .scatter_dates(discharge_date),
      # Open episodes (still active) and a few impossible discharge<admit rows.
      discharge_date = .corrupt(discharge_date, 0.06, NA_character_)
    )
  flip <- sample(nrow(ep), round(nrow(ep) * 0.01))
  ep[flip, c("admit_date", "discharge_date")] <- ep[flip, c("discharge_date", "admit_date")]

  # ---- OASIS-style assessments -------------------------------------------
  assess <- ep |>
    transmute(
      patient_id = str_remove(patient_id, "^P-"),
      episode_id,
      assessment_type = if_else(care_type == "HOSPICE", "RECERT", "SOC"),
      assessment_date = admit_date,
      functional_score = sample(c(0:28, 999, -1), n(), replace = TRUE,
                                prob = c(rep(1, 29), 6, 2))
    ) |>
    mutate(functional_score = .corrupt(as.character(functional_score), 0.03, ""))

  # ---- acute transfers (hospitalizations) ---------------------------------
  hosp_pid <- sample(pid, round(n_patients * 0.35))
  hosp <- tibble(
    patient_id = sprintf("%d", hosp_pid),                    # no leading zeros here
    admit_date = enroll[hosp_pid] + sample(20:200, length(hosp_pid), TRUE),
    discharge_date = NA
  ) |>
    mutate(
      discharge_date = admit_date + sample(2:14, n(), TRUE),
      admit_date = .scatter_dates(admit_date),
      discharge_date = .scatter_dates(discharge_date)
    )

  # ---- deaths -------------------------------------------------------------
  dead_pid <- sample(pid, round(n_patients * 0.18))
  deaths <- tibble(
    patient_id = sprintf(" %05d ", dead_pid),                # whitespace noise
    death_date = .scatter_dates(enroll[dead_pid] + sample(60:400, length(dead_pid), TRUE))
  )

  write_csv(patients, file.path(out_dir, "patients.csv"))
  write_csv(ep,       file.path(out_dir, "episodes.csv"))
  write_csv(assess,   file.path(out_dir, "assessments.csv"))
  write_csv(hosp,     file.path(out_dir, "hospitalizations.csv"))
  write_csv(deaths,   file.path(out_dir, "deaths.csv"))

  invisible(list(patients = patients, episodes = ep, assessments = assess,
                 hospitalizations = hosp, deaths = deaths))
}
