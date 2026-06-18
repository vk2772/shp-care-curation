#!/usr/bin/env Rscript
# End-to-end curation pipeline: raw extracts -> validated, sequence-ready data.
#
#   Rscript run_pipeline.R            # simulate + curate with defaults
#   Rscript run_pipeline.R 3000 7     # n_patients, seed
#
# Stages are gated: a hard validation failure stops the run and reports why,
# so a broken upstream feed never silently produces a corrupt curated dataset.

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})

root <- tryCatch(dirname(normalizePath(sub("--file=", "",
  grep("--file=", commandArgs(FALSE), value = TRUE)))), error = function(e) ".")
if (length(root) == 0 || is.na(root)) root <- "."
for (f in c("simulate_shp_data", "validate", "clean", "episodes", "sequences"))
  source(file.path(root, "R", paste0(f, ".R")))

args <- commandArgs(trailingOnly = TRUE)
n_patients <- if (length(args) >= 1) as.integer(args[1]) else 1500L
seed       <- if (length(args) >= 2) as.integer(args[2]) else 42L

log_step <- function(...) cat(sprintf("[%s] %s\n", format(Sys.time(), "%H:%M:%S"),
                                       sprintf(...)))

# --- 1. simulate ------------------------------------------------------------
log_step("Simulating %d patients (seed %d)", n_patients, seed)
simulate_shp_data(n_patients = n_patients, seed = seed,
                  out_dir = file.path(root, "data", "raw"))

raw <- list(
  patients         = read_csv(file.path(root, "data/raw/patients.csv"), show_col_types = FALSE),
  episodes         = read_csv(file.path(root, "data/raw/episodes.csv"), show_col_types = FALSE),
  assessments      = read_csv(file.path(root, "data/raw/assessments.csv"), show_col_types = FALSE),
  hospitalizations = read_csv(file.path(root, "data/raw/hospitalizations.csv"), show_col_types = FALSE),
  deaths           = read_csv(file.path(root, "data/raw/deaths.csv"), show_col_types = FALSE)
)

# --- 2. clean ---------------------------------------------------------------
log_step("Cleaning %d raw episode rows across %d source tables",
         nrow(raw$episodes), length(raw))
patients <- clean_patients(raw$patients)
episodes <- clean_episodes(raw$episodes)
assess   <- clean_assessments(raw$assessments)
hosp     <- clean_spans(raw$hospitalizations, "INPATIENT")
deaths   <- clean_deaths(raw$deaths)

# --- 3. validate ------------------------------------------------------------
patient_checks <- list(
  check("patient_id non-missing",  \(d) !is.na(d$patient_id)),
  check("patient_id unique",       \(d) !duplicated(d$patient_id)),
  check("sex in {M,F}",            \(d) d$sex %in% c("M", "F"), severity = "soft"),
  check("birth before 2010",       \(d) is.na(d$birth_date) | d$birth_date < as.Date("2010-01-01"))
)
episode_checks <- list(
  check("care_type valid",         \(d) d$care_type %in% c("HH", "HOSPICE")),
  check("discharge >= admit",      \(d) d$discharge_date >= d$admit_date),
  check("admit not in future",     \(d) d$admit_date <= Sys.Date())
)

rep_pat <- validate(patients, patient_checks, "patients")
rep_ep  <- validate(episodes, episode_checks, "episodes")
report  <- bind_rows(rep_pat, rep_ep)
print(report, n = Inf)
enforce(report, stage = "post-clean")

# --- 4. build sequences -----------------------------------------------------
log_step("Mapping episodes onto a 24-month care-state grid")
grid <- build_state_grid(episodes, hosp, deaths, horizon = 24L)
seqs <- build_sequences(grid, patients)

grid_checks <- list(
  check("state in alphabet", \(d) as.character(d$state) %in% STATE_LEVELS),
  check("month index 1..24", \(d) d$m >= 1 & d$m <= 24)
)
enforce(validate(grid, grid_checks, "state_grid"), stage = "post-grid")

# --- 5. write ---------------------------------------------------------------
write_curated(seqs, out_dir = file.path(root, "data", "curated"))

state_mix <- grid |> count(state) |> mutate(pct = round(100 * n / sum(n), 1))
log_step("Done. %d patients, %d patient-months curated.",
         nrow(seqs$sts), nrow(grid))
cat("\nState distribution (patient-months):\n")
print(state_mix)
cat(sprintf("\nDied: %d  |  Ever hospice: %d  |  Ever acute: %d\n",
            sum(seqs$covariates$died),
            sum(seqs$covariates$ever_hospice),
            sum(seqs$covariates$ever_acute)))
cat("\nCurated outputs written to data/curated/\n")
