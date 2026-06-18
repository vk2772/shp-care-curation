# Per-table cleaning. Each function takes a raw tibble and returns a typed,
# canonicalised one. Functions are pure (no global state) so they are easy to
# unit-test and re-run.

suppressPackageStartupMessages({
  library(dplyr)
  library(stringr)
  library(lubridate)
})

# Patient IDs drift across feeds ("P-00001", " 00001 ", "1"). Collapse every
# variant to a single zero-padded key so joins are exact.
canonical_id <- function(x) {
  digits <- str_remove_all(as.character(x), "\\D")
  id <- suppressWarnings(as.integer(digits))
  out <- ifelse(is.na(id) | digits == "", NA_character_, sprintf("%05d", id))
  out
}

# Parse dates arriving as ymd / mdy / dmy text or Excel serial integers.
# lubridate's parse_date_time picks ONE format for the whole vector, which
# silently mangles mixed feeds, so we route each value by its own shape.
parse_mixed_date <- function(x) {
  x <- str_trim(as.character(x))
  out <- as_date(rep(NA, length(x)))
  pick <- function(mask, order) {
    if (any(mask)) out[mask] <<- as_date(parse_date_time(x[mask], order, quiet = TRUE))
  }
  serial <- str_detect(x, "^[0-9]+$") & !is.na(x)
  out[serial] <- as_date(as.integer(x[serial]), origin = "1899-12-30")

  ymd_m <- !serial & str_detect(x, "^[0-9]{4}-[0-9]{1,2}-[0-9]{1,2}$")
  mdy_m <- !serial & str_detect(x, "^[0-9]{1,2}/[0-9]{1,2}/[0-9]{4}$")
  dmy_m <- !serial & str_detect(x, "^[0-9]{1,2}-[A-Za-z]{3}-[0-9]{4}$")
  pick(ymd_m & !is.na(x), "ymd")
  pick(mdy_m & !is.na(x), "mdy")
  pick(dmy_m & !is.na(x), "dmy")
  out
}

.recode <- function(x, map) unname(map[str_to_lower(str_trim(x))])

clean_patients <- function(raw) {
  sex_map   <- c(m = "M", male = "M", "1" = "M",
                 f = "F", female = "F", "2" = "F")
  payer_map <- c(mcr = "Medicare", medicare = "Medicare", mcd = "Medicaid",
                 ma = "MedicareAdvantage", com = "Commercial")
  raw |>
    transmute(
      patient_id = canonical_id(patient_id),
      sex        = .recode(sex, sex_map),
      birth_date = parse_mixed_date(birth_date),
      payer      = .recode(payer, payer_map),   # Unknown / "" fall through to NA
      region     = str_to_title(str_trim(region))
    ) |>
    filter(!is.na(patient_id)) |>
    distinct(patient_id, .keep_all = TRUE)       # drop re-feed duplicates
}

clean_episodes <- function(raw, max_date = Sys.Date()) {
  raw |>
    transmute(
      episode_id = str_trim(episode_id),
      patient_id = canonical_id(patient_id),
      care_type  = recode(str_remove_all(str_to_upper(care_type), "\\s"),
                          HH = "HH", HOSPICE = "HOSPICE", .default = NA_character_),
      admit_date     = parse_mixed_date(admit_date),
      discharge_date = parse_mixed_date(discharge_date)
    ) |>
    # Transposed admit/discharge pairs: swap back rather than discard the row.
    mutate(
      swapped = !is.na(discharge_date) & discharge_date < admit_date,
      a = if_else(swapped, discharge_date, admit_date),
      d = if_else(swapped, admit_date, discharge_date),
      admit_date = a, discharge_date = d
    ) |>
    select(-a, -d, -swapped) |>
    # Open episodes: impute discharge as admit + median LOS for the care type.
    mutate(imputed_discharge = is.na(discharge_date)) |>
    group_by(care_type) |>
    mutate(
      med_los = median(as.integer(discharge_date - admit_date), na.rm = TRUE),
      discharge_date = if_else(imputed_discharge,
                               admit_date + med_los, discharge_date)
    ) |>
    ungroup() |>
    select(-med_los) |>
    filter(!is.na(patient_id), !is.na(care_type), !is.na(admit_date),
           !is.na(discharge_date), admit_date <= max_date)
}

clean_assessments <- function(raw) {
  raw |>
    transmute(
      patient_id = canonical_id(patient_id),
      episode_id = str_trim(episode_id),
      assessment_type = str_to_upper(str_trim(assessment_type)),
      assessment_date = parse_mixed_date(assessment_date),
      functional_score = {
        s <- suppressWarnings(as.integer(str_trim(functional_score)))
        if_else(s %in% c(999L, -1L) | is.na(s), NA_integer_, s)  # strip sentinels
      }
    ) |>
    filter(!is.na(patient_id))
}

clean_spans <- function(raw, label) {
  raw |>
    transmute(
      patient_id = canonical_id(patient_id),
      care_type  = label,
      admit_date = parse_mixed_date(admit_date),
      discharge_date = parse_mixed_date(discharge_date)
    ) |>
    filter(!is.na(patient_id), !is.na(admit_date), !is.na(discharge_date),
           discharge_date >= admit_date)
}

clean_deaths <- function(raw) {
  raw |>
    transmute(patient_id = canonical_id(patient_id),
              death_date = parse_mixed_date(death_date)) |>
    filter(!is.na(patient_id), !is.na(death_date)) |>
    group_by(patient_id) |>
    slice_min(death_date, n = 1, with_ties = FALSE) |>
    ungroup()
}
